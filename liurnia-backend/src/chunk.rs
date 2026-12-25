use liurnia_frontend::position::LineColumn;
use liurnia_frontend::typed::Type;
use std::fmt::Display;
use std::rc::Rc;

macro_rules! op_codes {
    ($($(#[$note:meta])* $name:ident,)*) => {
        /// One byte per instruction. The notes list the operands that follow it:
        /// two bytes each, or four for a jump target.
        #[derive(Debug, Clone, Copy, PartialEq)]
        #[repr(u8)]
        pub enum OpCode {
            $($(#[$note])* $name,)*
        }

        impl OpCode {
            const ALL: &'static [OpCode] = &[$(OpCode::$name,)*];
        }
    };
}

op_codes! {
    /// Constant index.
    Constant,
    Nil,
    True,
    False,
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    Negate,
    Not,
    Equal,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Pop,
    Print,
    /// Global index.
    GetGlobal,
    /// Global index. Like every Set, it leaves the value on the stack.
    SetGlobal,
    /// Slot.
    GetLocal,
    /// Slot.
    SetLocal,
    /// Slot. Puts an empty cell there, for a variable that an inner function uses.
    NewCell,
    /// Slot. Moves the value there into a new cell.
    WrapCell,
    /// Slot that holds a cell.
    GetCell,
    /// Slot that holds a cell.
    SetCell,
    /// Index into the captured cells of the running function.
    GetCaptured,
    /// Index into the captured cells of the running function.
    SetCaptured,
    /// Function index.
    Closure,
    /// Function index, then number of methods. Takes the methods off the stack.
    Constructor,
    /// Number of arguments.
    Call,
    Return,
    /// Target.
    Jump,
    /// Target. Leaves the condition on the stack.
    JumpIfFalse,
    /// Target. Leaves the condition on the stack.
    JumpIfTrue,
    /// Slot, then target. Used to skip the default value of a given argument.
    JumpIfGiven,
    /// Encoded type.
    Check,
    /// Struct index. Takes one value per field. Only runs in a constructor.
    NewStruct,
    /// Constant index of the field name.
    GetField,
    /// Constant index of the field name.
    SetField,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Constant {
    Number(f64),
    String(Rc<str>),
}

/// Where a new closure finds a cell to capture.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Capture {
    /// A slot of the function that creates the closure.
    Local(u16),
    /// A cell that the function creating the closure has captured itself.
    Outer(u16),
}

/// Types that can be checked while the program runs.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum RuntimeType {
    Any,
    Number,
    String,
    Bool,
    Struct(u16),
}

impl RuntimeType {
    pub fn encode(self) -> u16 {
        match self {
            RuntimeType::Any => 0,
            RuntimeType::Number => 1,
            RuntimeType::String => 2,
            RuntimeType::Bool => 3,
            RuntimeType::Struct(id) => id + 4,
        }
    }

    pub fn decode(code: u16) -> Self {
        match code {
            0 => RuntimeType::Any,
            1 => RuntimeType::Number,
            2 => RuntimeType::String,
            3 => RuntimeType::Bool,
            id => RuntimeType::Struct(id - 4),
        }
    }
}

/// None if there are more structs than an instruction can name.
pub fn runtime_type(source: &Type) -> Option<RuntimeType> {
    Some(match source {
        Type::Number => RuntimeType::Number,
        Type::String => RuntimeType::String,
        Type::Bool => RuntimeType::Bool,
        Type::Struct(id) => {
            RuntimeType::Struct(u16::try_from(*id).ok().filter(|id| *id <= u16::MAX - 4)?)
        }
        Type::Any | Type::Nil | Type::Function(_) => RuntimeType::Any,
    })
}

#[derive(Debug, Clone, PartialEq)]
pub struct Function {
    pub name: String,
    pub file: Rc<str>,
    pub parameters: Vec<RuntimeType>,
    pub required: u16,
    /// True for a method that can only be called on a value.
    pub uses_this: bool,
    /// Room for the parameters and local variables.
    pub slots: u16,
    pub captures: Vec<Capture>,
    pub code: Vec<u8>,
    pub constants: Vec<Constant>,
    /// Source positions. Each one covers the code from its offset to the next.
    pub positions: Vec<(u32, LineColumn)>,
}

impl Function {
    /// Read the instruction at `offset` and move `offset` past it.
    pub fn read_op(&self, offset: &mut usize) -> OpCode {
        let op = OpCode::ALL[self.code[*offset] as usize];
        *offset += 1;
        op
    }

    pub fn read_operand(&self, offset: &mut usize) -> u16 {
        let bytes = [self.code[*offset], self.code[*offset + 1]];
        *offset += 2;
        u16::from_le_bytes(bytes)
    }

    pub fn read_target(&self, offset: &mut usize) -> usize {
        let low = self.read_operand(offset) as usize;
        let high = self.read_operand(offset) as usize;
        low | high << 16
    }

    pub fn position(&self, offset: usize) -> LineColumn {
        let after = self
            .positions
            .partition_point(|(start, _)| *start as usize <= offset);
        match after.checked_sub(1) {
            Some(index) => self.positions[index].1,
            None => LineColumn::default(),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Struct {
    pub name: String,
    pub fields: Vec<(Rc<str>, RuntimeType)>,
    /// In the same order as the methods of the constructor.
    pub methods: Vec<Rc<str>>,
}

/// A compiled program.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct Bytecode {
    pub(crate) functions: Vec<Function>,
    pub(crate) structs: Vec<Struct>,
    pub(crate) global_count: usize,
    /// The top level code of each module, in the order to run them.
    pub(crate) entries: Vec<usize>,
}

/// Lists the instructions of each function, with the offset of each.
impl Display for Bytecode {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for function in &self.functions {
            writeln!(f, "== {} ({}) ==", function.name, function.file)?;
            let mut offset = 0;
            while offset < function.code.len() {
                write!(f, "{:04} ", offset)?;
                let op = function.read_op(&mut offset);
                write!(f, "{:?}", op)?;
                match op {
                    OpCode::Constant | OpCode::GetField | OpCode::SetField => {
                        let index = function.read_operand(&mut offset) as usize;
                        match &function.constants[index] {
                            Constant::Number(number) => write!(f, " {}", number)?,
                            Constant::String(string) => write!(f, " {:?}", string)?,
                        }
                    }
                    OpCode::Closure => {
                        let index = function.read_operand(&mut offset) as usize;
                        write!(f, " {}", self.functions[index].name)?;
                    }
                    OpCode::Constructor => {
                        let index = function.read_operand(&mut offset) as usize;
                        let count = function.read_operand(&mut offset);
                        write!(f, " {} {}", self.functions[index].name, count)?;
                    }
                    OpCode::NewStruct => {
                        let index = function.read_operand(&mut offset) as usize;
                        write!(f, " {}", self.structs[index].name)?;
                    }
                    OpCode::Check => {
                        let code = function.read_operand(&mut offset);
                        write!(f, " {:?}", RuntimeType::decode(code))?;
                    }
                    OpCode::Jump | OpCode::JumpIfFalse | OpCode::JumpIfTrue => {
                        write!(f, " {:04}", function.read_target(&mut offset))?;
                    }
                    OpCode::JumpIfGiven => {
                        let slot = function.read_operand(&mut offset);
                        write!(f, " {} {:04}", slot, function.read_target(&mut offset))?;
                    }
                    OpCode::GetGlobal
                    | OpCode::SetGlobal
                    | OpCode::GetLocal
                    | OpCode::SetLocal
                    | OpCode::NewCell
                    | OpCode::WrapCell
                    | OpCode::GetCell
                    | OpCode::SetCell
                    | OpCode::GetCaptured
                    | OpCode::SetCaptured
                    | OpCode::Call => write!(f, " {}", function.read_operand(&mut offset))?,
                    _ => {}
                }
                writeln!(f)?;
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::{OpCode, RuntimeType};

    #[test]
    fn op_codes_match_their_position() {
        for (index, op) in OpCode::ALL.iter().enumerate() {
            assert_eq!(*op as usize, index);
        }
    }

    #[test]
    fn runtime_types_survive_a_round_trip() {
        for code in [0, 1, 2, 3, 4, 5, u16::MAX] {
            assert_eq!(RuntimeType::decode(code).encode(), code);
        }
    }
}
