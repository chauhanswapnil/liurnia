use std::fmt::Display;

pub type Value = f64;

/// Each instruction is one byte. Constant is followed by a two byte index.
#[derive(Debug, Clone, Copy, PartialEq)]
#[repr(u8)]
pub enum OpCode {
    Constant,
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    Negate,
    Pop,
    Print,
    Return,
}

impl OpCode {
    const ALL: [OpCode; 10] = [
        OpCode::Constant,
        OpCode::Add,
        OpCode::Subtract,
        OpCode::Multiply,
        OpCode::Divide,
        OpCode::Remainder,
        OpCode::Negate,
        OpCode::Pop,
        OpCode::Print,
        OpCode::Return,
    ];
}

/// Compiled bytecode and the constants it uses.
#[derive(Debug, Default, PartialEq)]
pub struct Chunk {
    code: Vec<u8>,
    constants: Vec<Value>,
}

impl Chunk {
    pub(crate) fn write(&mut self, op: OpCode) {
        self.code.push(op as u8);
    }

    /// Returns false if the chunk has no room for another constant.
    pub(crate) fn write_constant(&mut self, value: Value) -> bool {
        let Ok(index) = u16::try_from(self.constants.len()) else {
            return false;
        };
        self.constants.push(value);
        self.write(OpCode::Constant);
        self.code.extend(index.to_le_bytes());
        true
    }

    /// Read the instruction at `offset` and move `offset` past it.
    pub(crate) fn read_op(&self, offset: &mut usize) -> OpCode {
        let op = OpCode::ALL[self.code[*offset] as usize];
        *offset += 1;
        op
    }

    /// Read the constant that follows a Constant instruction.
    pub(crate) fn read_constant(&self, offset: &mut usize) -> Value {
        let index = u16::from_le_bytes([self.code[*offset], self.code[*offset + 1]]);
        *offset += 2;
        self.constants[index as usize]
    }
}

/// Lists the instructions, one per line, with the offset of each.
impl Display for Chunk {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut offset = 0;
        while offset < self.code.len() {
            write!(f, "{:04} ", offset)?;
            match self.read_op(&mut offset) {
                OpCode::Constant => writeln!(f, "Constant {}", self.read_constant(&mut offset))?,
                op => writeln!(f, "{:?}", op)?,
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::{Chunk, OpCode};

    #[test]
    fn every_op_code_survives_a_round_trip() {
        for op in OpCode::ALL {
            let mut chunk = Chunk::default();
            chunk.write(op);
            assert_eq!(chunk.read_op(&mut 0), op);
        }
    }

    #[test]
    fn refuses_more_constants_than_an_index_can_reach() {
        let mut chunk = Chunk::default();
        for _ in 0..=u16::MAX {
            assert!(chunk.write_constant(1.0));
        }
        assert!(!chunk.write_constant(1.0));
    }
}
