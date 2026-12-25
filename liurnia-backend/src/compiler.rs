use crate::chunk::*;
use liurnia_frontend::ast::{BinaryOperator, LogicalOperator, UnaryOperator};
use liurnia_frontend::position::{Diagnostic, SourceError, Span};
use liurnia_frontend::type_check::Checker;
use liurnia_frontend::typed::{
    self, Block, CheckedModule, Expr, ExprKind, Stmt, Storage, VariableId,
};
use std::collections::HashMap;
use std::rc::Rc;

/// Add checked modules to `bytecode`, and make them what runs next.
pub fn compile(
    modules: &[CheckedModule],
    checker: &Checker,
    bytecode: &mut Bytecode,
) -> Result<(), SourceError> {
    bytecode.entries.clear();
    bytecode.global_count = checker.global_count();
    let known = bytecode.structs.len();
    for info in &checker.structs()[known..] {
        let fields = info.fields.iter().map(|(name, field_type)| {
            // Too many structs is reported where one of them is created or checked.
            let field_type = runtime_type(field_type).unwrap_or(RuntimeType::Any);
            (Rc::from(name.as_str()), field_type)
        });
        let methods = info.methods.iter();
        bytecode.structs.push(Struct {
            name: info.name.clone(),
            fields: fields.collect(),
            methods: methods
                .map(|method| Rc::from(method.name.as_str()))
                .collect(),
        });
    }
    for module in modules {
        let mut compiler = Compiler {
            checker,
            bytecode,
            file: Rc::from(module.file.as_str()),
            functions: Vec::new(),
            too_large: None,
        };
        let entry = compiler.module(module);
        if let Some(span) = compiler.too_large {
            let message = "This program is too large".to_string();
            return Err(SourceError::new(&module.file, Diagnostic { span, message }));
        }
        bytecode.entries.push(entry);
    }
    Ok(())
}

struct Compiler<'a> {
    checker: &'a Checker,
    bytecode: &'a mut Bytecode,
    file: Rc<str>,
    /// The functions being compiled, innermost last.
    functions: Vec<FunctionState>,
    /// Where a number first did not fit in an operand.
    too_large: Option<Span>,
}

struct FunctionState {
    function: Function,
    slots: HashMap<VariableId, u16>,
    captures: HashMap<VariableId, u16>,
    span: Span,
}

/// How the running function reaches a variable.
enum Place {
    Global(u16),
    Local(u16),
    Cell(u16),
    Captured(u16),
}

impl Compiler<'_> {
    fn module(&mut self, module: &CheckedModule) -> usize {
        self.begin("main", Vec::new(), 0);
        self.block(&module.body);
        self.end()
    }

    fn begin(&mut self, name: &str, parameters: Vec<RuntimeType>, required: u16) {
        self.functions.push(FunctionState {
            function: Function {
                name: name.to_string(),
                file: self.file.clone(),
                parameters,
                required,
                uses_this: false,
                slots: 0,
                captures: Vec::new(),
                code: Vec::new(),
                constants: Vec::new(),
                positions: Vec::new(),
            },
            slots: HashMap::new(),
            captures: HashMap::new(),
            span: Span::empty(),
        });
    }

    fn end(&mut self) -> usize {
        self.op(OpCode::Nil);
        self.op(OpCode::Return);
        let state = self.functions.pop().expect("begin pushed a function");
        self.bytecode.functions.push(state.function);
        self.bytecode.functions.len() - 1
    }

    fn block(&mut self, block: &Block) {
        for variable in &block.variables {
            let details = self.checker.variable(*variable);
            if let Storage::Local { .. } = details.storage {
                let slot = self.new_slot(*variable);
                if details.captured {
                    self.op_with(OpCode::NewCell, slot);
                }
            }
        }
        for (variable, function) in &block.functions {
            self.at(function.span);
            self.function(function);
            self.set(*variable);
            self.op(OpCode::Pop);
        }
        for statement in &block.statements {
            self.statement(statement);
        }
    }

    fn function(&mut self, source: &typed::Function) {
        for method in &source.methods {
            self.at(method.span);
            self.function(method);
        }
        let parameters = source.signature.parameters.iter();
        let parameters = parameters
            .map(|parameter| {
                self.fit(runtime_type(parameter))
                    .unwrap_or(RuntimeType::Any)
            })
            .collect();
        let required = self.index(source.signature.required);
        self.begin(&source.name, parameters, required);
        self.current().function.uses_this = source.uses_this;
        for parameter in &source.parameters {
            self.new_slot(parameter.variable);
        }
        for parameter in &source.parameters {
            let slot = self.current().slots[&parameter.variable];
            if let Some(default) = &parameter.default {
                self.at(default.span);
                self.op_with(OpCode::JumpIfGiven, slot);
                let given = self.target();
                self.expression(default);
                self.op_with(OpCode::SetLocal, slot);
                self.op(OpCode::Pop);
                self.land(given);
            }
            if self.checker.variable(parameter.variable).captured {
                self.op_with(OpCode::WrapCell, slot);
            }
        }
        self.statement(&source.body);
        let index = self.end();
        let index = self.index(index);
        if source.methods.is_empty() {
            self.op_with(OpCode::Closure, index);
        } else {
            let count = self.index(source.methods.len());
            self.op_with(OpCode::Constructor, index);
            self.current().function.code.extend(count.to_le_bytes());
        }
    }

    fn statement(&mut self, statement: &Stmt) {
        match statement {
            Stmt::Variable(variable, value) => {
                self.expression(value);
                self.set(*variable);
                self.op(OpCode::Pop);
            }
            Stmt::Expression(value) => {
                self.expression(value);
                self.op(OpCode::Pop);
            }
            Stmt::Print(value) => {
                self.expression(value);
                self.op(OpCode::Print);
            }
            Stmt::If(condition, then_body, else_body) => {
                let to_else = self.condition(condition);
                self.statement(then_body);
                let to_end = self.jump(OpCode::Jump);
                self.land(to_else);
                self.op(OpCode::Pop);
                if let Some(else_body) = else_body {
                    self.statement(else_body);
                }
                self.land(to_end);
            }
            Stmt::While(condition, body) => {
                let start = self.current().function.code.len();
                let to_end = self.condition(condition);
                self.statement(body);
                let back = self.jump(OpCode::Jump);
                self.patch(back, start);
                self.land(to_end);
                self.op(OpCode::Pop);
            }
            Stmt::Return(value) => {
                match value {
                    Some(value) => self.expression(value),
                    None => self.op(OpCode::Nil),
                }
                self.op(OpCode::Return);
            }
            Stmt::Block(block) => self.block(block),
        }
    }

    // The condition is off the stack where it is true, but still there after the jump.
    fn condition(&mut self, condition: &Expr) -> usize {
        self.expression(condition);
        let jump = self.jump(OpCode::JumpIfFalse);
        self.op(OpCode::Pop);
        jump
    }

    // Leaves the value of the expression on top of the stack.
    fn expression(&mut self, source: &Expr) {
        self.at(source.span);
        match &source.kind {
            ExprKind::Number(number) => self.constant(OpCode::Constant, Constant::Number(*number)),
            ExprKind::String(string) => self.constant(
                OpCode::Constant,
                Constant::String(Rc::from(string.as_str())),
            ),
            ExprKind::Bool(true) => self.op(OpCode::True),
            ExprKind::Bool(false) => self.op(OpCode::False),
            ExprKind::Nil => self.op(OpCode::Nil),
            ExprKind::Variable(variable) => match self.place(*variable) {
                Place::Global(index) => self.op_with(OpCode::GetGlobal, index),
                Place::Local(slot) => self.op_with(OpCode::GetLocal, slot),
                Place::Cell(slot) => self.op_with(OpCode::GetCell, slot),
                Place::Captured(index) => self.op_with(OpCode::GetCaptured, index),
            },
            ExprKind::Assign(variable, value) => {
                self.expression(value);
                self.set(*variable);
            }
            ExprKind::Unary(operator, operand) => {
                self.expression(operand);
                self.at(source.span);
                self.op(match operator {
                    UnaryOperator::Minus => OpCode::Negate,
                    UnaryOperator::Bang => OpCode::Not,
                });
            }
            ExprKind::Binary(left, operator, right) => {
                self.expression(left);
                self.expression(right);
                self.at(source.span);
                self.op(match operator {
                    BinaryOperator::Plus => OpCode::Add,
                    BinaryOperator::Minus => OpCode::Subtract,
                    BinaryOperator::Star => OpCode::Multiply,
                    BinaryOperator::Slash => OpCode::Divide,
                    BinaryOperator::Percent => OpCode::Remainder,
                    BinaryOperator::Less => OpCode::Less,
                    BinaryOperator::LessEqual => OpCode::LessEqual,
                    BinaryOperator::Greater => OpCode::Greater,
                    BinaryOperator::GreaterEqual => OpCode::GreaterEqual,
                    BinaryOperator::EqualEqual | BinaryOperator::BangEqual => OpCode::Equal,
                });
                if *operator == BinaryOperator::BangEqual {
                    self.op(OpCode::Not);
                }
            }
            ExprKind::Logical(left, operator, right) => {
                // The left side is the result if it already decides the answer.
                self.expression(left);
                let to_end = self.jump(match operator {
                    LogicalOperator::And => OpCode::JumpIfFalse,
                    LogicalOperator::Or => OpCode::JumpIfTrue,
                });
                self.op(OpCode::Pop);
                self.expression(right);
                self.land(to_end);
            }
            ExprKind::Call(callee, arguments) => {
                self.expression(callee);
                for argument in arguments {
                    self.expression(argument);
                }
                self.at(source.span);
                let count = self.index(arguments.len());
                self.op_with(OpCode::Call, count);
            }
            ExprKind::Get(object, name) => {
                self.expression(object);
                self.at(source.span);
                self.constant(OpCode::GetField, Constant::String(Rc::from(name.as_str())));
            }
            ExprKind::Set(object, name, value) => {
                self.expression(object);
                self.expression(value);
                self.at(source.span);
                self.constant(OpCode::SetField, Constant::String(Rc::from(name.as_str())));
            }
            ExprKind::New(id, values) => {
                for value in values {
                    self.expression(value);
                }
                let id = self.index(*id);
                self.op_with(OpCode::NewStruct, id);
            }
            ExprKind::Check(wanted, value) => {
                self.expression(value);
                self.at(source.span);
                let wanted = self.fit(runtime_type(wanted)).unwrap_or(RuntimeType::Any);
                self.op_with(OpCode::Check, wanted.encode());
            }
        }
    }

    fn set(&mut self, variable: VariableId) {
        match self.place(variable) {
            Place::Global(index) => self.op_with(OpCode::SetGlobal, index),
            Place::Local(slot) => self.op_with(OpCode::SetLocal, slot),
            Place::Cell(slot) => self.op_with(OpCode::SetCell, slot),
            Place::Captured(index) => self.op_with(OpCode::SetCaptured, index),
        }
    }

    fn place(&mut self, variable: VariableId) -> Place {
        let details = self.checker.variable(variable);
        if let Storage::Global(index) = details.storage {
            return Place::Global(self.index(index));
        }
        match self.current().slots.get(&variable) {
            Some(slot) if details.captured => Place::Cell(*slot),
            Some(slot) => Place::Local(*slot),
            None => Place::Captured(self.capture(self.functions.len() - 1, variable)),
        }
    }

    /// Make every function between the variable and `level` pass its cell along.
    fn capture(&mut self, level: usize, variable: VariableId) -> u16 {
        if let Some(index) = self.functions[level].captures.get(&variable) {
            return *index;
        }
        let capture = match self.functions[level - 1].slots.get(&variable) {
            Some(slot) => Capture::Local(*slot),
            None => Capture::Outer(self.capture(level - 1, variable)),
        };
        let index = self.index(self.functions[level].captures.len());
        let state = &mut self.functions[level];
        state.captures.insert(variable, index);
        state.function.captures.push(capture);
        index
    }

    fn new_slot(&mut self, variable: VariableId) -> u16 {
        let count = self.current().slots.len();
        let slot = self.index(count);
        let slots = self.index(slot as usize + 1);
        let state = self.current();
        state.slots.insert(variable, slot);
        state.function.slots = slots;
        slot
    }

    fn current(&mut self) -> &mut FunctionState {
        self.functions.last_mut().expect("code is in a function")
    }

    /// The code written next comes from this part of the source.
    fn at(&mut self, span: Span) {
        self.current().span = span;
    }

    fn op(&mut self, op: OpCode) {
        let state = self.current();
        let position = state.span.start;
        let function = &mut state.function;
        if function.positions.last().map(|last| last.1) != Some(position) {
            function
                .positions
                .push((function.code.len() as u32, position));
        }
        function.code.push(op as u8);
    }

    fn op_with(&mut self, op: OpCode, operand: u16) {
        self.op(op);
        self.current().function.code.extend(operand.to_le_bytes());
    }

    fn constant(&mut self, op: OpCode, constant: Constant) {
        let count = self.current().function.constants.len();
        let index = self.index(count);
        self.current().function.constants.push(constant);
        self.op_with(op, index);
    }

    /// Write a jump and return where its target goes, for `land` to fill in.
    fn jump(&mut self, op: OpCode) -> usize {
        self.op(op);
        self.target()
    }

    fn target(&mut self) -> usize {
        let code = &mut self.current().function.code;
        code.extend([0; 4]);
        code.len() - 4
    }

    fn land(&mut self, jump: usize) {
        let here = self.current().function.code.len();
        self.patch(jump, here);
    }

    fn patch(&mut self, jump: usize, target: usize) {
        let target = self.fit(u32::try_from(target).ok()).unwrap_or(0);
        self.current().function.code[jump..jump + 4].copy_from_slice(&target.to_le_bytes());
    }

    fn index(&mut self, index: usize) -> u16 {
        self.fit(u16::try_from(index).ok()).unwrap_or(0)
    }

    fn fit<T>(&mut self, value: Option<T>) -> Option<T> {
        if value.is_none() && self.too_large.is_none() {
            self.too_large = Some(self.functions.last().map_or(Span::empty(), |f| f.span));
        }
        value
    }
}

#[cfg(test)]
mod tests {
    use super::compile;
    use crate::chunk::Bytecode;
    use liurnia_frontend::modules::Loader;
    use liurnia_frontend::type_check::Checker;

    fn listing(source: &str) -> String {
        let modules = Loader::default().load_file("test.li", source).unwrap();
        let mut checker = Checker::default();
        let modules = checker.check(&modules).unwrap();
        let mut bytecode = Bytecode::default();
        compile(&modules, &checker, &mut bytecode).unwrap();
        bytecode.to_string()
    }

    #[test]
    fn compiles_operands_before_their_operator() {
        assert_eq!(
            listing("print(1 + 2 * 3);"),
            "== main (test.li) ==\n\
             0000 Constant 1\n\
             0003 Constant 2\n\
             0006 Constant 3\n\
             0009 Multiply\n\
             0010 Add\n\
             0011 Print\n\
             0012 Nil\n\
             0013 Return\n"
        );
    }

    #[test]
    fn checks_a_value_only_when_its_type_is_not_known() {
        assert!(!listing("var a = 1; var b: number = a;").contains("Check"));
        assert!(listing("var a: any = 1; var b: number = a;").contains("Check Number"));
    }

    #[test]
    fn reports_a_program_that_does_not_fit() {
        let source = "1;".repeat(70_000);
        let modules = Loader::default().load_file("test.li", &source).unwrap();
        let mut checker = Checker::default();
        let modules = checker.check(&modules).unwrap();
        let error = compile(&modules, &checker, &mut Bytecode::default()).unwrap_err();
        assert_eq!(error.message, "This program is too large");
    }
}
