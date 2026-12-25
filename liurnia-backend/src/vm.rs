use crate::chunk::{Bytecode, Capture, Constant, Function, OpCode, RuntimeType};
use crate::value::{Cell, Closure, Instance, Value};
use liurnia_frontend::position::{Diagnostic, SourceError, Span};
use liurnia_frontend::typed::{needs_value, wrong_count};
use std::cell::RefCell;
use std::fmt::Display;
use std::io::{self, Write};
use std::rc::Rc;

const MAX_CALLS: usize = 10_000;

#[derive(Debug)]
pub enum RunError {
    Program(SourceError),
    Output(io::Error),
}

impl Display for RunError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RunError::Program(error) => write!(f, "{}", error),
            RunError::Output(error) => write!(f, "Error writing output: {}", error),
        }
    }
}

/// Runs bytecode. Global variables stay between runs, for the REPL.
#[derive(Default)]
pub struct Vm {
    globals: Vec<Value>,
    stack: Vec<Value>,
}

/// One running call. Its slots start at `base` on the stack, after the called function.
struct Frame {
    closure: Rc<Closure>,
    offset: usize,
    base: usize,
}

/// What stopped an instruction, before its position is known.
enum Failure {
    Program(String),
    Output(io::Error),
}

impl From<String> for Failure {
    fn from(message: String) -> Self {
        Failure::Program(message)
    }
}

impl Vm {
    /// Run each module. Printed values go to `output`.
    pub fn run(&mut self, bytecode: &Bytecode, output: &mut impl Write) -> Result<(), RunError> {
        self.globals.resize(bytecode.global_count, Value::Unset);
        for entry in &bytecode.entries {
            let result = self.run_function(bytecode, *entry, output);
            self.stack.clear();
            result?;
        }
        output.flush().map_err(RunError::Output)
    }

    fn run_function(
        &mut self,
        bytecode: &Bytecode,
        entry: usize,
        output: &mut impl Write,
    ) -> Result<(), RunError> {
        let slots = bytecode.functions[entry].slots as usize;
        self.stack.resize(slots, Value::Unset);
        let mut callers = Vec::new();
        let mut frame = Frame {
            closure: Rc::new(Closure {
                function: entry,
                captured: Vec::new(),
                methods: Vec::new(),
            }),
            offset: 0,
            base: 0,
        };
        loop {
            let start = frame.offset;
            let function = &bytecode.functions[frame.closure.function];
            match self.step(bytecode, function, &mut frame, &mut callers, output) {
                Ok(true) => {}
                Ok(false) => return Ok(()),
                Err(Failure::Output(error)) => return Err(RunError::Output(error)),
                Err(Failure::Program(message)) => {
                    let position = function.position(start);
                    let span = Span::new_unchecked(position, position);
                    let diagnostic = Diagnostic { span, message };
                    return Err(RunError::Program(SourceError::new(
                        &function.file,
                        diagnostic,
                    )));
                }
            }
        }
    }

    /// Run one instruction. Returns false when the outermost function returns.
    fn step(
        &mut self,
        bytecode: &Bytecode,
        function: &Function,
        frame: &mut Frame,
        callers: &mut Vec<Frame>,
        output: &mut impl Write,
    ) -> Result<bool, Failure> {
        let op = function.read_op(&mut frame.offset);
        match op {
            OpCode::Constant => {
                let index = function.read_operand(&mut frame.offset) as usize;
                self.stack.push(match &function.constants[index] {
                    Constant::Number(number) => Value::Number(*number),
                    Constant::String(string) => Value::String(string.clone()),
                });
            }
            OpCode::Nil => self.stack.push(Value::Nil),
            OpCode::True => self.stack.push(Value::Bool(true)),
            OpCode::False => self.stack.push(Value::Bool(false)),
            OpCode::Add => self.add(bytecode)?,
            OpCode::Subtract => self.arithmetic(bytecode, |a, b| Value::Number(a - b))?,
            OpCode::Multiply => self.arithmetic(bytecode, |a, b| Value::Number(a * b))?,
            OpCode::Divide => self.arithmetic(bytecode, |a, b| Value::Number(a / b))?,
            OpCode::Remainder => self.arithmetic(bytecode, |a, b| Value::Number(a % b))?,
            OpCode::Less => self.arithmetic(bytecode, |a, b| Value::Bool(a < b))?,
            OpCode::LessEqual => self.arithmetic(bytecode, |a, b| Value::Bool(a <= b))?,
            OpCode::Greater => self.arithmetic(bytecode, |a, b| Value::Bool(a > b))?,
            OpCode::GreaterEqual => self.arithmetic(bytecode, |a, b| Value::Bool(a >= b))?,
            OpCode::Negate => {
                let value = self.pop();
                let Value::Number(number) = value else {
                    return Err(wrong_type("number", &value, bytecode).into());
                };
                self.stack.push(Value::Number(-number));
            }
            OpCode::Not => {
                let value = self.pop();
                let value = truth(&value, bytecode)?;
                self.stack.push(Value::Bool(!value));
            }
            OpCode::Equal => {
                let right = self.pop();
                let left = self.pop();
                self.stack.push(Value::Bool(left.equals(&right)));
            }
            OpCode::Pop => {
                self.pop();
            }
            OpCode::Print => {
                let value = self.pop();
                writeln!(output, "{}", value.show(bytecode)).map_err(Failure::Output)?;
            }
            OpCode::GetGlobal => {
                let index = function.read_operand(&mut frame.offset) as usize;
                let value = read(&self.globals[index])?;
                self.stack.push(value);
            }
            OpCode::SetGlobal => {
                let index = function.read_operand(&mut frame.offset) as usize;
                self.globals[index] = self.top().clone();
            }
            OpCode::GetLocal => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                let value = read(&self.stack[frame.base + slot])?;
                self.stack.push(value);
            }
            OpCode::SetLocal => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                self.stack[frame.base + slot] = self.top().clone();
            }
            OpCode::NewCell => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                self.stack[frame.base + slot] = new_cell(Value::Unset);
            }
            OpCode::WrapCell => {
                let slot = frame.base + function.read_operand(&mut frame.offset) as usize;
                let value = std::mem::replace(&mut self.stack[slot], Value::Unset);
                self.stack[slot] = new_cell(value);
            }
            OpCode::GetCell => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                let value = read(&self.cell(frame.base + slot).borrow())?;
                self.stack.push(value);
            }
            OpCode::SetCell => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                let value = self.top().clone();
                // The old value is dropped after the borrow ends.
                let _old = self.cell(frame.base + slot).replace(value);
            }
            OpCode::GetCaptured => {
                let index = function.read_operand(&mut frame.offset) as usize;
                let value = read(&frame.closure.captured[index].borrow())?;
                self.stack.push(value);
            }
            OpCode::SetCaptured => {
                let index = function.read_operand(&mut frame.offset) as usize;
                let _old = frame.closure.captured[index].replace(self.top().clone());
            }
            OpCode::Closure | OpCode::Constructor => {
                let index = function.read_operand(&mut frame.offset) as usize;
                let count = match op {
                    OpCode::Constructor => function.read_operand(&mut frame.offset) as usize,
                    _ => 0,
                };
                let methods = self.stack.split_off(self.stack.len() - count);
                let methods = methods.into_iter().map(|method| match method {
                    Value::Function(closure) => closure,
                    _ => unreachable!("the compiler creates the methods first"),
                });
                let captures = &bytecode.functions[index].captures;
                let captured = captures.iter().map(|capture| match capture {
                    Capture::Local(slot) => self.cell(frame.base + *slot as usize).clone(),
                    Capture::Outer(index) => frame.closure.captured[*index as usize].clone(),
                });
                let closure = Closure {
                    function: index,
                    captured: captured.collect(),
                    methods: methods.collect(),
                };
                self.stack.push(Value::Function(Rc::new(closure)));
            }
            OpCode::Call => {
                let count = function.read_operand(&mut frame.offset) as usize;
                let called = self.call(bytecode, count)?;
                if callers.len() == MAX_CALLS {
                    return Err("Too many calls inside each other".to_string().into());
                }
                callers.push(std::mem::replace(frame, called));
            }
            OpCode::Return => {
                let value = self.pop();
                let Some(caller) = callers.pop() else {
                    return Ok(false);
                };
                // Also remove the called function, which is just below its slots.
                self.stack.truncate(frame.base - 1);
                self.stack.push(value);
                *frame = caller;
            }
            OpCode::Jump => frame.offset = function.read_target(&mut frame.offset),
            OpCode::JumpIfFalse | OpCode::JumpIfTrue => {
                let target = function.read_target(&mut frame.offset);
                if truth(self.top(), bytecode)? == (op == OpCode::JumpIfTrue) {
                    frame.offset = target;
                }
            }
            OpCode::JumpIfGiven => {
                let slot = function.read_operand(&mut frame.offset) as usize;
                let target = function.read_target(&mut frame.offset);
                if !matches!(self.stack[frame.base + slot], Value::Unset) {
                    frame.offset = target;
                }
            }
            OpCode::Check => {
                let wanted = RuntimeType::decode(function.read_operand(&mut frame.offset));
                check(self.top(), wanted, bytecode)?;
            }
            OpCode::NewStruct => {
                let id = function.read_operand(&mut frame.offset);
                let count = bytecode.structs[id as usize].fields.len();
                let fields = self.stack.split_off(self.stack.len() - count);
                self.stack.push(Value::Instance(Rc::new(Instance {
                    id,
                    constructor: frame.closure.clone(),
                    fields: RefCell::new(fields),
                })));
            }
            OpCode::GetField => {
                let name = function.read_operand(&mut frame.offset) as usize;
                let object = self.pop();
                let value = match member(&object, &function.constants[name], bytecode)? {
                    Member::Field(instance, index) => instance.fields.borrow()[index].clone(),
                    Member::Method(instance, index) => {
                        let method = instance.constructor.methods[index].clone();
                        Value::Method(Some(instance.clone()), method)
                    }
                    Member::StructFunction(function) => Value::Method(None, function.clone()),
                };
                self.stack.push(value);
            }
            OpCode::SetField => {
                let name = function.read_operand(&mut frame.offset) as usize;
                let value = self.pop();
                let object = self.pop();
                let name = &function.constants[name];
                let Member::Field(instance, index) = member(&object, name, bytecode)? else {
                    let Constant::String(name) = name else {
                        unreachable!("a member was found by this name");
                    };
                    return Err(format!("{} cannot be given a new value", name).into());
                };
                let wanted = bytecode.structs[instance.id as usize].fields[index].1;
                check(&value, wanted, bytecode)?;
                let _old =
                    std::mem::replace(&mut instance.fields.borrow_mut()[index], value.clone());
                self.stack.push(value);
            }
        }
        Ok(true)
    }

    fn call(&mut self, bytecode: &Bytecode, count: usize) -> Result<Frame, Failure> {
        let base = self.stack.len() - count;
        let (closure, this) = match &self.stack[base - 1] {
            Value::Function(closure) => (closure.clone(), None),
            Value::Method(instance, closure) => {
                let this = instance.clone().map_or(Value::Nil, Value::Instance);
                (closure.clone(), Some(this))
            }
            other => {
                return Err(format!("{} cannot be called", other.type_name(bytecode)).into());
            }
        };
        let function = &bytecode.functions[closure.function];
        // The program does not see `this` as an argument, so it is not counted.
        let hidden = usize::from(this.is_some());
        let required = function.required as usize - hidden;
        if let Some(message) = wrong_count(required, function.parameters.len() - hidden, count) {
            return Err(message.into());
        }
        if let Some(this) = this {
            self.stack.insert(base, this);
        }
        for (argument, wanted) in self.stack[base..].iter().zip(&function.parameters) {
            check(argument, *wanted, bytecode)?;
        }
        self.stack
            .resize(base + function.slots as usize, Value::Unset);
        Ok(Frame {
            closure,
            offset: 0,
            base,
        })
    }

    fn add(&mut self, bytecode: &Bytecode) -> Result<(), Failure> {
        let right = self.pop();
        let left = self.pop();
        let result = match (&left, &right) {
            (Value::Number(left), Value::Number(right)) => Value::Number(left + right),
            (Value::String(left), Value::String(right)) => {
                Value::String(Rc::from([&**left, &**right].concat()))
            }
            (Value::Number(_), other) => return Err(wrong_type("number", other, bytecode).into()),
            (Value::String(_), other) => return Err(wrong_type("string", other, bytecode).into()),
            (other, _) => {
                return Err(wrong_type("number or string", other, bytecode).into());
            }
        };
        self.stack.push(result);
        Ok(())
    }

    fn arithmetic(
        &mut self,
        bytecode: &Bytecode,
        apply: impl Fn(f64, f64) -> Value,
    ) -> Result<(), Failure> {
        // The right operand was pushed last, so it comes off first.
        let right = self.pop();
        let left = self.pop();
        match (&left, &right) {
            (Value::Number(left), Value::Number(right)) => {
                self.stack.push(apply(*left, *right));
                Ok(())
            }
            (Value::Number(_), other) | (other, _) => {
                Err(wrong_type("number", other, bytecode).into())
            }
        }
    }

    fn pop(&mut self) -> Value {
        self.stack
            .pop()
            .expect("the compiler pushes a value before each use")
    }

    fn top(&self) -> &Value {
        self.stack
            .last()
            .expect("the compiler pushes a value before each use")
    }

    fn cell(&self, slot: usize) -> &Cell {
        match &self.stack[slot] {
            Value::Cell(cell) => cell,
            _ => unreachable!("the compiler creates the cell first"),
        }
    }
}

fn new_cell(value: Value) -> Value {
    Value::Cell(Rc::new(RefCell::new(value)))
}

fn read(variable: &Value) -> Result<Value, String> {
    match variable {
        Value::Unset => Err("This variable is used before it has a value".to_string()),
        value => Ok(value.clone()),
    }
}

fn truth(value: &Value, bytecode: &Bytecode) -> Result<bool, String> {
    match value {
        Value::Bool(value) => Ok(*value),
        other => Err(wrong_type("bool", other, bytecode)),
    }
}

fn check(value: &Value, wanted: RuntimeType, bytecode: &Bytecode) -> Result<(), String> {
    if value.has_type(wanted) {
        return Ok(());
    }
    let name = match wanted {
        RuntimeType::Any => "any",
        RuntimeType::Number => "number",
        RuntimeType::String => "string",
        RuntimeType::Bool => "bool",
        RuntimeType::Struct(id) => &bytecode.structs[id as usize].name,
    };
    Err(wrong_type(name, value, bytecode))
}

enum Member<'a> {
    Field(&'a Rc<Instance>, usize),
    Method(&'a Rc<Instance>, usize),
    StructFunction(&'a Rc<Closure>),
}

fn member<'a>(
    object: &'a Value,
    name: &Constant,
    bytecode: &Bytecode,
) -> Result<Member<'a>, String> {
    let Constant::String(name) = name else {
        unreachable!("the compiler stores field names as strings");
    };
    if let Value::Instance(instance) = object {
        let details = &bytecode.structs[instance.id as usize];
        if let Some(index) = details.fields.iter().position(|(field, _)| field == name) {
            return Ok(Member::Field(instance, index));
        }
        if let Some(index) = details.methods.iter().position(|method| method == name) {
            return Ok(Member::Method(instance, index));
        }
    }
    // Only a function that creates a struct has methods.
    if let Value::Function(constructor) = object {
        if !constructor.methods.is_empty() {
            let struct_name = &bytecode.functions[constructor.function].name;
            let mut methods = constructor.methods.iter();
            let found = methods.find_map(|method| {
                let function = &bytecode.functions[method.function];
                (*function.name == **name).then_some((method, function.uses_this))
            });
            return match found {
                Some((method, false)) => Ok(Member::StructFunction(method)),
                Some((_, true)) => Err(needs_value(name, struct_name)),
                None => Err(format!("{} has no function {}", struct_name, name)),
            };
        }
    }
    Err(format!(
        "{} has no field {}",
        object.type_name(bytecode),
        name
    ))
}

fn wrong_type(wanted: &str, found: &Value, bytecode: &Bytecode) -> String {
    format!("Expected {} got {}", wanted, found.type_name(bytecode))
}

#[cfg(test)]
mod tests {
    use super::Vm;
    use crate::chunk::Bytecode;
    use crate::compile;
    use liurnia_frontend::modules::Loader;
    use liurnia_frontend::type_check::Checker;

    /// The printed lines, then the error if there was one.
    fn run(source: &str) -> Vec<String> {
        let modules = Loader::default().load_file("test.li", source).unwrap();
        let mut checker = Checker::default();
        let modules = checker.check(&modules).unwrap();
        let mut bytecode = Bytecode::default();
        compile(&modules, &checker, &mut bytecode).unwrap();
        // Every test also goes through the stored form that executables use.
        let bytes = bytecode.encode();
        let decoded = Bytecode::decode(&bytes).unwrap();
        assert_eq!(decoded, bytecode);
        assert_eq!(Bytecode::decode(&bytes[..bytes.len() - 1]), None);

        let mut output = Vec::new();
        let result = Vm::default().run(&decoded, &mut output);
        let output = String::from_utf8(output).unwrap();
        let mut lines: Vec<_> = output.lines().map(str::to_string).collect();
        if let Err(error) = result {
            lines.push(error.to_string().replace("test.li:", ""));
        }
        lines
    }

    #[test]
    fn follows_operator_order() {
        assert_eq!(
            run(
                "print(1 + 2 * 3); print((1 + 2) * 3); print(10 - 4 - 3); print(8 / 4 / 2);
                 print(-2 * -(3 + 1)); print(7 % 4 + 0.5);"
            ),
            vec!["7", "9", "3", "1", "8", "3.5"]
        );
    }

    #[test]
    fn compares_and_combines() {
        assert_eq!(
            run(
                "print(1 < 2 and 2 <= 2); print(1 > 2 or 1 >= 2); print(!(1 == 1));
                 print(\"a\" + \"b\" == \"ab\"); print(\"a\" != \"b\"); print(nil == nil);"
            ),
            vec!["true", "false", "false", "true", "true", "true"]
        );
    }

    #[test]
    fn logical_operators_skip_the_right_side() {
        let source = "fun yes() -> bool { print(\"ran\"); return true; }
            print(false and yes()); print(true or yes()); print(true and yes());";
        assert_eq!(run(source), vec!["false", "true", "ran", "true"]);
    }

    #[test]
    fn variables_have_scopes_and_starting_values() {
        let source = "var a = 1; { var a = 2; print(a); { a = 3; } print(a); } print(a);
            var n: number; var s: string; var b: bool; var x; print(n); print(s); print(b); print(x);
            var c = a = 5; print(c + a);";
        assert_eq!(
            run(source),
            vec!["2", "3", "1", "0", "", "false", "nil", "10"]
        );
    }

    #[test]
    fn if_and_while() {
        let source = "var i = 0;
            while i < 5 { i = i + 1; if i % 2 == 0 print(i); else if i == 5 { print(\"end\"); } }";
        assert_eq!(run(source), vec!["2", "4", "end"]);
    }

    #[test]
    fn functions_call_each_other_before_their_declaration() {
        let source = "print(even(10)); print(fib(15));
            fun even(n) -> bool { if n == 0 return true; return odd(n - 1); }
            fun odd(n) -> bool { if n == 0 return false; return even(n - 1); }
            fun fib(n: number) -> number { if n < 2 return n; return fib(n - 1) + fib(n - 2); }
            fun nothing() {} print(nothing()); print(fib);";
        assert_eq!(run(source), vec!["true", "610", "nil", "<fun fib>"]);
    }

    #[test]
    fn default_arguments_can_use_earlier_ones() {
        let source = "fun f(a, b = a + 1, c = b * 2) { print(a); print(b); print(c); }
            f(1); f(1, 5, nil);";
        assert_eq!(run(source), vec!["1", "2", "4", "1", "5", "nil"]);
    }

    #[test]
    fn inner_functions_keep_their_variables() {
        let source = "fun counter(start) {
                var count = start;
                fun next() { fun add() { count = count + 1; } add(); return count; }
                return next;
            }
            var a = counter(0); var b = counter(10);
            a(); print(a()); print(b());
            fun later(x = 1) { fun get() { return x; } x = x + 1; return get; }
            print(later()());";
        assert_eq!(run(source), vec!["2", "11", "2"]);
    }

    #[test]
    fn each_loop_turn_has_new_variables() {
        let source = "var first; var i = 0;
            while i < 3 { var mine = i; fun get() { return mine; }
                if i == 0 first = get; i = i + 1; }
            print(first());";
        assert_eq!(run(source), vec!["0"]);
    }

    #[test]
    fn structs_hold_and_share_fields() {
        let source = "struct Point { x: number; y = 2; next: Point = nil; }
            var p = Point(1); var same = p; same.x = 5; print(p.x + p.y);
            p.next = Point(7, 8); print(p.next.y); print(p); print(p == same); print(p == Point(5));
            struct Empty {} print(Empty()); struct Name { s: string; } print(Name(\"a\"));
            p.next = p; print(p);";
        assert_eq!(
            run(source),
            vec![
                "7",
                "8",
                "Point { x: 5, y: 2, next: Point { x: 7, y: 8, next: nil } }",
                "true",
                "false",
                "Empty {}",
                "Name { s: \"a\" }",
                "Point { x: 5, y: 2, next: Point { x: 5, y: 2, next: Point { x: 5, y: 2, next: Point { ... } } } }",
            ]
        );
    }

    #[test]
    fn methods_use_the_struct_they_are_called_on() {
        let source = "struct Point { x: number; y: number = 2;
                fun area() -> number return this.x * this.y;
                fun grow(by = 1) -> Point { this.x = this.x + by; return this; }
                fun twice() -> number return this.area() + this.area();
            }
            var p = Point(3); print(p.area()); print(p.grow().grow(5).x); print(p.twice());
            print(Point(1).area()); var a: any = p; print(a.area()); print(p); print(p.area);";
        assert_eq!(
            run(source),
            vec![
                "6",
                "9",
                "36",
                "2",
                "18",
                "Point { x: 9, y: 2 }",
                "<fun area>"
            ]
        );
    }

    #[test]
    fn functions_without_this_can_be_called_on_the_struct() {
        let source = "print(Point.add(3, 4));
            struct Point { x: number; y: number;
                fun add(a: number, b: number) -> number return a + b;
                fun origin() -> Point return Point(0, 0);
                fun moved(by) return Point(Point.add(this.x, by), this.y);
            }
            print(Point.origin().moved(5)); print(Point(1, 1).add(2, 3));
            var add = Point.add; print(add(1, 1)); print(add); var P = Point; print(P.origin());
            print(Point.add == Point.add); print(Point.add == Point.origin().add);
            fun local(n) { struct S { fun get(m = n) { return m; } } return S.get() + S.get(1); }
            print(local(10));";
        assert_eq!(
            run(source),
            vec![
                "7",
                "Point { x: 5, y: 0 }",
                "5",
                "2",
                "<fun add>",
                "Point { x: 0, y: 0 }",
                "true",
                "false",
                "11",
            ]
        );
    }

    #[test]
    fn a_method_can_be_kept_and_called_later() {
        let source = "struct C { n = 0; fun add() { this.n = this.n + 1; return this.n; } }
            var c = C(); var add = c.add; add(); c = C(10); print(add()); print(c.n);
            print(c.add == c.add); print(c.add == add);
            struct Holder { f; } fun five() return 5; print(Holder(five).f());";
        assert_eq!(run(source), vec!["2", "10", "true", "false", "5"]);
    }

    #[test]
    fn methods_reach_outer_variables_and_inner_functions_reach_this() {
        let source = "fun make(start) {
                struct S { v = start;
                    fun total(n) { fun inner() { return this.v + n + start; } return inner; }
                    fun copy() { return S(this.v + 1); }
                }
                return S();
            }
            var a = make(1); var b = make(10); print(a.total(100)()); print(b.copy().total(0)());";
        assert_eq!(run(source), vec!["102", "21"]);
    }

    #[test]
    fn values_of_type_any_are_checked_while_running() {
        for (source, error) in [
            (
                "var a: any = \"x\"; var b: number = a;",
                "1:35: error: Expected number got string",
            ),
            (
                "var a: any = \"x\"; print(1 + a);",
                "1:29: error: Expected number got string",
            ),
            (
                "var a: any = 1; var b: any = nil; a + b;",
                "1:35: error: Expected number got nil",
            ),
            (
                "var a: any = 1; if a {}",
                "1:20: error: Expected bool got number",
            ),
            (
                "var a: any = 1; a();",
                "1:17: error: number cannot be called",
            ),
            ("var a: any = 1; a.x;", "1:17: error: number has no field x"),
            (
                "fun f(n: number) {} var g = f; g(true);",
                "1:32: error: Expected number got bool",
            ),
            (
                "fun f(n) {} var g = f; g();",
                "1:24: error: Expected 1 argument got 0",
            ),
            (
                "fun f(a) -> string { return a; } f(1);",
                "1:29: error: Expected string got number",
            ),
            (
                "struct P { x: number; } var p: any = P(1); p.x = nil;",
                "1:44: error: Expected number got nil",
            ),
            (
                "struct P { x: number; } struct Q {} var q: any = Q(); var p: P = q;",
                "1:66: error: Expected P got Q",
            ),
            (
                "struct P { fun m(a, b = 1) {} } var p: any = P(); p.m();",
                "1:51: error: Expected 1 to 2 arguments got 0",
            ),
            (
                "struct P { fun m() return this; } var p: any = P; p.m();",
                "1:51: error: m uses \"this\", so it needs a P value",
            ),
            (
                "struct P { fun m() {} } var p: any = P; p.n();",
                "1:41: error: P has no function n",
            ),
            (
                "struct P { fun m() {} } var p: any = P; p.m = 1;",
                "1:41: error: m cannot be given a new value",
            ),
            (
                "struct P { fun m() {} } var p: any = P(); p.m = 1;",
                "1:43: error: m cannot be given a new value",
            ),
            (
                "struct P { fun m(a: bool) {} } var p: any = P(); p.m(1);",
                "1:50: error: Expected bool got number",
            ),
            (
                "struct P { x: number; } var p: P; p.x;",
                "1:35: error: nil has no field x",
            ),
        ] {
            assert_eq!(run(source), vec![error], "{}", source);
        }
    }

    #[test]
    fn using_a_variable_too_early_is_an_error() {
        let error = "This variable is used before it has a value";
        assert_eq!(
            run("fun f() { return x; } f(); var x = 1;"),
            vec![format!("1:18: error: {}", error)]
        );
        assert_eq!(
            run("{ fun f() { return x; } f(); var x = 1; }"),
            vec![format!("1:20: error: {}", error)]
        );
    }

    #[test]
    fn endless_recursion_is_an_error() {
        assert_eq!(
            run("fun f() { f(); } f();"),
            vec!["1:11: error: Too many calls inside each other"]
        );
    }

    #[test]
    fn a_long_chain_of_structs_can_be_dropped() {
        let source = "struct Node { next: Node; } var list: Node; var i = 0;
            while i < 200000 { list = Node(list); i = i + 1; } list = nil; print(i);";
        assert_eq!(run(source), vec!["200000"]);
    }
}
