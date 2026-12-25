use crate::chunk::{Chunk, OpCode, Value};
use std::io::{self, Write};

/// Run compiled bytecode. Printed values go to `output`.
pub fn run(chunk: &Chunk, output: &mut impl Write) -> io::Result<()> {
    let mut stack = Stack::default();
    let mut offset = 0;
    loop {
        match chunk.read_op(&mut offset) {
            OpCode::Constant => stack.push(chunk.read_constant(&mut offset)),
            OpCode::Add => stack.binary(|a, b| a + b),
            OpCode::Subtract => stack.binary(|a, b| a - b),
            OpCode::Multiply => stack.binary(|a, b| a * b),
            OpCode::Divide => stack.binary(|a, b| a / b),
            OpCode::Remainder => stack.binary(|a, b| a % b),
            OpCode::Negate => {
                let value = stack.pop();
                stack.push(-value);
            }
            OpCode::Pop => {
                stack.pop();
            }
            OpCode::Print => writeln!(output, "{}", stack.pop())?,
            OpCode::Return => return output.flush(),
        }
    }
}

#[derive(Default)]
struct Stack(Vec<Value>);

impl Stack {
    fn push(&mut self, value: Value) {
        self.0.push(value);
    }

    fn pop(&mut self) -> Value {
        self.0
            .pop()
            .expect("the compiler pushes a value before each use")
    }

    fn binary(&mut self, apply: impl Fn(Value, Value) -> Value) {
        // The right operand was pushed last, so it comes off first.
        let right = self.pop();
        let left = self.pop();
        self.push(apply(left, right));
    }
}

#[cfg(test)]
mod tests {
    use super::run;
    use crate::compile;
    use liurnia_frontend::parse;

    fn output_of(code: &str) -> String {
        let chunk = compile(&parse(code).unwrap()).unwrap();
        let mut output = Vec::new();
        run(&chunk, &mut output).unwrap();
        String::from_utf8(output).unwrap()
    }

    #[test]
    fn follows_operator_order() {
        assert_eq!(output_of("print(1 + 2 * 3);"), "7\n");
        assert_eq!(output_of("print((1 + 2) * 3);"), "9\n");
        assert_eq!(output_of("print(10 - 4 - 3);"), "3\n");
        assert_eq!(output_of("print(8 / 4 / 2);"), "1\n");
        assert_eq!(output_of("print(-2 * -(3 + 1));"), "8\n");
        assert_eq!(output_of("print(7 % 4 + 0.5);"), "3.5\n");
    }

    #[test]
    fn runs_statements_in_order() {
        assert_eq!(output_of("print(1); 2 + 3; print(4);"), "1\n4\n");
        assert_eq!(output_of(""), "");
    }
}
