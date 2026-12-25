use crate::chunk::{Chunk, OpCode};
use liurnia_frontend::ast::{BinaryOperator, Expr, Program, Stmt, UnaryOperator};
use liurnia_frontend::position::{Diagnostic, Span, WithSpan};

/// Turn a checked program into bytecode.
pub fn compile(program: &Program) -> Result<Chunk, Vec<Diagnostic>> {
    let Program::Module(use_statements, statements) = program;
    let mut compiler = Compiler::default();
    for use_statement in use_statements {
        compiler.unsupported("Imports", use_statement.span);
    }
    for statement in statements {
        compiler.statement(statement);
    }
    compiler.chunk.write(OpCode::Return);
    if compiler.diagnostics.is_empty() {
        Ok(compiler.chunk)
    } else {
        Err(compiler.diagnostics)
    }
}

#[derive(Default)]
struct Compiler {
    chunk: Chunk,
    diagnostics: Vec<Diagnostic>,
}

impl Compiler {
    fn statement(&mut self, statement: &WithSpan<Stmt>) {
        let what = match &statement.value {
            Stmt::PrintStatement(expr) => {
                self.expression(expr);
                return self.chunk.write(OpCode::Print);
            }
            Stmt::ExpressionStatement(expr) => {
                self.expression(expr);
                return self.chunk.write(OpCode::Pop);
            }
            Stmt::Variable(..) => "Variables",
            Stmt::Function(..) => "Functions",
            Stmt::Struct(..) => "Structs",
            Stmt::IfStatement(..) => "If statements",
            Stmt::WhileStatement(..) => "While loops",
            Stmt::ReturnStatement(_) => "Return statements",
            Stmt::Block(_) => "Blocks",
        };
        self.unsupported(what, statement.span);
    }

    // Leaves the value of the expression on top of the stack.
    fn expression(&mut self, expr: &WithSpan<Expr>) {
        let what = match &expr.value {
            Expr::NumberLiteral(number) => {
                if !self.chunk.write_constant(*number) {
                    self.error("Too many numbers in one program", expr.span);
                }
                return;
            }
            Expr::Grouping(inner) => return self.expression(inner),
            Expr::Unary(operator, operand) if operator.value == UnaryOperator::Minus => {
                self.expression(operand);
                return self.chunk.write(OpCode::Negate);
            }
            Expr::Binary(left, operator, right) => match arithmetic_op(operator.value) {
                Some(op) => {
                    self.expression(left);
                    self.expression(right);
                    return self.chunk.write(op);
                }
                None => "Comparisons",
            },
            Expr::Unary(..) | Expr::Logical(..) => "Logical operators",
            Expr::StringLiteral(_) => "Strings",
            Expr::BooleanLiteral(_) => "Booleans",
            Expr::NilLiteral => "Nil values",
            Expr::Variable(_) | Expr::Assignment(..) => "Variables",
            Expr::Call(..) => "Function calls",
            Expr::This | Expr::Get(..) | Expr::Set(..) => "Structs",
        };
        self.unsupported(what, expr.span);
    }

    fn unsupported(&mut self, what: &str, span: Span) {
        self.error(&format!("{} cannot run yet", what), span);
    }

    fn error(&mut self, message: &str, span: Span) {
        self.diagnostics.push(Diagnostic {
            span,
            message: message.to_string(),
        });
    }
}

fn arithmetic_op(operator: BinaryOperator) -> Option<OpCode> {
    match operator {
        BinaryOperator::Plus => Some(OpCode::Add),
        BinaryOperator::Minus => Some(OpCode::Subtract),
        BinaryOperator::Star => Some(OpCode::Multiply),
        BinaryOperator::Slash => Some(OpCode::Divide),
        BinaryOperator::Percent => Some(OpCode::Remainder),
        _ => None,
    }
}

#[cfg(test)]
mod tests {
    use super::compile;
    use liurnia_frontend::parse;

    #[test]
    fn compiles_operands_before_their_operator() {
        let chunk = compile(&parse("print(1 + 2 * 3);").unwrap()).unwrap();
        assert_eq!(
            chunk.to_string(),
            "0000 Constant 1\n\
             0003 Constant 2\n\
             0006 Constant 3\n\
             0009 Multiply\n\
             0010 Add\n\
             0011 Print\n\
             0012 Return\n"
        );
    }

    #[test]
    fn reports_everything_that_cannot_run_yet() {
        let errors = compile(&parse("var a = 1;\nprint(a);\nprint(1 < 2);").unwrap()).unwrap_err();
        let errors: Vec<_> = errors
            .iter()
            .map(|error| (error.span.start.line, error.message.as_str()))
            .collect();
        assert_eq!(
            errors,
            vec![
                (1, "Variables cannot run yet"),
                (2, "Variables cannot run yet"),
                (3, "Comparisons cannot run yet"),
            ]
        );
    }
}
