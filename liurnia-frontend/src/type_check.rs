use crate::ast::{BinaryOperator, Expr, Program, Stmt, UnaryOperator};
use crate::position::{Diagnostic, WithSpan};
use std::fmt::Display;

#[derive(Debug, Clone, Copy, PartialEq)]
enum Type {
    Number,
    String,
    Bool,
    Nil,
}

impl Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Type::Number => "number",
            Type::String => "string",
            Type::Bool => "bool",
            Type::Nil => "nil",
        })
    }
}

/// Find type errors in a program. An empty result means none were found.
/// Only arithmetic is checked so far. The compiler rejects what is not covered yet.
pub fn check(program: &Program) -> Vec<Diagnostic> {
    let Program::Module(_, statements) = program;
    let mut checker = Checker::default();
    for statement in statements {
        if let Stmt::PrintStatement(expr) | Stmt::ExpressionStatement(expr) = &statement.value {
            checker.type_of(expr);
        }
    }
    checker.diagnostics
}

#[derive(Default)]
struct Checker {
    diagnostics: Vec<Diagnostic>,
}

impl Checker {
    // None means the type is not known, so nothing is reported about it.
    fn type_of(&mut self, expr: &WithSpan<Expr>) -> Option<Type> {
        match &expr.value {
            Expr::NumberLiteral(_) => Some(Type::Number),
            Expr::StringLiteral(_) => Some(Type::String),
            Expr::BooleanLiteral(_) => Some(Type::Bool),
            Expr::NilLiteral => Some(Type::Nil),
            Expr::Grouping(inner) => self.type_of(inner),
            Expr::Unary(operator, operand) => {
                let operand_type = self.type_of(operand);
                match operator.value {
                    UnaryOperator::Minus => {
                        self.expect_number(operand, operand_type);
                        Some(Type::Number)
                    }
                    UnaryOperator::Bang => None,
                }
            }
            Expr::Binary(left, operator, right) => {
                let left_type = self.type_of(left);
                let right_type = self.type_of(right);
                match operator.value {
                    // The language does not say yet whether "+" joins strings.
                    BinaryOperator::Plus
                        if left_type == Some(Type::String) && right_type == Some(Type::String) =>
                    {
                        None
                    }
                    BinaryOperator::Plus
                    | BinaryOperator::Minus
                    | BinaryOperator::Star
                    | BinaryOperator::Slash
                    | BinaryOperator::Percent => {
                        self.expect_number(left, left_type);
                        self.expect_number(right, right_type);
                        Some(Type::Number)
                    }
                    _ => None,
                }
            }
            _ => None,
        }
    }

    fn expect_number(&mut self, expr: &WithSpan<Expr>, found: Option<Type>) {
        if let Some(found) = found.filter(|found| *found != Type::Number) {
            self.diagnostics.push(Diagnostic {
                span: expr.span,
                message: format!("Expected {} got {}", Type::Number, found),
            });
        }
    }
}

#[cfg(test)]
mod tests {
    use super::check;
    use crate::parse;
    use crate::position::Span;

    fn errors(code: &str) -> Vec<(Span, String)> {
        check(&parse(code).unwrap())
            .into_iter()
            .map(|diagnostic| (diagnostic.span, diagnostic.message))
            .collect()
    }

    #[test]
    fn test_number_arithmetic_is_valid() {
        assert_eq!(errors("print(1 + 2 * -(3 - 4) / 5 % 6); 1 + 1;"), vec![]);
    }

    #[test]
    fn test_reports_every_wrong_operand() {
        assert_eq!(
            errors("print(true + 1);\n-\"a\" * nil;"),
            vec![
                (
                    Span::easy_span_create((1, 6), (1, 10)),
                    "Expected number got bool".to_string()
                ),
                (
                    Span::easy_span_create((2, 1), (2, 4)),
                    "Expected number got string".to_string()
                ),
                (
                    Span::easy_span_create((2, 7), (2, 10)),
                    "Expected number got nil".to_string()
                ),
            ]
        );
    }

    #[test]
    fn test_unknown_types_are_not_errors() {
        assert_eq!(errors("print(a + 1);"), vec![]);
    }
}
