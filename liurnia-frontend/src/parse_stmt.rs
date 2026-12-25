use crate::ast::{
    Expr, Method, Parameter, Program, Stmt, StructField, TypeAnnotation, UseStatement,
};
use crate::common::{expect_identifier, expect_string};
use crate::parser::Parser;
use crate::position::{Span, WithSpan};
use crate::token::TokenKind;

pub fn parse_program(parser: &mut Parser) -> Result<Program, ()> {
    let use_statements = parse_use_statements(parser)?;
    let statements = parse_declarations(parser)?;
    Ok(Program::Module(use_statements, statements))
}

fn parse_use_statements(parser: &mut Parser) -> Result<Vec<WithSpan<UseStatement>>, ()> {
    let mut use_statements = Vec::new();
    while parser.check(TokenKind::Use) {
        let begin_token = parser.expect(TokenKind::Use)?;
        let use_identifier = expect_identifier(parser)?;
        let _from_token = parser.expect(TokenKind::From)?;
        let from_string = expect_string(parser)?;
        let end_token = parser.expect(TokenKind::Semicolon)?;
        let use_stmt = Ok(WithSpan {
            value: UseStatement::Use(use_identifier, from_string),
            span: Span::union_span(begin_token.span, end_token.span),
        });
        use_statements.push(use_stmt?);
    }
    Ok(use_statements)
}

fn parse_declarations(parser: &mut Parser) -> Result<Vec<WithSpan<Stmt>>, ()> {
    let mut statements = Vec::new();
    while !parser.is_eof() {
        statements.push(parse_declaration(parser)?);
    }
    Ok(statements)
}

fn parse_declaration(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    match parser.peek() {
        TokenKind::Var => parse_var_declaration(parser),
        TokenKind::Fun => parse_fun_declaration(parser),
        TokenKind::Struct => parse_struct_declaration(parser),
        _ => parse_statement(parser),
    }
}

fn parse_expr(parser: &mut Parser) -> Result<WithSpan<Expr>, ()> {
    super::parse_expr::parse(parser)
}

fn parse_expr_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let expr = parse_expr(parser)?;
    let end_token = parser.expect(TokenKind::Semicolon)?;

    let span = Span::union_span(expr.span, end_token.span);
    Ok(WithSpan::new(
        Stmt::ExpressionStatement(Box::new(expr)),
        span,
    ))
}

fn parse_var_declaration(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::Var)?;
    let var_identifier = expect_identifier(parser)?;
    let mut type_annotation = None;
    if parser.optionally(TokenKind::Colon)? {
        type_annotation = Some(parse_type_annotation(parser)?);
    }
    let mut expr = None;
    if parser.optionally(TokenKind::Equal)? {
        expr = Some(parse_expr(parser)?);
    }
    let end_token = parser.expect(TokenKind::Semicolon)?;
    Ok(WithSpan {
        value: Stmt::Variable(var_identifier, type_annotation, expr.map(Box::new)),
        span: Span::union_span(begin_token.span, end_token.span),
    })
}

fn parse_struct_declaration(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::Struct)?;
    let struct_name = expect_identifier(parser)?;
    parser.expect(TokenKind::LeftBrace)?;
    let mut var_declarations: Vec<WithSpan<StructField>> = Vec::new();
    let mut methods = Vec::new();
    while !parser.check(TokenKind::RightBrace) {
        if parser.check(TokenKind::Fun) {
            methods.push(parse_function(parser)?);
            continue;
        }
        let var_identifier = expect_identifier(parser)?;
        let mut type_annotation = None;
        if parser.optionally(TokenKind::Colon)? {
            type_annotation = Some(parse_type_annotation(parser)?);
        }
        let mut expr = None;
        if parser.optionally(TokenKind::Equal)? {
            expr = Some(parse_expr(parser)?);
        }
        let end_token = parser.expect(TokenKind::Semicolon)?;

        var_declarations.push(WithSpan {
            value: StructField {
                name: var_identifier.clone(),
                annotation: type_annotation,
                value: expr.map(Box::new),
            },
            span: Span::union_span(var_identifier.span, end_token.span),
        });
    }
    let end_token = parser.expect(TokenKind::RightBrace)?;
    Ok(WithSpan {
        value: Stmt::Struct(struct_name, var_declarations, methods),
        span: Span::union_span(begin_token.span, end_token.span),
    })
}

fn parse_fun_declaration(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_span = parser.peek_token().span;
    let function = parse_function(parser)?;
    let span = Span::union_span(begin_span, function.body.span);
    let Method {
        name,
        parameters,
        returns,
        body,
    } = function;
    Ok(WithSpan::new(
        Stmt::Function(name, parameters, returns, body),
        span,
    ))
}

// Functions and methods are written the same way.
fn parse_function(parser: &mut Parser) -> Result<Method, ()> {
    parser.expect(TokenKind::Fun)?;
    let name = expect_identifier(parser)?;
    let parameters = parse_parameters(parser)?;
    let mut returns = None;
    if parser.optionally(TokenKind::Minus)? {
        parser.expect(TokenKind::Greater)?;
        returns = Some(parse_type_annotation(parser)?);
    }
    let body = Box::new(parse_statement(parser)?);
    Ok(Method {
        name,
        parameters,
        returns,
        body,
    })
}

fn parse_parameters(parser: &mut Parser) -> Result<WithSpan<Vec<Parameter>>, ()> {
    let mut parameters = Vec::new();
    let begin_token = parser.expect(TokenKind::LeftParen)?;
    while !parser.check(TokenKind::RightParen) {
        let ident = expect_identifier(parser)?;
        let type_annotation = if parser.optionally(TokenKind::Colon)? {
            Some(parse_type_annotation(parser)?)
        } else {
            None
        };
        let value = if parser.optionally(TokenKind::Equal)? {
            Some(parse_expr(parser)?)
        } else {
            None
        };
        parameters.push(Parameter {
            name: ident,
            annotation: type_annotation,
            value: value.map(Box::new),
        });
        if !parser.optionally(TokenKind::Comma)? {
            break;
        }
    }
    let end_token = parser.expect(TokenKind::RightParen)?;
    Ok(WithSpan {
        value: parameters,
        span: Span::union_span(begin_token.span, end_token.span),
    })
}

fn parse_type_annotation(parser: &mut Parser) -> Result<WithSpan<TypeAnnotation>, ()> {
    let type_annotation = match parser.peek() {
        TokenKind::Number => {
            let token = parser.advance();
            WithSpan {
                value: TypeAnnotation::Number,
                span: token.span,
            }
        }
        TokenKind::String => {
            let token = parser.advance();
            WithSpan {
                value: TypeAnnotation::String,
                span: token.span,
            }
        }
        TokenKind::Bool => {
            let token = parser.advance();
            WithSpan {
                value: TypeAnnotation::Bool,
                span: token.span,
            }
        }
        TokenKind::Any => {
            let token = parser.advance();
            WithSpan {
                value: TypeAnnotation::Any,
                span: token.span,
            }
        }
        _ => {
            let ident = expect_identifier(parser)?;
            WithSpan {
                value: TypeAnnotation::Identifier(ident.value),
                span: ident.span,
            }
        }
    };
    Ok(type_annotation)
}

fn parse_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    match parser.peek() {
        TokenKind::Print => parse_print_statement(parser),
        TokenKind::Return => parse_return_statement(parser),
        TokenKind::If => parse_if_statement(parser),
        TokenKind::While => parse_while_statement(parser),
        TokenKind::LeftBrace => parse_block_statement(parser),
        TokenKind::Use => {
            parser.error(
                "Unexpected `use statement`. Imports can only happen at the start of the file.",
                parser.peek_token().span,
            );
            Err(())
        }
        _ => parse_expr_statement(parser),
    }
}

fn parse_while_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::While)?;
    let condition = parse_expr(parser)?;
    let while_body = parse_statement(parser)?;
    let end_span = while_body.span;
    Ok(WithSpan::new(
        Stmt::WhileStatement(Box::new(condition), Box::new(while_body)),
        Span::union_span(begin_token.span, end_span),
    ))
}

fn parse_block_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::LeftBrace)?;
    let mut statements: Vec<WithSpan<Stmt>> = Vec::new();
    while !parser.check(TokenKind::RightBrace) {
        statements.push(parse_declaration(parser)?);
    }
    let end_token = parser.expect(TokenKind::RightBrace)?;
    Ok(WithSpan::new(
        Stmt::Block(statements),
        Span::union_span(begin_token.span, end_token.span),
    ))
}

fn parse_print_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::Print)?;
    parser.expect(TokenKind::LeftParen)?;
    let expr = parse_expr(parser)?;
    parser.expect(TokenKind::RightParen)?;
    let end_token = parser.expect(TokenKind::Semicolon)?;
    Ok(WithSpan::new(
        Stmt::PrintStatement(Box::new(expr)),
        Span::union_span(begin_token.span, end_token.span),
    ))
}

fn parse_return_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::Return)?;
    let mut expr = None;
    if !parser.check(TokenKind::Semicolon) {
        expr = Some(parse_expr(parser)?);
    }
    let end_token = parser.expect(TokenKind::Semicolon)?;
    Ok(WithSpan::new(
        Stmt::ReturnStatement(expr.map(Box::new)),
        Span::union_span(begin_token.span, end_token.span),
    ))
}

fn parse_if_statement(parser: &mut Parser) -> Result<WithSpan<Stmt>, ()> {
    let begin_token = parser.expect(TokenKind::If)?;
    let condition = parse_expr(parser)?;
    let if_body = parse_statement(parser)?;
    let mut end_span = if_body.span;
    let mut else_body: Option<WithSpan<Stmt>> = None;
    if parser.optionally(TokenKind::Else)? {
        let stmt = parse_statement(parser)?;
        end_span = stmt.span;
        else_body = Some(stmt);
    }
    Ok(WithSpan::new(
        Stmt::IfStatement(
            Box::new(condition),
            Box::new(if_body),
            else_body.map(Box::new),
        ),
        Span::union_span(begin_token.span, end_span),
    ))
}

#[cfg(test)]
mod tests {
    use crate::ast::{Expr, Program, Stmt, TypeAnnotation, UseStatement};
    use crate::parse_stmt::{parse_program, parse_return_statement, parse_use_statements};
    use crate::parser::Parser;
    use crate::position::{Span, WithSpan};
    use crate::tokenizer::tokenize_with_context;

    fn parse_one(code: &str) -> WithSpan<Stmt> {
        let tokens = tokenize_with_context(code);
        let mut parser = Parser::new(&tokens);
        let program = parse_program(&mut parser);
        let Ok(Program::Module(_, mut statements)) = program else {
            panic!("{:?}", parser.diagnostics());
        };
        assert_eq!(statements.len(), 1);
        statements.remove(0)
    }

    #[test]
    fn test_if_without_parentheses() {
        let stmt = parse_one("if a < b { c; } else d;");
        assert_eq!(stmt.span, Span::easy_span_create((1, 0), (1, 23)));
        let Stmt::IfStatement(condition, body, Some(else_body)) = stmt.value else {
            panic!("expected an if statement with an else");
        };
        assert!(matches!(condition.value, Expr::Binary(..)));
        assert!(matches!(body.value, Stmt::Block(_)));
        assert!(matches!(else_body.value, Stmt::ExpressionStatement(_)));
    }

    #[test]
    fn test_if_condition_takes_in_as_much_as_it_can() {
        // Starts with a parenthesis, but the condition is the whole comparison.
        let stmt = parse_one("if (a) < b { c; }");
        let Stmt::IfStatement(condition, _, None) = stmt.value else {
            panic!("expected an if statement");
        };
        assert!(matches!(condition.value, Expr::Binary(..)));
    }

    #[test]
    fn test_while_without_parentheses() {
        let Stmt::WhileStatement(condition, body) = parse_one("while a { b; }").value else {
            panic!("expected a while statement");
        };
        assert!(matches!(condition.value, Expr::Variable(_)));
        assert!(matches!(body.value, Stmt::Block(_)));
    }

    #[test]
    fn test_while_body_can_be_any_statement() {
        let Stmt::WhileStatement(condition, body) = parse_one("while (a) b;").value else {
            panic!("expected a while statement");
        };
        assert!(matches!(condition.value, Expr::Grouping(_)));
        assert!(matches!(body.value, Stmt::ExpressionStatement(_)));
    }

    #[test]
    fn test_function_body_can_be_any_statement() {
        let stmt = parse_one("fun one() -> number return 1;");
        assert_eq!(stmt.span, Span::easy_span_create((1, 0), (1, 29)));
        let Stmt::Function(_, _, Some(_), body) = stmt.value else {
            panic!("expected a function with a return type");
        };
        assert!(matches!(body.value, Stmt::ReturnStatement(Some(_))));

        let Stmt::Function(_, _, None, body) = parse_one("fun f() { a; b; }").value else {
            panic!("expected a function");
        };
        assert!(matches!(body.value, Stmt::Block(statements) if statements.len() == 2));
    }

    #[test]
    fn test_print() {
        let stmt = parse_one("print(1 + 2);");
        assert_eq!(stmt.span, Span::easy_span_create((1, 0), (1, 13)));
        let Stmt::PrintStatement(expr) = stmt.value else {
            panic!("expected a print statement");
        };
        assert!(matches!(expr.value, Expr::Binary(..)));
    }

    #[test]
    fn test_struct_fields_and_methods_can_be_mixed() {
        let source = "struct P { x; fun a() { b; } y = 1; fun c(d) -> bool return true; }";
        let Stmt::Struct(_, fields, methods) = parse_one(source).value else {
            panic!("expected a struct");
        };
        let fields: Vec<_> = fields.iter().map(|f| f.value.name.value.as_str()).collect();
        let methods: Vec<_> = methods.iter().map(|m| m.name.value.as_str()).collect();
        assert_eq!(fields, vec!["x", "y"]);
        assert_eq!(methods, vec!["a", "c"]);
    }

    #[test]
    fn test_any_type() {
        let Stmt::Variable(_, Some(annotation), None) = parse_one("var a: any;").value else {
            panic!("expected a variable with a type");
        };
        assert_eq!(annotation.value, TypeAnnotation::Any);
    }

    #[test]
    fn test_use_stmt() {
        let tokens = tokenize_with_context("use add from \"add.li\";");
        let mut parser = Parser::new(&tokens);
        match parse_use_statements(&mut parser) {
            Ok(use_statements) => {
                assert_eq!(
                    use_statements,
                    vec![WithSpan {
                        value: UseStatement::Use(
                            WithSpan {
                                value: "add".to_string(),
                                span: Span::easy_span_create((1, 4), (1, 7))
                            },
                            WithSpan {
                                value: "add.li".to_string(),
                                span: Span::easy_span_create((1, 13), (1, 21))
                            }
                        ),
                        span: Span::easy_span_create((1, 0), (1, 22))
                    }]
                );
            }
            Err(_err) => {
                println!("{:?}", parser.diagnostics().to_vec())
            }
        }
    }
    #[test]
    fn test_multiple_use_stmts() {
        let tokens = tokenize_with_context(
            "use add from \"add.li\";\nuse subtract from \"subtract.li\";\nfun abc() {}",
        );
        let mut parser = Parser::new(&tokens);
        assert_eq!(
            parse_use_statements(&mut parser),
            Ok(vec![
                WithSpan {
                    value: UseStatement::Use(
                        WithSpan {
                            value: "add".to_string(),
                            span: Span::easy_span_create((1, 4), (1, 7))
                        },
                        WithSpan {
                            value: "add.li".to_string(),
                            span: Span::easy_span_create((1, 13), (1, 21))
                        }
                    ),
                    span: Span::easy_span_create((1, 0), (1, 22))
                },
                WithSpan {
                    value: UseStatement::Use(
                        WithSpan {
                            value: "subtract".to_string(),
                            span: Span::easy_span_create((2, 4), (2, 12))
                        },
                        WithSpan {
                            value: "subtract.li".to_string(),
                            span: Span::easy_span_create((2, 18), (2, 31))
                        }
                    ),
                    span: Span::easy_span_create((2, 0), (2, 32))
                }
            ])
        );
    }

    #[test]
    fn test_return_stmt() {
        let tokens = tokenize_with_context("return true;");
        let mut parser = Parser::new(&tokens);
        let result = parse_return_statement(&mut parser);
        // println!("{:?}", parser.diagnostics().to_vec());
        assert_eq!(
            result,
            Ok(WithSpan {
                value: Stmt::ReturnStatement(Option::from(Box::from(WithSpan {
                    value: Expr::BooleanLiteral(true),
                    span: Span::easy_span_create((1, 7), (1, 11))
                }))),
                span: Span::easy_span_create((1, 0), (1, 12)),
            })
        )
    }
}
