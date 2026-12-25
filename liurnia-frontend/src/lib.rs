use crate::ast::Program;
use crate::parse_stmt::parse_program;
use crate::position::Diagnostic;
use crate::tokenizer::tokenize_with_context;

pub mod ast;
pub mod modules;
pub mod position;
pub mod type_check;
pub mod typed;

mod common;
mod parse_expr;
mod parse_stmt;
mod parser;
mod token;
mod tokenizer;

pub fn parse(code: &str) -> Result<Program, Vec<Diagnostic>> {
    let tokens = tokenize_with_context(code);
    let mut parser = parser::Parser::new(&tokens);
    let parsed_program = parse_program(&mut parser);
    match parsed_program {
        Ok(program) if parser.diagnostics().is_empty() => Ok(program),
        Ok(_) => Err(parser.diagnostics().to_vec()),
        Err(_) => Err(parser.diagnostics().to_vec()),
    }
}

/// Print the tokens and the syntax tree, to help debug the parser.
pub fn dump(code: &str) {
    println!("Tokens: {:#?}", tokenize_with_context(code));
    println!("Parsed Program: {:#?}", parse(code));
}
