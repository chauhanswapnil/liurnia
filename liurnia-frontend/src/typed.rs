//! The program after type checking. Every name is resolved to a variable, and
//! every place that needs a type check while the program runs is marked.

use crate::ast::{BinaryOperator, LogicalOperator, UnaryOperator};
use crate::position::Span;
use std::rc::Rc;

pub type VariableId = usize;
pub type StructId = usize;

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    /// Not known until the program runs.
    Any,
    Number,
    String,
    Bool,
    Nil,
    /// An instance of a struct, or nil.
    Struct(StructId),
    Function(Rc<Signature>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct Signature {
    pub parameters: Vec<Type>,
    /// How many arguments a call must give. The rest have default values.
    pub required: usize,
    pub returns: Type,
}

#[derive(Debug, Clone, PartialEq)]
pub struct StructInfo {
    pub name: String,
    pub fields: Vec<(String, Type)>,
    pub methods: Vec<MethodInfo>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct MethodInfo {
    pub name: String,
    /// Does not include `this`.
    pub signature: Rc<Signature>,
    /// If false, it can be called on the struct itself. Known once its body is checked.
    pub uses_this: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Variable {
    pub storage: Storage,
    /// True if a function declared inside the owning function uses it.
    pub captured: bool,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Storage {
    Global(usize),
    Local { function: usize },
}

#[derive(Debug)]
pub struct CheckedModule {
    pub file: String,
    pub body: Block,
}

#[derive(Debug)]
pub struct Block {
    pub variables: Vec<VariableId>,
    /// Created at the start of the block, so they can be used before their declaration.
    pub functions: Vec<(VariableId, Function)>,
    pub statements: Vec<Stmt>,
}

#[derive(Debug)]
pub struct Function {
    pub name: String,
    pub span: Span,
    /// The first parameter of a method is `this`.
    pub parameters: Vec<Parameter>,
    pub signature: Rc<Signature>,
    pub body: Box<Stmt>,
    /// True for a method that can only be called on a value.
    pub uses_this: bool,
    /// The methods, if this function creates a struct.
    pub methods: Vec<Function>,
}

#[derive(Debug)]
pub struct Parameter {
    pub variable: VariableId,
    pub default: Option<Expr>,
}

#[derive(Debug)]
pub enum Stmt {
    Variable(VariableId, Expr),
    Expression(Expr),
    Print(Expr),
    If(Expr, Box<Stmt>, Option<Box<Stmt>>),
    While(Expr, Box<Stmt>),
    Return(Option<Expr>),
    Block(Block),
}

#[derive(Debug)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

#[derive(Debug)]
pub enum ExprKind {
    Number(f64),
    String(String),
    Bool(bool),
    Nil,
    Variable(VariableId),
    Assign(VariableId, Box<Expr>),
    Unary(UnaryOperator, Box<Expr>),
    Binary(Box<Expr>, BinaryOperator, Box<Expr>),
    Logical(Box<Expr>, LogicalOperator, Box<Expr>),
    Call(Box<Expr>, Vec<Expr>),
    Get(Box<Expr>, String),
    Set(Box<Expr>, String, Box<Expr>),
    /// Create an instance from one value per field.
    New(StructId, Vec<Expr>),
    /// Stop the program unless the value has this type.
    Check(Type, Box<Expr>),
}

/// Describes the problem if a method that uses `this` is read from the struct itself.
pub fn needs_value(method: &str, name: &str) -> String {
    format!("{} uses \"this\", so it needs a {} value", method, name)
}

/// Describes the problem if a call gives the wrong number of arguments.
pub fn wrong_count(required: usize, most: usize, given: usize) -> Option<String> {
    if (required..=most).contains(&given) {
        return None;
    }
    let wanted = if required == most {
        most.to_string()
    } else {
        format!("{} to {}", required, most)
    };
    let noun = if wanted == "1" {
        "argument"
    } else {
        "arguments"
    };
    Some(format!("Expected {} {} got {}", wanted, noun, given))
}
