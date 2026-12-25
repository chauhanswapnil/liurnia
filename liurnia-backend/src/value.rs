use crate::chunk::{Bytecode, RuntimeType};
use std::cell::RefCell;
use std::rc::Rc;

pub type Cell = Rc<RefCell<Value>>;

#[derive(Debug, Clone)]
pub enum Value {
    /// A variable that has not been given a value yet. Programs never see it.
    Unset,
    /// Holds a variable that an inner function uses. It only appears in slots.
    Cell(Cell),
    Nil,
    Bool(bool),
    Number(f64),
    String(Rc<str>),
    Function(Rc<Closure>),
    /// A method and the instance it was read from, or None if that was the struct itself.
    Method(Option<Rc<Instance>>, Rc<Closure>),
    Instance(Rc<Instance>),
}

#[derive(Debug)]
pub struct Closure {
    pub function: usize,
    pub captured: Vec<Cell>,
    /// Only for a function that creates a struct.
    pub methods: Vec<Rc<Closure>>,
}

#[derive(Debug)]
pub struct Instance {
    pub id: u16,
    /// The function that created it, which has its methods.
    pub constructor: Rc<Closure>,
    pub fields: RefCell<Vec<Value>>,
}

// Dropping a long chain of instances one inside another would overflow the
// stack, so this empties them one at a time.
impl Drop for Instance {
    fn drop(&mut self) {
        let mut values = std::mem::take(self.fields.get_mut());
        while let Some(value) = values.pop() {
            if let Value::Instance(instance) = value {
                if let Some(mut instance) = Rc::into_inner(instance) {
                    values.append(instance.fields.get_mut());
                }
            }
        }
    }
}

impl Value {
    pub fn equals(&self, other: &Value) -> bool {
        match (self, other) {
            (Value::Nil, Value::Nil) => true,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Number(a), Value::Number(b)) => a == b,
            (Value::String(a), Value::String(b)) => a == b,
            (Value::Function(a), Value::Function(b)) => Rc::ptr_eq(a, b),
            (Value::Instance(a), Value::Instance(b)) => Rc::ptr_eq(a, b),
            (Value::Method(a, method), Value::Method(b, other)) => {
                a.as_ref().map(Rc::as_ptr) == b.as_ref().map(Rc::as_ptr)
                    && Rc::ptr_eq(method, other)
            }
            _ => false,
        }
    }

    pub fn has_type(&self, wanted: RuntimeType) -> bool {
        match (wanted, self) {
            (RuntimeType::Any, _)
            | (RuntimeType::Number, Value::Number(_))
            | (RuntimeType::String, Value::String(_))
            | (RuntimeType::Bool, Value::Bool(_))
            | (RuntimeType::Struct(_), Value::Nil) => true,
            (RuntimeType::Struct(id), Value::Instance(instance)) => instance.id == id,
            _ => false,
        }
    }

    pub fn type_name<'a>(&self, bytecode: &'a Bytecode) -> &'a str {
        match self {
            Value::Unset | Value::Cell(_) => "unset",
            Value::Nil => "nil",
            Value::Bool(_) => "bool",
            Value::Number(_) => "number",
            Value::String(_) => "string",
            Value::Function(_) | Value::Method(..) => "function",
            Value::Instance(instance) => &bytecode.structs[instance.id as usize].name,
        }
    }

    /// The text that `print` shows.
    pub fn show(&self, bytecode: &Bytecode) -> String {
        match self {
            Value::String(string) => string.to_string(),
            _ => self.show_nested(bytecode, 0),
        }
    }

    fn show_nested(&self, bytecode: &Bytecode, depth: usize) -> String {
        match self {
            Value::Unset | Value::Cell(_) => "unset".to_string(),
            Value::Nil => "nil".to_string(),
            Value::Bool(value) => value.to_string(),
            Value::Number(value) => value.to_string(),
            Value::String(value) => format!("\"{}\"", value),
            Value::Function(closure) | Value::Method(_, closure) => {
                format!("<fun {}>", bytecode.functions[closure.function].name)
            }
            Value::Instance(instance) => {
                let details = &bytecode.structs[instance.id as usize];
                if details.fields.is_empty() {
                    return format!("{} {{}}", details.name);
                }
                // A struct can contain itself, so stop after a few levels.
                if depth == 3 {
                    return format!("{} {{ ... }}", details.name);
                }
                let fields: Vec<_> = details
                    .fields
                    .iter()
                    .zip(instance.fields.borrow().iter())
                    .map(|((name, _), value)| {
                        format!("{}: {}", name, value.show_nested(bytecode, depth + 1))
                    })
                    .collect();
                format!("{} {{ {} }}", details.name, fields.join(", "))
            }
        }
    }
}
