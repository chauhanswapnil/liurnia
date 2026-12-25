use crate::ast::{self, BinaryOperator, Identifier, Program, TypeAnnotation, UnaryOperator};
use crate::modules::Module;
use crate::position::{Diagnostic, SourceError, Span, WithSpan};
use crate::typed::*;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

type Names = HashMap<String, Symbol>;

#[derive(Debug, Clone)]
enum Symbol {
    Variable(VariableId, Type),
    // Functions and struct names keep their first value, so calls to them can be checked.
    Function(VariableId, Rc<Signature>),
    Struct(VariableId, StructId, Rc<Signature>),
}

#[derive(Debug, Clone, Default)]
struct Scope {
    names: Names,
    variables: Vec<VariableId>,
}

#[derive(Debug, Clone)]
struct FunctionContext {
    id: usize,
    returns: Type,
}

/// Resolves names and finds type errors. It remembers earlier modules, so REPL
/// lines can be checked one at a time.
#[derive(Debug, Clone, Default)]
pub struct Checker {
    variables: Vec<Variable>,
    structs: Vec<StructInfo>,
    global_count: usize,
    function_count: usize,
    modules: Vec<Names>,
    interactive_names: Names,
    // State for the module being checked.
    interactive: bool,
    scopes: Vec<Scope>,
    functions: Vec<FunctionContext>,
    /// The `this` variable of each method that uses it.
    used_this: HashSet<VariableId>,
    /// Functions read from a struct itself, which must not use `this`.
    struct_calls: Vec<(StructId, usize, Span)>,
    diagnostics: Vec<Diagnostic>,
}

impl Checker {
    pub fn variable(&self, id: VariableId) -> &Variable {
        &self.variables[id]
    }

    pub fn structs(&self) -> &[StructInfo] {
        &self.structs
    }

    pub fn global_count(&self) -> usize {
        self.global_count
    }

    /// Check modules in the order that the loader gives them.
    pub fn check(&mut self, modules: &[Module]) -> Result<Vec<CheckedModule>, Vec<SourceError>> {
        let mut checked = Vec::new();
        let mut errors = Vec::new();
        for module in modules {
            checked.push(self.module(module));
            errors.extend(
                self.diagnostics
                    .drain(..)
                    .map(|diagnostic| SourceError::new(&module.file, diagnostic)),
            );
        }
        if errors.is_empty() {
            Ok(checked)
        } else {
            Err(errors)
        }
    }

    fn module(&mut self, module: &Module) -> CheckedModule {
        let Program::Module(use_statements, statements) = &module.program;
        self.interactive = module.interactive;
        let names = if module.interactive {
            self.interactive_names.clone()
        } else {
            Names::new()
        };
        self.scopes.push(Scope {
            names,
            variables: Vec::new(),
        });
        for (use_statement, index) in use_statements.iter().zip(&module.imports) {
            let ast::UseStatement::Use(name, path) = &use_statement.value;
            match self.modules[*index].get(&name.value).cloned() {
                Some(symbol) => self.declare(name, symbol),
                None => self.error(format!("{} has no {}", path.value, name.value), name.span),
            }
        }
        let body = self.block(statements);
        // Every method body is checked by now, so it is known which ones use `this`.
        for (id, index, span) in std::mem::take(&mut self.struct_calls) {
            let details = &self.structs[id];
            let method = &details.methods[index];
            if method.uses_this {
                let message = needs_value(&method.name, &details.name);
                self.error(message, span);
            }
        }
        if module.interactive {
            self.interactive_names = body.1.clone();
        }
        self.modules.push(body.1);
        CheckedModule {
            file: module.file.clone(),
            body: body.0,
        }
    }

    /// Check the statements of the innermost scope, then leave it.
    fn block(&mut self, statements: &[WithSpan<ast::Stmt>]) -> (Block, Names) {
        // Names of structs and functions come first, so they can refer to each other.
        let mut structs = Vec::new();
        for statement in statements {
            if let ast::Stmt::Struct(name, fields, methods) = &statement.value {
                let id = self.structs.len();
                self.structs.push(StructInfo {
                    name: name.value.clone(),
                    fields: Vec::new(),
                    methods: Vec::new(),
                });
                let variable = self.new_variable();
                let signature = Rc::new(Signature {
                    parameters: Vec::new(),
                    required: 0,
                    returns: Type::Struct(id),
                });
                self.declare(name, Symbol::Struct(variable, id, signature));
                structs.push((name, fields, methods, variable, id));
            }
        }
        let mut constructors = Vec::new();
        for (name, fields, methods, variable, id) in structs {
            let signature = self.struct_signature(id, fields);
            self.scope().names.insert(
                name.value.clone(),
                Symbol::Struct(variable, id, signature.clone()),
            );
            for method in methods {
                if self.structs[id].has_member(&method.name.value) {
                    let message = format!("{} is already defined", method.name.value);
                    self.error(message, method.name.span);
                }
                let signature = self.function_signature(&method.parameters.value, &method.returns);
                self.structs[id].methods.push(MethodInfo {
                    name: method.name.value.clone(),
                    signature,
                    uses_this: false,
                });
            }
            constructors.push((name, fields, methods, variable, id, signature));
        }
        let mut functions = Vec::new();
        for statement in statements {
            if let ast::Stmt::Function(name, parameters, returns, body) = &statement.value {
                let signature = self.function_signature(&parameters.value, returns);
                let variable = self.new_variable();
                self.declare(name, Symbol::Function(variable, signature.clone()));
                functions.push((name, &parameters.value, body, variable, signature));
            }
        }

        let statements = statements
            .iter()
            .filter(|statement| {
                !matches!(
                    statement.value,
                    ast::Stmt::Struct(..) | ast::Stmt::Function(..)
                )
            })
            .map(|statement| self.statement(statement))
            .collect();

        // Function bodies come last, so they can use every variable of the block.
        let mut checked = Vec::new();
        for (name, fields, methods, variable, id, signature) in constructors {
            let parameters: Vec<_> = fields
                .iter()
                .map(|field| (&field.value.name, field.value.value.as_deref()))
                .collect();
            let mut function = self.function(name, &parameters, signature, |_, variables| {
                let values = variables
                    .iter()
                    .map(|variable| expr(ExprKind::Variable(*variable), name.span))
                    .collect();
                Stmt::Return(Some(expr(ExprKind::New(id, values), name.span)))
            });
            for (index, method) in methods.iter().enumerate() {
                let signature = self.structs[id].methods[index].signature.clone();
                let method = self.method(id, method, &signature);
                self.structs[id].methods[index].uses_this = method.uses_this;
                function.methods.push(method);
            }
            checked.push((variable, function));
        }
        for (name, parameters, body, variable, signature) in functions {
            let parameters: Vec<_> = parameters
                .iter()
                .map(|parameter| (&parameter.name, parameter.value.as_deref()))
                .collect();
            let function = self.declared_function(name, &parameters, signature, body);
            checked.push((variable, function));
        }

        let scope = self.scopes.pop().expect("the caller opened a scope");
        let block = Block {
            variables: scope.variables,
            functions: checked,
            statements,
        };
        (block, scope.names)
    }

    fn struct_signature(
        &mut self,
        id: StructId,
        fields: &[WithSpan<ast::StructField>],
    ) -> Rc<Signature> {
        let mut parameters = Vec::new();
        let mut required = 0;
        for (index, field) in fields.iter().enumerate() {
            let field = &field.value;
            let field_type = self.declared_type(&field.annotation, field.value.as_deref());
            self.structs[id]
                .fields
                .push((field.name.value.clone(), field_type.clone()));
            parameters.push(field_type);
            if field.value.is_none() {
                required = index + 1;
            }
        }
        Rc::new(Signature {
            parameters,
            required,
            returns: Type::Struct(id),
        })
    }

    fn function_signature(
        &mut self,
        parameters: &[ast::Parameter],
        returns: &Option<WithSpan<TypeAnnotation>>,
    ) -> Rc<Signature> {
        Rc::new(Signature {
            parameters: parameters
                .iter()
                .map(|parameter| {
                    self.declared_type(&parameter.annotation, parameter.value.as_deref())
                })
                .collect(),
            required: parameters
                .iter()
                .rposition(|parameter| parameter.value.is_none())
                .map_or(0, |last| last + 1),
            returns: self.declared_type(returns, None),
        })
    }

    /// A method is a function that gets the struct as its first parameter.
    fn method(&mut self, id: StructId, method: &ast::Method, signature: &Signature) -> Function {
        let this = WithSpan::new("this".to_string(), method.name.span);
        let mut parameters = vec![(&this, None)];
        for parameter in &method.parameters.value {
            parameters.push((&parameter.name, parameter.value.as_deref()));
        }
        let mut types = vec![Type::Struct(id)];
        types.extend(signature.parameters.iter().cloned());
        let signature = Rc::new(Signature {
            parameters: types,
            required: signature.required + 1,
            returns: signature.returns.clone(),
        });
        let mut function =
            self.declared_function(&method.name, &parameters, signature, &method.body);
        function.uses_this = self.used_this.contains(&function.parameters[0].variable);
        function
    }

    fn declared_function(
        &mut self,
        name: &WithSpan<Identifier>,
        parameters: &[(&WithSpan<Identifier>, Option<&WithSpan<ast::Expr>>)],
        signature: Rc<Signature>,
        body: &WithSpan<ast::Stmt>,
    ) -> Function {
        let function = self.function(name, parameters, signature.clone(), |checker, _| {
            checker.statement(body)
        });
        if signature.returns != Type::Any && !always_returns(&function.body) {
            let returns = self.type_name(&signature.returns);
            self.error(
                format!("{} must return {} on every path", name.value, returns),
                name.span,
            );
        }
        function
    }

    fn function(
        &mut self,
        name: &WithSpan<Identifier>,
        parameters: &[(&WithSpan<Identifier>, Option<&WithSpan<ast::Expr>>)],
        signature: Rc<Signature>,
        body: impl FnOnce(&mut Self, &[VariableId]) -> Stmt,
    ) -> Function {
        self.function_count += 1;
        self.functions.push(FunctionContext {
            id: self.function_count,
            returns: signature.returns.clone(),
        });
        self.scopes.push(Scope::default());
        let mut checked = Vec::new();
        let mut variables = Vec::new();
        for ((name, default), parameter_type) in parameters.iter().zip(&signature.parameters) {
            // A default value can use the parameters before it.
            let default = default.map(|default| self.expect(default, parameter_type));
            let variable = self.new_variable();
            self.declare(name, Symbol::Variable(variable, parameter_type.clone()));
            variables.push(variable);
            checked.push(Parameter { variable, default });
        }
        let body = Box::new(body(self, &variables));
        self.scopes.pop();
        self.functions.pop();
        Function {
            name: name.value.clone(),
            span: name.span,
            parameters: checked,
            signature,
            body,
            uses_this: false,
            methods: Vec::new(),
        }
    }

    fn statement(&mut self, statement: &WithSpan<ast::Stmt>) -> Stmt {
        match &statement.value {
            ast::Stmt::Variable(name, annotation, value) => {
                let (value, variable_type) = match (annotation, value) {
                    (Some(annotation), Some(value)) => {
                        let wanted = self.resolve(annotation);
                        (self.expect(value, &wanted), wanted)
                    }
                    (None, Some(value)) => {
                        let (value, found) = self.expression(value);
                        let variable_type = match found {
                            Type::Nil | Type::Function(_) => Type::Any,
                            found => found,
                        };
                        (value, variable_type)
                    }
                    (annotation, None) => {
                        let variable_type = self.declared_type(annotation, None);
                        let value = match variable_type {
                            Type::Number => ExprKind::Number(0.0),
                            Type::String => ExprKind::String(String::new()),
                            Type::Bool => ExprKind::Bool(false),
                            _ => ExprKind::Nil,
                        };
                        (expr(value, name.span), variable_type)
                    }
                };
                let variable = self.new_variable();
                self.declare(name, Symbol::Variable(variable, variable_type));
                Stmt::Variable(variable, value)
            }
            ast::Stmt::ExpressionStatement(value) => Stmt::Expression(self.expression(value).0),
            ast::Stmt::PrintStatement(value) => Stmt::Print(self.expression(value).0),
            ast::Stmt::IfStatement(condition, then_body, else_body) => Stmt::If(
                self.expect(condition, &Type::Bool),
                Box::new(self.statement(then_body)),
                else_body
                    .as_ref()
                    .map(|else_body| Box::new(self.statement(else_body))),
            ),
            ast::Stmt::WhileStatement(condition, body) => Stmt::While(
                self.expect(condition, &Type::Bool),
                Box::new(self.statement(body)),
            ),
            ast::Stmt::ReturnStatement(value) => self.return_statement(value, statement.span),
            ast::Stmt::Block(statements) => {
                self.scopes.push(Scope::default());
                Stmt::Block(self.block(statements).0)
            }
            ast::Stmt::Function(..) | ast::Stmt::Struct(..) => {
                unreachable!("the parser only allows declarations in a block, which handles them")
            }
        }
    }

    fn return_statement(&mut self, value: &Option<Box<WithSpan<ast::Expr>>>, span: Span) -> Stmt {
        let Some(function) = self.functions.last() else {
            self.error("Only a function can return".to_string(), span);
            return Stmt::Return(None);
        };
        let returns = function.returns.clone();
        match value {
            Some(value) => Stmt::Return(Some(self.expect(value, &returns))),
            None => {
                let nil = (expr(ExprKind::Nil, span), Type::Nil);
                self.convert(nil, &returns);
                Stmt::Return(None)
            }
        }
    }

    fn expression(&mut self, source: &WithSpan<ast::Expr>) -> (Expr, Type) {
        let (kind, found) = match &source.value {
            ast::Expr::NumberLiteral(value) => (ExprKind::Number(*value), Type::Number),
            ast::Expr::StringLiteral(value) => (ExprKind::String(value.clone()), Type::String),
            ast::Expr::BooleanLiteral(value) => (ExprKind::Bool(*value), Type::Bool),
            ast::Expr::NilLiteral => (ExprKind::Nil, Type::Nil),
            ast::Expr::This => {
                let name = "this".to_string();
                if self.scopes.iter().any(|s| s.names.contains_key(&name)) {
                    let this = ast::Expr::Variable(WithSpan::new(name, source.span));
                    let this = self.expression(&WithSpan::new(this, source.span));
                    if let ExprKind::Variable(variable) = this.0.kind {
                        self.used_this.insert(variable);
                    }
                    return this;
                }
                self.error("\"this\" only works in a method".to_string(), source.span);
                (ExprKind::Nil, Type::Any)
            }
            ast::Expr::Grouping(inner) => return self.expression(inner),
            ast::Expr::Unary(operator, operand) => {
                let wanted = match operator.value {
                    UnaryOperator::Minus => Type::Number,
                    UnaryOperator::Bang => Type::Bool,
                };
                let operand = self.expect(operand, &wanted);
                (ExprKind::Unary(operator.value, Box::new(operand)), wanted)
            }
            ast::Expr::Binary(left, operator, right) => self.binary(left, operator.value, right),
            ast::Expr::Logical(left, operator, right) => {
                let left = self.expect(left, &Type::Bool);
                let right = self.expect(right, &Type::Bool);
                (
                    ExprKind::Logical(Box::new(left), operator.value, Box::new(right)),
                    Type::Bool,
                )
            }
            ast::Expr::Variable(name) => match self.find(name) {
                Some(Symbol::Variable(variable, found)) => (ExprKind::Variable(variable), found),
                Some(
                    Symbol::Function(variable, signature) | Symbol::Struct(variable, _, signature),
                ) => (ExprKind::Variable(variable), Type::Function(signature)),
                None => (ExprKind::Nil, Type::Any),
            },
            ast::Expr::Assignment(name, value) => match self.find(name) {
                Some(Symbol::Variable(variable, wanted)) => {
                    let value = self.expect(value, &wanted);
                    (ExprKind::Assign(variable, Box::new(value)), wanted)
                }
                symbol => {
                    if symbol.is_some() {
                        self.error(cannot_replace(&name.value), name.span);
                    }
                    self.expression(value);
                    (ExprKind::Nil, Type::Any)
                }
            },
            ast::Expr::Call(callee, arguments) => self.call(callee, arguments, source.span),
            ast::Expr::Get(object, name) => {
                let struct_id = self.named_struct(object);
                let object = self.expression(object);
                if let Some(id) = struct_id {
                    let found = self.struct_function(id, name);
                    let kind = ExprKind::Get(Box::new(object.0), name.value.clone());
                    return (expr(kind, source.span), found);
                }
                let found = match self.method_signature(&object.1, &name.value) {
                    Some(signature) => Type::Function(signature),
                    None => self.field(&object.1, name),
                };
                (ExprKind::Get(Box::new(object.0), name.value.clone()), found)
            }
            ast::Expr::Set(object, name, value) => {
                let is_struct = self.named_struct(object).is_some();
                let object = self.expression(object);
                let is_method = self.method_signature(&object.1, &name.value).is_some();
                let wanted = if is_struct || is_method {
                    self.error(cannot_replace(&name.value), name.span);
                    Type::Any
                } else {
                    self.field(&object.1, name)
                };
                let value = self.expect(value, &wanted);
                (
                    ExprKind::Set(Box::new(object.0), name.value.clone(), Box::new(value)),
                    wanted,
                )
            }
        };
        (expr(kind, source.span), found)
    }

    fn binary(
        &mut self,
        left: &WithSpan<ast::Expr>,
        operator: BinaryOperator,
        right: &WithSpan<ast::Expr>,
    ) -> (ExprKind, Type) {
        let left = self.expression(left);
        let right = self.expression(right);
        let (operands, result) = match operator {
            BinaryOperator::EqualEqual | BinaryOperator::BangEqual => {
                if !can_hold(&left.1, &right.1) && !can_hold(&right.1, &left.1) {
                    let message = format!(
                        "Cannot compare {} with {}",
                        self.type_name(&left.1),
                        self.type_name(&right.1)
                    );
                    self.error(message, Span::union_span(left.0.span, right.0.span));
                }
                (Type::Any, Type::Bool)
            }
            BinaryOperator::Plus => match (&left.1, &right.1) {
                (Type::Any, Type::Any) => (Type::Any, Type::Any),
                (Type::String, _) | (Type::Any, Type::String) => (Type::String, Type::String),
                _ => (Type::Number, Type::Number),
            },
            BinaryOperator::Minus
            | BinaryOperator::Star
            | BinaryOperator::Slash
            | BinaryOperator::Percent => (Type::Number, Type::Number),
            BinaryOperator::Less
            | BinaryOperator::LessEqual
            | BinaryOperator::Greater
            | BinaryOperator::GreaterEqual => (Type::Number, Type::Bool),
        };
        let left = self.convert(left, &operands);
        let right = self.convert(right, &operands);
        (
            ExprKind::Binary(Box::new(left), operator, Box::new(right)),
            result,
        )
    }

    fn call(
        &mut self,
        callee: &WithSpan<ast::Expr>,
        arguments: &[WithSpan<ast::Expr>],
        span: Span,
    ) -> (ExprKind, Type) {
        let (callee, callee_type) = self.expression(callee);
        let arguments: Vec<_> = arguments
            .iter()
            .map(|argument| self.expression(argument))
            .collect();
        let returns = match &callee_type {
            Type::Function(signature) => {
                let most = signature.parameters.len();
                if let Some(message) = wrong_count(signature.required, most, arguments.len()) {
                    self.error(message, span);
                }
                // The VM checks arguments on every call, so no check is added here.
                for ((argument, found), wanted) in arguments.iter().zip(&signature.parameters) {
                    self.compare(found, wanted, argument.span);
                }
                signature.returns.clone()
            }
            Type::Any => Type::Any,
            other => {
                self.error(
                    format!("{} cannot be called", self.type_name(other)),
                    callee.span,
                );
                Type::Any
            }
        };
        let arguments = arguments.into_iter().map(|argument| argument.0).collect();
        (ExprKind::Call(Box::new(callee), arguments), returns)
    }

    /// The type of a field, or Any if it is not known or does not exist.
    fn field(&mut self, object: &Type, name: &WithSpan<Identifier>) -> Type {
        let field_type = match object {
            Type::Any => Some(Type::Any),
            Type::Struct(id) => self.field_type(*id, &name.value),
            _ => None,
        };
        field_type.unwrap_or_else(|| {
            self.error(
                format!("{} has no field {}", self.type_name(object), name.value),
                name.span,
            );
            Type::Any
        })
    }

    fn method_signature(&self, object: &Type, name: &str) -> Option<Rc<Signature>> {
        let Type::Struct(id) = object else {
            return None;
        };
        // A method with the name of a field is an error, and the field is used.
        if self.field_type(*id, name).is_some() {
            return None;
        }
        let mut methods = self.structs[*id].methods.iter();
        let method = methods.find(|method| method.name == name)?;
        Some(method.signature.clone())
    }

    /// The struct, if the expression is the name of one and not a value.
    fn named_struct(&self, source: &WithSpan<ast::Expr>) -> Option<StructId> {
        match &source.value {
            ast::Expr::Grouping(inner) => self.named_struct(inner),
            ast::Expr::Variable(name) => match self.symbol(&name.value) {
                Some(Symbol::Struct(_, id, _)) => Some(*id),
                _ => None,
            },
            _ => None,
        }
    }

    /// The type of a function read from the struct itself, as in Point.origin.
    fn struct_function(&mut self, id: StructId, name: &WithSpan<Identifier>) -> Type {
        let details = &self.structs[id];
        let index = details.methods.iter().position(|m| m.name == name.value);
        match index {
            Some(index) => {
                self.struct_calls.push((id, index, name.span));
                Type::Function(details.methods[index].signature.clone())
            }
            None => {
                let message = format!("{} has no function {}", details.name, name.value);
                self.error(message, name.span);
                Type::Any
            }
        }
    }

    fn field_type(&self, id: StructId, name: &str) -> Option<Type> {
        self.structs[id]
            .fields
            .iter()
            .find(|(field, _)| field == name)
            .map(|(_, field_type)| field_type.clone())
    }

    fn expect(&mut self, source: &WithSpan<ast::Expr>, wanted: &Type) -> Expr {
        let found = self.expression(source);
        self.convert(found, wanted)
    }

    /// Report a value of the wrong type. If the type is not known yet, check it at run time.
    fn convert(&mut self, (value, found): (Expr, Type), wanted: &Type) -> Expr {
        self.compare(&found, wanted, value.span);
        if found == Type::Any && *wanted != Type::Any {
            let span = value.span;
            expr(ExprKind::Check(wanted.clone(), Box::new(value)), span)
        } else {
            value
        }
    }

    fn compare(&mut self, found: &Type, wanted: &Type, span: Span) {
        if !can_hold(wanted, found) {
            let message = format!(
                "Expected {} got {}",
                self.type_name(wanted),
                self.type_name(found)
            );
            self.error(message, span);
        }
    }

    /// The type of a parameter or field. Without an annotation, a literal default gives it.
    fn declared_type(
        &mut self,
        annotation: &Option<WithSpan<TypeAnnotation>>,
        default: Option<&WithSpan<ast::Expr>>,
    ) -> Type {
        match (annotation, default.map(|default| &default.value)) {
            (Some(annotation), _) => self.resolve(annotation),
            (None, Some(ast::Expr::NumberLiteral(_))) => Type::Number,
            (None, Some(ast::Expr::StringLiteral(_))) => Type::String,
            (None, Some(ast::Expr::BooleanLiteral(_))) => Type::Bool,
            _ => Type::Any,
        }
    }

    fn resolve(&mut self, annotation: &WithSpan<TypeAnnotation>) -> Type {
        match &annotation.value {
            TypeAnnotation::Number => Type::Number,
            TypeAnnotation::String => Type::String,
            TypeAnnotation::Bool => Type::Bool,
            TypeAnnotation::Any => Type::Any,
            TypeAnnotation::Identifier(name) => {
                if let Some(Symbol::Struct(_, id, _)) = self.symbol(name) {
                    return Type::Struct(*id);
                }
                self.error(format!("{} is not a type", name), annotation.span);
                Type::Any
            }
        }
    }

    fn symbol(&self, name: &str) -> Option<&Symbol> {
        let mut scopes = self.scopes.iter().rev();
        scopes.find_map(|scope| scope.names.get(name))
    }

    fn find(&mut self, name: &WithSpan<Identifier>) -> Option<Symbol> {
        let symbol = self.symbol(&name.value).cloned();
        match &symbol {
            Some(Symbol::Variable(id, _) | Symbol::Function(id, _) | Symbol::Struct(id, _, _)) => {
                let current = self.current_function();
                let variable = &mut self.variables[*id];
                if let Storage::Local { function } = variable.storage {
                    variable.captured |= function != current;
                }
            }
            None => self.error(format!("{} is not defined", name.value), name.span),
        }
        symbol
    }

    fn declare(&mut self, name: &WithSpan<Identifier>, symbol: Symbol) {
        // The REPL lets a later line replace a name.
        let can_replace = self.interactive && self.scopes.len() == 1;
        let previous = self.scope().names.insert(name.value.clone(), symbol);
        if previous.is_some() && !can_replace {
            self.error(format!("{} is already defined", name.value), name.span);
        }
    }

    fn new_variable(&mut self) -> VariableId {
        let storage = if self.scopes.len() == 1 {
            self.global_count += 1;
            Storage::Global(self.global_count - 1)
        } else {
            Storage::Local {
                function: self.current_function(),
            }
        };
        let id = self.variables.len();
        self.variables.push(Variable {
            storage,
            captured: false,
        });
        self.scope().variables.push(id);
        id
    }

    // Zero is the code outside any function.
    fn current_function(&self) -> usize {
        self.functions.last().map_or(0, |function| function.id)
    }

    fn scope(&mut self) -> &mut Scope {
        self.scopes.last_mut().expect("a module opens a scope")
    }

    fn type_name(&self, found: &Type) -> String {
        match found {
            Type::Any => "any",
            Type::Number => "number",
            Type::String => "string",
            Type::Bool => "bool",
            Type::Nil => "nil",
            Type::Struct(id) => &self.structs[*id].name,
            Type::Function(_) => "function",
        }
        .to_string()
    }

    fn error(&mut self, message: String, span: Span) {
        self.diagnostics.push(Diagnostic { span, message });
    }
}

impl StructInfo {
    fn has_member(&self, name: &str) -> bool {
        self.fields.iter().any(|(field, _)| field == name)
            || self.methods.iter().any(|method| method.name == name)
    }
}

fn cannot_replace(name: &str) -> String {
    format!("{} cannot be given a new value", name)
}

fn expr(kind: ExprKind, span: Span) -> Expr {
    Expr { kind, span }
}

fn can_hold(wanted: &Type, found: &Type) -> bool {
    match (wanted, found) {
        (Type::Any, _) | (_, Type::Any) | (Type::Struct(_), Type::Nil) => true,
        _ => wanted == found,
    }
}

fn always_returns(statement: &Stmt) -> bool {
    match statement {
        Stmt::Return(_) => true,
        Stmt::Block(block) => block.statements.iter().any(always_returns),
        Stmt::If(_, then_body, Some(else_body)) => {
            always_returns(then_body) && always_returns(else_body)
        }
        _ => false,
    }
}

#[cfg(test)]
mod tests {
    use super::Checker;
    use crate::modules::Loader;

    fn errors(source: &str) -> Vec<String> {
        let modules = Loader::default().load_file("test.li", source).unwrap();
        match Checker::default().check(&modules) {
            Ok(_) => Vec::new(),
            Err(errors) => errors
                .iter()
                .map(|error| error.to_string().replace("test.li:", ""))
                .collect(),
        }
    }

    #[test]
    fn accepts_a_valid_program() {
        let source = "
            struct Point { x: number; y = 2; next: Point = nil; }
            fun add(a, b: number = 1) -> number { return a + b; }
            var p: Point = Point(1);
            var name = \"a\" + \"b\";
            var x: number;
            while x < 3 and !(name == \"c\") { x = x + p.x; }
            p.next = Point(add(1), 2, nil);
            if p.next != nil print(p.next.y); else print(name);
        ";
        assert_eq!(errors(source), Vec::<String>::new());
    }

    #[test]
    fn reports_every_wrong_operand() {
        assert_eq!(
            errors("print(true + 1);\n-\"a\" * nil;\n\"a\" + 1;\n1 < \"b\";"),
            vec![
                "1:7: error: Expected number got bool",
                "2:2: error: Expected number got string",
                "2:8: error: Expected number got nil",
                "3:7: error: Expected string got number",
                "4:5: error: Expected number got string",
            ]
        );
        assert_eq!(
            errors("1 == \"a\";"),
            vec!["1:1: error: Cannot compare number with string"]
        );
    }

    #[test]
    fn checks_variables() {
        assert_eq!(
            errors("var a: number = \"hi\";\nvar b = 1;\nb = true;\nc;\nvar b = 2;\nif b {}"),
            vec![
                "1:17: error: Expected number got string",
                "3:5: error: Expected number got bool",
                "4:1: error: c is not defined",
                "5:5: error: b is already defined",
                "6:4: error: Expected bool got number",
            ]
        );
    }

    #[test]
    fn checks_functions() {
        assert_eq!(
            errors(
                "fun f(a: number, b = 1) -> number { if a > b return 1; }\n\
                 f();\nf(1, 2, 3);\nf(\"a\");\nf = 1;\n1();\nreturn 1;\n\
                 fun g() -> string return 1;\nfun h() -> number return;"
            ),
            vec![
                "2:1: error: Expected 1 to 2 arguments got 0",
                "3:1: error: Expected 1 to 2 arguments got 3",
                "4:3: error: Expected number got string",
                "5:1: error: f cannot be given a new value",
                "6:1: error: number cannot be called",
                "7:1: error: Only a function can return",
                "1:5: error: f must return number on every path",
                "8:26: error: Expected string got number",
                "9:19: error: Expected number got nil",
            ]
        );
    }

    #[test]
    fn checks_structs() {
        assert_eq!(
            errors(
                "struct P { x: number; x: Q; }\nvar p = P(1, 2);\np.z;\np.x = \"a\";\n\
                 1.x;\nP.x;\nthis;\nvar q: p;"
            ),
            vec![
                "1:26: error: Q is not a type",
                "3:3: error: P has no field z",
                "4:7: error: Expected number got string",
                "5:3: error: number has no field x",
                "6:3: error: P has no function x",
                "7:1: error: \"this\" only works in a method",
                "8:8: error: p is not a type",
                "1:23: error: x is already defined",
            ]
        );
    }

    #[test]
    fn checks_methods() {
        assert_eq!(
            errors(
                "struct P { x: number; fun add(n: number) -> number return this.x + n;\n\
                 fun x() {} fun add() {} fun bad() -> bool { this.y; } }\n\
                 var p = P(1);\np.add();\np.add(\"a\");\np.add = 1;\nvar s: string = p.add(1);\n\
                 p.none();\nP.add(1);"
            ),
            vec![
                "2:5: error: x is already defined",
                "2:16: error: add is already defined",
                "4:1: error: Expected 1 argument got 0",
                "5:7: error: Expected number got string",
                "6:3: error: add cannot be given a new value",
                "7:17: error: Expected string got number",
                "8:3: error: P has no field none",
                "2:50: error: P has no field y",
                "2:29: error: bad must return bool on every path",
                "9:3: error: add uses \"this\", so it needs a P value",
            ]
        );
    }

    #[test]
    fn checks_functions_called_on_a_struct() {
        assert_eq!(
            errors(
                "struct P { x: number; fun add(a: number, b = 1) -> number return a + b;\n\
                 fun inner() { fun f() { return this; } return f; }\n\
                 fun default(a = this.x) {} }\n\
                 var n: string = P.add(1);\nP.add(\"a\");\nP.add();\nP.x;\n\
                 P.inner();\nP.default();\nvar p = P.add(2, 3) + (P).add(1) + P(1).add(1);\nP.add = 1;"
            ),
            vec![
                "4:17: error: Expected string got number",
                "5:7: error: Expected number got string",
                "6:1: error: Expected 1 to 2 arguments got 0",
                "7:3: error: P has no function x",
                "11:3: error: add cannot be given a new value",
                "8:3: error: inner uses \"this\", so it needs a P value",
                "9:3: error: default uses \"this\", so it needs a P value",
            ]
        );
    }

    #[test]
    fn any_is_never_a_type_error() {
        assert_eq!(
            errors("fun f(a) { var n: number = a; a.b.c = a(1) + a; if a {} return a; }"),
            Vec::<String>::new()
        );
    }
}
