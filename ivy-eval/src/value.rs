use std::fmt;
use std::mem;
use std::rc::Rc;
use std::sync::Arc;

use crate::dictionary::{Dictionaries, Dictionary, TupleMethod};
use crate::error::Origin;
use crate::frame::Slot;
use ivy_types::ir::{Clause, Lambda};
use ivy_types::registry::TypeId;
use ivy_types::CtorId;
use ivy_utils::Builtin;

/// Runtime values in Ivy.
#[derive(Clone)]
pub enum Value {
    /// Unit value: ()
    Unit,

    /// Boolean: True, False
    Bool(bool),

    /// Integer: 42, -17
    Int(i64),

    /// Float: 3.14
    Float(f64),

    /// String: "hello"
    String(String),

    /// Character: 'a'
    Char(char),

    /// Tuple: (a, b, c)
    Tuple(Vec<Value>),

    /// List: [1, 2, 3]
    List(Rc<ListValue>),

    /// Record instance: Person { name = "Alice", age = 30 }, its values in the order the type declares its fields
    Record { shape: Rc<RecordShape>, values: Vec<Value> },

    /// A constructor applied to all its fields: Some(42), None
    Variant { ctor: Rc<CtorInfo>, fields: Vec<Value> },

    /// A constructor that takes fields, not yet applied: `Some` in `map(Some, xs)`
    Constructor(Rc<CtorInfo>),

    /// Top-level or impl function: its clauses, tried in order
    Function(Rc<Function>),

    /// Lambda with the locals it captured
    Closure(Rc<Closure>),

    /// Builtin function
    Builtin(Builtin),

    Instance {
        function: Rc<Function>,
        dictionaries: Rc<[Dictionary]>,
    },

    TupleMethod {
        method: TupleMethod,
        elements: Rc<[Dictionary]>,
    },
}

/// List structure for efficient cons/pattern matching.
#[derive(Debug, Clone)]
pub enum ListValue {
    Nil,
    Cons(Value, Rc<ListValue>),
}

impl Drop for ListValue {
    fn drop(&mut self) {
        if let ListValue::Nil = self {
            return;
        }
        let nil = Rc::new(ListValue::Nil);
        let mut tail = match self {
            ListValue::Cons(_, tail) => mem::replace(tail, nil.clone()),
            ListValue::Nil => return,
        };
        while let Ok(mut node) = Rc::try_unwrap(tail) {
            match &mut node {
                ListValue::Cons(_, next) => tail = mem::replace(next, nil.clone()),
                ListValue::Nil => break,
            }
        }
    }
}

#[derive(Debug)]
pub struct CtorInfo {
    pub id: CtorId,
    pub name: Arc<str>,
    pub arity: usize,
    pub owner: TypeId,
    pub owner_name: Arc<str>,
}

#[derive(Debug)]
pub struct RecordShape {
    pub type_id: TypeId,
    pub field_names: Vec<Arc<str>>,
    pub type_name: Arc<str>,
}

impl RecordShape {
    pub fn position(&self, field: &str) -> Option<usize> {
        self.field_names.iter().position(|name| &**name == field)
    }
}

pub struct Function {
    pub arity: usize,
    pub clauses: Rc<[Clause]>,
    pub name: Arc<str>,
    pub origin: Origin,
}

impl Function {
    pub fn new(name: Arc<str>, arity: usize, clauses: &Rc<[Clause]>, origin: Origin) -> Rc<Function> {
        Rc::new(Function {
            arity,
            clauses: clauses.clone(),
            name,
            origin,
        })
    }
}

pub struct Closure {
    pub lambda: Rc<Lambda>,
    pub captured: Rc<[Slot]>,
    pub dictionaries: Dictionaries,
    pub origin: Origin,
}

impl Value {
    pub fn of_function(function: &Rc<Function>, dictionaries: &Dictionaries) -> Value {
        match dictionaries {
            None => Value::Function(function.clone()),
            Some(dictionaries) => Value::Instance {
                function: function.clone(),
                dictionaries: dictionaries.clone(),
            },
        }
    }

    pub fn type_name(&self) -> String {
        match self {
            Value::Unit => "()".to_string(),
            Value::Bool(_) => "Bool".to_string(),
            Value::Int(_) => "Int".to_string(),
            Value::Float(_) => "Float".to_string(),
            Value::String(_) => "String".to_string(),
            Value::Char(_) => "Char".to_string(),
            Value::Tuple(elems) => format!("({})", vec!["_"; elems.len()].join(", ")),
            Value::List(_) => "[_]".to_string(),
            Value::Record { shape, values: _ } => shape.type_name.to_string(),
            Value::Variant { ctor, fields: _ } => ctor.owner_name.to_string(),
            Value::Constructor(ctor) => format!("<constructor {}>", ctor.name),
            Value::Function(function)
            | Value::Instance {
                function,
                dictionaries: _,
            } => format!("<function {}>", function.name),
            Value::Closure(_) => "<function>".to_string(),
            Value::Builtin(b) => format!("<builtin {}>", b.name()),
            Value::TupleMethod { method, elements: _ } => format!("<method {}>", method.name()),
        }
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Unit => write!(f, "()"),
            Value::Bool(true) => write!(f, "True"),
            Value::Bool(false) => write!(f, "False"),
            Value::Int(n) => write!(f, "{}", n),
            Value::Float(n) => write!(f, "{}", n),
            Value::String(s) => write!(f, "{}", s),
            Value::Char(c) => write!(f, "{}", c),
            Value::Tuple(elements) => {
                write!(f, "(")?;
                for (i, e) in elements.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}", e)?;
                }
                write!(f, ")")
            }
            Value::List(list) => {
                write!(f, "[")?;
                list.fmt_contents(f)?;
                write!(f, "]")
            }
            Value::Record { shape, values } => {
                write!(f, "{} {{ ", shape.type_name)?;
                for (i, (name, value)) in shape.field_names.iter().zip(values).enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}: {}", name, value)?;
                }
                write!(f, " }}")
            }
            Value::Variant { ctor, fields } => {
                write!(f, "{}", ctor.name)?;
                if !fields.is_empty() {
                    write!(f, "(")?;
                    for (i, field) in fields.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{}", field)?;
                    }
                    write!(f, ")")?;
                }
                Ok(())
            }
            Value::Constructor(ctor) => write!(f, "{}", ctor.name),
            Value::Function(function)
            | Value::Instance {
                function,
                dictionaries: _,
            } => write!(f, "<function {}>", function.name),
            Value::Closure(_) => write!(f, "<function>"),
            Value::Builtin(b) => write!(f, "<builtin {}>", b.name()),
            Value::TupleMethod { method, elements: _ } => write!(f, "<method {}>", method.name()),
        }
    }
}

impl fmt::Debug for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::String(s) => write!(f, "\"{}\"", s),
            Value::Char(c) => write!(f, "'{}'", c),
            _ => write!(f, "{}", self),
        }
    }
}

impl ListValue {
    pub fn fmt_contents(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ListValue::Nil => Ok(()),
            ListValue::Cons(head, tail) => {
                write!(f, "{}", head)?;
                match tail.as_ref() {
                    ListValue::Nil => Ok(()),
                    ListValue::Cons(_, _) => {
                        write!(f, ", ")?;
                        tail.fmt_contents(f)
                    }
                }
            }
        }
    }

    pub fn to_vec(&self) -> Vec<Value> {
        let mut result = Vec::new();
        let mut current = self;
        loop {
            match current {
                ListValue::Nil => break,
                ListValue::Cons(head, tail) => {
                    result.push(head.clone());
                    current = tail.as_ref();
                }
            }
        }
        result
    }
}

pub fn vec_to_list(values: Vec<Value>) -> Value {
    let mut list = Rc::new(ListValue::Nil);
    for val in values.into_iter().rev() {
        list = Rc::new(ListValue::Cons(val, list));
    }
    Value::List(list)
}
