use std::collections::HashMap;
use std::sync::Arc;

use crate::builtins::EQUAL;
use crate::error::{EvalError, EvalResult, Origin};
use crate::eval::Evaluator;
use crate::value::{Function, Value};
use ivy_types::ir::{ImplDef, Method, TraitDef};
use ivy_types::registry::TypeId;
use ivy_types::{TraitId, Type};
use ivy_utils::{Span, EQ_METHOD, EQ_TRAIT, ORD_METHOD, ORD_TRAIT, SHOW_METHOD, SHOW_TRAIT};

// TODO(gtr): trait dispatch moves to dictionaries. until then a trait whose type isn't its methods' first argument
// dispatches on the wrong value
#[derive(Default)]
pub(crate) struct TraitMethods {
    impls: HashMap<(TraitId, DispatchKey), HashMap<Arc<str>, Value>>,
    defaults: HashMap<(TraitId, Arc<str>), Value>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum DispatchKey {
    Unit,
    Bool,
    Int,
    Float,
    String,
    Char,
    List,
    Tuple(usize),
    Function,
    Named(TypeId),
}

impl DispatchKey {
    fn of_type(ty: &Type) -> Option<DispatchKey> {
        Some(match ty {
            Type::Unit => DispatchKey::Unit,
            Type::Bool => DispatchKey::Bool,
            Type::Int => DispatchKey::Int,
            Type::Float => DispatchKey::Float,
            Type::String => DispatchKey::String,
            Type::Char => DispatchKey::Char,
            Type::List(_) => DispatchKey::List,
            Type::Tuple(elements) => DispatchKey::Tuple(elements.len()),
            Type::Fun(_, _) => DispatchKey::Function,
            Type::Named(name, _) => DispatchKey::Named(name.id),
            Type::Var(_) => return None,
        })
    }

    fn of_value(value: &Value) -> DispatchKey {
        match value {
            Value::Unit => DispatchKey::Unit,
            Value::Bool(_) => DispatchKey::Bool,
            Value::Int(_) => DispatchKey::Int,
            Value::Float(_) => DispatchKey::Float,
            Value::String(_) => DispatchKey::String,
            Value::Char(_) => DispatchKey::Char,
            Value::List(_) => DispatchKey::List,
            Value::Tuple(elements) => DispatchKey::Tuple(elements.len()),
            Value::Record { shape, values: _ } => DispatchKey::Named(shape.type_id),
            Value::Variant { ctor, fields: _ } => DispatchKey::Named(ctor.owner),
            Value::Constructor(_)
            | Value::Function(_)
            | Value::Closure(_)
            | Value::Builtin(_)
            | Value::PartialApp { callee: _, args: _ }
            | Value::TraitMethod { trait_id: _, name: _ } => DispatchKey::Function,
        }
    }
}

impl TraitMethods {
    pub(crate) fn install_impl(&mut self, impl_def: &ImplDef, origin: Origin) {
        let ImplDef {
            trait_id,
            head,
            methods,
            span: _,
        } = impl_def;
        if let Some(key) = DispatchKey::of_type(head) {
            self.impls
                .insert((*trait_id, key), method_values(methods, origin).collect());
        }
    }

    pub(crate) fn install_defaults(&mut self, trait_def: &TraitDef, origin: Origin) {
        let TraitDef { trait_id, defaults } = trait_def;
        for (name, value) in method_values(defaults, origin) {
            self.defaults.insert((*trait_id, name), value);
        }
    }

    /// The impl method for `name` chosen by `receiver`'s runtime type, else the trait's default
    pub(crate) fn lookup_method(&self, trait_id: TraitId, name: &Arc<str>, receiver: &Value) -> Option<Value> {
        self.impls
            .get(&(trait_id, DispatchKey::of_value(receiver)))
            .and_then(|methods| methods.get(name))
            .or_else(|| self.defaults.get(&(trait_id, name.clone())))
            .cloned()
    }
}

fn method_values(methods: &[Method], origin: Origin) -> impl Iterator<Item = (Arc<str>, Value)> + '_ {
    methods.iter().map(
        move |Method {
                  name,
                  ty: _,
                  arity,
                  clauses,
              }| (name.clone(), Function::value(name.clone(), *arity, clauses, origin)),
    )
}

impl Evaluator<'_> {
    fn call_method(&mut self, trait_id: TraitId, method: &str, args: Vec<Value>, span: Span) -> EvalResult<Value> {
        let method = Value::TraitMethod {
            trait_id,
            name: method.into(),
        };
        self.apply(method, args, span)
    }

    /// `show`, `eq` and `compare` on a tuple go element by element: no impl covers tuples of every length
    pub(crate) fn structural_tuple_method(
        &mut self,
        trait_id: TraitId,
        method: &str,
        args: &[Value],
        span: Span,
    ) -> EvalResult<Value> {
        let trait_name = self.registry.trait_info(trait_id).name.as_str();
        match (trait_name, method, args) {
            (SHOW_TRAIT, SHOW_METHOD, [Value::Tuple(elements)]) => {
                let mut shown = Vec::with_capacity(elements.len());
                for element in elements {
                    shown.push(
                        match self.call_method(trait_id, SHOW_METHOD, vec![element.clone()], span)? {
                            Value::String(text) => text,
                            other => other.to_string(),
                        },
                    );
                }
                Ok(Value::String(format!("({})", shown.join(", "))))
            }
            (EQ_TRAIT, EQ_METHOD, [Value::Tuple(first), Value::Tuple(second)]) => {
                if first.len() != second.len() {
                    return Ok(Value::Bool(false));
                }
                for (left, right) in first.iter().zip(second) {
                    let equal = self.call_method(trait_id, EQ_METHOD, vec![left.clone(), right.clone()], span)?;
                    if matches!(equal, Value::Bool(false)) {
                        return Ok(Value::Bool(false));
                    }
                }
                Ok(Value::Bool(true))
            }
            (ORD_TRAIT, ORD_METHOD, [Value::Tuple(first), Value::Tuple(second)]) => {
                // `Equal` is read off what `compare` returned: without the prelude, `Ordering` is the program's own type
                let mut equal = None;
                for (left, right) in first.iter().zip(second) {
                    let ordering = self.call_method(trait_id, ORD_METHOD, vec![left.clone(), right.clone()], span)?;
                    if !matches!(&ordering, Value::Variant { ctor, fields: _ } if &*ctor.name == EQUAL) {
                        return Ok(ordering);
                    }
                    equal = Some(ordering);
                }
                equal.ok_or_else(|| EvalError::IllTyped {
                    expected: "a tuple with elements to compare".to_string(),
                    found: args[0].type_name(),
                    span,
                })
            }
            _ => Err(EvalError::IllTyped {
                expected: format!("a value with `impl {trait_name} for ...`"),
                found: args.first().map_or_else(|| "no argument".to_string(), Value::type_name),
                span,
            }),
        }
    }
}
