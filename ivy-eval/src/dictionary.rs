use std::collections::HashMap;
use std::rc::Rc;

use crate::error::Origin;
use crate::value::{Function, Value};
use ivy_types::ir::{ImplDef, Method, TraitDef};
use ivy_types::{ImplId, TraitId, TypeRegistry};
use ivy_utils::{EQ_METHOD, EQ_TRAIT, ORD_METHOD, ORD_TRAIT, SHOW_METHOD, SHOW_TRAIT};

#[derive(Clone)]
pub enum Dictionary {
    Impl {
        id: ImplId,
        args: Dictionaries,
    },
    Tuple {
        trait_id: TraitId,
        elements: Rc<[Dictionary]>,
    },
}

pub type Dictionaries = Option<Rc<[Dictionary]>>;

#[derive(Clone, Copy)]
pub enum TupleMethod {
    Show,
    Eq,
    Compare,
}

impl TupleMethod {
    fn find(trait_name: &str, method: &str) -> Option<TupleMethod> {
        match (trait_name, method) {
            (SHOW_TRAIT, SHOW_METHOD) => Some(TupleMethod::Show),
            (EQ_TRAIT, EQ_METHOD) => Some(TupleMethod::Eq),
            (ORD_TRAIT, ORD_METHOD) => Some(TupleMethod::Compare),
            _ => None,
        }
    }

    pub fn name(self) -> &'static str {
        match self {
            TupleMethod::Show => SHOW_METHOD,
            TupleMethod::Eq => EQ_METHOD,
            TupleMethod::Compare => ORD_METHOD,
        }
    }

    pub(crate) fn arity(self) -> usize {
        match self {
            TupleMethod::Show => 1,
            TupleMethod::Eq | TupleMethod::Compare => 2,
        }
    }
}

/// Searched in order, which is faster than hashing the name for the few methods a trait has
#[derive(Default)]
struct Methods(Vec<Rc<Function>>);

impl Methods {
    fn new(methods: &[Method], origin: Origin) -> Methods {
        let function = |method: &Method| {
            let Method {
                name,
                ty: _,
                arity,
                clauses,
            } = method;
            Function::new(name.clone(), *arity, clauses, origin)
        };
        Methods(methods.iter().map(function).collect())
    }

    fn get(&self, name: &str) -> Option<&Rc<Function>> {
        self.0.iter().find(|function| &*function.name == name)
    }
}

#[derive(Default)]
pub(crate) struct ImplMethods {
    /// Indexed by `ImplId`
    impls: Vec<Methods>,
    defaults: HashMap<TraitId, Methods>,
}

impl ImplMethods {
    pub(crate) fn install_impl(&mut self, impl_def: &ImplDef, origin: Origin) {
        let ImplDef {
            id,
            trait_id: _,
            head: _,
            methods,
            span: _,
        } = impl_def;
        let index = id.0 as usize;
        if self.impls.len() <= index {
            self.impls.resize_with(index + 1, Methods::default);
        }
        self.impls[index] = Methods::new(methods, origin);
    }

    pub(crate) fn install_defaults(&mut self, trait_def: &TraitDef, origin: Origin) {
        let TraitDef { trait_id, defaults } = trait_def;
        self.defaults.insert(*trait_id, Methods::new(defaults, origin));
    }

    pub(crate) fn find(&self, registry: &TypeRegistry, dictionary: &Dictionary, name: &str) -> Option<Value> {
        let trait_id = match dictionary {
            Dictionary::Impl { id, args } => {
                if let Some(function) = self.impls.get(id.0 as usize).and_then(|methods| methods.get(name)) {
                    return Some(Value::of_function(function, args));
                }
                registry.impl_info(*id).trait_id
            }
            Dictionary::Tuple { trait_id, elements } => {
                if let Some(method) = TupleMethod::find(&registry.trait_info(*trait_id).name, name) {
                    return Some(Value::TupleMethod {
                        method,
                        elements: elements.clone(),
                    });
                }
                *trait_id
            }
        };
        let function = self.defaults.get(&trait_id)?.get(name)?;
        Some(Value::of_function(function, &Some(Rc::new([dictionary.clone()]))))
    }
}
