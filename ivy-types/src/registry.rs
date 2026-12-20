//! Type registry for tracking type definitions.

use crate::types::TypeRef;
use ivy_syntax::Span;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ModuleId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CtorId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TraitId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ImplId(pub u32);

/// A top-level value definition: every clause of a function, or a `let`
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct DefId(pub u32);

#[derive(Debug, Clone)]
pub struct DefInfo {
    pub name: Arc<str>,
    pub module: ModuleId,
}

#[derive(Debug, Clone)]
pub struct TypeDef {
    pub name: Arc<str>,
    pub module: ModuleId,
    pub params: usize,
    pub kind: TypeKind,
}

#[derive(Debug, Clone)]
pub enum TypeKind {
    /// Declared, its body not yet checked
    Pending,
    Sum(Vec<CtorId>),
    Record(RecordInfo),
    Alias(AliasInfo),
}

#[derive(Debug, Clone)]
pub struct CtorDef {
    pub name: Arc<str>,
    pub owner: TypeId,
    pub arity: usize,
}

/// Information about a record field.
#[derive(Debug, Clone)]
pub struct RecordFieldInfo {
    /// The field name
    pub name: String,
    /// The field type. May reference type parameters from the enclosing record
    pub ty: crate::Type,
}

/// Information about a record type definition
#[derive(Debug, Clone)]
pub struct RecordInfo {
    /// The record's type parameters: `[a, b]` for `type Pair<a, b>`
    pub params: Vec<crate::TypeVar>,
    /// The record's fields, in declaration order
    pub fields: Vec<RecordFieldInfo>,
}

/// Information about a type alias
#[derive(Debug, Clone)]
pub struct AliasInfo {
    /// Type parameters bound by the alias (their TypeVar identities)
    pub params: Vec<crate::TypeVar>,
    /// The aliased type, with `params` referenced via `Type::Var`
    pub body: crate::Type,
}

/// Information about a trait decl
#[derive(Debug, Clone)]
pub struct TraitInfo {
    pub name: String,
    pub param: crate::TypeVar,
    pub methods: HashMap<String, crate::Scheme>,
    pub defaults: HashSet<String>,
    pub span: Span,
}

/// Information about a single impl
#[derive(Debug, Clone)]
pub struct ImplInfo {
    pub trait_id: TraitId,
    pub module: ModuleId,
    /// A type constructor applied to distinct variables
    pub head: crate::Type,
    /// Where-clause constraints with type args using the head's variables
    pub where_constraints: Vec<crate::TraitConstraint>,
    pub span: Span,
}

/// Registry of modules, type definitions and constructors, referred to by ID; which names a module sees is its
/// `TypeEnv`'s business
#[derive(Debug, Clone, Default)]
pub struct TypeRegistry {
    modules: Vec<Option<Arc<str>>>,
    types: Vec<TypeDef>,
    ctors: Vec<CtorDef>,
    defs: Vec<DefInfo>,
    traits: Vec<TraitInfo>,
    // TODO(gtr): a trait is found by its name alone. If two modules declare `Show`, the second replaces the first
    trait_ids: HashMap<String, TraitId>,
    impls: Vec<ImplInfo>,
}

impl TypeRegistry {
    pub fn new() -> Self {
        Self::default()
    }

    /// `None` names the user's own file or REPL session, whose types print unqualified
    pub fn add_module(&mut self, name: Option<Arc<str>>) -> ModuleId {
        self.modules.push(name);
        ModuleId(self.modules.len() as u32 - 1)
    }

    pub fn declare_type(&mut self, name: &str, module: ModuleId, params: usize) -> TypeId {
        self.types.push(TypeDef {
            name: name.into(),
            module,
            params,
            kind: TypeKind::Pending,
        });
        TypeId(self.types.len() as u32 - 1)
    }

    pub fn type_def(&self, id: TypeId) -> &TypeDef {
        &self.types[id.0 as usize]
    }

    pub fn type_ref(&self, id: TypeId) -> TypeRef {
        let def = self.type_def(id);
        TypeRef {
            id,
            name: def.name.clone(),
            module: self.module_name(def.module).cloned(),
        }
    }

    pub fn module_name(&self, id: ModuleId) -> Option<&Arc<str>> {
        self.modules[id.0 as usize].as_ref()
    }

    pub fn redeclare_type(&mut self, id: TypeId, params: usize) {
        let def = &mut self.types[id.0 as usize];
        def.params = params;
        def.kind = TypeKind::Pending;
    }

    pub fn define_sum(&mut self, id: TypeId, variants: &[VariantInfo]) -> Vec<CtorId> {
        let mut ids = Vec::with_capacity(variants.len());
        for variant in variants {
            let earlier = self
                .ctors
                .iter()
                .position(|ctor| ctor.owner == id && *ctor.name == *variant.name);
            let index = match earlier {
                Some(index) => {
                    self.ctors[index].arity = variant.arity;
                    index
                }
                None => {
                    self.ctors.push(CtorDef {
                        name: variant.name.as_str().into(),
                        owner: id,
                        arity: variant.arity,
                    });
                    self.ctors.len() - 1
                }
            };
            ids.push(CtorId(index as u32));
        }
        self.types[id.0 as usize].kind = TypeKind::Sum(ids.clone());
        ids
    }

    pub fn define_record(&mut self, id: TypeId, params: Vec<crate::TypeVar>, fields: &[(String, crate::Type)]) {
        let fields = fields
            .iter()
            .map(|(name, ty)| RecordFieldInfo {
                name: name.clone(),
                ty: ty.clone(),
            })
            .collect();
        self.types[id.0 as usize].kind = TypeKind::Record(RecordInfo { params, fields });
    }

    pub fn define_alias(&mut self, id: TypeId, params: Vec<crate::TypeVar>, body: crate::Type) {
        self.types[id.0 as usize].kind = TypeKind::Alias(AliasInfo { params, body });
    }

    pub fn constructor(&self, id: CtorId) -> &CtorDef {
        &self.ctors[id.0 as usize]
    }

    pub fn constructors_of(&self, id: TypeId) -> &[CtorId] {
        match &self.type_def(id).kind {
            TypeKind::Sum(ctors) => ctors,
            _ => &[],
        }
    }

    pub fn get_record(&self, id: TypeId) -> Option<&RecordInfo> {
        match &self.type_def(id).kind {
            TypeKind::Record(info) => Some(info),
            _ => None,
        }
    }

    pub fn define_value(&mut self, name: &str, module: ModuleId) -> DefId {
        self.defs.push(DefInfo {
            name: name.into(),
            module,
        });
        DefId(self.defs.len() as u32 - 1)
    }

    pub fn def(&self, id: DefId) -> &DefInfo {
        &self.defs[id.0 as usize]
    }

    /// Re-declaring a trait (in the REPL) replaces it and keeps its ID and impls
    pub fn register_trait(&mut self, info: TraitInfo) -> TraitId {
        if let Some(&id) = self.trait_ids.get(&info.name) {
            self.traits[id.0 as usize] = info;
            return id;
        }
        let id = TraitId(self.traits.len() as u32);
        self.trait_ids.insert(info.name.clone(), id);
        self.traits.push(info);
        id
    }

    pub fn trait_id(&self, name: &str) -> Option<TraitId> {
        self.trait_ids.get(name).copied()
    }

    pub fn trait_info(&self, id: TraitId) -> &TraitInfo {
        &self.traits[id.0 as usize]
    }

    pub fn register_impl(&mut self, info: ImplInfo) -> ImplId {
        self.impls.push(info);
        ImplId(self.impls.len() as u32 - 1)
    }

    pub fn impl_info(&self, id: ImplId) -> &ImplInfo {
        &self.impls[id.0 as usize]
    }

    pub fn find_impl(&self, trait_id: TraitId, ty: &crate::Type) -> Option<ImplId> {
        let general = ty.general_form();
        let index = self
            .impls
            .iter()
            .position(|info| info.trait_id == trait_id && info.head.general_form() == general)?;
        Some(ImplId(index as u32))
    }

    pub(crate) fn is_passed(&self, constraint: &crate::TraitConstraint) -> bool {
        self.trait_id(&constraint.trait_name)
            .is_some_and(|id| !self.trait_info(id).methods.is_empty())
    }

    /// The constraints an impl is passed for, in the order the impls are passed
    pub(crate) fn passed<'c>(
        &self,
        constraints: &'c [crate::TraitConstraint],
    ) -> impl Iterator<Item = &'c crate::TraitConstraint> + use<'_, 'c> {
        constraints.iter().filter(|constraint| self.is_passed(constraint))
    }

    pub fn passes(&self, scheme: &crate::Scheme) -> Option<Passes> {
        let takes_impls = self.passed(&scheme.constraints).next().is_some();
        takes_impls.then(|| Passes(scheme.normalize()))
    }
}

/// A definition's trait constraints, as its callers see them. When a redefinition changes this, earlier callers
/// are out of date
#[derive(Debug, Clone, PartialEq)]
pub struct Passes(crate::Scheme);

/// Simplified variant info for registration.
#[derive(Debug, Clone)]
pub struct VariantInfo {
    pub name: String,
    pub arity: usize,
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_define_sum() {
        let mut registry = TypeRegistry::new();
        let module = registry.add_module(None);
        let color = registry.declare_type("Color", module, 0);
        let variants: Vec<VariantInfo> = ["Red", "Green", "Blue"]
            .iter()
            .map(|name| VariantInfo {
                name: name.to_string(),
                arity: 0,
            })
            .collect();
        registry.define_sum(color, &variants);

        let names: Vec<&str> = registry
            .constructors_of(color)
            .iter()
            .map(|&ctor| &*registry.constructor(ctor).name)
            .collect();
        assert_eq!(names, ["Red", "Green", "Blue"]);
        let red = registry.constructor(registry.constructors_of(color)[0]);
        assert_eq!((red.owner, red.arity), (color, 0));
    }

    #[test]
    fn test_redeclared_sum_keeps_the_ids_of_the_constructors_it_keeps() {
        let mut registry = TypeRegistry::new();
        let module = registry.add_module(None);
        let color = registry.declare_type("Color", module, 0);
        let variants = |names: &[&str]| -> Vec<VariantInfo> {
            names
                .iter()
                .map(|name| VariantInfo {
                    name: name.to_string(),
                    arity: 0,
                })
                .collect()
        };
        let first = registry.define_sum(color, &variants(&["Red", "Green"]));
        registry.redeclare_type(color, 0);
        let second = registry.define_sum(color, &variants(&["Blue", "Red"]));

        assert_eq!(second[1], first[0]);
        assert!(!first.contains(&second[0]));
        assert_eq!(registry.constructors_of(color), second);
    }
}
