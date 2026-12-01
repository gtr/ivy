//! Type registry for tracking type definitions.

use crate::types::TypeRef;
use ivy_syntax::decl::FnDecl;
use ivy_syntax::Span;
use std::collections::HashMap;
use std::sync::Arc;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ModuleId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeId(pub u32);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CtorId(pub u32);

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
    pub default_impls: HashMap<String, FnDecl>,
    pub span: Span,
}

/// Information about a single impl
#[derive(Debug, Clone)]
pub struct ImplInfo {
    pub trait_name: String,
    /// Canonicalized impl head
    pub head: crate::Type,
    /// Free vars introduced by this impl (the `a` in `impl Show for Option<a>`)
    pub head_vars: Vec<crate::TypeVar>,
    /// Where-clause constraints with type args using `head_vars`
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

    /// Maps trait name -> trait info
    traits: HashMap<String, TraitInfo>,

    /// Maps trait name -> list of impls (multiple impls per trait, one per type)
    impls: HashMap<String, Vec<ImplInfo>>,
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
            module: self.modules[def.module.0 as usize].clone(),
        }
    }

    pub fn redeclare_type(&mut self, id: TypeId, params: usize) {
        let def = &mut self.types[id.0 as usize];
        def.params = params;
        def.kind = TypeKind::Pending;
    }

    pub fn define_sum(&mut self, id: TypeId, variants: &[VariantInfo]) -> Vec<CtorId> {
        let mut ids = Vec::with_capacity(variants.len());
        for variant in variants {
            self.ctors.push(CtorDef {
                name: variant.name.as_str().into(),
                owner: id,
                arity: variant.arity,
            });
            ids.push(CtorId(self.ctors.len() as u32 - 1));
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

    pub fn register_trait(&mut self, info: TraitInfo) {
        self.traits.insert(info.name.clone(), info);
    }

    pub fn get_trait(&self, name: &str) -> Option<&TraitInfo> {
        self.traits.get(name)
    }

    pub fn is_trait(&self, name: &str) -> bool {
        self.traits.contains_key(name)
    }

    pub fn register_impl(&mut self, info: ImplInfo) {
        self.impls.entry(info.trait_name.clone()).or_default().push(info);
    }

    pub fn get_impls(&self, trait_name: &str) -> &[ImplInfo] {
        match self.impls.get(trait_name) {
            Some(v) => v.as_slice(),
            None => &[],
        }
    }

    pub fn all_impls(&self) -> impl Iterator<Item = (&str, &ImplInfo)> {
        self.impls
            .iter()
            .flat_map(|(name, impls)| impls.iter().map(move |i| (name.as_str(), i)))
    }
}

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
}
