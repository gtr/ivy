use crate::registry::{CtorId, TypeId, TypeRegistry};
use crate::subst::Subst;
use crate::types::{Scheme, Type, TypeRef, TypeVar};
use ivy_syntax::{Builtin, QualifiedName, Spanned, TypeExpr};
use std::collections::{HashMap, HashSet};

pub const BUILTIN_VAR_OFFSET: u32 = 1_000_000;

#[derive(Debug, Clone, Default)]
pub struct ModuleExports {
    pub values: HashMap<String, Scheme>,
    pub types: HashMap<String, TypeId>,
    pub constructors: HashMap<String, CtorId>,
}

#[derive(Debug, Clone, Default)]
pub struct TypeEnv {
    bindings: HashMap<String, Scheme>,
    pub(crate) types: HashMap<String, TypeId>,
    pub(crate) constructors: HashMap<String, CtorId>,
    pub(crate) modules: HashMap<String, ModuleExports>,
}

impl TypeEnv {
    pub fn new() -> TypeEnv {
        TypeEnv::default()
    }

    /// Builtins whose signatures name a prelude type (`Option`, `Ordering`) arrive with `insert_builtins` while the
    /// prelude is checked, so without the prelude they are missing
    pub fn with_builtins() -> TypeEnv {
        let mut env = TypeEnv::new();
        env.insert_builtins(&TypeRegistry::new());
        env
    }

    pub fn insert_builtins(&mut self, registry: &TypeRegistry) {
        let resolve = |name: &str| self.types.get(name).map(|&id| registry.type_ref(id));
        let schemes: Vec<(Builtin, Scheme)> = Builtin::ALL
            .iter()
            .filter(|builtin| !self.bindings.contains_key(builtin.name()))
            .filter_map(|&builtin| builtin_scheme(builtin, &resolve).map(|scheme| (builtin, scheme)))
            .collect();
        for (builtin, scheme) in schemes {
            for name in builtin.names() {
                self.insert(name.to_string(), scheme.clone());
            }
        }
    }

    pub fn get(&self, name: &str) -> Option<&Scheme> {
        self.bindings.get(name)
    }

    pub fn binding_names(&self) -> impl Iterator<Item = &str> {
        self.bindings.keys().map(String::as_str)
    }

    pub fn insert(&mut self, name: String, scheme: Scheme) {
        self.bindings.insert(name, scheme);
    }

    pub fn remove(&mut self, name: &str) {
        self.bindings.remove(name);
    }

    pub fn insert_module(&mut self, name: String, exports: ModuleExports) {
        self.modules.insert(name, exports);
    }

    pub fn get_module(&self, name: &str) -> Option<&ModuleExports> {
        self.modules.get(name)
    }

    pub fn get_module_export(&self, module: &str, name: &str) -> Option<&Scheme> {
        self.modules.get(module).and_then(|exports| exports.values.get(name))
    }

    pub fn module_export_names(&self, module: &str) -> impl Iterator<Item = &str> {
        self.modules
            .get(module)
            .into_iter()
            .flat_map(|exports| exports.values.keys().map(String::as_str))
    }

    pub fn is_module(&self, name: &str) -> bool {
        self.modules.contains_key(name)
    }

    pub fn extend(&self, bindings: Vec<(String, Scheme)>) -> TypeEnv {
        let mut new_env = self.clone();
        for (name, scheme) in bindings {
            new_env.insert(name, scheme);
        }
        new_env
    }

    pub fn apply(&self, subst: &Subst) -> TypeEnv {
        TypeEnv {
            bindings: self
                .bindings
                .iter()
                .map(|(name, scheme)| (name.clone(), subst.apply_scheme(scheme)))
                .collect(),
            types: self.types.clone(),
            constructors: self.constructors.clone(),
            modules: self.modules.clone(),
        }
    }

    pub fn free_vars(&self) -> HashSet<TypeVar> {
        self.bindings
            .values()
            .flat_map(super::types::Scheme::free_vars)
            .collect()
    }

    pub fn generalize(&self, ty: &Type) -> Scheme {
        let env_vars = self.free_vars();
        let ty_vars = ty.free_vars();

        let vars: Vec<TypeVar> = ty_vars.difference(&env_vars).copied().collect();

        if vars.is_empty() {
            Scheme::mono(ty.clone())
        } else {
            Scheme::poly(vars, ty.clone())
        }
    }
}

type ResolveType<'a> = dyn Fn(&str) -> Option<TypeRef> + 'a;

fn builtin_scheme(builtin: Builtin, resolve: &ResolveType) -> Option<Scheme> {
    let signature = ivy_parse::parse_type(builtin.signature())
        .unwrap_or_else(|error| panic!("builtin `{}` has an unparseable signature: {error}", builtin.name()));
    let mut vars = Vec::new();
    let ty = signature_type(&signature, &mut vars, resolve)?;
    Some(Scheme::poly(vars.into_iter().map(|(_, var)| var).collect(), ty))
}

fn signature_type(ty: &Spanned<TypeExpr>, vars: &mut Vec<(String, TypeVar)>, resolve: &ResolveType) -> Option<Type> {
    Some(match &ty.node {
        // TODO: the module is dropped. A qualified name in a builtin signature would resolve to whatever prelude type
        // has the same bare name. No signature uses one yet.
        TypeExpr::Named(QualifiedName { name, .. }) => match Type::primitive(&name.name) {
            Some(primitive) => primitive,
            None => Type::Named(resolve(&name.name)?, vec![]),
        },
        TypeExpr::Var(ident) => {
            let var = match vars.iter().find(|(name, _)| *name == ident.name) {
                Some((_, var)) => *var,
                None => {
                    let var = TypeVar(BUILTIN_VAR_OFFSET + vars.len() as u32);
                    vars.push((ident.name.clone(), var));
                    var
                }
            };
            Type::Var(var)
        }
        TypeExpr::Function { param, result } => Type::fun(
            signature_type(param, vars, resolve)?,
            signature_type(result, vars, resolve)?,
        ),
        TypeExpr::Apply { base, args } => Type::Named(
            resolve(&base.name.name)?,
            args.iter()
                .map(|arg| signature_type(arg, vars, resolve))
                .collect::<Option<_>>()?,
        ),
        TypeExpr::Tuple { elements } => Type::Tuple(
            elements
                .iter()
                .map(|element| signature_type(element, vars, resolve))
                .collect::<Option<_>>()?,
        ),
        TypeExpr::List { element } => Type::list(signature_type(element, vars, resolve)?),
        TypeExpr::Unit => Type::Unit,
    })
}

#[derive(Debug, Clone)]
pub struct TypeVarGen {
    next_id: u32,
}

impl TypeVarGen {
    pub fn new() -> TypeVarGen {
        TypeVarGen { next_id: 0 }
    }

    pub fn fresh(&mut self) -> TypeVar {
        let var = TypeVar(self.next_id);
        self.next_id += 1;
        var
    }

    pub fn fresh_type(&mut self) -> Type {
        Type::Var(self.fresh())
    }

    pub fn instantiate(&mut self, scheme: &Scheme) -> (Type, Vec<crate::TraitConstraint>) {
        scheme.instantiate(|| self.fresh_type())
    }
}

impl Default for TypeVarGen {
    fn default() -> Self {
        TypeVarGen::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_env_lookup() {
        let mut env = TypeEnv::new();
        env.insert("x".to_string(), Scheme::mono(Type::Int));

        assert!(env.get("x").is_some());
        assert!(env.get("y").is_none());
    }

    #[test]
    fn test_env_extend() {
        let mut env = TypeEnv::new();
        env.insert("x".to_string(), Scheme::mono(Type::Int));

        let env2 = env.extend(vec![("y".to_string(), Scheme::mono(Type::Bool))]);

        assert!(env.get("y").is_none());
        assert!(env2.get("x").is_some());
        assert!(env2.get("y").is_some());
    }

    #[test]
    fn test_generalize() {
        let env = TypeEnv::new();
        let a = TypeVar(0);

        let ty = Type::fun(Type::Var(a), Type::Var(a));
        let scheme = env.generalize(&ty);

        assert_eq!(scheme.vars.len(), 1);
        assert!(scheme.vars.contains(&a));
    }

    #[test]
    fn test_generalize_with_env_var() {
        let a = TypeVar(0);
        let b = TypeVar(1);

        let mut env = TypeEnv::new();
        env.insert("x".to_string(), Scheme::mono(Type::Var(a)));

        let ty = Type::fun(Type::Var(a), Type::Var(b));
        let scheme = env.generalize(&ty);

        assert_eq!(scheme.vars.len(), 1);
        assert!(scheme.vars.contains(&b));
        assert!(!scheme.vars.contains(&a));
    }

    #[test]
    fn test_fresh_var() {
        let mut gen = TypeVarGen::new();

        let a = gen.fresh();
        let b = gen.fresh();
        let c = gen.fresh();

        assert_eq!(a, TypeVar(0));
        assert_eq!(b, TypeVar(1));
        assert_eq!(c, TypeVar(2));
    }

    #[test]
    fn test_instantiate() {
        let mut gen = TypeVarGen::new();
        let a = TypeVar(100);

        let scheme = Scheme::poly(vec![a], Type::fun(Type::Var(a), Type::Var(a)));

        let (t1, _) = gen.instantiate(&scheme);
        let (t2, _) = gen.instantiate(&scheme);

        assert_ne!(t1, t2);

        match (&t1, &t2) {
            (Type::Fun(a1, r1), Type::Fun(a2, r2)) => {
                assert_eq!(a1, r1); // a -> a
                assert_eq!(a2, r2); // b -> b
            }
            _ => panic!("Expected function types"),
        }
    }

    #[test]
    fn test_builtins() {
        let env = TypeEnv::with_builtins();

        assert!(env.get("print").is_some());
        assert!(env.get("println").is_some());
        assert!(env.get("show").is_some());
    }
}
