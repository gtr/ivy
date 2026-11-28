use crate::subst::Subst;
use crate::types::{Scheme, Type, TypeVar};
use ivy_syntax::{Builtin, Spanned, TypeExpr};
use std::collections::{HashMap, HashSet};

pub const BUILTIN_VAR_OFFSET: u32 = 1_000_000;

/// A type environment mapping names to type schemes
#[derive(Debug, Clone)]
pub struct TypeEnv {
    /// Loaded bindings: name -> type scheme
    bindings: HashMap<String, Scheme>,
    /// Loaded modules: module name -> (export name -> type scheme)
    modules: HashMap<String, HashMap<String, Scheme>>,
}

impl TypeEnv {
    pub fn new() -> TypeEnv {
        TypeEnv {
            bindings: HashMap::new(),
            modules: HashMap::new(),
        }
    }

    pub fn with_builtins() -> TypeEnv {
        let mut env = TypeEnv::new();
        for &builtin in Builtin::ALL {
            let scheme = builtin_scheme(builtin);
            for name in builtin.names() {
                env.insert(name.to_string(), scheme.clone());
            }
        }

        // TODO(gtr): this is very ugly... in addition to the interpreter, Option and Result are also declared in the
        // prelude, drop these once modules see the prelude
        let type_var_option = TypeVar(BUILTIN_VAR_OFFSET);
        let type_var_result = TypeVar(BUILTIN_VAR_OFFSET + 1);
        let option = Type::named_with("Option", vec![Type::Var(type_var_option)]);
        let result = Type::named_with("Result", vec![Type::Var(type_var_option), Type::Var(type_var_result)]);
        env.insert(
            "Some".to_string(),
            Scheme::poly(
                vec![type_var_option],
                Type::fun(Type::Var(type_var_option), option.clone()),
            ),
        );
        env.insert("None".to_string(), Scheme::poly(vec![type_var_option], option));
        env.insert(
            "Ok".to_string(),
            Scheme::poly(
                vec![type_var_option, type_var_result],
                Type::fun(Type::Var(type_var_option), result.clone()),
            ),
        );
        env.insert(
            "Err".to_string(),
            Scheme::poly(
                vec![type_var_option, type_var_result],
                Type::fun(Type::Var(type_var_result), result),
            ),
        );
        env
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

    pub fn insert_module(&mut self, name: String, exports: HashMap<String, Scheme>) {
        self.modules.insert(name, exports);
    }

    pub fn get_module(&self, name: &str) -> Option<&HashMap<String, Scheme>> {
        self.modules.get(name)
    }

    pub fn get_module_export(&self, module: &str, name: &str) -> Option<&Scheme> {
        self.modules.get(module).and_then(|exports| exports.get(name))
    }

    pub fn module_export_names(&self, module: &str) -> impl Iterator<Item = &str> {
        self.modules
            .get(module)
            .into_iter()
            .flat_map(|exports| exports.keys().map(String::as_str))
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

fn builtin_scheme(builtin: Builtin) -> Scheme {
    let signature = ivy_parse::parse_type(builtin.signature())
        .unwrap_or_else(|error| panic!("builtin `{}` has an unparseable signature: {error}", builtin.name()));
    let mut vars = Vec::new();
    let ty = signature_type(&signature, &mut vars);
    Scheme::poly(vars.into_iter().map(|(_, var)| var).collect(), ty)
}

fn signature_type(ty: &Spanned<TypeExpr>, vars: &mut Vec<(String, TypeVar)>) -> Type {
    match &ty.node {
        TypeExpr::Named(ident) => Type::primitive(&ident.name).unwrap_or_else(|| Type::named(&ident.name)),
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
        TypeExpr::Function { param, result } => Type::fun(signature_type(param, vars), signature_type(result, vars)),
        TypeExpr::Apply { base, args } => {
            Type::named_with(&base.name, args.iter().map(|arg| signature_type(arg, vars)).collect())
        }
        TypeExpr::Tuple { elements } => {
            Type::Tuple(elements.iter().map(|element| signature_type(element, vars)).collect())
        }
        TypeExpr::List { element } => Type::list(signature_type(element, vars)),
        TypeExpr::Unit => Type::Unit,
    }
}

impl Default for TypeEnv {
    fn default() -> Self {
        TypeEnv::new()
    }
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
    use crate::infer::arity_of;

    #[test]
    fn every_builtin_has_a_scheme_with_its_arity() {
        let env = TypeEnv::with_builtins();
        for &builtin in Builtin::ALL {
            for name in builtin.names() {
                let scheme = env.get(name).unwrap_or_else(|| panic!("`{name}` has no type"));
                assert_eq!(
                    arity_of(&scheme.ty).unwrap_or(0),
                    builtin.arity(),
                    "`{name}`: {}",
                    builtin.signature()
                );
            }
        }
    }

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
