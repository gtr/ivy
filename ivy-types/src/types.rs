use crate::registry::TypeId;
use crate::subst::Subst;
use std::collections::{HashMap, HashSet};
use std::fmt;
use std::sync::Arc;

/// Unique identifier for type variables during inference.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct TypeVar(pub u32);

impl fmt::Display for TypeVar {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let n = self.0 as usize;
        let letter = (b'a' + (n % 26) as u8) as char;
        if n < 26 {
            write!(f, "{}", letter)
        } else {
            write!(f, "{}{}", letter, n / 26)
        }
    }
}

#[derive(Debug, Clone)]
pub struct TypeRef {
    pub id: TypeId,
    pub name: Arc<str>,
    pub module: Option<Arc<str>>,
}

impl PartialEq for TypeRef {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl Eq for TypeRef {}

impl fmt::Display for TypeRef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.name)
    }
}

/// Core type representation.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Type {
    /// Primitive integer type
    Int,

    /// Primitive floating-point type
    Float,

    /// Primitive boolean type
    Bool,

    /// Primitive string type
    String,

    /// Primitive character type
    Char,

    /// Unit type ()
    Unit,

    /// Type variable (unknown, to be solved during inference)
    Var(TypeVar),

    /// Function type: `a -> c`, `(a, b) -> c`, `() -> c`
    Fun(Vec<Type>, Box<Type>),

    /// Tuple type: (a, b, c)
    Tuple(Vec<Type>),

    /// List type: [a]
    List(Box<Type>),

    /// Declared type with type parameters: Option<Int>, Result<T, E>
    Named(TypeRef, Vec<Type>),
}

impl Type {
    pub fn fun(params: Vec<Type>, result: Type) -> Type {
        Type::Fun(params, Box::new(result))
    }

    /// Create a list type.
    pub fn list(elem: Type) -> Type {
        Type::List(Box::new(elem))
    }

    pub const PRIMITIVES: [(&'static str, Type); 5] = [
        ("Int", Type::Int),
        ("Float", Type::Float),
        ("Bool", Type::Bool),
        ("String", Type::String),
        ("Char", Type::Char),
    ];

    pub fn primitive(name: &str) -> Option<Type> {
        Self::PRIMITIVES
            .iter()
            .find(|(primitive, _)| *primitive == name)
            .map(|(_, ty)| ty.clone())
    }

    /// Collect all free type variables in this type.
    pub fn free_vars(&self) -> HashSet<TypeVar> {
        let mut vars = HashSet::new();
        self.collect_free_vars(&mut vars);
        vars
    }

    fn collect_free_vars(&self, vars: &mut HashSet<TypeVar>) {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit => {}
            Type::Var(v) => {
                vars.insert(*v);
            }
            Type::Fun(params, result) => {
                params.iter().for_each(|param| param.collect_free_vars(vars));
                result.collect_free_vars(vars);
            }
            Type::Tuple(elems) => {
                for elem in elems {
                    elem.collect_free_vars(vars);
                }
            }
            Type::List(elem) => {
                elem.collect_free_vars(vars);
            }
            Type::Named(_, args) => {
                for arg in args {
                    arg.collect_free_vars(vars);
                }
            }
        }
    }

    /// Check if this type contains the given type variable.
    pub fn contains_var(&self, v: TypeVar) -> bool {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit => false,
            Type::Var(v2) => *v2 == v,
            Type::Fun(params, result) => params.iter().any(|param| param.contains_var(v)) || result.contains_var(v),
            Type::Tuple(elems) => elems.iter().any(|e| e.contains_var(v)),
            Type::List(elem) => elem.contains_var(v),
            Type::Named(_, args) => args.iter().any(|a| a.contains_var(v)),
        }
    }

    /// What this type's constructor is applied to: the parameters, then the result, for a function
    pub fn args(&self) -> Vec<&Type> {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit | Type::Var(_) => vec![],
            Type::Fun(params, result) => params.iter().chain([&**result]).collect(),
            Type::Tuple(elems) => elems.iter().collect(),
            Type::List(elem) => vec![elem],
            Type::Named(_, args) => args.iter().collect(),
        }
    }

    /// This type's constructor applied to distinct variables: `Option<a>` for `Option<Int>`, `(a, b)` for `(Int, Int)`
    pub fn general_form(&self) -> Type {
        let var = |index: usize| Type::Var(TypeVar(index as u32));
        let vars = |count: usize| (0..count).map(var).collect();
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit => self.clone(),
            Type::Var(_) => var(0),
            Type::Fun(params, _) => Type::fun(vars(params.len()), var(params.len())),
            Type::Tuple(elems) => Type::Tuple(vars(elems.len())),
            Type::List(_) => Type::list(var(0)),
            Type::Named(name, args) => Type::Named(name.clone(), vars(args.len())),
        }
    }

    fn named_refs<'a>(&'a self, refs: &mut Vec<&'a TypeRef>) {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit | Type::Var(_) => {}
            Type::Fun(params, result) => {
                params.iter().for_each(|param| param.named_refs(refs));
                result.named_refs(refs);
            }
            Type::Tuple(elems) => elems.iter().for_each(|e| e.named_refs(refs)),
            Type::List(elem) => elem.named_refs(refs),
            Type::Named(r, args) => {
                refs.push(r);
                args.iter().for_each(|a| a.named_refs(refs));
            }
        }
    }

    pub(crate) fn qualify(&self, qualified: &impl Fn(&TypeRef) -> bool) -> Type {
        let qualify = |ty: &Type| ty.qualify(qualified);
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit | Type::Var(_) => {
                self.clone()
            }
            Type::Fun(params, result) => Type::fun(params.iter().map(qualify).collect(), qualify(result)),
            Type::Tuple(elems) => Type::Tuple(elems.iter().map(qualify).collect()),
            Type::List(elem) => Type::list(qualify(elem)),
            Type::Named(r, args) => {
                let r = match &r.module {
                    Some(module) if qualified(r) => TypeRef {
                        id: r.id,
                        name: format!("{module}.{}", r.name).into(),
                        module: None,
                    },
                    _ => r.clone(),
                };
                Type::Named(r, args.iter().map(qualify).collect())
            }
        }
    }

    /// Spell out the module of each type whose name, in `a` and `b` together, also names a different type
    pub fn qualify_clashes(a: Type, b: Type) -> (Type, Type) {
        let mut refs = Vec::new();
        a.named_refs(&mut refs);
        b.named_refs(&mut refs);
        let clashing: HashSet<&str> = refs
            .iter()
            .filter(|r| refs.iter().any(|other| other.name == r.name && other.id != r.id))
            .map(|r| &*r.name)
            .collect();
        if clashing.is_empty() {
            return (a, b);
        }
        let qualified = |r: &TypeRef| clashing.contains(&*r.name);
        (a.qualify(&qualified), b.qualify(&qualified))
    }

    pub fn normalize(&self) -> Type {
        let mut mapping: HashMap<TypeVar, TypeVar> = HashMap::new();
        let mut next_id: u32 = 0;
        self.normalize_with_mapping(&mut mapping, &mut next_id)
    }

    pub(crate) fn normalize_together<const N: usize>(types: [Type; N]) -> [Type; N] {
        let mut mapping = HashMap::new();
        let mut next_id = 0;
        types.map(|ty| ty.normalize_with_mapping(&mut mapping, &mut next_id))
    }

    pub(crate) fn normalize_with_mapping(&self, mapping: &mut HashMap<TypeVar, TypeVar>, next_id: &mut u32) -> Type {
        match self {
            Type::Int => Type::Int,
            Type::Float => Type::Float,
            Type::Bool => Type::Bool,
            Type::String => Type::String,
            Type::Char => Type::Char,
            Type::Unit => Type::Unit,
            Type::Var(v) => {
                let normalized = *mapping.entry(*v).or_insert_with(|| {
                    let id = *next_id;
                    *next_id += 1;
                    TypeVar(id)
                });
                Type::Var(normalized)
            }
            Type::Fun(params, result) => {
                let params_norm = params
                    .iter()
                    .map(|param| param.normalize_with_mapping(mapping, next_id))
                    .collect();
                Type::fun(params_norm, result.normalize_with_mapping(mapping, next_id))
            }
            Type::Tuple(elems) => {
                let elems_norm: Vec<Type> = elems
                    .iter()
                    .map(|e| e.normalize_with_mapping(mapping, next_id))
                    .collect();
                Type::Tuple(elems_norm)
            }
            Type::List(elem) => Type::list(elem.normalize_with_mapping(mapping, next_id)),
            Type::Named(name, args) => {
                let args_norm: Vec<Type> = args
                    .iter()
                    .map(|a| a.normalize_with_mapping(mapping, next_id))
                    .collect();
                Type::Named(name.clone(), args_norm)
            }
        }
    }
}

impl fmt::Display for Type {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Type::Int => write!(f, "Int"),
            Type::Float => write!(f, "Float"),
            Type::Bool => write!(f, "Bool"),
            Type::String => write!(f, "String"),
            Type::Char => write!(f, "Char"),
            Type::Unit => write!(f, "()"),
            Type::Var(v) => write!(f, "{}", v),
            Type::Fun(params, result) => {
                match &params[..] {
                    [param @ (Type::Int
                    | Type::Float
                    | Type::Bool
                    | Type::String
                    | Type::Char
                    | Type::Var(_)
                    | Type::List(_)
                    | Type::Named(_, _))] => write!(f, "{param}")?,
                    _ => {
                        write!(f, "(")?;
                        for (i, param) in params.iter().enumerate() {
                            if i > 0 {
                                write!(f, ", ")?;
                            }
                            write!(f, "{param}")?;
                        }
                        write!(f, ")")?;
                    }
                }
                match **result {
                    Type::Fun(_, _) => write!(f, " -> ({result})"),
                    _ => write!(f, " -> {result}"),
                }
            }
            Type::Tuple(elems) => {
                write!(f, "(")?;
                for (i, elem) in elems.iter().enumerate() {
                    if i > 0 {
                        write!(f, ", ")?;
                    }
                    write!(f, "{}", elem)?;
                }
                write!(f, ")")
            }
            Type::List(elem) => write!(f, "[{}]", elem),
            Type::Named(name, args) => {
                write!(f, "{}", name)?;
                if !args.is_empty() {
                    write!(f, "<")?;
                    for (i, arg) in args.iter().enumerate() {
                        if i > 0 {
                            write!(f, ", ")?;
                        }
                        write!(f, "{}", arg)?;
                    }
                    write!(f, ">")?;
                }
                Ok(())
            }
        }
    }
}

/// A trait a type has to have: `Show<a>` reads "`a` has an impl of `Show`".
///
/// It turns up in three places.
///
/// - On a definition's type (`Scheme::constraints`) it is a promise each caller keeps by passing an impl.
/// - On an impl (`ImplInfo::where_constraints`) it is what the impl needs of its own type arguments.
/// - Inside a `Wanted` it is a use whose impl hasn't been chosen yet.
///
/// A trait has one type parameter: `type_args` holds exactly one type.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TraitConstraint {
    pub trait_name: String,
    pub type_args: Vec<Type>,
}

impl fmt::Display for TraitConstraint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}<", self.trait_name)?;
        for (i, ty) in self.type_args.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write!(f, "{}", ty)?;
        }
        write!(f, ">")
    }
}

/// A type scheme (polymorphic type): forall a b. C => (a, b) -> a
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Scheme {
    /// Bound (quantified) type variables
    pub vars: Vec<TypeVar>,
    /// Trait constraints carried by this scheme.
    pub constraints: Vec<TraitConstraint>,
    /// The underlying type
    pub ty: Type,
}

impl Scheme {
    /// Create a monomorphic scheme
    pub fn mono(ty: Type) -> Scheme {
        Scheme {
            vars: vec![],
            constraints: vec![],
            ty,
        }
    }

    /// Create a polymorphic scheme without constraints
    pub fn poly(vars: Vec<TypeVar>, ty: Type) -> Scheme {
        Scheme {
            vars,
            constraints: vec![],
            ty,
        }
    }

    /// Create a polymorphic scheme with constraints
    pub fn poly_with_constraints(vars: Vec<TypeVar>, constraints: Vec<TraitConstraint>, ty: Type) -> Scheme {
        Scheme { vars, constraints, ty }
    }

    /// Collect free type variables (not bound by this scheme)
    pub fn free_vars(&self) -> HashSet<TypeVar> {
        let mut vars = self.ty.free_vars();
        for v in &self.vars {
            vars.remove(v);
        }
        vars
    }

    /// Replace this scheme's bound vars with fresh ones produced by `next_var`
    ///
    /// Returns the instantiated type and the freshened constraints
    pub fn instantiate<F: FnMut() -> Type>(&self, mut next_var: F) -> (Type, Vec<TraitConstraint>) {
        if self.vars.is_empty() {
            return (self.ty.clone(), self.constraints.clone());
        }

        let mapping: HashMap<TypeVar, Type> = self.vars.iter().map(|v| (*v, next_var())).collect();
        let subst = Subst::from_mappings(mapping);
        let ty = subst.apply(&self.ty);
        let constraints = self
            .constraints
            .iter()
            .map(|c| TraitConstraint {
                trait_name: c.trait_name.clone(),
                type_args: c.type_args.iter().map(|t| subst.apply(t)).collect(),
            })
            .collect();

        (ty, constraints)
    }

    pub fn normalize(&self) -> Scheme {
        let mut mapping = HashMap::new();
        let mut next_id = 0;
        let ty = self.ty.normalize_with_mapping(&mut mapping, &mut next_id);
        let constraints = self
            .constraints
            .iter()
            .map(|c| TraitConstraint {
                trait_name: c.trait_name.clone(),
                type_args: c
                    .type_args
                    .iter()
                    .map(|t| t.normalize_with_mapping(&mut mapping, &mut next_id))
                    .collect(),
            })
            .collect();
        Scheme {
            vars: vec![],
            constraints,
            ty,
        }
    }
}

impl fmt::Display for Scheme {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.vars.is_empty() {
            write!(f, "{}", self.ty)
        } else {
            write!(f, "forall ")?;
            for (i, v) in self.vars.iter().enumerate() {
                if i > 0 {
                    write!(f, " ")?;
                }
                write!(f, "{}", v)?;
            }
            write!(f, ". {}", self.ty)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_type_var_display() {
        assert_eq!(TypeVar(0).to_string(), "a");
        assert_eq!(TypeVar(1).to_string(), "b");
        assert_eq!(TypeVar(25).to_string(), "z");
        assert_eq!(TypeVar(26).to_string(), "a1");
        assert_eq!(TypeVar(27).to_string(), "b1");
    }

    #[test]
    fn test_type_display() {
        assert_eq!(Type::Int.to_string(), "Int");
        assert_eq!(Type::fun(vec![Type::Int], Type::Bool).to_string(), "Int -> Bool");
        assert_eq!(
            Type::fun(vec![Type::fun(vec![Type::Int], Type::Int)], Type::Bool).to_string(),
            "(Int -> Int) -> Bool"
        );
        assert_eq!(Type::list(Type::Int).to_string(), "[Int]");
        assert_eq!(Type::Tuple(vec![Type::Int, Type::String]).to_string(), "(Int, String)");
        let option = TypeRef {
            id: TypeId(0),
            name: "Option".into(),
            module: None,
        };
        assert_eq!(Type::Named(option, vec![Type::Int]).to_string(), "Option<Int>");
    }

    #[test]
    fn test_free_vars() {
        let a = TypeVar(0);
        let b = TypeVar(1);

        let ty = Type::fun(vec![Type::Var(a)], Type::Var(b));
        let vars = ty.free_vars();
        assert!(vars.contains(&a));
        assert!(vars.contains(&b));
        assert_eq!(vars.len(), 2);
    }

    #[test]
    fn test_scheme_free_vars() {
        let a = TypeVar(0);
        let b = TypeVar(1);

        let scheme = Scheme::poly(vec![a], Type::fun(vec![Type::Var(a)], Type::Var(b)));
        let vars = scheme.free_vars();
        assert!(!vars.contains(&a));
        assert!(vars.contains(&b));
        assert_eq!(vars.len(), 1);
    }

    #[test]
    fn test_contains_var() {
        let a = TypeVar(0);
        let b = TypeVar(1);

        let ty = Type::fun(vec![Type::Var(a)], Type::Int);
        assert!(ty.contains_var(a));
        assert!(!ty.contains_var(b));
    }

    #[test]
    fn test_normalize() {
        let v100 = TypeVar(100);
        let v200 = TypeVar(200);
        let result = TypeRef {
            id: TypeId(0),
            name: "Result".into(),
            module: None,
        };
        let ty = Type::fun(
            vec![Type::Var(v100)],
            Type::Named(result.clone(), vec![Type::Var(v100), Type::Var(v200)]),
        );
        let normalized = ty.normalize();
        let expected = Type::fun(
            vec![Type::Var(TypeVar(0))],
            Type::Named(result, vec![Type::Var(TypeVar(0)), Type::Var(TypeVar(1))]),
        );
        assert_eq!(normalized, expected);
        assert_eq!(normalized.to_string(), "a -> Result<a, b>");
    }

    #[test]
    fn test_normalize_preserves_structure() {
        let v50 = TypeVar(50);
        let v60 = TypeVar(60);
        let ty = Type::fun(
            vec![Type::Tuple(vec![Type::Var(v50), Type::Var(v60)])],
            Type::Tuple(vec![Type::Var(v60), Type::Var(v50)]),
        );
        let normalized = ty.normalize();
        assert_eq!(normalized.to_string(), "((a, b)) -> (b, a)");
    }
}
