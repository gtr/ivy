use crate::subst::Subst;
use crate::{TraitId, TypeId};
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

#[derive(Debug, Clone)]
pub struct TraitRef {
    pub id: TraitId,
    pub name: Arc<str>,
}

impl PartialEq for TraitRef {
    fn eq(&self, other: &Self) -> bool {
        self.id == other.id
    }
}

impl Eq for TraitRef {}

impl fmt::Display for TraitRef {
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
        if let Type::Var(v) = self {
            vars.insert(*v);
        }
        self.for_each_child(&mut |child| child.collect_free_vars(vars));
    }

    /// Check if this type contains the given type variable.
    pub fn contains_var(&self, v: TypeVar) -> bool {
        let mut found = *self == Type::Var(v);
        self.for_each_child(&mut |child| found = found || child.contains_var(v));
        found
    }

    fn for_each_child<'a>(&'a self, visit: &mut impl FnMut(&'a Type)) {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit | Type::Var(_) => {}
            Type::Fun(params, result) => {
                params.iter().for_each(&mut *visit);
                visit(result);
            }
            Type::Tuple(elems) => elems.iter().for_each(visit),
            Type::List(elem) => visit(elem),
            Type::Named(_, args) => args.iter().for_each(visit),
        }
    }

    /// The order counts: `normalize` names variables in the order it meets them
    pub(crate) fn map_children(&self, map: &mut impl FnMut(&Type) -> Type) -> Type {
        match self {
            Type::Int | Type::Float | Type::Bool | Type::String | Type::Char | Type::Unit | Type::Var(_) => {
                self.clone()
            }
            Type::Fun(params, result) => Type::fun(params.iter().map(&mut *map).collect(), map(result)),
            Type::Tuple(elems) => Type::Tuple(elems.iter().map(map).collect()),
            Type::List(elem) => Type::list(map(elem)),
            Type::Named(name, args) => Type::Named(name.clone(), args.iter().map(map).collect()),
        }
    }

    /// What this type's constructor is applied to: the parameters, then the result, for a function
    pub fn args(&self) -> Vec<&Type> {
        let mut args = Vec::new();
        self.for_each_child(&mut |child| args.push(child));
        args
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
        if let Type::Named(r, _) = self {
            refs.push(r);
        }
        self.for_each_child(&mut |child| child.named_refs(refs));
    }

    pub(crate) fn qualify(&self, qualified: &impl Fn(&TypeRef) -> bool) -> Type {
        let mut ty = self.map_children(&mut |child| child.qualify(qualified));
        if let Type::Named(r, _) = &mut ty {
            if let Some(module) = r.module.clone().filter(|_| qualified(r)) {
                r.name = format!("{module}.{}", r.name).into();
                r.module = None;
            }
        }
        ty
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
            Type::Var(v) => {
                let normalized = *mapping.entry(*v).or_insert_with(|| {
                    let id = *next_id;
                    *next_id += 1;
                    TypeVar(id)
                });
                Type::Var(normalized)
            }
            _ => self.map_children(&mut |child| child.normalize_with_mapping(mapping, next_id)),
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
    pub trait_ref: TraitRef,
    pub type_args: Vec<Type>,
}

impl TraitConstraint {
    pub(crate) fn map_args(&self, map: impl FnMut(&Type) -> Type) -> TraitConstraint {
        TraitConstraint {
            trait_ref: self.trait_ref.clone(),
            type_args: self.type_args.iter().map(map).collect(),
        }
    }
}

impl fmt::Display for TraitConstraint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}<", self.trait_ref)?;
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
        let constraints = self.constraints.iter().map(|c| c.apply(&subst)).collect();

        (ty, constraints)
    }

    pub fn normalize(&self) -> Scheme {
        let mut mapping = HashMap::new();
        let mut next_id = 0;
        let ty = self.ty.normalize_with_mapping(&mut mapping, &mut next_id);
        let constraints = self
            .constraints
            .iter()
            .map(|c| c.map_args(|t| t.normalize_with_mapping(&mut mapping, &mut next_id)))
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
    fn test_scheme_free_vars() {
        let a = TypeVar(0);
        let b = TypeVar(1);

        let scheme = Scheme::poly(vec![a], Type::fun(vec![Type::Var(a)], Type::Var(b)));
        let vars = scheme.free_vars();
        assert!(!vars.contains(&a));
        assert!(vars.contains(&b));
        assert_eq!(vars.len(), 1);
    }
}
