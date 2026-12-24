use crate::types::{Scheme, Type, TypeVar};
use std::collections::{HashMap, HashSet};

/// A substitution mapping type variables to types.
#[derive(Debug, Clone, Default)]
pub struct Subst {
    mappings: HashMap<TypeVar, Type>,
}

impl Subst {
    /// Create an empty substitution.
    pub fn new() -> Subst {
        Subst {
            mappings: HashMap::new(),
        }
    }

    /// Bind a type variable to a type.
    pub fn bind(&mut self, var: TypeVar, ty: Type) {
        self.mappings.insert(var, ty);
    }

    /// Build a substitution from a `HashMap<TypeVar, Type>`
    pub fn from_mappings(mappings: HashMap<TypeVar, Type>) -> Subst {
        Subst { mappings }
    }

    /// Apply this substitution to a type.
    pub fn apply(&self, ty: &Type) -> Type {
        match ty {
            Type::Var(v) => {
                if let Some(bound) = self.mappings.get(v) {
                    // Recursively apply to handle chains: a -> b -> Int
                    self.apply(bound)
                } else {
                    ty.clone()
                }
            }
            _ => ty.map_children(&mut |child| self.apply(child)),
        }
    }

    /// Apply this substitution to a type scheme. Bound vars are excluded from the substitution (a bound `a` in
    /// `forall a. ...` isn't replaced even if the outer subst maps `a`)
    pub fn apply_scheme(&self, scheme: &Scheme) -> Scheme {
        let bound: HashSet<TypeVar> = scheme.vars.iter().copied().collect();
        let apply = |ty: &Type| self.apply_excluding(ty, &bound);
        Scheme {
            vars: scheme.vars.clone(),
            constraints: scheme.constraints.iter().map(|c| c.map_args(apply)).collect(),
            ty: apply(&scheme.ty),
        }
    }

    /// Apply self to `ty`, treating any var in `bound` as opaque
    fn apply_excluding(&self, ty: &Type, bound: &HashSet<TypeVar>) -> Type {
        match ty {
            Type::Var(v) if bound.contains(v) => ty.clone(),
            Type::Var(v) => match self.mappings.get(v) {
                Some(bound_ty) => self.apply_excluding(bound_ty, bound),
                None => ty.clone(),
            },
            _ => ty.map_children(&mut |child| self.apply_excluding(child, bound)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_apply_scheme() {
        let mut subst = Subst::new();
        let a = TypeVar(0);
        let b = TypeVar(1);

        subst.bind(a, Type::Int);
        subst.bind(b, Type::Bool);

        let scheme = Scheme::poly(vec![a], Type::fun(vec![Type::Var(a)], Type::Var(b)));
        let result = subst.apply_scheme(&scheme);

        // a should not be substituted (cuz it's bound); b should become Bool
        assert_eq!(result.ty, Type::fun(vec![Type::Var(a)], Type::Bool));
    }
}
