//! Unification algorithm for type inference.
//!
//! Unification finds a substitution that makes two types equal.
//! This is a core part of Hindley-Milner type inference.

use ivy_syntax::Span;

use crate::subst::Subst;
use crate::types::{Type, TypeVar};
use crate::{TypeError, TypeResult};

/// Unify two types, extending an existing substitution.
pub(crate) fn unify_with_subst(t1: &Type, t2: &Type, subst: &mut Subst, span: Span) -> TypeResult<()> {
    let t1 = subst.apply(t1);
    let t2 = subst.apply(t2);

    match (&t1, &t2) {
        // Same primitive types
        (Type::Int, Type::Int)
        | (Type::Float, Type::Float)
        | (Type::Bool, Type::Bool)
        | (Type::String, Type::String)
        | (Type::Char, Type::Char)
        | (Type::Unit, Type::Unit) => Ok(()),

        // Same type variable
        (Type::Var(v1), Type::Var(v2)) if v1 == v2 => Ok(()),

        // Type variable on left: bind it
        (Type::Var(v), ty) => bind_var(*v, ty, subst, span),

        // Type variable on right: bind it
        (ty, Type::Var(v)) => bind_var(*v, ty, subst, span),

        // Function types: unify parameter and return types
        (Type::Fun(params1, r1), Type::Fun(params2, r2)) => {
            if params1.len() != params2.len() {
                return Err(TypeError::parameter_count_mismatch(
                    (t1.clone(), params1.len()),
                    (t2.clone(), params2.len()),
                    span,
                ));
            }
            for (p1, p2) in params1.iter().zip(params2.iter()) {
                unify_with_subst(p1, p2, subst, span)?;
            }
            unify_with_subst(r1, r2, subst, span)
        }

        // Tuple types: unify element-wise
        (Type::Tuple(elems1), Type::Tuple(elems2)) => {
            if elems1.len() != elems2.len() {
                return Err(TypeError::mismatch(t1.clone(), t2.clone(), span));
            }
            for (e1, e2) in elems1.iter().zip(elems2.iter()) {
                unify_with_subst(e1, e2, subst, span)?;
            }
            Ok(())
        }

        // List types: unify element types
        (Type::List(e1), Type::List(e2)) => unify_with_subst(e1, e2, subst, span),

        // Named types: must have same name and unify type arguments
        (Type::Named(n1, args1), Type::Named(n2, args2)) => {
            if n1 != n2 {
                return Err(TypeError::mismatch(t1.clone(), t2.clone(), span));
            }
            if args1.len() != args2.len() {
                return Err(TypeError::mismatch(t1.clone(), t2.clone(), span));
            }
            for (a1, a2) in args1.iter().zip(args2.iter()) {
                unify_with_subst(a1, a2, subst, span)?;
            }
            Ok(())
        }

        // Mismatch
        _ => Err(TypeError::mismatch(t1, t2, span)),
    }
}

/// Bind a type variable to a type, with occurs check.
fn bind_var(var: TypeVar, ty: &Type, subst: &mut Subst, span: Span) -> TypeResult<()> {
    // Occurs check: prevent infinite types like a = [a]
    if ty.contains_var(var) {
        return Err(TypeError::infinite_type(var, ty.clone(), span));
    }

    subst.bind(var, ty.clone());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_unify_tuple_length_mismatch() {
        let t1 = Type::Tuple(vec![Type::Int, Type::Bool]);
        let t2 = Type::Tuple(vec![Type::Int]);
        assert!(unify_with_subst(&t1, &t2, &mut Subst::new(), Span::new(0, 0)).is_err());
    }

    #[test]
    fn test_occurs_check() {
        let a = TypeVar(0);
        // a = [a] is an infinite type
        let result = unify_with_subst(
            &Type::Var(a),
            &Type::list(Type::Var(a)),
            &mut Subst::new(),
            Span::new(0, 0),
        );
        assert!(result.is_err());
    }
}
