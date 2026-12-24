use super::values::{check_clause, check_clause_coverage, clause_arity, clauses_by_name};
use crate::error::HeadProblem;
use crate::evidence::Wanted;
use crate::infer::{substitute_type, Expected};
use crate::registry::{ImplInfo, TraitInfo, TypeKind};
use crate::subst::Subst;
use crate::types::{TraitConstraint, TraitRef, Type, TypeVar};
use crate::{ir, unify, ImplId, Scheme, Target, TypeChecker, TypeEnv, TypeError, TypeResult};
use ivy_syntax::decl::{Constraint, Decl, FnDecl, TraitItem};
use ivy_syntax::pattern::Pattern;
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{Ident, Span, Spanned, SHOW_ALIAS, SHOW_METHOD};
use std::collections::{HashMap, HashSet};
use std::mem;

pub(crate) fn check_trait_decl(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    name: &Ident,
    params: &[Ident],
    items: &[TraitItem],
    span: Span,
) -> TypeResult<()> {
    if params.len() != 1 {
        return Err(TypeError::multi_param_trait_unsupported(&name.name, params.len(), span));
    }
    let param_name = params[0].name.clone();
    let param_var = checker.fresh_var();
    let param_ty = Type::Var(param_var);

    let trait_ref = TraitRef {
        id: checker.registry.id_to_register(&name.name),
        name: name.name.as_str().into(),
    };
    let trait_constraint = TraitConstraint {
        trait_ref: trait_ref.clone(),
        type_args: vec![param_ty.clone()],
    };

    let mut method_schemes: HashMap<String, Scheme> = HashMap::new();
    let mut defaults: HashSet<String> = HashSet::new();

    for item in items {
        let (m_name, method_ty) = match item {
            TraitItem::Signature {
                name: m_name,
                ty,
                as_written: _,
                span: _,
            } => {
                let mut scope: HashMap<String, Type> = HashMap::new();
                scope.insert(param_name.clone(), param_ty.clone());
                let method_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut scope))?;
                (m_name, method_ty)
            }
            TraitItem::DefaultImpl(fn_decl) => {
                // A default's signature comes from its first clause; the others are checked against it
                if !defaults.insert(fn_decl.name.name.clone()) {
                    continue;
                }
                let mut scope: HashMap<String, Type> = HashMap::new();
                scope.insert(param_name.clone(), param_ty.clone());
                let result_ty = match &fn_decl.return_ty {
                    Some(rt) => checker.type_expr_to_type_scoped(&rt.node, env, Some(&mut scope))?,
                    None => checker.fresh_type(),
                };
                let mut param_tys = Vec::with_capacity(fn_decl.params.len());
                for param in &fn_decl.params {
                    param_tys.push(match &param.ty {
                        Some(ann) => checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut scope))?,
                        None => checker.fresh_type(),
                    });
                }
                (&fn_decl.name, Type::fun(param_tys, result_ty))
            }
        };
        if !method_ty.contains_var(param_var) {
            return Err(TypeError::TraitTypeNotUsed {
                trait_name: name.name.clone(),
                method: m_name.name.clone(),
                param: param_name,
                span: m_name.span,
            });
        }
        let scheme = Scheme::poly_with_constraints(vec![param_var], vec![trait_constraint.clone()], method_ty);
        method_schemes.insert(m_name.name.clone(), scheme);
    }

    let info = TraitInfo {
        name: trait_ref.name,
        param: param_var,
        methods: method_schemes,
        defaults,
    };
    let id = checker.registry.register_trait(info);
    for (m_name, scheme) in &checker.registry.trait_info(id).methods {
        let target = Target::Method(id, m_name.as_str().into());
        if m_name == SHOW_METHOD {
            env.insert(SHOW_ALIAS.to_string(), target.clone(), scheme.clone());
        }
        env.insert(m_name.clone(), target, scheme.clone());
    }
    Ok(())
}

/// An impl, and what its head calls each of its type variables
pub(crate) type ImplHead = (ImplId, Vec<(TypeVar, String)>);

pub(crate) fn check_impl_heads(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    decls: &[Spanned<Decl>],
) -> TypeResult<HashMap<usize, ImplHead>> {
    let mut heads = HashMap::new();
    for (i, decl) in decls.iter().enumerate() {
        if let Decl::Impl {
            trait_name,
            for_type,
            where_clause,
            methods: _,
            span,
        } = &decl.node
        {
            let head = check_impl_head(checker, env, trait_name, for_type, where_clause, *span)?;
            heads.insert(i, head);
        }
    }
    Ok(heads)
}

fn check_impl_head(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    trait_name: &Ident,
    for_type: &Spanned<TypeExpr>,
    where_clause: &[Constraint],
    span: Span,
) -> TypeResult<ImplHead> {
    let Some(trait_id) = checker.registry.trait_id(&trait_name.name) else {
        return Err(TypeError::unknown_trait(&trait_name.name, trait_name.span));
    };

    let mut head_scope: HashMap<String, Type> = HashMap::new();
    let head = checker.type_expr_to_type_scoped(&for_type.node, env, Some(&mut head_scope))?;

    if matches!(head, Type::Var(_)) {
        return Err(TypeError::blanket_impl_unsupported(&trait_name.name, for_type.span));
    }

    let args = head.args();
    let general = head.general_form();
    if let Some(index) = (0..args.len()).find(|&i| !matches!(args[i], Type::Var(_)) || args[..i].contains(&args[i])) {
        let alias = |written: &TypeExpr| match written {
            TypeExpr::Named(name) | TypeExpr::Apply { base: name, args: _ } => {
                let id = TypeChecker::resolve_type(name, env).ok()?;
                matches!(checker.registry.type_def(id).kind, TypeKind::Alias(_)).then(|| name.to_string())
            }
            TypeExpr::Var(_)
            | TypeExpr::Function { params: _, result: _ }
            | TypeExpr::Tuple { elements: _ }
            | TypeExpr::List { element: _ }
            | TypeExpr::Unit => None,
        };
        let (written, ty) = match &for_type.node {
            head_expr if alias(head_expr).is_some() => (for_type, &head),
            TypeExpr::Function { params, result } => (params.get(index).unwrap_or(result), args[index]),
            TypeExpr::Tuple { elements: written } | TypeExpr::Apply { base: _, args: written } => {
                (&written[index], args[index])
            }
            TypeExpr::List { element } => (&**element, args[index]),
            TypeExpr::Named(_) | TypeExpr::Var(_) | TypeExpr::Unit => (for_type, &head),
        };
        let problem = match (alias(&written.node), ty) {
            (Some(name), _) => HeadProblem::Alias {
                name,
                ty: ty.normalize(),
            },
            (None, Type::Var(_)) => HeadProblem::Repeated,
            (None, _) => HeadProblem::Fixed,
        };
        return Err(TypeError::ImplHeadTooSpecific {
            trait_name: trait_name.name.clone(),
            head: head.normalize(),
            general,
            problem,
            span: written.span,
        });
    }

    let mut where_constraints = Vec::with_capacity(where_clause.len());
    for c in where_clause {
        let arg_ty = checker.type_expr_to_type_scoped(&c.type_arg.node, env, Some(&mut head_scope))?;
        let Some(needed) = checker.registry.trait_id(&c.trait_name.name) else {
            return Err(TypeError::unknown_trait(&c.trait_name.name, c.trait_name.span));
        };
        where_constraints.push(TraitConstraint {
            trait_ref: checker.registry.trait_ref(needed),
            type_args: vec![arg_ty],
        });
    }

    if let Some(existing) = checker.registry.find_impl(trait_id, &head) {
        return Err(TypeError::OverlappingImpls {
            trait_name: trait_name.name.clone(),
            head: general,
            span,
            existing_span: checker.registry.impl_info(existing).span,
        });
    }

    let impl_id = checker.registry.register_impl(ImplInfo {
        trait_id,
        head,
        where_constraints,
        span,
    });
    let head_names = head_scope
        .into_iter()
        .filter_map(|(name, ty)| match ty {
            Type::Var(var) => Some((var, name)),
            _ => None,
        })
        .collect();
    Ok((impl_id, head_names))
}

pub(crate) fn check_impl_methods(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    (impl_id, head_names): &ImplHead,
    trait_name: &Ident,
    for_type_span: Span,
    methods: &[Spanned<FnDecl>],
) -> TypeResult<ir::ImplDef> {
    let ImplInfo {
        trait_id,
        head,
        where_constraints,
        span,
    } = &checker.registry.impl_info(*impl_id).clone();
    let trait_info = checker.registry.trait_info(*trait_id).clone();
    let by_name = clauses_by_name(methods.iter().map(|method| Some(&method.node)))?;
    let mut provided: HashSet<String> = HashSet::new();
    let mut method_irs = Vec::with_capacity(by_name.len());
    for (m_name, clauses) in by_name {
        let first = clauses[0];
        let trait_method_scheme = trait_info
            .methods
            .get(m_name)
            .ok_or_else(|| TypeError::unknown_method(&trait_name.name, m_name, first.name.span))?;

        let mut rename: HashMap<TypeVar, Type> = HashMap::new();
        for v in head.free_vars() {
            rename.insert(v, checker.fresh_type());
        }
        let method_head = substitute_type(head, &rename);
        let fresh = Subst::from_mappings(rename.clone());
        let given = where_constraints.iter().map(|need| need.apply(&fresh)).collect();
        let specialize = HashMap::from([(trait_info.param, method_head)]);
        let rigid = head_names
            .iter()
            .filter_map(|(var, written)| match rename.get(var) {
                Some(Type::Var(fresh)) => Some((*fresh, format!("`{written}`"))),
                _ => None,
            })
            .collect();
        let method = MethodCheck {
            trait_ref: checker.registry.trait_ref(*trait_id),
            name: m_name,
            owner: MethodOwner::Impl,
            expected: substitute_type(&trait_method_scheme.ty, &specialize),
            because: Some(for_type_span),
            given,
            fresh: rename,
            rigid,
        };
        method_irs.push(check_method(checker, env, &clauses, &method)?);
        provided.insert(m_name.to_string());
    }

    let mut trait_method_names: Vec<&String> = trait_info.methods.keys().collect();
    trait_method_names.sort();
    for m_name in trait_method_names {
        if provided.contains(m_name) {
            continue;
        }
        if !trait_info.defaults.contains(m_name) {
            return Err(TypeError::missing_method(&trait_name.name, m_name, *span));
        }
    }
    Ok(ir::ImplDef {
        id: *impl_id,
        trait_id: *trait_id,
        head: head.clone(),
        methods: method_irs,
        span: *span,
    })
}

pub(crate) fn check_trait_defaults(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    name: &Ident,
    params: &[Ident],
    trait_items: &[TraitItem],
) -> TypeResult<Option<ir::Item>> {
    let defaults = clauses_by_name(trait_items.iter().map(|item| match item {
        TraitItem::DefaultImpl(fn_decl) => Some(fn_decl),
        TraitItem::Signature { .. } => None,
    }))?;
    if defaults.is_empty() {
        return Ok(None);
    }
    let trait_id = checker
        .registry
        .trait_id(&name.name)
        .expect("a trait is registered before its defaults are checked");
    let trait_ref = checker.registry.trait_ref(trait_id);
    let trait_info = checker.registry.trait_info(trait_id).clone();
    let mut methods = Vec::with_capacity(defaults.len());
    for (m_name, clauses) in defaults {
        let param = checker.fresh_var();
        let fresh = HashMap::from([(trait_info.param, Type::Var(param))]);
        let expected = substitute_type(&trait_info.methods[m_name].ty, &fresh);

        let mut parts: Vec<(&Type, Option<String>)> = Vec::new();
        let mut signature = &expected;
        if let Type::Fun(param_tys, result) = &expected {
            for (param_ty, declared) in param_tys.iter().zip(&clauses[0].params) {
                let named = match (param_ty, &declared.pattern.node) {
                    (Type::Var(_), Pattern::Var(ident)) => Some(format!("the type of `{}`", ident.name)),
                    _ => None,
                };
                parts.push((param_ty, named));
            }
            signature = result;
        }
        parts.push((
            signature,
            matches!(signature, Type::Var(_)).then(|| "its result".to_string()),
        ));
        let mut rigid: Vec<(TypeVar, String)> = Vec::new();
        for (ty, named) in parts {
            let mut vars: Vec<TypeVar> = ty.free_vars().into_iter().collect();
            vars.sort_by_key(|var| var.0);
            for var in vars {
                if rigid.iter().any(|(seen, _)| *seen == var) {
                    continue;
                }
                let what = match &named {
                    _ if var == param => format!("`{}`", params[0].name),
                    Some(named) => named.clone(),
                    None => "a type in its signature".to_string(),
                };
                rigid.push((var, what));
            }
        }

        let method = MethodCheck {
            trait_ref: trait_ref.clone(),
            name: m_name,
            owner: MethodOwner::TraitDefault,
            expected,
            because: None,
            given: vec![TraitConstraint {
                trait_ref: trait_ref.clone(),
                type_args: vec![Type::Var(param)],
            }],
            fresh,
            rigid,
        };
        methods.push(check_method(checker, env, &clauses, &method)?);
    }
    Ok(Some(ir::Item::Trait(ir::TraitDef {
        trait_id,
        defaults: methods,
    })))
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum MethodOwner {
    Impl,
    TraitDefault,
}

struct MethodCheck<'a> {
    trait_ref: TraitRef,
    name: &'a str,
    owner: MethodOwner,
    expected: Type,
    because: Option<Span>,
    given: Vec<TraitConstraint>,
    fresh: HashMap<TypeVar, Type>,
    /// Variables the body must leave open and distinct, each with how an error names it
    rigid: Vec<(TypeVar, String)>,
}

/// Check a method against its trait's signature. Accepted or not, the solver gets back the substitution, constraints
/// and field obligations it had. An accepted method also leaves the constraints that wait for a type of the
/// environment, before the ones that already waited
fn check_method(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    clauses: &[&FnDecl],
    method: &MethodCheck,
) -> TypeResult<ir::Method> {
    let outer_subst = checker.solver.subst.clone();
    let outer_constraints = mem::take(&mut checker.solver.constraints);
    let outer_obligations = mem::take(&mut checker.solver.field_obligations);
    let checked = check_method_clauses(checker, env, clauses, method, &outer_subst);
    let solver = &mut checker.solver;
    if checked.is_err() {
        solver.constraints.clear();
    }
    solver.subst = outer_subst;
    solver.constraints.extend(outer_constraints);
    solver.field_obligations = outer_obligations;
    checked
}

fn check_rigid(checker: &TypeChecker, method: &MethodCheck, span: Span) -> TypeResult<()> {
    let MethodCheck { trait_ref, name, .. } = method;
    let mut open: HashMap<TypeVar, &String> = HashMap::new();
    let narrowed = method
        .rigid
        .iter()
        .find_map(|(var, what)| match checker.finalize(&Type::Var(*var)) {
            Type::Var(solved) => open
                .insert(solved, what)
                .map(|same| (what, format!("the same as {same}"))),
            ty => Some((what, format!("`{}`", ty.normalize()))),
        });
    let Some((what, ty)) = narrowed else {
        return Ok(());
    };
    let (method, help) = match method.owner {
        MethodOwner::Impl => (
            format!("`{name}` in this `{trait_ref}` impl"),
            "an impl has to work for every type its head allows. ask for a trait it needs with `where`".to_string(),
        ),
        MethodOwner::TraitDefault => (
            format!("the default `{name}` of `{trait_ref}`"),
            format!("a default has to work for every type with an impl; write `{name}` in the impls it fits"),
        ),
    };
    Err(TypeError::MethodNarrows {
        method,
        what: what.clone(),
        ty,
        help,
        span,
    })
}

fn check_method_clauses(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    clauses: &[&FnDecl],
    method: &MethodCheck,
    outer_subst: &Subst,
) -> TypeResult<ir::Method> {
    let MethodCheck {
        trait_ref,
        name,
        owner,
        expected,
        because,
        given,
        fresh,
        rigid,
    } = method;
    let arity = clause_arity(clauses)?;
    if let Type::Fun(params, _) = expected {
        if params.len() != arity {
            return Err(TypeError::MethodArityMismatch {
                trait_name: trait_ref.to_string(),
                method: name.to_string(),
                expected: params.len(),
                found: arity,
                span: clauses[0].name.span,
            });
        }
    }
    let mut checked = Vec::with_capacity(clauses.len());
    for clause in clauses {
        let expected_here = Expected {
            ty: expected,
            because: *because,
        };
        let (clause_ir, actual_ty) = check_clause(checker, clause, Some(expected_here), None, env)?;
        unify::unify_with_subst(expected, &actual_ty, &mut checker.solver.subst, clause.name.span).map_err(|_| {
            TypeError::method_signature_mismatch(
                &trait_ref.name,
                name,
                checker.finalize(expected),
                checker.finalize(&actual_ty),
                clause.name.span,
            )
        })?;
        check_rigid(checker, method, clause.span)?;
        checked.push(clause_ir);
    }
    checker.resolve_field_obligations()?;
    check_rigid(checker, method, clauses[0].span)?;

    let mut left = Vec::new();
    for wanted in mem::take(&mut checker.solver.constraints) {
        left.extend(checker.simplify(wanted, given)?);
    }
    let open: HashSet<TypeVar> = rigid
        .iter()
        .flat_map(|(var, _)| checker.solver.subst.apply(&Type::Var(*var)).free_vars())
        .collect();
    for Wanted {
        id: _,
        constraint,
        span,
    } in &left
    {
        let argument = constraint.type_args.first().cloned().unwrap_or(Type::Unit);
        if argument.free_vars().is_disjoint(&open) {
            continue;
        }
        return Err(match owner {
            MethodOwner::Impl => {
                let written = rigid.iter().find_map(|(var, what)| {
                    (checker.solver.subst.apply(&Type::Var(*var)) == argument)
                        .then(|| what.trim_matches('`').to_string())
                });
                TypeError::ImplNeedsWhere {
                    needed: format!(
                        "{}<{}>",
                        constraint.trait_ref,
                        written.unwrap_or_else(|| argument.normalize().to_string())
                    ),
                    span: *span,
                }
            }
            // TODO(gtr): a default can only lean on its own trait. superclasses would let it ask for more
            MethodOwner::TraitDefault if constraint.trait_ref != *trait_ref => TypeError::DefaultNeedsAnotherTrait {
                trait_name: trait_ref.to_string(),
                method: name.to_string(),
                needed: constraint.trait_ref.to_string(),
                span: *span,
            },
            MethodOwner::TraitDefault => TypeError::no_impl_found(&trait_ref.name, argument.normalize(), *span),
        });
    }
    if !left.is_empty() {
        // A variable of the environment can have met one of this scope's, which is gone once the method is checked
        let env_vars = env.free_vars();
        let outer = env_vars
            .iter()
            .filter_map(|&var| match checker.solver.subst.apply(&Type::Var(var)) {
                Type::Var(inner) if inner != var => Some((inner, Type::Var(var))),
                _ => None,
            })
            .collect();
        let outer = Subst::from_mappings(outer);
        for wanted in &mut left {
            wanted.constraint = wanted.constraint.apply(&outer);
        }
        let method_subst = mem::replace(&mut checker.solver.subst, outer_subst.clone());
        checker.settle(left, &[], &env_vars)?;
        checker.solver.subst = method_subst;
    }

    check_clause_coverage(checker, &clauses[0].name, &checked)?;
    for clause in &mut checked {
        clause.zonk(ir::Solved {
            subst: &checker.solver.subst,
            evidence: &checker.solver.evidence,
        });
    }
    // The method was checked against fresh copies of the declared variables; name them as declared
    let declared = Subst::from_mappings(
        fresh
            .iter()
            .filter_map(|(declared, fresh)| match checker.solver.subst.apply(fresh) {
                Type::Var(solved) => Some((solved, Type::Var(*declared))),
                _ => None,
            })
            .collect(),
    );
    for clause in &mut checked {
        clause.zonk(ir::Solved {
            subst: &declared,
            evidence: &checker.solver.evidence,
        });
    }
    let ty = declared.apply(&checker.finalize(expected));
    Ok(ir::Method {
        name: (*name).into(),
        ty,
        arity,
        clauses: checked.into(),
    })
}
