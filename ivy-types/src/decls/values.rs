use crate::error::{Duplicate, LetFix, TypeWarning};
use crate::evidence::{Member, Wanted};
use crate::infer::Expected;
use crate::patterns::{self, Unreachable};
use crate::types::{TraitConstraint, Type, TypeVar};
use crate::{ir, unify, Binding, DefId, MissingIn, Scheme, Target, TypeChecker, TypeEnv, TypeError, TypeResult};
use ivy_syntax::decl::{Decl, FnBody, FnDecl};
use ivy_syntax::expr::Expr;
use ivy_syntax::pattern::{collect_pattern_idents, Pattern};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{Ident, Span, Spanned};
use std::collections::{HashMap, HashSet};
use std::mem;
use std::rc::Rc;

pub(crate) fn define_values<'d>(
    checker: &mut TypeChecker,
    decls: &'d [Spanned<Decl>],
) -> TypeResult<HashMap<&'d str, Vec<&'d FnDecl>>> {
    let clauses: HashMap<&str, Vec<&FnDecl>> = clauses_by_name(decls.iter().map(|decl| match &decl.node {
        Decl::Fn(fn_decl) => Some(fn_decl),
        _ => None,
    }))?
    .into_iter()
    .collect();
    let mut defined: HashMap<&str, Span> = HashMap::new();
    for decl in decls {
        let mut idents = Vec::new();
        match &decl.node {
            Decl::TypeSig { name, .. } => {
                checker.define_value(name);
            }
            Decl::Fn(FnDecl { name, .. }) => {
                let is_first_clause = clauses[name.name.as_str()][0].name.span == name.span;
                idents.extend(is_first_clause.then_some(name));
            }
            Decl::Let { pattern, .. } => collect_pattern_idents(&pattern.node, &mut idents),
            Decl::Module { .. }
            | Decl::Import { .. }
            | Decl::Type { .. }
            | Decl::Trait { .. }
            | Decl::Impl { .. }
            | Decl::Measure { .. } => {}
        }
        for ident in idents {
            if let Some(earlier_span) = defined.insert(&ident.name, ident.span) {
                return Err(TypeError::DuplicateValue {
                    name: ident.name.clone(),
                    duplicate: Duplicate::Name,
                    span: ident.span,
                    earlier_span,
                });
            }
            checker.define_value(ident);
        }
    }
    Ok(clauses)
}

pub(crate) fn check_signature(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    name: &Ident,
    ty: &Spanned<TypeExpr>,
) -> TypeResult<()> {
    let mut scope = HashMap::new();
    let sig_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut scope))?;
    let final_ty = checker.finalize(&sig_ty);
    // Apply the substitution to the env so generalization sees solved
    // vars correctly (otherwise constraints would reference stale vars).
    *env = env.apply(&checker.solver.subst);
    let scheme = env.generalize(&final_ty);
    env.insert(name.name.clone(), Target::Def(checker.value_def(&name.name)), scheme);
    Ok(())
}

pub(crate) fn check_let(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    is_mut: bool,
    pattern: &Spanned<Pattern>,
    ty: Option<&Spanned<TypeExpr>>,
    value: &Spanned<Expr>,
    span: Span,
) -> TypeResult<ir::Item> {
    let existing_scheme = if let Pattern::Var(ident) = &pattern.node {
        env.get(&ident.name).cloned()
    } else {
        None
    };

    let earlier = checker.solver.constraints.len();
    let mut value_ir = checker.check_annotated(value, ty, env)?;
    let value_ty = value_ir.ty.clone();

    if let Some(existing) = existing_scheme {
        let (existing_ty, _) = checker.instantiate(&existing, span);
        unify::unify_with_subst(&value_ty, &existing_ty, &mut checker.solver.subst, span)?;
    }
    let (pattern_ir, bindings) = checker.infer_pattern(pattern, &value_ty, env)?;
    checker.check_irrefutable(&pattern_ir, MissingIn::Let)?;
    // A name with a signature has to have that type, whichever part of the pattern binds it. The one name
    // of a plain `let` was held to its signature above
    let signed = bindings.iter().filter(|_| !matches!(pattern.node, Pattern::Var(_)));
    for (name, binding) in signed {
        if let Some(existing) = env.get(name).cloned() {
            let (existing_ty, _) = checker.instantiate(&existing, span);
            unify::unify_with_subst(&binding.scheme.ty, &existing_ty, &mut checker.solver.subst, span)?;
        }
    }

    checker.resolve_field_obligations()?;

    let binder = if let Pattern::Var(ident) = &pattern.node {
        let final_ty = checker.finalize(&value_ty);
        *env = env.apply(&checker.solver.subst);
        let mut env_vars = env.free_vars();
        let mut ty_vars: Vec<TypeVar> = final_ty.free_vars().difference(&env_vars).copied().collect();
        if is_mut {
            // An assignment has to give the type every reader sees. The variables stay open for the first
            // use to fix, as a lambda's parameter types do
            checker
                .solver
                .open_muts
                .extend(ty_vars.iter().map(|&var| (var, ident.clone())));
            env_vars.extend(ty_vars.drain(..));
        }
        let is_written_function = matches!(
            value_ir.kind,
            ir::ExprKind::Lambda(_)
                | ir::ExprKind::Var {
                    target: _,
                    name: _,
                    evidence: _,
                }
        );
        let params = match &final_ty {
            Type::Fun(params, _) if is_written_function => Some(params.clone()),
            _ => None,
        };
        let mut open = Vec::new();
        for wanted in checker.solver.constraints.split_off(earlier) {
            open.extend(checker.simplify(wanted, &[])?);
        }
        let mut constraints: Vec<TraitConstraint> = Vec::new();
        for Wanted {
            id: _,
            constraint,
            span,
        } in &open
        {
            if !constraint.type_vars().any(|var| ty_vars.contains(&var)) {
                continue;
            }
            // An impl is passed at each use and a value computed once has no use to take it from. A
            // trait without methods passes nothing: such a value is computed once and still fits every type
            if params.is_none() && checker.registry.is_passed(constraint) {
                return Err(TypeError::LetNeedsType {
                    name: ident.name.clone(),
                    trait_name: constraint.trait_ref.to_string(),
                    fix: match &final_ty {
                        Type::Fun(params, _) => LetFix::Lambda { params: params.len() },
                        _ => LetFix::Type,
                    },
                    span: ident.span,
                    needed_by: Some(*span),
                });
            }
            if !constraints.contains(constraint) {
                constraints.push(constraint.clone());
            }
        }
        checker.settle(open, &constraints, &env_vars)?;
        let takes_impls = checker.registry.passed(&constraints).next().is_some();
        // The evaluator makes the function at each use, from a lambda: `let same = show;` is taken as
        // `let same = fn (argument) => show(argument);`
        if let (
            Some(params),
            ir::ExprKind::Var {
                target: _,
                name: _,
                evidence: _,
            },
            Type::Fun(_, result),
            true,
        ) = (params, &value_ir.kind, &final_ty, takes_impls)
        {
            let (ty, result, span) = (value_ir.ty.clone(), (**result).clone(), value_ir.span);
            let (patterns, args) = params
                .into_iter()
                .map(|param| checker.fresh_parameter("argument", param, span))
                .unzip();
            let body = ir::Expr {
                kind: ir::ExprKind::Call {
                    callee: Box::new(value_ir),
                    args,
                },
                ty: result,
                span,
            };
            let lambda = ir::Lambda { params: patterns, body };
            value_ir = ir::Expr {
                kind: ir::ExprKind::Lambda(Rc::new(lambda)),
                ty,
                span,
            };
        }
        let scheme = Scheme::poly_with_constraints(ty_vars, constraints, final_ty);
        let id = checker.value_def(&ident.name);
        if is_mut {
            checker.registry.mutable_defs.insert(id);
        }
        env.insert(ident.name.clone(), Target::Def(id), scheme.clone());
        ir::LetBinder::Def(id, scheme)
    } else {
        *env = env.apply(&checker.solver.subst);
        let env_vars = env.free_vars();
        let bound: HashSet<TypeVar> = bindings
            .iter()
            .flat_map(|(_, binding)| checker.finalize(&binding.scheme.ty).free_vars())
            .filter(|var| !env_vars.contains(var))
            .collect();
        for wanted in checker.solver.constraints.split_off(earlier) {
            let open = checker.simplify(wanted, &[])?;
            for Wanted {
                id: _,
                constraint,
                span,
            } in &open
            {
                if constraint.type_vars().any(|var| bound.contains(&var)) {
                    return Err(TypeError::ambiguous_constraint(constraint.clone(), *span));
                }
            }
            checker.settle(open, &[], &env_vars)?;
        }
        // The names a pattern binds are definitions like any other, but not generalised: each has the one
        // type its part of the value has
        let mut defs = Vec::with_capacity(bindings.len());
        for (name, binding) in bindings {
            let Target::Local(local) = binding.target else {
                unreachable!("a pattern binds `{name}` to a local");
            };
            let id = checker.value_def(&name);
            let scheme = Scheme::mono(checker.finalize(&binding.scheme.ty));
            if is_mut {
                checker.registry.mutable_defs.insert(id);
                let named = Ident::new(name.as_str(), pattern.span);
                let open = scheme.ty.free_vars().into_iter().filter(|var| bound.contains(var));
                checker.solver.open_muts.extend(open.map(|var| (var, named.clone())));
            }
            env.insert(name, Target::Def(id), scheme.clone());
            defs.push(ir::PatternDef { local, def: id, scheme });
        }
        ir::LetBinder::Pattern {
            pattern: pattern_ir,
            defs,
        }
    };
    Ok(ir::Item::Let(ir::LetDef {
        binder,
        mutability: ir::Mutability::of_let(is_mut),
        value: value_ir,
        span,
    }))
}

/// Clauses grouped by name, in the order they are written
/// `None` stands for anything else between two clauses, and ends the group
pub(super) fn clauses_by_name<'a>(
    clauses: impl IntoIterator<Item = Option<&'a FnDecl>>,
) -> TypeResult<Vec<(&'a str, Vec<&'a FnDecl>)>> {
    let mut by_name: Vec<(&str, Vec<&FnDecl>)> = Vec::new();
    let mut first_spans: HashMap<&str, Span> = HashMap::new();
    let mut open = None;
    for clause in clauses {
        let previous = mem::replace(&mut open, clause.map(|clause| clause.name.name.as_str()));
        let Some(clause) = clause else { continue };
        let Ident { name, span } = &clause.name;
        match by_name.last_mut() {
            Some((_, group)) if previous == Some(name.as_str()) => group.push(clause),
            _ => {
                if let Some(earlier_span) = first_spans.insert(name, *span) {
                    return Err(TypeError::DuplicateValue {
                        name: name.clone(),
                        duplicate: Duplicate::Clauses,
                        span: *span,
                        earlier_span,
                    });
                }
                by_name.push((name, vec![clause]));
            }
        }
    }
    Ok(by_name)
}

/// Check one clause against the function type its context knows, if any; `own` names the function itself in its body
///
/// Returns the clause and its function type
pub(super) fn check_clause(
    checker: &mut TypeChecker,
    fn_decl: &FnDecl,
    expected: Option<Expected>,
    own: Option<(&str, DefId)>,
    env: &TypeEnv,
) -> TypeResult<(ir::Clause, Type)> {
    let mut scope = HashMap::new();
    let because = expected.and_then(|expected| expected.because);
    let expected = expected.map(|expected| expected.ty.clone());
    let params = checker.check_params(&fn_decl.params, expected, because, &mut scope, env)?;
    let (return_ty, because) = match &fn_decl.return_ty {
        Some(ann) => (
            checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut scope))?,
            Some(ann.span),
        ),
        // The context's reason explains the parameters; the result type comes from elsewhere, such as a trait signature
        None => (params.result.clone().unwrap_or_else(|| checker.fresh_type()), None),
    };
    let fn_ty = Type::fun(params.types, return_ty.clone());

    let mut bindings = params.bindings;
    if let Some((name, id)) = own {
        let binding = Binding {
            target: Target::Def(id),
            scheme: Scheme::mono(fn_ty.clone()),
        };
        bindings.push((name.to_string(), binding));
    }
    let body_env = env.extend(bindings);
    let expected = Expected {
        ty: &return_ty,
        because,
    };
    let (guard, body) = match &fn_decl.body {
        FnBody::Expr(expr) => (None, checker.check(expr, expected, &body_env)?),
        FnBody::Guarded(guarded) => (
            Some(checker.check_condition(&guarded.guard, &body_env)?),
            checker.check(&guarded.body, expected, &body_env)?,
        ),
    };
    let clause = ir::Clause {
        params: params.patterns,
        guard,
        body,
        span: fn_decl.span,
    };
    Ok((clause, fn_ty))
}

pub(super) fn check_clause_coverage(checker: &mut TypeChecker, name: &Ident, clauses: &[ir::Clause]) -> TypeResult<()> {
    let rows: Vec<patterns::Row> = clauses
        .iter()
        .map(|clause| patterns::Row {
            patterns: &clause.params,
            guard: clause.guard.as_ref(),
        })
        .collect();
    for Unreachable { row, covered_by } in patterns::unreachable_rows(&rows, &checker.registry) {
        checker.scope.warnings.push(TypeWarning::UnreachableClause {
            name: name.name.clone(),
            span: clauses[row].span,
            covered_by: covered_by.map(|earlier| clauses[earlier].span),
        });
    }
    let position = MissingIn::Clauses {
        name: name.name.clone(),
    };
    patterns::check_coverage(&rows, position, name.span, checker)
}

pub(super) fn clause_arity(clauses: &[&FnDecl]) -> TypeResult<usize> {
    let first = clauses[0];
    match clauses.iter().find(|clause| clause.params.len() != first.params.len()) {
        Some(clause) => Err(TypeError::ClauseArityMismatch {
            name: clause.name.name.clone(),
            expected: first.params.len(),
            found: clause.params.len(),
            span: clause.name.span,
            first_span: first.name.span,
        }),
        None => Ok(first.params.len()),
    }
}

fn check_fn(
    checker: &mut TypeChecker,
    clauses: &[&FnDecl],
    signature: Option<Span>,
    env: &TypeEnv,
) -> TypeResult<ir::Function> {
    let first = clauses[0];
    let fn_name = &first.name.name;
    let id = checker.value_def(fn_name);
    let arity = clause_arity(clauses)?;

    let fn_ty = match env.get(fn_name).cloned() {
        Some(existing) => checker.instantiate(&existing, first.name.span).0,
        None => checker.fresh_type(),
    };
    let mut checked = Vec::with_capacity(clauses.len());
    for clause in clauses {
        let expected = Expected {
            ty: &fn_ty,
            because: signature,
        };
        let (clause_ir, clause_ty) = check_clause(checker, clause, Some(expected), Some((fn_name, id)), env)?;
        checker.unify_expected(expected, &clause_ty, clause.name.span)?;
        checked.push(clause_ir);
    }
    check_clause_coverage(checker, &first.name, &checked)?;
    Ok(ir::Function {
        def: id,
        scheme: Scheme::mono(fn_ty),
        arity,
        clauses: checked.into(),
    })
}

pub(crate) fn check_fn_group(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    group: &[(&[&FnDecl], Option<Span>)],
) -> TypeResult<Vec<ir::Function>> {
    for (clauses, _) in group.iter().filter(|(_, signature)| signature.is_none()) {
        // A call from a partner in the group is checked before the definition is: knowing how many arguments the
        // function takes puts a wrong count on that call
        let FnDecl { name, params, .. } = clauses[0];
        let params = params.iter().map(|_| checker.fresh_type()).collect();
        let placeholder = Type::fun(params, checker.fresh_type());
        let id = checker.value_def(&name.name);
        env.insert(name.name.clone(), Target::Def(id), Scheme::mono(placeholder));
    }

    let mut members = Vec::with_capacity(group.len());
    for &(clauses, signature) in group {
        let earlier = checker.solver.constraints.len();
        let function = check_fn(checker, clauses, signature, env)?;
        let wanted = checker.solver.constraints.split_off(earlier);
        members.push(Member { function, wanted });
    }
    checker.resolve_field_obligations()?;
    *env = env.apply(&checker.solver.subst);
    // A partner's placeholder left in the env would pin the variables the group shares
    for (clauses, _) in group {
        env.remove(&clauses[0].name.name);
    }
    let functions = checker.generalise_group(members, &env.free_vars())?;
    for ((clauses, _), function) in group.iter().zip(&functions) {
        let name = clauses[0].name.name.clone();
        env.insert(name, Target::Def(function.def), function.scheme.clone());
    }
    Ok(functions)
}
