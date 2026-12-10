#![allow(clippy::result_large_err)]

pub mod bindgroups;
pub mod env;
pub mod error;
pub mod infer;
pub mod ir;
mod patterns;
pub mod registry;
pub mod subst;
pub mod suggest;
pub mod types;
pub mod unify;
use bindgroups::TypeDecl;
pub use env::{Binding, LocalId, ModuleExports, Target, TypeEnv, TypeVarGen};
pub use error::{Provider, TypeError, TypeErrorKind, TypeResult, TypeWarning};
pub use infer::TypeChecker;
use infer::{Definition, ModuleNames};
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::{Constraint, Decl, FnBody, FnDecl, ImportKind, TraitItem, TypeBody, Variant};
use ivy_syntax::hints;
use ivy_syntax::pattern::{collect_pattern_idents, Pattern};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{collect_public_names, Ident, Program, Span, Spanned, SHOW_ALIAS, SHOW_METHOD};
pub use patterns::unreachable_clause_warnings;
use registry::TypeId;
pub use registry::{CtorId, DefId, ImplInfo, ModuleId, TraitId, TraitInfo, TypeRegistry, VariantInfo};
use std::collections::{HashMap, HashSet};
use std::mem;
use std::sync::Arc;
pub use subst::Subst;
pub use types::{Scheme, TraitConstraint, Type, TypeRef, TypeVar};
pub use unify::unify;

/// Type check an entire program (without import support, use check_program_with_env for imports).
pub fn check_program(program: &Program) -> TypeResult<ir::Module> {
    let mut env = TypeEnv::with_builtins();
    let mut checker = TypeChecker::new();
    let mut loader = ModuleLoader::new(vec![]);

    check_declarations(&mut checker, &program.declarations, &mut env, &mut loader)
}

fn check_declarations(
    checker: &mut TypeChecker,
    decls: &[Spanned<Decl>],
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<ir::Module> {
    let is_value = |d: &Decl| matches!(d, Decl::Fn(_) | Decl::Let { .. } | Decl::Impl { .. });

    // Imports come first so that this module's own types, declared next, shadow imported ones
    for decl in decls {
        if let Decl::Import { .. } = &decl.node {
            check_decl(checker, decl, env, loader)?;
        }
    }
    let type_decls = bindgroups::order_type_decls(decls).map_err(|cycle| TypeError::CyclicAlias {
        name: cycle[0].name.clone(),
        cycle: cycle.iter().chain(cycle.first()).map(|n| n.name.clone()).collect(),
        span: cycle[0].span,
    })?;
    let type_ids = declare_types(checker, &type_decls, env)?;
    if Some(checker.module) == checker.prelude_module {
        env.insert_builtins(&checker.registry);
    }
    for (&(name, params, body), id) in type_decls.iter().zip(type_ids) {
        if let TypeBody::Sum(variants) = body {
            check_constructor_names(checker, decls, name, variants, env)?;
        }
        define_type(checker, id, params, body, env)?;
    }

    for decl in decls {
        match &decl.node {
            Decl::Fn(FnDecl { name, .. }) | Decl::TypeSig { name, .. } => {
                checker.define_value(name);
            }
            Decl::Let { pattern, .. } => {
                let mut idents = Vec::new();
                collect_pattern_idents(&pattern.node, &mut idents);
                for ident in idents {
                    checker.define_value(ident);
                }
            }
            _ => {}
        }
    }

    for decl in decls {
        if !is_value(&decl.node) && !matches!(decl.node, Decl::Import { .. } | Decl::Type { .. }) {
            check_decl(checker, decl, env, loader)?;
        }
    }

    let value_idx: Vec<usize> = decls
        .iter()
        .enumerate()
        .filter(|(_, d)| is_value(&d.node))
        .map(|(i, _)| i)
        .collect();

    // A definition shadows a prelude or imported name instead of unifying with it; only a signature in this program
    // constrains it
    let mut bound: HashSet<&str> = decls
        .iter()
        .filter_map(|decl| match &decl.node {
            Decl::TypeSig { name, .. } => Some(name.name.as_str()),
            _ => None,
        })
        .collect();
    let mut items: Vec<Option<ir::Item>> = vec![None; decls.len()];
    for group in bindgroups::order_value_bindings(decls, &value_idx) {
        for &i in &group {
            if let Decl::Fn(fn_decl) = &decls[i].node {
                if bound.insert(&fn_decl.name.name) {
                    let var = checker.fresh_type();
                    let id = checker.value_def(&fn_decl.name.name);
                    env.insert(fn_decl.name.name.clone(), Target::Def(id), Scheme::mono(var));
                }
            }
        }
        for &i in &group {
            if let Decl::Let { pattern, .. } = &decls[i].node {
                if let Pattern::Var(ident) = &pattern.node {
                    if bound.insert(&ident.name) {
                        env.remove(&ident.name);
                    }
                }
            }
            items[i] = check_decl(checker, &decls[i], env, loader)?;
        }
    }
    let mut module = ir::Module {
        items: items.into_iter().flatten().collect(),
    };
    module.zonk(&checker.subst);
    Ok(module)
}

/// Give each type this module declares an ID before any body is checked, so bodies can refer to types declared after
/// them; re-declaring a type of this module (in the REPL) edits it and keeps its ID
fn declare_types(checker: &mut TypeChecker, type_decls: &[TypeDecl], env: &mut TypeEnv) -> TypeResult<Vec<TypeId>> {
    let mut declared: HashMap<&str, Span> = HashMap::new();
    let mut ids = Vec::with_capacity(type_decls.len());
    for &(name, params, _) in type_decls {
        if let Some(earlier_span) = declared.insert(&name.name, name.span) {
            return Err(TypeError::DuplicateType {
                name: name.name.clone(),
                span: name.span,
                earlier_span,
            });
        }
        let id = match env.types.get(&name.name).copied() {
            Some(id) if checker.registry.type_def(id).module == checker.module => {
                checker.registry.redeclare_type(id, params.len());
                id
            }
            _ => checker.registry.declare_type(&name.name, checker.module, params.len()),
        };
        env.types.insert(name.name.clone(), id);
        checker
            .warnings
            .extend(checker.type_names.define(name, Definition::Type));
        ids.push(id);
    }
    Ok(ids)
}

fn check_constructor_names(
    checker: &mut TypeChecker,
    decls: &[Spanned<Decl>],
    type_name: &Ident,
    variants: &[Variant],
    env: &TypeEnv,
) -> TypeResult<()> {
    // Redeclaring a type replaces its constructors, so the ones it drops are free again
    checker
        .names
        .defined
        .retain(|_, definition| !matches!(definition, Definition::Constructor(owner) if *owner == type_name.name));
    for (i, variant) in variants.iter().enumerate() {
        let ctor = &variant.name;
        if env.is_module(&ctor.name) {
            return Err(TypeError::ConstructorModuleClash {
                name: ctor.name.clone(),
                span: ctor.span,
            });
        }
        let earlier = match checker.names.defined.get(&ctor.name) {
            _ if variants[..i].iter().any(|v| v.name.name == ctor.name) => Some(type_name.name.clone()),
            Some(Definition::Constructor(owner)) if *owner != type_name.name => Some(owner.clone()),
            _ => None,
        };
        if let Some(earlier) = earlier {
            let earlier_span = decls.iter().find_map(|decl| match &decl.node {
                Decl::Type {
                    name,
                    body: TypeBody::Sum(earlier_variants),
                    ..
                } if name.name == earlier => earlier_variants
                    .iter()
                    .find(|v| v.name.name == ctor.name)
                    .map(|v| v.name.span),
                _ => None,
            });
            return Err(TypeError::DuplicateDefinition {
                name: ctor.name.clone(),
                type_name: earlier,
                span: ctor.span,
                earlier_span,
            });
        }
        let definition = Definition::Constructor(type_name.name.clone());
        checker.warnings.extend(checker.names.define(ctor, definition));
    }
    Ok(())
}

/// Check the prelude, which owns the types it declares, and make it the scope every later module starts from
pub fn check_prelude(
    program: &Program,
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<()> {
    let prelude = checker.registry.add_module(Some("Prelude".into()));
    checker.prelude_module = Some(prelude);
    let user_module = mem::replace(&mut checker.module, prelude);
    // TODO(gtr): the prelude's IR is dropped here. nothing runs from IR yet, but the evaluator can't switch to it until
    // the whole program's IR is kept
    let checked = check_program_with_env(program, checker, env, loader).map(drop);
    checker.module = user_module;
    // The prelude's definitions were recorded as defined while it was checked; from here on the prelude provides them
    checker.names = ModuleNames::provided_by_prelude(env.binding_names());
    checker.type_names = ModuleNames::provided_by_prelude(env.types.keys().map(String::as_str));
    checker.prelude = Some(env.clone());
    checked
}

/// Type check a program with a given type environment and search paths for imports.
pub fn check_program_with_env(
    program: &Program,
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<ir::Module> {
    checker.warnings.clear();
    // A rejected input leaves the session's names as they were
    let names = (checker.names.clone(), checker.type_names.clone());
    let checked = check_declarations(checker, &program.declarations, env, loader);
    if checked.is_err() {
        (checker.names, checker.type_names) = names;
    }
    checked.map_err(|error| with_import_hint(error, loader))
}

fn with_import_hint(error: TypeError, loader: &mut ModuleLoader) -> TypeError {
    let TypeError::UndefinedVariable { name, span, help } = error else {
        return error;
    };
    let help = loader
        .module_exporting(&name)
        .map(|module| hints::import_module(&name, &module))
        .or(help);
    TypeError::UndefinedVariable { name, span, help }
}

/// If the error is a Mismatch without an `expected_span`, attach one.
pub(crate) fn add_expected_span(err: TypeError, expected_span: ivy_syntax::Span) -> TypeError {
    match err {
        TypeError::Mismatch {
            expected,
            found,
            span,
            expected_span: None,
        } => TypeError::mismatch_at(expected, found, span, expected_span),
        other => other,
    }
}

/// Type check a single declaration
fn check_decl(
    checker: &mut TypeChecker,
    decl: &Spanned<Decl>,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<Option<ir::Item>> {
    match &decl.node {
        Decl::TypeSig { name, ty, .. } => {
            let mut scope = HashMap::new();
            let sig_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut scope))?;
            let final_ty = checker.finalize(&sig_ty);
            // Apply the substitution to the env so generalization sees solved
            // vars correctly (otherwise constraints would reference stale vars).
            *env = env.apply(&checker.subst);
            let scheme = env.generalize(&final_ty);
            env.insert(name.name.clone(), Target::Def(checker.value_def(&name.name)), scheme);
            Ok(None)
        }
        Decl::Let {
            is_mut,
            pattern,
            value,
            ty,
            ..
        } => {
            let existing_scheme = if let Pattern::Var(ident) = &pattern.node {
                env.get(&ident.name).cloned()
            } else {
                None
            };

            let value_ir = checker.infer(value, env)?;
            let value_ty = value_ir.ty.clone();
            if let Some(ann) = ty {
                let mut scope = HashMap::new();
                let ann_ty = checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut scope))?;
                // unify(expected, found): annotation is the expected type; value is what we got.
                // Span points at the value (the wrong thing); enrich with the annotation span.
                unify::unify_with_subst(&ann_ty, &value_ty, &mut checker.subst, value.span)
                    .map_err(|e| add_expected_span(e, ann.span))?;
            }

            if let Some(existing) = existing_scheme {
                let existing_ty = checker.instantiate(&existing, decl.span);
                unify::unify_with_subst(&value_ty, &existing_ty, &mut checker.subst, decl.span)?;
            }
            let (pattern_ir, _) = checker.infer_pattern(pattern, &value_ty, env)?;

            checker.resolve_field_obligations()?;

            let binder = if let Pattern::Var(ident) = &pattern.node {
                let final_ty = checker.finalize(&value_ty);
                *env = env.apply(&checker.subst);
                let env_vars = env.free_vars();
                let ty_vars: Vec<TypeVar> = final_ty.free_vars().difference(&env_vars).copied().collect();
                let (attached, deferred) = discharge_at_boundary(checker, &ty_vars, &env_vars)?;
                checker.constraints = deferred;
                let scheme = if ty_vars.is_empty() && attached.is_empty() {
                    Scheme::mono(final_ty)
                } else {
                    Scheme::poly_with_constraints(ty_vars, attached, final_ty)
                };
                let id = checker.value_def(&ident.name);
                env.insert(ident.name.clone(), Target::Def(id), scheme.clone());
                ir::LetBinder::Def(id, scheme)
            } else {
                let env_vars = env.free_vars();
                let (attached, deferred) = discharge_at_boundary(checker, &[], &env_vars)?;
                if !attached.is_empty() {
                    return Err(TypeError::ambiguous_constraint(attached[0].clone(), decl.span));
                }
                checker.constraints = deferred;
                // TODO(gtr): we check the pattern but never bind its names. using one is an undefined variable, or
                // worse, silently picks up an older definition with the same name
                ir::LetBinder::Pattern(pattern_ir)
            };
            Ok(Some(ir::Item::Let(ir::LetDef {
                binder,
                is_mut: *is_mut,
                value: value_ir,
                span: decl.span,
            })))
        }
        Decl::Fn(fn_decl) => check_fn_decl(checker, fn_decl, env).map(|clause| Some(ir::Item::Fn(clause))),
        Decl::Import { path, kind } => check_import(checker, env, loader, path, kind).map(|()| None),
        Decl::Trait {
            name,
            params,
            items,
            span,
            ..
        } => check_trait_decl(checker, env, name, params, items, *span).map(|()| None),
        Decl::Impl {
            trait_name,
            for_type,
            where_clause,
            methods,
            span,
        } => check_impl_decl(checker, env, trait_name, for_type, where_clause, methods, *span)
            .map(|impl_def| Some(ir::Item::Impl(impl_def))),
        // TODO(gtr): modules...
        _ => Ok(None),
    }
}

fn check_trait_decl(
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

    let trait_constraint = TraitConstraint {
        trait_name: name.name.clone(),
        type_args: vec![param_ty.clone()],
    };

    let mut method_schemes: HashMap<String, Scheme> = HashMap::new();
    let mut default_impls: HashMap<String, FnDecl> = HashMap::new();

    for item in items {
        match item {
            TraitItem::Signature { name: m_name, ty, .. } => {
                let mut scope: HashMap<String, Type> = HashMap::new();
                scope.insert(param_name.clone(), param_ty.clone());
                let method_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut scope))?;
                let scheme = Scheme::poly_with_constraints(vec![param_var], vec![trait_constraint.clone()], method_ty);
                method_schemes.insert(m_name.name.clone(), scheme);
            }
            // TODO(gtr): a default method's body is never checked and gets no IR. the evaluator can't switch to IR
            // until it does
            TraitItem::DefaultImpl(fn_decl) => {
                let mut scope: HashMap<String, Type> = HashMap::new();
                scope.insert(param_name.clone(), param_ty.clone());
                let mut method_ty = match &fn_decl.return_ty {
                    Some(rt) => checker.type_expr_to_type_scoped(&rt.node, env, Some(&mut scope))?,
                    None => checker.fresh_type(),
                };
                for param in fn_decl.params.iter().rev() {
                    let p_ty = match &param.ty {
                        Some(ann) => checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut scope))?,
                        None => checker.fresh_type(),
                    };
                    method_ty = Type::fun(p_ty, method_ty);
                }
                let scheme = Scheme::poly_with_constraints(vec![param_var], vec![trait_constraint.clone()], method_ty);
                method_schemes.insert(fn_decl.name.name.clone(), scheme);
                default_impls.insert(fn_decl.name.name.clone(), fn_decl.clone());
            }
        }
    }

    let info = TraitInfo {
        name: name.name.clone(),
        param: param_var,
        methods: method_schemes,
        default_impls,
        span,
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

fn check_impl_decl(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    trait_name: &Ident,
    for_type: &Spanned<TypeExpr>,
    where_clause: &[Constraint],
    methods: &[Spanned<FnDecl>],
    span: Span,
) -> TypeResult<ir::ImplDef> {
    let Some(trait_id) = checker.registry.trait_id(&trait_name.name) else {
        return Err(TypeError::unknown_trait(&trait_name.name, trait_name.span));
    };
    let trait_info = checker.registry.trait_info(trait_id).clone();

    let mut head_scope: HashMap<String, Type> = HashMap::new();
    let head = checker.type_expr_to_type_scoped(&for_type.node, env, Some(&mut head_scope))?;

    if matches!(head, Type::Var(_)) {
        return Err(TypeError::blanket_impl_unsupported(&trait_name.name, for_type.span));
    }

    let mut where_constraints = Vec::with_capacity(where_clause.len());
    for c in where_clause {
        let arg_ty = checker.type_expr_to_type_scoped(&c.type_arg.node, env, Some(&mut head_scope))?;
        if checker.registry.trait_id(&c.trait_name.name).is_none() {
            return Err(TypeError::unknown_trait(&c.trait_name.name, c.trait_name.span));
        }
        where_constraints.push(TraitConstraint {
            trait_name: c.trait_name.name.clone(),
            type_args: vec![arg_ty],
        });
    }

    let existing_heads: Vec<(Type, Span)> = checker
        .registry
        .impls_of(trait_id)
        .iter()
        .map(|i| (i.head.clone(), i.span))
        .collect();
    for (existing_head, existing_span) in &existing_heads {
        if heads_overlap(checker, &head, existing_head) {
            return Err(TypeError::overlapping_impls(
                &trait_name.name,
                head.normalize(),
                existing_head.normalize(),
                span,
                *existing_span,
            ));
        }
    }

    let mut provided: HashSet<String> = HashSet::new();
    let mut method_irs = Vec::with_capacity(methods.len());
    for method in methods {
        let m_name = &method.node.name.name;
        let trait_method_scheme = trait_info
            .methods
            .get(m_name)
            .ok_or_else(|| TypeError::unknown_method(&trait_name.name, m_name, method.node.name.span))?;

        // TODO(gtr): the snapshot/restore below is skipped on early `?` returns but we should
        // switch to a scope_guard pattern when error recovery is introduced
        let prev_subst = checker.subst.clone();
        let prev_constraints = mem::take(&mut checker.constraints);
        let prior_assumed_len = checker.assumed_constraints.len();

        let mut rename: HashMap<TypeVar, Type> = HashMap::new();
        for v in head.free_vars() {
            rename.insert(v, checker.fresh_type());
        }
        let method_head = substitute_type_in(&head, &rename);
        let method_where: Vec<TraitConstraint> = where_constraints
            .iter()
            .map(|c| TraitConstraint {
                trait_name: c.trait_name.clone(),
                type_args: c.type_args.iter().map(|t| substitute_type_in(t, &rename)).collect(),
            })
            .collect();
        for c in &method_where {
            checker.assumed_constraints.push(c.clone());
        }
        checker.assumed_constraints.push(TraitConstraint {
            trait_name: trait_name.name.clone(),
            type_args: vec![method_head.clone()],
        });

        let mut specialize: HashMap<TypeVar, Type> = HashMap::new();
        specialize.insert(trait_info.param, method_head.clone());
        let expected_ty = substitute_type_in(&trait_method_scheme.ty, &specialize);

        let (mut clause, actual_ty) = check_impl_method(checker, env, &method.node)?;
        unify::unify_with_subst(&expected_ty, &actual_ty, &mut checker.subst, method.node.name.span).map_err(|_| {
            TypeError::method_signature_mismatch(
                &trait_name.name,
                m_name,
                checker.finalize(&expected_ty),
                checker.finalize(&actual_ty),
                method.node.name.span,
            )
        })?;

        let collected = mem::take(&mut checker.constraints);
        for (c, c_span) in collected {
            let resolved = TraitConstraint {
                trait_name: c.trait_name,
                type_args: c.type_args.iter().map(|t| checker.subst.apply(t)).collect(),
            };
            try_discharge(checker, &resolved, c_span)?;
        }

        clause.zonk(&checker.subst);
        // The method was checked against fresh copies of the head's variables; name them as the head does
        let head_vars = Subst::from_mappings(
            rename
                .iter()
                .filter_map(|(head_var, fresh)| match checker.subst.apply(fresh) {
                    Type::Var(solved) => Some((solved, Type::Var(*head_var))),
                    _ => None,
                })
                .collect(),
        );
        clause.zonk(&head_vars);
        method_irs.push(ir::Method {
            name: m_name.as_str().into(),
            ty: head_vars.apply(&checker.finalize(&actual_ty)),
            clause,
            span: method.span,
        });
        checker.subst = prev_subst;
        checker.constraints = prev_constraints;
        checker.assumed_constraints.truncate(prior_assumed_len);

        provided.insert(m_name.clone());
    }

    let mut trait_method_names: Vec<&String> = trait_info.methods.keys().collect();
    trait_method_names.sort();
    for m_name in trait_method_names {
        if provided.contains(m_name) {
            continue;
        }
        if !trait_info.default_impls.contains_key(m_name) {
            return Err(TypeError::missing_method(&trait_name.name, m_name, span));
        }
    }

    let head_vars = method_head_vars(&head);
    let impl_info = ImplInfo {
        trait_id,
        head: head.clone(),
        head_vars,
        where_constraints,
        span,
    };
    checker.registry.register_impl(impl_info);
    Ok(ir::ImplDef {
        trait_id,
        head,
        methods: method_irs,
        span,
    })
}

fn method_head_vars(head: &Type) -> Vec<TypeVar> {
    let mut vars: Vec<TypeVar> = head.free_vars().into_iter().collect();
    vars.sort_by_key(|v| v.0);
    vars
}

/// Type-check a single impl method body
///
/// Returns the method's clause and its inferred function type
fn check_impl_method(checker: &mut TypeChecker, env: &TypeEnv, fn_decl: &FnDecl) -> TypeResult<(ir::Clause, Type)> {
    let mut param_types = Vec::new();
    let mut params = Vec::new();
    let mut bindings = Vec::new();
    let mut type_var_scope: HashMap<String, Type> = HashMap::new();

    for param in &fn_decl.params {
        let ty = match &param.ty {
            Some(ann) => checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut type_var_scope))?,
            None => checker.fresh_type(),
        };
        let (param_ir, pattern_bindings) = checker.infer_pattern(&param.pattern, &ty, env)?;
        bindings.extend(pattern_bindings);
        params.push(param_ir);
        param_types.push(ty);
    }

    let body_env = env.extend(bindings);
    let (guard, body) = match &fn_decl.body {
        FnBody::Expr(expr) => (None, checker.infer(expr, &body_env)?),
        FnBody::Guarded(guarded) => (
            Some(checker.check_condition(&guarded.guard, &body_env)?),
            checker.infer(&guarded.body, &body_env)?,
        ),
    };
    let body_ty = body.ty.clone();

    if let Some(ann) = &fn_decl.return_ty {
        let ann_ty = checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut type_var_scope))?;
        unify::unify_with_subst(&ann_ty, &body_ty, &mut checker.subst, fn_decl.span)?;
    }

    let mut fn_ty = body_ty;
    for p in param_types.into_iter().rev() {
        fn_ty = Type::fun(p, fn_ty);
    }
    Ok((ir::Clause { params, guard, body }, fn_ty))
}

// TODO(gtr): a `seen: HashSet<(String, Type)>` cycle detector would catch circular impls more precisely
const MAX_IMPL_RECURSION: usize = 64;

fn is_structural_tuple_trait(trait_name: &str) -> bool {
    ivy_syntax::STRUCTURAL_TUPLE_TRAITS.contains(&trait_name)
}

fn find_impl(checker: &mut TypeChecker, constraint: &TraitConstraint) -> bool {
    find_impl_at(checker, constraint, 0)
}

/// Search for an impl satisfying `constraint`
///
/// Returns true if we found it
fn find_impl_at(checker: &mut TypeChecker, constraint: &TraitConstraint, depth: usize) -> bool {
    if depth > MAX_IMPL_RECURSION {
        return false;
    }
    let trait_name = constraint.trait_name.clone();
    let Some(want) = constraint.type_args.first().cloned() else {
        return false;
    };

    // A tuple satisfies these traits iff every element does
    //
    // A user `impl Show for (a, b)` still wins
    if is_structural_tuple_trait(&trait_name) {
        if let Type::Tuple(elems) = checker.subst.apply(&want) {
            return elems.iter().all(|e| {
                let c = TraitConstraint {
                    trait_name: trait_name.clone(),
                    type_args: vec![checker.subst.apply(e)],
                };
                checker.assumed_constraints.iter().any(|a| a.covers(&c)) || find_impl_at(checker, &c, depth + 1)
            });
        }
    }

    let Some(trait_id) = checker.registry.trait_id(&trait_name) else {
        return false;
    };
    let impls: Vec<ImplInfo> = checker.registry.impls_of(trait_id).to_vec();

    for info in impls {
        let mut fresh: HashMap<TypeVar, Type> = HashMap::new();
        for v in &info.head_vars {
            fresh.insert(*v, checker.fresh_type());
        }
        let head_ty = substitute_type_in(&info.head, &fresh);

        let saved = checker.subst.clone();
        if unify::unify_with_subst(&head_ty, &want, &mut checker.subst, Span::default()).is_err() {
            checker.subst = saved;
            continue;
        }

        let mut all_ok = true;
        for c in &info.where_constraints {
            let resolved = TraitConstraint {
                trait_name: c.trait_name.clone(),
                type_args: c
                    .type_args
                    .iter()
                    .map(|t| checker.subst.apply(&substitute_type_in(t, &fresh)))
                    .collect(),
            };
            if checker.assumed_constraints.iter().any(|a| a.covers(&resolved)) {
                continue;
            }
            if !find_impl_at(checker, &resolved, depth + 1) {
                all_ok = false;
                break;
            }
        }
        if all_ok {
            return true;
        }
        checker.subst = saved;
    }
    false
}

fn substitute_type_in(ty: &Type, mapping: &HashMap<TypeVar, Type>) -> Type {
    Subst::from_mappings(mapping.clone()).apply(ty)
}

/// Two impl heads "overlap" if some assignment unifies them. Both sides are alpha-renamed to fresh vars first so
/// var-id collisions between separately
fn heads_overlap(checker: &mut TypeChecker, h1: &Type, h2: &Type) -> bool {
    freshen_with(checker, h1).overlaps(&freshen_with(checker, h2))
}

fn freshen_with(checker: &mut TypeChecker, ty: &Type) -> Type {
    let mut mapping: HashMap<TypeVar, Type> = HashMap::new();
    for v in ty.free_vars() {
        mapping.insert(v, checker.fresh_type());
    }
    substitute_type_in(ty, &mapping)
}

/// Partition accumulated constraints at a decl boundary into:
/// (a) constraints to attach to the scheme being generalized (mentioning vars in `generalized_vars`)
/// (b) constraints to defer back to the outer scope (mentioning outer-scope vars)
type DischargeOutcome = (Vec<TraitConstraint>, Vec<(TraitConstraint, Span)>);

fn discharge_at_boundary(
    checker: &mut TypeChecker,
    generalized_vars: &[TypeVar],
    env_vars: &HashSet<TypeVar>,
) -> TypeResult<DischargeOutcome> {
    let mut attached: Vec<TraitConstraint> = Vec::new();
    let mut deferred: Vec<(TraitConstraint, Span)> = Vec::new();
    let pending = mem::take(&mut checker.constraints);
    let mut iter = pending.into_iter();

    while let Some((c, span)) = iter.next() {
        let resolved = TraitConstraint {
            trait_name: c.trait_name,
            type_args: c.type_args.iter().map(|t| checker.subst.apply(t)).collect(),
        };
        let free: HashSet<TypeVar> = resolved.type_args.iter().flat_map(Type::free_vars).collect();

        let result = if free.is_empty() {
            try_discharge(checker, &resolved, span).map(|_| ())
        } else if free.iter().any(|v| generalized_vars.contains(v)) {
            if !attached.iter().any(|c| c == &resolved) {
                attached.push(resolved);
            }
            Ok(())
        } else if free.iter().any(|v| env_vars.contains(v)) {
            deferred.push((resolved, span));
            Ok(())
        } else {
            Err(TypeError::ambiguous_constraint(resolved, span))
        };

        if let Err(e) = result {
            checker.constraints = iter.collect();
            return Err(e);
        }
    }

    Ok((attached, deferred))
}

/// Try to discharge a ground (or assumed) constraint
///
/// Returns Ok if an assumed constraint matches or an impl is found, Err with `NoImplFound` otherwise
fn try_discharge(checker: &mut TypeChecker, c: &TraitConstraint, span: Span) -> TypeResult<()> {
    if checker.assumed_constraints.iter().any(|a| a.covers(c)) {
        return Ok(());
    }
    if find_impl(checker, c) {
        return Ok(());
    }
    let ty = c.type_args.first().cloned().unwrap_or(Type::Unit);
    Err(TypeError::no_impl_found(&c.trait_name, ty.normalize(), span))
}

/// Type check an import declaration.
fn check_import(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
    path: &[Ident],
    kind: &ImportKind,
) -> TypeResult<()> {
    if path.is_empty() {
        return Ok(());
    }

    let span = path[0].span;
    let path_strings: Vec<String> = path.iter().map(|id| id.name.clone()).collect();
    let module_name = path_strings.join(".");

    if let Some(exports) = checker.checked_modules.get(&module_name).cloned() {
        return handle_import_kind(checker, env, &module_name, exports, kind, span);
    }

    // Check for circular import
    if checker.loaded_modules.contains(&module_name) {
        let cycle: Vec<String> = checker.loaded_modules.iter().cloned().collect();
        return Err(TypeError::circular_import(&module_name, cycle, span));
    }

    // Load and parse via shared loader
    let parsed = loader.load(&path_strings).map_err(|e| match &e {
        ivy_parse::ModuleLoadError::NotFound { .. } => TypeError::module_not_found(&module_name, span),
        ivy_parse::ModuleLoadError::IoError { message, .. } => TypeError::module_io_error(&module_name, message, span),
        ivy_parse::ModuleLoadError::ParseError { message, .. } => {
            TypeError::module_parse_error(&module_name, message, span)
        }
    })?;

    // Clone what we need before mutating checker/env
    let module_program = parsed.program.clone();
    let source = parsed.source.clone();
    let file_path = parsed.path.clone();

    // Mark as loading
    checker.loaded_modules.insert(module_name.clone());

    let exports = match type_check_module(&module_program, checker, loader, &module_name) {
        Ok(e) => e,
        Err(e) => {
            checker.loaded_modules.remove(&module_name);
            let path_str = file_path.to_string_lossy();
            return Err(TypeError::module_type_error(&module_name, &path_str, &source, e));
        }
    };

    checker.loaded_modules.remove(&module_name);
    checker.checked_modules.insert(module_name.clone(), exports.clone());
    handle_import_kind(checker, env, &module_name, exports, kind, span)
}

fn import_name(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    exports: &ModuleExports,
    name: &str,
    module: &str,
    span: Span,
) {
    if let Some(binding) = exports.values.get(name) {
        checker.warnings.extend(checker.names.provide(name, module, span));
        env.insert(name.to_string(), binding.target.clone(), binding.scheme.clone());
    }
    if let Some(&id) = exports.constructors.get(name) {
        env.constructors.insert(name.to_string(), id);
    }
    if let Some(&id) = exports.types.get(name) {
        checker.warnings.extend(checker.type_names.provide(name, module, span));
        env.types.insert(name.to_string(), id);
    }
}

fn handle_import_kind(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    module_name: &str,
    exports: ModuleExports,
    kind: &ImportKind,
    span: Span,
) -> TypeResult<()> {
    let bound = match kind {
        ImportKind::Qualified => Some((module_name, span)),
        ImportKind::Alias(alias) => Some((alias.name.as_str(), alias.span)),
        ImportKind::All | ImportKind::Items(_) => None,
    };
    if let Some((name, span)) = bound.filter(|(name, _)| env.constructors.contains_key(*name)) {
        return Err(TypeError::ConstructorModuleClash {
            name: name.to_string(),
            span,
        });
    }
    match kind {
        ImportKind::Qualified => env.insert_module(module_name.to_string(), exports),
        ImportKind::Alias(alias) => env.insert_module(alias.name.clone(), exports),
        ImportKind::All => {
            for name in exports.values.keys().chain(exports.types.keys()) {
                import_name(checker, env, &exports, name, module_name, span);
            }
        }
        ImportKind::Items(items) => {
            for item in items {
                import_name(checker, env, &exports, &item.name, module_name, item.span);
                let ctors: Vec<Arc<str>> = exports.types.get(&item.name).map_or(vec![], |&id| {
                    let ctors = checker.registry.constructors_of(id).iter();
                    ctors
                        .map(|&ctor| checker.registry.constructor(ctor).name.clone())
                        .collect()
                });
                for ctor in ctors {
                    import_name(checker, env, &exports, &ctor, module_name, item.span);
                }
            }
        }
    }
    Ok(())
}

/// Type check a function declaration.
fn check_fn_decl(checker: &mut TypeChecker, fn_decl: &FnDecl, env: &mut TypeEnv) -> TypeResult<ir::FnClause> {
    let fn_name = &fn_decl.name.name;
    let id = checker.value_def(fn_name);

    let existing_scheme = env.get(fn_name).cloned();
    let mut param_types = Vec::new();
    let mut params = Vec::new();
    let mut bindings = Vec::new();
    let mut type_var_scope = HashMap::new();

    for param in &fn_decl.params {
        let ty = if let Some(ann) = &param.ty {
            checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut type_var_scope))?
        } else {
            checker.fresh_type()
        };

        let (param_ir, pattern_bindings) = checker.infer_pattern(&param.pattern, &ty, env)?;
        bindings.extend(pattern_bindings);
        params.push(param_ir);
        param_types.push(ty);
    }

    let return_ty_placeholder = checker.fresh_type();
    let mut preliminary_fn_ty = return_ty_placeholder.clone();
    for param_ty in param_types.iter().rev() {
        preliminary_fn_ty = Type::fun(param_ty.clone(), preliminary_fn_ty);
    }

    bindings.push((
        fn_name.clone(),
        Binding {
            target: Target::Def(id),
            scheme: Scheme::mono(preliminary_fn_ty.clone()),
        },
    ));
    let body_env = env.extend(bindings);

    let (guard, body) = match &fn_decl.body {
        FnBody::Expr(expr) => (None, checker.infer(expr, &body_env)?),
        FnBody::Guarded(guarded) => (
            Some(checker.check_condition(&guarded.guard, &body_env)?),
            checker.infer(&guarded.body, &body_env)?,
        ),
    };
    let body_ty = body.ty.clone();

    unify::unify_with_subst(&return_ty_placeholder, &body_ty, &mut checker.subst, fn_decl.name.span)?;

    if let Some(ann) = &fn_decl.return_ty {
        let ann_ty = checker.type_expr_to_type_scoped(&ann.node, env, Some(&mut type_var_scope))?;
        let body_span = match &fn_decl.body {
            FnBody::Expr(expr) => expr.span,
            FnBody::Guarded(guarded) => guarded.body.span,
        };
        // unify(expected, found): annotation is expected, body type is found.
        unify::unify_with_subst(&ann_ty, &body_ty, &mut checker.subst, body_span)
            .map_err(|e| add_expected_span(e, ann.span))?;
    }

    let mut fn_ty = body_ty;
    for param_ty in param_types.into_iter().rev() {
        fn_ty = Type::fun(param_ty, fn_ty);
    }
    if let Some(existing) = existing_scheme {
        let existing_ty = checker.instantiate(&existing, fn_decl.name.span);
        unify::unify_with_subst(&fn_ty, &existing_ty, &mut checker.subst, fn_decl.name.span)?;
    }

    checker.resolve_field_obligations()?;

    let final_ty = checker.finalize(&fn_ty);
    *env = env.apply(&checker.subst);
    // Drop this fn's own prebind_fn_names placeholder before measuring env vars or it would pin its own type vars and
    // stay monomorphic
    env.remove(fn_name);
    let env_vars = env.free_vars();
    let ty_vars: Vec<TypeVar> = final_ty.free_vars().difference(&env_vars).copied().collect();
    let (attached, deferred) = discharge_at_boundary(checker, &ty_vars, &env_vars)?;
    checker.constraints = deferred;
    let scheme = if ty_vars.is_empty() && attached.is_empty() {
        Scheme::mono(final_ty)
    } else {
        Scheme::poly_with_constraints(ty_vars, attached, final_ty)
    };
    env.insert(fn_name.clone(), Target::Def(id), scheme);

    // TODO(gtr): each clause is generalised on its own. an earlier clause's types can be more general than the
    // function ends up, until a function's clauses are checked as one group
    Ok(ir::FnClause {
        def: id,
        clause: ir::Clause { params, guard, body },
        span: fn_decl.span,
    })
}

pub fn type_check_module(
    program: &Program,
    checker: &mut TypeChecker,
    loader: &mut ModuleLoader,
    module_name: &str,
) -> TypeResult<ModuleExports> {
    let public_names = collect_public_names(&program.declarations);
    let mut module_env = checker.prelude.clone().unwrap_or_else(TypeEnv::with_builtins);
    // A module's names and warnings are its own, and its warnings would render against the importer's source
    let importer_names = (mem::take(&mut checker.names), mem::take(&mut checker.type_names));
    let importer_warnings = mem::take(&mut checker.warnings);
    let importer_module = mem::replace(
        &mut checker.module,
        checker.registry.add_module(Some(module_name.into())),
    );
    // TODO(gtr): an imported module's IR is dropped here. nothing runs from IR yet, but the evaluator can't switch to
    // it until the whole program's IR is kept
    let checked = check_declarations(checker, &program.declarations, &mut module_env, loader).map(drop);
    (checker.names, checker.type_names) = importer_names;
    checker.warnings = importer_warnings;
    checker.module = importer_module;
    checked?;
    let mut exports = ModuleExports::default();
    for name in public_names {
        if let Some(binding) = module_env.binding(&name) {
            exports.values.insert(name.clone(), binding.clone());
        }
        if let Some(id) = module_env.types.get(&name).copied() {
            exports.types.insert(name.clone(), id);
        }
        if let Some(id) = module_env.constructors.get(&name).copied() {
            exports.constructors.insert(name, id);
        }
    }

    Ok(exports)
}

fn define_type(
    checker: &mut TypeChecker,
    id: TypeId,
    params: &[Ident],
    body: &TypeBody,
    env: &mut TypeEnv,
) -> TypeResult<()> {
    let type_params: Vec<TypeVar> = params.iter().map(|_| checker.fresh_var()).collect();
    let result_ty = Type::Named(
        checker.registry.type_ref(id),
        type_params.iter().map(|v| Type::Var(*v)).collect(),
    );

    let mut param_scope: HashMap<String, Type> = params
        .iter()
        .zip(type_params.iter())
        .map(|(p, &v)| (p.name.clone(), Type::Var(v)))
        .collect();

    match body {
        TypeBody::Sum(variants) => {
            let variant_infos: Vec<VariantInfo> = variants
                .iter()
                .map(|v| VariantInfo {
                    name: v.name.name.clone(),
                    arity: v.fields.len(),
                })
                .collect();
            let ctor_ids = checker.registry.define_sum(id, &variant_infos);
            for (variant, ctor_id) in variants.iter().zip(ctor_ids) {
                let mut ctor_ty = result_ty.clone();
                for field in variant.fields.iter().rev() {
                    let field_ty = checker.type_expr_to_type_scoped(&field.node, env, Some(&mut param_scope))?;
                    ctor_ty = Type::fun(field_ty, ctor_ty);
                }
                let scheme = if type_params.is_empty() {
                    Scheme::mono(ctor_ty)
                } else {
                    Scheme::poly(type_params.clone(), ctor_ty)
                };

                env.insert(variant.name.name.clone(), Target::Ctor(ctor_id), scheme);
                env.constructors.insert(variant.name.name.clone(), ctor_id);
            }
        }
        TypeBody::Record(fields) => {
            let mut field_types: Vec<(String, Type)> = Vec::with_capacity(fields.len());
            for f in fields {
                let field_ty = checker.type_expr_to_type_scoped(&f.ty.node, env, Some(&mut param_scope))?;
                field_types.push((f.name.name.clone(), field_ty));
            }
            checker.registry.define_record(id, type_params, &field_types);
        }
        TypeBody::Alias(ty) => {
            let body_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut param_scope))?;
            checker.registry.define_alias(id, type_params, body_ty);
        }
    }
    Ok(())
}
