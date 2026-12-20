#![allow(clippy::result_large_err)]

pub mod bindgroups;
pub mod env;
pub mod error;
mod evidence;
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
pub use error::{
    ArityNote, Cause, CycleFix, Duplicate, HeadProblem, LetFix, Missing, MissingIn, Provider, Rest, TypeError,
    TypeErrorKind, TypeResult, TypeWarning,
};
use evidence::{Member, Wanted};
pub use infer::TypeChecker;
use infer::{Definition, Expected, ModuleNames};
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::{Constraint, Decl, FnBody, FnDecl, ImportKind, TraitItem, TypeBody, Variant};
use ivy_syntax::hints;
use ivy_syntax::pattern::{collect_pattern_idents, Pattern};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{collect_public_names, Ident, Program, Span, Spanned, SHOW_ALIAS, SHOW_METHOD};
use patterns::Unreachable;
pub use registry::{CtorId, DefId, ImplId, ImplInfo, ModuleId, Passes, TraitId, TraitInfo, TypeRegistry, VariantInfo};
use registry::{TypeId, TypeKind};
use std::collections::{HashMap, HashSet};
use std::mem;
use std::rc::Rc;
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

/// Check a module's declarations, in an order that lets each step see what it needs:
///
/// 1. imports: the module's own types, declared next, shadow imported ones
/// 2. types, then an ID for every value name: a signature or a body can refer to any of them
/// 3. trait signatures and impl heads: a body can use any trait or impl of the module, wherever it is written
/// 4. values in dependency order. Functions that call each other are checked and generalised as one group; impl
///    methods and trait default bodies are checked along with them
///
/// The IR items come back in the order they were checked, which is the order they run in
fn check_declarations(
    checker: &mut TypeChecker,
    decls: &[Spanned<Decl>],
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<ir::Module> {
    let is_value = |d: &Decl| {
        matches!(
            d,
            Decl::Fn(_) | Decl::Let { .. } | Decl::Impl { .. } | Decl::Trait { .. }
        )
    };

    for decl in decls {
        if let Decl::Import { .. } = &decl.node {
            check_decl(checker, decl, env, loader)?;
        }
    }
    let earlier_muts = checker.open_muts.len();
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

    let clauses: HashMap<&str, Vec<&FnDecl>> = clauses_by_name(decls.iter().map(|decl| match &decl.node {
        Decl::Fn(fn_decl) => Some(fn_decl),
        _ => None,
    }))?
    .into_iter()
    .collect();
    let mut functions: HashMap<&str, Span> = HashMap::new();
    let mut lets: HashMap<&str, Span> = HashMap::new();
    for decl in decls {
        match &decl.node {
            Decl::Fn(FnDecl { name, .. }) => {
                if let Some(&earlier_span) = lets.get(name.name.as_str()) {
                    return Err(TypeError::DuplicateValue {
                        name: name.name.clone(),
                        duplicate: Duplicate::Name,
                        span: name.span,
                        earlier_span,
                    });
                }
                functions.entry(&name.name).or_insert(name.span);
                checker.define_value(name);
            }
            Decl::TypeSig { name, .. } => {
                checker.define_value(name);
            }
            Decl::Let { pattern, .. } => {
                let mut idents = Vec::new();
                collect_pattern_idents(&pattern.node, &mut idents);
                for ident in idents {
                    let earlier = match functions.get(ident.name.as_str()) {
                        Some(&function) => Some(function),
                        None => lets.insert(&ident.name, ident.span),
                    };
                    if let Some(earlier_span) = earlier {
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
            _ => {}
        }
    }

    for decl in decls {
        if !matches!(
            decl.node,
            Decl::Fn(_) | Decl::Let { .. } | Decl::Impl { .. } | Decl::Import { .. } | Decl::Type { .. }
        ) {
            check_decl(checker, decl, env, loader)?;
        }
    }
    let mut impl_heads: HashMap<usize, (ImplId, Vec<(TypeVar, String)>)> = HashMap::new();
    for (i, decl) in decls.iter().enumerate() {
        if let Decl::Impl {
            trait_name,
            for_type,
            where_clause,
            methods: _,
            span,
        } = &decl.node
        {
            impl_heads.insert(
                i,
                check_impl_head(checker, env, trait_name, for_type, where_clause, *span)?,
            );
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
    let mut items: Vec<ir::Item> = Vec::new();
    let mut checked_fns: HashSet<&str> = HashSet::new();
    for group in bindgroups::order_value_bindings(decls, &value_idx)? {
        for &i in &group {
            if let Decl::Fn(fn_decl) = &decls[i].node {
                if bound.insert(&fn_decl.name.name) {
                    // A call from a partner in the group is checked before the definition is: knowing how many
                    // arguments the function takes puts a wrong count on that call
                    let params = fn_decl.params.iter().map(|_| checker.fresh_type()).collect();
                    let placeholder = Type::fun(params, checker.fresh_type());
                    let id = checker.value_def(&fn_decl.name.name);
                    env.insert(fn_decl.name.name.clone(), Target::Def(id), Scheme::mono(placeholder));
                }
            }
        }

        let mut functions: Vec<Member> = Vec::new();
        for &i in &group {
            let Decl::Fn(fn_decl) = &decls[i].node else {
                continue;
            };
            if checked_fns.insert(&fn_decl.name.name) {
                let signature = decls.iter().find_map(|decl| match &decl.node {
                    Decl::TypeSig { name, ty, .. } if name.name == fn_decl.name.name => Some(ty.span),
                    _ => None,
                });
                let earlier = checker.constraints.len();
                let function = check_fn(checker, &clauses[fn_decl.name.name.as_str()], signature, env)?;
                let wanted = checker.constraints.split_off(earlier);
                functions.push(Member { function, wanted });
            }
        }
        if !functions.is_empty() {
            checker.resolve_field_obligations()?;
            *env = env.apply(&checker.subst);
            // A partner's placeholder left in the env would pin the variables the group shares
            for Member { function, wanted: _ } in &functions {
                env.remove(&checker.registry.def(function.def).name);
            }
            let env_vars = env.free_vars();
            for function in checker.generalise_group(functions, &env_vars)? {
                let name = checker.registry.def(function.def).name.to_string();
                env.insert(name, Target::Def(function.def), function.scheme.clone());
                items.push(ir::Item::Fn(function));
            }
        }

        for &i in &group {
            match &decls[i].node {
                Decl::Fn(_) => {}
                Decl::Let { pattern, .. } => {
                    let mut idents = Vec::new();
                    collect_pattern_idents(&pattern.node, &mut idents);
                    for ident in idents {
                        if bound.insert(&ident.name) {
                            env.remove(&ident.name);
                        }
                    }
                    items.extend(check_decl(checker, &decls[i], env, loader)?);
                }
                Decl::Trait {
                    name,
                    params,
                    items: trait_items,
                    ..
                } => items.extend(check_trait_defaults(checker, env, name, params, trait_items)?),
                Decl::Impl {
                    trait_name,
                    for_type,
                    methods,
                    ..
                } => items.push(ir::Item::Impl(check_impl_methods(
                    checker,
                    env,
                    &impl_heads[&i],
                    trait_name,
                    for_type.span,
                    methods,
                )?)),
                _ => items.extend(check_decl(checker, &decls[i], env, loader)?),
            }
        }
    }
    let mut module = ir::Module {
        id: checker.module,
        items,
    };
    checker.settle_rest(earlier_muts)?;
    module.zonk(ir::Solved {
        subst: &checker.subst,
        evidence: &checker.evidence,
    });
    #[cfg(debug_assertions)]
    module.assert_impls_chosen();
    checker.evidence.clear();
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
    let checked = check_program_with_env(program, checker, env, loader).map(|module| checker.modules.push(module));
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
    // A rejected input leaves nothing behind: not a name, a type, a trait, an impl, a module it imported, nor the
    // placeholder type a function has while its clauses are checked. Restoring the checker and the env whole is the
    // one way to be sure of that
    let before = (checker.clone(), env.clone());
    let checked = check_declarations(checker, &program.declarations, env, loader);
    if checked.is_err() {
        // What the input was warned about before it failed is still true of it
        let warnings = mem::take(&mut checker.warnings);
        (*checker, *env) = before;
        checker.warnings = warnings;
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

pub(crate) fn add_expected_span(mut err: TypeError, because: ivy_syntax::Span) -> TypeError {
    if let TypeError::Mismatch { expected_span, .. } | TypeError::ParameterCountMismatch { expected_span, .. } =
        &mut err
    {
        expected_span.get_or_insert(because);
    }
    err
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

            let earlier = checker.constraints.len();
            let mut value_ir = checker.check_annotated(value, ty.as_ref(), env)?;
            let value_ty = value_ir.ty.clone();

            if let Some(existing) = existing_scheme {
                let (existing_ty, _) = checker.instantiate(&existing, decl.span);
                unify::unify_with_subst(&value_ty, &existing_ty, &mut checker.subst, decl.span)?;
            }
            let (pattern_ir, bindings) = checker.infer_pattern(pattern, &value_ty, env)?;
            checker.check_irrefutable(&pattern_ir, MissingIn::Let)?;
            // A name with a signature has to have that type, whichever part of the pattern binds it. The one name
            // of a plain `let` was held to its signature above
            let signed = bindings.iter().filter(|_| !matches!(pattern.node, Pattern::Var(_)));
            for (name, binding) in signed {
                if let Some(existing) = env.get(name).cloned() {
                    let (existing_ty, _) = checker.instantiate(&existing, decl.span);
                    unify::unify_with_subst(&binding.scheme.ty, &existing_ty, &mut checker.subst, decl.span)?;
                }
            }

            checker.resolve_field_obligations()?;

            let binder = if let Pattern::Var(ident) = &pattern.node {
                let final_ty = checker.finalize(&value_ty);
                *env = env.apply(&checker.subst);
                let mut env_vars = env.free_vars();
                let mut ty_vars: Vec<TypeVar> = final_ty.free_vars().difference(&env_vars).copied().collect();
                if *is_mut {
                    // An assignment has to give the type every reader sees. The variables stay open for the first
                    // use to fix, as a lambda's parameter types do
                    checker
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
                for wanted in checker.constraints.split_off(earlier) {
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
                            trait_name: constraint.trait_name.clone(),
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
                if *is_mut {
                    checker.mutable_defs.insert(id);
                }
                env.insert(ident.name.clone(), Target::Def(id), scheme.clone());
                ir::LetBinder::Def(id, scheme)
            } else {
                *env = env.apply(&checker.subst);
                let env_vars = env.free_vars();
                let bound: HashSet<TypeVar> = bindings
                    .iter()
                    .flat_map(|(_, binding)| checker.finalize(&binding.scheme.ty).free_vars())
                    .filter(|var| !env_vars.contains(var))
                    .collect();
                for wanted in checker.constraints.split_off(earlier) {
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
                    if *is_mut {
                        checker.mutable_defs.insert(id);
                        let named = Ident::new(name.as_str(), pattern.span);
                        let open = scheme.ty.free_vars().into_iter().filter(|var| bound.contains(var));
                        checker.open_muts.extend(open.map(|var| (var, named.clone())));
                    }
                    env.insert(name, Target::Def(id), scheme.clone());
                    defs.push(ir::PatternDef { local, def: id, scheme });
                }
                ir::LetBinder::Pattern {
                    pattern: pattern_ir,
                    defs,
                }
            };
            Ok(Some(ir::Item::Let(ir::LetDef {
                binder,
                mutability: ir::Mutability::of_let(*is_mut),
                value: value_ir,
                span: decl.span,
            })))
        }
        Decl::Import { path, kind } => check_import(checker, env, loader, path, kind).map(|()| None),
        Decl::Trait {
            name,
            params,
            items,
            span,
            ..
        } => check_trait_decl(checker, env, name, params, items, *span).map(|()| None),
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
        name: name.name.clone(),
        param: param_var,
        methods: method_schemes,
        defaults,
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

fn check_impl_head(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    trait_name: &Ident,
    for_type: &Spanned<TypeExpr>,
    where_clause: &[Constraint],
    span: Span,
) -> TypeResult<(ImplId, Vec<(TypeVar, String)>)> {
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
        if checker.registry.trait_id(&c.trait_name.name).is_none() {
            return Err(TypeError::unknown_trait(&c.trait_name.name, c.trait_name.span));
        }
        where_constraints.push(TraitConstraint {
            trait_name: c.trait_name.name.clone(),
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
        module: checker.module,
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

fn check_impl_methods(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    (impl_id, head_names): &(ImplId, Vec<(TypeVar, String)>),
    trait_name: &Ident,
    for_type_span: Span,
    methods: &[Spanned<FnDecl>],
) -> TypeResult<ir::ImplDef> {
    let ImplInfo {
        trait_id,
        module: _,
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
        let method_head = substitute_type_in(head, &rename);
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
            trait_name: &trait_name.name,
            name: m_name,
            owner: MethodOwner::Impl,
            expected: substitute_type_in(&trait_method_scheme.ty, &specialize),
            because: Some(for_type_span),
            given,
            fresh: rename,
            rigid,
        };
        method_irs.push(check_method(checker, env, &clauses, method)?);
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

/// Clauses grouped by name, in the order they are written
/// `None` stands for anything else between two clauses, and ends the group
fn clauses_by_name<'a>(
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

fn check_trait_defaults(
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
    let trait_info = checker.registry.trait_info(trait_id).clone();
    let mut methods = Vec::with_capacity(defaults.len());
    for (m_name, clauses) in defaults {
        let param = checker.fresh_var();
        let fresh = HashMap::from([(trait_info.param, Type::Var(param))]);
        let expected = substitute_type_in(&trait_info.methods[m_name].ty, &fresh);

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
            trait_name: &name.name,
            name: m_name,
            owner: MethodOwner::TraitDefault,
            expected,
            because: None,
            given: vec![TraitConstraint {
                trait_name: name.name.clone(),
                type_args: vec![Type::Var(param)],
            }],
            fresh,
            rigid,
        };
        methods.push(check_method(checker, env, &clauses, method)?);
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
    trait_name: &'a str,
    name: &'a str,
    owner: MethodOwner,
    expected: Type,
    because: Option<Span>,
    given: Vec<TraitConstraint>,
    fresh: HashMap<TypeVar, Type>,
    /// Variables the body must leave open and distinct, each with how an error names it
    rigid: Vec<(TypeVar, String)>,
}

fn check_method(
    checker: &mut TypeChecker,
    env: &TypeEnv,
    clauses: &[&FnDecl],
    method: MethodCheck,
) -> TypeResult<ir::Method> {
    let MethodCheck {
        trait_name,
        name,
        owner,
        expected,
        because,
        given,
        fresh,
        rigid,
    } = method;
    let narrowed = |checker: &TypeChecker| -> Option<(String, String)> {
        let mut open: HashMap<TypeVar, &String> = HashMap::new();
        rigid
            .iter()
            .find_map(|(var, what)| match checker.subst.apply(&Type::Var(*var)) {
                Type::Var(solved) => open
                    .insert(solved, what)
                    .map(|same| (what.clone(), format!("the same as {same}"))),
                ty => Some((what.clone(), format!("`{}`", ty.normalize()))),
            })
    };
    let narrows = |(what, ty): (String, String), span: Span| TypeError::MethodNarrows {
        method: match owner {
            MethodOwner::Impl => format!("`{name}` in this `{trait_name}` impl"),
            MethodOwner::TraitDefault => format!("the default `{name}` of `{trait_name}`"),
        },
        what,
        ty,
        help: match owner {
            MethodOwner::Impl => {
                "an impl has to work for every type its head allows. ask for a trait it needs with `where`".to_string()
            }
            MethodOwner::TraitDefault => {
                format!("a default has to work for every type with an impl; write `{name}` in the impls it fits")
            }
        },
        span,
    };

    // TODO(gtr): the snapshot/restore below is skipped on early `?` returns but we should
    // switch to a scope_guard pattern when error recovery is introduced
    let prev_subst = checker.subst.clone();
    let prev_constraints = mem::take(&mut checker.constraints);

    let arity = clause_arity(clauses)?;
    if let Type::Fun(params, _) = &expected {
        if params.len() != arity {
            return Err(TypeError::MethodArityMismatch {
                trait_name: trait_name.to_string(),
                method: name.to_string(),
                expected: params.len(),
                found: arity,
                span: clauses[0].name.span,
            });
        }
    }
    let mut checked = Vec::with_capacity(clauses.len());
    for clause in clauses {
        let expected_here = Expected { ty: &expected, because };
        let (clause_ir, actual_ty) = check_clause(checker, clause, Some(expected_here), None, env)?;
        unify::unify_with_subst(&expected, &actual_ty, &mut checker.subst, clause.name.span).map_err(|_| {
            TypeError::method_signature_mismatch(
                trait_name,
                name,
                checker.finalize(&expected),
                checker.finalize(&actual_ty),
                clause.name.span,
            )
        })?;
        if let Some(narrowing) = narrowed(checker) {
            return Err(narrows(narrowing, clause.span));
        }
        checked.push(clause_ir);
    }
    checker.resolve_field_obligations()?;
    if let Some(narrowing) = narrowed(checker) {
        return Err(narrows(narrowing, clauses[0].span));
    }

    let mut left = Vec::new();
    for wanted in mem::take(&mut checker.constraints) {
        left.extend(checker.simplify(wanted, &given)?);
    }
    let open: HashSet<TypeVar> = rigid
        .iter()
        .flat_map(|(var, _)| checker.subst.apply(&Type::Var(*var)).free_vars())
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
                    (checker.subst.apply(&Type::Var(*var)) == argument).then(|| what.trim_matches('`').to_string())
                });
                TypeError::ImplNeedsWhere {
                    needed: format!(
                        "{}<{}>",
                        constraint.trait_name,
                        written.unwrap_or_else(|| argument.normalize().to_string())
                    ),
                    span: *span,
                }
            }
            // TODO(gtr): a default can only lean on its own trait. superclasses would let it ask for more
            MethodOwner::TraitDefault if constraint.trait_name != trait_name => TypeError::DefaultNeedsAnotherTrait {
                trait_name: trait_name.to_string(),
                method: name.to_string(),
                needed: constraint.trait_name.clone(),
                span: *span,
            },
            MethodOwner::TraitDefault => TypeError::no_impl_found(trait_name, argument.normalize(), *span),
        });
    }
    if !left.is_empty() {
        // A variable of the environment can have met one of this scope's, which is gone once the method is checked
        let env_vars = env.free_vars();
        let outer = env_vars
            .iter()
            .filter_map(|&var| match checker.subst.apply(&Type::Var(var)) {
                Type::Var(inner) if inner != var => Some((inner, Type::Var(var))),
                _ => None,
            })
            .collect();
        let outer = Subst::from_mappings(outer);
        for wanted in &mut left {
            wanted.constraint = wanted.constraint.apply(&outer);
        }
        let method_subst = mem::replace(&mut checker.subst, prev_subst.clone());
        checker.settle(left, &[], &env_vars)?;
        checker.subst = method_subst;
    }

    let covered = check_clause_coverage(checker, &clauses[0].name, &checked);
    for clause in &mut checked {
        clause.zonk(ir::Solved {
            subst: &checker.subst,
            evidence: &checker.evidence,
        });
    }
    // The method was checked against fresh copies of the declared variables; name them as declared
    let declared = Subst::from_mappings(
        fresh
            .iter()
            .filter_map(|(declared, fresh)| match checker.subst.apply(fresh) {
                Type::Var(solved) => Some((solved, Type::Var(*declared))),
                _ => None,
            })
            .collect(),
    );
    for clause in &mut checked {
        clause.zonk(ir::Solved {
            subst: &declared,
            evidence: &checker.evidence,
        });
    }
    let ty = declared.apply(&checker.finalize(&expected));
    checker.subst = prev_subst;
    checker.constraints.extend(prev_constraints);
    covered?;
    Ok(ir::Method {
        name: name.into(),
        ty,
        arity,
        clauses: checked.into(),
    })
}

/// Check one clause against the function type its context knows, if any; `own` names the function itself in its
/// body
///
/// Returns the clause and its function type
fn check_clause(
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

fn check_clause_coverage(checker: &mut TypeChecker, name: &Ident, clauses: &[ir::Clause]) -> TypeResult<()> {
    let rows: Vec<patterns::Row> = clauses
        .iter()
        .map(|clause| patterns::Row {
            patterns: &clause.params,
            guard: clause.guard.as_ref(),
        })
        .collect();
    for Unreachable { row, covered_by } in patterns::unreachable_rows(&rows, &checker.registry) {
        checker.warnings.push(TypeWarning::UnreachableClause {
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

fn clause_arity(clauses: &[&FnDecl]) -> TypeResult<usize> {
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

fn substitute_type_in(ty: &Type, mapping: &HashMap<TypeVar, Type>) -> Type {
    Subst::from_mappings(mapping.clone()).apply(ty)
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
    let checked = check_declarations(checker, &program.declarations, &mut module_env, loader)
        .map(|module| checker.modules.push(module));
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
                let mut field_tys = Vec::with_capacity(variant.fields.len());
                for field in &variant.fields {
                    field_tys.push(checker.type_expr_to_type_scoped(&field.node, env, Some(&mut param_scope))?);
                }
                // A constructor without fields is a value, not a function of no arguments
                let ctor_ty = if field_tys.is_empty() {
                    result_ty.clone()
                } else {
                    Type::fun(field_tys, result_ty.clone())
                };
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
