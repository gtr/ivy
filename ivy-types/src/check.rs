use crate::decls::{
    check_constructor_names, check_decl, check_fn, check_impl_head, check_impl_methods, check_trait_defaults,
    clauses_by_name, declare_types, define_type,
};
use crate::env::{ModuleExports, Target, TypeEnv};
use crate::error::{Duplicate, TypeError, TypeResult};
use crate::evidence::Member;
use crate::infer::{ModuleNames, TypeChecker};
use crate::registry::ImplId;
use crate::types::{Scheme, Type, TypeVar};
use crate::{bindgroups, ir};
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::{Decl, FnDecl, TypeBody};
use ivy_syntax::pattern::collect_pattern_idents;
use ivy_syntax::{collect_public_names, hints, Program, Span, Spanned};
use std::collections::{HashMap, HashSet};
use std::mem;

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
/// 4. values in dependency order. functions that call each other are checked and generalised as one group; impl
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
