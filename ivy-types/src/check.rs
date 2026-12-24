use crate::checker::{ModuleNames, Scope};
use crate::decls::{
    check_fn_group, check_impl_heads, check_impl_methods, check_imports, check_let, check_signature, check_trait_decl,
    check_trait_defaults, check_types, define_values, ImplHead,
};
use crate::env::ModuleExports;
use crate::{bindgroups, ir, TypeChecker, TypeEnv, TypeError, TypeResult};
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::{Decl, FnDecl};
use ivy_syntax::pattern::collect_pattern_idents;
use ivy_syntax::{collect_public_names, hints, Program, Span, Spanned};
use std::collections::HashMap;
use std::mem;

#[cfg(test)]
pub(crate) fn check_program(program: &Program) -> TypeResult<ir::Module> {
    let mut env = TypeEnv::with_builtins();
    let mut checker = TypeChecker::new();
    let mut loader = ModuleLoader::new(vec![]);

    check_declarations(&mut checker, &program.declarations, &mut env, &mut loader)
}

/// Check a module's declarations, in an order that lets each step see what it needs:
///
/// 1. imports: the module's own types, declared next, shadow imported ones
/// 2. types, then an ID for every value name: a signature or a body can refer to any of them
/// 3. signatures and traits, then impl heads: a body can use any trait or impl of the module, wherever it is written
/// 4. values in dependency order. functions that call each other are checked and generalised as one group; impl
///    methods and trait default bodies are checked along with them
/// 5. the finished module, with every type filled in. A pass over the typed IR goes after this step
///
/// The IR items come back in the order they were checked, which is the order they run in
fn check_declarations(
    checker: &mut TypeChecker,
    decls: &[Spanned<Decl>],
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<ir::Module> {
    check_imports(checker, env, decls, loader)?;
    let earlier_muts = checker.solver.open_muts.len();
    check_types(checker, env, decls)?;
    let clauses = define_values(checker, decls)?;
    let signatures = check_signatures_and_traits(checker, env, decls)?;
    let impl_heads = check_impl_heads(checker, env, decls)?;
    let mut items = Vec::new();
    for group in bindgroups::order_value_bindings(decls)? {
        items.extend(check_group(
            checker,
            env,
            decls,
            &group,
            &clauses,
            &signatures,
            &impl_heads,
        )?);
    }
    let module = finish_module(checker, items, earlier_muts)?;
    Ok(module)
}

fn check_signatures_and_traits<'d>(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    decls: &'d [Spanned<Decl>],
) -> TypeResult<HashMap<&'d str, Span>> {
    let mut signatures = HashMap::new();
    for decl in decls {
        match &decl.node {
            Decl::TypeSig { name, ty, .. } => {
                check_signature(checker, env, name, ty)?;
                signatures.entry(name.name.as_str()).or_insert(ty.span);
            }
            Decl::Trait {
                name,
                params,
                items,
                span,
                ..
            } => check_trait_decl(checker, env, name, params, items, *span)?,
            // TODO(gtr): modules...
            Decl::Module { .. } | Decl::Measure { .. } => {}
            Decl::Import { .. } | Decl::Type { .. } | Decl::Impl { .. } | Decl::Let { .. } | Decl::Fn(_) => {}
        }
    }
    Ok(signatures)
}

/// Check a binding group: the clauses of functions that use each other, or one declaration of another kind
///
/// A definition shadows a prelude or imported name instead of unifying with it; only a signature in this program
/// constrains it
fn check_group(
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    decls: &[Spanned<Decl>],
    group: &[usize],
    clauses: &HashMap<&str, Vec<&FnDecl>>,
    signatures: &HashMap<&str, Span>,
    impl_heads: &HashMap<usize, ImplHead>,
) -> TypeResult<Vec<ir::Item>> {
    let first = group[0];
    let decl = &decls[first];
    Ok(match &decl.node {
        Decl::Fn(_) => {
            let functions: Vec<(&[&FnDecl], Option<Span>)> = group
                .iter()
                .filter_map(|&i| match &decls[i].node {
                    Decl::Fn(FnDecl { name, .. }) => Some(name.name.as_str()),
                    _ => None,
                })
                .map(|name| (&clauses[name][..], signatures.get(name).copied()))
                .collect();
            let functions = check_fn_group(checker, env, &functions)?;
            functions.into_iter().map(ir::Item::Fn).collect()
        }
        Decl::Let {
            is_pub: _,
            is_mut,
            pattern,
            ty,
            value,
        } => {
            let mut idents = Vec::new();
            collect_pattern_idents(&pattern.node, &mut idents);
            for ident in idents {
                if !signatures.contains_key(ident.name.as_str()) {
                    env.remove(&ident.name);
                }
            }
            let item = check_let(checker, env, *is_mut, pattern, ty.as_ref(), value, decl.span)?;
            vec![item]
        }
        Decl::Trait {
            name, params, items, ..
        } => Vec::from_iter(check_trait_defaults(checker, env, name, params, items)?),
        Decl::Impl {
            trait_name,
            for_type,
            methods,
            ..
        } => {
            let head = &impl_heads[&first];
            let checked = check_impl_methods(checker, env, head, trait_name, for_type.span, methods)?;
            vec![ir::Item::Impl(checked)]
        }
        Decl::Module { .. } | Decl::Import { .. } | Decl::Type { .. } | Decl::TypeSig { .. } | Decl::Measure { .. } => {
            vec![]
        }
    })
}

fn finish_module(checker: &mut TypeChecker, items: Vec<ir::Item>, earlier_muts: usize) -> TypeResult<ir::Module> {
    let mut module = ir::Module {
        id: checker.scope.module,
        items,
    };
    checker.settle_rest(earlier_muts)?;
    module.zonk(ir::Solved {
        subst: &checker.solver.subst,
        evidence: &checker.solver.evidence,
    });
    #[cfg(debug_assertions)]
    module.assert_impls_chosen();
    checker.solver.evidence.clear();
    Ok(module)
}

/// Check the prelude, which owns the types it declares, and make it the scope every later module starts from
pub fn check_prelude(
    program: &Program,
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<()> {
    let prelude = checker.registry.add_module("Prelude");
    checker.modules.prelude_module = Some(prelude);
    let user_module = mem::replace(&mut checker.scope.module, prelude);
    let checked =
        check_program_with_env(program, checker, env, loader).map(|module| checker.modules.checked.push(module));
    checker.scope.module = user_module;
    checker.scope.names = ModuleNames::provided_by_prelude(env.binding_names());
    checker.scope.type_names = ModuleNames::provided_by_prelude(env.types.keys().map(String::as_str));
    checker.modules.prelude = Some(env.clone());
    checked
}

/// Type check a program with a given type environment and search paths for imports.
pub fn check_program_with_env(
    program: &Program,
    checker: &mut TypeChecker,
    env: &mut TypeEnv,
    loader: &mut ModuleLoader,
) -> TypeResult<ir::Module> {
    checker.scope.warnings.clear();
    // A rejected input leaves nothing behind: not a name, a type, a trait, an impl, a module it imported, nor the
    // placeholder type a function has while its clauses are checked. Restoring the checker and the env whole is the
    // one way to be sure of that
    let before = (checker.clone(), env.clone());
    let checked = check_declarations(checker, &program.declarations, env, loader);
    if checked.is_err() {
        // What the input was warned about before it failed is still true of it
        let warnings = mem::take(&mut checker.scope.warnings);
        (*checker, *env) = before;
        checker.scope.warnings = warnings;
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

pub(crate) fn type_check_module(
    program: &Program,
    checker: &mut TypeChecker,
    loader: &mut ModuleLoader,
    module_name: &str,
) -> TypeResult<ModuleExports> {
    let public_names = collect_public_names(&program.declarations);
    let mut module_env = checker.modules.prelude.clone().unwrap_or_else(TypeEnv::with_builtins);
    let module = checker.registry.add_module(module_name);
    let importer = mem::replace(&mut checker.scope, Scope::new(module));
    let checked = check_declarations(checker, &program.declarations, &mut module_env, loader)
        .map(|module| checker.modules.checked.push(module));
    checker.scope = importer;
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
