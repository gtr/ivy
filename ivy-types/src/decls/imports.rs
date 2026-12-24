use crate::check::type_check_module;
use crate::env::{ModuleExports, TypeEnv};
use crate::error::{TypeError, TypeResult};
use crate::infer::TypeChecker;
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::ImportKind;
use ivy_syntax::{Ident, Span};
use std::sync::Arc;

pub(super) fn check_import(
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

    if checker.loaded_modules.contains(&module_name) {
        let cycle: Vec<String> = checker.loaded_modules.iter().cloned().collect();
        return Err(TypeError::circular_import(&module_name, cycle, span));
    }

    let parsed = loader.load(&path_strings).map_err(|e| match &e {
        ivy_parse::ModuleLoadError::NotFound { .. } => TypeError::module_not_found(&module_name, span),
        ivy_parse::ModuleLoadError::IoError { message, .. } => TypeError::module_io_error(&module_name, message, span),
        ivy_parse::ModuleLoadError::ParseError { message, .. } => {
            TypeError::module_parse_error(&module_name, message, span)
        }
    })?;

    let module_program = parsed.program.clone();
    let source = parsed.source.clone();
    let file_path = parsed.path.clone();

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
