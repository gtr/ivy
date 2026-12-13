use miette::{Diagnostic, NamedSource, Report};

use ivy_eval::EvalError;
use ivy_parse::{ModuleLoader, ParseError};
use ivy_syntax::Program;
use ivy_types::{unreachable_clause_warnings, TypeChecker, TypeEnv, TypeError};

fn report<E: Diagnostic + Send + Sync + 'static>(diagnostic: E, source: &str, filename: &str) {
    let report = Report::new(diagnostic).with_source_code(NamedSource::new(filename, source.to_string()));
    eprintln!("{report:?}");
}

pub(crate) fn print_parse_error(error: ParseError, source: &str, filename: &str) {
    report(error, source, filename);
}

/// A module's run error is rendered against the module's own file, which the loader read
pub(crate) fn print_eval_error(error: EvalError, source: &str, filename: &str, loader: &ModuleLoader) {
    if let EvalError::InModule { module, inner } = error {
        match loader.get(&module) {
            Some(parsed) => report(*inner, &parsed.source, &parsed.path.display().to_string()),
            None => eprintln!("{:?}", Report::new(EvalError::InModule { module, inner })),
        }
        return;
    }
    report(error, source, filename);
}

pub(crate) fn print_warnings(program: &Program, checker: &TypeChecker, env: &TypeEnv, source: &str, filename: &str) {
    for warning in checker.warnings.iter().cloned() {
        report(warning, source, filename);
    }
    for warning in unreachable_clause_warnings(&program.declarations, &checker.registry, env) {
        report(warning, source, filename);
    }
}

pub(crate) fn print_type_error(error: TypeError, source: &str, filename: &str) {
    // For module type errors, render against the module's own source.
    if let TypeError::ModuleTypeError {
        file_path,
        module_source,
        inner,
        ..
    } = &error
    {
        let inner = inner.as_ref().clone();
        let file_path = file_path.clone();
        let module_source = module_source.clone();
        print_type_error(inner, &module_source, &file_path);
        return;
    }
    report(error, source, filename);
}
