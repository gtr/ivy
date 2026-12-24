use std::collections::HashMap;

use miette::{Diagnostic, NamedSource, Report};

use ivy_eval::{CallSite, EvalError, Origin};
use ivy_parse::{ModuleLoader, ParseError};
use ivy_types::{ArityNote, TypeChecker, TypeError};

fn report<E: Diagnostic + Send + Sync + 'static>(diagnostic: E, source: &str, filename: &str) {
    let report = Report::new(diagnostic).with_source_code(NamedSource::new(filename, source.to_string()));
    eprintln!("{report:?}");
}

pub(crate) fn print_parse_error(error: ParseError, source: &str, filename: &str) {
    report(error, source, filename);
}

/// The text of what has run: a run-time error is drawn where its code was written, which may be another file than
/// the one being run
#[derive(Default)]
pub(crate) struct Sources {
    pub(crate) prelude: Option<SourceFile>,
    inputs: HashMap<u32, SourceFile>,
}

pub(crate) struct SourceFile {
    pub(crate) name: String,
    pub(crate) text: String,
}

impl Sources {
    /// Keep the text of the input the interpreter is about to be handed as number `input`
    pub(crate) fn add_input(&mut self, input: u32, filename: &str, source: &str) {
        let file = SourceFile {
            name: filename.to_string(),
            text: source.to_string(),
        };
        self.inputs.insert(input, file);
    }

    /// The file name and text `origin` was read from
    fn find<'s>(
        &'s self,
        origin: Origin,
        checker: &TypeChecker,
        loader: &'s ModuleLoader,
    ) -> Option<(String, &'s str)> {
        let kept = |file: &'s SourceFile| (file.name.clone(), file.text.as_str());
        match origin {
            Origin::Input(input) => self.inputs.get(&input).map(kept),
            Origin::Module(module) if Some(module) == checker.prelude_module() => self.prelude.as_ref().map(kept),
            Origin::Module(module) => {
                let parsed = loader.get(checker.checked().registry.module_name(module)?)?;
                Some((parsed.path.display().to_string(), parsed.source.as_str()))
            }
        }
    }
}

/// Draw `error`, raised while input number `input` ran, against the text its code was written in, then say which
/// call led there if that code isn't the input's own
pub(crate) fn print_eval_error(
    error: EvalError,
    input: u32,
    sources: &Sources,
    checker: &TypeChecker,
    loader: &ModuleLoader,
) {
    let (origin, inner, called_from) = match error {
        EvalError::RaisedIn {
            origin,
            inner,
            called_from,
        } => (origin, inner, called_from),
        error => (Origin::Input(input), Box::new(error), None),
    };
    match sources.find(origin, checker, loader) {
        Some((filename, source)) => report(*inner, source, &filename),
        // Drawn against any other text, the labels would point at the wrong code
        None => eprintln!("{:?}", Report::new(*inner)),
    }
    let Some(CallSite { origin, span }) = called_from else {
        return;
    };
    let before = sources
        .find(origin, checker, loader)
        .and_then(|(filename, source)| Some((filename, source.get(..span.start)?)));
    if let Some((filename, before)) = before {
        let line = before.matches('\n').count() + 1;
        let column = before.chars().rev().take_while(|&c| c != '\n').count() + 1;
        eprintln!("  called from {filename}:{line}:{column}\n");
    }
}

pub(crate) fn print_warnings(checker: &TypeChecker, source: &str, filename: &str) {
    for warning in checker.warnings().iter().cloned() {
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
    let mut error = error;
    if let TypeError::ArityMismatch {
        span,
        note: Some(ArityNote::MissingOnlyArgument(_) | ArityNote::MissingLastArgument(_)),
        ..
    } = &mut error
    {
        // miette draws a label of several lines over a label inside it: the call's label keeps to its first line
        if let Some(first_line) = source.get(span.start..span.end).and_then(|call| call.lines().next()) {
            span.end = span.start + first_line.trim_end().len();
        }
    }
    report(error, source, filename);
}
