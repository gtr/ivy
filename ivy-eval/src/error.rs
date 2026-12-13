use ivy_utils::Span;
use miette::Diagnostic;
use thiserror::Error;

pub type EvalResult<T> = Result<T, EvalError>;

/// What a checked program can still fail with, then `IllTyped` for what the checker should have ruled out
#[derive(Error, Debug, Diagnostic)]
pub enum EvalError {
    #[error("Division by zero")]
    #[diagnostic(code(ivy::eval::division_by_zero))]
    DivisionByZero {
        #[label("division by zero")]
        span: Span,
    },

    #[error("Index out of bounds: {index} (length {length})")]
    #[diagnostic(code(ivy::eval::index_out_of_bounds), help("valid indices are 0..{length}"))]
    IndexOutOfBounds {
        index: i64,
        length: usize,
        #[label("index out of bounds")]
        span: Span,
    },

    #[error("Pattern match failed: no matching clause")]
    #[diagnostic(
        code(ivy::eval::match_failed),
        help("consider adding a wildcard arm `_ => ...` to handle unmatched values")
    )]
    MatchFailed {
        #[label("no pattern matched this value")]
        span: Span,
    },

    #[error("Value error: {message}")]
    #[diagnostic(code(ivy::eval::value_error))]
    ValueError {
        message: String,
        #[label("invalid value")]
        span: Span,
    },

    #[error("File error: {message}")]
    #[diagnostic(code(ivy::eval::file_error))]
    FileError {
        message: String,
        #[label("while reading or writing a file")]
        span: Span,
    },

    #[error("error while running module {module}: {inner}")]
    #[diagnostic(code(ivy::eval::module_run_error))]
    InModule { module: String, inner: Box<EvalError> },

    #[error("`{name}` isn't available: module `{module}` failed while loading")]
    #[diagnostic(code(ivy::eval::module_failed))]
    ModuleFailed {
        name: String,
        module: String,
        #[label("`{module}` stopped before it defined this")]
        span: Span,
    },

    // TODO(gtr): the checker should reject assigning to an immutable name. today it is a run error
    #[error("Cannot assign to immutable binding: {name}")]
    #[diagnostic(code(ivy::eval::immutable_assignment))]
    ImmutableAssignment {
        name: String,
        #[label("this binding is immutable")]
        span: Span,
    },

    /// A top-level name whose `let` failed in an earlier input, or hasn't run yet
    #[error("Undefined variable: {name}")]
    #[diagnostic(
        code(ivy::eval::undefined_variable),
        help("`{name}` has no value: its `let` failed or hasn't run yet")
    )]
    UndefinedVariable {
        name: String,
        #[label("has no value yet")]
        span: Span,
    },

    #[error("Bug in ivy: expected {expected}, found {found}")]
    #[diagnostic(
        code(ivy::eval::ill_typed),
        help("the checker accepted a program it shouldn't have. this is a bug in ivy, not in your program")
    )]
    IllTyped {
        expected: String,
        found: String,
        #[label("expected {expected}")]
        span: Span,
    },
}
