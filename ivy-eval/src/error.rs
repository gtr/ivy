use ivy_types::ModuleId;
use ivy_utils::Span;
use miette::Diagnostic;
use thiserror::Error;

pub type EvalResult<T> = Result<T, EvalError>;

/// Where a piece of code was written: what a span in it is an offset into
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Origin {
    /// An imported module or the prelude
    Module(ModuleId),
    /// What the interpreter was handed to run, counted from 0: a file, or one input of a REPL session
    Input(u32),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CallSite {
    pub origin: Origin,
    pub span: Span,
}

/// What a checked program can still fail with, then `IllTyped` for what the checker normally rules out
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

    #[error("panic: {message}")]
    #[diagnostic(code(ivy::eval::panic))]
    Panic {
        message: String,
        #[label("panicked here")]
        span: Span,
    },

    #[error("not written yet: {message}")]
    #[diagnostic(code(ivy::eval::todo), help("this code path ends in a `todo`; write it to go on"))]
    Todo {
        message: String,
        #[label("this `todo` was reached")]
        span: Span,
    },

    // TODO(gtr): impls for `Option<Int>` and `Option<Bool>` share one slot at run time and the later one wins. its
    // methods then get the other's values and land here, from a file too
    #[error("Pattern match failed: no matching clause")]
    #[diagnostic(
        code(ivy::eval::match_failed),
        help("the checker saw these patterns cover every case, and this value still matched none. two known gaps do that: a value made before its type was redeclared, and a trait with impls that differ only in their type arguments, such as `Option<Int>` and `Option<Bool>`")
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

    /// An error from code written somewhere other than the input being run: `inner`'s span is in `origin`'s text
    #[error("{inner}")]
    #[diagnostic(code(ivy::eval::raised_elsewhere))]
    RaisedIn {
        origin: Origin,
        inner: Box<EvalError>,
        /// The outermost call that led into other code; none for a module that failed while it was loading
        called_from: Option<CallSite>,
    },

    #[error("`{name}` isn't available: module `{module}` failed while loading")]
    #[diagnostic(code(ivy::eval::module_failed))]
    ModuleFailed {
        name: String,
        module: String,
        #[label("`{module}` stopped before this was defined")]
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

    /// Reached through the gaps its help names or a bug in the checker
    // TODO(gtr): redefining a name in the REPL with another type doesn't check the functions that already use it. they
    // run as they were checked and land here or give a wrong answer
    #[error("Type mismatch at run time: expected {expected}, found {found}")]
    #[diagnostic(
        code(ivy::eval::ill_typed),
        help("the checker accepted this program, and it still went wrong here. two known gaps do that: a name or type redefined in the REPL while older code or values still use the old one, and a trait with impls that differ only in their type arguments, such as `Option<Int>` and `Option<Bool>`. anything else is a bug in ivy, not in your program")
    )]
    IllTyped {
        expected: String,
        found: String,
        #[label("expected {expected}")]
        span: Span,
    },
}
