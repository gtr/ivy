//! Ivy Eval
//!
//! Tree-walking interpreter that runs the typed IR the checker produces.

mod builtins;
mod dictionary;
mod error;
mod eval;
mod eval_ops;
mod frame;
mod pattern;
#[cfg(test)]
mod tests;
mod value;

pub use error::{CallSite, EvalError, EvalResult, Origin};
pub use eval::Interpreter;
pub use value::Value;
