#![allow(clippy::result_large_err)]

mod bindgroups;
mod check;
mod checker;
mod decls;
mod env;
mod error;
mod evidence;
mod infer;
pub mod ir;
mod patterns;
mod registry;
mod subst;
mod suggest;
mod types;
mod unify;
pub use check::{check_prelude, check_program_with_env};
pub use checker::{Checked, TypeChecker};
pub use env::{Binding, LocalId, Target, TypeEnv};
pub use error::{ArityNote, MissingIn, TypeError, TypeResult};
pub use registry::{CtorId, DefId, ImplId, ModuleId, Passes, TraitId, TypeId, TypeRegistry};
pub use types::Scheme;
