#![allow(clippy::result_large_err)]

pub mod bindgroups;
mod check;
mod decls;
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
pub use check::{check_prelude, check_program, check_program_with_env, type_check_module};
pub use env::{Binding, LocalId, ModuleExports, Target, TypeEnv, TypeVarGen};
pub use error::{
    ArityNote, Cause, CycleFix, Duplicate, HeadProblem, LetFix, Missing, MissingIn, Provider, Rest, TypeError,
    TypeErrorKind, TypeResult, TypeWarning,
};
pub use infer::TypeChecker;
pub use registry::{CtorId, DefId, ImplId, ImplInfo, ModuleId, Passes, TraitId, TraitInfo, TypeRegistry, VariantInfo};
pub use subst::Subst;
pub use types::{Scheme, TraitConstraint, Type, TypeRef, TypeVar};
pub use unify::unify;
