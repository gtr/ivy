pub(crate) mod exhaustiveness;
mod matrix;
mod redundancy;

pub(crate) use matrix::ConstructorScope;
pub use redundancy::unreachable_clause_warnings;

#[cfg(test)]
pub(crate) fn with_option() -> (crate::TypeRegistry, crate::TypeEnv) {
    let program = ivy_parse::parse("type Option<a> = | None | Some(a);").expect("parse failed");
    let mut checker = crate::TypeChecker::new();
    let mut env = crate::TypeEnv::new();
    let mut loader = ivy_parse::ModuleLoader::new(vec![]);
    crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).expect("Option checks");
    (checker.registry, env)
}
