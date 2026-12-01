use ivy_syntax::lit::Literal;
use ivy_syntax::pattern::Pattern;
use ivy_syntax::{Span, Spanned};

use super::matrix::{missing_patterns, row_count, rows, ConstructorScope, MAX_ROWS};
use crate::error::{TypeError, TypeResult};
use crate::types::Type;

const MAX_SHOWN: usize = 3;

pub(crate) fn check_exhaustiveness(
    scrutinee_ty: &Type,
    patterns: &[&Pattern],
    scope: ConstructorScope,
    span: Span,
) -> TypeResult<()> {
    let missing = find_missing_patterns(scrutinee_ty, patterns, scope);

    if !missing.is_empty() {
        return Err(TypeError::NonExhaustive { missing, span });
    }

    Ok(())
}

fn find_missing_patterns(ty: &Type, patterns: &[&Pattern], scope: ConstructorScope) -> Vec<String> {
    if matches!(ty, Type::Var(_) | Type::Fun(_, _)) {
        return vec![];
    }
    // too many or-pattern combinations to check in reasonable time, so accept the match
    if patterns.iter().map(|p| row_count(&[p])).fold(0, usize::saturating_add) > MAX_ROWS {
        return vec![];
    }
    let matrix: Vec<Vec<Pattern>> = patterns.iter().copied().flat_map(|p| rows(&[p])).collect();

    let witnesses = missing_patterns(&matrix, 1, MAX_SHOWN + 1, scope);
    let mut missing: Vec<String> = witnesses.iter().take(MAX_SHOWN).map(|w| describe(&w[0])).collect();
    if witnesses.len() > MAX_SHOWN {
        missing.push("...".to_string());
    }
    missing
}

fn describe(pattern: &Pattern) -> String {
    match pattern {
        Pattern::Wildcard | Pattern::Var(_) => "_".to_string(),
        Pattern::Lit(Literal::Bool(b)) => b.to_string(),
        Pattern::Lit(Literal::Unit) => "()".to_string(),
        Pattern::Lit(Literal::Int(n)) => n.to_string(),
        Pattern::Lit(Literal::Char(c)) => format!("'{}'", c),
        Pattern::Lit(Literal::String(s)) => format!("\"{}\"", s),
        Pattern::Lit(Literal::Float(f)) => f.to_string(),
        Pattern::Constructor { name, args } if args.is_empty() => name.name.clone(),
        Pattern::Constructor { name, args } => format!("{}({})", name.name, describe_all(args)),
        Pattern::Tuple { elements } => format!("({})", describe_all(elements)),
        Pattern::List { elements } if elements.is_empty() => "[]".to_string(),
        Pattern::List { elements } => format!("[{}]", describe_all(elements)),
        Pattern::Cons { head, tail } => format!("[{} | {}]", describe(&head.node), describe(&tail.node)),
        Pattern::Record { name, .. } => format!("{} {{ ... }}", name.name),
        Pattern::Or { left, .. } => describe(&left.node),
    }
}

fn describe_all(elements: &[Spanned<Pattern>]) -> String {
    elements
        .iter()
        .map(|e| describe(&e.node))
        .collect::<Vec<_>>()
        .join(", ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::patterns::with_option;

    fn missing_for_arms(ty: &Type, arms: &str) -> Vec<String> {
        let program = ivy_parse::parse(&format!("let r = match x with {arms} end;")).expect("parse failed");
        let ivy_syntax::Decl::Let { value, .. } = &program.declarations[0].node else {
            panic!("expected a let");
        };
        let ivy_syntax::Expr::Match { arms, .. } = &value.node else {
            panic!("expected a match");
        };
        let patterns: Vec<&Pattern> = arms.iter().map(|arm| &arm.pattern.node).collect();
        let (registry, env) = with_option();
        let scope = ConstructorScope {
            registry: &registry,
            env: &env,
        };
        find_missing_patterns(ty, &patterns, scope)
    }

    #[test]
    fn test_option_cases() {
        let (_, env) = with_option();
        let option = &env.get("None").expect("None is defined").ty;
        assert!(missing_for_arms(option, "| _ -> 0").is_empty());
        assert_eq!(missing_for_arms(option, "| Some(_) -> 1"), vec!["None"]);
        assert!(missing_for_arms(option, "| Some(_) -> 1 | None -> 0").is_empty());
        assert_eq!(missing_for_arms(option, "| Some(1) -> 1 | None -> 0"), vec!["Some(_)"]);
    }

    #[test]
    fn test_bool_and_list_cases() {
        assert_eq!(missing_for_arms(&Type::Bool, "| true -> 1"), vec!["false"]);
        assert!(missing_for_arms(&Type::Bool, "| true -> 1 | false -> 0").is_empty());
        assert_eq!(missing_for_arms(&Type::list(Type::Int), "| [_ | _] -> 1"), vec!["[]"]);
    }

    #[test]
    fn test_reports_every_missing_case() {
        let ty = Type::Tuple(vec![Type::Bool, Type::Bool]);
        let missing = missing_for_arms(&ty, "| (true, true) -> 1 | (false, false) -> 0");
        assert_eq!(missing, vec!["(true, false)", "(false, true)"]);
    }

    #[test]
    fn test_long_missing_list_is_truncated() {
        let small = ["true|false"; 3].join(", ");
        let ty = Type::Tuple(vec![Type::Bool; 4]);
        let missing = missing_for_arms(&ty, &format!("| ({small}, true) -> 0"));
        assert_eq!(
            missing,
            vec![
                "(true, true, true, false)",
                "(true, true, false, false)",
                "(true, false, true, false)",
                "..."
            ]
        );
    }

    #[test]
    fn test_or_pattern_blowup_is_skipped() {
        let wide = ["true|false"; 22].join(", ");
        let ty = Type::Tuple(vec![Type::Bool; 23]);
        assert!(missing_for_arms(&ty, &format!("| ({wide}, true) -> 0")).is_empty());
    }
}
