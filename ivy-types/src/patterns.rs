mod matrix;

use crate::error::{Cause, Missing, MissingIn, Rest, TypeError, TypeResult};
use crate::infer::TypeChecker;
use crate::ir;
use crate::registry::TypeRegistry;
use ivy_utils::Span;
use matrix::{
    lower, matches_anything, missing_patterns, overlap, raise, raise_tuple, shared_row, useful, Pat, Patterns,
};
use std::slice;

const MAX_SHOWN: usize = 3;

pub(crate) struct Row<'p> {
    pub(crate) patterns: &'p [ir::Pattern],
    pub(crate) guard: Option<&'p ir::Expr>,
}

pub(crate) struct Unreachable {
    pub(crate) row: usize,
    pub(crate) covered_by: Option<usize>,
}

fn lower_rows(rows: &[Row], registry: &TypeRegistry) -> Vec<Vec<Pat>> {
    let lower_row = |row: &Row| row.patterns.iter().map(|pattern| lower(pattern, registry)).collect();
    rows.iter().map(lower_row).collect()
}

pub(crate) fn unreachable_rows(rows: &[Row], registry: &TypeRegistry) -> Vec<Unreachable> {
    let lowered = lower_rows(rows, registry);
    let mut earlier: Vec<Patterns> = Vec::new();
    let mut unguarded: Vec<usize> = Vec::new();
    let mut unreachable = Vec::new();
    for (index, patterns) in lowered.iter().enumerate() {
        let row = shared_row(patterns);
        if !useful(&earlier, &row, registry) {
            // Only a row that shares a value with this one can cover it: asking the matrix about each of thousands
            // of arms is slow
            let alone = earlier.iter().rposition(|one| {
                one.iter().zip(&row).all(|(theirs, ours)| overlap(theirs, ours))
                    && !useful(slice::from_ref(one), &row, registry)
            });
            unreachable.push(Unreachable {
                row: index,
                covered_by: alone.map(|one| unguarded[one]),
            });
        }
        // A guarded row can fall through: it doesn't cover the values it matches
        if rows[index].guard.is_none() {
            earlier.push(row);
            unguarded.push(index);
        }
    }
    unreachable
}

struct Uncovered {
    missing: Missing,
    cause: Cause,
}

pub(crate) fn check_coverage(rows: &[Row], position: MissingIn, span: Span, checker: &TypeChecker) -> TypeResult<()> {
    match missing_cases(rows, checker) {
        None => Ok(()),
        Some(Uncovered { missing, cause }) => Err(TypeError::NonExhaustive {
            missing,
            position,
            cause,
            span,
        }),
    }
}

/// Several columns are written as the tuple of them
fn missing_cases(rows: &[Row], checker: &TypeChecker) -> Option<Uncovered> {
    let registry = &checker.registry;
    let width = rows.first().map_or(1, |row| row.patterns.len());
    let lowered = lower_rows(rows, registry);
    let unguarded = rows.iter().zip(&lowered).filter(|(row, _)| row.guard.is_none());
    let matrix: Vec<Patterns> = unguarded.map(|(_, patterns)| shared_row(patterns)).collect();
    let witnesses = missing_patterns(&matrix, width, MAX_SHOWN + 1, registry);
    if witnesses.is_empty() {
        return None;
    }
    // Guards are the cause when the rows would cover everything if every guard held
    let all: Vec<Patterns> = lowered.iter().map(|patterns| shared_row(patterns)).collect();
    let cause = if missing_patterns(&all, width, 1, registry).is_empty() {
        Cause::Guards
    } else {
        Cause::Patterns
    };
    let anything = |witness: &Vec<Pat>| witness.iter().all(|pat| matches_anything(pat, registry));
    let missing = match witnesses.as_slice() {
        [only] if anything(only) => Missing::Anything,
        _ => Missing::Cases {
            shown: witnesses
                .iter()
                .take(MAX_SHOWN)
                .map(|witness| {
                    let mut columns: Vec<ir::Pattern> = witness.iter().map(|pat| raise(pat, registry)).collect();
                    if width != 1 {
                        columns = vec![raise_tuple(columns)];
                    }
                    let mut printer = ir::Printer::new(checker);
                    printer.patterns(&columns);
                    printer.finish()
                })
                .collect(),
            rest: if witnesses.len() > MAX_SHOWN {
                Rest::More
            } else {
                Rest::None
            },
        },
    };
    Some(Uncovered { missing, cause })
}

#[cfg(test)]
mod tests {
    use crate::{
        check_program_with_env, type_check_module, Cause, Missing, MissingIn, Rest, TypeChecker, TypeEnv, TypeError,
        TypeWarning,
    };

    const TYPES: &str = "type Option<a> = | None | Some(a);\n\
                         type Point = { x: Int, y: Int };\n\
                         type Switch = { on: Bool, level: Int };\n";

    /// The cases `source` misses, and the text of each unreachable arm or clause with the row that covers it
    fn coverage(modules: &[(&str, &str)], source: &str) -> (Vec<String>, Vec<(String, Option<String>)>) {
        let mut checker = TypeChecker::new();
        let mut env = TypeEnv::with_builtins();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        for (name, module_source) in modules {
            let module = ivy_parse::parse(module_source).expect("module parse failed");
            let exports = type_check_module(&module, &mut checker, &mut loader, name).expect("module check failed");
            checker.checked_modules.insert(name.to_string(), exports);
        }
        let program = ivy_parse::parse(source).expect("parse failed");
        let missing = match check_program_with_env(&program, &mut checker, &mut env, &mut loader) {
            Ok(_) => vec![],
            Err(TypeError::NonExhaustive { missing, .. }) => listed(&missing),
            Err(other) => panic!("{source}: {other:?}"),
        };
        let unreachable = checker.warnings.iter().filter_map(|warning| match warning {
            TypeWarning::UnreachableArm { span, covered_by }
            | TypeWarning::UnreachableClause {
                name: _,
                span,
                covered_by,
            } => Some((
                source[span.start..span.end].to_string(),
                covered_by.map(|earlier| source[earlier.start..earlier.end].to_string()),
            )),
            TypeWarning::ShadowedName { .. } => None,
        });
        (missing, unreachable.collect())
    }

    /// The missing cases as the errors list them: `_` for anything, `...` for more
    fn listed(missing: &Missing) -> Vec<String> {
        match missing {
            Missing::Anything => vec!["_".to_string()],
            Missing::Cases { shown, rest } => {
                let more = matches!(rest, Rest::More).then(|| "...".to_string());
                shown.iter().cloned().chain(more).collect()
            }
        }
    }

    fn missing(scrutinee: &str, arms: &str) -> Vec<String> {
        let source = format!("{TYPES}fn probe(value: {scrutinee}): Int => match value with {arms} end;");
        coverage(&[], &source).0
    }

    fn unreachable(source: &str) -> Vec<(String, Option<String>)> {
        coverage(&[], &format!("{TYPES}{source}")).1
    }

    #[test]
    fn a_match_reports_the_cases_it_misses() {
        let wide = ["True | False"; 22].join(", ");
        let wide_tuple = format!("({})", ["Bool"; 23].join(", "));
        let cases: &[(&str, &str, &[&str])] = &[
            ("Option<Int>", "| _ => 0", &[]),
            ("Option<Int>", "| Some(_) => 1", &["None"]),
            ("Option<Int>", "| Some(_) => 1 | None => 0", &[]),
            ("Option<Int>", "| Some(1) => 1 | None => 0", &["Some(_)"]),
            (
                "Option<Option<Int>>",
                "| Some(Some(_)) => 1 | None => 0",
                &["Some(None)"],
            ),
            ("Bool", "| True => 1", &["False"]),
            ("Bool", "| True => 1 | False => 0", &[]),
            ("()", "| () => 1", &[]),
            ("Int", "| 0 => 1 | 1 => 0", &["_"]),
            ("String", "| \"en\" => 1", &["_"]),
            ("[Int]", "| [_, ..] => 1", &["[]"]),
            ("[Int]", "| [] => 0 | [_] => 1", &["[_, _, ..]"]),
            ("[Int]", "| [] => 0 | [first, ..rest] => first", &[]),
            (
                "(Bool, Bool)",
                "| (True, True) => 1 | (False, False) => 0",
                &["(True, False)", "(False, True)"],
            ),
            ("(Bool, Bool)", "| (True, _) => 1 | (_, True) => 0", &["(False, False)"]),
            ("(Bool, Bool)", "| (True, True) => 1", &["(True, False)", "(False, _)"]),
            (
                "(Option<Bool>, Bool)",
                "| (Some(True), _) => 1 | (None, _) => 0",
                &["(Some(False), _)"],
            ),
            ("Int", "| number if number > 0 => 1", &["_"]),
            ("Int", "| number if number > 0 => 1 | _ => 0", &[]),
            ("Bool", "| True if 1 > 0 => 1 | False => 0", &["True"]),
            ("Point", "| Point { x = 0, y = _ } => 1", &["_"]),
            ("Point", "| Point { y = horizontal } => horizontal", &[]),
            (
                "Switch",
                "| Switch { on = True } => 1",
                &["Switch { on = False, level = _ }"],
            ),
            (
                "Switch",
                "| Switch { level = 0, on = True } => 1 | Switch { on = False } => 0",
                &["Switch { on = True, level = _ }"],
            ),
            (
                "Option<Switch>",
                "| Some(Switch { on = True }) => 1 | None => 0",
                &["Some(Switch { on = False, level = _ })"],
            ),
            (
                "(Bool, Bool, Bool, Bool)",
                "| (True | False, True | False, True | False, True) => 0",
                &[
                    "(True, True, True, False)",
                    "(True, True, False, False)",
                    "(True, False, True, False)",
                    "...",
                ],
            ),
            ("(Bool, Bool)", "| (True | False, True | False) => 0", &[]),
        ];
        for (scrutinee, arms, expected) in cases {
            assert_eq!(missing(scrutinee, arms), *expected, "{scrutinee}: {arms}");
        }
        assert_eq!(missing(&wide_tuple, &format!("| ({wide}, True) => 0")).len(), 4);
        assert!(missing(&wide_tuple, &format!("| ({wide}, _) => 0")).is_empty());
    }

    #[test]
    fn a_scrutinee_of_unknown_type_is_still_checked() {
        let source = "fn probe(value) => match value with | other if False => 1 end;";
        assert_eq!(coverage(&[], source).0, ["_"]);
    }

    #[test]
    fn a_match_warns_about_arms_that_can_never_match() {
        let arms = |arms: &str| unreachable(&format!("fn probe(value) => match value with {arms} end;"));
        let found = |arm: &str, covered_by: Option<&str>| vec![(arm.to_string(), covered_by.map(String::from))];
        assert_eq!(arms("| _ => 1 | 0 => 2"), found("0", Some("_")));
        assert_eq!(arms("| 0 => 1 | _ => 2"), []);
        assert_eq!(arms("| True => 1 | False => 2 | other => 3"), found("other", None));
        assert_eq!(
            arms("| Some(_) => 1 | None => 2 | Some(3) => 3"),
            found("Some(3)", Some("Some(_)"))
        );
        assert_eq!(
            arms("| 1 | 2 => 1 | 2 | 1 => 2 | _ => 3"),
            found("2 | 1", Some("1 | 2"))
        );
        assert_eq!(arms("| number if number > 0 => 1 | number => 2"), []);
        assert_eq!(
            arms("| number => 1 | other if other > 0 => 2"),
            found("other", Some("number"))
        );
        assert_eq!(
            arms("| Point { x = 0 } => 1 | Point { y = 0, x = 0 } => 2 | _ => 3"),
            found("Point { y = 0, x = 0 }", Some("Point { x = 0 }"))
        );
        assert_eq!(
            arms("| Switch { on = True } => 1 | Switch { on = False } => 2 | _ => 3"),
            found("_", None)
        );
        for column in ["True | False", "Some(True) | None"] {
            let wide = format!("({})", [column; 22].join(", "));
            let unreachable = arms(&format!("| {wide} => 1 | {wide} => 2 | _ => 3"));
            assert_eq!(unreachable[..1], found(&wide, Some(&wide)), "{column}");
        }
    }

    #[test]
    fn a_function_warns_about_clauses_that_can_never_match() {
        let small = ["True | False"; 3].join(", ");
        let wide = ["True | False"; 22].join(", ");
        type Found<'s> = (&'s str, Option<&'s str>);
        let cases: &[(&str, &[Found])] = &[
            ("fn f(n) if n > 0 => 1;\nfn f(n) => 2;", &[]),
            (
                "fn f(n) => 2;\nfn f(n) if n > 0 => 1;\nfn f(m) => 3;",
                &[
                    ("fn f(n) if n > 0 => 1;", Some("fn f(n) => 2;")),
                    ("fn f(m) => 3;", Some("fn f(n) => 2;")),
                ],
            ),
            (
                "fn f('x') => 1;\nfn f(_: Char) => 0;\nfn f('y') => 2;",
                &[("fn f('y') => 2;", Some("fn f(_: Char) => 0;"))],
            ),
            (
                "fn f(_: Char) => 0;\nfn f('x') => 1;",
                &[("fn f('x') => 1;", Some("fn f(_: Char) => 0;"))],
            ),
            ("fn f('x') => 1;\nfn f(_: Char) => 0;", &[]),
            (
                "fn step(s: Int, _: Char) => s;\nfn step(s: Int, ']') => s;",
                &[("fn step(s: Int, ']') => s;", Some("fn step(s: Int, _: Char) => s;"))],
            ),
            (
                "fn f(_: Char) => 0;\nfn g(n: Int) => n;\nfn f('x') => 1;",
                &[("fn f('x') => 1;", Some("fn f(_: Char) => 0;"))],
            ),
            (
                "fn f(True) => 1;\nfn f(False) => 2;\nfn f(_) => 3;",
                &[("fn f(_) => 3;", None)],
            ),
            (
                "fn f(None) => 0;\nfn f(Some(_)) => 1;\nfn f(_) => 2;",
                &[("fn f(_) => 2;", None)],
            ),
            (
                "fn f([]) => 0;\nfn f([_, ..]) => 1;\nfn f(_) => 2;",
                &[("fn f(_) => 2;", None)],
            ),
            ("fn f(True) => 1;\nfn f(_) => 2;", &[]),
            ("fn f(0) => 0;\nfn f(1) => 1;\nfn f(_) => 2;", &[]),
            (
                "fn f(x) => x;\nfn f(0) => 0;",
                &[("fn f(0) => 0;", Some("fn f(x) => x;"))],
            ),
            ("fn f(Point { x = 0 }) => 0;\nfn f(Point { x = _ }) => 1;", &[]),
            (
                "fn f(Point { x = _ }) => 0;\nfn f(Point { x = 0, y = 0 }) => 1;",
                &[(
                    "fn f(Point { x = 0, y = 0 }) => 1;",
                    Some("fn f(Point { x = _ }) => 0;"),
                )],
            ),
            (
                "fn f(1 | 2, _) => 0;\nfn f(3, _) => 1;\nfn f(2, True) => 2;",
                &[("fn f(2, True) => 2;", Some("fn f(1 | 2, _) => 0;"))],
            ),
            ("fn f() => 0;\nfn f() => 1;", &[("fn f() => 1;", Some("fn f() => 0;"))]),
        ];
        for (source, expected) in cases {
            let expected: Vec<(String, Option<String>)> = expected
                .iter()
                .map(|(clause, covered_by)| (clause.to_string(), covered_by.map(String::from)))
                .collect();
            assert_eq!(unreachable(source), expected, "{source}");
        }
        for columns in [small, wide] {
            let first = format!("fn f(({columns})) => 0;");
            for second in ["fn f(t) => 1;".to_string(), first.replace("=> 0", "=> 1")] {
                assert_eq!(
                    unreachable(&format!("{first}\n{second}\nfn f(_) => 2;"))[0],
                    (second, Some(first.clone()))
                );
            }
        }
    }

    #[test]
    fn a_function_must_take_every_case() {
        let cases: &[(&str, &str, &[&str], Cause)] = &[
            ("fn first([head, ..]) => head;", "first", &["[]"], Cause::Patterns),
            ("fn pick(Some(value)) => value;", "pick", &["None"], Cause::Patterns),
            ("fn greet(\"en\") => \"hello\";", "greet", &["_"], Cause::Patterns),
            ("fn many(0, 0, 0) => 1;", "many", &["_"], Cause::Patterns),
            (
                "fn both(Some(left), True) => left;\nfn both(None, False) => 0;",
                "both",
                &["(None, True)", "(Some(_), False)"],
                Cause::Patterns,
            ),
            (
                "fn flags(True, True, True, True) => 1;",
                "flags",
                &[
                    "(True, True, True, False)",
                    "(True, True, False, _)",
                    "(True, False, _, _)",
                    "...",
                ],
                Cause::Patterns,
            ),
            ("fn sign(number) if number > 0 => 1;", "sign", &["_"], Cause::Guards),
            (
                "fn sign(number) if number > 0 => 1;\nfn sign(number) if number <= 0 => 0;",
                "sign",
                &["_"],
                Cause::Guards,
            ),
            ("fn zero() if 1 > 2 => 0;", "zero", &["_"], Cause::Guards),
            (
                "fn flag(True) if 1 > 2 => 1;\nfn flag(False) => 0;",
                "flag",
                &["True"],
                Cause::Guards,
            ),
            (
                "fn first(Some(value)) if value > 0 => 1;\nfn first(Some(value)) => 2;",
                "first",
                &["None"],
                Cause::Patterns,
            ),
            ("fn area(Point { x = 0 }) => 0;", "area", &["_"], Cause::Patterns),
            (
                "trait Describe<a> { fn describe(value: a): String; }\n\
                 impl Describe for Bool { fn describe(True) => \"on\"; }",
                "describe",
                &["False"],
                Cause::Patterns,
            ),
            (
                "trait Describe<a> {\n\
                 fn describe(value: a): String;\n\
                 fn label(value: a): String if 1 > 2 => \"never\";\n\
                 }",
                "label",
                &["_"],
                Cause::Guards,
            ),
        ];
        for (source, function, expected, expected_cause) in cases {
            let program = ivy_parse::parse(&format!("{TYPES}{source}")).expect("parse failed");
            let error = crate::check_program(&program).expect_err("a case is missing");
            let TypeError::NonExhaustive {
                missing,
                position: MissingIn::Clauses { name },
                cause,
                span: _,
            } = &error
            else {
                panic!("{source}: {error:?}");
            };
            assert_eq!((name.as_str(), cause), (*function, expected_cause), "{source}");
            assert_eq!(listed(missing), *expected, "{source}");
        }
        let complete = [
            "fn first([]) => 0;\nfn first([head, ..]) => head;",
            "fn sign(number) if number > 0 => 1;\nfn sign(number) => 0;",
            "fn pick(Some(value)) => value;\nfn pick(None) => panic(\"nothing to pick\");",
            "fn area(Point { x = horizontal }) => horizontal;",
        ];
        for source in complete {
            assert_eq!(coverage(&[], &format!("{TYPES}{source}")), (vec![], vec![]), "{source}");
        }
    }

    #[test]
    fn a_missing_case_says_what_is_missing_and_what_to_write() {
        let guard_help = "a guard can be false, and then the next clause is tried: end with a clause that has no guard";
        let panic_help =
            "add a clause for each. if a case should never happen, say so: end with a clause that calls `panic`";
        let any_help = "end with a clause whose patterns are names or `_`. if the values it would take should never \
                        happen, say so: call `panic` there";
        let cases = [
            (
                "fn first([head, ..]) => head;",
                "`first` is missing a case for `[]`",
                panic_help,
            ),
            (
                "fn both(Some(left), True) => left;\nfn both(None, False) => 0;",
                "`both` is missing cases for `(None, True)`, `(Some(_), False)`",
                panic_help,
            ),
            (
                "fn flags(True, True, True, True) => 1;",
                "`flags` is missing cases for `(True, True, True, False)`, `(True, True, False, _)`, \
                 `(True, False, _, _)`, ...",
                panic_help,
            ),
            (
                "fn many(0, 0, 0) => 1;",
                "`many` needs a clause that takes any value",
                any_help,
            ),
            (
                "fn sign(number) if number > 0 => 1;",
                "`sign` needs a last clause without a guard",
                guard_help,
            ),
            (
                "fn zero() if 1 > 2 => 0;",
                "`zero` needs a last clause without a guard",
                guard_help,
            ),
            (
                "fn flag(True) if 1 > 2 => 1;\nfn flag(False) => 0;",
                "`flag` is missing a case for `True`",
                guard_help,
            ),
            (
                "fn first(Some(value)) if value > 0 => 1;\nfn first(Some(value)) => 2;",
                "`first` is missing a case for `None`",
                panic_help,
            ),
            (
                "fn probe(flag: Bool): Int => match flag with | True if 1 > 2 => 1 | False => 0 end;",
                "non-exhaustive patterns, missing: True",
                "add arms for: True, or use `_` to catch all (an arm with a guard doesn't count)",
            ),
            (
                "fn probe(flag: Bool): Int => match flag with | True if 1 > 2 => 1 | True => 0 end;",
                "non-exhaustive patterns, missing: False",
                "add arms for: False, or use `_` to catch all",
            ),
        ];
        for (source, message, help) in cases {
            let program = ivy_parse::parse(&format!("{TYPES}{source}")).expect("parse failed");
            let error = crate::check_program(&program).expect_err("a case is missing");
            let found = (
                error.to_string(),
                miette::Diagnostic::help(&error).map(|help| help.to_string()),
            );
            assert_eq!(found, (message.to_string(), Some(help.to_string())), "{source}");
        }
    }

    #[test]
    fn a_group_missing_a_case_still_warns_about_its_unreachable_clauses() {
        let source = "fn dup(True) => 1;\nfn dup(True) => 2;";
        let found = (
            vec!["False".to_string()],
            vec![("fn dup(True) => 2;".to_string(), Some("fn dup(True) => 1;".to_string()))],
        );
        assert_eq!(coverage(&[], source), found);
    }

    #[test]
    fn methods_and_defaults_warn_about_clauses_that_can_never_match() {
        let source = "trait Describe<a> {\n\
                      fn describe(value: a): String;\n\
                      fn label(value: a): String => \"any\";\n\
                      fn label(other: a): String => \"other\";\n\
                      }\n\
                      impl Describe for Bool {\n\
                      fn describe(flag) => \"any\";\n\
                      fn describe(True) => \"on\";\n\
                      }";
        let found = |clause: &str, covered_by: &str| (clause.to_string(), Some(covered_by.to_string()));
        assert_eq!(
            unreachable(source),
            [
                found(
                    "fn label(other: a): String => \"other\";",
                    "fn label(value: a): String => \"any\";"
                ),
                found("fn describe(True) => \"on\";", "fn describe(flag) => \"any\";"),
            ]
        );
    }

    #[test]
    fn a_module_names_its_own_constructors_bare() {
        let shapes = "module Shapes;\n\
                      pub type Shape = Dot | Line;\n\
                      pub fn name(shape: Shape): String => match shape with | Dot => \"dot\" end;";
        let module = ivy_parse::parse(shapes).expect("parse failed");
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        let error = type_check_module(&module, &mut TypeChecker::new(), &mut loader, "Shapes");
        let Err(TypeError::NonExhaustive { missing, .. }) = error else {
            panic!("expected a missing case, got {error:?}");
        };
        assert_eq!(listed(&missing), ["Line"]);
    }

    #[test]
    fn constructors_with_one_name_in_two_modules_are_different_cases() {
        let geometry = "module Geometry;\npub type Shape = Dot | Line | Circle(Int);";
        let source = |arms: &str| {
            format!(
                "type Mark = Dot | Cross;\n\
                 import Geometry;\n\
                 fn probe(shape: Geometry.Shape): Int => match shape with {arms} end;\n\
                 fn own(mark: Mark): Int => match mark with | Dot => 1 | Cross => 2 end;"
            )
        };
        let modules = [("Geometry", geometry)];
        assert_eq!(
            coverage(&modules, &source("| Geometry.Dot => 1")).0,
            ["Geometry.Line", "Geometry.Circle(_)"]
        );
        let all = "| Geometry.Dot => 1 | Geometry.Line => 2 | Geometry.Circle(_) => 3 | _ => 4";
        assert_eq!(
            coverage(&modules, &source(all)),
            (vec![], vec![("_".to_string(), None)])
        );
    }
}
