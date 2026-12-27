use super::*;
use crate::check::{check_program_with_env, type_check_module};
use crate::decls::{check_impl_heads, check_impl_methods};
use crate::error::{ArityNote, CycleFix, Duplicate, HeadProblem, LetFix, Takes};
use ivy_syntax::decl::Decl;
use ivy_syntax::hints;
use ivy_syntax::Builtin;
use ivy_syntax::Spanned;

fn check(code: &str) -> TypeResult<Type> {
    let program = ivy_parse::parse(code).expect("parse failed");
    let mut env = TypeEnv::with_builtins();
    let mut checker = TypeChecker::new();

    let mut result = Type::Unit;
    for decl in &program.declarations {
        result = infer_decl(&mut checker, decl, &mut env)?;
    }
    Ok(checker.finalize(&result))
}

fn infer_decl(checker: &mut TypeChecker, decl: &Spanned<Decl>, env: &mut TypeEnv) -> TypeResult<Type> {
    match &decl.node {
        Decl::Let { pattern, value, .. } => {
            let value_ty = checker.infer(value, env)?.ty;
            // Bind the pattern variable to the type
            if let Pattern::Var(ident) = &pattern.node {
                let scheme = env.generalize(&checker.finalize(&value_ty));
                let id = checker.define_value(ident);
                env.insert(ident.name.clone(), Target::Def(id), scheme);
            }
            Ok(value_ty)
        }
        Decl::Fn(_) => Ok(Type::Unit), // TODO(gtr): Function declarations need more work...
        _ => Ok(Type::Unit),
    }
}

#[test]
fn test_infer_arithmetic() {
    assert_eq!(check("1 + 2;").unwrap(), Type::Int);
    assert_eq!(check("3.0 * 4.0;").unwrap(), Type::Float);
}

#[test]
fn test_infer_comparison() {
    assert_eq!(check("1 < 2;").unwrap(), Type::Bool);
    assert_eq!(check("1 == 2;").unwrap(), Type::Bool);
}

#[test]
fn test_infer_list() {
    let ty = check("[1, 2, 3];").unwrap();
    assert_eq!(ty, Type::list(Type::Int));
}

#[test]
fn test_infer_tuple() {
    let ty = check("(1, True);").unwrap();
    assert_eq!(ty, Type::Tuple(vec![Type::Int, Type::Bool]));
}

#[test]
fn test_infer_if() {
    assert_eq!(check("if True then 1 else 2;").unwrap(), Type::Int);
}

#[test]
fn test_infer_lambda() {
    // Lambda must be in expression context, not at top level
    let ty = check("let f = fn (x) => x + 1; f;").unwrap();
    assert_eq!(ty, Type::fun(vec![Type::Int], Type::Int));
}

#[test]
fn test_type_error() {
    assert!(check("1 + True;").is_err());
}

#[test]
fn test_if_branch_mismatch() {
    assert!(check("if True then 1 else \"no\";").is_err());
}

/// Run the full type-checking pipeline (handles type decls, including aliases).
fn check_program(code: &str) -> TypeResult<()> {
    let program = ivy_parse::parse(code).expect("parse failed");
    let mut env = TypeEnv::with_builtins();
    let mut checker = TypeChecker::new();
    let mut loader = ivy_parse::ModuleLoader::new(vec![]);
    crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
}

fn at(code: &str, text: &str) -> Span {
    let start = code.rfind(text).unwrap();
    Span::new(start, start + text.len())
}

fn check_module(code: &str) -> TypeResult<()> {
    let program = ivy_parse::parse(code).expect("parse failed");
    let mut checker = TypeChecker::new();
    let mut loader = ivy_parse::ModuleLoader::new(vec![]);
    type_check_module(&program, &mut checker, &mut loader, "M").map(|_| ())
}

#[test]
fn test_alias_simple() {
    assert!(check_program("type Latitude = Float; let x: Latitude = 45.0;").is_ok());
}

#[test]
fn test_alias_mismatch() {
    // String value doesn't match a Float alias.
    assert!(check_program("type Latitude = Float; let x: Latitude = \"hi\";").is_err());
}

#[test]
fn test_alias_compound() {
    let code = "type Env = [(String, Int)]; let e: Env = [(\"x\", 1), (\"y\", 2)];";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_alias_parametric() {
    let code = "type Pair<a, b> = (a, b); let p: Pair<Int, String> = (1, \"hi\");";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_alias_chain() {
    // Aliases of aliases should expand transitively
    let code = "type A = Int; type B = A; let x: B = 42;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_alias_function_type() {
    let code = "type IntFn = Int -> Int; fn double(x) => x * 2; let f: IntFn = double;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_newtype_distinct_from_underlying() {
    // Float cannot be assigned to a Latitude position.
    assert!(check_program("newtype Latitude = Float; let lat: Latitude = 45.0;").is_err());
}

#[test]
fn test_newtype_construction() {
    // Wrapping with the constructor works.
    assert!(check_program("newtype Latitude = Float; let lat = Latitude(45.0);").is_ok());
}

#[test]
fn test_newtype_unwrap_via_match() {
    let code = "newtype Latitude = Float; \
                let lat = Latitude(45.0); \
                let raw = match lat with | Latitude(f) => f end;";
    assert!(check_program(code).is_ok());
}

// annotation type-var scope is shared
#[test]
fn test_lambda_type_var_scope_is_consistent() {
    let code = "let f: a -> a = fn (x) => 5; let r = f(\"hi\");";
    assert!(check_program(code).is_err());
}

// record patterns must use the registry
#[test]
fn test_record_pattern_uses_registry() {
    let code = "type Person = { name: String, age: Int }; \
                fn f(p) => match p with | Person { age = a } => a + \"oops\" end;";
    assert!(check_program(code).is_err());
}

// or-patterns must bind matching name sets
#[test]
fn test_or_pattern_requires_matching_bindings() {
    let code = "let r = match Some(1) with | Some(x) | None => x end;";
    assert!(check_program(code).is_err());
}

#[test]
fn test_match_guards() {
    let guarded = "fn sign(number: Int): Int => match number with | value if value > 0 => 1 | _ => 0 end;";
    assert!(check_program(guarded).is_ok());
    let not_bool = "fn sign(number: Int): Int => match number with | value if value => 1 | _ => 0 end;";
    assert!(check_program(not_bool).is_err());
    let only_guarded = "fn sign(number: Int): Int => match number with | value if value > 0 => 1 end;";
    let error = check_program(only_guarded).expect_err("a guarded arm covers nothing");
    assert!(matches!(error, TypeError::NonExhaustive { .. }));
    assert_eq!(
        miette::Diagnostic::help(&error).map(|help| help.to_string()),
        Some("a guard can be false, and then the next arm is tried: end with an arm that has no guard".to_string())
    );
}

#[test]
fn test_result_chaining_is_rejected_without_the_name_hint() {
    use miette::Diagnostic;
    let error = check_program("fn first(result) => result?;").expect_err("`?` is not supported yet");
    assert!(matches!(error, TypeError::ResultChainingUnsupported { .. }));
    assert!(error.help().is_none());
}

#[test]
fn test_true_and_false_are_ordinary_names() {
    assert!(check_program("fn check(false) => false;\nlet one: Int = check(1);").is_ok());
}

#[test]
fn test_parentheses_keep_their_span() {
    let code = "let numbers = [(  1  ), \"apple\"];";
    let error = check_program(code).expect_err("a list mixes Int and String");
    let parenthesized = Span::new(code.find('(').unwrap(), code.find(')').unwrap() + 1);
    assert!(
        matches!(error, TypeError::Mismatch { expected_span: Some(span), .. } if span == parenthesized),
        "{error:?}"
    );
}

#[test]
fn test_a_mismatch_is_reported_where_the_expected_type_meets_the_expression() {
    let code = "fn pick(flag: Bool): Int => if flag then 1 else \"two\";";
    let error = check_program(code).expect_err("the else branch is a String");
    assert!(
        matches!(error, TypeError::Mismatch { span, expected_span: Some(expected_span), .. }
            if span == at(code, "\"two\"") && expected_span == at(code, "Int")),
        "{error:?}"
    );
}

#[test]
fn test_a_mismatch_points_at_the_wrong_operand_and_the_one_it_disagrees_with() {
    let cases = [
        ("let text = \"n\" ++ 3;", "3", "String", "Int", Some("\"n\"")),
        (
            "let lists = [1] ++ [\"one\"];",
            "[\"one\"]",
            "Int",
            "String",
            Some("[1]"),
        ),
        ("let list = [1, ..[\"one\"]];", "[\"one\"]", "Int", "String", Some("1")),
        ("let sum = 1 + 2.5;", "2.5", "Int", "Float", Some("1")),
        (
            "fn addText(value) => value + \"one\";",
            "\"one\"",
            "Int",
            "String",
            None,
        ),
        ("let same = 1 == \"one\";", "\"one\"", "Int", "String", Some("1")),
        ("let both = 1 and True;", "1", "Bool", "Int", None),
        ("let opposite = not 1;", "1", "Bool", "Int", None),
        ("let negative = -\"one\";", "\"one\"", "Int", "String", None),
        ("let item = [2][\"one\"];", "\"one\"", "Int", "String", None),
        (
            "let changed = do { let mut count = 0; count = \"one\"; };",
            "\"one\"",
            "Int",
            "String",
            Some("count"),
        ),
    ];
    for (code, wrong, expects, finds, because) in cases {
        let error = check_program(code).expect_err(code);
        let TypeError::Mismatch {
            expected,
            found,
            span,
            expected_span,
            ..
        } = &error
        else {
            panic!("{code}: {error:?}");
        };
        assert_eq!(
            (expected.to_string(), found.to_string()),
            (expects.to_string(), finds.to_string()),
            "{code}"
        );
        assert_eq!(
            (*span, *expected_span),
            (at(code, wrong), because.map(|text| at(code, text))),
            "{code}"
        );
    }
}

#[test]
fn test_a_missing_impl_names_the_type_that_lacks_it() {
    let cases = [
        ("show(Red)", None),
        ("show([Red])", Some("Show<[Color]>")),
        ("show((1, Red))", Some("Show<(Int, Color)>")),
    ];
    for (code, wanted) in cases {
        let error = check_with_prelude(&format!("type Color = Red | Green;\nlet text = {code};")).expect_err(code);
        let TypeError::NoImplFound { ty, needed_by, .. } = &error else {
            panic!("{code}: {error:?}");
        };
        assert_eq!(ty.to_string(), "Color", "{code}");
        assert_eq!(needed_by.as_ref().map(ToString::to_string).as_deref(), wanted, "{code}");
    }
}

#[test]
fn test_a_wrong_pipe_is_reported_as_a_call_given_its_input_last() {
    let add = "fn add(left: Int, right: Int) => left + right;\n";
    let code = format!("{add}let total = \"five\" |> add(1);");
    let error = check_program(&code).expect_err("the input is a String");
    assert!(
        matches!(error, TypeError::Mismatch { span, expected_span: Some(expected_span), .. }
            if span == at(&code, "\"five\"") && expected_span == at(&code, "add")),
        "{error:?}"
    );

    let code = format!("{add}let total = 5 |> add(1, 2);");
    let error = check_program(&code).expect_err("the pipe gives a third argument");
    assert!(
        matches!(error, TypeError::ArityMismatch { expected: 2, found: 3, span, note: Some(ArityNote::PipedLast(piped)), .. }
            if span == at(&code, "add(1, 2)") && piped == at(&code, "5")),
        "{error:?}"
    );

    let code = format!("{add}let total = 5 |> add(_, 1, 2);");
    let error = check_program(&code).expect_err("the pipe gives the first of three arguments");
    assert!(
        matches!(
            error,
            TypeError::ArityMismatch { note: Some(ArityNote::PipedIntoHole(piped)), .. } if piped == at(&code, "5")
        ),
        "{error:?}"
    );

    let code = "let number = 3;\nlet total = 5 |> number;";
    let error = check_program(code).expect_err("the stage is an Int");
    assert!(
        matches!(error, TypeError::NotCallable { ty: Type::Int, span } if span == at(code, "number")),
        "{error:?}"
    );
}

#[test]
fn test_a_result_of_unknown_type_takes_no_extra_written_argument() {
    let never = "fn never(value) => never(value);\n";
    let code = format!("{never}fn pick(flag) => if flag then never(1, 2) else 3;");
    let error = check_program(&code).expect_err("`never` takes one argument");
    assert!(
        matches!(error, TypeError::ArityMismatch { expected: 1, found: 2, span, note: None, .. }
            if span == at(&code, "never(1, 2)")),
        "{error:?}"
    );
    let piped = format!("{never}fn pick(flag) => if flag then 2 |> never(1) else 3;");
    let error = check_program(&piped).expect_err("the pipe gives `never` a second argument");
    assert!(
        matches!(
            error,
            TypeError::ArityMismatch {
                expected: 1,
                found: 2,
                note: Some(ArityNote::PipedLast(_)),
                ..
            }
        ),
        "{error:?}"
    );
}

#[test]
fn test_a_call_with_a_hole_is_a_function_of_the_missing_argument() {
    let pad = "let pad = fn (text: String, width: Int) => text;\n";
    let cases = [
        ("let padded = pad(_, 8);\npadded;", "String -> String"),
        ("let padded = pad(\"\", _);\npadded;", "Int -> String"),
    ];
    for (code, expected) in cases {
        assert_eq!(check(&format!("{pad}{code}")).unwrap().to_string(), expected, "{code}");
    }
    let generalised = "type Pair<a, b> = Pair(a, b);\nlet pairUp = Pair(_, True);\n\
                       let both = (pairUp(1), pairUp(\"one\"));";
    assert!(check_program(generalised).is_ok());
}

#[test]
fn test_a_second_hole_in_a_call_is_an_error() {
    let code = "fn add(left: Int, right: Int) => left + right;\nlet both = add(_, _);";
    let error = check_program(code).expect_err("two holes");
    let first = code.find('_').unwrap();
    assert!(
        matches!(error, TypeError::SeveralHoles { span, first: first_span }
            if span == at(code, "_") && first_span == Span::new(first, first + 1)),
        "{error:?}"
    );
    let nested = "fn add(left: Int, right: Int) => left + right;\nlet nested = add(_, add(1, _)(2));";
    assert!(check_program(nested).is_ok());
}

#[test]
fn test_a_wrong_argument_next_to_a_hole_points_at_the_argument() {
    let code = "fn add(left: Int, right: Int) => left + right;\nlet wrong = add(_, \"two\");";
    let error = check_program(code).expect_err("the second argument is a String");
    assert!(
        matches!(error, TypeError::Mismatch { span, .. } if span == at(code, "\"two\"")),
        "{error:?}"
    );
    let piped = "fn add(left: Int, right: Int) => left + right;\nlet wrong = \"one\" |> add(_, 2);";
    let error = check_program(piped).expect_err("the input is a String");
    assert!(
        matches!(error, TypeError::Mismatch { span, .. } if span == at(piped, "\"one\"")),
        "{error:?}"
    );
}

#[test]
fn test_function_types_print_as_they_are_written() {
    let cases = [
        ("Int -> Bool", "Int -> Bool"),
        ("(Int, String) -> Bool", "(Int, String) -> Bool"),
        ("(Int -> Int) -> Int", "(Int -> Int) -> Int"),
        ("((Int, String)) -> Bool", "((Int, String)) -> Bool"),
        ("() -> Int", "() -> Int"),
        (
            "(Int, (Int, String) -> Bool) -> [Int -> Int]",
            "(Int, (Int, String) -> Bool) -> [Int -> Int]",
        ),
        ("(Int, [Int]) -> (Int, Int)", "(Int, [Int]) -> (Int, Int)"),
        ("Int -> (String -> Bool)", "Int -> (String -> Bool)"),
        ("(()) -> Int", "(()) -> Int"),
        ("() -> (() -> ())", "() -> (() -> ())"),
    ];
    let env = TypeEnv::with_builtins();
    let printed_type = |source: &str| {
        let parsed = ivy_parse::parse_type(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
        let ty = TypeChecker::new()
            .type_expr_to_type_scoped(&parsed.node, &env, None)
            .unwrap();
        ty.normalize().to_string()
    };
    for (source, expected) in cases {
        assert_eq!(printed_type(source), expected, "{source}");
        assert_eq!(printed_type(expected), expected, "{expected} printed again");
    }
}

#[test]
fn test_a_call_gives_exactly_the_declared_arguments() {
    let definitions = "fn add(left: Int, right: Int) => left + right;\n\
                       fn five() => 5;\n\
                       fn identity(value) => value;\n\
                       fn makeAdder(amount: Int) => fn (number: Int) => number + amount;\n\
                       type Pair<a, b> = Pair(a, b);\n\
                       type Signal = Off | On(Int);\n";
    let accepted = [
        "let sum: Int = add(1, 2);",
        "let number: Int = five();",
        "let function: () -> Int = five;",
        "let increment: Int -> Int = add(1, _);",
        "let adder: Int -> (Int -> Int) = makeAdder;",
        "let six: Int = makeAdder(1)(5);",
        "let six: Int = 5 |> (makeAdder(1));",
        "let six: Int = 5 |> add(1);",
        "let pair: Pair<Int, String> = Pair(1, \"one\");",
        "let half: String -> Pair<Int, String> = Pair(1, _);",
        "let signal: Signal = Off;",
        "let thunk: () -> Int = fn () => 1;",
        "fn apply(function) => function(1, 2);\nlet sum: Int = apply(add);",
    ];
    for code in accepted {
        let checked = check_program(&format!("{definitions}{code}"));
        assert!(checked.is_ok(), "{code}: {checked:?}");
    }

    let close = |code: &str| Span::new(code.len() - 2, code.len() - 1);
    let short = [
        (
            "let increment = add(1);",
            2,
            1,
            ArityNote::MissingLastArgument as fn(Span) -> ArityNote,
        ),
        ("let nothing = identity();", 1, 0, ArityNote::MissingOnlyArgument),
        ("let half = Pair(1);", 2, 1, ArityNote::MissingLastArgument),
    ];
    for (code, expected_count, found_count, note) in short {
        let code = format!("{definitions}{code}");
        let error = check_program(&code).expect_err("an argument is missing");
        assert!(
            matches!(&error, TypeError::ArityMismatch { expected, found, note: Some(found_note), .. }
                if (*expected, *found, *found_note) == (expected_count, found_count, note(close(&code)))),
            "{code}: {error:?}"
        );
    }
    let wrong_count = [
        ("let sum = add(1, 2, 3);", 2, 3, None),
        ("let number = five(1);", 0, 1, None),
        ("let partial = add(_);", 2, 1, None),
        ("let increment = add();", 2, 0, None),
        ("let six = makeAdder(1, 5);", 1, 2, None),
        ("let six = 5 |> makeAdder(1);", 1, 2, Some("5")),
        ("let sum = 5 |> add;", 2, 1, Some("5")),
    ];
    for (code, expected_count, found_count, piped) in wrong_count {
        let code = format!("{definitions}{code}");
        let error = check_program(&code).expect_err("the wrong number of arguments");
        let expected_note = piped.map(|input| ArityNote::PipedLast(at(&code, input)));
        assert!(
            matches!(&error, TypeError::ArityMismatch { expected, found, note, .. }
                if (*expected, *found, *note) == (expected_count, found_count, expected_note)),
            "{code}: {error:?}"
        );
    }
    let not_this_type = ["let number: Int = five;", "let signal = Off();", "let on: Signal = On;"];
    for code in not_this_type {
        let checked = check_program(&format!("{definitions}{code}"));
        assert!(
            matches!(checked, Err(TypeError::Mismatch { .. } | TypeError::NotCallable { .. })),
            "{code}: {checked:?}"
        );
    }
}

#[test]
fn test_function_types_of_different_parameter_counts_are_different_types() {
    let definitions = "fn add(left: Int, right: Int) => left + right;\n\
                       fn each(function: a -> b, value: a): b => function(value);\n\
                       fn apply(function) => function(1, 2);\n";
    let cases = [
        ("let curried: Int -> (Int -> Int) = add;", 1, 2),
        ("let first = each(fn (left, right) => left, 1);", 1, 2),
        ("let result = apply(fn (number) => number);", 2, 1),
        ("let thunk: () -> Int = fn (unit: ()) => 1;", 0, 1),
    ];
    for (code, expected, found) in cases {
        let error = check_program(&format!("{definitions}{code}")).expect_err("the parameter counts differ");
        assert!(
            matches!(&error, TypeError::ParameterCountMismatch { expected_count, found_count, expected_span: Some(_), .. }
                if (*expected_count, *found_count) == (expected, found)),
            "{code}: {error:?}"
        );
    }
}

#[test]
fn test_a_clause_is_checked_against_what_its_function_is_expected_to_be() {
    let code = "fn add :: (Int, Int) -> Int;\nfn add(left) => left;";
    let error = check_program(code).expect_err("the signature has two parameters");
    assert!(
        matches!(&error, TypeError::ParameterCountMismatch { expected_count: 2, found_count: 1, span, expected_span, .. }
            if *span == at(code, "add") && *expected_span == Some(at(code, "(Int, Int) -> Int"))),
        "{error:?}"
    );
    assert!(
        error
            .to_string()
            .ends_with("expected `(Int, Int) -> Int`, found `a -> a`"),
        "{error}"
    );

    let code = "fn five :: Int;\nfn five() => 5;";
    let error = check_program(code).expect_err("the signature is not a function");
    assert!(
        matches!(&error, TypeError::Mismatch { expected: Type::Int, found: Type::Fun(_, _), span, expected_span, .. }
            if *span == at(code, "five") && *expected_span == Some(at(code, "Int"))),
        "{error:?}"
    );

    let code = "fn isEven(number) => if number == 0 then 1 else isOdd(number - 1, 0);\n\
                fn isOdd(number) => if number == 0 then 0 else isEven(number - 1);";
    let error = check_program(code).expect_err("`isOdd` takes one argument");
    assert!(
        matches!(&error, TypeError::ArityMismatch { takes: Takes::Call, expected: 1, found: 2, span, .. }
            if *span == at(code, "isOdd(number - 1, 0)")),
        "{error:?}"
    );
    assert_eq!(error.to_string(), "`isOdd` takes 1 argument, but this call gives it 2");

    let sentences = [
        ("let sum = add(1);", "`add` takes 2 arguments, but this call gives it 1"),
        (
            "let sum = (add)(1);",
            "this function takes 2 arguments, but this call gives it 1",
        ),
        (
            "let sum = (fn (number) => number)();",
            "this function takes 1 argument, but this call gives it 0",
        ),
    ];
    for (code, sentence) in sentences {
        let error = check_program(&format!("fn add(left, right) => left + right;\n{code}"))
            .expect_err("an argument is missing");
        assert_eq!(error.to_string(), sentence, "{code}");
    }
}

#[test]
fn test_a_mismatch_says_how_to_fix_what_it_can_tell() {
    let help = |code: &str| {
        let error = check_program(code).expect_err(code);
        miette::Diagnostic::help(&error).map(|help| help.to_string())
    };
    let cases = [
        ("fn five() => 5;\nlet six = five + 1;", Some(hints::UNCALLED)),
        ("fn five() => 5;\nlet number: Int = five;", Some(hints::UNCALLED)),
        ("fn five() => 5;\nlet number: String = five;", None),
        ("fn add(left: Int, right: Int) => left + right;\nlet curried: Int -> (Int -> Int) = add;", Some(hints::FUNCTION_RESULT)),
        ("let thunk: () -> Int = fn (unit) => 1;", Some(hints::NO_PARAMETERS)),
        ("let sum = 1 + \"one\";", Some(hints::ADD_STRINGS)),
        ("let sum = 1 + 2.5;", None),
        ("let product = True * 2;", Some("`*` works on numbers")),
        ("let text = \"n\" ++ 3;", Some(hints::CONCAT)),
        ("let lists = [1] ++ [\"one\"];", None),
        ("let both = 1 and True;", Some("`and` works on `Bool` values")),
        ("type Handler = { run: Int -> Int };\nfn add(left: Int, right: Int) => left + right;\nlet handler = Handler { run = add };", None),
    ];
    for (code, expected) in cases {
        assert_eq!(help(code), expected.map(str::to_string), "{code}");
    }
    let unlabelled = "type Handler = { run: Int -> Int };\nfn add(left: Int, right: Int) => left + right;\n\
                      let handler = Handler { run = add };";
    let error = check_program(unlabelled).expect_err("`run` takes one argument");
    assert!(
        error
            .to_string()
            .ends_with("expected `Int -> Int`, found `(Int, Int) -> Int`"),
        "{error}"
    );
}

#[test]
fn test_only_the_mismatch_with_the_expected_type_points_at_its_reason() {
    let code = "fn pick(number: Int): Int => if number then 1 else 2;";
    let error = check_program(code).expect_err("the condition is an Int");
    assert!(
        matches!(
            error,
            TypeError::Mismatch {
                expected_span: None,
                ..
            }
        ),
        "{error:?}"
    );
    let code = "type Point = { x: Int, y: Int };\n\
                trait Area<a> { fn area(shape: a): Int; }\n\
                impl Area for Point { fn area(point: Int) => 1; }";
    let error = check_program(code).expect_err("the parameter isn't a Point");
    let head = code.find("Point {").unwrap();
    assert!(
        matches!(error, TypeError::Mismatch { expected_span: Some(span), .. } if span == Span::new(head, head + 5)),
        "{error:?}"
    );
}

#[test]
fn test_a_tuple_index_picks_its_element_type() {
    assert!(check_program("let second: String = (1, \"one\")[1];").is_ok());
    let annotated = "let second: ((Int, String)) -> Int = fn (pair) => pair[1];";
    assert!(matches!(check_program(annotated), Err(TypeError::Mismatch { .. })));
    assert!(matches!(
        check_program("let missing = (1, 2)[5];"),
        Err(TypeError::TupleIndexOutOfRange { index: 5, .. })
    ));
    let computed = "fn pick(pair: (Int, Int), position: Int) => pair[position];";
    assert!(matches!(
        check_program(computed),
        Err(TypeError::TupleIndexNotLiteral { .. })
    ));
}

#[test]
fn test_impl_method_parameters_take_the_head_type() {
    let area = "type Point = { x: Int, y: Int };\n\
                trait Area<a> { fn area(shape: a): Int; }\n\
                impl Area for Point { fn area(point) => point.x * point.y; }\n\
                let size: Int = area(Point { x = 2, y = 3 });";
    assert!(check_program(area).is_ok());
    let show = "type Point = { x: Int, y: Int };\n\
                impl Show for Point { fn show(point) => \"Point({point.x}, {point.y})\"; }\n\
                println(show(Point { x = 1, y = 2 }));";
    assert!(check_with_prelude(show).is_ok());
}

#[test]
fn test_a_wrong_impl_body_is_a_mismatch_in_the_body() {
    let code = "type Point = { x: Int, y: Int };\n\
                trait Area<a> { fn area(shape: a): Int; }\n\
                impl Area for Point { fn area(point) => if point.x > 0 then point.x else \"none\"; }";
    let error = check_program(code).expect_err("the else branch is a String");
    let none = code.find("\"none\"").unwrap();
    assert!(
        matches!(error, TypeError::Mismatch { span, .. } if span == Span::new(none, none + 6)),
        "{error:?}"
    );
}

#[test]
fn test_impl_bodies_resolve_their_field_accesses() {
    let total = "type Point = { x: Int, y: Int };\n\
                 type Cloud = { points: [Point] };\n\
                 trait Total<a> { fn total(value: a): Int; }\n\
                 impl Total for Cloud { fn total(cloud: Cloud) => foldl(fn (sum, point) => sum + point.x, 0, cloud.points); }\n\
                 let cloudTotal: Int = total(Cloud { points = [Point { x = 1, y = 2 }] });";
    assert!(check_with_prelude(total).is_ok());
    let unknown_field = "type Point = { x: Int, y: Int };\n\
                         type Cloud = { points: [Point] };\n\
                         trait Total<a> { fn total(value: a): Int; }\n\
                         impl Total for Cloud { fn total(cloud) => foldl(fn (sum, point) => sum + point.z, 0, cloud.points); }";
    let error = check_with_prelude(unknown_field).expect_err("Point has no field z");
    assert!(matches!(error, TypeError::UndefinedField { .. }), "{error:?}");
}

#[test]
fn test_an_annotated_lambda_knows_its_parameter_types() {
    let code = "type Point = { x: Int, y: Int };\n\
                type Cloud = { points: [Point] };\n\
                let firstPoint: Cloud -> Point = fn (cloud) => cloud.points[0];";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_lambda_parameters_are_patterns() {
    let pair = "let addPair = fn ((left, right)) => left + right;\nlet total: Int = addPair((1, 2));";
    assert!(check_program(pair).is_ok());
    let wrapped = "type Box = Full(Int);\nlet open = fn (Full(content)) => content;\nlet count: Int = open(Full(1));";
    assert!(check_program(wrapped).is_ok());
    let not_a_pair = "let addPair = fn ((left, right)) => left + right;\nlet total = addPair(5);";
    let error = check_program(not_a_pair).expect_err("5 is not a pair");
    assert!(matches!(error, TypeError::Mismatch { .. }), "{error:?}");
}

#[test]
fn a_pattern_standing_alone_must_fit_every_value() {
    let types = "type Option<a> = None | Some(a);\ntype Box = Full(Int);\ntype Point = { x: Int, y: Int };\n";
    let rejected = [
        (
            "let Some(inner) = Some(1);",
            MissingIn::Let,
            "this `let` pattern doesn't fit every value: it has no case for `None`",
        ),
        (
            "fn firstOf(items: [Int]): Int => do { let [first, ..] = items; first };",
            MissingIn::Let,
            "this `let` pattern doesn't fit every value: it has no case for `[]`",
        ),
        (
            "let (0, second) = (1, 2);",
            MissingIn::Let,
            "this `let` pattern doesn't fit every value",
        ),
        (
            "let Point { x = 0, y } = Point { x = 1, y = 2 };",
            MissingIn::Let,
            "this `let` pattern doesn't fit every value",
        ),
        (
            "let open = fn (Some(content)) => content + 1;",
            MissingIn::Parameter,
            "this parameter's pattern doesn't fit every value: it has no case for `None`",
        ),
        (
            "let add = fn ((left, right), True) => left + right;",
            MissingIn::Parameter,
            "this parameter's pattern doesn't fit every value: it has no case for `False`",
        ),
    ];
    for (source, expected, message) in rejected {
        let error = check_program(&format!("{types}{source}")).expect_err("the pattern can fail");
        assert!(
            matches!(&error, TypeError::NonExhaustive { position, .. } if *position == expected),
            "{source}: {error:?}"
        );
        assert_eq!(error.to_string(), message, "{source}");
    }
    let accepted = [
        "let (first, (second, _)) = (1, (2, 3));",
        "let Full(content) = Full(1);",
        "let Point { x, y = _ } = Point { x = 1, y = 2 };",
        "let whole = Some(1);",
        "fn sum(pair: (Int, Int)): Int => do { let (left, right) = pair; left + right };",
        "let open = fn (Full(content), (left, _), ()) => content + left;",
    ];
    for source in accepted {
        let result = check_program(&format!("{types}{source}"));
        assert!(result.is_ok(), "{source}: {result:?}");
    }
}

#[test]
fn a_top_level_pattern_let_defines_its_names() {
    let accepted = [
        "let (first, second) = (1, \"one\");\nlet total: Int = first + 1;\nlet text: String = second;",
        "let total: Int = first + 1;\nlet (first, second) = (1, 2);",
        "type Box = Full(Int);\nlet Full(content) = Full(1);\nlet more: Int = content + 1;",
        "type Point = { x: Int, y: Int };\nlet Point { x, y = height } = Point { x = 1, y = 2 };\nlet area: Int = x * height;",
        "fn double(number: Int): Int => number * 2;\nlet (twice, same) = (double, fn (value) => value);\n\
         let four: Int = twice(same(2));",
    ];
    for source in accepted {
        let result = check_program(source);
        assert!(result.is_ok(), "{source}: {result:?}");
    }
    type Rejects = fn(&TypeError) -> bool;
    let rejected: [(&str, Rejects); 6] = [
        (
            "let (first, second) = (1, \"one\");\nlet total: Int = second;",
            |error| matches!(error, TypeError::Mismatch { .. }),
        ),
        (
            "let (same, other) = (fn (value) => value, 1);\nlet pair = (same(1), same(\"text\"));",
            |error| matches!(error, TypeError::Mismatch { .. }),
        ),
        ("let (first, second) = (1, 2);\nlet first = 3;", |error| {
            matches!(error, TypeError::DuplicateValue { .. })
        }),
        ("let (first, second) = (first, 2);", |error| {
            matches!(error, TypeError::CyclicDefinition { .. })
        }),
        ("let first :: String;\nlet (first, second) = (1, 2);", |error| {
            matches!(error, TypeError::Mismatch { .. })
        }),
        ("let (add, zero) = (fn (left, right) => left + right, 0);", |error| {
            matches!(error, TypeError::AmbiguousConstraint { .. })
        }),
    ];
    for (source, rejects) in rejected {
        let error = check_program(source).expect_err(source);
        assert!(rejects(&error), "{source}: {error:?}");
    }
    let signed = "let first :: Int;\nlet (first, second) = (1, 2);\nlet more: Int = first + second;";
    assert!(check_program(signed).is_ok());
}

#[test]
fn test_top_level_destructuring_let_checks_its_pattern() {
    assert!(check_program("let (first, second) = (1, 2);").is_ok());
    let error = check_program("let (first, second) = 5;").expect_err("5 is not a pair");
    assert!(matches!(error, TypeError::PatternMismatch { .. }), "{error:?}");
}

// or-pattern bindings must unify across sides
#[test]
fn test_or_pattern_unifies_binding_types() {
    let code = "type Either = | L(Int) | R(String); \
                fn f(e) => match e with | L(x) | R(x) => x end;";
    assert!(check_program(code).is_err());
}

#[test]
fn test_trait_decl_registers_methods() {
    let code = "trait Show<a> { fn show(x: a): String; } \
                impl Show for Int { fn show(n) => __intToString(n); } \
                let r = show(42);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_no_impl_found_grounds_error() {
    let code = "trait Show<a> { fn show(x: a): String; } \
                impl Show for Int { fn show(n) => __intToString(n); } \
                let r = show(True);";
    assert!(check_program(code).is_err());
}

#[test]
fn test_constraint_propagation_through_polymorphic_fn() {
    let code = "trait Show<a> { fn show(x: a): String; } \
                impl Show for Int { fn show(n) => __intToString(n); } \
                fn greet(x) => show(x); \
                let r = greet(42);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_constraint_propagation_unknown_impl() {
    let code = "trait Show<a> { fn show(x: a): String; } \
                impl Show for Int { fn show(n) => __intToString(n); } \
                fn greet(x) => show(x); \
                let r = greet(True);";
    assert!(check_program(code).is_err());
}

#[test]
fn test_unknown_trait_in_impl() {
    let code = "impl NoSuch for Int { fn foo(x) => x; }";
    assert!(check_program(code).is_err());
}

#[test]
fn two_impls_overlap_when_their_heads_have_the_same_constructor() {
    let check_heads = |first: &str, second: &str| {
        check_with_prelude(&format!(
            "type Boxes<a> = Option<a>;\n\
             trait Label<a> {{ fn label(value: a): String; }}\n\
             impl Label for {first} {{ fn label(_) => \"first\"; }}\n\
             impl Label for {second} {{ fn label(_) => \"second\"; }}"
        ))
    };
    let overlapping = [
        ("Int", "Int"),
        ("()", "()"),
        ("[a]", "[item]"),
        ("(a, b)", "(b, a)"),
        ("Option<a>", "Option<item>"),
        ("Option<a>", "Boxes<a>"),
        ("a -> b", "a -> b"),
    ];
    for (first, second) in overlapping {
        let result = check_heads(first, second);
        assert!(
            matches!(result, Err(TypeError::OverlappingImpls { .. })),
            "{first} and {second}: {result:?}"
        );
    }
    let apart = [
        ("Int", "Float"),
        ("()", "(a, b)"),
        ("(a, b)", "(a, b, c)"),
        ("[a]", "Option<a>"),
        ("Option<a>", "Result<a, b>"),
        ("(a, b)", "(a, b) -> c"),
        ("a -> b", "(a, b) -> c"),
        ("a -> b", "() -> a"),
    ];
    for (first, second) in apart {
        let result = check_heads(first, second);
        assert!(result.is_ok(), "{first} and {second}: {result:?}");
    }
}

#[test]
fn an_impl_head_is_a_constructor_applied_to_distinct_variables() {
    let check_head = |head: &str| {
        let code = format!(
            "type Meters = Int;\n\
             type Names = [String];\n\
             type Boxes<a> = Option<a>;\n\
             type Twice<a> = (a, a);\n\
             trait Label<a> {{ fn label(value: a): String; }}\n\
             impl Label for {head} {{ fn label(_) => \"any\"; }}"
        );
        let result = check_with_prelude(&code);
        (code, result)
    };
    let alias = |name: &str, ty: Type| HeadProblem::Alias { name: name.into(), ty };
    let var = |index: u32| Type::Var(TypeVar(index));
    let rejected = [
        ("Option<Int>", "Int", HeadProblem::Fixed, "Option<a>"),
        ("Option<Option<a>>", "Option<a>", HeadProblem::Fixed, "Option<a>"),
        ("Result<a, Int>", "Int", HeadProblem::Fixed, "Result<a, b>"),
        ("(Int, String)", "Int", HeadProblem::Fixed, "(a, b)"),
        ("[String]", "String", HeadProblem::Fixed, "[a]"),
        ("Int -> a", "Int", HeadProblem::Fixed, "a -> b"),
        ("a -> Int", "Int", HeadProblem::Fixed, "a -> b"),
        ("(left, left)", "left", HeadProblem::Repeated, "(a, b)"),
        ("Result<T, T>", "T", HeadProblem::Repeated, "Result<a, b>"),
        ("Names", "Names", alias("Names", Type::list(Type::String)), "[a]"),
        ("[Meters]", "Meters", alias("Meters", Type::Int), "[a]"),
        (
            "Twice<a>",
            "Twice<a>",
            alias("Twice", Type::Tuple(vec![var(0), var(0)])),
            "(a, b)",
        ),
    ];
    for (head, pointed_at, expected_problem, form) in rejected {
        match check_head(head) {
            (
                code,
                Err(TypeError::ImplHeadTooSpecific {
                    general, problem, span, ..
                }),
            ) => {
                assert_eq!(span, at(&code, pointed_at), "{head}");
                assert_eq!(
                    (problem, general.to_string().as_str()),
                    (expected_problem, form),
                    "{head}"
                );
            }
            (_, other) => panic!("{head}: {other:?}"),
        }
    }
    let accepted = [
        "Int",
        "()",
        "[item]",
        "(a, b)",
        "Option<a>",
        "Result<T, E>",
        "a -> b",
        "() -> a",
        "Meters",
        "Boxes<a>",
    ];
    for head in accepted {
        let (_, result) = check_head(head);
        assert!(result.is_ok(), "{head}: {result:?}");
    }
}

#[test]
fn test_multi_param_trait_rejected() {
    let code = "trait Bad<a, b> { fn x(a: a, b: b): a; }";
    assert!(check_program(code).is_err());
}

#[test]
fn a_trait_method_uses_the_trait_type() {
    let rejected = [
        ("fn other(value: b, count: Int): Int;", "other"),
        ("fn count: Int;", "count"),
        ("fn pair: (b, Int) -> b;", "pair"),
        ("fn same(value: a): a; fn other(): Int;", "other"),
        ("fn swap(first, second) => (second, first);", "swap"),
    ];
    for (methods, pointed_at) in rejected {
        let code = format!("trait Sample<a> {{ {methods} }}");
        match check_with_prelude(&code) {
            Err(TypeError::TraitTypeNotUsed { span, .. }) => {
                assert_eq!(&code[span.start..span.end], pointed_at, "{methods}");
            }
            other => panic!("{methods}: {other:?}"),
        }
    }
    let accepted = [
        "fn describe(value: a): String;",
        "fn equal(first: a, second: a): Bool;",
        "fn pick(tag: Int, value: a): String;",
        "fn total(items: [a]): Int;",
        "fn inside(value: Option<a>): Int;",
        "fn run(action: a -> Int): Int;",
        "fn parse(text: String): Option<a>;",
        "fn pick: (Int, a) -> String;",
        "fn default(): a;",
        "fn total(items: [a]): Int => 0;",
        "fn default(): a => todo(\"a default\");",
        "fn repeat(_: a, 0: Int): Int => 0; fn repeat(_, count) => count;",
    ];
    for methods in accepted {
        let result = check_with_prelude(&format!("trait Sample<a> {{ {methods} }}"));
        assert!(result.is_ok(), "{methods}: {result:?}");
    }
}

#[test]
fn only_a_function_leaves_its_impls_to_each_use() {
    let traits = "trait Default<a> { fn default(): a; fn name(value: a): String; }\n\
                  impl Default for Int { fn default() => 0; fn name(number) => \"int\"; }\n";
    let accepted = [
        "let smallest: Int = default();",
        "let label = name;\nlet both = (label(1), label(2));",
        "let label = fn (value) => name(value);",
        "let label = (fn (value) => name(value));",
        "let label = name(_);",
        "let label: Int -> String = do { name };",
        "let same = do { fn (value) => value };",
        "let empty = [];",
        "let double = do { fn (number) => number + number };\nlet both = (double(1), double(1.5));",
        "fn double(number) => number + number;\n\
         fn compose(outer, inner) => fn (value) => outer(inner(value));\n\
         let quadruple = compose(double, double);\nlet both = (quadruple(2), quadruple(1.5));",
    ];
    for source in accepted {
        let result = check_with_prelude(&format!("{traits}{source}"));
        assert!(result.is_ok(), "{source}: {result:?}");
    }
    let rejected = [
        ("let smallest = default();", "Default", LetFix::Type),
        ("let smallest = [default()];", "Default", LetFix::Type),
        ("let pair = (name, 1);", "Default", LetFix::Type),
        ("let shown = (show, 1);", "Show", LetFix::Type),
        ("let label = do { name };", "Default", LetFix::Lambda { params: 1 }),
        (
            "fn pairUp(left) => fn (right) => show(left) ++ show(right);\nlet withOne = pairUp(1);",
            "Show",
            LetFix::Lambda { params: 1 },
        ),
        (
            "fn pairUp(left) => fn (right) => show(left) ++ show(right);\nlet withOne = pairUp(1)(_);",
            "Show",
            LetFix::Lambda { params: 1 },
        ),
        (
            "let both = do { fn (left, right) => name(left) ++ name(right) };",
            "Default",
            LetFix::Lambda { params: 2 },
        ),
    ];
    for (source, needed, expected_fix) in rejected {
        match check_with_prelude(&format!("{traits}{source}")) {
            Err(TypeError::LetNeedsType { trait_name, fix, .. }) => {
                assert_eq!((trait_name.as_str(), fix), (needed, expected_fix), "{source}");
            }
            other => panic!("{source}: {other:?}"),
        }
    }
}

#[test]
fn a_let_mut_has_one_type_for_every_use() {
    let accepted = [
        "let mut render = fn (value) => \"none\";\n\
         fn install() => do { render = fn (value) => show(value); };\n\
         let installed = install();\nlet shown: String = render(42);",
        "let mut (render, count) = (fn (value) => \"none\", 0);\n\
         fn install() => do { render = fn (value) => show(value); };\n\
         let shown: String = render(42);",
        "let mut same = fn (value) => value;\nlet kept: Int = same(1);",
        "let mut add = fn (left, right) => left + right;\nlet sum = add(1.5, 2.5);",
        "let mut current: Int -> String = show;\nlet shown = current(1);",
    ];
    for source in accepted {
        let result = check_with_prelude(source);
        assert!(result.is_ok(), "{source}: {result:?}");
    }
    let mismatched = [
        "let mut current = show;\nlet first = current(1);\nlet second = current(\"a\");",
        "let mut same = fn (value) => value;\nfn change() => do { same = fn (value) => value + 1; };\n\
         let text = same(\"a\");",
        "let mut same = fn (left, right) => left == right;\nlet first = same(1, 2);\n\
         fn change() => do { same = fn (left, right) => eq(left, right); };\nlet second = same(\"a\", \"b\");",
        "let mut add = fn (left, right) => left + right;\nlet first = add(1, 2);\nlet second = add(1.5, 2.5);",
        "fn local() => do {\n\
           let mut render = fn (value) => \"none\";\n\
           render = fn (value) => show(value);\n\
           render(42) ++ render(\"a\")\n\
         };",
        "let mut (render, count) = (fn (value) => \"none\", 0);\n\
         let first = render(42);\nlet second = render(\"a\");",
    ];
    for source in mismatched {
        let result = check_with_prelude(source);
        assert!(
            matches!(result, Err(TypeError::Mismatch { .. })),
            "{source}: {result:?}"
        );
    }
    let unfixed = [
        "let mut render = fn (value) => show(value);",
        "let mut render = fn (value) => \"none\";\nfn install() => do { render = fn (value) => show(value); };",
        "let mut (render, count) = (fn (value) => \"none\", 0);\n\
         fn install() => do { render = fn (value) => show(value); };",
    ];
    for source in unfixed {
        match check_with_prelude(source) {
            Err(TypeError::LetNeedsType {
                name,
                fix,
                needed_by: Some(_),
                ..
            }) => assert_eq!((name.as_str(), fix), ("render", LetFix::MutType), "{source}"),
            other => panic!("{source}: {other:?}"),
        }
    }
}

#[test]
fn a_let_mut_keeps_its_one_type_across_inputs_and_modules() {
    let holder = "module Holder;\n\
                  pub let mut render = fn (value) => \"none\";\n\
                  pub let mut same = fn (value) => value;";
    #[derive(Debug, PartialEq)]
    enum Checked {
        Yes,
        Mismatch,
        NeedsType,
    }
    use Checked::{Mismatch, NeedsType, Yes};
    let sessions: [(&[&str], &[Checked]); 6] = [
        (
            &[
                "let mut render = fn (value) => \"none\";",
                "render(42);",
                "fn install() => do { render = fn (value) => show(value); };",
                "render(\"a\");",
            ],
            &[Yes, Yes, Yes, Mismatch],
        ),
        (
            &[
                "let mut render = fn (value) => \"none\";",
                "fn install() => do { render = fn (value) => show(value); };",
                "render(42);",
            ],
            &[Yes, NeedsType, Yes],
        ),
        (
            &[
                "import Holder;",
                "fn keep(value) => Holder.same(value);",
                "(keep(1), keep(\"a\"));",
            ],
            &[Yes, Yes, Mismatch],
        ),
        (
            &[
                "from Holder import same;",
                "fn keep(value) => same(value);",
                "(keep(1), keep(\"a\"));",
            ],
            &[Yes, Yes, Mismatch],
        ),
        (
            &["import Holder;", "Holder.render = fn (value) => show(value);"],
            &[Yes, NeedsType],
        ),
        (
            &["import Holder;\nHolder.render = fn (value) => show(value);"],
            &[NeedsType],
        ),
    ];
    for (inputs, expected) in sessions {
        let (_, results) = check_inputs_with_modules("let-mut", &[("holder.ivy", holder)], inputs);
        let checked: Vec<Checked> = results
            .iter()
            .zip(inputs)
            .map(|(result, input)| match result {
                Ok(()) => Yes,
                Err(TypeError::Mismatch { .. }) => Mismatch,
                // The `let mut` is in another input or file: the one label is on the use, in this input's text
                Err(TypeError::LetNeedsType {
                    fix: LetFix::MutType,
                    span,
                    needed_by: None,
                    ..
                }) if &input[span.start..span.end] == "show" => NeedsType,
                Err(other) => panic!("{input}: {other:?}"),
            })
            .collect();
        assert_eq!(checked, expected, "{inputs:?}");
    }
}

#[test]
fn an_impl_search_that_never_ends_stops_at_its_limit() {
    let code = "type Wrap<a> = Wrap(a);\n\
                trait Deep<a> { fn deep(value: a): Int; }\n\
                impl Deep for Wrap<a> where Deep<Wrap<Wrap<a>>> { fn deep(value) => 0; }\n\
                let depth = deep(Wrap(1));";
    let error = check_with_prelude(code).expect_err("the impl asks for itself at a larger type");
    assert!(matches!(error, TypeError::ImplSearchTooDeep { .. }), "{error:?}");
}

#[test]
fn a_type_nothing_settles_is_unit_for_the_derived_traits_only() {
    let code = |source: &str| {
        format!(
            "trait Size<a> {{ fn size(value: a): Int; }}\n\
             impl Size for [a] where Size<a> {{ fn size(values) => 0; }}\n\
             impl Size for () {{ fn size(unit) => 0; }}\n\
             type Box = Box(Int);\n\
             {source}"
        )
    };
    let accepted = [
        "println(show([]));",
        "println(show(Ok(1)));",
        "println(eq(None, None));",
        "println(compare([], []));",
        "let (items, count) = ([], 0);\nprintln(show(items));",
        "impl Show for Box { fn show(box) => show([]); }",
    ];
    for source in accepted {
        let result = check_with_prelude(&code(source));
        assert!(result.is_ok(), "{source}: {result:?}");
    }
    let ambiguous = [
        "println(size([]));",
        "let (items, count) = ([], 0);\nprintln(size(items));",
        "impl Size for Box { fn size(box) => size([]); }",
        "impl Size for Box { fn size(box) => do { let unused = fn (value) => size(value); 1 }; }",
        "let (label, count) = (fn (value) => show(value), 0);",
    ];
    for source in ambiguous {
        let result = check_with_prelude(&code(source));
        assert!(
            matches!(result, Err(TypeError::AmbiguousConstraint { .. })),
            "{source}: {result:?}"
        );
    }
    let no_impl = check_with_prelude(&code("println(show(fn (value) => size(value)));"));
    assert!(matches!(no_impl, Err(TypeError::NoImplFound { .. })), "{no_impl:?}");
    let (_, results) = check_inputs_with_modules(
        "settled-type",
        &[],
        &[
            "let (items, count) = ([], 0);",
            "println(show(items));",
            "let more = [1, ..items];",
        ],
    );
    assert!(
        matches!(results[..], [Ok(()), Ok(()), Err(TypeError::Mismatch { .. })]),
        "{results:?}"
    );
}

#[test]
fn a_written_tuple_impl_is_the_one_that_counts() {
    let code = |source: &str| {
        format!(
            "trait Label<a> {{ fn label(value: a): String; }}\n\
             impl Label for Int {{ fn label(number) => \"int\"; }}\n\
             impl Show for (a, b) where Label<a> {{ fn show((left, right)) => label(left); }}\n\
             {source}"
        )
    };
    for source in [
        "show((1, 1.5));",
        "show((1, fn (value: Int) => value));",
        "show((1.5, 1, 1));",
    ] {
        let result = check_with_prelude(&code(source));
        assert!(result.is_ok(), "{source}: {result:?}");
    }
    for source in ["show((1.5, 1));", "show([(1.5, 1)]);"] {
        let result = check_with_prelude(&code(source));
        assert!(
            matches!(result, Err(TypeError::NoImplFound { .. })),
            "{source}: {result:?}"
        );
    }
}

#[test]
fn test_impl_with_where_clause() {
    let code = "trait Show<a> { fn show(x: a): String; } \
                impl Show for Int { fn show(n) => __intToString(n); } \
                type Option<a> = | None | Some(a); \
                impl Show for Option<a> where Show<a> { \
                    fn show(None) => \"None\"; \
                    fn show(Some(x)) => __intToString(0); \
                } \
                let r = show(Some(5));";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_num_constraint_via_arithmetic_int() {
    let code = "fn double(x) => x + x; let r = double(3);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_num_constraint_via_arithmetic_float() {
    let code = "fn double(x) => x + x; let r = double(3.0);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_num_constraint_rejects_non_numeric() {
    let code = "fn double(x) => x + x; let r = double(\"hi\");";
    assert!(check_program(code).is_err());
}

#[test]
fn test_blanket_impl_rejected() {
    let code = "trait T<a> { fn t(x: a): Bool; } \
                impl T for a { fn t(_) => True; }";
    assert!(check_program(code).is_err());
}

#[test]
fn test_impl_method_can_call_sibling_trait_method() {
    let code = "type Foo = | Bar; \
                trait MyEq<a> { \
                    fn myeq(x: a, y: a): Bool; \
                    fn myneq(x: a, y: a): Bool; \
                } \
                impl MyEq for Foo { \
                    fn myeq(Bar, Bar) => True; \
                    fn myneq(x, y) => not myeq(x, y); \
                }";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_default_impl_method() {
    let code = "trait Eq<a> { \
                    fn eq(x: a, y: a): Bool; \
                    fn neq(x: a, y: a): Bool => not (eq(x, y)); \
                } \
                impl Eq for Bool { fn eq(True, True) => True; fn eq(False, False) => True; fn eq(_, _) => False; } \
                let r = neq(True, False);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_forward_reference() {
    let code = "fn a(n: Int): Int => b(n); fn b(n: Int): Int => n + 1;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_mutual_recursion() {
    let code = "fn isEven(0): Bool => True; \
                fn isEven(n: Int): Bool => isOdd(n - 1); \
                fn isOdd(0): Bool => False; \
                fn isOdd(n: Int): Bool => isEven(n - 1); \
                let r = isEven(10);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_polymorphic_fn_used_at_two_types() {
    let code = "fn wrap(x: a): [a] => [x]; \
                let xs = wrap(1); \
                let ys = wrap(\"hi\");";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_forward_referenced_helper_generalizes() {
    let code = "fn myLen(xs: [a]): Int => myFold(fn (n, _) => n + 1, 0, xs); \
                fn myFold(f: (b, a) -> b, acc: b, []): b => acc; \
                fn myFold(f: (b, a) -> b, acc: b, [x, ..xs]): b => myFold(f, f(acc, x), xs); \
                let p = myLen([1, 2, 3]); \
                let q = myLen([[1], [2]]);";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_module_forward_reference() {
    let code = "module M; \
                pub fn replicate(n: Int, x: a): [a] => go(n, x, []); \
                fn go(0, _: a, acc: [a]): [a] => acc; \
                fn go(n: Int, x: a, acc: [a]): [a] => go(n - 1, x, [x, ..acc]);";
    assert!(check_module(code).is_ok());
}

#[test]
fn test_record_field_access_typechecks() {
    let code = "type Point = { x: Int, y: Int }; \
                let p = Point { x = 1, y = 2 }; \
                let a: Int = p.x;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_record_generic_at_two_types() {
    let code = "type Box<a> = { value: a }; \
                let b = Box { value = 1 }; \
                let c = Box { value = \"hi\" }; \
                let n: Int = b.value; \
                let s: String = c.value;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_record_update_typechecks() {
    let code = "type Point = { x: Int, y: Int }; \
                let p = Point { x = 1, y = 2 }; \
                let q = { p | y = 99 }; \
                let a: Int = q.x;";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_record_undefined_field_rejected() {
    let code = "type Point = { x: Int, y: Int }; \
                let p = Point { x = 1, y = 2 }; \
                let a = p.z;";
    assert!(check_program(code).is_err());
}

#[test]
fn test_field_access_on_inferred_lambda_param() {
    let code = "type Box = { value: Int }; \
                fn apply(f: Box -> Int, b: Box): Int => f(b); \
                let r = apply(fn (x) => x.value, Box { value = 5 });";
    assert!(check_program(code).is_ok());
}

#[test]
fn test_unresolvable_field_access_is_error() {
    let code = "fn get(r) => r.value;";
    assert!(check_program(code).is_err());
}

fn help(code: &str) -> Option<String> {
    use miette::Diagnostic;
    let error = check_with_prelude(code).expect_err("expected a type error");
    error.help().map(|help| help.to_string())
}

#[test]
fn test_hints_for_common_mistakes() {
    let cases = [
        (
            "fn f(n: Int): Bool => if n = 0 then True else False;",
            "to compare two values, use `==`".to_string(),
        ),
        (
            "fn f(xs: [Int]): Int => len(xs);",
            hints::foreign_name("len").unwrap().to_string(),
        ),
        (
            "import List;\nfn f(xs: [Int]) => List.enumerat(xs);",
            hints::module_member("List", "enumerat", Some("enumerate")),
        ),
        ("fn f(n: Int) => range(0, n);", hints::import_module("range", "List")),
        ("let flag = true;", hints::foreign_name("true").unwrap().to_string()),
        (
            "fn f(list: [Int]) => isEmpty?(list);",
            hints::QUESTION_IN_NAME.to_string(),
        ),
    ];
    for (code, expected) in cases {
        assert_eq!(help(code), Some(expected), "{code}");
    }
}

fn with_prelude() -> (TypeChecker, TypeEnv, ivy_parse::ModuleLoader) {
    use std::fs;
    let mut loader = ivy_parse::ModuleLoader::new(vec!["../lib".into()]);
    let mut checker = TypeChecker::new();
    let mut env = TypeEnv::with_builtins();
    let prelude = ivy_parse::parse(&fs::read_to_string("../lib/prelude.ivy").unwrap()).unwrap();
    crate::check_prelude(&prelude, &mut checker, &mut env, &mut loader).unwrap();
    (checker, env, loader)
}

fn check_with_prelude(code: &str) -> TypeResult<()> {
    let (mut checker, mut env, mut loader) = with_prelude();
    let program = ivy_parse::parse(code).expect("parse failed");
    crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
}

/// Check `inputs` one after another, as the REPL does, with the prelude and the module `files` on the search path
fn check_inputs_with_modules(
    folder: &str,
    files: &[(&str, &str)],
    inputs: &[&str],
) -> (TypeChecker, Vec<TypeResult<()>>) {
    use std::{env, fs, process};
    let dir = env::temp_dir().join(format!("ivy-{folder}-{}", process::id()));
    fs::create_dir_all(&dir).unwrap();
    for (file, source) in files {
        fs::write(dir.join(file), source).unwrap();
    }
    let (mut checker, mut env, mut loader) = with_prelude();
    loader.set_search_paths(vec![dir.clone(), "../lib".into()]);
    let results = inputs
        .iter()
        .map(|input| {
            let program = ivy_parse::parse(input).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
        })
        .collect();
    fs::remove_dir_all(&dir).unwrap();
    (checker, results)
}

#[test]
fn a_module_is_kept_once_after_the_modules_it_imports() {
    let files = [
        (
            "geometry.ivy",
            "module Geometry;\npub fn double(number: Int): Int => number * 2;",
        ),
        (
            "shapes.ivy",
            "module Shapes;\nimport Geometry;\npub fn grow(size: Int): Int => Geometry.double(size);",
        ),
    ];
    let inputs = [
        "import Shapes;\nlet broken: Int = \"text\";",
        "import Geometry;\nimport Shapes;\nlet grown = Shapes.grow(2);",
    ];
    let (checker, results) = check_inputs_with_modules("kept-modules", &files, &inputs);
    assert!(matches!(results[..], [Err(_), Ok(())]), "{results:?}");
    let kept: Vec<_> = checker
        .modules
        .checked
        .iter()
        .map(|module| checker.registry.module_name(module.id).map(ToString::to_string))
        .collect();
    assert_eq!(
        kept,
        [
            Some("Prelude".to_string()),
            Some("Geometry".to_string()),
            Some("Shapes".to_string())
        ]
    );
}

#[test]
fn a_module_imported_by_a_rejected_input_keeps_its_impls() {
    let money = "module Money;\n\
                 pub type Cents = Cents(Int);\n\
                 impl Show for Cents { fn show(Cents(amount)) => \"cents\"; }\n\
                 pub fn cents(amount: Int): Cents => Cents(amount);";
    let inputs = [
        "import Money;\nlet broken: Int = \"text\";",
        "import Money;\nlet shown: String = show(Money.cents(1250));",
    ];
    let (_, results) = check_inputs_with_modules("rejected-import", &[("money.ivy", money)], &inputs);
    assert!(matches!(results[..], [Err(_), Ok(())]), "{results:?}");
}

#[test]
fn every_builtin_has_a_scheme_with_its_arity() {
    let (_, env, _) = with_prelude();
    for &builtin in Builtin::ALL {
        for name in builtin.names() {
            let scheme = env.get(name).unwrap_or_else(|| panic!("`{name}` has no type"));
            let Type::Fun(params, _) = &scheme.ty else {
                panic!("`{name}` is not a function: {}", builtin.signature());
            };
            assert_eq!(params.len(), builtin.arity(), "`{name}`: {}", builtin.signature());
        }
    }
}

#[test]
fn clauses_with_different_arities_are_rejected() {
    let function = "fn combine(first) => fn (second) => first + second;\n\
                    fn combine(first, second) => first * second;";
    assert!(matches!(
        check_program(function),
        Err(TypeError::ClauseArityMismatch {
            expected: 1,
            found: 2,
            ..
        })
    ));
    let method = "trait Describe<a> { fn describe(value: a): String; }\n\
                  impl Describe for Int {\n\
                    fn describe(0) => \"zero\";\n\
                    fn describe(number, extra) => \"other\";\n\
                  }";
    assert!(matches!(
        check_program(method),
        Err(TypeError::ClauseArityMismatch {
            expected: 1,
            found: 2,
            ..
        })
    ));
}

#[test]
fn an_impl_method_takes_as_many_parameters_as_its_trait_declares() {
    let traits = "trait Pair<a> { fn pair(left: a, right: a): Int; fn make(): a; \
                  fn both(left: a, right: a): Int => 0; }\n";
    let cases = [
        ("impl Pair for Int { fn pair(left) => 1; }", "pair", 2, 1),
        ("impl Pair for Int { fn pair(left, middle, right) => 1; }", "pair", 2, 3),
        ("impl Pair for Int { fn pair() => 1; }", "pair", 2, 0),
        ("impl Pair for Int { fn make(seed) => 1; }", "make", 0, 1),
        ("impl Pair for Int { fn both(left) => 1; }", "both", 2, 1),
        (
            "impl Pair for [b] { fn pair([]) => 1; fn pair(items) => 2; }",
            "pair",
            2,
            1,
        ),
    ];
    for (code, name, declared, written) in cases {
        let first_clause = traits.len() + code.find(name).unwrap();
        match check_program(&format!("{traits}{code}")) {
            Err(TypeError::MethodArityMismatch {
                trait_name,
                method,
                expected,
                found,
                span,
            }) => assert_eq!(
                (trait_name.as_str(), method.as_str(), expected, found, span),
                (
                    "Pair",
                    name,
                    declared,
                    written,
                    Span::new(first_clause, first_clause + name.len())
                ),
                "{code}"
            ),
            other => panic!("{code}: {other:?}"),
        }
    }
}

#[test]
fn mutually_recursive_functions_are_generalised_together() {
    let size_first = "fn size([]) => 0;\n\
                      fn size([head, ..tail]) => 1 + helper(tail);\n\
                      fn helper(items) => size(items);\n\
                      let counts = (size([1, 2, 3]), size([\"a\"]));";
    let helper_first = "fn helper(items) => size(items);\n\
                        fn size([]) => 0;\n\
                        fn size([head, ..tail]) => 1 + helper(tail);\n\
                        let counts = (size([1, 2, 3]), size([\"a\"]));";
    assert!(check_program(size_first).is_ok());
    assert!(check_program(helper_first).is_ok());
}

#[test]
fn an_impl_needing_a_trait_of_its_head_variable_asks_for_a_where() {
    let code = "type Box<a> = Full(a) | Empty;\n\
                impl Show for Box<a> {\n\
                  fn show(Full(inner)) => \"Full(\" ++ show(inner) ++ \")\";\n\
                  fn show(Empty) => \"Empty\";\n\
                }";
    match check_with_prelude(code) {
        Err(TypeError::ImplNeedsWhere { needed, .. }) => assert_eq!(needed, "Show<a>"),
        other => panic!("{other:?}"),
    }
    let with_where = code.replace("impl Show for Box<a>", "impl Show for Box<a> where Show<a>");
    assert!(check_with_prelude(&with_where).is_ok());
}

#[test]
fn an_impl_that_narrows_its_head_variable_is_rejected() {
    let code = "type Box<a> = Full(a) | Empty;\n\
                impl Show for Box<a> {\n\
                  fn show(Full(inner)) => show(inner + 1);\n\
                  fn show(Empty) => \"Empty\";\n\
                }";
    match check_with_prelude(code) {
        Err(TypeError::MethodNarrows { what, ty, .. }) => {
            assert_eq!((what.as_str(), ty.as_str()), ("`a`", "`Int`"));
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn an_impl_may_use_its_own_trait_at_its_head() {
    let code = "type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>);\n\
                trait Size<a> { fn size(value: a): Int; }\n\
                impl Size for Tree<a> {\n\
                  fn size(Leaf) => 0;\n\
                  fn size(Node(left, _, right)) => size(left) + 1 + size(right);\n\
                }\n\
                let total = size(Node(Leaf, 3, Node(Leaf, 4, Leaf)));";
    assert!(check_with_prelude(code).is_ok());
}

#[test]
fn a_default_with_a_type_error_is_rejected() {
    let code = "trait Count<a> { fn count(value: a): Int => \"many\"; }";
    assert!(matches!(check_program(code), Err(TypeError::Mismatch { .. })));
}

#[test]
fn a_default_that_narrows_its_parameter_is_rejected() {
    let code = "trait Count<item> { fn count(value: item): Int => onlyNumbers(value); }\n\
                fn onlyNumbers(number: Int): Int => number;";
    match check_program(code) {
        Err(TypeError::MethodNarrows { what, ty, .. }) => {
            assert_eq!((what.as_str(), ty.as_str()), ("`item`", "`Int`"));
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_default_that_fixes_another_signature_type_is_rejected() {
    let code = "trait Bump<a> {\n\
                  fn base(value: a): Int;\n\
                  fn bump(value: a, amount): Int => amount + 1;\n\
                }";
    match check_program(code) {
        Err(TypeError::MethodNarrows { what, ty, .. }) => {
            assert_eq!((what.as_str(), ty.as_str()), ("the type of `amount`", "`Int`"));
        }
        other => panic!("{other:?}"),
    }
}

#[test]
fn a_default_needing_another_trait_for_its_parameter_is_rejected() {
    for body in ["show(value)", "show([value])"] {
        let code = format!("trait Describe<a> {{ fn describe(value: a): String => {body}; }}");
        assert!(
            matches!(
                check_with_prelude(&code),
                Err(TypeError::DefaultNeedsAnotherTrait { .. })
            ),
            "{body}"
        );
    }
}

#[test]
fn a_default_calling_its_own_trait_at_another_type_is_rejected() {
    let code = "trait Describe<a> {\n\
                  fn describe(value: a): String;\n\
                  fn withFlag(value: a): String => describe(value) ++ describe(True);\n\
                }\n\
                impl Describe for Int { fn describe(number) => \"number\"; }";
    assert!(matches!(check_program(code), Err(TypeError::NoImplFound { .. })));
}

#[test]
fn a_default_may_use_an_impl_written_after_it() {
    let code = "trait Describe<a> {\n\
                  fn describe(value: a): String;\n\
                  fn withCount(value: a): String => describe(value) ++ \" x\" ++ describe(3);\n\
                }\n\
                impl Describe for Int { fn describe(number) => show(number); }\n\
                println(withCount(4));";
    assert!(check_with_prelude(code).is_ok());
}

#[test]
fn a_rejected_input_leaves_nothing_for_the_next_one() {
    let unsolved_constraint = ["show(missing(1));", "1;"];
    let unsolved_field = ["fn broken(point) => point.x + missing(1);", "1;"];
    for inputs in [unsolved_constraint, unsolved_field] {
        let (_, results) = check_inputs_with_modules("rejected-input", &[], &inputs);
        assert!(matches!(results[..], [Err(_), Ok(())]), "{inputs:?}: {results:?}");
    }
    let assumed_impl = [
        "type Point = { x: Int };",
        "impl Show for Point { fn show(point) => 5; }",
        "let text = show(Point { x = 1 });",
    ];
    let (_, results) = check_inputs_with_modules("rejected-impl", &[], &assumed_impl);
    assert!(matches!(results[..], [Ok(()), Err(_), Err(_)]), "{results:?}");
}

#[test]
fn a_rejected_impl_can_be_entered_again() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let inputs = [
        "type Point = { x: Int, y: Int };",
        "impl Show for Point { fn show(point) => point.x; }",
        "impl Show for Point { fn show(point) => \"point\"; }",
    ];
    let results = inputs.map(|input| {
        let program = ivy_parse::parse(input).expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
    });
    assert!(matches!(results, [Ok(()), Err(_), Ok(())]), "{results:?}");
}

#[test]
fn a_redeclared_trait_keeps_its_impls() {
    let inputs = [
        "trait Describe<a> { fn describe(value: a): String; }",
        "impl Describe for Int { fn describe(number) => show(number); }\n\
         fn describeBoth(first, second) => describe(first) ++ describe(second);",
        "trait Describe<a> { fn describe(value: a): String; fn title(value: a): String => describe(value); }",
        "let described: String = title(1) ++ describeBoth(2, 3);",
        "describe(True);",
    ];
    let (_, results) = check_inputs_with_modules("redeclared-trait", &[], &inputs);
    assert!(
        matches!(
            results[..],
            [Ok(()), Ok(()), Ok(()), Ok(()), Err(TypeError::NoImplFound { .. })]
        ),
        "{results:?}"
    );
}

#[test]
fn a_default_may_use_another_trait_at_a_known_type() {
    let code = "trait Describe<a> { fn describe(value: a): String => show(5); }";
    assert!(check_with_prelude(code).is_ok());
}

#[test]
fn a_default_may_use_an_impl_that_holds_for_its_parameter() {
    let code = "trait Size<a> { fn size(value: a): Int; }\n\
                impl Size for [element] { fn size(items) => 7; }\n\
                trait Wrap<a> { fn wrapped(value: a): Int => size([value]); }";
    assert!(check_program(code).is_ok());
}

#[test]
fn a_let_in_a_cycle_is_rejected() {
    let local = |name: &str| CycleFix::LocalLet { name: name.into() };
    let declare = |names: &[&str]| CycleFix::DeclareFn {
        names: names.iter().map(ToString::to_string).collect(),
    };
    let drop_use = |name: &str| CycleFix::DropUse { name: name.into() };
    let cases = [
        ("let total = total + 1;", "total -> total", local("total")),
        (
            "let total :: Int;\nlet total = total + 1;",
            "total -> total",
            local("total"),
        ),
        ("let length = length([1]);", "length -> length", local("length")),
        (
            "let (first, second) = (1, first + 1);",
            "first -> first",
            CycleFix::LetPerName,
        ),
        (
            "let countdown = (fn (number) => countdown(number - 1));",
            "countdown -> countdown",
            declare(&["countdown"]),
        ),
        (
            "fn grow(number) => base + number;\nlet base = grow(1);",
            "base -> grow -> base",
            drop_use("base"),
        ),
        (
            "let low = high;\nlet high = low;",
            "low -> high -> low",
            drop_use("low"),
        ),
        (
            "let ping = fn (number) => pong(number);\nlet pong = fn (number) => ping(number);",
            "ping -> pong -> ping",
            declare(&["ping", "pong"]),
        ),
        (
            "let ping = fn (number) => pong(number);\nfn pong(number) => ping(number);",
            "ping -> pong -> ping",
            declare(&["ping"]),
        ),
        (
            "let step = fn (number) => base + number;\nlet base = step(1);",
            "step -> base -> step",
            drop_use("base"),
        ),
        (
            "fn widen(size) => high + size;\nfn bounds(size) => (0, widen(size));\nlet (low, high) = bounds(3);",
            "high -> bounds -> widen -> high",
            drop_use("high"),
        ),
        (
            "let table = build(3);\nfn build(0) => table;\nfn build(size) => fill(size);\nfn fill(size) => build(size - 1);",
            "table -> build -> table",
            drop_use("table"),
        ),
    ];
    for (code, expected, expected_fix) in cases {
        match check_with_prelude(code) {
            Err(TypeError::CyclicDefinition { cycle, fix, .. }) => {
                assert_eq!((cycle.join(" -> ").as_str(), fix), (expected, expected_fix), "{code}");
            }
            other => panic!("{code}: {other:?}"),
        }
    }
}

#[test]
fn test_definition_shadows_prelude() {
    assert!(check_with_prelude("fn map(x: Int): Int => x + 1;\nlet y: Int = map(1);").is_ok());
    assert!(check_with_prelude("fn length(s: String): Int => 0;\nlet n: Int = length(\"a\");").is_ok());
    assert!(check_with_prelude("let length = 5;\nlet n: Int = length;").is_ok());
}

#[test]
fn test_shadowing_warns_once_per_session() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let inputs = [
        ("fn length(xs) => 999;", vec![("length", "the prelude")]),
        ("fn length(xs) => 0;", vec![]),
        (
            "import List;\nfn zip(xs, ys) => [];\nfn reverse(xs) => xs;",
            vec![("reverse", "the prelude")],
        ),
        (
            "from List import range;\nfn range(a, b) => [a];",
            vec![("range", "List")],
        ),
        ("from List import range;\nfn range(a, b) => [b];", vec![]),
        (
            "let (head, total, map) = (1, 2, 3);",
            vec![("head", "the prelude"), ("map", "the prelude")],
        ),
        ("type Maybe<a> = | None | Just(a);", vec![("None", "the prelude")]),
        (
            "type Wrapper = | Option(Int) | Result;\ntype Some = { value: Int };",
            vec![],
        ),
    ];
    for (code, expected) in inputs {
        let program = ivy_parse::parse(code).expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
        let warnings: Vec<(&str, String)> = checker
            .scope
            .warnings
            .iter()
            .map(|warning| {
                let TypeWarning::ShadowedName { name, provider, span } = warning else {
                    panic!("{code}: unexpected {warning:?}");
                };
                assert_eq!(&code[span.start..span.end], name, "{code}");
                (name.as_str(), provider.to_string())
            })
            .collect();
        let expected: Vec<(&str, String)> = expected.into_iter().map(|(n, p)| (n, p.to_string())).collect();
        assert_eq!(warnings, expected, "{code}");
    }
}

#[test]
fn test_rejected_input_leaves_session_names() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let inputs = [
        ("fn filter(xs) => \"a\" + 1;", None),
        ("fn filter(xs) => xs;", Some(1)),
        ("type Light = | Red;\nlet x: Int = \"s\";", None),
        ("type Suit = | Red | Black;", Some(0)),
    ];
    for (code, warnings) in inputs {
        let program = ivy_parse::parse(code).expect("parse failed");
        let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
        assert_eq!(result.map(|_| checker.scope.warnings.len()).ok(), warnings, "{code}");
    }
}

#[test]
fn test_a_name_has_one_top_level_definition() {
    let duplicate = |code: &str| match check_with_prelude(code) {
        Err(TypeError::DuplicateValue {
            name,
            duplicate: Duplicate::Name,
            span,
            earlier_span,
        }) => Some((name, earlier_span.start, span.start)),
        _ => None,
    };
    let total = |earlier, again| Some(("total".to_string(), earlier, again));
    assert_eq!(duplicate("let total = 1;\nlet total = total + 1;"), total(4, 19));
    assert_eq!(duplicate("let total = 1;\nfn total() => 2;"), total(4, 18));
    assert_eq!(duplicate("fn total() => 2;\nlet total = 1;"), total(3, 21));
    assert_eq!(duplicate("let (total, rest) = (1, 2);\nlet total = 3;"), total(5, 32));

    assert!(check_with_prelude("fn pick() => do { let total = 1; let total = total + 1; total };").is_ok());

    let (mut checker, mut env, mut loader) = with_prelude();
    for input in ["let total = 1;", "let total = 2;", "fn total() => 3;"] {
        let program = ivy_parse::parse(input).expect("parse failed");
        let checked = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
        assert!(checked.is_ok(), "{input}");
    }
}

#[test]
fn anything_between_two_clauses_ends_the_function() {
    let apart = [
        "fn step(0) => 0; let base = 1; fn step(number) => number;",
        "fn step(0) => 0; 1 + 1; fn step(number) => number;",
        "fn step(0) => 0; fn other() => 1; fn step(number) => number;",
        "fn step(0) => 0; type Light = Red | Green; fn step(number) => number;",
        "fn step(0) => 0; fn other :: Int -> Int; fn step(number) => number; fn other(number) => number;",
        "fn step(0) => 0; fn step :: Int -> Int; fn step(number) => number;",
        "fn step(number) => number; let base = 1; fn step(number) => number;",
        "trait Sample<a> { fn describe(value: a): String; fn label(value: a): String; }\n\
         impl Sample for Bool {\n\
         fn describe(True) => \"on\"; fn label(flag) => \"flag\"; fn describe(False) => \"off\";\n\
         }",
        "trait Sample<a> {\n\
         fn scale(value: a, 0: Int): Int => 0; fn label(value: a): String; fn scale(_, factor) => factor;\n\
         }",
        "trait Sample<a> {\n\
         fn scale(value: a, 0: Int): Int => 0; fn label(value: a): Int => 1; fn scale(_, factor) => factor;\n\
         }",
    ];
    for code in apart {
        match check_with_prelude(code) {
            Err(TypeError::DuplicateValue {
                name,
                duplicate: Duplicate::Clauses,
                span,
                earlier_span,
            }) => {
                let defined = |span: Span| code[..span.start].ends_with("fn ") && code[span.start..].starts_with(&name);
                assert!(
                    defined(earlier_span) && defined(span) && earlier_span.start < span.start,
                    "{code}"
                );
            }
            other => panic!("{code}: {other:?}"),
        }
    }
    let together = [
        "fn step :: Int -> Int; fn step(0) => 0; fn step(number) => number;",
        "fn step(0) => 0; fn step(number) => number; fn step :: Int -> Int;",
        "fn step(0) => 0; -- the base case\n\nfn step(number) => number;",
        "fn even(0) => True; fn even(number) => odd(number - 1);\n\
         fn odd(0) => False; fn odd(number) => even(number - 1);",
    ];
    for code in together {
        let result = check_with_prelude(code);
        assert!(result.is_ok(), "{code}: {result:?}");
    }
}

#[test]
fn test_duplicate_constructors() {
    let duplicate = |result: TypeResult<()>| match result {
        Err(TypeError::DuplicateDefinition {
            name,
            type_name,
            earlier_span,
            ..
        }) => Some((name, type_name, earlier_span.map(|span| span.start))),
        _ => None,
    };
    let in_one_program = check_with_prelude("type Light = | Red | Yellow | Green;\ntype Suit = | Red | Black;");
    assert_eq!(
        duplicate(in_one_program),
        Some(("Red".into(), "Light".into(), Some(15)))
    );
    let in_one_type = check_with_prelude("type Coin = | Heads | Heads;");
    assert_eq!(duplicate(in_one_type), Some(("Heads".into(), "Coin".into(), Some(14))));

    let (mut checker, mut env, mut loader) = with_prelude();
    let light = ivy_parse::parse("type Light = | Red | Yellow | Green;").expect("parse failed");
    crate::check_program_with_env(&light, &mut checker, &mut env, &mut loader).unwrap();
    for code in ["type Light = | Red | Amber | Green;", "type Fruit = | Yellow;"] {
        let program = ivy_parse::parse(code).expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
    }
    let helpers = ivy_parse::parse("module Helpers;\npub type Color = | Red | Blue;").expect("parse failed");
    type_check_module(&helpers, &mut checker, &mut loader, "Helpers").unwrap();
    let suit = ivy_parse::parse("type Suit = | Red | Black;").expect("parse failed");
    let across_inputs = crate::check_program_with_env(&suit, &mut checker, &mut env, &mut loader);
    assert_eq!(
        duplicate(across_inputs.map(drop)),
        Some(("Red".into(), "Light".into(), None))
    );
    let renamed = ivy_parse::parse("type Light = | Red | Amber | Green;").expect("parse failed");
    crate::check_program_with_env(&renamed, &mut checker, &mut env, &mut loader).unwrap();
}

#[test]
fn names_resolve_to_definitions() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let mut twice = Vec::new();
    let inputs = [
        "from List import last;\nfn twice :: Int -> Int;\nfn twice(x) => x * 2;",
        "fn twice(x) => x + x;",
    ];
    for code in inputs {
        let program = ivy_parse::parse(code).expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
        twice.push(env.binding("twice").unwrap().target.clone());
    }
    assert_eq!(twice[0], twice[1], "a redefinition keeps its ID");

    let registry = &checker.registry;
    let describe = |name: &str| match &env.binding(name).unwrap().target {
        Target::Def(id) => {
            let def = registry.def(*id);
            match registry.module_name(def.module) {
                Some(module) => format!("{module}.{}", def.name),
                None => def.name.to_string(),
            }
        }
        Target::Local(_) => "local".to_string(),
        Target::Ctor(id) => format!("constructor {}", registry.constructor(*id).name),
        Target::Method(id, method) => format!("method {}.{method}", registry.trait_info(*id).name),
        Target::Builtin(builtin) => format!("builtin {}", builtin.name()),
    };
    let names = ["twice", "map", "last", "show", "__show", "Some", "print"];
    let expected = [
        "twice",
        "Prelude.map",
        "List.last",
        "method Show.show",
        "method Show.show",
        "constructor Some",
        "builtin print",
    ];
    assert_eq!(names.map(describe), expected);
}

#[test]
fn test_modules_see_prelude() {
    assert!(check_with_prelude("import String;\nimport List;\nlet last: Option<Int> = List.last([1, 2]);").is_ok());
    let module = ivy_parse::parse("module Sums;\npub fn total(xs: [Int]): Int => foldl(fn (a, b) => a + b, 0, xs);")
        .expect("parse failed");
    let (mut checker, _, mut loader) = with_prelude();
    assert!(type_check_module(&module, &mut checker, &mut loader, "Sums").is_ok());
}

#[test]
fn test_modules_own_their_types() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let modules = [
        (
            "A",
            "module A;\npub type Point = { x: Int };\npub fn origin(): Point => Point { x = 0 };\n\
             pub fn horizontal(point: Point): Int => point.x;\npub fn size(): Int => 1;",
        ),
        (
            "B",
            "module B;\npub type Point = { name: String };\npub fn label(point: Point): String => point.name;\n\
             pub fn size(): Int => 2;",
        ),
    ];
    for (name, code) in modules {
        let program = ivy_parse::parse(code).expect("parse failed");
        let exports = type_check_module(&program, &mut checker, &mut loader, name).unwrap();
        checker.modules.exports.insert(name.to_string(), exports);
    }
    let size = |module: &str| checker.modules.exports[module].values["size"].target.clone();
    assert_ne!(size("A"), size("B"));
    let inputs = [
        ("import A;\nlet column: Int = A.horizontal(A.origin());", Ok(())),
        (
            "import A;\nimport B;\nlet name = B.label(A.origin());",
            Err("type mismatch: expected `B.Point`, found `A.Point`".to_string()),
        ),
        (
            "import B;\nfrom A import Point, size;\nfrom B import Point, size;\nfn describe(point: Point): String => B.label(point);",
            Ok(()),
        ),
    ];
    for (code, expected) in inputs {
        let program = ivy_parse::parse(code).expect("parse failed");
        let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
        assert_eq!(result.map(drop).map_err(|error| error.to_string()), expected, "{code}");
    }
    let shadowed: Vec<(&str, String)> = checker
        .scope
        .warnings
        .iter()
        .map(|warning| {
            let TypeWarning::ShadowedName { name, provider, .. } = warning else {
                panic!("unexpected {warning:?}");
            };
            (name.as_str(), provider.to_string())
        })
        .collect();
    assert_eq!(shadowed, [("Point", "A".to_string()), ("size", "A".to_string())]);
}

#[test]
fn test_qualified_names() {
    use miette::Diagnostic;
    let geo = "module Geo;\npub type Shape = | Dot(Int) | Square(Int);\npub type Point = { x: Int };\n\
               pub type Box<a> = | Box(a);\ntype Secret = { code: Int };\npub fn size(shape: Shape): Int => 1;";
    let member = |name: &str, suggestion| {
        let help = hints::module_member("Geo", name, suggestion);
        Err((format!("module Geo has no public `{name}`"), Some(help)))
    };
    let clash = |name: &str| {
        let help = format!(
            "`{name}.` could then mean either one: rename the constructor, or import the module as another name"
        );
        Err((
            format!("`{name}` names both a constructor and an imported module"),
            Some(help),
        ))
    };
    let undefined_geo = Err((
        "undefined module: Geo".to_string(),
        Some("add `import Geo;` to use its definitions".to_string()),
    ));
    let cases = [
        ("import Geo;\nlet shape: Geo.Shape = Geo.Dot(1);", Ok(())),
        (
            "import Geo;\nimport Geo as geometry;\nlet measured: Int = geometry.size(Geo.Dot(1));",
            Ok(()),
        ),
        (
            "import Geo as geometry;\nfn sizeOf(geometry: Int) => geometry.size;",
            Err(("type Int is not a record".to_string(), None)),
        ),
        (
            "import Geo as geometry;\ntype Holder = { size: String };\n\
             let geometry = Holder { size = \"big\" };\nlet label: String = geometry.size;",
            Ok(()),
        ),
        (
            "import Geo as Shapes;\nfn area(shape: Shapes.Shape): Int =>\n  \
             match shape with | Shapes.Dot(side) => side | Shapes.Square(side) => side * side end;",
            Ok(()),
        ),
        (
            "type Color = | Dot | Ring;\nimport Geo;\n\
             let side = match Geo.Dot(2) with | Geo.Dot(side) => side | Geo.Square(side) => side end;",
            Ok(()),
        ),
        (
            "import Geo;\nlet side = match Geo.Dot(2) with | Geo.Dot(side) => side end;",
            Err((
                "non-exhaustive patterns, missing: Geo.Square(_)".to_string(),
                Some("add arms for: Geo.Square(_), or use `_` to catch all".to_string()),
            )),
        ),
        (
            "import Geo;\ntype Shape = Geo.Shape;\nlet shape: Shape = Geo.Dot(1);",
            Ok(()),
        ),
        (
            "import Geo;\nlet column = match Geo.Point { x = 0 } with | Geo.Point { x } => x end;",
            Ok(()),
        ),
        (
            "import Geo;\nlet shape: Geo.Shap = Geo.Dot(1);",
            member("Shap", Some("Shape")),
        ),
        (
            "import Geo;\nlet secret = Geo.Secret { code = 0 };",
            member("Secret", None),
        ),
        (
            "import Geo;\nlet side = match Geo.Dot(1) with | Geo.Circle(side) => side | _ => 0 end;",
            member("Circle", None),
        ),
        (
            "import Geo;\nlet shape: Gep.Shape = Geo.Dot(1);",
            Err((
                "undefined module: Gep".to_string(),
                Some("did you mean `Geo`?".to_string()),
            )),
        ),
        ("import Geo as Shapes;\nlet sizer = Geo.size;", undefined_geo.clone()),
        ("from Geo import size;\nlet sizer = Geo.size;", undefined_geo),
        (
            "import Geo;\nlet boxed: Geo.Box<Int, Int> = Geo.Box(1);",
            Err(("Geo.Box expects 1 argument, but 2 were provided".to_string(), None)),
        ),
        (
            "import Geo;\nlet shape = Geo.Dot(1, 2);",
            Err(("`Geo.Dot` takes 1 argument, but this call gives it 2".to_string(), None)),
        ),
        (
            "import Geo;\nlet shape = Gep.Dot(1);",
            Err((
                "undefined module: Gep".to_string(),
                Some("did you mean `Geo`?".to_string()),
            )),
        ),
        (
            "import Geo;\nlet side = match Geo.Square(3) with | Dot(side) => side | _ => 0 end;",
            Err(("undefined constructor: Dot".to_string(), None)),
        ),
        ("import Geo;\ntype Wrap = | Geo(Int);", clash("Geo")),
        ("type Box = | Wrap(Int);\nimport Geo as Wrap;", clash("Wrap")),
        ("import Geo as Some;", clash("Some")),
    ];
    for (code, expected) in cases {
        let (mut checker, mut env, mut loader) = with_prelude();
        let module = ivy_parse::parse(geo).expect("parse failed");
        let exports = type_check_module(&module, &mut checker, &mut loader, "Geo").unwrap();
        checker.modules.exports.insert("Geo".to_string(), exports);
        let program = ivy_parse::parse(code).expect("parse failed");
        let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader)
            .map(drop)
            .map_err(|error| (error.to_string(), error.help().map(|help| help.to_string())));
        assert_eq!(result, expected, "{code}");
    }
}

#[test]
fn test_constructor_stays_in_its_module() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let program =
        ivy_parse::parse("type Maybe<a> = | None | Just(a);\nimport List;\nlet last: Option<Int> = List.last([1]);")
            .expect("parse failed");
    crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
    let module = ivy_parse::parse(
        "module Options;\npub fn orZero(option: Option<Int>): Int => match option with | None => 0 | Some(number) => number end;",
    )
    .expect("parse failed");
    assert!(type_check_module(&module, &mut checker, &mut loader, "Options").is_ok());
}

#[test]
fn test_type_names_resolve() {
    use miette::Diagnostic;
    let cases = [
        (
            "type Point = { x: Int };\nfn describe(point: Pont): Int => 0;",
            Err(("undefined type: Pont".to_string(), Some("did you mean `Point`?".to_string()))),
        ),
        (
            "type Shape = | Dot(Coord);\ntype Coord = (Lat, Lat);\ntype Lat = Float;\nlet dot: Shape = Dot((1.0, 2.0));",
            Ok(()),
        ),
        (
            "type Tree = | Leaf | Node(Forest);\ntype Forest = [Tree];\nlet tree = Node([Leaf]);",
            Ok(()),
        ),
        (
            "type Chain = [Link];\ntype Link = (Chain, Int);",
            Err((
                "cyclic type alias: Chain".to_string(),
                Some("alias cycle: Chain -> Link -> Chain".to_string()),
            )),
        ),
        (
            "let pair: Option<Int, Int> = None;",
            Err(("Option expects 1 argument, but 2 were provided".to_string(), None)),
        ),
        ("let some: Option = Some(1);", Ok(())),
        (
            "let point = Point { x = 1 };",
            Err(("undefined type: Point".to_string(), None)),
        ),
        (
            "type Pair = (Int, Int);\ntype Pair = | Pair(Int);",
            Err(("duplicate definition: Pair".to_string(), None)),
        ),
    ];
    for (code, expected) in cases {
        let result =
            check_with_prelude(code).map_err(|error| (error.to_string(), error.help().map(|help| help.to_string())));
        assert_eq!(result, expected, "{code}");
    }
}

#[test]
fn a_rejected_input_changes_nothing() {
    // Each session ends with an input that only checks if an earlier, rejected one left something behind
    let sessions: &[&[(&str, bool)]] = &[
        &[
            (
                "trait Describe<a> { fn describe(value: a): String; fn loud(value: a): String if 1 > 2 => \"!\"; }",
                false,
            ),
            ("impl Describe for Int { fn describe(number) => \"number\"; }", false),
        ],
        &[
            ("type Colour = Red | Green; let broken: Int = \"text\";", false),
            ("let colour = Red;", false),
            ("let colour: Colour = Colour;", false),
        ],
        &[
            (
                "type Point = { x: Int }; impl Show for Point { fn show(point) => 5; }",
                false,
            ),
            ("let point = Point { x = 1 };", false),
        ],
        &[("let first = 1; let second: Int = \"text\";", false), ("first;", false)],
    ];
    for inputs in sessions {
        let sources: Vec<&str> = inputs.iter().map(|(source, _)| *source).collect();
        let (_, results) = check_inputs_with_modules("rejected-input-state", &[], &sources);
        let checked: Vec<bool> = results.iter().map(Result::is_ok).collect();
        let expected: Vec<bool> = inputs.iter().map(|(_, checks)| *checks).collect();
        assert_eq!(checked, expected, "{sources:?}: {results:?}");
    }
}

#[test]
fn a_pattern_cannot_name_a_constructor_its_type_dropped() {
    for arms in [
        "| Green => 0 | Red => 1 | Blue => 2",
        "| Red => 1 | Blue => 2 | Green => 0",
    ] {
        let (mut checker, mut env, mut loader) = with_prelude();
        let inputs = [
            "type Color = Red | Green;".to_string(),
            "type Color = Blue | Red;".to_string(),
            format!("fn name(color: Color): Int => match color with {arms} end;"),
        ];
        let results = inputs.map(|input| {
            let program = ivy_parse::parse(&input).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
        });
        assert!(
            matches!(&results, [Ok(()), Ok(()), Err(TypeError::UndefinedConstructor { name, .. })] if name == "Green"),
            "{arms}: {results:?}"
        );
    }
}

#[test]
fn a_constructor_pattern_takes_exactly_its_arguments() {
    let cases = [
        ("| Pair => 1 | Nothing => 0", 0),
        ("| Pair(left) => 1 | Nothing => 0", 1),
        ("| Pair => 1", 0),
        ("| Pair(left, right, extra) => 1 | Nothing => 0", 3),
    ];
    for (arms, given) in cases {
        let source =
            format!("type Pair = | Pair(Int, Int) | Nothing;\nfn probe(value) => match value with {arms} end;");
        let error = check_program(&source).expect_err("the argument count is wrong");
        assert!(
            matches!(error, TypeError::ArityMismatch { expected: 2, found, .. } if found == given),
            "{arms}: {error:?}"
        );
    }
}

#[test]
fn a_record_pattern_names_a_field_once() {
    let source = "type Switch = { on: Bool, level: Int };\n\
                  fn probe(switch: Switch): Int => match switch with\n\
                  | Switch { on = True, level = 0, on = False } => 1\n\
                  | _ => 2\n\
                  end;";
    let error = check_program(source).expect_err("`on` is matched twice");
    let TypeError::DuplicateFieldPattern {
        field,
        span,
        earlier_span,
    } = error
    else {
        panic!("expected a duplicate field, got {error:?}");
    };
    assert_eq!(field, "on");
    assert_eq!(
        (
            &source[earlier_span.start..earlier_span.end],
            &source[span.start..span.end]
        ),
        ("on = True", "on = False")
    );
}

#[test]
fn a_match_without_arms_is_rejected_as_such() {
    let error = check_program("fn probe(value: Int): Int => match value with end;").expect_err("no arms");
    assert!(matches!(error, TypeError::EmptyMatch { .. }), "{error:?}");
}

#[test]
fn test_redeclared_type_forgets_its_constructors() {
    let (mut checker, mut env, mut loader) = with_prelude();
    let inputs = [
        ("type Light = | Red | Green;", true),
        ("type Light = { level: Int };", true),
        ("let level = match Red with | Red => 1 end;", false),
    ];
    for (code, checks) in inputs {
        let program = ivy_parse::parse(code).expect("parse failed");
        let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
        assert_eq!(result.is_ok(), checks, "{code}: {result:?}");
    }
}

#[test]
fn a_rejected_method_leaves_the_solver_as_it_was() {
    let parse = |code: &str| ivy_parse::parse(code).expect("parse failed");
    let mut env = TypeEnv::with_builtins();
    let mut checker = TypeChecker::new();
    let mut loader = ivy_parse::ModuleLoader::new(vec![]);
    let measured = parse("trait Measured<a> { fn size(value: a): Int; }");
    check_program_with_env(&measured, &mut checker, &mut env, &mut loader).unwrap();

    let outer = parse("let next = fn (point) => point.x + 1;");
    let Decl::Let { value, .. } = &outer.declarations[0].node else {
        panic!("expected a let");
    };
    checker.infer(value, &env).unwrap();
    let held = checker.fresh_type();
    env.insert(
        "held".to_string(),
        Target::Local(LocalId(0)),
        Scheme::mono(held.clone()),
    );
    let waiting = |checker: &TypeChecker| {
        let constraints: Vec<_> = checker.solver.constraints.iter().map(|wanted| wanted.id).collect();
        let fields: Vec<_> = checker
            .solver
            .field_obligations
            .iter()
            .map(|field| field.span)
            .collect();
        (constraints, fields)
    };
    let before = waiting(&checker);
    assert_eq!((before.0.len(), before.1.len()), (1, 1));

    // By the time the body turns out not to be an `Int`, it has fixed `held`, wanted a `Num` and met a field
    let rejected = parse(
        "impl Measured for Int { fn size(value) => do { \
         let sum = held + 1; let first = fn (pair) => pair.first; \"many\" }; }",
    );
    let heads = check_impl_heads(&mut checker, &env, &rejected.declarations).unwrap();
    let Decl::Impl {
        trait_name,
        for_type,
        methods,
        ..
    } = &rejected.declarations[0].node
    else {
        panic!("expected an impl");
    };
    let error = check_impl_methods(&mut checker, &env, &heads[&0], trait_name, for_type.span, methods).unwrap_err();
    assert!(matches!(error, TypeError::Mismatch { .. }), "{error:?}");
    assert_eq!(checker.finalize(&held), held);
    assert_eq!(waiting(&checker), before);
}
