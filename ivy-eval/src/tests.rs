#[cfg(test)]
mod env_tests {
    use crate::env::Env;
    use crate::value::Value;
    use ivy_syntax::Span;

    #[test]
    fn test_define_and_get() {
        let env = Env::new();
        env.define("x", Value::Int(42), false);
        assert!(matches!(env.get("x"), Some(Value::Int(42))));
    }

    #[test]
    fn test_undefined_variable() {
        let env = Env::new();
        assert!(env.get("undefined").is_none());
    }

    #[test]
    fn test_scoping() {
        let env = Env::new();
        env.define("x", Value::Int(1), false);

        env.push_scope();
        env.define("x", Value::Int(2), false);
        assert!(matches!(env.get("x"), Some(Value::Int(2))));

        env.pop_scope();
        assert!(matches!(env.get("x"), Some(Value::Int(1))));
    }

    #[test]
    fn test_mutable_assignment() {
        let env = Env::new();
        let span = Span::new(0, 1);

        env.define("x", Value::Int(1), true); // mutable
        assert!(env.assign("x", Value::Int(2), span).is_ok());
        assert!(matches!(env.get("x"), Some(Value::Int(2))));
    }

    #[test]
    fn test_immutable_assignment_fails() {
        let env = Env::new();
        let span = Span::new(0, 1);

        env.define("x", Value::Int(1), false); // immutable
        assert!(env.assign("x", Value::Int(2), span).is_err());
    }

    #[test]
    fn test_list_bindings() {
        let env = Env::new();
        env.define("alpha", Value::Int(1), false);
        env.define("beta", Value::Int(2), false);
        env.define("gamma", Value::Int(3), false);

        let bindings = env.list_bindings();
        assert!(bindings.contains(&"alpha".to_string()));
        assert!(bindings.contains(&"beta".to_string()));
        assert!(bindings.contains(&"gamma".to_string()));
    }

    #[test]
    fn test_fork_shares_global_isolates_locals() {
        let env = Env::new();
        env.define("g", Value::Int(1), false);

        let forked = env.fork();
        forked.push_scope();
        forked.define("local", Value::Int(2), false);

        assert!(forked.get("g").is_some());
        assert!(env.get("local").is_none());
        assert!(forked.get("local").is_some());
    }
}

#[cfg(test)]
mod value_tests {
    use crate::value::{vec_to_list, ListValue, Value};

    #[test]
    fn test_value_type_names() {
        assert_eq!(Value::Unit.type_name(), "()");
        assert_eq!(Value::Bool(true).type_name(), "Bool");
        assert_eq!(Value::Int(42).type_name(), "Int");
        assert_eq!(Value::Float(2.5).type_name(), "Float");
        assert_eq!(Value::String("hello".to_string()).type_name(), "String");
        assert_eq!(Value::Char('a').type_name(), "Char");
        assert_eq!(
            Value::Module {
                name: "Math".to_string()
            }
            .type_name(),
            "<module Math>"
        );
    }

    #[test]
    fn test_vec_to_list() {
        let list = vec_to_list(vec![Value::Int(1), Value::Int(2), Value::Int(3)]);
        if let Value::List(l) = list {
            let vec = l.to_vec();
            assert_eq!(vec.len(), 3);
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_empty_list() {
        let list = vec_to_list(vec![]);
        if let Value::List(l) = list {
            assert!(matches!(l.as_ref(), ListValue::Nil));
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_tuple() {
        let tuple = Value::Tuple(vec![Value::Int(1), Value::String("hello".to_string())]);
        assert_eq!(tuple.type_name(), "(_, _)");
    }

    #[test]
    fn test_constructor() {
        let some = Value::Constructor {
            type_name: "Option".to_string(),
            variant: "Some".to_string(),
            fields: vec![Value::Int(42)],
        };
        assert_eq!(some.type_name(), "Option");
        assert_eq!(format!("{}", some), "Some(42)");
    }

    #[test]
    fn test_value_display() {
        assert_eq!(format!("{}", Value::Unit), "()");
        assert_eq!(format!("{}", Value::Bool(true)), "True");
        assert_eq!(format!("{}", Value::Int(42)), "42");
        assert_eq!(format!("{}", Value::String("hi".to_string())), "hi");
        assert_eq!(format!("{:?}", Value::String("hi".to_string())), "\"hi\"");
    }
}

#[cfg(test)]
mod interpreter_tests {
    use crate::Interpreter;
    use crate::Value;
    use std::{env, fs, process};

    fn eval(code: &str) -> Result<Value, String> {
        let mut interp = Interpreter::new();
        let program = ivy_parse::parse(code).map_err(|e| format!("{:?}", e))?;
        interp.eval_program(&program).map_err(|e| format!("{:?}", e))
    }

    #[test]
    fn test_literals() {
        assert!(matches!(eval("42;"), Ok(Value::Int(42))));
        assert!(matches!(eval("True;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("False;"), Ok(Value::Bool(false))));
        assert!(matches!(eval("();"), Ok(Value::Unit)));
    }

    #[test]
    fn test_arithmetic() {
        assert!(matches!(eval("1 + 2;"), Ok(Value::Int(3))));
        assert!(matches!(eval("10 - 3;"), Ok(Value::Int(7))));
        assert!(matches!(eval("4 * 5;"), Ok(Value::Int(20))));
        assert!(matches!(eval("15 / 3;"), Ok(Value::Int(5))));
        assert!(matches!(eval("17 % 5;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_pipe_op() {
        assert!(matches!(eval("fn inc(x) => x + 1; 5 |> inc;"), Ok(Value::Int(6))));
        assert!(matches!(
            eval("fn inc(x) => x + 1; fn double(x) => x * 2; 5 |> inc |> double;"),
            Ok(Value::Int(12))
        ));
        assert!(matches!(
            eval("fn add(x, y) => x + y; 5 |> add(10);"),
            Ok(Value::Int(15))
        ));
        assert!(matches!(
            eval("fn double(x) => x * 2; 2 + 3 |> double;"),
            Ok(Value::Int(10))
        ));
        assert!(matches!(
            eval("fn inc(x) => x + 1; 5 |> inc == 6;"),
            Ok(Value::Bool(true))
        ));
    }

    #[test]
    fn test_let_in() {
        assert!(matches!(
            eval("fn f() => let x = 10 in x + 5; f();"),
            Ok(Value::Int(15))
        ));
        assert!(matches!(
            eval("fn f() => let a = 2 in let b = 3 in a * b; f();"),
            Ok(Value::Int(6))
        ));
        assert!(matches!(
            eval("fn f() => let (a, b) = (1, 2) in b - a; f();"),
            Ok(Value::Int(1))
        ));
    }

    #[test]
    fn test_char_builtins() {
        assert!(matches!(eval_no_prelude("__charIsDigit('7');"), Ok(Value::Bool(true))));
        assert!(matches!(eval_no_prelude("__charIsDigit('x');"), Ok(Value::Bool(false))));
        assert!(matches!(eval_no_prelude("__charIsAlpha('x');"), Ok(Value::Bool(true))));
        assert!(matches!(eval_no_prelude("__charIsAlpha('7');"), Ok(Value::Bool(false))));
        assert!(matches!(
            eval_no_prelude("__charIsWhitespace(' ');"),
            Ok(Value::Bool(true))
        ));
        assert!(matches!(eval_no_prelude("__charToInt('A');"), Ok(Value::Int(65))));
        assert!(matches!(eval_no_prelude("__intToChar(66);"), Ok(Value::Char('B'))));
        assert!(eval_no_prelude("__intToChar(-1);").is_err());
    }

    #[test]
    fn test_trig_builtins() {
        assert!(matches!(eval_no_prelude("__cos(0.0);"), Ok(Value::Float(f)) if f == 1.0));
        assert!(matches!(eval_no_prelude("__sin(0.0);"), Ok(Value::Float(f)) if f == 0.0));
        assert!(matches!(eval_no_prelude("__cos(0);"), Ok(Value::Float(f)) if f == 1.0));
    }

    #[test]
    fn test_str_chars_builtin() {
        if let Ok(Value::List(l)) = eval_no_prelude("__strChars(\"hi\");") {
            let vec = l.to_vec();
            assert_eq!(vec.len(), 2);
            assert!(matches!(vec[0], Value::Char('h')));
            assert!(matches!(vec[1], Value::Char('i')));
        } else {
            panic!("Expected list of chars");
        }
    }

    #[test]
    fn test_comparison() {
        assert!(matches!(eval("1 < 2;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("2 > 1;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("1 == 1;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("1 != 2;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("1 <= 1;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("2 >= 2;"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_boolean_ops() {
        assert!(matches!(eval("True and True;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("True and False;"), Ok(Value::Bool(false))));
        assert!(matches!(eval("False or True;"), Ok(Value::Bool(true))));
        assert!(matches!(eval("False or False;"), Ok(Value::Bool(false))));
        assert!(matches!(eval("not True;"), Ok(Value::Bool(false))));
        assert!(matches!(eval("not False;"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_short_circuit() {
        assert!(matches!(eval("False and (1/0 == 1);"), Ok(Value::Bool(false))));
        assert!(matches!(eval("True or (1/0 == 1);"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_string_concat() {
        if let Ok(Value::String(s)) = eval(r#""hello" ++ " world";"#) {
            assert_eq!(s, "hello world");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_string_interpolation() {
        let code = r#"let name = "ivy"; "hi {name}, {1 + 2} and \{x}";"#;
        if let Ok(Value::String(s)) = eval(code) {
            assert_eq!(s, "hi ivy, 3 and {x}");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_string_interpolation_ignores_local_show() {
        let example = r#"fn display(show: Bool): String => "flag={show}"; display(True);"#;
        if let Ok(Value::String(s)) = eval(example) {
            assert_eq!(s, "flag=True");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_let_binding() {
        assert!(matches!(eval("let x = 42; x;"), Ok(Value::Int(42))));
    }

    #[test]
    fn test_let_shadowing() {
        assert!(matches!(eval("let x = 1; let x = 2; x;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_mutable_binding() {
        assert!(matches!(eval("let mut x = 1; x = 2; x;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_immutable_assignment_error() {
        assert!(eval("let x = 1; x = 2;").is_err());
    }

    #[test]
    fn test_if_expression() {
        assert!(matches!(eval("if True then 1 else 2;"), Ok(Value::Int(1))));
        assert!(matches!(eval("if False then 1 else 2;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_function_definition() {
        assert!(matches!(eval("fn add(x, y) => x + y; add(2, 3);"), Ok(Value::Int(5))));
    }

    #[test]
    fn test_recursive_function() {
        let code = r#"
      fn fact(0) => 1;
      fn fact(n) => n * fact(n - 1);
      fact(5);
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(120))));
    }

    #[test]
    fn test_lambda() {
        // Lambda as immediately invoked function expression
        assert!(matches!(eval("(fn (x) => x + 1)(5);"), Ok(Value::Int(6))));
        // Lambda stored in variable
        assert!(matches!(eval("let f = fn (x) => x * 2; f(3);"), Ok(Value::Int(6))));
    }

    #[test]
    fn test_partial_application() {
        assert!(matches!(
            eval("fn add(x, y) => x + y; let add5 = add(5); add5(3);"),
            Ok(Value::Int(8))
        ));
        assert!(matches!(eval("fn add(x, y) => x + y; add(1)(2);"), Ok(Value::Int(3))));
        assert!(matches!(
            eval("fn foo(a, b, c) => a + b + c; foo(1)(2)(3);"),
            Ok(Value::Int(6))
        ));
        assert!(matches!(
            eval("fn foo(a, b, c) => a + b + c; foo(1, 2)(3);"),
            Ok(Value::Int(6))
        ));
        assert!(matches!(
            eval("fn foo(a, b, c) => a + b + c; foo(1)(2, 3);"),
            Ok(Value::Int(6))
        ));
        assert!(matches!(
            eval("fn add(x, y) => x + y; let f = add(10); f(5);"),
            Ok(Value::Int(15))
        ));
        assert!(matches!(
            eval("fn makeAdder(x) => fn (y) => x + y; makeAdder(10)(5);"),
            Ok(Value::Int(15))
        ));
    }

    #[test]
    fn test_list_literal() {
        if let Ok(Value::List(l)) = eval("[1, 2, 3];") {
            assert_eq!(l.to_vec().len(), 3);
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_cons_operator() {
        if let Ok(Value::List(l)) = eval("[1, ..[2, 3]];") {
            let vec = l.to_vec();
            assert_eq!(vec.len(), 3);
            assert!(matches!(vec[0], Value::Int(1)));
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_tuple_literal() {
        if let Ok(Value::Tuple(t)) = eval("(1, 2, 3);") {
            assert_eq!(t.len(), 3);
        } else {
            panic!("Expected tuple");
        }
    }

    #[test]
    fn test_tuple_index() {
        assert!(matches!(eval("(1, 2, 3)[0];"), Ok(Value::Int(1))));
        assert!(matches!(eval("(1, 2, 3)[2];"), Ok(Value::Int(3))));
    }

    #[test]
    fn test_match_expression() {
        let code = r#"
      type Option<a> = | None | Some(a);
      match Some(42) with
      | None => 0
      | Some(x) => x
      end;
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(42))));
    }

    #[test]
    fn test_match_list() {
        let code = r#"
      match [1, 2, 3] with
      | [] => 0
      | [x, ..] => x
      end;
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(1))));
    }

    #[test]
    fn test_do_block() {
        let code = r#"
      do {
        let x = 1;
        let y = 2;
        x + y
      };
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(3))));
    }

    #[test]
    fn test_type_definition() {
        let code = r#"
      type Color = | Red | Green | Blue;
      Red;
    "#;
        if let Ok(Value::Constructor { variant, .. }) = eval(code) {
            assert_eq!(variant, "Red");
        } else {
            panic!("Expected constructor");
        }
    }

    #[test]
    fn test_record_type() {
        let code = r#"
      type Point = { x: Int, y: Int };
      Point { x = 10, y = 20 };
    "#;
        if let Ok(Value::Record { type_name, fields }) = eval(code) {
            assert_eq!(type_name, "Point");
            assert!(matches!(fields.get("x"), Some(Value::Int(10))));
            assert!(matches!(fields.get("y"), Some(Value::Int(20))));
        } else {
            panic!("Expected record");
        }
    }

    #[test]
    fn test_record_field_access() {
        let code = r#"
      type Point = { x: Int, y: Int };
      let p = Point { x = 10, y = 20 };
      p.x;
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(10))));
    }

    #[test]
    fn test_pattern_matching_in_function() {
        let code = r#"
      fn fib(0) => 0;
      fn fib(1) => 1;
      fn fib(n) => fib(n-1) + fib(n-2);
      fib(10);
    "#;
        assert!(matches!(eval(code), Ok(Value::Int(55))));
    }

    #[test]
    fn test_guarded_function() {
        let code = r#"
      fn classify(n) if n < 0 => "negative";
      fn classify(n) if n == 0 => "zero";
      fn classify(n) if n > 0 => "positive";
      classify(5);
    "#;
        if let Ok(Value::String(s)) = eval(code) {
            assert_eq!(s, "positive");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_match_guard_falls_through() {
        let code = r#"
      type Amount = | Count(Int) | Unknown;
      fn describe(amount) => match amount with
        | Count(number) if number > 10 => "large"
        | Count(number) if number > 0 => "small"
        | _ => "other"
      end;
      [describe(Count(50)), describe(Count(5)), describe(Count(-5)), describe(Unknown)];
    "#;
        let described = match eval(code) {
            Ok(Value::List(described)) => described.to_vec(),
            other => panic!("expected a list, got {other:?}"),
        };
        let described: Vec<String> = described.iter().map(ToString::to_string).collect();
        assert_eq!(described, ["large", "small", "other", "other"]);
    }

    #[test]
    fn test_division_by_zero() {
        assert!(eval("1 / 0;").is_err());
    }

    #[test]
    fn test_undefined_variable_error() {
        assert!(eval("undefined_var;").is_err());
    }

    #[test]
    fn test_type_error() {
        assert!(eval("1 + True;").is_err());
    }

    #[test]
    fn test_arity_mismatch() {
        assert!(eval("fn f(x) => x; f(1, 2);").is_err());
    }

    #[test]
    fn test_not_callable() {
        assert!(eval("42(1);").is_err());
    }

    #[test]
    fn test_list_bindings() {
        let mut interp = Interpreter::new();
        let program = ivy_parse::parse("let myVar = 42;").unwrap();
        interp.eval_program(&program).unwrap();

        let bindings = interp.list_bindings();
        assert!(bindings.contains(&"myVar".to_string()));
        // Builtins should be filtered out
        assert!(!bindings.contains(&"print".to_string()));
    }

    fn eval_no_prelude(code: &str) -> Result<Value, String> {
        let mut interp = Interpreter::with_builtins();
        let program = ivy_parse::parse(code).map_err(|e| format!("{:?}", e))?;
        interp.eval_program(&program).map_err(|e| format!("{:?}", e))
    }

    #[test]
    fn test_trait_dispatch_int() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    show(42);";
        assert!(matches!(eval_no_prelude(code), Ok(Value::String(ref s)) if s == "42"));
    }

    #[test]
    fn test_trait_dispatch_bool() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Bool { fn show(True) => \"true\"; fn show(False) => \"false\"; } \
                    show(True);";
        assert!(matches!(eval_no_prelude(code), Ok(Value::String(ref s)) if s == "true"));
    }

    #[test]
    fn test_trait_dispatch_recursive_through_polymorphic_impl() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    type Option<a> = | None | Some(a); \
                    impl Show for Option<a> where Show<a> { \
                        fn show(None) => \"None\"; \
                        fn show(Some(x)) => \"Some(\" ++ show(x) ++ \")\"; \
                    } \
                    show(Some(Some(42)));";
        assert!(matches!(eval_no_prelude(code), Ok(Value::String(ref s)) if s == "Some(Some(42))"));
    }

    #[test]
    fn test_trait_dispatch_through_polymorphic_function() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    fn greet(x) => \"hi \" ++ show(x); \
                    greet(7);";
        assert!(matches!(eval_no_prelude(code), Ok(Value::String(ref s)) if s == "hi 7"));
    }

    #[test]
    fn test_default_method_uses_trait_dispatch() {
        let code = "trait Eq<a> { \
                        fn eq(x: a, y: a): Bool; \
                        fn neq(x: a, y: a): Bool => not (eq(x, y)); \
                    } \
                    impl Eq for Bool { \
                        fn eq(True, True) => True; \
                        fn eq(False, False) => True; \
                        fn eq(_, _) => False; \
                    } \
                    neq(True, False);";
        assert!(matches!(eval_no_prelude(code), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_tco_self_recursion_deep() {
        let code = "fn sumTo(0, acc) => acc; \
                    fn sumTo(n, acc) => sumTo(n - 1, acc + n); \
                    sumTo(1000000, 0);";
        assert!(matches!(eval(code), Ok(Value::Int(500000500000))));
    }

    #[test]
    fn test_tco_mutual_recursion_deep() {
        let code = "fn isEven(0) => True; \
                    fn isEven(n) => isOdd(n - 1); \
                    fn isOdd(0) => False; \
                    fn isOdd(n) => isEven(n - 1); \
                    isEven(1000000);";
        assert!(matches!(eval(code), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_tco_tail_call_in_match() {
        let code = "fn count(0, acc) => acc; \
                    fn count(n, acc) => match n with | _ => count(n - 1, acc + 1) end; \
                    count(1000000, 0);";
        assert!(matches!(eval(code), Ok(Value::Int(1000000))));
    }

    #[test]
    fn test_tco_tail_call_in_if() {
        let code = "fn sumTo(n, acc) => if n == 0 then acc else sumTo(n - 1, acc + n); \
                    sumTo(500000, 0);";
        assert!(matches!(eval(code), Ok(Value::Int(125000250000))));
    }

    #[test]
    fn test_definitions_shadow_earlier_programs() {
        use std::fs;
        let mut interp = Interpreter::with_builtins();
        let prelude = ivy_parse::parse(&fs::read_to_string("../lib/prelude.ivy").unwrap()).unwrap();
        interp.load_prelude(&prelude);
        let mut run = |code: &str| interp.eval_program(&ivy_parse::parse(code).unwrap()).unwrap();
        run("fn reverse(x) => x;");
        let Value::List(incremented) = run("map(fn (a) => a + 1, [1, 2]);") else {
            panic!("map didn't return a list");
        };
        assert!(matches!(
            incremented.to_vec().as_slice(),
            [Value::Int(2), Value::Int(3)]
        ));
        run("fn showElems(xs) => \"hijacked\";");
        assert!(matches!(run("show([1, 2]);"), Value::String(ref shown) if shown == "[1, 2]"));
        run("fn f(n) => n + 1;");
        assert!(matches!(run("fn f(n) => n * 10; f(2);"), Value::Int(20)));
    }

    #[test]
    fn test_importing_a_type_brings_its_constructors() {
        let dir = env::temp_dir().join(format!("ivy-import-type-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(
            dir.join("shapes.ivy"),
            "module Shapes;\npub type Shape = | Dot | Blank;\n",
        )
        .unwrap();
        let mut loader = ivy_parse::ModuleLoader::new(vec![dir.clone()]);
        let program =
            ivy_parse::parse("from Shapes import Shape;\nmatch Blank with | Dot => 1 | Blank => 2 end;").unwrap();
        let result = Interpreter::new().eval_program_with_loader(&program, &mut loader);
        fs::remove_dir_all(&dir).unwrap();
        assert!(matches!(result, Ok(Value::Int(2))), "{result:?}");
    }

    #[test]
    fn test_importing_a_public_measure() {
        let dir = env::temp_dir().join(format!("ivy-import-measure-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(
            dir.join("units.ivy"),
            "module Units;\npub measure meter;\nmeasure secret;\n",
        )
        .unwrap();
        let mut loader = ivy_parse::ModuleLoader::new(vec![dir.clone()]);
        let mut run = |code: &str| {
            let program = ivy_parse::parse(code).unwrap();
            Interpreter::new().eval_program_with_loader(&program, &mut loader)
        };
        let public = run("from Units import meter;\n1;");
        let private = run("from Units import secret;\n1;");
        fs::remove_dir_all(&dir).unwrap();
        assert!(matches!(public, Ok(Value::Int(1))), "{public:?}");
        assert!(
            matches!(private, Err(crate::EvalError::PrivateItem { .. })),
            "{private:?}"
        );
    }

    #[test]
    fn test_qualified_constructors_and_records() {
        let dir = env::temp_dir().join(format!("ivy-qualified-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(
            dir.join("geo.ivy"),
            "module Geo;\npub type Shape = | Dot(Int) | Square(Int);\npub type Point = { x: Int };\n",
        )
        .unwrap();
        let mut loader = ivy_parse::ModuleLoader::new(vec![dir.clone()]);
        let program = ivy_parse::parse(
            "import Geo as Shapes;\nlet point = Shapes.Point { x = 3 };\n\
             match Shapes.Square(point.x) with | Shapes.Dot(side) => side | Shapes.Square(side) => side * side end;",
        )
        .unwrap();
        let mut interp = Interpreter::new();
        let result = interp.eval_program_with_loader(&program, &mut loader);
        fs::remove_dir_all(&dir).unwrap();
        assert!(matches!(result, Ok(Value::Int(9))), "{result:?}");
        let bound: Vec<String> = interp.list_module_exports().into_iter().map(|(name, _)| name).collect();
        assert_eq!(bound, ["Shapes"]);
    }

    #[test]
    fn test_utf8_string_length_and_substring() {
        assert!(matches!(eval_no_prelude("__strLength(\"café\");"), Ok(Value::Int(4))));
        assert!(matches!(
            eval_no_prelude("__strSubstring(\"café\", 3, 4);"),
            Ok(Value::String(s)) if s == "é"
        ));
        assert!(matches!(
            eval_no_prelude("__strSubstring(\"🦀abc\", 0, 1);"),
            Ok(Value::String(s)) if s == "🦀"
        ));
        assert!(matches!(
            eval_no_prelude("__strSubstring(\"abc\", -1, 2);"),
            Ok(Value::String(s)) if s.is_empty()
        ));
    }

    #[test]
    fn test_random_empty_range_returns_error() {
        assert!(matches!(
            eval_no_prelude("__random(10, 5);"),
            Err(e) if e.contains("ValueError")
        ));
    }
}

#[cfg(test)]
mod loader_tests {
    use ivy_parse::ModuleLoader;
    use std::path::PathBuf;

    #[test]
    fn test_load_not_found() {
        let mut loader = ModuleLoader::new(vec![PathBuf::from("/nonexistent")]);
        assert!(loader.load(&["Math".to_string()]).is_err());
    }

    #[test]
    fn test_empty_search_paths() {
        let mut loader = ModuleLoader::new(vec![]);
        assert!(loader.load(&["Anything".to_string()]).is_err());
    }

    #[test]
    fn test_prepend_search_path() {
        let mut loader = ModuleLoader::new(vec![PathBuf::from("/a"), PathBuf::from("/b")]);
        loader.prepend_search_path(PathBuf::from("/b"));
        assert_eq!(loader.search_paths(), [PathBuf::from("/b"), PathBuf::from("/a")]);
    }

    #[test]
    fn test_get_unloaded() {
        let loader = ModuleLoader::new(vec![]);
        assert!(loader.get("NonexistentModule").is_none());
    }
}
