#[cfg(test)]
mod frame_tests {
    use crate::frame::Frame;
    use crate::value::Value;
    use ivy_types::ir::Mutability;
    use ivy_types::LocalId;

    #[test]
    fn test_bind_and_get() {
        let mut frame = Frame::default();
        frame.bind(LocalId(0), Value::Int(42), Mutability::Immutable);
        assert!(matches!(frame.get(LocalId(0)), Some(Value::Int(42))));
        assert!(frame.get(LocalId(1)).is_none());
    }

    #[test]
    fn test_assign_respects_mutability() {
        let mut frame = Frame::default();
        frame.bind(LocalId(0), Value::Int(1), Mutability::Mutable);
        frame.bind(LocalId(1), Value::Int(1), Mutability::Immutable);
        assert_eq!(frame.assign(LocalId(0), Value::Int(2)), Some(Mutability::Mutable));
        assert_eq!(frame.assign(LocalId(1), Value::Int(2)), Some(Mutability::Immutable));
        assert_eq!(frame.assign(LocalId(2), Value::Int(2)), None);
        assert!(matches!(frame.get(LocalId(0)), Some(Value::Int(2))));
        assert!(matches!(frame.get(LocalId(1)), Some(Value::Int(1))));
    }

    #[test]
    fn test_assigning_a_captured_local_stays_in_the_call() {
        let mut outer = Frame::default();
        outer.bind(LocalId(0), Value::Int(1), Mutability::Mutable);
        let captured = outer.captures();
        let mut call = Frame::new(captured.clone());
        call.assign(LocalId(0), Value::Int(2));
        assert!(matches!(call.get(LocalId(0)), Some(Value::Int(2))));
        assert!(matches!(Frame::new(captured).get(LocalId(0)), Some(Value::Int(1))));
    }

    #[test]
    fn test_captures_prefer_a_write_made_in_the_call() {
        let mut outer = Frame::default();
        outer.bind(LocalId(0), Value::Int(1), Mutability::Mutable);
        outer.bind(LocalId(1), Value::Int(7), Mutability::Immutable);
        let mut call = Frame::new(outer.captures());
        call.assign(LocalId(0), Value::Int(2));
        let inner = Frame::new(call.captures());
        assert!(matches!(inner.get(LocalId(0)), Some(Value::Int(2))));
        assert!(matches!(inner.get(LocalId(1)), Some(Value::Int(7))));
    }

    #[test]
    fn test_truncate_drops_later_bindings() {
        let mut frame = Frame::default();
        frame.bind(LocalId(0), Value::Int(1), Mutability::Immutable);
        let len = frame.len();
        frame.bind(LocalId(1), Value::Int(2), Mutability::Immutable);
        frame.truncate(len);
        assert!(frame.get(LocalId(1)).is_none());
        assert!(frame.get(LocalId(0)).is_some());
    }
}

#[cfg(test)]
mod value_tests {
    use crate::value::{vec_to_list, CtorInfo, ListValue, Value};
    use ivy_types::{CtorId, TypeId};
    use std::rc::Rc;

    #[test]
    fn test_value_type_names() {
        assert_eq!(Value::Unit.type_name(), "()");
        assert_eq!(Value::Bool(true).type_name(), "Bool");
        assert_eq!(Value::Int(42).type_name(), "Int");
        assert_eq!(Value::Float(2.5).type_name(), "Float");
        assert_eq!(Value::String("hello".to_string()).type_name(), "String");
        assert_eq!(Value::Char('a').type_name(), "Char");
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
        let ctor = Rc::new(CtorInfo {
            id: CtorId(0),
            name: "Some".into(),
            arity: 1,
            owner: TypeId(0),
            owner_name: "Option".into(),
        });
        let some = Value::Variant {
            ctor,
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
    use crate::{CallSite, EvalError, Interpreter, Origin, Value};
    use ivy_parse::ModuleLoader;
    use ivy_types::{check_prelude, check_program_with_env, TypeChecker, TypeEnv};
    use std::path::PathBuf;
    use std::{env, fs, process};

    #[derive(Debug)]
    enum Failure {
        Check,
        Run(EvalError),
    }

    /// A checker and an interpreter that live across inputs, as in the REPL
    struct Repl {
        checker: TypeChecker,
        env: TypeEnv,
        loader: ModuleLoader,
        interpreter: Interpreter,
        inputs: u32,
    }

    impl Repl {
        fn without_prelude(search_paths: Vec<PathBuf>) -> Self {
            Repl {
                checker: TypeChecker::new(),
                env: TypeEnv::with_builtins(),
                loader: ModuleLoader::new(search_paths),
                interpreter: Interpreter::new(),
                inputs: 0,
            }
        }

        fn with_prelude(search_paths: Vec<PathBuf>) -> Self {
            let mut repl = Self::without_prelude(search_paths);
            let prelude = ivy_parse::parse(&fs::read_to_string("../lib/prelude.ivy").unwrap()).unwrap();
            check_prelude(&prelude, &mut repl.checker, &mut repl.env, &mut repl.loader).unwrap();
            repl
        }

        fn run(&mut self, code: &str) -> Result<Value, Failure> {
            let program = ivy_parse::parse(code).unwrap();
            let module = check_program_with_env(&program, &mut self.checker, &mut self.env, &mut self.loader)
                .map_err(|_| Failure::Check)?;
            self.inputs += 1;
            self.interpreter
                .run(self.checker.checked(), &module, self.inputs - 1)
                .map_err(Failure::Run)
        }
    }

    fn run(code: &str) -> Result<Value, Failure> {
        Repl::with_prelude(vec![]).run(code)
    }

    /// The error itself, wherever its code was written
    fn anywhere(result: Result<Value, Failure>) -> Result<Value, Failure> {
        match result {
            Err(Failure::Run(EvalError::RaisedIn {
                origin: _,
                inner,
                called_from: _,
            })) => Err(Failure::Run(*inner)),
            other => other,
        }
    }

    fn run_without_prelude(code: &str) -> Result<Value, Failure> {
        Repl::without_prelude(vec![]).run(code)
    }

    /// A directory holding `files`, removed when dropped
    struct ModuleDir(PathBuf);

    impl ModuleDir {
        fn new(name: &str, files: &[(&str, &str)]) -> Self {
            let dir = env::temp_dir().join(format!("ivy-eval-{name}-{}", process::id()));
            fs::create_dir_all(&dir).unwrap();
            for (file, source) in files {
                fs::write(dir.join(file), source).unwrap();
            }
            ModuleDir(dir)
        }
    }

    impl Drop for ModuleDir {
        fn drop(&mut self) {
            fs::remove_dir_all(&self.0).unwrap();
        }
    }

    #[test]
    fn test_literals() {
        assert!(matches!(run("42;"), Ok(Value::Int(42))));
        assert!(matches!(run("True;"), Ok(Value::Bool(true))));
        assert!(matches!(run("False;"), Ok(Value::Bool(false))));
        assert!(matches!(run("();"), Ok(Value::Unit)));
    }

    #[test]
    fn test_arithmetic() {
        assert!(matches!(run("1 + 2;"), Ok(Value::Int(3))));
        assert!(matches!(run("10 - 3;"), Ok(Value::Int(7))));
        assert!(matches!(run("4 * 5;"), Ok(Value::Int(20))));
        assert!(matches!(run("15 / 3;"), Ok(Value::Int(5))));
        assert!(matches!(run("17 % 5;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_pipe_op() {
        assert!(matches!(run("fn inc(x) => x + 1; 5 |> inc;"), Ok(Value::Int(6))));
        assert!(matches!(
            run("fn inc(x) => x + 1; fn double(x) => x * 2; 5 |> inc |> double;"),
            Ok(Value::Int(12))
        ));
        assert!(matches!(
            run("fn add(x, y) => x + y; 5 |> add(10);"),
            Ok(Value::Int(15))
        ));
        assert!(matches!(
            run("fn double(x) => x * 2; 2 + 3 |> double;"),
            Ok(Value::Int(10))
        ));
        assert!(matches!(
            run("fn inc(x) => x + 1; 5 |> inc == 6;"),
            Ok(Value::Bool(true))
        ));
    }

    #[test]
    fn test_a_pipe_runs_its_input_before_its_stage() {
        let code = "let mut order = \"\";\n\
                    fn mark(label, value) => do { order = order ++ label; value };\n\
                    fn subtract(left, right) => left - right;\n\
                    let difference = mark(\"input \", 10) |> subtract(mark(\"argument \", 3));\n\
                    let staged = mark(\"second input \", 1) |> (mark(\"stage\", fn (number) => number + 1));\n\
                    (difference, staged, order);";
        let Ok(Value::Tuple(values)) = run(code) else {
            panic!("expected a tuple");
        };
        assert!(
            matches!(&values[..], [Value::Int(-7), Value::Int(2), Value::String(order)]
                if &**order == "input argument second input stage"),
            "{values:?}"
        );
    }

    #[test]
    fn test_a_failed_piped_call_points_at_the_stage() {
        let code = "\"stop\" |> panic;";
        let stage = code.find("panic").unwrap();
        assert!(matches!(
            run(code),
            Err(Failure::Run(EvalError::Panic { span, .. })) if (span.start, span.end) == (stage, stage + "panic".len())
        ));
    }

    #[test]
    fn test_a_call_with_a_hole_runs_its_other_arguments_once() {
        let code = "let mut order = \"\";\n\
                    fn mark(label, value) => do { order = order ++ label; value };\n\
                    fn subtract(left, right) => left - right;\n\
                    let mut rate = 10;\n\
                    let fromTen = subtract(mark(\"made \", rate), _);\n\
                    rate = 20;\n\
                    (fromTen(1), fromTen(2), order);";
        let Ok(Value::Tuple(values)) = run(code) else {
            panic!("expected a tuple");
        };
        assert!(
            matches!(&values[..], [Value::Int(9), Value::Int(8), Value::String(order)] if &**order == "made "),
            "{values:?}"
        );
        let reassigned = "let mut rate = 10;\nfn subtract(left, right) => left - right;\n\
                     let fromRate = subtract(rate, _);\nrate = 20;\nfromRate(1);";
        assert!(matches!(run(reassigned), Ok(Value::Int(9))));
    }

    #[test]
    fn test_a_call_with_a_hole_reads_a_local_before_a_later_argument_assigns_it() {
        let argument = "fn three(first, second, third) => (first, second, third);\n\
                        let result = do {\n\
                          let mut count = 1;\n\
                          let build = three(count, do { count = 2; 10 }, _);\n\
                          build(0)\n\
                        };\n\
                        result;";
        assert_eq!(
            run(argument).unwrap_or_else(|_| panic!("failed")).to_string(),
            "(1, 10, 0)"
        );
        let callee = "fn add(left, right) => left + right;\n\
                      fn subtract(left, right) => left - right;\n\
                      let result = do {\n\
                        let mut operation = add;\n\
                        let build = operation(do { operation = subtract; 10 }, _);\n\
                        build(1)\n\
                      };\n\
                      result;";
        assert_eq!(run(callee).unwrap_or_else(|_| panic!("failed")).to_string(), "11");
    }

    #[test]
    fn test_holes_in_calls_and_pipe_stages() {
        let subtract = "fn subtract(left, right) => left - right;\n";
        let cases = [
            ("[1, 2, 3] |> map(subtract(_, 1));", "[0, 1, 2]"),
            ("10 |> subtract(_, 3);", "7"),
            ("10 |> subtract(3, _);", "-7"),
            ("10 |> (subtract(_, 3));", "7"),
            ("type Pair<a, b> = Pair(a, b);\nPair(_, 2)(1);", "Pair(1, 2)"),
            ("[1, 2] |> map(Some(_));", "[Some(1), Some(2)]"),
            ("show(_)(5);", "5"),
            ("__intToString(_)(5);", "5"),
        ];
        for (code, expected) in cases {
            let value = run(&format!("{subtract}{code}")).unwrap_or_else(|_| panic!("{code} failed"));
            assert_eq!(value.to_string(), expected, "{code}");
        }
    }

    #[test]
    fn test_a_pipe_into_a_hole_runs_its_input_first() {
        let code = "let mut order = \"\";\n\
                    fn mark(label, value) => do { order = order ++ label; value };\n\
                    fn subtract(left, right) => left - right;\n\
                    let difference = mark(\"input \", 10) |> subtract(_, mark(\"argument\", 3));\n\
                    (difference, order);";
        let Ok(Value::Tuple(values)) = run(code) else {
            panic!("expected a tuple");
        };
        assert!(
            matches!(&values[..], [Value::Int(7), Value::String(order)] if &**order == "input argument"),
            "{values:?}"
        );
    }

    #[test]
    fn test_a_pipe_in_tail_position_is_a_tail_call() {
        let named = "fn countdown(0) => 0;\nfn countdown(count) => count - 1 |> countdown;\ncountdown(1000000);";
        assert!(matches!(run(named), Ok(Value::Int(0))));
        let with_arguments = "fn count(0, total) => total;\n\
                              fn count(remaining, total) => total + 1 |> count(remaining - 1);\n\
                              count(1000000, 0);";
        assert!(matches!(run(with_arguments), Ok(Value::Int(1000000))));
    }

    #[test]
    fn test_char_builtins() {
        assert!(matches!(
            run_without_prelude("__charIsDigit('7');"),
            Ok(Value::Bool(true))
        ));
        assert!(matches!(
            run_without_prelude("__charIsDigit('x');"),
            Ok(Value::Bool(false))
        ));
        assert!(matches!(
            run_without_prelude("__charIsAlpha('x');"),
            Ok(Value::Bool(true))
        ));
        assert!(matches!(
            run_without_prelude("__charIsAlpha('7');"),
            Ok(Value::Bool(false))
        ));
        assert!(matches!(
            run_without_prelude("__charIsWhitespace(' ');"),
            Ok(Value::Bool(true))
        ));
        assert!(matches!(run_without_prelude("__charToInt('A');"), Ok(Value::Int(65))));
        assert!(matches!(run_without_prelude("__intToChar(66);"), Ok(Value::Char('B'))));
        assert!(matches!(run_without_prelude("__intToChar(-1);"), Err(Failure::Run(_))));
    }

    #[test]
    fn test_trig_builtins() {
        assert!(matches!(run_without_prelude("__cos(0.0);"), Ok(Value::Float(f)) if f == 1.0));
        assert!(matches!(run_without_prelude("__sin(0.0);"), Ok(Value::Float(f)) if f == 0.0));
    }

    #[test]
    fn test_str_chars_builtin() {
        if let Ok(Value::List(l)) = run_without_prelude("__strChars(\"hi\");") {
            let vec = l.to_vec();
            assert_eq!(vec.len(), 2);
            assert!(matches!(vec[0], Value::Char('h')));
            assert!(matches!(vec[1], Value::Char('i')));
        } else {
            panic!("Expected list of chars");
        }
    }

    #[test]
    fn test_builtins_return_prelude_constructors() {
        assert_eq!(run("__intCompare(1, 2);").unwrap().to_string(), "Less");
        assert_eq!(run("__strCompare(\"b\", \"a\");").unwrap().to_string(), "Greater");
        assert!(matches!(
            run("match __tryStringToInt(\"12\") with | Some(number) => number | None => 0 end;"),
            Ok(Value::Int(12))
        ));
        assert!(matches!(
            run("match __tryStringToInt(\"twelve\") with | Some(number) => number | None => 0 end;"),
            Ok(Value::Int(0))
        ));
    }

    #[test]
    fn test_comparison() {
        assert!(matches!(run("1 < 2;"), Ok(Value::Bool(true))));
        assert!(matches!(run("2 > 1;"), Ok(Value::Bool(true))));
        assert!(matches!(run("1 == 1;"), Ok(Value::Bool(true))));
        assert!(matches!(run("1 != 2;"), Ok(Value::Bool(true))));
        assert!(matches!(run("1 <= 1;"), Ok(Value::Bool(true))));
        assert!(matches!(run("2 >= 2;"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_boolean_ops() {
        assert!(matches!(run("True and True;"), Ok(Value::Bool(true))));
        assert!(matches!(run("True and False;"), Ok(Value::Bool(false))));
        assert!(matches!(run("False or True;"), Ok(Value::Bool(true))));
        assert!(matches!(run("False or False;"), Ok(Value::Bool(false))));
        assert!(matches!(run("not True;"), Ok(Value::Bool(false))));
        assert!(matches!(run("not False;"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_short_circuit() {
        assert!(matches!(run("False and (1/0 == 1);"), Ok(Value::Bool(false))));
        assert!(matches!(run("True or (1/0 == 1);"), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_string_concat() {
        if let Ok(Value::String(s)) = run(r#""hello" ++ " world";"#) {
            assert_eq!(s, "hello world");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_string_interpolation() {
        let code = r#"let name = "ivy"; "hi {name}, {1 + 2} and \{x}";"#;
        if let Ok(Value::String(s)) = run(code) {
            assert_eq!(s, "hi ivy, 3 and {x}");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_string_interpolation_ignores_local_show() {
        let example = r#"fn display(show: Bool): String => "flag={show}"; display(True);"#;
        if let Ok(Value::String(s)) = run(example) {
            assert_eq!(s, "flag=True");
        } else {
            panic!("Expected string");
        }
    }

    #[test]
    fn test_let_in() {
        assert!(matches!(
            run("fn compute() => let base = 10 in base + 5; compute();"),
            Ok(Value::Int(15))
        ));
        assert!(matches!(
            run("fn compute() => let width = 2 in let height = 3 in width * height; compute();"),
            Ok(Value::Int(6))
        ));
        assert!(matches!(
            run("fn compute() => let (first, second) = (1, 5) in second - first; compute();"),
            Ok(Value::Int(4))
        ));
        assert!(matches!(
            run("fn compute(total) => (let total = total + 1 in total * 10) + total; compute(1);"),
            Ok(Value::Int(21))
        ));
    }

    #[test]
    fn test_a_do_block_rebinds_a_name() {
        let code = "fn compute() => do { let total = 1; let total = total + 1; let total = total * 10; total }; \
                    compute();";
        assert!(matches!(run(code), Ok(Value::Int(20))));
    }

    #[test]
    fn test_redefining_a_name_in_a_later_input_edits_it() {
        let mut repl = Repl::with_prelude(vec![]);
        let mut run = |code: &str| repl.run(code).unwrap();
        run("let base = 10;");
        run("fn addBase(number) => number + base;");
        run("let base = 20;");
        assert!(matches!(run("addBase(1);"), Value::Int(21)));
    }

    #[test]
    fn test_an_inner_binding_reuses_an_outer_name() {
        let parameter = "fn compute(number) => (fn (number) => number * 2)(number + 1) + number; compute(3);";
        assert!(matches!(run(parameter), Ok(Value::Int(11))));
        let arm = "fn compute(number) => do { \
                       let doubled = match Some(number + 1) with | Some(number) => number * 2 | None => 0 end; \
                       doubled + number \
                   }; \
                   compute(3);";
        assert!(matches!(run(arm), Ok(Value::Int(11))));
    }

    #[test]
    fn test_or_pattern_binds_from_the_side_that_matched() {
        let code = "type Shape = Circle(Int) | Square(Int) | Dot; \
                    fn size(shape) => match shape with | Circle(side) | Square(side) => side | Dot => 0 end; \
                    [size(Circle(1)), size(Square(2)), size(Dot)];";
        assert_eq!(run(code).unwrap().to_string(), "[1, 2, 0]");
    }

    #[test]
    fn test_a_clause_after_a_failed_guard_binds_afresh() {
        let code = "fn larger((first, second)) if first > second => first; \
                    fn larger((second, first)) => first; \
                    (larger((1, 2)), larger((3, 1)));";
        assert_eq!(run(code).unwrap().to_string(), "(2, 3)");
    }

    #[test]
    fn test_a_lambda_captures_what_its_call_wrote() {
        let code = "fn build() => do { \
                        let mut count = 1; \
                        let bump = fn () => do { count = count + 10; fn () => count }; \
                        bump()() \
                    }; \
                    build();";
        assert!(matches!(run(code), Ok(Value::Int(11))));
    }

    #[test]
    fn test_let_binding() {
        assert!(matches!(run("let x = 42; x;"), Ok(Value::Int(42))));
    }

    #[test]
    fn test_let_in_a_branch_stays_in_the_branch() {
        let code = "fn pick(flag) => do { let x = 1; if flag then let x = 99 else (); x }; pick(True);";
        assert!(matches!(run(code), Ok(Value::Int(1))));
    }

    #[test]
    fn test_mutable_binding() {
        assert!(matches!(run("let mut x = 1; x = 2; x;"), Ok(Value::Int(2))));
        assert!(matches!(
            run("fn count() => do { let mut total = 1; total = total + 1; total }; count();"),
            Ok(Value::Int(2))
        ));
    }

    #[test]
    fn test_assignment_and_let_give_unit() {
        assert!(matches!(run("let mut x = 1; x = 2;"), Ok(Value::Unit)));
        assert!(matches!(run("do { let x = 5 };"), Ok(Value::Unit)));
    }

    #[test]
    fn test_immutable_assignment_error() {
        assert!(matches!(
            run("let x = 1; x = 2;"),
            Err(Failure::Run(EvalError::ImmutableAssignment { .. }))
        ));
        assert!(matches!(
            run("fn reset(x) => x = 0; reset(1);"),
            Err(Failure::Run(EvalError::ImmutableAssignment { .. }))
        ));
    }

    #[test]
    fn test_a_closure_loses_writes_to_what_it_captured() {
        let code = "fn makeCounter() => do { let mut count = 0; fn () => do { count = count + 1; count } }; \
                    let next = makeCounter(); \
                    [next(), next()];";
        let Ok(Value::List(counts)) = run(code) else {
            panic!("expected a list");
        };
        assert!(matches!(counts.to_vec().as_slice(), [Value::Int(1), Value::Int(1)]));
    }

    #[test]
    fn test_if_expression() {
        assert!(matches!(run("if True then 1 else 2;"), Ok(Value::Int(1))));
        assert!(matches!(run("if False then 1 else 2;"), Ok(Value::Int(2))));
    }

    #[test]
    fn test_function_definition() {
        assert!(matches!(run("fn add(x, y) => x + y; add(2, 3);"), Ok(Value::Int(5))));
    }

    #[test]
    fn test_definitions_in_any_order() {
        assert!(matches!(
            run("let answer = double(21) + base; fn double(n) => n * 2; let base = 1; answer;"),
            Ok(Value::Int(43))
        ));
    }

    #[test]
    fn test_recursive_function() {
        let code = r#"
      fn fact(0) => 1;
      fn fact(n) => n * fact(n - 1);
      fact(5);
    "#;
        assert!(matches!(run(code), Ok(Value::Int(120))));
    }

    #[test]
    fn test_lambda() {
        assert!(matches!(run("(fn (x) => x + 1)(5);"), Ok(Value::Int(6))));
        assert!(matches!(run("let f = fn (x) => x * 2; f(3);"), Ok(Value::Int(6))));
    }

    #[test]
    fn test_a_hole_applies_a_function_in_two_steps() {
        let cases = [
            (
                "fn add(left, right) => left + right; let addFive = add(5, _); addFive(3);",
                8,
            ),
            ("fn add(left, right) => left + right; add(1, _)(2);", 3),
            (
                "fn total(first, second, third) => first + second * third; total(1, _, 3)(2);",
                7,
            ),
            (
                "fn makeAdder(amount) => fn (number) => number + amount; makeAdder(10)(5);",
                15,
            ),
            ("fn five() => 5; five() + 1;", 6),
        ];
        for (code, expected) in cases {
            assert!(
                matches!(run(code), Ok(Value::Int(value)) if value == expected),
                "{code}"
            );
        }
        let rejected = [
            "fn add(left, right) => left + right; let addFive = add(5); addFive(3);",
            "fn add(left, right) => left + right; add(1)(2);",
            "fn makeAdder(amount) => fn (number) => number + amount; makeAdder(10, 5);",
            "fn five() => 5; five + 1;",
        ];
        for code in rejected {
            assert!(matches!(run(code), Err(Failure::Check)), "{code}");
        }
    }

    #[test]
    fn test_constructors_as_functions() {
        assert_eq!(run("map(Some, [1, 2]);").unwrap().to_string(), "[Some(1), Some(2)]");
    }

    #[test]
    fn test_a_constructor_applied_in_two_steps() {
        let code = "type Pair = Pair(Int, String); let half = Pair(1, _); half(\"x\");";
        assert_eq!(run(code).unwrap().to_string(), "Pair(1, x)");
    }

    #[test]
    fn test_list_literal() {
        if let Ok(Value::List(l)) = run("[1, 2, 3];") {
            assert_eq!(l.to_vec().len(), 3);
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_cons_operator() {
        if let Ok(Value::List(l)) = run("[1, ..[2, 3]];") {
            let vec = l.to_vec();
            assert_eq!(vec.len(), 3);
            assert!(matches!(vec[0], Value::Int(1)));
        } else {
            panic!("Expected list");
        }
    }

    #[test]
    fn test_tuple_literal() {
        if let Ok(Value::Tuple(t)) = run("(1, 2, 3);") {
            assert_eq!(t.len(), 3);
        } else {
            panic!("Expected tuple");
        }
    }

    #[test]
    fn test_tuple_index() {
        assert!(matches!(run("(1, 2, 3)[0];"), Ok(Value::Int(1))));
        assert!(matches!(run("(1, 2, 3)[2];"), Ok(Value::Int(3))));
    }

    #[test]
    fn test_match_expression() {
        let code = r#"
      type Maybe<a> = | Nothing | Just(a);
      match Just(42) with
      | Nothing => 0
      | Just(x) => x
      end;
    "#;
        assert!(matches!(run(code), Ok(Value::Int(42))));
    }

    #[test]
    fn test_match_list() {
        let code = r#"
      match [1, 2, 3] with
      | [] => 0
      | [x, ..] => x
      end;
    "#;
        assert!(matches!(run(code), Ok(Value::Int(1))));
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
        assert!(matches!(run(code), Ok(Value::Int(3))));
    }

    #[test]
    fn test_type_definition() {
        let code = r#"
      type Color = | Red | Green | Blue;
      Red;
    "#;
        if let Ok(Value::Variant { ctor, fields }) = run(code) {
            assert_eq!(&*ctor.name, "Red");
            assert!(fields.is_empty());
        } else {
            panic!("Expected constructor");
        }
    }

    #[test]
    fn test_record_type() {
        let code = r#"
      type Point = { x: Int, y: Int };
      Point { y = 20, x = 10 };
    "#;
        let point = run(code).unwrap();
        assert_eq!(point.to_string(), "Point { x: 10, y: 20 }");
    }

    #[test]
    fn test_record_field_access_and_update() {
        let code = r#"
      type Point = { x: Int, y: Int };
      let p = Point { x = 10, y = 20 };
      let moved = { p | y = 5 };
      p.x + moved.y;
    "#;
        assert!(matches!(run(code), Ok(Value::Int(15))));
    }

    #[test]
    fn test_pattern_matching_in_function() {
        let code = r#"
      fn fib(0) => 0;
      fn fib(1) => 1;
      fn fib(n) => fib(n-1) + fib(n-2);
      fib(10);
    "#;
        assert!(matches!(run(code), Ok(Value::Int(55))));
    }

    #[test]
    fn test_guarded_function() {
        let code = r#"
      fn classify(n) if n < 0 => "negative";
      fn classify(n) if n == 0 => "zero";
      fn classify(n) => "positive";
      classify(5);
    "#;
        if let Ok(Value::String(s)) = run(code) {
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
        let described = match run(code) {
            Ok(Value::List(described)) => described.to_vec(),
            other => panic!("expected a list, got {other:?}"),
        };
        let described: Vec<String> = described.iter().map(ToString::to_string).collect();
        assert_eq!(described, ["large", "small", "other", "other"]);
    }

    #[test]
    fn test_panic_and_todo_stop_with_their_message() {
        let panics = [
            ("panic(\"no such case\");", "no such case"),
            (
                "let nothing: Option<Int> = None; unwrap(nothing);",
                "unwrap called on None",
            ),
            (
                "let failed: Result<Int, String> = Err(\"late\"); unwrapOk(failed);",
                "unwrapOk called on Err",
            ),
            (
                "let fine: Result<Int, String> = Ok(1); unwrapErr(fine);",
                "unwrapErr called on Ok",
            ),
            (
                "import Random; let nothing: [Int] = []; Random.choice(nothing);",
                "choice called on an empty list",
            ),
        ];
        for (code, expected) in panics {
            let result = anywhere(Repl::with_prelude(vec!["../lib".into()]).run(code));
            assert!(
                matches!(&result, Err(Failure::Run(EvalError::Panic { message, .. })) if message == expected),
                "{code}: {result:?}"
            );
        }
        let unwritten = run("fn area(side: Int): Int => todo(\"area of a square\"); area(2);");
        assert!(
            matches!(&unwritten, Err(Failure::Run(EvalError::Todo { message, .. })) if message == "area of a square"),
            "{unwritten:?}"
        );
        assert!(matches!(run("unwrap(Some(3)) + unwrapOk(Ok(4));"), Ok(Value::Int(7))));
    }

    #[test]
    fn test_division_by_zero() {
        assert!(matches!(
            run("1 / 0;"),
            Err(Failure::Run(EvalError::DivisionByZero { .. }))
        ));
    }

    #[test]
    fn test_a_value_of_a_redeclared_type_matches_no_pattern() {
        let setup = [
            "type Wrap = Wrap(Int) | Empty;",
            "let empty = Empty;",
            "type Wrap = Wrap(Int);",
            "fn inside(Wrap(inner)) => inner;",
        ];
        for stale in [
            "match empty with | Wrap(inner) => inner end;",
            "inside(empty);",
            "(fn (Wrap(inner)) => inner)(empty);",
            "do { let Wrap(inner) = empty; inner };",
            "let Wrap(inner) = empty;",
        ] {
            let mut repl = Repl::with_prelude(vec![]);
            for input in setup {
                assert!(repl.run(input).is_ok(), "{input}");
            }
            let result = repl.run(stale);
            assert!(
                matches!(result, Err(Failure::Run(EvalError::MatchFailed { .. }))),
                "{stale}: {result:?}"
            );
            assert!(matches!(repl.run("inside(Wrap(3));"), Ok(Value::Int(3))));
        }
    }

    #[test]
    fn test_index_out_of_bounds() {
        assert!(matches!(
            run("[1, 2][5];"),
            Err(Failure::Run(EvalError::IndexOutOfBounds {
                index: 5,
                length: 2,
                ..
            }))
        ));
    }

    #[test]
    fn test_a_let_that_failed_leaves_its_name_undefined() {
        let mut repl = Repl::with_prelude(vec![]);
        assert!(matches!(
            repl.run("let fails = 1 / 0;"),
            Err(Failure::Run(EvalError::DivisionByZero { .. }))
        ));
        assert!(matches!(
            repl.run("fails;"),
            Err(Failure::Run(EvalError::UndefinedVariable { name, .. })) if name == "fails"
        ));
    }

    #[test]
    fn test_ill_typed_programs_never_run() {
        for code in ["undefined_var;", "1 + True;", "fn f(x) => x; f(1, 2);", "42(1);"] {
            assert!(matches!(run(code), Err(Failure::Check)), "{code}");
        }
    }

    #[test]
    fn test_trait_dispatch_int() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    show(42);";
        assert!(matches!(run_without_prelude(code), Ok(Value::String(ref s)) if s == "42"));
    }

    #[test]
    fn test_trait_dispatch_bool() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Bool { fn show(True) => \"true\"; fn show(False) => \"false\"; } \
                    show(True);";
        assert!(matches!(run_without_prelude(code), Ok(Value::String(ref s)) if s == "true"));
    }

    #[test]
    fn test_trait_dispatch_recursive_through_polymorphic_impl() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    type Maybe<a> = | Nothing | Just(a); \
                    impl Show for Maybe<a> where Show<a> { \
                        fn show(Nothing) => \"Nothing\"; \
                        fn show(Just(x)) => \"Just(\" ++ show(x) ++ \")\"; \
                    } \
                    show(Just(Just(42)));";
        assert!(matches!(run_without_prelude(code), Ok(Value::String(ref s)) if s == "Just(Just(42))"));
    }

    #[test]
    fn test_trait_dispatch_through_polymorphic_function() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    fn greet(x) => \"hi \" ++ show(x); \
                    greet(7);";
        assert!(matches!(run_without_prelude(code), Ok(Value::String(ref s)) if s == "hi 7"));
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
        assert!(matches!(run_without_prelude(code), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_default_methods_are_ready_before_any_let_runs() {
        let code = "type Color = Red | Green; \
                    let loud = shout(Red); \
                    trait Shout<a> { fn name(value: a): String; fn shout(value: a): String => name(value) ++ \"!\"; } \
                    impl Shout for Color { fn name(Red) => \"red\"; fn name(Green) => \"green\"; } \
                    loud;";
        assert_eq!(run(code).unwrap().to_string(), "red!");
    }

    #[test]
    fn test_an_impl_on_a_function_type_takes_every_callable_with_its_parameters() {
        let code = "trait Describe<a> { fn describe(value: a): String; } \
                    impl Describe for a -> b { fn describe(function) => \"callable\"; } \
                    impl Describe for (a, b) -> c { fn describe(function) => \"of two\"; } \
                    impl Describe for () -> a { fn describe(function) => \"of none\"; } \
                    type Wrap = Wrap(Int); \
                    fn double(number: Int): Int => number * 2; \
                    fn add(first: Int, second: Int): Int => first + second; \
                    [describe(fn (number: Int) => number + 1), describe(double), describe(add(1, _)), describe(__abs), \
                     describe(add), describe(fn () => 1)];";
        assert_eq!(
            run(code).unwrap().to_string(),
            "[callable, callable, callable, callable, of two, of none]"
        );
    }

    #[test]
    fn test_an_impl_on_an_alias_is_an_impl_on_its_type() {
        let code = "type Meters = Int; \
                    type Names<a> = [a]; \
                    trait Describe<a> { fn describe(value: a): String; } \
                    impl Describe for Meters { fn describe(value) => \"meters {value}\"; } \
                    impl Describe for Names<a> { fn describe(names) => \"names {length(names)}\"; } \
                    let distance: Meters = 5; \
                    [describe(distance), describe(7), describe([\"ada\", \"grace\"])];";
        assert_eq!(run(code).unwrap().to_string(), "[meters 5, meters 7, names 2]");
    }

    #[test]
    fn test_redeclaring_a_type_keeps_the_constructors_it_keeps() {
        let mut repl = Repl::with_prelude(vec![]);
        let mut run = |code: &str| repl.run(code).unwrap().to_string();
        run("type Color = Red | Green;");
        run("let favourite = Red;");
        run("fn isRed(Red) => True; fn isRed(_) => False;");
        run("type Color = Blue | Red;");
        assert_eq!(
            run("(isRed(Red), isRed(favourite), favourite == Red);"),
            "(True, True, True)"
        );
        assert_eq!(run("(isRed(Blue), favourite == Blue);"), "(False, False)");
    }

    #[test]
    fn test_structural_tuple_traits() {
        assert_eq!(run("show((1, \"one\"));").unwrap().to_string(), "(1, one)");
        assert!(matches!(run("eq((1, 2), (1, 2));"), Ok(Value::Bool(true))));
        assert_eq!(run("compare((1, 2), (1, 3));").unwrap().to_string(), "Less");
        assert_eq!(run("compare((1, 2), (1, 2));").unwrap().to_string(), "Equal");
    }

    #[test]
    fn test_tuples_compare_by_an_ordering_the_program_declares() {
        let compare = |tuples: &str| {
            let code = format!(
                "type Ordering = Less | Equal | Greater; \
                 trait Ord<a> {{ fn compare(first: a, second: a): Ordering; }} \
                 impl Ord for Int {{ \
                     fn compare(first, second) => \
                         if first < second then Less else if first > second then Greater else Equal; \
                 }} \
                 compare{tuples};"
            );
            run_without_prelude(&code).unwrap().to_string()
        };
        assert_eq!(compare("((1, 1), (1, 2))"), "Less");
        assert_eq!(compare("((1, 1), (1, 1))"), "Equal");
        assert_eq!(compare("((2, 1), (1, 1))"), "Greater");
    }

    #[test]
    fn test_tco_self_recursion_deep() {
        let code = "fn sumTo(0, acc) => acc; \
                    fn sumTo(n, acc) => sumTo(n - 1, acc + n); \
                    sumTo(1000000, 0);";
        assert!(matches!(run(code), Ok(Value::Int(500000500000))));
    }

    #[test]
    fn test_tco_mutual_recursion_deep() {
        let code = "fn isEven(0) => True; \
                    fn isEven(n) => isOdd(n - 1); \
                    fn isOdd(0) => False; \
                    fn isOdd(n) => isEven(n - 1); \
                    isEven(1000000);";
        assert!(matches!(run(code), Ok(Value::Bool(true))));
    }

    #[test]
    fn test_tco_tail_call_in_match() {
        let code = "fn count(0, acc) => acc; \
                    fn count(n, acc) => match n with | _ => count(n - 1, acc + 1) end; \
                    count(1000000, 0);";
        assert!(matches!(run(code), Ok(Value::Int(1000000))));
    }

    #[test]
    fn test_tco_tail_call_in_if() {
        let code = "fn sumTo(n, acc) => if n == 0 then acc else sumTo(n - 1, acc + n); \
                    sumTo(500000, 0);";
        assert!(matches!(run(code), Ok(Value::Int(125000250000))));
    }

    #[test]
    fn test_the_prelude_keeps_calling_its_own_functions() {
        let mut repl = Repl::with_prelude(vec![]);
        let mut run = |code: &str| repl.run(code).unwrap().to_string();
        run("fn reverse(list) => list;");
        assert_eq!(run("map(fn (number) => number + 1, [1, 2]);"), "[2, 3]");
        run("fn showElems(list) => \"hijacked\";");
        assert_eq!(run("show([1, 2]);"), "[1, 2]");
    }

    #[test]
    fn test_redefining_a_function_changes_its_callers() {
        let mut repl = Repl::with_prelude(vec![]);
        let mut run = |code: &str| repl.run(code).unwrap();
        run("fn step(number) => number + 1;");
        run("fn twice(number) => step(step(number));");
        run("fn step(number) => number * 10;");
        assert!(matches!(run("twice(2);"), Value::Int(200)));
    }

    #[test]
    fn test_a_caller_of_a_function_redefined_with_other_parameters_stops() {
        // (redefinition, what the older caller's `add(number, 1)` fails with)
        let cases = [
            ("fn add(left) => left * 100;", Some(("1 argument", "2"))),
            ("fn add(left) => fn (right) => left * right;", Some(("1 argument", "2"))),
            ("fn add(first, second, third) => first;", Some(("3 arguments", "2"))),
            ("fn add() => 1;", Some(("0 arguments", "2"))),
            ("type Sum = Sum(Int); let add = Sum;", Some(("1 argument", "2"))),
            ("let add = fn (number: Int) => show(number);", Some(("1 argument", "2"))),
            ("let add = fn (number) => number;", Some(("1 argument", "2"))),
            ("fn add(left, right) => left - right;", None),
        ];
        for (redefinition, expected_error) in cases {
            let mut repl = Repl::with_prelude(vec![]);
            repl.run("fn add(left, right) => left + right; fn useAdd(number) => add(number, 1);")
                .unwrap();
            repl.run(redefinition).unwrap();
            let failure = match anywhere(repl.run("useAdd(1);")) {
                Ok(value) => {
                    assert!(matches!(value, Value::Int(0)), "{redefinition}: {value:?}");
                    None
                }
                Err(Failure::Run(EvalError::IllTyped { expected, found, .. })) => Some((expected, found)),
                Err(other) => panic!("{redefinition}: {other:?}"),
            };
            let failure = failure
                .as_ref()
                .map(|(expected, found)| (expected.as_str(), found.as_str()));
            assert_eq!(failure, expected_error, "{redefinition}");
        }
    }

    #[test]
    fn test_a_caller_of_a_function_redefined_with_other_constraints_stops() {
        // (first definition, redefinition, whether the older caller still passes what the new one takes)
        let cases = [
            (
                "fn label(value) => \"plain\";",
                "fn label(value) => show(value);",
                false,
            ),
            (
                "fn label(value) => show(value);",
                "fn label(value) => \"plain\";",
                false,
            ),
            (
                "fn label(value) => show(value);",
                "fn label(value) => show(neq(value, value));",
                false,
            ),
            (
                "fn label(value) => show(value);",
                "let label = fn (value) => \"plain\";",
                false,
            ),
            ("fn label(value) => show(value);", "let label = show;", true),
            (
                "fn label(value) => show(value);",
                "fn label(other) => \"<\" ++ show(other);",
                true,
            ),
            ("fn label(value) => \"plain\";", "fn label(value) => \"other\";", true),
        ];
        let callers = [
            ("fn user(number) => label(number);", "`user`"),
            ("let user = fn (number: Int) => label(number);", "`user`"),
            (
                "let user = fn (value) => fn () => label(value); let run = user(1);",
                "`user`",
            ),
        ];
        for (first, redefinition, still_runs) in cases {
            for (caller, named) in callers {
                let call = if caller.contains("run") { "run();" } else { "user(1);" };
                let mut repl = Repl::with_prelude(vec![]);
                for input in [first, caller, call, redefinition] {
                    repl.run(input).unwrap();
                }
                match anywhere(repl.run(call)) {
                    Ok(_) => assert!(still_runs, "{caller} {redefinition}"),
                    Err(Failure::Run(EvalError::OutdatedUse { name, user, .. })) => {
                        assert!(!still_runs, "{caller} {redefinition}");
                        assert_eq!((name.as_str(), user.as_str()), ("label", named), "{caller}");
                    }
                    Err(other) => panic!("{caller} {redefinition}: {other:?}"),
                }
                repl.run(first).unwrap();
                assert!(repl.run(call).is_ok(), "{caller}: back to {first}");
            }
        }
    }

    #[test]
    fn test_swapped_constraints_of_the_same_trait_stop_an_older_caller() {
        let mut repl = Repl::with_prelude(vec![]);
        repl.run("fn pick(left, right) => show(left); fn user() => pick(1, \"text\");")
            .unwrap();
        repl.run("fn pick(left, right) => show(right);").unwrap();
        assert!(matches!(
            anywhere(repl.run("user();")),
            Err(Failure::Run(EvalError::OutdatedUse { .. }))
        ));
    }

    #[test]
    fn test_a_constrained_let_is_evaluated_with_the_impls_of_each_use() {
        let code = "trait Named<a> { fn named(value: a): String; fn loud(value: a): String => named(value) ++ \"!\"; } \
                    impl Named for Int { fn named(number) => \"int\"; } \
                    impl Named for [a] where Named<a> { fn named(values) => foldl(fn (text, value) => text ++ loud(value), \"\", values); } \
                    let same = loud; \
                    let later = fn (value) => fn (prefix) => prefix ++ named(value); \
                    (same(1), same([1, 2]), later([3])(\"> \"), later(3)(\"> \"));";
        assert_eq!(run(code).unwrap().to_string(), "(int!, int!int!!, > int!, > int)");
        let assigned = "let mut handler = fn (value) => show(value); \
                        let before = handler(1); \
                        handler = fn (number: Int) => \"assigned\"; \
                        (before, handler(2));";
        assert_eq!(run(assigned).unwrap().to_string(), "(1, assigned)");
    }

    #[test]
    fn test_an_assigned_function_runs_with_the_impl_of_the_one_type_its_name_has() {
        let installed = "let mut render = fn (value) => \"none\"; \
                         fn install() => do { render = fn (value) => show(value) ++ \"!\"; }; \
                         let before = render(41); \
                         let unit = install(); \
                         (before, render(42));";
        assert_eq!(run(installed).unwrap().to_string(), "(none, 42!)");
        let alias = "let mut current = show; \
                     let alias = current; \
                     current = fn (value) => \"changed\"; \
                     (alias(1), current(1));";
        assert_eq!(run(alias).unwrap().to_string(), "(1, changed)");
        for rejected in [
            "let mut current = show; (current(1), current(\"a\"));",
            "let mut same = fn (value) => value; same = fn (value) => value + 1; same(\"a\");",
        ] {
            assert!(matches!(run(rejected), Err(Failure::Check)), "{rejected}");
        }
    }

    #[test]
    fn test_a_constrained_let_is_a_function_value_like_any_other() {
        let mut repl = Repl::with_prelude(vec![]);
        let mut run = |code: &str| repl.run(code).unwrap().to_string();
        assert_eq!(run("let held = show;"), "<function>");
        assert_eq!(run("let label = fn (value) => show(value);"), "<function>");
        assert_eq!(run("(held(1), label(\"a\"), map(held, [1, 2]));"), "(1, a, [1, 2])");
        assert_eq!(
            run("fn double(number) => number + number; let twice = do { double };"),
            "<function double>"
        );
    }

    #[test]
    fn test_importing_a_type_brings_its_constructors() {
        let dir = ModuleDir::new(
            "import-type",
            &[("shapes.ivy", "module Shapes;\npub type Shape = | Dot | Blank;\n")],
        );
        let result = Repl::with_prelude(vec![dir.0.clone()])
            .run("from Shapes import Shape;\nmatch Blank with | Dot => 1 | Blank => 2 end;");
        assert!(matches!(result, Ok(Value::Int(2))), "{result:?}");
    }

    #[test]
    fn test_importing_a_public_measure() {
        let dir = ModuleDir::new(
            "import-measure",
            &[("units.ivy", "module Units;\npub measure meter;\n")],
        );
        let result = Repl::with_prelude(vec![dir.0.clone()]).run("from Units import meter;\n1;");
        assert!(matches!(result, Ok(Value::Int(1))), "{result:?}");
    }

    #[test]
    fn test_qualified_constructors_and_records() {
        let dir = ModuleDir::new(
            "qualified",
            &[(
                "geo.ivy",
                "module Geo;\npub type Shape = | Dot(Int) | Square(Int);\npub type Point = { x: Int };\n",
            )],
        );
        let result = Repl::with_prelude(vec![dir.0.clone()]).run(
            "import Geo as Shapes;\nlet point = Shapes.Point { x = 3 };\n\
             match Shapes.Square(point.x) with | Shapes.Dot(side) => side | Shapes.Square(side) => side * side end;",
        );
        assert!(matches!(result, Ok(Value::Int(9))), "{result:?}");
    }

    #[test]
    fn test_a_module_run_error_stops_the_program() {
        let dir = ModuleDir::new(
            "faulty",
            &[(
                "faulty.ivy",
                "module Faulty;\npub let fine = \"fine\";\npub let broken = 1 / 0;\n",
            )],
        );
        let mut repl = Repl::with_prelude(vec![dir.0.clone()]);
        let result = repl.run("import Faulty;\nFaulty.fine;");
        let Err(Failure::Run(EvalError::RaisedIn {
            origin: Origin::Module(module),
            inner,
            called_from: None,
        })) = &result
        else {
            panic!("{result:?}");
        };
        assert_eq!(
            repl.checker.checked().registry.module_name(*module).map(|name| &**name),
            Some("Faulty")
        );
        assert!(matches!(**inner, EvalError::DivisionByZero { .. }), "{inner:?}");
    }

    #[test]
    fn test_an_error_says_where_its_code_was_written_and_which_call_led_there() {
        let dir = ModuleDir::new(
            "origins",
            &[(
                "ratio.ivy",
                "module Ratio;\n\
                     pub fn divide(total: Int, count: Int): Int => total / count;\n\
                     pub fn divider(count: Int) => fn (total) => total / count;\n\
                     pub fn firstOf(items: [Int]): Int => unwrap(head(items));\n\
                     pub type Boxed = Boxed(Int);\n\
                     impl Eq for Boxed { fn eq(Boxed(first), Boxed(second)) => first / 0 == second; }\n\
                     pub fn equalPairs(first, second) => eq((first, 1), (second, 1));\n",
            )],
        );
        // The inputs of one session; the last one fails. `raised` is where, and the text of the call that led there
        type Raised<'s> = Option<(&'s str, &'s str)>;
        let cases: &[(&[&str], Raised)] = &[
            (
                &["let nothing: Option<Int> = None; unwrap(nothing);"],
                Some(("Prelude", "unwrap(nothing)")),
            ),
            (
                &["import Ratio; Ratio.divide(1, 0);"],
                Some(("Ratio", "Ratio.divide(1, 0)")),
            ),
            (
                &["import Ratio; let split = Ratio.divider(0);", "1 + split(10);"],
                Some(("Ratio", "split(10)")),
            ),
            (
                &["import Ratio; let empty: [Int] = []; Ratio.firstOf(empty);"],
                Some(("Prelude", "Ratio.firstOf(empty)")),
            ),
            (
                &["fn half(number: Int): Int => panic(\"odd\");", "half(3);"],
                Some(("input 0", "half(3)")),
            ),
            (
                &["fn first(items: [Int]): Int => unwrap(head(items)); let empty: [Int] = []; first(empty);"],
                Some(("Prelude", "unwrap(head(items))")),
            ),
            (
                &["import Ratio; Ratio.equalPairs(Ratio.Boxed(1), Ratio.Boxed(2));"],
                Some(("Ratio", "Ratio.equalPairs(Ratio.Boxed(1), Ratio.Boxed(2))")),
            ),
            (
                &["let items = [Some(1), None]; map(fn (item) => unwrap(item), items);"],
                Some(("Prelude", "unwrap(item)")),
            ),
            (
                &["let items = [Some(1), None]; map(unwrap, items);"],
                Some(("Prelude", "map(unwrap, items)")),
            ),
            (&["fn tenth(item: Int): Int => 10 / item; map(tenth, [1, 0]);"], None),
            (&["fn tenth(item: Int): Int => 10 / item; tenth(0);"], None),
        ];
        for (inputs, raised) in cases {
            let mut repl = Repl::with_prelude(vec![dir.0.clone()]);
            let results: Vec<_> = inputs.iter().map(|input| repl.run(input)).collect();
            let found = match results.last() {
                Some(Err(Failure::Run(EvalError::RaisedIn {
                    origin,
                    inner: _,
                    called_from: Some(CallSite { origin: caller, span }),
                }))) => {
                    let Origin::Input(caller) = *caller else {
                        panic!("{inputs:?}: called from {caller:?}");
                    };
                    let origin = match *origin {
                        Origin::Module(module) => repl
                            .checker
                            .checked()
                            .registry
                            .module_name(module)
                            .map(ToString::to_string),
                        Origin::Input(input) => Some(format!("input {input}")),
                    };
                    Some((
                        origin.unwrap_or_default(),
                        &inputs[caller as usize][span.start..span.end],
                    ))
                }
                Some(Err(Failure::Run(EvalError::DivisionByZero { .. }))) => None,
                other => panic!("{inputs:?}: {other:?}"),
            };
            let found = found.as_ref().map(|(origin, call)| (origin.as_str(), *call));
            assert_eq!(found, *raised, "{inputs:?}");
        }
    }

    #[test]
    fn test_a_module_failing_in_its_own_code_names_no_call() {
        let dir = ModuleDir::new(
            "own-top-level",
            &[(
                "tenths.ivy",
                "module Tenths;\npub let broken = map(fn (item) => 10 / item, [1, 0]);\n",
            )],
        );
        let result = Repl::with_prelude(vec![dir.0.clone()]).run("import Tenths;");
        assert!(
            matches!(
                &result,
                Err(Failure::Run(EvalError::RaisedIn {
                    origin: Origin::Module(_),
                    inner,
                    called_from: None,
                })) if matches!(**inner, EvalError::DivisionByZero { .. })
            ),
            "{result:?}"
        );
    }

    #[test]
    fn test_a_module_that_failed_is_left_half_loaded() {
        let dir = ModuleDir::new(
            "half-loaded",
            &[(
                "faulty.ivy",
                "module Faulty;\npub let fine = \"fine\";\npub let broken = 1 / 0;\npub let after = 3;\n\
                 pub fn readAfter() => after;\n",
            )],
        );
        let mut repl = Repl::with_prelude(vec![dir.0.clone()]);
        assert!(matches!(
            repl.run("import Faulty;"),
            Err(Failure::Run(EvalError::RaisedIn { .. }))
        ));
        assert!(matches!(repl.run("1 + 1;"), Ok(Value::Int(2))));
        assert!(matches!(repl.run("import Faulty;\n2 + 2;"), Ok(Value::Int(4))));
        assert_eq!(repl.run("Faulty.fine;").unwrap().to_string(), "fine");
        for (code, unset) in [("Faulty.after;", "Faulty.after"), ("Faulty.readAfter();", "after")] {
            let result = anywhere(repl.run(code));
            assert!(
                matches!(
                    &result,
                    Err(Failure::Run(EvalError::ModuleFailed { name, module, .. }))
                        if name == unset && module == "Faulty"
                ),
                "{result:?}"
            );
        }
    }

    #[test]
    fn test_a_failed_import_leaves_nothing_to_run_in_a_later_input() {
        let dir = ModuleDir::new(
            "unreached",
            &[
                (
                    "faulty.ivy",
                    "module Faulty;\npub let fine = 1;\npub let broken = 1 / 0;\n",
                ),
                (
                    "importer.ivy",
                    "module Importer;\nimport Faulty;\npub let early = Faulty.fine;\npub let late = Faulty.broken;\n",
                ),
                ("bystander.ivy", "module Bystander;\npub let ready = 1;\n"),
            ],
        );
        let mut repl = Repl::with_prelude(vec![dir.0.clone()]);
        let result = repl.run("import Importer;\nimport Bystander;");
        assert!(
            matches!(
                &result,
                Err(Failure::Run(EvalError::RaisedIn { inner, .. }))
                    if matches!(**inner, EvalError::DivisionByZero { .. })
            ),
            "{result:?}"
        );
        assert!(matches!(repl.run("1 + 1;"), Ok(Value::Int(2))));
        assert_eq!(repl.run("import Faulty;\nFaulty.fine;").unwrap().to_string(), "1");
        for code in [
            "Faulty.broken;",
            "Importer.early;",
            "Importer.late;",
            "Bystander.ready;",
        ] {
            let result = repl.run(code);
            assert!(
                matches!(
                    &result,
                    Err(Failure::Run(EvalError::ModuleFailed { name, module, .. }))
                        if name == code.trim_end_matches(';') && module == "Faulty"
                ),
                "{code}: {result:?}"
            );
        }
    }

    #[test]
    fn test_a_mutable_let_of_a_module_is_read_live() {
        let dir = ModuleDir::new(
            "counter",
            &[(
                "counter.ivy",
                "module Counter;\npub let mut hits = 0;\npub fn bump() => do { hits = hits + 1; hits };\n",
            )],
        );
        let result = Repl::with_prelude(vec![dir.0.clone()])
            .run("import Counter;\nlet first = Counter.bump();\nlet second = Counter.bump();\n(first, second, Counter.hits);");
        assert_eq!(result.unwrap().to_string(), "(1, 2, 2)");
    }

    #[test]
    fn test_utf8_string_length_and_substring() {
        assert!(matches!(
            run_without_prelude("__strLength(\"café\");"),
            Ok(Value::Int(4))
        ));
        assert!(matches!(
            run_without_prelude("__strSubstring(\"café\", 3, 4);"),
            Ok(Value::String(s)) if s == "é"
        ));
        assert!(matches!(
            run_without_prelude("__strSubstring(\"🦀abc\", 0, 1);"),
            Ok(Value::String(s)) if s == "🦀"
        ));
        assert!(matches!(
            run_without_prelude("__strSubstring(\"abc\", -1, 2);"),
            Ok(Value::String(s)) if s.is_empty()
        ));
    }

    #[test]
    fn test_random_empty_range_returns_error() {
        assert!(matches!(
            run_without_prelude("__random(10, 5);"),
            Err(Failure::Run(EvalError::ValueError { .. }))
        ));
    }
}
