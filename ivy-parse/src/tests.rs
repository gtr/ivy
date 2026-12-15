//! Tests for the Ivy parser.

#[cfg(test)]
mod parser_tests {
    use crate::parse;
    use crate::printer::tests::without_spans;
    use ivy_syntax::Decl;

    #[test]
    fn test_parse_integer() {
        assert!(parse("42;").is_ok());
    }

    #[test]
    fn test_parse_float() {
        assert!(parse("3.14;").is_ok());
    }

    #[test]
    fn test_parse_string() {
        assert!(parse(r#""hello";"#).is_ok());
    }

    /// The value of the `let` that `code` declares, without spans
    fn let_value(code: &str) -> String {
        match parse(code).unwrap().declarations.remove(0).node {
            Decl::Let { value, .. } => without_spans(&format!("{:?}", value.node)),
            decl => panic!("expected a let, got {decl:?}"),
        }
    }

    #[test]
    fn test_parse_boolean() {
        similar_asserts::assert_eq!(let_value("let flag = True;"), "Lit(Bool(true))");
    }

    #[test]
    fn test_not_binds_looser_than_comparison() {
        similar_asserts::assert_eq!(
            let_value("let same = not ready == done;"),
            "Unary { op: Spanned { node: Not, span:  }, \
             operand: Spanned { node: Binary { left: Spanned { node: Var(Ident { name: \"ready\", span:  }), \
             span:  }, op: Spanned { node: Eq, span:  }, right: Spanned { node: Var(Ident { name: \"done\", \
             span:  }), span:  } }, span:  } }"
        );
        similar_asserts::assert_eq!(
            let_value("let both = not ready and done;"),
            "Binary { left: Spanned { node: Unary { op: Spanned { node: Not, span:  }, \
             operand: Spanned { node: Var(Ident { name: \"ready\", span:  }), span:  } }, span:  }, \
             op: Spanned { node: And, span:  }, right: Spanned { node: Var(Ident { name: \"done\", span:  }), \
             span:  } }"
        );
    }

    #[test]
    fn test_pipes_chain_to_the_left_between_comparison_and_concatenation() {
        let cases = [
            (
                "let shown = number |> double |> pad(width);",
                "Pipe { input: Spanned { node: Pipe { input: Spanned { node: Var(Ident { name: \"number\", span:  \
                 }), span:  }, stage: Spanned { node: Var(Ident { name: \"double\", span:  }), span:  } }, span:  }, \
                 stage: Spanned { node: Call { callee: Spanned { node: Var(Ident { name: \"pad\", span:  }), span:  \
                 }, args: [Expr(Spanned { node: Var(Ident { name: \"width\", span:  }), span:  })] }, span:  } }",
            ),
            (
                "let size = left ++ right |> length;",
                "Pipe { input: Spanned { node: Binary { left: Spanned { node: Var(Ident { name: \"left\", span:  \
                 }), span:  }, op: Spanned { node: Concat, span:  }, right: Spanned { node: Var(Ident { name: \
                 \"right\", span:  }), span:  } }, span:  }, stage: Spanned { node: Var(Ident { name: \"length\", \
                 span:  }), span:  } }",
            ),
            (
                "let same = count |> double == total;",
                "Binary { left: Spanned { node: Pipe { input: Spanned { node: Var(Ident { name: \"count\", span:  \
                 }), span:  }, stage: Spanned { node: Var(Ident { name: \"double\", span:  }), span:  } }, span:  }, \
                 op: Spanned { node: Eq, span:  }, right: Spanned { node: Var(Ident { name: \"total\", span:  }), \
                 span:  } }",
            ),
        ];
        for (code, expected) in cases {
            similar_asserts::assert_eq!(let_value(code), expected, "{code}");
        }
    }

    #[test]
    fn test_a_lone_underscore_argument_is_a_hole() {
        let cases = [
            (
                "let ends = pick(_, middle, _);",
                "Call { callee: Spanned { node: Var(Ident { name: \"pick\", span:  }), span:  }, args: [Hole(), \
                 Expr(Spanned { node: Var(Ident { name: \"middle\", span:  }), span:  }), Hole()] }",
            ),
            (
                "let inner = pick(first, _, last);",
                "Call { callee: Spanned { node: Var(Ident { name: \"pick\", span:  }), span:  }, args: \
                 [Expr(Spanned { node: Var(Ident { name: \"first\", span:  }), span:  }), Hole(), Expr(Spanned { \
                 node: Var(Ident { name: \"last\", span:  }), span:  })] }",
            ),
        ];
        for (code, expected) in cases {
            similar_asserts::assert_eq!(let_value(code), expected, "{code}");
        }
    }

    #[test]
    fn test_a_trait_signature_needs_a_type_for_each_parameter() {
        let code = "trait Show<a> { fn show(value, width: Int): String; }";
        let value = code.find("value").unwrap();
        assert!(matches!(
            parse(code),
            Err(crate::ParseError::UntypedSignatureParameter { span })
                if (span.start, span.end) == (value, value + "value".len())
        ));
        assert!(parse("trait Show<a> { fn show(value: a, width: Int): String; }").is_ok());
    }

    #[test]
    fn test_parse_binary_expression() {
        assert!(parse("1 + 2;").is_ok());
        assert!(parse("3 * 4;").is_ok());
        assert!(parse("5 - 6;").is_ok());
        assert!(parse("7 / 8;").is_ok());
    }

    #[test]
    fn test_parse_comparison() {
        assert!(parse("1 < 2;").is_ok());
        assert!(parse("1 > 2;").is_ok());
        assert!(parse("1 == 2;").is_ok());
        assert!(parse("1 != 2;").is_ok());
        assert!(parse("1 <= 2;").is_ok());
        assert!(parse("1 >= 2;").is_ok());
    }

    #[test]
    fn test_parse_let() {
        assert!(parse("let x = 42;").is_ok());
        assert!(parse("let mut y = 10;").is_ok());
    }

    #[test]
    fn test_parse_function() {
        assert!(parse("fn add(x, y) => x + y;").is_ok());
        assert!(parse("pub fn double(x) => x * 2;").is_ok());
    }

    #[test]
    fn test_parse_multi_clause_function() {
        let code = r#"
      fn fact(0) => 1;
      fn fact(n) => n * fact(n - 1);
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_guarded_function() {
        let code = r#"
      fn sign(n) if n < 0 => -1;
      fn sign(n) if n == 0 => 0;
      fn sign(n) if n > 0 => 1;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_if_expression() {
        assert!(parse("if True then 1 else 2;").is_ok());
    }

    #[test]
    fn test_parse_match() {
        let code = r#"
      match x with
      | None => 0
      | Some(y) => y
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_list() {
        assert!(parse("[1, 2, 3];").is_ok());
        assert!(parse("[];").is_ok());
    }

    #[test]
    fn test_parse_tuple() {
        assert!(parse("(1, 2);").is_ok());
        assert!(parse("(1, 2, 3);").is_ok());
    }

    #[test]
    fn test_parse_lambda() {
        assert!(parse("let f = fn (x) => x + 1;").is_ok());
        assert!(parse("let add = fn (x, y) => x + y;").is_ok());
        assert!(parse("(fn (x) => x + 1)(5);").is_ok()); // immediately invoked
    }

    #[test]
    fn test_parse_do_block() {
        let code = r#"
      do {
        let x = 1;
        let y = 2;
        x + y
      };
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_type_sum() {
        let code = "type Option<a> = | None | Some(a);";
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_type_record() {
        let code = "type Point = { x: Int, y: Int };";
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_type_alias() {
        assert!(parse("type Latitude = Float;").is_ok());
        assert!(parse("type Env = [(String, Int)];").is_ok());
        assert!(parse("type Pair<a, b> = (a, b);").is_ok());
        assert!(parse("type IntFn = Int -> Int;").is_ok());
    }

    #[test]
    fn test_parse_newtype() {
        assert!(parse("newtype Latitude = Float;").is_ok());
        assert!(parse("newtype Wrapper<a> = a;").is_ok());
        assert!(parse("pub newtype UserId = Int;").is_ok());
    }

    #[test]
    fn test_parse_import() {
        assert!(parse("import Math;").is_ok());
        assert!(parse("import Math as M;").is_ok());
        assert!(parse("from Math import *;").is_ok());
        assert!(parse("from Math import add, sub;").is_ok());
        assert!(parse("import Foo.Bar.Baz;").is_ok());
        assert!(parse("from Foo.Bar import baz;").is_ok());
    }

    #[test]
    fn test_parse_module() {
        assert!(parse("module MyModule;").is_ok());
    }

    #[test]
    fn test_parse_trait() {
        let code = r#"
      trait Show<a> {
        fn show(x: a): String;
      }
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_impl() {
        let code = r#"
      impl Show for Int {
        fn show(n) => "int";
      }
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_cons_pattern() {
        let code = r#"
      match xs with
      | [] => 0
      | [x, ..rest] => x
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_record_pattern() {
        let code = r#"
      match p with
      | Point { x, y } => x + y
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_wildcard_pattern() {
        let code = r#"
      match x with
      | _ => 0
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_error_unclosed_paren() {
        assert!(parse("(1 + 2;").is_err());
    }

    #[test]
    fn test_parse_error_unclosed_bracket() {
        assert!(parse("[1, 2;").is_err());
    }

    #[test]
    fn test_parse_error_unclosed_brace() {
        assert!(parse("do { 1;").is_err());
    }

    #[test]
    fn test_parse_nested_expressions() {
        assert!(parse("((1 + 2) * 3);").is_ok());
        assert!(parse("if if True then True else False then 1 else 2;").is_ok());
    }

    #[test]
    fn test_parse_operator_precedence() {
        assert!(parse("1 + 2 * 3;").is_ok());
        assert!(parse("1 * 2 + 3;").is_ok());
    }

    #[test]
    fn test_parse_unary_operators() {
        assert!(parse("-42;").is_ok());
        assert!(parse("not True;").is_ok());
        assert!(parse("--42;").is_ok());
    }

    #[test]
    fn test_parse_field_access() {
        assert!(parse("point.x;").is_ok());
        assert!(parse("foo.bar.baz;").is_ok());
    }

    #[test]
    fn test_parse_index_access() {
        assert!(parse("list[0];").is_ok());
        assert!(parse("matrix[i][j];").is_ok());
        assert!(parse("(1, 2, 3)[0];").is_ok());
    }

    #[test]
    fn test_parse_function_call() {
        assert!(parse("f();").is_ok());
        assert!(parse("f(1);").is_ok());
        assert!(parse("f(1, 2, 3);").is_ok());
        assert!(parse("f(g(x));").is_ok());
    }

    #[test]
    fn test_parse_cons_operator() {
        assert!(parse("[1, ..[]];").is_ok());
        assert!(parse("[1, 2, ..[]];").is_ok());
    }

    #[test]
    fn test_parse_string_concat() {
        assert!(parse(r#""a" ++ "b";"#).is_ok());
    }

    #[test]
    fn test_parse_list_concat() {
        assert!(parse("[1] ++ [2];").is_ok());
    }

    #[test]
    fn test_parse_type_annotation() {
        assert!(parse("let x: Int = 42;").is_ok());
        assert!(parse("fn add(x: Int, y: Int): Int => x + y;").is_ok());
    }

    #[test]
    fn test_parse_complex_type() {
        assert!(parse("let f: Int -> Int = fn (x) => x;").is_ok());
        assert!(parse("let p: (Int, String) = (1, \"hi\");").is_ok());
    }

    #[test]
    fn test_parse_record_creation() {
        assert!(parse("Point { x = 1, y = 2 };").is_ok());
    }

    #[test]
    fn test_parse_record_update() {
        assert!(parse("{ p | x = 10 };").is_ok());
    }

    #[test]
    fn test_parse_pub_let() {
        assert!(parse("pub let PI = 3.14159;").is_ok());
    }

    #[test]
    fn test_parse_negative_numbers() {
        assert!(parse("-1;").is_ok());
        assert!(parse("-3.14;").is_ok());
    }

    #[test]
    fn test_parse_empty_list_pattern() {
        let code = r#"
      match xs with
      | [] => True
      | _ => False
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_or_pattern() {
        let code = r#"
      match x with
      | 1 | 2 | 3 => "small"
      | _ => "large"
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_constructor_pattern_nested() {
        let code = r#"
      match x with
      | Some(Some(y)) => y
      | _ => 0
      end;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_boolean_operators() {
        assert!(parse("True and False;").is_ok());
        assert!(parse("True or False;").is_ok());
        assert!(parse("not True;").is_ok());
    }

    #[test]
    fn test_parse_parenthesized_expression() {
        assert!(parse("(1);").is_ok());
        assert!(parse("(1 + 2);").is_ok());
        assert!(parse("((1));").is_ok());
    }

    #[test]
    fn test_parse_chained_comparisons() {
        let _result = parse("1 < 2 < 3;");
    }

    #[test]
    fn test_parse_multiline() {
        let code = r#"
      let x = 1;
      let y = 2;
      x + y;
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_comments() {
        let code = r#"
      -- This is a comment
      let x = 42; -- inline comment
    "#;
        assert!(parse(code).is_ok());
    }

    #[test]
    fn test_parse_char_literal() {
        assert!(parse("'a';").is_ok());
        assert!(parse("'\\n';").is_ok());
        assert!(parse("'\\t';").is_ok());
    }

    #[test]
    fn test_parse_escape_sequences() {
        assert!(parse(r#""hello\nworld";"#).is_ok());
        assert!(parse(r#""tab\there";"#).is_ok());
        assert!(parse(r#""quote: \"";"#).is_ok());
    }

    #[test]
    fn test_parse_interpolation() {
        assert!(parse(r#""a {x} b {f(y)}";"#).is_ok());
        assert!(parse(r#""{"inner {x}"}";"#).is_ok());
        assert!(parse(r#""{}";"#).is_err());
        assert!(parse(r#""{x y}";"#).is_err());
        assert!(parse(r#""{x";"#).is_err());
    }

    fn help(code: &str) -> Option<String> {
        use miette::Diagnostic;
        parse(code).err()?.help().map(|help| help.to_string())
    }

    #[test]
    fn test_hints_for_common_mistakes() {
        use ivy_syntax::hints;
        let cases = [
            ("fn f(a: Bool, b: Bool) => a || b;", hints::OR_OPERATOR.to_string()),
            (
                "fn f(a: Bool, b: Bool) => a && b;",
                hints::unexpected_char('&').unwrap().to_string(),
            ),
            ("fn f(Pair(from, to)) => to;", hints::keyword_as_name("from")),
            ("fn f([a, b | rest]) => a;", hints::LIST_HEADS.to_string()),
            ("fn f([first | rest]) => first;", hints::LIST_HEADS.to_string()),
            ("let x = match y with | A -> 1 end;", hints::VALUE_ARROW.to_string()),
            ("let f = fn (x) -> x;", hints::VALUE_ARROW.to_string()),
            ("let x = 1 == not 2;", hints::NOT_PRECEDENCE.to_string()),
            ("let p = Point { x: 1 };", hints::FIELD_VALUE.to_string()),
            ("fn f(Point { x: 0 }) => 0;", hints::FIELD_VALUE.to_string()),
            ("let no = !done;", hints::NOT.to_string()),
            ("fn sign(n) | n > 0 => 1;", hints::GUARD.to_string()),
            ("fn same(value) -> value;", hints::VALUE_ARROW.to_string()),
            ("fn empty?(list) => True;", hints::QUESTION_IN_NAME.to_string()),
            ("let ready? = True;", hints::QUESTION_IN_NAME.to_string()),
            ("fn f([first, ..[second]]) => first;", hints::LIST_REST.to_string()),
            ("fn f([first, .._]) => first;", hints::LIST_REST.to_string()),
            (r#"fn f("hi {name}") => 1;"#, hints::INTERPOLATED_PATTERN.to_string()),
            ("fn f(x) => return x;", hints::NO_RETURN.to_string()),
            ("let add: Int -> Int -> Int = plus;", hints::CURRIED_TYPE.to_string()),
            ("fn nth :: [a] -> Int -> Option<a>;", hints::CURRIED_TYPE.to_string()),
            ("fn apply :: a -> (a, b) -> b;", hints::CURRIED_TYPE.to_string()),
            ("let value = _;", hints::HOLE.to_string()),
            ("let pair = (1, _);", hints::HOLE.to_string()),
            ("let total = add(_ + 1, 2);", hints::HOLE.to_string()),
            ("let total = 1 |> _;", hints::HOLE.to_string()),
        ];
        for (code, expected) in cases {
            assert_eq!(help(code), Some(expected), "{code}");
        }
    }

    #[test]
    fn test_list_pattern_rest_is_a_name() {
        assert!(parse("fn f([first, ..rest]) => rest;").is_ok());
        assert!(parse("fn f([first, ..]) => first;").is_ok());
        assert!(parse("fn f([first, ..[second]]) => first;").is_err());
        assert!(parse("fn f([first, .._]) => first;").is_err());
    }

    #[test]
    fn test_true_and_false_are_names() {
        similar_asserts::assert_eq!(let_value("let flag = false;"), "Var(Ident { name: \"false\", span:  })");
    }

    #[test]
    fn test_parse_effectful_names_and_result_chaining() {
        assert!(parse("fn report!(count) => println!(count);").is_ok());
        assert!(parse("let text = File.readFile!(path)?;").is_ok());
    }

    #[test]
    fn test_parse_measure() {
        assert!(parse("measure meter;").is_ok());
        assert!(parse("pub measure second;").is_ok());
        assert!(parse("measure Meter;").is_err());
    }

    #[test]
    fn test_parse_match_guard() {
        let code = "let size = match value with | Some(number) if number > 0 => number | _ => 0 end;";
        similar_asserts::assert_eq!(
            let_value(code),
            "Match { scrutinee: Spanned { node: Var(Ident { name: \"value\", span:  }), span:  }, \
             arms: [MatchArm { pattern: Spanned { node: Constructor { name: QualifiedName { module: None, \
             name: Ident { name: \"Some\", span:  } }, args: [Spanned { node: Var(Ident { name: \"number\", \
             span:  }), span:  }] }, span:  }, \
             guard: Some(Spanned { node: Binary { left: Spanned { node: Var(Ident { name: \"number\", \
             span:  }), span:  }, op: Spanned { node: Gt, span:  }, right: Spanned { node: Lit(Int(0)), \
             span:  } }, span:  }), body: Spanned { node: Var(Ident { name: \"number\", span:  }), span:  }, \
             span:  }, MatchArm { pattern: Spanned { node: Wildcard, span:  }, guard: None, \
             body: Spanned { node: Lit(Int(0)), span:  }, span:  }] }"
        );
    }

    #[test]
    fn test_parse_deeply_nested_qualified_names() {
        let depth = 60;
        let wrapped = format!("{}side{}", "Geo.Wrap(".repeat(depth), ")".repeat(depth));
        let boxed = format!("{}Int{}", "Geo.Box<".repeat(depth), ">".repeat(depth));
        assert!(parse(&format!("fn unwrap({wrapped}): {boxed} => side;")).is_ok());
        assert!(parse(&format!("let wrapped = {wrapped};")).is_ok());
    }
}

#[cfg(test)]
mod loader_tests {
    use crate::ModuleLoader;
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
