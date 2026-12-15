use std::collections::HashSet;
use std::fs;
use std::path::Path;
use std::thread;

use proptest::collection::vec;
use proptest::prelude::*;
use similar_asserts::assert_eq;

use ivy_syntax::decl::{Decl, FnBody, FnDecl, GuardedExpr, TypeBody, Variant};
use ivy_syntax::{
    Arg, BinOp, Expr, FieldInit, FieldPattern, Ident, Literal, MatchArm, Param, Pattern, Program, QualifiedName,
    RecordField, Span, Spanned, TypeExpr, UnaryOp,
};

use super::{format, print};
use crate::parser::{parse_keeping_surface, Parsed};

/// The parse of `source` with every span blanked out, plus its comments and the surface forms the parser rewrote
fn shape(source: &str) -> String {
    let parsed = parse_keeping_surface(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
    let mut sugar: Vec<_> = parsed.sugar.iter().map(|(_, sugar)| format!("{sugar:?}")).collect();
    sugar.sort();
    let comments: Vec<_> = parsed
        .comments
        .iter()
        .map(|span| source[span.start..span.end].trim_end())
        .collect();
    format!(
        "{}\n{sugar:?}\n{comments:#?}",
        without_spans(&format!("{:?}", parsed.program))
    )
}

pub(crate) fn without_spans(debug: &str) -> String {
    let mut out = String::new();
    let mut rest = debug;
    while let Some(start) = rest.find("Span { start: ") {
        out.push_str(&rest[..start]);
        let end = start + rest[start..].find('}').unwrap() + 1;
        rest = &rest[end..];
    }
    out + rest
}

/// The formatted `source`, after checking it means the same and is already canonical
fn round_trip(source: &str) -> String {
    let formatted = format(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
    assert_eq!(shape(&formatted), shape(source));
    assert_eq!(format(&formatted).unwrap(), formatted);
    formatted
}

fn assert_formats(input: &str, expected: &str) {
    assert_eq!(round_trip(input), expected);
}

#[test]
fn canonical_source_is_unchanged() {
    let source = r#"{- a block comment
   {- nested -} still the comment -}
from String import chars, Thing;
import Map as M;
from Prelude import *;
let only = "{x}";
pub newtype Meters = Float;
let limit :: Int;
trait Show<a> {
    fn name: String;
}
type Handler = (Int -> Int) -> [Option<Int>];
impl Eq for Unit {}
type T =
    | A

    | B;
let m = match x with
    | A => 1

    | B => 2
end;
fn first([(A | B), ..rest]) => rest;
fn either((A | B) | C) => - -1;
fn rec(Point { x, y = 0 }) => Point { x = x, y = 1.0 };
fn upd(p) => { p | x = 2, y = 'q' };
fn chars() => ['\'', '\\', '\n', '{'];
fn get(x) => x[0].field;
let xs =
    -- explain
    [1, 2];
let e = match x with end;
let x = [1, 2 {- c -}];
fn p(x: (Int, Int) {- c -}) => x;
fn positive(n) if n > 0 => True;
fn pair([_, ..]) => False;
fn skip([first, second, ..rest]) => [first, ..rest];
let flip = not ready and done;
let differs = (not a) == b;
let negated = not (a == b);
let sign = match number with
    | value if value > 0 => 1
    | _ => 0
end;
fn classify(temperature) if temperature > 30
    and temperature < 100
    and temperature != 50
    and temperature != 60
    and temperature != 70 => "hot";
fn sign(number) -- positive numbers only
    if number > 0 => 1;
let size = match value with
    | Some(number)
        -- a guard after a comment
        if number > 0 => number
    | _ => 0
end;
-- at the end
"#;
    assert_formats(source, source);
}

#[test]
fn source_is_made_canonical() {
    assert_formats(
        r#"module   Demo;
-- two blank lines below collapse to one


fn f(x)=>x+1;  -- trailing
let xs = [1, -- first
  2,
  {- inline -} 3];
fn h(x) => match x with
| A => 1 -- one
-- before B
| B => 2
end;
let escaped = "\{new\}";
type Shape = | Circle(Float) | Rect(Float, Float);
type Point<a> = { x: a, y: a, };
impl Show for Pair<a, b> where Show<a>, Show<b> { fn show(Pair(x, y)) => "pair"; }
fn sign(x) => if x > 0 then 1 else if x < 0 then -1 else 0;
fn run() => do { let mut n = 1; n = n + 1; println(n) };
let s = a ++ -- c
  b;
type T = | A(Int {- in variant -}) | B;
type P = { x: Int } {- after the braces -};
fn g() => x {- before the semicolon -};
fn f(x, -- c
  y) => a;
let s = "a{x {- c -}}b";
let t = "n {match x with | A => 1 | B => 2 end} m";
let y = do { a {- c -} };
let w = match y with | A => 1 {- c -} end;
let wide = {- é
éééééééééééééééééééé -} f(argument, argument, argument, argument, argument, argument, argument);
let point = Point {
  x = 1, y = 2 };
let flat = Point { x = 1, y = 2 };
let xs = [
  1, 2, 3];
let call = f(
  a, b);
let moved = { p |
  x = 1 };
type Pair = {
  left: Int, right: Int };
let hug = f(
  a, fn (x) => x);
let t = (
  1, 2);
type Coin = Heads | Tails;
type Wrapper = Wrapper(Int);
type Unit = Only;
type Lone = | Only;
"#,
        r#"module Demo;
-- two blank lines below collapse to one

fn f(x) => x + 1; -- trailing
let xs = [
    1, -- first
    2,
    {- inline -}
    3
];
fn h(x) => match x with
    | A => 1 -- one
    -- before B
    | B => 2
end;
let escaped = "\{new}";
type Shape = Circle(Float) | Rect(Float, Float);
type Point<a> = { x: a, y: a };
impl Show for Pair<a, b> where Show<a>, Show<b> {
    fn show(Pair(x, y)) => "pair";
}
fn sign(x) =>
    if x > 0 then 1
    else if x < 0 then -1
    else 0;
fn run() => do {
    let mut n = 1;
    n = n + 1;
    println(n)
};
let s =
    a
        ++ -- c
        b;
type T =
    | A(Int) {- in variant -}
    | B;
type P = { x: Int }; {- after the braces -}
fn g() => x; {- before the semicolon -}
fn f(
    x, -- c
    y
) => a;
let s = "a{x {- c -} }b";
let t =
    "n {match x with
        | A => 1
        | B => 2
    end} m";
let y = do {
    a {- c -}
};
let w = match y with
    | A => 1 {- c -}
end;
let wide = {- é
éééééééééééééééééééé -}
    f(argument, argument, argument, argument, argument, argument, argument);
let point = Point {
    x = 1,
    y = 2
};
let flat = Point { x = 1, y = 2 };
let xs = [
    1,
    2,
    3
];
let call = f(
    a,
    b
);
let moved = { p |
    x = 1
};
type Pair = {
    left: Int,
    right: Int
};
let hug = f(
    a,
    fn (x) => x
);
let t = (
    1,
    2
);
type Coin = Heads | Tails;
type Wrapper = Wrapper(Int);
type Unit = Only;
type Lone = | Only;
"#,
    );
}

#[test]
fn pipes_keep_their_stages() {
    assert_formats(
        r#"let total = numbers|>filter(isEven)|>sum;
let shown = 1 + 2 |> double == 6;
let staged = (point |> (fn (value) => value.x)) |> record.field |> Module.function |> (compose(first, second));
"#,
        r#"let total = numbers |> filter(isEven) |> sum;
let shown = 1 + 2 |> double == 6;
let staged = (point |> (fn (value) => value.x)) |> record.field |> Module.function |> (compose(first, second));
"#,
    );
}

#[test]
fn holes_stay_arguments() {
    assert_formats(
        r#"let increment = add( 1,_ );
let halves = numbers |> map(divide(_,2)) |> filter(isEven(_));
let wrapped = Pair(_, {- the rest -} 0);
"#,
        r#"let increment = add(1, _);
let halves = numbers |> map(divide(_, 2)) |> filter(isEven(_));
let wrapped = Pair(_, {- the rest -} 0);
"#,
    );
}

#[test]
fn function_types_list_their_parameters() {
    let cases: [(&str, &[&str], &str); 9] = [
        ("a -> b", &["a"], "b"),
        ("(a) -> b", &["a"], "b"),
        ("(a, b) -> c", &["a", "b"], "c"),
        ("() -> c", &[], "c"),
        ("(()) -> c", &["()"], "c"),
        ("((a, b)) -> c", &["(a, b)"], "c"),
        ("a -> (b -> c)", &["a"], "b -> c"),
        ("(a -> b) -> c", &["a -> b"], "c"),
        (
            "((a, b) -> c, [a]) -> Option<(b, c)>",
            &["(a, b) -> c", "[a]"],
            "Option<(b, c)>",
        ),
    ];
    for (source, expected_params, expected_result) in cases {
        let parsed = crate::parse_type(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
        let TypeExpr::Function { params, result } = &parsed.node else {
            panic!("{source} is not a function type: {parsed:?}");
        };
        let params: Vec<_> = params.iter().map(super::type_text).collect();
        assert_eq!(params, expected_params, "{source}");
        assert_eq!(super::type_text(result), expected_result, "{source}");
        let printed = super::type_text(&parsed);
        let reparsed = crate::parse_type(&printed).unwrap_or_else(|e| panic!("{e}\n{printed}"));
        assert_eq!(
            without_spans(&format!("{reparsed:?}")),
            without_spans(&format!("{parsed:?}")),
            "{source} printed as {printed}"
        );
    }
    for (source, expected) in [
        ("(a, b)", "(a, b)"),
        ("(a)", "a"),
        ("()", "()"),
        ("[(a, b) -> c]", "[(a, b) -> c]"),
    ] {
        let parsed = crate::parse_type(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
        assert!(!matches!(parsed.node, TypeExpr::Function { .. }), "{source}");
        assert_eq!(super::type_text(&parsed), expected);
    }
    assert_formats(
        "fn fold :: ( (b,a)->b, b, [a] )->b;\nlet twice: (a->a)->(a->a) = again;\nlet start: ( )->Int = now;\n",
        "fn fold :: ((b, a) -> b, b, [a]) -> b;\nlet twice: (a -> a) -> (a -> a) = again;\nlet start: () -> Int = now;\n",
    );
}

#[test]
fn long_lines_break() {
    assert_formats(
        r#"fn keyword(characters: [Char], expectedWord: String, value: Json): Option<Parsed<Json>> => match matchKeyword(characters, expectedWord) with | Some(rest) => ok(value, rest) | None => None end;
fn elements(characters: [Char]): Option<Parsed<Json>> => andThen(parseValue(characters), fn (parsed) => match parsed.rest with | [] => None | _ => Some(parsed) end);
fn totals(orders) => orders |> filter(fn (order) => order.paid and order.shipped) |> map(fn (order) => order.amount * order.quantity) |> sum;
fn describe(shape: Shape, label: String, verbose: Bool): String => "{label}: " ++ describeShape(shape, verbose) ++ " (area " ++ show(area(shape)) ++ ")";
let origin = Point { x = 0.0, y = 0.0, label = "the origin of the coordinate system", visible = True, weight = 1, tags = ["center", "zero"] };
"#,
        r#"fn keyword(characters: [Char], expectedWord: String, value: Json): Option<Parsed<Json>> =>
    match matchKeyword(characters, expectedWord) with
        | Some(rest) => ok(value, rest)
        | None => None
    end;
fn elements(characters: [Char]): Option<Parsed<Json>> =>
    andThen(parseValue(characters), fn (parsed) => match parsed.rest with
        | [] => None
        | _ => Some(parsed)
    end);
fn totals(orders) =>
    orders
        |> filter(fn (order) => order.paid and order.shipped)
        |> map(fn (order) => order.amount * order.quantity)
        |> sum;
fn describe(shape: Shape, label: String, verbose: Bool): String =>
    "{label}: " ++ describeShape(shape, verbose) ++ " (area " ++ show(area(shape)) ++ ")";
let origin = Point {
    x = 0.0,
    y = 0.0,
    label = "the origin of the coordinate system",
    visible = True,
    weight = 1,
    tags = ["center", "zero"]
};
"#,
    );
}

#[test]
fn every_library_and_example_file_round_trips() {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("..");
    let mut checked = 0;
    for dir in ["lib", "examples"] {
        for entry in fs::read_dir(root.join(dir)).unwrap() {
            let path = entry.unwrap().path();
            if path.extension().is_none_or(|extension| extension != "ivy") {
                continue;
            }
            round_trip(&fs::read_to_string(&path).unwrap());
            checked += 1;
        }
    }
    assert!(checked >= 9, "found only {checked} files");
}

#[test]
fn deep_nesting() {
    // The parser alone overflows the 2 MiB test-thread stack at this depth
    thread::Builder::new()
        .stack_size(8 * 1024 * 1024)
        .spawn(|| {
            let depth = 60;
            let lists = format!("let x = {}1{};", "[".repeat(depth), "]".repeat(depth));
            let parens = format!("let x = {}1{};", "(".repeat(depth), ")".repeat(depth));
            let mut matches = String::from("1");
            for _ in 0..depth {
                matches = format!("match x with | A => {matches} | _ => fn (y) => if y then 0 else 1 end");
            }
            let matches = format!("let x = {matches};");
            let results = format!("let x: {}a{} = y;", "a -> (".repeat(depth), ")".repeat(depth));
            let parameters = format!("let x: {}a{} = y;", "(a, ".repeat(depth), ") -> a".repeat(depth));
            for source in [lists, parens, matches, results, parameters] {
                round_trip(&source);
            }
        })
        .unwrap()
        .join()
        .unwrap();
}

fn spanned<T>(node: T) -> Spanned<T> {
    Spanned::new(node, Span::default())
}

fn ident(name: &&str) -> Ident {
    Ident::new(*name, Span::default())
}

fn value_name() -> impl Strategy<Value = Ident> + Clone {
    prop::sample::select(&["a", "xs", "total", "item_2"][..]).prop_map(|name| ident(&name))
}

fn type_name() -> impl Strategy<Value = Ident> + Clone {
    prop::sample::select(&["Some", "None", "Point", "T"][..]).prop_map(|name| ident(&name))
}

fn qualified_name() -> impl Strategy<Value = QualifiedName> + Clone {
    (prop::option::of(type_name()), type_name()).prop_map(|(module, name)| QualifiedName { module, name })
}

fn literal() -> impl Strategy<Value = Literal> + Clone {
    prop_oneof![
        (0..i64::MAX).prop_map(Literal::Int),
        any::<f64>()
            .prop_filter("the parser reads no signs or special values", |x| x.is_finite()
                && x.is_sign_positive())
            .prop_map(Literal::Float),
        any::<String>().prop_map(Literal::String),
        any::<char>().prop_map(Literal::Char),
        any::<bool>().prop_map(Literal::Bool),
        Just(Literal::Unit),
    ]
}

fn type_expr() -> impl Strategy<Value = Spanned<TypeExpr>> + Clone {
    let leaf = prop_oneof![
        qualified_name().prop_map(TypeExpr::Named),
        value_name().prop_map(TypeExpr::Var),
        Just(TypeExpr::Unit),
    ];
    leaf.prop_map(spanned).prop_recursive(3, 16, 3, |inner| {
        prop_oneof![
            (vec(inner.clone(), 0..3), inner.clone()).prop_map(|(params, result)| TypeExpr::Function {
                params,
                result: Box::new(result),
            }),
            (qualified_name(), vec(inner.clone(), 1..3)).prop_map(|(base, args)| TypeExpr::Apply { base, args }),
            vec(inner.clone(), 2..4).prop_map(|elements| TypeExpr::Tuple { elements }),
            inner.prop_map(|element| TypeExpr::List {
                element: Box::new(element)
            }),
        ]
        .prop_map(spanned)
    })
}

fn pattern() -> impl Strategy<Value = Spanned<Pattern>> + Clone {
    let leaf = prop_oneof![
        Just(Pattern::Wildcard),
        literal().prop_map(Pattern::Lit),
        value_name().prop_map(Pattern::Var),
        qualified_name().prop_map(|name| Pattern::Constructor { name, args: Vec::new() }),
    ];
    leaf.prop_map(spanned).prop_recursive(3, 24, 3, |inner| {
        let field = (value_name(), prop::option::of(inner.clone()))
            .prop_map(|(name, pattern)| FieldPattern::new(name, pattern, Span::default()));
        prop_oneof![
            (qualified_name(), vec(inner.clone(), 1..3)).prop_map(|(name, args)| Pattern::Constructor { name, args }),
            vec(inner.clone(), 2..4).prop_map(|elements| Pattern::Tuple { elements }),
            vec(inner.clone(), 0..3).prop_map(|elements| Pattern::List { elements }),
            (vec(inner.clone(), 1..3), prop::option::of(value_name())).prop_map(|(heads, rest)| {
                let tail = spanned(rest.map_or(Pattern::Wildcard, Pattern::Var));
                let cons = heads.into_iter().rev().fold(tail, |tail, head| {
                    spanned(Pattern::Cons {
                        head: Box::new(head),
                        tail: Box::new(tail),
                    })
                });
                cons.node
            }),
            (qualified_name(), vec(field, 0..3)).prop_map(|(name, fields)| Pattern::Record { name, fields }),
            (inner.clone(), inner).prop_map(|(left, right)| Pattern::Or {
                left: Box::new(left),
                right: Box::new(right),
            }),
        ]
        .prop_map(spanned)
    })
}

/// Whether `expr` needs no parentheses in any position
fn is_atomic(expr: &Expr) -> bool {
    match expr {
        Expr::Binary { op, .. } => op.node == BinOp::Cons,
        Expr::Lit(_)
        | Expr::Var(_)
        | Expr::Call { .. }
        | Expr::Field { .. }
        | Expr::Index { .. }
        | Expr::Try { .. }
        | Expr::Paren { .. }
        | Expr::Tuple { .. }
        | Expr::List { .. }
        | Expr::Record { .. }
        | Expr::RecordUpdate { .. } => true,
        _ => false,
    }
}

/// `expr` wrapped in parentheses where the parser needs them, as a parsed program would have them
fn parenthesized(expr: Spanned<Expr>, fits: impl Fn(&Expr) -> bool) -> Spanned<Expr> {
    if fits(&expr.node) {
        expr
    } else {
        spanned(Expr::Paren { inner: Box::new(expr) })
    }
}

fn binary(left: Spanned<Expr>, op: BinOp, right: Spanned<Expr>) -> Expr {
    let level = super::precedence(op);
    let associative = !matches!(level, super::Precedence::Equality | super::Precedence::Comparison);
    let operand = |own_side: bool| {
        move |expr: &Expr| match expr {
            Expr::Binary { op: inner, .. } if inner.node != BinOp::Cons => {
                let inner = super::precedence(inner.node);
                inner as u8 > level as u8 || (inner == level && associative && own_side)
            }
            Expr::Unary { op: unary, .. } => {
                unary.node == UnaryOp::Neg || matches!(level, super::Precedence::Or | super::Precedence::And)
            }
            expr => is_atomic(expr),
        }
    };
    let right_associative = op == BinOp::Concat;
    Expr::Binary {
        left: Box::new(parenthesized(left, operand(!right_associative))),
        op: spanned(op),
        right: Box::new(parenthesized(right, operand(right_associative))),
    }
}

fn params() -> impl Strategy<Value = Vec<Param>> + Clone {
    let param =
        (pattern(), prop::option::of(type_expr())).prop_map(|(pattern, ty)| Param::new(pattern, ty, Span::default()));
    vec(param, 0..3)
}

fn expr() -> impl Strategy<Value = Spanned<Expr>> {
    let leaf = prop_oneof![
        literal().prop_map(Expr::Lit),
        value_name().prop_map(Expr::Var),
        type_name().prop_map(Expr::Var),
    ];
    leaf.prop_map(spanned).prop_recursive(4, 48, 4, |inner| {
        let ops = {
            use BinOp::*;
            prop::sample::select(&[Add, Sub, Mul, Div, Mod, Eq, Ne, Lt, Le, Gt, Ge, And, Or, Concat][..])
        };
        let field =
            (value_name(), inner.clone()).prop_map(|(name, value)| FieldInit::new(name, value, Span::default()));
        let statement = prop_oneof![
            inner.clone(),
            (pattern(), prop::option::of(type_expr()), inner.clone()).prop_map(|(pattern, ty, value)| spanned(
                Expr::Let {
                    is_mut: false,
                    pattern: Box::new(pattern),
                    ty: ty.map(Box::new),
                    value: Box::new(value),
                }
            )),
            (value_name(), inner.clone()).prop_map(|(target, value)| spanned(Expr::Assign {
                target: Box::new(spanned(Expr::Var(target))),
                value: Box::new(value),
            })),
        ];
        let arm = (pattern(), prop::option::of(inner.clone()), inner.clone())
            .prop_map(|(pattern, guard, body)| MatchArm::new(pattern, guard, body, Span::default()));
        prop_oneof![
            (inner.clone(), ops, inner.clone()).prop_map(|(left, op, right)| binary(left, op, right)),
            (inner.clone(), inner.clone()).prop_map(|(head, tail)| Expr::Binary {
                left: Box::new(head),
                op: spanned(BinOp::Cons),
                right: Box::new(tail),
            }),
            (prop::sample::select(&[UnaryOp::Neg, UnaryOp::Not][..]), inner.clone()).prop_map(|(op, operand)| {
                Expr::Unary {
                    op: spanned(op),
                    operand: Box::new(parenthesized(operand, |expr| match expr {
                        Expr::Unary { op: inner, .. } => op == UnaryOp::Not || inner.node == UnaryOp::Neg,
                        Expr::Binary { op: inner, .. } if op == UnaryOp::Not && inner.node != BinOp::Cons => !matches!(
                            super::precedence(inner.node),
                            super::Precedence::Or | super::Precedence::And
                        ),
                        expr => is_atomic(expr),
                    })),
                }
            }),
            (inner.clone(), inner.clone(), inner.clone()).prop_map(|(condition, then_branch, else_branch)| Expr::If {
                condition: Box::new(condition),
                then_branch: Box::new(then_branch),
                else_branch: Box::new(else_branch),
            }),
            (inner.clone(), vec(arm, 0..3)).prop_map(|(scrutinee, arms)| Expr::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            }),
            (params(), prop::option::of(type_expr()), inner.clone()).prop_map(|(params, return_ty, body)| {
                Expr::Lambda {
                    params,
                    return_ty: return_ty.map(Box::new),
                    body: Box::new(body),
                }
            }),
            (inner.clone(), vec(prop::option::weighted(0.9, inner.clone()), 0..3)).prop_map(|(callee, args)| {
                Expr::Call {
                    callee: Box::new(parenthesized(callee, is_atomic)),
                    args: args
                        .into_iter()
                        .map(|arg| arg.map_or_else(|| Arg::Hole(Span::default()), Arg::Expr))
                        .collect(),
                }
            }),
            (inner.clone(), inner.clone()).prop_map(|(input, stage)| {
                let operand = |expr: &Expr| match expr {
                    Expr::Binary { op, .. } => super::precedence(op.node) as u8 >= super::Precedence::Concat as u8,
                    Expr::Unary { op, .. } => op.node == UnaryOp::Neg,
                    expr => is_atomic(expr),
                };
                Expr::Pipe {
                    input: Box::new(parenthesized(input, |expr| {
                        matches!(expr, Expr::Pipe { .. }) || operand(expr)
                    })),
                    stage: Box::new(parenthesized(stage, operand)),
                }
            }),
            (inner.clone(), value_name()).prop_map(|(object, field)| Expr::Field {
                object: Box::new(parenthesized(object, is_atomic)),
                field,
            }),
            (inner.clone(), inner.clone()).prop_map(|(object, index)| Expr::Index {
                object: Box::new(parenthesized(object, is_atomic)),
                index: Box::new(index),
            }),
            inner.clone().prop_map(|inner| Expr::Try {
                inner: Box::new(parenthesized(inner, is_atomic)),
            }),
            vec(statement, 0..4).prop_map(|body| Expr::Do { body }),
            vec(inner.clone(), 2..4).prop_map(|elements| Expr::Tuple { elements }),
            vec(inner.clone(), 0..4).prop_map(|elements| Expr::List { elements }),
            (qualified_name(), vec(field.clone(), 0..3)).prop_map(|(name, fields)| Expr::Record { name, fields }),
            (inner.clone(), vec(field, 1..3)).prop_map(|(base, updates)| Expr::RecordUpdate {
                base: Box::new(base),
                updates,
            }),
            inner.prop_map(|inner| Expr::Paren { inner: Box::new(inner) }),
        ]
        .prop_map(spanned)
    })
}

fn decl() -> impl Strategy<Value = Spanned<Decl>> {
    let body = prop_oneof![
        expr().prop_map(FnBody::Expr),
        (expr(), expr()).prop_map(|(guard, body)| FnBody::Guarded(GuardedExpr::new(guard, body, Span::default()))),
    ];
    let variant =
        (type_name(), vec(type_expr(), 0..3)).prop_map(|(name, fields)| Variant::new(name, fields, Span::default()));
    let record_field = (value_name(), type_expr()).prop_map(|(name, ty)| RecordField::new(name, ty, Span::default()));
    let type_body = prop_oneof![
        vec(variant, 1..4).prop_map(TypeBody::Sum),
        vec(record_field, 0..3).prop_map(TypeBody::Record),
        type_expr().prop_map(TypeBody::Alias),
    ];
    prop_oneof![
        (any::<bool>(), pattern(), prop::option::of(type_expr()), expr()).prop_map(|(is_pub, pattern, ty, value)| {
            Decl::Let {
                is_pub,
                is_mut: false,
                pattern,
                ty,
                value,
            }
        }),
        (
            any::<bool>(),
            value_name(),
            params(),
            prop::option::of(type_expr()),
            body
        )
            .prop_map(|(is_pub, name, params, return_ty, body)| {
                Decl::Fn(FnDecl::new(is_pub, name, params, return_ty, body, Span::default()))
            }),
        (any::<bool>(), type_name(), vec(value_name(), 0..3), type_body).prop_map(|(is_pub, name, params, body)| {
            Decl::Type {
                is_pub,
                name,
                params,
                body,
            }
        }),
    ]
    .prop_map(spanned)
}

proptest! {
    #[test]
    fn printed_programs_parse_back_to_themselves(declarations in vec(decl(), 0..4)) {
        let program = Program::new(declarations, Span::default());
        let expected = without_spans(&format!("{program:?}"));
        let printed = print("", Parsed { program, comments: Vec::new(), sugar: HashSet::new() });
        let reparsed = crate::parse(&printed).unwrap_or_else(|e| panic!("{e}\n{printed}"));
        assert_eq!(without_spans(&format!("{reparsed:?}")), expected, "{}", printed);
        assert_eq!(format(&printed).unwrap(), printed);
    }
}
