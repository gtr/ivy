/**
 * @file a statically typed functional programming language with hindley-milner type inference
 * @author Dibri Nsofor
 * @license BSD 3-Clause
 */

/// <reference types="tree-sitter-cli/dsl" />
// @ts-check

/**
 * One or more `rule`s separated by `sep`.
 *
 * @param {RuleOrLiteral} rule
 * @param {RuleOrLiteral} sep
 */
function sepBy1(rule, sep) {
  return seq(rule, repeat(seq(sep, rule)));
}

/**
 * One or more `rule`s separated by commas.
 *
 * @param {RuleOrLiteral} rule
 */
function commaSep1(rule) {
  return sepBy1(rule, ",");
}

/**
 * Zero or more `rule`s separated by commas.
 *
 * @param {RuleOrLiteral} rule
 */
function commaSep(rule) {
  return optional(commaSep1(rule));
}

/**
 * `left op right`, shown in the tree as a `binary_expression`.
 *
 * Every rule that extends an expression to the right gets `EXTEND`
 * precedence. Ivy's parser is greedy: inside `do { … }`, where semicolons are
 * optional, `a - b` is one subtraction, not `a` followed by `-b`.
 *
 * @param {RuleOrLiteral} left
 * @param {RuleOrLiteral} operator
 * @param {RuleOrLiteral} right
 */
function binary(left, operator, right) {
  return prec(EXTEND, seq(field("left", left), field("operator", operator), field("right", right)));
}

const EXTEND = 1;

export default grammar({
  name: "ivy",

  word: ($) => $._name,

  extras: ($) => [/\s/, $.line_comment, $.block_comment],

  // Lexed by src/scanner.c. The order must match `enum TokenType` there.
  externals: ($) => [$.block_comment, $._interpolation_start, $._error_sentinel],

  conflicts: ($) => [
    // `M.T` is a qualified name, `M.f` is a field access on `M`; the token
    // after the `.` decides.
    [$._qual_name, $.qualified_name],
  ],

  rules: {
    // ------------------------------------------------------------------
    // Program and declarations
    // ------------------------------------------------------------------

    // program = { decl } EOF ;
    source_file: ($) => repeat($._declaration),

    _declaration: ($) =>
      choice(
        $.module_declaration,
        $.import_declaration,
        $.type_declaration,
        $.newtype_declaration,
        $.trait_declaration,
        $.impl_declaration,
        $.function_declaration,
        $.function_signature,
        $.let_declaration,
        $.let_signature,
        $.measure_declaration,
        $.expression_statement,
      ),

    visibility: (_) => "pub",

    // A top-level expression. At the top level, `let` and `fn` always start a
    // declaration, so the expression can't be a let expression or a lambda.
    expression_statement: ($) =>
      seq(choice($.if_expression, $.match_expression, $.do_block, $._assign_level), ";"),

    // "pub" is accepted but ignored before module, import and impl.
    module_declaration: ($) =>
      seq(optional($.visibility), "module", field("name", $.type_identifier), ";"),

    import_declaration: ($) =>
      seq(
        optional($.visibility),
        choice(
          seq("import", field("path", $.module_path), optional(seq("as", field("alias", $._any_name)))),
          seq(
            "from",
            field("path", $.module_path),
            "import",
            choice(alias("*", $.wildcard_import), commaSep1(field("item", $._any_name))),
          ),
        ),
        ";",
      ),

    module_path: ($) => sepBy1($._any_name, "."),

    // name = Ident | TypeIdent ;
    _any_name: ($) => choice($.identifier, $.type_identifier),

    type_declaration: ($) =>
      seq(
        optional($.visibility),
        "type",
        field("name", $.type_identifier),
        optional(field("parameters", $.type_parameters)),
        "=",
        field("body", choice($.sum_type, $.record_type, $._type)),
        ";",
      ),

    type_parameters: ($) => seq("<", commaSep1($._any_name), ">"),

    // The parser reads the body as a sum type only if it starts with "|", or
    // with a constructor followed by "(" or "|". So `type T = Foo;` is an
    // alias, and a single nullary constructor needs `type T = | Foo;`.
    sum_type: ($) =>
      choice(
        seq("|", sepBy1($.variant, "|")),
        seq(alias($._variant_with_fields, $.variant), repeat(seq("|", $.variant))),
        seq(alias($._variant_bare, $.variant), repeat1(seq("|", $.variant))),
      ),

    variant: ($) => choice($._variant_bare, $._variant_with_fields),

    _variant_bare: ($) => field("name", $.type_identifier),

    _variant_with_fields: ($) =>
      seq(field("name", $.type_identifier), "(", commaSep1(field("field", $._type)), ")"),

    record_type: ($) =>
      seq("{", optional(seq(commaSep1($.field_declaration), optional(","))), "}"),

    field_declaration: ($) => seq(field("name", $.identifier), ":", field("type", $._type)),

    // newtype N<params> = T; is sugar for type N<params> = | N(T);
    newtype_declaration: ($) =>
      seq(
        optional($.visibility),
        "newtype",
        field("name", $.type_identifier),
        optional(field("parameters", $.type_parameters)),
        "=",
        field("type", $._type),
        ";",
      ),

    trait_declaration: ($) =>
      seq(
        optional($.visibility),
        "trait",
        field("name", $.type_identifier),
        "<",
        commaSep1(field("parameter", $.identifier)),
        ">",
        "{",
        repeat($._trait_item),
        "}",
      ),

    _trait_item: ($) => choice($.trait_method, $.trait_signature),

    // fn name(params) [: T] ( ";" | fn_rhs ";" )
    trait_method: ($) =>
      seq(
        "fn",
        field("name", $.identifier),
        field("parameters", $.parameters),
        optional(seq(":", field("return_type", $._type))),
        optional($._function_body),
        ";",
      ),

    // fn name : T ;   (trait signatures use ":", top-level ones use "::")
    trait_signature: ($) => seq("fn", field("name", $.identifier), ":", field("type", $._type), ";"),

    impl_declaration: ($) =>
      seq(
        optional($.visibility),
        "impl",
        field("trait", $.type_identifier),
        "for",
        field("type", $._type),
        optional($.where_clause),
        "{",
        repeat(alias($._impl_method, $.function_declaration)),
        "}",
      ),

    where_clause: ($) => seq("where", commaSep1($.constraint)),

    constraint: ($) => seq(field("trait", $.type_identifier), "<", field("type", $._type), ">"),

    _impl_method: ($) => seq("fn", field("name", $.identifier), $._function_tail, ";"),

    // A function with several clauses is written as repeated declarations
    // with the same name; each clause is its own node.
    function_declaration: ($) =>
      seq(optional($.visibility), "fn", field("name", $.identifier), $._function_tail, ";"),

    function_signature: ($) =>
      seq(optional($.visibility), "fn", field("name", $.identifier), "::", field("type", $._type), ";"),

    _function_tail: ($) =>
      seq(
        field("parameters", $.parameters),
        optional(seq(":", field("return_type", $._type))),
        $._function_body,
      ),

    // fn_rhs = "=>" expr | "if" expr "=>" expr ;   (at most one guard)
    _function_body: ($) =>
      choice(seq("=>", field("body", $._expression)), seq(field("guard", $.guard), "=>", field("body", $._expression))),

    guard: ($) => seq("if", $._expression),

    parameters: ($) => seq("(", commaSep($.parameter), ")"),

    parameter: ($) => seq(field("pattern", $._pattern), optional(seq(":", field("type", $._type)))),

    let_declaration: ($) =>
      seq(
        optional($.visibility),
        "let",
        optional($.mutable),
        field("pattern", $._pattern),
        optional(seq(":", field("type", $._type))),
        "=",
        field("value", $._expression),
        ";",
      ),

    // let name :: T;
    let_signature: ($) =>
      seq(
        optional($.visibility),
        "let",
        optional($.mutable),
        field("name", $.identifier),
        "::",
        field("type", $._type),
        ";",
      ),

    mutable: (_) => "mut",

    measure_declaration: ($) => seq(optional($.visibility), "measure", field("name", $.identifier), ";"),

    // ------------------------------------------------------------------
    // Types
    // ------------------------------------------------------------------

    _type: ($) => choice($.function_type, $._type_app),

    // The parameters come before one `->`: `A -> C`, `(A, B) -> C`, `() -> C`.
    // A parenthesized parameter list is the same node as a unit, a
    // parenthesized type or a tuple. A function as the result takes
    // parentheses: `A -> (B -> C)`.
    function_type: ($) => seq(field("parameters", $._type_app), "->", field("result", $._type_app)),

    // Type arguments are allowed only after a named type, not a type variable.
    _type_app: ($) => choice($.generic_type, $._type_atom),

    generic_type: ($) => seq(field("name", $._qual_name), "<", commaSep1(field("argument", $._type)), ">"),

    _type_atom: ($) =>
      choice(
        $.unit_type,
        $.parenthesized_type,
        $.tuple_type,
        $.list_type,
        $._qual_name,
        alias($.identifier, $.type_variable),
      ),

    unit_type: (_) => seq("(", ")"),

    parenthesized_type: ($) => seq("(", $._type, ")"),

    tuple_type: ($) => seq("(", $._type, ",", commaSep1($._type), ")"),

    list_type: ($) => seq("[", field("element", $._type), "]"),

    // qual_name = TypeIdent [ "." TypeIdent ] ;   (one level of qualification)
    _qual_name: ($) => choice($.type_identifier, $.qualified_name),

    qualified_name: ($) => seq(field("module", $.type_identifier), ".", field("name", $.type_identifier)),

    // ------------------------------------------------------------------
    // Expressions
    // ------------------------------------------------------------------

    // The block forms (let, if, match, fn, do) exist only at the top expr
    // level. To use one as an operand, wrap it in parentheses.
    _expression: ($) =>
      choice(
        $.let_expression,
        $.if_expression,
        $.match_expression,
        $.lambda_expression,
        $.do_block,
        $._assign_level,
      ),

    // `let x = a in b`; a nested `let` takes the nearest `in`.
    let_expression: ($) =>
      prec.right(
        seq(
          "let",
          optional($.mutable),
          field("pattern", $._pattern),
          optional(seq(":", field("type", $._type))),
          "=",
          field("value", $._expression),
          optional(seq("in", field("body", $._expression))),
        ),
      ),

    if_expression: ($) =>
      seq(
        "if",
        field("condition", $._expression),
        "then",
        field("consequence", $._expression),
        "else",
        field("alternative", $._expression),
      ),

    match_expression: ($) =>
      seq("match", field("value", $._expression), "with", repeat($.match_arm), "end"),

    match_arm: ($) =>
      seq(
        "|",
        field("pattern", $._pattern),
        optional(field("guard", $.guard)),
        "=>",
        field("body", $._expression),
      ),

    lambda_expression: ($) =>
      seq(
        "fn",
        field("parameters", $.parameters),
        optional(seq(":", field("return_type", $._type))),
        "=>",
        field("body", $._expression),
      ),

    // Semicolons between the expressions are optional.
    do_block: ($) => seq("do", "{", repeat(seq($._expression, optional(";"))), "}"),

    // Operator levels, loosest to tightest binding.

    // assign = or_expr [ "=" expr ] ;   (right)
    _assign_level: ($) => choice($.assignment_expression, $._or_level),

    assignment_expression: ($) => seq(field("target", $._or_level), "=", field("value", $._expression)),

    // Each level is `next_level | level_binary`. The binary forms are hidden
    // rules so they can all show up in the tree as `binary_expression`.

    // or_expr = and_expr { "or" and_expr } ;   (left)
    _or_level: ($) => choice($._and_level, alias($._or_binary, $.binary_expression)),
    _or_binary: ($) => binary($._or_level, "or", $._and_level),

    // and_expr = not_expr { "and" not_expr } ;   (left)
    _and_level: ($) => choice($._not_level, alias($._and_binary, $.binary_expression)),
    _and_binary: ($) => binary($._and_level, "and", $._not_level),

    // not binds looser than ==, so `not a == b` is `not (a == b)`
    _not_level: ($) => choice($.not_expression, $._eq_level),

    not_expression: ($) => seq("not", field("operand", $._not_level)),

    // eq_expr = cmp_expr [ ( "==" | "!=" ) cmp_expr ] ;   (non-associative)
    _eq_level: ($) => choice($._cmp_level, alias($._eq_binary, $.binary_expression)),
    _eq_binary: ($) => binary($._cmp_level, choice("==", "!="), $._cmp_level),

    // cmp_expr = pipe_expr [ ( "<" | "<=" | ">" | ">=" ) pipe_expr ] ;   (non-associative)
    _cmp_level: ($) => choice($._pipe_level, alias($._cmp_binary, $.binary_expression)),
    _cmp_binary: ($) => binary($._pipe_level, choice("<", "<=", ">", ">="), $._pipe_level),

    // pipe_expr = concat { "|>" concat } ;   (left; a |> f is f(a))
    _pipe_level: ($) => choice($._concat_level, alias($._pipe_binary, $.binary_expression)),
    _pipe_binary: ($) => binary($._pipe_level, "|>", $._concat_level),

    // concat = add [ "++" concat ] ;   (right)
    _concat_level: ($) => choice($._add_level, alias($._concat_binary, $.binary_expression)),
    _concat_binary: ($) => binary($._add_level, "++", $._concat_level),

    // add = mul { ( "+" | "-" ) mul } ;   (left)
    _add_level: ($) => choice($._mul_level, alias($._add_binary, $.binary_expression)),
    _add_binary: ($) => binary($._add_level, choice("+", "-"), $._mul_level),

    // mul = unary { ( "*" | "/" | "%" ) unary } ;   (left)
    _mul_level: ($) => choice($._unary_level, alias($._mul_binary, $.binary_expression)),
    _mul_binary: ($) => binary($._mul_level, choice("*", "/", "%"), $._unary_level),

    // unary = "-" unary | postfix ;
    _unary_level: ($) => choice($.negation_expression, $._postfix_level),

    negation_expression: ($) => seq("-", field("operand", $._unary_level)),

    // postfix = primary { call | field | "?" | index } ;
    _postfix_level: ($) =>
      choice($.call_expression, $.field_expression, $.try_expression, $.index_expression, $._primary),

    call_expression: ($) => prec(EXTEND, seq(field("function", $._postfix_level), field("arguments", $.arguments))),

    arguments: ($) => seq("(", commaSep(choice($._expression, $.hole)), ")"),

    // A call with a hole is a function of the missing argument.
    hole: (_) => "_",

    field_expression: ($) => seq(field("value", $._postfix_level), ".", field("field", $.identifier)),

    try_expression: ($) => seq(field("value", $._postfix_level), "?"),

    index_expression: ($) =>
      prec(EXTEND, seq(field("value", $._postfix_level), "[", field("index", $._expression), "]")),

    _primary: ($) =>
      choice(
        $.integer,
        $.float,
        $.char,
        $.string,
        $.boolean,
        $.identifier,
        $._qual_name,
        $.record_expression,
        $.unit,
        $.parenthesized_expression,
        $.tuple_expression,
        $.list_expression,
        $.record_update_expression,
      ),

    record_expression: ($) =>
      prec(
        EXTEND,
        seq(
          field("name", $._qual_name),
          "{",
          optional(seq(commaSep1($.field_initializer), optional(","))),
          "}",
        ),
      ),

    field_initializer: ($) => seq(field("name", $.identifier), "=", field("value", $._expression)),

    unit: (_) => seq("(", ")"),

    parenthesized_expression: ($) => seq("(", $._expression, ")"),

    tuple_expression: ($) => seq("(", $._expression, ",", commaSep1($._expression), ")"),

    // [a, b, ..rest] is cons
    list_expression: ($) =>
      seq(
        "[",
        optional(
          seq(commaSep1(field("element", $._expression)), optional(seq(",", "..", field("rest", $._expression)))),
        ),
        "]",
      ),

    // { base | f = e, ... }   (no trailing comma)
    record_update_expression: ($) =>
      seq("{", field("base", $._expression), "|", commaSep1($.field_initializer), "}"),

    // ------------------------------------------------------------------
    // Patterns
    // ------------------------------------------------------------------

    // pattern = pat_atom [ "|" pattern ] ;   (or-pattern, right)
    _pattern: ($) => choice($.or_pattern, $._pattern_atom),

    or_pattern: ($) => seq(field("left", $._pattern_atom), "|", field("right", $._pattern)),

    _pattern_atom: ($) =>
      choice(
        $.wildcard,
        $.integer,
        $.float,
        $.char,
        alias($._plain_string, $.string),
        $.boolean,
        $.identifier,
        $._qual_name,
        $.constructor_pattern,
        $.record_pattern,
        $.unit,
        $.parenthesized_pattern,
        $.tuple_pattern,
        $.list_pattern,
      ),

    wildcard: (_) => "_",

    constructor_pattern: ($) => seq(field("name", $._qual_name), "(", commaSep($._pattern), ")"),

    record_pattern: ($) =>
      seq(field("name", $._qual_name), "{", optional(seq(commaSep1($.field_pattern), optional(","))), "}"),

    // A bare field name binds a variable of the same name.
    field_pattern: ($) => seq(field("name", $.identifier), optional(seq("=", field("pattern", $._pattern)))),

    parenthesized_pattern: ($) => seq("(", $._pattern, ")"),

    tuple_pattern: ($) => seq("(", $._pattern, ",", commaSep1($._pattern), ")"),

    // List elements are pattern atoms, so [A | B] is not an or-pattern.
    list_pattern: ($) =>
      seq(
        "[",
        optional(
          seq(
            commaSep1(field("element", $._pattern_atom)),
            optional(seq(",", "..", optional(field("rest", $.identifier)))),
          ),
        ),
        "]",
      ),

    // ------------------------------------------------------------------
    // Lexical structure
    // ------------------------------------------------------------------

    // A trailing "!" is part of the name only if it isn't the start of "!=".
    // The lexer prefers the longer "!=" token, so `count!=0` compares.
    identifier: ($) => seq($._name, optional(token.immediate("!"))),

    // ident_start = "_" | non-uppercase alphabetic ; a lone "_" is the wildcard
    _name: (_) => /[_\p{Ll}\p{Lm}\p{Lo}\p{Lt}][_\p{L}\p{N}]*/,

    // first char uppercase
    type_identifier: (_) => /\p{Lu}[_\p{L}\p{N}]*/,

    // True and False lex like type names, but always parse as booleans.
    boolean: (_) => choice("True", "False"),

    // no sign, hex, exponent or "_" separators
    integer: (_) => /\d+/,

    float: (_) => /\d+\.\d+/,

    char: (_) => token(seq("'", choice(/[^\\]/, /\\[nrt\\"'{}0]/), "'")),

    // single line; "{" opens an interpolation hole
    string: ($) =>
      seq('"', repeat(choice($.string_content, $.escape_sequence, $.interpolation)), token.immediate('"')),

    // Patterns can't use interpolated strings.
    _plain_string: ($) => seq('"', repeat(choice($.string_content, $.escape_sequence)), token.immediate('"')),

    interpolation: ($) => seq(alias($._interpolation_start, "{"), $._expression, "}"),

    string_content: (_) => token.immediate(prec(1, /[^"\\{\n]+/)),

    escape_sequence: (_) => token.immediate(/\\[nrt\\"'{}0]/),

    line_comment: (_) => token(seq("--", /.*/)),

    // block_comment is an external token: `{- … -}`, nesting.
  },
});
