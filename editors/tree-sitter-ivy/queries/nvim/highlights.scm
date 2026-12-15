; Neovim highlight query for Ivy.
; Mirrors ../highlights.scm (Helix) with two differences: Neovim capture
; names, and the opposite ordering. In Neovim the LAST matching pattern wins,
; so general patterns come first and specific ones after them.

(identifier) @variable

; Operators and punctuation
["+" "-" "*" "/" "%" "==" "!=" "<" "<=" ">" ">=" "++" "|>" "=" "->" "=>" "::" ".." "|" "?"] @operator
["(" ")" "[" "]" "{" "}"] @punctuation.bracket
["," ";" ":" "."] @punctuation.delimiter

; Keywords
["let" "for" "where" "measure" "do" "in" "end"] @keyword
["type" "newtype" "trait" "impl"] @keyword.type
["if" "then" "else" "match" "with"] @keyword.conditional
["import" "from" "as" "module"] @keyword.import
"fn" @keyword.function
["and" "or" "not"] @keyword.operator
(visibility) @keyword.modifier
(mutable) @keyword.modifier

; Functions and fields
(function_declaration name: (identifier) @function)
(function_signature name: (identifier) @function)
(let_signature name: (identifier) @function)
(trait_method name: (identifier) @function.method)
(trait_signature name: (identifier) @function.method)
(field_expression field: (identifier) @variable.member)
(field_initializer name: (identifier) @variable.member)
(field_declaration name: (identifier) @variable.member)
(field_pattern name: (identifier) @variable.member)
(parameter pattern: (identifier) @variable.parameter)
(wildcard) @character.special
(hole) @character.special

; Types and constructors
(type_identifier) @type
(type_variable) @type
(module_path) @module
(qualified_name module: (type_identifier) @module)
(variant name: (type_identifier) @constructor)
(constructor_pattern name: (type_identifier) @constructor)

; Function calls
; Pipe targets: xs |> reverse, xs |> map(f)
(binary_expression operator: "|>" right: (identifier) @function.call)
(binary_expression operator: "|>" right: (call_expression function: (identifier) @function.call))
; Constructor applications: Some(x), M.Ok(x)
(call_expression function: (type_identifier) @constructor)
(call_expression function: (qualified_name name: (type_identifier) @constructor))
; Method-style calls: x.show()
(call_expression function: (field_expression field: (identifier) @function.method.call))
; Module-qualified calls: List.map(f, xs)
(call_expression
  function: (field_expression
    value: (type_identifier) @module
    field: (identifier) @function.call))
; Plain calls: f(x)
(call_expression function: (identifier) @function.call)
; Effectful calls: readFile!(path)
(call_expression function: (identifier "!") @function.macro)

; Comments and literals
(boolean) @boolean
(float) @number.float
(integer) @number
(char) @character
(string) @string
(interpolation ["{" "}"] @punctuation.special)
(escape_sequence) @string.escape
(line_comment) @comment
(block_comment) @comment
