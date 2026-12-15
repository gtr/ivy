; Comments and literals
(line_comment) @comment.line
(block_comment) @comment.block
(escape_sequence) @constant.character.escape
(interpolation ["{" "}"] @punctuation.special)
(string) @string
(char) @constant.character
(integer) @constant.numeric.integer
(float) @constant.numeric.float
(boolean) @constant.builtin.boolean

; Function calls
; Helix uses the first pattern that matches, so these come before the
; general type and identifier patterns below.

; Effectful calls: readFile!(path)
(call_expression function: (identifier "!") @function.special)
; Plain calls: f(x)
(call_expression function: (identifier) @function)
; Module-qualified calls: List.map(f, xs)
(call_expression
  function: (field_expression
    value: (type_identifier) @namespace
    field: (identifier) @function))
; Method-style calls: x.show()
(call_expression function: (field_expression field: (identifier) @function.method))
; Constructor applications: Some(x), M.Ok(x)
(call_expression function: (type_identifier) @constructor)
(call_expression function: (qualified_name name: (type_identifier) @constructor))
; Pipe targets: xs |> reverse, xs |> map(f)
(binary_expression operator: "|>" right: (identifier) @function)
(binary_expression operator: "|>" right: (call_expression function: (identifier) @function))

; Types and constructors
(variant name: (type_identifier) @constructor)
(constructor_pattern name: (type_identifier) @constructor)
(qualified_name module: (type_identifier) @namespace)
(module_path) @namespace
(type_variable) @type.parameter
(type_identifier) @type

; Functions and fields
(function_declaration name: (identifier) @function)
(function_signature name: (identifier) @function)
(let_signature name: (identifier) @function)
(trait_method name: (identifier) @function.method)
(trait_signature name: (identifier) @function.method)
(field_expression field: (identifier) @variable.other.member)
(field_initializer name: (identifier) @variable.other.member)
(field_declaration name: (identifier) @variable.other.member)
(field_pattern name: (identifier) @variable.other.member)
(parameter pattern: (identifier) @variable.parameter)
(wildcard) @variable.builtin
(hole) @variable.builtin

; Keywords
["if" "then" "else" "match" "with" "end"] @keyword.control.conditional
["import" "from" "as" "module"] @keyword.control.import
"fn" @keyword.function
["let" "type" "newtype" "trait" "impl" "for" "where" "measure" "do" "in"] @keyword
["and" "or" "not"] @keyword.operator
(visibility) @keyword
(mutable) @keyword.storage.modifier

; Operators and punctuation
["+" "-" "*" "/" "%" "==" "!=" "<" "<=" ">" ">=" "++" "|>" "=" "->" "=>" "::" ".." "|" "?"] @operator
["(" ")" "[" "]" "{" "}"] @punctuation.bracket
["," ";" ":" "."] @punctuation.delimiter

(identifier) @variable
