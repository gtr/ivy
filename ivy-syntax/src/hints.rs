pub const OR_OPERATOR: &str = "ivy spells logical or as `or`: `a or b`";
pub const LIST_HEADS: &str = "write the rest of a list after `..`: `[first, ..rest]`";
pub const LIST_REST: &str = "after `..` comes a name for the rest, or nothing: `[first, ..rest]` or `[first, ..]`";
pub const VALUE_ARROW: &str = "`->` is only for types; values take `=>`: `| Some(value) => value`";
pub const FIELD_VALUE: &str = "a record field takes `=`: `Point { x = 1 }`";
pub const BOOL_CONSTRUCTORS: &str = "`True` and `False` are the booleans; no other constructor can use those names";
pub const NOT: &str = "ivy spells negation as `not`: `not done`";
pub const NOT_PRECEDENCE: &str =
    "`not` binds looser than comparisons and arithmetic, and tighter than `and` and `or`; wrap it: `done == (not ready)`";
pub const GUARD: &str = "a guard is written with `if`, one per clause: `fn sign(number) if number > 0 => 1;`";
pub const INTERPOLATED_PATTERN: &str =
    "an interpolated string can't be a pattern. bind a name instead and compare it in a guard";
pub const QUESTION_IN_NAME: &str = "names can't contain `?`; a predicate starts with `is`: `isEmpty(list)`";
pub const HOLE: &str =
    "`_` is a hole: it stands for one whole argument of a call, as in `add(1, _)`. anywhere else, write a lambda";
pub const CURRIED_TYPE: &str = "a function type lists its parameters before one `->`: `(a, b) -> c`. a function that \
                                returns a function takes parentheses: `a -> (b -> c)`";
pub const UNCALLED: &str = "a function of no arguments is a value until it is called: write `()` after it";
pub const FUNCTION_RESULT: &str = "a function takes all its arguments at once: `(a, b) -> c` takes two, and \
                                   `a -> (b -> c)` takes one and returns a function";
pub const NO_PARAMETERS: &str =
    "`() -> c` takes no arguments: it is written `fn () => ...` and called with `()`. a function of a unit value is `(()) -> c`";
pub const ADD_STRINGS: &str = "`+` works on numbers. to join strings, use `++`";
pub const CONCAT: &str = "`++` joins two strings or two lists. use `show` to turn a value into a string";
pub const NO_RETURN: &str = "ivy has no `return`; a function's value is its body";

pub fn unexpected_char(ch: char) -> Option<&'static str> {
    match ch {
        '&' => Some("ivy spells logical and as `and`: `a and b`"),
        _ => None,
    }
}

pub fn keyword_as_name(keyword: &str) -> String {
    format!("`{keyword}` is a keyword, so it can't be used as a name")
}

pub fn foreign_name(name: &str) -> Option<&'static str> {
    match name {
        "null" | "nil" => {
            Some("ivy has no null. for a value that might be missing, use an Option: `Some(x)` or `None`")
        }
        "true" | "false" => Some("booleans are `True` and `False`"),
        "len" => Some("the length of a list is `length(xs)`"),
        "toString" | "to_string" => Some("turn a value into a string with `show(x)`, or put it in a string as \"{x}\""),
        "puts" | "printf" => Some("print a line with `println(x)`"),
        _ => None,
    }
}

pub fn import_module(name: &str, module: &str) -> String {
    format!("`{name}` is in the {module} module: add `import {module};` and call `{module}.{name}`")
}

pub fn module_member(module: &str, member: &str, suggestion: Option<&str>) -> String {
    match suggestion {
        Some(name) => format!("did you mean `{module}.{name}`?"),
        None => format!("check the spelling, or whether `{member}` is marked `pub` in {module}"),
    }
}

pub fn missing_prelude(path: &str) -> String {
    format!("warning: no prelude at {path}; set IVY_LIB to the standard library folder, or pass --no-prelude")
}
