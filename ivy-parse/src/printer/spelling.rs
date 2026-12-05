use super::doc::{concat, text, Doc};
use super::separated;

pub(super) const ARM_ARROW: &str = "=>";

/// Between a field name and its value in record literals, updates and patterns
pub(super) const FIELD_VALUE: &str = " = ";

/// Includes the space before the operand
pub(super) const NOT: &str = "not ";

pub(super) fn bool_literal(value: bool) -> &'static str {
    if value {
        "True"
    } else {
        "False"
    }
}

/// A list built from leading elements and a tail; `None` for a pattern's `..` that matches any tail
pub(super) fn cons(heads: Vec<Doc>, tail: Option<Doc>) -> Doc {
    let rest = concat([text(".."), tail.unwrap_or_else(|| concat([]))]);
    let items = heads.into_iter().chain([rest]).collect();
    concat([text("["), separated(items, &text(", ")), text("]")])
}

pub(super) fn guard(condition: Doc) -> Doc {
    concat([text("if "), condition, text(" =>")])
}
