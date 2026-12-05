use super::doc::{concat, text, Doc};

pub(super) const ARM_ARROW: &str = "->";

/// Between a field name and its value in record literals, updates and patterns
pub(super) const FIELD_VALUE: &str = ": ";

/// Includes any space before the operand
pub(super) const NOT: &str = "!";

pub(super) fn bool_literal(value: bool) -> &'static str {
    if value {
        "true"
    } else {
        "false"
    }
}

pub(super) fn cons(heads: Vec<Doc>, tail: Doc) -> Doc {
    heads.into_iter().rev().fold(tail, |tail, head| {
        concat([text("["), head, text(" | "), tail, text("]")])
    })
}

pub(super) fn guard(condition: Doc) -> Doc {
    concat([text("| "), condition, text(" =>")])
}
