use crate::frame::Frame;
use crate::value::{ListValue, Value};
use ivy_types::ir::{Mutability, Pattern, PatternKind};
use ivy_utils::Literal;

pub fn match_pattern(pattern: &Pattern, value: &Value, mutability: Mutability, frame: &mut Frame) -> bool {
    let mark = frame.len();
    let matched = bind(pattern, value, mutability, frame);
    if !matched {
        frame.truncate(mark);
    }
    matched
}

fn bind(pattern: &Pattern, value: &Value, mutability: Mutability, frame: &mut Frame) -> bool {
    let Pattern { kind, ty: _, span: _ } = pattern;
    match kind {
        PatternKind::Wildcard => true,

        PatternKind::Lit(lit) => literal_matches(lit, value),

        PatternKind::Bind { local, name: _ } => {
            frame.bind(*local, value.clone(), mutability);
            true
        }

        PatternKind::Ctor { ctor: expected, args } => match value {
            Value::Variant { ctor, fields } => {
                ctor.id == *expected
                    && args.len() == fields.len()
                    && args
                        .iter()
                        .zip(fields)
                        .all(|(pattern, field)| bind(pattern, field, mutability, frame))
            }
            _ => false,
        },

        PatternKind::Tuple(elements) => match value {
            Value::Tuple(values) => {
                elements.len() == values.len()
                    && elements
                        .iter()
                        .zip(values)
                        .all(|(pattern, value)| bind(pattern, value, mutability, frame))
            }
            _ => false,
        },

        PatternKind::List(elements) => {
            let Value::List(list) = value else {
                return false;
            };
            let mut current = list.as_ref();
            for pattern in elements {
                let ListValue::Cons(head, tail) = current else {
                    return false;
                };
                if !bind(pattern, head, mutability, frame) {
                    return false;
                }
                current = tail.as_ref();
            }
            matches!(current, ListValue::Nil)
        }

        PatternKind::Cons { head, tail } => match value {
            Value::List(list) => match list.as_ref() {
                ListValue::Nil => false,
                ListValue::Cons(first, rest) => {
                    bind(head, first, mutability, frame) && bind(tail, &Value::List(rest.clone()), mutability, frame)
                }
            },
            _ => false,
        },

        PatternKind::Record { type_id, fields } => match value {
            Value::Record { shape, values } => {
                shape.type_id == *type_id
                    && fields.iter().all(|(name, pattern)| {
                        shape
                            .position(name)
                            .is_some_and(|index| bind(pattern, &values[index], mutability, frame))
                    })
            }
            _ => false,
        },

        PatternKind::Or(left, right) => {
            match_pattern(left, value, mutability, frame) || match_pattern(right, value, mutability, frame)
        }
    }
}

fn literal_matches(lit: &Literal, value: &Value) -> bool {
    match lit {
        Literal::Int(expected) => matches!(value, Value::Int(found) if found == expected),
        Literal::Float(expected) => matches!(value, Value::Float(found) if (expected - found).abs() < f64::EPSILON),
        Literal::String(expected) => matches!(value, Value::String(found) if found == expected),
        Literal::Char(expected) => matches!(value, Value::Char(found) if found == expected),
        Literal::Bool(expected) => matches!(value, Value::Bool(found) if found == expected),
        Literal::Unit => matches!(value, Value::Unit),
    }
}
