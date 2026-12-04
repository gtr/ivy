use crate::value::{ListValue, Value};
use ivy_syntax::{Literal, Pattern, QualifiedName};

pub type MatchResult = Option<Vec<(String, Value)>>;

pub fn match_pattern(pattern: &Pattern, value: &Value) -> MatchResult {
    match pattern {
        Pattern::Wildcard => Some(vec![]),

        Pattern::Lit(lit) => {
            if literal_matches(lit, value) {
                Some(vec![])
            } else {
                None
            }
        }

        Pattern::Var(ident) => Some(vec![(ident.name.clone(), value.clone())]),

        Pattern::Constructor {
            name: QualifiedName { name, .. },
            args,
        } => match value {
            Value::Constructor { variant, fields, .. } => {
                if variant != &name.name {
                    return None;
                }
                if args.len() != fields.len() {
                    return None;
                }
                let mut bindings = vec![];
                for (pat, val) in args.iter().zip(fields.iter()) {
                    bindings.extend(match_pattern(&pat.node, val)?);
                }
                Some(bindings)
            }
            _ => None,
        },

        Pattern::Tuple { elements } => match value {
            Value::Tuple(values) => {
                if elements.len() != values.len() {
                    return None;
                }
                let mut bindings = vec![];
                for (pat, val) in elements.iter().zip(values.iter()) {
                    bindings.extend(match_pattern(&pat.node, val)?);
                }
                Some(bindings)
            }
            _ => None,
        },

        Pattern::List { elements } => {
            // Special case: [head :: tail] is syntactic sugar for a cons pattern
            if elements.len() == 1 {
                if let Pattern::Cons { head, tail } = &elements[0].node {
                    return match value {
                        Value::List(list) => match list.as_ref() {
                            ListValue::Nil => None,
                            ListValue::Cons(h, t) => {
                                let mut bindings = vec![];
                                bindings.extend(match_pattern(&head.node, h)?);
                                let tail_val = Value::List(t.clone());
                                bindings.extend(match_pattern(&tail.node, &tail_val)?);
                                Some(bindings)
                            }
                        },
                        _ => None,
                    };
                }
            }

            let Value::List(list) = value else {
                return None;
            };
            let mut cur = list.as_ref();
            let mut bindings = vec![];
            for pat in elements {
                let ListValue::Cons(h, t) = cur else {
                    return None;
                };
                bindings.extend(match_pattern(&pat.node, h)?);
                cur = t.as_ref();
            }
            match cur {
                ListValue::Nil => Some(bindings),
                ListValue::Cons(_, _) => None,
            }
        }

        Pattern::Cons { head, tail } => match value {
            Value::List(list) => match list.as_ref() {
                ListValue::Nil => None,
                ListValue::Cons(h, t) => {
                    let mut bindings = vec![];
                    bindings.extend(match_pattern(&head.node, h)?);
                    let tail_val = Value::List(t.clone());
                    bindings.extend(match_pattern(&tail.node, &tail_val)?);
                    Some(bindings)
                }
            },
            _ => None,
        },

        Pattern::Record {
            name: QualifiedName { name, .. },
            fields,
        } => match value {
            Value::Record {
                type_name,
                fields: val_fields,
            } => {
                if type_name != &name.name {
                    return None;
                }
                let mut bindings = vec![];
                for field_pat in fields {
                    let field_val = val_fields.get(&field_pat.name.name)?;
                    match &field_pat.pattern {
                        Some(pat) => bindings.extend(match_pattern(&pat.node, field_val)?),
                        None => {
                            bindings.push((field_pat.name.name.clone(), field_val.clone()));
                        }
                    }
                }
                Some(bindings)
            }
            _ => None,
        },

        Pattern::Or { left, right } => match_pattern(&left.node, value).or_else(|| match_pattern(&right.node, value)),
    }
}

fn literal_matches(lit: &Literal, value: &Value) -> bool {
    match (lit, value) {
        (Literal::Int(a), Value::Int(b)) => a == b,
        (Literal::Float(a), Value::Float(b)) => (a - b).abs() < f64::EPSILON,
        (Literal::String(a), Value::String(b)) => a == b,
        (Literal::Char(a), Value::Char(b)) => a == b,
        (Literal::Bool(a), Value::Bool(b)) => a == b,
        (Literal::Unit, Value::Unit) => true,
        _ => false,
    }
}
