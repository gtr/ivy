use crate::ast::{Ident, QualifiedName};
use ivy_utils::Literal;
use ivy_utils::{Span, Spanned};

/// Pattern variants for matching.
#[derive(Debug, Clone)]
pub enum Pattern {
    /// Wildcard: _
    Wildcard,

    /// Literal pattern: 0, "hello", True
    Lit(Literal),

    /// Variable binding: x, name
    Var(Ident),

    /// Constructor pattern: Some(x), None
    Constructor {
        name: QualifiedName,
        args: Vec<Spanned<Pattern>>,
    },

    /// Tuple pattern: (a, b, c)
    Tuple { elements: Vec<Spanned<Pattern>> },

    /// List pattern: [a, b, c]
    List { elements: Vec<Spanned<Pattern>> },

    /// Cons pattern: [first, ..rest]
    Cons {
        head: Box<Spanned<Pattern>>,
        tail: Box<Spanned<Pattern>>,
    },

    /// Record pattern: Person { name, age }
    Record {
        name: QualifiedName,
        fields: Vec<FieldPattern>,
    },

    /// Or pattern: pat1 | pat2
    Or {
        left: Box<Spanned<Pattern>>,
        right: Box<Spanned<Pattern>>,
    },
}

/// Field pattern: name or name = pattern
#[derive(Debug, Clone)]
pub struct FieldPattern {
    /// The field name.
    pub name: Ident,
    /// Optional pattern (if None, binds field name as variable).
    pub pattern: Option<Spanned<Pattern>>,
    /// The span of the field pattern.
    pub span: Span,
}

impl FieldPattern {
    /// Create a new field pattern with explicit pattern.
    pub fn new(name: Ident, pattern: Option<Spanned<Pattern>>, span: Span) -> Self {
        Self { name, pattern, span }
    }
}

/// Collect the identifiers a pattern binds, in source order
pub fn collect_pattern_idents<'a>(pattern: &'a Pattern, idents: &mut Vec<&'a Ident>) {
    match pattern {
        Pattern::Var(ident) => idents.push(ident),
        Pattern::Tuple { elements } | Pattern::List { elements } | Pattern::Constructor { args: elements, .. } => {
            for pat in elements {
                collect_pattern_idents(&pat.node, idents);
            }
        }
        Pattern::Cons { head, tail } => {
            collect_pattern_idents(&head.node, idents);
            collect_pattern_idents(&tail.node, idents);
        }
        Pattern::Record { fields, .. } => {
            for field in fields {
                match &field.pattern {
                    Some(pat) => collect_pattern_idents(&pat.node, idents),
                    None => idents.push(&field.name),
                }
            }
        }
        Pattern::Or { left, .. } => collect_pattern_idents(&left.node, idents),
        Pattern::Wildcard | Pattern::Lit(_) => {}
    }
}
