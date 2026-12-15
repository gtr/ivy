use crate::ast::{Ident, QualifiedName};
use crate::pattern::Pattern;
use crate::types::TypeExpr;
use ivy_utils::Literal;
use ivy_utils::{BinOp, UnaryOp};
use ivy_utils::{Span, Spanned};

/// Expression variants
#[derive(Debug, Clone)]
pub enum Expr {
    /// Literal value: 42, "hello", True, ()
    Lit(Literal),

    /// Variable reference: x, myFunc
    Var(Ident),

    /// Binary operation: a + b, x && y
    Binary {
        left: Box<Spanned<Expr>>,
        op: Spanned<BinOp>,
        right: Box<Spanned<Expr>>,
    },

    /// Unary operation: -count, not ready
    Unary {
        op: Spanned<UnaryOp>,
        operand: Box<Spanned<Expr>>,
    },

    /// Let binding (expression form): let x = 1
    Let {
        is_mut: bool,
        pattern: Box<Spanned<Pattern>>,
        ty: Option<Box<Spanned<TypeExpr>>>,
        value: Box<Spanned<Expr>>,
    },

    /// Assignment: x = 42
    Assign {
        target: Box<Spanned<Expr>>,
        value: Box<Spanned<Expr>>,
    },

    /// If expression: if cond then a else b
    If {
        condition: Box<Spanned<Expr>>,
        then_branch: Box<Spanned<Expr>>,
        else_branch: Box<Spanned<Expr>>,
    },

    /// Match expression: match x with | pat => expr end
    Match {
        scrutinee: Box<Spanned<Expr>>,
        arms: Vec<MatchArm>,
    },

    /// Anonymous function: fn (x, y) => x + y
    Lambda {
        params: Vec<Param>,
        return_ty: Option<Box<Spanned<TypeExpr>>>,
        body: Box<Spanned<Expr>>,
    },

    /// Function call: f(x, y); with a hole, f(x, _), a function of the missing argument
    Call { callee: Box<Spanned<Expr>>, args: Vec<Arg> },

    /// Pipe: `input |> stage` calls the stage with the input as its last argument
    Pipe {
        input: Box<Spanned<Expr>>,
        stage: Box<Spanned<Expr>>,
    },

    /// Field access: obj.field
    Field { object: Box<Spanned<Expr>>, field: Ident },

    /// Index access: arr[i]
    Index {
        object: Box<Spanned<Expr>>,
        index: Box<Spanned<Expr>>,
    },

    /// Result chaining: result?
    Try { inner: Box<Spanned<Expr>> },

    /// Do block: do { stmt; stmt; expr }
    Do { body: Vec<Spanned<Expr>> },

    /// Tuple: (a, b, c)
    Tuple { elements: Vec<Spanned<Expr>> },

    /// List literal: [1, 2, 3]
    List { elements: Vec<Spanned<Expr>> },

    /// Record construction: Person { name = "Alice", age = 30 }
    Record {
        name: QualifiedName,
        fields: Vec<FieldInit>,
    },

    /// Record update: { person | age = 31 }
    RecordUpdate {
        base: Box<Spanned<Expr>>,
        updates: Vec<FieldInit>,
    },

    /// Grouped expression: (expr) - for precedence
    Paren { inner: Box<Spanned<Expr>> },
}

#[derive(Debug, Clone)]
pub enum Arg {
    Expr(Spanned<Expr>),
    Hole(Span),
}

impl Arg {
    pub fn span(&self) -> Span {
        match self {
            Arg::Expr(expr) => expr.span,
            Arg::Hole(span) => *span,
        }
    }
}

/// A match arm: | pattern => expr, or | pattern if guard => expr
#[derive(Debug, Clone)]
pub struct MatchArm {
    pub pattern: Spanned<Pattern>,
    pub guard: Option<Spanned<Expr>>,
    pub body: Spanned<Expr>,
    pub span: Span,
}

impl MatchArm {
    pub fn new(pattern: Spanned<Pattern>, guard: Option<Spanned<Expr>>, body: Spanned<Expr>, span: Span) -> Self {
        Self {
            pattern,
            guard,
            body,
            span,
        }
    }
}

/// Function parameter with optional type.
#[derive(Debug, Clone)]
pub struct Param {
    pub pattern: Spanned<Pattern>,
    pub ty: Option<Spanned<TypeExpr>>,
    pub span: Span,
}

impl Param {
    pub fn new(pattern: Spanned<Pattern>, ty: Option<Spanned<TypeExpr>>, span: Span) -> Self {
        Self { pattern, ty, span }
    }
}

/// Field initializer: name: expr
#[derive(Debug, Clone)]
pub struct FieldInit {
    pub name: Ident,
    pub value: Spanned<Expr>,
    pub span: Span,
}

impl FieldInit {
    pub fn new(name: Ident, value: Spanned<Expr>, span: Span) -> Self {
        Self { name, value, span }
    }
}
