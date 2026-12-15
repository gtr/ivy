use crate::ast::{Ident, QualifiedName};
use ivy_utils::Spanned;

/// Type expression variants.
#[derive(Debug, Clone)]
pub enum TypeExpr {
    /// Named type: Int, String, Person
    Named(QualifiedName),

    /// Type variable: a, b, T
    Var(Ident),

    /// Function type: Int -> String, (Int, Int) -> Int, () -> Int
    Function {
        params: Vec<Spanned<TypeExpr>>,
        result: Box<Spanned<TypeExpr>>,
    },

    /// Generic application: Option<Int>, Result<T, E>
    Apply {
        base: QualifiedName,
        args: Vec<Spanned<TypeExpr>>,
    },

    /// Tuple type: (Int, String)
    Tuple { elements: Vec<Spanned<TypeExpr>> },

    /// List type: [Int]
    List { element: Box<Spanned<TypeExpr>> },

    /// Unit type: ()
    Unit,
}
