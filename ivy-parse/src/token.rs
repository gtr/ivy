//! Token types for the lexer.

use std::fmt;

use ivy_syntax::Span;

/// A token with its kind, span, and lexeme.
#[derive(Debug, Clone, PartialEq)]
pub struct Token {
    /// The kind of token.
    pub kind: TokenKind,
    /// The source location.
    pub span: Span,
    /// The original text.
    pub lexeme: String,
}

impl Token {
    /// Create a new token.
    pub fn new(kind: TokenKind, span: Span, lexeme: impl Into<String>) -> Self {
        Self {
            kind,
            span,
            lexeme: lexeme.into(),
        }
    }

    /// Create an EOF token at the given position.
    pub fn eof(offset: usize) -> Self {
        Self {
            kind: TokenKind::Eof,
            span: Span::point(offset),
            lexeme: String::new(),
        }
    }
}

/// Token kinds.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum TokenKind {
    // Literals
    /// Integer literal
    Int,
    /// Float literal
    Float,
    /// String literal
    String,
    /// Interpolated string up to its first hole: `"text{`
    StringStart,
    /// Text between two holes: `}text{`
    StringMid,
    /// Text after the last hole: `}text"`
    StringEnd,
    /// Character literal
    Char,

    // Identifiers
    /// Lowercase identifier (variable, function)
    Ident,
    /// Uppercase identifier (type, constructor)
    TypeIdent,

    // Keywords
    Let,
    Mut,
    Fn,
    If,
    Then,
    Else,
    Match,
    With,
    End,
    Type,
    Newtype,
    Trait,
    Impl,
    Import,
    From,
    As,
    Module,
    Pub,
    Where,
    Do,
    For,
    In,
    And,
    Or,
    Not,
    Measure,

    // Operators
    /// +
    Plus,
    /// -
    Minus,
    /// *
    Star,
    /// /
    Slash,
    /// %
    Percent,
    /// ==
    EqEq,
    /// !=
    BangEq,
    /// <
    Lt,
    /// <=
    Le,
    /// >
    Gt,
    /// >=
    Ge,
    /// !
    Bang,
    /// ::
    ColonColon,
    /// ++
    PlusPlus,

    // Syntax
    /// =
    Eq,
    /// ->
    Arrow,
    /// =>
    FatArrow,
    /// :
    Colon,
    /// .
    Dot,
    /// ..
    DotDot,
    /// ?
    Question,
    /// |
    Pipe,
    /// |>
    PipeGt,

    // Delimiters
    /// (
    LParen,
    /// )
    RParen,
    /// {
    LBrace,
    /// }
    RBrace,
    /// [
    LBracket,
    /// ]
    RBracket,
    /// ,
    Comma,
    /// ;
    Semi,
    /// _
    Underscore,

    // Special
    /// End of file
    Eof,
}

impl TokenKind {
    pub fn is_keyword(&self) -> bool {
        matches!(
            self,
            TokenKind::Let
                | TokenKind::Mut
                | TokenKind::Fn
                | TokenKind::If
                | TokenKind::Then
                | TokenKind::Else
                | TokenKind::Match
                | TokenKind::With
                | TokenKind::End
                | TokenKind::Type
                | TokenKind::Newtype
                | TokenKind::Trait
                | TokenKind::Impl
                | TokenKind::Import
                | TokenKind::From
                | TokenKind::As
                | TokenKind::Module
                | TokenKind::Pub
                | TokenKind::Where
                | TokenKind::Do
                | TokenKind::For
                | TokenKind::In
                | TokenKind::And
                | TokenKind::Or
                | TokenKind::Not
                | TokenKind::Measure
        )
    }

    pub fn keyword(s: &str) -> Option<TokenKind> {
        match s {
            "let" => Some(TokenKind::Let),
            "mut" => Some(TokenKind::Mut),
            "fn" => Some(TokenKind::Fn),
            "if" => Some(TokenKind::If),
            "then" => Some(TokenKind::Then),
            "else" => Some(TokenKind::Else),
            "match" => Some(TokenKind::Match),
            "with" => Some(TokenKind::With),
            "end" => Some(TokenKind::End),
            "type" => Some(TokenKind::Type),
            "newtype" => Some(TokenKind::Newtype),
            "trait" => Some(TokenKind::Trait),
            "impl" => Some(TokenKind::Impl),
            "import" => Some(TokenKind::Import),
            "from" => Some(TokenKind::From),
            "as" => Some(TokenKind::As),
            "module" => Some(TokenKind::Module),
            "pub" => Some(TokenKind::Pub),
            "where" => Some(TokenKind::Where),
            "do" => Some(TokenKind::Do),
            "for" => Some(TokenKind::For),
            "in" => Some(TokenKind::In),
            "and" => Some(TokenKind::And),
            "or" => Some(TokenKind::Or),
            "not" => Some(TokenKind::Not),
            "measure" => Some(TokenKind::Measure),
            _ => None,
        }
    }
}

impl fmt::Display for TokenKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            TokenKind::Int => "integer",
            TokenKind::Float => "float",
            TokenKind::String => "string",
            TokenKind::StringStart => "string",
            TokenKind::StringMid | TokenKind::StringEnd => "'}'",
            TokenKind::Char => "char",
            TokenKind::Ident => "identifier",
            TokenKind::TypeIdent => "type name",
            TokenKind::Let => "'let'",
            TokenKind::Mut => "'mut'",
            TokenKind::Fn => "'fn'",
            TokenKind::If => "'if'",
            TokenKind::Then => "'then'",
            TokenKind::Else => "'else'",
            TokenKind::Match => "'match'",
            TokenKind::With => "'with'",
            TokenKind::End => "'end'",
            TokenKind::Type => "'type'",
            TokenKind::Newtype => "'newtype'",
            TokenKind::Trait => "'trait'",
            TokenKind::Impl => "'impl'",
            TokenKind::Import => "'import'",
            TokenKind::From => "'from'",
            TokenKind::As => "'as'",
            TokenKind::Module => "'module'",
            TokenKind::Pub => "'pub'",
            TokenKind::Where => "'where'",
            TokenKind::Do => "'do'",
            TokenKind::For => "'for'",
            TokenKind::In => "'in'",
            TokenKind::And => "'and'",
            TokenKind::Or => "'or'",
            TokenKind::Not => "'not'",
            TokenKind::Measure => "'measure'",
            TokenKind::Plus => "'+'",
            TokenKind::Minus => "'-'",
            TokenKind::Star => "'*'",
            TokenKind::Slash => "'/'",
            TokenKind::Percent => "'%'",
            TokenKind::EqEq => "'=='",
            TokenKind::BangEq => "'!='",
            TokenKind::Lt => "'<'",
            TokenKind::Le => "'<='",
            TokenKind::Gt => "'>'",
            TokenKind::Ge => "'>='",
            TokenKind::Bang => "'!'",
            TokenKind::ColonColon => "'::'",
            TokenKind::PlusPlus => "'++'",
            TokenKind::Eq => "'='",
            TokenKind::Arrow => "'->'",
            TokenKind::FatArrow => "'=>'",
            TokenKind::Colon => "':'",
            TokenKind::Dot => "'.'",
            TokenKind::DotDot => "'..'",
            TokenKind::Question => "'?'",
            TokenKind::Pipe => "'|'",
            TokenKind::PipeGt => "'|>'",
            TokenKind::LParen => "'('",
            TokenKind::RParen => "')'",
            TokenKind::LBrace => "'{'",
            TokenKind::RBrace => "'}'",
            TokenKind::LBracket => "'['",
            TokenKind::RBracket => "']'",
            TokenKind::Comma => "','",
            TokenKind::Semi => "';'",
            TokenKind::Underscore => "'_'",
            TokenKind::Eof => "end of file",
        };
        write!(f, "{}", s)
    }
}
