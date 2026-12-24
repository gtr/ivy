use std::collections::HashSet;

use crate::error::{LexError, ParseError, ParseResult};
use crate::lexer;
use crate::token::{Token, TokenKind};
use ivy_syntax::ast::{Ident, Program, QualifiedName};
use ivy_syntax::decl::{Constraint, Decl, FnBody, FnDecl, GuardedExpr, RecordField, TraitItem, TypeBody, Variant};
use ivy_syntax::expr::{Arg, Expr, FieldInit, MatchArm, Param};
use ivy_syntax::pattern::{FieldPattern, Pattern};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::Literal;
use ivy_syntax::{hints, SHOW_ALIAS};
use ivy_syntax::{BinOp, UnaryOp};
use ivy_syntax::{Span, Spanned};

pub fn parse(source: &str) -> ParseResult<Program> {
    parse_keeping_surface(source).map(|parsed| parsed.program)
}

/// A surface form the parser rewrites into a core form
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum Sugar {
    Interpolation,
    LetIn,
    Newtype,
    TopLevelExpr,
    LetSig,
}

pub(crate) struct Parsed {
    pub program: Program,
    pub comments: Vec<Span>,
    pub sugar: HashSet<(Span, Sugar)>,
}

pub(crate) fn parse_keeping_surface(source: &str) -> ParseResult<Parsed> {
    let (tokens, comments) = lexer::lex_with_comments(source).map_err(|error| lex_error(&error))?;
    let mut parser = Parser::new(&tokens);
    let program = parser.parse_program()?;
    Ok(Parsed {
        program,
        comments,
        sugar: parser.sugar,
    })
}

pub fn parse_type(source: &str) -> ParseResult<Spanned<TypeExpr>> {
    let tokens = lexer::lex(source).map_err(|error| lex_error(&error))?;
    let mut parser = Parser::new(&tokens);
    let ty = parser.parse_type_expr()?;
    if !parser.is_at_end() {
        return Err(parser.unexpected("end of type"));
    }
    Ok(ty)
}

fn lex_error(error: &LexError) -> ParseError {
    match *error {
        LexError::UnexpectedChar { ch, span } => ParseError::UnexpectedChar {
            ch,
            span,
            help: hints::unexpected_char(ch).map(String::from),
        },
        LexError::UnterminatedString { start } => ParseError::Unterminated { kind: "string", start },
        LexError::UnterminatedChar { start } => ParseError::Unterminated {
            kind: "character",
            start,
        },
        LexError::UnterminatedComment { start } => ParseError::Unterminated { kind: "comment", start },
        LexError::InvalidEscape { ch, span } => ParseError::InvalidEscape {
            sequence: format!("\\{}", ch),
            span,
        },
    }
}

/// What a record field's name is followed by, in literals, updates and patterns
const FIELD_VALUE: &str = "'=' after a field name";

/// What may follow `..` in a list pattern
const LIST_REST: &str = "a name or ']' after '..'";
const FUNCTION_TYPE_END: &str = "the end of the function type";

struct Parser<'a> {
    tokens: &'a [Token],
    pos: usize,
    sugar: HashSet<(Span, Sugar)>,
}

impl<'a> Parser<'a> {
    fn new(tokens: &'a [Token]) -> Self {
        Self {
            tokens,
            pos: 0,
            sugar: HashSet::new(),
        }
    }

    fn current(&self) -> &Token {
        self.tokens.get(self.pos).unwrap_or(&self.tokens[self.tokens.len() - 1])
    }

    fn peek(&self) -> TokenKind {
        self.current().kind
    }

    fn is_at_end(&self) -> bool {
        self.peek() == TokenKind::Eof
    }

    fn advance(&mut self) -> &Token {
        if !self.is_at_end() {
            self.pos += 1;
        }
        self.tokens.get(self.pos - 1).unwrap()
    }

    fn check(&self, kind: TokenKind) -> bool {
        self.peek() == kind
    }

    fn check_ahead(&self, offset: usize, kind: TokenKind) -> bool {
        self.tokens.get(self.pos + offset).is_some_and(|t| t.kind == kind)
    }

    fn expect(&mut self, kind: TokenKind) -> ParseResult<&Token> {
        if self.check(kind) {
            Ok(self.advance())
        } else {
            Err(self.unexpected(kind.to_string()))
        }
    }

    fn unexpected(&self, expected: impl Into<String>) -> ParseError {
        let expected = expected.into();
        ParseError::UnexpectedToken {
            help: self.hint(&expected),
            expected,
            found: self.current().kind,
            span: self.current().span,
        }
    }

    fn hint(&self, expected: &str) -> Option<String> {
        let current = self.current();
        let next = self.tokens.get(self.pos + 1);
        let previous = self.pos.checked_sub(1).and_then(|index| self.tokens.get(index));
        let doubled = next.is_some_and(|next| next.kind == current.kind && next.span.start == current.span.end);
        match current.kind {
            TokenKind::Pipe if doubled => Some(hints::OR_OPERATOR.to_string()),
            TokenKind::Arrow if expected.starts_with("'=>'") => Some(hints::VALUE_ARROW.to_string()),
            TokenKind::Question if previous.is_some_and(|token| token.span.end == current.span.start) => {
                Some(hints::QUESTION_IN_NAME.to_string())
            }
            _ if expected == LIST_REST => Some(hints::LIST_REST.to_string()),
            TokenKind::Arrow if expected == FUNCTION_TYPE_END => Some(hints::CURRIED_TYPE.to_string()),
            TokenKind::Colon if expected == FIELD_VALUE => Some(hints::FIELD_VALUE.to_string()),
            TokenKind::Bang if expected == "expression" => Some(hints::NOT.to_string()),
            TokenKind::TypeIdent if expected == "constructor name" => Some(hints::BOOL_CONSTRUCTORS.to_string()),
            TokenKind::Pipe if expected == "']'" => Some(hints::LIST_HEADS.to_string()),
            TokenKind::Pipe if expected.ends_with("'if'") => Some(hints::GUARD.to_string()),
            TokenKind::StringStart if expected == "pattern" => Some(hints::INTERPOLATED_PATTERN.to_string()),
            TokenKind::Not if expected == "expression" => Some(hints::NOT_PRECEDENCE.to_string()),
            TokenKind::Underscore if expected == "expression" => Some(hints::HOLE.to_string()),
            kind if kind.is_keyword() && matches!(expected, "identifier" | "pattern" | "expression") => {
                Some(hints::keyword_as_name(&current.lexeme))
            }
            _ if previous.is_some_and(|token| token.kind == TokenKind::Ident && token.lexeme == "return") => {
                Some(hints::NO_RETURN.to_string())
            }
            _ => None,
        }
    }

    fn expect_field_value(&mut self) -> ParseResult<()> {
        if self.match_token(TokenKind::Eq).is_none() {
            return Err(self.unexpected(FIELD_VALUE));
        }
        Ok(())
    }

    fn match_token(&mut self, kind: TokenKind) -> Option<&Token> {
        if self.check(kind) {
            Some(self.advance())
        } else {
            None
        }
    }

    fn span_from(&self, start: usize) -> Span {
        let end = if self.pos > 0 {
            self.tokens[self.pos - 1].span.end
        } else {
            start
        };
        Span::new(start, end)
    }

    /// Parse a complete program.
    fn parse_program(&mut self) -> ParseResult<Program> {
        let start = self.current().span.start;
        let mut declarations = Vec::new();

        while !self.is_at_end() {
            let decl = self.parse_declaration()?;
            declarations.push(decl);
        }

        let span = self.span_from(start);
        Ok(Program::new(declarations, span))
    }

    /// Parse a top-level declaration or expression.
    fn parse_declaration(&mut self) -> ParseResult<Spanned<Decl>> {
        let start = self.current().span.start;

        // Check for pub modifier
        let is_pub = self.match_token(TokenKind::Pub).is_some();
        let keyword = self.peek();

        let decl = match keyword {
            TokenKind::Module => self.parse_module_decl()?,
            TokenKind::Import | TokenKind::From => self.parse_import_decl()?,
            TokenKind::Type => self.parse_type_decl(is_pub)?,
            TokenKind::Newtype => self.parse_newtype_decl(is_pub)?,
            TokenKind::Trait => self.parse_trait_decl(is_pub)?,
            TokenKind::Impl => self.parse_impl_decl()?,
            TokenKind::Fn => self.parse_fn_decl(is_pub)?,
            TokenKind::Measure => {
                self.advance();
                let name = self.parse_ident()?;
                self.expect(TokenKind::Semi)?;
                Decl::Measure { is_pub, name }
            }
            TokenKind::Let => self.parse_let_decl(is_pub)?,
            _ if is_pub => {
                return Err(self.unexpected("declaration after 'pub'"));
            }
            // Top-level expression (e.g., function call like println(...))
            _ => {
                let expr = self.parse_expr()?;
                self.expect(TokenKind::Semi)?;
                let span = self.span_from(start);
                self.sugar.insert((span, Sugar::TopLevelExpr));
                return Ok(Spanned::new(
                    Decl::Let {
                        is_pub: false,
                        is_mut: false,
                        pattern: Spanned::new(Pattern::Wildcard, span),
                        ty: None,
                        value: expr,
                    },
                    span,
                ));
            }
        };

        let span = self.span_from(start);
        if keyword == TokenKind::Newtype {
            self.sugar.insert((span, Sugar::Newtype));
        }
        Ok(Spanned::new(decl, span))
    }

    /// Parse module declaration: module Name;
    fn parse_module_decl(&mut self) -> ParseResult<Decl> {
        self.expect(TokenKind::Module)?;
        let name = self.parse_type_ident()?;
        self.expect(TokenKind::Semi)?;
        Ok(Decl::Module { name })
    }

    /// Parse import declaration
    fn parse_import_decl(&mut self) -> ParseResult<Decl> {
        use ivy_syntax::decl::ImportKind;

        if self.match_token(TokenKind::From).is_some() {
            let path = self.parse_module_path()?;
            self.expect(TokenKind::Import)?;

            let kind = if self.match_token(TokenKind::Star).is_some() {
                ImportKind::All
            } else {
                let mut items = vec![self.parse_ident_any()?];
                while self.match_token(TokenKind::Comma).is_some() {
                    items.push(self.parse_ident_any()?);
                }
                ImportKind::Items(items)
            };

            self.expect(TokenKind::Semi)?;
            Ok(Decl::Import { path, kind })
        } else {
            self.expect(TokenKind::Import)?;
            let path = self.parse_module_path()?;

            let kind = if self.match_token(TokenKind::As).is_some() {
                let alias = self.parse_ident_any()?;
                ImportKind::Alias(alias)
            } else {
                ImportKind::Qualified
            };

            self.expect(TokenKind::Semi)?;
            Ok(Decl::Import { path, kind })
        }
    }

    /// Parse a module path like Math or Foo.Bar.Baz
    fn parse_module_path(&mut self) -> ParseResult<Vec<Ident>> {
        let mut path = vec![self.parse_ident_any()?];
        while self.match_token(TokenKind::Dot).is_some() {
            path.push(self.parse_ident_any()?);
        }
        Ok(path)
    }

    /// Parse type declaration: type Name<a> = ...;
    fn parse_type_decl(&mut self, is_pub: bool) -> ParseResult<Decl> {
        self.expect(TokenKind::Type)?;
        let name = self.parse_type_ident()?;

        // Optional type parameters (can be lowercase a, b or uppercase T, E)
        let params = if self.match_token(TokenKind::Lt).is_some() {
            let mut params = vec![self.parse_ident_any()?];
            while self.match_token(TokenKind::Comma).is_some() {
                params.push(self.parse_ident_any()?);
            }
            self.expect(TokenKind::Gt)?;
            params
        } else {
            Vec::new()
        };

        self.expect(TokenKind::Eq)?;

        let constructor = self.check(TokenKind::TypeIdent)
            && (self.check_ahead(1, TokenKind::LParen) || self.check_ahead(1, TokenKind::Pipe));
        let body = if self.check(TokenKind::Pipe) || constructor {
            self.parse_sum_type()?
        } else if self.check(TokenKind::LBrace) {
            // Record type
            self.parse_record_type()?
        } else {
            // Type alias: `type Name = TypeExpr`
            let ty = self.parse_type_expr()?;
            TypeBody::Alias(ty)
        };

        self.expect(TokenKind::Semi)?;

        Ok(Decl::Type {
            is_pub,
            name,
            params,
            body,
        })
    }

    /// Parse `newtype Name<params> = TypeExpr;` as sugar for
    /// `type Name<params> = | Name(TypeExpr);`
    ///
    /// Produces a distinct type with the same runtime repr as the underlying type
    fn parse_newtype_decl(&mut self, is_pub: bool) -> ParseResult<Decl> {
        let start = self.current().span.start;
        self.expect(TokenKind::Newtype)?;
        let name = self.parse_constructor_name()?;

        let params = if self.match_token(TokenKind::Lt).is_some() {
            let mut params = vec![self.parse_ident_any()?];
            while self.match_token(TokenKind::Comma).is_some() {
                params.push(self.parse_ident_any()?);
            }
            self.expect(TokenKind::Gt)?;
            params
        } else {
            Vec::new()
        };

        self.expect(TokenKind::Eq)?;
        let inner = self.parse_type_expr()?;
        self.expect(TokenKind::Semi)?;

        let span = self.span_from(start);
        let variant = Variant::new(name.clone(), vec![inner], span);
        Ok(Decl::Type {
            is_pub,
            name,
            params,
            body: TypeBody::Sum(vec![variant]),
        })
    }

    /// Parse sum type: | Variant1 | Variant2(T)
    fn parse_sum_type(&mut self) -> ParseResult<TypeBody> {
        let mut variants = Vec::new();

        self.match_token(TokenKind::Pipe);
        loop {
            let start = self.current().span.start;
            let name = self.parse_constructor_name()?;

            let fields = if self.match_token(TokenKind::LParen).is_some() {
                let mut fields = vec![self.parse_type_expr()?];
                while self.match_token(TokenKind::Comma).is_some() {
                    fields.push(self.parse_type_expr()?);
                }
                self.expect(TokenKind::RParen)?;
                fields
            } else {
                Vec::new()
            };

            let span = self.span_from(start);
            variants.push(Variant::new(name, fields, span));
            if self.match_token(TokenKind::Pipe).is_none() {
                break;
            }
        }

        Ok(TypeBody::Sum(variants))
    }

    /// Parse record type: { field1: Type1, field2: Type2 }
    fn parse_record_type(&mut self) -> ParseResult<TypeBody> {
        self.expect(TokenKind::LBrace)?;

        let mut fields = Vec::new();

        if !self.check(TokenKind::RBrace) {
            loop {
                let start = self.current().span.start;
                let name = self.parse_ident()?;
                self.expect(TokenKind::Colon)?;
                let ty = self.parse_type_expr()?;
                let span = self.span_from(start);
                fields.push(RecordField::new(name, ty, span));

                if self.match_token(TokenKind::Comma).is_none() {
                    break;
                }
                // Allow trailing comma
                if self.check(TokenKind::RBrace) {
                    break;
                }
            }
        }

        self.expect(TokenKind::RBrace)?;
        Ok(TypeBody::Record(fields))
    }

    /// Parse trait declaration: `trait Show<a> { ... }`
    fn parse_trait_decl(&mut self, is_pub: bool) -> ParseResult<Decl> {
        let start = self.current().span.start;
        self.expect(TokenKind::Trait)?;
        let name = self.parse_type_ident()?;
        self.expect(TokenKind::Lt)?;
        let mut params = vec![self.parse_ident()?];
        while self.match_token(TokenKind::Comma).is_some() {
            params.push(self.parse_ident()?);
        }
        self.expect(TokenKind::Gt)?;
        self.expect(TokenKind::LBrace)?;

        let mut items = Vec::new();
        while !self.check(TokenKind::RBrace) && !self.is_at_end() {
            let item = self.parse_trait_item()?;
            items.push(item);
        }

        self.expect(TokenKind::RBrace)?;
        let span = self.span_from(start);

        Ok(Decl::Trait {
            is_pub,
            name,
            params,
            items,
            span,
        })
    }

    /// Parse trait item.
    fn parse_trait_item(&mut self) -> ParseResult<TraitItem> {
        let start = self.current().span.start;
        self.expect(TokenKind::Fn)?;
        let name = self.parse_ident()?;

        // Check for signature (with params) vs full function vs type signature
        if self.check(TokenKind::LParen) {
            // fn name(params): ReturnType; or fn name(params) => body;
            self.expect(TokenKind::LParen)?;

            let mut params = Vec::new();
            if !self.check(TokenKind::RParen) {
                loop {
                    let param = self.parse_param()?;
                    params.push(param);
                    if self.match_token(TokenKind::Comma).is_none() {
                        break;
                    }
                }
            }
            self.expect(TokenKind::RParen)?;

            let return_ty = if self.match_token(TokenKind::Colon).is_some() {
                Some(self.parse_type_expr()?)
            } else {
                None
            };

            // Check if this is just a signature (;) or has a body (=>)
            if self.match_token(TokenKind::Semi).is_some() {
                let span = self.span_from(start);
                let ty = self.build_fn_type_from_params(&params, return_ty.clone(), span)?;
                Ok(TraitItem::Signature {
                    name,
                    ty,
                    as_written: Some((params, return_ty)),
                    span,
                })
            } else if self.match_token(TokenKind::FatArrow).is_some() {
                let body_expr = self.parse_expr()?;
                self.expect(TokenKind::Semi)?;
                let span = self.span_from(start);
                Ok(TraitItem::DefaultImpl(FnDecl::new(
                    false,
                    name,
                    params,
                    return_ty,
                    FnBody::Expr(body_expr),
                    span,
                )))
            } else if self.match_token(TokenKind::If).is_some() {
                let guard_start = self.current().span.start;
                let guard = self.parse_expr()?;
                self.expect(TokenKind::FatArrow)?;
                let body = self.parse_expr()?;
                let guard = GuardedExpr::new(guard, body, self.span_from(guard_start));
                self.expect(TokenKind::Semi)?;
                let span = self.span_from(start);
                Ok(TraitItem::DefaultImpl(FnDecl::new(
                    false,
                    name,
                    params,
                    return_ty,
                    FnBody::Guarded(guard),
                    span,
                )))
            } else {
                Err(self.unexpected("';', '=>' or 'if'"))
            }
        } else if self.match_token(TokenKind::Colon).is_some() {
            // fn name: Type; (type signature without params)
            let ty = self.parse_type_expr()?;
            self.expect(TokenKind::Semi)?;
            let span = self.span_from(start);
            Ok(TraitItem::Signature {
                name,
                ty,
                as_written: None,
                span,
            })
        } else {
            Err(self.unexpected("'(' or ':'"))
        }
    }

    /// Build a function type from parameters.
    fn build_fn_type_from_params(
        &self,
        params: &[Param],
        return_ty: Option<Spanned<TypeExpr>>,
        span: Span,
    ) -> ParseResult<Spanned<TypeExpr>> {
        let result = return_ty.unwrap_or_else(|| Spanned::new(TypeExpr::Unit, span));
        let params = params
            .iter()
            .map(|param| {
                param
                    .ty
                    .clone()
                    .ok_or(ParseError::UntypedSignatureParameter { span: param.span })
            })
            .collect::<ParseResult<_>>()?;
        Ok(Spanned::new(
            TypeExpr::Function {
                params,
                result: Box::new(result),
            },
            span,
        ))
    }

    /// Parse impl declaration: impl Trait for Type { ... }
    fn parse_impl_decl(&mut self) -> ParseResult<Decl> {
        let start = self.current().span.start;
        self.expect(TokenKind::Impl)?;
        let trait_name = self.parse_type_ident()?;
        self.expect(TokenKind::For)?;
        let for_type = self.parse_type_expr()?;

        // Optional where clause
        let where_clause = if self.match_token(TokenKind::Where).is_some() {
            let mut constraints = Vec::new();
            loop {
                let constraint_start = self.current().span.start;
                let trait_name = self.parse_type_ident()?;
                self.expect(TokenKind::Lt)?;
                let type_arg = self.parse_type_expr()?;
                self.expect(TokenKind::Gt)?;
                let span = self.span_from(constraint_start);
                constraints.push(Constraint::new(trait_name, type_arg, span));

                if self.match_token(TokenKind::Comma).is_none() {
                    break;
                }
            }
            constraints
        } else {
            Vec::new()
        };

        self.expect(TokenKind::LBrace)?;

        let mut methods = Vec::new();
        while !self.check(TokenKind::RBrace) && !self.is_at_end() {
            let method = self.parse_fn_in_impl()?;
            methods.push(method);
        }

        self.expect(TokenKind::RBrace)?;
        let span = self.span_from(start);

        Ok(Decl::Impl {
            trait_name,
            for_type,
            where_clause,
            methods,
            span,
        })
    }

    /// Parse a function declaration: `fn name(params) => body;`
    /// Or type signature: `fn name :: Type;`
    fn parse_fn_decl(&mut self, is_pub: bool) -> ParseResult<Decl> {
        let start = self.current().span.start;
        self.expect(TokenKind::Fn)?;
        let name = self.parse_ident()?;
        if self.match_token(TokenKind::ColonColon).is_some() {
            let ty = self.parse_type_expr()?;
            self.expect(TokenKind::Semi)?;
            let span = self.span_from(start);
            return Ok(Decl::TypeSig { is_pub, name, ty, span });
        }
        let (params, return_ty, body) = self.parse_fn_body()?;
        self.expect(TokenKind::Semi)?;
        let span = self.span_from(start);

        Ok(Decl::Fn(FnDecl::new(is_pub, name, params, return_ty, body, span)))
    }

    /// Parse function inside impl block (with semicolon).
    fn parse_fn_in_impl(&mut self) -> ParseResult<Spanned<FnDecl>> {
        let start = self.current().span.start;
        self.expect(TokenKind::Fn)?;
        let name = self.parse_ident()?;
        let (params, return_ty, body) = self.parse_fn_body()?;
        self.expect(TokenKind::Semi)?;
        let span = self.span_from(start);

        Ok(Spanned::new(
            FnDecl::new(false, name, params, return_ty, body, span),
            span,
        ))
    }

    /// Parse function body (params and body).
    fn parse_fn_body(&mut self) -> ParseResult<(Vec<Param>, Option<Spanned<TypeExpr>>, FnBody)> {
        self.expect(TokenKind::LParen)?;

        let mut params = Vec::new();
        if !self.check(TokenKind::RParen) {
            loop {
                let param = self.parse_param()?;
                params.push(param);
                if self.match_token(TokenKind::Comma).is_none() {
                    break;
                }
            }
        }
        self.expect(TokenKind::RParen)?;

        let return_ty = if self.match_token(TokenKind::Colon).is_some() {
            Some(self.parse_type_expr()?)
        } else {
            None
        };

        let body = if self.match_token(TokenKind::FatArrow).is_some() {
            let expr = self.parse_expr()?;
            FnBody::Expr(expr)
        } else if self.match_token(TokenKind::If).is_some() {
            let start = self.current().span.start;
            let guard = self.parse_expr()?;
            self.expect(TokenKind::FatArrow)?;
            let body = self.parse_expr()?;
            let span = self.span_from(start);
            FnBody::Guarded(GuardedExpr::new(guard, body, span))
        } else {
            return Err(self.unexpected("'=>' or 'if'"));
        };

        Ok((params, return_ty, body))
    }

    /// Parse a function parameter.
    fn parse_param(&mut self) -> ParseResult<Param> {
        let start = self.current().span.start;
        let pattern = self.parse_pattern()?;

        let ty = if self.match_token(TokenKind::Colon).is_some() {
            Some(self.parse_type_expr()?)
        } else {
            None
        };

        let span = self.span_from(start);
        Ok(Param::new(pattern, ty, span))
    }

    /// Parse let declaration: `let x = expr;`
    /// Or type signature: `let x :: Type;`
    fn parse_let_decl(&mut self, is_pub: bool) -> ParseResult<Decl> {
        let start = self.current().span.start;
        self.expect(TokenKind::Let)?;
        let is_mut = self.match_token(TokenKind::Mut).is_some();

        // Check for type signature syntax: `let name :: Type`
        if self.check(TokenKind::Ident) && self.check_ahead(1, TokenKind::ColonColon) {
            let name = self.parse_ident()?;
            self.expect(TokenKind::ColonColon)?;
            let ty = self.parse_type_expr()?;
            self.expect(TokenKind::Semi)?;
            let span = self.span_from(start);
            self.sugar.insert((span, Sugar::LetSig));
            return Ok(Decl::TypeSig { is_pub, name, ty, span });
        }

        let pattern = self.parse_pattern()?;

        let ty = if self.match_token(TokenKind::Colon).is_some() {
            Some(self.parse_type_expr()?)
        } else {
            None
        };

        self.expect(TokenKind::Eq)?;
        let value = self.parse_expr()?;
        self.expect(TokenKind::Semi)?;

        Ok(Decl::Let {
            is_pub,
            is_mut,
            pattern,
            ty,
            value,
        })
    }

    /// Parse a type expression.
    fn parse_type_expr(&mut self) -> ParseResult<Spanned<TypeExpr>> {
        self.parse_type_fn()
    }

    /// A function type lists its parameters before one `->`: `a -> c`, `(a, b) -> c`, `() -> c`. A parenthesized
    /// list with no `->` after it is a unit, a grouped type or a tuple
    fn parse_type_fn(&mut self) -> ParseResult<Spanned<TypeExpr>> {
        let grouped = |mut types: Vec<Spanned<TypeExpr>>, span: Span| match types.len() {
            0 => Spanned::new(TypeExpr::Unit, span),
            1 => types.remove(0),
            _ => Spanned::new(TypeExpr::Tuple { elements: types }, span),
        };

        let start = self.current().span.start;
        let params = if self.check(TokenKind::LParen) {
            self.parse_type_list()?
        } else {
            vec![self.parse_type_app()?]
        };
        if self.match_token(TokenKind::Arrow).is_none() {
            return Ok(grouped(params, self.span_from(start)));
        }
        let result_start = self.current().span.start;
        let result = if self.check(TokenKind::LParen) {
            let types = self.parse_type_list()?;
            grouped(types, self.span_from(result_start))
        } else {
            self.parse_type_app()?
        };
        if self.check(TokenKind::Arrow) {
            return Err(self.unexpected(FUNCTION_TYPE_END));
        }
        Ok(Spanned::new(
            TypeExpr::Function {
                params,
                result: Box::new(result),
            },
            self.span_from(start),
        ))
    }

    /// `(A, B)`, `(A)` or `()`
    fn parse_type_list(&mut self) -> ParseResult<Vec<Spanned<TypeExpr>>> {
        self.expect(TokenKind::LParen)?;
        let mut types = Vec::new();
        if !self.check(TokenKind::RParen) {
            types.push(self.parse_type_expr()?);
            while self.match_token(TokenKind::Comma).is_some() {
                types.push(self.parse_type_expr()?);
            }
        }
        self.expect(TokenKind::RParen)?;
        Ok(types)
    }

    /// Parse type application: `Option<Int>`
    fn parse_type_app(&mut self) -> ParseResult<Spanned<TypeExpr>> {
        let start = self.current().span.start;
        let base = self.parse_type_primary()?;

        if self.match_token(TokenKind::Lt).is_some() {
            if let TypeExpr::Named(name) = base.node.clone() {
                let mut args = vec![self.parse_type_expr()?];
                while self.match_token(TokenKind::Comma).is_some() {
                    args.push(self.parse_type_expr()?);
                }
                self.expect(TokenKind::Gt)?;
                let span = self.span_from(start);
                return Ok(Spanned::new(TypeExpr::Apply { base: name, args }, span));
            }
        }

        Ok(base)
    }

    /// Parse primary type expression.
    fn parse_type_primary(&mut self) -> ParseResult<Spanned<TypeExpr>> {
        let start = self.current().span.start;

        match self.peek() {
            // List type: [A]
            TokenKind::LBracket => {
                self.advance();
                let element = self.parse_type_expr()?;
                self.expect(TokenKind::RBracket)?;
                let span = self.span_from(start);
                Ok(Spanned::new(
                    TypeExpr::List {
                        element: Box::new(element),
                    },
                    span,
                ))
            }

            // Type name or type variable
            TokenKind::TypeIdent => {
                let name = self.parse_qualified_name()?;
                let span = self.span_from(start);
                Ok(Spanned::new(TypeExpr::Named(name), span))
            }

            TokenKind::Ident => {
                let name = self.parse_ident()?;
                let span = self.span_from(start);
                Ok(Spanned::new(TypeExpr::Var(name), span))
            }

            _ => Err(self.unexpected("type")),
        }
    }

    /// Parse an expression.
    fn parse_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        match self.peek() {
            TokenKind::Let => self.parse_let_expr(),
            TokenKind::If => self.parse_if_expr(),
            TokenKind::Match => self.parse_match_expr(),
            TokenKind::Fn => self.parse_lambda_expr(),
            TokenKind::Do => self.parse_do_expr(),
            _ => self.parse_assign_expr(),
        }
    }

    /// Parse let expression: let x = e
    fn parse_let_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        self.expect(TokenKind::Let)?;
        let is_mut = self.match_token(TokenKind::Mut).is_some();
        let pattern = self.parse_pattern()?;

        let ty = if self.match_token(TokenKind::Colon).is_some() {
            Some(Box::new(self.parse_type_expr()?))
        } else {
            None
        };

        self.expect(TokenKind::Eq)?;
        let value = self.parse_expr()?;

        let let_expr = Spanned::new(
            Expr::Let {
                is_mut,
                pattern: Box::new(pattern),
                ty,
                value: Box::new(value),
            },
            self.span_from(start),
        );

        // `let pat = value in body` scopes the binding over `body`: desugar to a do-block:
        // `do { let pat = value; body }`
        if self.match_token(TokenKind::In).is_some() {
            let body = self.parse_expr()?;
            let span = self.span_from(start);
            self.sugar.insert((span, Sugar::LetIn));
            Ok(Spanned::new(
                Expr::Do {
                    body: vec![let_expr, body],
                },
                span,
            ))
        } else {
            Ok(let_expr)
        }
    }

    /// Parse if expression: if cond then a else b
    fn parse_if_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        self.expect(TokenKind::If)?;
        let condition = self.parse_expr()?;
        self.expect(TokenKind::Then)?;
        let then_branch = self.parse_expr()?;
        self.expect(TokenKind::Else)?;
        let else_branch = self.parse_expr()?;

        let span = self.span_from(start);
        Ok(Spanned::new(
            Expr::If {
                condition: Box::new(condition),
                then_branch: Box::new(then_branch),
                else_branch: Box::new(else_branch),
            },
            span,
        ))
    }

    /// Parse match expression: match e with | p1 => e1 | p2 if guard => e2 end
    fn parse_match_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        self.expect(TokenKind::Match)?;
        let scrutinee = self.parse_expr()?;
        self.expect(TokenKind::With)?;

        let mut arms = Vec::new();
        while self.match_token(TokenKind::Pipe).is_some() {
            let arm_start = self.current().span.start;
            let pattern = self.parse_pattern()?;
            let guard = if self.match_token(TokenKind::If).is_some() {
                Some(self.parse_expr()?)
            } else {
                None
            };
            self.expect(TokenKind::FatArrow)?;
            let body = self.parse_expr()?;
            let arm_span = self.span_from(arm_start);
            arms.push(MatchArm::new(pattern, guard, body, arm_span));
        }

        self.expect(TokenKind::End)?;

        let span = self.span_from(start);
        Ok(Spanned::new(
            Expr::Match {
                scrutinee: Box::new(scrutinee),
                arms,
            },
            span,
        ))
    }

    /// Parse lambda expression: fn (x, y) => x + y
    fn parse_lambda_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        self.expect(TokenKind::Fn)?;
        self.expect(TokenKind::LParen)?;

        let mut params = Vec::new();
        if !self.check(TokenKind::RParen) {
            loop {
                let param = self.parse_param()?;
                params.push(param);
                if self.match_token(TokenKind::Comma).is_none() {
                    break;
                }
            }
        }
        self.expect(TokenKind::RParen)?;

        let return_ty = if self.match_token(TokenKind::Colon).is_some() {
            Some(Box::new(self.parse_type_expr()?))
        } else {
            None
        };

        self.expect(TokenKind::FatArrow)?;
        let body = self.parse_expr()?;

        let span = self.span_from(start);
        Ok(Spanned::new(
            Expr::Lambda {
                params,
                return_ty,
                body: Box::new(body),
            },
            span,
        ))
    }

    /// Parse do expression: do { stmt; stmt; expr }
    fn parse_do_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        self.expect(TokenKind::Do)?;
        self.expect(TokenKind::LBrace)?;

        let mut body = Vec::new();
        while !self.check(TokenKind::RBrace) && !self.is_at_end() {
            let expr = self.parse_expr()?;
            body.push(expr);
            // Optional semicolon between expressions
            self.match_token(TokenKind::Semi);
        }

        self.expect(TokenKind::RBrace)?;

        let span = self.span_from(start);
        Ok(Spanned::new(Expr::Do { body }, span))
    }

    /// Parse assignment expression: target = value
    fn parse_assign_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let left = self.parse_or_expr()?;

        if self.match_token(TokenKind::Eq).is_some() {
            let right = self.parse_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Assign {
                    target: Box::new(left),
                    value: Box::new(right),
                },
                span,
            ));
        }

        Ok(left)
    }

    fn parse_pipe_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut left = self.parse_concat_expr()?;

        while self.match_token(TokenKind::PipeGt).is_some() {
            let right = self.parse_concat_expr()?;
            let span = self.span_from(start);
            left = Spanned::new(
                Expr::Pipe {
                    input: Box::new(left),
                    stage: Box::new(right),
                },
                span,
            );
        }

        Ok(left)
    }

    /// Parse or expression: a or b
    fn parse_or_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut left = self.parse_and_expr()?;

        while self.match_token(TokenKind::Or).is_some() {
            let op_span = self.tokens[self.pos - 1].span;
            let right = self.parse_and_expr()?;
            let span = self.span_from(start);
            left = Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(BinOp::Or, op_span),
                    right: Box::new(right),
                },
                span,
            );
        }

        Ok(left)
    }

    /// Parse and expression: a and b
    fn parse_and_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut left = self.parse_not_expr()?;

        while self.match_token(TokenKind::And).is_some() {
            let op_span = self.tokens[self.pos - 1].span;
            let right = self.parse_not_expr()?;
            let span = self.span_from(start);
            left = Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(BinOp::And, op_span),
                    right: Box::new(right),
                },
                span,
            );
        }

        Ok(left)
    }

    /// Parse `not a`, which binds looser than `==`: `not a == b` is `not (a == b)`
    fn parse_not_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        if self.match_token(TokenKind::Not).is_some() {
            let op_span = self.tokens[self.pos - 1].span;
            let operand = self.parse_not_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Unary {
                    op: Spanned::new(UnaryOp::Not, op_span),
                    operand: Box::new(operand),
                },
                span,
            ));
        }
        self.parse_eq_expr()
    }

    /// Parse equality expression: a == b, a != b
    fn parse_eq_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let left = self.parse_cmp_expr()?;

        let op = if self.match_token(TokenKind::EqEq).is_some() {
            Some(BinOp::Eq)
        } else if self.match_token(TokenKind::BangEq).is_some() {
            Some(BinOp::Ne)
        } else {
            None
        };

        if let Some(op) = op {
            let op_span = self.tokens[self.pos - 1].span;
            let right = self.parse_cmp_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(op, op_span),
                    right: Box::new(right),
                },
                span,
            ));
        }

        Ok(left)
    }

    /// Parse comparison expression: a < b, a <= b, etc.
    fn parse_cmp_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let left = self.parse_pipe_expr()?;

        let op = if self.match_token(TokenKind::Lt).is_some() {
            Some(BinOp::Lt)
        } else if self.match_token(TokenKind::Le).is_some() {
            Some(BinOp::Le)
        } else if self.match_token(TokenKind::Gt).is_some() {
            Some(BinOp::Gt)
        } else if self.match_token(TokenKind::Ge).is_some() {
            Some(BinOp::Ge)
        } else {
            None
        };

        if let Some(op) = op {
            let op_span = self.tokens[self.pos - 1].span;
            let right = self.parse_pipe_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(op, op_span),
                    right: Box::new(right),
                },
                span,
            ));
        }

        Ok(left)
    }

    /// Parse concat expression: a ++ b (right-associative)
    fn parse_concat_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let left = self.parse_add_expr()?;

        if self.match_token(TokenKind::PlusPlus).is_some() {
            let op_span = self.tokens[self.pos - 1].span;
            // Right-associative: recurse
            let right = self.parse_concat_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(BinOp::Concat, op_span),
                    right: Box::new(right),
                },
                span,
            ));
        }

        Ok(left)
    }

    /// Parse additive expression: a + b, a - b
    fn parse_add_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut left = self.parse_mul_expr()?;

        loop {
            let op = if self.match_token(TokenKind::Plus).is_some() {
                Some(BinOp::Add)
            } else if self.match_token(TokenKind::Minus).is_some() {
                Some(BinOp::Sub)
            } else {
                None
            };

            if let Some(op) = op {
                let op_span = self.tokens[self.pos - 1].span;
                let right = self.parse_mul_expr()?;
                let span = self.span_from(start);
                left = Spanned::new(
                    Expr::Binary {
                        left: Box::new(left),
                        op: Spanned::new(op, op_span),
                        right: Box::new(right),
                    },
                    span,
                );
            } else {
                break;
            }
        }

        Ok(left)
    }

    /// Parse multiplicative expression: a * b, a / b, a % b
    fn parse_mul_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut left = self.parse_unary_expr()?;

        loop {
            let op = if self.match_token(TokenKind::Star).is_some() {
                Some(BinOp::Mul)
            } else if self.match_token(TokenKind::Slash).is_some() {
                Some(BinOp::Div)
            } else if self.match_token(TokenKind::Percent).is_some() {
                Some(BinOp::Mod)
            } else {
                None
            };

            if let Some(op) = op {
                let op_span = self.tokens[self.pos - 1].span;
                let right = self.parse_unary_expr()?;
                let span = self.span_from(start);
                left = Spanned::new(
                    Expr::Binary {
                        left: Box::new(left),
                        op: Spanned::new(op, op_span),
                        right: Box::new(right),
                    },
                    span,
                );
            } else {
                break;
            }
        }

        Ok(left)
    }

    /// Parse unary expression: -count
    fn parse_unary_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;

        if self.match_token(TokenKind::Minus).is_some() {
            let op_span = self.tokens[self.pos - 1].span;
            let operand = self.parse_unary_expr()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Expr::Unary {
                    op: Spanned::new(UnaryOp::Neg, op_span),
                    operand: Box::new(operand),
                },
                span,
            ));
        }

        self.parse_postfix_expr()
    }

    /// Parse postfix expression: f(x), obj.field, arr[i]
    fn parse_postfix_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut expr = self.parse_primary_expr()?;

        loop {
            if self.match_token(TokenKind::LParen).is_some() {
                let mut args = Vec::new();
                if !self.check(TokenKind::RParen) {
                    loop {
                        let hole = self.check(TokenKind::Underscore)
                            && (self.check_ahead(1, TokenKind::Comma) || self.check_ahead(1, TokenKind::RParen));
                        args.push(if hole {
                            Arg::Hole(self.advance().span)
                        } else {
                            Arg::Expr(self.parse_expr()?)
                        });
                        if self.match_token(TokenKind::Comma).is_none() {
                            break;
                        }
                    }
                }
                self.expect(TokenKind::RParen)?;
                let span = self.span_from(start);
                expr = Spanned::new(
                    Expr::Call {
                        callee: Box::new(expr),
                        args,
                    },
                    span,
                );
            } else if self.match_token(TokenKind::Dot).is_some() {
                let field = self.parse_ident()?;
                let span = self.span_from(start);
                expr = Spanned::new(
                    Expr::Field {
                        object: Box::new(expr),
                        field,
                    },
                    span,
                );
            } else if self.match_token(TokenKind::Question).is_some() {
                let span = self.span_from(start);
                expr = Spanned::new(Expr::Try { inner: Box::new(expr) }, span);
            } else if self.match_token(TokenKind::LBracket).is_some() {
                let index = self.parse_expr()?;
                self.expect(TokenKind::RBracket)?;
                let span = self.span_from(start);
                expr = Spanned::new(
                    Expr::Index {
                        object: Box::new(expr),
                        index: Box::new(index),
                    },
                    span,
                );
            } else {
                break;
            }
        }

        Ok(expr)
    }

    /// Parse primary expression.
    fn parse_primary_expr(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;

        match self.peek() {
            TokenKind::Int => {
                let token = self.advance();
                let value: i64 = token
                    .lexeme
                    .parse()
                    .map_err(|_| ParseError::InvalidNumber { span: token.span })?;
                let span = token.span;
                Ok(Spanned::new(Expr::Lit(Literal::Int(value)), span))
            }
            TokenKind::Float => {
                let token = self.advance();
                let value: f64 = token.lexeme.parse().unwrap();
                let span = token.span;
                Ok(Spanned::new(Expr::Lit(Literal::Float(value)), span))
            }
            TokenKind::String => {
                let token = self.advance();
                let span = token.span;
                Ok(Spanned::new(Expr::Lit(Literal::String(token.lexeme.clone())), span))
            }
            TokenKind::StringStart => self.parse_interpolated_string(),
            TokenKind::Char => {
                let token = self.advance();
                let ch = token.lexeme.chars().next().unwrap();
                let span = token.span;
                Ok(Spanned::new(Expr::Lit(Literal::Char(ch)), span))
            }
            TokenKind::Ident => {
                let name = self.parse_ident()?;
                let span = name.span;
                Ok(Spanned::new(Expr::Var(name), span))
            }
            TokenKind::TypeIdent if matches!(self.current().lexeme.as_str(), "True" | "False") => {
                let token = self.advance();
                let value = token.lexeme == "True";
                Ok(Spanned::new(Expr::Lit(Literal::Bool(value)), token.span))
            }
            TokenKind::TypeIdent => {
                let name = self.parse_qualified_name()?;
                if self.check(TokenKind::LBrace) {
                    self.advance();
                    let mut fields = Vec::new();

                    if !self.check(TokenKind::RBrace) {
                        loop {
                            let field_start = self.current().span.start;
                            let field_name = self.parse_ident()?;
                            self.expect_field_value()?;
                            let value = self.parse_expr()?;
                            let field_span = self.span_from(field_start);
                            fields.push(FieldInit::new(field_name, value, field_span));

                            if self.match_token(TokenKind::Comma).is_none() {
                                break;
                            }
                            if self.check(TokenKind::RBrace) {
                                break;
                            }
                        }
                    }

                    self.expect(TokenKind::RBrace)?;
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Expr::Record { name, fields }, span));
                }

                let span = self.span_from(start);
                let expr = match name.module {
                    Some(module) => Expr::Field {
                        object: Box::new(Spanned::new(Expr::Var(module.clone()), module.span)),
                        field: name.name,
                    },
                    None => Expr::Var(name.name),
                };
                Ok(Spanned::new(expr, span))
            }

            // Parenthesized expression, unit, or tuple
            TokenKind::LParen => {
                self.advance();

                if self.match_token(TokenKind::RParen).is_some() {
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Expr::Lit(Literal::Unit), span));
                }

                let first = self.parse_expr()?;
                if self.match_token(TokenKind::Comma).is_some() {
                    let mut elements = vec![first];
                    elements.push(self.parse_expr()?);
                    while self.match_token(TokenKind::Comma).is_some() {
                        elements.push(self.parse_expr()?);
                    }
                    self.expect(TokenKind::RParen)?;
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Expr::Tuple { elements }, span));
                }

                self.expect(TokenKind::RParen)?;
                let span = self.span_from(start);
                Ok(Spanned::new(Expr::Paren { inner: Box::new(first) }, span))
            }
            TokenKind::LBracket => {
                self.advance();
                if self.match_token(TokenKind::RBracket).is_some() {
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Expr::List { elements: vec![] }, span));
                }
                let first = self.parse_expr()?;

                let mut elements = vec![first];
                let mut tail = None;
                while self.match_token(TokenKind::Comma).is_some() {
                    if self.match_token(TokenKind::DotDot).is_some() {
                        tail = Some(self.parse_expr()?);
                        break;
                    }
                    elements.push(self.parse_expr()?);
                }

                self.expect(TokenKind::RBracket)?;
                let span = self.span_from(start);
                let Some(tail) = tail else {
                    return Ok(Spanned::new(Expr::List { elements }, span));
                };
                let cons = elements.into_iter().rev().fold(tail, |tail, head| {
                    let node = Expr::Binary {
                        left: Box::new(head),
                        op: Spanned::new(BinOp::Cons, span),
                        right: Box::new(tail),
                    };
                    Spanned::new(node, span)
                });
                Ok(cons)
            }
            TokenKind::LBrace => {
                self.advance();
                let base = self.parse_expr()?;
                self.expect(TokenKind::Pipe)?;

                let mut updates = Vec::new();
                loop {
                    let field_start = self.current().span.start;
                    let name = self.parse_ident()?;
                    self.expect_field_value()?;
                    let value = self.parse_expr()?;
                    let field_span = self.span_from(field_start);
                    updates.push(FieldInit::new(name, value, field_span));

                    if self.match_token(TokenKind::Comma).is_none() {
                        break;
                    }
                }

                self.expect(TokenKind::RBrace)?;
                let span = self.span_from(start);
                Ok(Spanned::new(
                    Expr::RecordUpdate {
                        base: Box::new(base),
                        updates,
                    },
                    span,
                ))
            }

            _ => Err(self.unexpected("expression")),
        }
    }

    /// Parse `"a {x} b"`, desugared to `"a " ++ __show(x) ++ " b"`.
    fn parse_interpolated_string(&mut self) -> ParseResult<Spanned<Expr>> {
        let start = self.current().span.start;
        let mut parts = Vec::new();

        loop {
            let token = self.advance();
            let kind = token.kind;
            if !token.lexeme.is_empty() {
                parts.push(Spanned::new(
                    Expr::Lit(Literal::String(token.lexeme.clone())),
                    token.span,
                ));
            }
            if kind == TokenKind::StringEnd {
                break;
            }

            let hole = self.parse_expr()?;
            let span = hole.span;
            parts.push(Spanned::new(
                Expr::Call {
                    callee: Box::new(Spanned::new(Expr::Var(Ident::new(SHOW_ALIAS, span)), span)),
                    args: vec![Arg::Expr(hole)],
                },
                span,
            ));

            if !self.check(TokenKind::StringMid) && !self.check(TokenKind::StringEnd) {
                return Err(self.unexpected("'}'"));
            }
        }

        let span = self.span_from(start);
        self.sugar.insert((span, Sugar::Interpolation));
        let mut parts = parts.into_iter().rev();
        let last = parts.next().expect("an interpolated string has at least one hole");
        let expr = parts.fold(last, |right, left| {
            Spanned::new(
                Expr::Binary {
                    left: Box::new(left),
                    op: Spanned::new(BinOp::Concat, span),
                    right: Box::new(right),
                },
                span,
            )
        });
        Ok(Spanned::new(expr.node, span))
    }

    fn parse_pattern(&mut self) -> ParseResult<Spanned<Pattern>> {
        self.parse_pattern_or()
    }

    fn parse_pattern_or(&mut self) -> ParseResult<Spanned<Pattern>> {
        let start = self.current().span.start;
        let left = self.parse_pattern_primary()?;

        if self.match_token(TokenKind::Pipe).is_some() {
            let right = self.parse_pattern_or()?;
            let span = self.span_from(start);
            return Ok(Spanned::new(
                Pattern::Or {
                    left: Box::new(left),
                    right: Box::new(right),
                },
                span,
            ));
        }

        Ok(left)
    }

    /// Parse primary pattern.
    fn parse_pattern_primary(&mut self) -> ParseResult<Spanned<Pattern>> {
        let start = self.current().span.start;

        match self.peek() {
            TokenKind::Underscore => {
                self.advance();
                let span = self.span_from(start);
                Ok(Spanned::new(Pattern::Wildcard, span))
            }
            TokenKind::Int => {
                let token = self.advance();
                let value: i64 = token
                    .lexeme
                    .parse()
                    .map_err(|_| ParseError::InvalidNumber { span: token.span })?;
                let span = token.span;
                Ok(Spanned::new(Pattern::Lit(Literal::Int(value)), span))
            }
            TokenKind::Float => {
                let token = self.advance();
                let value: f64 = token.lexeme.parse().unwrap();
                let span = token.span;
                Ok(Spanned::new(Pattern::Lit(Literal::Float(value)), span))
            }
            TokenKind::String => {
                let token = self.advance();
                let span = token.span;
                Ok(Spanned::new(Pattern::Lit(Literal::String(token.lexeme.clone())), span))
            }
            TokenKind::Char => {
                let token = self.advance();
                let ch = token.lexeme.chars().next().unwrap();
                let span = token.span;
                Ok(Spanned::new(Pattern::Lit(Literal::Char(ch)), span))
            }
            TokenKind::Ident => {
                let name = self.parse_ident()?;
                let span = name.span;
                Ok(Spanned::new(Pattern::Var(name), span))
            }
            TokenKind::TypeIdent if matches!(self.current().lexeme.as_str(), "True" | "False") => {
                let token = self.advance();
                let value = token.lexeme == "True";
                Ok(Spanned::new(Pattern::Lit(Literal::Bool(value)), token.span))
            }
            TokenKind::TypeIdent => {
                let name = self.parse_qualified_name()?;

                if self.match_token(TokenKind::LParen).is_some() {
                    let mut args = Vec::new();
                    if !self.check(TokenKind::RParen) {
                        loop {
                            args.push(self.parse_pattern()?);
                            if self.match_token(TokenKind::Comma).is_none() {
                                break;
                            }
                        }
                    }
                    self.expect(TokenKind::RParen)?;
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Pattern::Constructor { name, args }, span));
                }

                if self.check(TokenKind::LBrace) {
                    self.advance();
                    let mut fields = Vec::new();

                    if !self.check(TokenKind::RBrace) {
                        loop {
                            let field_start = self.current().span.start;
                            let field_name = self.parse_ident()?;

                            let pattern = if self.match_token(TokenKind::Eq).is_some() {
                                Some(self.parse_pattern()?)
                            } else if self.check(TokenKind::Colon) {
                                return Err(self.unexpected(FIELD_VALUE));
                            } else {
                                None
                            };

                            let field_span = self.span_from(field_start);
                            fields.push(FieldPattern::new(field_name, pattern, field_span));

                            if self.match_token(TokenKind::Comma).is_none() {
                                break;
                            }
                            if self.check(TokenKind::RBrace) {
                                break;
                            }
                        }
                    }

                    self.expect(TokenKind::RBrace)?;
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Pattern::Record { name, fields }, span));
                }

                let span = self.span_from(start);
                Ok(Spanned::new(Pattern::Constructor { name, args: Vec::new() }, span))
            }
            TokenKind::LParen => {
                self.advance();

                if self.match_token(TokenKind::RParen).is_some() {
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Pattern::Lit(Literal::Unit), span));
                }

                let first = self.parse_pattern()?;

                if self.match_token(TokenKind::Comma).is_some() {
                    let mut elements = vec![first];
                    elements.push(self.parse_pattern()?);
                    while self.match_token(TokenKind::Comma).is_some() {
                        elements.push(self.parse_pattern()?);
                    }
                    self.expect(TokenKind::RParen)?;
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Pattern::Tuple { elements }, span));
                }

                self.expect(TokenKind::RParen)?;
                Ok(first)
            }
            TokenKind::LBracket => {
                self.advance();

                if self.match_token(TokenKind::RBracket).is_some() {
                    let span = self.span_from(start);
                    return Ok(Spanned::new(Pattern::List { elements: vec![] }, span));
                }

                let first = self.parse_pattern_primary()?;
                let mut elements = vec![first];
                let mut tail = None;
                while self.match_token(TokenKind::Comma).is_some() {
                    if self.match_token(TokenKind::DotDot).is_some() {
                        tail = Some(if self.check(TokenKind::RBracket) {
                            Spanned::new(Pattern::Wildcard, self.tokens[self.pos - 1].span)
                        } else if self.check(TokenKind::Ident) {
                            let rest = self.parse_ident()?;
                            let span = rest.span;
                            Spanned::new(Pattern::Var(rest), span)
                        } else {
                            return Err(self.unexpected(LIST_REST));
                        });
                        break;
                    }
                    elements.push(self.parse_pattern_primary()?);
                }
                if let Some(tail) = tail {
                    self.expect(TokenKind::RBracket)?;
                    let span = self.span_from(start);
                    let cons = elements.into_iter().rev().fold(tail, |tail, head| {
                        let node = Pattern::Cons {
                            head: Box::new(head),
                            tail: Box::new(tail),
                        };
                        Spanned::new(node, span)
                    });
                    return Ok(cons);
                }
                self.expect(TokenKind::RBracket)?;
                let span = self.span_from(start);
                Ok(Spanned::new(Pattern::List { elements }, span))
            }

            _ => Err(self.unexpected("pattern")),
        }
    }

    /// Parse a lowercase identifier.
    fn parse_ident(&mut self) -> ParseResult<Ident> {
        if self.check(TokenKind::Ident) {
            let token = self.advance();
            Ok(Ident::new(&token.lexeme, token.span))
        } else {
            Err(self.unexpected("identifier"))
        }
    }

    /// Parse an uppercase identifier.
    fn parse_type_ident(&mut self) -> ParseResult<Ident> {
        if self.check(TokenKind::TypeIdent) {
            let token = self.advance();
            Ok(Ident::new(&token.lexeme, token.span))
        } else {
            Err(self.unexpected("type name"))
        }
    }

    fn parse_qualified_name(&mut self) -> ParseResult<QualifiedName> {
        let first = self.parse_type_ident()?;
        if self.check(TokenKind::Dot) && self.check_ahead(1, TokenKind::TypeIdent) {
            self.advance();
            let name = self.parse_type_ident()?;
            return Ok(QualifiedName {
                module: Some(first),
                name,
            });
        }
        Ok(QualifiedName {
            module: None,
            name: first,
        })
    }

    /// A type name that also names a constructor, which can't be `True` or `False`
    // TODO(gtr): `True` and `False` parse as literals while `Bool` is built in. A module can't declare its own `True` or
    // `False` constructor, and the prelude can't define `type Bool = | False | True;`, until `Bool` becomes an
    // ordinary prelude type
    fn parse_constructor_name(&mut self) -> ParseResult<Ident> {
        if matches!(self.current().lexeme.as_str(), "True" | "False") {
            return Err(self.unexpected("constructor name"));
        }
        self.parse_type_ident()
    }

    /// Parse any identifier.
    fn parse_ident_any(&mut self) -> ParseResult<Ident> {
        if self.check(TokenKind::Ident) || self.check(TokenKind::TypeIdent) {
            let token = self.advance();
            Ok(Ident::new(&token.lexeme, token.span))
        } else {
            Err(self.unexpected("identifier"))
        }
    }
}
