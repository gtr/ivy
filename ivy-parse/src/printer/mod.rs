mod doc;
mod spelling;
#[cfg(test)]
pub(crate) mod tests;

use std::collections::HashSet;
use std::ptr;

use ivy_syntax::decl::{ImportKind, TraitItem, Variant};
use ivy_syntax::{
    Arg, BinOp, Decl, Expr, FieldInit, FnBody, FnDecl, Ident, Literal, MatchArm, Param, Pattern, Program, Span,
    Spanned, TypeBody, TypeExpr, UnaryOp,
};

use crate::error::ParseResult;
use crate::parser::{parse_keeping_surface, Parsed, Sugar};
use doc::{concat, group, nest, render, shared, text, Doc};

const WIDTH: usize = 120;

pub fn format(source: &str) -> ParseResult<String> {
    Ok(print(source, parse_keeping_surface(source)?))
}

fn print(source: &str, parsed: Parsed) -> String {
    let mut printer = Printer {
        source,
        comments: parsed.comments,
        next_comment: 0,
        sugar: parsed.sugar,
    };
    let doc = printer.program(&parsed.program);
    let out = render(&doc, WIDTH);
    let out = out.trim_end();
    if out.is_empty() {
        String::new()
    } else {
        format!("{out}\n")
    }
}

struct Printer<'a> {
    source: &'a str,
    comments: Vec<Span>,
    next_comment: usize,
    sugar: HashSet<(Span, Sugar)>,
}

impl Printer<'_> {
    fn program(&mut self, program: &Program) -> Doc {
        let decls = self.vertical(&program.declarations, |decl| decl.span, Self::decl);
        concat([decls, self.closing_comments(usize::MAX)])
    }

    fn is(&self, span: Span, sugar: Sugar) -> bool {
        self.sugar.contains(&(span, sugar))
    }

    fn comments(&mut self, pos: usize) -> Doc {
        self.take_comments(pos, Placement::BeforeCode)
    }

    /// The comments before `pos` that follow code on the same line, which go before a line break
    fn trailing_comments(&mut self, pos: usize) -> Doc {
        self.take_comments(pos, Placement::BeforeLineBreak)
    }

    /// The comments between the last item of a construct and its closing token at `pos`
    fn closing_comments(&mut self, pos: usize) -> Doc {
        concat([self.trailing_comments(pos), self.comments(pos)])
    }

    fn take_comments(&mut self, pos: usize, placement: Placement) -> Doc {
        let mut docs = Vec::new();
        while let Some(&span) = self.comments.get(self.next_comment) {
            let line_start = self.source[..span.start].rfind('\n').map_or(0, |newline| newline + 1);
            let own_line = self.source[line_start..span.start].trim().is_empty();
            if span.start >= pos || (own_line && placement == Placement::BeforeLineBreak) {
                break;
            }
            self.next_comment += 1;
            let comment = self.source[span.start..span.end].trim_end();
            if own_line {
                let before = if self.blank_line_before(span.start) {
                    Doc::BlankLine
                } else {
                    Doc::HardLine
                };
                docs.extend([before, text(comment), Doc::HardLine]);
            } else if comment.starts_with("--") || comment.contains('\n') {
                docs.extend([Doc::TrailingComment(format!(" {comment}")), Doc::HardLine]);
            } else if placement == Placement::BeforeLineBreak {
                docs.extend([text(" "), text(comment)]);
            } else {
                docs.extend([text(comment), text(" ")]);
            }
        }
        concat(docs)
    }

    fn has_comments_before(&self, pos: usize) -> bool {
        self.comments
            .get(self.next_comment)
            .is_some_and(|span| span.start < pos)
    }

    /// Where `token` is, searching from `from` and skipping comments; 0 when the source doesn't have it
    fn token_after(&self, from: usize, token: &str) -> usize {
        let mut at = from;
        while let Some(found) = self.source.get(at..).and_then(|rest| rest.find(token)) {
            let found = at + found;
            match self
                .comments
                .iter()
                .find(|span| span.start <= found && found < span.end)
            {
                Some(comment) => at = comment.end,
                None => return found,
            }
        }
        0
    }

    fn blank_line_before(&self, pos: usize) -> bool {
        let mut before = &self.source[..pos];
        // A match arm, variant or guard starts after its `|`
        if let Some(bar) = before.trim_end().strip_suffix('|') {
            before = bar;
        }
        let code = before.trim_end();
        !code.is_empty() && before[code.len()..].matches('\n').count() >= 2
    }

    fn vertical<T>(&mut self, items: &[T], span: impl Fn(&T) -> Span, print: impl Fn(&mut Self, &T) -> Doc) -> Doc {
        let mut docs = Vec::new();
        for (index, item) in items.iter().enumerate() {
            let start = span(item).start;
            docs.extend([self.trailing_comments(start), Doc::HardLine]);
            let printed_before = self.next_comment;
            docs.push(self.comments(start));
            if (index > 0 || self.next_comment > printed_before) && self.blank_line_before(start) {
                docs.push(Doc::BlankLine);
            }
            docs.push(print(self, item));
        }
        concat(docs)
    }

    fn block<T>(
        &mut self,
        open: &str,
        items: &[T],
        span: impl Fn(&T) -> Span,
        print: impl Fn(&mut Self, &T) -> Doc,
        close_pos: usize,
    ) -> Doc {
        let empty = items.is_empty();
        let items = self.vertical(items, span, print);
        let printed_before = self.next_comment;
        let trailing = self.closing_comments(close_pos);
        if empty && self.next_comment == printed_before {
            return text(format!("{open} {{}}"));
        }
        concat([
            text(format!("{open} {{")),
            nest(concat([items, trailing])),
            Doc::HardLine,
            text("}"),
        ])
    }

    /// Whether the author broke the line between the opening bracket at `open` and the first item
    fn breaks_after(&self, open: usize, first: Option<Span>) -> Break {
        let broken = first.is_some_and(|first| {
            self.source
                .get(open..first.start)
                .is_some_and(|between| between.contains('\n'))
        });
        if broken {
            Break::Always
        } else {
            Break::IfNeeded
        }
    }

    /// Comma-separated items between `open` and `close`, one per line when they don't fit; `inside` is the line
    /// next to the brackets: `SoftLine` for `(a, b)`, `Line` for `{ a, b }`
    fn delimited(
        &mut self,
        open: Doc,
        items: Vec<Doc>,
        inside: Doc,
        close_pos: usize,
        close: &str,
        breaks: Break,
    ) -> Doc {
        let trailing = self.closing_comments(close_pos);
        if items.is_empty() {
            return concat([open, trailing, text(close)]);
        }
        let (inside, separator) = match breaks {
            Break::IfNeeded => (inside, concat([text(","), Doc::Line])),
            Break::Always => (Doc::KeptLine, concat([text(","), Doc::KeptLine])),
        };
        group(concat([
            open,
            nest(concat([inside.clone(), separated(items, &separator), trailing])),
            inside,
            text(close),
        ]))
    }

    /// `head` followed by `body`, which moves to an indented line of its own when it doesn't fit
    fn hang(&mut self, head: Doc, body: &Spanned<Expr>) -> Doc {
        let commented = self.has_comments_before(body.span.start);
        let let_in = self.is(body.span, Sugar::LetIn);
        let printed = shared(self.expr(body));
        let hugged = concat([text(" "), printed.clone()]);
        let hung = group(nest(concat([Doc::Line, printed.clone()])));
        let tail = match &body.node {
            _ if commented => hung,
            Expr::List { .. } | Expr::Tuple { .. } | Expr::Record { .. } => hugged,
            Expr::Match { .. } => Doc::Choice(Box::new(hugged), Box::new(hung)),
            Expr::Do { .. } if !let_in => Doc::Choice(Box::new(hugged), Box::new(hung)),
            Expr::Call { .. } | Expr::RecordUpdate { .. } => Doc::Hang(Box::new(printed)),
            _ => hung,
        };
        concat([head, tail])
    }

    fn decl(&mut self, decl: &Spanned<Decl>) -> Doc {
        match &decl.node {
            Decl::Module { name } => text(format!("module {name};")),
            Decl::Import { path, kind } => {
                let path = joined(path, ".");
                text(match kind {
                    ImportKind::Qualified => format!("import {path};"),
                    ImportKind::Alias(alias) => format!("import {path} as {alias};"),
                    ImportKind::All => format!("from {path} import *;"),
                    ImportKind::Items(items) => format!("from {path} import {};", joined(items, ", ")),
                })
            }
            Decl::Type {
                is_pub,
                name,
                params,
                body,
            } => {
                let newtype = self.is(decl.span, Sugar::Newtype);
                let keyword = if newtype { "newtype" } else { "type" };
                let head = text(format!(
                    "{}{keyword} {name}{} =",
                    visibility(*is_pub),
                    type_params(params)
                ));
                let body = match body {
                    TypeBody::Sum(variants) if newtype => concat([text(" "), ty(&variants[0].fields[0])]),
                    TypeBody::Sum(variants) => {
                        let variant_text = |variant: &Variant| match variant.fields.as_slice() {
                            [] => variant.name.to_string(),
                            fields => format!("{}({})", variant.name, types(fields)),
                        };
                        let spaced = variants
                            .iter()
                            .skip(1)
                            .any(|variant| self.blank_line_before(variant.span.start));
                        let flat = !spaced && !self.has_comments_before(decl.span.end);
                        let vertical = nest(self.vertical(
                            variants,
                            |variant| variant.span,
                            |_, variant| text(format!("| {}", variant_text(variant))),
                        ));
                        if flat {
                            let line = variants.iter().map(variant_text).collect::<Vec<_>>().join(" | ");
                            // A lone constructor without fields needs its `|`, or it reads as an alias
                            let bar = if matches!(variants.as_slice(), [only] if only.fields.is_empty()) {
                                "| "
                            } else {
                                ""
                            };
                            Doc::Choice(Box::new(text(format!(" {bar}{line}"))), Box::new(vertical))
                        } else {
                            vertical
                        }
                    }
                    TypeBody::Record(fields) => {
                        let mut items = Vec::new();
                        for field in fields {
                            let comments = self.comments(field.span.start);
                            items.push(concat([comments, text(format!("{}: ", field.name)), ty(&field.ty)]));
                        }
                        let from = fields.last().map_or(name.span.end, |field| field.span.end);
                        let close = self.token_after(from, "}");
                        let first = fields.first().map(|field| field.span);
                        let breaks = self.breaks_after(self.token_after(name.span.end, "{"), first);
                        let body = self.delimited(text("{"), items, Doc::Line, close, "}", breaks);
                        concat([text(" "), body])
                    }
                    TypeBody::Alias(alias) => concat([text(" "), ty(alias)]),
                };
                group(concat([head, body, text(";")]))
            }
            Decl::Trait {
                is_pub,
                name,
                params,
                items,
                span,
            } => {
                let open = format!("{}trait {name}{}", visibility(*is_pub), type_params(params));
                let item_span = |item: &TraitItem| match item {
                    TraitItem::Signature { span, .. } => *span,
                    TraitItem::DefaultImpl(fn_decl) => fn_decl.span,
                };
                self.block(&open, items, item_span, Self::trait_item, span.end)
            }
            Decl::Impl {
                trait_name,
                for_type,
                where_clause,
                methods,
                span,
            } => {
                let constraints: Vec<_> = where_clause
                    .iter()
                    .map(|constraint| format!("{}<{}>", constraint.trait_name, type_text(&constraint.type_arg)))
                    .collect();
                let where_clause = if constraints.is_empty() {
                    String::new()
                } else {
                    format!(" where {}", constraints.join(", "))
                };
                let open = format!("impl {trait_name} for {}{where_clause}", type_text(for_type));
                self.block(
                    &open,
                    methods,
                    |method| method.span,
                    |p, method| p.fn_decl(method),
                    span.end,
                )
            }
            Decl::Let { value, .. } if self.is(decl.span, Sugar::TopLevelExpr) => concat([self.expr(value), text(";")]),
            Decl::Let {
                is_pub,
                is_mut,
                pattern,
                ty: annotation,
                value,
            } => {
                let head = self.let_head(visibility(*is_pub), *is_mut, pattern, annotation.as_ref());
                concat([self.hang(head, value), text(";")])
            }
            Decl::Fn(fn_decl) => self.fn_decl(fn_decl),
            Decl::TypeSig { is_pub, name, ty, span } => {
                let keyword = if self.is(*span, Sugar::LetSig) { "let" } else { "fn" };
                text(format!("{}{keyword} {name} :: {};", visibility(*is_pub), type_text(ty)))
            }
            Decl::Measure { is_pub, name } => text(format!("{}measure {name};", visibility(*is_pub))),
        }
    }

    fn trait_item(&mut self, item: &TraitItem) -> Doc {
        match item {
            TraitItem::Signature {
                name,
                as_written: Some((params, return_ty)),
                ..
            } => {
                let params = self.params(params, name.span.end);
                concat([
                    text(format!("fn {name}")),
                    params,
                    return_type(return_ty.as_ref()),
                    text(";"),
                ])
            }
            TraitItem::Signature { name, ty, .. } => text(format!("fn {name}: {};", type_text(ty))),
            TraitItem::DefaultImpl(fn_decl) => self.fn_decl(fn_decl),
        }
    }

    fn fn_decl(&mut self, fn_decl: &FnDecl) -> Doc {
        let head = concat([
            text(format!("{}fn {}", visibility(fn_decl.is_pub), fn_decl.name)),
            self.params(&fn_decl.params, fn_decl.name.span.end),
            return_type(fn_decl.return_ty.as_ref()),
        ]);
        let clause = match &fn_decl.body {
            FnBody::Expr(body) => self.hang(concat([head, text(" =>")]), body),
            FnBody::Guarded(guarded) => {
                let head = self.guarded(head, &guarded.guard);
                self.hang(head, &guarded.body)
            }
        };
        concat([clause, text(";")])
    }

    fn params(&mut self, params: &[Param], from: usize) -> Doc {
        let close = self.token_after(params.last().map_or(from, |param| param.span.end), ")");
        let params = params.iter().map(|param| self.param(param)).collect();
        self.delimited(text("("), params, Doc::SoftLine, close, ")", Break::IfNeeded)
    }

    fn param(&mut self, param: &Param) -> Doc {
        let pattern = self.pattern(&param.pattern);
        concat([pattern, return_type(param.ty.as_ref())])
    }

    fn let_head(
        &mut self,
        visibility: &str,
        is_mut: bool,
        pattern: &Spanned<Pattern>,
        annotation: Option<&Spanned<TypeExpr>>,
    ) -> Doc {
        let mutable = if is_mut { "mut " } else { "" };
        concat([
            text(format!("{visibility}let {mutable}")),
            self.pattern(pattern),
            return_type(annotation),
            text(" ="),
        ])
    }

    fn expr(&mut self, expr: &Spanned<Expr>) -> Doc {
        let comments = self.comments(expr.span.start);
        concat([comments, self.expr_node(expr)])
    }

    fn expr_node(&mut self, expr: &Spanned<Expr>) -> Doc {
        match &expr.node {
            Expr::Lit(literal) => text(literal_text(literal)),
            Expr::Var(name) => text(name.name.clone()),
            Expr::Binary { .. } | Expr::Call { .. } if self.is(expr.span, Sugar::Interpolation) => {
                self.interpolation(expr)
            }
            Expr::Binary { op, .. } if op.node == BinOp::Cons => {
                let mut heads = Vec::new();
                let mut tail = expr;
                while let Expr::Binary { left, op, right } = &tail.node {
                    if op.node != BinOp::Cons {
                        break;
                    }
                    heads.push(self.expr(left));
                    tail = right;
                }
                let tail = self.expr(tail);
                spelling::cons(heads, Some(tail))
            }
            Expr::Binary { .. } => self.binary(expr),
            Expr::Unary { op, operand } => {
                let prefix = match op.node {
                    UnaryOp::Neg if matches!(&operand.node, Expr::Unary { op, .. } if op.node == UnaryOp::Neg) => "- ",
                    UnaryOp::Neg => "-",
                    UnaryOp::Not => spelling::NOT,
                };
                concat([text(prefix), self.expr(operand)])
            }
            Expr::Let {
                is_mut,
                pattern,
                ty: annotation,
                value,
            } => {
                let head = self.let_head("", *is_mut, pattern, annotation.as_deref());
                self.hang(head, value)
            }
            Expr::Assign { target, value } => {
                let target = self.expr(target);
                self.hang(concat([target, text(" =")]), value)
            }
            Expr::If { .. } => {
                let mut docs = Vec::new();
                let mut branches = 0;
                let mut branch = expr;
                while let Expr::If {
                    condition,
                    then_branch,
                    else_branch,
                } = &branch.node
                {
                    if branches > 0 {
                        let start = branch.span.start;
                        docs.extend([self.trailing_comments(start), Doc::HardLine, self.comments(start)]);
                        docs.push(text("else "));
                    }
                    docs.extend([text("if "), self.expr(condition)]);
                    docs.push(self.hang(text(" then"), then_branch));
                    branch = else_branch;
                    branches += 1;
                }
                let separator = if branches > 1 { Doc::HardLine } else { Doc::Line };
                docs.extend([separator, self.hang(text("else"), branch)]);
                group(concat(docs))
            }
            Expr::Match { scrutinee, arms } => {
                let scrutinee = self.expr(scrutinee);
                let empty = arms.is_empty();
                let arms = self.vertical(arms, |arm| arm.span, Self::arm);
                let trailing = self.closing_comments(expr.span.end);
                let end = if empty {
                    text(" end")
                } else {
                    concat([Doc::HardLine, text("end")])
                };
                concat([
                    text("match "),
                    scrutinee,
                    text(" with"),
                    nest(concat([arms, trailing])),
                    end,
                ])
            }
            Expr::Lambda {
                params,
                return_ty,
                body,
            } => {
                let head = concat([
                    text("fn "),
                    self.params(params, expr.span.start),
                    return_type(return_ty.as_deref()),
                    text(" =>"),
                ]);
                self.hang(head, body)
            }
            Expr::Pipe { .. } => {
                let mut stages = Vec::new();
                let mut input = expr;
                while let Expr::Pipe { input: earlier, stage } = &input.node {
                    stages.push(&**stage);
                    input = earlier;
                }
                let input = self.expr(input);
                let mut docs = Vec::new();
                for stage in stages.into_iter().rev() {
                    docs.extend([Doc::Line, text("|> "), self.expr(stage)]);
                }
                group(concat([input, nest(concat(docs))]))
            }
            Expr::Call { callee, args } => {
                let breaks = self.breaks_after(self.token_after(callee.span.end, "("), args.first().map(Arg::span));
                let callee = self.expr(callee);
                let printed: Vec<_> = args
                    .iter()
                    .map(|arg| match arg {
                        Arg::Expr(arg) => shared(self.expr(arg)),
                        Arg::Hole(span) => shared(concat([self.comments(span.start), text("_")])),
                    })
                    .collect();
                let delimited = self.delimited(text("("), printed.clone(), Doc::SoftLine, expr.span.end, ")", breaks);
                let hugs_lambda = matches!(
                    args.last(),
                    Some(Arg::Expr(Spanned {
                        node: Expr::Lambda { .. },
                        ..
                    }))
                );
                if breaks == Break::Always || !hugs_lambda {
                    return concat([callee, delimited]);
                }
                let hugged = concat([text("("), separated(printed, &text(", ")), text(")")]);
                concat([callee, Doc::Choice(Box::new(hugged), Box::new(delimited))])
            }
            Expr::Field { object, field } => concat([self.expr(object), text(format!(".{field}"))]),
            Expr::Index { object, index } => {
                let object = self.expr(object);
                concat([object, text("["), self.expr(index), text("]")])
            }
            Expr::Do { body } if self.is(expr.span, Sugar::LetIn) => {
                let binding = self.expr(&body[0]);
                let scope = self.expr(&body[1]);
                group(concat([binding, text(" in"), Doc::Line, scope]))
            }
            Expr::Do { body } => {
                let last = body.last();
                let print = |p: &mut Self, statement: &Spanned<Expr>| {
                    let printed = p.expr(statement);
                    if last.is_some_and(|last| ptr::eq(last, statement)) {
                        printed
                    } else {
                        concat([printed, text(";")])
                    }
                };
                self.block("do", body, |statement| statement.span, print, expr.span.end)
            }
            Expr::Tuple { elements } | Expr::List { elements } => {
                let (open, close) = if matches!(expr.node, Expr::Tuple { .. }) {
                    ("(", ")")
                } else {
                    ("[", "]")
                };
                let breaks = self.breaks_after(expr.span.start, elements.first().map(|element| element.span));
                let elements = elements.iter().map(|element| self.expr(element)).collect();
                self.delimited(text(open), elements, Doc::SoftLine, expr.span.end, close, breaks)
            }
            Expr::Record { name, fields } => {
                let breaks = self.breaks_after(
                    self.token_after(name.name.span.end, "{"),
                    fields.first().map(|field| field.span),
                );
                let fields = self.field_inits(fields);
                self.delimited(
                    text(format!("{name} {{")),
                    fields,
                    Doc::Line,
                    expr.span.end,
                    "}",
                    breaks,
                )
            }
            Expr::RecordUpdate { base, updates } => {
                let breaks = self.breaks_after(
                    self.token_after(base.span.end, "|"),
                    updates.first().map(|field| field.span),
                );
                let base = self.expr(base);
                let updates = self.field_inits(updates);
                let open = concat([text("{ "), base, text(" |")]);
                self.delimited(open, updates, Doc::Line, expr.span.end, "}", breaks)
            }
            Expr::Paren { inner } => concat([text("("), self.expr(inner), text(")")]),
            Expr::Try { inner } => concat([self.expr(inner), text("?")]),
        }
    }

    fn arm(&mut self, arm: &MatchArm) -> Doc {
        let head = concat([text("| "), self.pattern(&arm.pattern)]);
        let head = match &arm.guard {
            Some(guard) => self.guarded(head, guard),
            None => concat([head, text(format!(" {}", spelling::ARM_ARROW))]),
        };
        self.hang(head, &arm.body)
    }

    /// `head`, then `if guard =>`; comments before the guard go before `if`, which moves to an indented line
    fn guarded(&mut self, head: Doc, guard: &Spanned<Expr>) -> Doc {
        let separator = if self.has_comments_before(guard.span.start) {
            self.comments(guard.span.start)
        } else {
            text(" ")
        };
        let condition = self.expr(guard);
        concat([head, nest(separator), spelling::guard(condition)])
    }

    fn field_inits(&mut self, fields: &[FieldInit]) -> Vec<Doc> {
        fields
            .iter()
            .map(|field| {
                let comments = self.comments(field.span.start);
                let value = self.expr(&field.value);
                concat([
                    comments,
                    text(format!("{}{}", field.name, spelling::FIELD_VALUE)),
                    value,
                ])
            })
            .collect()
    }

    /// A chain of operators of one precedence, printed flat with one operand per line when it doesn't fit
    fn binary(&mut self, expr: &Spanned<Expr>) -> Doc {
        let mut first = expr;
        let mut rest = Vec::new();
        let level = match &expr.node {
            Expr::Binary { op, .. } => precedence(op.node),
            _ => unreachable!("only binary expressions are printed as operator chains"),
        };
        if level == Precedence::Concat {
            let mut operands = Vec::new();
            let mut node = expr;
            while let Expr::Binary { left, op, right } = &node.node {
                if op.node != BinOp::Concat || self.is(node.span, Sugar::Interpolation) {
                    break;
                }
                operands.push(&**left);
                node = right;
            }
            operands.push(node);
            first = operands[0];
            rest = operands[1..].iter().map(|operand| (BinOp::Concat, *operand)).collect();
        } else {
            while let Expr::Binary { left, op, right } = &first.node {
                if precedence(op.node) != level {
                    break;
                }
                rest.push((op.node, &**right));
                first = left;
            }
            rest.reverse();
        }
        let first = self.expr(first);
        let mut docs = Vec::new();
        for (op, operand) in rest {
            docs.extend([Doc::Line, text(format!("{op} ")), self.expr(operand)]);
        }
        group(concat([first, nest(concat(docs))]))
    }

    fn interpolation(&mut self, expr: &Spanned<Expr>) -> Doc {
        let mut parts = Vec::new();
        let mut node = expr;
        while let Expr::Binary { left, op, right } = &node.node {
            if op.node != BinOp::Concat || node.span != expr.span {
                break;
            }
            parts.push(&**left);
            node = right;
        }
        parts.push(node);

        let mut docs = vec![text("\"")];
        for (index, part) in parts.iter().enumerate() {
            match &part.node {
                Expr::Lit(Literal::String(s)) => docs.push(text(escape(s, '"'))),
                Expr::Call { args, .. } => {
                    let [Arg::Expr(shown)] = &args[..] else {
                        unreachable!("the parser wraps each interpolated expression in a call with one argument");
                    };
                    let hole_end = parts.get(index + 1).map_or(expr.span.end, |next| next.span.start);
                    docs.extend([text("{"), self.expr(shown)]);
                    if self.has_comments_before(hole_end) {
                        docs.extend([text(" "), self.comments(hole_end)]);
                    }
                    docs.push(text("}"));
                }
                _ => unreachable!("the parser builds interpolations from strings and shown holes"),
            }
        }
        docs.push(text("\""));
        concat(docs)
    }

    fn pattern(&mut self, pattern: &Spanned<Pattern>) -> Doc {
        let comments = self.comments(pattern.span.start);
        let printed = match &pattern.node {
            Pattern::Wildcard => text("_"),
            Pattern::Lit(literal) => text(literal_text(literal)),
            Pattern::Var(name) => text(name.name.clone()),
            Pattern::Constructor { name, args } if args.is_empty() => text(name.to_string()),
            Pattern::Constructor { name, args } => {
                let args = args.iter().map(|arg| self.pattern(arg)).collect();
                self.delimited(
                    text(format!("{name}(")),
                    args,
                    Doc::SoftLine,
                    pattern.span.end,
                    ")",
                    Break::IfNeeded,
                )
            }
            Pattern::Tuple { elements } => {
                let elements = elements.iter().map(|element| self.pattern(element)).collect();
                self.delimited(
                    text("("),
                    elements,
                    Doc::SoftLine,
                    pattern.span.end,
                    ")",
                    Break::IfNeeded,
                )
            }
            Pattern::List { elements } => {
                let elements = elements.iter().map(|element| self.primary_pattern(element)).collect();
                self.delimited(
                    text("["),
                    elements,
                    Doc::SoftLine,
                    pattern.span.end,
                    "]",
                    Break::IfNeeded,
                )
            }
            Pattern::Cons { .. } => {
                let mut heads = Vec::new();
                let mut tail = pattern;
                while let Pattern::Cons { head, tail: rest } = &tail.node {
                    heads.push(self.primary_pattern(head));
                    tail = rest;
                }
                let tail = match tail.node {
                    Pattern::Wildcard => None,
                    _ => Some(self.pattern(tail)),
                };
                spelling::cons(heads, tail)
            }
            Pattern::Record { name, fields } => {
                let fields = fields
                    .iter()
                    .map(|field| match &field.pattern {
                        Some(pattern) => {
                            let pattern = self.pattern(pattern);
                            concat([text(format!("{}{}", field.name, spelling::FIELD_VALUE)), pattern])
                        }
                        None => text(field.name.name.clone()),
                    })
                    .collect();
                self.delimited(
                    text(format!("{name} {{")),
                    fields,
                    Doc::Line,
                    pattern.span.end,
                    "}",
                    Break::IfNeeded,
                )
            }
            Pattern::Or { left, right } => {
                let left = match left.node {
                    Pattern::Or { .. } => concat([text("("), self.pattern(left), text(")")]),
                    _ => self.pattern(left),
                };
                concat([left, text(" | "), self.pattern(right)])
            }
        };
        concat([comments, printed])
    }

    /// A pattern where the grammar allows no `|` without parentheses
    fn primary_pattern(&mut self, pattern: &Spanned<Pattern>) -> Doc {
        match pattern.node {
            Pattern::Or { .. } => concat([text("("), self.pattern(pattern), text(")")]),
            _ => self.pattern(pattern),
        }
    }
}

#[derive(Clone, Copy, PartialEq)]
enum Break {
    IfNeeded,
    /// One item per line, as the author wrote it
    Always,
}

#[derive(Clone, Copy, PartialEq)]
enum Placement {
    BeforeCode,
    BeforeLineBreak,
}

#[derive(Clone, Copy, PartialEq)]
enum Precedence {
    Or,
    And,
    Equality,
    Comparison,
    Concat,
    Additive,
    Multiplicative,
}

fn precedence(op: BinOp) -> Precedence {
    match op {
        BinOp::Or => Precedence::Or,
        BinOp::And => Precedence::And,
        BinOp::Eq | BinOp::Ne => Precedence::Equality,
        BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => Precedence::Comparison,
        BinOp::Concat | BinOp::Cons => Precedence::Concat,
        BinOp::Add | BinOp::Sub => Precedence::Additive,
        BinOp::Mul | BinOp::Div | BinOp::Mod => Precedence::Multiplicative,
    }
}

fn separated(items: Vec<Doc>, separator: &Doc) -> Doc {
    let mut docs = Vec::new();
    for (index, item) in items.into_iter().enumerate() {
        if index > 0 {
            docs.push(separator.clone());
        }
        docs.push(item);
    }
    concat(docs)
}

fn visibility(is_pub: bool) -> &'static str {
    if is_pub {
        "pub "
    } else {
        ""
    }
}

fn joined(names: &[Ident], separator: &str) -> String {
    names
        .iter()
        .map(|name| name.name.as_str())
        .collect::<Vec<_>>()
        .join(separator)
}

fn type_params(params: &[Ident]) -> String {
    if params.is_empty() {
        String::new()
    } else {
        format!("<{}>", joined(params, ", "))
    }
}

fn return_type(annotation: Option<&Spanned<TypeExpr>>) -> Doc {
    match annotation {
        Some(annotation) => concat([text(": "), ty(annotation)]),
        None => concat([]),
    }
}

fn ty(ty: &Spanned<TypeExpr>) -> Doc {
    text(type_text(ty))
}

fn types(types: &[Spanned<TypeExpr>]) -> String {
    types.iter().map(type_text).collect::<Vec<_>>().join(", ")
}

fn type_text(ty: &Spanned<TypeExpr>) -> String {
    match &ty.node {
        TypeExpr::Named(name) => name.to_string(),
        TypeExpr::Var(name) => name.name.clone(),
        TypeExpr::Function { params, result } => {
            let params = match &params[..] {
                [Spanned {
                    node: TypeExpr::Named(_) | TypeExpr::Var(_) | TypeExpr::Apply { .. } | TypeExpr::List { .. },
                    ..
                }] => types(params),
                _ => format!("({})", types(params)),
            };
            match result.node {
                TypeExpr::Function { .. } => format!("{params} -> ({})", type_text(result)),
                _ => format!("{params} -> {}", type_text(result)),
            }
        }
        TypeExpr::Apply { base, args } => format!("{base}<{}>", types(args)),
        TypeExpr::Tuple { elements } => format!("({})", types(elements)),
        TypeExpr::List { element } => format!("[{}]", type_text(element)),
        TypeExpr::Unit => "()".to_string(),
    }
}

fn literal_text(literal: &Literal) -> String {
    match literal {
        Literal::Int(n) => n.to_string(),
        Literal::Float(x) => {
            let digits = x.to_string();
            if digits.contains('.') {
                digits
            } else {
                format!("{digits}.0")
            }
        }
        Literal::String(s) => format!("\"{}\"", escape(s, '"')),
        Literal::Char(c) => format!("'{}'", escape(&c.to_string(), '\'')),
        Literal::Bool(value) => spelling::bool_literal(*value).to_string(),
        Literal::Unit => "()".to_string(),
    }
}

fn escape(s: &str, quote: char) -> String {
    let mut out = String::new();
    for c in s.chars() {
        match c {
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            '\0' => out.push_str("\\0"),
            '{' if quote == '"' => out.push_str("\\{"),
            c if c == quote => {
                out.push('\\');
                out.push(c);
            }
            c => out.push(c),
        }
    }
    out
}
