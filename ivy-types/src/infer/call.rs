use super::{Expected, TypeChecker};
use crate::env::{Target, TypeEnv};
use crate::error::{ArityNote, Takes, TypeError, TypeResult};
use crate::ir;
use crate::types::Type;
use crate::unify::unify_with_subst;
use ivy_syntax::expr::{Arg, Expr};
use ivy_syntax::{hints, Span, Spanned};
use std::iter;
use std::mem;
use std::rc::Rc;
use std::sync::Arc;

impl TypeChecker {
    pub(super) fn infer_call(
        &mut self,
        callee: &Spanned<Expr>,
        args: &[Arg],
        piped: Option<&Spanned<Expr>>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        enum Given<'e> {
            Expr(&'e Spanned<Expr>),
            Hole(Span),
        }

        if matches!(&callee.node, Expr::Try { inner } if matches!(inner.node, Expr::Var(_) | Expr::Field { .. })) {
            return Err(TypeError::ResultChainingUnsupported {
                span: callee.span,
                help: Some(hints::QUESTION_IN_NAME.to_string()),
            });
        }
        let mut holes = args.iter().enumerate().filter_map(|(position, arg)| match arg {
            Arg::Hole(span) => Some((position, *span)),
            Arg::Expr(_) => None,
        });
        let hole = holes.next();
        if let (Some((_, first)), Some((_, span))) = (hole, holes.next()) {
            return Err(TypeError::SeveralHoles { span, first });
        }
        let mut given: Vec<Given> = args
            .iter()
            .map(|arg| match (arg, piped) {
                (Arg::Expr(arg), _) | (Arg::Hole(_), Some(arg)) => Given::Expr(arg),
                (Arg::Hole(span), None) => Given::Hole(*span),
            })
            .collect();
        let piped_position = hole.map_or(args.len(), |(position, _)| position);
        if let (Some(input), None) = (piped, hole) {
            given.push(Given::Expr(input));
        }

        let mut callee_ir = self.infer(callee, env)?;
        let mut hole_parameter = None;
        let mut hole_expr = |checker: &mut TypeChecker, ty: Type, hole_span: Span| {
            let (parameter, argument) = checker.fresh_parameter("hole", ty, hole_span);
            hole_parameter = Some(parameter);
            argument
        };
        let mut arg_irs = Vec::with_capacity(given.len());
        let current = match self.subst.apply(&callee_ir.ty) {
            Type::Fun(parameters, result) => {
                if parameters.len() != given.len() {
                    let note = match (piped, hole) {
                        (Some(input), Some(_)) => Some(ArityNote::PipedIntoHole(input.span)),
                        (Some(input), None) => Some(ArityNote::PipedLast(input.span)),
                        (None, None) if given.len() + 1 == parameters.len() => {
                            let close = Span::new(span.end.saturating_sub(1), span.end);
                            Some(match given.len() {
                                0 => ArityNote::MissingOnlyArgument(close),
                                _ => ArityNote::MissingLastArgument(close),
                            })
                        }
                        (None, Some(_) | None) => None,
                    };
                    return Err(TypeError::ArityMismatch {
                        takes: Takes::CallArguments,
                        name: callee_name(callee),
                        expected: parameters.len(),
                        found: given.len(),
                        span: Span::new(callee.span.start, span.end),
                        note,
                    });
                }
                for (given_arg, parameter) in given.iter().zip(parameters) {
                    arg_irs.push(match given_arg {
                        Given::Expr(arg) => {
                            let expected = Expected {
                                ty: &parameter,
                                because: Some(callee.span),
                            };
                            self.check(arg, expected, env)?
                        }
                        Given::Hole(hole_span) => hole_expr(self, parameter, *hole_span),
                    });
                }
                *result
            }
            unknown @ Type::Var(_) => {
                for given_arg in &given {
                    arg_irs.push(match given_arg {
                        Given::Expr(arg) => self.infer(arg, env)?,
                        Given::Hole(hole_span) => {
                            let ty = self.gen.fresh_type();
                            hole_expr(self, ty, *hole_span)
                        }
                    });
                }
                let result = self.gen.fresh_type();
                let called = Type::fun(arg_irs.iter().map(|arg| arg.ty.clone()).collect(), result.clone());
                unify_with_subst(&unknown, &called, &mut self.subst, span)?;
                result
            }
            other => return Err(TypeError::not_callable(&other, callee.span)),
        };

        if piped.is_some() {
            let input = Box::new(arg_irs.remove(piped_position));
            let kind = ir::ExprKind::Pipe {
                input,
                callee: Box::new(callee_ir),
                args: arg_irs,
                position: piped_position,
            };
            return Ok((kind, current));
        }
        let (Some(hole_parameter), Some((hole_position, _))) = (hole_parameter, hole) else {
            let kind = ir::ExprKind::Call {
                callee: Box::new(callee_ir),
                args: arg_irs,
            };
            return Ok((kind, current));
        };

        #[derive(Clone, Copy, PartialEq)]
        enum Bind {
            Never,
            BeforeALaterOne,
            Always,
        }

        // Bound before the lambda: the callee and the other arguments run once, where the call is written
        let named: Vec<_> = iter::once((&mut callee_ir, "callee"))
            .chain(
                arg_irs
                    .iter_mut()
                    .enumerate()
                    .filter(|(position, _)| *position != hole_position)
                    .map(|(_, arg)| (arg, "argument")),
            )
            .collect();
        let bound: Vec<Bind> = named
            .iter()
            .map(|(expr, _)| match &expr.kind {
                ir::ExprKind::Lit(_) => Bind::Never,
                ir::ExprKind::Lambda(_) => Bind::BeforeALaterOne,
                ir::ExprKind::Var {
                    target,
                    name: _,
                    evidence: _,
                } => match target {
                    Target::Def(def) if self.mutable_defs.contains(def) => Bind::Always,
                    Target::Def(_) | Target::Ctor(_) | Target::Method(_, _) | Target::Builtin(_) => Bind::Never,
                    Target::Local(_) => Bind::BeforeALaterOne,
                },
                _ => Bind::Always,
            })
            .collect();
        let last_bound = bound.iter().rposition(|bound| *bound == Bind::Always);
        let mut stmts = Vec::new();
        for (position, ((expr, name), bound)) in named.into_iter().zip(bound).enumerate() {
            let stays = match bound {
                Bind::Never => true,
                Bind::BeforeALaterOne => last_bound.is_none_or(|last| position > last),
                Bind::Always => false,
            };
            if stays {
                continue;
            }
            let local = self.fresh_local();
            let name: Arc<str> = name.into();
            let bound = ir::Expr {
                kind: ir::ExprKind::Var {
                    target: Target::Local(local),
                    name: name.clone(),
                    evidence: vec![],
                },
                ty: expr.ty.clone(),
                span: expr.span,
            };
            let pattern = ir::Pattern {
                kind: ir::PatternKind::Bind { local, name },
                ty: expr.ty.clone(),
                span: expr.span,
            };
            stmts.push(ir::Stmt::Let {
                pattern,
                mutability: ir::Mutability::Immutable,
                value: mem::replace(expr, bound),
            });
        }
        let ty = Type::fun(vec![hole_parameter.ty.clone()], current.clone());
        let body = ir::Expr {
            kind: ir::ExprKind::Call {
                callee: Box::new(callee_ir),
                args: arg_irs,
            },
            ty: current,
            span,
        };
        let lambda = ir::ExprKind::Lambda(Rc::new(ir::Lambda {
            params: vec![hole_parameter],
            body,
        }));
        if stmts.is_empty() {
            return Ok((lambda, ty));
        }
        stmts.push(ir::Stmt::Expr(ir::Expr {
            kind: lambda,
            ty: ty.clone(),
            span,
        }));
        Ok((ir::ExprKind::Do(stmts), ty))
    }
}

/// Best-effort name for the callee used in arity error messages.
fn callee_name(callee: &Spanned<Expr>) -> String {
    match &callee.node {
        Expr::Var(ident) => format!("`{ident}`"),
        Expr::Field { object, field } => match &object.node {
            Expr::Var(module) => format!("`{module}.{field}`"),
            _ => format!("`{field}`"),
        },
        _ => "this function".to_string(),
    }
}
