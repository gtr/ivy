use super::Expected;
use crate::error::Takes;
use crate::types::Type;
use crate::unify::unify_with_subst;
use crate::{ir, ArityNote, Target, TypeChecker, TypeEnv, TypeError, TypeResult};
use ivy_syntax::expr::{Arg, Expr};
use ivy_syntax::{hints, Span, Spanned};
use std::iter;
use std::mem;
use std::rc::Rc;

enum Given<'e> {
    Expr(&'e Spanned<Expr>),
    Hole(Span),
}

impl TypeChecker {
    pub(super) fn infer_call(
        &mut self,
        callee: &Spanned<Expr>,
        args: &[Arg],
        piped: Option<&Spanned<Expr>>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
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
        if let (Some(input), None) = (piped, hole) {
            given.push(Given::Expr(input));
        }
        let position = hole.map_or(args.len(), |(position, _)| position);

        let callee_ir = self.infer(callee, env)?;
        let callee_ty = self.finalize(&callee_ir.ty);
        if let Type::Fun(parameters, _) = &callee_ty {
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
                    takes: Takes::Call,
                    name: callee_name(callee),
                    expected: parameters.len(),
                    found: given.len(),
                    span: Span::new(callee.span.start, span.end),
                    note,
                });
            }
        }
        let (mut args, hole_parameter, ty) = self.check_arguments(callee_ty, callee.span, &given, env, span)?;

        let kind = match (piped, hole_parameter) {
            (Some(_), _) => ir::ExprKind::Pipe {
                input: Box::new(args.remove(position)),
                callee: Box::new(callee_ir),
                args,
                position,
            },
            (None, Some(parameter)) => return Ok(self.hole_lambda(callee_ir, args, position, parameter, ty, span)),
            (None, None) => ir::ExprKind::Call {
                callee: Box::new(callee_ir),
                args,
            },
        };
        Ok((kind, ty))
    }

    /// The typing rule of a call: a callee of type `(p1, .., pn) -> r` takes n arguments, each checked against its
    /// parameter, and the call has type `r`. A callee whose type isn't known yet gets such a type from its arguments
    ///
    /// `infer_call` has checked the number of arguments
    fn check_arguments(
        &mut self,
        callee_ty: Type,
        callee_span: Span,
        given: &[Given],
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(Vec<ir::Expr>, Option<ir::Pattern>, Type)> {
        let parameters = match &callee_ty {
            Type::Fun(parameters, _) => Some(parameters),
            Type::Var(_) => None,
            other => return Err(TypeError::not_callable(other, callee_span)),
        };
        let mut args = Vec::with_capacity(given.len());
        let mut hole_parameter = None;
        for (i, given) in given.iter().enumerate() {
            let parameter = parameters.map(|parameters| &parameters[i]);
            args.push(match given {
                Given::Expr(arg) => {
                    let because = Some(callee_span);
                    self.check_if_known(arg, parameter.map(|ty| Expected { ty, because }), env)?
                }
                Given::Hole(hole_span) => {
                    let ty = parameter.cloned().unwrap_or_else(|| self.fresh_type());
                    let (parameter, argument) = self.fresh_parameter("hole", ty, *hole_span);
                    hole_parameter = Some(parameter);
                    argument
                }
            });
        }
        let result = match callee_ty {
            Type::Fun(_, result) => *result,
            unknown => {
                let result = self.fresh_type();
                let called = Type::fun(args.iter().map(|arg| arg.ty.clone()).collect(), result.clone());
                unify_with_subst(&unknown, &called, &mut self.solver.subst, span)?;
                result
            }
        };
        Ok((args, hole_parameter, result))
    }

    /// `f(a(), _)` is `do { let argument = a(); fn (hole) => f(argument, hole) }`: the callee and the other arguments
    /// run once, where the call is written
    fn hole_lambda(
        &mut self,
        mut callee: ir::Expr,
        mut args: Vec<ir::Expr>,
        hole_position: usize,
        parameter: ir::Pattern,
        result: Type,
        span: Span,
    ) -> (ir::ExprKind, Type) {
        #[derive(Clone, Copy, PartialEq)]
        enum Bind {
            Never,
            BeforeALaterOne,
            Always,
        }

        let named: Vec<_> = iter::once((&mut callee, "callee"))
            .chain(
                args.iter_mut()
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
                    Target::Def(def) if self.registry.mutable_defs.contains(def) => Bind::Always,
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
            let (pattern, variable) = self.fresh_parameter(name, expr.ty.clone(), expr.span);
            stmts.push(ir::Stmt::Let {
                pattern,
                mutability: ir::Mutability::Immutable,
                value: mem::replace(expr, variable),
            });
        }
        let ty = Type::fun(vec![parameter.ty.clone()], result.clone());
        let body = ir::Expr {
            kind: ir::ExprKind::Call {
                callee: Box::new(callee),
                args,
            },
            ty: result,
            span,
        };
        let lambda = ir::ExprKind::Lambda(Rc::new(ir::Lambda {
            params: vec![parameter],
            body,
        }));
        if stmts.is_empty() {
            return (lambda, ty);
        }
        stmts.push(ir::Stmt::Expr(ir::Expr {
            kind: lambda,
            ty: ty.clone(),
            span,
        }));
        (ir::ExprKind::Do(stmts), ty)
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
