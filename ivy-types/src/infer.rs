//! Type inference using Algorithm W (Hindley-Milner).
//!
//! This module implements constraint-based type inference:
//! 1. Walk the AST, generating type variables and constraints
//! 2. Solve constraints via unification
//! 3. Apply the resulting substitution to get final types
//!
//! Reference: <https://smunix.github.io/dev.stephendiehl.com/fun/006_hindley_milner.html>
mod annotation;
mod call;
mod pattern;
#[cfg(test)]
mod tests;

use crate::env::{Binding, LocalId, ModuleExports, Target, TypeEnv, TypeVarGen, BUILTIN_VAR_OFFSET};
use crate::error::{MissingIn, Provider, TypeError, TypeResult, TypeWarning};
use crate::evidence::Wanted;
use crate::ir::{self, Evidence, WantedId};
use crate::patterns::{self, Unreachable};
use crate::registry::{DefId, ImplInfo, ModuleId, RecordInfo, TraitInfo, TypeId, TypeRegistry};
use crate::subst::Subst;
use crate::suggest::did_you_mean;
use crate::types::{Scheme, TraitConstraint, Type, TypeVar};
use crate::unify::unify_with_subst;
use ivy_syntax::{
    expr::{Expr, MatchArm, Param},
    pattern::Pattern,
    types::TypeExpr,
    BinOp, Ident, Literal, QualifiedName, Span, Spanned, UnaryOp,
};
use std::collections::{HashMap, HashSet};
use std::mem;
use std::rc::Rc;
use std::slice;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Definition {
    Value(DefId),
    Type,
    Constructor(String),
}

/// The unqualified names of the module being checked: those it defines and those the prelude or an import provides
#[derive(Debug, Clone, Default)]
pub(crate) struct ModuleNames {
    pub(crate) defined: HashMap<String, Definition>,
    pub(crate) provided: HashMap<String, Provider>,
}

impl ModuleNames {
    pub(crate) fn provided_by_prelude<'a>(names: impl Iterator<Item = &'a str>) -> ModuleNames {
        ModuleNames {
            defined: HashMap::new(),
            provided: names.map(|name| (name.to_string(), Provider::Prelude)).collect(),
        }
    }

    /// The warning, if `ident` shadows a name the prelude or an import provides
    pub(crate) fn define(&mut self, ident: &Ident, definition: Definition) -> Option<TypeWarning> {
        if self.defined.insert(ident.name.clone(), definition).is_some() {
            return None;
        }
        let provider = self.provided.get(&ident.name)?.clone();
        Some(TypeWarning::ShadowedName {
            name: ident.name.clone(),
            provider,
            span: ident.span,
        })
    }

    /// The import replaces this module's own definition, so defining the name again shadows it; re-importing the same
    /// name from the same module changes nothing, and taking it from a second module warns
    pub(crate) fn provide(&mut self, name: &str, module: &str, span: Span) -> Option<TypeWarning> {
        let provider = Provider::Module(module.to_string());
        let earlier = self.provided.insert(name.to_string(), provider.clone());
        if earlier.as_ref() == Some(&provider) {
            return None;
        }
        self.defined.remove(name);
        let Some(earlier @ Provider::Module(_)) = earlier else {
            return None;
        };
        Some(TypeWarning::ShadowedName {
            name: name.to_string(),
            provider: earlier,
            span,
        })
    }
}

/// A type the context knows, and the span that made it known, if any
#[derive(Clone, Copy)]
pub(crate) struct Expected<'t> {
    pub(crate) ty: &'t Type,
    pub(crate) because: Option<Span>,
}

impl<'t> Expected<'t> {
    pub(crate) fn of(ty: &'t Type) -> Self {
        Expected { ty, because: None }
    }
}

pub(crate) struct CheckedParams {
    pub(crate) patterns: Vec<ir::Pattern>,
    pub(crate) types: Vec<Type>,
    pub(crate) bindings: Vec<(String, Binding)>,
    pub(crate) result: Option<Type>,
}

#[derive(Clone)]
struct FieldObligation {
    obj: Type,
    field: String,
    result: Type,
    span: Span,
}

/// What the checker knows while it works. One checker lasts a whole REPL session; an input that is rejected is undone
/// by going back to a clone taken before it.
///
/// - Inference: `gen` makes type variables and `subst` records what each turned out to be
/// - The program: `registry` holds every type, trait, impl and definition by ID, and `module` is the one being checked
/// - Traits: using a name with constraints adds to `constraints`. `evidence.rs` chooses an impl for each and keeps
///   the choice in `evidence` until it is written into the IR
/// - Modules: `checked_modules` and `modules` keep what each imported module exports, and its IR
#[derive(Clone)]
pub struct TypeChecker {
    gen: TypeVarGen,
    pub subst: Subst,
    pub registry: TypeRegistry,
    pub module: ModuleId,
    pub prelude_module: Option<ModuleId>,
    pub loaded_modules: HashSet<String>,
    /// Each module is checked once, so every importer sees the same type IDs
    pub(crate) checked_modules: HashMap<String, ModuleExports>,
    /// Uses still waiting for an impl. Each definition settles its own when it has been checked
    pub constraints: Vec<Wanted>,
    /// What each wanted impl was solved to, until the IR that wants it is zonked
    pub(crate) evidence: HashMap<WantedId, Evidence>,
    pub(crate) next_wanted: u32,
    /// The type variables each `let mut` left open for its first use to fix, with its name
    pub(crate) open_muts: Vec<(TypeVar, Ident)>,
    /// Deferred field accesses on not-yet-known record types
    field_obligations: Vec<FieldObligation>,
    /// Imported modules start from this: a program's own definitions never reach them
    pub prelude: Option<TypeEnv>,
    /// Persists across REPL inputs, so re-entering a definition is an edit rather than shadowing
    pub(crate) names: ModuleNames,
    pub(crate) type_names: ModuleNames,
    pub warnings: Vec<TypeWarning>,
    /// Every module checked so far, the prelude first and each module after the ones it imports
    pub modules: Vec<ir::Module>,
    /// The checker doesn't track mutability anywhere else yet; soon come
    pub(crate) mutable_defs: HashSet<DefId>,
    next_local: u32,
}

impl TypeChecker {
    /// Create a new type checker.
    pub fn new() -> TypeChecker {
        let mut registry = TypeRegistry::new();
        let module = registry.add_module(None);
        let mut checker = TypeChecker {
            gen: TypeVarGen::new(),
            subst: Subst::new(),
            registry,
            module,
            prelude_module: None,
            loaded_modules: HashSet::new(),
            checked_modules: HashMap::new(),
            constraints: Vec::new(),
            evidence: HashMap::new(),
            next_wanted: 0,
            open_muts: Vec::new(),
            field_obligations: Vec::new(),
            prelude: None,
            names: ModuleNames::default(),
            type_names: ModuleNames::default(),
            warnings: Vec::new(),
            modules: Vec::new(),
            mutable_defs: HashSet::new(),
            next_local: 0,
        };
        checker.register_builtin_traits();
        checker
    }

    /// Auto-register internal traits like `Num` and `Concat`
    ///
    /// NOTE: these aren't visible to users (no method bindings introduced) but are used by operator constraint
    /// emission:
    ///
    /// `+`, `-`, `*`, `/`, `%`, and unary `-` emit a `Num` constraint instead of defaulting an unresolved
    /// type to `Int`
    ///
    /// `++` emits a `Concat` constraint instead of defaulting an unresolved type to a list
    fn register_builtin_traits(&mut self) {
        let num_param = TypeVar(BUILTIN_VAR_OFFSET);
        let num = self.registry.register_trait(TraitInfo {
            name: "Num".to_string(),
            param: num_param,
            methods: HashMap::new(),
            defaults: HashSet::new(),
            span: Span::default(),
        });
        for ty in [Type::Int, Type::Float] {
            self.registry.register_impl(ImplInfo {
                module: self.module,
                trait_id: num,
                head: ty,
                where_constraints: vec![],
                span: Span::default(),
            });
        }

        let concat = self.registry.register_trait(TraitInfo {
            name: "Concat".to_string(),
            param: TypeVar(BUILTIN_VAR_OFFSET + 1),
            methods: HashMap::new(),
            defaults: HashSet::new(),
            span: Span::default(),
        });
        self.registry.register_impl(ImplInfo {
            module: self.module,
            trait_id: concat,
            head: Type::String,
            where_constraints: vec![],
            span: Span::default(),
        });
        let elem = TypeVar(BUILTIN_VAR_OFFSET + 2);
        self.registry.register_impl(ImplInfo {
            module: self.module,
            trait_id: concat,
            head: Type::list(Type::Var(elem)),
            where_constraints: vec![],
            span: Span::default(),
        });
    }

    /// A name redefined in the REPL keeps its ID; callers see the new definition
    pub(crate) fn define_value(&mut self, ident: &Ident) -> DefId {
        let id = match self.names.defined.get(&ident.name) {
            Some(&Definition::Value(id)) => id,
            _ => self.registry.define_value(&ident.name, self.module),
        };
        self.warnings.extend(self.names.define(ident, Definition::Value(id)));
        id
    }

    pub(crate) fn value_def(&self, name: &str) -> DefId {
        match self.names.defined.get(name) {
            Some(&Definition::Value(id)) => id,
            other => unreachable!("`{name}` was checked without being defined first: {other:?}"),
        }
    }

    fn fresh_local(&mut self) -> LocalId {
        let local = LocalId(self.next_local);
        self.next_local += 1;
        local
    }

    pub(crate) fn fresh_parameter(&mut self, name: &str, ty: Type, span: Span) -> (ir::Pattern, ir::Expr) {
        let local = self.fresh_local();
        let name: Arc<str> = name.into();
        let parameter = ir::Pattern {
            kind: ir::PatternKind::Bind {
                local,
                name: name.clone(),
            },
            ty: ty.clone(),
            span,
        };
        let argument = ir::Expr {
            kind: ir::ExprKind::Var {
                target: Target::Local(local),
                name,
                evidence: vec![],
            },
            ty,
            span,
        };
        (parameter, argument)
    }

    fn bind(&mut self, name: &str, ty: &Type, bindings: &mut Vec<(String, Binding)>) -> ir::PatternKind {
        let local = self.fresh_local();
        let binding = Binding {
            target: Target::Local(local),
            scheme: Scheme::mono(ty.clone()),
        };
        bindings.push((name.to_string(), binding));
        ir::PatternKind::Bind {
            local,
            name: name.into(),
        }
    }

    pub(crate) fn check_condition(&mut self, condition: &Spanned<Expr>, env: &TypeEnv) -> TypeResult<ir::Expr> {
        if let Expr::Assign { .. } = condition.node {
            return Err(TypeError::AssignInCondition { span: condition.span });
        }
        self.check(condition, Expected::of(&Type::Bool), env)
    }

    /// Check `expr` against a type its context already knows; where no rule fits, infer it and unify
    pub(crate) fn check(&mut self, expr: &Spanned<Expr>, expected: Expected, env: &TypeEnv) -> TypeResult<ir::Expr> {
        let span = expr.span;
        let checked = match (&expr.node, self.subst.apply(expected.ty)) {
            // An unsolved type pushes nothing down: inferring keeps the error at the expression that decided it
            (_, Type::Var(_)) => None,
            (Expr::Paren { inner }, _) => {
                let inner_ir = self.check(inner, expected, env)?;
                Some((inner_ir.kind, inner_ir.ty))
            }
            (
                Expr::If {
                    condition,
                    then_branch,
                    else_branch,
                },
                _,
            ) => Some(self.infer_if(condition, then_branch, else_branch, Some(expected), env)?),
            (Expr::Match { scrutinee, arms }, _) => Some(self.infer_match(scrutinee, arms, Some(expected), env)?),
            (Expr::Do { body }, _) => Some(self.infer_do(body, Some(expected), env)?),
            (
                Expr::Lambda {
                    params,
                    return_ty,
                    body,
                },
                _,
            ) => Some(self.infer_lambda(params, return_ty.as_deref(), body, Some(expected), env)?),
            (Expr::List { elements }, Type::List(element)) => {
                let element = Expected {
                    ty: &element,
                    because: expected.because,
                };
                Some(self.infer_list(elements, Some(element), env)?)
            }
            (Expr::Tuple { elements }, Type::Tuple(types)) if types.len() == elements.len() => {
                Some(self.infer_tuple(elements, Some((&types, expected.because)), env)?)
            }
            _ => None,
        };
        let Some((kind, ty)) = checked else {
            let found = self.infer(expr, env)?;
            self.unify_expected(expected, &found.ty, span)?;
            return Ok(found);
        };
        self.unify_expected(expected, &ty, span)?;
        Ok(ir::Expr { kind, ty, span })
    }

    /// Unify what was found at `span` with what the context expected, pointing at the reason it did
    pub(crate) fn unify_expected(&mut self, expected: Expected, found: &Type, span: Span) -> TypeResult<()> {
        unify_with_subst(expected.ty, found, &mut self.subst, span).map_err(|error| match expected.because {
            Some(because) => add_expected_span(error, because),
            None => error,
        })
    }

    fn check_if_known(
        &mut self,
        expr: &Spanned<Expr>,
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<ir::Expr> {
        match expected {
            Some(expected) => self.check(expr, expected, env),
            None => self.infer(expr, env),
        }
    }

    pub(crate) fn check_params(
        &mut self,
        params: &[Param],
        expected: Option<Type>,
        because: Option<Span>,
        scope: &mut HashMap<String, Type>,
        env: &TypeEnv,
    ) -> TypeResult<CheckedParams> {
        let mut checked = CheckedParams {
            patterns: Vec::with_capacity(params.len()),
            types: Vec::with_capacity(params.len()),
            bindings: Vec::new(),
            result: None,
        };
        let mut known = match expected.map(|ty| self.subst.apply(&ty)) {
            Some(Type::Fun(param_tys, result)) if param_tys.len() == params.len() => {
                checked.result = Some(*result);
                param_tys.into_iter().map(Some).collect()
            }
            _ => vec![None; params.len()],
        }
        .into_iter();
        for param in params {
            let ty = match (&param.ty, known.next().flatten()) {
                (Some(ann), known) => {
                    let ann_ty = self.type_expr_to_type_scoped(&ann.node, env, Some(&mut *scope))?;
                    if let Some(known) = known {
                        self.unify_expected(Expected { ty: &known, because }, &ann_ty, ann.span)?;
                    }
                    ann_ty
                }
                (None, Some(known)) => known,
                (None, None) => self.gen.fresh_type(),
            };
            let (pattern, bindings) = self.infer_pattern(&param.pattern, &ty, env)?;
            checked.patterns.push(pattern);
            checked.types.push(ty);
            checked.bindings.extend(bindings);
        }
        Ok(checked)
    }

    /// Infers on a clone: asking for a type must not fix an open type variable or leave an obligation in the session
    pub fn type_of(&self, expr: &Spanned<Expr>, env: &TypeEnv) -> TypeResult<Scheme> {
        let mut checker = self.clone();
        let earlier = checker.constraints.len();
        let inferred = checker.infer(expr, env)?;
        let constraints = checker.constraints[earlier..]
            .iter()
            .map(|wanted| wanted.constraint.apply(&checker.subst))
            .collect();
        let ty = checker.finalize(&inferred.ty);
        Ok(Scheme::poly_with_constraints(vec![], constraints, ty))
    }

    /// Infer the type of an expression.
    pub fn infer(&mut self, expr: &Spanned<Expr>, env: &TypeEnv) -> TypeResult<ir::Expr> {
        let span = expr.span;
        let (kind, ty) = match &expr.node {
            Expr::Lit(lit) => (ir::ExprKind::Lit(lit.clone()), self.infer_lit(lit)),

            Expr::Var(ident) => {
                let name = &ident.name;
                match env.binding(name) {
                    Some(Binding { target, scheme }) => {
                        let target = target.clone();
                        let scheme = scheme.clone();
                        let (ty, evidence) = self.instantiate(&scheme, span);
                        let name = name.as_str().into();
                        (ir::ExprKind::Var { target, name, evidence }, ty)
                    }
                    None => {
                        let suggestion = did_you_mean(name, env.binding_names().filter(|n| !n.starts_with("__")));
                        return Err(TypeError::undefined_variable(name, span, suggestion));
                    }
                }
            }

            Expr::Binary { left, op, right } => self.infer_binary(left, op.node, right, env, span)?,

            Expr::Unary { op, operand } => self.infer_unary(op.node, operand, env, span)?,

            Expr::Let {
                is_mut,
                pattern,
                ty,
                value,
            } => {
                let (stmt, _) = self.infer_let(*is_mut, pattern, ty.as_deref(), value, env)?;
                (ir::ExprKind::Do(vec![stmt]), Type::Unit)
            }

            Expr::Assign { target, value } => self.infer_assign(target, value, env, span)?,

            Expr::If {
                condition,
                then_branch,
                else_branch,
            } => self.infer_if(condition, then_branch, else_branch, None, env)?,

            Expr::Match { scrutinee, arms } => self.infer_match(scrutinee, arms, None, env)?,

            Expr::Try { .. } => return Err(TypeError::ResultChainingUnsupported { span, help: None }),

            Expr::Lambda {
                params,
                return_ty,
                body,
            } => self.infer_lambda(params, return_ty.as_deref(), body, None, env)?,

            Expr::Call { callee, args } => self.infer_call(callee, args, None, env, span)?,

            // TODO(gtr): `x |> f(a)?` will read the stage as a value, `(f(a)?)(x)`, once `?` exists
            Expr::Pipe { input, stage } => match &stage.node {
                Expr::Call { callee, args } => self.infer_call(callee, args, Some(input), env, span)?,
                _ => self.infer_call(stage, &[], Some(input), env, span)?,
            },

            Expr::Field { object, field } => self.infer_field(object, &field.name, env, span)?,

            Expr::Index { object, index } => self.infer_index(object, index, env, span)?,

            Expr::Do { body } => self.infer_do(body, None, env)?,

            Expr::Tuple { elements } => self.infer_tuple(elements, None, env)?,

            Expr::List { elements } => self.infer_list(elements, None, env)?,

            Expr::Record { name, fields } => {
                let (id, info) = self.record_named(name, env)?;
                if fields.len() != info.fields.len() {
                    return Err(TypeError::record_field_count(
                        &name.to_string(),
                        info.fields.len(),
                        fields.len(),
                        span,
                    ));
                }
                let fresh_params: Vec<Type> = info.params.iter().map(|_| self.gen.fresh_type()).collect();
                let mut param_subst: HashMap<TypeVar, Type> = HashMap::new();
                for (p, fresh) in info.params.iter().zip(fresh_params.iter()) {
                    param_subst.insert(*p, fresh.clone());
                }
                let mut field_irs = Vec::with_capacity(fields.len());
                for field in fields {
                    let Some(expected) = info.fields.iter().find(|f| f.name == field.name.name) else {
                        return Err(TypeError::undefined_field(
                            &name.to_string(),
                            &field.name.name,
                            field.span,
                        ));
                    };
                    let expected_ty = substitute_type(&expected.ty, &param_subst);
                    let field_ir = self.check(&field.value, Expected::of(&expected_ty), env)?;
                    field_irs.push((field.name.name.as_str().into(), field_ir));
                }
                for expected in &info.fields {
                    if !fields.iter().any(|f| f.name.name == expected.name) {
                        return Err(TypeError::missing_field(&name.to_string(), &expected.name, span));
                    }
                }

                let kind = ir::ExprKind::Record {
                    type_id: id,
                    fields: field_irs,
                };
                (kind, Type::Named(self.registry.type_ref(id), fresh_params))
            }

            Expr::RecordUpdate { base, updates } => {
                let base_ir = self.infer(base, env)?;

                // Base must be a record type
                match self.subst.apply(&base_ir.ty) {
                    Type::Named(name, args) => match self.registry.get_record(name.id).cloned() {
                        Some(info) => {
                            let mut param_subst: HashMap<TypeVar, Type> = HashMap::new();
                            if args.len() == info.params.len() {
                                for (p, a) in info.params.iter().zip(args.iter()) {
                                    param_subst.insert(*p, a.clone());
                                }
                            } else {
                                for p in &info.params {
                                    param_subst.insert(*p, self.gen.fresh_type());
                                }
                            }
                            let mut update_irs = Vec::with_capacity(updates.len());
                            for update in updates {
                                let Some(field) = info.fields.iter().find(|f| f.name == update.name.name) else {
                                    return Err(TypeError::undefined_field(&name.name, &update.name.name, update.span));
                                };
                                let field_ty = substitute_type(&field.ty, &param_subst);
                                let update_ir = self.check(&update.value, Expected::of(&field_ty), env)?;
                                update_irs.push((update.name.name.as_str().into(), update_ir));
                            }
                            let kind = ir::ExprKind::RecordUpdate {
                                base: Box::new(base_ir),
                                fields: update_irs,
                            };
                            (kind, Type::Named(name, args))
                        }
                        None => return Err(TypeError::not_a_record(&Type::Named(name, args), base.span)),
                    },
                    ty => return Err(TypeError::not_a_record(&ty, base.span)),
                }
            }

            Expr::Paren { inner } => {
                let inner_ir = self.infer(inner, env)?;
                (inner_ir.kind, inner_ir.ty)
            }
        };
        Ok(ir::Expr { kind, ty, span })
    }

    fn record_named(&self, name: &QualifiedName, env: &TypeEnv) -> TypeResult<(TypeId, RecordInfo)> {
        let id = Self::resolve_type(name, env)?;
        match self.registry.get_record(id) {
            Some(info) => Ok((id, info.clone())),
            None => Err(TypeError::not_a_record(
                &Type::Named(self.registry.type_ref(id), vec![]),
                name.name.span,
            )),
        }
    }

    /// Infer the type of a literal.
    fn infer_lit(&self, lit: &Literal) -> Type {
        match lit {
            Literal::Int(_) => Type::Int,
            Literal::Float(_) => Type::Float,
            Literal::String(_) => Type::String,
            Literal::Char(_) => Type::Char,
            Literal::Bool(_) => Type::Bool,
            Literal::Unit => Type::Unit,
        }
    }

    /// Infer the type of a binary expression.
    fn infer_binary(
        &mut self,
        left: &Spanned<Expr>,
        op: BinOp,
        right: &Spanned<Expr>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let left_ir = self.infer(left, env)?;
        let right_ir = self.infer(right, env)?;
        let (left_ty, right_ty) = (&left_ir.ty, &right_ir.ty);

        let ty = match op {
            BinOp::Add | BinOp::Sub | BinOp::Mul | BinOp::Div | BinOp::Mod => {
                unify_with_subst(left_ty, right_ty, &mut self.subst, span)?;
                self.infer_numeric_op(left_ty, span)?
            }

            BinOp::Eq | BinOp::Ne | BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge => {
                unify_with_subst(left_ty, right_ty, &mut self.subst, span)?;
                Type::Bool
            }

            BinOp::And | BinOp::Or => {
                unify_with_subst(left_ty, &Type::Bool, &mut self.subst, left.span)?;
                unify_with_subst(right_ty, &Type::Bool, &mut self.subst, right.span)?;
                Type::Bool
            }

            BinOp::Cons => {
                let list_ty = Type::list(left_ty.clone());
                unify_with_subst(right_ty, &list_ty, &mut self.subst, right.span)?;
                list_ty
            }

            BinOp::Concat => {
                unify_with_subst(left_ty, right_ty, &mut self.subst, span)?;
                let resolved = self.subst.apply(left_ty);
                self.infer_concat_op(&resolved, span)?
            }
        };
        let kind = ir::ExprKind::Binary {
            op,
            left: Box::new(left_ir),
            right: Box::new(right_ir),
        };
        Ok((kind, ty))
    }

    /// Infer the type of a unary expression.
    fn infer_unary(
        &mut self,
        op: UnaryOp,
        operand: &Spanned<Expr>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let operand_ir = self.infer(operand, env)?;

        let ty = match op {
            // Negation: Int -> Int or Float -> Float
            UnaryOp::Neg => self.infer_numeric_op(&operand_ir.ty, span)?,
            // Not: Bool -> Bool
            UnaryOp::Not => {
                unify_with_subst(&operand_ir.ty, &Type::Bool, &mut self.subst, operand.span)?;
                Type::Bool
            }
        };
        let kind = ir::ExprKind::Unary {
            op,
            operand: Box::new(operand_ir),
        };
        Ok((kind, ty))
    }

    pub(crate) fn check_annotated(
        &mut self,
        value: &Spanned<Expr>,
        annotation: Option<&Spanned<TypeExpr>>,
        env: &TypeEnv,
    ) -> TypeResult<ir::Expr> {
        let Some(annotation) = annotation else {
            return self.infer(value, env);
        };
        let mut scope = HashMap::new();
        let expected = self.type_expr_to_type_scoped(&annotation.node, env, Some(&mut scope))?;
        let expected = Expected {
            ty: &expected,
            because: Some(annotation.span),
        };
        self.check(value, expected, env)
    }

    pub(crate) fn check_irrefutable(&self, pattern: &ir::Pattern, position: MissingIn) -> TypeResult<()> {
        let alone = patterns::Row {
            patterns: slice::from_ref(pattern),
            guard: None,
        };
        patterns::check_coverage(&[alone], position, pattern.span, self)
    }

    /// A `let` binds its names only as a statement of a `do` block; the caller decides where they reach
    fn infer_let(
        &mut self,
        is_mut: bool,
        pattern: &Spanned<Pattern>,
        ty_ann: Option<&Spanned<TypeExpr>>,
        value: &Spanned<Expr>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::Stmt, Vec<(String, Binding)>)> {
        let value_ir = self.check_annotated(value, ty_ann, env)?;

        let (pattern_ir, bindings) = self.infer_pattern(pattern, &value_ir.ty, env)?;
        self.check_irrefutable(&pattern_ir, MissingIn::Let)?;
        let stmt = ir::Stmt::Let {
            pattern: pattern_ir,
            mutability: ir::Mutability::of_let(is_mut),
            value: value_ir,
        };
        Ok((stmt, bindings))
    }

    fn infer_assign(
        &mut self,
        target: &Spanned<Expr>,
        value: &Spanned<Expr>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let target_ir = self.infer(target, env)?;
        let value_ir = self.infer(value, env)?;
        unify_with_subst(&target_ir.ty, &value_ir.ty, &mut self.subst, span)?;
        let kind = ir::ExprKind::Assign {
            target: Box::new(target_ir),
            value: Box::new(value_ir),
        };
        Ok((kind, Type::Unit))
    }

    fn infer_if(
        &mut self,
        condition: &Spanned<Expr>,
        then_branch: &Spanned<Expr>,
        else_branch: &Spanned<Expr>,
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let condition_ir = self.check_condition(condition, env)?;

        let then_ir = self.check_if_known(then_branch, expected, env)?;
        let then_decided = Expected {
            ty: &then_ir.ty.clone(),
            because: Some(then_branch.span),
        };
        let else_ir = self.check(else_branch, expected.unwrap_or(then_decided), env)?;

        let ty = then_ir.ty.clone();
        let kind = ir::ExprKind::If {
            condition: Box::new(condition_ir),
            then_branch: Box::new(then_ir),
            else_branch: Box::new(else_ir),
        };
        Ok((kind, ty))
    }

    fn infer_match(
        &mut self,
        scrutinee: &Spanned<Expr>,
        arms: &[MatchArm],
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let scrutinee_ir = self.infer(scrutinee, env)?;
        let scrutinee_ty = scrutinee_ir.ty.clone();
        if arms.is_empty() {
            return Err(TypeError::EmptyMatch { span: scrutinee.span });
        }

        let mut result_ty = expected.map(|expected| (expected.ty.clone(), expected.because));
        let mut arm_irs = Vec::with_capacity(arms.len());

        for arm in arms {
            let (pattern, bindings) = self.infer_pattern(&arm.pattern, &scrutinee_ty, env)?;
            let arm_env = env.extend(bindings);
            let guard = match &arm.guard {
                Some(guard) => Some(self.check_condition(guard, &arm_env)?),
                None => None,
            };
            let body = match result_ty.clone() {
                Some((ty, because)) => self.check(&arm.body, Expected { ty: &ty, because }, &arm_env)?,
                None => {
                    let body = self.infer(&arm.body, &arm_env)?;
                    result_ty = Some((body.ty.clone(), Some(arm.body.span)));
                    body
                }
            };
            arm_irs.push(ir::Arm { pattern, guard, body });
        }
        let rows: Vec<patterns::Row> = arm_irs
            .iter()
            .map(|arm| patterns::Row {
                patterns: slice::from_ref(&arm.pattern),
                guard: arm.guard.as_ref(),
            })
            .collect();
        patterns::check_coverage(&rows, MissingIn::Match, scrutinee.span, self)?;
        for Unreachable { row, covered_by } in patterns::unreachable_rows(&rows, &self.registry) {
            self.warnings.push(TypeWarning::UnreachableArm {
                span: arm_irs[row].pattern.span,
                covered_by: covered_by.map(|earlier| arm_irs[earlier].pattern.span),
            });
        }

        let ty = match result_ty {
            Some((ty, _)) => ty,
            None => self.gen.fresh_type(),
        };
        let kind = ir::ExprKind::Match {
            scrutinee: Box::new(scrutinee_ir),
            arms: arm_irs,
        };
        Ok((kind, ty))
    }

    fn infer_lambda(
        &mut self,
        params: &[Param],
        return_ty: Option<&Spanned<TypeExpr>>,
        body: &Spanned<Expr>,
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let mut scope = HashMap::new();
        let because = expected.and_then(|expected| expected.because);
        let params = self.check_params(
            params,
            expected.map(|expected| expected.ty.clone()),
            because,
            &mut scope,
            env,
        )?;

        for pattern in &params.patterns {
            self.check_irrefutable(pattern, MissingIn::Parameter)?;
        }
        let body_env = env.extend(params.bindings);
        let body_ir = match return_ty {
            Some(ann) => {
                let ann_ty = self.type_expr_to_type_scoped(&ann.node, env, Some(&mut scope))?;
                let expected = Expected {
                    ty: &ann_ty,
                    because: Some(ann.span),
                };
                self.check(body, expected, &body_env)?
            }
            None => {
                let result = params.result.as_ref().map(|ty| Expected { ty, because });
                self.check_if_known(body, result, &body_env)?
            }
        };

        let result = Type::fun(params.types, body_ir.ty.clone());

        let kind = ir::ExprKind::Lambda(Rc::new(ir::Lambda {
            params: params.patterns,
            body: body_ir,
        }));
        Ok((kind, result))
    }

    fn infer_field(
        &mut self,
        object: &Spanned<Expr>,
        field: &str,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let module = match &object.node {
            Expr::Var(ident) if env.binding(&ident.name).is_none() => Some(ident),
            _ => None,
        };
        if let Some(ident) = module {
            let module_name = &ident.name;
            if let Some(Binding { target, scheme }) = env.get_module_export(module_name, field) {
                let target = target.clone();
                let scheme = scheme.clone();
                let (ty, evidence) = self.instantiate(&scheme, span);
                let name = format!("{module_name}.{field}").into();
                return Ok((ir::ExprKind::Var { target, name, evidence }, ty));
            }
            if env.is_module(module_name) {
                let suggestion = did_you_mean(field, env.module_export_names(module_name));
                return Err(TypeError::undefined_module_member(
                    module_name,
                    field,
                    span,
                    suggestion.as_deref(),
                ));
            }
            if ident.is_type_name() {
                return Err(Self::unknown_module(ident, env));
            }
        }

        let object_ir = self.infer(object, env)?;
        let resolved = self.subst.apply(&object_ir.ty);

        let ty = if let Type::Var(_) = resolved {
            let result = self.gen.fresh_type();
            self.field_obligations.push(FieldObligation {
                obj: resolved,
                field: field.to_string(),
                result: result.clone(),
                span,
            });
            result
        } else {
            self.lookup_field(resolved, field, span)?
        };
        let kind = ir::ExprKind::Field {
            object: Box::new(object_ir),
            field: field.into(),
        };
        Ok((kind, ty))
    }

    fn lookup_field(&mut self, resolved: Type, field: &str, span: Span) -> TypeResult<Type> {
        match resolved {
            Type::Tuple(elems) => {
                if let Ok(idx) = field.parse::<usize>() {
                    if idx < elems.len() {
                        return Ok(elems[idx].clone());
                    }
                }
                Err(TypeError::undefined_field("tuple", field, span))
            }
            Type::Named(name, args) => match self.registry.get_record(name.id).cloned() {
                Some(info) => {
                    let mut param_subst: HashMap<TypeVar, Type> = HashMap::new();
                    if args.len() == info.params.len() {
                        for (p, a) in info.params.iter().zip(args.iter()) {
                            param_subst.insert(*p, a.clone());
                        }
                    } else {
                        for p in &info.params {
                            param_subst.insert(*p, self.gen.fresh_type());
                        }
                    }
                    match info.fields.iter().find(|f| f.name == field) {
                        Some(f) => Ok(substitute_type(&f.ty, &param_subst)),
                        None => Err(TypeError::undefined_field(&name.name, field, span)),
                    }
                }
                None => Err(TypeError::not_a_record(&Type::Named(name, args), span)),
            },
            ty => Err(TypeError::not_a_record(&ty, span)),
        }
    }

    pub fn resolve_field_obligations(&mut self) -> TypeResult<()> {
        for ob in mem::take(&mut self.field_obligations) {
            let resolved = self.subst.apply(&ob.obj);
            if let Type::Var(_) = resolved {
                return Err(TypeError::ambiguous_field(&ob.field, ob.span));
            }
            let field_ty = self.lookup_field(resolved, &ob.field, ob.span)?;
            unify_with_subst(&ob.result, &field_ty, &mut self.subst, ob.span)?;
        }
        Ok(())
    }

    fn infer_index(
        &mut self,
        object: &Spanned<Expr>,
        index: &Spanned<Expr>,
        env: &TypeEnv,
        span: Span,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let object_ir = self.infer(object, env)?;
        let index_ir = self.infer(index, env)?;

        unify_with_subst(&index_ir.ty, &Type::Int, &mut self.subst, index.span)?;

        let resolved = self.subst.apply(&object_ir.ty);
        let ty = match resolved {
            Type::List(elem) => *elem,
            Type::Tuple(elements) => {
                let Expr::Lit(Literal::Int(position)) = index.node else {
                    return Err(TypeError::TupleIndexNotLiteral { span: index.span });
                };
                let element = usize::try_from(position)
                    .ok()
                    .and_then(|position| elements.get(position));
                match element {
                    Some(element) => element.clone(),
                    None => {
                        let tuple = Type::Tuple(elements.clone());
                        return Err(TypeError::tuple_index_out_of_range(&tuple, position, index.span));
                    }
                }
            }
            Type::String => Type::Char,
            ty => return Err(TypeError::not_indexable(&ty, span)),
        };
        let kind = ir::ExprKind::Index {
            object: Box::new(object_ir),
            index: Box::new(index_ir),
        };
        Ok((kind, ty))
    }

    /// Infer the type of a do block.
    fn infer_do(
        &mut self,
        body: &[Spanned<Expr>],
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let mut current_env = env.clone();
        let mut last_ty = Type::Unit;
        let mut stmts = Vec::with_capacity(body.len());

        for (i, expr) in body.iter().enumerate() {
            match &expr.node {
                Expr::Let {
                    is_mut,
                    pattern,
                    value,
                    ty,
                } => {
                    let (stmt, bindings) = self.infer_let(*is_mut, pattern, ty.as_deref(), value, &current_env)?;
                    for (name, Binding { target, scheme }) in bindings {
                        current_env.insert(name, target, scheme);
                    }
                    stmts.push(stmt);
                    last_ty = Type::Unit;
                }
                _ => {
                    let expected = if i + 1 == body.len() { expected } else { None };
                    let expr_ir = self.check_if_known(expr, expected, &current_env)?;
                    last_ty = expr_ir.ty.clone();
                    stmts.push(ir::Stmt::Expr(expr_ir));
                }
            }
        }

        Ok((ir::ExprKind::Do(stmts), last_ty))
    }

    /// Infer the type of a tuple.
    fn infer_tuple(
        &mut self,
        elements: &[Spanned<Expr>],
        expected: Option<(&[Type], Option<Span>)>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let mut element_irs = Vec::with_capacity(elements.len());
        for (i, elem) in elements.iter().enumerate() {
            let element = expected.map(|(types, because)| Expected { ty: &types[i], because });
            element_irs.push(self.check_if_known(elem, element, env)?);
        }
        let ty = Type::Tuple(element_irs.iter().map(|element| element.ty.clone()).collect());
        Ok((ir::ExprKind::Tuple(element_irs), ty))
    }

    /// Infer the type of a list.
    fn infer_list(
        &mut self,
        elements: &[Spanned<Expr>],
        expected: Option<Expected>,
        env: &TypeEnv,
    ) -> TypeResult<(ir::ExprKind, Type)> {
        let mut element_irs: Vec<ir::Expr> = Vec::with_capacity(elements.len());
        for elem in elements {
            let element_ir = match (expected, element_irs.first()) {
                (Some(expected), _) => self.check(elem, expected, env)?,
                (None, Some(first)) => {
                    let first_decided = Expected {
                        ty: &first.ty.clone(),
                        because: Some(first.span),
                    };
                    self.check(elem, first_decided, env)?
                }
                (None, None) => self.infer(elem, env)?,
            };
            element_irs.push(element_ir);
        }
        let element_ty = match (expected, element_irs.first()) {
            (Some(expected), _) => expected.ty.clone(),
            (None, Some(first)) => first.ty.clone(),
            (None, None) => self.gen.fresh_type(),
        };
        Ok((ir::ExprKind::List(element_irs), Type::list(element_ty)))
    }

    /// Emit a `Num` constraint on `ty` so that `fn double(x) => x + x` generalizes
    /// to `forall a. Num a => a -> a` instead of defaulting `a` to `Int`
    fn infer_numeric_op(&mut self, ty: &Type, span: Span) -> TypeResult<Type> {
        let resolved = self.subst.apply(ty);
        match &resolved {
            Type::Int | Type::Float | Type::Var(_) => {
                let constraint = TraitConstraint {
                    trait_name: "Num".to_string(),
                    type_args: vec![resolved.clone()],
                };
                self.want(constraint, span);
                Ok(resolved)
            }
            _ => Err(TypeError::mismatch(Type::Int, resolved, span)),
        }
    }

    /// An unresolved operand emits a `Concat` constraint and stays polymorphic rather than defaulting to a list so
    /// `fn f(x, y) => x ++ y` also types at `String`
    /// TODO(gtr): Might be a cleaner way to do this later
    fn infer_concat_op(&mut self, ty: &Type, span: Span) -> TypeResult<Type> {
        let resolved = self.subst.apply(ty);
        match &resolved {
            Type::String | Type::List(_) | Type::Var(_) => {
                let constraint = TraitConstraint {
                    trait_name: "Concat".to_string(),
                    type_args: vec![resolved.clone()],
                };
                self.want(constraint, span);
                Ok(resolved)
            }
            _ => Err(TypeError::mismatch(Type::String, resolved, span)),
        }
    }

    pub fn fresh_type(&mut self) -> Type {
        self.gen.fresh_type()
    }

    pub fn fresh_var(&mut self) -> TypeVar {
        self.gen.fresh()
    }

    pub(crate) fn instantiate(&mut self, scheme: &Scheme, span: Span) -> (Type, Vec<Evidence>) {
        let (ty, constraints) = self.gen.instantiate(scheme);
        let mut evidence = Vec::new();
        for constraint in constraints {
            let is_passed = self.registry.is_passed(&constraint);
            let wanted = self.want(constraint, span);
            if is_passed {
                evidence.push(Evidence::Wanted(wanted));
            }
        }
        (ty, evidence)
    }

    pub fn finalize(&self, ty: &Type) -> Type {
        self.subst.apply(ty)
    }
}

impl Default for TypeChecker {
    fn default() -> Self {
        TypeChecker::new()
    }
}

pub(crate) fn substitute_type(ty: &Type, mapping: &HashMap<TypeVar, Type>) -> Type {
    Subst::from_mappings(mapping.clone()).apply(ty)
}

fn add_expected_span(mut err: TypeError, because: ivy_syntax::Span) -> TypeError {
    if let TypeError::Mismatch { expected_span, .. } | TypeError::ParameterCountMismatch { expected_span, .. } =
        &mut err
    {
        expected_span.get_or_insert(because);
    }
    err
}
