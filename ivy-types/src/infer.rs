//! Type inference using Algorithm W (Hindley-Milner).
//!
//! This module implements constraint-based type inference:
//! 1. Walk the AST, generating type variables and constraints
//! 2. Solve constraints via unification
//! 3. Apply the resulting substitution to get final types
//!
//! Reference: <https://smunix.github.io/dev.stephendiehl.com/fun/006_hindley_milner.html>
use crate::env::{Binding, LocalId, ModuleExports, Target, TypeEnv, TypeVarGen, BUILTIN_VAR_OFFSET};
use crate::error::{ArityNote, MissingIn, Provider, Takes, TypeError, TypeResult, TypeWarning};
use crate::evidence::Wanted;
use crate::ir::{self, Evidence, WantedId};
use crate::patterns::{self, Unreachable};
use crate::registry::{DefId, ImplInfo, ModuleId, RecordInfo, TraitInfo, TypeId, TypeKind, TypeRegistry};
use crate::subst::Subst;
use crate::suggest::did_you_mean;
use crate::types::{Scheme, TraitConstraint, Type, TypeVar};
use crate::unify::unify_with_subst;
use ivy_syntax::{
    expr::{Arg, Expr, MatchArm, Param},
    hints,
    pattern::Pattern,
    types::TypeExpr,
    BinOp, Ident, Literal, QualifiedName, Span, Spanned, UnaryOp,
};
use std::collections::{HashMap, HashSet};
use std::iter;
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
            Some(because) => crate::add_expected_span(error, because),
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

    fn infer_call(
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

    /// Check a pattern against the expected type; returns its IR and the names it binds
    pub fn infer_pattern(
        &mut self,
        pattern: &Spanned<Pattern>,
        expected: &Type,
        env: &TypeEnv,
    ) -> TypeResult<(ir::Pattern, Vec<(String, Binding)>)> {
        let mut bindings = Vec::new();
        let pattern = self.collect_pattern_bindings(pattern, expected, &mut bindings, env)?;
        Ok((pattern, bindings))
    }

    fn collect_pattern_bindings(
        &mut self,
        pattern: &Spanned<Pattern>,
        expected: &Type,
        bindings: &mut Vec<(String, Binding)>,
        env: &TypeEnv,
    ) -> TypeResult<ir::Pattern> {
        let span = pattern.span;
        let expected = self.subst.apply(expected);
        // The pattern's own shape is what's wrong, not a type the user wrote
        let doesnt_match = |error| match error {
            TypeError::Mismatch { .. } => TypeError::pattern_mismatch(&expected, span),
            other => other,
        };

        let kind = match &pattern.node {
            Pattern::Wildcard => ir::PatternKind::Wildcard,

            Pattern::Var(ident) => self.bind(&ident.name, &expected, bindings),

            Pattern::Lit(lit) => {
                let lit_ty = self.infer_lit(lit);
                unify_with_subst(&expected, &lit_ty, &mut self.subst, span).map_err(doesnt_match)?;
                ir::PatternKind::Lit(lit.clone())
            }

            Pattern::Tuple { elements } => {
                let tys: Vec<Type> = elements.iter().map(|_| self.gen.fresh_type()).collect();
                unify_with_subst(&Type::Tuple(tys.clone()), &expected, &mut self.subst, span).map_err(doesnt_match)?;
                let mut patterns = Vec::with_capacity(elements.len());
                for (pat, ty) in elements.iter().zip(tys.iter()) {
                    patterns.push(self.collect_pattern_bindings(pat, ty, bindings, env)?);
                }
                ir::PatternKind::Tuple(patterns)
            }

            Pattern::List { elements } => {
                // TODO: this is left over from the old `[head :: tail]` syntax. It makes `[[first, ..rest]]` match `[1, 2]`
                // instead of `[[1, 2]]`
                if let [cons @ Spanned {
                    node: Pattern::Cons { .. },
                    ..
                }] = elements.as_slice()
                {
                    return self.collect_pattern_bindings(cons, &expected, bindings, env);
                }

                let elem_ty = self.gen.fresh_type();
                unify_with_subst(&expected, &Type::list(elem_ty.clone()), &mut self.subst, span)
                    .map_err(doesnt_match)?;
                let mut patterns = Vec::with_capacity(elements.len());
                for pat in elements {
                    patterns.push(self.collect_pattern_bindings(pat, &elem_ty, bindings, env)?);
                }
                ir::PatternKind::List(patterns)
            }

            Pattern::Cons { head, tail } => {
                let elem_ty = self.gen.fresh_type();
                let list_ty = Type::list(elem_ty.clone());
                unify_with_subst(&expected, &list_ty, &mut self.subst, span).map_err(doesnt_match)?;
                let head = self.collect_pattern_bindings(head, &elem_ty, bindings, env)?;
                let tail = self.collect_pattern_bindings(tail, &list_ty, bindings, env)?;
                ir::PatternKind::Cons {
                    head: Box::new(head),
                    tail: Box::new(tail),
                }
            }

            Pattern::Constructor { name, args } => {
                let binding = match &name.module {
                    None => env.binding(&name.name.name),
                    Some(module) => {
                        let exports = Self::module_exports(module, env)?;
                        let member = &name.name;
                        let Some(binding) = exports.values.get(&member.name) else {
                            let suggestion =
                                did_you_mean(&member.name, exports.constructors.keys().map(String::as_str));
                            return Err(TypeError::undefined_module_member(
                                &module.name,
                                &member.name,
                                member.span,
                                suggestion.as_deref(),
                            ));
                        };
                        Some(binding)
                    }
                };
                let Some(Binding {
                    target: Target::Ctor(ctor),
                    scheme,
                }) = binding.cloned()
                else {
                    let suggestion = did_you_mean(&name.name.name, env.constructors.keys().map(String::as_str));
                    return Err(TypeError::undefined_constructor(
                        &name.name.name,
                        name.name.span,
                        suggestion,
                    ));
                };
                let (ctor_ty, _) = self.instantiate(&scheme, span);
                let declared = self.registry.constructor(ctor);
                let (owner, arity) = (declared.owner, declared.arity);
                // TODO(gtr): the name outlives the constructor when the repl redeclares its type without it. it
                // should go out of scope then, for expressions too
                if !self.registry.constructors_of(owner).contains(&ctor) {
                    return Err(TypeError::undefined_constructor(&name.name.name, name.name.span, None));
                }
                if args.len() != arity {
                    let takes = Takes::PatternArguments;
                    return Err(TypeError::arity_mismatch(
                        takes,
                        &name.to_string(),
                        arity,
                        args.len(),
                        span,
                    ));
                }

                let (arg_types, built) = match ctor_ty {
                    Type::Fun(arg_types, built) => (arg_types, *built),
                    constant => (Vec::new(), constant),
                };
                unify_with_subst(&expected, &built, &mut self.subst, span).map_err(doesnt_match)?;
                let mut patterns = Vec::with_capacity(args.len());
                for (arg, arg_ty) in args.iter().zip(&arg_types) {
                    patterns.push(self.collect_pattern_bindings(arg, arg_ty, bindings, env)?);
                }
                ir::PatternKind::Ctor { ctor, args: patterns }
            }

            Pattern::Record { name, fields } => {
                let (id, info) = self.record_named(name, env)?;
                let fresh_params: Vec<Type> = info.params.iter().map(|_| self.gen.fresh_type()).collect();
                let mut param_subst: HashMap<TypeVar, Type> = HashMap::new();
                for (p, fresh) in info.params.iter().zip(fresh_params.iter()) {
                    param_subst.insert(*p, fresh.clone());
                }

                let head_ty = Type::Named(self.registry.type_ref(id), fresh_params);
                unify_with_subst(&head_ty, &expected, &mut self.subst, span).map_err(doesnt_match)?;

                let mut patterns = Vec::with_capacity(fields.len());
                for (i, field) in fields.iter().enumerate() {
                    if let Some(earlier) = fields[..i].iter().find(|earlier| earlier.name.name == field.name.name) {
                        return Err(TypeError::DuplicateFieldPattern {
                            field: field.name.name.clone(),
                            span: field.span,
                            earlier_span: earlier.span,
                        });
                    }
                    let declared =
                        info.fields.iter().find(|f| f.name == field.name.name).ok_or_else(|| {
                            TypeError::undefined_field(&name.to_string(), &field.name.name, field.span)
                        })?;
                    let field_ty = substitute_type(&declared.ty, &param_subst);
                    let pattern = match &field.pattern {
                        Some(pat) => self.collect_pattern_bindings(pat, &field_ty, bindings, env)?,
                        None => ir::Pattern {
                            kind: self.bind(&field.name.name, &field_ty, bindings),
                            ty: field_ty,
                            span: field.span,
                        },
                    };
                    patterns.push((field.name.name.as_str().into(), pattern));
                }
                ir::PatternKind::Record {
                    type_id: id,
                    fields: patterns,
                }
            }

            Pattern::Or { left, right } => {
                // Both sides must bind the same names with unifiable types
                let mut left_bindings = Vec::new();
                let mut right_bindings = Vec::new();
                let left_pattern = self.collect_pattern_bindings(left, &expected, &mut left_bindings, env)?;
                let mut right_pattern = self.collect_pattern_bindings(right, &expected, &mut right_bindings, env)?;

                let left_names: HashSet<&str> = left_bindings.iter().map(|(n, _)| n.as_str()).collect();
                let right_names: HashSet<&str> = right_bindings.iter().map(|(n, _)| n.as_str()).collect();
                if left_names != right_names {
                    return Err(TypeError::OrPatternBindingMismatch { span });
                }

                for (lname, left) in &left_bindings {
                    let (_, right) = right_bindings
                        .iter()
                        .find(|(rname, _)| rname == lname)
                        .expect("name-set equality just verified");
                    unify_with_subst(&left.scheme.ty, &right.scheme.ty, &mut self.subst, span)?;
                }
                // A name must be the same local on both sides: the body sees only the left side's bindings
                let left_locals: HashMap<&str, LocalId> = left_bindings
                    .iter()
                    .map(|(name, binding)| match binding.target {
                        Target::Local(local) => (name.as_str(), local),
                        _ => unreachable!("a pattern binds `{name}` to a local"),
                    })
                    .collect();
                right_pattern.visit_mut(&mut |pattern| {
                    if let ir::PatternKind::Bind { local, name } = &mut pattern.kind {
                        *local = left_locals[&**name];
                    }
                });
                bindings.extend(left_bindings);
                ir::PatternKind::Or(Box::new(left_pattern), Box::new(right_pattern))
            }
        };
        Ok(ir::Pattern {
            kind,
            ty: expected,
            span,
        })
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

    /// A declared type applied to `args`, or to fresh type vars when none are written; an alias expands
    fn named_type(&mut self, id: TypeId, args: Vec<Type>, name: &QualifiedName) -> TypeResult<Type> {
        let def = self.registry.type_def(id);
        let args = if args.is_empty() {
            (0..def.params).map(|_| self.gen.fresh_type()).collect()
        } else if args.len() == def.params {
            args
        } else {
            return Err(TypeError::arity_mismatch(
                Takes::TypeArguments,
                &name.to_string(),
                def.params,
                args.len(),
                name.name.span,
            ));
        };
        Ok(match &def.kind {
            TypeKind::Alias(info) => substitute_type(&info.body, &info.params.iter().copied().zip(args).collect()),
            _ => Type::Named(self.registry.type_ref(id), args),
        })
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

    fn module_exports<'e>(module: &Ident, env: &'e TypeEnv) -> TypeResult<&'e ModuleExports> {
        env.get_module(&module.name)
            .ok_or_else(|| Self::unknown_module(module, env))
    }

    fn unknown_module(module: &Ident, env: &TypeEnv) -> TypeError {
        let suggestion = did_you_mean(&module.name, env.modules.keys().map(String::as_str));
        TypeError::UndefinedModule {
            name: module.name.clone(),
            span: module.span,
            // TODO: inside module Geo, `Geo.Shape` lands here and suggests `import Geo;`, a circular import, until a
            // module can name itself
            help: match suggestion {
                Some(suggestion) => format!("did you mean `{suggestion}`?"),
                None => format!("add `import {};` to use its definitions", module.name),
            },
        }
    }

    pub(crate) fn resolve_type(name: &QualifiedName, env: &TypeEnv) -> TypeResult<TypeId> {
        let member = &name.name;
        let Some(module) = &name.module else {
            return env
                .types
                .get(&member.name)
                .copied()
                .ok_or_else(|| Self::unknown_type(member, env));
        };
        let exports = Self::module_exports(module, env)?;
        exports.types.get(&member.name).copied().ok_or_else(|| {
            let suggestion = did_you_mean(&member.name, exports.types.keys().map(String::as_str));
            TypeError::undefined_module_member(&module.name, &member.name, member.span, suggestion.as_deref())
        })
    }

    fn unknown_type(ident: &Ident, env: &TypeEnv) -> TypeError {
        let primitives = Type::PRIMITIVES.iter().map(|(name, _)| *name);
        let suggestion = did_you_mean(&ident.name, env.types.keys().map(String::as_str).chain(primitives));
        TypeError::undefined_type(&ident.name, ident.span, suggestion)
    }

    pub fn type_expr_to_type(&mut self, ty_expr: &TypeExpr, env: &TypeEnv) -> TypeResult<Type> {
        self.type_expr_to_type_scoped(ty_expr, env, None)
    }

    pub fn type_expr_to_type_scoped(
        &mut self,
        ty_expr: &TypeExpr,
        env: &TypeEnv,
        mut scope: Option<&mut HashMap<String, Type>>,
    ) -> TypeResult<Type> {
        Ok(match ty_expr {
            TypeExpr::Named(name @ QualifiedName { module: Some(_), .. }) => {
                self.named_type(Self::resolve_type(name, env)?, vec![], name)?
            }
            TypeExpr::Named(qualified @ QualifiedName { name: ident, .. }) => {
                let name = &ident.name;
                if let Some(primitive) = Type::primitive(name) {
                    primitive
                } else if let Some(ty) = scope.as_ref().and_then(|sc| sc.get(name)) {
                    ty.clone()
                } else if let Some(id) = env.types.get(name).copied() {
                    self.named_type(id, vec![], qualified)?
                } else if let (Some(sc), true) = (scope, Self::looks_like_type_var(name)) {
                    let fresh = self.gen.fresh_type();
                    sc.insert(name.clone(), fresh.clone());
                    fresh
                } else {
                    return Err(Self::unknown_type(ident, env));
                }
            }
            TypeExpr::Apply { base, args } => {
                let id = Self::resolve_type(base, env)?;
                let mut type_args = Vec::new();
                for a in args {
                    type_args.push(self.type_expr_to_type_scoped(&a.node, env, scope.as_deref_mut())?);
                }
                self.named_type(id, type_args, base)?
            }
            TypeExpr::Function { params, result } => {
                let mut param_tys = Vec::with_capacity(params.len());
                for param in params {
                    param_tys.push(self.type_expr_to_type_scoped(&param.node, env, scope.as_deref_mut())?);
                }
                let result_ty = self.type_expr_to_type_scoped(&result.node, env, scope.as_deref_mut())?;
                Type::fun(param_tys, result_ty)
            }
            TypeExpr::Tuple { elements } => {
                let mut tys = Vec::new();
                for e in elements {
                    tys.push(self.type_expr_to_type_scoped(&e.node, env, scope.as_deref_mut())?);
                }
                Type::Tuple(tys)
            }
            TypeExpr::List { element } => {
                Type::list(self.type_expr_to_type_scoped(&element.node, env, scope.as_deref_mut())?)
            }
            TypeExpr::Unit => Type::Unit,
            TypeExpr::Var(ident) => {
                // Lowercase type variable in annotation
                if let Some(ref mut sc) = scope {
                    if let Some(ty) = sc.get(&ident.name) {
                        ty.clone()
                    } else {
                        let fresh = self.gen.fresh_type();
                        sc.insert(ident.name.clone(), fresh.clone());
                        fresh
                    }
                } else {
                    self.gen.fresh_type()
                }
            }
        })
    }

    fn looks_like_type_var(name: &str) -> bool {
        name.len() <= 3 && name.chars().all(char::is_uppercase)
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

fn substitute_type(ty: &Type, mapping: &HashMap<TypeVar, Type>) -> Type {
    Subst::from_mappings(mapping.clone()).apply(ty)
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::error::{CycleFix, Duplicate, HeadProblem, LetFix};
    use ivy_syntax::decl::Decl;
    use ivy_syntax::hints;
    use ivy_syntax::Builtin;
    use ivy_syntax::Spanned;

    fn check(code: &str) -> TypeResult<Type> {
        let program = ivy_parse::parse(code).expect("parse failed");
        let mut env = TypeEnv::with_builtins();
        let mut checker = TypeChecker::new();

        let mut result = Type::Unit;
        for decl in &program.declarations {
            result = infer_decl(&mut checker, decl, &mut env)?;
        }
        Ok(checker.finalize(&result))
    }

    fn infer_decl(checker: &mut TypeChecker, decl: &Spanned<Decl>, env: &mut TypeEnv) -> TypeResult<Type> {
        match &decl.node {
            Decl::Let { pattern, value, .. } => {
                let value_ty = checker.infer(value, env)?.ty;
                // Bind the pattern variable to the type
                if let Pattern::Var(ident) = &pattern.node {
                    let scheme = env.generalize(&checker.finalize(&value_ty));
                    let id = checker.define_value(ident);
                    env.insert(ident.name.clone(), Target::Def(id), scheme);
                }
                Ok(value_ty)
            }
            Decl::Fn(_) => Ok(Type::Unit), // TODO(gtr): Function declarations need more work...
            _ => Ok(Type::Unit),
        }
    }

    #[test]
    fn test_infer_arithmetic() {
        assert_eq!(check("1 + 2;").unwrap(), Type::Int);
        assert_eq!(check("3.0 * 4.0;").unwrap(), Type::Float);
    }

    #[test]
    fn test_infer_comparison() {
        assert_eq!(check("1 < 2;").unwrap(), Type::Bool);
        assert_eq!(check("1 == 2;").unwrap(), Type::Bool);
    }

    #[test]
    fn test_infer_list() {
        let ty = check("[1, 2, 3];").unwrap();
        assert_eq!(ty, Type::list(Type::Int));
    }

    #[test]
    fn test_infer_tuple() {
        let ty = check("(1, True);").unwrap();
        assert_eq!(ty, Type::Tuple(vec![Type::Int, Type::Bool]));
    }

    #[test]
    fn test_infer_if() {
        assert_eq!(check("if True then 1 else 2;").unwrap(), Type::Int);
    }

    #[test]
    fn test_infer_lambda() {
        // Lambda must be in expression context, not at top level
        let ty = check("let f = fn (x) => x + 1; f;").unwrap();
        assert_eq!(ty, Type::fun(vec![Type::Int], Type::Int));
    }

    #[test]
    fn test_type_error() {
        assert!(check("1 + True;").is_err());
    }

    #[test]
    fn test_if_branch_mismatch() {
        assert!(check("if True then 1 else \"no\";").is_err());
    }

    /// Run the full type-checking pipeline (handles type decls, including aliases).
    fn check_program(code: &str) -> TypeResult<()> {
        let program = ivy_parse::parse(code).expect("parse failed");
        let mut env = TypeEnv::with_builtins();
        let mut checker = TypeChecker::new();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
    }

    fn at(code: &str, text: &str) -> Span {
        let start = code.rfind(text).unwrap();
        Span::new(start, start + text.len())
    }

    fn check_module(code: &str) -> TypeResult<()> {
        let program = ivy_parse::parse(code).expect("parse failed");
        let mut checker = TypeChecker::new();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        crate::type_check_module(&program, &mut checker, &mut loader, "M").map(|_| ())
    }

    #[test]
    fn test_alias_simple() {
        assert!(check_program("type Latitude = Float; let x: Latitude = 45.0;").is_ok());
    }

    #[test]
    fn test_alias_mismatch() {
        // String value doesn't match a Float alias.
        assert!(check_program("type Latitude = Float; let x: Latitude = \"hi\";").is_err());
    }

    #[test]
    fn test_alias_compound() {
        let code = "type Env = [(String, Int)]; let e: Env = [(\"x\", 1), (\"y\", 2)];";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_alias_parametric() {
        let code = "type Pair<a, b> = (a, b); let p: Pair<Int, String> = (1, \"hi\");";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_alias_chain() {
        // Aliases of aliases should expand transitively
        let code = "type A = Int; type B = A; let x: B = 42;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_alias_function_type() {
        let code = "type IntFn = Int -> Int; fn double(x) => x * 2; let f: IntFn = double;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_newtype_distinct_from_underlying() {
        // Float cannot be assigned to a Latitude position.
        assert!(check_program("newtype Latitude = Float; let lat: Latitude = 45.0;").is_err());
    }

    #[test]
    fn test_newtype_construction() {
        // Wrapping with the constructor works.
        assert!(check_program("newtype Latitude = Float; let lat = Latitude(45.0);").is_ok());
    }

    #[test]
    fn test_newtype_unwrap_via_match() {
        let code = "newtype Latitude = Float; \
                    let lat = Latitude(45.0); \
                    let raw = match lat with | Latitude(f) => f end;";
        assert!(check_program(code).is_ok());
    }

    // annotation type-var scope is shared
    #[test]
    fn test_lambda_type_var_scope_is_consistent() {
        let code = "let f: a -> a = fn (x) => 5; let r = f(\"hi\");";
        assert!(check_program(code).is_err());
    }

    // record patterns must use the registry
    #[test]
    fn test_record_pattern_uses_registry() {
        let code = "type Person = { name: String, age: Int }; \
                    fn f(p) => match p with | Person { age = a } => a + \"oops\" end;";
        assert!(check_program(code).is_err());
    }

    // or-patterns must bind matching name sets
    #[test]
    fn test_or_pattern_requires_matching_bindings() {
        let code = "let r = match Some(1) with | Some(x) | None => x end;";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_match_guards() {
        let guarded = "fn sign(number: Int): Int => match number with | value if value > 0 => 1 | _ => 0 end;";
        assert!(check_program(guarded).is_ok());
        let not_bool = "fn sign(number: Int): Int => match number with | value if value => 1 | _ => 0 end;";
        assert!(check_program(not_bool).is_err());
        let only_guarded = "fn sign(number: Int): Int => match number with | value if value > 0 => 1 end;";
        let error = check_program(only_guarded).expect_err("a guarded arm covers nothing");
        assert!(matches!(error, TypeError::NonExhaustive { .. }));
        assert_eq!(
            miette::Diagnostic::help(&error).map(|help| help.to_string()),
            Some("a guard can be false, and then the next arm is tried: end with an arm that has no guard".to_string())
        );
    }

    #[test]
    fn test_result_chaining_is_rejected_without_the_name_hint() {
        use miette::Diagnostic;
        let error = check_program("fn first(result) => result?;").expect_err("`?` is not supported yet");
        assert!(matches!(error, TypeError::ResultChainingUnsupported { .. }));
        assert!(error.help().is_none());
    }

    #[test]
    fn test_true_and_false_are_ordinary_names() {
        assert!(check_program("fn check(false) => false;\nlet one: Int = check(1);").is_ok());
    }

    #[test]
    fn test_parentheses_keep_their_span() {
        let code = "let numbers = [(  1  ), \"apple\"];";
        let error = check_program(code).expect_err("a list mixes Int and String");
        let parenthesized = Span::new(code.find('(').unwrap(), code.find(')').unwrap() + 1);
        assert!(
            matches!(error, TypeError::Mismatch { expected_span: Some(span), .. } if span == parenthesized),
            "{error:?}"
        );
    }

    #[test]
    fn test_a_mismatch_is_reported_where_the_expected_type_meets_the_expression() {
        let code = "fn pick(flag: Bool): Int => if flag then 1 else \"two\";";
        let error = check_program(code).expect_err("the else branch is a String");
        assert!(
            matches!(error, TypeError::Mismatch { span, expected_span: Some(expected_span), .. }
                if span == at(code, "\"two\"") && expected_span == at(code, "Int")),
            "{error:?}"
        );
    }

    #[test]
    fn test_a_wrong_pipe_is_reported_as_a_call_given_its_input_last() {
        let add = "fn add(left: Int, right: Int) => left + right;\n";
        let code = format!("{add}let total = \"five\" |> add(1);");
        let error = check_program(&code).expect_err("the input is a String");
        assert!(
            matches!(error, TypeError::Mismatch { span, expected_span: Some(expected_span), .. }
                if span == at(&code, "\"five\"") && expected_span == at(&code, "add")),
            "{error:?}"
        );

        let code = format!("{add}let total = 5 |> add(1, 2);");
        let error = check_program(&code).expect_err("the pipe gives a third argument");
        assert!(
            matches!(error, TypeError::ArityMismatch { expected: 2, found: 3, span, note: Some(ArityNote::PipedLast(piped)), .. }
                if span == at(&code, "add(1, 2)") && piped == at(&code, "5")),
            "{error:?}"
        );

        let code = format!("{add}let total = 5 |> add(_, 1, 2);");
        let error = check_program(&code).expect_err("the pipe gives the first of three arguments");
        assert!(
            matches!(
                error,
                TypeError::ArityMismatch { note: Some(ArityNote::PipedIntoHole(piped)), .. } if piped == at(&code, "5")
            ),
            "{error:?}"
        );

        let code = "let number = 3;\nlet total = 5 |> number;";
        let error = check_program(code).expect_err("the stage is an Int");
        assert!(
            matches!(error, TypeError::NotCallable { ty: Type::Int, span } if span == at(code, "number")),
            "{error:?}"
        );
    }

    #[test]
    fn test_a_result_of_unknown_type_takes_no_extra_written_argument() {
        let never = "fn never(value) => never(value);\n";
        let code = format!("{never}fn pick(flag) => if flag then never(1, 2) else 3;");
        let error = check_program(&code).expect_err("`never` takes one argument");
        assert!(
            matches!(error, TypeError::ArityMismatch { expected: 1, found: 2, span, note: None, .. }
                if span == at(&code, "never(1, 2)")),
            "{error:?}"
        );
        let piped = format!("{never}fn pick(flag) => if flag then 2 |> never(1) else 3;");
        let error = check_program(&piped).expect_err("the pipe gives `never` a second argument");
        assert!(
            matches!(
                error,
                TypeError::ArityMismatch {
                    expected: 1,
                    found: 2,
                    note: Some(ArityNote::PipedLast(_)),
                    ..
                }
            ),
            "{error:?}"
        );
    }

    #[test]
    fn test_a_call_with_a_hole_is_a_function_of_the_missing_argument() {
        let pad = "let pad = fn (text: String, width: Int) => text;\n";
        let cases = [
            ("let padded = pad(_, 8);\npadded;", "String -> String"),
            ("let padded = pad(\"\", _);\npadded;", "Int -> String"),
        ];
        for (code, expected) in cases {
            assert_eq!(check(&format!("{pad}{code}")).unwrap().to_string(), expected, "{code}");
        }
        let generalised = "type Pair<a, b> = Pair(a, b);\nlet pairUp = Pair(_, True);\n\
                           let both = (pairUp(1), pairUp(\"one\"));";
        assert!(check_program(generalised).is_ok());
    }

    #[test]
    fn test_a_second_hole_in_a_call_is_an_error() {
        let code = "fn add(left: Int, right: Int) => left + right;\nlet both = add(_, _);";
        let error = check_program(code).expect_err("two holes");
        let first = code.find('_').unwrap();
        assert!(
            matches!(error, TypeError::SeveralHoles { span, first: first_span }
                if span == at(code, "_") && first_span == Span::new(first, first + 1)),
            "{error:?}"
        );
        let nested = "fn add(left: Int, right: Int) => left + right;\nlet nested = add(_, add(1, _)(2));";
        assert!(check_program(nested).is_ok());
    }

    #[test]
    fn test_a_wrong_argument_next_to_a_hole_points_at_the_argument() {
        let code = "fn add(left: Int, right: Int) => left + right;\nlet wrong = add(_, \"two\");";
        let error = check_program(code).expect_err("the second argument is a String");
        assert!(
            matches!(error, TypeError::Mismatch { span, .. } if span == at(code, "\"two\"")),
            "{error:?}"
        );
        let piped = "fn add(left: Int, right: Int) => left + right;\nlet wrong = \"one\" |> add(_, 2);";
        let error = check_program(piped).expect_err("the input is a String");
        assert!(
            matches!(error, TypeError::Mismatch { span, .. } if span == at(piped, "\"one\"")),
            "{error:?}"
        );
    }

    #[test]
    fn test_function_types_print_as_they_are_written() {
        let cases = [
            ("Int -> Bool", "Int -> Bool"),
            ("(Int, String) -> Bool", "(Int, String) -> Bool"),
            ("(Int -> Int) -> Int", "(Int -> Int) -> Int"),
            ("((Int, String)) -> Bool", "((Int, String)) -> Bool"),
            ("() -> Int", "() -> Int"),
            (
                "(Int, (Int, String) -> Bool) -> [Int -> Int]",
                "(Int, (Int, String) -> Bool) -> [Int -> Int]",
            ),
            ("(Int, [Int]) -> (Int, Int)", "(Int, [Int]) -> (Int, Int)"),
            ("Int -> (String -> Bool)", "Int -> (String -> Bool)"),
            ("(()) -> Int", "(()) -> Int"),
            ("() -> (() -> ())", "() -> (() -> ())"),
        ];
        let env = TypeEnv::with_builtins();
        let printed_type = |source: &str| {
            let parsed = ivy_parse::parse_type(source).unwrap_or_else(|e| panic!("{e}\n{source}"));
            let ty = TypeChecker::new().type_expr_to_type(&parsed.node, &env).unwrap();
            ty.normalize().to_string()
        };
        for (source, expected) in cases {
            assert_eq!(printed_type(source), expected, "{source}");
            assert_eq!(printed_type(expected), expected, "{expected} printed again");
        }
    }

    #[test]
    fn test_a_call_gives_exactly_the_declared_arguments() {
        let definitions = "fn add(left: Int, right: Int) => left + right;\n\
                           fn five() => 5;\n\
                           fn identity(value) => value;\n\
                           fn makeAdder(amount: Int) => fn (number: Int) => number + amount;\n\
                           type Pair<a, b> = Pair(a, b);\n\
                           type Signal = Off | On(Int);\n";
        let accepted = [
            "let sum: Int = add(1, 2);",
            "let number: Int = five();",
            "let function: () -> Int = five;",
            "let increment: Int -> Int = add(1, _);",
            "let adder: Int -> (Int -> Int) = makeAdder;",
            "let six: Int = makeAdder(1)(5);",
            "let six: Int = 5 |> (makeAdder(1));",
            "let six: Int = 5 |> add(1);",
            "let pair: Pair<Int, String> = Pair(1, \"one\");",
            "let half: String -> Pair<Int, String> = Pair(1, _);",
            "let signal: Signal = Off;",
            "let thunk: () -> Int = fn () => 1;",
            "fn apply(function) => function(1, 2);\nlet sum: Int = apply(add);",
        ];
        for code in accepted {
            let checked = check_program(&format!("{definitions}{code}"));
            assert!(checked.is_ok(), "{code}: {checked:?}");
        }

        let close = |code: &str| Span::new(code.len() - 2, code.len() - 1);
        let short = [
            (
                "let increment = add(1);",
                2,
                1,
                ArityNote::MissingLastArgument as fn(Span) -> ArityNote,
            ),
            ("let nothing = identity();", 1, 0, ArityNote::MissingOnlyArgument),
            ("let half = Pair(1);", 2, 1, ArityNote::MissingLastArgument),
        ];
        for (code, expected_count, found_count, note) in short {
            let code = format!("{definitions}{code}");
            let error = check_program(&code).expect_err("an argument is missing");
            assert!(
                matches!(&error, TypeError::ArityMismatch { expected, found, note: Some(found_note), .. }
                    if (*expected, *found, *found_note) == (expected_count, found_count, note(close(&code)))),
                "{code}: {error:?}"
            );
        }
        let wrong_count = [
            ("let sum = add(1, 2, 3);", 2, 3, None),
            ("let number = five(1);", 0, 1, None),
            ("let partial = add(_);", 2, 1, None),
            ("let increment = add();", 2, 0, None),
            ("let six = makeAdder(1, 5);", 1, 2, None),
            ("let six = 5 |> makeAdder(1);", 1, 2, Some("5")),
            ("let sum = 5 |> add;", 2, 1, Some("5")),
        ];
        for (code, expected_count, found_count, piped) in wrong_count {
            let code = format!("{definitions}{code}");
            let error = check_program(&code).expect_err("the wrong number of arguments");
            let expected_note = piped.map(|input| ArityNote::PipedLast(at(&code, input)));
            assert!(
                matches!(&error, TypeError::ArityMismatch { expected, found, note, .. }
                    if (*expected, *found, *note) == (expected_count, found_count, expected_note)),
                "{code}: {error:?}"
            );
        }
        let not_this_type = ["let number: Int = five;", "let signal = Off();", "let on: Signal = On;"];
        for code in not_this_type {
            let checked = check_program(&format!("{definitions}{code}"));
            assert!(
                matches!(checked, Err(TypeError::Mismatch { .. } | TypeError::NotCallable { .. })),
                "{code}: {checked:?}"
            );
        }
    }

    #[test]
    fn test_function_types_of_different_parameter_counts_are_different_types() {
        let definitions = "fn add(left: Int, right: Int) => left + right;\n\
                           fn each(function: a -> b, value: a): b => function(value);\n\
                           fn apply(function) => function(1, 2);\n";
        let cases = [
            ("let curried: Int -> (Int -> Int) = add;", 1, 2),
            ("let first = each(fn (left, right) => left, 1);", 1, 2),
            ("let result = apply(fn (number) => number);", 2, 1),
            ("let thunk: () -> Int = fn (unit: ()) => 1;", 0, 1),
        ];
        for (code, expected, found) in cases {
            let error = check_program(&format!("{definitions}{code}")).expect_err("the parameter counts differ");
            assert!(
                matches!(&error, TypeError::ParameterCountMismatch { expected_count, found_count, expected_span: Some(_), .. }
                    if (*expected_count, *found_count) == (expected, found)),
                "{code}: {error:?}"
            );
        }
    }

    #[test]
    fn test_a_clause_is_checked_against_what_its_function_is_expected_to_be() {
        let code = "fn add :: (Int, Int) -> Int;\nfn add(left) => left;";
        let error = check_program(code).expect_err("the signature has two parameters");
        assert!(
            matches!(&error, TypeError::ParameterCountMismatch { expected_count: 2, found_count: 1, span, expected_span, .. }
                if *span == at(code, "add") && *expected_span == Some(at(code, "(Int, Int) -> Int"))),
            "{error:?}"
        );
        assert!(
            error.to_string().ends_with("expected (Int, Int) -> Int, found a -> a"),
            "{error}"
        );

        let code = "fn five :: Int;\nfn five() => 5;";
        let error = check_program(code).expect_err("the signature is not a function");
        assert!(
            matches!(&error, TypeError::Mismatch { expected: Type::Int, found: Type::Fun(_, _), span, expected_span, .. }
                if *span == at(code, "five") && *expected_span == Some(at(code, "Int"))),
            "{error:?}"
        );

        let code = "fn isEven(number) => if number == 0 then 1 else isOdd(number - 1, 0);\n\
                    fn isOdd(number) => if number == 0 then 0 else isEven(number - 1);";
        let error = check_program(code).expect_err("`isOdd` takes one argument");
        assert!(
            matches!(&error, TypeError::ArityMismatch { takes: Takes::CallArguments, expected: 1, found: 2, span, .. }
                if *span == at(code, "isOdd(number - 1, 0)")),
            "{error:?}"
        );
        assert_eq!(error.to_string(), "`isOdd` takes 1 argument, but this call gives it 2");

        let sentences = [
            ("let sum = add(1);", "`add` takes 2 arguments, but this call gives it 1"),
            (
                "let sum = (add)(1);",
                "this function takes 2 arguments, but this call gives it 1",
            ),
            (
                "let sum = (fn (number) => number)();",
                "this function takes 1 argument, but this call gives it 0",
            ),
        ];
        for (code, sentence) in sentences {
            let error = check_program(&format!("fn add(left, right) => left + right;\n{code}"))
                .expect_err("an argument is missing");
            assert_eq!(error.to_string(), sentence, "{code}");
        }
    }

    #[test]
    fn test_a_mismatch_says_how_to_fix_what_it_can_tell() {
        let help = |code: &str| {
            let error = check_program(code).expect_err(code);
            miette::Diagnostic::help(&error).map(|help| help.to_string())
        };
        let cases = [
            ("fn five() => 5;\nlet six = five + 1;", Some(hints::UNCALLED)),
            ("fn five() => 5;\nlet number: Int = five;", Some(hints::UNCALLED)),
            ("fn five() => 5;\nlet number: String = five;", None),
            ("fn add(left: Int, right: Int) => left + right;\nlet curried: Int -> (Int -> Int) = add;", Some(hints::FUNCTION_RESULT)),
            ("let thunk: () -> Int = fn (unit) => 1;", Some(hints::NO_PARAMETERS)),
            ("type Handler = { run: Int -> Int };\nfn add(left: Int, right: Int) => left + right;\nlet handler = Handler { run = add };", None),
        ];
        for (code, expected) in cases {
            assert_eq!(help(code), expected.map(str::to_string), "{code}");
        }
        let unlabelled = "type Handler = { run: Int -> Int };\nfn add(left: Int, right: Int) => left + right;\n\
                          let handler = Handler { run = add };";
        let error = check_program(unlabelled).expect_err("`run` takes one argument");
        assert!(
            error
                .to_string()
                .ends_with("expected Int -> Int, found (Int, Int) -> Int"),
            "{error}"
        );
    }

    #[test]
    fn test_only_the_mismatch_with_the_expected_type_points_at_its_reason() {
        let code = "fn pick(number: Int): Int => if number then 1 else 2;";
        let error = check_program(code).expect_err("the condition is an Int");
        assert!(
            matches!(
                error,
                TypeError::Mismatch {
                    expected_span: None,
                    ..
                }
            ),
            "{error:?}"
        );
        let code = "type Point = { x: Int, y: Int };\n\
                    trait Area<a> { fn area(shape: a): Int; }\n\
                    impl Area for Point { fn area(point: Int) => 1; }";
        let error = check_program(code).expect_err("the parameter isn't a Point");
        let head = code.find("Point {").unwrap();
        assert!(
            matches!(error, TypeError::Mismatch { expected_span: Some(span), .. } if span == Span::new(head, head + 5)),
            "{error:?}"
        );
    }

    #[test]
    fn test_a_tuple_index_picks_its_element_type() {
        assert!(check_program("let second: String = (1, \"one\")[1];").is_ok());
        let annotated = "let second: ((Int, String)) -> Int = fn (pair) => pair[1];";
        assert!(matches!(check_program(annotated), Err(TypeError::Mismatch { .. })));
        assert!(matches!(
            check_program("let missing = (1, 2)[5];"),
            Err(TypeError::TupleIndexOutOfRange { index: 5, .. })
        ));
        let computed = "fn pick(pair: (Int, Int), position: Int) => pair[position];";
        assert!(matches!(
            check_program(computed),
            Err(TypeError::TupleIndexNotLiteral { .. })
        ));
    }

    #[test]
    fn test_impl_method_parameters_take_the_head_type() {
        let area = "type Point = { x: Int, y: Int };\n\
                    trait Area<a> { fn area(shape: a): Int; }\n\
                    impl Area for Point { fn area(point) => point.x * point.y; }\n\
                    let size: Int = area(Point { x = 2, y = 3 });";
        assert!(check_program(area).is_ok());
        let show = "type Point = { x: Int, y: Int };\n\
                    impl Show for Point { fn show(point) => \"Point({point.x}, {point.y})\"; }\n\
                    println(show(Point { x = 1, y = 2 }));";
        assert!(check_with_prelude(show).is_ok());
    }

    #[test]
    fn test_a_wrong_impl_body_is_a_mismatch_in_the_body() {
        let code = "type Point = { x: Int, y: Int };\n\
                    trait Area<a> { fn area(shape: a): Int; }\n\
                    impl Area for Point { fn area(point) => if point.x > 0 then point.x else \"none\"; }";
        let error = check_program(code).expect_err("the else branch is a String");
        let none = code.find("\"none\"").unwrap();
        assert!(
            matches!(error, TypeError::Mismatch { span, .. } if span == Span::new(none, none + 6)),
            "{error:?}"
        );
    }

    #[test]
    fn test_impl_bodies_resolve_their_field_accesses() {
        let total = "type Point = { x: Int, y: Int };\n\
                     type Cloud = { points: [Point] };\n\
                     trait Total<a> { fn total(value: a): Int; }\n\
                     impl Total for Cloud { fn total(cloud: Cloud) => foldl(fn (sum, point) => sum + point.x, 0, cloud.points); }\n\
                     let cloudTotal: Int = total(Cloud { points = [Point { x = 1, y = 2 }] });";
        assert!(check_with_prelude(total).is_ok());
        let unknown_field = "type Point = { x: Int, y: Int };\n\
                             type Cloud = { points: [Point] };\n\
                             trait Total<a> { fn total(value: a): Int; }\n\
                             impl Total for Cloud { fn total(cloud) => foldl(fn (sum, point) => sum + point.z, 0, cloud.points); }";
        let error = check_with_prelude(unknown_field).expect_err("Point has no field z");
        assert!(matches!(error, TypeError::UndefinedField { .. }), "{error:?}");
    }

    #[test]
    fn test_an_annotated_lambda_knows_its_parameter_types() {
        let code = "type Point = { x: Int, y: Int };\n\
                    type Cloud = { points: [Point] };\n\
                    let firstPoint: Cloud -> Point = fn (cloud) => cloud.points[0];";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_lambda_parameters_are_patterns() {
        let pair = "let addPair = fn ((left, right)) => left + right;\nlet total: Int = addPair((1, 2));";
        assert!(check_program(pair).is_ok());
        let wrapped =
            "type Box = Full(Int);\nlet open = fn (Full(content)) => content;\nlet count: Int = open(Full(1));";
        assert!(check_program(wrapped).is_ok());
        let not_a_pair = "let addPair = fn ((left, right)) => left + right;\nlet total = addPair(5);";
        let error = check_program(not_a_pair).expect_err("5 is not a pair");
        assert!(matches!(error, TypeError::Mismatch { .. }), "{error:?}");
    }

    #[test]
    fn a_pattern_standing_alone_must_fit_every_value() {
        let types = "type Option<a> = None | Some(a);\ntype Box = Full(Int);\ntype Point = { x: Int, y: Int };\n";
        let rejected = [
            (
                "let Some(inner) = Some(1);",
                MissingIn::Let,
                "this `let` pattern doesn't fit every value: it has no case for `None`",
            ),
            (
                "fn firstOf(items: [Int]): Int => do { let [first, ..] = items; first };",
                MissingIn::Let,
                "this `let` pattern doesn't fit every value: it has no case for `[]`",
            ),
            (
                "let (0, second) = (1, 2);",
                MissingIn::Let,
                "this `let` pattern doesn't fit every value",
            ),
            (
                "let Point { x = 0, y } = Point { x = 1, y = 2 };",
                MissingIn::Let,
                "this `let` pattern doesn't fit every value",
            ),
            (
                "let open = fn (Some(content)) => content + 1;",
                MissingIn::Parameter,
                "this parameter's pattern doesn't fit every value: it has no case for `None`",
            ),
            (
                "let add = fn ((left, right), True) => left + right;",
                MissingIn::Parameter,
                "this parameter's pattern doesn't fit every value: it has no case for `False`",
            ),
        ];
        for (source, expected, message) in rejected {
            let error = check_program(&format!("{types}{source}")).expect_err("the pattern can fail");
            assert!(
                matches!(&error, TypeError::NonExhaustive { position, .. } if *position == expected),
                "{source}: {error:?}"
            );
            assert_eq!(error.to_string(), message, "{source}");
        }
        let accepted = [
            "let (first, (second, _)) = (1, (2, 3));",
            "let Full(content) = Full(1);",
            "let Point { x, y = _ } = Point { x = 1, y = 2 };",
            "let whole = Some(1);",
            "fn sum(pair: (Int, Int)): Int => do { let (left, right) = pair; left + right };",
            "let open = fn (Full(content), (left, _), ()) => content + left;",
        ];
        for source in accepted {
            let result = check_program(&format!("{types}{source}"));
            assert!(result.is_ok(), "{source}: {result:?}");
        }
    }

    #[test]
    fn a_top_level_pattern_let_defines_its_names() {
        let accepted = [
            "let (first, second) = (1, \"one\");\nlet total: Int = first + 1;\nlet text: String = second;",
            "let total: Int = first + 1;\nlet (first, second) = (1, 2);",
            "type Box = Full(Int);\nlet Full(content) = Full(1);\nlet more: Int = content + 1;",
            "type Point = { x: Int, y: Int };\nlet Point { x, y = height } = Point { x = 1, y = 2 };\nlet area: Int = x * height;",
            "fn double(number: Int): Int => number * 2;\nlet (twice, same) = (double, fn (value) => value);\n\
             let four: Int = twice(same(2));",
        ];
        for source in accepted {
            let result = check_program(source);
            assert!(result.is_ok(), "{source}: {result:?}");
        }
        type Rejects = fn(&TypeError) -> bool;
        let rejected: [(&str, Rejects); 6] = [
            (
                "let (first, second) = (1, \"one\");\nlet total: Int = second;",
                |error| matches!(error, TypeError::Mismatch { .. }),
            ),
            (
                "let (same, other) = (fn (value) => value, 1);\nlet pair = (same(1), same(\"text\"));",
                |error| matches!(error, TypeError::Mismatch { .. }),
            ),
            ("let (first, second) = (1, 2);\nlet first = 3;", |error| {
                matches!(error, TypeError::DuplicateValue { .. })
            }),
            ("let (first, second) = (first, 2);", |error| {
                matches!(error, TypeError::CyclicDefinition { .. })
            }),
            ("let first :: String;\nlet (first, second) = (1, 2);", |error| {
                matches!(error, TypeError::Mismatch { .. })
            }),
            ("let (add, zero) = (fn (left, right) => left + right, 0);", |error| {
                matches!(error, TypeError::AmbiguousConstraint { .. })
            }),
        ];
        for (source, rejects) in rejected {
            let error = check_program(source).expect_err(source);
            assert!(rejects(&error), "{source}: {error:?}");
        }
        let signed = "let first :: Int;\nlet (first, second) = (1, 2);\nlet more: Int = first + second;";
        assert!(check_program(signed).is_ok());
    }

    #[test]
    fn test_top_level_destructuring_let_checks_its_pattern() {
        assert!(check_program("let (first, second) = (1, 2);").is_ok());
        let error = check_program("let (first, second) = 5;").expect_err("5 is not a pair");
        assert!(matches!(error, TypeError::PatternMismatch { .. }), "{error:?}");
    }

    // or-pattern bindings must unify across sides
    #[test]
    fn test_or_pattern_unifies_binding_types() {
        let code = "type Either = | L(Int) | R(String); \
                    fn f(e) => match e with | L(x) | R(x) => x end;";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_trait_decl_registers_methods() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    let r = show(42);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_no_impl_found_grounds_error() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    let r = show(True);";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_constraint_propagation_through_polymorphic_fn() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    fn greet(x) => show(x); \
                    let r = greet(42);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_constraint_propagation_unknown_impl() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    fn greet(x) => show(x); \
                    let r = greet(True);";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_unknown_trait_in_impl() {
        let code = "impl NoSuch for Int { fn foo(x) => x; }";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn two_impls_overlap_when_their_heads_have_the_same_constructor() {
        let check_heads = |first: &str, second: &str| {
            check_with_prelude(&format!(
                "type Boxes<a> = Option<a>;\n\
                 trait Label<a> {{ fn label(value: a): String; }}\n\
                 impl Label for {first} {{ fn label(_) => \"first\"; }}\n\
                 impl Label for {second} {{ fn label(_) => \"second\"; }}"
            ))
        };
        let overlapping = [
            ("Int", "Int"),
            ("()", "()"),
            ("[a]", "[item]"),
            ("(a, b)", "(b, a)"),
            ("Option<a>", "Option<item>"),
            ("Option<a>", "Boxes<a>"),
            ("a -> b", "a -> b"),
        ];
        for (first, second) in overlapping {
            let result = check_heads(first, second);
            assert!(
                matches!(result, Err(TypeError::OverlappingImpls { .. })),
                "{first} and {second}: {result:?}"
            );
        }
        let apart = [
            ("Int", "Float"),
            ("()", "(a, b)"),
            ("(a, b)", "(a, b, c)"),
            ("[a]", "Option<a>"),
            ("Option<a>", "Result<a, b>"),
            ("(a, b)", "(a, b) -> c"),
            ("a -> b", "(a, b) -> c"),
            ("a -> b", "() -> a"),
        ];
        for (first, second) in apart {
            let result = check_heads(first, second);
            assert!(result.is_ok(), "{first} and {second}: {result:?}");
        }
    }

    #[test]
    fn an_impl_head_is_a_constructor_applied_to_distinct_variables() {
        let check_head = |head: &str| {
            let code = format!(
                "type Meters = Int;\n\
                 type Names = [String];\n\
                 type Boxes<a> = Option<a>;\n\
                 type Twice<a> = (a, a);\n\
                 trait Label<a> {{ fn label(value: a): String; }}\n\
                 impl Label for {head} {{ fn label(_) => \"any\"; }}"
            );
            let result = check_with_prelude(&code);
            (code, result)
        };
        let alias = |name: &str, ty: Type| HeadProblem::Alias { name: name.into(), ty };
        let var = |index: u32| Type::Var(TypeVar(index));
        let rejected = [
            ("Option<Int>", "Int", HeadProblem::Fixed, "Option<a>"),
            ("Option<Option<a>>", "Option<a>", HeadProblem::Fixed, "Option<a>"),
            ("Result<a, Int>", "Int", HeadProblem::Fixed, "Result<a, b>"),
            ("(Int, String)", "Int", HeadProblem::Fixed, "(a, b)"),
            ("[String]", "String", HeadProblem::Fixed, "[a]"),
            ("Int -> a", "Int", HeadProblem::Fixed, "a -> b"),
            ("a -> Int", "Int", HeadProblem::Fixed, "a -> b"),
            ("(left, left)", "left", HeadProblem::Repeated, "(a, b)"),
            ("Result<T, T>", "T", HeadProblem::Repeated, "Result<a, b>"),
            ("Names", "Names", alias("Names", Type::list(Type::String)), "[a]"),
            ("[Meters]", "Meters", alias("Meters", Type::Int), "[a]"),
            (
                "Twice<a>",
                "Twice<a>",
                alias("Twice", Type::Tuple(vec![var(0), var(0)])),
                "(a, b)",
            ),
        ];
        for (head, pointed_at, expected_problem, form) in rejected {
            match check_head(head) {
                (
                    code,
                    Err(TypeError::ImplHeadTooSpecific {
                        general, problem, span, ..
                    }),
                ) => {
                    assert_eq!(span, at(&code, pointed_at), "{head}");
                    assert_eq!(
                        (problem, general.to_string().as_str()),
                        (expected_problem, form),
                        "{head}"
                    );
                }
                (_, other) => panic!("{head}: {other:?}"),
            }
        }
        let accepted = [
            "Int",
            "()",
            "[item]",
            "(a, b)",
            "Option<a>",
            "Result<T, E>",
            "a -> b",
            "() -> a",
            "Meters",
            "Boxes<a>",
        ];
        for head in accepted {
            let (_, result) = check_head(head);
            assert!(result.is_ok(), "{head}: {result:?}");
        }
    }

    #[test]
    fn test_multi_param_trait_rejected() {
        let code = "trait Bad<a, b> { fn x(a: a, b: b): a; }";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn a_trait_method_uses_the_trait_type() {
        let rejected = [
            ("fn other(value: b, count: Int): Int;", "other"),
            ("fn count: Int;", "count"),
            ("fn pair: (b, Int) -> b;", "pair"),
            ("fn same(value: a): a; fn other(): Int;", "other"),
            ("fn swap(first, second) => (second, first);", "swap"),
        ];
        for (methods, pointed_at) in rejected {
            let code = format!("trait Sample<a> {{ {methods} }}");
            match check_with_prelude(&code) {
                Err(TypeError::TraitTypeNotUsed { span, .. }) => {
                    assert_eq!(&code[span.start..span.end], pointed_at, "{methods}");
                }
                other => panic!("{methods}: {other:?}"),
            }
        }
        let accepted = [
            "fn describe(value: a): String;",
            "fn equal(first: a, second: a): Bool;",
            "fn pick(tag: Int, value: a): String;",
            "fn total(items: [a]): Int;",
            "fn inside(value: Option<a>): Int;",
            "fn run(action: a -> Int): Int;",
            "fn parse(text: String): Option<a>;",
            "fn pick: (Int, a) -> String;",
            "fn default(): a;",
            "fn total(items: [a]): Int => 0;",
            "fn default(): a => todo(\"a default\");",
            "fn repeat(_: a, 0: Int): Int => 0; fn repeat(_, count) => count;",
        ];
        for methods in accepted {
            let result = check_with_prelude(&format!("trait Sample<a> {{ {methods} }}"));
            assert!(result.is_ok(), "{methods}: {result:?}");
        }
    }

    #[test]
    fn only_a_function_leaves_its_impls_to_each_use() {
        let traits = "trait Default<a> { fn default(): a; fn name(value: a): String; }\n\
                      impl Default for Int { fn default() => 0; fn name(number) => \"int\"; }\n";
        let accepted = [
            "let smallest: Int = default();",
            "let label = name;\nlet both = (label(1), label(2));",
            "let label = fn (value) => name(value);",
            "let label = (fn (value) => name(value));",
            "let label = name(_);",
            "let label: Int -> String = do { name };",
            "let same = do { fn (value) => value };",
            "let empty = [];",
            "let double = do { fn (number) => number + number };\nlet both = (double(1), double(1.5));",
            "fn double(number) => number + number;\n\
             fn compose(outer, inner) => fn (value) => outer(inner(value));\n\
             let quadruple = compose(double, double);\nlet both = (quadruple(2), quadruple(1.5));",
        ];
        for source in accepted {
            let result = check_with_prelude(&format!("{traits}{source}"));
            assert!(result.is_ok(), "{source}: {result:?}");
        }
        let rejected = [
            ("let smallest = default();", "Default", LetFix::Type),
            ("let smallest = [default()];", "Default", LetFix::Type),
            ("let pair = (name, 1);", "Default", LetFix::Type),
            ("let shown = (show, 1);", "Show", LetFix::Type),
            ("let label = do { name };", "Default", LetFix::Lambda { params: 1 }),
            (
                "fn pairUp(left) => fn (right) => show(left) ++ show(right);\nlet withOne = pairUp(1);",
                "Show",
                LetFix::Lambda { params: 1 },
            ),
            (
                "fn pairUp(left) => fn (right) => show(left) ++ show(right);\nlet withOne = pairUp(1)(_);",
                "Show",
                LetFix::Lambda { params: 1 },
            ),
            (
                "let both = do { fn (left, right) => name(left) ++ name(right) };",
                "Default",
                LetFix::Lambda { params: 2 },
            ),
        ];
        for (source, needed, expected_fix) in rejected {
            match check_with_prelude(&format!("{traits}{source}")) {
                Err(TypeError::LetNeedsType { trait_name, fix, .. }) => {
                    assert_eq!((trait_name.as_str(), fix), (needed, expected_fix), "{source}");
                }
                other => panic!("{source}: {other:?}"),
            }
        }
    }

    #[test]
    fn a_let_mut_has_one_type_for_every_use() {
        let accepted = [
            "let mut render = fn (value) => \"none\";\n\
             fn install() => do { render = fn (value) => show(value); };\n\
             let installed = install();\nlet shown: String = render(42);",
            "let mut (render, count) = (fn (value) => \"none\", 0);\n\
             fn install() => do { render = fn (value) => show(value); };\n\
             let shown: String = render(42);",
            "let mut same = fn (value) => value;\nlet kept: Int = same(1);",
            "let mut add = fn (left, right) => left + right;\nlet sum = add(1.5, 2.5);",
            "let mut current: Int -> String = show;\nlet shown = current(1);",
        ];
        for source in accepted {
            let result = check_with_prelude(source);
            assert!(result.is_ok(), "{source}: {result:?}");
        }
        let mismatched = [
            "let mut current = show;\nlet first = current(1);\nlet second = current(\"a\");",
            "let mut same = fn (value) => value;\nfn change() => do { same = fn (value) => value + 1; };\n\
             let text = same(\"a\");",
            "let mut same = fn (left, right) => left == right;\nlet first = same(1, 2);\n\
             fn change() => do { same = fn (left, right) => eq(left, right); };\nlet second = same(\"a\", \"b\");",
            "let mut add = fn (left, right) => left + right;\nlet first = add(1, 2);\nlet second = add(1.5, 2.5);",
            "fn local() => do {\n\
               let mut render = fn (value) => \"none\";\n\
               render = fn (value) => show(value);\n\
               render(42) ++ render(\"a\")\n\
             };",
            "let mut (render, count) = (fn (value) => \"none\", 0);\n\
             let first = render(42);\nlet second = render(\"a\");",
        ];
        for source in mismatched {
            let result = check_with_prelude(source);
            assert!(
                matches!(result, Err(TypeError::Mismatch { .. })),
                "{source}: {result:?}"
            );
        }
        let unfixed = [
            "let mut render = fn (value) => show(value);",
            "let mut render = fn (value) => \"none\";\nfn install() => do { render = fn (value) => show(value); };",
            "let mut (render, count) = (fn (value) => \"none\", 0);\n\
             fn install() => do { render = fn (value) => show(value); };",
        ];
        for source in unfixed {
            match check_with_prelude(source) {
                Err(TypeError::LetNeedsType {
                    name,
                    fix,
                    needed_by: Some(_),
                    ..
                }) => assert_eq!((name.as_str(), fix), ("render", LetFix::MutType), "{source}"),
                other => panic!("{source}: {other:?}"),
            }
        }
    }

    #[test]
    fn a_let_mut_keeps_its_one_type_across_inputs_and_modules() {
        let holder = "module Holder;\n\
                      pub let mut render = fn (value) => \"none\";\n\
                      pub let mut same = fn (value) => value;";
        #[derive(Debug, PartialEq)]
        enum Checked {
            Yes,
            Mismatch,
            NeedsType,
        }
        use Checked::{Mismatch, NeedsType, Yes};
        let sessions: [(&[&str], &[Checked]); 6] = [
            (
                &[
                    "let mut render = fn (value) => \"none\";",
                    "render(42);",
                    "fn install() => do { render = fn (value) => show(value); };",
                    "render(\"a\");",
                ],
                &[Yes, Yes, Yes, Mismatch],
            ),
            (
                &[
                    "let mut render = fn (value) => \"none\";",
                    "fn install() => do { render = fn (value) => show(value); };",
                    "render(42);",
                ],
                &[Yes, NeedsType, Yes],
            ),
            (
                &[
                    "import Holder;",
                    "fn keep(value) => Holder.same(value);",
                    "(keep(1), keep(\"a\"));",
                ],
                &[Yes, Yes, Mismatch],
            ),
            (
                &[
                    "from Holder import same;",
                    "fn keep(value) => same(value);",
                    "(keep(1), keep(\"a\"));",
                ],
                &[Yes, Yes, Mismatch],
            ),
            (
                &["import Holder;", "Holder.render = fn (value) => show(value);"],
                &[Yes, NeedsType],
            ),
            (
                &["import Holder;\nHolder.render = fn (value) => show(value);"],
                &[NeedsType],
            ),
        ];
        for (inputs, expected) in sessions {
            let (_, results) = check_inputs_with_modules("let-mut", &[("holder.ivy", holder)], inputs);
            let checked: Vec<Checked> = results
                .iter()
                .zip(inputs)
                .map(|(result, input)| match result {
                    Ok(()) => Yes,
                    Err(TypeError::Mismatch { .. }) => Mismatch,
                    // The `let mut` is in another input or file: the one label is on the use, in this input's text
                    Err(TypeError::LetNeedsType {
                        fix: LetFix::MutType,
                        span,
                        needed_by: None,
                        ..
                    }) if &input[span.start..span.end] == "show" => NeedsType,
                    Err(other) => panic!("{input}: {other:?}"),
                })
                .collect();
            assert_eq!(checked, expected, "{inputs:?}");
        }
    }

    #[test]
    fn an_impl_search_that_never_ends_stops_at_its_limit() {
        let code = "type Wrap<a> = Wrap(a);\n\
                    trait Deep<a> { fn deep(value: a): Int; }\n\
                    impl Deep for Wrap<a> where Deep<Wrap<Wrap<a>>> { fn deep(value) => 0; }\n\
                    let depth = deep(Wrap(1));";
        let error = check_with_prelude(code).expect_err("the impl asks for itself at a larger type");
        assert!(matches!(error, TypeError::ImplSearchTooDeep { .. }), "{error:?}");
    }

    #[test]
    fn a_type_nothing_settles_is_unit_for_the_derived_traits_only() {
        let code = |source: &str| {
            format!(
                "trait Size<a> {{ fn size(value: a): Int; }}\n\
                 impl Size for [a] where Size<a> {{ fn size(values) => 0; }}\n\
                 impl Size for () {{ fn size(unit) => 0; }}\n\
                 type Box = Box(Int);\n\
                 {source}"
            )
        };
        let accepted = [
            "println(show([]));",
            "println(show(Ok(1)));",
            "println(eq(None, None));",
            "println(compare([], []));",
            "let (items, count) = ([], 0);\nprintln(show(items));",
            "impl Show for Box { fn show(box) => show([]); }",
        ];
        for source in accepted {
            let result = check_with_prelude(&code(source));
            assert!(result.is_ok(), "{source}: {result:?}");
        }
        let ambiguous = [
            "println(size([]));",
            "let (items, count) = ([], 0);\nprintln(size(items));",
            "impl Size for Box { fn size(box) => size([]); }",
            "impl Size for Box { fn size(box) => do { let unused = fn (value) => size(value); 1 }; }",
            "let (label, count) = (fn (value) => show(value), 0);",
        ];
        for source in ambiguous {
            let result = check_with_prelude(&code(source));
            assert!(
                matches!(result, Err(TypeError::AmbiguousConstraint { .. })),
                "{source}: {result:?}"
            );
        }
        let no_impl = check_with_prelude(&code("println(show(fn (value) => size(value)));"));
        assert!(matches!(no_impl, Err(TypeError::NoImplFound { .. })), "{no_impl:?}");
        let (_, results) = check_inputs_with_modules(
            "settled-type",
            &[],
            &[
                "let (items, count) = ([], 0);",
                "println(show(items));",
                "let more = [1, ..items];",
            ],
        );
        assert!(
            matches!(results[..], [Ok(()), Ok(()), Err(TypeError::Mismatch { .. })]),
            "{results:?}"
        );
    }

    #[test]
    fn a_written_tuple_impl_is_the_one_that_counts() {
        let code = |source: &str| {
            format!(
                "trait Label<a> {{ fn label(value: a): String; }}\n\
                 impl Label for Int {{ fn label(number) => \"int\"; }}\n\
                 impl Show for (a, b) where Label<a> {{ fn show((left, right)) => label(left); }}\n\
                 {source}"
            )
        };
        for source in [
            "show((1, 1.5));",
            "show((1, fn (value: Int) => value));",
            "show((1.5, 1, 1));",
        ] {
            let result = check_with_prelude(&code(source));
            assert!(result.is_ok(), "{source}: {result:?}");
        }
        for source in ["show((1.5, 1));", "show([(1.5, 1)]);"] {
            let result = check_with_prelude(&code(source));
            assert!(
                matches!(result, Err(TypeError::NoImplFound { .. })),
                "{source}: {result:?}"
            );
        }
    }

    #[test]
    fn test_impl_with_where_clause() {
        let code = "trait Show<a> { fn show(x: a): String; } \
                    impl Show for Int { fn show(n) => __intToString(n); } \
                    type Option<a> = | None | Some(a); \
                    impl Show for Option<a> where Show<a> { \
                        fn show(None) => \"None\"; \
                        fn show(Some(x)) => __intToString(0); \
                    } \
                    let r = show(Some(5));";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_num_constraint_via_arithmetic_int() {
        let code = "fn double(x) => x + x; let r = double(3);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_num_constraint_via_arithmetic_float() {
        let code = "fn double(x) => x + x; let r = double(3.0);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_num_constraint_rejects_non_numeric() {
        let code = "fn double(x) => x + x; let r = double(\"hi\");";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_blanket_impl_rejected() {
        let code = "trait T<a> { fn t(x: a): Bool; } \
                    impl T for a { fn t(_) => True; }";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_impl_method_can_call_sibling_trait_method() {
        let code = "type Foo = | Bar; \
                    trait MyEq<a> { \
                        fn myeq(x: a, y: a): Bool; \
                        fn myneq(x: a, y: a): Bool; \
                    } \
                    impl MyEq for Foo { \
                        fn myeq(Bar, Bar) => True; \
                        fn myneq(x, y) => not myeq(x, y); \
                    }";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_default_impl_method() {
        let code = "trait Eq<a> { \
                        fn eq(x: a, y: a): Bool; \
                        fn neq(x: a, y: a): Bool => not (eq(x, y)); \
                    } \
                    impl Eq for Bool { fn eq(True, True) => True; fn eq(False, False) => True; fn eq(_, _) => False; } \
                    let r = neq(True, False);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_forward_reference() {
        let code = "fn a(n: Int): Int => b(n); fn b(n: Int): Int => n + 1;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_mutual_recursion() {
        let code = "fn isEven(0): Bool => True; \
                    fn isEven(n: Int): Bool => isOdd(n - 1); \
                    fn isOdd(0): Bool => False; \
                    fn isOdd(n: Int): Bool => isEven(n - 1); \
                    let r = isEven(10);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_polymorphic_fn_used_at_two_types() {
        let code = "fn wrap(x: a): [a] => [x]; \
                    let xs = wrap(1); \
                    let ys = wrap(\"hi\");";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_forward_referenced_helper_generalizes() {
        let code = "fn myLen(xs: [a]): Int => myFold(fn (n, _) => n + 1, 0, xs); \
                    fn myFold(f: (b, a) -> b, acc: b, []): b => acc; \
                    fn myFold(f: (b, a) -> b, acc: b, [x, ..xs]): b => myFold(f, f(acc, x), xs); \
                    let p = myLen([1, 2, 3]); \
                    let q = myLen([[1], [2]]);";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_module_forward_reference() {
        let code = "module M; \
                    pub fn replicate(n: Int, x: a): [a] => go(n, x, []); \
                    fn go(0, _: a, acc: [a]): [a] => acc; \
                    fn go(n: Int, x: a, acc: [a]): [a] => go(n - 1, x, [x, ..acc]);";
        assert!(check_module(code).is_ok());
    }

    #[test]
    fn test_record_field_access_typechecks() {
        let code = "type Point = { x: Int, y: Int }; \
                    let p = Point { x = 1, y = 2 }; \
                    let a: Int = p.x;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_record_generic_at_two_types() {
        let code = "type Box<a> = { value: a }; \
                    let b = Box { value = 1 }; \
                    let c = Box { value = \"hi\" }; \
                    let n: Int = b.value; \
                    let s: String = c.value;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_record_update_typechecks() {
        let code = "type Point = { x: Int, y: Int }; \
                    let p = Point { x = 1, y = 2 }; \
                    let q = { p | y = 99 }; \
                    let a: Int = q.x;";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_record_undefined_field_rejected() {
        let code = "type Point = { x: Int, y: Int }; \
                    let p = Point { x = 1, y = 2 }; \
                    let a = p.z;";
        assert!(check_program(code).is_err());
    }

    #[test]
    fn test_field_access_on_inferred_lambda_param() {
        let code = "type Box = { value: Int }; \
                    fn apply(f: Box -> Int, b: Box): Int => f(b); \
                    let r = apply(fn (x) => x.value, Box { value = 5 });";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn test_unresolvable_field_access_is_error() {
        let code = "fn get(r) => r.value;";
        assert!(check_program(code).is_err());
    }

    fn help(code: &str) -> Option<String> {
        use miette::Diagnostic;
        let error = check_with_prelude(code).expect_err("expected a type error");
        error.help().map(|help| help.to_string())
    }

    #[test]
    fn test_hints_for_common_mistakes() {
        let cases = [
            (
                "fn f(n: Int): Bool => if n = 0 then True else False;",
                "to compare two values, use `==`".to_string(),
            ),
            (
                "fn f(xs: [Int]): Int => len(xs);",
                hints::foreign_name("len").unwrap().to_string(),
            ),
            (
                "import List;\nfn f(xs: [Int]) => List.enumerat(xs);",
                hints::module_member("List", "enumerat", Some("enumerate")),
            ),
            ("fn f(n: Int) => range(0, n);", hints::import_module("range", "List")),
            ("let flag = true;", hints::foreign_name("true").unwrap().to_string()),
            (
                "fn f(list: [Int]) => isEmpty?(list);",
                hints::QUESTION_IN_NAME.to_string(),
            ),
        ];
        for (code, expected) in cases {
            assert_eq!(help(code), Some(expected), "{code}");
        }
    }

    fn with_prelude() -> (TypeChecker, TypeEnv, ivy_parse::ModuleLoader) {
        use std::fs;
        let mut loader = ivy_parse::ModuleLoader::new(vec!["../lib".into()]);
        let mut checker = TypeChecker::new();
        let mut env = TypeEnv::with_builtins();
        let prelude = ivy_parse::parse(&fs::read_to_string("../lib/prelude.ivy").unwrap()).unwrap();
        crate::check_prelude(&prelude, &mut checker, &mut env, &mut loader).unwrap();
        (checker, env, loader)
    }

    fn check_with_prelude(code: &str) -> TypeResult<()> {
        let (mut checker, mut env, mut loader) = with_prelude();
        let program = ivy_parse::parse(code).expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
    }

    /// Check `inputs` one after another, as the REPL does, with the prelude and the module `files` on the search path
    fn check_inputs_with_modules(
        folder: &str,
        files: &[(&str, &str)],
        inputs: &[&str],
    ) -> (TypeChecker, Vec<TypeResult<()>>) {
        use std::{env, fs, process};
        let dir = env::temp_dir().join(format!("ivy-{folder}-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        for (file, source) in files {
            fs::write(dir.join(file), source).unwrap();
        }
        let (mut checker, mut env, mut loader) = with_prelude();
        loader.prepend_search_path(dir.clone());
        let results = inputs
            .iter()
            .map(|input| {
                let program = ivy_parse::parse(input).expect("parse failed");
                crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
            })
            .collect();
        fs::remove_dir_all(&dir).unwrap();
        (checker, results)
    }

    #[test]
    fn a_module_is_kept_once_after_the_modules_it_imports() {
        let files = [
            (
                "geometry.ivy",
                "module Geometry;\npub fn double(number: Int): Int => number * 2;",
            ),
            (
                "shapes.ivy",
                "module Shapes;\nimport Geometry;\npub fn grow(size: Int): Int => Geometry.double(size);",
            ),
        ];
        let inputs = [
            "import Shapes;\nlet broken: Int = \"text\";",
            "import Geometry;\nimport Shapes;\nlet grown = Shapes.grow(2);",
        ];
        let (checker, results) = check_inputs_with_modules("kept-modules", &files, &inputs);
        assert!(matches!(results[..], [Err(_), Ok(())]), "{results:?}");
        let kept: Vec<_> = checker
            .modules
            .iter()
            .map(|module| checker.registry.module_name(module.id).map(ToString::to_string))
            .collect();
        assert_eq!(
            kept,
            [
                Some("Prelude".to_string()),
                Some("Geometry".to_string()),
                Some("Shapes".to_string())
            ]
        );
    }

    #[test]
    fn a_module_imported_by_a_rejected_input_keeps_its_impls() {
        let money = "module Money;\n\
                     pub type Cents = Cents(Int);\n\
                     impl Show for Cents { fn show(Cents(amount)) => \"cents\"; }\n\
                     pub fn cents(amount: Int): Cents => Cents(amount);";
        let inputs = [
            "import Money;\nlet broken: Int = \"text\";",
            "import Money;\nlet shown: String = show(Money.cents(1250));",
        ];
        let (_, results) = check_inputs_with_modules("rejected-import", &[("money.ivy", money)], &inputs);
        assert!(matches!(results[..], [Err(_), Ok(())]), "{results:?}");
    }

    #[test]
    fn every_builtin_has_a_scheme_with_its_arity() {
        let (_, env, _) = with_prelude();
        for &builtin in Builtin::ALL {
            for name in builtin.names() {
                let scheme = env.get(name).unwrap_or_else(|| panic!("`{name}` has no type"));
                let Type::Fun(params, _) = &scheme.ty else {
                    panic!("`{name}` is not a function: {}", builtin.signature());
                };
                assert_eq!(params.len(), builtin.arity(), "`{name}`: {}", builtin.signature());
            }
        }
    }

    #[test]
    fn clauses_with_different_arities_are_rejected() {
        let function = "fn combine(first) => fn (second) => first + second;\n\
                        fn combine(first, second) => first * second;";
        assert!(matches!(
            check_program(function),
            Err(TypeError::ClauseArityMismatch {
                expected: 1,
                found: 2,
                ..
            })
        ));
        let method = "trait Describe<a> { fn describe(value: a): String; }\n\
                      impl Describe for Int {\n\
                        fn describe(0) => \"zero\";\n\
                        fn describe(number, extra) => \"other\";\n\
                      }";
        assert!(matches!(
            check_program(method),
            Err(TypeError::ClauseArityMismatch {
                expected: 1,
                found: 2,
                ..
            })
        ));
    }

    #[test]
    fn an_impl_method_takes_as_many_parameters_as_its_trait_declares() {
        let traits = "trait Pair<a> { fn pair(left: a, right: a): Int; fn make(): a; \
                      fn both(left: a, right: a): Int => 0; }\n";
        let cases = [
            ("impl Pair for Int { fn pair(left) => 1; }", "pair", 2, 1),
            ("impl Pair for Int { fn pair(left, middle, right) => 1; }", "pair", 2, 3),
            ("impl Pair for Int { fn pair() => 1; }", "pair", 2, 0),
            ("impl Pair for Int { fn make(seed) => 1; }", "make", 0, 1),
            ("impl Pair for Int { fn both(left) => 1; }", "both", 2, 1),
            (
                "impl Pair for [b] { fn pair([]) => 1; fn pair(items) => 2; }",
                "pair",
                2,
                1,
            ),
        ];
        for (code, name, declared, written) in cases {
            let first_clause = traits.len() + code.find(name).unwrap();
            match check_program(&format!("{traits}{code}")) {
                Err(TypeError::MethodArityMismatch {
                    trait_name,
                    method,
                    expected,
                    found,
                    span,
                }) => assert_eq!(
                    (trait_name.as_str(), method.as_str(), expected, found, span),
                    (
                        "Pair",
                        name,
                        declared,
                        written,
                        Span::new(first_clause, first_clause + name.len())
                    ),
                    "{code}"
                ),
                other => panic!("{code}: {other:?}"),
            }
        }
    }

    #[test]
    fn mutually_recursive_functions_are_generalised_together() {
        let size_first = "fn size([]) => 0;\n\
                          fn size([head, ..tail]) => 1 + helper(tail);\n\
                          fn helper(items) => size(items);\n\
                          let counts = (size([1, 2, 3]), size([\"a\"]));";
        let helper_first = "fn helper(items) => size(items);\n\
                            fn size([]) => 0;\n\
                            fn size([head, ..tail]) => 1 + helper(tail);\n\
                            let counts = (size([1, 2, 3]), size([\"a\"]));";
        assert!(check_program(size_first).is_ok());
        assert!(check_program(helper_first).is_ok());
    }

    #[test]
    fn an_impl_needing_a_trait_of_its_head_variable_asks_for_a_where() {
        let code = "type Box<a> = Full(a) | Empty;\n\
                    impl Show for Box<a> {\n\
                      fn show(Full(inner)) => \"Full(\" ++ show(inner) ++ \")\";\n\
                      fn show(Empty) => \"Empty\";\n\
                    }";
        match check_with_prelude(code) {
            Err(TypeError::ImplNeedsWhere { needed, .. }) => assert_eq!(needed, "Show<a>"),
            other => panic!("{other:?}"),
        }
        let with_where = code.replace("impl Show for Box<a>", "impl Show for Box<a> where Show<a>");
        assert!(check_with_prelude(&with_where).is_ok());
    }

    #[test]
    fn an_impl_that_narrows_its_head_variable_is_rejected() {
        let code = "type Box<a> = Full(a) | Empty;\n\
                    impl Show for Box<a> {\n\
                      fn show(Full(inner)) => show(inner + 1);\n\
                      fn show(Empty) => \"Empty\";\n\
                    }";
        match check_with_prelude(code) {
            Err(TypeError::MethodNarrows { what, ty, .. }) => {
                assert_eq!((what.as_str(), ty.as_str()), ("`a`", "`Int`"));
            }
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn an_impl_may_use_its_own_trait_at_its_head() {
        let code = "type Tree<a> = Leaf | Node(Tree<a>, a, Tree<a>);\n\
                    trait Size<a> { fn size(value: a): Int; }\n\
                    impl Size for Tree<a> {\n\
                      fn size(Leaf) => 0;\n\
                      fn size(Node(left, _, right)) => size(left) + 1 + size(right);\n\
                    }\n\
                    let total = size(Node(Leaf, 3, Node(Leaf, 4, Leaf)));";
        assert!(check_with_prelude(code).is_ok());
    }

    #[test]
    fn a_default_with_a_type_error_is_rejected() {
        let code = "trait Count<a> { fn count(value: a): Int => \"many\"; }";
        assert!(matches!(check_program(code), Err(TypeError::Mismatch { .. })));
    }

    #[test]
    fn a_default_that_narrows_its_parameter_is_rejected() {
        let code = "trait Count<item> { fn count(value: item): Int => onlyNumbers(value); }\n\
                    fn onlyNumbers(number: Int): Int => number;";
        match check_program(code) {
            Err(TypeError::MethodNarrows { what, ty, .. }) => {
                assert_eq!((what.as_str(), ty.as_str()), ("`item`", "`Int`"));
            }
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn a_default_that_fixes_another_signature_type_is_rejected() {
        let code = "trait Bump<a> {\n\
                      fn base(value: a): Int;\n\
                      fn bump(value: a, amount): Int => amount + 1;\n\
                    }";
        match check_program(code) {
            Err(TypeError::MethodNarrows { what, ty, .. }) => {
                assert_eq!((what.as_str(), ty.as_str()), ("the type of `amount`", "`Int`"));
            }
            other => panic!("{other:?}"),
        }
    }

    #[test]
    fn a_default_needing_another_trait_for_its_parameter_is_rejected() {
        for body in ["show(value)", "show([value])"] {
            let code = format!("trait Describe<a> {{ fn describe(value: a): String => {body}; }}");
            assert!(
                matches!(
                    check_with_prelude(&code),
                    Err(TypeError::DefaultNeedsAnotherTrait { .. })
                ),
                "{body}"
            );
        }
    }

    #[test]
    fn a_default_calling_its_own_trait_at_another_type_is_rejected() {
        let code = "trait Describe<a> {\n\
                      fn describe(value: a): String;\n\
                      fn withFlag(value: a): String => describe(value) ++ describe(True);\n\
                    }\n\
                    impl Describe for Int { fn describe(number) => \"number\"; }";
        assert!(matches!(check_program(code), Err(TypeError::NoImplFound { .. })));
    }

    #[test]
    fn a_default_may_use_an_impl_written_after_it() {
        let code = "trait Describe<a> {\n\
                      fn describe(value: a): String;\n\
                      fn withCount(value: a): String => describe(value) ++ \" x\" ++ describe(3);\n\
                    }\n\
                    impl Describe for Int { fn describe(number) => show(number); }\n\
                    println(withCount(4));";
        assert!(check_with_prelude(code).is_ok());
    }

    #[test]
    fn a_rejected_input_leaves_nothing_for_the_next_one() {
        let unsolved_constraint = ["show(missing(1));", "1;"];
        let unsolved_field = ["fn broken(point) => point.x + missing(1);", "1;"];
        for inputs in [unsolved_constraint, unsolved_field] {
            let (_, results) = check_inputs_with_modules("rejected-input", &[], &inputs);
            assert!(matches!(results[..], [Err(_), Ok(())]), "{inputs:?}: {results:?}");
        }
        let assumed_impl = [
            "type Point = { x: Int };",
            "impl Show for Point { fn show(point) => 5; }",
            "let text = show(Point { x = 1 });",
        ];
        let (_, results) = check_inputs_with_modules("rejected-impl", &[], &assumed_impl);
        assert!(matches!(results[..], [Ok(()), Err(_), Err(_)]), "{results:?}");
    }

    #[test]
    fn a_rejected_impl_can_be_entered_again() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let inputs = [
            "type Point = { x: Int, y: Int };",
            "impl Show for Point { fn show(point) => point.x; }",
            "impl Show for Point { fn show(point) => \"point\"; }",
        ];
        let results = inputs.map(|input| {
            let program = ivy_parse::parse(input).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
        });
        assert!(matches!(results, [Ok(()), Err(_), Ok(())]), "{results:?}");
    }

    #[test]
    fn a_default_may_use_another_trait_at_a_known_type() {
        let code = "trait Describe<a> { fn describe(value: a): String => show(5); }";
        assert!(check_with_prelude(code).is_ok());
    }

    #[test]
    fn a_default_may_use_an_impl_that_holds_for_its_parameter() {
        let code = "trait Size<a> { fn size(value: a): Int; }\n\
                    impl Size for [element] { fn size(items) => 7; }\n\
                    trait Wrap<a> { fn wrapped(value: a): Int => size([value]); }";
        assert!(check_program(code).is_ok());
    }

    #[test]
    fn a_let_in_a_cycle_is_rejected() {
        let local = |name: &str| CycleFix::LocalLet { name: name.into() };
        let declare = |names: &[&str]| CycleFix::DeclareFn {
            names: names.iter().map(ToString::to_string).collect(),
        };
        let drop_use = |name: &str| CycleFix::DropUse { name: name.into() };
        let cases = [
            ("let total = total + 1;", "total -> total", local("total")),
            (
                "let total :: Int;\nlet total = total + 1;",
                "total -> total",
                local("total"),
            ),
            ("let length = length([1]);", "length -> length", local("length")),
            (
                "let (first, second) = (1, first + 1);",
                "first -> first",
                CycleFix::LetPerName,
            ),
            (
                "let countdown = (fn (number) => countdown(number - 1));",
                "countdown -> countdown",
                declare(&["countdown"]),
            ),
            (
                "fn grow(number) => base + number;\nlet base = grow(1);",
                "base -> grow -> base",
                drop_use("base"),
            ),
            (
                "let low = high;\nlet high = low;",
                "low -> high -> low",
                drop_use("low"),
            ),
            (
                "let ping = fn (number) => pong(number);\nlet pong = fn (number) => ping(number);",
                "ping -> pong -> ping",
                declare(&["ping", "pong"]),
            ),
            (
                "let ping = fn (number) => pong(number);\nfn pong(number) => ping(number);",
                "ping -> pong -> ping",
                declare(&["ping"]),
            ),
            (
                "let step = fn (number) => base + number;\nlet base = step(1);",
                "step -> base -> step",
                drop_use("base"),
            ),
            (
                "fn widen(size) => high + size;\nfn bounds(size) => (0, widen(size));\nlet (low, high) = bounds(3);",
                "high -> bounds -> widen -> high",
                drop_use("high"),
            ),
            (
                "let table = build(3);\nfn build(0) => table;\nfn build(size) => fill(size);\nfn fill(size) => build(size - 1);",
                "table -> build -> table",
                drop_use("table"),
            ),
        ];
        for (code, expected, expected_fix) in cases {
            match check_with_prelude(code) {
                Err(TypeError::CyclicDefinition { cycle, fix, .. }) => {
                    assert_eq!((cycle.join(" -> ").as_str(), fix), (expected, expected_fix), "{code}");
                }
                other => panic!("{code}: {other:?}"),
            }
        }
    }

    #[test]
    fn test_definition_shadows_prelude() {
        assert!(check_with_prelude("fn map(x: Int): Int => x + 1;\nlet y: Int = map(1);").is_ok());
        assert!(check_with_prelude("fn length(s: String): Int => 0;\nlet n: Int = length(\"a\");").is_ok());
        assert!(check_with_prelude("let length = 5;\nlet n: Int = length;").is_ok());
    }

    #[test]
    fn test_shadowing_warns_once_per_session() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let inputs = [
            ("fn length(xs) => 999;", vec![("length", "the prelude")]),
            ("fn length(xs) => 0;", vec![]),
            (
                "import List;\nfn zip(xs, ys) => [];\nfn reverse(xs) => xs;",
                vec![("reverse", "the prelude")],
            ),
            (
                "from List import range;\nfn range(a, b) => [a];",
                vec![("range", "List")],
            ),
            ("from List import range;\nfn range(a, b) => [b];", vec![]),
            (
                "let (head, total, map) = (1, 2, 3);",
                vec![("head", "the prelude"), ("map", "the prelude")],
            ),
            ("type Maybe<a> = | None | Just(a);", vec![("None", "the prelude")]),
            (
                "type Wrapper = | Option(Int) | Result;\ntype Some = { value: Int };",
                vec![],
            ),
        ];
        for (code, expected) in inputs {
            let program = ivy_parse::parse(code).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
            let warnings: Vec<(&str, String)> = checker
                .warnings
                .iter()
                .map(|warning| {
                    let TypeWarning::ShadowedName { name, provider, span } = warning else {
                        panic!("{code}: unexpected {warning:?}");
                    };
                    assert_eq!(&code[span.start..span.end], name, "{code}");
                    (name.as_str(), provider.to_string())
                })
                .collect();
            let expected: Vec<(&str, String)> = expected.into_iter().map(|(n, p)| (n, p.to_string())).collect();
            assert_eq!(warnings, expected, "{code}");
        }
    }

    #[test]
    fn test_rejected_input_leaves_session_names() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let inputs = [
            ("fn filter(xs) => \"a\" + 1;", None),
            ("fn filter(xs) => xs;", Some(1)),
            ("type Light = | Red;\nlet x: Int = \"s\";", None),
            ("type Suit = | Red | Black;", Some(0)),
        ];
        for (code, warnings) in inputs {
            let program = ivy_parse::parse(code).expect("parse failed");
            let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
            assert_eq!(result.map(|_| checker.warnings.len()).ok(), warnings, "{code}");
        }
    }

    #[test]
    fn test_a_name_has_one_top_level_definition() {
        let duplicate = |code: &str| match check_with_prelude(code) {
            Err(TypeError::DuplicateValue {
                name,
                duplicate: Duplicate::Name,
                span,
                earlier_span,
            }) => Some((name, earlier_span.start, span.start)),
            _ => None,
        };
        let total = |earlier, again| Some(("total".to_string(), earlier, again));
        assert_eq!(duplicate("let total = 1;\nlet total = total + 1;"), total(4, 19));
        assert_eq!(duplicate("let total = 1;\nfn total() => 2;"), total(4, 18));
        assert_eq!(duplicate("fn total() => 2;\nlet total = 1;"), total(3, 21));
        assert_eq!(duplicate("let (total, rest) = (1, 2);\nlet total = 3;"), total(5, 32));

        assert!(check_with_prelude("fn pick() => do { let total = 1; let total = total + 1; total };").is_ok());

        let (mut checker, mut env, mut loader) = with_prelude();
        for input in ["let total = 1;", "let total = 2;", "fn total() => 3;"] {
            let program = ivy_parse::parse(input).expect("parse failed");
            let checked = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
            assert!(checked.is_ok(), "{input}");
        }
    }

    #[test]
    fn anything_between_two_clauses_ends_the_function() {
        let apart = [
            "fn step(0) => 0; let base = 1; fn step(number) => number;",
            "fn step(0) => 0; 1 + 1; fn step(number) => number;",
            "fn step(0) => 0; fn other() => 1; fn step(number) => number;",
            "fn step(0) => 0; type Light = Red | Green; fn step(number) => number;",
            "fn step(0) => 0; fn other :: Int -> Int; fn step(number) => number; fn other(number) => number;",
            "fn step(0) => 0; fn step :: Int -> Int; fn step(number) => number;",
            "fn step(number) => number; let base = 1; fn step(number) => number;",
            "trait Sample<a> { fn describe(value: a): String; fn label(value: a): String; }\n\
             impl Sample for Bool {\n\
             fn describe(True) => \"on\"; fn label(flag) => \"flag\"; fn describe(False) => \"off\";\n\
             }",
            "trait Sample<a> {\n\
             fn scale(value: a, 0: Int): Int => 0; fn label(value: a): String; fn scale(_, factor) => factor;\n\
             }",
            "trait Sample<a> {\n\
             fn scale(value: a, 0: Int): Int => 0; fn label(value: a): Int => 1; fn scale(_, factor) => factor;\n\
             }",
        ];
        for code in apart {
            match check_with_prelude(code) {
                Err(TypeError::DuplicateValue {
                    name,
                    duplicate: Duplicate::Clauses,
                    span,
                    earlier_span,
                }) => {
                    let defined =
                        |span: Span| code[..span.start].ends_with("fn ") && code[span.start..].starts_with(&name);
                    assert!(
                        defined(earlier_span) && defined(span) && earlier_span.start < span.start,
                        "{code}"
                    );
                }
                other => panic!("{code}: {other:?}"),
            }
        }
        let together = [
            "fn step :: Int -> Int; fn step(0) => 0; fn step(number) => number;",
            "fn step(0) => 0; fn step(number) => number; fn step :: Int -> Int;",
            "fn step(0) => 0; -- the base case\n\nfn step(number) => number;",
            "fn even(0) => True; fn even(number) => odd(number - 1);\n\
             fn odd(0) => False; fn odd(number) => even(number - 1);",
        ];
        for code in together {
            let result = check_with_prelude(code);
            assert!(result.is_ok(), "{code}: {result:?}");
        }
    }

    #[test]
    fn test_duplicate_constructors() {
        let duplicate = |result: TypeResult<()>| match result {
            Err(TypeError::DuplicateDefinition {
                name,
                type_name,
                earlier_span,
                ..
            }) => Some((name, type_name, earlier_span.map(|span| span.start))),
            _ => None,
        };
        let in_one_program = check_with_prelude("type Light = | Red | Yellow | Green;\ntype Suit = | Red | Black;");
        assert_eq!(
            duplicate(in_one_program),
            Some(("Red".into(), "Light".into(), Some(15)))
        );
        let in_one_type = check_with_prelude("type Coin = | Heads | Heads;");
        assert_eq!(duplicate(in_one_type), Some(("Heads".into(), "Coin".into(), Some(14))));

        let (mut checker, mut env, mut loader) = with_prelude();
        let light = ivy_parse::parse("type Light = | Red | Yellow | Green;").expect("parse failed");
        crate::check_program_with_env(&light, &mut checker, &mut env, &mut loader).unwrap();
        for code in ["type Light = | Red | Amber | Green;", "type Fruit = | Yellow;"] {
            let program = ivy_parse::parse(code).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
        }
        let helpers = ivy_parse::parse("module Helpers;\npub type Color = | Red | Blue;").expect("parse failed");
        crate::type_check_module(&helpers, &mut checker, &mut loader, "Helpers").unwrap();
        let suit = ivy_parse::parse("type Suit = | Red | Black;").expect("parse failed");
        let across_inputs = crate::check_program_with_env(&suit, &mut checker, &mut env, &mut loader);
        assert_eq!(
            duplicate(across_inputs.map(drop)),
            Some(("Red".into(), "Light".into(), None))
        );
        let renamed = ivy_parse::parse("type Light = | Red | Amber | Green;").expect("parse failed");
        crate::check_program_with_env(&renamed, &mut checker, &mut env, &mut loader).unwrap();
    }

    #[test]
    fn names_resolve_to_definitions() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let mut twice = Vec::new();
        let inputs = [
            "from List import last;\nfn twice :: Int -> Int;\nfn twice(x) => x * 2;",
            "fn twice(x) => x + x;",
        ];
        for code in inputs {
            let program = ivy_parse::parse(code).expect("parse failed");
            crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
            twice.push(env.binding("twice").unwrap().target.clone());
        }
        assert_eq!(twice[0], twice[1], "a redefinition keeps its ID");

        let registry = &checker.registry;
        let describe = |name: &str| match &env.binding(name).unwrap().target {
            Target::Def(id) => {
                let def = registry.def(*id);
                match registry.module_name(def.module) {
                    Some(module) => format!("{module}.{}", def.name),
                    None => def.name.to_string(),
                }
            }
            Target::Local(_) => "local".to_string(),
            Target::Ctor(id) => format!("constructor {}", registry.constructor(*id).name),
            Target::Method(id, method) => format!("method {}.{method}", registry.trait_info(*id).name),
            Target::Builtin(builtin) => format!("builtin {}", builtin.name()),
        };
        let names = ["twice", "map", "last", "show", "__show", "Some", "print"];
        let expected = [
            "twice",
            "Prelude.map",
            "List.last",
            "method Show.show",
            "method Show.show",
            "constructor Some",
            "builtin print",
        ];
        assert_eq!(names.map(describe), expected);
    }

    #[test]
    fn test_modules_see_prelude() {
        assert!(check_with_prelude("import String;\nimport List;\nlet last: Option<Int> = List.last([1, 2]);").is_ok());
        let module =
            ivy_parse::parse("module Sums;\npub fn total(xs: [Int]): Int => foldl(fn (a, b) => a + b, 0, xs);")
                .expect("parse failed");
        let (mut checker, _, mut loader) = with_prelude();
        assert!(crate::type_check_module(&module, &mut checker, &mut loader, "Sums").is_ok());
    }

    #[test]
    fn test_modules_own_their_types() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let modules = [
            (
                "A",
                "module A;\npub type Point = { x: Int };\npub fn origin(): Point => Point { x = 0 };\n\
                 pub fn horizontal(point: Point): Int => point.x;\npub fn size(): Int => 1;",
            ),
            (
                "B",
                "module B;\npub type Point = { name: String };\npub fn label(point: Point): String => point.name;\n\
                 pub fn size(): Int => 2;",
            ),
        ];
        for (name, code) in modules {
            let program = ivy_parse::parse(code).expect("parse failed");
            let exports = crate::type_check_module(&program, &mut checker, &mut loader, name).unwrap();
            checker.checked_modules.insert(name.to_string(), exports);
        }
        let size = |module: &str| checker.checked_modules[module].values["size"].target.clone();
        assert_ne!(size("A"), size("B"));
        let inputs = [
            ("import A;\nlet column: Int = A.horizontal(A.origin());", Ok(())),
            (
                "import A;\nimport B;\nlet name = B.label(A.origin());",
                Err("type mismatch: expected B.Point, found A.Point".to_string()),
            ),
            (
                "import B;\nfrom A import Point, size;\nfrom B import Point, size;\nfn describe(point: Point): String => B.label(point);",
                Ok(()),
            ),
        ];
        for (code, expected) in inputs {
            let program = ivy_parse::parse(code).expect("parse failed");
            let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
            assert_eq!(result.map(drop).map_err(|error| error.to_string()), expected, "{code}");
        }
        let shadowed: Vec<(&str, String)> = checker
            .warnings
            .iter()
            .map(|warning| {
                let TypeWarning::ShadowedName { name, provider, .. } = warning else {
                    panic!("unexpected {warning:?}");
                };
                (name.as_str(), provider.to_string())
            })
            .collect();
        assert_eq!(shadowed, [("Point", "A".to_string()), ("size", "A".to_string())]);
    }

    #[test]
    fn test_qualified_names() {
        use miette::Diagnostic;
        let geo = "module Geo;\npub type Shape = | Dot(Int) | Square(Int);\npub type Point = { x: Int };\n\
                   pub type Box<a> = | Box(a);\ntype Secret = { code: Int };\npub fn size(shape: Shape): Int => 1;";
        let member = |name: &str, suggestion| {
            let help = hints::module_member("Geo", name, suggestion);
            Err((format!("module Geo has no public `{name}`"), Some(help)))
        };
        let clash = |name: &str| {
            let help = format!(
                "`{name}.` could then mean either one: rename the constructor, or import the module as another name"
            );
            Err((
                format!("`{name}` names both a constructor and an imported module"),
                Some(help),
            ))
        };
        let undefined_geo = Err((
            "undefined module: Geo".to_string(),
            Some("add `import Geo;` to use its definitions".to_string()),
        ));
        let cases = [
            ("import Geo;\nlet shape: Geo.Shape = Geo.Dot(1);", Ok(())),
            (
                "import Geo;\nimport Geo as geometry;\nlet measured: Int = geometry.size(Geo.Dot(1));",
                Ok(()),
            ),
            (
                "import Geo as geometry;\nfn sizeOf(geometry: Int) => geometry.size;",
                Err(("type Int is not a record".to_string(), None)),
            ),
            (
                "import Geo as geometry;\ntype Holder = { size: String };\n\
                 let geometry = Holder { size = \"big\" };\nlet label: String = geometry.size;",
                Ok(()),
            ),
            (
                "import Geo as Shapes;\nfn area(shape: Shapes.Shape): Int =>\n  \
                 match shape with | Shapes.Dot(side) => side | Shapes.Square(side) => side * side end;",
                Ok(()),
            ),
            (
                "type Color = | Dot | Ring;\nimport Geo;\n\
                 let side = match Geo.Dot(2) with | Geo.Dot(side) => side | Geo.Square(side) => side end;",
                Ok(()),
            ),
            (
                "import Geo;\nlet side = match Geo.Dot(2) with | Geo.Dot(side) => side end;",
                Err((
                    "non-exhaustive patterns, missing: Geo.Square(_)".to_string(),
                    Some("add arms for: Geo.Square(_), or use `_` to catch all".to_string()),
                )),
            ),
            (
                "import Geo;\ntype Shape = Geo.Shape;\nlet shape: Shape = Geo.Dot(1);",
                Ok(()),
            ),
            (
                "import Geo;\nlet column = match Geo.Point { x = 0 } with | Geo.Point { x } => x end;",
                Ok(()),
            ),
            (
                "import Geo;\nlet shape: Geo.Shap = Geo.Dot(1);",
                member("Shap", Some("Shape")),
            ),
            (
                "import Geo;\nlet secret = Geo.Secret { code = 0 };",
                member("Secret", None),
            ),
            (
                "import Geo;\nlet side = match Geo.Dot(1) with | Geo.Circle(side) => side | _ => 0 end;",
                member("Circle", None),
            ),
            (
                "import Geo;\nlet shape: Gep.Shape = Geo.Dot(1);",
                Err((
                    "undefined module: Gep".to_string(),
                    Some("did you mean `Geo`?".to_string()),
                )),
            ),
            ("import Geo as Shapes;\nlet sizer = Geo.size;", undefined_geo.clone()),
            ("from Geo import size;\nlet sizer = Geo.size;", undefined_geo),
            (
                "import Geo;\nlet boxed: Geo.Box<Int, Int> = Geo.Box(1);",
                Err(("Geo.Box expects 1 argument, but 2 were provided".to_string(), None)),
            ),
            (
                "import Geo;\nlet shape = Geo.Dot(1, 2);",
                Err(("`Geo.Dot` takes 1 argument, but this call gives it 2".to_string(), None)),
            ),
            (
                "import Geo;\nlet shape = Gep.Dot(1);",
                Err((
                    "undefined module: Gep".to_string(),
                    Some("did you mean `Geo`?".to_string()),
                )),
            ),
            (
                "import Geo;\nlet side = match Geo.Square(3) with | Dot(side) => side | _ => 0 end;",
                Err(("undefined constructor: Dot".to_string(), None)),
            ),
            ("import Geo;\ntype Wrap = | Geo(Int);", clash("Geo")),
            ("type Box = | Wrap(Int);\nimport Geo as Wrap;", clash("Wrap")),
            ("import Geo as Some;", clash("Some")),
        ];
        for (code, expected) in cases {
            let (mut checker, mut env, mut loader) = with_prelude();
            let module = ivy_parse::parse(geo).expect("parse failed");
            let exports = crate::type_check_module(&module, &mut checker, &mut loader, "Geo").unwrap();
            checker.checked_modules.insert("Geo".to_string(), exports);
            let program = ivy_parse::parse(code).expect("parse failed");
            let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader)
                .map(drop)
                .map_err(|error| (error.to_string(), error.help().map(|help| help.to_string())));
            assert_eq!(result, expected, "{code}");
        }
    }

    #[test]
    fn test_constructor_stays_in_its_module() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let program = ivy_parse::parse(
            "type Maybe<a> = | None | Just(a);\nimport List;\nlet last: Option<Int> = List.last([1]);",
        )
        .expect("parse failed");
        crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).unwrap();
        let module = ivy_parse::parse(
            "module Options;\npub fn orZero(option: Option<Int>): Int => match option with | None => 0 | Some(number) => number end;",
        )
        .expect("parse failed");
        assert!(crate::type_check_module(&module, &mut checker, &mut loader, "Options").is_ok());
    }

    #[test]
    fn test_type_names_resolve() {
        use miette::Diagnostic;
        let cases = [
            (
                "type Point = { x: Int };\nfn describe(point: Pont): Int => 0;",
                Err(("undefined type: Pont".to_string(), Some("did you mean `Point`?".to_string()))),
            ),
            (
                "type Shape = | Dot(Coord);\ntype Coord = (Lat, Lat);\ntype Lat = Float;\nlet dot: Shape = Dot((1.0, 2.0));",
                Ok(()),
            ),
            (
                "type Tree = | Leaf | Node(Forest);\ntype Forest = [Tree];\nlet tree = Node([Leaf]);",
                Ok(()),
            ),
            (
                "type Chain = [Link];\ntype Link = (Chain, Int);",
                Err((
                    "cyclic type alias: Chain".to_string(),
                    Some("alias cycle: Chain -> Link -> Chain".to_string()),
                )),
            ),
            (
                "let pair: Option<Int, Int> = None;",
                Err(("Option expects 1 argument, but 2 were provided".to_string(), None)),
            ),
            ("let some: Option = Some(1);", Ok(())),
            (
                "let point = Point { x = 1 };",
                Err(("undefined type: Point".to_string(), None)),
            ),
            (
                "type Pair = (Int, Int);\ntype Pair = | Pair(Int);",
                Err(("duplicate definition: Pair".to_string(), None)),
            ),
        ];
        for (code, expected) in cases {
            let result = check_with_prelude(code)
                .map_err(|error| (error.to_string(), error.help().map(|help| help.to_string())));
            assert_eq!(result, expected, "{code}");
        }
    }

    #[test]
    fn a_rejected_input_changes_nothing() {
        // Each session ends with an input that only checks if an earlier, rejected one left something behind
        let sessions: &[&[(&str, bool)]] = &[
            &[
                (
                    "trait Describe<a> { fn describe(value: a): String; fn loud(value: a): String if 1 > 2 => \"!\"; }",
                    false,
                ),
                ("impl Describe for Int { fn describe(number) => \"number\"; }", false),
            ],
            &[
                ("type Colour = Red | Green; let broken: Int = \"text\";", false),
                ("let colour = Red;", false),
                ("let colour: Colour = Colour;", false),
            ],
            &[
                (
                    "type Point = { x: Int }; impl Show for Point { fn show(point) => 5; }",
                    false,
                ),
                ("let point = Point { x = 1 };", false),
            ],
            &[("let first = 1; let second: Int = \"text\";", false), ("first;", false)],
        ];
        for inputs in sessions {
            let sources: Vec<&str> = inputs.iter().map(|(source, _)| *source).collect();
            let (_, results) = check_inputs_with_modules("rejected-input-state", &[], &sources);
            let checked: Vec<bool> = results.iter().map(Result::is_ok).collect();
            let expected: Vec<bool> = inputs.iter().map(|(_, checks)| *checks).collect();
            assert_eq!(checked, expected, "{sources:?}: {results:?}");
        }
    }

    #[test]
    fn a_pattern_cannot_name_a_constructor_its_type_dropped() {
        for arms in [
            "| Green => 0 | Red => 1 | Blue => 2",
            "| Red => 1 | Blue => 2 | Green => 0",
        ] {
            let (mut checker, mut env, mut loader) = with_prelude();
            let inputs = [
                "type Color = Red | Green;".to_string(),
                "type Color = Blue | Red;".to_string(),
                format!("fn name(color: Color): Int => match color with {arms} end;"),
            ];
            let results = inputs.map(|input| {
                let program = ivy_parse::parse(&input).expect("parse failed");
                crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader).map(drop)
            });
            assert!(
                matches!(&results, [Ok(()), Ok(()), Err(TypeError::UndefinedConstructor { name, .. })] if name == "Green"),
                "{arms}: {results:?}"
            );
        }
    }

    #[test]
    fn a_constructor_pattern_takes_exactly_its_arguments() {
        let cases = [
            ("| Pair => 1 | Nothing => 0", 0),
            ("| Pair(left) => 1 | Nothing => 0", 1),
            ("| Pair => 1", 0),
            ("| Pair(left, right, extra) => 1 | Nothing => 0", 3),
        ];
        for (arms, given) in cases {
            let source =
                format!("type Pair = | Pair(Int, Int) | Nothing;\nfn probe(value) => match value with {arms} end;");
            let error = check_program(&source).expect_err("the argument count is wrong");
            assert!(
                matches!(error, TypeError::ArityMismatch { expected: 2, found, .. } if found == given),
                "{arms}: {error:?}"
            );
        }
    }

    #[test]
    fn a_record_pattern_names_a_field_once() {
        let source = "type Switch = { on: Bool, level: Int };\n\
                      fn probe(switch: Switch): Int => match switch with\n\
                      | Switch { on = True, level = 0, on = False } => 1\n\
                      | _ => 2\n\
                      end;";
        let error = check_program(source).expect_err("`on` is matched twice");
        let TypeError::DuplicateFieldPattern {
            field,
            span,
            earlier_span,
        } = error
        else {
            panic!("expected a duplicate field, got {error:?}");
        };
        assert_eq!(field, "on");
        assert_eq!(
            (
                &source[earlier_span.start..earlier_span.end],
                &source[span.start..span.end]
            ),
            ("on = True", "on = False")
        );
    }

    #[test]
    fn a_match_without_arms_is_rejected_as_such() {
        let error = check_program("fn probe(value: Int): Int => match value with end;").expect_err("no arms");
        assert!(matches!(error, TypeError::EmptyMatch { .. }), "{error:?}");
    }

    #[test]
    fn test_redeclared_type_forgets_its_constructors() {
        let (mut checker, mut env, mut loader) = with_prelude();
        let inputs = [
            ("type Light = | Red | Green;", true),
            ("type Light = { level: Int };", true),
            ("let level = match Red with | Red => 1 end;", false),
        ];
        for (code, checks) in inputs {
            let program = ivy_parse::parse(code).expect("parse failed");
            let result = crate::check_program_with_env(&program, &mut checker, &mut env, &mut loader);
            assert_eq!(result.is_ok(), checks, "{code}: {result:?}");
        }
    }
}
