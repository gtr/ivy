use super::substitute_type;
use crate::error::Takes;
use crate::suggest::did_you_mean;
use crate::types::{Type, TypeVar};
use crate::unify::unify_with_subst;
use crate::{ir, Binding, LocalId, Target, TypeChecker, TypeEnv, TypeError, TypeResult};
use ivy_syntax::{pattern::Pattern, Spanned};
use std::collections::{HashMap, HashSet};

impl TypeChecker {
    /// Check a pattern against the expected type; returns its IR and the names it binds
    pub(crate) fn infer_pattern(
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
        let expected = self.solver.subst.apply(expected);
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
                unify_with_subst(&expected, &lit_ty, &mut self.solver.subst, span).map_err(doesnt_match)?;
                ir::PatternKind::Lit(lit.clone())
            }

            Pattern::Tuple { elements } => {
                let tys: Vec<Type> = elements.iter().map(|_| self.fresh_type()).collect();
                unify_with_subst(&Type::Tuple(tys.clone()), &expected, &mut self.solver.subst, span)
                    .map_err(doesnt_match)?;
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

                let elem_ty = self.fresh_type();
                unify_with_subst(&expected, &Type::list(elem_ty.clone()), &mut self.solver.subst, span)
                    .map_err(doesnt_match)?;
                let mut patterns = Vec::with_capacity(elements.len());
                for pat in elements {
                    patterns.push(self.collect_pattern_bindings(pat, &elem_ty, bindings, env)?);
                }
                ir::PatternKind::List(patterns)
            }

            Pattern::Cons { head, tail } => {
                let elem_ty = self.fresh_type();
                let list_ty = Type::list(elem_ty.clone());
                unify_with_subst(&expected, &list_ty, &mut self.solver.subst, span).map_err(doesnt_match)?;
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
                    let takes = Takes::Pattern;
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
                unify_with_subst(&expected, &built, &mut self.solver.subst, span).map_err(doesnt_match)?;
                let mut patterns = Vec::with_capacity(args.len());
                for (arg, arg_ty) in args.iter().zip(&arg_types) {
                    patterns.push(self.collect_pattern_bindings(arg, arg_ty, bindings, env)?);
                }
                ir::PatternKind::Ctor { ctor, args: patterns }
            }

            Pattern::Record { name, fields } => {
                let (id, info) = self.record_named(name, env)?;
                let fresh_params: Vec<Type> = info.params.iter().map(|_| self.fresh_type()).collect();
                let mut param_subst: HashMap<TypeVar, Type> = HashMap::new();
                for (p, fresh) in info.params.iter().zip(fresh_params.iter()) {
                    param_subst.insert(*p, fresh.clone());
                }

                let head_ty = Type::Named(self.registry.type_ref(id), fresh_params);
                unify_with_subst(&head_ty, &expected, &mut self.solver.subst, span).map_err(doesnt_match)?;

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
                    unify_with_subst(&left.scheme.ty, &right.scheme.ty, &mut self.solver.subst, span)?;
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
}
