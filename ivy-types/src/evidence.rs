//! Choosing the impl behind each trait constraint.
//!
//! Using a name whose type has constraints leaves one wanted impl for each. Once the definition around it is inferred,
//! a wanted impl is an impl in the program, one the definition's own caller passes, or one that waits for a type a later
//! definition settles.
//!
//! This is the dictionary-passing translation of type classes with placeholders, from Peterson and Jones, "Implementing
//! Type Classes" (1993). https://dl.acm.org/doi/epdf/10.1145/155090.155112

use crate::error::LetFix;
use crate::ir::{self, Evidence, ExprKind, WantedId};
use crate::subst::Subst;
use crate::types::{TraitConstraint, Type, TypeVar};
use crate::unify::unify_with_subst;
use crate::{Scheme, Target, TypeChecker, TypeError, TypeResult};
use ivy_syntax::Span;
use ivy_utils::DERIVED_TRAITS;
use std::collections::{HashMap, HashSet};
use std::mem;

#[derive(Debug, Clone)]
pub struct Wanted {
    pub(crate) id: WantedId,
    pub constraint: TraitConstraint,
    pub(crate) span: Span,
}

pub(crate) struct Member {
    pub(crate) function: ir::Function,
    pub(crate) wanted: Vec<Wanted>,
}

enum Unsolved {
    NoImpl { missing: TraitConstraint },
    TooDeep,
}

// TODO(gtr): a `seen: HashSet<(TraitId, Type)>` cycle detector would catch circular impls more precisely
const IMPL_DEPTH_LIMIT: usize = 64;

impl TraitConstraint {
    pub(crate) fn type_vars(&self) -> impl Iterator<Item = TypeVar> + '_ {
        self.type_args.iter().flat_map(Type::free_vars)
    }

    fn is_derived(&self) -> bool {
        DERIVED_TRAITS.contains(&&*self.trait_ref.name)
    }

    pub(crate) fn apply(&self, subst: &Subst) -> TraitConstraint {
        self.map_args(|arg| subst.apply(arg))
    }
}

impl TypeChecker {
    pub(crate) fn want(&mut self, constraint: TraitConstraint, span: Span) -> WantedId {
        let wanted = self.new_wanted(constraint, span);
        let id = wanted.id;
        self.solver.constraints.push(wanted);
        id
    }

    fn new_wanted(&mut self, constraint: TraitConstraint, span: Span) -> Wanted {
        let id = WantedId(self.solver.next_wanted);
        self.solver.next_wanted += 1;
        Wanted { id, constraint, span }
    }

    /// Solve `wanted` as far as its type is known, with `given` already passed in. What is left are constraints on bare
    /// type variables: `Show<[a]>` leaves `Show<a>`
    pub(crate) fn simplify(&mut self, wanted: Wanted, given: &[TraitConstraint]) -> TypeResult<Vec<Wanted>> {
        let Wanted { id, constraint, span } = wanted;
        let mut left = Vec::new();
        match self.resolve(&constraint, given, span, 0, &mut left) {
            Ok(evidence) => {
                if let Some(evidence) = evidence {
                    self.solver.evidence.insert(id, evidence);
                }
                Ok(left)
            }
            Err(unsolved) => {
                let wanted = constraint.apply(&self.solver.subst);
                let ty_of =
                    |constraint: &TraitConstraint| constraint.type_args.first().map_or(Type::Unit, Type::normalize);
                Err(match unsolved {
                    Unsolved::NoImpl { missing } => TypeError::NoImplFound {
                        ty: ty_of(&missing),
                        needed_by: (missing != wanted).then(|| wanted.map_args(Type::normalize)),
                        trait_name: missing.trait_ref.to_string(),
                        span,
                    },
                    Unsolved::TooDeep => TypeError::ImplSearchTooDeep {
                        trait_name: wanted.trait_ref.to_string(),
                        ty: ty_of(&wanted),
                        limit: IMPL_DEPTH_LIMIT,
                        span,
                    },
                })
            }
        }
    }

    /// `None` if the constraint holds and its trait has no methods: there is nothing to pass
    fn resolve(
        &mut self,
        constraint: &TraitConstraint,
        given: &[TraitConstraint],
        span: Span,
        depth: usize,
        left: &mut Vec<Wanted>,
    ) -> Result<Option<Evidence>, Unsolved> {
        if depth > IMPL_DEPTH_LIMIT {
            return Err(Unsolved::TooDeep);
        }
        let constraint = constraint.apply(&self.solver.subst);
        let [ty] = &constraint.type_args[..] else {
            return Err(Unsolved::NoImpl { missing: constraint });
        };
        let trait_id = constraint.trait_ref.id;
        let is_passed = self.registry.is_passed(&constraint);
        let position = given
            .iter()
            .position(|given| given.apply(&self.solver.subst) == constraint);
        let evidence = if let Some(position) = position {
            Evidence::Param(self.registry.passed(&given[..position]).count())
        } else if let Type::Var(_) = ty {
            let wanted = self.new_wanted(constraint, span);
            let id = wanted.id;
            left.push(wanted);
            Evidence::Wanted(id)
        } else if let Some(id) = self.registry.find_impl(trait_id, ty) {
            let info = self.registry.impl_info(id);
            let head_args = info.head.args().into_iter().zip(ty.args());
            let head = head_args.filter_map(|(head_arg, arg)| match head_arg {
                Type::Var(var) => Some((*var, arg.clone())),
                _ => None,
            });
            let head = Subst::from_mappings(head.collect());
            let needs: Vec<TraitConstraint> = info.where_constraints.iter().map(|need| need.apply(&head)).collect();
            let mut args = Vec::with_capacity(needs.len());
            for need in &needs {
                args.extend(self.resolve(need, given, span, depth + 1, left)?);
            }
            Evidence::Impl { id, args }
        } else if let (Type::Tuple(types), true) = (ty, constraint.is_derived()) {
            let mut elements = Vec::with_capacity(types.len());
            for ty in types {
                let need = constraint.map_args(|_| ty.clone());
                elements.extend(self.resolve(&need, given, span, depth + 1, left)?);
            }
            Evidence::Tuple { trait_id, elements }
        } else {
            return Err(Unsolved::NoImpl { missing: constraint });
        };
        Ok(is_passed.then_some(evidence))
    }

    /// Solve what a definition wants, given what its own constraints pass it. A constraint on a variable of the
    /// environment waits: a later definition can settle the type
    pub(crate) fn settle(
        &mut self,
        wanted: Vec<Wanted>,
        given: &[TraitConstraint],
        env_vars: &HashSet<TypeVar>,
    ) -> TypeResult<()> {
        for wanted in wanted {
            for open in self.simplify(wanted, given)? {
                if open.constraint.type_vars().any(|var| env_vars.contains(&var)) {
                    self.solver.constraints.push(open);
                } else {
                    self.take_unit(open)?;
                }
            }
        }
        Ok(())
    }

    /// No value has the type `open` is about, and `Show`, `Eq` and `Ord` can't tell which one it is: any impl does
    fn take_unit(&mut self, open: Wanted) -> TypeResult<()> {
        let Wanted { id, constraint, span } = open;
        let at_unit = Wanted {
            id,
            constraint: constraint.map_args(|_| Type::Unit),
            span,
        };
        if constraint.is_derived() && self.simplify(at_unit, &[]).is_ok() {
            return Ok(());
        }
        Err(TypeError::ambiguous_constraint(constraint, span))
    }

    /// Settle what still waits for a type at the end of an input, which is about to run. A constraint that passes no impl
    /// goes on waiting for a later input
    ///
    /// The `let mut`s before `earlier_muts` are from another input or module: their spans aren't in this text
    pub(crate) fn settle_rest(&mut self, earlier_muts: usize) -> TypeResult<()> {
        let mut open = Vec::new();
        for wanted in mem::take(&mut self.solver.constraints) {
            open.extend(self.simplify(wanted, &[])?);
        }
        let (needed, waiting): (Vec<Wanted>, Vec<Wanted>) = open
            .into_iter()
            .partition(|wanted| self.registry.is_passed(&wanted.constraint));
        for wanted in needed {
            // What a `let mut` holds comes later, with an assignment: `()` would be a guess about it
            let open_mut = self.solver.open_muts.iter().position(|(var, _)| {
                let held = self.solver.subst.apply(&Type::Var(*var)).free_vars();
                wanted.constraint.type_vars().any(|var| held.contains(&var))
            });
            if let Some(position) = open_mut {
                let name = &self.solver.open_muts[position].1;
                let (span, needed_by) = if position < earlier_muts {
                    (wanted.span, None)
                } else {
                    (name.span, Some(wanted.span))
                };
                return Err(TypeError::LetNeedsType {
                    name: name.name.clone(),
                    trait_name: wanted.constraint.trait_ref.to_string(),
                    fix: LetFix::MutType,
                    span,
                    needed_by,
                });
            }
            // `()` is no number: a type that `+` or `++` is also used at stays unknown
            let is_operand = waiting
                .iter()
                .any(|other| other.constraint.type_args == wanted.constraint.type_args);
            if is_operand || !wanted.constraint.is_derived() {
                return Err(TypeError::ambiguous_constraint(wanted.constraint, wanted.span));
            }
            for var in wanted.constraint.type_vars() {
                self.solver.subst.bind(var, Type::Unit);
            }
            self.take_unit(wanted)?;
        }
        self.solver.constraints = waiting;
        Ok(())
    }

    /// Generalise the functions of a binding group together and settle what they want
    ///
    /// A function's constraints are known only once its body is checked, and the functions of a group use each other
    /// before that. The group's constraints are worked out first, as one list. Then each function takes the ones on
    /// its own type variables, and each use of a function inside the group passes it the impls for those
    pub(crate) fn generalise_group(
        &mut self,
        members: Vec<Member>,
        env_vars: &HashSet<TypeVar>,
    ) -> TypeResult<Vec<ir::Function>> {
        let mut functions = Vec::with_capacity(members.len());
        let mut open: Vec<Vec<Wanted>> = Vec::with_capacity(members.len());
        for Member { mut function, wanted } in members {
            let ty = self.finalize(&function.scheme.ty);
            let vars = ty.free_vars().difference(env_vars).copied().collect();
            function.scheme = Scheme::poly(vars, ty);
            functions.push(function);
            let mut left = Vec::new();
            for wanted in wanted {
                left.extend(self.simplify(wanted, &[])?);
            }
            open.push(left);
        }
        if open.iter().all(Vec::is_empty) {
            return Ok(functions);
        }

        let group_vars: HashSet<TypeVar> = functions
            .iter()
            .flat_map(|function| function.scheme.vars.iter().copied())
            .collect();
        let mut group = GroupConstraints {
            vars: &group_vars,
            constraints: Vec::new(),
        };
        open.iter().for_each(|left| group.add(left));

        // A function takes a constraint of the group if it is on one of the function's own type variables: only
        // then can each caller choose the type, and with it the impl. One on a variable the function's type doesn't
        // have is settled inside the function, like any other it wants
        let takes = |function: &ir::Function, constraint: &TraitConstraint| {
            constraint.type_vars().any(|var| function.scheme.vars.contains(&var))
        };

        // Giving a use its partner's impls can leave the user wanting a constraint the group didn't have yet:
        // repeat until every use has seen them all. It ends: the group has only so many traits and type variables
        let mut uses = self.partner_uses(&mut functions)?;
        while let Some(used) = uses
            .iter_mut()
            .find(|used| used.constraints_seen < group.constraints.len())
        {
            let constraint = group.constraints[used.constraints_seen].clone();
            used.constraints_seen += 1;
            if !takes(&functions[used.of_function], &constraint) {
                continue;
            }
            let passed = self.new_wanted(constraint.apply(&used.type_arguments), used.span);
            if self.registry.is_passed(&constraint) {
                used.impls_passed.push(Evidence::Wanted(passed.id));
            }
            let left = self.simplify(passed, &[])?;
            group.add(&left);
            open[used.in_function].extend(left);
        }

        for (function, left) in functions.iter_mut().zip(open) {
            let constraints = group
                .constraints
                .iter()
                .filter(|constraint| takes(function, constraint));
            function.scheme.constraints = constraints.cloned().collect();
            self.settle(left, &function.scheme.constraints, env_vars)?;
        }
        let mut passed: HashMap<WantedId, Vec<Evidence>> = uses
            .into_iter()
            .map(|used| (used.placeholder, used.impls_passed))
            .collect();
        for function in &mut functions {
            function.visit_exprs(&mut |expr| {
                if let ExprKind::Var {
                    target: _,
                    name: _,
                    evidence,
                } = &mut expr.kind
                {
                    if let [Evidence::Wanted(slot)] = evidence[..] {
                        if let Some(passed) = passed.remove(&slot) {
                            *evidence = passed;
                        }
                    }
                }
            });
        }
        Ok(functions)
    }

    fn partner_uses(&mut self, functions: &mut [ir::Function]) -> TypeResult<Vec<PartnerUse>> {
        let partners: Vec<Target> = functions.iter().map(|function| Target::Def(function.def)).collect();
        let schemes: Vec<Scheme> = functions.iter().map(|function| function.scheme.clone()).collect();
        let mut uses = Vec::new();
        let mut mismatch = None;
        for (user, function) in functions.iter_mut().enumerate() {
            function.visit_exprs(&mut |expr| {
                let ExprKind::Var {
                    target,
                    name: _,
                    evidence,
                } = &mut expr.kind
                else {
                    return;
                };
                let Some(partner) = partners.iter().position(|partner| partner == target) else {
                    return;
                };
                let Scheme {
                    vars,
                    constraints: _,
                    ty,
                } = &schemes[partner];
                let fresh = vars.iter().map(|&var| (var, self.fresh_type())).collect();
                let instance = Subst::from_mappings(fresh);
                if let Err(error) = unify_with_subst(&instance.apply(ty), &expr.ty, &mut self.solver.subst, expr.span) {
                    mismatch.get_or_insert(error);
                }
                let slot = WantedId(self.solver.next_wanted);
                self.solver.next_wanted += 1;
                *evidence = vec![Evidence::Wanted(slot)];
                uses.push(PartnerUse {
                    placeholder: slot,
                    in_function: user,
                    of_function: partner,
                    type_arguments: instance,
                    constraints_seen: 0,
                    impls_passed: Vec::new(),
                    span: expr.span,
                });
            });
        }
        match mismatch {
            Some(error) => Err(error),
            None => Ok(uses),
        }
    }
}

struct GroupConstraints<'v> {
    vars: &'v HashSet<TypeVar>,
    constraints: Vec<TraitConstraint>,
}

impl GroupConstraints<'_> {
    fn add(&mut self, open: &[Wanted]) {
        for Wanted {
            id: _,
            constraint,
            span: _,
        } in open
        {
            if constraint.type_vars().any(|var| self.vars.contains(&var)) && !self.constraints.contains(constraint) {
                self.constraints.push(constraint.clone());
            }
        }
    }
}

struct PartnerUse {
    /// Stands in the IR, at the use, for the impls it will pass
    placeholder: WantedId,
    in_function: usize,
    of_function: usize,
    /// The type each of the used function's type variables has at this use
    type_arguments: Subst,
    /// How many of the group's constraints the use has been given so far
    constraints_seen: usize,
    impls_passed: Vec<Evidence>,
    span: Span,
}
