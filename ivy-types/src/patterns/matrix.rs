//! The pattern matrix engine behind Maranget's usefulness algorithm.
//!
//! Based on Maranget, "Warnings for Pattern Matching" (2007)
//! http://moscova.inria.fr/~maranget/papers/warn/warn.pdf

use crate::ir;
use crate::registry::{CtorId, RecordFieldInfo, TypeId, TypeRegistry};
use crate::types::Type;
use ivy_utils::{Literal, Span};
use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::ptr;
use std::rc::Rc;

#[derive(Debug, Clone, PartialEq)]
pub(super) enum Head {
    Ctor(CtorId),
    /// A record is one constructor over its fields, in declaration order
    Record(TypeId),
    Bool(bool),
    Unit,
    Tuple(usize),
    Nil,
    Cons,
    Int(i64),
    Char(char),
    Str(String),
    Float(u64),
}

/// A pattern as the matrix reads it: what it binds and where it was written don't matter
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Pat {
    Wild,
    Head(Head, Vec<Pat>),
    /// Kept whole until its column is looked at: multiplying the alternatives out upfront grows without bound
    Or(Vec<Pat>),
}

/// A row of the matrix, borrowed from the lowered patterns: specialising it copies pointers, never patterns
pub(super) type Patterns<'p> = Vec<&'p Pat>;

/// The one wildcard every row points at, for two rows that match the same values to also be the same pointers
static WILD: Pat = Pat::Wild;

fn shared(pat: &Pat) -> &Pat {
    match pat {
        Pat::Wild => &WILD,
        Pat::Head(_, _) | Pat::Or(_) => pat,
    }
}

pub(super) fn shared_row(patterns: &[Pat]) -> Patterns<'_> {
    patterns.iter().map(shared).collect()
}

fn record_fields(type_id: TypeId, registry: &TypeRegistry) -> &[RecordFieldInfo] {
    match registry.get_record(type_id) {
        Some(record) => &record.fields,
        None => unreachable!("a record pattern was checked against a record type"),
    }
}

pub(super) fn lower(pattern: &ir::Pattern, registry: &TypeRegistry) -> Pat {
    let ir::Pattern { kind, ty: _, span: _ } = pattern;
    let lower_all = |patterns: &[ir::Pattern]| patterns.iter().map(|pattern| lower(pattern, registry)).collect();
    match kind {
        ir::PatternKind::Wildcard | ir::PatternKind::Bind { local: _, name: _ } => Pat::Wild,
        ir::PatternKind::Lit(literal) => {
            let head = match literal {
                Literal::Bool(value) => Head::Bool(*value),
                Literal::Unit => Head::Unit,
                Literal::Int(number) => Head::Int(*number),
                Literal::Char(character) => Head::Char(*character),
                Literal::String(text) => Head::Str(text.clone()),
                Literal::Float(number) => Head::Float(number.to_bits()),
            };
            Pat::Head(head, vec![])
        }
        ir::PatternKind::Ctor { ctor, args } => Pat::Head(Head::Ctor(*ctor), lower_all(args)),
        ir::PatternKind::Tuple(elements) => Pat::Head(Head::Tuple(elements.len()), lower_all(elements)),
        ir::PatternKind::List(elements) => elements
            .iter()
            .rev()
            .fold(Pat::Head(Head::Nil, vec![]), |tail, element| {
                Pat::Head(Head::Cons, vec![lower(element, registry), tail])
            }),
        ir::PatternKind::Cons { head, tail } => {
            Pat::Head(Head::Cons, vec![lower(head, registry), lower(tail, registry)])
        }
        ir::PatternKind::Record { type_id, fields } => {
            let columns = record_fields(*type_id, registry).iter().map(|declared| {
                let written = fields.iter().find(|(name, _)| **name == *declared.name);
                written.map_or(Pat::Wild, |(_, pattern)| lower(pattern, registry))
            });
            Pat::Head(Head::Record(*type_id), columns.collect())
        }
        ir::PatternKind::Or(left, right) => {
            let mut alternatives = Vec::new();
            for side in [left, right] {
                match lower(side, registry) {
                    Pat::Or(nested) => alternatives.extend(nested),
                    alternative => alternatives.push(alternative),
                }
            }
            Pat::Or(alternatives)
        }
    }
}

/// A missing case as a pattern the IR printer can write; it is never typed or located
pub(super) fn raise(pat: &Pat, registry: &TypeRegistry) -> ir::Pattern {
    let raise_all = |pats: &[Pat]| -> Vec<ir::Pattern> { pats.iter().map(|pat| raise(pat, registry)).collect() };
    let kind = match pat {
        Pat::Wild => ir::PatternKind::Wildcard,
        Pat::Or(_) => unreachable!("a missing case is built from heads and wildcards"),
        Pat::Head(head, args) => match head {
            Head::Ctor(ctor) => ir::PatternKind::Ctor {
                ctor: *ctor,
                args: raise_all(args),
            },
            Head::Record(type_id) => {
                let names = record_fields(*type_id, registry)
                    .iter()
                    .map(|field| field.name.as_str().into());
                ir::PatternKind::Record {
                    type_id: *type_id,
                    fields: names.zip(raise_all(args)).collect(),
                }
            }
            Head::Tuple(_) => ir::PatternKind::Tuple(raise_all(args)),
            Head::Nil => ir::PatternKind::List(vec![]),
            Head::Cons => {
                let head = raise(&args[0], registry);
                match raise(&args[1], registry) {
                    ir::Pattern {
                        kind: ir::PatternKind::List(mut elements),
                        ty: _,
                        span: _,
                    } => {
                        elements.insert(0, head);
                        ir::PatternKind::List(elements)
                    }
                    tail => ir::PatternKind::Cons {
                        head: Box::new(head),
                        tail: Box::new(tail),
                    },
                }
            }
            Head::Bool(value) => ir::PatternKind::Lit(Literal::Bool(*value)),
            Head::Unit => ir::PatternKind::Lit(Literal::Unit),
            Head::Int(_) | Head::Char(_) | Head::Str(_) | Head::Float(_) => {
                unreachable!("a literal of a type with no end of values is reported as `_`")
            }
        },
    };
    unplaced(kind)
}

pub(super) fn raise_tuple(columns: Vec<ir::Pattern>) -> ir::Pattern {
    unplaced(ir::PatternKind::Tuple(columns))
}

fn unplaced(kind: ir::PatternKind) -> ir::Pattern {
    ir::Pattern {
        kind,
        ty: Type::Unit,
        span: Span::new(0, 0),
    }
}

/// Visit each row as its first pattern and the rest; an or-pattern in the first column gives one visit per alternative
fn each_first_column<'m, 'p>(matrix: &'m [Patterns<'p>], mut visit: impl FnMut(&'p Pat, &'m [&'p Pat])) {
    for row in matrix {
        let first: &'p Pat = row[0];
        match first {
            Pat::Or(alternatives) => alternatives
                .iter()
                .for_each(|alternative| visit(alternative, &row[1..])),
            Pat::Wild | Pat::Head(_, _) => visit(first, &row[1..]),
        }
    }
}

fn specialize<'p>(matrix: &[Patterns<'p>], head: &Head, arity: usize) -> Vec<Patterns<'p>> {
    let mut out = Vec::new();
    each_first_column(matrix, |first, rest| {
        let mut row: Patterns = match first {
            Pat::Head(row_head, args) if row_head == head => shared_row(args),
            Pat::Head(_, _) => return,
            Pat::Wild => vec![&WILD; arity],
            Pat::Or(_) => unreachable!("an or-pattern's alternatives are flat"),
        };
        row.extend_from_slice(rest);
        out.push(row);
    });
    out
}

fn default_matrix<'p>(matrix: &[Patterns<'p>]) -> Vec<Patterns<'p>> {
    let mut out = Vec::new();
    each_first_column(matrix, |first, rest| {
        if let Pat::Wild = first {
            out.push(rest.to_vec());
        }
    });
    out
}

fn column_heads<'p>(matrix: &[Patterns<'p>]) -> Vec<&'p Head> {
    let mut heads: Vec<&Head> = Vec::new();
    each_first_column(matrix, |first, _| {
        if let Pat::Head(head, _) = first {
            if !heads.contains(&head) {
                heads.push(head);
            }
        }
    });
    heads
}

/// Every head of the column's type with its arity, read off one of them: a column holds one type
fn signature(head: &Head, registry: &TypeRegistry) -> Option<Vec<(Head, usize)>> {
    match head {
        Head::Bool(_) => Some(vec![(Head::Bool(true), 0), (Head::Bool(false), 0)]),
        Head::Unit => Some(vec![(Head::Unit, 0)]),
        Head::Tuple(size) => Some(vec![(Head::Tuple(*size), *size)]),
        Head::Nil | Head::Cons => Some(vec![(Head::Nil, 0), (Head::Cons, 2)]),
        Head::Ctor(ctor) => {
            let siblings = registry.constructors_of(registry.constructor(*ctor).owner).iter();
            Some(
                siblings
                    .map(|&sibling| (Head::Ctor(sibling), registry.constructor(sibling).arity))
                    .collect(),
            )
        }
        Head::Record(type_id) => Some(vec![(Head::Record(*type_id), record_fields(*type_id, registry).len())]),
        Head::Int(_) | Head::Char(_) | Head::Str(_) | Head::Float(_) => None,
    }
}

pub(super) fn matches_anything(pat: &Pat, registry: &TypeRegistry) -> bool {
    match pat {
        Pat::Wild => true,
        Pat::Head(head, args) => {
            signature(head, registry).is_some_and(|full| full.len() == 1)
                && args.iter().all(|arg| matches_anything(arg, registry))
        }
        Pat::Or(_) => unreachable!("a missing case is built from heads and wildcards"),
    }
}

pub(super) fn overlap(left: &Pat, right: &Pat) -> bool {
    match (left, right) {
        (Pat::Wild, _) | (_, Pat::Wild) => true,
        (Pat::Or(alternatives), other) | (other, Pat::Or(alternatives)) => {
            alternatives.iter().any(|alternative| overlap(alternative, other))
        }
        (Pat::Head(left, left_args), Pat::Head(right, right_args)) => {
            left == right
                && left_args
                    .iter()
                    .zip(right_args)
                    .all(|(left, right)| overlap(left, right))
        }
    }
}

fn covers_everything(row: &[&Pat]) -> bool {
    row.iter().all(|pat| matches!(pat, Pat::Wild))
}

/// The pointers of a matrix, row after row: rows with the same pointers match the same values
fn identity(matrix: &[Patterns]) -> Vec<*const Pat> {
    matrix.iter().flatten().map(|&pat| ptr::from_ref(pat)).collect()
}

/// Maranget's `U`: whether `row` matches a value that no row of `matrix` does
///
/// TODO(gtr): a match that encodes a hard yes/no puzzle still takes exponential time: 22 Bool columns with 95 arms
/// that each fix three of them take seconds. no limit yet
pub(super) fn useful<'p>(matrix: &[Patterns<'p>], row: &[&'p Pat], registry: &TypeRegistry) -> bool {
    /// `searched` holds the questions asked since the search first branched: before that none can repeat
    fn search<'p>(
        matrix: &[Patterns<'p>],
        row: &[&'p Pat],
        searched: &mut Option<HashSet<Vec<*const Pat>>>,
        registry: &TypeRegistry,
    ) -> bool {
        let mut matrix = Cow::Borrowed(matrix);
        let mut row = Cow::Borrowed(row);
        loop {
            if matrix.is_empty() {
                return true;
            }
            if matrix.iter().any(|covering| covers_everything(covering)) {
                return false;
            }
            // A question asked before was answered no: a yes ends the whole search. Alternatives and constructors
            // often leave the same question behind, and each column of `True | False` would double the work
            if let Some(searched) = searched {
                let mut question = identity(&matrix);
                question.extend(row.iter().map(|&pat| ptr::from_ref(pat)));
                if !searched.insert(question) {
                    return false;
                }
            }
            let Some((&first, rest)) = row.split_first() else {
                unreachable!("a row without columns covers everything")
            };
            let with_rest = |mut columns: Patterns<'p>| {
                columns.extend_from_slice(rest);
                columns
            };
            match first {
                Pat::Or(alternatives) => {
                    searched.get_or_insert_default();
                    return alternatives
                        .iter()
                        .any(|alternative| search(&matrix, &with_rest(vec![alternative]), searched, registry));
                }
                Pat::Head(head, args) => {
                    let specialized = specialize(&matrix, head, args.len());
                    row = Cow::Owned(with_rest(shared_row(args)));
                    matrix = Cow::Owned(specialized);
                }
                Pat::Wild => {
                    let heads = column_heads(&matrix);
                    let full = heads.first().and_then(|head| signature(head, registry));
                    match full.filter(|full| full.iter().all(|(head, _)| heads.contains(&head))) {
                        Some(full) => {
                            searched.get_or_insert_default();
                            return full.iter().any(|(head, arity)| {
                                let specialized = specialize(&matrix, head, *arity);
                                search(&specialized, &with_rest(vec![&WILD; *arity]), searched, registry)
                            });
                        }
                        None => {
                            let default = default_matrix(&matrix);
                            row = Cow::Owned(rest.to_vec());
                            matrix = Cow::Owned(default);
                        }
                    }
                }
            }
        }
    }
    search(matrix, row, &mut None, registry)
}

/// Maranget's `I`, giving every case instead of one: up to `limit` rows of `width` patterns that between them match
/// the values no row of `matrix` does, and only those. The exception is a column of numbers, chars or strings, which
/// is reported as `_` even when some of them are matched
///
/// Empty if the matrix is exhaustive.
pub(super) fn missing_patterns(
    matrix: &[Patterns],
    width: usize,
    limit: usize,
    registry: &TypeRegistry,
) -> Vec<Vec<Pat>> {
    type Found = Rc<Vec<Vec<Pat>>>;
    fn search(
        matrix: &[Patterns],
        width: usize,
        limit: usize,
        searched: &mut HashMap<(usize, Vec<*const Pat>), Found>,
        registry: &TypeRegistry,
    ) -> Found {
        if matrix.is_empty() {
            return Rc::new(vec![vec![Pat::Wild; width]]);
        }
        if matrix.iter().any(|covering| covers_everything(covering)) {
            return Rc::new(vec![]);
        }
        let question = (width, identity(matrix));
        if let Some(found) = searched.get(&question) {
            return found.clone();
        }

        let heads = column_heads(matrix);
        let full = heads.first().and_then(|head| signature(head, registry));
        let mut found: Vec<Vec<Pat>> = Vec::new();
        for (head, arity) in full.iter().flatten().filter(|(head, _)| heads.contains(&head)) {
            if found.len() == limit {
                break;
            }
            let under_head = search(
                &specialize(matrix, head, *arity),
                arity + width - 1,
                limit,
                searched,
                registry,
            );
            for missing in under_head.iter().take(limit - found.len()) {
                let (args, rest) = missing.split_at(*arity);
                let mut witness = vec![Pat::Head(head.clone(), args.to_vec())];
                witness.extend_from_slice(rest);
                found.push(witness);
            }
        }
        // A value whose head no row names gets past every row that names one
        let unnamed: Vec<Pat> = match &full {
            Some(full) => full
                .iter()
                .filter(|(head, _)| !heads.contains(&head))
                .map(|(head, arity)| Pat::Head(head.clone(), vec![Pat::Wild; *arity]))
                .collect(),
            None => vec![Pat::Wild],
        };
        if !unnamed.is_empty() && found.len() < limit {
            let under_any = search(&default_matrix(matrix), width - 1, limit, searched, registry);
            for head in unnamed {
                for missing in under_any.iter().take(limit - found.len()) {
                    let mut witness = vec![head.clone()];
                    witness.extend_from_slice(missing);
                    found.push(witness);
                }
            }
        }
        let found = Rc::new(found);
        searched.insert(question, found.clone());
        found
    }
    let found = search(matrix, width, limit, &mut HashMap::new(), registry);
    Rc::unwrap_or_clone(found)
}

#[cfg(test)]
mod tests {
    use super::{missing_patterns, shared_row, useful, Head, Pat, Patterns};
    use crate::registry::TypeRegistry;
    use proptest::prelude::*;

    fn boolean(value: bool) -> Pat {
        Pat::Head(Head::Bool(value), vec![])
    }

    fn pair((left, right): (Pat, Pat)) -> Pat {
        Pat::Head(Head::Tuple(2), vec![left, right])
    }

    fn list((elements, tail): (Vec<Pat>, Pat)) -> Pat {
        let cons = |tail, element| Pat::Head(Head::Cons, vec![element, tail]);
        elements.into_iter().rev().fold(tail, cons)
    }

    /// A value is a pattern of heads alone
    fn matches(pat: &Pat, value: &Pat) -> bool {
        match (pat, value) {
            (Pat::Wild, _) => true,
            (Pat::Or(alternatives), _) => alternatives.iter().any(|alternative| matches(alternative, value)),
            (Pat::Head(head, args), Pat::Head(value_head, value_args)) => {
                head == value_head && args.iter().zip(value_args).all(|(arg, value)| matches(arg, value))
            }
            (Pat::Head(_, _), Pat::Wild | Pat::Or(_)) => unreachable!("a value is built from heads"),
        }
    }

    fn row_matches(row: &[Pat], values: &[Pat]) -> bool {
        row.iter().zip(values).all(|(pat, value)| matches(pat, value))
    }

    /// Every `(Bool, (Bool, Bool), [Bool])` with a list of up to three elements: longer than any pattern below
    fn every_value() -> Vec<Vec<Pat>> {
        let booleans = [boolean(true), boolean(false)];
        let nil = || Pat::Head(Head::Nil, vec![]);
        let mut lists = vec![nil()];
        for length in 1..=3 {
            for bits in 0..1 << length {
                let elements = (0..length).map(|element| boolean(bits >> element & 1 == 1)).collect();
                lists.push(list((elements, nil())));
            }
        }
        let mut values = Vec::new();
        for first in &booleans {
            for left in &booleans {
                for right in &booleans {
                    for elements in &lists {
                        values.push(vec![
                            first.clone(),
                            pair((left.clone(), right.clone())),
                            elements.clone(),
                        ]);
                    }
                }
            }
        }
        values
    }

    /// One `(Bool, (Bool, Bool), [Bool])` row; an or-pattern never sits directly in another, as `lower` leaves them
    fn row() -> impl Strategy<Value = Vec<Pat>> {
        fn alternatives(leaf: impl Strategy<Value = Pat> + Clone) -> impl Strategy<Value = Pat> + Clone {
            prop_oneof![3 => leaf.clone(), 1 => prop::collection::vec(leaf, 2).prop_map(Pat::Or)]
        }
        let boolean = prop_oneof![Just(Pat::Wild), Just(boolean(true)), Just(boolean(false))];
        let pair = prop_oneof![
            Just(Pat::Wild),
            (alternatives(boolean.clone()), alternatives(boolean.clone())).prop_map(pair)
        ];
        let tail = prop_oneof![Just(Pat::Wild), Just(Pat::Head(Head::Nil, vec![]))];
        let list = (prop::collection::vec(boolean.clone(), 0..3), tail).prop_map(list);
        (alternatives(boolean), alternatives(pair), alternatives(list))
            .prop_map(|(first, second, third)| vec![first, second, third])
    }

    proptest! {
        #[test]
        fn the_matrix_agrees_with_trying_every_value(matrix in prop::collection::vec(row(), 0..6), last in row()) {
            let registry = TypeRegistry::new();
            let unmatched = |values: &[Pat]| !matrix.iter().any(|row| row_matches(row, values));
            let rows: Vec<Patterns> = matrix.iter().map(|row| shared_row(row)).collect();

            let reaches_a_new_value = every_value().iter().any(|values| row_matches(&last, values) && unmatched(values));
            prop_assert_eq!(useful(&rows, &shared_row(&last), &registry), reaches_a_new_value);

            let missing = missing_patterns(&rows, last.len(), usize::MAX, &registry);
            for values in every_value() {
                let reported = missing.iter().any(|witness| row_matches(witness, &values));
                prop_assert_eq!(reported, unmatched(&values), "{:?} in {:?}", values, missing);
            }
        }
    }
}
