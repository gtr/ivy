use crate::env::LocalId;
use crate::registry::{CtorId, TypeId, TypeRegistry};
use crate::subst::Subst;
use crate::types::{Type, TypeRef, TypeVar};
use ivy_utils::{Literal, Span};
use std::collections::HashMap;
use std::fmt::Write;
use std::sync::Arc;

#[derive(Debug, Clone)]
pub struct Pattern {
    pub kind: PatternKind,
    pub ty: Type,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum PatternKind {
    Wildcard,
    Lit(Literal),
    Bind {
        local: LocalId,
        name: Arc<str>,
    },
    Ctor {
        ctor: CtorId,
        args: Vec<Pattern>,
    },
    Tuple(Vec<Pattern>),
    List(Vec<Pattern>),
    Cons {
        head: Box<Pattern>,
        tail: Box<Pattern>,
    },
    Record {
        type_id: TypeId,
        fields: Vec<(Arc<str>, Pattern)>,
    },
    Or(Box<Pattern>, Box<Pattern>),
}

impl Pattern {
    /// Call `visit` on this pattern, then on each pattern inside it
    pub fn visit_mut(&mut self, visit: &mut impl FnMut(&mut Pattern)) {
        visit(self);
        match &mut self.kind {
            PatternKind::Wildcard | PatternKind::Lit(_) | PatternKind::Bind { .. } => {}
            PatternKind::Ctor { args: patterns, .. } | PatternKind::Tuple(patterns) | PatternKind::List(patterns) => {
                for pattern in patterns {
                    pattern.visit_mut(visit);
                }
            }
            PatternKind::Cons {
                head: first,
                tail: second,
            }
            | PatternKind::Or(first, second) => {
                first.visit_mut(visit);
                second.visit_mut(visit);
            }
            PatternKind::Record { fields, .. } => {
                for (_, pattern) in fields {
                    pattern.visit_mut(visit);
                }
            }
        }
    }

    /// Replace each type with what the substitution solved it to
    pub fn zonk(&mut self, subst: &Subst) {
        self.visit_mut(&mut |pattern| pattern.ty = subst.apply(&pattern.ty));
    }
}

/// Prints IR as text: types appear only on bindings, locals print as `name#n` and type variables as `a`, `b`,
/// numbered afresh for each printer. Constructors and types of another module print as `Module.Name`
#[derive(Debug)]
pub struct Printer<'r> {
    registry: &'r TypeRegistry,
    out: String,
    locals: HashMap<LocalId, usize>,
    vars: HashMap<TypeVar, TypeVar>,
    next_var: u32,
}

impl<'r> Printer<'r> {
    pub fn new(registry: &'r TypeRegistry) -> Self {
        Printer {
            registry,
            out: String::new(),
            locals: HashMap::new(),
            vars: HashMap::new(),
            next_var: 0,
        }
    }

    pub fn finish(self) -> String {
        self.out
    }

    pub fn params(&mut self, params: &[Pattern]) {
        self.out.push('(');
        self.patterns(params);
        self.out.push(')');
    }

    fn patterns(&mut self, patterns: &[Pattern]) {
        for (i, pattern) in patterns.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            self.pattern(pattern);
        }
    }

    fn pattern(&mut self, pattern: &Pattern) {
        match &pattern.kind {
            PatternKind::Wildcard => self.out.push('_'),
            PatternKind::Lit(Literal::Float(number)) => _ = write!(self.out, "{number:?}"),
            PatternKind::Lit(literal) => _ = write!(self.out, "{literal}"),
            PatternKind::Bind { local, name } => {
                let next = self.locals.len();
                let number = *self.locals.entry(*local).or_insert(next);
                let ty = pattern.ty.normalize_with_mapping(&mut self.vars, &mut self.next_var);
                _ = write!(self.out, "{name}#{number}: {ty}");
            }
            PatternKind::Ctor { ctor, args } => {
                let ctor = self.registry.constructor(*ctor);
                self.qualified(&self.registry.type_ref(ctor.owner), &ctor.name);
                if !args.is_empty() {
                    self.params(args);
                }
            }
            PatternKind::Tuple(elements) => self.params(elements),
            PatternKind::List(elements) => {
                self.out.push('[');
                self.patterns(elements);
                self.out.push(']');
            }
            PatternKind::Cons { head, tail } => {
                self.out.push('[');
                self.pattern(head);
                let mut rest = tail;
                while let PatternKind::Cons { head, tail } = &rest.kind {
                    self.out.push_str(", ");
                    self.pattern(head);
                    rest = tail;
                }
                self.out.push_str(", ..");
                if !matches!(rest.kind, PatternKind::Wildcard) {
                    self.pattern(rest);
                }
                self.out.push(']');
            }
            PatternKind::Record { type_id, fields } => {
                let record = self.registry.type_ref(*type_id);
                self.qualified(&record, &record.name);
                self.out.push_str(" { ");
                for (i, (field, pattern)) in fields.iter().enumerate() {
                    if i > 0 {
                        self.out.push_str(", ");
                    }
                    _ = write!(self.out, "{field} = ");
                    self.pattern(pattern);
                }
                self.out.push_str(" }");
            }
            PatternKind::Or(left, right) => {
                self.pattern(left);
                self.out.push_str(" | ");
                self.pattern(right);
            }
        }
    }

    /// `name`, qualified when `owner` belongs to another module
    fn qualified(&mut self, owner: &TypeRef, name: &str) {
        match &owner.module {
            Some(module) => _ = write!(self.out, "{module}.{name}"),
            None => self.out.push_str(name),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::Printer;
    use crate::{check_program_with_env, type_check_module, TypeChecker, TypeEnv};
    use ivy_syntax::decl::Decl;

    /// The IR of the last function's parameters, each checked against a fresh type, in a program that can name each of
    /// `modules` (name and source) qualified
    fn params_ir(modules: &[(&str, &str)], source: &str) -> String {
        let mut checker = TypeChecker::new();
        let mut env = TypeEnv::with_builtins();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        for (name, module_source) in modules {
            let module = ivy_parse::parse(module_source).expect("module parse failed");
            let exports =
                type_check_module(&module, &mut checker, &mut loader, name).expect("module type check failed");
            env.insert_module(name.to_string(), exports);
        }
        let program = ivy_parse::parse(source).expect("parse failed");
        check_program_with_env(&program, &mut checker, &mut env, &mut loader).expect("type check failed");
        let Some(Decl::Fn(function)) = program.declarations.last().map(|decl| &decl.node) else {
            panic!("the program doesn't end with a function");
        };
        let mut params = Vec::new();
        for param in &function.params {
            let ty = checker.fresh_type();
            let (pattern, _) = checker
                .infer_pattern(&param.pattern, &ty, &env)
                .expect("pattern check failed");
            params.push(pattern);
        }
        for pattern in &mut params {
            pattern.zonk(&checker.subst);
        }
        let mut printer = Printer::new(&checker.registry);
        printer.params(&params);
        printer.finish()
    }

    #[test]
    fn or_pattern_sides_bind_the_same_local() {
        let source = "type Shape = Circle(Int) | Square(Int) | Dot;\n\
                      fn size(Circle(length) | Square(length)) => length;";
        similar_asserts::assert_eq!(
            params_ir(&[], source),
            "(Circle(length#0: Int) | Square(length#0: Int))"
        );
    }

    #[test]
    fn or_pattern_sides_share_locals_by_name() {
        let source = "type Shape = Rectangle(Int, Int) | Circle(Int) | Square(Int);\n\
                      fn swapped(Rectangle(first, second) | Rectangle(second, first)) => first;";
        similar_asserts::assert_eq!(
            params_ir(&[], source),
            "(Rectangle(first#0: Int, second#1: Int) | Rectangle(second#1: Int, first#0: Int))"
        );
        let source = "type Shape = Rectangle(Int, Int) | Circle(Int) | Square(Int);\n\
                      fn sideLength(Rectangle(side, _) | (Circle(side) | Square(side))) => side;";
        similar_asserts::assert_eq!(
            params_ir(&[], source),
            "(Rectangle(side#0: Int, _) | Circle(side#0: Int) | Square(side#0: Int))"
        );
    }

    #[test]
    fn tuple_list_and_literal_patterns() {
        let source = "fn describe((count, label), [first, second], _, 0, 1.0) => label;";
        similar_asserts::assert_eq!(
            params_ir(&[], source),
            "((count#0: a, label#1: b), [first#2: c, second#3: c], _, 0, 1.0)"
        );
    }

    #[test]
    fn list_rest_patterns_print_as_one_list() {
        let source = "fn afterSecond([first, second, ..rest]) => rest;";
        similar_asserts::assert_eq!(params_ir(&[], source), "([first#0: a, second#1: a, ..rest#2: [a]])");
        let source = "fn isLong([_, _, ..]) => True;";
        similar_asserts::assert_eq!(params_ir(&[], source), "([_, _, ..])");
    }

    #[test]
    fn record_patterns_bind_punned_and_named_fields() {
        let source = "type Point = { x: Int, y: Float };\n\
                      fn horizontal(Point { x, y = vertical }) => x;";
        similar_asserts::assert_eq!(
            params_ir(&[], source),
            "(Point { x = x#0: Int, y = vertical#1: Float })"
        );
    }

    #[test]
    fn constructor_patterns_take_the_constructor_argument_types() {
        let source = "type Box<a> = Full(a) | Empty;\n\
                      fn unwrapTwice(Full(Full(value)), Empty) => value;";
        similar_asserts::assert_eq!(params_ir(&[], source), "(Full(Full(value#0: a)), Empty)");
    }

    #[test]
    fn another_module_names_its_constructors_and_records_qualified() {
        let geometry = "module Geometry;\npub type Shape = Circle(Int) | Dot;\npub type Point = { x: Int, y: Int };";
        let source = "type Shape = Circle(Int) | Dot;\n\
                      fn compare(Geometry.Circle(radius), Circle(size), Geometry.Point { x, y = _ }) => radius;";
        similar_asserts::assert_eq!(
            params_ir(&[("Geometry", geometry)], source),
            "(Geometry.Circle(radius#0: Int), Circle(size#1: Int), Geometry.Point { x = x#2: Int, y = _ })"
        );
    }
}
