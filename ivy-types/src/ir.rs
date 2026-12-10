use crate::env::{LocalId, Target};
use crate::registry::{CtorId, DefId, TraitId, TypeId, TypeRegistry};
use crate::subst::Subst;
use crate::types::{Scheme, Type, TypeRef, TypeVar};
use ivy_utils::{BinOp, Literal, Span, UnaryOp};
use std::collections::HashMap;
use std::fmt::Write;
use std::sync::Arc;

/// One checked input: a file, a module or a REPL entry, its items in source order
#[derive(Debug, Clone)]
pub struct Module {
    pub items: Vec<Item>,
}

#[derive(Debug, Clone)]
pub enum Item {
    /// One `fn` clause; the clauses of a function share its `DefId`
    Fn(FnClause),
    Let(LetDef),
    Impl(ImplDef),
}

#[derive(Debug, Clone)]
pub struct FnClause {
    pub def: DefId,
    pub clause: Clause,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Clause {
    pub params: Vec<Pattern>,
    pub guard: Option<Expr>,
    pub body: Expr,
}

#[derive(Debug, Clone)]
pub struct LetDef {
    pub binder: LetBinder,
    pub is_mut: bool,
    pub value: Expr,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum LetBinder {
    Def(DefId, Scheme),
    /// A top-level expression is a `let _`
    Pattern(Pattern),
}

#[derive(Debug, Clone)]
pub struct ImplDef {
    pub trait_id: TraitId,
    pub head: Type,
    pub methods: Vec<Method>,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Method {
    pub name: Arc<str>,
    pub ty: Type,
    pub clause: Clause,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct Expr {
    pub kind: ExprKind,
    pub ty: Type,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub enum ExprKind {
    Lit(Literal),
    /// `name` is for display: a local's own name, or `Module.name` for a module member
    Var {
        target: Target,
        name: Arc<str>,
    },
    Unary {
        op: UnaryOp,
        operand: Box<Expr>,
    },
    Binary {
        op: BinOp,
        left: Box<Expr>,
        right: Box<Expr>,
    },
    Call {
        callee: Box<Expr>,
        args: Vec<Expr>,
    },
    Lambda {
        params: Vec<Pattern>,
        body: Box<Expr>,
    },
    If {
        condition: Box<Expr>,
        then_branch: Box<Expr>,
        else_branch: Box<Expr>,
    },
    Match {
        scrutinee: Box<Expr>,
        arms: Vec<Arm>,
    },
    /// A `let` outside a `do` is a one-statement block: its names reach nothing
    Do(Vec<Stmt>),
    Assign {
        target: Box<Expr>,
        value: Box<Expr>,
    },
    Tuple(Vec<Expr>),
    List(Vec<Expr>),
    Record {
        type_id: TypeId,
        fields: Vec<(Arc<str>, Expr)>,
    },
    RecordUpdate {
        base: Box<Expr>,
        fields: Vec<(Arc<str>, Expr)>,
    },
    Field {
        object: Box<Expr>,
        field: Arc<str>,
    },
    Index {
        object: Box<Expr>,
        index: Box<Expr>,
    },
}

#[derive(Debug, Clone)]
pub struct Arm {
    pub pattern: Pattern,
    pub guard: Option<Expr>,
    pub body: Expr,
}

#[derive(Debug, Clone)]
pub enum Stmt {
    Let {
        pattern: Pattern,
        is_mut: bool,
        value: Expr,
    },
    Expr(Expr),
}

impl Module {
    /// Replace each type with what the substitution solved it to
    pub fn zonk(&mut self, subst: &Subst) {
        for item in &mut self.items {
            match item {
                Item::Fn(FnClause {
                    def: _,
                    clause,
                    span: _,
                }) => clause.zonk(subst),
                Item::Let(LetDef {
                    binder,
                    is_mut: _,
                    value,
                    span: _,
                }) => {
                    match binder {
                        LetBinder::Def(_, scheme) => *scheme = subst.apply_scheme(scheme),
                        LetBinder::Pattern(pattern) => pattern.zonk(subst),
                    }
                    value.zonk(subst);
                }
                // An impl's methods are zonked while it is checked, before its substitution is thrown away
                Item::Impl(_) => {}
            }
        }
    }
}

impl Clause {
    pub fn zonk(&mut self, subst: &Subst) {
        let Clause { params, guard, body } = self;
        for param in params {
            param.zonk(subst);
        }
        for expr in guard.iter_mut().chain([body]) {
            expr.zonk(subst);
        }
    }
}

impl Expr {
    /// Call `visit_expr` on this expression and each expression inside it, and `visit_pattern` on each pattern
    pub fn visit_mut(&mut self, visit_expr: &mut impl FnMut(&mut Expr), visit_pattern: &mut impl FnMut(&mut Pattern)) {
        visit_expr(self);
        let Expr { kind, ty: _, span: _ } = self;
        let mut children: Vec<&mut Expr> = Vec::new();
        match kind {
            ExprKind::Lit(_) | ExprKind::Var { target: _, name: _ } => {}
            ExprKind::Unary { op: _, operand } => children.push(operand),
            ExprKind::Binary { op: _, left, right } => children.extend([&mut **left, &mut **right]),
            ExprKind::Call { callee, args } => {
                children.push(callee);
                children.extend(args);
            }
            ExprKind::Lambda { params, body } => {
                for param in params {
                    param.visit_mut(visit_pattern);
                }
                children.push(body);
            }
            ExprKind::If {
                condition,
                then_branch,
                else_branch,
            } => children.extend([&mut **condition, &mut **then_branch, &mut **else_branch]),
            ExprKind::Match { scrutinee, arms } => {
                children.push(scrutinee);
                for Arm { pattern, guard, body } in arms {
                    pattern.visit_mut(visit_pattern);
                    children.extend(guard.iter_mut().chain([body]));
                }
            }
            ExprKind::Do(stmts) => {
                for stmt in stmts {
                    match stmt {
                        Stmt::Let {
                            pattern,
                            is_mut: _,
                            value,
                        } => {
                            pattern.visit_mut(visit_pattern);
                            children.push(value);
                        }
                        Stmt::Expr(expr) => children.push(expr),
                    }
                }
            }
            ExprKind::Assign { target, value } => children.extend([&mut **target, &mut **value]),
            ExprKind::Tuple(elements) | ExprKind::List(elements) => children.extend(elements),
            ExprKind::Record { type_id: _, fields } => children.extend(fields.iter_mut().map(|(_, value)| value)),
            ExprKind::RecordUpdate { base, fields } => {
                children.push(base);
                children.extend(fields.iter_mut().map(|(_, value)| value));
            }
            ExprKind::Field { object, field: _ } => children.push(object),
            ExprKind::Index { object, index } => children.extend([&mut **object, &mut **index]),
        }
        for child in children {
            child.visit_mut(visit_expr, visit_pattern);
        }
    }

    /// Replace each type with what the substitution solved it to
    pub fn zonk(&mut self, subst: &Subst) {
        self.visit_mut(&mut |expr| expr.ty = subst.apply(&expr.ty), &mut |pattern| {
            pattern.ty = subst.apply(&pattern.ty);
        });
    }
}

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
    use super::{ExprKind, Item, Module, PatternKind, Printer};
    use crate::{check_program_with_env, type_check_module, Target, Type, TypeChecker, TypeEnv};
    use ivy_syntax::decl::Decl;
    use ivy_syntax::Program;

    /// Check `source` in a program that can import each of `modules` (name and source)
    fn checked(modules: &[(&str, &str)], source: &str) -> (TypeChecker, TypeEnv, Program, Module) {
        let mut checker = TypeChecker::new();
        let mut env = TypeEnv::with_builtins();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        for (name, module_source) in modules {
            let module = ivy_parse::parse(module_source).expect("module parse failed");
            let exports =
                type_check_module(&module, &mut checker, &mut loader, name).expect("module type check failed");
            checker.checked_modules.insert(name.to_string(), exports);
        }
        let program = ivy_parse::parse(source).expect("parse failed");
        let module = check_program_with_env(&program, &mut checker, &mut env, &mut loader).expect("type check failed");
        (checker, env, program, module)
    }

    /// The IR of the last function's parameters, each checked against a fresh type
    fn params_ir(modules: &[(&str, &str)], source: &str) -> String {
        let (mut checker, env, program, _) = checked(modules, source);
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
                      import Geometry;\n\
                      fn compare(Geometry.Circle(radius), Circle(size), Geometry.Point { x, y = _ }) => radius;";
        similar_asserts::assert_eq!(
            params_ir(&[("Geometry", geometry)], source),
            "(Geometry.Circle(radius#0: Int), Circle(size#1: Int), Geometry.Point { x = x#2: Int, y = _ })"
        );
    }

    #[test]
    fn names_resolve_to_their_definitions() {
        let geometry = "module Geometry;\npub fn unit(): Int => 1;";
        let source = "import Geometry;\n\
                      import Geometry as Geo;\n\
                      type Shape = Circle(Int) | Dot;\n\
                      trait Describe<a> { fn describe(value: a): String; }\n\
                      fn label(count: Int): String => \"count\";\n\
                      fn double(number) => number * 2;\n\
                      impl Describe for Int { fn describe(number) => label(double(number)); }\n\
                      fn area(Circle(radius)) => double(radius) + Geometry.unit();\n\
                      let grow = fn (size) => size + Geo.unit();\n\
                      println(describe(grow(area(Circle(3)))));";
        let (checker, _, _, module) = checked(&[("Geometry", geometry)], source);
        let mut names = Vec::new();
        for item in module.items {
            let bodies = match item {
                Item::Fn(function) => vec![function.clause.body],
                Item::Let(definition) => vec![definition.value],
                Item::Impl(implementation) => implementation
                    .methods
                    .into_iter()
                    .map(|method| method.clause.body)
                    .collect(),
            };
            for mut body in bodies {
                body.visit_mut(
                    &mut |expr| {
                        if let ExprKind::Var { target, name } = &expr.kind {
                            let resolved = match target {
                                Target::Local(_) => "a local".to_string(),
                                Target::Def(def) => format!("definition {}", checker.registry.def(*def).name),
                                Target::Ctor(ctor) => {
                                    format!("constructor {}", checker.registry.constructor(*ctor).name)
                                }
                                Target::Method(trait_id, method) => {
                                    format!("method {}.{method}", checker.registry.trait_info(*trait_id).name)
                                }
                                Target::Builtin(builtin) => format!("builtin {}", builtin.name()),
                            };
                            names.push(format!("{name}: {resolved}"));
                        }
                    },
                    &mut |_| {},
                );
            }
        }
        similar_asserts::assert_eq!(
            names,
            [
                "number: a local",
                "label: definition label",
                "double: definition double",
                "number: a local",
                "double: definition double",
                "radius: a local",
                "Geometry.unit: definition unit",
                "size: a local",
                "Geo.unit: definition unit",
                "println: builtin println",
                "describe: method Describe.describe",
                "grow: definition grow",
                "area: definition area",
                "Circle: constructor Circle",
            ]
        );
    }

    #[test]
    fn a_name_bound_by_both_sides_of_an_or_pattern_is_one_local() {
        let source = "type Shape = Circle(Int) | Square(Int) | Dot;\n\
                      fn size(Circle(length) | Square(length)) => length;";
        let (_, _, _, module) = checked(&[], source);
        let [Item::Fn(function)] = module.items.as_slice() else {
            panic!("expected one function, got {:?}", module.items);
        };
        let PatternKind::Or(left, right) = &function.clause.params[0].kind else {
            panic!("expected an or-pattern");
        };
        let side_local = |side: &super::Pattern| match &side.kind {
            PatternKind::Ctor { ctor: _, args } => match &args[0].kind {
                PatternKind::Bind { local, name: _ } => *local,
                other => panic!("expected a binding, got {other:?}"),
            },
            other => panic!("expected a constructor, got {other:?}"),
        };
        let ExprKind::Var {
            target: Target::Local(used),
            name: _,
        } = &function.clause.body.kind
        else {
            panic!("expected a local, got {:?}", function.clause.body.kind);
        };
        assert_eq!((side_local(left), side_local(right)), (*used, *used));
    }

    #[test]
    fn impl_methods_are_solved_before_the_impl_is_done() {
        let source = "trait Describe<a> { fn describe(value: a): String; }\n\
                      impl Describe for Int { fn describe(number) => \"int\"; }";
        let (_, _, _, module) = checked(&[], source);
        let [Item::Impl(implementation)] = module.items.as_slice() else {
            panic!("expected an impl, got {:?}", module.items);
        };
        let method = &implementation.methods[0];
        assert_eq!(method.clause.params[0].ty, Type::Int);
        assert_eq!(method.ty, Type::fun(Type::Int, Type::String));
    }

    #[test]
    fn a_later_definition_can_solve_an_earlier_one() {
        let source = "fn first(value) => second(value);\n\
                      fn second(value) => if value then first(False) else 1.5;";
        let (_, _, _, module) = checked(&[], source);
        let Some(Item::Fn(first)) = module.items.first() else {
            panic!("expected a function, got {:?}", module.items);
        };
        assert_eq!(first.clause.params[0].ty, Type::Bool);
    }

    #[test]
    fn impl_methods_use_the_variables_of_the_impl_head() {
        let source = "trait Describe<a> { fn describe(value: a): String; }\n\
                      impl Describe for [a] where Describe<a> { fn describe(values) => \"list\"; }";
        let (_, _, _, module) = checked(&[], source);
        let [Item::Impl(implementation)] = module.items.as_slice() else {
            panic!("expected an impl, got {:?}", module.items);
        };
        let method = &implementation.methods[0];
        assert_eq!(method.ty, Type::fun(implementation.head.clone(), Type::String));
        assert_eq!(method.clause.params[0].ty, implementation.head);
    }
}
