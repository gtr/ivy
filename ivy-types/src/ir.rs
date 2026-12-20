use crate::env::{LocalId, Target};
use crate::infer::TypeChecker;
use crate::registry::{CtorId, DefId, ImplId, ImplInfo, ModuleId, TraitId, TypeId, TypeRegistry};
use crate::subst::Subst;
use crate::types::{Scheme, Type, TypeRef, TypeVar};
use ivy_utils::{BinOp, Literal, Span, UnaryOp};
use std::collections::HashMap;
use std::fmt::Write;
use std::rc::Rc;
use std::sync::Arc;

/// One checked input: a file, a module or a REPL entry; items in run order: dependencies first, otherwise source order
#[derive(Debug, Clone)]
pub struct Module {
    pub id: ModuleId,
    pub items: Vec<Item>,
}

#[derive(Debug, Clone)]
pub enum Item {
    Fn(Function),
    Let(LetDef),
    Impl(ImplDef),
    Trait(TraitDef),
}

#[derive(Debug, Clone)]
pub struct Function {
    pub def: DefId,
    pub scheme: Scheme,
    pub arity: usize,
    pub clauses: Rc<[Clause]>,
}

#[derive(Debug, Clone)]
pub struct Clause {
    pub params: Vec<Pattern>,
    pub guard: Option<Expr>,
    pub body: Expr,
    pub span: Span,
}

#[derive(Debug, Clone)]
pub struct LetDef {
    pub binder: LetBinder,
    pub mutability: Mutability,
    pub value: Expr,
    pub span: Span,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Mutability {
    Immutable,
    Mutable,
}

impl Mutability {
    pub fn of_let(is_mut: bool) -> Mutability {
        if is_mut {
            Mutability::Mutable
        } else {
            Mutability::Immutable
        }
    }

    fn keyword(self) -> &'static str {
        match self {
            Mutability::Immutable => "let ",
            Mutability::Mutable => "let mut ",
        }
    }
}

#[derive(Debug, Clone)]
pub enum LetBinder {
    Def(DefId, Scheme),
    Pattern { pattern: Pattern, defs: Vec<PatternDef> },
}

/// A name a top-level `let` pattern binds: the evaluator copies the value of `local` to the definition `def`
#[derive(Debug, Clone)]
pub struct PatternDef {
    pub local: LocalId,
    pub def: DefId,
    pub scheme: Scheme,
}

#[derive(Debug, Clone)]
pub struct ImplDef {
    pub id: ImplId,
    pub trait_id: TraitId,
    pub head: Type,
    pub methods: Vec<Method>,
    pub span: Span,
}

/// A trait's default methods, typed over the trait's own parameter
#[derive(Debug, Clone)]
pub struct TraitDef {
    pub trait_id: TraitId,
    pub defaults: Vec<Method>,
}

#[derive(Debug, Clone)]
pub struct Method {
    pub name: Arc<str>,
    pub ty: Type,
    pub arity: usize,
    pub clauses: Rc<[Clause]>,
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
    ///
    /// `evidence` is what the target's constraints are met with, in their order; one on a trait without methods is
    /// left out
    Var {
        target: Target,
        name: Arc<str>,
        evidence: Vec<Evidence>,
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
    /// `input |> callee(args, _)`: the input runs first and is the call's argument at `position` among `args`
    Pipe {
        input: Box<Expr>,
        callee: Box<Expr>,
        args: Vec<Expr>,
        position: usize,
    },
    Lambda(Rc<Lambda>),
    If {
        condition: Box<Expr>,
        then_branch: Box<Expr>,
        else_branch: Box<Expr>,
    },
    Match {
        scrutinee: Box<Expr>,
        arms: Vec<Arm>,
    },
    Do(Vec<Stmt>),
    // TODO(gtr): the target can only be a name. the evaluator checks that again on every assignment, until
    // assignment is gone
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

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Evidence {
    /// Not chosen yet; checked IR has none left
    Wanted(WantedId),
    /// Passed by the caller: the enclosing definition's constraint at this position, or the impl's in its `where`. In a
    /// trait's default method, 0 is the impl the method was found through
    Param(usize),
    /// `args` meet the impl's own `where`
    Impl { id: ImplId, args: Vec<Evidence> },
    /// A tuple without a written impl has `Show`, `Eq` and `Ord` through its elements
    Tuple { trait_id: TraitId, elements: Vec<Evidence> },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct WantedId(pub u32);

#[derive(Debug, Clone)]
pub struct Lambda {
    pub params: Vec<Pattern>,
    pub body: Expr,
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
        mutability: Mutability,
        value: Expr,
    },
    Expr(Expr),
}

#[derive(Clone, Copy)]
pub struct Solved<'s> {
    pub subst: &'s Subst,
    pub evidence: &'s HashMap<WantedId, Evidence>,
}

impl Evidence {
    #[cfg(debug_assertions)]
    fn is_chosen(&self) -> bool {
        match self {
            Evidence::Wanted(_) => false,
            Evidence::Param(_) => true,
            Evidence::Impl { id: _, args: parts }
            | Evidence::Tuple {
                trait_id: _,
                elements: parts,
            } => parts.iter().all(Evidence::is_chosen),
        }
    }
}

impl Solved<'_> {
    fn fill(&self, evidence: &mut Evidence) {
        while let Evidence::Wanted(id) = evidence {
            let Some(found) = self.evidence.get(id) else {
                return;
            };
            *evidence = found.clone();
        }
        match evidence {
            Evidence::Wanted(_) | Evidence::Param(_) => {}
            Evidence::Impl { id: _, args: parts }
            | Evidence::Tuple {
                trait_id: _,
                elements: parts,
            } => parts.iter_mut().for_each(|part| self.fill(part)),
        }
    }
}

impl Module {
    /// A use left without an impl would only fail when it runs: checked IR has none
    #[cfg(debug_assertions)]
    pub(crate) fn assert_impls_chosen(&mut self) {
        let mut check = |expr: &mut Expr| {
            if let ExprKind::Var {
                target: _,
                name,
                evidence,
            } = &expr.kind
            {
                assert!(
                    evidence.iter().all(Evidence::is_chosen),
                    "no impl was chosen for a constraint of `{name}` at {:?}",
                    expr.span
                );
            }
        };
        for item in &mut self.items {
            match item {
                Item::Fn(function) => function.visit_exprs(&mut check),
                Item::Let(definition) => definition.value.visit_mut(&mut check, &mut |_| {}),
                Item::Impl(ImplDef {
                    id: _,
                    trait_id: _,
                    head: _,
                    methods,
                    span: _,
                })
                | Item::Trait(TraitDef {
                    trait_id: _,
                    defaults: methods,
                }) => {
                    for method in methods {
                        visit_clauses(Rc::make_mut(&mut method.clauses), &mut check);
                    }
                }
            }
        }
    }

    /// Zonk: walk the finished IR and replace each type and each wanted impl with what it was solved to
    pub fn zonk(&mut self, solved: Solved) {
        let subst = solved.subst;
        for item in &mut self.items {
            match item {
                Item::Fn(Function {
                    def: _,
                    scheme,
                    arity: _,
                    clauses,
                }) => {
                    *scheme = subst.apply_scheme(scheme);
                    for clause in Rc::make_mut(clauses) {
                        clause.zonk(solved);
                    }
                }
                Item::Let(LetDef {
                    binder,
                    mutability: _,
                    value,
                    span: _,
                }) => {
                    match binder {
                        LetBinder::Def(_, scheme) => *scheme = subst.apply_scheme(scheme),
                        LetBinder::Pattern { pattern, defs } => {
                            pattern.zonk(subst);
                            for PatternDef {
                                local: _,
                                def: _,
                                scheme,
                            } in defs
                            {
                                *scheme = subst.apply_scheme(scheme);
                            }
                        }
                    }
                    value.zonk(solved);
                }
                // A method's types are zonked where it is checked, with the substitution of its own scope. Its
                // evidence can still wait for a type that a later item settles
                Item::Impl(ImplDef {
                    id: _,
                    trait_id: _,
                    head: _,
                    methods,
                    span: _,
                })
                | Item::Trait(TraitDef {
                    trait_id: _,
                    defaults: methods,
                }) => {
                    let evidence_only = Solved {
                        subst: &Subst::new(),
                        evidence: solved.evidence,
                    };
                    for method in methods {
                        for clause in Rc::make_mut(&mut method.clauses) {
                            clause.zonk(evidence_only);
                        }
                    }
                }
            }
        }
    }
}

impl Function {
    pub(crate) fn visit_exprs(&mut self, visit: &mut impl FnMut(&mut Expr)) {
        visit_clauses(Rc::make_mut(&mut self.clauses), visit);
    }
}

fn visit_clauses(clauses: &mut [Clause], visit: &mut impl FnMut(&mut Expr)) {
    for clause in clauses {
        let Clause {
            params: _,
            guard,
            body,
            span: _,
        } = clause;
        for expr in guard.iter_mut().chain([body]) {
            expr.visit_mut(visit, &mut |_| {});
        }
    }
}

impl Clause {
    pub fn zonk(&mut self, solved: Solved) {
        let Clause {
            params,
            guard,
            body,
            span: _,
        } = self;
        for param in params {
            param.zonk(solved.subst);
        }
        for expr in guard.iter_mut().chain([body]) {
            expr.zonk(solved);
        }
    }
}

impl Expr {
    pub fn visit_mut(&mut self, visit_expr: &mut impl FnMut(&mut Expr), visit_pattern: &mut impl FnMut(&mut Pattern)) {
        visit_expr(self);
        let Expr { kind, ty: _, span: _ } = self;
        let mut children: Vec<&mut Expr> = Vec::new();
        match kind {
            ExprKind::Lit(_)
            | ExprKind::Var {
                target: _,
                name: _,
                evidence: _,
            } => {}
            ExprKind::Unary { op: _, operand } => children.push(operand),
            ExprKind::Binary { op: _, left, right } => children.extend([&mut **left, &mut **right]),
            ExprKind::Call { callee, args } => {
                children.push(callee);
                children.extend(args);
            }
            ExprKind::Pipe {
                input,
                callee,
                args,
                position: _,
            } => {
                children.extend([&mut **input, &mut **callee]);
                children.extend(args);
            }
            ExprKind::Lambda(lambda) => {
                let Lambda { params, body } = Rc::make_mut(lambda);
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
                            mutability: _,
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

    pub fn zonk(&mut self, solved: Solved) {
        let Solved { subst, evidence: _ } = solved;
        self.visit_mut(
            &mut |expr| {
                expr.ty = subst.apply(&expr.ty);
                if let ExprKind::Var {
                    target: _,
                    name: _,
                    evidence,
                } = &mut expr.kind
                {
                    evidence.iter_mut().for_each(|evidence| solved.fill(evidence));
                }
            },
            &mut |pattern| pattern.ty = subst.apply(&pattern.ty),
        );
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
    pub fn visit_mut(&mut self, visit: &mut impl FnMut(&mut Pattern)) {
        visit(self);
        match &mut self.kind {
            PatternKind::Wildcard | PatternKind::Lit(_) | PatternKind::Bind { local: _, name: _ } => {}
            PatternKind::Ctor {
                ctor: _,
                args: patterns,
            }
            | PatternKind::Tuple(patterns)
            | PatternKind::List(patterns) => {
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
            PatternKind::Record { type_id: _, fields } => {
                for (_, pattern) in fields {
                    pattern.visit_mut(visit);
                }
            }
        }
    }

    pub fn zonk(&mut self, subst: &Subst) {
        self.visit_mut(&mut |pattern| pattern.ty = subst.apply(&pattern.ty));
    }
}

/// Prints IR as text. Types appear only on definitions, parameters and bindings, and each item numbers its locals
/// (`name#n`) and type variables afresh.
///
/// Definitions, constructors and types of a module other than the one being checked and the prelude print as
/// `Module.name`
#[derive(Debug)]
pub struct Printer<'r> {
    registry: &'r TypeRegistry,
    own: ModuleId,
    prelude: Option<ModuleId>,
    out: String,
    numbering: Numbering,
}

/// How the item being printed numbers its locals and type variables
#[derive(Debug, Default)]
struct Numbering {
    locals: HashMap<LocalId, usize>,
    vars: HashMap<TypeVar, TypeVar>,
    next_var: u32,
}

impl<'r> Printer<'r> {
    pub fn new(checker: &'r TypeChecker) -> Self {
        Printer {
            registry: &checker.registry,
            own: checker.module,
            prelude: checker.prelude_module,
            out: String::new(),
            numbering: Numbering::default(),
        }
    }

    pub fn finish(self) -> String {
        self.out
    }

    pub fn module(&mut self, module: &Module) {
        for item in &module.items {
            self.numbering = Numbering::default();
            self.item(item);
            self.out.push('\n');
        }
    }

    fn item(&mut self, item: &Item) {
        match item {
            Item::Fn(Function {
                def,
                scheme,
                arity: _,
                clauses,
            }) => {
                self.out.push_str("fn ");
                self.definition(*def);
                self.out.push_str(": ");
                self.scheme(scheme);
                for clause in clauses.iter() {
                    self.newline(1);
                    self.clause(clause, 1);
                }
            }
            Item::Let(LetDef {
                binder,
                mutability,
                value,
                span: _,
            }) => {
                let keyword = mutability.keyword();
                match binder {
                    LetBinder::Def(def, scheme) => {
                        self.out.push_str(keyword);
                        self.definition(*def);
                        self.out.push_str(": ");
                        self.scheme(scheme);
                        self.out.push_str(" = ");
                    }
                    LetBinder::Pattern {
                        pattern:
                            Pattern {
                                kind: PatternKind::Wildcard,
                                ty: _,
                                span: _,
                            },
                        defs: _,
                    } => {}
                    LetBinder::Pattern { pattern, defs: _ } => {
                        self.out.push_str(keyword);
                        self.pattern(pattern);
                        self.out.push_str(" = ");
                    }
                }
                self.expr(value, 0);
            }
            Item::Impl(ImplDef {
                id: _,
                trait_id,
                head,
                methods,
                span: _,
            }) => {
                _ = write!(self.out, "impl {} for ", self.registry.trait_info(*trait_id).name);
                self.ty(head);
                self.methods(methods);
            }
            Item::Trait(TraitDef { trait_id, defaults }) => {
                let info = self.registry.trait_info(*trait_id);
                _ = write!(self.out, "trait {}<", info.name);
                self.ty(&Type::Var(info.param));
                self.out.push('>');
                self.methods(defaults);
            }
        }
    }

    fn methods(&mut self, methods: &[Method]) {
        for Method {
            name,
            ty,
            arity: _,
            clauses,
        } in methods
        {
            self.newline(1);
            _ = write!(self.out, "fn {name}: ");
            self.ty(ty);
            for clause in clauses.iter() {
                self.newline(2);
                self.clause(clause, 2);
            }
        }
    }

    fn clause(&mut self, clause: &Clause, indent: usize) {
        let Clause {
            params,
            guard,
            body,
            span: _,
        } = clause;
        self.params(params);
        if let Some(guard) = guard {
            self.out.push_str(" if ");
            self.expr(guard, indent);
        }
        self.out.push_str(" => ");
        self.expr(body, indent);
    }

    fn expr(&mut self, expr: &Expr, indent: usize) {
        let Expr { kind, ty: _, span: _ } = expr;
        match kind {
            ExprKind::Lit(literal) => self.literal(literal),
            ExprKind::Var { target, name, evidence } => {
                match target {
                    Target::Local(local) => self.local(*local, name),
                    Target::Def(def) => self.definition(*def),
                    Target::Ctor(ctor) => self.constructor(*ctor),
                    Target::Method(trait_id, method) => {
                        _ = write!(self.out, "{}.{method}", self.registry.trait_info(*trait_id).name);
                    }
                    Target::Builtin(builtin) => self.out.push_str(builtin.name()),
                }
                if !evidence.is_empty() {
                    self.out.push('[');
                    self.evidence(evidence);
                    self.out.push(']');
                }
            }
            ExprKind::Unary { op, operand } => {
                self.out.push_str(match op {
                    UnaryOp::Neg => "-",
                    UnaryOp::Not => "not ",
                });
                self.atom(operand, indent);
            }
            ExprKind::Binary {
                op: BinOp::Cons,
                left,
                right,
            } => {
                self.out.push('[');
                self.expr(left, indent);
                self.out.push_str(", ..");
                self.expr(right, indent);
                self.out.push(']');
            }
            ExprKind::Binary { op, left, right } => {
                self.atom(left, indent);
                _ = write!(self.out, " {op} ");
                self.atom(right, indent);
            }
            ExprKind::Call { callee, args } => {
                self.atom(callee, indent);
                self.out.push('(');
                self.exprs(args, indent);
                self.out.push(')');
            }
            ExprKind::Pipe {
                input,
                callee,
                args,
                position,
            } => {
                match &input.kind {
                    ExprKind::Pipe {
                        input: _,
                        callee: _,
                        args: _,
                        position: _,
                    } => self.expr(input, indent),
                    _ => self.atom(input, indent),
                }
                self.out.push_str(" |> ");
                self.atom(callee, indent);
                let (before, after) = args.split_at(*position);
                self.out.push('(');
                self.exprs(before, indent);
                self.out.push_str(if before.is_empty() { "_" } else { ", _" });
                if !after.is_empty() {
                    self.out.push_str(", ");
                }
                self.exprs(after, indent);
                self.out.push(')');
            }
            ExprKind::Lambda(lambda) => {
                let Lambda { params, body } = &**lambda;
                self.out.push_str("fn ");
                self.params(params);
                self.out.push_str(" => ");
                self.expr(body, indent);
            }
            ExprKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                self.out.push_str("if ");
                self.expr(condition, indent);
                self.out.push_str(" then ");
                self.expr(then_branch, indent);
                self.out.push_str(" else ");
                self.expr(else_branch, indent);
            }
            ExprKind::Match { scrutinee, arms } => {
                self.out.push_str("match ");
                self.expr(scrutinee, indent);
                self.out.push_str(" with");
                for Arm { pattern, guard, body } in arms {
                    self.newline(indent + 1);
                    self.out.push_str("| ");
                    self.pattern(pattern);
                    if let Some(guard) = guard {
                        self.out.push_str(" if ");
                        self.expr(guard, indent + 1);
                    }
                    self.out.push_str(" => ");
                    self.expr(body, indent + 1);
                }
                self.newline(indent);
                self.out.push_str("end");
            }
            ExprKind::Do(stmts) => {
                self.out.push_str("do {");
                for (i, stmt) in stmts.iter().enumerate() {
                    self.newline(indent + 1);
                    match stmt {
                        Stmt::Let {
                            pattern,
                            mutability,
                            value,
                        } => {
                            self.out.push_str(mutability.keyword());
                            self.pattern(pattern);
                            self.out.push_str(" = ");
                            self.expr(value, indent + 1);
                        }
                        Stmt::Expr(expr) => self.expr(expr, indent + 1),
                    }
                    if i + 1 < stmts.len() {
                        self.out.push(';');
                    }
                }
                self.newline(indent);
                self.out.push('}');
            }
            ExprKind::Assign { target, value } => {
                self.expr(target, indent);
                self.out.push_str(" = ");
                self.expr(value, indent);
            }
            ExprKind::Tuple(elements) => {
                self.out.push('(');
                self.exprs(elements, indent);
                self.out.push(')');
            }
            ExprKind::List(elements) => {
                self.out.push('[');
                self.exprs(elements, indent);
                self.out.push(']');
            }
            ExprKind::Record { type_id, fields } => {
                let record = self.registry.type_def(*type_id);
                self.qualified(record.module, &record.name);
                self.out.push_str(" { ");
                self.fields(fields, indent);
                self.out.push_str(" }");
            }
            ExprKind::RecordUpdate { base, fields } => {
                self.out.push_str("{ ");
                self.expr(base, indent);
                self.out.push_str(" | ");
                self.fields(fields, indent);
                self.out.push_str(" }");
            }
            ExprKind::Field { object, field } => {
                self.atom(object, indent);
                _ = write!(self.out, ".{field}");
            }
            ExprKind::Index { object, index } => {
                self.atom(object, indent);
                self.out.push('[');
                self.expr(index, indent);
                self.out.push(']');
            }
        }
    }

    fn atom(&mut self, expr: &Expr, indent: usize) {
        let unit = match &expr.kind {
            ExprKind::Lit(_)
            | ExprKind::Var {
                target: _,
                name: _,
                evidence: _,
            }
            | ExprKind::Call { callee: _, args: _ }
            | ExprKind::Tuple(_)
            | ExprKind::List(_)
            | ExprKind::Record { type_id: _, fields: _ }
            | ExprKind::RecordUpdate { base: _, fields: _ }
            | ExprKind::Field { object: _, field: _ }
            | ExprKind::Index { object: _, index: _ }
            | ExprKind::Do(_)
            | ExprKind::Binary {
                op: BinOp::Cons,
                left: _,
                right: _,
            } => true,
            ExprKind::Unary { op: _, operand: _ }
            | ExprKind::Binary {
                op: _,
                left: _,
                right: _,
            }
            | ExprKind::Pipe {
                input: _,
                callee: _,
                args: _,
                position: _,
            }
            | ExprKind::Lambda(_)
            | ExprKind::If {
                condition: _,
                then_branch: _,
                else_branch: _,
            }
            | ExprKind::Match { scrutinee: _, arms: _ }
            | ExprKind::Assign { target: _, value: _ } => false,
        };
        if !unit {
            self.out.push('(');
        }
        self.expr(expr, indent);
        if !unit {
            self.out.push(')');
        }
    }

    fn exprs(&mut self, exprs: &[Expr], indent: usize) {
        for (i, expr) in exprs.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            self.expr(expr, indent);
        }
    }

    fn fields(&mut self, fields: &[(Arc<str>, Expr)], indent: usize) {
        for (i, (field, value)) in fields.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            _ = write!(self.out, "{field} = ");
            self.expr(value, indent);
        }
    }

    fn params(&mut self, params: &[Pattern]) {
        self.out.push('(');
        self.patterns(params);
        self.out.push(')');
    }

    pub(crate) fn patterns(&mut self, patterns: &[Pattern]) {
        for (i, pattern) in patterns.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            self.pattern(pattern);
        }
    }

    fn pattern(&mut self, pattern: &Pattern) {
        let Pattern { kind, ty, span: _ } = pattern;
        match kind {
            PatternKind::Wildcard => self.out.push('_'),
            PatternKind::Lit(literal) => self.literal(literal),
            PatternKind::Bind { local, name } => {
                self.local(*local, name);
                self.out.push_str(": ");
                self.ty(ty);
            }
            PatternKind::Ctor { ctor, args } => {
                self.constructor(*ctor);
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
                let record = self.registry.type_def(*type_id);
                self.qualified(record.module, &record.name);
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

    /// Floats, strings and chars print as Rust writes them: `1.0`, not `1` and with escapes
    fn literal(&mut self, literal: &Literal) {
        match literal {
            Literal::Float(number) => _ = write!(self.out, "{number:?}"),
            Literal::String(text) => _ = write!(self.out, "{text:?}"),
            Literal::Char(character) => _ = write!(self.out, "{character:?}"),
            Literal::Int(_) | Literal::Bool(_) | Literal::Unit => _ = write!(self.out, "{literal}"),
        }
    }

    /// An impl prints as it is declared, its `where` met by the impls in parentheses: `Show for [a] where (Show for Int)`
    fn evidence(&mut self, evidence: &[Evidence]) {
        for (i, evidence) in evidence.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            match evidence {
                Evidence::Wanted(WantedId(id)) => _ = write!(self.out, "?{id}"),
                Evidence::Param(position) => _ = write!(self.out, "${position}"),
                Evidence::Impl { id, args } => {
                    let ImplInfo {
                        trait_id,
                        module: _,
                        head,
                        where_constraints: _,
                        span: _,
                    } = self.registry.impl_info(*id);
                    let head = head
                        .general_form()
                        .qualify(&|r: &TypeRef| self.foreign(self.registry.type_def(r.id).module).is_some());
                    _ = write!(self.out, "{} for {head}", self.registry.trait_info(*trait_id).name);
                    if !args.is_empty() {
                        self.out.push_str(" where (");
                        self.evidence(args);
                        self.out.push(')');
                    }
                }
                Evidence::Tuple { trait_id, elements } => {
                    _ = write!(self.out, "{} for each of (", self.registry.trait_info(*trait_id).name);
                    self.evidence(elements);
                    self.out.push(')');
                }
            }
        }
    }

    fn scheme(&mut self, scheme: &Scheme) {
        let Scheme { vars, constraints, ty } = scheme;
        let ty = ty.normalize_with_mapping(&mut self.numbering.vars, &mut self.numbering.next_var);
        let mut quantified: Vec<TypeVar> = vars
            .iter()
            .filter_map(|var| self.numbering.vars.get(var))
            .copied()
            .collect();
        quantified.sort_by_key(|var| var.0);
        if !quantified.is_empty() {
            self.out.push_str("forall");
            for var in quantified {
                _ = write!(self.out, " {var}");
            }
            self.out.push_str(". ");
        }
        for (i, constraint) in constraints.iter().enumerate() {
            if i > 0 {
                self.out.push_str(", ");
            }
            _ = write!(self.out, "{}<", constraint.trait_name);
            for (i, arg) in constraint.type_args.iter().enumerate() {
                if i > 0 {
                    self.out.push_str(", ");
                }
                self.ty(arg);
            }
            self.out.push('>');
        }
        if !constraints.is_empty() {
            self.out.push_str(" => ");
        }
        let ty = ty.qualify(&|r: &TypeRef| self.foreign(self.registry.type_def(r.id).module).is_some());
        _ = write!(self.out, "{ty}");
    }

    fn ty(&mut self, ty: &Type) {
        let ty = ty.normalize_with_mapping(&mut self.numbering.vars, &mut self.numbering.next_var);
        let ty = ty.qualify(&|r: &TypeRef| self.foreign(self.registry.type_def(r.id).module).is_some());
        _ = write!(self.out, "{ty}");
    }

    fn local(&mut self, local: LocalId, name: &str) {
        let next = self.numbering.locals.len();
        let number = *self.numbering.locals.entry(local).or_insert(next);
        _ = write!(self.out, "{name}#{number}");
    }

    fn definition(&mut self, def: DefId) {
        let def = self.registry.def(def);
        self.qualified(def.module, &def.name);
    }

    fn constructor(&mut self, ctor: CtorId) {
        let ctor = self.registry.constructor(ctor);
        self.qualified(self.registry.type_def(ctor.owner).module, &ctor.name);
    }

    fn qualified(&mut self, module: ModuleId, name: &str) {
        match self.foreign(module) {
            Some(module_name) => _ = write!(self.out, "{module_name}.{name}"),
            None => self.out.push_str(name),
        }
    }

    /// The name of `module` when it is neither the one being checked nor the prelude
    fn foreign(&self, module: ModuleId) -> Option<&'r Arc<str>> {
        let registry: &'r TypeRegistry = self.registry;
        let named = registry.module_name(module);
        named.filter(|_| module != self.own && Some(module) != self.prelude)
    }

    fn newline(&mut self, indent: usize) {
        self.out.push('\n');
        self.out.push_str(&"  ".repeat(indent));
    }
}

#[cfg(test)]
mod tests {
    use super::{ExprKind, ImplDef, Item, Module, Printer, TraitDef};
    use crate::{check_prelude, check_program_with_env, type_check_module, Target, TypeChecker, TypeEnv};

    fn checked(prelude: &str, modules: &[(&str, &str)], source: &str) -> (TypeChecker, Module) {
        let mut checker = TypeChecker::new();
        let mut env = TypeEnv::with_builtins();
        let mut loader = ivy_parse::ModuleLoader::new(vec![]);
        if !prelude.is_empty() {
            let prelude = ivy_parse::parse(prelude).expect("prelude parse failed");
            check_prelude(&prelude, &mut checker, &mut env, &mut loader).expect("prelude type check failed");
        }
        for (name, module_source) in modules {
            let module = ivy_parse::parse(module_source).expect("module parse failed");
            let exports =
                type_check_module(&module, &mut checker, &mut loader, name).expect("module type check failed");
            checker.checked_modules.insert(name.to_string(), exports);
        }
        let program = ivy_parse::parse(source).expect("parse failed");
        let module = check_program_with_env(&program, &mut checker, &mut env, &mut loader).expect("type check failed");
        (checker, module)
    }

    fn printed(prelude: &str, modules: &[(&str, &str)], source: &str) -> Vec<String> {
        let (checker, module) = checked(prelude, modules, source);
        let mut printer = Printer::new(&checker);
        printer.module(&module);
        printer.finish().lines().map(String::from).collect()
    }

    #[test]
    fn or_pattern_sides_share_locals_by_name() {
        let source = "type Shape = Rectangle(Int, Int) | Circle(Int) | Square(Int);\n\
                      fn swapped(Rectangle(first, second) | Rectangle(second, first)) => first;\n\
                      fn swapped(_) => 0;\n\
                      fn sideLength(Rectangle(side, _) | (Circle(side) | Square(side))) => side;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn swapped: Shape -> Int",
                "  (Rectangle(first#0: Int, second#1: Int) | Rectangle(second#1: Int, first#0: Int)) => first#0",
                "  (_) => 0",
                "fn sideLength: Shape -> Int",
                "  (Rectangle(side#0: Int, _) | Circle(side#0: Int) | Square(side#0: Int)) => side#0",
            ]
        );
    }

    #[test]
    fn tuple_list_and_literal_patterns() {
        let source = "fn describe((count, label), [first, second], _, 0, 1.0) => label;\n\
                      fn describe((_, label), _, _, _, _) => label;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn describe: forall a b c d. ((a, b), [c], d, Int, Float) -> b",
                "  ((count#0: a, label#1: b), [first#2: c, second#3: c], _, 0, 1.0) => label#1",
                "  ((_, label#4: b), _, _, _, _) => label#4",
            ]
        );
    }

    #[test]
    fn list_rest_patterns_print_as_one_list() {
        let source = "fn afterSecond([first, second, ..rest]) => rest;\n\
                      fn afterSecond(short) => short;\n\
                      fn isLong([_, _, ..]) => True;\n\
                      fn isLong(_) => False;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn afterSecond: forall a. [a] -> [a]",
                "  ([first#0: a, second#1: a, ..rest#2: [a]]) => rest#2",
                "  (short#3: [a]) => short#3",
                "fn isLong: forall a. [a] -> Bool",
                "  ([_, _, ..]) => True",
                "  (_) => False",
            ]
        );
    }

    #[test]
    fn record_patterns_bind_punned_and_named_fields() {
        let source = "type Point = { x: Int, y: Float };\n\
                      fn horizontal(Point { x, y = vertical }) => x;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn horizontal: Point -> Int",
                "  (Point { x = x#0: Int, y = vertical#1: Float }) => x#0",
            ]
        );
    }

    #[test]
    fn another_module_names_its_definitions_qualified() {
        let geometry = "module Geometry;\n\
                        pub type Shape = Circle(Int) | Dot;\n\
                        pub type Point = { x: Int, y: Int };\n\
                        pub fn unit(): Int => 1;";
        let source = "type Shape = Circle(Int) | Dot;\n\
                      import Geometry;\n\
                      import Geometry as Geo;\n\
                      fn compare(Geometry.Circle(radius), Circle(size)) => radius + size + Geo.unit();\n\
                      fn compare(_, _) => 0;\n\
                      fn origin(Geometry.Point { x, y = _ }) => Geometry.Point { x = x, y = 0 };";
        similar_asserts::assert_eq!(
            printed("", &[("Geometry", geometry)], source),
            [
                "fn compare: (Geometry.Shape, Shape) -> Int",
                "  (Geometry.Circle(radius#0: Int), Circle(size#1: Int)) => (radius#0 + size#1) + Geometry.unit()",
                "  (_, _) => 0",
                "fn origin: Geometry.Point -> Geometry.Point",
                "  (Geometry.Point { x = x#0: Int, y = _ }) => Geometry.Point { x = x#0, y = 0 }",
            ]
        );
    }

    #[test]
    fn the_prelude_prints_bare_next_to_another_module() {
        let prelude = "module Prelude;\n\
                       type Option<a> = None | Some(a);\n\
                       fn orElse(fallback, None) => fallback;\n\
                       fn orElse(_, Some(value)) => value;";
        let geometry = "module Geometry;\npub type Point = { x: Int, y: Int };\npub fn unit(): Int => 1;";
        let source = "import Geometry;\n\
                      fn pick(maybe: Option<Geometry.Point>) => orElse(Geometry.Point { x = Geometry.unit(), y = 0 }, maybe);\n\
                      fn wrap(point: Geometry.Point) => Some(point);";
        similar_asserts::assert_eq!(
            printed(prelude, &[("Geometry", geometry)], source),
            [
                "fn pick: Option<Geometry.Point> -> Geometry.Point",
                "  (maybe#0: Option<Geometry.Point>) => orElse(Geometry.Point { x = Geometry.unit(), y = 0 }, maybe#0)",
                "fn wrap: Geometry.Point -> Option<Geometry.Point>",
                "  (point#0: Geometry.Point) => Some(point#0)",
            ]
        );
    }

    #[test]
    fn the_prelude_and_imported_modules_keep_their_ir() {
        let prelude = "module Prelude;\n\
                       type Option<a> = None | Some(a);\n\
                       fn orElse(fallback, None) => fallback;\n\
                       fn orElse(_, Some(value)) => value;";
        let geometry = "module Geometry;\n\
                        pub type Point = { x: Int, y: Int };\n\
                        pub fn shift(point: Point) => Point { x = double(point.x), y = point.y };\n\
                        fn double(number: Int) => number * 2;";
        let (checker, _) = checked(prelude, &[("Geometry", geometry)], "import Geometry;");
        let mut printer = Printer::new(&checker);
        for module in &checker.modules {
            printer.module(module);
        }
        similar_asserts::assert_eq!(
            printer.finish().lines().collect::<Vec<_>>(),
            [
                "fn orElse: forall a. (a, Option<a>) -> a",
                "  (fallback#0: a, None) => fallback#0",
                "  (_, Some(value#1: a)) => value#1",
                "fn Geometry.double: Int -> Int",
                "  (number#0: Int) => number#0 * 2",
                "fn Geometry.shift: Geometry.Point -> Geometry.Point",
                "  (point#0: Geometry.Point) => Geometry.Point { x = Geometry.double(point#0.x), y = point#0.y }",
            ]
        );
    }

    #[test]
    fn a_value_named_like_a_module_alias_hides_it() {
        let geometry = "module Geometry;\npub fn unit(): Int => 1;";
        let source = "import Geometry as geometry;\n\
                      type Holder = { unit: Int };\n\
                      fn pick(geometry: Holder) => geometry.unit;\n\
                      fn fallback(holder: Holder) => geometry.unit();";
        similar_asserts::assert_eq!(
            printed("", &[("Geometry", geometry)], source),
            [
                "fn pick: Holder -> Int",
                "  (geometry#0: Holder) => geometry#0.unit",
                "fn fallback: Holder -> Int",
                "  (holder#0: Holder) => Geometry.unit()",
            ]
        );
    }

    #[test]
    fn every_expression_form() {
        let source = "type Point = { x: Int, y: Int };\n\
                      type Shape = Circle(Int) | Dot;\n\
                      fn shapes(point: Point, flag) => do {\n\
                        let mut count = 0;\n\
                        count = count + 1;\n\
                        let moved = { point | x = -point.x };\n\
                        let label = if flag and not (count == 1) then \"many\" else \"one\" ++ \"!\";\n\
                        let sizes = [count, ..[moved.y, 2]];\n\
                        let first = sizes[0];\n\
                        let addOne = fn (number) => number + 1;\n\
                        if flag then let ignored = 5 else ();\n\
                        match Circle(first) with\n\
                          | Circle(radius) if radius > 0 => (addOne(radius), label, 1.5)\n\
                          | _ => (Point { x = 1, y = 2 }.x, \"none\", 0.0)\n\
                        end\n\
                      };";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn shapes: (Point, Bool) -> (Int, String, Float)",
                "  (point#0: Point, flag#1: Bool) => do {",
                "    let mut count#2: Int = 0;",
                "    count#2 = count#2 + 1;",
                "    let moved#3: Point = { point#0 | x = -point#0.x };",
                "    let label#4: String = if flag#1 and (not (count#2 == 1)) then \"many\" else \"one\" ++ \"!\";",
                "    let sizes#5: [Int] = [count#2, ..[moved#3.y, 2]];",
                "    let first#6: Int = sizes#5[0];",
                "    let addOne#7: Int -> Int = fn (number#8: Int) => number#8 + 1;",
                "    if flag#1 then do {",
                "      let ignored#9: Int = 5",
                "    } else ();",
                "    match Circle(first#6) with",
                "      | Circle(radius#10: Int) if radius#10 > 0 => (addOne#7(radius#10), label#4, 1.5)",
                "      | _ => (Point { x = 1, y = 2 }.x, \"none\", 0.0)",
                "    end",
                "  }",
            ]
        );
    }

    #[test]
    fn parentheses_and_escapes_keep_the_structure() {
        let source = "fn grouping(flag, numbers: [Int], others) => do {\n\
                        let grouped = (if flag then 1 else 2) + 3;\n\
                        let ungrouped = if flag then 1 else 2 + 3;\n\
                        let picked = (numbers ++ others)[0] + numbers[0];\n\
                        let applied = (fn (value) => value)(grouped);\n\
                        let joined = [ungrouped, ..[picked]] ++ [applied];\n\
                        (joined, \"say \\\"hi\\\"\\nbye\", '\\n')\n\
                      };";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn grouping: (Bool, [Int], [Int]) -> ([Int], String, Char)",
                "  (flag#0: Bool, numbers#1: [Int], others#2: [Int]) => do {",
                "    let grouped#3: Int = (if flag#0 then 1 else 2) + 3;",
                "    let ungrouped#4: Int = if flag#0 then 1 else 2 + 3;",
                "    let picked#5: Int = (numbers#1 ++ others#2)[0] + numbers#1[0];",
                "    let applied#6: Int = (fn (value#7: Int) => value#7)(grouped#3);",
                "    let joined#8: [Int] = [ungrouped#4, ..[picked#5]] ++ [applied#6];",
                "    (joined#8, \"say \\\"hi\\\"\\nbye\", '\\n')",
                "  }",
            ]
        );
    }

    #[test]
    fn clauses_print_their_guards_and_recursive_calls() {
        let source = "fn factorial(0) => 1;\n\
                      fn factorial(number) if number > 0 => number * factorial(number - 1);\n\
                      fn factorial(_) => 0;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn factorial: Int -> Int",
                "  (0) => 1",
                "  (number#0: Int) if number#0 > 0 => number#0 * factorial(number#0 - 1)",
                "  (_) => 0",
            ]
        );
    }

    #[test]
    fn a_pipe_is_a_call_with_its_input_as_the_last_argument() {
        let source = "fn subtract(left, right) => left - right;\n\
                      fn negate(number) => 0 - number;\n\
                      fn named(number) => number |> negate;\n\
                      fn chained(number, amount) => number + 1 |> subtract(amount * 2) |> subtract(1);\n\
                      fn lambdaStage(number) => number |> (fn (value) => value + 1);\n\
                      fn indexedStage(pair: (Int -> Int, Int)) => pair[1] |> pair[0];";
        similar_asserts::assert_eq!(
            printed("", &[], source)[4..],
            [
                "fn named: Int -> Int",
                "  (number#0: Int) => number#0 |> negate(_)",
                "fn chained: (Int, Int) -> Int",
                "  (number#0: Int, amount#1: Int) => (number#0 + 1) |> subtract(amount#1 * 2, _) |> subtract(1, _)",
                "fn lambdaStage: Int -> Int",
                "  (number#0: Int) => number#0 |> (fn (value#1: Int) => value#1 + 1)(_)",
                "fn indexedStage: ((Int -> Int, Int)) -> Int",
                "  (pair#0: (Int -> Int, Int)) => pair#0[1] |> pair#0[0](_)",
            ]
        );
    }

    #[test]
    fn a_call_with_a_hole_is_a_lambda_over_what_ran_once() {
        let source = "type Scale = { apply: (Int, Int) -> Int };\n\
                      fn subtract(left, right) => left - right;\n\
                      let mut rate = 2;\n\
                      fn named(amount) => subtract(amount, _);\n\
                      fn computed(scale: Scale, amount) => scale.apply(_, amount + rate);\n\
                      fn mutableName() => subtract(_, rate);\n\
                      fn pipedIntoHole(amount) => amount + 1 |> subtract(_, 2) |> (subtract(1, _));\n\
                      fn four(first: Int, second: Int, third: Int, fourth: Int) => first;\n\
                      fn localBeforeBound(amount) => four(amount, amount + 1, amount, _);";
        similar_asserts::assert_eq!(
            printed("", &[], source)[3..],
            [
                "fn named: forall a. Num<a> => a -> (a -> a)",
                "  (amount#0: a) => fn (hole#1: a) => subtract(amount#0, hole#1)",
                "fn computed: (Scale, Int) -> (Int -> Int)",
                "  (scale#0: Scale, amount#1: Int) => do {",
                "    let callee#2: (Int, Int) -> Int = scale#0.apply;",
                "    let argument#3: Int = amount#1 + rate;",
                "    fn (hole#4: Int) => callee#2(hole#4, argument#3)",
                "  }",
                "fn mutableName: () -> (Int -> Int)",
                "  () => do {",
                "    let argument#0: Int = rate;",
                "    fn (hole#1: Int) => subtract(hole#1, argument#0)",
                "  }",
                "fn pipedIntoHole: Int -> Int",
                "  (amount#0: Int) => (amount#0 + 1) |> subtract(_, 2) |> (fn (hole#1: Int) => subtract(1, hole#1))(_)",
                "fn four: (Int, Int, Int, Int) -> Int",
                "  (first#0: Int, second#1: Int, third#2: Int, fourth#3: Int) => first#0",
                "fn localBeforeBound: Int -> (Int -> Int)",
                "  (amount#0: Int) => do {",
                "    let argument#1: Int = amount#0;",
                "    let argument#2: Int = amount#0 + 1;",
                "    fn (hole#3: Int) => four(argument#1, argument#2, amount#0, hole#3)",
                "  }",
            ]
        );
    }

    #[test]
    fn every_clause_has_the_type_of_the_whole_function() {
        let source = "fn label(value) => \"any\";\nfn label(0) => \"zero\";";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn label: Int -> String",
                "  (value#0: Int) => \"any\"",
                "  (0) => \"zero\"",
            ]
        );
    }

    #[test]
    fn an_impl_method_with_several_clauses_is_one_method() {
        let source = "trait Describe<a> { fn describe(value: a): String; }\n\
                      impl Describe for Bool {\n\
                        fn describe(True) => \"yes\";\n\
                        fn describe(False) => \"no\";\n\
                      }";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "impl Describe for Bool",
                "  fn describe: Bool -> String",
                "    (True) => \"yes\"",
                "    (False) => \"no\"",
            ]
        );
    }

    #[test]
    fn items_come_after_what_they_use() {
        let source = "let doubled = double(base);\nfn double(number) => number * 2;\nlet base = 21;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn double: Int -> Int",
                "  (number#0: Int) => number#0 * 2",
                "let base: Int = 21",
                "let doubled: Int = double(base)",
            ]
        );
    }

    #[test]
    fn a_recursive_group_stays_together_in_source_order() {
        let source = "let answer = isEven(4);\n\
                      fn isEven(0) => True;\n\
                      fn isEven(number) => isOdd(number - 1);\n\
                      fn isOdd(0) => False;\n\
                      fn isOdd(number) => isEven(number - 1);";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn isEven: Int -> Bool",
                "  (0) => True",
                "  (number#0: Int) => isOdd(number#0 - 1)",
                "fn isOdd: Int -> Bool",
                "  (0) => False",
                "  (number#0: Int) => isEven(number#0 - 1)",
                "let answer: Bool = isEven(4)",
            ]
        );
    }

    #[test]
    fn schemes_print_their_variables_and_constraints() {
        let source = "fn double(number) => number + number;\nfn pair(first, second) => (first, second);";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn double: forall a. Num<a> => a -> a",
                "  (number#0: a) => number#0 + number#0",
                "fn pair: forall a b. (a, b) -> (a, b)",
                "  (first#0: a, second#1: b) => (first#0, second#1)",
            ]
        );
    }

    #[test]
    fn impls_share_their_variables_with_their_methods() {
        let source = "trait Describe<a> { fn describe(value: a): String; }\n\
                      impl Describe for Int { fn describe(number) => \"int\"; }\n\
                      impl Describe for [a] { fn describe(values) => \"list\"; }\n\
                      println(describe([1, 2]));";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "impl Describe for Int",
                "  fn describe: Int -> String",
                "    (number#0: Int) => \"int\"",
                "impl Describe for [a]",
                "  fn describe: [a] -> String",
                "    (values#0: [a]) => \"list\"",
                "println(Describe.describe[Describe for [a]]([1, 2]))",
            ]
        );
    }

    const SHOW: &str = "trait Show<a> { fn show(value: a): String; }\n\
                        impl Show for Int { fn show(number) => __intToString(number); }\n\
                        impl Show for () { fn show(unit) => \"()\"; }\n\
                        impl Show for [a] where Show<a> { fn show(values) => \"list\"; }";

    #[test]
    fn each_use_of_a_constrained_name_carries_its_impls() {
        let source = "fn total(number) => number + number;\n\
                      fn label(count, value) => show(total(count)) ++ show([value]);\n\
                      let one = label(1, [2]);\n\
                      let two = show((1, [2]));\n\
                      let labels = map(label(_, 3), [1, 2]);\n\
                      let same = show;\n\
                      let later = fn (value) => fn () => show(value);\n\
                      let empty = show([]);\n\
                      fn map(change: a -> b, values: [a]): [b] => [];";
        similar_asserts::assert_eq!(
            printed(SHOW, &[], source),
            [
                "fn total: forall a. Num<a> => a -> a",
                "  (number#0: a) => number#0 + number#0",
                "fn label: forall a b. Show<a>, Num<a>, Show<b> => (a, b) -> String",
                "  (count#0: a, value#1: b) => Show.show[$0](total(count#0)) ++ Show.show[Show for [a] where ($1)]([value#1])",
                "let one: String = label[Show for Int, Show for [a] where (Show for Int)](1, [2])",
                "let two: String = Show.show[Show for each of (Show for Int, Show for [a] where (Show for Int))]((1, [2]))",
                "fn map: forall a b. (a -> b, [a]) -> [b]",
                "  (change#0: a -> b, values#1: [a]) => []",
                "let labels: [String] = map(fn (hole#0: Int) => label[Show for Int, Show for Int](hole#0, 3), [1, 2])",
                "let same: forall a. Show<a> => a -> String = fn (argument#0: a) => Show.show[$0](argument#0)",
                "let later: forall a. Show<a> => a -> (() -> String) = fn (value#0: a) => fn () => Show.show[$0](value#0)",
                "let empty: String = Show.show[Show for [a] where (Show for ())]([])",
            ]
        );
    }

    #[test]
    fn a_recursive_group_passes_its_impls_along() {
        let source = "fn first(0, left, right) => show(left);\n\
                      fn first(count, left, right) => second(count - 1, right, left);\n\
                      fn second(count, left, right) => first(count, left, right);\n\
                      fn walk :: ([a], Int) -> String;\n\
                      fn walk(values, count) => if count == 0 then show(values) else again(values, count - 1);\n\
                      fn again(values, count) => walk([values], count);";
        similar_asserts::assert_eq!(
            printed(SHOW, &[], source),
            [
                "fn first: forall a. Show<a> => (Int, a, a) -> String",
                "  (0, left#0: a, right#1: a) => Show.show[$0](left#0)",
                "  (count#2: Int, left#3: a, right#4: a) => second[$0](count#2 - 1, right#4, left#3)",
                "fn second: forall a. Show<a> => (Int, a, a) -> String",
                "  (count#0: Int, left#1: a, right#2: a) => first[$0](count#0, left#1, right#2)",
                "fn walk: forall a. Show<a> => ([a], Int) -> String",
                "  (values#0: [a], count#1: Int) => if count#1 == 0 then Show.show[Show for [a] where ($0)](values#0) else again[$0](values#0, count#1 - 1)",
                "fn again: forall a. Show<a> => ([a], Int) -> String",
                "  (values#0: [a], count#1: Int) => walk[Show for [a] where ($0)]([values#0], count#1)",
            ]
        );
    }

    #[test]
    fn a_group_member_without_the_type_in_its_own_takes_unit() {
        let source = "fn first(0) => \"done\";\n\
                      fn first(count) => second(count - 1, []);\n\
                      fn second(count, items) => show(items) ++ first(count);";
        similar_asserts::assert_eq!(
            printed(SHOW, &[], source),
            [
                "fn first: Int -> String",
                "  (0) => \"done\"",
                "  (count#0: Int) => second[Show for ()](count#0 - 1, [])",
                "fn second: forall a. Show<a> => (Int, [a]) -> String",
                "  (count#0: Int, items#1: [a]) => Show.show[Show for [a] where ($0)](items#1) ++ first(count#0)",
            ]
        );
    }

    #[test]
    fn a_method_takes_the_impls_of_its_own_impl() {
        let source = "type Tree<a> = Leaf | Node(Tree<a>, a);\n\
                      impl Show for Tree<a> where Show<a> {\n\
                        fn show(Leaf) => \"leaf\";\n\
                        fn show(Node(rest, value)) => show(rest) ++ show(value) ++ show(1);\n\
                      }\n\
                      impl Show for (a, b) { fn show(pair) => \"pair\"; }\n\
                      let shown = show((1, 2)) ++ show((1, 2, 3));";
        similar_asserts::assert_eq!(
            printed(SHOW, &[], source),
            [
                "impl Show for Tree<a>",
                "  fn show: Tree<a> -> String",
                "    (Leaf) => \"leaf\"",
                "    (Node(rest#0: Tree<a>, value#1: a)) => Show.show[Show for Tree<a> where ($0)](rest#0) ++ (Show.show[$0](value#1) ++ Show.show[Show for Int](1))",
                "impl Show for (a, b)",
                "  fn show: ((a, b)) -> String",
                "    (pair#0: (a, b)) => \"pair\"",
                "let shown: String = Show.show[Show for (a, b)]((1, 2)) ++ Show.show[Show for each of (Show for Int, Show for Int, Show for Int)]((1, 2, 3))",
            ]
        );
    }

    #[test]
    fn an_impl_can_wait_for_a_type_a_later_definition_settles() {
        let source = "let (items, count) = ([], 0);\n\
                      fn shown() => show(items);\n\
                      type Box = Box(Int);\n\
                      impl Show for Box { fn show(box) => show(items); }\n\
                      let (first, second) = (show(items), eq(items, items));\n\
                      fn eq(left: a, right: a) => show(left);\n\
                      let more = [1, ..items];";
        similar_asserts::assert_eq!(
            printed(SHOW, &[], source),
            [
                "let (items#0: [Int], count#1: Int) = ([], 0)",
                "fn shown: () -> String",
                "  () => Show.show[Show for [a] where (Show for Int)](items)",
                "impl Show for Box",
                "  fn show: Box -> String",
                "    (box#0: Box) => Show.show[Show for [a] where (Show for Int)](items)",
                "fn eq: forall a. Show<a> => (a, a) -> String",
                "  (left#0: a, right#1: a) => Show.show[$0](left#0)",
                "let (first#0: String, second#1: String) = (Show.show[Show for [a] where (Show for Int)](items), eq[Show for [a] where (Show for Int)](items, items))",
                "let more: [Int] = [1, ..items]",
            ]
        );
    }

    #[test]
    fn a_default_method_keeps_the_trait_parameter() {
        let source = "trait Describe<a> {\n\
                        fn describe(value: a): String;\n\
                        fn describeTwice(value: a): String => describe(value) ++ describe(value);\n\
                      }";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "trait Describe<a>",
                "  fn describeTwice: a -> String",
                "    (value#0: a) => Describe.describe[$0](value#0) ++ Describe.describe[$0](value#0)",
            ]
        );
    }

    #[test]
    fn a_default_method_can_call_a_later_function() {
        let source = "trait Describe<a> { fn describe(value: a): String => fallback(1); }\n\
                      fn fallback(number: Int): String => \"thing\";";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn fallback: Int -> String",
                "  (number#0: Int) => \"thing\"",
                "trait Describe<a>",
                "  fn describe: a -> String",
                "    (value#0: a) => fallback(1)",
            ]
        );
    }

    #[test]
    fn a_default_with_several_clauses_and_a_guard_is_one_method() {
        let source = "trait Kind<a> {\n\
                        fn kind(value: a, count: Int): String if count > 1 => \"many\";\n\
                        fn kind(_, 1) => \"one\";\n\
                        fn kind(_, _) => \"none\";\n\
                      }";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "trait Kind<a>",
                "  fn kind: (a, Int) -> String",
                "    (value#0: a, count#1: Int) if count#1 > 1 => \"many\"",
                "    (_, 1) => \"one\"",
                "    (_, _) => \"none\"",
            ]
        );
    }

    #[test]
    fn defaults_can_call_each_other() {
        let source = "trait Describe<a> {\n\
                        fn describe(value: a): String;\n\
                        fn once(value: a): String => describe(value);\n\
                        fn twice(value: a): String => once(value) ++ once(value);\n\
                      }";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "trait Describe<a>",
                "  fn once: a -> String",
                "    (value#0: a) => Describe.describe[$0](value#0)",
                "  fn twice: a -> String",
                "    (value#1: a) => Describe.once[$0](value#1) ++ Describe.once[$0](value#1)",
            ]
        );
    }

    #[test]
    fn impl_method_parameters_take_the_head_type() {
        let source = "type Point = { x: Int, y: Int };\n\
                      trait Area<a> { fn area(shape: a): Int; }\n\
                      impl Area for Point { fn area(point) => point.x * point.y; }\n\
                      let size = area(Point { x = 2, y = 3 });";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "impl Area for Point",
                "  fn area: Point -> Int",
                "    (point#0: Point) => point#0.x * point#0.y",
                "let size: Int = Area.area[Area for Point](Point { x = 2, y = 3 })",
            ]
        );
    }

    #[test]
    fn top_level_lets_and_lambda_patterns() {
        let source = "let (first, second) = (1, \"one\");\n\
                      let mut total = 0;\n\
                      let addPair = fn ((left, right)) => left + right;\n\
                      let more = first + total;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "let (first#0: Int, second#1: String) = (1, \"one\")",
                "let mut total: Int = 0",
                "let addPair: forall a. Num<a> => ((a, a)) -> a = fn ((left#0: a, right#1: a)) => left#0 + right#1",
                "let more: Int = first + total",
            ]
        );
    }

    #[test]
    fn shadowed_names_are_different_locals() {
        let source = "fn grow(number) => do {\n\
                        let number = number + 1;\n\
                        let number = number * 2;\n\
                        number\n\
                      };";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn grow: Int -> Int",
                "  (number#0: Int) => do {",
                "    let number#1: Int = number#0 + 1;",
                "    let number#2: Int = number#1 * 2;",
                "    number#2",
                "  }",
            ]
        );
    }

    #[test]
    fn mutually_recursive_functions_are_solved_together() {
        let source = "fn first(value) => second(value);\n\
                      fn second(value) => if value then first(False) else 1.5;";
        similar_asserts::assert_eq!(
            printed("", &[], source),
            [
                "fn first: Bool -> Float",
                "  (value#0: Bool) => second(value#0)",
                "fn second: Bool -> Float",
                "  (value#0: Bool) => if value#0 then first(False) else 1.5",
            ]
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
                      fn area(Dot) => 0;\n\
                      let grow = fn (size) => size + Geo.unit();\n\
                      println(describe(grow(area(Circle(3)))));";
        let (checker, module) = checked("", &[("Geometry", geometry)], source);
        let mut names = Vec::new();
        for item in module.items {
            let bodies = match item {
                Item::Fn(function) => function.clauses.iter().map(|clause| clause.body.clone()).collect(),
                Item::Let(definition) => vec![definition.value],
                Item::Impl(ImplDef {
                    id: _,
                    trait_id: _,
                    head: _,
                    methods,
                    span: _,
                })
                | Item::Trait(TraitDef {
                    trait_id: _,
                    defaults: methods,
                }) => methods
                    .iter()
                    .flat_map(|method| method.clauses.iter())
                    .map(|clause| clause.body.clone())
                    .collect(),
            };
            for mut body in bodies {
                body.visit_mut(
                    &mut |expr| {
                        if let ExprKind::Var {
                            target,
                            name,
                            evidence: _,
                        } = &expr.kind
                        {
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
}
