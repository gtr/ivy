use std::collections::HashMap;
use std::iter;
use std::mem;
use std::rc::Rc;
use std::sync::Arc;

use crate::builtins::{self, PreludeCtors};
use crate::dictionary::{Dictionaries, Dictionary, ImplMethods, TupleMethod};
use crate::error::{CallSite, EvalError, EvalResult, Origin};
use crate::eval_ops::literal_to_value;
use crate::frame::{Frame, Slot};
use crate::pattern::match_pattern;
use crate::value::{vec_to_list, Closure, CtorInfo, Function, RecordShape, Value};
use ivy_types::ir::{
    Arm, Clause, Evidence, Expr, ExprKind, Item, Lambda, LetBinder, LetDef, Module, Mutability, PatternDef, Stmt,
};
use ivy_types::registry::TypeId;
use ivy_types::{CtorId, DefId, ModuleId, Passes, Target, TraitId, TypeChecker, TypeRegistry};
use ivy_utils::{Builtin, Span};

/// A module's functions, impls and trait defaults are installed before any of its `let`s runs: a `let` can call
/// any of them, wherever it is written. The `let`s then run in the order the checker gives its items.
#[derive(Default)]
pub struct Interpreter {
    globals: Globals,
    impls: ImplMethods,
    modules: HashMap<ModuleId, ModuleState>,
}

enum ModuleState {
    Ran,
    Failed { cause: ModuleId },
}

#[derive(Default)]
struct Globals(Vec<Option<Global>>);

struct Global {
    value: GlobalValue,
    mutability: Mutability,
}

enum GlobalValue {
    Ready(Value),
    TakesImpls(Box<TakesImpls>),
}

struct TakesImpls {
    value: PerUse,
    /// What a use has to pass, and from which input on: a REPL redefinition that changes it adds one
    expects: Vec<(Origin, Option<Passes>)>,
}

#[derive(Clone)]
enum PerUse {
    Stored(Value),
    /// A `let` whose constraints pass impls: each use makes the function with its impls
    Lambda {
        lambda: Rc<Lambda>,
        origin: Origin,
    },
}

impl Globals {
    fn get(&self, def: DefId) -> Option<&Global> {
        self.0.get(def.0 as usize)?.as_ref()
    }

    fn get_mut(&mut self, def: DefId) -> Option<&mut Global> {
        self.0.get_mut(def.0 as usize)?.as_mut()
    }

    fn define(&mut self, def: DefId, value: PerUse, mutability: Mutability, passes: Option<Passes>, input: Origin) {
        let index = def.0 as usize;
        if self.0.len() <= index {
            self.0.resize_with(index + 1, || None);
        }
        let mut expects = match self.0[index].take().map(|earlier| earlier.value) {
            Some(GlobalValue::TakesImpls(earlier)) => earlier.expects,
            Some(GlobalValue::Ready(_)) | None => Vec::new(),
        };
        if expects.last().and_then(|(_, scheme)| scheme.as_ref()) != passes.as_ref() {
            expects.push((input, passes));
        }
        let value = match value {
            PerUse::Stored(value) if expects.is_empty() => GlobalValue::Ready(value),
            value => GlobalValue::TakesImpls(Box::new(TakesImpls { value, expects })),
        };
        self.0[index] = Some(Global { value, mutability });
    }
}

/// A call in tail position is handed back to `apply`, which runs it in a loop instead of growing the stack
enum Reduction {
    Value(Value),
    TailCall {
        callee: Value,
        args: Vec<Value>,
        span: Span,
    },
}

#[derive(Clone, Copy)]
enum Callable<'v> {
    Closure(&'v Closure),
    Function(&'v Function, Option<&'v Rc<[Dictionary]>>),
    TupleMethod(TupleMethod, &'v [Dictionary]),
    Builtin(Builtin),
    Constructor(&'v Rc<CtorInfo>),
}

impl Interpreter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn run(&mut self, checker: &TypeChecker, module: &Module, input: u32) -> EvalResult<Value> {
        let input = Origin::Input(input);
        let mut evaluator = Evaluator::new(self, checker, input);
        // TODO(gtr): a module imported by an input the checker rejects stays in `checker.modules`, and runs here
        // before the next input that passes. its prints show up there. a rejected input should take its imports back
        let mut modules = checker.modules.iter();
        while let Some(imported) = modules.next() {
            if evaluator.interpreter.modules.contains_key(&imported.id) {
                continue;
            }
            let module_origin = Origin::Module(imported.id);
            evaluator.origin = module_origin;
            if let Err(error) = evaluator.run_module(imported) {
                // TODO(gtr): a module that failed is never run again. its names stay half-defined until :reset. an
                // input should take effect whole or not at all
                // Left unmarked, the modules after it would run ahead of the next input and a failure there would be
                // reported as that input's
                for unreached in iter::once(imported).chain(modules) {
                    evaluator
                        .interpreter
                        .modules
                        .entry(unreached.id)
                        .or_insert(ModuleState::Failed { cause: imported.id });
                }
                return Err(match error {
                    EvalError::RaisedIn {
                        origin,
                        inner,
                        called_from: _,
                    } if origin == module_origin => EvalError::RaisedIn {
                        origin,
                        inner,
                        called_from: None,
                    },
                    EvalError::RaisedIn {
                        origin: _,
                        inner: _,
                        called_from: _,
                    } => error,
                    inner => EvalError::RaisedIn {
                        origin: module_origin,
                        inner: Box::new(inner),
                        called_from: None,
                    },
                });
            }
            evaluator.interpreter.modules.insert(imported.id, ModuleState::Ran);
        }
        evaluator.origin = input;
        evaluator.run_module(module).map_err(|error| match error {
            EvalError::RaisedIn {
                origin,
                inner,
                called_from: _,
            } if origin == input => *inner,
            error => error,
        })
    }
}

pub(crate) struct Evaluator<'r> {
    interpreter: &'r mut Interpreter,
    pub(crate) registry: &'r TypeRegistry,
    prelude: PreludeCtors,
    // Built again for every run: a later input can redeclare a type, changing a constructor's arity or a record's fields
    ctors: HashMap<CtorId, Rc<CtorInfo>>,
    records: HashMap<TypeId, Rc<RecordShape>>,
    frame: Frame,
    /// What the constraints of the definition being run are met with. A call that passes none leaves the caller's here:
    /// a definition without constraints never asks for them
    dictionaries: Dictionaries,
    // Shared by the frame of every function call, which would otherwise allocate an empty one
    no_captures: Rc<[Slot]>,
    /// The code being run was written in `origin`; the run itself started from `input`
    origin: Origin,
    input: Origin,
}

impl<'r> Evaluator<'r> {
    fn new(interpreter: &'r mut Interpreter, checker: &'r TypeChecker, input: Origin) -> Self {
        let mut evaluator = Evaluator {
            interpreter,
            registry: &checker.registry,
            prelude: PreludeCtors::default(),
            ctors: HashMap::new(),
            records: HashMap::new(),
            frame: Frame::default(),
            dictionaries: None,
            no_captures: Rc::new([]),
            origin: input,
            input,
        };
        if let Some(env) = &checker.prelude {
            evaluator.prelude = PreludeCtors::find(|name| env.constructor(name).map(|id| evaluator.ctor_info(id)));
        }
        evaluator
    }

    fn ctor_info(&mut self, id: CtorId) -> Rc<CtorInfo> {
        let registry = self.registry;
        self.ctors
            .entry(id)
            .or_insert_with(|| {
                let ctor = registry.constructor(id);
                Rc::new(CtorInfo {
                    id,
                    name: ctor.name.clone(),
                    arity: ctor.arity,
                    owner: ctor.owner,
                    owner_name: registry.type_def(ctor.owner).name.clone(),
                })
            })
            .clone()
    }

    fn record_shape(&mut self, type_id: TypeId, span: Span) -> EvalResult<Rc<RecordShape>> {
        if let Some(shape) = self.records.get(&type_id) {
            return Ok(shape.clone());
        }
        let type_name = self.registry.type_def(type_id).name.clone();
        let record = self.registry.get_record(type_id).ok_or_else(|| EvalError::IllTyped {
            expected: "a record type".to_string(),
            found: type_name.to_string(),
            span,
        })?;
        let shape = Rc::new(RecordShape {
            type_id,
            field_names: record.fields.iter().map(|field| field.name.as_str().into()).collect(),
            type_name,
        });
        self.records.insert(type_id, shape.clone());
        Ok(shape)
    }

    fn run_module(&mut self, module: &Module) -> EvalResult<Value> {
        let Module { id: _, items } = module;
        for item in items {
            match item {
                Item::Fn(function) => {
                    let name = self.registry.def(function.def).name.clone();
                    let value = Function::new(name, function.arity, &function.clauses, self.origin);
                    let value = PerUse::Stored(Value::Function(value));
                    self.define(
                        function.def,
                        value,
                        Mutability::Immutable,
                        self.registry.passes(&function.scheme),
                    );
                }
                Item::Impl(impl_def) => self.interpreter.impls.install_impl(impl_def, self.origin),
                Item::Trait(trait_def) => self.interpreter.impls.install_defaults(trait_def, self.origin),
                Item::Let(_) => {}
            }
        }
        let mut last = Value::Unit;
        for item in items {
            last = match item {
                Item::Let(definition) => self.run_let(definition)?,
                Item::Fn(_) | Item::Impl(_) | Item::Trait(_) => Value::Unit,
            };
            // Nothing after an item can name its locals, and every later lambda would capture them
            self.frame.truncate(0);
        }
        Ok(last)
    }

    fn run_let(&mut self, definition: &LetDef) -> EvalResult<Value> {
        let LetDef {
            binder,
            mutability,
            value,
            span: _,
        } = definition;
        if let LetBinder::Def(def, scheme) = binder {
            let passes = self.registry.passes(scheme);
            if let (ExprKind::Lambda(lambda), true) = (&value.kind, passes.is_some()) {
                let per_use = PerUse::Lambda {
                    lambda: lambda.clone(),
                    origin: self.origin,
                };
                self.define(*def, per_use, *mutability, passes);
                return self.eval(value);
            }
        }
        let value = self.eval(value)?;
        match binder {
            LetBinder::Def(def, scheme) => {
                self.define(
                    *def,
                    PerUse::Stored(value.clone()),
                    *mutability,
                    self.registry.passes(scheme),
                );
            }
            LetBinder::Pattern { pattern, defs } => {
                if !match_pattern(pattern, &value, *mutability, &mut self.frame) {
                    return Err(EvalError::MatchFailed { span: pattern.span });
                }
                for PatternDef { local, def, scheme } in defs {
                    let bound = self.frame.get(*local).ok_or_else(|| EvalError::IllTyped {
                        expected: "a value for each name the pattern binds".to_string(),
                        found: "none".to_string(),
                        span: pattern.span,
                    })?;
                    let bound = PerUse::Stored(bound.clone());
                    self.define(*def, bound, *mutability, self.registry.passes(scheme));
                }
            }
        }
        Ok(value)
    }

    fn define(&mut self, def: DefId, value: PerUse, mutability: Mutability, passes: Option<Passes>) {
        self.interpreter
            .globals
            .define(def, value, mutability, passes, self.input);
    }

    pub(crate) fn eval(&mut self, expr: &Expr) -> EvalResult<Value> {
        let Expr { kind, ty: _, span } = expr;
        match kind {
            // The commonest kinds skip the `Reduction` round trip, which costs 20 to 45% on the benchmarks
            ExprKind::Lit(lit) => Ok(literal_to_value(lit)),
            ExprKind::Var { target, name, evidence } => self.eval_var(target, name, evidence, *span),
            ExprKind::Binary { op, left, right } => self.eval_binary(left, *op, right, *span),

            ExprKind::Unary { op: _, operand: _ }
            | ExprKind::Call { callee: _, args: _ }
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
            | ExprKind::Do(_)
            | ExprKind::Assign { target: _, value: _ }
            | ExprKind::Field { object: _, field: _ }
            | ExprKind::Index { object: _, index: _ }
            | ExprKind::Tuple(_)
            | ExprKind::List(_)
            | ExprKind::Record { type_id: _, fields: _ }
            | ExprKind::RecordUpdate { base: _, fields: _ } => match self.eval_tail(expr)? {
                Reduction::Value(value) => Ok(value),
                Reduction::TailCall { callee, args, span } => self.apply(callee, args, span),
            },
        }
    }

    fn eval_tail(&mut self, expr: &Expr) -> EvalResult<Reduction> {
        let Expr { kind, ty: _, span } = expr;
        let span = *span;
        let value = match kind {
            ExprKind::If {
                condition,
                then_branch,
                else_branch,
            } => {
                return match self.eval(condition)? {
                    Value::Bool(true) => self.eval_tail(then_branch),
                    Value::Bool(false) => self.eval_tail(else_branch),
                    other => Err(EvalError::IllTyped {
                        expected: "Bool".to_string(),
                        found: other.type_name(),
                        span: condition.span,
                    }),
                };
            }

            ExprKind::Match { scrutinee, arms } => {
                return match self.select_arm(scrutinee, arms)? {
                    Some(body) => self.eval_tail(body),
                    None => Err(EvalError::MatchFailed { span }),
                };
            }

            ExprKind::Do(stmts) => match stmts.split_last() {
                Some((Stmt::Expr(last), init)) => {
                    self.run_stmts(init)?;
                    return self.eval_tail(last);
                }
                Some((
                    Stmt::Let {
                        pattern: _,
                        mutability: _,
                        value: _,
                    },
                    _,
                ))
                | None => {
                    self.run_stmts(stmts)?;
                    Value::Unit
                }
            },

            ExprKind::Call { callee, args } => {
                let callee = self.eval(callee)?;
                let args = self.eval_all(args)?;
                return Ok(Reduction::TailCall { callee, args, span });
            }

            ExprKind::Pipe {
                input,
                callee,
                args,
                position,
            } => {
                let input = self.eval(input)?;
                // a failure in the call points at the stage, not at the input before it
                let span = Span::new(callee.span.start, span.end);
                let callee = self.eval(callee)?;
                let mut values = Vec::with_capacity(args.len() + 1);
                for arg in args {
                    values.push(self.eval(arg)?);
                }
                values.insert(*position, input);
                return Ok(Reduction::TailCall {
                    callee,
                    args: values,
                    span,
                });
            }

            ExprKind::Lit(lit) => literal_to_value(lit),

            ExprKind::Var { target, name, evidence } => self.eval_var(target, name, evidence, span)?,

            ExprKind::Binary { op, left, right } => self.eval_binary(left, *op, right, span)?,

            ExprKind::Unary { op, operand } => self.eval_unary(*op, operand, span)?,

            ExprKind::Assign { target, value } => {
                self.assign(target, value)?;
                Value::Unit
            }

            ExprKind::Lambda(lambda) => Value::Closure(Rc::new(Closure {
                lambda: lambda.clone(),
                captured: self.frame.captures(),
                dictionaries: self.dictionaries.clone(),
                origin: self.origin,
            })),

            ExprKind::Field { object, field } => {
                let object = self.eval(object)?;
                self.access_field(&object, field, span)?
            }

            ExprKind::Index { object, index } => {
                let object = self.eval(object)?;
                let index = self.eval(index)?;
                self.access_index(&object, &index, span)?
            }

            ExprKind::Tuple(elements) => Value::Tuple(self.eval_all(elements)?),

            ExprKind::List(elements) => vec_to_list(self.eval_all(elements)?),

            ExprKind::Record { type_id, fields } => {
                let shape = self.record_shape(*type_id, span)?;
                let wrong_fields = || EvalError::IllTyped {
                    expected: format!("each field of {} once", shape.type_name),
                    found: "other fields".to_string(),
                    span,
                };
                let mut values: Vec<Option<Value>> = vec![None; shape.field_names.len()];
                for (name, value) in fields {
                    let index = shape.position(name).ok_or_else(wrong_fields)?;
                    values[index] = Some(self.eval(value)?);
                }
                let values = values.into_iter().collect::<Option<_>>().ok_or_else(wrong_fields)?;
                Value::Record { shape, values }
            }

            ExprKind::RecordUpdate { base, fields } => match self.eval(base)? {
                Value::Record { shape, mut values } => {
                    for (name, value) in fields {
                        let index = shape.position(name).ok_or_else(|| EvalError::IllTyped {
                            expected: format!("a field of {}", shape.type_name),
                            found: format!("`{name}`"),
                            span,
                        })?;
                        values[index] = self.eval(value)?;
                    }
                    Value::Record { shape, values }
                }
                other => {
                    return Err(EvalError::IllTyped {
                        expected: "a record".to_string(),
                        found: other.type_name(),
                        span: base.span,
                    });
                }
            },
        };
        Ok(Reduction::Value(value))
    }

    fn eval_var(&mut self, target: &Target, name: &Arc<str>, evidence: &[Evidence], span: Span) -> EvalResult<Value> {
        match target {
            Target::Local(local) => self.frame.get(*local).cloned().ok_or_else(|| EvalError::IllTyped {
                expected: format!("a local `{name}`"),
                found: "none in this call".to_string(),
                span,
            }),
            Target::Def(def) => match self.interpreter.globals.get(*def) {
                Some(Global {
                    value: GlobalValue::Ready(value),
                    mutability: _,
                }) => Ok(value.clone()),
                Some(Global {
                    value: GlobalValue::TakesImpls(takes_impls),
                    mutability: _,
                }) => {
                    let TakesImpls { value, expects } = &**takes_impls;
                    if self.is_outdated(expects) {
                        return Err(self.outdated_use(*def, span));
                    }
                    let value = value.clone();
                    self.eval_per_use(value, evidence, span)
                }
                None => {
                    let cause = match self.interpreter.modules.get(&self.registry.def(*def).module) {
                        Some(ModuleState::Failed { cause }) => self.registry.module_name(*cause),
                        Some(ModuleState::Ran) | None => None,
                    };
                    Err(match cause {
                        Some(module) => EvalError::ModuleFailed {
                            name: name.to_string(),
                            module: module.to_string(),
                            span,
                        },
                        None => EvalError::UndefinedVariable {
                            name: name.to_string(),
                            span,
                        },
                    })
                }
            },
            Target::Ctor(ctor) => {
                let ctor = self.ctor_info(*ctor);
                if ctor.arity == 0 {
                    Ok(Value::Variant { ctor, fields: vec![] })
                } else {
                    Ok(Value::Constructor(ctor))
                }
            }
            Target::Method(trait_id, name) => self.method(*trait_id, name, evidence, span),
            Target::Builtin(builtin) => Ok(Value::Builtin(*builtin)),
        }
    }

    fn is_outdated(&self, expects: &[(Origin, Option<Passes>)]) -> bool {
        let (Origin::Input(here), Some(((since, now), earlier))) = (self.origin, expects.split_last()) else {
            return false;
        };
        let is_past = |since: &Origin| matches!(since, Origin::Input(since) if *since <= here);
        if is_past(since) {
            return false;
        }
        let at_check = earlier.iter().rfind(|(since, _)| is_past(since));
        at_check.and_then(|(_, scheme)| scheme.as_ref()) != now.as_ref()
    }

    // Out of line for the same reason as `method`
    #[inline(never)]
    fn eval_per_use(&mut self, value: PerUse, evidence: &[Evidence], span: Span) -> EvalResult<Value> {
        let dictionaries = self.dictionaries_for(evidence, span)?;
        Ok(match value {
            PerUse::Stored(Value::Function(function)) => Value::of_function(&function, &dictionaries),
            PerUse::Stored(value) => value,
            PerUse::Lambda { lambda, origin } => Value::Closure(Rc::new(Closure {
                lambda,
                captured: self.no_captures.clone(),
                dictionaries,
                origin,
            })),
        })
    }

    #[cold]
    fn outdated_use(&self, def: DefId, span: Span) -> EvalError {
        let holds =
            |code: Span, origin: Origin| origin == self.origin && code.start <= span.start && span.end <= code.end;
        let holds_use = |value: &Value| match value {
            Value::Function(function) => function
                .clauses
                .iter()
                .any(|clause| holds(clause.span, function.origin)),
            Value::Closure(closure) => holds(closure.lambda.body.span, closure.origin),
            _ => false,
        };
        let user = self.interpreter.globals.0.iter().position(|global| match global {
            Some(Global { value, mutability: _ }) => match value {
                GlobalValue::Ready(value) => holds_use(value),
                GlobalValue::TakesImpls(takes_impls) => match &takes_impls.value {
                    PerUse::Stored(value) => holds_use(value),
                    PerUse::Lambda { lambda, origin } => holds(lambda.body.span, *origin),
                },
            },
            None => false,
        });
        let name_of = |def: DefId| self.registry.def(def).name.to_string();
        EvalError::OutdatedUse {
            name: name_of(def),
            user: user.map_or_else(
                || "the definition this is in".to_string(),
                |index| format!("`{}`", name_of(DefId(index as u32))),
            ),
            span,
        }
    }

    fn assign(&mut self, target: &Expr, value: &Expr) -> EvalResult<()> {
        let value = self.eval(value)?;
        let ExprKind::Var {
            target: resolved,
            name,
            evidence: _,
        } = &target.kind
        else {
            return Err(EvalError::IllTyped {
                expected: "a name to assign to".to_string(),
                found: "another expression".to_string(),
                span: target.span,
            });
        };
        let mutability = match resolved {
            Target::Local(local) => self.frame.assign(*local, value),
            Target::Def(def) => self.interpreter.globals.get_mut(*def).map(|global| {
                if global.mutability == Mutability::Mutable {
                    global.value = GlobalValue::Ready(value);
                }
                global.mutability
            }),
            Target::Ctor(_) | Target::Method(_, _) | Target::Builtin(_) => Some(Mutability::Immutable),
        };
        match mutability {
            Some(Mutability::Mutable) => Ok(()),
            Some(Mutability::Immutable) => Err(EvalError::ImmutableAssignment {
                name: name.to_string(),
                span: target.span,
            }),
            None => Err(EvalError::UndefinedVariable {
                name: name.to_string(),
                span: target.span,
            }),
        }
    }

    fn guard_holds(&mut self, guard: Option<&Expr>) -> EvalResult<bool> {
        let Some(guard) = guard else {
            return Ok(true);
        };
        match self.eval(guard)? {
            Value::Bool(holds) => Ok(holds),
            other => Err(EvalError::IllTyped {
                expected: "Bool".to_string(),
                found: other.type_name(),
                span: guard.span,
            }),
        }
    }

    fn select_arm<'e>(&mut self, scrutinee: &Expr, arms: &'e [Arm]) -> EvalResult<Option<&'e Expr>> {
        let value = self.eval(scrutinee)?;
        for Arm { pattern, guard, body } in arms {
            let mark = self.frame.len();
            if !match_pattern(pattern, &value, Mutability::Immutable, &mut self.frame) {
                continue;
            }
            let holds = self.guard_holds(guard.as_ref());
            if !matches!(holds, Ok(true)) {
                self.frame.truncate(mark);
            }
            if holds? {
                return Ok(Some(body));
            }
        }
        Ok(None)
    }

    fn run_stmts(&mut self, stmts: &[Stmt]) -> EvalResult<()> {
        for stmt in stmts {
            match stmt {
                Stmt::Let {
                    pattern,
                    mutability,
                    value,
                } => {
                    let value = self.eval(value)?;
                    if !match_pattern(pattern, &value, *mutability, &mut self.frame) {
                        return Err(EvalError::MatchFailed { span: pattern.span });
                    }
                }
                Stmt::Expr(expr) => {
                    self.eval(expr)?;
                }
            }
        }
        Ok(())
    }

    fn eval_all(&mut self, exprs: &[Expr]) -> EvalResult<Vec<Value>> {
        exprs.iter().map(|expr| self.eval(expr)).collect()
    }

    pub(crate) fn apply(&mut self, mut callee: Value, mut args: Vec<Value>, mut span: Span) -> EvalResult<Value> {
        // The call an error from other code is reported as called from: the last of this chain of tail calls written
        // in the run's input, or else the last written in the code that made the first
        let mut entry = CallSite {
            origin: self.origin,
            span,
        };
        let mut site = self.origin;
        loop {
            let (callable, arity) = match &callee {
                Value::Closure(closure) => (Callable::Closure(closure), closure.lambda.params.len()),
                Value::Function(function) => (Callable::Function(function, None), function.arity),
                Value::Instance { function, dictionaries } => {
                    (Callable::Function(function, Some(dictionaries)), function.arity)
                }
                Value::TupleMethod { method, elements } => (Callable::TupleMethod(*method, elements), method.arity()),
                Value::Builtin(builtin) => (Callable::Builtin(*builtin), builtin.arity()),
                Value::Constructor(ctor) => (Callable::Constructor(ctor), ctor.arity),
                Value::Unit
                | Value::Bool(_)
                | Value::Int(_)
                | Value::Float(_)
                | Value::String(_)
                | Value::Char(_)
                | Value::Tuple(_)
                | Value::List(_)
                | Value::Record { shape: _, values: _ }
                | Value::Variant { ctor: _, fields: _ } => {
                    let caller = self.enter(site);
                    let mut not_a_function = Err(EvalError::IllTyped {
                        expected: "a function".to_string(),
                        found: callee.type_name(),
                        span,
                    });
                    self.leave(caller, entry, &mut not_a_function);
                    return not_a_function;
                }
            };
            let tail_site = match callable {
                Callable::Closure(closure) => closure.origin,
                Callable::Function(function, _) => function.origin,
                Callable::TupleMethod(_, _) | Callable::Builtin(_) | Callable::Constructor(_) => site,
            };
            let caller = self.enter(site);
            if args.len() != arity {
                let mut wrong_count = Err(EvalError::IllTyped {
                    expected: format!("{arity} argument{}", if arity == 1 { "" } else { "s" }),
                    found: args.len().to_string(),
                    span,
                });
                self.leave(caller, entry, &mut wrong_count);
                return wrong_count;
            }
            // spelled out, like the match on `result` below: `and_then` with `ok_or` here, or `?` there, costs about 2%
            // of the depth a recursion can reach. maybe we'll make this better later.
            let mut result = match self.call(callable, args, span) {
                Ok(Some(reduction)) => Ok(reduction),
                Ok(None) => Err(EvalError::MatchFailed { span }),
                Err(error) => Err(error),
            };
            self.leave(caller, entry, &mut result);

            match result {
                Err(error) => return Err(error),
                Ok(Reduction::Value(value)) => return Ok(value),
                Ok(Reduction::TailCall {
                    callee: next,
                    args: next_args,
                    span: next_span,
                }) => {
                    callee = next;
                    args = next_args;
                    span = next_span;
                    site = tail_site;
                    if site == self.input || (site == self.origin && entry.origin != self.input) {
                        entry = CallSite { origin: site, span };
                    }
                }
            }
        }
    }

    fn enter(&mut self, origin: Origin) -> Origin {
        mem::replace(&mut self.origin, origin)
    }

    /// The error is marked in place and out of line: by value, or inlined into `apply` and `call`, every ivy call
    /// takes more stack
    fn leave<T>(&mut self, caller: Origin, here: CallSite, result: &mut EvalResult<T>) {
        #[cold]
        #[inline(never)]
        fn raised_in(error: &mut EvalError, left: Origin, here: CallSite, input: Origin) {
            if let EvalError::RaisedIn {
                origin: _,
                inner: _,
                called_from,
            } = error
            {
                *called_from = called_from.filter(|site| site.origin == input).or(Some(here));
                return;
            }
            // Stands in for the error only while it moves into the box
            let inner = mem::replace(error, EvalError::MatchFailed { span: here.span });
            *error = EvalError::RaisedIn {
                origin: left,
                inner: Box::new(inner),
                called_from: Some(here),
            };
        }
        let left = mem::replace(&mut self.origin, caller);
        if left != here.origin {
            if let Err(error) = result {
                raised_in(error, left, here, self.input);
            }
        }
    }

    /// `None` if the arguments match no clause of a function, or not the parameters of a closure
    fn call(&mut self, callable: Callable, args: Vec<Value>, span: Span) -> EvalResult<Option<Reduction>> {
        match callable {
            Callable::Closure(closure) => {
                let saved = mem::replace(&mut self.frame, Frame::new(closure.captured.clone()));
                let caller = self.enter(closure.origin);
                let outer = self.pass(closure.dictionaries.as_ref());
                let mut result = self.run_closure(closure, &args);
                if let Some(outer) = outer {
                    self.dictionaries = outer;
                }
                self.frame = saved;
                self.leave(caller, CallSite { origin: caller, span }, &mut result);
                result
            }
            Callable::Function(function, dictionaries) => {
                let saved = mem::replace(&mut self.frame, Frame::new(self.no_captures.clone()));
                let caller = self.enter(function.origin);
                let outer = self.pass(dictionaries);
                let mut result = self.run_function(function, &args);
                if let Some(outer) = outer {
                    self.dictionaries = outer;
                }
                self.frame = saved;
                self.leave(caller, CallSite { origin: caller, span }, &mut result);
                result
            }
            Callable::TupleMethod(method, elements) => {
                let value = self.call_tuple_method(method, elements, &args, span)?;
                Ok(Some(Reduction::Value(value)))
            }
            Callable::Builtin(builtin) => {
                let value = builtins::call(builtin, &args, span, &self.prelude)?;
                Ok(Some(Reduction::Value(value)))
            }
            Callable::Constructor(ctor) => Ok(Some(Reduction::Value(Value::Variant {
                ctor: ctor.clone(),
                fields: args,
            }))),
        }
    }

    fn passed(&self, position: usize) -> Option<&Dictionary> {
        self.dictionaries.as_ref()?.get(position)
    }

    fn dictionaries_for(&self, evidence: &[Evidence], span: Span) -> EvalResult<Dictionaries> {
        if evidence.is_empty() {
            return Ok(None);
        }
        let passed_on = self.dictionaries.as_ref().filter(|passed| {
            let mut positions = evidence.iter().enumerate();
            passed.len() == evidence.len()
                && positions.all(|(i, evidence)| matches!(evidence, Evidence::Param(position) if *position == i))
        });
        if let Some(passed) = passed_on {
            return Ok(Some(passed.clone()));
        }
        let dictionaries: EvalResult<Rc<[Dictionary]>> = evidence
            .iter()
            .map(|evidence| self.dictionary(evidence, span))
            .collect();
        dictionaries.map(Some)
    }

    fn dictionary(&self, evidence: &Evidence, span: Span) -> EvalResult<Dictionary> {
        let passed = match evidence {
            Evidence::Impl { id, args } => {
                let args = self.dictionaries_for(args, span)?;
                return Ok(Dictionary::Impl { id: *id, args });
            }
            Evidence::Tuple { trait_id, elements } => {
                let elements = elements.iter().map(|element| self.dictionary(element, span));
                return Ok(Dictionary::Tuple {
                    trait_id: *trait_id,
                    elements: elements.collect::<EvalResult<_>>()?,
                });
            }
            Evidence::Param(position) => self.passed(*position),
            Evidence::Wanted(_) => None,
        };
        passed.cloned().ok_or_else(|| EvalError::IllTyped {
            expected: "an impl for each constraint".to_string(),
            found: "none".to_string(),
            span,
        })
    }

    // Out of line: inlined where names are evaluated, it slows code without traits by up to 10%
    #[inline(never)]
    fn method(&self, trait_id: TraitId, name: &str, evidence: &[Evidence], span: Span) -> EvalResult<Value> {
        let found = match evidence {
            [Evidence::Param(position)] => self.passed(*position).and_then(|passed| self.method_of(passed, name)),
            [evidence] => self.method_of(&self.dictionary(evidence, span)?, name),
            [] | [_, _, ..] => None,
        };
        found.ok_or_else(|| EvalError::IllTyped {
            expected: format!("an impl of {} with `{name}`", self.registry.trait_info(trait_id).name),
            found: "none".to_string(),
            span,
        })
    }

    fn method_of(&self, dictionary: &Dictionary, name: &str) -> Option<Value> {
        self.interpreter.impls.find(self.registry, dictionary, name)
    }

    // Out of line: the stack it needs would count against every ivy call
    #[inline(never)]
    fn call_tuple_method(
        &mut self,
        method: TupleMethod,
        elements: &[Dictionary],
        args: &[Value],
        span: Span,
    ) -> EvalResult<Value> {
        let name = method.name();
        let mut call = |dictionary: &Dictionary, args: Vec<Value>| match self.method_of(dictionary, name) {
            Some(method) => self.apply(method, args, span),
            None => Err(EvalError::IllTyped {
                expected: format!("an impl with `{name}`"),
                found: "none".to_string(),
                span,
            }),
        };
        match (method, args) {
            (TupleMethod::Show, [Value::Tuple(values)]) => {
                let mut shown = Vec::with_capacity(values.len());
                for (dictionary, value) in elements.iter().zip(values) {
                    shown.push(match call(dictionary, vec![value.clone()])? {
                        Value::String(text) => text,
                        other => other.to_string(),
                    });
                }
                Ok(Value::String(format!("({})", shown.join(", "))))
            }
            (TupleMethod::Eq, [Value::Tuple(first), Value::Tuple(second)]) => {
                for (dictionary, (left, right)) in elements.iter().zip(first.iter().zip(second)) {
                    let equal = call(dictionary, vec![left.clone(), right.clone()])?;
                    if matches!(equal, Value::Bool(false)) {
                        return Ok(Value::Bool(false));
                    }
                }
                Ok(Value::Bool(true))
            }
            (TupleMethod::Compare, [Value::Tuple(first), Value::Tuple(second)]) => {
                // `Equal` is read off what `compare` returned: without the prelude, `Ordering` is the program's own type
                let mut equal = None;
                for (dictionary, (left, right)) in elements.iter().zip(first.iter().zip(second)) {
                    let ordering = call(dictionary, vec![left.clone(), right.clone()])?;
                    if !matches!(&ordering, Value::Variant { ctor, fields: _ } if &*ctor.name == builtins::EQUAL) {
                        return Ok(ordering);
                    }
                    equal = Some(ordering);
                }
                equal.ok_or_else(|| EvalError::IllTyped {
                    expected: "a tuple with elements to compare".to_string(),
                    found: args[0].type_name(),
                    span,
                })
            }
            _ => Err(EvalError::IllTyped {
                expected: "a tuple".to_string(),
                found: args.first().map_or_else(|| "no argument".to_string(), Value::type_name),
                span,
            }),
        }
    }

    fn pass(&mut self, dictionaries: Option<&Rc<[Dictionary]>>) -> Option<Dictionaries> {
        Some(self.dictionaries.replace(dictionaries?.clone()))
    }

    fn run_closure(&mut self, closure: &Closure, args: &[Value]) -> EvalResult<Option<Reduction>> {
        for (param, arg) in closure.lambda.params.iter().zip(args) {
            if !match_pattern(param, arg, Mutability::Immutable, &mut self.frame) {
                return Ok(None);
            }
        }
        self.eval_tail(&closure.lambda.body).map(Some)
    }

    fn run_function(&mut self, function: &Function, args: &[Value]) -> EvalResult<Option<Reduction>> {
        for Clause {
            params,
            guard,
            body,
            span: _,
        } in function.clauses.iter()
        {
            self.frame.truncate(0);
            let matched = params
                .iter()
                .zip(args)
                .all(|(param, arg)| match_pattern(param, arg, Mutability::Immutable, &mut self.frame));
            if matched && self.guard_holds(guard.as_ref())? {
                return self.eval_tail(body).map(Some);
            }
        }
        Ok(None)
    }
}
