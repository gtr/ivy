use std::collections::HashMap;
use std::mem;
use std::rc::Rc;
use std::sync::Arc;

use crate::builtins::{self, PreludeCtors};
use crate::dispatch::TraitMethods;
use crate::error::{EvalError, EvalResult};
use crate::eval_ops::literal_to_value;
use crate::frame::{Frame, Slot};
use crate::pattern::match_pattern;
use crate::value::{vec_to_list, Closure, CtorInfo, Function, RecordShape, Value};
use ivy_types::ir::{Arm, Clause, Expr, ExprKind, Item, LetBinder, LetDef, Module, Mutability, Stmt};
use ivy_types::registry::TypeId;
use ivy_types::{CtorId, DefId, ModuleId, Target, TypeChecker, TypeRegistry};
use ivy_utils::{Builtin, Span};

/// A tree-walking interpreter that runs the checker's typed IR.
///
/// A module's functions, impls and trait defaults are installed before any of its `let`s runs: a `let` can call
/// any of them, wherever it is written. The `let`s then run in the order the checker gives its items.
#[derive(Default)]
pub struct Interpreter {
    globals: Globals,
    traits: TraitMethods,
    /// Imported modules and the prelude, each run once; a module not here hasn't run yet
    modules: HashMap<ModuleId, ModuleState>,
}

enum ModuleState {
    Ran,
    Failed,
}

#[derive(Default)]
struct Globals(Vec<Option<Global>>);

struct Global {
    value: Value,
    mutability: Mutability,
}

impl Globals {
    fn get(&self, def: DefId) -> Option<&Global> {
        self.0.get(def.0 as usize)?.as_ref()
    }

    fn get_mut(&mut self, def: DefId) -> Option<&mut Global> {
        self.0.get_mut(def.0 as usize)?.as_mut()
    }

    fn define(&mut self, def: DefId, value: Value, mutability: Mutability) {
        let index = def.0 as usize;
        if self.0.len() <= index {
            self.0.resize_with(index + 1, || None);
        }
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
    Function(&'v Function),
    Builtin(Builtin),
    Constructor(&'v Rc<CtorInfo>),
}

impl Interpreter {
    pub fn new() -> Self {
        Self::default()
    }

    /// Run `module`, after every module the checker has checked that hasn't run yet; the value is the last item's
    pub fn run(&mut self, checker: &TypeChecker, module: &Module) -> EvalResult<Value> {
        let mut evaluator = Evaluator::new(self, checker);
        // TODO(gtr): a module imported by an input the checker rejects stays in `checker.modules`, and runs here
        // before the next input that passes. its prints show up there. a rejected input should take its imports back
        for imported in &checker.modules {
            if evaluator.interpreter.modules.contains_key(&imported.id) {
                continue;
            }
            if let Err(error) = evaluator.run_module(imported) {
                // TODO(gtr): a module that failed is never run again. its names stay half-defined until :reset. an
                // input should take effect whole or not at all
                evaluator.interpreter.modules.insert(imported.id, ModuleState::Failed);
                return Err(match checker.registry.module_name(imported.id) {
                    Some(module) => EvalError::InModule {
                        module: module.to_string(),
                        inner: Box::new(error),
                    },
                    None => error,
                });
            }
            evaluator.interpreter.modules.insert(imported.id, ModuleState::Ran);
        }
        evaluator.run_module(module)
    }
}

/// One run: the interpreter's state and the registry the run's IR refers to
pub(crate) struct Evaluator<'r> {
    interpreter: &'r mut Interpreter,
    pub(crate) registry: &'r TypeRegistry,
    prelude: PreludeCtors,
    // Built again for every run: a later input can redeclare a type, changing a constructor's arity or a record's fields
    ctors: HashMap<CtorId, Rc<CtorInfo>>,
    records: HashMap<TypeId, Rc<RecordShape>>,
    frame: Frame,
    // Shared by the frame of every function call, which would otherwise allocate an empty one
    no_captures: Rc<[Slot]>,
}

impl<'r> Evaluator<'r> {
    fn new(interpreter: &'r mut Interpreter, checker: &'r TypeChecker) -> Self {
        let mut evaluator = Evaluator {
            interpreter,
            registry: &checker.registry,
            prelude: PreludeCtors::default(),
            ctors: HashMap::new(),
            records: HashMap::new(),
            frame: Frame::default(),
            no_captures: Rc::new([]),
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
                    let value = Function::value(name, function.arity, &function.clauses);
                    self.interpreter
                        .globals
                        .define(function.def, value, Mutability::Immutable);
                }
                Item::Impl(impl_def) => self.interpreter.traits.install_impl(impl_def),
                Item::Trait(trait_def) => self.interpreter.traits.install_defaults(trait_def),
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
        let value = self.eval(value)?;
        match binder {
            LetBinder::Def(def, _) => self.interpreter.globals.define(*def, value.clone(), *mutability),
            LetBinder::Pattern(pattern) => {
                if !match_pattern(pattern, &value, *mutability, &mut self.frame) {
                    return Err(EvalError::MatchFailed { span: pattern.span });
                }
            }
        }
        Ok(value)
    }

    pub(crate) fn eval(&mut self, expr: &Expr) -> EvalResult<Value> {
        let Expr { kind, ty: _, span } = expr;
        match kind {
            // The commonest kinds skip the `Reduction` round trip, which costs 20 to 45% on the benchmarks
            ExprKind::Lit(lit) => Ok(literal_to_value(lit)),
            ExprKind::Var { target, name } => self.eval_var(target, name, *span),
            ExprKind::Binary { op, left, right } => self.eval_binary(left, *op, right, *span),

            ExprKind::Unary { op: _, operand: _ }
            | ExprKind::Call { callee: _, args: _ }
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

            ExprKind::Lit(lit) => literal_to_value(lit),

            ExprKind::Var { target, name } => self.eval_var(target, name, span)?,

            ExprKind::Binary { op, left, right } => self.eval_binary(left, *op, right, span)?,

            ExprKind::Unary { op, operand } => self.eval_unary(*op, operand, span)?,

            ExprKind::Assign { target, value } => {
                self.assign(target, value)?;
                Value::Unit
            }

            ExprKind::Lambda(lambda) => Value::Closure(Rc::new(Closure {
                lambda: lambda.clone(),
                captured: self.frame.captures(),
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

    fn eval_var(&mut self, target: &Target, name: &Arc<str>, span: Span) -> EvalResult<Value> {
        match target {
            Target::Local(local) => self.frame.get(*local).cloned().ok_or_else(|| EvalError::IllTyped {
                expected: format!("a local `{name}`"),
                found: "none in this call".to_string(),
                span,
            }),
            Target::Def(def) => match self.interpreter.globals.get(*def) {
                Some(global) => Ok(global.value.clone()),
                None => {
                    let module = self.registry.def(*def).module;
                    let failed = matches!(self.interpreter.modules.get(&module), Some(ModuleState::Failed));
                    Err(match self.registry.module_name(module) {
                        Some(module) if failed => EvalError::ModuleFailed {
                            name: name.to_string(),
                            module: module.to_string(),
                            span,
                        },
                        Some(_) | None => EvalError::UndefinedVariable {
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
            Target::Method(trait_id, name) => Ok(Value::TraitMethod {
                trait_id: *trait_id,
                name: name.clone(),
            }),
            Target::Builtin(builtin) => Ok(Value::Builtin(*builtin)),
        }
    }

    fn assign(&mut self, target: &Expr, value: &Expr) -> EvalResult<()> {
        let value = self.eval(value)?;
        let ExprKind::Var { target: resolved, name } = &target.kind else {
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
                    global.value = value;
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

    /// The body of the first arm whose pattern and guard match, with the arm's locals bound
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
        loop {
            if let Value::PartialApp {
                callee: inner,
                args: mut earlier_args,
            } = callee
            {
                earlier_args.extend(args);
                callee = *inner;
                args = earlier_args;
                continue;
            }

            if let Value::TraitMethod { trait_id, name } = &callee {
                let Some(receiver) = args.first() else {
                    return Ok(Value::PartialApp {
                        callee: Box::new(callee),
                        args,
                    });
                };
                match self.interpreter.traits.lookup_method(*trait_id, name, receiver) {
                    Some(method) => callee = method,
                    None => return self.structural_tuple_method(*trait_id, name, &args, span),
                }
            }

            let (callable, arity) = match &callee {
                Value::Closure(closure) => (Callable::Closure(closure), closure.lambda.params.len()),
                Value::Function(function) => (Callable::Function(function), function.arity),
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
                | Value::Variant { ctor: _, fields: _ }
                | Value::PartialApp { callee: _, args: _ }
                | Value::TraitMethod { trait_id: _, name: _ } => {
                    return Err(EvalError::IllTyped {
                        expected: "a function".to_string(),
                        found: callee.type_name(),
                        span,
                    });
                }
            };
            if args.len() < arity {
                return Ok(Value::PartialApp {
                    callee: Box::new(callee),
                    args,
                });
            }

            let extra_args = (args.len() > arity).then(|| args.split_off(arity));
            let reduction = self.call(callable, args, span)?;
            if let Some(extra_args) = extra_args {
                callee = match reduction {
                    Reduction::Value(value) => value,
                    Reduction::TailCall { callee, args, span } => self.apply(callee, args, span)?,
                };
                args = extra_args;
                continue;
            }

            match reduction {
                Reduction::Value(value) => return Ok(value),
                Reduction::TailCall {
                    callee: next,
                    args: next_args,
                    span: next_span,
                } => {
                    callee = next;
                    args = next_args;
                    span = next_span;
                }
            }
        }
    }

    fn call(&mut self, callable: Callable, args: Vec<Value>, span: Span) -> EvalResult<Reduction> {
        match callable {
            Callable::Closure(closure) => {
                let saved = mem::replace(&mut self.frame, Frame::new(closure.captured.clone()));
                let result = self.run_closure(closure, &args, span);
                self.frame = saved;
                result
            }
            Callable::Function(function) => {
                let saved = mem::replace(&mut self.frame, Frame::new(self.no_captures.clone()));
                let result = self.run_function(function, &args, span);
                self.frame = saved;
                result
            }
            Callable::Builtin(builtin) => builtins::call(builtin, &args, &self.prelude).map(Reduction::Value),
            Callable::Constructor(ctor) => Ok(Reduction::Value(Value::Variant {
                ctor: ctor.clone(),
                fields: args,
            })),
        }
    }

    fn run_closure(&mut self, closure: &Closure, args: &[Value], span: Span) -> EvalResult<Reduction> {
        for (param, arg) in closure.lambda.params.iter().zip(args) {
            if !match_pattern(param, arg, Mutability::Immutable, &mut self.frame) {
                return Err(EvalError::MatchFailed { span });
            }
        }
        self.eval_tail(&closure.lambda.body)
    }

    fn run_function(&mut self, function: &Function, args: &[Value], span: Span) -> EvalResult<Reduction> {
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
                return self.eval_tail(body);
            }
        }
        Err(EvalError::MatchFailed { span })
    }
}
