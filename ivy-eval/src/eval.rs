use std::collections::{HashMap, HashSet};
use std::rc::Rc;
use std::{env, fs, mem};

use crate::builtins::implementation;
use crate::env::Env;
use crate::error::{EvalError, EvalResult};
use crate::eval_ops::literal_to_value;
use crate::pattern::match_pattern;
use crate::value::{vec_to_list, Closure, DispatchTag, FnClause, MultiClauseFn, RecursionMode, Value};
use ivy_parse::ModuleLoader;
use ivy_syntax::decl::{FnDecl, ImportKind, TraitItem};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{
    Builtin, Decl, Expr, FnBody, Program, Span, Spanned, TypeBody, EQ_METHOD, EQ_TRAIT, ORD_METHOD, ORD_TRAIT,
    SHOW_ALIAS, SHOW_METHOD, SHOW_TRAIT,
};

const ORDERING_EQUAL: &str = "Equal";

const ORDERING_TYPE: &str = "Ordering";

/// A trait's or impl's methods by name, with the scope in which they were defined
type ScopedMethods = (Env, HashMap<String, Vec<FnClause>>);

/// A tree-walking interpreter that runs a parsed program directly on the AST.
///
/// A program runs in two passes.
///
/// 1. Imports: each module is parsed by the loader, run once in a fresh copy of the prelude's scope and its public
///    names are kept in `modules`. The declarations then run in source order, with every clause of a `fn` gathered at
///    its first clause. A later clause still belongs to the same function.
///
/// 2. Names are looked up by string in `env`: one global table plus a stack of local scopes. A closure forks the
///    environment, sharing the global table and copying the locals. Because the global table is shared, a function sees
///    globals defined after it. `Env::detached` copies the global table instead, which is what keeps the prelude, user
///    code and each module from rewriting one another's names.
///
/// Trait calls are dispatched at run time on the first argument's type tag through `trait_impls` and then
/// `trait_defaults`. A call in tail position comes back as a `Reduction::TailCall` that `apply` runs in a loop.
///
/// TODO(gtr): when we switch to typed IR, names become IDs instead of string lookups, detached goes away, and trait
/// dispatch moves to dictionaries.
pub struct Interpreter {
    pub(crate) env: Env,
    pub(crate) modules: HashMap<String, HashMap<String, Value>>,
    loaded_modules: HashSet<String>,
    /// Trait method implementations keyed by `(trait_name, type_tag)`
    pub(crate) trait_impls: HashMap<(String, String), ScopedMethods>,
    /// Trait default impls keyed by `trait_name`
    pub(crate) trait_defaults: HashMap<String, ScopedMethods>,
    /// The global scope after the prelude loaded; modules start from a copy and nothing writes to it.
    /// A later definition can't change what the prelude's own functions call.
    prelude: Env,
}

enum Reduction {
    Value(Value),
    TailCall { func: Value, args: Vec<Value>, span: Span },
}

impl Default for Interpreter {
    fn default() -> Self {
        Self::new()
    }
}

impl Interpreter {
    pub fn new() -> Self {
        let mut interp = Self::with_builtins();

        let prelude_paths = [
            env::current_dir().ok().map(|d| d.join("lib/prelude.ivy")),
            env::current_exe()
                .ok()
                .and_then(|p| p.parent().map(|d| d.join("lib/prelude.ivy"))),
            env::current_exe()
                .ok()
                .and_then(|p| p.parent().and_then(|d| d.parent().map(|d| d.join("lib/prelude.ivy")))),
        ];

        for path in prelude_paths.into_iter().flatten() {
            if path.exists() {
                if let Ok(source) = fs::read_to_string(&path) {
                    if let Ok(program) = ivy_parse::parse(&source) {
                        interp.load_prelude(&program);
                    }
                }
                break;
            }
        }

        interp
    }

    pub fn with_builtins() -> Self {
        let env = Env::new();
        register_builtins(&env);
        Interpreter {
            prelude: env.detached(),
            env,
            modules: HashMap::new(),
            loaded_modules: HashSet::new(),
            trait_impls: HashMap::new(),
            trait_defaults: HashMap::new(),
        }
    }

    pub fn load_prelude(&mut self, program: &Program) {
        for decl in self.collect_declarations(&program.declarations) {
            let _ = self.eval_grouped_decl(&decl);
        }
        self.prelude = self.env.clone();
        self.env = self.prelude.detached();
    }

    pub fn get_loaded_module(&self, module_name: &str) -> Option<&HashMap<String, Value>> {
        self.modules.get(module_name)
    }

    pub fn get_module(&self, name: &str) -> Option<&HashMap<String, Value>> {
        self.modules.get(name)
    }

    pub fn list_module_exports(&self) -> Vec<(String, Vec<String>)> {
        self.env
            .all_bindings()
            .into_iter()
            .filter_map(|(binding, value)| {
                let Value::Module { name } = value else {
                    return None;
                };
                let mut export_names: Vec<String> = self.modules.get(&name)?.keys().cloned().collect();
                export_names.sort();
                Some((binding, export_names))
            })
            .collect()
    }

    pub fn list_bindings(&self) -> Vec<String> {
        self.env
            .list_bindings()
            .into_iter()
            .filter(|name| {
                !Builtin::ALL
                    .iter()
                    .any(|builtin| builtin.names().contains(&name.as_str()))
            })
            .collect()
    }

    pub fn eval_program(&mut self, program: &Program) -> EvalResult<Value> {
        let mut loader = ModuleLoader::new(ivy_utils::get_default_search_paths());
        self.eval_program_with_loader(program, &mut loader)
    }

    pub fn eval_program_with_loader(&mut self, program: &Program, loader: &mut ModuleLoader) -> EvalResult<Value> {
        for decl in &program.declarations {
            if let Decl::Import { path, kind } = &decl.node {
                self.process_import(path, kind, decl.span, loader)?;
            }
        }
        let grouped = self.collect_declarations(&program.declarations);
        let mut last_value = Value::Unit;
        for decl in grouped {
            last_value = self.eval_grouped_decl(&decl)?;
        }
        Ok(last_value)
    }

    fn process_import(
        &mut self,
        path: &[ivy_syntax::Ident],
        kind: &ImportKind,
        span: Span,
        loader: &mut ModuleLoader,
    ) -> EvalResult<()> {
        if path.is_empty() {
            return Ok(());
        }

        let path_strings: Vec<String> = path.iter().map(|id| id.name.clone()).collect();
        let module_name = path_strings.join(".");

        if self.loaded_modules.contains(&module_name) {
            let mut cycle: Vec<String> = self.loaded_modules.iter().cloned().collect();
            cycle.push(module_name.clone());
            return Err(EvalError::CircularImport {
                module: module_name,
                cycle,
                span,
            });
        }

        if !self.modules.contains_key(&module_name) {
            self.loaded_modules.insert(module_name.clone());

            let parsed = loader.load(&path_strings).map_err(|e| EvalError::ModuleError {
                message: e.to_string(),
                span,
            })?;

            let program = parsed.program.clone();
            let public_names = parsed.public_names.clone();

            let saved_env = mem::replace(&mut self.env, self.prelude.detached());

            // Process nested imports
            for decl in &program.declarations {
                if let Decl::Import {
                    path: imp_path,
                    kind: imp_kind,
                } = &decl.node
                {
                    self.process_import(imp_path, imp_kind, decl.span, loader)?;
                }
            }

            let grouped = self.collect_declarations(&program.declarations);
            for decl in grouped {
                let _ = self.eval_grouped_decl(&decl);
            }

            let mut exports = HashMap::new();
            for name in &public_names {
                if let Some(value) = self.env.get(name) {
                    exports.insert(name.clone(), value);
                }
            }

            self.env = saved_env;
            self.modules.insert(module_name.clone(), exports);
            self.loaded_modules.remove(&module_name);
        }

        if let Some(module_exports) = self.modules.get(&module_name).cloned() {
            match kind {
                ImportKind::Qualified => {
                    self.env.define(
                        &path[0].name,
                        Value::Module {
                            name: module_name.clone(),
                        },
                        false,
                    );
                }
                ImportKind::Alias(alias) => {
                    self.env.define(
                        &alias.name,
                        Value::Module {
                            name: module_name.clone(),
                        },
                        false,
                    );
                }
                ImportKind::All => {
                    for (name, value) in module_exports {
                        self.env.define(&name, value.clone(), false);
                    }
                }
                ImportKind::Items(items) => {
                    let declarations = &loader
                        .load(&path_strings)
                        .map_err(|e| EvalError::ModuleError {
                            message: e.to_string(),
                            span,
                        })?
                        .program
                        .declarations;
                    for item in items {
                        // A public type has no value of its own; importing it brings its constructors
                        let constructors = declarations.iter().find_map(|decl| match &decl.node {
                            Decl::Type {
                                is_pub: true,
                                name,
                                body,
                                ..
                            } if name.name == item.name => Some(match body {
                                TypeBody::Sum(variants) => variants.iter().map(|v| v.name.name.clone()).collect(),
                                _ => vec![],
                            }),
                            _ => None,
                        });
                        let measure = declarations.iter().any(
                            |decl| matches!(&decl.node, Decl::Measure { is_pub: true, name } if name.name == item.name),
                        );
                        let value = module_exports.get(&item.name);
                        if value.is_none() && constructors.is_none() && !measure {
                            return Err(EvalError::PrivateItem {
                                name: item.name.clone(),
                                module: module_name.clone(),
                                span: item.span,
                            });
                        }
                        let names = value
                            .map(|_| item.name.clone())
                            .into_iter()
                            .chain(constructors.into_iter().flatten());
                        for name in names {
                            if let Some(value) = module_exports.get(&name) {
                                self.env.define(&name, value.clone(), false);
                            }
                        }
                    }
                }
            }
        }

        Ok(())
    }

    /// Evaluate a single expression (for REPL)
    pub fn eval_expr(&mut self, expr: &Spanned<Expr>) -> EvalResult<Value> {
        let span = expr.span;
        match &expr.node {
            Expr::Lit(lit) => Ok(literal_to_value(lit)),

            Expr::Var(ident) => self.env.get(&ident.name).ok_or_else(|| EvalError::UndefinedVariable {
                name: ident.name.clone(),
                span: ident.span,
            }),

            Expr::Binary { left, op, right } => self.eval_binary(left, op.node, right, span),

            Expr::Unary { op, operand } => self.eval_unary(op.node, operand, span),

            Expr::Let {
                is_mut, pattern, value, ..
            } => {
                let val = self.eval_expr(value)?;
                self.bind_pattern(&pattern.node, &val, *is_mut, pattern.span)?;
                Ok(val)
            }

            Expr::Assign { target, value } => self.eval_assign(target, value),

            Expr::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let cond = self.eval_expr(condition)?;
                match cond {
                    Value::Bool(true) => self.eval_expr(then_branch),
                    Value::Bool(false) => self.eval_expr(else_branch),
                    _ => Err(EvalError::TypeError {
                        expected: "Bool".to_string(),
                        found: cond.type_name(),
                        span: condition.span,
                    }),
                }
            }

            Expr::Match { scrutinee, arms } => {
                let value = self.eval_expr(scrutinee)?;
                for arm in arms {
                    if let Some(bindings) = match_pattern(&arm.pattern.node, &value) {
                        self.env.push_scope();
                        for (name, val) in bindings {
                            self.env.define(&name, val, false);
                        }
                        let passes = arm.guard.as_ref().map_or(Ok(true), |guard| {
                            Ok(matches!(self.eval_expr(guard)?, Value::Bool(true)))
                        });
                        if !matches!(passes, Ok(true)) {
                            self.env.pop_scope();
                            passes?;
                            continue;
                        }
                        let result = self.eval_expr(&arm.body);
                        self.env.pop_scope();
                        return result;
                    }
                }
                Err(EvalError::MatchFailed { span })
            }

            Expr::Lambda { params, body, .. } => {
                let closure = Closure {
                    params: params.clone(),
                    body: (**body).clone(),
                    env: self.env.fork(),
                    name: None,
                };
                Ok(Value::Closure(Rc::new(closure)))
            }

            Expr::Call { callee, args } => {
                let func = self.eval_expr(callee)?;
                let arg_values: Vec<Value> = args.iter().map(|a| self.eval_expr(a)).collect::<EvalResult<_>>()?;
                self.apply(func, arg_values, span)
            }

            Expr::Field { object, field } => {
                let obj = self.eval_expr(object)?;
                self.access_field(&obj, &field.name, span)
            }

            Expr::Index { object, index } => {
                let obj = self.eval_expr(object)?;
                let idx = self.eval_expr(index)?;
                self.access_index(&obj, &idx, span)
            }

            Expr::Try { .. } => todo!("Result chaining"),

            Expr::Do { body } => {
                self.env.push_scope();
                let mut result = Value::Unit;
                for expr in body {
                    result = self.eval_expr(expr)?;
                }
                self.env.pop_scope();
                Ok(result)
            }

            Expr::Tuple { elements } => {
                let values: Vec<Value> = elements.iter().map(|e| self.eval_expr(e)).collect::<EvalResult<_>>()?;
                Ok(Value::Tuple(values))
            }

            Expr::List { elements } => {
                let values: Vec<Value> = elements.iter().map(|e| self.eval_expr(e)).collect::<EvalResult<_>>()?;
                Ok(vec_to_list(values))
            }

            Expr::Record { name, fields } => {
                let mut field_values = HashMap::new();
                for field in fields {
                    let val = self.eval_expr(&field.value)?;
                    field_values.insert(field.name.name.clone(), val);
                }
                Ok(Value::Record {
                    type_name: name.name.name.clone(),
                    fields: field_values,
                })
            }

            Expr::RecordUpdate { base, updates } => {
                let base_val = self.eval_expr(base)?;
                match base_val {
                    Value::Record { type_name, mut fields } => {
                        for update in updates {
                            let val = self.eval_expr(&update.value)?;
                            fields.insert(update.name.name.clone(), val);
                        }
                        Ok(Value::Record { type_name, fields })
                    }
                    _ => Err(EvalError::TypeError {
                        expected: "record".to_string(),
                        found: base_val.type_name(),
                        span: base.span,
                    }),
                }
            }

            Expr::Paren { inner } => self.eval_expr(inner),
        }
    }

    fn eval_expr_tail(&mut self, expr: &Spanned<Expr>) -> EvalResult<Reduction> {
        let span = expr.span;
        match &expr.node {
            Expr::If {
                condition,
                then_branch,
                else_branch,
            } => {
                let cond = self.eval_expr(condition)?;
                match cond {
                    Value::Bool(true) => self.eval_expr_tail(then_branch),
                    Value::Bool(false) => self.eval_expr_tail(else_branch),
                    _ => Err(EvalError::TypeError {
                        expected: "Bool".to_string(),
                        found: cond.type_name(),
                        span: condition.span,
                    }),
                }
            }

            Expr::Match { scrutinee, arms } => {
                let value = self.eval_expr(scrutinee)?;
                for arm in arms {
                    if let Some(bindings) = match_pattern(&arm.pattern.node, &value) {
                        self.env.push_scope();
                        for (name, val) in bindings {
                            self.env.define(&name, val, false);
                        }
                        let passes = arm.guard.as_ref().map_or(Ok(true), |guard| {
                            Ok(matches!(self.eval_expr(guard)?, Value::Bool(true)))
                        });
                        if !matches!(passes, Ok(true)) {
                            self.env.pop_scope();
                            passes?;
                            continue;
                        }
                        let result = self.eval_expr_tail(&arm.body);
                        self.env.pop_scope();
                        return result;
                    }
                }
                Err(EvalError::MatchFailed { span })
            }

            Expr::Do { body } => {
                self.env.push_scope();
                let result = self.eval_do_tail(body);
                self.env.pop_scope();
                result
            }

            Expr::Paren { inner } => self.eval_expr_tail(inner),

            Expr::Call { callee, args } => {
                let func = self.eval_expr(callee)?;
                let arg_values: Vec<Value> = args.iter().map(|a| self.eval_expr(a)).collect::<EvalResult<_>>()?;
                Ok(Reduction::TailCall {
                    func,
                    args: arg_values,
                    span,
                })
            }

            _ => Ok(Reduction::Value(self.eval_expr(expr)?)),
        }
    }

    fn eval_do_tail(&mut self, body: &[Spanned<Expr>]) -> EvalResult<Reduction> {
        let Some((last, init)) = body.split_last() else {
            return Ok(Reduction::Value(Value::Unit));
        };
        for expr in init {
            self.eval_expr(expr)?;
        }
        self.eval_expr_tail(last)
    }

    fn force(&mut self, reduction: Reduction) -> EvalResult<Value> {
        match reduction {
            Reduction::Value(v) => Ok(v),
            Reduction::TailCall { func, args, span } => self.apply(func, args, span),
        }
    }

    fn register_trait(&mut self, trait_name: &str, items: &[TraitItem]) {
        let mut defaults: HashMap<String, Vec<FnClause>> = HashMap::new();
        for item in items {
            let method_name = match item {
                TraitItem::Signature { name, .. } => name.name.clone(),
                TraitItem::DefaultImpl(fn_decl) => fn_decl.name.name.clone(),
            };
            let value = Value::TraitMethod {
                trait_name: trait_name.to_string(),
                method: method_name.clone(),
            };
            if method_name == SHOW_METHOD {
                self.env.define(SHOW_ALIAS, value.clone(), false);
            }
            self.env.define(&method_name, value, false);
            if let TraitItem::DefaultImpl(fn_decl) = item {
                defaults.entry(method_name).or_default().push(FnClause {
                    params: fn_decl.params.clone(),
                    body: fn_decl.body.clone(),
                });
            }
        }
        self.trait_defaults
            .insert(trait_name.to_string(), (self.env.fork(), defaults));
    }

    fn register_impl(&mut self, trait_name: &str, for_type: &TypeExpr, methods: &[Spanned<FnDecl>]) {
        let tag = for_type.dispatch_tag();
        let grouped = group_fn_clauses(methods.iter().map(|m| &m.node));
        self.trait_impls
            .insert((trait_name.to_string(), tag), (self.env.fork(), grouped));
    }

    /// Look up the impl method for a trait dispatched on `arg`'s runtime type
    fn lookup_trait_impl(&self, trait_name: &str, method: &str, arg: &Value) -> Option<Value> {
        let tag = arg.dispatch_tag();
        let trait_key = trait_name.to_string();
        let (env, clauses) = self
            .trait_impls
            .get(&(trait_key.clone(), tag))
            .and_then(|(env, methods)| Some((env, methods.get(method)?)))
            .or_else(|| {
                let (env, defaults) = self.trait_defaults.get(&trait_key)?;
                Some((env, defaults.get(method)?))
            })?;
        Some(Self::build_method_value(method, clauses, env))
    }

    fn build_method_value(method: &str, clauses: &[FnClause], env: &Env) -> Value {
        if let [only] = clauses {
            if let FnBody::Expr(e) = &only.body {
                return Value::Closure(Rc::new(Closure {
                    params: only.params.clone(),
                    body: e.clone(),
                    env: env.fork(),
                    name: None,
                }));
            }
        }
        Value::MultiClause(Rc::new(MultiClauseFn {
            name: method.to_string(),
            clauses: clauses.to_vec(),
            env: env.fork(),
            recursion: RecursionMode::ThroughEnv,
        }))
    }

    fn dispatch_method(&mut self, trait_name: &str, method: &str, args: Vec<Value>, span: Span) -> EvalResult<Value> {
        let tm = Value::TraitMethod {
            trait_name: trait_name.to_string(),
            method: method.to_string(),
        };
        self.apply(tm, args, span)
    }

    fn apply_structural_tuple(
        &mut self,
        trait_name: &str,
        method: &str,
        args: &[Value],
        span: Span,
    ) -> EvalResult<Option<Value>> {
        if !ivy_syntax::STRUCTURAL_TUPLE_TRAITS.contains(&trait_name) {
            return Ok(None);
        }
        match (trait_name, method) {
            (SHOW_TRAIT, SHOW_METHOD) => {
                let Some(Value::Tuple(elems)) = args.first() else {
                    return Ok(None);
                };
                let elems = elems.clone();
                let mut parts = Vec::with_capacity(elems.len());
                for e in elems {
                    let shown = self.dispatch_method(SHOW_TRAIT, SHOW_METHOD, vec![e], span)?;
                    parts.push(match shown {
                        Value::String(s) => s,
                        other => other.to_string(),
                    });
                }
                Ok(Some(Value::String(format!("({})", parts.join(", ")))))
            }
            (EQ_TRAIT, EQ_METHOD) => {
                let (Some(Value::Tuple(xs)), Some(Value::Tuple(ys))) = (args.first(), args.get(1)) else {
                    return Ok(None);
                };
                let (xs, ys) = (xs.clone(), ys.clone());
                if xs.len() != ys.len() {
                    return Ok(Some(Value::Bool(false)));
                }
                for (x, y) in xs.into_iter().zip(ys) {
                    if matches!(
                        self.dispatch_method(EQ_TRAIT, EQ_METHOD, vec![x, y], span)?,
                        Value::Bool(false)
                    ) {
                        return Ok(Some(Value::Bool(false)));
                    }
                }
                Ok(Some(Value::Bool(true)))
            }
            (ORD_TRAIT, ORD_METHOD) => {
                let (Some(Value::Tuple(xs)), Some(Value::Tuple(ys))) = (args.first(), args.get(1)) else {
                    return Ok(None);
                };

                let (xs, ys) = (xs.clone(), ys.clone());
                for (x, y) in xs.into_iter().zip(ys) {
                    let ord = self.dispatch_method(ORD_TRAIT, ORD_METHOD, vec![x, y], span)?;

                    let is_equal = matches!(&ord, Value::Constructor { variant, .. } if variant == ORDERING_EQUAL);
                    if !is_equal {
                        return Ok(Some(ord));
                    }
                }
                Ok(Some(Value::Constructor {
                    type_name: ORDERING_TYPE.to_string(),
                    variant: ORDERING_EQUAL.to_string(),
                    fields: vec![],
                }))
            }
            _ => Ok(None),
        }
    }

    fn apply(&mut self, mut func: Value, mut args: Vec<Value>, mut span: Span) -> EvalResult<Value> {
        loop {
            match func {
                Value::TraitMethod { trait_name, method } => {
                    if args.is_empty() {
                        return Ok(Value::PartialApp {
                            func: Box::new(Value::TraitMethod { trait_name, method }),
                            applied_args: args,
                        });
                    }
                    match self.lookup_trait_impl(&trait_name, &method, &args[0]) {
                        Some(dispatched) => func = dispatched,
                        None => {
                            return match self.apply_structural_tuple(&trait_name, &method, &args, span)? {
                                Some(result) => Ok(result),
                                None => Err(EvalError::TypeError {
                                    expected: format!("a value with `impl {} for ...`", trait_name),
                                    found: args[0].type_name(),
                                    span,
                                }),
                            };
                        }
                    }
                }

                Value::PartialApp {
                    func: inner_func,
                    applied_args,
                } => {
                    let mut all_args = applied_args;
                    all_args.extend(args);
                    func = *inner_func;
                    args = all_args;
                }

                Value::Closure(closure) => {
                    let arity = closure.params.len();
                    if args.len() < arity {
                        return Ok(Value::PartialApp {
                            func: Box::new(Value::Closure(closure)),
                            applied_args: args,
                        });
                    }
                    if args.len() > arity {
                        let later = args.split_off(arity);
                        let result = self.run_closure_body(&closure, &args, span)?;
                        func = self.force(result)?;
                        args = later;
                        continue;
                    }
                    match self.run_closure_body(&closure, &args, span)? {
                        Reduction::Value(v) => return Ok(v),
                        Reduction::TailCall {
                            func: f,
                            args: a,
                            span: s,
                        } => {
                            func = f;
                            args = a;
                            span = s;
                        }
                    }
                }

                Value::MultiClause(multi) => {
                    let arity = multi.clauses.first().map(|c| c.params.len()).unwrap_or(0);
                    if args.len() < arity {
                        return Ok(Value::PartialApp {
                            func: Box::new(Value::MultiClause(multi)),
                            applied_args: args,
                        });
                    }
                    if args.len() > arity {
                        let later = args.split_off(arity);
                        let result = self.run_multi_clause_body(&multi, &args, span)?;
                        func = self.force(result)?;
                        args = later;
                        continue;
                    }
                    match self.run_multi_clause_body(&multi, &args, span)? {
                        Reduction::Value(v) => return Ok(v),
                        Reduction::TailCall {
                            func: f,
                            args: a,
                            span: s,
                        } => {
                            func = f;
                            args = a;
                            span = s;
                        }
                    }
                }

                Value::Builtin(builtin) => {
                    let arity = builtin.arity();
                    if args.len() < arity {
                        return Ok(Value::PartialApp {
                            func: Box::new(Value::Builtin(builtin)),
                            applied_args: args,
                        });
                    }
                    if args.len() > arity {
                        let later = args.split_off(arity);
                        func = implementation(builtin)(&args)?;
                        args = later;
                        continue;
                    }
                    return implementation(builtin)(&args);
                }

                Value::Constructor { type_name, variant, .. } => {
                    return Ok(Value::Constructor {
                        type_name,
                        variant,
                        fields: args,
                    });
                }

                other => {
                    return Err(EvalError::NotCallable {
                        value_type: other.type_name(),
                        span,
                    });
                }
            }
        }
    }

    fn run_closure_body(&mut self, closure: &Rc<Closure>, args: &[Value], span: Span) -> EvalResult<Reduction> {
        let saved_env = mem::replace(&mut self.env, closure.env.fork());
        self.env.push_scope();

        for (param, arg) in closure.params.iter().zip(args.iter()) {
            match match_pattern(&param.pattern.node, arg) {
                Some(bindings) => {
                    for (name, val) in bindings {
                        self.env.define(&name, val, false);
                    }
                }
                None => {
                    self.env = saved_env;
                    return Err(EvalError::MatchFailed { span });
                }
            }
        }
        if let Some(ref name) = closure.name {
            self.env.define(name, Value::Closure(closure.clone()), false);
        }
        let result = self.eval_expr_tail(&closure.body);
        self.env = saved_env;
        result
    }

    fn run_multi_clause_body(&mut self, multi: &MultiClauseFn, args: &[Value], span: Span) -> EvalResult<Reduction> {
        let mut recursive = None;
        'clauses: for clause in &multi.clauses {
            if clause.params.len() != args.len() {
                continue;
            }

            let mut all_bindings = vec![];
            let mut matched = true;

            for (param, arg) in clause.params.iter().zip(args.iter()) {
                match match_pattern(&param.pattern.node, arg) {
                    Some(bindings) => all_bindings.extend(bindings),
                    None => {
                        matched = false;
                        break;
                    }
                }
            }

            if matched {
                let saved_env = mem::replace(&mut self.env, multi.env.fork());
                self.env.push_scope();

                for (name, val) in all_bindings {
                    self.env.define(&name, val, false);
                }

                if multi.recursion == RecursionMode::SelfBind {
                    // Built once per call: a guarded clause that falls through would otherwise copy the function again
                    let value = recursive.get_or_insert_with(|| Value::MultiClause(Rc::new((*multi).clone())));
                    self.env.define(&multi.name, value.clone(), false);
                }

                let result = match &clause.body {
                    FnBody::Expr(expr) => self.eval_expr_tail(expr),
                    FnBody::Guarded(guarded) => match self.eval_expr(&guarded.guard) {
                        Ok(Value::Bool(true)) => self.eval_expr_tail(&guarded.body),
                        Ok(_) => {
                            self.env = saved_env;
                            continue 'clauses;
                        }
                        Err(e) => Err(e),
                    },
                };

                self.env = saved_env;
                return result;
            }
        }

        Err(EvalError::MatchFailed { span })
    }

    fn collect_declarations(&self, decls: &[Spanned<Decl>]) -> Vec<GroupedDecl> {
        let mut clauses: HashMap<&str, Vec<FnClause>> = HashMap::new();
        for decl in decls {
            if let Decl::Fn(fn_decl) = &decl.node {
                clauses.entry(&fn_decl.name.name).or_default().push(FnClause {
                    params: fn_decl.params.clone(),
                    body: fn_decl.body.clone(),
                });
            }
        }
        decls
            .iter()
            .filter_map(|decl| match &decl.node {
                Decl::Fn(fn_decl) => {
                    clauses
                        .remove(fn_decl.name.name.as_str())
                        .map(|clauses| GroupedDecl::MultiClauseFn {
                            name: fn_decl.name.name.clone(),
                            clauses,
                        })
                }
                _ => Some(GroupedDecl::Single(Box::new(decl.clone()))),
            })
            .collect()
    }

    fn eval_grouped_decl(&mut self, decl: &GroupedDecl) -> EvalResult<Value> {
        match decl {
            GroupedDecl::Single(d) => self.eval_declaration(d),
            GroupedDecl::MultiClauseFn { name, clauses } => {
                let multi = MultiClauseFn {
                    name: name.clone(),
                    clauses: clauses.clone(),
                    env: self.env.fork(),
                    recursion: RecursionMode::SelfBind,
                };
                self.env.define(name, Value::MultiClause(Rc::new(multi)), false);
                Ok(Value::Unit)
            }
        }
    }

    fn eval_declaration(&mut self, decl: &Spanned<Decl>) -> EvalResult<Value> {
        match &decl.node {
            Decl::Module { .. } => Ok(Value::Unit),

            Decl::Import { .. } => Ok(Value::Unit),

            Decl::Type { name, body, .. } => {
                match body {
                    TypeBody::Sum(variants) => {
                        for variant in variants {
                            self.env.define(
                                &variant.name.name,
                                Value::Constructor {
                                    type_name: name.name.clone(),
                                    variant: variant.name.name.clone(),
                                    fields: vec![],
                                },
                                false,
                            );
                        }
                    }
                    TypeBody::Record(_) => {
                        // Record types don't need special constructor registration
                    }
                    TypeBody::Alias(_) => {
                        // Type aliases are purely a type-level concern; no runtime effect
                    }
                }
                Ok(Value::Unit)
            }

            Decl::Trait { name, items, .. } => {
                self.register_trait(&name.name, items);
                Ok(Value::Unit)
            }
            Decl::Impl {
                trait_name,
                for_type,
                methods,
                ..
            } => {
                self.register_impl(&trait_name.name, &for_type.node, methods);
                Ok(Value::Unit)
            }

            Decl::Let {
                is_mut, pattern, value, ..
            } => {
                let val = self.eval_expr(value)?;
                self.bind_pattern(&pattern.node, &val, *is_mut, pattern.span)?;
                Ok(val)
            }

            Decl::Fn(fn_decl) => {
                match &fn_decl.body {
                    FnBody::Expr(e) => {
                        let closure = Closure {
                            params: fn_decl.params.clone(),
                            body: e.clone(),
                            env: self.env.fork(),
                            name: Some(fn_decl.name.name.clone()),
                        };
                        self.env
                            .define(&fn_decl.name.name, Value::Closure(Rc::new(closure)), false);
                    }
                    FnBody::Guarded(_) => {
                        let clause = FnClause {
                            params: fn_decl.params.clone(),
                            body: fn_decl.body.clone(),
                        };
                        let multi = MultiClauseFn {
                            name: fn_decl.name.name.clone(),
                            clauses: vec![clause],
                            env: self.env.fork(),
                            recursion: RecursionMode::SelfBind,
                        };
                        self.env
                            .define(&fn_decl.name.name, Value::MultiClause(Rc::new(multi)), false);
                    }
                }
                Ok(Value::Unit)
            }

            // Type signatures (were) handled by the type checker, noop in runtime
            Decl::TypeSig { .. } => Ok(Value::Unit),

            Decl::Measure { .. } => Ok(Value::Unit),
        }
    }
}

enum GroupedDecl {
    Single(Box<Spanned<Decl>>),
    MultiClauseFn { name: String, clauses: Vec<FnClause> },
}

fn group_fn_clauses<'a>(decls: impl IntoIterator<Item = &'a FnDecl>) -> HashMap<String, Vec<FnClause>> {
    let mut grouped: HashMap<String, Vec<FnClause>> = HashMap::new();
    for fn_decl in decls {
        let clause = FnClause {
            params: fn_decl.params.clone(),
            body: fn_decl.body.clone(),
        };
        grouped.entry(fn_decl.name.name.clone()).or_default().push(clause);
    }
    grouped
}

fn register_builtins(env: &Env) {
    for &builtin in Builtin::ALL {
        for name in builtin.names() {
            env.define(name, Value::Builtin(builtin), false);
        }
    }
}
