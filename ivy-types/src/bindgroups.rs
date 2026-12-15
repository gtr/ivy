use ivy_syntax::decl::{Decl, FnBody, TraitItem, TypeBody};
use ivy_syntax::expr::{Arg, Expr};
use ivy_syntax::pattern::collect_pattern_idents;
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{Ident, Spanned};
use std::collections::{HashMap, HashSet};

fn expr_refs(expr: &Expr, out: &mut HashSet<String>) {
    match expr {
        Expr::Lit(_) => {}
        Expr::Var(id) => {
            out.insert(id.name.clone());
        }
        Expr::Binary { left, right, .. } => {
            expr_refs(&left.node, out);
            expr_refs(&right.node, out);
        }
        Expr::Unary { operand, .. } => expr_refs(&operand.node, out),
        Expr::Let { value, .. } => expr_refs(&value.node, out),
        Expr::Assign { target, value } => {
            expr_refs(&target.node, out);
            expr_refs(&value.node, out);
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
        } => {
            expr_refs(&condition.node, out);
            expr_refs(&then_branch.node, out);
            expr_refs(&else_branch.node, out);
        }
        Expr::Match { scrutinee, arms } => {
            expr_refs(&scrutinee.node, out);
            for arm in arms {
                if let Some(guard) = &arm.guard {
                    expr_refs(&guard.node, out);
                }
                expr_refs(&arm.body.node, out);
            }
        }
        Expr::Lambda { body, .. } => expr_refs(&body.node, out),
        Expr::Call { callee, args } => {
            expr_refs(&callee.node, out);
            for arg in args {
                match arg {
                    Arg::Expr(arg) => expr_refs(&arg.node, out),
                    Arg::Hole(_) => {}
                }
            }
        }
        Expr::Pipe { input, stage } => {
            expr_refs(&input.node, out);
            expr_refs(&stage.node, out);
        }
        Expr::Field { object, .. } | Expr::Try { inner: object } => expr_refs(&object.node, out),
        Expr::Index { object, index } => {
            expr_refs(&object.node, out);
            expr_refs(&index.node, out);
        }
        Expr::Do { body } => {
            for stmt in body {
                expr_refs(&stmt.node, out);
            }
        }
        Expr::Tuple { elements } | Expr::List { elements } => {
            for el in elements {
                expr_refs(&el.node, out);
            }
        }
        Expr::Record { fields, .. } => {
            for f in fields {
                expr_refs(&f.value.node, out);
            }
        }
        Expr::RecordUpdate { base, updates } => {
            expr_refs(&base.node, out);
            for f in updates {
                expr_refs(&f.value.node, out);
            }
        }
        Expr::Paren { inner } => expr_refs(&inner.node, out),
    }
}

fn fn_body_refs(body: &FnBody, out: &mut HashSet<String>) {
    match body {
        FnBody::Expr(e) => expr_refs(&e.node, out),
        FnBody::Guarded(guarded) => {
            expr_refs(&guarded.guard.node, out);
            expr_refs(&guarded.body.node, out);
        }
    }
}

/// Group the value declarations at `value_idx` into strongly-connected components, returned dependency-first
pub fn order_value_bindings(decls: &[Spanned<Decl>], value_idx: &[usize]) -> Vec<Vec<usize>> {
    let mut node_decls: Vec<Vec<usize>> = Vec::new();
    let mut node_refs: Vec<HashSet<String>> = Vec::new();
    let mut name_to_node: HashMap<String, usize> = HashMap::new();
    let mut fn_node: HashMap<String, usize> = HashMap::new();

    for &i in value_idx {
        match &decls[i].node {
            Decl::Fn(fd) => {
                let nid = *fn_node.entry(fd.name.name.clone()).or_insert_with(|| {
                    node_decls.push(Vec::new());
                    node_refs.push(HashSet::new());
                    node_decls.len() - 1
                });
                node_decls[nid].push(i);
                name_to_node.insert(fd.name.name.clone(), nid);
                fn_body_refs(&fd.body, &mut node_refs[nid]);
            }
            Decl::Let { pattern, value, .. } => {
                let nid = node_decls.len();
                node_decls.push(vec![i]);
                let mut refs = HashSet::new();
                expr_refs(&value.node, &mut refs);
                node_refs.push(refs);
                let mut idents = Vec::new();
                collect_pattern_idents(&pattern.node, &mut idents);
                for ident in idents {
                    name_to_node.insert(ident.name.clone(), nid);
                }
            }
            // TODO(gtr): nothing depends on an impl here. a let that calls a trait method can run before a let the
            // method reads, until trait calls resolve to their impls
            Decl::Impl { methods, .. } => {
                node_decls.push(vec![i]);
                let mut refs = HashSet::new();
                for m in methods {
                    fn_body_refs(&m.node.body, &mut refs);
                }
                node_refs.push(refs);
            }
            Decl::Trait { items, .. } => {
                node_decls.push(vec![i]);
                let mut refs = HashSet::new();
                for item in items {
                    if let TraitItem::DefaultImpl(default) = item {
                        fn_body_refs(&default.body, &mut refs);
                    }
                }
                node_refs.push(refs);
            }
            _ => {}
        }
    }

    let n = node_decls.len();
    let adj: Vec<Vec<usize>> = node_refs
        .iter()
        .map(|refs| {
            let mut targets: Vec<usize> = refs.iter().filter_map(|name| name_to_node.get(name).copied()).collect();
            targets.sort_unstable();
            targets.dedup();
            targets
        })
        .collect();

    let sccs = tarjan_scc(n, &adj);
    sccs.into_iter()
        .map(|mut comp| {
            let mut indices: Vec<usize> = comp
                .drain(..)
                .flat_map(|node| node_decls[node].iter().copied())
                .collect();
            indices.sort_unstable();
            indices
        })
        .collect()
}

fn type_expr_refs<'a>(ty: &'a TypeExpr, out: &mut HashSet<&'a str>) {
    match ty {
        TypeExpr::Named(name) => {
            if name.module.is_none() {
                out.insert(&name.name.name);
            }
        }
        TypeExpr::Apply { base, args } => {
            if base.module.is_none() {
                out.insert(&base.name.name);
            }
            args.iter().for_each(|arg| type_expr_refs(&arg.node, out));
        }
        TypeExpr::Function { params, result } => {
            params.iter().for_each(|param| type_expr_refs(&param.node, out));
            type_expr_refs(&result.node, out);
        }
        TypeExpr::Tuple { elements } => elements.iter().for_each(|e| type_expr_refs(&e.node, out)),
        TypeExpr::List { element } => type_expr_refs(&element.node, out),
        TypeExpr::Var(_) | TypeExpr::Unit => {}
    }
}

pub type TypeDecl<'a> = (&'a Ident, &'a [Ident], &'a TypeBody);

pub fn order_type_decls(decls: &[Spanned<Decl>]) -> Result<Vec<TypeDecl<'_>>, Vec<&Ident>> {
    let types: Vec<TypeDecl> = decls
        .iter()
        .filter_map(|decl| match &decl.node {
            Decl::Type { name, params, body, .. } => Some((name, params.as_slice(), body)),
            _ => None,
        })
        .collect();
    let alias_node: HashMap<&str, usize> = types
        .iter()
        .enumerate()
        .filter(|(_, (_, _, body))| matches!(body, TypeBody::Alias(_)))
        .map(|(node, (name, _, _))| (name.name.as_str(), node))
        .collect();
    let adj: Vec<Vec<usize>> = types
        .iter()
        .map(|(_, _, body)| {
            let mut refs = HashSet::new();
            match body {
                TypeBody::Sum(variants) => variants
                    .iter()
                    .flat_map(|v| &v.fields)
                    .for_each(|field| type_expr_refs(&field.node, &mut refs)),
                TypeBody::Record(fields) => fields.iter().for_each(|f| type_expr_refs(&f.ty.node, &mut refs)),
                TypeBody::Alias(ty) => type_expr_refs(&ty.node, &mut refs),
            }
            let mut targets: Vec<usize> = refs.iter().filter_map(|name| alias_node.get(name).copied()).collect();
            targets.sort_unstable();
            targets
        })
        .collect();

    let mut order = Vec::with_capacity(types.len());
    for comp in tarjan_scc(types.len(), &adj) {
        if comp.len() > 1 || adj[comp[0]].contains(&comp[0]) {
            return Err(comp.into_iter().rev().map(|node| types[node].0).collect());
        }
        order.push(types[comp[0]]);
    }
    Ok(order)
}

/// Tarjan's SCC algorithm: https://en.wikipedia.org/wiki/Tarjan's_strongly_connected_components_algorithm
fn tarjan_scc(n: usize, adj: &[Vec<usize>]) -> Vec<Vec<usize>> {
    struct State<'a> {
        adj: &'a [Vec<usize>],
        index: Vec<Option<u32>>,
        low: Vec<u32>,
        on_stack: Vec<bool>,
        stack: Vec<usize>,
        next: u32,
        out: Vec<Vec<usize>>,
    }

    fn strongconnect(s: &mut State, v: usize) {
        s.index[v] = Some(s.next);
        s.low[v] = s.next;
        s.next += 1;
        s.stack.push(v);
        s.on_stack[v] = true;

        for &w in &s.adj[v] {
            match s.index[w] {
                None => {
                    strongconnect(s, w);
                    s.low[v] = s.low[v].min(s.low[w]);
                }
                Some(idx) if s.on_stack[w] => {
                    s.low[v] = s.low[v].min(idx);
                }
                Some(_) => {}
            }
        }

        if s.low[v] == s.index[v].unwrap() {
            let mut comp = Vec::new();
            loop {
                let w = s.stack.pop().unwrap();
                s.on_stack[w] = false;
                comp.push(w);
                if w == v {
                    break;
                }
            }
            s.out.push(comp);
        }
    }

    let mut state = State {
        adj,
        index: vec![None; n],
        low: vec![0; n],
        on_stack: vec![false; n],
        stack: Vec::new(),
        next: 0,
        out: Vec::new(),
    };
    for v in 0..n {
        if state.index[v].is_none() {
            strongconnect(&mut state, v);
        }
    }
    state.out
}
