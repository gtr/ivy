use crate::error::{CycleFix, TypeError, TypeResult};
use ivy_syntax::decl::{Decl, FnBody, FnDecl, TraitItem, TypeBody};
use ivy_syntax::expr::{Arg, Expr};
use ivy_syntax::pattern::{collect_pattern_idents, Pattern};
use ivy_syntax::types::TypeExpr;
use ivy_syntax::{Ident, Spanned};
use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};
use std::iter;

/// Collect into `out`, in source order, the names `expr` uses that none of `locals` hides
fn expr_refs<'a>(expr: &'a Expr, locals: &mut Vec<&'a Ident>, out: &mut Vec<&'a Ident>) {
    let outer = locals.len();
    match expr {
        Expr::Lit(_) => {}
        Expr::Var(ident) => {
            if !locals.iter().any(|local| local.name == ident.name) {
                out.push(ident);
            }
        }
        Expr::Binary { left, op: _, right } => {
            expr_refs(&left.node, locals, out);
            expr_refs(&right.node, locals, out);
        }
        Expr::Unary { op: _, operand } => expr_refs(&operand.node, locals, out),
        // Only as a statement of a `do` does a `let` bind its names
        Expr::Let {
            is_mut: _,
            pattern: _,
            ty: _,
            value,
        } => expr_refs(&value.node, locals, out),
        Expr::Assign { target, value } => {
            expr_refs(&target.node, locals, out);
            expr_refs(&value.node, locals, out);
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
        } => {
            expr_refs(&condition.node, locals, out);
            expr_refs(&then_branch.node, locals, out);
            expr_refs(&else_branch.node, locals, out);
        }
        Expr::Match { scrutinee, arms } => {
            expr_refs(&scrutinee.node, locals, out);
            for arm in arms {
                collect_pattern_idents(&arm.pattern.node, locals);
                if let Some(guard) = &arm.guard {
                    expr_refs(&guard.node, locals, out);
                }
                expr_refs(&arm.body.node, locals, out);
                locals.truncate(outer);
            }
        }
        Expr::Lambda {
            params,
            return_ty: _,
            body,
        } => {
            for param in params {
                collect_pattern_idents(&param.pattern.node, locals);
            }
            expr_refs(&body.node, locals, out);
        }
        Expr::Call { callee, args } => {
            expr_refs(&callee.node, locals, out);
            for arg in args {
                match arg {
                    Arg::Expr(arg) => expr_refs(&arg.node, locals, out),
                    Arg::Hole(_) => {}
                }
            }
        }
        Expr::Pipe { input, stage } => {
            expr_refs(&input.node, locals, out);
            expr_refs(&stage.node, locals, out);
        }
        Expr::Field { object, field: _ } => expr_refs(&object.node, locals, out),
        Expr::Try { inner } | Expr::Paren { inner } => expr_refs(&inner.node, locals, out),
        Expr::Index { object, index } => {
            expr_refs(&object.node, locals, out);
            expr_refs(&index.node, locals, out);
        }
        Expr::Do { body } => {
            for stmt in body {
                expr_refs(&stmt.node, locals, out);
                if let Expr::Let {
                    is_mut: _,
                    pattern,
                    ty: _,
                    value: _,
                } = &stmt.node
                {
                    collect_pattern_idents(&pattern.node, locals);
                }
            }
        }
        Expr::Tuple { elements } | Expr::List { elements } => {
            for element in elements {
                expr_refs(&element.node, locals, out);
            }
        }
        Expr::Record { name: _, fields } => {
            for field in fields {
                expr_refs(&field.value.node, locals, out);
            }
        }
        Expr::RecordUpdate { base, updates } => {
            expr_refs(&base.node, locals, out);
            for update in updates {
                expr_refs(&update.value.node, locals, out);
            }
        }
    }
    locals.truncate(outer);
}

fn clause_refs<'a>(clause: &'a FnDecl, out: &mut Vec<&'a Ident>) {
    let mut locals = Vec::new();
    for param in &clause.params {
        collect_pattern_idents(&param.pattern.node, &mut locals);
    }
    match &clause.body {
        FnBody::Expr(body) => expr_refs(&body.node, &mut locals, out),
        FnBody::Guarded(guarded) => {
            expr_refs(&guarded.guard.node, &mut locals, out);
            expr_refs(&guarded.body.node, &mut locals, out);
        }
    }
}

/// Group the value declarations at `value_idx` into strongly-connected components, returned dependency-first. A
/// component of more than one definition holds only functions: a `let` in a cycle is an error
pub fn order_value_bindings(decls: &[Spanned<Decl>], value_idx: &[usize]) -> TypeResult<Vec<Vec<usize>>> {
    /// The shortest way from `start` back to itself through the nodes of `comp`
    fn shortest_cycle(start: usize, comp: &[usize], adj: &[Vec<usize>]) -> Option<Vec<usize>> {
        let mut reached_from: HashMap<usize, usize> = HashMap::new();
        let mut queue = VecDeque::from([start]);
        while let Some(node) = queue.pop_front() {
            for &next in &adj[node] {
                if next == start {
                    let mut cycle = vec![node];
                    cycle.extend(iter::successors(reached_from.get(&node), |&node| {
                        reached_from.get(node)
                    }));
                    cycle.reverse();
                    return Some(cycle);
                }
                if comp.contains(&next) && !reached_from.contains_key(&next) {
                    reached_from.insert(next, node);
                    queue.push_back(next);
                }
            }
        }
        None
    }

    fn is_lambda(mut value: &Expr) -> bool {
        while let Expr::Paren { inner } = value {
            value = &inner.node;
        }
        matches!(value, Expr::Lambda { .. })
    }

    let mut node_decls: Vec<Vec<usize>> = Vec::new();
    let mut node_refs: Vec<Vec<&Ident>> = Vec::new();
    let mut name_to_node: HashMap<&str, usize> = HashMap::new();
    let mut fn_node: HashMap<&str, usize> = HashMap::new();

    for &i in value_idx {
        match &decls[i].node {
            Decl::Fn(fn_decl) => {
                let nid = *fn_node.entry(&fn_decl.name.name).or_insert_with(|| {
                    node_decls.push(Vec::new());
                    node_refs.push(Vec::new());
                    node_decls.len() - 1
                });
                node_decls[nid].push(i);
                name_to_node.insert(&fn_decl.name.name, nid);
                clause_refs(fn_decl, &mut node_refs[nid]);
            }
            Decl::Let {
                is_pub: _,
                is_mut: _,
                pattern,
                ty: _,
                value,
            } => {
                let nid = node_decls.len();
                node_decls.push(vec![i]);
                let mut refs = Vec::new();
                expr_refs(&value.node, &mut Vec::new(), &mut refs);
                node_refs.push(refs);
                let mut idents = Vec::new();
                collect_pattern_idents(&pattern.node, &mut idents);
                for ident in idents {
                    name_to_node.insert(&ident.name, nid);
                }
            }
            // TODO(gtr): nothing depends on an impl here. a let that calls a trait method can run before a let the
            // method reads. the checked ir names the impl each call runs, and the run order should come from there
            Decl::Impl {
                trait_name: _,
                for_type: _,
                where_clause: _,
                methods,
                span: _,
            } => {
                node_decls.push(vec![i]);
                let mut refs = Vec::new();
                for method in methods {
                    clause_refs(&method.node, &mut refs);
                }
                node_refs.push(refs);
            }
            Decl::Trait {
                is_pub: _,
                name: _,
                params: _,
                items,
                span: _,
            } => {
                node_decls.push(vec![i]);
                let mut refs = Vec::new();
                for item in items {
                    if let TraitItem::DefaultImpl(default) = item {
                        clause_refs(default, &mut refs);
                    }
                }
                node_refs.push(refs);
            }
            Decl::Module { name: _ }
            | Decl::Import { path: _, kind: _ }
            | Decl::Type {
                is_pub: _,
                name: _,
                params: _,
                body: _,
            }
            | Decl::TypeSig {
                is_pub: _,
                name: _,
                ty: _,
                span: _,
            }
            | Decl::Measure { is_pub: _, name: _ } => {}
        }
    }

    // For each node, the nodes it uses and the first name in it that leads there
    let uses: Vec<BTreeMap<usize, &Ident>> = node_refs
        .iter()
        .map(|refs| {
            let mut uses = BTreeMap::new();
            for &ident in refs {
                if let Some(&node) = name_to_node.get(ident.name.as_str()) {
                    uses.entry(node).or_insert(ident);
                }
            }
            uses
        })
        .collect();
    let adj: Vec<Vec<usize>> = uses.iter().map(|uses| uses.keys().copied().collect()).collect();

    let sccs = tarjan_scc(node_decls.len(), &adj);
    let let_at = |node: usize| match &decls[node_decls[node][0]].node {
        Decl::Let { pattern, value, .. } => Some((&pattern.node, &value.node)),
        _ => None,
    };
    for comp in &sccs {
        let first_let = comp.iter().copied().filter(|&node| let_at(node).is_some()).min();
        let Some(nodes) = first_let.and_then(|start| shortest_cycle(start, comp, &adj)) else {
            continue;
        };
        let next_nodes = nodes.iter().cycle().skip(1);
        let idents: Vec<&Ident> = nodes
            .iter()
            .zip(next_nodes)
            .map(|(&node, next)| uses[node][next])
            .collect();
        // A pattern `let` goes by the name that leads to it
        let names = || idents.iter().cycle().skip(idents.len() - 1).map(|ident| &ident.name);
        let lets = || {
            nodes
                .iter()
                .zip(names())
                .filter_map(|(&node, name)| let_at(node).map(|(pattern, value)| (name, pattern, value)))
        };
        let fix = match lets().find(|(_, _, value)| !is_lambda(value)) {
            None => CycleFix::DeclareFn {
                names: lets().map(|(name, _, _)| name.clone()).collect(),
            },
            Some((name, Pattern::Var(_), _)) if nodes.len() == 1 => CycleFix::LocalLet { name: name.clone() },
            Some(_) if nodes.len() == 1 => CycleFix::LetPerName,
            Some((name, _, _)) => CycleFix::DropUse { name: name.clone() },
        };
        return Err(TypeError::cyclic_definition(
            names().take(nodes.len() + 1).cloned().collect(),
            &idents.iter().map(|ident| ident.span).collect::<Vec<_>>(),
            fix,
        ));
    }

    Ok(sccs
        .into_iter()
        .map(|mut comp| {
            let mut indices: Vec<usize> = comp
                .drain(..)
                .flat_map(|node| node_decls[node].iter().copied())
                .collect();
            indices.sort_unstable();
            indices
        })
        .collect())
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

#[cfg(test)]
mod tests {
    use super::order_value_bindings;
    use crate::TypeError;

    fn groups(code: &str) -> Result<Vec<Vec<usize>>, TypeError> {
        let decls = ivy_parse::parse(code).expect("parse failed").declarations;
        let all: Vec<usize> = (0..decls.len()).collect();
        order_value_bindings(&decls, &all)
    }

    #[test]
    fn a_local_binder_hides_a_definition_where_it_reaches() {
        let hidden = [
            "fn (size) => size",
            "fn ((size, _), [_, ..rest]) => size",
            "fn (other) => fn (size) => size + other",
            "do { let size = 3; size + 1 }",
            "do { let (size, other) = (1, 2); do { let third = size; third } }",
            "let size = 3 in size + 1",
            "match 3 with | size if size > 2 => size | _ => 0 end",
            "match [3] with | [size, ..rest] => size | _ => 0 end",
            "match Some(3) with | Some(size) => size | None => 0 end",
            "match (1, 2) with | (size, 1) | (1, size) => size | _ => 0 end",
            "match point with | Point { size, y = 1 } => size | _ => 0 end",
            "match point with | Point { x = size } => size end",
            "[1, 2] |> map(fn (size) => size, _)",
            "other.size",
            "Point { size = 1 }",
            "{ point | size = 1 }",
        ];
        for value in hidden {
            let code = format!("let size = {value};");
            assert!(groups(&code).is_ok(), "{code}");
        }

        // The last `size` of each is the definition's own name
        let used = [
            "fn (other) => size",
            "fn (Point { size = other }) => size",
            "(fn (size) => size)(size)",
            "do { let size = size; 1 }",
            "do { let other = 1; size }",
            "(do { let size = 1; size }) + size",
            "do { if True then do { let size = 1; size } else 2; size }",
            "do { (let size = 1); size }",
            "(match 3 with | size => size end) + size",
            "match size with | other => other end",
            "match 3 with | size if size > 2 => size | _ => size end",
            "match 3 with | other if other > size => 1 | _ => 0 end",
            "1 + size",
            "-size",
            "if size then 1 else 2",
            "if True then size else 2",
            "if True then 1 else size",
            "size(1)",
            "max(1, size)",
            "max(size, _)",
            "size |> max(1)",
            "1 |> size",
            "1 |> max(size, _)",
            "size.width",
            "size[0]",
            "[1, 2][size]",
            "size?",
            "(1, size)",
            "[1, size]",
            "Point { x = size }",
            "{ size | x = 1 }",
            "{ point | x = size }",
            "do { other = size; 1 }",
            "do { size = 1; 1 }",
            "(size)",
        ];
        for value in used {
            let code = format!("let size = {value};");
            let Err(TypeError::CyclicDefinition { cycle, span, .. }) = groups(&code) else {
                panic!("{code}");
            };
            assert_eq!(cycle, ["size", "size"], "{code}");
            assert_eq!(span.start, code.rfind("size").unwrap(), "{code}");
        }
    }

    #[test]
    fn a_parameter_hides_a_definition_in_its_own_clause_only() {
        let together = vec![vec![0, 1]];
        let apart = vec![vec![1], vec![0]];
        let cases = [
            ("fn pick(both) => both;", &apart),
            ("fn pick(both) if both > 1 => 2;", &apart),
            ("fn pick(Some((both, _))) => both;", &apart),
            ("fn pick(other) => both;", &together),
            ("fn pick(other) if both > 1 => 2;", &together),
        ];
        for (pick, expected) in cases {
            let code = format!("fn both(value) => pick(value); {pick}");
            assert_eq!(&groups(&code).unwrap(), expected, "{code}");
        }
        let two_clauses = "fn both(value) => pick(value); fn pick(both) if both > 1 => both; fn pick(other) => both;";
        assert_eq!(groups(two_clauses).unwrap(), [[0, 1, 2]]);
    }
}
