use crate::bindgroups::{order_type_decls, TypeDecl};
use crate::checker::{Definition, Scope};
use crate::registry::VariantInfo;
use crate::types::{Type, TypeVar};
use crate::{Scheme, Target, TypeChecker, TypeEnv, TypeError, TypeId, TypeResult};
use ivy_syntax::decl::{Decl, TypeBody, Variant};
use ivy_syntax::{Ident, Span, Spanned};
use std::collections::HashMap;

pub(crate) fn check_types(checker: &mut TypeChecker, env: &mut TypeEnv, decls: &[Spanned<Decl>]) -> TypeResult<()> {
    let type_decls = order_type_decls(decls).map_err(|cycle| TypeError::CyclicAlias {
        name: cycle[0].name.clone(),
        cycle: cycle.iter().chain(cycle.first()).map(|n| n.name.clone()).collect(),
        span: cycle[0].span,
    })?;
    let type_ids = declare_types(checker, &type_decls, env)?;
    if Some(checker.scope.module) == checker.modules.prelude_module {
        env.insert_builtins(&checker.registry);
    }
    for (&(name, params, body), id) in type_decls.iter().zip(type_ids) {
        if let TypeBody::Sum(variants) = body {
            check_constructor_names(&mut checker.scope, decls, name, variants, env)?;
        }
        define_type(checker, id, params, body, env)?;
    }
    Ok(())
}

/// Give each type this module declares an ID before any body is checked so that bodies can refer to types declared
/// after them; re-declaring a type of this module (in the REPL) edits it and keeps its ID
fn declare_types(checker: &mut TypeChecker, type_decls: &[TypeDecl], env: &mut TypeEnv) -> TypeResult<Vec<TypeId>> {
    let mut declared: HashMap<&str, Span> = HashMap::new();
    let mut ids = Vec::with_capacity(type_decls.len());
    for &(name, params, _) in type_decls {
        if let Some(earlier_span) = declared.insert(&name.name, name.span) {
            return Err(TypeError::DuplicateType {
                name: name.name.clone(),
                span: name.span,
                earlier_span,
            });
        }
        let id = match env.types.get(&name.name).copied() {
            Some(id) if checker.registry.type_def(id).module == checker.scope.module => {
                checker.registry.redeclare_type(id, params.len());
                id
            }
            _ => checker
                .registry
                .declare_type(&name.name, checker.scope.module, params.len()),
        };
        env.types.insert(name.name.clone(), id);
        let scope = &mut checker.scope;
        scope.warnings.extend(scope.type_names.define(name, Definition::Type));
        ids.push(id);
    }
    Ok(ids)
}

fn check_constructor_names(
    scope: &mut Scope,
    decls: &[Spanned<Decl>],
    type_name: &Ident,
    variants: &[Variant],
    env: &TypeEnv,
) -> TypeResult<()> {
    scope
        .names
        .defined
        .retain(|_, definition| !matches!(definition, Definition::Constructor(owner) if *owner == type_name.name));
    for (i, variant) in variants.iter().enumerate() {
        let ctor = &variant.name;
        if env.is_module(&ctor.name) {
            return Err(TypeError::ConstructorModuleClash {
                name: ctor.name.clone(),
                span: ctor.span,
            });
        }
        let earlier = match scope.names.defined.get(&ctor.name) {
            _ if variants[..i].iter().any(|v| v.name.name == ctor.name) => Some(type_name.name.clone()),
            Some(Definition::Constructor(owner)) if *owner != type_name.name => Some(owner.clone()),
            _ => None,
        };
        if let Some(earlier) = earlier {
            let earlier_span = decls.iter().find_map(|decl| match &decl.node {
                Decl::Type {
                    name,
                    body: TypeBody::Sum(earlier_variants),
                    ..
                } if name.name == earlier => earlier_variants
                    .iter()
                    .find(|v| v.name.name == ctor.name)
                    .map(|v| v.name.span),
                _ => None,
            });
            return Err(TypeError::DuplicateDefinition {
                name: ctor.name.clone(),
                type_name: earlier,
                span: ctor.span,
                earlier_span,
            });
        }
        let definition = Definition::Constructor(type_name.name.clone());
        scope.warnings.extend(scope.names.define(ctor, definition));
    }
    Ok(())
}

fn define_type(
    checker: &mut TypeChecker,
    id: TypeId,
    params: &[Ident],
    body: &TypeBody,
    env: &mut TypeEnv,
) -> TypeResult<()> {
    let type_params: Vec<TypeVar> = params.iter().map(|_| checker.fresh_var()).collect();
    let result_ty = Type::Named(
        checker.registry.type_ref(id),
        type_params.iter().map(|v| Type::Var(*v)).collect(),
    );

    let mut param_scope: HashMap<String, Type> = params
        .iter()
        .zip(type_params.iter())
        .map(|(p, &v)| (p.name.clone(), Type::Var(v)))
        .collect();

    match body {
        TypeBody::Sum(variants) => {
            let variant_infos: Vec<VariantInfo> = variants
                .iter()
                .map(|v| VariantInfo {
                    name: v.name.name.clone(),
                    arity: v.fields.len(),
                })
                .collect();
            let ctor_ids = checker.registry.define_sum(id, &variant_infos);
            for (variant, ctor_id) in variants.iter().zip(ctor_ids) {
                let mut field_tys = Vec::with_capacity(variant.fields.len());
                for field in &variant.fields {
                    field_tys.push(checker.type_expr_to_type_scoped(&field.node, env, Some(&mut param_scope))?);
                }
                // A constructor without fields is a value, not a function of no arguments
                let ctor_ty = if field_tys.is_empty() {
                    result_ty.clone()
                } else {
                    Type::fun(field_tys, result_ty.clone())
                };
                let scheme = if type_params.is_empty() {
                    Scheme::mono(ctor_ty)
                } else {
                    Scheme::poly(type_params.clone(), ctor_ty)
                };

                env.insert(variant.name.name.clone(), Target::Ctor(ctor_id), scheme);
                env.constructors.insert(variant.name.name.clone(), ctor_id);
            }
        }
        TypeBody::Record(fields) => {
            let mut field_types: Vec<(String, Type)> = Vec::with_capacity(fields.len());
            for f in fields {
                let field_ty = checker.type_expr_to_type_scoped(&f.ty.node, env, Some(&mut param_scope))?;
                field_types.push((f.name.name.clone(), field_ty));
            }
            checker.registry.define_record(id, type_params, &field_types);
        }
        TypeBody::Alias(ty) => {
            let body_ty = checker.type_expr_to_type_scoped(&ty.node, env, Some(&mut param_scope))?;
            checker.registry.define_alias(id, type_params, body_ty);
        }
    }
    Ok(())
}
