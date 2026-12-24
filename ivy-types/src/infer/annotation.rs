use super::{substitute_type, TypeChecker};
use crate::env::{ModuleExports, TypeEnv};
use crate::error::{Takes, TypeError, TypeResult};
use crate::registry::{TypeId, TypeKind};
use crate::suggest::did_you_mean;
use crate::types::Type;
use ivy_syntax::{types::TypeExpr, Ident, QualifiedName};
use std::collections::HashMap;

impl TypeChecker {
    /// A declared type applied to `args`, or to fresh type vars when none are written; an alias expands
    fn named_type(&mut self, id: TypeId, args: Vec<Type>, name: &QualifiedName) -> TypeResult<Type> {
        let def = self.registry.type_def(id);
        let args = if args.is_empty() {
            (0..def.params).map(|_| self.gen.fresh_type()).collect()
        } else if args.len() == def.params {
            args
        } else {
            return Err(TypeError::arity_mismatch(
                Takes::TypeArguments,
                &name.to_string(),
                def.params,
                args.len(),
                name.name.span,
            ));
        };
        Ok(match &def.kind {
            TypeKind::Alias(info) => substitute_type(&info.body, &info.params.iter().copied().zip(args).collect()),
            _ => Type::Named(self.registry.type_ref(id), args),
        })
    }

    pub(super) fn module_exports<'e>(module: &Ident, env: &'e TypeEnv) -> TypeResult<&'e ModuleExports> {
        env.get_module(&module.name)
            .ok_or_else(|| Self::unknown_module(module, env))
    }

    pub(super) fn unknown_module(module: &Ident, env: &TypeEnv) -> TypeError {
        let suggestion = did_you_mean(&module.name, env.modules.keys().map(String::as_str));
        TypeError::UndefinedModule {
            name: module.name.clone(),
            span: module.span,
            // TODO: inside module Geo, `Geo.Shape` lands here and suggests `import Geo;`, a circular import, until a
            // module can name itself
            help: match suggestion {
                Some(suggestion) => format!("did you mean `{suggestion}`?"),
                None => format!("add `import {};` to use its definitions", module.name),
            },
        }
    }

    pub(crate) fn resolve_type(name: &QualifiedName, env: &TypeEnv) -> TypeResult<TypeId> {
        let member = &name.name;
        let Some(module) = &name.module else {
            return env
                .types
                .get(&member.name)
                .copied()
                .ok_or_else(|| Self::unknown_type(member, env));
        };
        let exports = Self::module_exports(module, env)?;
        exports.types.get(&member.name).copied().ok_or_else(|| {
            let suggestion = did_you_mean(&member.name, exports.types.keys().map(String::as_str));
            TypeError::undefined_module_member(&module.name, &member.name, member.span, suggestion.as_deref())
        })
    }

    fn unknown_type(ident: &Ident, env: &TypeEnv) -> TypeError {
        let primitives = Type::PRIMITIVES.iter().map(|(name, _)| *name);
        let suggestion = did_you_mean(&ident.name, env.types.keys().map(String::as_str).chain(primitives));
        TypeError::undefined_type(&ident.name, ident.span, suggestion)
    }

    pub fn type_expr_to_type(&mut self, ty_expr: &TypeExpr, env: &TypeEnv) -> TypeResult<Type> {
        self.type_expr_to_type_scoped(ty_expr, env, None)
    }

    pub fn type_expr_to_type_scoped(
        &mut self,
        ty_expr: &TypeExpr,
        env: &TypeEnv,
        mut scope: Option<&mut HashMap<String, Type>>,
    ) -> TypeResult<Type> {
        Ok(match ty_expr {
            TypeExpr::Named(name @ QualifiedName { module: Some(_), .. }) => {
                self.named_type(Self::resolve_type(name, env)?, vec![], name)?
            }
            TypeExpr::Named(qualified @ QualifiedName { name: ident, .. }) => {
                let name = &ident.name;
                if let Some(primitive) = Type::primitive(name) {
                    primitive
                } else if let Some(ty) = scope.as_ref().and_then(|sc| sc.get(name)) {
                    ty.clone()
                } else if let Some(id) = env.types.get(name).copied() {
                    self.named_type(id, vec![], qualified)?
                } else if let (Some(sc), true) = (scope, Self::looks_like_type_var(name)) {
                    let fresh = self.gen.fresh_type();
                    sc.insert(name.clone(), fresh.clone());
                    fresh
                } else {
                    return Err(Self::unknown_type(ident, env));
                }
            }
            TypeExpr::Apply { base, args } => {
                let id = Self::resolve_type(base, env)?;
                let mut type_args = Vec::new();
                for a in args {
                    type_args.push(self.type_expr_to_type_scoped(&a.node, env, scope.as_deref_mut())?);
                }
                self.named_type(id, type_args, base)?
            }
            TypeExpr::Function { params, result } => {
                let mut param_tys = Vec::with_capacity(params.len());
                for param in params {
                    param_tys.push(self.type_expr_to_type_scoped(&param.node, env, scope.as_deref_mut())?);
                }
                let result_ty = self.type_expr_to_type_scoped(&result.node, env, scope.as_deref_mut())?;
                Type::fun(param_tys, result_ty)
            }
            TypeExpr::Tuple { elements } => {
                let mut tys = Vec::new();
                for e in elements {
                    tys.push(self.type_expr_to_type_scoped(&e.node, env, scope.as_deref_mut())?);
                }
                Type::Tuple(tys)
            }
            TypeExpr::List { element } => {
                Type::list(self.type_expr_to_type_scoped(&element.node, env, scope.as_deref_mut())?)
            }
            TypeExpr::Unit => Type::Unit,
            TypeExpr::Var(ident) => {
                // Lowercase type variable in annotation
                if let Some(ref mut sc) = scope {
                    if let Some(ty) = sc.get(&ident.name) {
                        ty.clone()
                    } else {
                        let fresh = self.gen.fresh_type();
                        sc.insert(ident.name.clone(), fresh.clone());
                        fresh
                    }
                } else {
                    self.gen.fresh_type()
                }
            }
        })
    }

    fn looks_like_type_var(name: &str) -> bool {
        name.len() <= 3 && name.chars().all(char::is_uppercase)
    }
}
