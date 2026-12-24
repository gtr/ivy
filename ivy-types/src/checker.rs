use crate::env::{ModuleExports, TypeVarGen};
use crate::error::{Provider, TypeWarning};
use crate::evidence::Wanted;
use crate::infer::FieldObligation;
use crate::ir::{self, Evidence, WantedId};
use crate::registry::USER_MODULE;
use crate::subst::Subst;
use crate::types::TypeVar;
use crate::{DefId, ModuleId, TypeEnv, TypeRegistry};
use ivy_syntax::{Ident, Span};
use std::collections::{HashMap, HashSet};

/// What the checker knows while it works, grouped by how long it lasts. One checker lasts a whole REPL session; an input
/// that is rejected is undone by going back to a clone taken before it.
///
/// - `registry` holds every type, trait, impl and definition by ID, for the whole session
/// - `modules` holds the modules checked so far, for the whole session
/// - `scope` is about the module being checked. An imported module gets its own, and the importer's comes back after it
/// - `solver` holds what inference has worked out and what it still waits for, for the whole session: a `let mut` can get
///   its type from a later input
#[derive(Clone)]
pub struct TypeChecker {
    pub(crate) registry: TypeRegistry,
    pub(crate) modules: Modules,
    pub(crate) scope: Scope,
    pub(crate) solver: Solver,
}

impl TypeChecker {
    pub fn new() -> TypeChecker {
        TypeChecker {
            registry: TypeRegistry::new(),
            modules: Modules::default(),
            scope: Scope::new(USER_MODULE),
            solver: Solver::default(),
        }
    }

    pub fn checked(&self) -> Checked<'_> {
        Checked {
            registry: &self.registry,
            modules: &self.modules.checked,
            prelude: self.modules.prelude.as_ref(),
        }
    }

    pub fn prelude_module(&self) -> Option<ModuleId> {
        self.modules.prelude_module
    }

    pub fn warnings(&self) -> &[TypeWarning] {
        &self.scope.warnings
    }
}

impl Default for TypeChecker {
    fn default() -> Self {
        TypeChecker::new()
    }
}

#[derive(Clone, Copy)]
pub struct Checked<'a> {
    pub registry: &'a TypeRegistry,
    pub modules: &'a [ir::Module],
    pub prelude: Option<&'a TypeEnv>,
}

#[derive(Clone, Default)]
pub(crate) struct Modules {
    /// Imported modules start from this: a program's own definitions never reach them
    pub(crate) prelude: Option<TypeEnv>,
    /// Set before the prelude is checked, `prelude` after
    pub(crate) prelude_module: Option<ModuleId>,
    /// The modules whose imports are being followed; meeting one again is a cycle
    pub(crate) loading: HashSet<String>,
    /// Each module is checked once, so every importer sees the same type IDs
    pub(crate) exports: HashMap<String, ModuleExports>,
    /// Every module checked so far, the prelude first and each module after the ones it imports
    pub(crate) checked: Vec<ir::Module>,
}

#[derive(Clone)]
pub(crate) struct Scope {
    pub(crate) module: ModuleId,
    /// Persists across REPL inputs; re-entering a definition is an edit rather than shadowing
    pub(crate) names: ModuleNames,
    pub(crate) type_names: ModuleNames,
    pub(crate) warnings: Vec<TypeWarning>,
}

impl Scope {
    pub(crate) fn new(module: ModuleId) -> Scope {
        Scope {
            module,
            names: ModuleNames::default(),
            type_names: ModuleNames::default(),
            warnings: Vec::new(),
        }
    }
}

#[derive(Clone, Default)]
pub(crate) struct Solver {
    pub(crate) gen: TypeVarGen,
    pub(crate) subst: Subst,
    /// Uses still waiting for an impl. Each definition settles its own when it has been checked
    pub(crate) constraints: Vec<Wanted>,
    /// What each wanted impl was solved to, until the IR that wants it is zonked
    pub(crate) evidence: HashMap<WantedId, Evidence>,
    pub(crate) next_wanted: u32,
    /// The type variables each `let mut` left open for its first use to fix, with its name
    pub(crate) open_muts: Vec<(TypeVar, Ident)>,
    pub(crate) field_obligations: Vec<FieldObligation>,
    pub(crate) next_local: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum Definition {
    Value(DefId),
    Type,
    Constructor(String),
}

/// The unqualified names of the module being checked: those it defines and those the prelude or an import provides
#[derive(Debug, Clone, Default)]
pub(crate) struct ModuleNames {
    pub(crate) defined: HashMap<String, Definition>,
    pub(crate) provided: HashMap<String, Provider>,
}

impl ModuleNames {
    pub(crate) fn provided_by_prelude<'a>(names: impl Iterator<Item = &'a str>) -> ModuleNames {
        ModuleNames {
            defined: HashMap::new(),
            provided: names.map(|name| (name.to_string(), Provider::Prelude)).collect(),
        }
    }

    /// The warning, if `ident` shadows a name the prelude or an import provides
    pub(crate) fn define(&mut self, ident: &Ident, definition: Definition) -> Option<TypeWarning> {
        if self.defined.insert(ident.name.clone(), definition).is_some() {
            return None;
        }
        let provider = self.provided.get(&ident.name)?.clone();
        Some(TypeWarning::ShadowedName {
            name: ident.name.clone(),
            provider,
            span: ident.span,
        })
    }

    /// The import replaces this module's own definition, so defining the name again shadows it; re-importing the same
    /// name from the same module changes nothing, and taking it from a second module warns
    pub(crate) fn provide(&mut self, name: &str, module: &str, span: Span) -> Option<TypeWarning> {
        let provider = Provider::Module(module.to_string());
        let earlier = self.provided.insert(name.to_string(), provider.clone());
        if earlier.as_ref() == Some(&provider) {
            return None;
        }
        self.defined.remove(name);
        let Some(earlier @ Provider::Module(_)) = earlier else {
            return None;
        };
        Some(TypeWarning::ShadowedName {
            name: name.to_string(),
            provider: earlier,
            span,
        })
    }
}
