use crate::types::{TraitConstraint, Type, TypeVar};
use ivy_syntax::{hints, Span};
use miette::{Diagnostic, LabeledSpan};
use std::fmt;
use thiserror::Error;

pub type TypeResult<T> = Result<T, TypeError>;

pub type TypeErrorKind = TypeError;

#[derive(Error, Debug, Clone, Diagnostic)]
pub enum TypeWarning {
    #[error("unreachable pattern in `{name}`")]
    #[diagnostic(
        code(ivy::types::unreachable_pattern),
        severity(Warning),
        help("an earlier clause already matches every value this one covers. remove it or move the more specific clause above the catch-all")
    )]
    UnreachableClause {
        name: String,
        #[label(primary, "this clause can never match")]
        span: Span,
        #[label("already covered here")]
        covered_by: Option<Span>,
    },

    #[error("unreachable pattern in `match`")]
    #[diagnostic(
        code(ivy::types::unreachable_pattern),
        severity(Warning),
        help("the arms above already match every value this one does: it never runs")
    )]
    UnreachableArm {
        #[label(primary, "this arm can never match")]
        span: Span,
        #[label("already covered here")]
        covered_by: Option<Span>,
    },

    #[error("shadowed name: {name}")]
    #[diagnostic(code(ivy::types::shadowed_name), severity(Warning))]
    ShadowedName {
        name: String,
        provider: Provider,
        #[label("shadows {provider}'s {name}")]
        span: Span,
    },
}

/// The patterns that leave a case unmatched
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum MissingIn {
    Match,
    /// The clauses of the function or method `name`
    Clauses {
        name: String,
    },
    Let,
    Parameter,
}

/// What arms or clauses leave unmatched
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Missing {
    /// Nothing narrower than "any value" describes it: no arm or clause takes whatever the others don't
    Anything,
    Cases {
        shown: Vec<String>,
        rest: Rest,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rest {
    None,
    More,
}

/// Why the cases are missing: no pattern takes them, or the only ones that do have a guard, which can be false
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Cause {
    Patterns,
    Guards,
}

impl Missing {
    /// The cases one after another, each between two `quote`s; `_` for anything and `...` for more
    fn list(&self, quote: &str) -> String {
        match self {
            Missing::Anything => format!("{quote}_{quote}"),
            Missing::Cases { shown, rest } => {
                let mut cases: Vec<String> = shown.iter().map(|case| format!("{quote}{case}{quote}")).collect();
                if let Rest::More = rest {
                    cases.push("...".to_string());
                }
                cases.join(", ")
            }
        }
    }
}

impl MissingIn {
    fn message(&self, missing: &Missing, cause: Cause) -> String {
        match (self, missing, cause) {
            (MissingIn::Match, Missing::Anything, _) => "non-exhaustive patterns: some values match no arm".to_string(),
            (MissingIn::Match, Missing::Cases { shown: _, rest: _ }, _) => {
                format!("non-exhaustive patterns, missing: {}", missing.list(""))
            }
            (MissingIn::Clauses { name }, Missing::Anything, Cause::Guards) => {
                format!("`{name}` needs a last clause without a guard")
            }
            (MissingIn::Clauses { name }, Missing::Anything, Cause::Patterns) => {
                format!("`{name}` needs a clause that takes any value")
            }
            (MissingIn::Let, Missing::Anything, _) => "this `let` pattern doesn't fit every value".to_string(),
            (MissingIn::Let, Missing::Cases { shown: _, rest: _ }, _) => {
                format!(
                    "this `let` pattern doesn't fit every value: it has no case for {}",
                    missing.list("`")
                )
            }
            (MissingIn::Parameter, Missing::Anything, _) => {
                "this parameter's pattern doesn't fit every value".to_string()
            }
            (MissingIn::Parameter, Missing::Cases { shown: _, rest: _ }, _) => {
                format!(
                    "this parameter's pattern doesn't fit every value: it has no case for {}",
                    missing.list("`")
                )
            }
            (MissingIn::Clauses { name }, Missing::Cases { shown, rest }, _) => {
                let cases = match (shown.len(), rest) {
                    (1, Rest::None) => "a case",
                    _ => "cases",
                };
                format!("`{name}` is missing {cases} for {}", missing.list("`"))
            }
        }
    }

    fn label(&self, missing: &Missing) -> String {
        match (self, missing) {
            (MissingIn::Match, Missing::Anything) => "not every value of this is matched".to_string(),
            (MissingIn::Match, Missing::Cases { shown: _, rest: _ }) => {
                format!("this value can be {}", missing.list(""))
            }
            (MissingIn::Clauses { name: _ }, Missing::Anything) => "its clauses don't take every value".to_string(),
            (MissingIn::Let | MissingIn::Parameter, Missing::Anything) => "other values don't match this".to_string(),
            (MissingIn::Let | MissingIn::Parameter, Missing::Cases { shown: _, rest: _ }) => {
                format!("not matched by this: {}", missing.list("`"))
            }
            (MissingIn::Clauses { name: _ }, Missing::Cases { shown: _, rest: _ }) => {
                format!("no clause takes {}", missing.list("`"))
            }
        }
    }

    fn help(&self, missing: &Missing, cause: Cause) -> String {
        match (self, cause) {
            (MissingIn::Match, Cause::Patterns) => match missing {
                Missing::Anything => "end with an arm that takes anything: a name, or `_`".to_string(),
                Missing::Cases { shown: _, rest: _ } => {
                    format!("add arms for: {}, or use `_` to catch all", missing.list(""))
                }
            },
            (MissingIn::Match, Cause::Guards) => match missing {
                Missing::Anything => {
                    "a guard can be false, and then the next arm is tried: end with an arm that has no guard"
                        .to_string()
                }
                Missing::Cases { shown: _, rest: _ } => format!(
                    "add arms for: {}, or use `_` to catch all (an arm with a guard doesn't count)",
                    missing.list("")
                ),
            },
            (MissingIn::Let, _) => {
                "a `let` has one pattern, which has to fit whatever the value is. use `match` to say what happens for \
                 each case"
                    .to_string()
            }
            (MissingIn::Parameter, _) => {
                "a lambda has one clause, and its parameters have to fit whatever it is given. take the value whole \
                 and use `match` in the body"
                    .to_string()
            }
            (MissingIn::Clauses { name: _ }, Cause::Guards) => {
                "a guard can be false, and then the next clause is tried: end with a clause that has no guard"
                    .to_string()
            }
            (MissingIn::Clauses { name: _ }, Cause::Patterns) => match missing {
                Missing::Anything => "end with a clause whose patterns are names or `_`. if the values it would take \
                                      should never happen, say so: call `panic` there"
                    .to_string(),
                Missing::Cases { shown: _, rest: _ } => {
                    "add a clause for each. if a case should never happen, say so: end with a clause that calls `panic`"
                        .to_string()
                }
            },
        }
    }
}

/// Where a name a module uses without defining it comes from
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Provider {
    Prelude,
    Module(String),
}

impl fmt::Display for Provider {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Provider::Prelude => write!(f, "the prelude"),
            Provider::Module(module) => write!(f, "{module}"),
        }
    }
}

/// What an arity error counts
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Takes {
    CallArguments,
    PatternArguments,
    TypeArguments,
}

/// A second place an arity error points at
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArityNote {
    PipedLast(Span),
    PipedIntoHole(Span),
    /// The `)` of a call one argument short, where a hole would make it a function of that argument
    MissingOnlyArgument(Span),
    MissingLastArgument(Span),
}

impl fmt::Display for ArityNote {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ArityNote::PipedLast(_) => write!(f, "the pipe gives this as the last argument"),
            ArityNote::PipedIntoHole(_) => write!(f, "the pipe gives this in place of `_`"),
            ArityNote::MissingOnlyArgument(_) => write!(f, "for a function of the missing argument, write `_` here"),
            ArityNote::MissingLastArgument(_) => {
                write!(f, "for a function of the missing argument, write `, _` here")
            }
        }
    }
}

impl From<ArityNote> for miette::SourceSpan {
    fn from(note: ArityNote) -> Self {
        match note {
            ArityNote::PipedLast(span)
            | ArityNote::PipedIntoHole(span)
            | ArityNote::MissingOnlyArgument(span)
            | ArityNote::MissingLastArgument(span) => span.into(),
        }
    }
}

#[derive(Error, Debug, Clone, Diagnostic)]
pub enum TypeError {
    #[error("type mismatch: expected {expected}, found {found}")]
    #[diagnostic(code(ivy::types::mismatch))]
    Mismatch {
        expected: Type,
        found: Type,
        #[label(primary, "this has type {found}")]
        span: Span,
        #[label("expected {expected} because of this")]
        expected_span: Option<Span>,
        #[help]
        help: Option<String>,
    },

    #[error("infinite type: {var} occurs in {ty}")]
    #[diagnostic(code(ivy::types::infinite_type))]
    InfiniteType {
        var: TypeVar,
        ty: Type,
        #[label("infinite type")]
        span: Span,
    },

    #[error("undefined variable: {name}")]
    #[diagnostic(code(ivy::types::undefined_variable))]
    UndefinedVariable {
        name: String,
        #[label("'{name}' not found")]
        span: Span,
        #[help]
        help: Option<String>,
    },

    #[error("undefined type: {name}")]
    #[diagnostic(code(ivy::types::undefined_type))]
    UndefinedType {
        name: String,
        #[label("type '{name}' not found")]
        span: Span,
        #[help]
        help: Option<String>,
    },

    #[error("cyclic type alias: {name}")]
    #[diagnostic(code(ivy::types::cyclic_alias), help("alias cycle: {}", cycle.join(" -> ")))]
    CyclicAlias {
        name: String,
        cycle: Vec<String>,
        #[label("expands to itself")]
        span: Span,
    },

    #[error("cyclic definition: {}", cycle.join(" -> "))]
    #[diagnostic(code(ivy::types::cyclic_definition), help("{fix}"))]
    CyclicDefinition {
        /// Each name's definition uses the next name; the last is the first again
        cycle: Vec<String>,
        fix: CycleFix,
        span: Span,
        #[label(collection)]
        uses: Vec<LabeledSpan>,
    },

    #[error("undefined constructor: {name}")]
    #[diagnostic(code(ivy::types::undefined_constructor))]
    UndefinedConstructor {
        name: String,
        #[label("constructor '{name}' not found")]
        span: Span,
        #[help]
        help: Option<String>,
    },

    #[error("{}", arity_sentence(*takes, name, *expected, *found))]
    #[diagnostic(code(ivy::types::arity_mismatch))]
    ArityMismatch {
        takes: Takes,
        name: String,
        expected: usize,
        found: usize,
        #[label(primary, "expected {expected} args, got {found}")]
        span: Span,
        #[label("{}", note.map_or_else(String::new, |note| note.to_string()))]
        note: Option<ArityNote>,
    },

    #[error("these function types take different numbers of arguments: expected {expected}, found {found}")]
    #[diagnostic(code(ivy::types::parameter_count_mismatch))]
    ParameterCountMismatch {
        expected: Type,
        found: Type,
        expected_count: usize,
        found_count: usize,
        #[label(primary, "this has type {found}")]
        span: Span,
        #[label("expected {expected} because of this")]
        expected_span: Option<Span>,
        #[help]
        help: Option<String>,
    },

    #[error("the clauses of `{name}` take different numbers of parameters")]
    #[diagnostic(code(ivy::types::clause_arity_mismatch))]
    ClauseArityMismatch {
        name: String,
        expected: usize,
        found: usize,
        #[label(primary, "this clause takes {found} parameter{}", plural(*found))]
        span: Span,
        #[label("the first clause takes {expected}")]
        first_span: Span,
    },

    #[error(
        "`{method}` of trait `{trait_name}` takes {expected} parameter{}, but this clause takes {found}",
        plural(*expected)
    )]
    #[diagnostic(code(ivy::types::method_arity_mismatch))]
    MethodArityMismatch {
        trait_name: String,
        method: String,
        expected: usize,
        found: usize,
        #[label(primary, "this clause takes {found} parameter{}", plural(*found))]
        span: Span,
    },

    #[error("type {ty} is not callable")]
    #[diagnostic(
        code(ivy::types::not_callable),
        help("only functions can be called; values of type `{ty}` are not")
    )]
    NotCallable {
        ty: Type,
        #[label("cannot be called")]
        span: Span,
    },

    #[error("a call can have only one hole")]
    #[diagnostic(
        code(ivy::types::several_holes),
        help("write a lambda that names each argument: `fn (first, second) => combine(first, second)`")
    )]
    SeveralHoles {
        #[label(primary, "a second hole")]
        span: Span,
        #[label("the first hole")]
        first: Span,
    },

    #[error("type {ty} is not a record")]
    #[diagnostic(code(ivy::types::not_a_record))]
    NotARecord {
        ty: Type,
        #[label("not a record")]
        span: Span,
    },

    #[error("record {record} has no field {field}")]
    #[diagnostic(code(ivy::types::undefined_field))]
    UndefinedField {
        record: String,
        field: String,
        #[label("field '{field}' not found")]
        span: Span,
    },

    #[error("cannot infer the record type for field `.{field}`")]
    #[diagnostic(
        code(ivy::types::ambiguous_field),
        help(
            "say which record this is: annotate the parameter, as in `(p: Point)`, \
             or give the function a signature, as in `fn name :: Point -> Float;`"
        )
    )]
    AmbiguousField {
        field: String,
        #[label("the type of the value accessed here is unknown")]
        span: Span,
    },

    #[error("undefined module: {name}")]
    #[diagnostic(code(ivy::types::undefined_module))]
    UndefinedModule {
        name: String,
        #[label("no module '{name}' is imported")]
        span: Span,
        #[help]
        help: String,
    },

    #[error("`{name}` names both a constructor and an imported module")]
    #[diagnostic(
        code(ivy::types::constructor_module_clash),
        help("`{name}.` could then mean either one: rename the constructor, or import the module as another name")
    )]
    ConstructorModuleClash {
        name: String,
        #[label("'{name}' is already in use")]
        span: Span,
    },

    #[error("module {module} has no public `{member}`")]
    #[diagnostic(code(ivy::types::undefined_module_member))]
    UndefinedModuleMember {
        module: String,
        member: String,
        #[label("not exported by {module}")]
        span: Span,
        #[help]
        help: String,
    },

    #[error("assignment in condition")]
    #[diagnostic(code(ivy::types::assign_in_condition), help("to compare two values, use `==`"))]
    AssignInCondition {
        #[label("`=` here")]
        span: Span,
    },

    #[error("`?` (Result chaining) is not supported yet")]
    #[diagnostic(code(ivy::types::result_chaining_unsupported))]
    ResultChainingUnsupported {
        #[label("`?` here")]
        span: Span,
        #[help]
        help: Option<String>,
    },

    #[error("type {ty} cannot be indexed")]
    #[diagnostic(code(ivy::types::not_indexable))]
    NotIndexable {
        ty: Type,
        #[label("not indexable")]
        span: Span,
    },

    #[error("tuple {ty} has no element {index}")]
    #[diagnostic(code(ivy::types::tuple_index_out_of_range))]
    TupleIndexOutOfRange {
        ty: Type,
        index: i64,
        #[label("out of range")]
        span: Span,
    },

    #[error("a tuple index must be a number written out, such as `pair[0]`")]
    #[diagnostic(code(ivy::types::tuple_index_not_literal))]
    TupleIndexNotLiteral {
        #[label("not a number literal")]
        span: Span,
    },

    #[error("pattern doesn't match type {ty}")]
    #[diagnostic(code(ivy::types::pattern_mismatch))]
    PatternMismatch {
        ty: Type,
        #[label("can't match {ty}")]
        span: Span,
    },

    #[error("or-pattern alternatives must bind the same names")]
    #[diagnostic(
        code(ivy::types::or_pattern_binding_mismatch),
        help("each side of `pat1 | pat2` must bind the same set of identifiers")
    )]
    OrPatternBindingMismatch {
        #[label("alternatives bind different names")]
        span: Span,
    },

    #[error("a `match` needs at least one arm")]
    #[diagnostic(
        code(ivy::types::empty_match),
        help("add an arm for each case, or `| _ => ...` to match every value")
    )]
    EmptyMatch {
        #[label("no arm handles this value")]
        span: Span,
    },

    #[error("field `{field}` is matched twice")]
    #[diagnostic(
        code(ivy::types::duplicate_field_pattern),
        help("a record pattern names each field once; put both conditions in one pattern, or drop one")
    )]
    DuplicateFieldPattern {
        field: String,
        #[label(primary, "`{field}` is matched again here")]
        span: Span,
        #[label("first matched here")]
        earlier_span: Span,
    },

    #[error("{}", position.message(missing, *cause))]
    #[diagnostic(code(ivy::types::non_exhaustive), help("{}", position.help(missing, *cause)))]
    NonExhaustive {
        missing: Missing,
        position: MissingIn,
        cause: Cause,
        #[label("{}", position.label(missing))]
        span: Span,
    },

    #[error("duplicate definition: {name}")]
    #[diagnostic(code(ivy::types::duplicate_definition))]
    DuplicateDefinition {
        name: String,
        type_name: String,
        #[label(primary, "'{name}' already defined in type {type_name}")]
        span: Span,
        #[label("first defined here")]
        earlier_span: Option<Span>,
    },

    #[error("duplicate definition: {name}")]
    #[diagnostic(code(ivy::types::duplicate_definition))]
    DuplicateType {
        name: String,
        #[label(primary, "type '{name}' is already defined")]
        span: Span,
        #[label("first defined here")]
        earlier_span: Span,
    },

    #[error("duplicate definition: {name}")]
    #[diagnostic(
        code(ivy::types::duplicate_definition),
        help("{}", duplicate.help(name))
    )]
    DuplicateValue {
        name: String,
        duplicate: Duplicate,
        #[label(primary, "`{name}` is defined again here")]
        span: Span,
        #[label("first defined here")]
        earlier_span: Span,
    },

    #[error("type annotation {annotated} doesn't match inferred type {inferred}")]
    #[diagnostic(code(ivy::types::annotation_mismatch))]
    AnnotationMismatch {
        annotated: Type,
        inferred: Type,
        #[label("annotated as {annotated}, inferred {inferred}")]
        span: Span,
    },

    #[error("record `{record}` has {expected} field{}, but {found} {} provided", plural(*expected), was_were(*found))]
    #[diagnostic(code(ivy::types::record_field_count))]
    RecordFieldCount {
        record: String,
        expected: usize,
        found: usize,
        #[label("expected {expected} fields, got {found}")]
        span: Span,
    },

    #[error("missing field `{field}` in record {record}")]
    #[diagnostic(code(ivy::types::missing_field))]
    MissingField {
        record: String,
        field: String,
        #[label("missing field '{field}'")]
        span: Span,
    },

    #[error("module not found: {module}")]
    #[diagnostic(code(ivy::types::module_not_found))]
    ModuleNotFound {
        module: String,
        #[label("module '{module}' not found")]
        span: Span,
    },

    #[error("circular import detected: {module}")]
    #[diagnostic(code(ivy::types::circular_import), help("import cycle: {} -> {module}", cycle.join(" -> ")))]
    CircularImport {
        module: String,
        cycle: Vec<String>,
        #[label("circular import")]
        span: Span,
    },

    #[error("error reading module {module}: {error}")]
    #[diagnostic(code(ivy::types::module_io_error))]
    ModuleIOError {
        module: String,
        error: String,
        #[label("could not read module")]
        span: Span,
    },

    #[error("parse error in module {module}: {error}")]
    #[diagnostic(code(ivy::types::module_parse_error))]
    ModuleParseError {
        module: String,
        error: String,
        #[label("parse error in module")]
        span: Span,
    },

    #[error("type error in module {module}: {inner}")]
    #[diagnostic(code(ivy::types::module_type_error))]
    ModuleTypeError {
        module: String,
        file_path: String,
        module_source: String,
        inner: Box<TypeError>,
    },

    #[error("trait `{trait_name}` is not implemented for type `{ty}`")]
    #[diagnostic(
        code(ivy::types::no_impl_found),
        help("implement it, example: `impl {trait_name} for {} {{ ... }}`", ty.general_form())
    )]
    NoImplFound {
        trait_name: String,
        ty: Type,
        #[label("no `impl {trait_name} for {ty}` in scope")]
        span: Span,
    },

    #[error("looking for an impl of `{trait_name}` for `{ty}` went {limit} impls deep")]
    #[diagnostic(
        code(ivy::types::impl_search_too_deep),
        help("each impl's `where` asked for another impl. one of them most likely asks for itself")
    )]
    ImplSearchTooDeep {
        trait_name: String,
        ty: Type,
        limit: usize,
        #[label("this needs the impl")]
        span: Span,
    },

    #[error("the default `{method}` of `{trait_name}` uses `{needed}`, which `{trait_name}` doesn't require")]
    #[diagnostic(
        code(ivy::types::default_needs_another_trait),
        help("a trait can't require another trait yet; drop this default's body, keep its signature, and write `{method}` in each impl")
    )]
    DefaultNeedsAnotherTrait {
        trait_name: String,
        method: String,
        needed: String,
        #[label("this needs `{needed}`")]
        span: Span,
    },

    #[error("method `{method}` of trait `{trait_name}` never uses `{param}`")]
    #[diagnostic(
        code(ivy::types::trait_type_not_used),
        help("a call picks its impl by what `{param}` is there. give `{method}` a parameter or a result with `{param}` in its type")
    )]
    TraitTypeNotUsed {
        trait_name: String,
        method: String,
        param: String,
        #[label("no call could tell which impl it means")]
        span: Span,
    },

    #[error("{}", fix.problem(name))]
    #[diagnostic(code(ivy::types::let_needs_type), help("{}", fix.help(name)))]
    LetNeedsType {
        name: String,
        trait_name: String,
        fix: LetFix,
        #[label("more than one type fits")]
        span: Span,
        #[label("the type decides which `{trait_name}` impl runs here")]
        needed_by: Option<Span>,
    },

    #[error("{method} needs {what} to be {ty}")]
    #[diagnostic(code(ivy::types::method_narrows))]
    MethodNarrows {
        method: String,
        what: String,
        ty: String,
        #[help]
        help: String,
        #[label("in this clause")]
        span: Span,
    },

    #[error("this impl needs `{needed}`")]
    #[diagnostic(code(ivy::types::impl_needs_where), help("add `where {needed}` to the impl"))]
    ImplNeedsWhere {
        needed: String,
        #[label("this needs `{needed}`")]
        span: Span,
    },

    #[error("an impl of `{trait_name}` has to cover every `{general}`, not only `{head}`")]
    #[diagnostic(
        code(ivy::types::impl_head_too_specific),
        help("write `impl {trait_name} for {general}`. if its methods need a trait on `a`, add it after that, as in `where {trait_name}<a>`")
    )]
    ImplHeadTooSpecific {
        trait_name: String,
        head: Type,
        general: Type,
        problem: HeadProblem,
        #[label("{problem}")]
        span: Span,
    },

    #[error("conflicting impls of trait `{trait_name}` for `{head}`")]
    #[diagnostic(code(ivy::types::overlapping_impls))]
    OverlappingImpls {
        trait_name: String,
        head: Type,
        #[label(primary, "this impl overlaps with an earlier one")]
        span: Span,
        #[label("earlier impl is here")]
        existing_span: Span,
    },

    #[error("ambiguous type: can't tell which `{}` instance to use", constraint.trait_name)]
    #[diagnostic(
        code(ivy::types::ambiguous_constraint),
        help("annotate the type so it's concrete. example: `(expr : Int)` or `let x: [Int] = ...`")
    )]
    AmbiguousConstraint {
        constraint: TraitConstraint,
        #[label("the type here is unresolved so the `{}` instance is ambiguous", constraint.trait_name)]
        span: Span,
    },

    #[error("unknown trait: `{name}`")]
    #[diagnostic(code(ivy::types::unknown_trait))]
    UnknownTrait {
        name: String,
        #[label("trait `{name}` is not defined")]
        span: Span,
    },

    #[error("method `{method}` of trait `{trait_name}` has the wrong type: expected {expected}, found {found}")]
    #[diagnostic(code(ivy::types::method_signature_mismatch))]
    MethodSignatureMismatch {
        trait_name: String,
        method: String,
        expected: Type,
        found: Type,
        #[label("expected {expected}, got {found}")]
        span: Span,
    },

    #[error("trait `{trait_name}` has no method `{method}`")]
    #[diagnostic(code(ivy::types::unknown_method))]
    UnknownMethod {
        trait_name: String,
        method: String,
        #[label("not a method of `{trait_name}`")]
        span: Span,
    },

    #[error("impl of trait `{trait_name}` is missing method `{method}`")]
    #[diagnostic(code(ivy::types::missing_method))]
    MissingMethod {
        trait_name: String,
        method: String,
        #[label("`{method}` not provided and trait has no default")]
        span: Span,
    },

    #[error("multi-parameter typeclasses are not yet supported (trait `{name}` has {count} parameters)")]
    #[diagnostic(code(ivy::types::multi_param_trait_unsupported))]
    MultiParamTraitUnsupported {
        name: String,
        count: usize,
        #[label("expected exactly 1 type parameter, got {count}")]
        span: Span,
    },

    #[error("an impl of `{trait_name}` can't cover every type at once")]
    #[diagnostic(
        code(ivy::types::blanket_impl_unsupported),
        help("name the type the impl is for, as in `impl {trait_name} for Int` or `impl {trait_name} for Option<a>`")
    )]
    BlanketImplUnsupported {
        trait_name: String,
        #[label("this stands for any type")]
        span: Span,
    },
}

/// What a second definition of a name repeats
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Duplicate {
    /// A top-level name, with a `let` on at least one side
    Name,
    /// A function or method whose clauses were ended by something between them
    Clauses,
}

impl Duplicate {
    fn help(self, name: &str) -> String {
        match self {
            Duplicate::Name => format!("a name has one top-level definition. give this one a new name, or rebind `{name}` with a local `let` inside a `do`"),
            Duplicate::Clauses => format!("the clauses of `{name}` must be together, with nothing else between them. move this one up to the others, or give it a new name"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LetFix {
    Type,
    Lambda { params: usize },
    MutType,
}

impl LetFix {
    fn problem(self, name: &str) -> String {
        match self {
            LetFix::Type | LetFix::Lambda { params: _ } => {
                format!("`{name}` is computed once, and its value depends on a type nothing fixes")
            }
            LetFix::MutType => format!("`{name}` holds values of one type, and nothing says which"),
        }
    }

    fn help(self, name: &str) -> String {
        match self {
            LetFix::Type => format!("give it the type you mean, after the name: `let {name}: ...`"),
            LetFix::MutType => format!(
                "a `let mut` can't work for every type: an assignment has to fit every use. give it the type you \
                 mean, after the name: `let mut {name}: ...`"
            ),
            LetFix::Lambda { params } => {
                let params = match params {
                    1 => "argument".to_string(),
                    count => (1..=count)
                        .map(|i| format!("argument{i}"))
                        .collect::<Vec<_>>()
                        .join(", "),
                };
                format!(
                    "a `let` works for every type when its value is written as a lambda, which runs at each call. \
                     wrap the value in one, as in `let {name} = fn ({params}) => (...)({params});`, or give `{name}` \
                     a type"
                )
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum HeadProblem {
    /// An argument is a type of its own, like the `Int` in `Option<Int>`
    Fixed,
    /// An argument is a variable an earlier one already is
    Repeated,
    /// The type written there stands for another one, and that one doesn't fit
    Alias { name: String, ty: Type },
}

impl fmt::Display for HeadProblem {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            HeadProblem::Fixed => write!(f, "this has to be a type variable"),
            HeadProblem::Repeated => write!(f, "this variable is already used, and each one has to be different"),
            HeadProblem::Alias { name, ty } => write!(f, "`{name}` is an alias for `{ty}`"),
        }
    }
}

/// What takes a `let` out of a cycle of definitions
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum CycleFix {
    /// The value of `name` uses `name`, as if an earlier one existed
    LocalLet { name: String },
    /// The value of a pattern `let` uses a name the pattern binds
    LetPerName,
    /// Each `let` in the cycle is bound to a lambda
    DeclareFn { names: Vec<String> },
    /// The value of `name` depends on itself through other definitions
    DropUse { name: String },
}

impl fmt::Display for CycleFix {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            CycleFix::LocalLet { name } => write!(
                f,
                "a top-level `let` can't use its own value. give this one a new name, or rebind `{name}` with a local `let` inside a `do`"
            ),
            CycleFix::LetPerName => write!(
                f,
                "a pattern `let` defines its names all at once, from a value that can't use them. give each name its own `let`"
            ),
            CycleFix::DeclareFn { names } => write!(
                f,
                "only functions declared with `fn` can be recursive. declare `{}` with `fn` instead of `let`",
                names.join("` and `")
            ),
            CycleFix::DropUse { name } => write!(
                f,
                "the value of `{name}` would depend on itself. only functions declared with `fn` can use each other in a cycle: remove one of these uses"
            ),
        }
    }
}

impl TypeError {
    /// Get the primary span associated with this error (for callers that need it).
    pub fn span(&self) -> Span {
        match self {
            TypeError::Mismatch { span, .. }
            | TypeError::InfiniteType { span, .. }
            | TypeError::UndefinedVariable { span, .. }
            | TypeError::UndefinedType { span, .. }
            | TypeError::CyclicAlias { span, .. }
            | TypeError::CyclicDefinition { span, .. }
            | TypeError::UndefinedConstructor { span, .. }
            | TypeError::ArityMismatch { span, .. }
            | TypeError::ParameterCountMismatch { span, .. }
            | TypeError::ClauseArityMismatch { span, .. }
            | TypeError::MethodArityMismatch { span, .. }
            | TypeError::NotCallable { span, .. }
            | TypeError::SeveralHoles { span, .. }
            | TypeError::NotARecord { span, .. }
            | TypeError::UndefinedField { span, .. }
            | TypeError::AmbiguousField { span, .. }
            | TypeError::AssignInCondition { span }
            | TypeError::ResultChainingUnsupported { span, .. }
            | TypeError::UndefinedModule { span, .. }
            | TypeError::ConstructorModuleClash { span, .. }
            | TypeError::UndefinedModuleMember { span, .. }
            | TypeError::NotIndexable { span, .. }
            | TypeError::TupleIndexOutOfRange { span, .. }
            | TypeError::TupleIndexNotLiteral { span }
            | TypeError::PatternMismatch { span, .. }
            | TypeError::OrPatternBindingMismatch { span, .. }
            | TypeError::NonExhaustive { span, .. }
            | TypeError::EmptyMatch { span }
            | TypeError::DuplicateFieldPattern { span, .. }
            | TypeError::DuplicateDefinition { span, .. }
            | TypeError::DuplicateType { span, .. }
            | TypeError::DuplicateValue { span, .. }
            | TypeError::AnnotationMismatch { span, .. }
            | TypeError::RecordFieldCount { span, .. }
            | TypeError::MissingField { span, .. }
            | TypeError::ModuleNotFound { span, .. }
            | TypeError::CircularImport { span, .. }
            | TypeError::ModuleIOError { span, .. }
            | TypeError::ModuleParseError { span, .. }
            | TypeError::NoImplFound { span, .. }
            | TypeError::ImplSearchTooDeep { span, .. }
            | TypeError::DefaultNeedsAnotherTrait { span, .. }
            | TypeError::TraitTypeNotUsed { span, .. }
            | TypeError::LetNeedsType { span, .. }
            | TypeError::MethodNarrows { span, .. }
            | TypeError::ImplNeedsWhere { span, .. }
            | TypeError::ImplHeadTooSpecific { span, .. }
            | TypeError::OverlappingImpls { span, .. }
            | TypeError::AmbiguousConstraint { span, .. }
            | TypeError::UnknownTrait { span, .. }
            | TypeError::MethodSignatureMismatch { span, .. }
            | TypeError::UnknownMethod { span, .. }
            | TypeError::MissingMethod { span, .. }
            | TypeError::MultiParamTraitUnsupported { span, .. }
            | TypeError::BlanketImplUnsupported { span, .. } => *span,
            TypeError::ModuleTypeError { inner, .. } => inner.span(),
        }
    }

    pub fn no_impl_found(trait_name: &str, ty: Type, span: Span) -> TypeError {
        TypeError::NoImplFound {
            trait_name: trait_name.to_string(),
            ty,
            span,
        }
    }

    pub fn unknown_trait(name: &str, span: Span) -> TypeError {
        TypeError::UnknownTrait {
            name: name.to_string(),
            span,
        }
    }

    pub fn unknown_method(trait_name: &str, method: &str, span: Span) -> TypeError {
        TypeError::UnknownMethod {
            trait_name: trait_name.to_string(),
            method: method.to_string(),
            span,
        }
    }

    pub fn missing_method(trait_name: &str, method: &str, span: Span) -> TypeError {
        TypeError::MissingMethod {
            trait_name: trait_name.to_string(),
            method: method.to_string(),
            span,
        }
    }

    pub fn ambiguous_constraint(constraint: TraitConstraint, span: Span) -> TypeError {
        TypeError::AmbiguousConstraint { constraint, span }
    }

    pub fn method_signature_mismatch(
        trait_name: &str,
        method: &str,
        expected: Type,
        found: Type,
        span: Span,
    ) -> TypeError {
        TypeError::MethodSignatureMismatch {
            trait_name: trait_name.to_string(),
            method: method.to_string(),
            expected,
            found,
            span,
        }
    }

    pub fn multi_param_trait_unsupported(name: &str, count: usize, span: Span) -> TypeError {
        TypeError::MultiParamTraitUnsupported {
            name: name.to_string(),
            count,
            span,
        }
    }

    pub fn blanket_impl_unsupported(trait_name: &str, span: Span) -> TypeError {
        TypeError::BlanketImplUnsupported {
            trait_name: trait_name.to_string(),
            span,
        }
    }

    pub fn mismatch(expected: Type, found: Type, span: Span) -> TypeError {
        let (expected, found) = Type::qualify_clashes(expected, found);
        let [expected, found] = Type::normalize_together([expected, found]);
        let uncalled = match (&expected, &found) {
            (Type::Fun(params, result), value) | (value, Type::Fun(params, result)) => {
                params.is_empty() && **result == *value
            }
            _ => false,
        };
        TypeError::Mismatch {
            help: uncalled.then(|| hints::UNCALLED.to_string()),
            expected,
            found,
            span,
            expected_span: None,
        }
    }

    pub fn parameter_count_mismatch(
        (expected, expected_count): (Type, usize),
        (found, found_count): (Type, usize),
        span: Span,
    ) -> TypeError {
        let returns_function = |ty: &Type| matches!(ty, Type::Fun(_, result) if matches!(**result, Type::Fun(_, _)));
        let help = if returns_function(&expected) || returns_function(&found) {
            Some(hints::FUNCTION_RESULT)
        } else if expected_count.min(found_count) == 0 {
            Some(hints::NO_PARAMETERS)
        } else {
            None
        };
        let (expected, found) = Type::qualify_clashes(expected, found);
        let [expected, found] = Type::normalize_together([expected, found]);
        TypeError::ParameterCountMismatch {
            expected,
            found,
            expected_count,
            found_count,
            span,
            expected_span: None,
            help: help.map(str::to_string),
        }
    }

    pub fn infinite_type(var: TypeVar, ty: Type, span: Span) -> TypeError {
        let [Type::Var(var), ty] = Type::normalize_together([Type::Var(var), ty]) else {
            unreachable!("a variable stays a variable when renamed")
        };
        TypeError::InfiniteType { var, ty, span }
    }

    pub fn undefined_type(name: &str, span: Span, suggestion: Option<String>) -> TypeError {
        TypeError::UndefinedType {
            name: name.to_string(),
            span,
            help: suggestion.map(|s| format!("did you mean `{}`?", s)),
        }
    }

    pub fn undefined_module_member(module: &str, member: &str, span: Span, suggestion: Option<&str>) -> TypeError {
        TypeError::UndefinedModuleMember {
            module: module.to_string(),
            member: member.to_string(),
            span,
            help: hints::module_member(module, member, suggestion),
        }
    }

    pub fn undefined_variable(name: &str, span: Span, suggestion: Option<String>) -> TypeError {
        let help = Some(match (hints::foreign_name(name), suggestion) {
            (Some(help), _) => help.to_string(),
            (None, Some(s)) => format!("did you mean `{}`?", s),
            (None, None) => format!("is `{}` defined in scope? check imports and spelling", name),
        });
        TypeError::UndefinedVariable {
            name: name.to_string(),
            span,
            help,
        }
    }

    pub fn undefined_constructor(name: &str, span: Span, suggestion: Option<String>) -> TypeError {
        TypeError::UndefinedConstructor {
            name: name.to_string(),
            span,
            help: suggestion.map(|s| format!("did you mean `{}`?", s)),
        }
    }

    pub fn arity_mismatch(takes: Takes, name: &str, expected: usize, found: usize, span: Span) -> TypeError {
        TypeError::ArityMismatch {
            takes,
            name: name.to_string(),
            expected,
            found,
            span,
            note: None,
        }
    }

    pub fn not_callable(ty: &Type, span: Span) -> TypeError {
        TypeError::NotCallable {
            ty: ty.normalize(),
            span,
        }
    }

    pub fn not_a_record(ty: &Type, span: Span) -> TypeError {
        TypeError::NotARecord {
            ty: ty.normalize(),
            span,
        }
    }

    pub fn ambiguous_field(field: &str, span: Span) -> TypeError {
        TypeError::AmbiguousField {
            field: field.to_string(),
            span,
        }
    }

    pub fn undefined_field(record: &str, field: &str, span: Span) -> TypeError {
        TypeError::UndefinedField {
            record: record.to_string(),
            field: field.to_string(),
            span,
        }
    }

    pub fn pattern_mismatch(ty: &Type, span: Span) -> TypeError {
        TypeError::PatternMismatch {
            ty: ty.normalize(),
            span,
        }
    }

    pub fn not_indexable(ty: &Type, span: Span) -> TypeError {
        TypeError::NotIndexable {
            ty: ty.normalize(),
            span,
        }
    }

    pub fn tuple_index_out_of_range(ty: &Type, index: i64, span: Span) -> TypeError {
        TypeError::TupleIndexOutOfRange {
            ty: ty.normalize(),
            index,
            span,
        }
    }

    pub fn annotation_mismatch(annotated: Type, inferred: Type, span: Span) -> TypeError {
        let [annotated, inferred] = Type::normalize_together([annotated, inferred]);
        TypeError::AnnotationMismatch {
            annotated,
            inferred,
            span,
        }
    }

    pub fn record_field_count(record: &str, expected: usize, found: usize, span: Span) -> TypeError {
        TypeError::RecordFieldCount {
            record: record.to_string(),
            expected,
            found,
            span,
        }
    }

    pub fn missing_field(record: &str, field: &str, span: Span) -> TypeError {
        TypeError::MissingField {
            record: record.to_string(),
            field: field.to_string(),
            span,
        }
    }

    pub fn module_not_found(module: &str, span: Span) -> TypeError {
        TypeError::ModuleNotFound {
            module: module.to_string(),
            span,
        }
    }

    /// `uses` holds where each name of `cycle` uses the next
    pub fn cyclic_definition(cycle: Vec<String>, uses: &[Span], fix: CycleFix) -> TypeError {
        let labels = cycle.windows(2).zip(uses).enumerate().map(|(i, (names, &span))| {
            let label = match uses.len() {
                1 => format!("`{}` is used in its own definition", names[0]),
                _ => format!("`{}` uses `{}` here", names[0], names[1]),
            };
            match i {
                0 => LabeledSpan::new_primary_with_span(Some(label), span),
                _ => LabeledSpan::new_with_span(Some(label), span),
            }
        });
        TypeError::CyclicDefinition {
            uses: labels.collect(),
            span: uses[0],
            cycle,
            fix,
        }
    }

    pub fn circular_import(module: &str, cycle: Vec<String>, span: Span) -> TypeError {
        TypeError::CircularImport {
            module: module.to_string(),
            cycle,
            span,
        }
    }

    pub fn module_io_error(module: &str, error: &str, span: Span) -> TypeError {
        TypeError::ModuleIOError {
            module: module.to_string(),
            error: error.to_string(),
            span,
        }
    }

    pub fn module_parse_error(module: &str, error: &str, span: Span) -> TypeError {
        TypeError::ModuleParseError {
            module: module.to_string(),
            error: error.to_string(),
            span,
        }
    }

    pub fn module_type_error(module: &str, file_path: &str, module_source: &str, inner: TypeError) -> TypeError {
        TypeError::ModuleTypeError {
            module: module.to_string(),
            file_path: file_path.to_string(),
            module_source: module_source.to_string(),
            inner: Box::new(inner),
        }
    }
}

fn arity_sentence(takes: Takes, name: &str, expected: usize, found: usize) -> String {
    match takes {
        Takes::CallArguments => format!(
            "{name} takes {expected} argument{}, but this call gives it {found}",
            plural(expected)
        ),
        Takes::PatternArguments | Takes::TypeArguments => format!(
            "{name} expects {expected} argument{}, but {found} {} provided",
            plural(expected),
            was_were(found)
        ),
    }
}

fn plural(n: usize) -> &'static str {
    if n == 1 {
        ""
    } else {
        "s"
    }
}

fn was_were(n: usize) -> &'static str {
    if n == 1 {
        "was"
    } else {
        "were"
    }
}
