use std::collections::HashSet;
use std::env;
use std::fs;
use std::path::Path;
use std::process;

use rustyline::completion::{Completer, FilenameCompleter, Pair};
use rustyline::error::ReadlineError;
use rustyline::highlight::Highlighter;
use rustyline::hint::Hinter;
use rustyline::history::DefaultHistory;
use rustyline::validate::{ValidationContext, ValidationResult, Validator};
use rustyline::{
    Cmd, ConditionalEventHandler, Config, Context, Editor, Event, EventContext, EventHandler, Helper, KeyCode,
    KeyEvent, Modifiers, Movement, RepeatCount,
};

use ivy_eval::{Interpreter, Value};
use ivy_parse::token::TokenKind;
use ivy_parse::{ModuleLoader, ParseError};
use ivy_syntax::{collect_pattern_idents, Decl, Program};
use ivy_types::{Binding, MissingIn, TypeChecker, TypeEnv, TypeError};
use ivy_utils::Builtin;

use crate::diagnostics::{print_eval_error, print_parse_error, print_type_error, print_warnings, Sources};
use crate::driver::{file_dir, load_prelude, BLUE, GREEN, RESET};

#[derive(Clone, Copy)]
enum Command {
    Help,
    Quit,
    Load,
    Reload,
    Reset,
    Type,
    Env,
}

struct CommandInfo {
    command: Command,
    names: &'static [&'static str],
    argument: &'static str,
    help: &'static str,
}

const COMMANDS: &[CommandInfo] = &[
    CommandInfo {
        command: Command::Help,
        names: &[":help", ":h"],
        argument: "",
        help: "Show this help message",
    },
    CommandInfo {
        command: Command::Quit,
        names: &[":quit", ":q"],
        argument: "",
        help: "Exit the REPL",
    },
    CommandInfo {
        command: Command::Load,
        names: &[":load", ":l"],
        argument: "<file>",
        help: "Load a file into the session",
    },
    CommandInfo {
        command: Command::Reload,
        names: &[":reload", ":r!"],
        argument: "",
        help: "Reset, then reload the last loaded file",
    },
    CommandInfo {
        command: Command::Reset,
        names: &[":reset", ":r", ":clear"],
        argument: "",
        help: "Reset session state",
    },
    CommandInfo {
        command: Command::Type,
        names: &[":type", ":t"],
        argument: "<expr>",
        help: "Show the inferred type of an expression",
    },
    CommandInfo {
        command: Command::Env,
        names: &[":env"],
        argument: "",
        help: "Show all defined names and their types",
    },
];

impl Command {
    fn find(name: &str) -> Option<Command> {
        COMMANDS
            .iter()
            .find(|info| info.names.contains(&name))
            .map(|info| info.command)
    }
}

fn print_repl_help() {
    println!("Ivy REPL Commands:");
    println!();
    for info in COMMANDS {
        let mut usage = format!("{} {}", info.names[0], info.argument).trim_end().to_string();
        for alias in &info.names[1..] {
            usage.push_str(", ");
            usage.push_str(alias);
        }
        println!("  {usage:<24} {}", info.help);
    }
    println!();
    println!("Tab auto-completes commands, in-scope names, and :load paths. History");
    println!("persists in ~/.ivy_history. Multi-line input continues with `...>`.");
    println!("Lines between :{{ and :}} run as one input, for example: a function's clauses.");
}

fn first_function(program: &Program) -> Option<&str> {
    match &program.declarations.first()?.node {
        ivy_syntax::Decl::Fn(fn_decl) => Some(fn_decl.name.name.as_str()),
        _ => None,
    }
}

fn clause_group(program: &Program) -> Option<String> {
    let mut names = program.declarations.iter().map(|decl| match &decl.node {
        ivy_syntax::Decl::Fn(fn_decl) => Some(fn_decl.name.name.as_str()),
        _ => None,
    });
    let first = names.next()??;
    names.all(|name| name == Some(first)).then(|| first.to_string())
}

fn parse_input(input: &str) -> Result<(Program, String), ParseError> {
    match ivy_parse::parse(input) {
        Ok(program) => Ok((program, input.to_string())),
        Err(error) => {
            let source = format!("{input};");
            ivy_parse::parse(&source)
                .map(|program| (program, source))
                .map_err(|_| error)
        }
    }
}

fn is_unfinished(input: &str) -> bool {
    if input.trim_start().starts_with(':') {
        return false;
    }
    match parse_input(input) {
        Ok(_) => false,
        Err(error) => is_incomplete_input(input, &error),
    }
}

/// Check if input is incomplete (has unclosed delimiters or ends with continuation).
/// TODO(gtr): this can def be done better
fn is_incomplete_input(input: &str, error: &ParseError) -> bool {
    match error {
        ParseError::UnexpectedToken {
            found: TokenKind::Eof, ..
        } => true,
        ParseError::UnexpectedEof { .. } => true,
        ParseError::Unterminated { .. } => true,
        _ => {
            let mut paren_depth = 0i32;
            let mut bracket_depth = 0i32;
            let mut brace_depth = 0i32;
            let mut in_string = false;
            let mut prev_char = '\0';

            for ch in input.chars() {
                if in_string {
                    if ch == '"' && prev_char != '\\' {
                        in_string = false;
                    }
                } else {
                    match ch {
                        '"' => in_string = true,
                        '(' => paren_depth += 1,
                        ')' => paren_depth -= 1,
                        '[' => bracket_depth += 1,
                        ']' => bracket_depth -= 1,
                        '{' => brace_depth += 1,
                        '}' => brace_depth -= 1,
                        _ => {}
                    }
                }
                prev_char = ch;
            }

            paren_depth > 0 || bracket_depth > 0 || brace_depth > 0 || in_string
        }
    }
}

const PROMPT: &str = "ivy> ";
const CONTINUATION_PROMPT: &str = "...> ";
const _: () = assert!(PROMPT.len() == CONTINUATION_PROMPT.len());

fn print_greeting() {
    print!("{}", GREEN);
    println!(r"  _");
    println!(r" (_)_   ___   _");
    println!(r" | \ \ / / | | |");
    println!(r" | |\ V /| |_| |");
    println!(r" |_| \_/  \__, |");
    println!(r"          |___/ ");
    println!("{}", RESET);
    println!("Ivy - the friendly functional programming language");
    println!(
        "Type {}:help{} for commands, {}:q{} to quit\n",
        GREEN, RESET, GREEN, RESET
    );
}

enum Outcome {
    Ran,
    /// The error has been shown
    Failed,
    /// Nothing has been shown yet
    Rejected(Rejected),
}

struct Rejected {
    error: Box<TypeError>,
    input: String,
}

/// The clauses the last input left: a function it defined, which the next input may extend, or clauses held back,
/// defining nothing until they cover every case
struct Group {
    name: String,
    source: String,
    held: Option<Rejected>,
}

impl Group {
    /// Held clauses that end defined nothing: say what was missing
    fn end(self) {
        if let Some(Rejected { error, input }) = self.held {
            print_type_error(*error, &self.source, &input);
        }
    }
}

struct ReplState {
    interp: Interpreter,
    loader: ModuleLoader,
    type_checker: TypeChecker,
    type_env: TypeEnv,
    sources: Sources,
    inputs: u32,
}

impl ReplState {
    fn new(no_prelude: bool) -> Self {
        let mut state = ReplState {
            interp: Interpreter::new(),
            loader: ModuleLoader::new(ivy_utils::get_default_search_paths()),
            type_checker: TypeChecker::new(),
            type_env: TypeEnv::with_builtins(),
            sources: Sources::default(),
            inputs: 0,
        };
        if !no_prelude {
            state.sources.prelude = load_prelude(&mut state.type_checker, &mut state.type_env, &mut state.loader);
        }
        state
    }

    fn typecheck_and_evaluate(&mut self, program: &Program, source: &str, file: Option<&str>) -> Outcome {
        self.inputs += 1;
        let input = self.inputs;
        let name = file.map_or_else(|| format!("<repl:{input}>"), String::from);
        match ivy_types::check_program_with_env(program, &mut self.type_checker, &mut self.type_env, &mut self.loader) {
            Ok(module) => {
                print_warnings(&self.type_checker, source, &name);
                self.sources.add_input(input, &name, source);
                match self.interp.run(&self.type_checker, &module, input) {
                    Ok(value) => {
                        if !matches!(value, Value::Unit) {
                            println!("{:?}", value);
                        }
                        Outcome::Ran
                    }
                    Err(e) => {
                        print_eval_error(e, input, &self.sources, &self.type_checker, &self.loader);
                        Outcome::Failed
                    }
                }
            }
            Err(error) => Outcome::Rejected(Rejected {
                error: Box::new(error),
                input: name,
            }),
        }
    }

    fn show_rejected(&self, rejected: Rejected, source: &str) {
        print_warnings(&self.type_checker, source, &rejected.input);
        print_type_error(*rejected.error, source, &rejected.input);
    }

    fn load_file(&mut self, path: &str) {
        let source = match fs::read_to_string(path) {
            Ok(s) => s,
            Err(e) => {
                eprintln!("Error reading file '{}': {}", path, e);
                return;
            }
        };
        if let Some(dir) = file_dir(path) {
            self.loader.prepend_search_path(dir);
        }
        match ivy_parse::parse(&source) {
            Ok(program) => match self.typecheck_and_evaluate(&program, &source, Some(path)) {
                Outcome::Ran => {
                    let count = definition_names(&program).len();
                    let plural = if count == 1 { "" } else { "s" };
                    println!("Loaded {}{}{} ({} definition{})", GREEN, path, RESET, count, plural);
                }
                Outcome::Failed => {}
                Outcome::Rejected(rejected) => self.show_rejected(rejected, &source),
            },
            Err(e) => print_parse_error(e, &source, path),
        }
    }
}

fn definition_names(program: &Program) -> HashSet<String> {
    let mut names = HashSet::new();
    for decl in &program.declarations {
        match &decl.node {
            Decl::Fn(fn_decl) => {
                names.insert(fn_decl.name.name.clone());
            }
            Decl::Type { name, .. } | Decl::Trait { name, .. } => {
                names.insert(name.name.clone());
            }
            Decl::Let { pattern, .. } => {
                let mut idents = Vec::new();
                collect_pattern_idents(&pattern.node, &mut idents);
                names.extend(idents.into_iter().map(|ident| ident.name.clone()));
            }
            _ => {}
        }
    }
    names
}

fn completion_names(type_env: &TypeEnv) -> Vec<String> {
    let mut names: Vec<String> = type_env
        .binding_names()
        .filter(|n| !n.starts_with("__"))
        .map(str::to_string)
        .collect();
    names.extend(module_exports(type_env).map(|(name, _)| name));
    names
}

fn module_exports(type_env: &TypeEnv) -> impl Iterator<Item = (String, &Binding)> {
    type_env
        .modules()
        .filter(|(module, _)| type_env.binding(module).is_none())
        .flat_map(|(module, exports)| {
            exports
                .values
                .iter()
                .map(move |(export, binding)| (format!("{module}.{export}"), binding))
        })
}

fn scheme_string(scheme: &ivy_types::Scheme) -> String {
    let norm = scheme.normalize();
    let mut rendered = norm.ty.to_string();
    let bounds: Vec<String> = norm
        .constraints
        .iter()
        .filter(|c| c.type_args.iter().any(|t| !t.free_vars().is_empty()))
        .map(ToString::to_string)
        .collect();
    if !bounds.is_empty() {
        rendered.push_str(&format!(" where {}", bounds.join(", ")));
    }
    rendered
}

fn print_env(type_env: &TypeEnv) {
    let builtin_names: HashSet<&str> = Builtin::ALL
        .iter()
        .flat_map(|builtin| builtin.names())
        .copied()
        .collect();
    let mut rows: Vec<(String, String)> = type_env
        .binding_names()
        .filter(|name| !name.starts_with("__") && !builtin_names.contains(name))
        .filter_map(|name| Some((name.to_string(), scheme_string(type_env.get(name)?))))
        .collect();
    rows.extend(module_exports(type_env).map(|(name, binding)| (name, scheme_string(&binding.scheme))));
    rows.sort();

    if rows.is_empty() {
        println!("(no user-defined bindings)");
        return;
    }
    let width = rows.iter().map(|(name, _)| name.len()).max().unwrap_or(0);
    println!("Defined symbols:");
    for (name, ty) in rows {
        println!(
            "  {}{:<width$}{} :: {}{}{}",
            BLUE,
            name,
            RESET,
            GREEN,
            ty,
            RESET,
            width = width
        );
    }
}

pub(crate) fn repl(no_prelude: bool) {
    print_greeting();

    let config = Config::builder().indent_size(INDENT).build();
    let mut rl: Editor<IvyHelper, DefaultHistory> = match Editor::with_config(config) {
        Ok(rl) => rl,
        Err(e) => {
            eprintln!("Failed to initialize REPL: {}", e);
            process::exit(1);
        }
    };
    rl.set_helper(Some(IvyHelper::new()));
    rl.bind_sequence(
        KeyEvent(KeyCode::Enter, Modifiers::NONE),
        EventHandler::Conditional(Box::new(IndentOnEnter)),
    );
    rl.bind_sequence(
        KeyEvent(KeyCode::Backspace, Modifiers::NONE),
        EventHandler::Conditional(Box::new(DedentOnBackspace)),
    );

    let history_path = env::var_os("HOME").map(|home| Path::new(&home).join(".ivy_history"));
    if let Some(path) = &history_path {
        let _ = rl.load_history(path);
    }

    let mut state = ReplState::new(no_prelude);

    let mut input_buffer = String::new();
    let mut continuation = false;
    let mut block: Option<String> = None;
    let mut last_loaded: Option<String> = None;
    let mut clauses: Option<Group> = None;

    loop {
        if let Some(helper) = rl.helper_mut() {
            helper.set_names(completion_names(&state.type_env));
        }

        let prompt = if continuation || block.is_some() {
            format!("{GREEN}{CONTINUATION_PROMPT}{RESET}")
        } else {
            format!("{GREEN}{PROMPT}{RESET}")
        };

        match rl.readline(&prompt) {
            Ok(line) => {
                let trimmed = line.trim().to_string();
                let line = match (block.take(), trimmed.as_str()) {
                    (Some(lines), ":}") => lines,
                    (Some(mut lines), _) => {
                        lines.push_str(&line);
                        lines.push('\n');
                        block = Some(lines);
                        continue;
                    }
                    (None, ":{") if !continuation => {
                        block = Some(String::new());
                        continue;
                    }
                    (None, _) => line,
                };
                let line_trimmed = line.trim();

                if line_trimmed.is_empty() {
                    if continuation {
                        // Empty line in multi-line mode... try to parse what we have
                        input_buffer.push('\n');
                    }
                    continue;
                }

                if !continuation && line_trimmed.starts_with(':') {
                    let _ = rl.add_history_entry(line_trimmed);

                    let parts: Vec<&str> = line_trimmed.splitn(2, ' ').collect();
                    let cmd = parts[0];
                    let arg = parts.get(1).map(|s| s.trim());

                    match Command::find(cmd) {
                        Some(Command::Quit) => break,

                        Some(Command::Help) => {
                            print_repl_help();
                        }

                        Some(Command::Reset) => {
                            clauses = None;
                            state = ReplState::new(no_prelude);
                            println!("Session state reset.");
                        }

                        Some(Command::Load) => match arg {
                            Some(path) => {
                                if let Some(previous) = clauses.take() {
                                    previous.end();
                                }
                                last_loaded = Some(path.to_string());
                                state.load_file(path);
                            }
                            None => eprintln!("Usage: :load <file>"),
                        },

                        Some(Command::Reload) => match last_loaded.clone() {
                            Some(path) => {
                                if let Some(previous) = clauses.take() {
                                    previous.end();
                                }
                                state = ReplState::new(no_prelude);
                                state.load_file(&path);
                            }
                            None => eprintln!("Nothing to reload yet, use :load <file> first."),
                        },

                        Some(Command::Env) => print_env(&state.type_env),

                        Some(Command::Type) => {
                            if let Some(expr_str) = arg {
                                let parse_result =
                                    ivy_parse::parse(expr_str).or_else(|_| ivy_parse::parse(&format!("{};", expr_str)));

                                match parse_result {
                                    Ok(program) if !program.declarations.is_empty() => {
                                        let decl = &program.declarations[0];

                                        use ivy_syntax::Decl;
                                        let expr = match &decl.node {
                                            Decl::Let { value, .. } => Some(value),
                                            _ => None,
                                        };

                                        if let Some(expr) = expr {
                                            let base = state.type_checker.constraints.len();
                                            let result = state.type_checker.infer(expr, &state.type_env);
                                            // Take the constraints this inference introduced, even on failure, so
                                            // `:type` doesn't pollute session state
                                            let raw: Vec<ivy_types::TraitConstraint> = state
                                                .type_checker
                                                .constraints
                                                .drain(base..)
                                                .map(|wanted| wanted.constraint)
                                                .collect();
                                            match result {
                                                Ok(expr) => {
                                                    let final_ty = state.type_checker.finalize(&expr.ty);
                                                    let constraints = raw
                                                        .iter()
                                                        .map(|c| ivy_types::TraitConstraint {
                                                            trait_name: c.trait_name.clone(),
                                                            type_args: c
                                                                .type_args
                                                                .iter()
                                                                .map(|t| state.type_checker.subst.apply(t))
                                                                .collect(),
                                                        })
                                                        .collect();
                                                    let scheme = ivy_types::Scheme::poly_with_constraints(
                                                        vec![],
                                                        constraints,
                                                        final_ty,
                                                    );
                                                    println!(
                                                        "{}{}{} :: {}{}{}",
                                                        BLUE,
                                                        expr_str,
                                                        RESET,
                                                        GREEN,
                                                        scheme_string(&scheme),
                                                        RESET
                                                    );
                                                }
                                                Err(e) => {
                                                    print_type_error(e, expr_str, "<repl>");
                                                }
                                            }
                                        } else {
                                            eprintln!("Expected expression, not declaration");
                                        }
                                    }
                                    Err(e) => {
                                        print_parse_error(e, expr_str, "<repl>");
                                    }
                                    _ => {
                                        eprintln!("Failed to parse expression");
                                    }
                                }
                            } else {
                                eprintln!("Usage: :type <expr>");
                            }
                        }

                        None => {
                            eprintln!("Unknown command: {}. Type :help for available commands.", cmd);
                        }
                    }
                    continue;
                }

                if continuation {
                    input_buffer.push('\n');
                    input_buffer.push_str(&line);
                } else {
                    input_buffer = line.clone();
                }

                let _ = rl.add_history_entry(&input_buffer);
                let result = parse_input(&input_buffer);
                let source_for_errors = input_buffer.clone();

                match result {
                    Ok((program, source)) => {
                        continuation = false;
                        input_buffer.clear();

                        // An input that only adds clauses to the function the previous input defined extends it (as
                        // adjacent lines in a file would). held clauses are also extended by an input that starts
                        // with a clause of theirs and goes on to something else
                        let group = clause_group(&program);
                        let continues = |previous: &Group| match previous.held {
                            Some(_) => first_function(&program) == Some(previous.name.as_str()),
                            None => group.as_deref() == Some(previous.name.as_str()),
                        };
                        let extended = match clauses.take() {
                            Some(previous) if continues(&previous) => Some(previous),
                            Some(previous) => {
                                previous.end();
                                None
                            }
                            None => None,
                        };
                        let (program, source) = match &extended {
                            Some(previous) => {
                                let combined = format!("{}\n{source}", previous.source);
                                (ivy_parse::parse(&combined).unwrap_or(program), combined)
                            }
                            None => (program, source),
                        };
                        clauses = match (state.typecheck_and_evaluate(&program, &source, None), group) {
                            (Outcome::Ran, Some(name)) => Some(Group {
                                name,
                                source,
                                held: None,
                            }),
                            (Outcome::Ran, None) | (Outcome::Failed, _) => None,
                            (Outcome::Rejected(rejected), group) => match (&*rejected.error, group) {
                                (
                                    TypeError::NonExhaustive {
                                        position: MissingIn::Clauses { name: function },
                                        ..
                                    },
                                    Some(name),
                                ) if *function == name => {
                                    println!("{}: waiting for its other clauses", rejected.error);
                                    Some(Group {
                                        name,
                                        source,
                                        held: Some(rejected),
                                    })
                                }
                                (error, _) => {
                                    // A clause may name a function that is entered after it
                                    let block_hint = match error {
                                        TypeError::UndefinedVariable { .. } => {
                                            ". functions that call each other go in together, between :{ and :}"
                                        }
                                        _ => "",
                                    };
                                    state.show_rejected(rejected, &source);
                                    // Clauses already held stay: only what failed to extend them is dropped
                                    let kept = extended.filter(|previous| previous.held.is_some());
                                    if let Some(previous) = &kept {
                                        println!(
                                            "`{}` is still waiting for its other clauses{block_hint}",
                                            previous.name
                                        );
                                    }
                                    kept
                                }
                            },
                        };
                    }
                    Err(e) => {
                        if is_incomplete_input(&input_buffer, &e) {
                            continuation = true;
                        } else {
                            print_parse_error(e, &source_for_errors, "<repl>");
                            continuation = false;
                            input_buffer.clear();
                        }
                    }
                }
            }
            Err(ReadlineError::Interrupted) => {
                println!("^C");
                continuation = false;
                block = None;
                input_buffer.clear();
                continue;
            }
            Err(ReadlineError::Eof) => {
                break;
            }
            Err(e) => {
                eprintln!("Error: {}", e);
                break;
            }
        }
    }

    if let Some(path) = &history_path {
        let _ = rl.save_history(path);
    }
}

struct IvyHelper {
    names: Vec<String>,
    filename: FilenameCompleter,
}

impl IvyHelper {
    fn new() -> Self {
        Self {
            names: Vec::new(),
            filename: FilenameCompleter::new(),
        }
    }

    fn set_names(&mut self, mut names: Vec<String>) {
        names.sort();
        names.dedup();
        self.names = names;
    }
}

fn is_ident_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_' || c == '!' || c == '.'
}

impl Completer for IvyHelper {
    type Candidate = Pair;

    fn complete(&self, line: &str, pos: usize, ctx: &Context<'_>) -> rustyline::Result<(usize, Vec<Pair>)> {
        let prefix = &line[..pos];
        let trimmed = prefix.trim_start();

        if let Some((command, _)) = trimmed.split_once(' ') {
            if matches!(Command::find(command), Some(Command::Load)) {
                return self.filename.complete(line, pos, ctx);
            }
        }

        if trimmed.starts_with(':') && !trimmed.contains(' ') {
            let start = prefix.rfind(':').unwrap_or(0);
            let word = &prefix[start..];
            let candidates = COMMANDS
                .iter()
                .map(|info| info.names[0])
                .filter(|name| name.starts_with(word))
                .map(|name| Pair {
                    display: name.to_string(),
                    replacement: name.to_string(),
                })
                .collect();
            return Ok((start, candidates));
        }

        let start = prefix
            .char_indices()
            .rfind(|&(_, c)| !is_ident_char(c))
            .map_or(0, |(i, c)| i + c.len_utf8());
        let word = &prefix[start..];
        if word.is_empty() {
            return Ok((pos, Vec::new()));
        }
        let candidates = self
            .names
            .iter()
            .filter(|n| n.starts_with(word))
            .map(|n| Pair {
                display: n.clone(),
                replacement: n.clone(),
            })
            .collect();
        Ok((start, candidates))
    }
}

// rustyline requires these...
// TODO(gtr): maybe use rustyline's `derive` feature to genereate these

impl Hinter for IvyHelper {
    type Hint = String;
}

impl Highlighter for IvyHelper {}
impl Validator for IvyHelper {
    fn validate(&self, ctx: &mut ValidationContext) -> rustyline::Result<ValidationResult> {
        Ok(if is_unfinished(ctx.input()) {
            ValidationResult::Incomplete
        } else {
            ValidationResult::Valid(None)
        })
    }
}

impl Helper for IvyHelper {}

const INDENT: usize = 4;

const OPENING_WORDS: &[&str] = &["with", "then", "else", "in"];
const OPENING_SYMBOLS: &[&str] = &["=>", "=", "{", "(", "["];

fn last_line(text: &str) -> &str {
    &text[text.rfind('\n').map_or(0, |newline| newline + 1)..]
}

const BLOCK_KEYWORDS: &[&str] = &["match", "if", "do"];

fn next_indent(before: &str, prompt_width: usize) -> usize {
    let line = last_line(before);
    let offset = if before.contains('\n') { 0 } else { prompt_width };
    let indent = offset + line.len() - line.trim_start_matches(' ').len();
    let last_word = line.split_whitespace().last().unwrap_or_default();
    let opens = OPENING_WORDS.contains(&last_word) || OPENING_SYMBOLS.iter().any(|symbol| last_word.ends_with(symbol));
    if !opens {
        return indent;
    }
    match last_block_keyword(line) {
        Some(at) => offset + line[..at].chars().count(),
        None => indent + INDENT,
    }
}

fn last_block_keyword(line: &str) -> Option<usize> {
    let is_word = |at: usize, len: usize| {
        !line[..at].chars().next_back().is_some_and(is_ident_char)
            && !line[at + len..].chars().next().is_some_and(is_ident_char)
    };
    BLOCK_KEYWORDS
        .iter()
        .flat_map(|keyword| {
            line.match_indices(keyword)
                .filter(|&(at, _)| is_word(at, keyword.len()))
                .map(|(at, _)| at)
        })
        .max()
}

fn backspace_dedents(before_cursor: &str, after_cursor: &str) -> bool {
    let line = last_line(before_cursor);
    !line.is_empty() && line.bytes().all(|byte| byte == b' ') && !after_cursor.contains('\n')
}

struct IndentOnEnter;

impl ConditionalEventHandler for IndentOnEnter {
    fn handle(&self, _: &Event, _: RepeatCount, _: bool, ctx: &EventContext) -> Option<Cmd> {
        let before = &ctx.line()[..ctx.pos()];
        let indent = next_indent(before, PROMPT.len());
        is_unfinished(ctx.line()).then(|| Cmd::Insert(1, format!("\n{}", " ".repeat(indent))))
    }
}

struct DedentOnBackspace;

impl ConditionalEventHandler for DedentOnBackspace {
    fn handle(&self, _: &Event, _: RepeatCount, _: bool, ctx: &EventContext) -> Option<Cmd> {
        let (before, after) = ctx.line().split_at(ctx.pos());
        backspace_dedents(before, after).then_some(Cmd::Dedent(Movement::WholeLine))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use rustyline::history::DefaultHistory;

    #[test]
    fn test_complete_after_multibyte_char() {
        let mut helper = IvyHelper::new();
        helper.set_names(vec!["foo".to_string(), "foobar".to_string()]);
        let history = DefaultHistory::new();
        let ctx = Context::new(&history);
        let line = "→fo";
        let (start, pairs) = helper.complete(line, line.len(), &ctx).unwrap();
        assert_eq!(&line[start..], "fo");
        assert_eq!(pairs.len(), 2);
    }
}
