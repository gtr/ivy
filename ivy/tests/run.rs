//! Runs the `ivy` binary on each program and compares what it prints to its snapshot. For what the user sees: errors,
//! REPL sessions, whole programs. Anything else is a unit test
//!
//! `INSTA_UPDATE=always cargo test -p ivy --test run` rewrites the snapshots

use std::io::Write;
use std::path::Path;
use std::process::{Command, Stdio};
use std::{env, fs};

const DIRS: [&str; 2] = ["ivy/tests/run", "examples"];

fn strip_ansi(text: &[u8]) -> String {
    let text = String::from_utf8_lossy(text);
    let mut plain = String::with_capacity(text.len());
    let mut chars = text.chars();
    while let Some(c) = chars.next() {
        if c == '\x1b' {
            chars.by_ref().find(char::is_ascii_alphabetic);
        } else {
            plain.push(c);
        }
    }
    plain
}

fn check(name: &str) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let program = DIRS
        .iter()
        .flat_map(|dir| ["ivy", "repl"].map(|extension| format!("{dir}/{name}.{extension}")))
        .find(|program| root.join(program).exists())
        .unwrap_or_else(|| panic!("no program named {name}"));
    let source = fs::read_to_string(root.join(&program)).unwrap();
    let is_repl = program.ends_with(".repl");

    // the REPL saves its history under $HOME
    let home = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
    fs::create_dir_all(&home).unwrap();
    let mut command = Command::new(env!("CARGO_BIN_EXE_ivy"));
    command
        .current_dir(root)
        .env("NO_COLOR", "1")
        .env("HOME", &home)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped());
    if !is_repl {
        command.arg(&program);
    }
    let mut child = command.spawn().unwrap();
    let input = if is_repl { source.as_bytes() } else { &[] };
    child.stdin.take().unwrap().write_all(input).unwrap();
    let output = child.wait_with_output().unwrap();

    // an imported module's diagnostics name its file by absolute path
    let checkout = format!("{}/", fs::canonicalize(root).unwrap().display());
    let printed = format!(
        "{source}\n--- stdout\n{}--- stderr\n{}--- exit {}\n",
        strip_ansi(&output.stdout),
        strip_ansi(&output.stderr),
        output
            .status
            .code()
            .map_or_else(|| "by signal".to_string(), |code| code.to_string()),
    )
    .replace(&checkout, "");
    insta::assert_snapshot!(name, printed);
}

macro_rules! programs {
    ($($name:ident),* $(,)?) => {
        $(
            #[test]
            fn $name() {
                check(stringify!($name));
            }
        )*

        #[test]
        fn every_program_is_listed() {
            let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
            let mut found: Vec<String> = DIRS
                .iter()
                .flat_map(|dir| fs::read_dir(root.join(dir)).unwrap())
                .map(|entry| entry.unwrap().path())
                .filter(|path| match path.extension().and_then(|extension| extension.to_str()) {
                    Some("repl") => true,
                    Some("ivy") => !fs::read_to_string(path).unwrap().starts_with("module "),
                    _ => false,
                })
                .map(|path| path.file_stem().unwrap().to_string_lossy().into_owned())
                .collect();
            found.sort();
            assert_eq!(found, [$(stringify!($name)),*]);
        }
    };
}

#[rustfmt::skip]
programs![
    arity_error, arity_error_over_lines, arity_error_unnamed, branch_let_scope, calculator, clauses_and_recursion,
    clauses_apart, convert_module, conway, deep_recursion, derivative, destructuring_let, duplicate_definition,
    failed_import, failed_module, file_module, fixed_arity, guards_need_a_last_clause, held_clauses, hole_outside_call,
    huffman, impl_head_alias, impl_head_too_specific, impl_method_arity, json, let_cycle_of_three, let_mut_needs_type,
    let_needs_lambda, let_needs_type, let_uses_itself, list_module, local_names_hide_definitions, math_module,
    missing_clause, missing_record_case, module_alias_hidden, module_closure_error, module_function_error,
    module_run_error, panic, panic_session, parameter_count_error, pattern_let_uses_itself, pipe_arity_error, pipes,
    qualified_modules, recursive_lambda, redeclared_type, redefined_constraints, redefined_function, redefined_let,
    refutable_let, refutable_parameter, rejected_input, repl_session, robot, runtime_error, same_named_types,
    several_holes, string_module, todo, trait_dispatch, trait_type_anywhere, trait_type_not_used, type_command,
    type_error, unreachable_arm, unwrap_none,
];
