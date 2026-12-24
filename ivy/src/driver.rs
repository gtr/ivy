use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process;

use crate::diagnostics::{print_eval_error, print_parse_error, print_type_error, print_warnings, SourceFile, Sources};
use ivy_eval::Interpreter;
use ivy_syntax::hints;

pub(crate) const GREEN: &str = "\x1b[32m";
pub(crate) const BLUE: &str = "\x1b[36m";
pub(crate) const RESET: &str = "\x1b[0m";

const PRELUDE_FILE: &str = "lib/prelude.ivy";

fn check_file(path: &str, source: &str, no_prelude: bool) {
    match ivy_parse::parse(source) {
        Ok(program) => {
            let search_paths = build_search_paths(path);
            let mut loader = ivy_parse::ModuleLoader::new(search_paths);
            let mut type_checker = ivy_types::TypeChecker::new();
            let mut type_env = ivy_types::TypeEnv::with_builtins();
            if !no_prelude {
                load_prelude(&mut type_checker, &mut type_env, &mut loader);
            }

            match ivy_types::check_program_with_env(&program, &mut type_checker, &mut type_env, &mut loader) {
                Ok(_) => {
                    print_warnings(&type_checker, source, path);
                    println!("{}OK{}: {} type checks successfully", GREEN, RESET, path);
                }
                Err(e) => {
                    print_warnings(&type_checker, source, path);
                    print_type_error(e, source, path);
                    process::exit(1);
                }
            }
        }
        Err(e) => {
            print_parse_error(e, source, path);
            process::exit(1);
        }
    }
}

pub(crate) fn run_file(path: &str, show_tree: bool, type_check: bool, no_prelude: bool) {
    let source = match fs::read_to_string(path) {
        Ok(s) => s,
        Err(e) => {
            eprintln!("Error reading file '{}': {}", path, e);
            process::exit(1);
        }
    };

    if type_check {
        check_file(path, &source, no_prelude);
        return;
    }

    match ivy_parse::parse(&source) {
        Ok(program) => {
            if show_tree {
                println!("{:#?}", program);
            } else {
                let search_paths = build_search_paths(path);
                let mut loader = ivy_parse::ModuleLoader::new(search_paths);
                let mut type_checker = ivy_types::TypeChecker::new();
                let mut type_env = ivy_types::TypeEnv::with_builtins();
                let mut sources = Sources::default();
                if !no_prelude {
                    sources.prelude = load_prelude(&mut type_checker, &mut type_env, &mut loader);
                }

                match ivy_types::check_program_with_env(&program, &mut type_checker, &mut type_env, &mut loader) {
                    Ok(module) => {
                        print_warnings(&type_checker, &source, path);
                        let input = 0;
                        sources.add_input(input, path, &source);
                        match Interpreter::new().run(type_checker.checked(), &module, input) {
                            Ok(_) => {}
                            Err(e) => {
                                print_eval_error(e, input, &sources, &type_checker, &loader);
                                process::exit(1);
                            }
                        }
                    }
                    Err(e) => {
                        print_warnings(&type_checker, &source, path);
                        print_type_error(e, &source, path);
                        process::exit(1);
                    }
                }
            }
        }
        Err(e) => {
            print_parse_error(e, &source, path);
            process::exit(1);
        }
    }
}

pub(crate) fn format_files(args: &[String]) {
    let write = args.iter().any(|arg| arg == "--write");
    let paths: Vec<_> = args.iter().filter(|arg| *arg != "--write").collect();
    if paths.is_empty() {
        eprintln!("Usage: ivy fmt [--write] <file>...");
        process::exit(1);
    }
    let mut failed = false;
    for path in paths {
        let source = match fs::read_to_string(path) {
            Ok(source) => source,
            Err(e) => {
                eprintln!("Error reading file '{}': {}", path, e);
                failed = true;
                continue;
            }
        };
        match ivy_parse::format(&source) {
            Ok(formatted) if write => {
                if let Err(e) = fs::write(path, formatted) {
                    eprintln!("Error writing file '{}': {}", path, e);
                    failed = true;
                }
            }
            Ok(formatted) => print!("{formatted}"),
            Err(e) => {
                print_parse_error(e, &source, path);
                failed = true;
            }
        }
    }
    if failed {
        process::exit(1);
    }
}

/// Build search paths for a file, prepending its parent directory.
fn build_search_paths(path: &str) -> Vec<PathBuf> {
    let mut search_paths = ivy_utils::get_default_search_paths();
    if let Some(dir) = file_dir(path) {
        search_paths.insert(0, dir);
    }
    search_paths
}

pub(crate) fn file_dir(path: &str) -> Option<PathBuf> {
    fs::canonicalize(Path::new(path).parent()?).ok()
}

/// Check the prelude; the interpreter runs it from the checker's modules. Returns its file name and text
pub(crate) fn load_prelude(
    type_checker: &mut ivy_types::TypeChecker,
    type_env: &mut ivy_types::TypeEnv,
    loader: &mut ivy_parse::ModuleLoader,
) -> Option<SourceFile> {
    let prelude_paths = [
        env::current_dir().ok().map(|d| d.join(PRELUDE_FILE)),
        env::current_exe()
            .ok()
            .and_then(|p| p.parent().map(|d| d.join(PRELUDE_FILE))),
        env::current_exe()
            .ok()
            .and_then(|p| p.parent().and_then(|d| d.parent().map(|d| d.join(PRELUDE_FILE)))),
    ];
    let Some(path) = prelude_paths.into_iter().flatten().find(|path| path.exists()) else {
        eprintln!("{}", hints::missing_prelude(PRELUDE_FILE));
        return None;
    };
    let filename = path.display().to_string();
    let Ok(source) = fs::read_to_string(&path) else {
        eprintln!("warning: couldn't read the prelude at {filename}");
        return None;
    };
    match ivy_parse::parse(&source) {
        Ok(program) => {
            if let Err(error) = ivy_types::check_prelude(&program, type_checker, type_env, loader) {
                print_type_error(error, &source, &filename);
            }
        }
        Err(error) => print_parse_error(error, &source, &filename),
    }
    Some(SourceFile {
        name: filename,
        text: source,
    })
}
