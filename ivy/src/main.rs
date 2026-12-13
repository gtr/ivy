mod diagnostics;
mod driver;
mod repl;

use std::env;
use std::process;
use std::thread::Builder;

const MB: usize = 1024 * 1024;

fn print_usage() {
    println!("Usage:");
    println!("  ivy <file>        Run an Ivy program");
    println!("  ivy               Start the Ivy REPL");
    println!("  ivy fmt <file>... Print files formatted (--write rewrites them in place)");
    println!();
    println!("Options:");
    println!("  -c, --check       Type check without running");
    println!("  -t, --tree        Print the syntax tree");
    println!("      --no-prelude  Do not auto-load the standard prelude");
    println!("  -h, --help        Print this help message");
}

fn main() {
    let args: Vec<String> = env::args().collect();
    if args.get(1).is_some_and(|arg| arg == "fmt") {
        let paths = args[2..].to_vec();
        on_large_stack(move || driver::format_files(&paths));
        return;
    }

    let mut show_tree = false;
    let mut type_check = false;
    let mut no_prelude = false;
    let mut file_path: Option<String> = None;

    let mut i = 1;
    while i < args.len() {
        match args[i].as_str() {
            "-h" | "--help" => {
                print_usage();
                return;
            }
            "-t" | "--tree" => {
                show_tree = true;
            }
            "-c" | "--check" => {
                type_check = true;
            }
            "--no-prelude" => {
                no_prelude = true;
            }
            arg if !arg.starts_with('-') => {
                file_path = Some(arg.to_string());
            }
            arg => {
                eprintln!("Unknown option: {}", arg);
                print_usage();
                process::exit(1);
            }
        }
        i += 1;
    }

    on_large_stack(move || match file_path {
        Some(path) => driver::run_file(&path, show_tree, type_check, no_prelude),
        None => repl::repl(no_prelude),
    });
}

// TODO(gtr): the evaluator needs this until we build the VM
fn on_large_stack(run: impl FnOnce() + Send + 'static) {
    let child = Builder::new()
        .stack_size(256 * MB)
        .spawn(run)
        .expect("failed to spawn the ivy thread");
    child.join().expect("the ivy thread panicked");
}
