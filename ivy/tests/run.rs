use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::{env, fs, process};

#[test]
fn programs_print_their_expected_output() {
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

    let root = Path::new(env!("CARGO_MANIFEST_DIR")).parent().unwrap();
    let fixtures = root.join("ivy/tests/run");
    let mut programs: Vec<PathBuf> = [&fixtures, &root.join("examples")]
        .iter()
        .flat_map(|dir| fs::read_dir(dir).unwrap())
        .map(|entry| entry.unwrap().path())
        .filter(|path| match path.extension().and_then(|ext| ext.to_str()) {
            Some("repl") => true,
            Some("ivy") => !fs::read_to_string(path).unwrap().starts_with("module "),
            _ => false,
        })
        .collect();
    programs.sort();

    // the REPL saves its history under $HOME
    let home = env::temp_dir().join(format!("ivy-run-test-{}", process::id()));
    fs::create_dir_all(&home).unwrap();
    // an imported module's diagnostics name its file by absolute path
    let checkout = format!("{}/", fs::canonicalize(root).unwrap().display());
    let bless = env::var_os("IVY_BLESS").is_some();
    let (mut expected_all, mut actual_all) = (String::new(), String::new());
    for program in &programs {
        let relative = program.strip_prefix(root).unwrap();
        let is_repl = program.extension().is_some_and(|ext| ext == "repl");
        let mut command = Command::new(env!("CARGO_BIN_EXE_ivy"));
        command
            .current_dir(root)
            .env("NO_COLOR", "1")
            .env("HOME", &home)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        if !is_repl {
            command.arg(relative);
        }
        let mut child = command.spawn().unwrap();
        let input = if is_repl {
            fs::read(program).unwrap()
        } else {
            Vec::new()
        };
        child.stdin.take().unwrap().write_all(&input).unwrap();
        let output = child.wait_with_output().unwrap();
        let actual = format!(
            "--- stdout\n{}--- stderr\n{}--- exit {}\n",
            strip_ansi(&output.stdout),
            strip_ansi(&output.stderr),
            output
                .status
                .code()
                .map_or_else(|| "by signal".to_string(), |code| code.to_string()),
        )
        .replace(&checkout, "");

        let expected_path = fixtures.join(program.file_stem().unwrap()).with_extension("out");
        if bless {
            fs::write(&expected_path, &actual).unwrap();
        }
        let expected = fs::read_to_string(&expected_path).unwrap_or_default();
        let header = format!("=== {}\n", relative.display());
        expected_all.push_str(&header);
        expected_all.push_str(&expected);
        actual_all.push_str(&header);
        actual_all.push_str(&actual);
    }
    fs::remove_dir_all(&home).unwrap();
    similar_asserts::assert_eq!(expected: expected_all, actual: actual_all);
}
