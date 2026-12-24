use std::process::Command;
use std::{env, fs, process};

#[test]
fn test_the_stdlib_is_found_from_any_directory() {
    let dir = env::temp_dir().join(format!("ivy-cli-stdlib-{}", process::id()));
    fs::create_dir_all(&dir).unwrap();
    fs::write(
        dir.join("list.ivy"),
        "module List;\npub fn stray(): String => \"stray\";\n",
    )
    .unwrap();
    let example = concat!(env!("CARGO_MANIFEST_DIR"), "/../examples/conway.ivy");
    let output = Command::new(env!("CARGO_BIN_EXE_ivy"))
        .arg(example)
        .current_dir(&dir)
        .env_remove("IVY_LIB")
        .output()
        .unwrap();
    fs::remove_dir_all(&dir).unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stderr}");
    assert!(stderr.is_empty(), "{stderr}");
}

#[test]
fn test_a_module_parse_error_is_shown_in_the_module() {
    let dir = env::temp_dir().join(format!("ivy-cli-parse-{}", process::id()));
    fs::create_dir_all(&dir).unwrap();
    fs::write(dir.join("broken.ivy"), "module Broken;\npub fn answer(=> 1;\n").unwrap();
    fs::write(dir.join("main.ivy"), "import Broken;\nprintln(Broken.answer());\n").unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_ivy"))
        .arg(dir.join("main.ivy"))
        .output()
        .unwrap();
    fs::remove_dir_all(&dir).unwrap();
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("broken.ivy:2:15"), "{stderr}");
    assert!(!stderr.contains("UnexpectedToken"), "{stderr}");
}
