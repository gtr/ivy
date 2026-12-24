use std::env;
use std::fs;
use std::path::PathBuf;

pub fn stdlib_dir() -> PathBuf {
    let dir = env::var_os("IVY_LIB").filter(|dir| !dir.is_empty()).map_or_else(
        || PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../lib"),
        PathBuf::from,
    );
    fs::canonicalize(&dir).unwrap_or(dir)
}
