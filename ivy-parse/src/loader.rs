//! Shared module loader with caching.

use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::PathBuf;
use std::slice;

use ivy_syntax::{collect_public_names, Program, Span};
use miette::Diagnostic;

/// A parsed module cached by the loader.
#[derive(Debug, Clone)]
pub struct ParsedModule {
    pub name: String,
    pub path: PathBuf,
    pub source: String,
    pub program: Program,
    pub public_names: HashSet<String>,
}

/// Errors from module loading.
#[derive(Debug, Clone)]
pub enum ModuleLoadError {
    NotFound {
        help: Option<String>,
    },
    Ambiguous {
        paths: Vec<PathBuf>,
    },
    IoError {
        message: String,
    },
    ParseError {
        path: PathBuf,
        source: String,
        message: String,
        label: String,
        span: Span,
    },
}

/// The file stem a module name stands for: `TwoWords` is `two_words`
fn file_stem(module_name: &str) -> String {
    module_name.chars().enumerate().fold(String::new(), |mut stem, (i, c)| {
        if c.is_uppercase() && i > 0 {
            stem.push('_');
        }
        stem.extend(c.to_lowercase());
        stem
    })
}

/// The module name a file stem stands for: `two_words` is `TwoWords`
fn module_spelling(stem: &str) -> String {
    stem.split('_')
        .map(|word| {
            let mut chars = word.chars();
            chars
                .next()
                .map(|first| first.to_uppercase().chain(chars).collect::<String>())
                .unwrap_or_default()
        })
        .collect()
}

/// Module loader with caching. Shared between the type checker and evaluator.
pub struct ModuleLoader {
    search_paths: Vec<PathBuf>,
    loaded: HashMap<String, ParsedModule>,
}

impl ModuleLoader {
    pub fn new(search_paths: Vec<PathBuf>) -> Self {
        ModuleLoader {
            search_paths,
            loaded: HashMap::new(),
        }
    }

    pub fn set_search_paths(&mut self, search_paths: Vec<PathBuf>) {
        self.search_paths = search_paths;
        self.loaded.clear();
    }

    pub fn get(&self, module_name: &str) -> Option<&ParsedModule> {
        self.loaded.get(module_name)
    }

    /// The files `module_path` names, one per search path that has it: `Shapes.TwoWords` is `shapes/two_words.ivy`
    fn resolve(&self, module_path: &[String]) -> Vec<PathBuf> {
        let file_names: Vec<String> = module_path.iter().map(|segment| file_stem(segment)).collect();
        let mut found = Vec::new();
        for base in &self.search_paths {
            let mut path = base.clone();
            // Directory entries, not `exists()`, which ignores case on macOS
            let present = file_names.iter().enumerate().all(|(i, name)| {
                let name = if i + 1 == file_names.len() {
                    format!("{name}.ivy")
                } else {
                    name.clone()
                };
                let listed = fs::read_dir(&path)
                    .is_ok_and(|mut entries| entries.any(|entry| entry.is_ok_and(|entry| entry.file_name() == *name)));
                path.push(name);
                listed
            });
            if !present {
                continue;
            }
            let path = fs::canonicalize(&path).unwrap_or(path);
            if !found.contains(&path) {
                found.push(path);
            }
        }
        found
    }

    /// Load and parse a module, returning a cached reference.
    pub fn load(&mut self, module_path: &[String]) -> Result<&ParsedModule, ModuleLoadError> {
        let module_name = module_path.join(".");

        // `noisy` and `Two_words` would otherwise name the same files as `Noisy` and `TwoWords`
        if module_path
            .iter()
            .any(|segment| !segment.starts_with(char::is_uppercase) || segment.contains('_'))
        {
            let spelling: Vec<String> = module_path.iter().map(|segment| module_spelling(segment)).collect();
            let help = (self.resolve(&spelling).len() == 1).then(|| format!("did you mean `{}`?", spelling.join(".")));
            return Err(ModuleLoadError::NotFound { help });
        }

        if self.loaded.contains_key(&module_name) {
            return Ok(&self.loaded[&module_name]);
        }

        let mut paths = self.resolve(module_path);
        if paths.len() > 1 {
            return Err(ModuleLoadError::Ambiguous { paths });
        }
        let Some(file_path) = paths.pop() else {
            // The loader doesn't know which module is importing: a sibling path is suggested only when exactly one fits
            let mut candidates: Vec<String> = self
                .loaded
                .keys()
                .filter_map(|loaded| Some(format!("{}.{module_name}", loaded.rsplit_once('.')?.0)))
                .filter(|candidate| {
                    let segments: Vec<String> = candidate.split('.').map(String::from).collect();
                    self.resolve(&segments).len() == 1
                })
                .collect();
            candidates.sort();
            candidates.dedup();
            let help = match candidates.as_slice() {
                [candidate] => Some(format!("did you mean `import {candidate};`?")),
                _ => None,
            };
            return Err(ModuleLoadError::NotFound { help });
        };

        let source = fs::read_to_string(&file_path).map_err(|e| ModuleLoadError::IoError { message: e.to_string() })?;

        let program = crate::parse(&source).map_err(|error| {
            let label = error.labels().and_then(|mut labels| labels.next());
            ModuleLoadError::ParseError {
                path: file_path.clone(),
                source: source.clone(),
                message: error.to_string(),
                label: label
                    .as_ref()
                    .and_then(|label| label.label())
                    .unwrap_or_default()
                    .to_string(),
                span: label
                    .map(|label| Span::new(label.offset(), label.offset() + label.len()))
                    .unwrap_or_default(),
            }
        })?;

        let public_names = collect_public_names(&program.declarations);

        let module = ParsedModule {
            name: module_name.clone(),
            path: file_path,
            source,
            program,
            public_names,
        };
        Ok(self.loaded.entry(module_name).or_insert(module))
    }

    /// The module on the search path that exports `name`, if exactly one does
    pub fn module_exporting(&mut self, name: &str) -> Option<String> {
        let stems: Vec<String> = self
            .search_paths
            .iter()
            .filter_map(|dir| fs::read_dir(dir).ok())
            .flatten()
            .flatten()
            .map(|entry| entry.path())
            .filter(|path| path.extension().is_some_and(|ext| ext == "ivy"))
            .filter_map(|path| Some(path.file_stem()?.to_str()?.to_string()))
            .filter(|stem| file_stem(&module_spelling(stem)) == *stem)
            .collect();
        let mut modules = stems.into_iter().map(|stem| module_spelling(&stem)).filter(|module| {
            self.load(slice::from_ref(module))
                .is_ok_and(|module| module.public_names.contains(name))
        });
        let module = modules.next()?;
        modules.next().is_none().then_some(module)
    }
}

#[cfg(test)]
mod tests {
    use super::{ModuleLoadError, ModuleLoader};
    use std::{env, fs, process};

    #[test]
    fn test_two_word_module_is_a_snake_case_file() {
        let dir = env::temp_dir().join(format!("ivy-loader-snake-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("two_words.ivy"), "module TwoWords;\n").unwrap();
        let mut loader = ModuleLoader::new(vec![dir.clone()]);
        let loaded = loader.load(&["TwoWords".to_string()]).map(|module| module.path.clone());
        fs::remove_dir_all(&dir).unwrap();
        assert!(loaded.is_ok_and(|path| path.ends_with("two_words.ivy")));
    }

    #[test]
    fn test_a_module_has_one_spelling() {
        let dir = env::temp_dir().join(format!("ivy-loader-spelling-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("noisy.ivy"), "module Noisy;\n").unwrap();
        let mut loader = ModuleLoader::new(vec![dir.clone()]);
        let capitalised = loader.load(&["Noisy".to_string()]).is_ok();
        let lowercase = loader.load(&["noisy".to_string()]).err();
        let shouting = loader.load(&["NOISY".to_string()]).is_ok();
        fs::remove_dir_all(&dir).unwrap();
        assert!(capitalised);
        assert!(
            matches!(lowercase, Some(ModuleLoadError::NotFound { help: Some(ref help), .. }) if help.contains("`Noisy`"))
        );
        assert!(!shouting);
    }

    #[test]
    fn test_set_search_paths_forgets_the_old_ones() {
        let dir = env::temp_dir().join(format!("ivy-loader-reset-{}", process::id()));
        fs::create_dir_all(dir.join("a")).unwrap();
        fs::create_dir_all(dir.join("b")).unwrap();
        fs::write(dir.join("a/only_in_a.ivy"), "module OnlyInA;\n").unwrap();
        let mut loader = ModuleLoader::new(vec![dir.join("a")]);
        let from_a = loader.load(&["OnlyInA".to_string()]).is_ok();
        loader.set_search_paths(vec![dir.join("b")]);
        let from_b = loader.load(&["OnlyInA".to_string()]).is_ok();
        fs::remove_dir_all(&dir).unwrap();
        assert!(from_a);
        assert!(!from_b);
    }

    #[test]
    fn test_a_module_in_two_search_paths_is_ambiguous() {
        let dir = env::temp_dir().join(format!("ivy-loader-ambiguous-{}", process::id()));
        fs::create_dir_all(dir.join("user")).unwrap();
        fs::create_dir_all(dir.join("stdlib")).unwrap();
        fs::write(dir.join("user/list.ivy"), "module List;\n").unwrap();
        fs::write(dir.join("stdlib/list.ivy"), "module List;\n").unwrap();
        let mut loader = ModuleLoader::new(vec![dir.join("user"), dir.join("stdlib")]);
        let loaded = loader.load(&["List".to_string()]).err();
        fs::remove_dir_all(&dir).unwrap();
        assert!(matches!(loaded, Some(ModuleLoadError::Ambiguous { ref paths, .. }) if paths.len() == 2));
    }

    #[test]
    fn test_module_exporting_names_the_file_and_skips_broken_ones() {
        let dir = env::temp_dir().join(format!("ivy-loader-exporting-{}", process::id()));
        fs::create_dir_all(&dir).unwrap();
        fs::write(dir.join("big.ivy"), "println(99999999999999999999);\n").unwrap();
        fs::write(
            dir.join("mismatch.ivy"),
            "module Wrong;\npub fn onlyInMismatch(): Int => 1;\n",
        )
        .unwrap();
        let mut loader = ModuleLoader::new(vec![dir.clone()]);
        let module = loader.module_exporting("onlyInMismatch");
        fs::remove_dir_all(&dir).unwrap();
        assert_eq!(module.as_deref(), Some("Mismatch"));
    }

    #[test]
    fn test_a_sibling_import_suggests_its_full_path() {
        let dir = env::temp_dir().join(format!("ivy-loader-sibling-{}", process::id()));
        fs::create_dir_all(dir.join("shapes")).unwrap();
        fs::write(dir.join("shapes/helper.ivy"), "module Helper;\n").unwrap();
        fs::write(dir.join("shapes/square.ivy"), "module Square;\nimport Helper;\n").unwrap();
        let mut loader = ModuleLoader::new(vec![dir.clone()]);
        let square = loader.load(&["Shapes".to_string(), "Square".to_string()]).is_ok();
        let helper = loader.load(&["Helper".to_string()]).err();
        fs::remove_dir_all(&dir).unwrap();
        assert!(square);
        assert!(
            matches!(helper, Some(ModuleLoadError::NotFound { help: Some(ref help), .. }) if help.contains("import Shapes.Helper;"))
        );
    }
}
