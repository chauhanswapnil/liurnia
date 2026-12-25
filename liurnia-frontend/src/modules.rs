use crate::ast::{Program, UseStatement};
use crate::parse;
use crate::position::{Diagnostic, SourceError, Span};
use std::collections::HashMap;
use std::path::{Path, PathBuf};

/// One parsed file.
#[derive(Debug)]
pub struct Module {
    pub file: String,
    pub program: Program,
    /// For each `use` statement, the index of the module it names.
    pub imports: Vec<usize>,
    /// True for a REPL line, which can see the names from earlier lines.
    pub interactive: bool,
}

/// Finds and parses the files that a program imports, each one once.
#[derive(Debug, Clone, Default)]
pub struct Loader {
    // None while a file is still loading, which is how an import cycle shows up.
    files: HashMap<PathBuf, Option<usize>>,
    count: usize,
}

impl Loader {
    /// Load a file and everything it imports. A module always comes after its imports.
    pub fn load_file(&mut self, file: &str, source: &str) -> Result<Vec<Module>, Vec<SourceError>> {
        let path = Path::new(file);
        let key = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
        self.load(file, source, Some(key))
    }

    /// Load one REPL line. Its imports are relative to the current folder.
    pub fn load_line(&mut self, source: &str) -> Result<Vec<Module>, Vec<SourceError>> {
        self.load("repl", source, None)
    }

    fn load(
        &mut self,
        file: &str,
        source: &str,
        key: Option<PathBuf>,
    ) -> Result<Vec<Module>, Vec<SourceError>> {
        let mut loading = Loading {
            loader: self,
            modules: Vec::new(),
            errors: Vec::new(),
        };
        loading.module(file, source, key);
        if loading.errors.is_empty() {
            Ok(loading.modules)
        } else {
            Err(loading.errors)
        }
    }
}

struct Loading<'a> {
    loader: &'a mut Loader,
    modules: Vec<Module>,
    errors: Vec<SourceError>,
}

impl Loading<'_> {
    fn module(&mut self, file: &str, source: &str, key: Option<PathBuf>) -> usize {
        if let Some(key) = &key {
            self.loader.files.insert(key.clone(), None);
        }
        let program = parse(source).unwrap_or_else(|diagnostics| {
            for diagnostic in diagnostics {
                self.errors.push(SourceError::new(file, diagnostic));
            }
            Program::Module(Vec::new(), Vec::new())
        });
        let Program::Module(use_statements, _) = &program;
        let mut imports = Vec::new();
        for use_statement in use_statements {
            let UseStatement::Use(_, path) = &use_statement.value;
            if let Some(index) = self.import(file, &path.value, path.span) {
                imports.push(index);
            }
        }

        let index = self.loader.count;
        self.loader.count += 1;
        let interactive = key.is_none();
        if let Some(key) = key {
            self.loader.files.insert(key, Some(index));
        }
        self.modules.push(Module {
            file: file.to_string(),
            program,
            imports,
            interactive,
        });
        index
    }

    fn import(&mut self, from: &str, path: &str, span: Span) -> Option<usize> {
        // Paths are relative to the file that has the `use` statement.
        let path = Path::new(from).with_file_name(path);
        let file = path.display().to_string();
        let key = path.canonicalize().unwrap_or_else(|_| path.clone());
        let message = match self.loader.files.get(&key) {
            Some(Some(index)) => return Some(*index),
            Some(None) => format!("Importing {} goes in a circle", file),
            None => match std::fs::read_to_string(&path) {
                Ok(source) => return Some(self.module(&file, &source, Some(key))),
                Err(err) => format!("Cannot read {}: {}", file, err),
            },
        };
        self.errors
            .push(SourceError::new(from, Diagnostic { span, message }));
        None
    }
}
