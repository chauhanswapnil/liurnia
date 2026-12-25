mod pack;

use liurnia_backend::{compile, Bytecode, Vm};
use liurnia_frontend::modules::{Loader, Module};
use liurnia_frontend::position::SourceError;
use liurnia_frontend::type_check::Checker;
use std::io::Write;
use std::path::Path;
use std::process::ExitCode;
use std::{env, io};

const USAGE: &str = "Usage: liurnia                      start the REPL
       liurnia filepath.li          run a file
       liurnia build filepath.li    make an executable in the current folder
       liurnia --dump filepath.li   show the tokens, syntax tree and bytecode";

fn main() -> ExitCode {
    let result = match pack::stored_program() {
        Ok(Some(bytecode)) => run(&bytecode),
        Ok(None) => run_command(),
        Err(err) => Err(format!("Error reading this executable: {}", err)),
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(message) => {
            eprintln!("{}", message);
            ExitCode::FAILURE
        }
    }
}

fn run_command() -> Result<(), String> {
    let args: Vec<String> = env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    match args[..] {
        [] => repl(),
        ["build", path] => {
            let bytecode = compile_file(path, &read_source(path)?)?;
            let name = Path::new(path).file_stem().unwrap_or_default();
            let output = format!("{}{}", name.to_string_lossy(), env::consts::EXE_SUFFIX);
            pack::write_executable(&bytecode, Path::new(&output))
                .map_err(|err| format!("Error writing {}: {}", output, err))?;
            println!("Built {}", output);
            Ok(())
        }
        ["--dump", path] => {
            let source = read_source(path)?;
            liurnia_frontend::dump(&source);
            println!("Bytecode:\n{}", compile_file(path, &source)?);
            Ok(())
        }
        [path] => run(&compile_file(path, &read_source(path)?)?),
        _ => Err(USAGE.to_string()),
    }
}

fn read_source(path: &str) -> Result<String, String> {
    // Check if the file path has a ".li" extension
    if !path.ends_with(".li") {
        return Err(format!("Error: Liurnia needs a .li file.\n{}", USAGE));
    }
    std::fs::read_to_string(path).map_err(|err| format!("Error reading file: {}", err))
}

fn compile_file(path: &str, source: &str) -> Result<Bytecode, String> {
    let mut session = Session::default();
    session
        .compile(|loader| loader.load_file(path, source))
        .map_err(|errors| describe(&errors))?;
    Ok(session.bytecode)
}

fn run(bytecode: &Bytecode) -> Result<(), String> {
    Vm::default()
        .run(bytecode, &mut io::stdout().lock())
        .map_err(|err| err.to_string())
}

fn repl() -> Result<(), String> {
    println!("Welcome to Liurnia REPL. Press Ctrl+D to exit.");

    let mut session = Session::default();
    let mut vm = Vm::default();
    loop {
        print!("liurnia> ");
        io::stdout().flush().map_err(|err| err.to_string())?;
        let mut input = String::new();
        let count = io::stdin()
            .read_line(&mut input)
            .map_err(|err| format!("Error reading input: {}", err))?;
        if count == 0 {
            println!();
            return Ok(()); // End of input (Ctrl+D)
        }
        // A line with an error must not leave half of its names behind.
        let mut next = session.clone();
        if let Err(errors) = next.compile(|loader| loader.load_line(&input)) {
            eprintln!("{}", describe(&errors));
            continue;
        }
        session = next;
        if let Err(err) = vm.run(&session.bytecode, &mut io::stdout().lock()) {
            eprintln!("{}", err);
        }
    }
}

/// Everything known about the program so far.
#[derive(Clone, Default)]
struct Session {
    loader: Loader,
    checker: Checker,
    bytecode: Bytecode,
}

impl Session {
    fn compile(
        &mut self,
        load: impl FnOnce(&mut Loader) -> Result<Vec<Module>, Vec<SourceError>>,
    ) -> Result<(), Vec<SourceError>> {
        let modules = load(&mut self.loader)?;
        let checked = self.checker.check(&modules)?;
        compile(&checked, &self.checker, &mut self.bytecode).map_err(|error| vec![error])
    }
}

fn describe(errors: &[SourceError]) -> String {
    let lines: Vec<_> = errors.iter().map(SourceError::to_string).collect();
    lines.join("\n")
}
