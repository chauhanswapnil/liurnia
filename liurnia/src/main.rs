use liurnia_backend::{compile, run, Chunk};
use liurnia_frontend::position::Diagnostic;
use liurnia_frontend::{dump, parse, type_check};
use std::io::Write;
use std::process::ExitCode;
use std::{env, io};

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    match args[..] {
        [] => repl(),
        ["--dump", path] => with_source(path, |source| {
            dump(source);
            let chunk = build(path, source)?;
            println!("Bytecode:\n{}", chunk);
            Ok(())
        }),
        [path] => with_source(path, |source| execute(path, source)),
        _ => {
            eprintln!("Usage: liurnia [--dump] [filepath.li]");
            ExitCode::FAILURE
        }
    }
}

fn repl() -> ExitCode {
    println!("Welcome to Liurnia REPL. Press Ctrl+D to exit.");

    loop {
        print!("liurnia> ");
        io::stdout().flush().unwrap();
        let mut input = String::new();
        match io::stdin().read_line(&mut input) {
            Ok(0) => {
                println!();
                return ExitCode::SUCCESS; // End of input (Ctrl+D)
            }
            Ok(_) => {
                if let Err(message) = execute("repl", &input) {
                    eprintln!("{}", message);
                }
            }
            Err(err) => {
                eprintln!("Error reading input: {}", err);
                return ExitCode::FAILURE;
            }
        }
    }
}

fn with_source(path: &str, action: impl Fn(&str) -> Result<(), String>) -> ExitCode {
    // Check if the file path has a ".li" extension
    if !path.ends_with(".li") {
        eprintln!("Error: Liurnia needs a .li file.");
        return ExitCode::FAILURE;
    }
    let result = std::fs::read_to_string(path)
        .map_err(|err| format!("Error reading file: {}", err))
        .and_then(|source| action(&source));
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(message) => {
            eprintln!("{}", message);
            ExitCode::FAILURE
        }
    }
}

fn execute(name: &str, source: &str) -> Result<(), String> {
    let chunk = build(name, source)?;
    run(&chunk, &mut io::stdout().lock()).map_err(|err| format!("Error writing output: {}", err))
}

fn build(name: &str, source: &str) -> Result<Chunk, String> {
    let program = parse(source).map_err(|errors| describe(name, &errors))?;
    let type_errors = type_check::check(&program);
    if !type_errors.is_empty() {
        return Err(describe(name, &type_errors));
    }
    compile(&program).map_err(|errors| describe(name, &errors))
}

// One line per error, with columns counted from 1 as editors do.
fn describe(name: &str, errors: &[Diagnostic]) -> String {
    let lines: Vec<String> = errors
        .iter()
        .map(|error| {
            let start = error.span.start;
            format!(
                "{}:{}:{}: error: {}",
                name,
                start.line,
                start.column + 1,
                error.message
            )
        })
        .collect();
    lines.join("\n")
}
