use liurnia_frontend::parse;
use std::io::Write;
use std::process::ExitCode;
use std::{env, io};

fn main() -> ExitCode {
    let args: Vec<String> = env::args().skip(1).collect();

    if args.is_empty() {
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
                    let input = input.trim();
                    if input.is_empty() {
                        continue; // Skip empty lines
                    }
                    let _ = parse(input);
                }
                Err(err) => {
                    eprintln!("Error reading input: {}", err);
                    return ExitCode::FAILURE;
                }
            }
        }
    } else if args.len() == 1 {
        let path = args.first().unwrap();
        // Check if the file path has a ".li" extension
        if !path.ends_with(".li") {
            eprintln!("Error: Liurnia needs a .li file.");
            return ExitCode::FAILURE;
        }
        // Read file content
        match std::fs::read_to_string(path) {
            Ok(data) => match parse(&data) {
                Ok(_) => ExitCode::SUCCESS,
                Err(_) => ExitCode::FAILURE,
            },
            Err(err) => {
                eprintln!("Error reading file: {}", err);
                ExitCode::FAILURE
            }
        }
    } else {
        eprintln!("Usage: liurnia [filepath.li]");
        ExitCode::FAILURE
    }
}
