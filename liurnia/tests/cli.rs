use std::path::PathBuf;
use std::process::{Command, ExitStatus, Stdio};
use std::thread::sleep;
use std::time::{Duration, Instant};

fn liurnia() -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_liurnia"));
    command
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null());
    command
}

fn run_source(file_name: &str, source: &str) -> ExitStatus {
    let path = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(file_name);
    std::fs::write(&path, source).unwrap();
    liurnia().arg(path).status().unwrap()
}

#[test]
fn repl_exits_at_end_of_input() {
    let mut child = liurnia().spawn().unwrap();
    let deadline = Instant::now() + Duration::from_secs(5);
    while Instant::now() < deadline {
        if let Some(status) = child.try_wait().unwrap() {
            assert!(status.success());
            return;
        }
        sleep(Duration::from_millis(10));
    }
    child.kill().unwrap();
    child.wait().unwrap();
    panic!("REPL kept running after end of input");
}

#[test]
fn valid_file_exits_with_success() {
    assert!(run_source("valid.li", "var a = 1;").success());
}

#[test]
fn parse_error_exits_with_failure() {
    assert_eq!(run_source("invalid.li", "var = 1;").code(), Some(1));
}

#[test]
fn unusable_file_exits_with_failure() {
    assert_eq!(
        liurnia().arg("missing.li").status().unwrap().code(),
        Some(1)
    );
    assert_eq!(liurnia().arg("wrong.txt").status().unwrap().code(), Some(1));
}
