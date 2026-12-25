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
    assert!(run_source("valid.li", "print(1);").success());
}

#[test]
fn runs_a_file_and_prints_only_its_output() {
    let path = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join("arithmetic.li");
    std::fs::write(&path, "print(1 + 2 * 3);\nprint(-(4 - 1) / 2);").unwrap();
    let output = liurnia().arg(path).stdout(Stdio::piped()).output().unwrap();
    assert!(output.status.success());
    assert_eq!(String::from_utf8(output.stdout).unwrap(), "7\n-1.5\n");
}

#[test]
fn type_error_prints_its_position_and_runs_nothing() {
    let path = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join("type_error.li");
    std::fs::write(&path, "print(1);\nprint(1 + true);").unwrap();
    let output = liurnia()
        .arg(&path)
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .unwrap();
    assert_eq!(output.status.code(), Some(1));
    assert!(output.stdout.is_empty());
    assert_eq!(
        String::from_utf8(output.stderr).unwrap(),
        format!("{}:2:11: error: Expected number got bool\n", path.display())
    );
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
