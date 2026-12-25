use std::io::Write;
use std::path::PathBuf;
use std::process::{Command, ExitStatus, Output, Stdio};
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

/// Make a folder for one test, with these files in it.
fn folder(name: &str, files: &[(&str, &str)]) -> PathBuf {
    let folder = PathBuf::from(env!("CARGO_TARGET_TMPDIR")).join(name);
    let _ = std::fs::remove_dir_all(&folder);
    for (file, source) in files {
        let path = folder.join(file);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, source).unwrap();
    }
    folder
}

fn output(command: &mut Command) -> Output {
    command
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .output()
        .unwrap()
}

fn text(bytes: &[u8]) -> &str {
    std::str::from_utf8(bytes).unwrap()
}

#[test]
fn imports_run_each_file_once_and_use_its_types() {
    let folder = folder(
        "imports",
        &[
            (
                "main.li",
                "use area from \"lib/area.li\";\nuse Point from \"lib/point.li\";\n\
                 var p: Point = Point(3, 4);\nprint(area(p));",
            ),
            (
                "lib/area.li",
                "use Point from \"point.li\";\nvar scale = 2;\n\
                 fun area(p: Point) -> number return p.x * p.y * scale;",
            ),
            (
                "lib/point.li",
                "print(\"loading\");\nstruct Point { x: number; y: number; }",
            ),
        ],
    );
    let output = output(liurnia().arg("main.li").current_dir(folder));
    assert_eq!(text(&output.stderr), "");
    assert_eq!(text(&output.stdout), "loading\n24\n");
}

#[test]
fn import_errors_name_the_right_file() {
    let folder = folder(
        "import_errors",
        &[
            ("circle.li", "use b from \"other.li\";\nvar a = 1;"),
            ("other.li", "use a from \"circle.li\";\nvar b = 1;"),
            ("name.li", "use missing from \"types.li\";"),
            ("types.li", "var a: number = true;"),
            ("syntax.li", "use a from \"bad.li\";"),
            ("bad.li", "var = 1;"),
        ],
    );
    for (file, errors) in [
        (
            "circle.li",
            "other.li:1:12: error: Importing circle.li goes in a circle\n",
        ),
        (
            "name.li",
            "types.li:1:17: error: Expected number got bool\n\
             name.li:1:5: error: types.li has no missing\n",
        ),
        (
            "syntax.li",
            "bad.li:1:5: error: Expected identifier_literal got =\n",
        ),
    ] {
        let output = output(liurnia().arg(file).current_dir(&folder));
        assert_eq!(output.status.code(), Some(1));
        assert_eq!(text(&output.stderr), errors);
    }
}

#[test]
fn build_makes_an_executable_that_needs_no_source() {
    let folder = folder(
        "build",
        &[
            (
                "app.li",
                "use greet from \"greet.li\";\nprint(greet(\"Swap\"));\nvar a: any = 1;\na();",
            ),
            (
                "greet.li",
                "fun greet(name: string) -> string { return \"Hello \" + name; }",
            ),
        ],
    );
    // The second build replaces the first.
    for _ in 0..2 {
        let build = output(liurnia().args(["build", "app.li"]).current_dir(&folder));
        assert_eq!(text(&build.stderr), "");
        assert!(build.status.success());
    }
    std::fs::remove_file(folder.join("app.li")).unwrap();
    std::fs::remove_file(folder.join("greet.li")).unwrap();

    let app = folder.join(format!("app{}", std::env::consts::EXE_SUFFIX));
    let run = output(Command::new(app).arg("ignored"));
    assert_eq!(text(&run.stdout), "Hello Swap\n");
    assert_eq!(
        text(&run.stderr),
        "app.li:4:1: error: number cannot be called\n"
    );
    assert_eq!(run.status.code(), Some(1));
}

#[test]
fn build_does_not_replace_an_unrelated_file() {
    let name = format!("notes{}", std::env::consts::EXE_SUFFIX);
    let folder = folder(
        "build_unrelated",
        &[
            ("notes.li", "print(1);"),
            (&name, "my long and precious notes"),
        ],
    );
    let build = output(liurnia().args(["build", "notes.li"]).current_dir(&folder));
    assert_eq!(build.status.code(), Some(1));
    assert_eq!(
        std::fs::read_to_string(folder.join(name)).unwrap(),
        "my long and precious notes"
    );
    assert_eq!(std::fs::read_dir(folder).unwrap().count(), 2);
}

#[test]
fn repl_remembers_earlier_lines_but_not_broken_ones() {
    let mut child = liurnia()
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let lines = "var a = 1;\nfun next() { a = a + 1; return a; }\nnext(); print(next());\n\
                 var b = 1; print(b + true);\nprint(b);\nvar a = \"new\"; print(a);\nprint(next());\n";
    let mut stdin = child.stdin.take().unwrap();
    stdin.write_all(lines.as_bytes()).unwrap();
    drop(stdin);
    let output = child.wait_with_output().unwrap();
    assert!(output.status.success());
    let printed = text(&output.stdout).replace("liurnia> ", "");
    let printed: Vec<_> = printed.lines().skip(1).collect();
    assert_eq!(printed, vec!["3", "new", "4", ""]);
    assert_eq!(
        text(&output.stderr),
        "repl:1:22: error: Expected number got bool\nrepl:1:7: error: b is not defined\n"
    );
}
