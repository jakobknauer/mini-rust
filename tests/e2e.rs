//! End-to-end tests: compile small programs together with the stdlib, link them with clang-21, and
//! run them. Build artifacts of each test are kept in `target/tmp/e2e/<name>/`.

use std::{
    io::Write,
    os::unix::process::ExitStatusExt,
    path::{Path, PathBuf},
    process::{Command, ExitStatus, Stdio},
};

/// Signal raised by `abort()`, which the stdlib's `panic` calls.
const SIGABRT: i32 = 6;

struct Output {
    status: ExitStatus,
    stdout: String,
    stderr: String,
}

/// Compiles `source` and links it. Returns the path of the executable, or the compiler's error
/// output if compilation failed. Panics if the compiler itself crashes or linking fails.
fn compile(name: &str, source: &str) -> Result<PathBuf, String> {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join("e2e").join(name);
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();

    let source_path = dir.join(name).with_extension("mrs");
    std::fs::write(&source_path, source).unwrap();

    let stdlib: Vec<PathBuf> = std::fs::read_dir(Path::new(env!("CARGO_MANIFEST_DIR")).join("stdlib"))
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|ext| ext == "mrs"))
        .collect();

    let mut compiler = command(env!("CARGO_BIN_EXE_mini-rust"));
    compiler
        .arg("--build-dir")
        .arg(&dir)
        .arg("--crate")
        .arg(name)
        .arg("--")
        .arg(&source_path)
        .args(&stdlib)
        .env("NO_COLOR", "1");
    let out = run_command(compiler, "");

    // The compiler exits with 1 on compile errors; anything else (e.g. 101 for a panic) is a crash.
    match out.status.code() {
        Some(0) => {}
        Some(1) => return Err(out.stderr),
        _ => panic!("compiler crashed ({}):\n{}", out.status, out.stderr),
    }

    let exe = dir.join(name);
    let clang = Command::new("clang-21")
        .arg(dir.join(name).with_extension("ll"))
        .arg("-o")
        .arg(&exe)
        .output()
        .expect("failed to run clang-21");
    assert!(
        clang.status.success(),
        "linking failed:\n{}",
        String::from_utf8_lossy(&clang.stderr)
    );

    Ok(exe)
}

fn compile_ok(name: &str, source: &str) -> PathBuf {
    compile(name, source).unwrap_or_else(|err| panic!("compilation failed:\n{err}"))
}

fn compile_err(name: &str, source: &str) -> String {
    match compile(name, source) {
        Ok(_) => panic!("expected compilation to fail, but it succeeded"),
        Err(err) => err,
    }
}

/// Runs the executable with the given stdin.
fn run(exe: &Path, stdin: &str) -> Output {
    run_command(command(exe), stdin)
}

/// Builds a command that runs `program` with core dumps disabled, since crashing and panicking
/// processes are expected here.
fn command(program: impl AsRef<std::ffi::OsStr>) -> Command {
    let mut cmd = Command::new("sh");
    cmd.arg("-c").arg("ulimit -c 0 && exec \"$0\" \"$@\"").arg(program);
    cmd
}

fn run_command(mut cmd: Command, stdin: &str) -> Output {
    let mut child = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    // Writing all of stdin before reading any output is fine for the small inputs used here.
    child.stdin.take().unwrap().write_all(stdin.as_bytes()).unwrap();
    let out = child.wait_with_output().unwrap();

    Output {
        status: out.status,
        stdout: String::from_utf8_lossy(&out.stdout).into_owned(),
        stderr: String::from_utf8_lossy(&out.stderr).into_owned(),
    }
}

#[test]
fn return_0() {
    let exe = compile_ok("return_0", "fn main() -> i32 { 0 }");
    let out = run(&exe, "");
    assert_eq!(out.status.code(), Some(0));
    assert_eq!(out.stdout, "");
    assert_eq!(out.stderr, "");
}

#[test]
fn return_1() {
    let exe = compile_ok("return_1", "fn main() -> i32 { 1 }");
    let out = run(&exe, "");
    assert_eq!(out.status.code(), Some(1));
    assert_eq!(out.stdout, "");
    assert_eq!(out.stderr, "");
}

#[test]
#[ignore = "a block ending in a `return` statement is typed as `()` instead of `!`"]
fn return_statement() {
    let exe = compile_ok("return_statement", "fn main() -> i32 { return 3; }");
    let out = run(&exe, "");
    assert_eq!(out.status.code(), Some(3));
}

#[test]
fn hello_stdout() {
    let exe = compile_ok(
        "hello_stdout",
        r#"
        fn printf(format: *c_char, ...) -> i32;

        fn main() -> i32 {
            printf("Hello, World!\n");
            0
        }
        "#,
    );
    let out = run(&exe, "");
    assert_eq!(out.status.code(), Some(0));
    assert_eq!(out.stdout, "Hello, World!\n");
    assert_eq!(out.stderr, "");
}

#[test]
fn panic_aborts_with_message() {
    let exe = compile_ok("panic", r#"fn main() -> i32 { panic("something went wrong\n") }"#);
    let out = run(&exe, "");
    assert_eq!(out.status.signal(), Some(SIGABRT), "status: {}", out.status);
    assert_eq!(out.stdout, "");
    assert_eq!(out.stderr, "something went wrong\n");
}

#[test]
fn syntax_error() {
    let err = compile_err("syntax_error", "fn main() -> i32 { let x = ; 0 }");
    assert!(err.contains("Parser error"), "unexpected error: {err}");
}

#[test]
fn echo_stdin_to_stderr() {
    let exe = compile_ok(
        "echo_stdin_to_stderr",
        r#"
        fn getchar() -> i32;

        fn main() -> i32 {
            let mut c = getchar();
            while c != -1 {
                dprintf(2, "%c", c);
                c = getchar();
            }
            0
        }
        "#,
    );

    for input in [
        "",
        "hello\n",
        "first line\nsecond line\n\nfourth line\n",
        "no newline at the end",
        "tab\there \"quotes\" back\\slash 100% ünïcödé\n",
    ] {
        let out = run(&exe, input);
        assert_eq!(out.status.code(), Some(0), "input: {input:?}");
        assert_eq!(out.stdout, "", "input: {input:?}");
        assert_eq!(out.stderr, input, "input: {input:?}");
    }
}
