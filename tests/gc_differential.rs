//! Compare the observable behavior of the evaluator and both direct collectors.
#![cfg(any(
    all(
        target_arch = "x86_64",
        any(target_os = "linux", target_os = "windows")
    ),
    all(target_os = "macos", target_arch = "aarch64")
))]

use std::fs;
use std::path::PathBuf;
use std::process::{Command, Output};
use std::time::{SystemTime, UNIX_EPOCH};

struct Scratch(PathBuf);

impl Scratch {
    fn new(tag: &str) -> Self {
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .unwrap()
            .as_nanos();
        let path = std::env::temp_dir().join(format!(
            "klassic-gc-diff-{tag}-{}-{stamp}",
            std::process::id()
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn compare(tag: &str, source: &str, expected_error: Option<&str>) {
    let scratch = Scratch::new(tag);
    let input = scratch.0.join("program.kl");
    fs::write(&input, source).unwrap();
    let compiler = env!("CARGO_BIN_EXE_klassic");
    let evaluator = Command::new(compiler).arg(&input).output().unwrap();
    check_outcome(&evaluator, expected_error);
    let target = if cfg!(target_os = "windows") {
        "windows-x86_64"
    } else if cfg!(target_os = "macos") {
        "macos-aarch64"
    } else {
        "linux-x86_64"
    };
    let binary = scratch.0.join(if cfg!(windows) {
        "program.exe"
    } else {
        "program"
    });
    for flags in [
        &["--gc=legacy"][..],
        &["--gc=generational"][..],
        &["--gc=generational", "--gc-stress", "--gc-verify"][..],
    ] {
        let build = Command::new(compiler)
            .args(["--target", target, "build"])
            .args(flags)
            .arg(&input)
            .arg("-o")
            .arg(&binary)
            .output()
            .unwrap();
        assert!(
            build.status.success(),
            "{flags:?}: {}",
            String::from_utf8_lossy(&build.stderr)
        );
        let native = Command::new(&binary).output().unwrap();
        check_outcome(&native, expected_error);
        assert_eq!(native.status.code(), evaluator.status.code(), "{flags:?}");
        assert_eq!(native.stdout, evaluator.stdout, "{flags:?}");
    }
}

fn check_outcome(output: &Output, expected_error: Option<&str>) {
    let stderr = String::from_utf8_lossy(&output.stderr);
    if let Some(message) = expected_error {
        assert!(!output.status.success(), "expected {message}: {output:?}");
        assert!(stderr.contains(message), "{stderr}");
    } else {
        assert!(output.status.success(), "{stderr}");
        assert!(stderr.is_empty(), "{stderr}");
    }
}

#[test]
fn collections_preserve_record_and_enum_results() {
    let source = include_str!("cross-exec/03-enum-record-gc.kl").replace("i < 20000", "i < 1200");
    compare("objects", &source, None);
}

#[test]
fn collections_preserve_stdout_and_language_error() {
    compare(
        "division",
        r#"
enum Value { case Number(n: Int) }
def read(value: Value): Int = value match { case Number(n) => n }
mutable divisor = 10
while (divisor > 0) { divisor = read(Number(divisor - 1)) }
println("before division")
println(63 / divisor)
"#,
        Some("division by zero"),
    );
}
