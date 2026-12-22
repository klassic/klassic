//! `extern`: calls into the system's libraries, from a program built for the
//! host.

use std::fs;
use std::path::PathBuf;
use std::process::Command;

fn run(name: &str, flags: &[&str]) -> (bool, String, String) {
    let directory = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/ffi");
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(flags)
        .arg(directory.join(format!("{name}.kl")))
        .env("KLASSIC_FFI", "hello")
        .env_remove("NOPE_NOT_SET")
        .output()
        .expect("klassic should run");
    let text = |bytes: &[u8]| String::from_utf8_lossy(bytes).replace("\r\n", "\n");
    (
        output.status.success(),
        text(&output.stdout),
        text(&output.stderr),
    )
}

fn check(name: &str, flag_sets: &[&[&str]]) {
    let expected = fs::read_to_string(
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(format!("tests/ffi/{name}.out")),
    )
    .expect("fixture should have an expected output")
    .replace("\r\n", "\n");
    for flags in flag_sets {
        let (success, stdout, stderr) = run(name, flags);
        assert_eq!(stdout, expected, "{name} {flags:?}\n{stderr}");
        assert!(success, "{name} {flags:?}\n{stderr}");
    }
}

const ALL: &[&[&str]] = &[
    &[],
    &["--gc-stress", "--gc-verify"],
    &["--gc=legacy", "--gc-stress"],
];

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn calls_into_the_linux_libraries() {
    check("linux", ALL);
    check("linux_threads", &[&[], &["--gc-verify"]]);
}

#[cfg(all(target_os = "windows", target_arch = "x86_64"))]
#[test]
fn calls_into_the_windows_libraries() {
    check("windows", ALL);
}

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
#[test]
fn calls_into_the_macos_libraries() {
    check("macos", ALL);
}

#[test]
fn a_foreign_type_that_cannot_cross_is_an_error() {
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["-e", "extern \"c\" def f(x: Boolean): Int\n1"])
        .output()
        .expect("klassic should run");
    assert!(!output.status.success());
}
