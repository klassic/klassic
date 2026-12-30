//! `extern`: calls into the system's libraries, from a program built for the
//! host.

use std::fs;
use std::path::{Path, PathBuf};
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

#[cfg(target_os = "linux")]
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

/// Build the C fixture and return the library name for an extern declaration.
fn fixture_library(directory: &Path) -> String {
    let sources = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/ffi");
    let library = directory.join(if cfg!(windows) {
        "fixture.dll"
    } else {
        "fixture.so"
    });
    if !library.exists() {
        let cc = std::env::var("KLASSIC_CLANG").unwrap_or_else(|_| {
            ["clang-15", "clang", "cc"]
                .into_iter()
                .find(|cc| {
                    Command::new(cc)
                        .arg("--version")
                        .output()
                        .is_ok_and(|output| output.status.success())
                })
                .expect("the tests of foreign calls need a C11 compiler")
                .to_owned()
        });
        let mut compile = Command::new(cc);
        compile.args(["-std=c11", "-O1", "-shared"]);
        if !cfg!(windows) {
            compile.arg("-fPIC");
        }
        let output = compile
            .arg(sources.join("library.c"))
            .arg("-o")
            .arg(&library)
            .output()
            .expect("the C compiler should run");
        assert!(output.status.success(), "{output:?}");
    }
    // Windows looks next to the program.
    match cfg!(windows) {
        true => "fixture.dll".to_owned(),
        false => library.display().to_string(),
    }
}

fn build_with_library(directory: &Path, name: &str, flags: &[&str]) -> PathBuf {
    let sources = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/ffi");
    let named = fixture_library(directory);
    let source = directory.join(format!("{name}.kl"));
    let text = fs::read_to_string(sources.join(format!("{name}.kl"))).expect("fixture");
    fs::write(&source, text.replace("@LIBRARY@", &named)).expect("source should be written");
    let program = directory.join(format!("{name}{}", std::env::consts::EXE_SUFFIX));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(flags)
        .arg("build")
        .arg(&source)
        .arg("-o")
        .arg(&program)
        .output()
        .expect("klassic should run");
    assert!(output.status.success(), "{name} {flags:?} {output:?}");
    program
}

fn library_directory(name: &str) -> PathBuf {
    let time = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .expect("a time after 1970")
        .as_nanos();
    let directory = std::env::temp_dir().join(format!("klassic-ffi-{name}-{time}"));
    fs::create_dir_all(&directory).expect("directory should be created");
    directory
}

/// Structures by value, variadic functions, numbers of every width, and
/// functions that C calls, against a library in C.
#[test]
fn calls_agree_with_a_c_compiler() {
    let directory = library_directory("library");
    let threads: &[&[&str]] = &[&[], &["--gc-verify"]];
    for (name, flag_sets) in [
        ("library", ALL),
        ("library_lasting", ALL),
        ("library_address", ALL),
        ("library_moves", ALL),
        ("library_text", ALL),
        ("library_threads", threads),
    ] {
        let expected = fs::read_to_string(
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(format!("tests/ffi/{name}.out")),
        )
        .expect("fixture should have an expected output")
        .replace("\r\n", "\n");
        for flags in flag_sets {
            let program = build_with_library(&directory, name, flags);
            let output = Command::new(&program).output().expect("program should run");
            assert_eq!(
                String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
                expected,
                "{name} {flags:?} {output:?}"
            );
            assert!(output.status.success(), "{name} {flags:?} {output:?}");
        }
    }
    let _ = fs::remove_dir_all(directory);
}

#[test]
fn native_callbacks_keep_their_roots_while_other_threads_collect() {
    let directory = library_directory("callbacks");
    let program = build_with_library(
        &directory,
        "library_callback_gc",
        &[
            "--gc=generational",
            "--gc-stress",
            "--gc-poison",
            "--gc-verify",
            "--gc-log",
        ],
    );
    for owners in [1, 2, 8] {
        let output = Command::new(&program)
            .arg(owners.to_string())
            .output()
            .expect("run the callback probe");
        let log = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{owners} owners: {log}");
        assert_eq!(output.stdout, b"ok\n", "{owners} owners: {log}");
        let count = |key: &str| {
            log.split_whitespace()
                .find_map(|word| word.strip_prefix(key))
                .and_then(|n| n.parse::<u64>().ok())
                .unwrap_or_else(|| panic!("no {key} in {log}"))
        };
        assert!(
            count("collections=") > 0 && count("slow_loads=") > 0,
            "{log}"
        );
        assert_eq!(count("old_pin_scopes=") + count("young_pin_scopes="), 0);
    }
    fs::remove_dir_all(directory).unwrap();
}

#[test]
fn a_function_given_to_c_ends_with_the_call() {
    let directory = library_directory("late");
    let program = build_with_library(&directory, "library_late", &[]);
    let output = Command::new(&program).output().expect("program should run");
    assert!(!output.status.success());
    let message = String::from_utf8_lossy(&output.stderr).into_owned();
    assert!(
        message.contains("a library called a function after the call it was given to"),
        "{message}"
    );
    let _ = fs::remove_dir_all(directory);
}

// The list of calls ends where the library called the function.
#[cfg(target_os = "linux")]
#[test]
fn an_error_in_a_function_given_to_c_says_where_it_is() {
    let source = r#"extern "libc.so.6" def search(key: Long, base: Long, n: Long, size: Long, f: (Long, Long) => Int): Long = "bsearch"
val xs = Array#fromList([1])
def look(place: Int): Int = {
  println("asked")
  xs[place]
}
def ask(place: Int): Int = {
  search(1L, 4096L, 4L, 4L, (a: Long, b: Long) => {
    val found = look(place)
    found + 1
  })
  place + 1
}
println(ask(-1))
"#;
    let directory = library_directory("error");
    let path = directory.join("error.kl");
    fs::write(&path, source).expect("source should be written");
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let name = path.display();
    assert_eq!(
        String::from_utf8_lossy(&output.stderr),
        format!(
            "{name}:5:3: look: index -1 is out of range for an array of size 1\n  \
             at {name}:9:17 in ask\n  at {name}:1:1 in search\n"
        )
    );
    assert!(!output.status.success());
    let _ = fs::remove_dir_all(directory);
}

#[test]
fn a_foreign_type_that_cannot_cross_is_an_error() {
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["-e", "extern \"c\" def f(x: Boolean): Int\n1"])
        .output()
        .expect("klassic should run");
    assert!(!output.status.success());
    let program =
        "record Name { text: String }\nextern \"c\" def f(x: Name): Int\nf(Name { text = \"a\" })";
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["-e", program])
        .output()
        .expect("klassic should run");
    let message = String::from_utf8_lossy(&output.stderr).into_owned();
    assert!(message.contains("which holds numbers only"), "{message}");
}

#[test]
fn a_binary_module_relocates_a_callback_passed_to_c() {
    let directory = library_directory("binary-callback");
    let library = fixture_library(&directory);
    let source = directory.join("iterator.kl");
    fs::write(
        &source,
        r#"module iterator
record Point { x: Double; y: Double }
extern "@LIBRARY@" def add(a: Point, b: Point): Point = "point_add"
export def xSum(): Double =
  add(Point { x = 1.5; y = 2.0 }, Point { x = 0.25; y = -4.0 }).x
extern "@LIBRARY@" def each(n: Int, f: (Int) => Unit): Unit
export def tally(n: Int): Int = {
  mutable total = 2
  each(n, (i) => { total += i })
  total
}
"#
        .replace("@LIBRARY@", &library),
    )
    .unwrap();
    fs::write(
        directory.join("main.kl"),
        "import iterator\nprintln(tally(5))\nprintln(tally(3))\nprintln(xSum())\n",
    )
    .unwrap();
    let build = |args: &[&str]| {
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .current_dir(&directory)
            .args(["build", "--no-cache", "--explain-rebuild"])
            .args(args)
            .output()
            .unwrap();
        let log = String::from_utf8_lossy(&output.stderr).into_owned();
        assert!(output.status.success(), "{log}");
        log
    };
    let app = directory.join("consumer.exe");
    let args = ["main.kl", "-o", "consumer.exe"];
    build(&args);
    let clean = fs::read(&app).unwrap();
    fs::remove_file(&app).unwrap();
    build(&["--emit-module", "iterator.kl"]);
    fs::remove_file(source).unwrap();
    let log = build(&args);
    let relevant = log
        .lines()
        .filter(|l| l.contains("iterator") || l.contains("$passed"))
        .collect::<Vec<_>>();
    assert!(
        log.contains("reuse native object __mod_iterator__each"),
        "{relevant:?}"
    );
    assert!(clean == fs::read(&app).unwrap(), "{relevant:?}");
    let output = Command::new(app).current_dir(&directory).output().unwrap();
    assert!(output.status.success(), "{output:?}");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
        "12\n5\n1.75\n"
    );
    fs::remove_dir_all(directory).unwrap();
}
