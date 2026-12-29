//! Resource lifetimes at the CLI, including exits from a native call.
use std::fs;
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

fn run(source: &str, options: &[&str]) -> (i32, String, String) {
    static NEXT: AtomicUsize = AtomicUsize::new(0);
    let directory = std::env::temp_dir().join(format!(
        "klassic-using-{}-{}",
        std::process::id(),
        NEXT.fetch_add(1, Ordering::Relaxed)
    ));
    fs::create_dir(&directory).expect("test directory");
    fs::write(directory.join("main.kl"), source).expect("test source");
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .current_dir(&directory)
        .args(options)
        .arg("main.kl")
        .output()
        .expect("klassic should run");
    fs::remove_dir_all(&directory).expect("remove test files");
    let text = |bytes| String::from_utf8(bytes).unwrap().replace("\r\n", "\n");
    (
        output.status.code().expect("klassic should exit normally"),
        text(output.stdout),
        text(output.stderr),
    )
}

fn succeeds(source: &str, options: &[&str], expected: &str) {
    let (status, stdout, stderr) = run(source, options);
    assert_eq!(status, 0, "{stderr}");
    assert_eq!(stdout, expected, "{stderr}");
}

const HANDLE: &str = r#"import std.result

record Handle { name: String }
extension (this: Handle) {
  def close(): Unit = println("close " + this.name)
}

def acquire(name: String): Handle = {
  println("open " + name)
  if(name == "missing") fail("not acquired")
  Handle { name }
}
"#;

#[test]
fn using_evaluates_once_and_preserves_the_body_value_and_outer_binding() {
    let source = HANDLE.to_owned()
        + r#"
val item = "outside"
val answer = using (val item: Handle = acquire(item)) {
  using (acquire("inner")) { item.name + "!" }
}
println(answer)
println(item)
mutable chosen = Handle { name = "original" }
using (chosen) {
  chosen = Handle { name = "replacement" }
}
println(chosen.name)
"#;
    let expected = "open outside\nopen inner\nclose inner\nclose outside\noutside!\noutside\n\
                    close original\nreplacement\n";
    for options in [&[][..], &["--gc-stress", "--gc-verify"]] {
        succeeds(&source, options, expected);
    }
}

#[test]
fn using_closes_real_files_and_flushes_pending_writes() {
    let source = r#"import std.file
import std.result.{attempt, fail, isErr}

val path = "small.txt"
using (val output = createFile(path)) { output.write("first") }
val input = openFile(path)
val text = using (input) { input.readAll() }
println(text)
println(isErr(attempt(() => input.position())))

def appendAndFail(): Int = using (val output = appendFile(path)) {
  output.write(" second")
  fail("interrupted")
}
println(attempt(() => appendAndFail()))
println(using (val file = openFile(path)) { file.readAll() })
"#;
    succeeds(source, &[], "first\ntrue\nErr(interrupted)\nfirst second\n");
}

#[test]
fn using_closes_on_return_break_and_continue_in_order() {
    let source = HANDLE.to_owned()
        + r#"
def early(): String = {
  using (acquire("outer")) {
    using (val h = acquire("inner")) { return h.name + "!" }
  }
  "unreached"
}
println(early())
foreach(i in [1 2 3 4]) {
  using (acquire("loop " + i)) {
    if(i == 2) continue
    if(i == 3) break
    println("body")
  }
  println("after")
}
"#;
    succeeds(
        &source,
        &[],
        "open outer\nopen inner\nclose inner\nclose outer\ninner!\n\
         open loop 1\nbody\nclose loop 1\nafter\n\
         open loop 2\nclose loop 2\nopen loop 3\nclose loop 3\n",
    );
}

#[test]
fn only_acquired_handles_close_when_an_error_is_caught() {
    let source = HANDLE.to_owned()
        + r#"
def work(name: String): Int = using (acquire("outer")) {
  using (val h = acquire(name)) {
    println("body " + h.name)
    fail("body failed")
  }
}
println(attempt(() => work("missing")))
println(attempt(() => work("inner")))
"#;
    succeeds(
        &source,
        &[],
        "open outer\nopen missing\nclose outer\nErr(not acquired)\n\
         open outer\nopen inner\nbody inner\nclose inner\nclose outer\nErr(body failed)\n",
    );
}

#[test]
fn uncaught_errors_close_handles_before_the_enclosing_finally() {
    let source = HANDLE.to_owned()
        + r#"
{
  using (acquire("outer")) {
    using (acquire("inner")) { fail("uncaught") }
  }
} finally { println("done") }
"#;
    let (status, stdout, stderr) = run(&source, &[]);
    assert_eq!(status, 1, "{stderr}");
    assert_eq!(
        stdout,
        "open outer\nopen inner\nclose inner\nclose outer\ndone\n"
    );
    assert!(stderr.contains("uncaught"), "{stderr}");
}

#[test]
fn finally_and_cleanup_keep_the_same_value_and_exit_behavior() {
    for keyword in ["cleanup", "finally"] {
        let source = r#"
val n = { 42 } cleanup { println("normal") }
println(n)
def early(): Int = ({ return 7 }) cleanup { println("early") }
println(early())
"#
        .replace("cleanup", keyword);
        succeeds(&source, &[], "normal\n42\nearly\n7\n");
    }
}

#[test]
fn contextual_names_remain_values_in_collections() {
    succeeds(
        "val finally = 2\nprintln([1 finally 3])",
        &[],
        "[1, 2, 3]\n",
    );
    succeeds("def finally() = 2\nprintln([1 finally()])", &[], "[1, 2]\n");
}

#[test]
fn a_failing_close_propagates_like_a_failing_finally() {
    let source = r#"import std.result
extension (this: Int) { def close(): Unit = fail("close") }
println(attempt(() => using (1) { 42 }))
println(attempt(() => using (1) { fail("body") }))
println(attempt(() => { fail("body") } finally { fail("close") }))
"#;
    succeeds(source, &[], "Err(close)\nErr(close)\nErr(close)\n");
}

#[test]
fn using_checks_scope_binding_type_and_the_close_call() {
    for (source, expected) in [
        (
            "using (val h = acquire(\"x\")) { println(h.name) }\nprintln(h)",
            "undefined variable",
        ),
        (
            "using (val h: Handle = 42) { println(h.name) }",
            "type mismatch",
        ),
        ("using (42) { println(1) }", "close"),
        (
            "record Bad { close: Int }\nusing (Bad { close = 1 }) { println(1) }",
            "close",
        ),
        (
            "extension (this: Int) { def close(n: Int): Unit = println(n) }\nusing (1) { println(1) }",
            "close",
        ),
        (
            "extension (this: Int) { def close(): Int = this }\nusing (1) { println(1) }",
            "Unit",
        ),
    ] {
        let (status, stdout, stderr) = run(&(HANDLE.to_owned() + source + "\n"), &["check"]);
        assert_eq!(status, 1, "{source}\n{stderr}");
        assert!(stdout.is_empty(), "{source}\n{stdout}");
        assert!(
            stderr
                .lines()
                .any(|line| line.contains("main.kl:") && line.contains(expected)),
            "{source}\nexpected {expected} in the diagnostic\n{stderr}"
        );
    }
}
