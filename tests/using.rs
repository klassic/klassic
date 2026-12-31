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
instance Disposable<Handle> where {
  def dispose(h: Handle): Unit = println("close " + h.name)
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


def appendAndFail(): Int = using (val output = appendFile(path)) {
  output.write(" second")
  fail("interrupted")
}
println(attempt(() => appendAndFail()))
println(using (val file = openFile(path)) { file.readAll() })
"#;
    succeeds(source, &[], "first\nErr(interrupted)\nfirst second\n");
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
instance Disposable<Int> where { def dispose(x: Int): Unit = fail("close") }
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
        ("using (42) { println(1) }", "Disposable"),
        (
            "record Bad { close: Int }\nusing (Bad { close = 1 }) { println(1) }",
            "Disposable",
        ),
        (
            "extension (this: Int) { def close(n: Int): Unit = println(n) }\nusing (1) { println(1) }",
            "Disposable",
        ),
        (
            "extension (this: Int) { def close(): Int = this }\nusing (1) { println(1) }",
            "Disposable",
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

#[test]
fn auto_scope_and_generic_disposal() {
    succeeds(
        &(HANDLE.to_owned()
            + r#"
def scoped<'a>(resource: 'a): Int where Disposable<'a> = {
  auto first = resource
  auto second: Handle = acquire("two")
  42
}
println(scoped(acquire("one")))
def broken(): Int = {
  auto a = acquire("ok")
  auto b = acquire("missing")
  1
}
println(attempt(() => broken()))
"#),
        &[],
        "open one\nopen two\nclose two\nclose one\n42\nopen ok\nopen missing\nclose ok\nErr(not acquired)\n",
    );
}

#[test]
fn reject_resource_escape() {
    for source in [
        "val bad = using (val h = acquire(\"x\")) { h }",
        "val bad = { auto h = acquire(\"x\"); val alias = h; alias }",
        "val bad = { auto h = acquire(\"x\"); () => h.name }",
        "val h = acquire(\"x\")\nusing (h) { () }\nprintln(h.name)",
        "val h = acquire(\"x\")\nval alias = h\nusing (h) { () }",
        "using (val h = acquire(\"x\")) { using(h) { () } }",
        "mutable outside = acquire(\"x\")\nusing (val h = acquire(\"y\")) { outside = h }",
        "def identity<'a>(v: 'a): 'a = v\nval bad = using (val h = acquire(\"y\")) { identity(h) }",
        "def wrong(): Handle = { auto x = acquire(\"x\"); return x }",
        "mutable outside = acquire(\"x\")\ndef keep(x: Handle): Unit = { outside = x }\nusing (val h = acquire(\"y\")) { keep(h) }",
        "using (val h = acquire(\"x\")) { dispose(h) }",
    ] {
        let (status, _, err) = run(&(HANDLE.to_owned() + source), &["check"]);
        assert!(
            status == 1 && err.contains("resource") && err.contains("main.kl:"),
            "{source}\n{status} {err}"
        );
    }
}

#[test]
fn local_borrows_and_immediate_callbacks_are_safe() {
    succeeds(
        &(HANDLE.to_owned()
            + r#"
def read(h: Handle, n: Int): String = if(n == 0) h.name else read(h, n-1)
def now(f: () => String): String = f()
def apply(h: Handle, f: (Handle) => String): String = f(h)
extension (this: Handle) { def label(): String = read(this, 2) }
def work(): String = {
  auto h = acquire("safe")
  val here: Array<Handle> = Array#empty()
  here.push(h)
  val alias = h
  now(() => alias.label()) + apply(h, (a) => a.name)
}
println(work())
"#),
        &[],
        "open safe\nclose safe\nsafesafe\n",
    );
}

#[test]
fn resource_stores_callbacks_and_disposer_are_checked() {
    let prelude = HANDLE.to_owned()
        + r#"
val kept: Array<Handle> = Array#empty()
mutable later = () => "empty"
def save(f: () => String): Unit = { later = f }
def apply(h: Handle, f: (Handle) => Unit): Unit = f(h)
def put(xs: Array<Handle>, x: Handle): Unit = xs.push(x)
def relay(x: Handle): Unit = put(kept,x)
record Boxed { item: Handle }
extension (this: Handle) { def remember(): Unit = relay(this) }
"#;
    for body in [
        "kept.push(h)",
        "put(kept, h)",
        "h.remember()",
        "val xs: Array<Handle> = Array#empty(); xs.push(h); xs",
        "save(() => h.name)",
        "apply(h, (x) => kept.push(x))",
        "Boxed { item = h }",
        "[h]",
        "val alias = h; later = () => alias.name",
    ] {
        let src = format!("{prelude}\nval answer = using (val h = acquire(\"x\")) {{ {body} }}");
        let (code, _, err) = run(&src, &["check"]);
        assert!(
            code == 1 && err.contains("resource"),
            "{body}: {code} {err}"
        );
    }
    let src = r#"
record Leaky { name: String }
mutable saved = Leaky { name = "" }
instance Disposable<Leaky> where { def dispose(x: Leaky): Unit = { saved = x } }
using (val x = Leaky { name = "leak" }) { () }
"#;
    let (code, _, err) = run(src, &["check"]);
    assert!(code == 1 && err.contains("resource"), "{code} {err}");
}

#[test]
fn disposal_failure_still_unwinds_outer_resources() {
    succeeds(
        r#"import std.result
record R { name: String }
instance Disposable<R> where {
  def dispose(h: R): Unit = {
    println(h.name)
    if(h.name == "inner") fail("dispose")
  }
}
println(attempt(() => { auto x = R { name = "outer" }; auto y = R { name = "inner" }; fail("body") }))
"#,
        &[],
        "inner\nouter\nErr(dispose)\n",
    );
}

#[test]
fn global_capture_and_loop_reentry_require_fresh_ownership() {
    for source in [
        "mutable keep=acquire(\"x\")\ndef alias():Handle = {val x=acquire(\"y\"); keep=x; x}\nusing(val x=alias()){()}",
        "val y=using(val h=acquire(\"x\")){mutable x=acquire(\"y\"); val f=()=>x.name; x=h; f}",
        "def own(x:Handle):Unit={auto y=x;()}\nval h=acquire(\"x\")\nval alias=h\nown(h)",
        "val h = acquire(\"x\")\ndef get(): Handle = h\nusing(h){()}\nprintln(get().name)",
        "val h = acquire(\"x\")\nforeach(n in [1 2]) {using(h){()}}",
        "using(val x=acquire(\"x\")){thread(() => println(x.name))}",
    ] {
        let (code, _, err) = run(&(HANDLE.to_owned() + source), &["check"]);
        assert!(
            code == 1 && err.contains("resource"),
            "{source}\n{code} {err}"
        );
    }
}

#[test]
fn generic_method_obligations_follow_the_selected_instance() {
    let source = HANDLE.to_owned()
        + r#"
typeclass View<'a> where { view: ('a) => String }
mutable saved = Handle {name = "old"}
instance View<Handle> where { def view(h: Handle): String = h.name }
def render<'a>(x: 'a): String where View<'a> = view(x)
println(using(val x=acquire("x")){render(x)})
"#;
    succeeds(&source, &[], "open x\nclose x\nx\n");
    let changed = source.replace("= h.name }", "= {saved = h; h.name} }");
    let (code, _, err) = run(&changed, &["check"]);
    assert!(code == 1 && err.contains("resource"), "{code} {err}");
}

#[test]
fn ownership_is_checked_per_path_and_across_arguments() {
    let scalar = r#"instance Disposable<Int> where {def dispose(x: Int): Unit = println(x)}
val x = 1
using(x){()}
println(x)"#;
    let sibling = HANDLE.to_owned()
        + r#"
def run(h: Handle, k: () => String): String = { auto x = h; k() }
val h = acquire("h")
println(run(h, () => h.name))
"#;
    for source in [scalar, &sibling] {
        let (code, _, err) = run(source, &["check"]);
        assert!(code == 1 && err.contains("resource"), "{code} {err}");
    }
    succeeds(
        &(HANDLE.to_owned()
            + r#"
def choose(flag: Boolean): Unit = {
  val h = acquire("scope")
  if(flag) { using (h) { () } } else { using (h) { () } }
}
choose(true)
choose(false)
"#),
        &[],
        "open scope\nclose scope\nopen scope\nclose scope\n",
    );
}
