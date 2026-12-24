//! Programs in gdb and lldb: what `klassic debug` and its script show.
//!
//! The debugger has to be installed: gdb on Linux and Windows, lldb on macOS.

use std::io::Write;
use std::path::PathBuf;
use std::process::{Command, Stdio};

struct Directory(PathBuf);

impl Directory {
    fn new(name: &str) -> Self {
        let directory = std::env::temp_dir().join(format!("klassic-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&directory).expect("a directory");
        Self(directory)
    }

    fn write(&self, name: &str, text: &str) -> String {
        let path = self.0.join(name);
        std::fs::write(&path, text).expect("the file is written");
        path.display().to_string()
    }
}

impl Drop for Directory {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

fn klassic(directory: &Directory) -> Command {
    let mut command = Command::new(env!("CARGO_BIN_EXE_klassic"));
    for variable in ["XDG_CACHE_HOME", "LOCALAPPDATA", "HOME"] {
        command.env(variable, &directory.0);
    }
    command
}

/// What the debugger prints for `commands`, for `program` started with
/// `klassic debug` and these options.
#[cfg(not(target_os = "macos"))]
fn debug(directory: &Directory, options: &[&str], program: &str, commands: &[&str]) -> String {
    let mut child = klassic(directory)
        .args(options)
        .args(["debug", "--with", "gdb", program, "an argument"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("klassic starts");
    let mut input = child.stdin.take().expect("a pipe");
    for command in commands.iter().chain(&["kill", "quit"]) {
        writeln!(input, "{command}").expect("gdb reads its commands");
    }
    drop(input);
    let output = child.wait_with_output().expect("gdb ends");
    let text = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
    let errors = String::from_utf8_lossy(&output.stderr);
    format!("{text}\n{errors}")
}

/// `klassic debug` reads the terminal. This gives lldb the same script and its
/// commands as arguments.
#[cfg(target_os = "macos")]
fn debug(directory: &Directory, options: &[&str], program: &str, commands: &[&str]) -> String {
    let script = klassic(directory).args(["debug", "--script"]).output();
    let script = String::from_utf8(script.expect("klassic runs").stdout).expect("a path");
    let executable = directory.0.join("program").display().to_string();
    let build = klassic(directory)
        .args(options)
        .args(["build", program, "-o", &executable])
        .output()
        .expect("klassic runs");
    assert!(build.status.success(), "{build:?}");
    let mut lldb = Command::new("lldb");
    lldb.arg("-b");
    let load = format!("command script import {}", script.trim());
    for command in [load.as_str(), "breakpoint set -n klassic.error"]
        .iter()
        .chain(commands)
    {
        lldb.args(["-o", command]);
    }
    let output = lldb.args(["--", &executable, "an argument"]).output();
    let output = output.expect("lldb runs");
    let text = String::from_utf8_lossy(&output.stdout);
    let errors = String::from_utf8_lossy(&output.stderr);
    format!("{text}\n{errors}")
}

#[cfg(not(target_os = "macos"))]
const LOCALS: &str = "info locals";
#[cfg(target_os = "macos")]
const LOCALS: &str = "frame variable";

#[cfg(not(target_os = "macos"))]
fn stop_in(function: &str) -> String {
    format!("break {function}")
}
#[cfg(target_os = "macos")]
fn stop_in(function: &str) -> String {
    format!("breakpoint set -n {function}")
}

fn assert_shows(shown: &str, expected: &[&str]) {
    for value in expected {
        let found = shown.lines().any(|line| line.ends_with(value));
        assert!(found, "`{value}` is missing in\n{shown}");
    }
}

const VALUES: &str = r##"record Point { x: Int; y: Double }
enum Shape { case Circle(r: Int); case Empty }
enum Tree<a> { case Leaf; case Node(l: Tree<a>, v: a, r: Tree<a>) }
def area(p: Point, k: Int): Double = {
  val twice = k * 2
  val name = "area \"#{k}\"\n"
  val shapes = [Circle(1) Empty]
  println(name)
  p.y * double(twice)
}
val point = #Point(1, 2.5)
val made = record { a: 1; b: "x, y" }
val empty: List<Int> = []
val names = ["a" "b"]
val nested = [[1 2] [3]]
val ages = %["k": 1 "j": 2]
val digits = %(1 2 7)
val pair = (1, "a")
val circle = Circle(3)
val nothing = Empty
val tree = Node(Leaf, "mid", Node(Leaf, "right", Leaf))
val numbers = Array#fromList([1.5 2.5])
val words = Array#fromList(["p" "q"])
val found = ages.get("k")
val lost = ages.get("zz")
val flag = true
mutable total = 0
foreach(x in digits) { total = total + x }
val add = (x: Int) => x + total
println(add(1))
println(area(point, 4))
println("#{made} #{empty} #{names} #{nested} #{pair} #{circle} #{nothing} #{tree}")
println("#{numbers.size()} #{words.size()} #{found} #{lost == null} #{flag}")
"##;

/// Whether or not the collector has moved what the variables refer to.
#[test]
fn variables_are_shown_as_klassic_writes_them() {
    let directory = Directory::new("debug-values");
    let program = directory.write("values.kl", VALUES);
    let stop = stop_in("area");
    let commands = [
        stop.as_str(),
        "run",
        "next",
        "next",
        "next",
        LOCALS,
        "up",
        LOCALS,
    ];
    for options in [&[][..], &["--gc-stress", "--gc-hard-max=201326592"]] {
        let shown = debug(&directory, options, &program, &commands);
        assert_shows(
            &shown,
            &[
                "twice = 8",
                r#"name = "area \"4\"\n""#,
                "shapes = [Circle(1), Empty]",
                "point = #Point(1, 2.5)",
                r#"made = record { a: 1; b: "x, y" }"#,
                "empty = []",
                r#"names = ["a", "b"]"#,
                "nested = [[1, 2], [3]]",
                r#"ages = %["k": 1, "j": 2]"#,
                "digits = %(1, 2, 7)",
                r#"pair = (1, "a")"#,
                "circle = Circle(3)",
                "nothing = Empty",
                r#"tree = Node(Leaf, "mid", Node(Leaf, "right", Leaf))"#,
                "numbers = Array#fromList([1.5, 2.5])",
                r#"words = Array#fromList(["p", "q"])"#,
                "found = 1",
                "lost = null",
                "flag = true",
                "total = 10",
            ],
        );
        let arguments = "area(p=#Point(1, 2.5), k=4)";
        let spaced = "area (p=#Point(1, 2.5), k=4)";
        assert!(
            shown.contains(arguments) || shown.contains(spaced),
            "{shown}"
        );
    }
}

const LOOP: &str = "def spin(n: Int): Int = {
  mutable i = 0
  mutable sum = 0
  mutable x = 1.5
  while(i < n) {
    val square = i * i
    sum = sum + square * 1000000
    x = x + 0.5
    i = i + 1
  }
  sum + int(x)
}
println(spin(3000))
";

/// The loop has its variables in registers, which are lost by the time the
/// error is reported.
#[test]
fn an_error_in_a_loop_shows_its_variables() {
    let directory = Directory::new("debug-loop");
    let program = directory.write("loop.kl", LOOP);
    let shown = debug(&directory, &[], &program, &["run", LOCALS]);
    assert_shows(
        &shown,
        &["i = 19", "sum = 2109000000", "square = 361", "x = 11"],
    );
    assert!(shown.contains("integer overflow"), "{shown}");
}
