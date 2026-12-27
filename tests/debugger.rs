//! Programs in gdb and lldb: what `klassic debug` and its script show, and what
//! `klassic dap` tells an editor.
//!
//! The debugger has to be installed: gdb on Linux and Windows, lldb on macOS.

use std::io::{BufRead, BufReader, Write};
use std::path::PathBuf;
use std::process::{Child, ChildStdin, Command, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::time::{Duration, Instant};

/// A debugger that waits for something else than what it is told would wait
/// for ever.
const LONGEST: Duration = Duration::from_secs(120);

struct Directory(PathBuf);

impl Directory {
    fn new(name: &str) -> Self {
        let directory = std::env::temp_dir().join(format!("klassic-{name}-{}", std::process::id()));
        std::fs::create_dir_all(&directory).expect("a directory");
        Self(directory)
    }

    /// Run `command` with this input, and answer everything it writes.
    fn run(&self, command: &mut Command, input: &str) -> String {
        let path = self.0.join("output");
        let output = std::fs::File::create(&path).expect("a file");
        let errors = output.try_clone().expect("the same file");
        let mut child = command
            .stdin(Stdio::piped())
            .stdout(output)
            .stderr(errors)
            .spawn()
            .unwrap_or_else(|error| panic!("{command:?}: {error}"));
        // It may have ended without reading this.
        let _ = child
            .stdin
            .take()
            .expect("a pipe")
            .write_all(input.as_bytes());
        let begin = Instant::now();
        while child.try_wait().expect("a child").is_none() {
            if begin.elapsed() > LONGEST {
                let _ = child.kill();
                let _ = child.wait();
                let shown = std::fs::read(&path).expect("the file is there");
                let shown = String::from_utf8_lossy(&shown);
                panic!("{command:?} does not end:\n{shown}");
            }
            std::thread::sleep(Duration::from_millis(20));
        }
        let shown = std::fs::read(&path).expect("the file is there");
        String::from_utf8_lossy(&shown).replace("\r\n", "\n")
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
    let mut command = klassic(directory);
    command
        .args(options)
        .args(["debug", "--with", "gdb", program, "an argument"]);
    let commands = [commands, &["kill", "quit", ""]].concat();
    directory.run(&mut command, &commands.join("\n"))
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
    directory.run(lldb.args(["--", &executable, "an argument"]), "")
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

/// lldb has a word of its own for this.
#[cfg(not(target_os = "macos"))]
const EMPTY: &str = "empty = []";
#[cfg(target_os = "macos")]
const EMPTY: &str = "empty = NULL";

fn assert_shows(shown: &str, expected: &[&str]) {
    for value in expected {
        let found = shown.lines().any(|line| line.ends_with(value));
        assert!(found, "`{value}` is missing in\n{shown}");
    }
}

/// All variables are read at the end. `klassic debug` keeps the others as well,
/// but the test for lldb runs what `klassic build` makes, where the collector
/// may take what no one reads any more.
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
val point = Point { x = 1; y = 2.5 }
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
val flags = Array#fromList([true false true])
val bytes = Array#fromList([0BY 200BY 255BY])
val shorts = Array#fromList([int16(-300) int16(7)])
val ints = Array#fromList([-70000 70000 3])
val longs = Array#fromList([-5000000000L 1L])
val floats = Array#fromList([0.5F -2.0F])
val found = ages.get("k")
val lost = ages.get("zz")
val flag = true
val wholes = [-3 2305843009213693951L 2305843009213693952L -9223372036854775808L]
val reals = [0.0 -0.0 -1.5 1.0e300 -1.0e-300]
val truths = (true, false)
mutable total = 0
foreach(x in digits) { total = total + x }
val add = (x: Int) => x + total
println(add(1))
println(area(point, 4))
println("#{made} #{empty} #{names} #{nested} #{pair} #{circle} #{nothing} #{tree}")
println("#{wholes} #{reals} #{truths}")
println("#{numbers.size()} #{words.size()} #{found} #{lost == null} #{flag}")
println("#{flags.size()} #{bytes.size()} #{shorts.size()} #{ints.size()}")
println("#{longs.size()} #{floats.size()}")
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
                "point = Point { x = 1; y = 2.5 }",
                r#"made = record { a: 1; b: "x, y" }"#,
                EMPTY,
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
                "flags = Array#fromList([true, false, true])",
                "bytes = Array#fromList([0, 200, 255])",
                "shorts = Array#fromList([-300, 7])",
                "ints = Array#fromList([-70000, 70000, 3])",
                "longs = Array#fromList([-5000000000, 1])",
                "floats = Array#fromList([0.5, -2.0])",
                "found = 1",
                "lost = null",
                "flag = true",
                "wholes = [-3, 2305843009213693951, 2305843009213693952, -9223372036854775808]",
                "reals = [0.0, -0.0, -1.5, 1e+300, -1e-300]",
                "truths = (true, false)",
                "total = 10",
            ],
        );
        let arguments = "area(p=Point { x = 1; y = 2.5 }, k=4)";
        let spaced = "area (p=Point { x = 1; y = 2.5 }, k=4)";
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

const RECORDS: &str = "record Point { x: Double; y: Double }
def turn(n: Int): Double = {
  mutable p = Point { x = 1.0; y = 2.0 }
  mutable i = 0
  while(i < n) {
    p = Point { x = p.y + 1.0; y = p.x }
    i += 1
    val rest = 10 / (4 - i)
  }
  p.x
}
println(turn(9))
";

/// The fields of the record are variables of their own in the loop.
#[test]
fn a_record_in_a_loop_shows_its_fields() {
    let directory = Directory::new("debug-records");
    let program = directory.write("records.kl", RECORDS);
    let shown = debug(&directory, &[], &program, &["run", LOCALS]);
    assert_shows(&shown, &["i = 4", "p.x = 3", "p.y = 4"]);
    // The debugger prints lines of the source as well.
    let whole = ["p = ", "(Point) p = "];
    let shows_whole = |line: &str| whole.iter().any(|start| line.starts_with(start));
    assert!(!shown.lines().any(shows_whole), "{shown}");
}

/// An editor that talks to `klassic dap`. Messages are searched as text, whose
/// members come in the debugger's order.
struct Editor {
    adapter: Child,
    input: ChildStdin,
    messages: Receiver<String>,
    /// What went over the wire, in both directions.
    seen: String,
    errors: PathBuf,
    sent: usize,
}

fn read_message(input: &mut impl BufRead) -> Option<String> {
    let mut length = 0;
    loop {
        let mut line = String::new();
        if input.read_line(&mut line).ok()? == 0 {
            return None;
        }
        match line.trim().split_once(": ") {
            Some((_, value)) => length = value.parse().ok()?,
            None => break,
        }
    }
    let mut body = vec![0; length];
    input.read_exact(&mut body).ok()?;
    String::from_utf8(body).ok()
}

impl Editor {
    fn new(directory: &Directory) -> Self {
        let errors = directory.0.join("errors");
        let mut adapter = klassic(directory)
            .arg("dap")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(std::fs::File::create(&errors).expect("a file"))
            .spawn()
            .expect("klassic starts");
        let mut output = BufReader::new(adapter.stdout.take().expect("a pipe"));
        let (sender, messages) = channel();
        std::thread::spawn(move || {
            while let Some(message) = read_message(&mut output) {
                if sender.send(message).is_err() {
                    break;
                }
            }
        });
        let mut editor = Self {
            input: adapter.stdin.take().expect("a pipe"),
            messages,
            seen: String::new(),
            errors,
            adapter,
            sent: 0,
        };
        let initialized = editor.request(
            "initialize",
            r#"{"adapterID": "klassic", "pathFormat": "path"}"#,
        );
        assert_eq!(member(&initialized, "success"), "true", "{initialized}");
        editor
    }

    fn send(&mut self, command: &str, arguments: &str) -> String {
        self.sent += 1;
        let sent = self.sent;
        let body = format!(
            r#"{{"seq": {sent}, "type": "request", "command": "{command}", "arguments": {arguments}}}"#
        );
        self.seen += &format!("> {body}\n");
        // Whether anyone listens shows when the answer is waited for.
        let _ = write!(self.input, "Content-Length: {}\r\n\r\n{body}", body.len());
        let _ = self.input.flush();
        sent.to_string()
    }

    fn receive(&mut self) -> String {
        match self.messages.recv_timeout(LONGEST) {
            Ok(message) => {
                self.seen += &format!("< {message}\n");
                message
            }
            Err(error) => {
                let errors = std::fs::read(&self.errors).unwrap_or_default();
                let errors = String::from_utf8_lossy(&errors);
                panic!("no message: {error}\n{}\n{errors}", self.seen);
            }
        }
    }

    /// The first message that `is_wanted`. What comes before is lost.
    fn wait(&mut self, is_wanted: impl Fn(&str) -> bool) -> String {
        loop {
            let message = self.receive();
            if is_wanted(&message) {
                return message;
            }
        }
    }

    fn request(&mut self, command: &str, arguments: &str) -> String {
        let number = self.send(command, arguments);
        self.wait(|message| member(message, "request_seq") == number)
    }

    /// Wait until the program stands, and answer the calls it is in.
    fn stopped(&mut self) -> (String, String) {
        let event = self.wait(|message| member(message, "event") == "\"stopped\"");
        let thread = member(&event, "threadId").to_owned();
        let calls = self.request("stackTrace", &format!(r#"{{"threadId": {thread}}}"#));
        (thread, calls)
    }
}

impl Drop for Editor {
    fn drop(&mut self) {
        let _ = self.adapter.kill();
        let _ = self.adapter.wait();
    }
}

/// What stands behind the first `"name":`, if it is a number, a word or a
/// simple string.
fn member<'a>(message: &'a str, name: &str) -> &'a str {
    let Some((_, rest)) = message.split_once(&format!("\"{name}\":")) else {
        return "";
    };
    let rest = rest.trim_start();
    rest[..rest.find([',', '}']).unwrap_or(rest.len())].trim_end()
}

fn quoted(text: &str) -> String {
    format!("\"{}\"", text.replace('\\', "\\\\"))
}

#[test]
fn an_editor_stops_a_program_and_sees_its_variables() {
    let directory = Directory::new("dap");
    let program = directory.write(
        "words.kl",
        r#"def count(words: List<String>): Int = {
  val number = words.size()
  number + 1
}
println(count(["one", "two"]))
val few = [1, 2]
println(few[count(["three"])])
"#,
    );
    let mut editor = Editor::new(&directory);
    let program = quoted(&program);
    let launch = editor.send(
        "launch",
        &format!(r#"{{"program": {program}, "args": []}}"#),
    );
    // The order of an editor, which hears of this before or after the answer.
    let breakpoints =
        format!(r#"{{"source": {{"path": {program}}}, "breakpoints": [{{"line": 3}}]}}"#);
    editor.wait(|message| {
        assert!(!message.contains("was not built"), "{message}");
        member(message, "event") == "\"initialized\""
    });
    let set = editor.request("setBreakpoints", &breakpoints);
    assert!(set.contains("\"verified\""), "{set}");
    editor.send("configurationDone", "{}");

    let (thread, calls) = editor.stopped();
    assert!(
        calls.contains("\"count\"") && calls.contains("\"main\""),
        "{launch}: {calls}"
    );
    let frame = member(&calls, "id").to_owned();
    let scopes = editor.request("scopes", &format!(r#"{{"frameId": {frame}}}"#));
    let mut seen = String::new();
    for scope in scopes.split("\"variablesReference\":").skip(1) {
        let reference: String = scope
            .trim_start()
            .chars()
            .take_while(char::is_ascii_digit)
            .collect();
        let request = format!(r#"{{"variablesReference": {reference}}}"#);
        seen += &editor.request("variables", &request);
    }
    for expected in ["\"words\"", "List<String>", "\"number\"", "\"2\""] {
        assert!(seen.contains(expected), "no {expected} in {seen}");
    }

    let go_on = format!(r#"{{"threadId": {thread}}}"#);
    editor.send("continue", &go_on);
    editor.stopped();
    editor.send("continue", &go_on);
    let (_, calls) = editor.stopped();
    assert!(calls.contains("klassic.error"), "{calls}");
    editor.send("continue", &go_on);
    let exited = editor.wait(|message| member(message, "event") == "\"exited\"");
    assert_eq!(member(&exited, "exitCode"), "1", "{exited}");
}

#[test]
fn an_editor_hears_why_a_program_is_not_built() {
    let directory = Directory::new("dap-error");
    let program = directory.write("wrong.kl", "println(1 + undefined)\n");
    let mut editor = Editor::new(&directory);
    let answer = editor.request("launch", &format!(r#"{{"program": {}}}"#, quoted(&program)));
    assert_eq!(member(&answer, "success"), "false", "{answer}");
    assert!(
        answer.contains("wrong.kl:1:13: undefined variable"),
        "{answer}"
    );
}
