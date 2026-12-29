//! `klassic profile`: where the time and the memory of a program went.

use std::path::PathBuf;
use std::process::{Command, Output};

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

fn klassic(arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(arguments)
        .output()
        .expect("klassic starts")
}

fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).replace("\r\n", "\n")
}

/// The numbers in front of `name` in the table that begins with `title`.
fn shares(report: &str, title: &str, name: &str) -> Vec<f64> {
    let table = report.split(title).nth(1).expect(report);
    let line = table.lines().find(|line| line.contains(name));
    let line = line.unwrap_or_else(|| panic!("no {name} in {report}"));
    let numbers = line
        .split_whitespace()
        .map_while(|word| word.strip_suffix('%'));
    numbers.map(|number| number.parse().expect(line)).collect()
}

#[test]
fn the_report_names_functions_and_lines() {
    let directory = Directory::new("profile");
    directory.write(
        "words.kl",
        r#"module words
import std.list

export def repeated(n: Int): String = {
  val words = range(0, n).map((i) => "word" + i)
  words.join(" ")
}
"#,
    );
    let program = directory.write(
        "busy.kl",
        r#"import std.list
import words

def remainder(n: Int): Int = {
  mutable left = 1
  foreach(i in range(0, n)) {
    left = (left * 31 + i) % 1000003
  }
  left
}

def work(rounds: Int): Int = if(rounds == 0) 0 else remainder(1000000) % 2 + work(rounds - 1)

println(work(300) >= 0)
mutable size = 0
foreach(i in range(0, 20)) {
  size += repeated(5000).length()
}
println(size + " " + CommandLine#args()[0])
Process#exit(3)
"#,
    );
    let (time, memory) = (directory.0.join("time"), directory.0.join("memory"));
    let output = klassic(&[
        "profile",
        "--stacks",
        &time.display().to_string(),
        "--stacks-memory",
        &memory.display().to_string(),
        &program,
        "--stacks",
    ]);
    let report = text(&output.stderr);
    assert_eq!(output.status.code(), Some(3), "{report}");
    assert_eq!(text(&output.stdout), "true\n877780 --stacks\n");

    let in_remainder = shares(&report, "\nTime:", "  remainder");
    assert!(in_remainder[0] > 50.0, "{report}");
    let in_work = shares(&report, "\nTime:", "  work");
    assert!(in_work[0] < 10.0 && in_work[1] > 50.0, "{report}");
    assert!(
        shares(&report, "\nTime:", "busy.kl:7  left")[0] > 40.0,
        "{report}"
    );

    let by_module = shares(&report, "\nAllocated:", "  repeated");
    assert!(by_module[1] > 50.0, "{report}");
    let line = shares(&report, "\nAllocated:", "words.kl:5  val words");
    assert!(line[0] > 30.0, "{report}");

    let time = std::fs::read_to_string(time).expect("the stacks are written");
    // Which of the calls are met depends on when the clock's thread starts.
    let whole = |stack: &str| {
        let work = stack.strip_prefix("main;");
        let work = work.and_then(|calls| calls.split_once("remainder "));
        work.is_some_and(|(calls, _)| calls.len() > 5 && calls.replace("work;", "").is_empty())
    };
    assert!(time.lines().any(whole), "{time}");
    let memory = std::fs::read_to_string(memory).expect("the stacks are written");
    assert!(memory.contains("main;repeated"), "{memory}");
}

/// Threads, errors that are received and one that is not, and a collection
/// before each allocation.
#[test]
fn a_program_runs_as_without_the_profiler() {
    let directory = Directory::new("profile-threads");
    let program = directory.write(
        "threads.kl",
        r#"import std.list
import std.result

def depth(n: Int): Int = if(n == 0) 0 else 1 + depth(n - 1)

def parts(n: Int): List<String> = {
  mutable all: List<String> = []
  foreach(i in range(0, n)) {
    all = ("part " + i) #cons all
  }
  all
}

val lock = [1.5 2.5]
thread(() => {
  FileOutput#write(CommandLine#args()[0], parts(300).size().toString())
})
println(depth(2000))
println(attempt(() => parts(5)[7]).isErr())
sleep(30)
println(lock)
println(parts(300)[300])
"#,
    );
    let written = directory.0.join("written").display().to_string();
    for options in [&["profile"][..], &["--gc-stress", "profile"]] {
        let arguments = [options, &[&program, &written]].concat();
        let output = klassic(&arguments);
        let errors = text(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{errors}");
        assert_eq!(text(&output.stdout), "2000\ntrue\n[1.5, 2.5]\n", "{errors}");
        let failed = errors.find("threads.kl:22:9: index out of range");
        let report = errors.find("\nTime: ");
        assert!(failed.is_some() && failed < report, "{errors}");
    }
}
