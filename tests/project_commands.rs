//! `klassic check`, `klassic test`, `klassic fmt`, and the commands about
//! projects and packages.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

#[path = "../src/json.rs"]
#[allow(dead_code)]
mod json;

/// A directory with these files, removed when the test is done.
struct Project(PathBuf);

impl Project {
    fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let root =
            std::env::temp_dir().join(format!("klassic-project-{}-{name}", std::process::id()));
        for (path, text) in files {
            let path = root.join(path);
            fs::create_dir_all(path.parent().expect("file in the project"))
                .expect("directory should be created");
            fs::write(path, text).expect("source should write");
        }
        Self(root)
    }

    /// The exit code, standard output and standard error of `klassic args`.
    fn run(&self, args: &[&str]) -> (Option<i32>, String, String) {
        self.run_in("", args)
    }

    fn run_in(&self, directory: &str, args: &[&str]) -> (Option<i32>, String, String) {
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(args)
            .current_dir(self.0.join(directory))
            .output()
            .expect("klassic should run");
        let text = |bytes: &[u8]| {
            String::from_utf8_lossy(bytes)
                .replace("\r\n", "\n")
                .replace('\\', "/")
        };
        (
            output.status.code(),
            text(&output.stdout),
            text(&output.stderr),
        )
    }

    fn path(&self) -> &Path {
        &self.0
    }

    // Read the original bytes. Normalizing path separators would also
    // replace the backslashes in JSON escapes.
    fn test_json(&self, args: &[&str], code: i32) -> json::Json {
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .current_dir(self.path())
            .args(["test", "--json"])
            .args(args)
            .output()
            .unwrap();
        assert_eq!(output.status.code(), Some(code), "{output:?}");
        let stdout = String::from_utf8(output.stdout).unwrap();
        assert_eq!(stdout.lines().count(), 1, "{stdout}");
        json::Json::parse(&stdout).expect("one JSON report")
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

const TEXT_MODULE: &str = "module util.text\nimport util.mark\n\
     export def shout(s: String): String = marked(s) + \"!\"\n\
     @test def shouts() = assertResult(\"a?!\")(shout(\"a\"))\n";
const MARK_MODULE: &str = "module util.mark\nexport def marked(s: String): String = s + \"?\"\n";

/// What one file defines is unknown in the next, before its own definition
/// of the name as well.
/// `errors` without the lines of the source shown below each of them.
fn messages(errors: &str) -> String {
    errors
        .lines()
        .filter(|line| {
            let line = line.trim_start().trim_start_matches(char::is_numeric);
            !line.trim_start().starts_with("| ")
        })
        .flat_map(|line| [line, "\n"])
        .collect()
}

#[test]
fn check_looks_at_each_file_on_its_own() {
    let project = Project::new(
        "check-alone",
        &[
            (
                "a.kl",
                "def keep(a: Int, b: Int): Int = a\nprintln(keep(1, 2))\n",
            ),
            (
                "b.kl",
                "val f = (x: Int) => keep(x)\ndef keep(a: Int): Int = a\nprintln(f(1))\n",
            ),
        ],
    );
    assert_eq!(
        project.run(&["check", "."]),
        (Some(0), String::new(), String::new())
    );
}

#[cfg(not(all(target_os = "macos", target_arch = "x86_64")))]
#[test]
fn the_example_scripts_read_files() {
    let project = Project::new(
        "example-scripts",
        &[
            ("a.txt", "one two\nthree\n"),
            ("b.txt", "over\n\nthree  x \u{e9}\n"),
        ],
    );
    let scripts = Path::new(env!("CARGO_MANIFEST_DIR")).join("examples/scripts");
    let grep = scripts.join("grep.kl").display().to_string();
    assert_eq!(
        project.run(&[&grep, "^t|v.r", "a.txt", "b.txt"]),
        (
            Some(0),
            "a.txt:2: three\nb.txt:1: over\nb.txt:3: three  x \u{e9}\n".to_string(),
            String::new()
        )
    );
    let wc = scripts.join("wc.kl").display().to_string();
    assert_eq!(
        project.run(&[&wc, "a.txt", "b.txt"]),
        (
            Some(0),
            "2 3 14 a.txt\n3 4 17 b.txt\n5 7 31 total\n".to_string(),
            String::new()
        )
    );
}

#[test]
fn the_examples_have_no_errors() {
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["check", "examples"])
        .current_dir(env!("CARGO_MANIFEST_DIR"))
        .output()
        .expect("klassic should run");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn check_reports_every_mistake_at_once() {
    let project = Project::new(
        "check",
        &[
            (
                "bad.kl",
                "val x: Int = \"s\"\n\
                 def f(n: Int): Int = n + true\n\
                 def g(n) = f(n) + undefined\n\
                 println(x + 1)\n\
                 println(nope)\n\
                 println(f(1))\n",
            ),
            ("syntax.kl", "def f( = 1\n"),
            (
                "good.kl",
                "import util.text\nprintln(\"not run\")\nprintln(shout(\"a\"))\n",
            ),
            ("util/text.kl", TEXT_MODULE),
            ("util/mark.kl", MARK_MODULE),
            (".hidden/broken.kl", "(\n"),
        ],
    );
    let (code, out, errors) = project.run(&["check", "."]);
    assert_eq!(code, Some(1));
    assert_eq!(out, "");
    assert!(
        errors.contains(
            "\n  2 | def f(n: Int): Int = n + true\n    |                      ^^^^^^^^\n"
        ),
        "{errors}"
    );
    assert_eq!(
        messages(&errors),
        "bad.kl:1:14: type mismatch: expected Int, found String\n\
         bad.kl:2:22: type mismatch: expected Int, found Boolean\n\
         bad.kl:3:19: undefined variable `undefined`; the missing value is `null`\n\
         bad.kl:5:9: undefined variable `nope`\n\
         syntax.kl:1:8: expected an identifier\n"
    );
    assert_eq!(
        project.run(&["check", "good.kl", "util"]),
        (Some(0), String::new(), String::new())
    );
    let (code, _, errors) = project.run(&["check", "missing.kl"]);
    assert_eq!(code, Some(1));
    assert!(errors.starts_with("missing.kl: "), "{errors}");
    let files = fs::read_dir(project.path()).expect("project").count();
    assert_eq!(files, 5, "check should leave no files behind");
}

/// What a mistake defines is used without further complaints, and nothing is
/// reported after a declaration that others build on.
#[test]
fn one_mistake_is_reported_once() {
    let project = Project::new(
        "once",
        &[
            (
                "uses.kl",
                "val xs = [1 2].nope()\nprintln(size(xs) + 1)\nprintln(xs)\n\
                 def f(x) = missing(x)\nprintln(f(1) + f(\"a\"))\n",
            ),
            (
                "module.kl",
                "import no.such.module\nprintln(something(1))\n",
            ),
        ],
    );
    let (_, _, errors) = project.run(&["check", "uses.kl"]);
    assert_eq!(messages(&errors).lines().count(), 2, "{errors}");
    let (_, _, errors) = project.run(&["check", "module.kl"]);
    assert_eq!(messages(&errors).lines().count(), 1, "{errors}");
}

/// A test that is a single call is named in the report all the same.
#[test]
fn assertions_say_what_differs_and_where() {
    let project = Project::new(
        "assertions",
        &[(
            "a.kl",
            "import std.test\n\
             @test def same() = { assertEquals([1.5F], [1.5F]); assertNear(0.1 + 0.2, 0.3) }\n\
             @test def differs() = assertEquals([1], [2])\n\
             @test def lines() = assertEquals(\"a\\nb\", \"a\\nc\")\n\
             @test def far() = assertNear(1.0, 1.1, 0.01)\n\
             @test def fails(): String = assertFails(() => %[\"a\": 1][\"b\"])\n\
             @test def works() = assertFails(() => 7)\n\
             @test def equal(): Unit = { return assertNotEquals(1L, 1L) }\n",
        )],
    );
    let (code, out, errors) = project.run(&["test"]);
    assert_eq!(code, Some(1), "{errors}");
    // Where in the library the check stands may change.
    let out: Vec<&str> = out
        .lines()
        .map(|line| line.split_once(": ").map_or(line, |(_, message)| message))
        .collect();
    assert_eq!(
        out.join("\n"),
        "a.kl\n\
         \x20 ok    same\n\
         \x20 FAIL  differs\n\
         assertEquals: [1] is not [2]\n\
         \x20         at a.kl:3:23 in differs\n\
         \x20 FAIL  lines\n\
         assertEquals: the texts differ\n\
         \x20       --- first\n\
         \x20       +++ second\n\
         \x20       @@ -1,2 +1,2 @@\n\
         \x20        a\n\
         \x20       -b\n\
         \x20       +c\n\
         \x20         at a.kl:4:21 in lines\n\
         \x20 FAIL  far\n\
         assertNear: 1.0 is not within 0.01 of 1.1\n\
         \x20         at a.kl:5:19 in far\n\
         \x20 ok    fails\n\
         \x20 FAIL  works\n\
         assertFails: no error, but the value 7\n\
         \x20         at a.kl:7:21 in works\n\
         \x20 FAIL  equal\n\
         assertNotEquals: both are 1\n\
         \x20         at a.kl:8:36 in equal\n\
         2 passed, 5 failed"
    );
}

#[test]
fn test_runs_each_test_on_its_own() {
    let project = Project::new(
        "test",
        &[
            (
                "calc.kl",
                "import std.test\n\
                 mutable runs = 0\n\
                 def add(x: Int, y: Int): Int = x + y\n\
                 @test def adds() = { runs += 1; assertResult(3)(add(1, 2)); assertResult(1)(runs) }\n\
                 @test\n\
                 def once() = { runs += 1; assertResult(1)(runs) }\n\
                 @test def wrong() = { println(\"adding\"); assertResult(4)(add(1, 2)) }\n\
                 @test def goes_on() = { expectEqualsInt(\"one\", 1, 2); expectTrue(\"two\", true) }\n\
                 @test @deprecated(\"old\") def stops() = { val xs: List<Int> = []; println(head(xs)) }\n\
                 // no newline at the end",
            ),
            ("broken.kl", "@test def x() = nope\n"),
            ("other.kl", "println(\"not a test\")\n"),
            ("util/text.kl", TEXT_MODULE),
            ("util/mark.kl", MARK_MODULE),
        ],
    );
    let (code, out, errors) = project.run(&["test"]);
    assert_eq!(code, Some(1));
    assert_eq!(
        out,
        "broken.kl\n\
         \x20 FAIL  does not compile\n\
         calc.kl\n\
         \x20 ok    adds\n\
         \x20 ok    once\n\
         \x20 FAIL  wrong\n\
         \x20       adding\n\
         \x20       calc.kl:7:42: wrong: assertResult failed: expected 4 but got 3\n\
         \x20 FAIL  goes_on\n\
         \x20       [ OK ] two\n\
         \x20       [FAIL] one: expected 1 but got 2\n\
         \x20 FAIL  stops\n\
         \x20       calc.kl:9:74: stops: head expects a non-empty list\n\
         util/text.kl\n\
         \x20 ok    shouts\n\
         3 passed, 3 failed, 1 file does not compile\n"
    );
    assert!(
        errors.contains("broken.kl:1:17: undefined variable `nope`"),
        "{errors}"
    );

    let (code, out, _) = project.run(&["test", "util"]);
    assert_eq!(code, Some(0));
    assert_eq!(out, "util/text.kl\n  ok    shouts\n1 passed, 0 failed\n");

    // `broken.kl` has no such test, so it is not built.
    let (code, out, errors) = project.run(&["test", "--name", "on"]);
    assert_eq!(code, Some(1));
    assert_eq!(
        out.lines()
            .filter(|line| !line.starts_with("       "))
            .collect::<Vec<_>>(),
        [
            "calc.kl",
            "  ok    once",
            "  FAIL  wrong",
            "  FAIL  goes_on",
            "1 passed, 2 failed"
        ]
    );
    assert_eq!(errors, "");
    let (code, _, errors) = project.run(&["test", "--name", "nothing"]);
    assert_eq!(code, Some(1));
    assert_eq!(
        errors,
        "error: no `@test` function has `nothing` in its name\n"
    );

    let (code, _, errors) = project.run(&["test", "other.kl"]);
    assert_eq!(code, Some(1));
    assert_eq!(errors, "error: no `@test` functions found\n");

    // Outside `klassic test` a test is a function that nobody calls.
    let (code, out, _) = project.run(&["calc.kl"]);
    assert_eq!((code, out.as_str()), (Some(0), ""));
}

#[test]
fn test_discovers_attributes_with_whitespace_and_comments() {
    let project = Project::new(
        "test-attributes",
        &[
            ("a.kl", "@test def passing() = ()\n"),
            ("b.kl", "@ test def fails_space() = assert(false)\n"),
            (
                "c.kl",
                "@/*note*/test def fails_comment() = assert(false)\n",
            ),
            ("d.kl", "// @test\n/* @ test */\ndef unfinished(\n"),
            ("e.kl", "val example = \"@test\"\ndef unfinished(\n"),
            ("f.kl", "def unfinished(\n"),
            ("g.kl", "val x = \"\\q @test\"\n"),
        ],
    );
    for args in [
        &["test"][..],
        &["test", "--name", "fails"],
        &["test", "--coverage"],
    ] {
        let (code, out, errors) = project.run(args);
        assert_eq!((code, errors.as_str()), (Some(1), ""), "{args:?}: {out}");
        assert!(out.contains("  FAIL  fails_space\n"), "{out}");
        assert!(out.contains("  FAIL  fails_comment\n"), "{out}");
        let passes = usize::from(!args.contains(&"--name"));
        assert!(
            out.contains(&format!("{passes} passed, 2 failed\n")),
            "{out}"
        );
        assert_eq!(
            out.contains("Lines run by the tests:"),
            args.contains(&"--coverage")
        );
    }
}

#[test]
fn test_reports_broken_test_files() {
    let project = Project::new(
        "test-attribute-errors",
        &[
            ("a.kl", "@ test def unfinished(\n"),
            ("b.kl", "@/*note*/test def broken() = \"unfinished\n"),
            ("c.kl", "val x = $\n@test def another() = ()\n"),
            ("d.kl", "val x = \"\\q\"\n@ test def after_escape() = ()\n"),
        ],
    );
    let (code, out, errors) = project.run(&["test"]);
    assert_eq!(code, Some(1));
    assert!(out.contains("4 files do not compile"), "{out}");
    for path in ["a.kl:", "b.kl:", "c.kl:", "d.kl:"] {
        assert!(errors.contains(path), "{errors}");
    }
    assert!(errors.contains("unsupported escape sequence"), "{errors}");
}

#[test]
fn test_does_not_pass_when_an_unclosed_token_hides_a_test() {
    let project = Project::new(
        "test-unclosed",
        &[
            ("a.kl", "@test def passing() = ()\n"),
            (
                "b.kl",
                "val label = \"unfinished\n@test def fails() = assert(false)\n",
            ),
            (
                "c.kl",
                "/* unfinished\n@ /* gap */ test def fails() = assert(false)\n",
            ),
            ("d.kl", "/* @test */\nval label = \"unfinished\n"),
        ],
    );
    let result = project.test_json(&[], 1);
    assert_eq!(result.at(&["ok"]), &json::Json::Bool(false));
    assert_eq!(result.at(&["passed"]).as_index(), Some(1));
    let json::Json::Array(errors) = result.at(&["buildErrors"]) else {
        panic!("{result}");
    };
    assert_eq!(errors.len(), 2, "{result}");
    for path in ["b.kl", "c.kl"] {
        assert!(
            errors
                .iter()
                .any(|e| e.at(&["file"]).as_str() == Some(path)),
            "{result}"
        );
    }
}

#[test]
fn test_json_keeps_failures_and_build_errors_distinct() {
    use json::Json;
    let project = Project::new(
        "json-tests",
        &[
            (
                "a.kl",
                "@test def passes() = ()\n@test def fails() = { println(\"\\\"oops\\\"\\nline\"); assert(false) }\n",
            ),
            ("b.kl", "@test def broken() = nope\n"),
        ],
    );
    let run = |args: &[&str], code| project.test_json(args, code);
    for args in [&[][..], &["--coverage"]] {
        let result = run(args, 1);
        assert_eq!(result.at(&["ok"]), &Json::Bool(false));
        assert_eq!(result.at(&["passed"]).as_index(), Some(1));
        assert_eq!(result.at(&["failed"]).as_index(), Some(1));
        let Json::Array(tests) = result.at(&["tests"]) else {
            panic!("{result}")
        };
        assert_eq!(tests.len(), 2);
        assert_eq!(tests[0].at(&["name"]).as_str(), Some("passes"));
        assert_eq!(tests[0].at(&["passed"]), &Json::Bool(true));
        assert_eq!(tests[1].at(&["name"]).as_str(), Some("fails"));
        assert!(
            tests[1]
                .at(&["failure"])
                .as_str()
                .unwrap()
                .starts_with("\"oops\"\nline\n")
        );
        let Json::Array(errors) = result.at(&["buildErrors"]) else {
            panic!("{result}")
        };
        assert_eq!(errors.len(), 1);
        assert_eq!(errors[0].at(&["file"]).as_str(), Some("b.kl"));
        assert!(
            errors[0]
                .at(&["message"])
                .as_str()
                .unwrap()
                .contains("nope")
        );
    }
    let filtered = run(&["--name", "passes"], 0);
    assert_eq!(filtered.at(&["ok"]), &Json::Bool(true));
    assert_eq!(filtered.at(&["failed"]).as_index(), Some(0));
    let empty = run(&["--name", "nothing"], 1);
    assert!(empty.at(&["error"]).as_str().unwrap().contains("nothing"));
    assert_eq!(empty.at(&["tests"]), &Json::Array(vec![]));
    let missing = run(&["missing.kl"], 1);
    assert_eq!(missing.at(&["ok"]), &Json::Bool(false));
}

#[test]
fn minimum_coverage_checks_entire_lines_and_untested_files() {
    let project = Project::new(
        "minimum-coverage",
        &[
            (
                "calc.kl",
                "def choose(n: Int): Int = if(n == 0) 1 else 2\ndef unused(): Int = 3\n\
             @test def yes() = assert(choose(0) == 1)\n@test def no() = assert(choose(1) == 2)\n",
            ),
            ("empty.kl", "@test def empty() = ()\n"),
            ("script.kl", "println(1)\n"),
            ("bad.kl", "@test def bad() = assert(false)\n"),
        ],
    );
    let (code, text, _) = project.run(&["test", "--min-coverage", "50", "calc.kl"]);
    assert_eq!(code, Some(0));
    assert!(
        text.contains("1 of 2 (50%)") && text.contains("meets the minimum of 50%"),
        "{text}"
    );
    let (code, _, errors) = project.run(&["test", "--min-coverage", "51", "calc.kl"]);
    assert_eq!(code, Some(1));
    assert!(errors.contains("at least 51%"), "{errors}");
    let (code, text, _) = project.run(&[
        "test",
        "--name",
        "yes",
        "--json",
        "--min-coverage",
        "1",
        "calc.kl",
    ]);
    assert_eq!(code, Some(1));
    let result = json::Json::parse(&text).unwrap();
    let coverage = result.at(&["coverage"]);
    assert_eq!(coverage.at(&["minimum"]).as_index(), Some(1));
    assert_eq!(coverage.at(&["meetsMinimum"]), &json::Json::Bool(false));
    assert_eq!(coverage.at(&["percent"]).as_index(), Some(0));
    assert!(text.contains("\"missed\":[2],\"partial\":[1]"), "{text}");
    let (code, text, _) = project.run(&[
        "test",
        "--min-coverage",
        "1",
        "--json",
        "calc.kl",
        "script.kl",
    ]);
    assert_eq!(code, Some(1));
    assert!(text.contains("\"untested\":[\"script.kl\"]"), "{text}");
    let minimum = |value: &str, file: &str| project.run(&["test", "--min-coverage", value, file]).0;
    assert_eq!(minimum("1", "empty.kl"), Some(1));
    assert_eq!(minimum("0", "empty.kl"), Some(0));
    assert_eq!(minimum("0", "bad.kl"), Some(1));
}

#[test]
fn coverage_names_the_lines_no_test_runs() {
    let project = Project::new(
        "coverage",
        &[
            (
                "util/calc.kl",
                "module util.calc\n\n\
                 export def fizz(n: Int): String =\n\
                 \x20 if(n % 3 == 0) \"Fizz\"\n\
                 \x20 else if(n % 5 == 0) \"Buzz\"\n\
                 \x20 else toString(n)\n\n\
                 export def never(x: Int): Int = {\n\
                 \x20 val y = x + 1\n\n\
                 \x20 y * 2\n\
                 }\n\n\
                 export def total(xs: List<Int>): Int = {\n\
                 \x20 mutable sum = 0\n\
                 \x20 foreach(x in xs) {\n\
                 \x20   if(x < 0) return -1\n\
                 \x20   sum += x\n\
                 \x20 }\n\
                 \x20 sum\n\
                 }\n",
            ),
            (
                "a.kl",
                "import util.calc\n\
                 @test def adds() = assertResult(6)(total([1 2 3]))\n\
                 @test def fails() = { fizz(3); println(head(tail([1]))) }\n",
            ),
            (
                "b.kl",
                "import util.calc\n\
                 def own(): String = fizz(4)\n\
                 @test def numbers() = assertResult(\"4\")(own())\n",
            ),
            ("script.kl", "println(1)\n"),
        ],
    );
    let report = |args: &[&str]| {
        let (_, out, errors) = project.run(args);
        let (_, report) = out.split_once("Lines run by the tests:\n").expect(&errors);
        report.to_owned()
    };
    // What ran before an error counts, and so does what another file's tests
    // ran.
    assert_eq!(
        report(&["test", "--coverage"]),
        "\x20 b.kl: 1 of 1 (100%)\n\
         \x20 util/calc.kl: 6 of 10 (60%), not 9-11, partly 5, 17\n\
         \x20 7 of 11 (63%)\n\
         \x20 script.kl: in no test\n"
    );
    assert_eq!(
        report(&["test", "--name", "adds", "--coverage", "a.kl"]),
        "\x20 util/calc.kl: 4 of 10 (40%), not 4-11, partly 17\n\
         \x20 4 of 10 (40%)\n"
    );
}

#[test]
fn a_reader_may_stop_early() {
    // More than a pipe holds, so that the write meets the closed end for certain.
    let comment = "// A line about the function.\n".repeat(5000);
    let text = format!("module long\n\n{comment}export def twice(x: Int): Int = x + x\n");
    let project = Project::new("pipe", &[("long.kl", &text)]);
    let mut child = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["doc", "long.kl"])
        .current_dir(project.path())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .expect("klassic should run");
    drop(child.stdout.take());
    let output = child.wait_with_output().expect("klassic should end");
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
    assert_eq!(output.status.code(), Some(0));
}

#[test]
fn doc_describes_modules() {
    let project = Project::new(
        "doc",
        &[
            (
                "geo.kl",
                "module geo.shapes\n\
                 // Shapes in the plane. No curves.\n\
                 import util.text\n\n\
                 // Not about `Point`.\n\n\
                 // A place.\n\
                 export record Point { x: Int; y: Int }\n\n\
                 def hidden(x) = x\n\
                 export {\n  // How far, `scale` times.\n\
                 \x20 @deprecated(\"use `far`\")\n\
                 \x20 def distance(a: Point, scale: Int = 1): Int = (a.x + a.y) * scale\n\n\
                 \x20 def add(x: Int, y: Int): Int = x + y\n\
                 \x20 val origin: Point = Point { x = 0; y = 0 }\n}\n\
                 @test def adds() = assertResult(3)(add(1, 2))\n\
                 export extension <a>(this: List<a>) {\n\
                 \x20 // The second one.\n\
                 \x20 def second() = head(tail(this))\n\
                 }\n",
            ),
            ("util/text.kl", TEXT_MODULE),
            ("util/mark.kl", MARK_MODULE),
            ("program.kl", "// No module.\nprintln(1)\n"),
            ("broken/a.kl", "module a\nexport def f( = 1\n"),
        ],
    );
    let (code, out, errors) = project.run(&["doc", "geo.kl", "program.kl"]);
    assert_eq!((code, errors.as_str()), (Some(0), ""));
    assert_eq!(
        out,
        "# geo.shapes\n\n\
         Shapes in the plane. No curves.\n\n\
         Not about `Point`.\n\n\
         ## Types\n\n\
         ### Point\n\n\
         ```klassic\nrecord Point { x: Int; y: Int }\n```\n\n\
         A place.\n\n\
         ## Values\n\n\
         ### origin\n\n\
         ```klassic\nval origin: Point\n```\n\n\
         ## Functions\n\n\
         ### distance\n\n\
         ```klassic\ndef distance(a: Point, scale: Int = 1): Int\n```\n\n\
         How far, `scale` times.\n\n\
         **Deprecated**: use `far`\n\n\
         ### add\n\n\
         ```klassic\ndef add(x: Int, y: Int): Int\n```\n\n\
         ## Methods of `List<a>`\n\n\
         ### second\n\n\
         ```klassic\ndef second()\n// () => a\n```\n\n\
         The second one.\n"
    );

    let (code, out, errors) = project.run(&["doc", "-o", "out/api", "util", "geo.kl"]);
    assert_eq!((code, out.as_str(), errors.as_str()), (Some(0), "", ""));
    let read = |name: &str| fs::read_to_string(project.path().join("out/api").join(name));
    assert_eq!(
        read("index.md").expect("an index"),
        "# Modules\n\n\
         - [geo.shapes](geo.shapes.md): Shapes in the plane.\n\
         - [util.mark](util.mark.md)\n\
         - [util.text](util.text.md)\n"
    );
    assert!(read("util.mark.md").is_ok_and(|text| text.contains("def marked(s: String): String")));

    let (code, _, errors) = project.run(&["doc", "program.kl"]);
    assert_eq!(code, Some(1));
    assert!(errors.starts_with("error: no modules found"), "{errors}");
    let (code, _, errors) = project.run(&["doc", "broken"]);
    assert_eq!(code, Some(1));
    assert!(errors.starts_with("broken/a.kl:2:"), "{errors}");
}

#[test]
fn a_test_is_a_function_without_parameters() {
    let project = Project::new(
        "attribute",
        &[
            ("parameter.kl", "@test def f(x: Int) = x\n"),
            (
                "method.kl",
                "extension (this: Int) {\n  @test def f() = this\n}\n",
            ),
        ],
    );
    let (_, _, errors) = project.run(&["check", "parameter.kl", "method.kl"]);
    assert_eq!(
        messages(&errors),
        "parameter.kl:1:1: a `@test` takes no parameters\n\
         method.kl:2:3: a method cannot be a `@test`\n"
    );
}

#[test]
fn fmt_lays_out_files_and_names_the_ones_it_changed() {
    let project = Project::new(
        "fmt",
        &[
            ("good.kl", "println(1)\n"),
            (
                "a/loose.kl",
                "#!/usr/bin/env klassic\nif (true) {\nprintln( 1+2 )\n}",
            ),
        ],
    );
    let loose = fs::read_to_string(project.path().join("a/loose.kl")).expect("source");
    let changed = "a/loose.kl\n".to_string();
    let (code, out, _) = project.run(&["fmt", "--check", "."]);
    assert_eq!((code, &out), (Some(1), &changed));
    let read = || fs::read_to_string(project.path().join("a/loose.kl")).expect("source");
    assert_eq!(read(), loose, "--check writes nothing");

    let (code, out, _) = project.run(&["fmt", "."]);
    assert_eq!((code, &out), (Some(0), &changed));
    assert_eq!(
        read(),
        "#!/usr/bin/env klassic\nif(true) {\n  println(1 + 2)\n}\n"
    );
    let (code, out, _) = project.run(&["fmt", "--check", "."]);
    assert_eq!((code, out.as_str()), (Some(0), ""));
}

#[test]
fn fmt_leaves_a_file_with_a_syntax_error_alone() {
    let project = Project::new("fmt-error", &[("bad.kl", "val  = 1"), ("next.kl", "f( )")]);
    let (code, out, errors) = project.run(&["fmt", "bad.kl", "next.kl"]);
    assert_eq!((code, out.as_str()), (Some(1), "next.kl\n"));
    assert!(errors.starts_with("bad.kl:1:"), "{errors}");
    let text = fs::read_to_string(project.path().join("bad.kl")).expect("source");
    assert_eq!(text, "val  = 1");
}

#[test]
fn the_standard_library_and_the_examples_are_laid_out() {
    let project = Project::new("fmt-own", &[("empty.kl", "")]);
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    for directory in ["stdlib", "examples"] {
        let directory = root.join(directory);
        let (code, out, errors) =
            project.run(&["fmt", "--check", directory.to_str().expect("UTF-8 path")]);
        assert_eq!((code, out.as_str(), errors.as_str()), (Some(0), "", ""));
    }
}

/// Commit everything in `directory` and call the commit `tag`.
fn commit(directory: &Path, tag: &str) {
    for args in [
        &["init", "--quiet"][..],
        &["add", "."],
        &["commit", "--quiet", "-m", "change"],
        &["tag", "--force", tag],
    ] {
        let output = Command::new("git")
            .args(["-c", "user.name=test", "-c", "user.email=test@example.com"])
            .args(["-c", "commit.gpgsign=false", "-c", "tag.gpgsign=false"])
            .args(args)
            .current_dir(directory)
            .output()
            .expect("git should run");
        assert!(
            output.status.success(),
            "git {args:?}: {}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

#[test]
fn modules_come_from_packages() {
    let project = Project::new(
        "packages",
        &[
            (
                "app/klassic.toml",
                "[dependencies]\n\
                 shapes = { path = \"../shapes\" }\n\
                 text = { git = \"../text\", rev = \"v1\", directory = \"src\" }\n",
            ),
            (
                "app/bin/main.kl",
                "import shapes.square.{area}\nimport shout\n\
                 println(area(4))\nprintln(shout(\"hi\"))\n",
            ),
            (
                "shapes/shapes/square.kl",
                "module shapes.square\nimport shapes.util\nexport def area(x: Int): Int = times(x, x)\n",
            ),
            (
                "shapes/shapes/util.kl",
                "module shapes.util\nexport def times(a: Int, b: Int): Int = a * b\n",
            ),
            (
                "text/klassic.toml",
                "[dependencies]\nbasics = { git = \"../basics\", rev = \"v1\" }\n",
            ),
            (
                "text/src/shout.kl",
                "module shout\nimport basics.{mark}\nexport def shout(s: String): String = s + mark()\n",
            ),
            (
                "basics/basics.kl",
                "module basics\nexport def mark(): String = \"!\"\n",
            ),
        ],
    );
    let basics = project.path().join("basics");
    commit(&basics, "v1");
    commit(&project.path().join("text"), "v1");
    let run = || project.run_in("app/bin", &["main.kl"]);
    let fetch = |args: &[&str]| {
        let (status, _, stderr) = project.run_in("app", args);
        assert_eq!((status, stderr.as_str()), (Some(0), ""));
    };

    // Nothing is fetched behind one's back.
    let (status, _, stderr) = run();
    assert_eq!(status, Some(1));
    assert_eq!(
        stderr,
        "package `text` is not here yet; run `klassic fetch`\n"
    );
    fetch(&["fetch"]);
    assert_eq!(run().1, "16\nhi!\n");

    // The lock holds on to a commit, though the tag has moved.
    fs::write(
        basics.join("basics.kl"),
        "module basics\nexport def mark(): String = \"?\"\n",
    )
    .expect("source should write");
    commit(&basics, "v1");
    fs::remove_dir_all(project.path().join("app/.klassic")).expect("store should be removed");
    fetch(&["fetch"]);
    assert_eq!(run().1, "16\nhi!\n");
    fetch(&["fetch", "--update"]);
    assert_eq!(run().1, "16\nhi?\n");

    // A file next to the program goes first, two packages are at odds.
    fs::write(
        project.path().join("shapes/shout.kl"),
        "module shout\nexport def shout(s: String): String = s\n",
    )
    .expect("source should write");
    let (status, _, stderr) = run();
    assert_eq!(status, Some(1));
    assert!(
        stderr.starts_with("two modules are called `shout`: "),
        "{stderr}"
    );
    fs::copy(
        project.path().join("shapes/shout.kl"),
        project.path().join("app/bin/shout.kl"),
    )
    .expect("source should be copied");
    assert_eq!(run().1, "16\nhi\n");
}

#[test]
fn git_packages_are_checked_before_reuse() {
    let project = Project::new(
        "package-integrity",
        &[
            (
                "app/klassic.toml",
                "[dependencies]\ntext = { git = \"../text\", rev = \"v1\" }\n\
                 local = { path = \"../local\" }\n",
            ),
            (
                "app/main.kl",
                "import text\nimport local\nprintln(greeting() + suffix())\n",
            ),
            (
                "text/klassic.toml",
                "[dependencies]\nbase = { git = \"../base\", version = \"1\" }\n",
            ),
            (
                "text/text.kl",
                "module text\nimport base\nexport def greeting(): String = hello()\n",
            ),
            (
                "base/base.kl",
                "module base\nexport def hello(): String = \"hi\"\n",
            ),
            (
                "local/local.kl",
                "module local\nexport def suffix(): String = \"!\"\n",
            ),
        ],
    );
    let root = project.path();
    commit(&root.join("base"), "v1.0.0");
    commit(&root.join("text"), "v1");
    let run = |args: &[&str]| project.run_in("app", args);
    let locked = ["fetch", "--locked"];
    let good = |args: &[&str]| {
        let (code, out, errors) = run(args);
        assert_eq!((code, errors.as_str()), (Some(0), ""), "{args:?}: {out}");
        out
    };
    good(&["fetch"]);
    let lock = root.join("app/klassic.lock");
    let before = fs::read(&lock).unwrap();
    let cached = |file: &str| {
        fs::read_dir(root.join("app/.klassic/packages"))
            .unwrap()
            .map(|entry| entry.unwrap().path().join(file))
            .find(|file| file.is_file())
            .unwrap()
    };
    let text = cached("text.kl");
    let base = cached("base.kl");
    let check = ["check", "main.kl"];
    let rejected = |name: &str| {
        for args in [&locked, &check] {
            let (code, _, errors) = run(args);
            assert_eq!(code, Some(1), "{args:?}: {errors}");
            assert!(errors.contains(&format!("package `{name}`")), "{errors}");
            assert!(errors.contains("klassic fetch"), "{errors}");
        }
        assert_eq!(fs::read(&lock).unwrap(), before);
    };

    // Intact caches remain usable without either repository. A path
    // dependency, unlike a checkout, can always be changed.
    fs::rename(root.join("base"), root.join("base-away")).unwrap();
    fs::rename(root.join("text"), root.join("text-away")).unwrap();
    fs::write(
        root.join("local/local.kl"),
        "module local\nexport def suffix(): String = \"?\"\n",
    )
    .unwrap();
    good(&locked);
    assert_eq!(good(&["main.kl"]), "hi?\n");

    let original = fs::read_to_string(&text).unwrap();
    let changed = original.replace("hello()", "\"bye!\" ");
    fs::write(&text, &changed).unwrap();
    rejected("text");
    assert_eq!(fs::read_to_string(&text).unwrap(), changed);
    fs::write(&text, original).unwrap();

    let original = fs::read(&base).unwrap();
    fs::remove_file(&base).unwrap();
    rejected("base");
    assert!(!base.exists());
    fs::write(&base, original).unwrap();

    let extra = base.with_file_name("extra.kl");
    fs::write(&extra, "module extra\n").unwrap();
    rejected("base");
    fs::remove_file(&extra).unwrap();
    #[cfg(unix)]
    {
        std::os::unix::fs::symlink(root.join("local/local.kl"), &extra).unwrap();
        rejected("base");
        fs::remove_file(&extra).unwrap();
    }
    good(&locked);
    good(&check);
}

#[test]
fn old_package_caches_are_compared_to_the_pinned_checkout() {
    let project = Project::new(
        "old-package-cache",
        &[
            (
                "app/klassic.toml",
                "[dependencies]\ntext = { git = \"../text\", rev = \"v1\" }\n",
            ),
            ("app/main.kl", "import text\nprintln(message())\n"),
            (
                "text/text.kl",
                "module text\nexport def message(): String = \"old\"\n",
            ),
        ],
    );
    let root = project.path();
    commit(&root.join("text"), "v1");
    let run = |args: &[&str]| project.run_in("app", args);
    assert_eq!(run(&["fetch"]).0, Some(0));
    let first = |directory: &str| {
        fs::read_dir(root.join("app/.klassic").join(directory))
            .unwrap()
            .next()
            .unwrap()
            .unwrap()
            .path()
    };
    let package = first("packages");
    let source = package.join("text.kl");
    let receipt = first("checksums");
    let lock = root.join("app/klassic.lock");
    let before = fs::read(&lock).unwrap();
    let locked = ["fetch", "--locked"];

    // The checkout predates checksums. Even if the tag has moved, only
    // the exact commit in the lock file can supply the initial checksum.
    fs::remove_file(&receipt).unwrap();
    let ignore = root.join("app/.klassic/.gitignore");
    assert_eq!(fs::read_to_string(&ignore).unwrap(), "*\n");
    fs::write(&ignore, "*\n!README.md\n").unwrap();
    fs::write(
        root.join("text/text.kl"),
        "module text\nexport def message(): String = \"new\"\n",
    )
    .unwrap();
    commit(&root.join("text"), "v1");
    let (code, _, errors) = run(&["check", "main.kl"]);
    assert_eq!(code, Some(1));
    assert!(errors.contains("klassic fetch"), "{errors}");
    let (code, _, errors) = run(&locked);
    assert_eq!(code, Some(0), "{errors}");
    assert!(receipt.is_file());
    assert_eq!(fs::read_to_string(&ignore).unwrap(), "*\n!README.md\n");
    assert_eq!(run(&["main.kl"]).1, "old\n");

    // A malformed checksum cannot supply evidence of an intact checkout.
    fs::write(&receipt, "truncated").unwrap();
    let (code, _, errors) = run(&locked);
    assert_eq!(code, Some(1));
    assert!(errors.contains("invalid checksum"), "{errors}");

    // Never accept or replace a local edit when migrating.
    fs::remove_file(&receipt).unwrap();
    fs::write(&source, "local changes").unwrap();
    let (code, _, errors) = run(&locked);
    assert_eq!(code, Some(1));
    assert!(errors.contains("klassic fetch"), "{errors}");
    assert_eq!(fs::read_to_string(&source).unwrap(), "local changes");
    assert!(!receipt.exists());
    fs::rename(&package, root.join("saved")).unwrap();
    assert_eq!(run(&locked).0, Some(0));
    assert_eq!(run(&["main.kl"]).1, "old\n");
    assert_eq!(fs::read(&lock).unwrap(), before);
}

#[test]
fn repeated_manifest_tables_are_rejected_before_writing() {
    let project = Project::new(
        "repeated-tables",
        &[
            ("a/a.kl", "module a\n"),
            ("b/b.kl", "module b\n"),
            ("klassic.lock", "# keep this lock\n"),
        ],
    );
    let file = project.path().join("klassic.toml");
    let lock = project.path().join("klassic.lock");
    for (table, line, manifest) in [
        (
            "dependencies",
            3,
            "[dependencies]\r\na = { path = \"a\" }\r\n[ dependencies ] # more\r\nb = { path = \"b\" }\r\n",
        ),
        (
            "package",
            4,
            "[package]\nname = \"app\"\n[dependencies]\n[package]\nmain = \"a/a.kl\"\n",
        ),
    ] {
        fs::write(&file, manifest).unwrap();
        for args in [
            &["fetch"][..],
            &["add", "a", "--path", "a"],
            &["remove", "b"],
        ] {
            let (code, _, errors) = project.run(args);
            assert_eq!(code, Some(1), "{args:?}: {errors}");
            assert!(
                errors.ends_with(&format!(
                    "klassic.toml:{line}: table `[{table}]` is here twice\n"
                )),
                "{errors}"
            );
            assert_eq!(fs::read_to_string(&file).unwrap(), manifest);
            assert_eq!(fs::read_to_string(&lock).unwrap(), "# keep this lock\n");
        }
    }
    fs::write(
        &file,
        "[dependencies]\r\n# keep this comment\r\nb = { path = \"b\" }\r\n",
    )
    .unwrap();
    fs::remove_file(&lock).unwrap();
    let (code, _, errors) = project.run(&["remove", "b"]);
    assert_eq!(code, Some(0), "{errors}");
    assert_eq!(
        fs::read_to_string(&file).unwrap(),
        "[dependencies]\r\n# keep this comment\r\n"
    );
}

#[test]
fn mistakes_in_a_manifest_have_a_place() {
    let project = Project::new(
        "manifest",
        &[
            (
                "klassic.toml",
                "[dependencies]\n\nx = { git = \"https://example.com/x.git\" }\n",
            ),
            ("main.kl", "import x\nprintln(1)\n"),
            ("alone.kl", "import std.list\nprintln(size([1 2]))\n"),
        ],
    );
    let (status, _, stderr) = project.run(&["check", "main.kl"]);
    assert_eq!(status, Some(1));
    assert!(
        stderr.ends_with(
            "klassic.toml:3: `git` needs a `version`, or a `rev`: a tag, a branch or a commit\n"
        ),
        "{stderr}"
    );
    // A program that needs no package does not care.
    assert_eq!(project.run(&["alone.kl"]).1, "2\n");
}

/// Code that does nothing is pointed out. Names with `_` in front, what a
/// module exports, the widgets of a program and values that only give a branch
/// its type are left alone.
#[test]
fn check_warns_of_code_that_does_nothing() {
    let quiet = "module util.quiet\nexport {\n  val limit: Int = 3\n  def put(x: Int): Int = { println(x); x }\n  extension (this: Int) { def trim(): Int = { println(this); this } }\n}\n";
    let program = "import std.path\nimport std.option.{some, none}\nimport util.quiet as Q\n\
         import util.quiet\n\
         def f(x: Int): Int = {\n  val lost = x + 1\n  val _meant = x\n  mutable n = 0\n  n += 1\n\
         \x20 val sum = x\n    + 5\n  mutable m = %[\"a\": 1]\n  m.put(\"b\", 2)\n  x.trim()\n\
         \x20 if(x > 9) { put(x); () } else ()\n  foreach(i in [0, 1]) { i == sum }\n\
         \x20 return m.size()\n  println(1)\n  0\n}\n\
         val top = 1\nval made = f(1)\nprintln(some(limit))\n";
    let project = Project::new(
        "check-warnings",
        &[("util/quiet.kl", quiet), ("program.kl", program)],
    );
    let expected = "\
program.kl:1:1: warning: nothing uses the import of `std.path`
program.kl:2:1: warning: nothing uses `none` of this import
program.kl:3:1: warning: nothing uses the import `Q`
program.kl:6:3: warning: nothing uses `lost`; name it `_lost` if that is meant
program.kl:8:3: warning: `n` is assigned, but nothing reads it
program.kl:11:5: warning: nothing uses this value
program.kl:16:26: warning: nothing uses this value
program.kl:18:3: warning: this is never reached
program.kl:21:1: warning: nothing uses `top`; name it `_top` if that is meant
";
    let (code, _, errors) = project.run(&["check", "program.kl"]);
    assert_eq!((code, messages(&errors).as_str()), (Some(0), expected));
    let (code, _, errors) = project.run(&["--deny-warnings", "check", "program.kl"]);
    assert_eq!(
        (code, messages(&errors)),
        (Some(1), expected.replace("warning: ", ""))
    );
    assert_eq!(
        project.run(&["--deny-warnings", "check", "util/quiet.kl"]),
        (Some(0), String::new(), String::new())
    );
    let lost = "def f(m: Map<String, Int>): Int = {\n  m.put(\"b\", 2)\n  m.size()\n}\n";
    let project = Project::new("check-lost", &[("lost.kl", lost)]);
    let (_, _, errors) = project.run(&["check", "lost.kl"]);
    assert_eq!(
        messages(&errors),
        "lost.kl:2:3: warning: nothing uses this value; `put` changes nothing, it answers with \
         a new value\n"
    );
}

#[test]
fn module_discovery_uses_klassic_tokens() {
    let project = Project::new(
        "import-tokens",
        &[
            ("util/mark.kl", MARK_MODULE),
            (
                "util/text.kl",
                "// library\nmodule /* header */ util.text\nimport\tutil.mark\nexport def shout(s: String): String = marked(s) + \"!\"\n",
            ),
            ("bad.kl", "module bad\ndef broken = "),
            (
                "main.kl",
                "/*\nimport bad\n*/\nval s = \"\"\"\nimport bad\n\"\"\"\nimport /* one */ util . text . {shout}; import\tutil.mark as M\nprintln(M.marked(shout(\"hey\")))\n",
            ),
            ("cycle.kl", "module cycle\nimport /* back */ other\n"),
            ("other.kl", "module other\nimport\tcycle\n"),
        ],
    );
    let (code, _, errors) = project.run(&["check", "util/text.kl"]);
    assert_eq!(code, Some(0), "{errors}");
    let (code, output, errors) = project.run(&["main.kl"]);
    assert_eq!(code, Some(0), "{errors}");
    assert_eq!(output, "hey?!?\n");
    let (code, _, errors) = project.run(&["check", "cycle.kl"]);
    assert_eq!(code, Some(1));
    assert!(errors.contains("import cycle"), "{errors}");
}

/// A module means its own variables, types and classes, whatever the program
/// and other modules call theirs.
#[test]
fn modules_keep_their_names_apart() {
    let project = Project::new(
        "names",
        &[
            (
                "area/one.kl",
                r#"module area.one
export {
  val scale: Int = 10
  mutable calls: Int = 0
  record Spot { x: Int; y: Int }
  enum Shape { case Round(r: Int); case Flat }
  typeclass Show<a> where { show: (a) => String }
  instance Show<Shape> where {
    def show(s: Shape): String = s match { case Round(r) => "one " + r; case Flat => "one flat" }
  }
  def size(n: Int): Int = {
    calls += 1
    n * scale
  }
  def used(): Int = calls
  def first(): Int = {
    val spot = Spot { x = 1; y = 2 }
    spot.x
  }
  def texts(): String = show(Round(3)) + ", " + show(Flat)
  def round(): Shape = Round(4)
}
"#,
            ),
            (
                "area/two.kl",
                r#"module area.two
export {
  val scale: Int = 100
  record Spot { y: Int; x: Int }
  enum Shape { case Flat(name: String); case Round(name: String); case Thin }
  typeclass Show<a> where { show: (a) => String }
  instance Show<Shape> where {
    def show(s: Shape): String = s match { case Round(r) => "two " + r; case _ => "two flat" }
  }
  def second(): Int = {
    val spot = Spot { y = 1; x = 2 }
    spot.x * scale
  }
  def words(): String = show(Round("x")) + ", " + show(Thin)
}
"#,
            ),
            // Joined with `_`, the paths and names of these would be the same.
            ("a.kl", "module a\nexport def b_c(): Int = 1\n"),
            ("a/b.kl", "module a.b\nexport def c(): Int = 2\n"),
            (
                "main.kl",
                "import area.one\nimport area.two as T\nimport a\nimport a.b\n\
                 val scale = 3\nmutable calls = 100\n\
                 record Spot { z: Int }\n\
                 enum Shape { case Thick; case Round }\n\
                 println(size(5) + scale)\nprintln(used() + calls)\n\
                 println(first())\nprintln(T.second())\n\
                 println(texts())\nprintln(T.words())\n\
                 println(Spot { z = 7 })\nprintln([Round, Thick])\n\
                 println(T.Flat(\"name\"))\nprintln(\"#{round()}\")\n\
                 println(T.scale)\nprintln(b_c() + c())\n",
            ),
            // The library means the `Some` of the prelude.
            (
                "option.kl",
                "import std.option as O\n\
                 enum Option<a> { case None; case Some(value: a, count: Int) }\n\
                 def seen(o: Option<String>): Int = o match { case None => 0; case Some(_, n) => n }\n\
                 println(O.getOrElse(O.none, 9))\nprintln(O.map(O.some(4), (x) => x * 2))\n\
                 println(seen(Some(\"a\", 1)))\nprintln(None)\n\
                 println(O.some(7).getOrElse(0))\n",
            ),
            (
                "said.kl",
                "import area.one\nimport area.two.{Shape, Flat}\n\
                 def flat(s: Shape): Boolean = s match { case Flat(_) => true; case _ => false }\n\
                 println(flat(Flat(\"x\")))\nprintln(size(1))\n",
            ),
        ],
    );
    let (_, output, errors) = project.run(&["option.kl"]);
    assert_eq!(errors, "");
    assert_eq!(output, "9\nSome(8)\n1\nNone\n7\n");
    let (code, output, errors) = project.run(&["main.kl"]);
    assert_eq!(errors, "");
    assert_eq!(
        output,
        "53\n101\n1\n200\none 3, one flat\ntwo x, two flat\nSpot { z = 7 }\n[Round, Thick]\n\
         Flat(name)\nRound(4)\n100\n3\n"
    );
    assert_eq!(code, Some(0));
    let (_, output, errors) = project.run(&["said.kl"]);
    assert_eq!(errors, "");
    assert_eq!(output, "true\n10\n");
}

/// Above a variable of a module, its name still means what it did there.
#[test]
fn a_variable_of_a_module_begins_at_its_declaration() {
    let project = Project::new(
        "declared",
        &[
            ("w.kl", "module w\nexport val base: Int = 10\n"),
            (
                "v.kl",
                r#"module v
import w
export {
  val parts: List<Int> = map([1 2])((x) => x + 1)
  val base: Int = base + 1
  val map: Map<String, Int> = %["a": 1]
  def table(): Int = map.size() + base
  def twice(n: Int): Int = n * 2
  extension (this: Int) {
    def twice(): Int = twice(this)
  }
}
"#,
            ),
            (
                "main.kl",
                "import v\nval base = 1\nprintln(parts)\nprintln(table() + base)\nprintln(4.twice())\n",
            ),
            (
                "late.kl",
                "module late\nexport def f(): Int = later\nexport val later: Int = 1\n",
            ),
            ("early.kl", "import late\nprintln(f())\n"),
        ],
    );
    let (_, output, errors) = project.run(&["main.kl"]);
    assert_eq!(errors, "");
    assert_eq!(output, "[2, 3]\n13\n8\n");
    assert_eq!(project.run(&["check", "v.kl"]).0, Some(0));
    assert_eq!(
        messages(&project.run(&["early.kl"]).2),
        "late:2:23: undefined variable `later` -- it is made further down; a function can use it if it is written below it\n"
    );
}

/// Where two modules could be meant, nothing is chosen silently.
#[test]
fn fields_of_modules_have_default_values() {
    let project = Project::new(
        "default-fields",
        &[
            (
                "conf.kl",
                "module conf\ndef port(): Int = 8080\nexport {\n  record Options { host: String; port: Int = port() }\n  record Same { x: Int = 1 }\n}\n",
            ),
            (
                "other.kl",
                "module other\nexport {\n  record Same { x: Int = 2; y: String = \"o\" }\n  def make(): Same = Same {}\n}\n",
            ),
            (
                "main.kl",
                "import conf\nimport other.{make}\n\
                 println(Options { host = \"h\" })\nprintln(Same {})\nprintln(make())\n",
            ),
        ],
    );
    let (status, stdout, stderr) = project.run(&["main.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""));
    assert_eq!(
        stdout,
        "Options { host = h; port = 8080 }\nSame { x = 1 }\nSame { x = 2; y = o }\n"
    );
}

#[test]
fn a_name_of_two_modules_must_be_said() {
    let project = Project::new(
        "unclear",
        &[
            (
                "one.kl",
                "module one\nexport {\n  record Spot { x: Int }\n  enum E { case Same }\n  def same(): Int = 1\n}\n",
            ),
            (
                "two.kl",
                "module two\nexport {\n  record Spot { y: Int }\n  enum F { case Same }\n  def same(): Int = 2\n}\n",
            ),
            (
                "loud.kl",
                r#"module loud
export {
  extension (this: String) {
    def shout(): String = this + "!"
  }
  extension (this: List<Int>) {
    def total(): Int = 1
  }
}
"#,
            ),
            ("function.kl", "import one\nimport two\nprintln(same())\n"),
            ("constructor.kl", "import one\nimport two\nprintln(Same)\n"),
            (
                "type.kl",
                "import one\nimport two\ndef f(s: Spot): Int = 1\nprintln(f(null))\n",
            ),
            (
                "one_said.kl",
                "import one\nimport two.{same}\nprintln(same())\n",
            ),
            (
                "methods.kl",
                "import loud\nextension (this: String) {\n  def shout(): String = this\n  \
                 def length(): Int = 1\n}\n\
                 extension <a>(this: List<a>) {\n  def total(): Int = 2\n  def map(): Int = 2\n}\n\
                 extension (this: List<String>) {\n  def other(): Int = 3\n}\n\
                 extension (this: List<Int>) {\n  def other(): Int = 4\n}\n\
                 println(\"a\".shout())\n",
            ),
        ],
    );
    let unclear = |file: &str| messages(&project.run(&[file]).2);
    assert_eq!(
        unclear("function.kl"),
        "function.kl:3:9: both `one` and `two` declare `same`; say which one is meant with \
         `import one.{same}`\n"
    );
    assert_eq!(
        unclear("constructor.kl"),
        "constructor.kl:3:9: both `one` and `two` declare `Same`; say which one is meant with \
         `import one.{Same}`\n"
    );
    assert_eq!(
        unclear("type.kl"),
        "type.kl:3:10: both `one` and `two` declare `Spot`; say which one is meant with \
         `import one.{Spot}`\n"
    );
    assert_eq!(project.run(&["one_said.kl"]).1, "2\n");
    assert_eq!(
        unclear("methods.kl"),
        "methods.kl:3:3: `String` has a method `shout` already, from the module `loud`\n\
         methods.kl:4:3: `String` has a method `length` already\n\
         methods.kl:7:3: `List` has a method `total` already, from the module `loud`\n\
         methods.kl:8:3: `List` has a method `map` already\n"
    );
}

#[test]
fn private_definitions_stay_in_their_module() {
    let project = Project::new(
        "private",
        &[
            (
                "box.kl",
                "module box\nval limit = 10\nmutable calls = 0\n\
                 val (low, high) = (1, 9)\n\
                 def clamp(n: Int, extra: Int = 1): Int = {\n  calls += 1\n  \
                 if(n < low) low else if(n > high) high else n + extra\n}\n\
                 def forgotten(): Int = 3\n\
                 export {\n  def size(n: Int): Int = clamp(n) * limit\n  def used(): Int = calls\n}\n",
            ),
            (
                "main.kl",
                "import box\nval limit = \"mine\"\ndef clamp(): String = \"own\"\n\
                 println(size(5))\nprintln(used())\nprintln(limit + clamp())\n",
            ),
            (
                "said.kl",
                "import box.{size, clamp}\nprintln(size(clamp(1)))\n",
            ),
            (
                "alias.kl",
                "import box as B\nprintln(B.size(1))\nprintln(B.limit)\nprintln(B#calls)\n",
            ),
            ("bare.kl", "import box\nprintln(forgotten())\n"),
            ("path.kl", "import box\nprintln(box#clamp(1))\n"),
            ("program.kl", "private def f(): Int = 1\nprintln(f())\n"),
            (
                "inner.kl",
                "module inner\nexport def f(): Int = {\n  private val x = 1\n  x\n}\n",
            ),
            // Elsewhere it is a name like any other.
            ("name.kl", "val private = 2\nprintln(private + 1)\n"),
        ],
    );
    let (_, output, errors) = project.run(&["main.kl"]);
    assert_eq!(errors, "");
    assert_eq!(output, "60\n1\nmineown\n");
    assert_eq!(project.run(&["name.kl"]).1, "3\n");
    for (file, expected) in [
        (
            "said.kl",
            "said.kl:1:1: `clamp` is private to the module `box`. Put its declaration in `export { ... }` to make it public\n",
        ),
        (
            "alias.kl",
            "alias.kl:3:9: `limit` is private to the module `box`. Put its declaration in `export { ... }` to make it public\n\
             alias.kl:4:9: `calls` is private to the module `box`. Put its declaration in `export { ... }` to make it public\n",
        ),
        // A reference to a private name cannot make an import useful.
        (
            "bare.kl",
            "bare.kl:1:1: warning: nothing uses the import of `box`\n\
             bare.kl:2:9: undefined variable `forgotten`\n",
        ),
        (
            "path.kl",
            "path.kl:2:9: `clamp` is private to the module `box`. Put its declaration in `export { ... }` to make it public\n",
        ),
        (
            "program.kl",
            "program.kl:1:1: `private` hides a definition of a module, and this file has no \
             `module name` on its first line\n",
        ),
        (
            "inner.kl",
            "inner.kl:3:3: a definition inside a block is not seen outside of it; `private` is \
             for those of the module\n",
        ),
        (
            "box.kl",
            "box.kl:9:1: warning: nothing uses the private function `forgotten`\n",
        ),
    ] {
        let (_, _, errors) = project.run(&["check", file]);
        assert!(
            messages(&errors).starts_with(expected),
            "{file}: {errors}\nexpected {expected}"
        );
    }
}

/// Commit version `tag` of a package: its module `name` has a function `name`
/// that answers `answer`, an expression.
fn release(root: &Path, name: &str, tag: &str, manifest: &str, answer: &str) {
    let package = root.join(name);
    fs::create_dir_all(package.join("src")).expect("package should be created");
    let imports: String = manifest
        .lines()
        .filter_map(|line| line.split_once(" = { git"))
        .map(|(other, _)| format!("import {other}\n"))
        .collect();
    fs::write(
        package.join(format!("src/{name}.kl")),
        format!("module {name}\n{imports}export def {name}(): String = {answer}\n"),
    )
    .expect("module should write");
    fs::write(
        package.join("klassic.toml"),
        format!("[package]\ndirectory = \"src\"\n[dependencies]\n{manifest}"),
    )
    .expect("manifest should write");
    commit(&package, tag);
}

/// The versions that are taken fit everybody, and stay until one asks for
/// others.
#[test]
fn versions_of_packages_fit_together() {
    let project = Project::new(
        "versions",
        &[
            (
                "app/klassic.toml",
                "[dependencies]\nbase = { git = \"../base\", version = \"1.0\" }\n\
                 top = { git = \"../top\", version = \">=1, <3\" }\n",
            ),
            (
                "app/main.kl",
                "import base.{base}\nimport top.{top}\nprintln(base() + \" \" + top())\n",
            ),
        ],
    );
    let root = project.path();
    let wants =
        |version: &str| format!("base = {{ git = \"../base\", version = \"{version}\" }}\n");
    for (tag, answer) in [("v1.0.0", "1.0"), ("v1.9.0", "1.9"), ("v1.10.0", "1.10")] {
        release(root, "base", tag, "", &format!("\"{answer}\""));
    }
    release(root, "base", "v2.0.0", "", "\"2.0\"");
    release(root, "base", "v3.0.0-rc", "", "\"rc\"");
    release(
        root,
        "top",
        "v1.0.0",
        &wants("1.0, <1.10"),
        "\"a\" + base()",
    );
    // The newest version is of no use here: it wants another base.
    release(root, "top", "2.0.0", &wants("2"), "\"b\" + base()");
    release(
        root,
        "top",
        "v2.1.0",
        "[package]\nklassic = \"999\"\n",
        "\"c\"",
    );

    let klassic = |args: &[&str]| project.run_in("app", args);
    let good = |args: &[&str]| {
        let (status, stdout, stderr) = klassic(args);
        assert_eq!((status, stderr.as_str()), (Some(0), ""), "{args:?}");
        stdout
    };
    let bad = |args: &[&str]| {
        let (status, _, stderr) = klassic(args);
        assert_eq!(status, Some(1), "{args:?}");
        stderr
    };
    assert!(bad(&["fetch", "--locked"]).contains("klassic.lock does not fit klassic.toml"));
    good(&["fetch"]);
    assert_eq!(good(&["main.kl"]), "1.9 a1.9\n");
    good(&["fetch", "--locked"]);

    // A new version changes nothing until one asks for it.
    release(root, "base", "v1.9.5", "", "\"1.9.5\"");
    fs::remove_dir_all(root.join("app/.klassic")).expect("store should be removed");
    good(&["fetch"]);
    assert_eq!(good(&["main.kl"]), "1.9 a1.9\n");
    good(&["fetch", "--update", "top"]);
    assert_eq!(good(&["main.kl"]), "1.9 a1.9\n");
    good(&["fetch", "--update", "base"]);
    assert_eq!(good(&["main.kl"]), "1.9.5 a1.9.5\n");
    // With all packages here, nothing asks their repositories.
    fs::rename(root.join("base"), root.join("away")).expect("package should move");
    good(&["fetch"]);
    good(&["fetch", "--locked"]);
    fs::rename(root.join("away"), root.join("base")).expect("package should move");

    // Asking for something else shows, and it is refused as a whole if it
    // cannot be had.
    let manifest = || fs::read_to_string(root.join("app/klassic.toml")).expect("manifest");
    let before = manifest();
    let error = bad(&["add", "base", "--git", "../base", "--version", "1.10"]);
    assert!(
        error.contains("no version of ../base fits everybody:")
            && error.contains("this project wants 1.10")
            && error.contains("`top` wants 1.0, <1.10"),
        "{error}"
    );
    assert_eq!(manifest(), before);
    fs::write(
        root.join("app/klassic.toml"),
        before.replace("1.0", "1.9.1"),
    )
    .expect("manifest should write");
    good(&["fetch", "--locked"]);
    fs::write(root.join("app/klassic.toml"), before.replace("1.0", "1.10"))
        .expect("manifest should write");
    assert!(bad(&["main.kl"]).contains("run `klassic fetch`"));
    assert!(bad(&["fetch", "--locked"]).contains("klassic.lock"));

    // `rev` has the last word, also for the packages that want versions.
    good(&["add", "base", "--git", "../base", "--rev", "v3.0.0-rc"]);
    assert_eq!(good(&["main.kl"]), "rc arc\n");
    good(&["remove", "base"]);
    assert!(!manifest().contains("base"));
    good(&["add", "base", "--git", "../base"]);
    assert!(manifest().contains("base = { git = \"../base\", version = \"2.0.0\" }"));
    assert_eq!(good(&["main.kl"]), "2.0 b2.0\n");
    assert!(bad(&["remove", "other"]).contains("names no package `other`"));
    assert!(bad(&["add", "x", "--git", "../nowhere"]).starts_with("error: ../nowhere: "));
}

#[test]
fn build_output_refuses_to_replace_any_input() {
    let project = Project::new(
        "build-inputs",
        &[
            (
                "klassic.toml",
                "[package]\nname = \"Demo\"\nmain = \"main.kl\"\n",
            ),
            ("klassic.lock", "# keep this lock\n"),
            (
                "main.kl",
                "import lib.hello\nprintln(hello() + Map#keys(Dir#embedded(\"assets\")))\n",
            ),
            (
                "lib/hello.kl",
                "module lib.hello\nimport lib.message\nexport def hello(): String = message()\n",
            ),
            (
                "lib/message.kl",
                "module lib.message\nexport def message(): String = FileInput#embedded(\"note.txt\")\n",
            ),
            ("lib/note.txt", "hello"),
            // An adjacent import does not need to parse this manifest.
            ("lib/klassic.toml", "[unfinished"),
            ("assets/data.txt", "keep"),
        ],
    );
    let picture = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/gui/checks.png");
    fs::copy(picture, project.path().join("picture.png")).unwrap();
    fs::hard_link(project.path().join("main.kl"), project.path().join("alias")).unwrap();
    let refuses = |args: &[&str], output: &str| {
        let path = project.path().join(output);
        let saved = fs::read(&path).unwrap();
        let (code, _, error) = project.run(&[args, &["-o", output]].concat());
        assert_eq!(fs::read(&path).unwrap(), saved, "{output}");
        assert_eq!(code, Some(1), "{output}: {error}");
        assert!(
            error.contains("refusing to overwrite build input") && error.contains(output),
            "{error}"
        );
    };
    for output in [
        "./main.kl",
        "lib/../main.kl",
        "lib/hello.kl",
        "lib/message.kl",
        "lib/note.txt",
        "lib/klassic.toml",
        "assets/data.txt",
        "alias",
    ] {
        refuses(&["build", "main.kl"], output);
    }
    refuses(&["build"], "main.kl");
    refuses(&["build"], "klassic.toml");
    refuses(&["build"], "klassic.lock");
    refuses(&["build", "main.kl"], "klassic.toml");
    refuses(&["build", "main.kl"], "klassic.lock");
    refuses(
        &[
            "--target",
            "x86_64-pc-windows-msvc",
            "build",
            "--icon",
            "picture.png",
            "main.kl",
        ],
        "picture.png",
    );
    #[cfg(unix)]
    {
        let link = project.path().join("linked");
        std::os::unix::fs::symlink("main.kl", &link).unwrap();
        let saved = fs::read(&link).unwrap();
        let (code, _, error) = project.run(&["build", "main.kl", "-o", "linked"]);
        assert_eq!(code, Some(1));
        assert!(error.contains("linked"), "{error}");
        assert!(link.is_symlink());
        assert_eq!(fs::read(link).unwrap(), saved);
    }
}

#[test]
fn build_output_replaces_only_a_finished_executable() {
    let project = Project::new(
        "build-publish",
        &[("main.kl", "println(1)\n"), ("program", "previous")],
    );
    let output = project.path().join("program");
    let previous = project.path().join("old");
    fs::hard_link(&output, &previous).unwrap();
    for _ in 0..2 {
        let (code, _, errors) = project.run(&["build", "main.kl", "-o", "program"]);
        assert_eq!(code, Some(0), "{errors}");
        assert_eq!(fs::read(&previous).unwrap(), b"previous");
    }
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        assert_eq!(
            output.metadata().unwrap().permissions().mode() & 0o777,
            0o755
        );
    }
    let saved = fs::read(&output).unwrap();
    #[cfg(windows)]
    {
        // Force a rename failure after the entire replacement was written.
        use std::os::windows::fs::OpenOptionsExt;
        let _in_use = fs::File::options()
            .read(true)
            .share_mode(1)
            .open(&output)
            .unwrap();
        let (code, _, errors) = project.run(&["build", "main.kl", "-o", "program"]);
        assert_eq!(code, Some(1), "{errors}");
        assert!(errors.contains("program"), "{errors}");
        assert_eq!(fs::read(&output).unwrap(), saved);
    }
    fs::write(project.path().join("main.kl"), "println(1 + true)\n").unwrap();
    let (code, _, errors) = project.run(&["build", "main.kl", "-o", "program"]);
    assert_eq!(code, Some(1), "{errors}");
    assert_eq!(fs::read(output).unwrap(), saved);
    assert_eq!(fs::read_dir(project.path()).unwrap().count(), 3);
}

#[test]
fn build_output_keeps_the_previous_app_when_a_resource_fails() {
    let project = Project::new(
        "build-app",
        &[
            ("main.kl", "println(1)\n"),
            ("Demo.app/Contents/MacOS/Demo", "old image"),
            ("Demo.app/Contents/Info.plist/unrelated", "keep"),
        ],
    );
    let (code, _, error) = project.run(&[
        "--target",
        "aarch64-apple-darwin",
        "build",
        "--windowed",
        "main.kl",
        "-o",
        "Demo",
    ]);
    assert_eq!(code, Some(1));
    assert!(error.contains("Demo.app/Contents/Info.plist"), "{error}");
    let bin = project.path().join("Demo.app/Contents/MacOS");
    assert_eq!(fs::read(bin.join("Demo")).unwrap(), b"old image");
    assert_eq!(fs::read_dir(bin).unwrap().count(), 1);
}

/// `--windowed` and `--icon`, or `klassic.toml`, make an application.
#[test]
fn applications_have_an_icon_and_no_console() {
    let project = Project::new(
        "application",
        &[
            (
                "app/klassic.toml",
                "[package]\nname = \"Hello\"\nmain = \"src/main.kl\"\nicon = \"a.png\"\n",
            ),
            ("app/src/main.kl", "println(1)\n"),
            ("not.png", "no picture"),
            ("a.kl", "println(1)\n"),
        ],
    );
    let picture = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/gui/checks.png");
    fs::copy(picture, project.path().join("app/a.png")).expect("the icon should be copied");
    let good = |directory: &str, args: &[&str]| {
        let (status, _, stderr) = project.run_in(directory, args);
        assert_eq!((status, stderr.as_str()), (Some(0), ""), "{args:?}");
    };
    let read = |path: &str| fs::read(project.path().join(path)).expect("it should be written");
    // The subsystem of a PE file is 68 bytes into its optional header.
    let subsystem = |program: &[u8]| {
        let header = u32::from_le_bytes(program[0x3c..0x40].try_into().unwrap()) as usize;
        program[header + 24 + 68]
    };

    let windows = ["--target", "x86_64-pc-windows-msvc", "build"];
    good("app", &windows);
    assert_eq!(subsystem(&read("app/build/Hello.exe")), 2);
    good(
        "",
        &[&windows[..], &["--windowed", "a.kl", "-o", "w.exe"]].concat(),
    );
    good("", &[&windows[..], &["a.kl", "-o", "c.exe"]].concat());
    assert_eq!(subsystem(&read("w.exe")), 2);
    assert_eq!(subsystem(&read("c.exe")), 3);
    assert!(read("app/build/Hello.exe").len() > read("w.exe").len());

    good("app", &["--target", "aarch64-apple-darwin", "build"]);
    let contents = "app/build/Hello.app/Contents";
    let information = String::from_utf8(read(&format!("{contents}/Info.plist"))).unwrap();
    assert!(
        information.contains("<string>Hello</string>"),
        "{information}"
    );
    assert!(read(&format!("{contents}/Resources/icon.icns")).starts_with(b"icns"));
    assert!(!read(&format!("{contents}/MacOS/Hello")).is_empty());

    // An ICO file will do too: here one that holds the PNG.
    let png = read("app/a.png");
    let mut ico = vec![0, 0, 1, 0, 1, 0, 0, 0, 0, 0, 1, 0, 32, 0];
    ico.extend((png.len() as u32).to_le_bytes());
    ico.extend(22u32.to_le_bytes());
    ico.extend(&png);
    fs::write(project.path().join("app/a.ico"), ico).expect("the icon should be written");
    let ico = ["--icon", "app/a.ico", "a.kl", "-o", "i.exe"];
    good("", &[&windows[..], &ico].concat());
    assert!(read("i.exe").len() > read("w.exe").len());

    // On Linux the picture stands behind the program, which runs all the same.
    let linux = ["--target", "x86_64-unknown-linux-gnu", "build"];
    good("app", &linux);
    let program = read("app/build/Hello");
    let end = program.len() - 16;
    assert_eq!(&program[end + 8..], b"KLASSICO");
    let size = u64::from_le_bytes(program[end..end + 8].try_into().unwrap()) as usize;
    assert!(program[end - size..].starts_with(b"\x89PNG"));
    if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        let run = std::process::Command::new(project.path().join("app/build/Hello")).output();
        assert_eq!(run.expect("it should run").stdout, b"1\n");
    }

    let icon = ["--icon", "not.png", "a.kl", "-o", "n.exe"];
    let (status, _, stderr) = project.run(&[&windows[..], &icon].concat());
    assert_eq!(status, Some(1));
    assert!(stderr.contains("the icon not.png"), "{stderr}");
}

#[test]
fn windows_version_info_preserves_resources_and_subsystem() {
    let version = r#"{
        "FileDescription":"日本語版 🌱", "ProductName":"Demo",
        "CompanyName":"Example", "OriginalFilename":"Setup.exe",
        "FileVersionNumber":"1.2.3.65535", "ProductVersionNumber":"5.6.7.8",
        "FileVersion":"1.2 preview", "ProductVersion":"5.6 beta"
    }"#;
    let project = Project::new(
        "version-info",
        &[
            ("version.json", version),
            (
                "main.kl",
                "FileOutput#write(\"result.txt\", FileInput#embedded(\"payload.txt\"))\n",
            ),
            ("payload.txt", "packed"),
            (
                "klassic.toml",
                "[package]\nname = \"Setup\"\nmain = \"main.kl\"\nicon = \"logo.png\"\n",
            ),
        ],
    );
    fs::copy(
        Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/gui/checks.png"),
        project.path().join("logo.png"),
    )
    .unwrap();
    let windows = [
        "--target",
        "x86_64-pc-windows-msvc",
        "build",
        "--version-info",
        "version.json",
    ];
    let build = |args: &[&str]| {
        let (status, _, errors) = project.run(&[&windows[..], args].concat());
        assert_eq!(status, Some(0), "{errors}");
    };
    build(&["-o", "Setup.exe"]);
    let exe = project.path().join("Setup.exe");
    let image = fs::read(&exe).unwrap();
    let word = |at: usize| u32::from_le_bytes(image[at..at + 4].try_into().unwrap()) as usize;
    let pe = word(0x3c);
    assert_eq!(image[pe + 24 + 68], 2);
    let resource = word(pe + 24 + 112 + 16);
    let section = (0..word(pe + 6) & 0xffff)
        .map(|i| pe + 24 + 240 + i * 40)
        .find(|at| word(at + 12) == resource)
        .unwrap();
    let directory = word(section + 20);
    assert_eq!(word(directory + 12) >> 16, 4);
    assert_eq!(
        [0, 1, 2, 3].map(|i| word(directory + 16 + i * 8)),
        [3, 14, 16, 24]
    );
    let label: Vec<_> = "日本語版 🌱"
        .encode_utf16()
        .flat_map(u16::to_le_bytes)
        .collect();
    assert!(image.windows(label.len()).any(|bytes| bytes == label));

    #[cfg(windows)]
    {
        let inspect = Command::new("powershell.exe")
            .current_dir(project.path())
            .args(["-NoProfile", "-Command", r#"
                $v = [Diagnostics.FileVersionInfo]::GetVersionInfo((Resolve-Path Setup.exe).Path)
                $metadata = Get-Content -Raw -Encoding UTF8 version.json | ConvertFrom-Json
                foreach ($key in 'FileDescription','ProductName','CompanyName','OriginalFilename','FileVersion','ProductVersion') {
                    if ($v.$key -cne $metadata.$key) { throw "$key mismatch" }
                }
                if (($v.FileMajorPart,$v.FileMinorPart,$v.FileBuildPart,$v.FilePrivatePart -join '.') -ne $metadata.FileVersionNumber) { throw 'file number' }
                if (($v.ProductMajorPart,$v.ProductMinorPart,$v.ProductBuildPart,$v.ProductPrivatePart -join '.') -ne $metadata.ProductVersionNumber) { throw 'product number' }
            "#]).output().unwrap();
        assert!(
            inspect.status.success(),
            "{}",
            String::from_utf8_lossy(&inspect.stderr)
        );
        fs::remove_file(project.path().join("payload.txt")).unwrap();
        assert!(
            Command::new(&exe)
                .current_dir(project.path())
                .status()
                .unwrap()
                .success()
        );
        assert_eq!(
            fs::read_to_string(project.path().join("result.txt")).unwrap(),
            "packed"
        );
        fs::write(project.path().join("payload.txt"), "packed").unwrap();
    }
    let metadata = project.path().join("version.json");
    fs::write(&metadata, r#"{"FileVersionNumber":"9.8.7.6"}"#).unwrap();
    build(&["main.kl", "-o", "Setup.exe"]);
    let console = fs::read(&exe).unwrap();
    assert_eq!(console[pe + 24 + 68], 3);
    assert!(!console.windows(label.len()).any(|bytes| bytes == label));
    for invalid in [
        r#"{"FileVersionNumber":"1.2.3.65536"}"#,
        r#"{"Unknown":"?"}"#,
        r#"{"FileVersion":0}"#,
        r#"{"CompanyName":"X","CompanyName":"Y"}"#,
        r#"{"ProductName":"\u0000"}"#,
    ] {
        fs::write(&metadata, invalid).unwrap();
        let (status, _, error) = project.run(&[&windows[..], &["-o", "Setup.exe"]].concat());
        assert_eq!(status, Some(1), "{invalid}");
        assert!(error.contains("version.json"), "{error}");
        assert_eq!(fs::read(&exe).unwrap(), console);
    }
}

/// `klassic new` makes projects that build, run and pass their tests.
#[test]
fn new_projects_work() {
    let project = Project::new("new", &[("mine/notes.txt", "keep\n")]);
    let good = |directory: &str, args: &[&str]| {
        let (status, stdout, stderr) = project.run_in(directory, args);
        assert_eq!((status, stderr.as_str()), (Some(0), ""), "{args:?}");
        stdout
    };
    good("", &["new", "hello-app"]);
    assert_eq!(good("hello-app", &["run"]), "Hello, world!\n");
    assert_eq!(good("hello-app/src", &["run"]), "Hello, world!\n");
    good("hello-app", &["build"]);
    let executable = project
        .path()
        .join("hello-app/build")
        .join(format!("hello-app{}", std::env::consts::EXE_SUFFIX));
    let output = Command::new(executable).output().expect("should run");
    assert_eq!(String::from_utf8_lossy(&output.stdout), "Hello, world!\n");
    good(
        "hello-app",
        &["--target", "x86_64-pc-windows-msvc", "build"],
    );
    assert!(
        project
            .path()
            .join("hello-app/build/hello-app.exe")
            .is_file()
    );

    good("mine", &["new", "--lib", "."]);
    for directory in ["hello-app", "mine"] {
        assert!(
            good(directory, &["test"]).contains("1 passed, 0 failed"),
            "{directory}"
        );
        good(directory, &["--deny-warnings", "check", "."]);
        good(directory, &["fmt", "--check", "."]);
    }
    // The modules of a project are there for programs elsewhere in it.
    fs::create_dir_all(project.path().join("mine/examples")).expect("directory");
    fs::write(
        project.path().join("mine/examples/a.kl"),
        "import mine.{greet}\nprintln(greet(\"you\"))\n",
    )
    .expect("source should write");
    assert_eq!(good("mine", &["examples/a.kl"]), "Hello, you!\n");
    good("hello-app/src", &["add", "mine", "--path", "../../mine"]);
    fs::write(
        project.path().join("hello-app/src/main.kl"),
        "import mine.{greet}\nprintln(greet(\"both\"))\n",
    )
    .expect("source should write");
    assert_eq!(good("hello-app", &["run"]), "Hello, both!\n");

    let bad = |directory: &str, args: &[&str]| {
        let (status, _, stderr) = project.run_in(directory, args);
        assert_eq!(status, Some(1), "{args:?}");
        stderr
    };
    assert!(bad("", &["new", "mine"]).contains("mine has klassic.toml already"));
    assert!(bad("", &["new", "1st"]).contains("cannot be the name of a project"));
    assert!(bad("mine", &["build"]).contains("does not say which program is meant"));
    assert!(bad("", &["build"]).contains("there is no klassic.toml"));
}

#[test]
fn problems_come_as_json() {
    let project = Project::new(
        "check-json",
        &[
            ("bad.kl", "println(parseDate(\"2024-01-31\"))\n"),
            ("good.kl", "println(1)\n"),
        ],
    );
    let (status, stdout, stderr) = project.run(&["check", "--json", "bad.kl", "good.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(1), ""));
    for part in [
        "{\"files\":2,\"problems\":[{\"file\":\"bad.kl\",\"line\":1,\"column\":9,",
        "\"severity\":\"error\"",
        "\"title\":\"Import `parseDate` from `std.date`\",\"sure\":true,\"edits\":[{\"line\":1,",
    ] {
        assert!(stdout.contains(part), "{part} in {stdout}");
    }
    let (status, stdout, _) = project.run(&["check", "--json", "good.kl"]);
    assert_eq!(
        (status, stdout.as_str()),
        (Some(0), "{\"files\":1,\"problems\":[]}\n")
    );
}

#[test]
fn check_can_fix() {
    let project = Project::new(
        "check-fix",
        &[(
            "a.kl",
            "val total = \"ab\".toBytes().size()\nprintln(totla)\n",
        )],
    );
    let (status, stdout, stderr) = project.run(&["check", "--fix", "a.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""), "{stdout}");
    assert!(stdout.contains("a.kl:2: Change it to `total`"), "{stdout}");
    let text = fs::read_to_string(project.path().join("a.kl")).expect("file");
    assert_eq!(
        text,
        "import std.bytes\nval total = \"ab\".toBytes().size()\nprintln(total)\n"
    );
}

/// `#Pt(1, 2)` is what records were made by up to version 0.12.
#[test]
fn check_writes_records_without_a_hash() {
    let files = [
        ("shapes.kl", "module shapes\nexport record Far { z: Int }\n"),
        (
            "a.kl",
            "import shapes\n\
             record Pt { x: Int; y: Int }\n\
             def f(p: List<#Pt>): #Pt = p[0]\n\
             val xs = [#Pt(1, 2) #Pt(y = 3, x = 2)] // #Pt(1, 2)\n\
             foreach(#Pt(x, _) in xs) println(\"#{x} #{#Pt(x, 1)} #Pt\")\n\
             println(f([\n  #Pt(\n    1,\n    2\n  )\n]))\n\
             println(#Far(Map#size(%[1: #Far(2)])))\n",
        ),
    ];
    let project = Project::new("fix-records", &files);
    let shown = "1 Pt { x = 1; y = 1 } #Pt\n2 Pt { x = 2; y = 1 } #Pt\n\
                 Pt { x = 1; y = 2 }\nFar { z = 1 }\n";
    let (status, stdout, stderr) = project.run(&["a.kl"]);
    assert_eq!((status, stdout.as_str()), (Some(0), shown), "{stderr}");
    let message = "a.kl:3:15: warning: `#Pt` is the old way to write the record `Pt`";
    assert!(stderr.contains(message), "{stderr}");
    let (status, stdout, stderr) = project.run(&["check", "--fix", "a.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""), "{stdout}");
    let text = fs::read_to_string(project.path().join("a.kl")).expect("file");
    assert_eq!(
        text,
        "import shapes\n\
         record Pt { x: Int; y: Int }\n\
         def f(p: List<Pt>): Pt = p[0]\n\
         val xs = [Pt { x = 1; y = 2 } Pt { y = 3; x = 2 }] // #Pt(1, 2)\n\
         foreach(Pt { x; y = _ } in xs) println(\"#{x} #{Pt { x; y = 1 }} #Pt\")\n\
         println(f([\n  Pt {\n    x = 1\n    y = 2\n  }\n]))\n\
         println(Far { z = Map#size(%[1: Far { z = 2 }]) })\n"
    );
    let (status, stdout, stderr) = project.run(&["a.kl"]);
    assert_eq!((status, stdout.as_str()), (Some(0), shown), "{stderr}");
    assert_eq!(stderr, "");
}

/// `toBytes` exists in several modules, but only one has it for a string.
#[test]
fn a_method_is_imported_for_its_type() {
    let program = "println(\"ab\".toBytes().size())\n";
    let project = Project::new("fix-method", &[("a.kl", program)]);
    let (status, stdout, stderr) = project.run(&["check", "--fix", "a.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""), "{stdout}");
    let text = fs::read_to_string(project.path().join("a.kl")).expect("file");
    assert_eq!(text, format!("import std.bytes\n{program}"));
}

#[test]
fn names_change_in_every_file() {
    let project = Project::new(
        "rename",
        &[
            ("util/text.kl", TEXT_MODULE),
            ("util/mark.kl", MARK_MODULE),
            ("main.kl", "import util.text\nprintln(shout(\"a\"))\n"),
        ],
    );
    let (status, _, stderr) = project.run(&["rename", "main.kl:2", "shout", "cry"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""));
    let read = |file| fs::read_to_string(project.path().join(file)).expect("file");
    assert_eq!(read("util/text.kl"), TEXT_MODULE.replace("shout(", "cry("));
    assert_eq!(read("main.kl"), "import util.text\nprintln(cry(\"a\"))\n");
    let (status, _, stderr) = project.run(&["rename", "main.kl:2", "println", "say"]);
    assert_eq!(status, Some(1), "{stderr}");
}

#[test]
fn documentation_can_be_brief() {
    let project = Project::new("doc-brief", &[("util/mark.kl", MARK_MODULE)]);
    let (status, stdout, stderr) = project.run(&["doc", "--brief", "util/mark.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""));
    assert_eq!(
        stdout,
        "# util.mark\nimport util.mark\ndef marked(s: String): String\n"
    );
    let (status, stdout, _) = project.run(&["doc", "--search", "marked", "util"]);
    assert_eq!(status, Some(0));
    assert!(
        stdout.starts_with("util.mark: def marked(s: String): String\n"),
        "{stdout}"
    );
}

/// Names, types and texts that another language would take. How syntax errors
/// answer is tested where they are found, in `klassic-syntax`.
#[test]
fn names_of_other_languages_are_answered() {
    let record = "record P { x: Int }\nenum C { case Red; case Green }\n";
    let cases = [
        ("println(len([1]))", "collections have `xs.size()`"),
        ("println([1].length())", "it is `size()`"),
        ("println(\"a\".size())", "it is `length()`"),
        ("mutable xs = [1]\nxs.push(2)", "`xs + [x]` is a new one"),
        ("mutable xs = [1]\nxs[0] = 2", "`Array#fromList(xs)`"),
        ("panic(\"x\")", "`fail(message)` of `std.result`"),
        ("println('a')", "text stands in double quotes"),
        (
            "appendText(\"a\", \"b\")",
            "`FileOutput#append(path, text)`",
        ),
        ("println(PI)", "it is `pi()` of `std.math`"),
        ("\"5\".toIntOption()", "did you mean `toIntOrNull`?"),
        ("[1, \"a\"]", "all elements of a list have one type"),
        ("println(P(1))", "a record is made by `P { x = ... }`"),
        ("println(C.Red)", "a case of an enum stands alone: `Red`"),
        (
            "def f(s: string): Int = 1",
            "unknown type `string`; did you mean `String`?",
        ),
        (
            "def f(s: Void): Int = 1",
            "unknown type `Void`; did you mean `Unit`?",
        ),
        ("val xs: List[Int] = [1]", "`List<Int>`"),
        ("val a = 1\nval b: Double = a", "`double(x)` converts"),
        (
            "val a = 1\nprintln(\"${a}\")",
            "`#{a}` stands for the value",
        ),
        ("def main() = println(1)", "end it with `main()`"),
        ("println(\"ab\" * 3)", "`text.repeat(n)`"),
        (
            "println(base64(1))",
            "there is `toBase64` of `std.encoding`",
        ),
        (
            "println(JNum(1L))",
            "undefined variable `JNum` -- `import std.json` brings one",
        ),
        ("println([1].first())", "did you mean `head`?"),
        (
            "import std.concurrent\nlock().withLock(() => 1)",
            "`withLock` field; it has `hold`, `place`, `state`, `wait`",
        ),
        (
            "println(%[\"a\": 1].has(\"a\"))",
            "did you mean `containsKey`?",
        ),
        (
            "println(Array#fromList([1]).take(1))",
            "a list has it, `xs.toList().take(...)` with `import std.list`",
        ),
        (
            "println(spawn(() => 1))",
            "`task(() => ...)` of `std.concurrent`",
        ),
        (
            "println(\"a b\".split(\"\\\\s+\"))",
            "`regex(...).split(text)`",
        ),
        (
            "println(\"ab\".replaceAll(\"[^a]\", \"\"))",
            "for a pattern there is",
        ),
        (
            "println(format(\"%d of %d\", [1, 2]))",
            "`format` puts the values where `{}` stands",
        ),
        (
            "def area(w: Int, h: Int): Int = w * h\nprintln(area(1))",
            "`area` expects 2 arguments but got 1 -- it is `area(w: Int, h: Int)`, a ",
        ),
        (
            "println(\"7\".repeat())",
            "expects 1 argument but got 0 -- it is `repeat(count)`, a (Int) => String",
        ),
        (
            "import std.list\nprintln([1 2].slice(1))",
            "expects 2 arguments but got 1 -- it is `slice(from, to)`, a ",
        ),
        (
            "println(P {})",
            "expects 1 field but got 0; it is `P { x: Int }`",
        ),
        (
            "[record { x: 1; i: 2 }].map(((x, i)) => x)",
            "a record is no tuple",
        ),
        (
            "println(P { x = 1 } * P { x = 2 })",
            "an extension method `times`",
        ),
        (
            "import std.list\n[1].zipWithIndex().map((p) => p.item)",
            "a tuple has `t._1`",
        ),
        (
            "import std.concurrent\nlock().synchronized(() => 1)",
            "it has `hold`,",
        ),
    ];
    let texts = cases.map(|(program, _)| format!("{record}{program}\n"));
    let names: Vec<String> = (0..cases.len())
        .map(|index| format!("c{index}.kl"))
        .collect();
    let files: Vec<(&str, &str)> = names
        .iter()
        .zip(&texts)
        .map(|(name, text)| (name.as_str(), text.as_str()))
        .collect();
    let project = Project::new("habits", &files);
    for (name, (program, part)) in names.iter().zip(cases) {
        let (_, _, stderr) = project.run(&["check", name]);
        assert!(stderr.contains(part), "{program}: {stderr}");
    }
    // Shell variables are text, and a type parameter may have such a name.
    let quiet = "def f<text>(x: text): text = x\nprintln(f(\"${HOME}\"))\n\
                 println(\"a.b[0]\".split(\".\"))\n";
    let project = Project::new("no-habits", &[("a.kl", quiet)]);
    let (status, _, stderr) = project.run(&["--deny-warnings", "check", "a.kl"]);
    assert_eq!((status, stderr.as_str()), (Some(0), ""));
}
