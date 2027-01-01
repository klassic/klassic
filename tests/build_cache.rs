//! What `klassic` keeps of earlier builds, and the work it does on several
//! threads: neither may show in what a command prints or writes.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{Duration, SystemTime};

/// A directory for the sources and one for the cache, both removed at the end.
struct Project {
    root: PathBuf,
    cache: PathBuf,
}

impl Project {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("klassic-kept-{}-{name}", std::process::id()));
        let cache = root.with_extension("cache");
        fs::create_dir_all(&root).expect("directory should be created");
        Self { root, cache }
    }

    fn write(&self, path: &str, text: &str) {
        let path = self.root.join(path);
        fs::create_dir_all(path.parent().expect("file in the project"))
            .expect("directory should be created");
        fs::write(path, text).expect("source should write");
    }

    fn run_with(&self, cache: &Path, args: &[&str]) -> (Option<i32>, String, String) {
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(args)
            .current_dir(&self.root)
            .env("KLASSIC_CACHE", cache)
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

    /// The exit code, standard output and standard error of `klassic args`.
    fn run(&self, args: &[&str]) -> (Option<i32>, String, String) {
        self.run_with(&self.cache, args)
    }

    fn entries(&self) -> Vec<PathBuf> {
        let Ok(directory) = fs::read_dir(&self.cache) else {
            return Vec::new();
        };
        let mut entries: Vec<PathBuf> = directory
            .map(|entry| entry.expect("entry").path())
            .collect();
        entries.sort();
        entries
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.root);
        let _ = fs::remove_dir_all(&self.cache);
    }
}

fn printed(text: &str) -> (Option<i32>, String, String) {
    (Some(0), text.to_owned(), String::new())
}

const LONG_AGO: SystemTime = SystemTime::UNIX_EPOCH;

/// Whether `run` took what it needed from the one entry there is: a use is
/// noted in the time of the file.
fn uses_the_entry(project: &Project, run: impl FnOnce()) -> bool {
    let entries = project.entries();
    let [entry] = entries.as_slice() else {
        panic!("one entry expected: {entries:?}");
    };
    let time = LONG_AGO + Duration::from_secs(1_000_000);
    let file = fs::File::options().append(true).open(entry);
    file.expect("entry").set_modified(time).expect("time");
    run();
    let used = fs::metadata(entry).and_then(|metadata| metadata.modified());
    used.expect("time") != time && project.entries() == entries
}

#[test]
fn a_program_is_built_again_when_a_file_in_it_changes() {
    let project = Project::new("embedded");
    project.write(
        "main.kl",
        "import lib.words\nprintln(note() + Map#keys(Dir#embedded(\"files\")))\n",
    );
    project.write(
        "lib/words.kl",
        "module lib.words\nexport def note(): String = FileInput#embedded(\"note.txt\")\n",
    );
    project.write("lib/note.txt", "one");
    project.write("files/a", "");
    assert_eq!(project.run(&["main.kl"]), printed("one[a]\n"));
    assert!(uses_the_entry(&project, || {
        assert_eq!(project.run(&["main.kl"]), printed("one[a]\n"));
    }));
    project.write("lib/note.txt", "two");
    assert_eq!(project.run(&["main.kl"]), printed("two[a]\n"));
    project.write("files/b/c", "");
    assert_eq!(project.run(&["main.kl"]), printed("two[a, b/c]\n"));
    // What cannot be part of the program.
    for (path, problem) in [
        ("none", "lib/none` cannot be embedded: "),
        (
            "../main.kl",
            "name something in the directory of this source",
        ),
    ] {
        project.write(
            "lib/words.kl",
            &format!(
                "module lib.words\nexport def note(): String = FileInput#embedded(\"{path}\")\n"
            ),
        );
        let (code, _, errors) = project.run(&["check", "main.kl"]);
        assert_eq!(code, Some(1));
        assert!(errors.contains("lib.words:2:29: "), "{errors}");
        assert!(errors.contains(problem), "{errors}");
    }
    project.write("main.kl", "val name = \"a\"\nDir#embedded(name)\n");
    let (_, _, errors) = project.run(&["main.kl"]);
    assert!(errors.contains("main.kl:2:1: `Dir#embedded` needs the path as a literal"));
}

#[test]
fn a_program_is_built_again_only_after_a_change() {
    let project = Project::new("change");
    project.write("main.kl", "import a.b\nprintln(answer())\n");
    project.write("a/b.kl", "module a.b\nexport def answer(): Int = 1\n");
    assert_eq!(project.run(&["main.kl"]), printed("1\n"));
    assert!(uses_the_entry(&project, || {
        assert_eq!(project.run(&["main.kl"]), printed("1\n"));
    }));
    // `build` wants the same executable.
    assert!(uses_the_entry(&project, || {
        assert_eq!(project.run(&["build", "main.kl", "-o", "p"]).0, Some(0));
    }));
    // As long as before, and perhaps within the same tick of the clock.
    project.write("a/b.kl", "module a.b\nexport def answer(): Int = 2\n");
    assert_eq!(project.run(&["main.kl"]), printed("2\n"));
    assert_eq!(project.entries().len(), 2);
    project.write("main.kl", "import a.b\nprintln(answer() + 1)\n");
    assert_eq!(project.run(&["main.kl"]), printed("3\n"));
    // What was there before is still known.
    project.write("a/b.kl", "module a.b\nexport def answer(): Int = 1\n");
    project.write("main.kl", "import a.b\nprintln(answer())\n");
    assert_eq!(project.run(&["main.kl"]), printed("1\n"));
    assert_eq!(project.entries().len(), 3);
}

#[test]
fn options_and_mistakes_are_not_mixed_up() {
    let project = Project::new("options");
    project.write("main.kl", "val unused = 1\nprintln(1 / (1 - 1))\n");
    let first = project.run(&["main.kl"]);
    assert_ne!(first.0, Some(0));
    assert!(first.2.contains("unused"), "{first:?}");
    // The warning and the failure of the program come every time.
    assert_eq!(project.run(&["main.kl"]), first);
    let check = project.run(&["check", "main.kl"]);
    assert_eq!(check.0, Some(0));
    assert!(check.2.contains("unused"), "{check:?}");
    assert_eq!(project.run(&["check", "main.kl"]), check);
    let denied = project.run(&["--deny-warnings", "check", "main.kl"]);
    assert_eq!(denied.0, Some(1));
    assert_eq!(
        project.run(&["--deny-warnings", "check", "main.kl"]),
        denied
    );
    project.write("main.kl", "println(1 + true)\n");
    let wrong = project.run(&["main.kl"]);
    assert_eq!(wrong.0, Some(1));
    assert_eq!(project.run(&["main.kl"]), wrong);
}

#[test]
fn a_cache_that_is_off_or_damaged_does_no_harm() {
    let project = Project::new("off");
    project.write("main.kl", "println(\"here\")\n");
    assert_eq!(
        project.run_with(Path::new("off"), &["main.kl"]),
        printed("here\n")
    );
    assert_eq!(fs::read_dir(&project.root).expect("project").count(), 1);
    assert_eq!(project.run(&["main.kl"]), printed("here\n"));
    for entry in project.entries() {
        let mut bytes = fs::read(&entry).expect("entry");
        let middle = bytes.len() / 2;
        bytes[middle] ^= 1;
        fs::write(&entry, bytes).expect("entry should write");
    }
    assert_eq!(project.run(&["main.kl"]), printed("here\n"));
    // A place where nothing can be written.
    let file = project.root.join("main.kl");
    assert_eq!(project.run_with(&file, &["main.kl"]), printed("here\n"));
}

/// More files than threads, some of which take longer than others.
#[test]
fn files_are_reported_in_their_order() {
    let project = Project::new("order");
    let mut checked = String::new();
    let mut tested = String::new();
    for index in 10..40 {
        let slow = if index % 7 == 0 {
            "import std.http\n"
        } else {
            ""
        };
        project.write(
            &format!("t{index}.kl"),
            &format!(
                "{slow}@test def works{index}() = assertResult({index})({index})\n\
                 def later() = {{\n  val unused{index} = 1\n  2\n}}\nprintln(later())\n"
            ),
        );
        checked += &format!("t{index}.kl:unused{index}\n");
        tested += &format!("t{index}.kl\n  ok    works{index}\n");
    }
    tested += "30 passed, 0 failed\n";
    let places = |errors: &str| -> String {
        errors
            .lines()
            .filter_map(|line| {
                let (file, message) = line.split_once(':')?;
                let (_, name) = message.split_once("nothing uses `")?;
                Some(format!("{file}:{}\n", name.split('`').next()?))
            })
            .collect()
    };
    for _ in 0..2 {
        let (code, _, errors) = project.run(&["check", "."]);
        assert_eq!(code, Some(0), "{errors}");
        assert_eq!(places(&errors), checked, "{errors}");
        let (code, output, _) = project.run(&["test", "."]);
        assert_eq!((code, output.as_str()), (Some(0), tested.as_str()));
    }
}

/// The same program gives the same file, byte by byte, in every run.
#[test]
fn builds_can_be_repeated() {
    let project = Project::new("repeat");
    project.write(
        "main.kl",
        "import std.json\nimport std.list\n\
         def counter(a: Int, b: Int, c: Int, d: Int) = {\n\
         \x20 mutable w = a\n  mutable x = b\n  mutable y = c\n  mutable z = d\n\
         \x20 () => { w = w + 1; x = x + w; y = y + x; z = z + y; w + x + y + z }\n}\n\
         val f = counter(1, 2, 3, 4)\nprintln(f() + f())\nprintln(parse(\"[1, 2]\"))\n",
    );
    let off = Path::new("off");
    for target in [
        "x86_64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let build = |name: &str| {
            let args = ["--target", target, "build", "main.kl", "-o", name];
            let (code, _, errors) = project.run_with(off, &args);
            assert_eq!(code, Some(0), "{errors}");
            fs::read(project.root.join(name)).expect("executable")
        };
        let first = build("p");
        for _ in 0..3 {
            // The name goes into the signature of a Mach-O file.
            assert!(build("p") == first, "{target}");
        }
    }
}

/// An import costs next to nothing if the program does not use it. That took a
/// second once, because a table of another module led back to all of it.
#[test]
fn what_an_import_brings_is_left_out_unless_used() {
    let project = Project::new("imports");
    let size = |text: &str| {
        project.write("main.kl", text);
        let (code, _, errors) =
            project.run_with(Path::new("off"), &["build", "main.kl", "-o", "p"]);
        assert_eq!(code, Some(0), "{errors}");
        fs::metadata(project.root.join("p"))
            .expect("executable")
            .len()
    };
    let plain = size("println(1)\n");
    for module in ["std.http", "std.compress", "std.json", "std.regex"] {
        let importing = size(&format!("import {module}\nprintln(1)\n"));
        assert!(
            importing < plain + plain / 2,
            "{module}: {plain} bytes became {importing}"
        );
    }
}

#[test]
fn build_controls_report_reuse_and_clean_only_cache_entries() {
    let project = Project::new("controls");
    project.write("main.kl", "println(42)");
    let build = [
        "build",
        "--timings",
        "--explain-rebuild",
        "main.kl",
        "-o",
        "out.exe",
    ];
    for reason in ["whole-program cache miss", "whole-program cache hit"] {
        let (status, _, report) = project.run(&build);
        assert_eq!(status, Some(0), "{report}");
        assert!(
            report.contains(reason) && report.contains("build including output"),
            "{report}"
        );
    }
    let unrelated = project.cache.join("notes");
    fs::write(&unrelated, "keep").unwrap();
    assert_eq!(project.run(&["clean"]), printed(""));
    assert_eq!(project.entries(), vec![unrelated.clone()]);
    let mut uncached = build.to_vec();
    uncached.push("--no-cache");
    let (status, _, report) = project.run(&uncached);
    assert_eq!(status, Some(0), "{report}");
    assert!(report.contains("--no-cache"));
    assert_eq!(project.entries(), vec![unrelated]);
}

#[test]
fn unchanged_module_reuses_relative_spans_in_both_backends() {
    let project = Project::new("module-reuse");
    project.write("main.kl", "import a\nimport b\nprintln(second(first(4)))\n");
    project.write("a.kl", "module a\nexport def first(x: Int): Int = x * 2\n");
    project.write("b.kl", "module b\nexport def second(x: Int): Int = x + 1\n");
    let build = [
        "build",
        "--jobs",
        "1",
        "--explain-rebuild",
        "main.kl",
        "-o",
        "app.exe",
    ];
    let (status, _, log) = project.run(&build);
    assert_eq!(status, Some(0), "{log}");
    assert!(log.contains("parse b"), "{log}");
    project.write(
        "a.kl",
        "module a\nexport def first(x: Int): Int = x * 22 + 1000\n",
    );
    for target in [None, Some("wasm32-wasip1")] {
        let mut args = build.to_vec();
        args[2] = "4";
        if let Some(name) = target {
            args.extend(["--target", name]);
        }
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{log}");
        assert!(log.contains("reuse syntax b"), "{log}");
        if target.is_none() {
            assert!(
                log.contains("interface a: source changed, exported signatures unchanged"),
                "{log}"
            );
        }
        let file = project.root.join("app.exe");
        let cached = fs::read(&file).unwrap();
        args.push("--no-cache");
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{log}");
        assert_eq!(cached, fs::read(file).unwrap());
    }
}

#[test]
fn wasm_objects_are_relocated_when_earlier_functions_change() {
    let project = Project::new("relocate-wasm");
    project.write(
        "main.kl",
        "import a\nimport b\nprintln(first())\nprintln(second())\n",
    );
    project.write("a.kl", "module a\nexport def first(): String = \"short\"\n");
    project.write(
        "b.kl",
        "module b\nexport def second(): String = \"still here\"\n",
    );
    let mut args = vec![
        "build",
        "--explain-rebuild",
        "--target",
        "wasm32-wasip1",
        "main.kl",
        "-o",
        "out.wasm",
    ];
    let (status, _, log) = project.run(&args);
    assert_eq!(status, Some(0), "{log}");
    assert!(log.contains("emit Wasm object"), "{log}");
    project.write(
        "a.kl",
        "module a\nexport def first(): String = \"different size\"\n",
    );
    let (status, _, log) = project.run(&args);
    assert_eq!(status, Some(0), "{log}");
    assert!(
        log.lines()
            .any(|line| line.contains("reuse Wasm object") && line.contains("second")),
        "{log}"
    );
    let path = project.root.join("out.wasm");
    let incremental = fs::read(&path).unwrap();
    args.push("--no-cache");
    assert_eq!(project.run(&args).0, Some(0));
    assert_eq!(incremental, fs::read(path).unwrap());
    project.write(
        "a.kl",
        "module a\nexport def first(x: Int): String = x.toString()\n",
    );
    args.pop();
    let cached = project.run(&args);
    args.push("--no-cache");
    let clean = project.run(&args);
    assert_eq!(cached.0, Some(1));
    assert_eq!(clean.0, Some(1));
    let diagnostic = |log: &str| {
        log.lines()
            .skip_while(|line| !line.starts_with("main.kl:"))
            .collect::<Vec<_>>()
            .join("\n")
    };
    let expected = diagnostic(&clean.2);
    assert!(!expected.is_empty(), "{}", clean.2);
    assert_eq!(diagnostic(&cached.2), expected);
}

#[test]
fn empty_results_string_patterns_and_array_checks_keep_their_callers() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("empty-results-{target}"));
        let source = r#"module corelib
def initial(a: Int): Int = {
    val nested: Array<Array<Int>> = Array#empty()
    nested.size() + a
}
export def blank(): List<String> = {
    mutable z = 0
    EXTRA
    []
}
export def describe(text: String): Int = {
    mutable z = 0
    EXTRA
    text match { case "plain" => 1; case _ => 2 }
}
export def work(n: Int): Int = {
    val xs: Array<String> = Array#new(1, "plain")
    Array#push(xs, "hello")
    val name = Array#pop(xs)
    mutable z = n
    EXTRA
    while(z > 0) { z -= initial(1) }
    z + size(blank()) + describe(name)
}
"#
        .replace("EXTRA", &"z += 1\n".repeat(55));
        p.write("corelib.kl", &source);
        p.write("main.kl", "import corelib\nprintln(work(3))\n");
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        for symbol in ["blank", "describe", "work"] {
            assert!(
                log.contains(&format!("reuse native object __mod_corelib__{symbol}")),
                "{target}: {log}"
            );
        }
        assert!(
            clean == fs::read(p.root.join("app")).unwrap(),
            "{target}: {log}"
        );
    }
}

#[test]
fn native_collection_imports_survive_an_earlier_seed_and_different_call_order() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("map-import-{target}"));
        let source = format!(
            "module corelib\nexport def work(n: Int): Int = {{\nval entries = %[\"a\": n, \"b\": 4]\nmutable r = n\n{}size(entries) + r\n}}\n",
            "r += 1\n".repeat(50)
        );
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        let path = p.root.join("app.exe");
        for lead in ["", "val extra = %[1: 2]\nprintln(size(extra))\n"] {
            p.write("corelib.kl", &source);
            p.write(
                "main.kl",
                &format!("import corelib\n{lead}println(work(3))\n"),
            );
            build(&app);
            let clean = fs::read(&path).unwrap();
            build(&["--emit-module", "corelib.kl"]);
            fs::remove_file(p.root.join("corelib.kl")).unwrap();
            let log = build(&app);
            assert!(
                log.contains("reuse native object __mod_corelib__work"),
                "{target}: {log}"
            );
            assert!(clean == fs::read(&path).unwrap(), "{target}: {log}");
            fs::remove_file(p.root.join("corelib.klo")).unwrap();
        }
    }
}

#[test]
fn a_native_caller_imports_specializations_by_argument_and_result_layout() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("generic-call-{target}"));
        let source = format!(
            "module corelib\nmutable seen = 1\ndef echo<a>(x: a): a = x\ndef remember<a>(x: a): a = {{ seen += 1\n x }}\nexport def work(n: Int): Int = {{\n mutable r = n\n{} echo(r) + echo(r + 1) + remember(r) + seen\n}}\n",
            " r += 1\n".repeat(60)
        );
        p.write("corelib.kl", &source);
        p.write(
            "main.kl",
            "import corelib\ndef other<a>(x: a): a = x\nprintln(other(true))\nprintln(work(3))\n",
        );
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        for symbol in ["work", "echo#", "remember#"] {
            assert!(
                log.contains(&format!("reuse native object __mod_corelib__{symbol}")),
                "{target}: {log}"
            );
        }
        assert!(
            clean == fs::read(p.root.join("app")).unwrap(),
            "{target}: {log}"
        );
    }
}

#[test]
fn nested_callbacks_import_the_outer_capture_graph() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("nested-call-{target}"));
        p.write(
            "steps.kl",
            &format!(
                r#"module steps
def twice(n: Int, f: (Int) => Int): Int = {{
  mutable x = n
{}  f(x) + f(n)
}}
def outer(k: Int, op: (Int) => Int): Int = {{
  mutable y = k
{}  twice(y, (a) => op(a + k))
}}
export def applyBoth(n: Int): Int = outer(n, (v) => v + n)
"#,
                "  x += 1\n".repeat(50),
                "  y += 1\n".repeat(50)
            ),
        );
        let build = |args: &[&str]| {
            let flags = ["build", "--target", target, "--explain-rebuild"];
            let (code, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        let file = p.root.join("app.exe");
        for n in [1, 12] {
            p.write(
                "main.kl",
                &format!("import steps\nprintln(applyBoth({n}))\n"),
            );
            let log = build(&app);
            let image = fs::read(&file).unwrap();
            build(&[&app[..], &["--no-cache"]].concat());
            assert!(image == fs::read(&file).unwrap(), "{target}: {log}");
            if n == 12 {
                for name in ["outer", "twice"] {
                    assert!(
                        log.contains(&format!("reuse native object __mod_steps__{name}#")),
                        "{target}: {log}"
                    );
                    assert!(
                        !log.contains(&format!("compile native body __mod_steps__{name}#")),
                        "{target}: {log}"
                    );
                }
                if is_native_host(target) {
                    let output = Command::new(&file).output().unwrap();
                    assert!(output.status.success(), "{output:?}");
                    assert_eq!(output.stdout, b"222\n");
                }
            }
        }
    }
}

#[test]
fn a_captured_lambda_specialization_survives_relocation_and_tracks_edits() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("lambda-object-{target}"));
        p.write("main.kl", "import corelib\nprintln(work(3))\n");
        let source = r#"module corelib
def loop(n: Int, f: (Int) => Int): Int = {
    mutable x = n
    mutable a = 0
    while(x > 0) {
        a += f(x)
        x -= 1
    }
    a
}
def inc(k: Int): Int = k + 1
export def work(n: Int): Int = loop(n, (k) => inc(k + n))
"#;
        let build = |args: &[&str]| {
            let common = ["build", "--target", target, "--explain-rebuild"];
            let (status, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let file = p.root.join("app");
        let mut previous = None;
        for sign in ["+", "-"] {
            p.write(
                "corelib.kl",
                &source.replace("k + n", &format!("k {sign} n")),
            );
            build(&["--no-cache", "main.kl", "-o", "app"]);
            let clean = fs::read(&file).unwrap();
            if let Some(old) = previous {
                assert!(old != clean);
            }
            let log = build(&["--emit-module", "corelib.kl"]);
            assert!(
                log.contains("emit native object __mod_corelib__loop#"),
                "{log}"
            );
            fs::remove_file(p.root.join("corelib.kl")).unwrap();
            let log = build(&["--no-cache", "main.kl", "-o", "app"]);
            assert!(
                log.contains("reuse native object __mod_corelib__loop#"),
                "{log}"
            );
            assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
            previous = Some(clean);
            // The extra higher-order call takes the first specialization
            // slot. Its capture and code differ from the published one.
            p.write(
                "early.kl",
                &source
                    .replace("corelib", "early")
                    .replace("loop", "alt")
                    .replace("work", "before")
                    .replace("k + n", "k * n"),
            );
            p.write(
                "main.kl",
                "import early\nimport corelib\nprintln(work(3))\nprintln(before(7))\n",
            );
            let linked = build(&["--no-cache", "main.kl", "-o", "app"]);
            assert!(
                linked.contains("reuse native object __mod_corelib__loop#1")
                    && linked.contains("reuse native object __mod_corelib__work"),
                "{target}: {linked}"
            );
            let reordered = fs::read(&file).unwrap();
            p.write(
                "corelib.kl",
                &source.replace("k + n", &format!("k {sign} n")),
            );
            build(&["--no-cache", "main.kl", "-o", "app"]);
            assert!(reordered == fs::read(&file).unwrap(), "{target}");
            p.write("main.kl", "import corelib\nprintln(work(3))\n");
        }
    }
}

#[test]
fn a_nonreturning_import_cannot_hide_a_later_return_value() {
    let p = Project::new("diverging");
    p.write("main.kl", "import report\nprintln(run(2))\n");
    let build = |args: &[&str]| {
        let (status, _, log) = p.run(
            &[
                &["build", "--target", "linux-x86_64", "--explain-rebuild"][..],
                args,
            ]
            .concat(),
        );
        assert_eq!(status, Some(0), "{log}");
        log
    };
    let source = |value: &str| {
        format!(
            "module report\ndef ending(n:Int) = {value}\nexport def run(n:Int):Int = if(n > 0) n else ending(n)\n"
        )
    };
    p.write("report.kl", &source("__fail(\"bad \" + n)"));
    let app = ["main.kl", "-o", "app"];
    build(&app);
    let expected = fs::read(p.root.join("app")).unwrap();
    build(&["--emit-module", "report.kl", "--no-cache"]);
    fs::remove_file(p.root.join("report.kl")).unwrap();
    let log = build(&[&["--no-cache"][..], &app].concat());
    assert!(
        log.contains("reuse native object __mod_report__run"),
        "{log}"
    );
    assert!(expected == fs::read(p.root.join("app")).unwrap());
    fs::remove_file(p.root.join("report.klo")).unwrap();
    p.write("report.kl", &source("n + 1"));
    let log = build(&app);
    let updated = fs::read(p.root.join("app")).unwrap();
    assert!(
        !log.contains("reuse native object __mod_report__run"),
        "{log}"
    );
    build(&[&["--no-cache"][..], &app].concat());
    assert!(updated == fs::read(p.root.join("app")).unwrap());
}

#[test]
fn string_routines_move_between_the_first_users_at_link_time() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("text-imports-{target}"));
        let source = "module words\nexport def cut(text:String, n:Int):String = substring(text, n, length(text))\n";
        let build = |args: &[&str]| {
            let (status, _, log) = p.run(
                &[
                    &[
                        "build",
                        "--target",
                        target,
                        "--no-cache",
                        "--explain-rebuild",
                    ][..],
                    args,
                ]
                .concat(),
            );
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        for earlier in ["", "println(length(input))\n"] {
            p.write("words.kl", source);
            p.write(
                "main.kl",
                &format!(
                    "import words\nval input = \"{}\"\n{earlier}println(cut(input, 69))\n",
                    "ab".repeat(36)
                ),
            );
            let app = ["main.kl", "-o", "app"];
            build(&app);
            let expected = fs::read(p.root.join("app")).unwrap();
            build(&["--emit-module", "words.kl"]);
            fs::remove_file(p.root.join("words.kl")).unwrap();
            let log = build(&app);
            assert!(
                log.contains("reuse native object __mod_words__cut"),
                "{target}: {log}"
            );
            assert!(
                expected == fs::read(p.root.join("app")).unwrap(),
                "{target}: {log}"
            );
            fs::remove_file(p.root.join("words.klo")).unwrap();
        }
    }
}

#[test]
fn binary_file_operations_preserve_errors_and_cleanup_after_relocation() {
    let p = Project::new("file-reports");
    p.write(
        "storage.kl",
        r#"module storage
export def roundtrip(path: String, data: String): String = {
    FileOutput#write(path, data)
    FileOutput#append(path, "!")
    FileInput#all(path)
}
export def missing(path: String): String = {
     val message = __attempt(() => {
        { FileInput#all(path) } finally { FileOutput#write("marker", "done") }
        ()
    })
    message
}
"#,
    );
    p.write(
        "main.kl",
        "import storage\nprintln(roundtrip(\"note\", \"saved\"))\nprintln(missing(\"absent\"))\n",
    );
    let build = |args: &[&str]| {
        let (status, _, log) =
            p.run(&[&["build", "--no-cache", "--explain-rebuild"][..], args].concat());
        assert_eq!(status, Some(0), "{log}");
        log
    };
    let run = || {
        let log = build(&["main.kl", "-o", "files.exe"]);
        let path = p.root.join("files.exe");
        let result = Command::new(&path).current_dir(&p.root).output().unwrap();
        assert!(
            result.status.success(),
            "{}",
            String::from_utf8_lossy(&result.stderr)
        );
        assert_eq!(fs::read_to_string(p.root.join("marker")).unwrap(), "done");
        fs::remove_file(p.root.join("marker")).unwrap();
        let output = String::from_utf8(result.stdout)
            .unwrap()
            .replace("\r\n", "\n");
        assert!(
            output.starts_with("saved!\n") && output.contains("failed to open file"),
            "{output}"
        );
        (fs::read(path).unwrap(), log)
    };
    let expected = run().0;
    build(&["--emit-module", "storage.kl"]);
    fs::remove_file(p.root.join("storage.kl")).unwrap();
    let (actual, log) = run();
    assert!(expected == actual, "{log}");
    for symbol in ["roundtrip", "missing"] {
        assert!(
            log.contains(&format!("reuse native object __mod_storage__{symbol}")),
            "{log}"
        );
    }
}

#[test]
fn arithmetic_faults_keep_the_module_location_after_linking() {
    let p = Project::new("relocated-errors");
    p.write("extra.kl", "module extra\nexport def value(): Int = 0\n");
    p.write(
        "main.kl",
        "import extra\nimport ratios\nprintln(ratio(15, value()))\n",
    );
    p.write("ratios.kl", "module ratios\nexport def ratio(n: Int, d: Int): Int = {\nmutable x = n\nwhile(x > 20) { x -= 1 }\nx / d\n}\n");
    let run = || {
        let args = [
            "build",
            "--no-cache",
            "--explain-rebuild",
            "main.kl",
            "-o",
            "fault.exe",
        ];
        let (code, _, log) = p.run(&args);
        assert_eq!(code, Some(0), "{log}");
        let result = std::process::Command::new(p.root.join("fault.exe"))
            .current_dir(&p.root)
            .output()
            .unwrap();
        assert!(!result.status.success());
        let trace = String::from_utf8(result.stderr).unwrap();
        assert!(
            trace.contains("division by zero") && trace.contains("ratios:5:"),
            "{trace}"
        );
        (trace, log)
    };
    let clean = run().0;
    let (status, _, log) = p.run(&["build", "--no-cache", "--emit-module", "ratios.kl"]);
    assert_eq!(status, Some(0), "{log}");
    fs::remove_file(p.root.join("ratios.kl")).unwrap();
    let (linked, log) = run();
    assert_eq!(clean, linked);
    assert!(
        log.contains("reuse native object __mod_ratios__ratio"),
        "{log}"
    );
}

#[test]
fn inlined_failures_relocate_the_message_and_call_chain() {
    let p = Project::new("inline-failure");
    p.write("extra.kl", "module extra\nexport def value(): Int = 0\n");
    p.write(
        "main.kl",
        "import extra\nimport ratios\nprintln(ratio(15, value()))\n",
    );
    p.write("ratios.kl", "module ratios\ndef require(d: Int): Int = if(d == 0) __fail(\"zero denominator\") else d\nexport def ratio(n: Int, d: Int): Int = {\nmutable x = n\nwhile(x > 0) { x -= require(d) }\nx\n}\n");
    let run = || {
        let args = [
            "build",
            "--no-cache",
            "--explain-rebuild",
            "main.kl",
            "-o",
            "fault.exe",
        ];
        let (code, _, log) = p.run(&args);
        assert_eq!(code, Some(0), "{log}");
        let result = std::process::Command::new(p.root.join("fault.exe"))
            .current_dir(&p.root)
            .output()
            .unwrap();
        assert!(!result.status.success());
        let trace = String::from_utf8(result.stderr).unwrap();
        assert!(
            trace.contains("zero denominator")
                && trace.contains("ratios:2:")
                && trace.contains("ratios:5:"),
            "{trace}"
        );
        (trace, log)
    };
    let clean = run().0;
    let (status, _, log) = p.run(&["build", "--no-cache", "--emit-module", "ratios.kl"]);
    assert_eq!(status, Some(0), "{log}");
    fs::remove_file(p.root.join("ratios.kl")).unwrap();
    let (linked, log) = run();
    assert_eq!(clean, linked);
    assert!(
        log.contains("reuse native object __mod_ratios__ratio"),
        "{log}"
    );
}

#[test]
fn collection_loops_and_arithmetic_reports_link_without_sources() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("loop-objects-{target}"));
        p.write(
            "series.kl",
            r#"module series
export {
    def steps(n: Int): List<Int> = [n, n + 1, n + 2]
    def total(xs: List<Int>): Int = {
        mutable sum = 0
        foreach(x in xs) { sum += x }
        sum
    }
    def quotient(n: Int, d: Int): Int = {
        mutable acc = n
        while(acc > 1000) { acc -= 100 }
        (acc / d) + (acc % d) + (acc << d) + (-d)
    }
}
"#,
        );
        p.write(
            "main.kl",
            "import series\nprintln(total(steps(4)) + quotient(14, 3))\n",
        );
        let run = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        run(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        run(&["--emit-module", "series.kl"]);
        fs::remove_file(p.root.join("series.kl")).unwrap();
        let log = run(&app);
        assert!(
            clean == fs::read(p.root.join("app")).unwrap(),
            "{target}: {log}"
        );
        for name in ["steps", "total", "quotient"] {
            assert!(
                log.contains(&format!("reuse native object __mod_series__{name}")),
                "{target}: {log}"
            );
        }
    }
}

#[test]
fn parallel_image_loading_never_skips_the_current_dependency_graph() {
    let p = Project::new("parallel-image");
    let app = p.root.join("app");
    let source = |value| {
        format!(
            "module steps\nexport def advance(n: Int): Int = {{\nmutable x = n\n{}x\n}}\n",
            format!("x += {value}\n").repeat(60)
        )
    };
    let build = |jobs: &str| {
        p.run(&[
            "build",
            "--jobs",
            jobs,
            "--explain-rebuild",
            "main.kl",
            "-o",
            "app",
        ])
    };
    p.write("main.kl", "import steps\nprintln(advance(4))\n");
    let mut first = None;
    for value in [1, 2, 1] {
        p.write("steps.kl", &source(value));
        let (status, _, log) = build("4");
        assert_eq!(status, Some(0), "{log}");
        let installed = fs::read(&app).unwrap();
        let (status, _, log) = p.run(&["build", "--no-cache", "main.kl", "-o", "fresh"]);
        assert_eq!(status, Some(0), "{log}");
        assert!(installed == fs::read(p.root.join("fresh")).unwrap());
        if let Some(original) = &first {
            assert_eq!(*original == installed, value == 1);
        } else {
            first = Some(installed.clone());
        }
        for jobs in ["1", "4"] {
            let (status, _, log) = build(jobs);
            assert_eq!(status, Some(0), "{log}");
            assert!(log.contains("whole-program cache hit"), "{log}");
            assert!(installed == fs::read(&app).unwrap());
        }
    }
    for bad in [
        "module steps\nexport def advance(n: String): String = n\n",
        "module steps\nimport missing\nexport def advance(n: Int): Int = missingStep(n)\n",
    ] {
        p.write("steps.kl", bad);
        let serial = build("1");
        let parallel = build("4");
        assert_eq!(serial.0, Some(1));
        assert_eq!(parallel.0, Some(1));
        assert!(!parallel.2.contains("whole-program cache hit"));
        assert_eq!(parallel.2.lines().last(), serial.2.lines().last());
        assert!(first.as_ref().unwrap() == &fs::read(&app).unwrap());
    }
    fs::remove_file(p.root.join("steps.kl")).unwrap();
    assert_eq!(build("4").0, Some(1));
    assert!(first.unwrap() == fs::read(app).unwrap());
}

#[test]
fn a_published_object_does_not_hide_a_matching_client_variant() {
    let p = Project::new("client-variant");
    p.write(
        "search.kl",
        "module search\nexport def matches(x: String): Bool = {\n\
         mutable hit = false\nif (x == \"apple\") { hit = true }\nhit\n}\n",
    );
    // The caller needs null checks in string comparisons. The library
    // and the caller agree on the signature but differ on that fact.
    p.write(
        "main.kl",
        "import search\nprintln(matches(\"apple\"))\nprintln(null)\n",
    );
    let build = |args: &[&str]| {
        let (status, _, log) = p.run(args);
        assert_eq!(status, Some(0), "{log}");
        log
    };
    build(&["build", "--no-cache", "main.kl", "-o", "fresh"]);
    build(&[
        "build",
        "--no-cache",
        "--emit-module",
        "search.kl",
        "-o",
        "search.klo",
    ]);
    fs::remove_file(p.root.join("search.kl")).unwrap();
    let expected = fs::read(p.root.join("fresh")).unwrap();
    let link = || {
        let log = build(&["build", "--explain-rebuild", "main.kl", "-o", "app"]);
        assert!(!log.contains("whole-program cache hit"), "{log}");
        assert!(fs::read(p.root.join("app")).unwrap() == expected);
        log
    };
    link();
    fs::remove_file(p.root.join("app")).unwrap();
    let image = p
        .entries()
        .into_iter()
        .find(|path| fs::read(path).unwrap().ends_with(&expected))
        .unwrap();
    fs::remove_file(image).unwrap();
    let log = link();
    assert!(
        log.contains("reuse native object __mod_search__matches"),
        "{log}"
    );
    assert!(!log.contains("plan native compile binary search "), "{log}");
}

#[test]
fn relink_cache_requires_both_the_original_image_and_an_intact_patch() {
    let p = Project::new("restore-relinked");
    p.write("main.kl", "import steps\nprintln(advance(4))\n");
    let source = |value| {
        format!(
            "module steps\nexport def advance(n: Int): Int = {{\nmutable x = n\n{}x\n}}\n",
            format!("x += {value}\n").repeat(60)
        )
    };
    let build = || {
        let (status, _, log) = p.run(&["build", "--explain-rebuild", "main.kl", "-o", "app"]);
        assert_eq!(status, Some(0), "{log}");
        (fs::read(p.root.join("app")).unwrap(), log)
    };
    p.write("steps.kl", &source(1));
    let base = build().0;
    let old = p.entries();
    let image = old
        .iter()
        .find(|path| fs::read(path).unwrap().ends_with(&base))
        .unwrap();
    p.write("steps.kl", &source(2));
    let (updated, log) = build();
    assert!(
        updated != base && log.contains("reuse linked layout"),
        "{log}"
    );
    let additions: Vec<_> = p
        .entries()
        .into_iter()
        .filter(|file| !old.contains(file))
        .collect();
    assert_eq!(additions.len(), 1);
    let patch = &additions[0];
    let mut data = fs::read(patch).unwrap();
    assert!(data.len() < updated.len());
    let (restored, log) = build();
    assert!(
        updated == restored && log.contains("whole-program cache hit"),
        "{log}"
    );
    *data.last_mut().unwrap() ^= 1;
    fs::write(patch, data).unwrap();
    let (rebuilt, log) = build();
    assert!(
        updated == rebuilt && log.contains("reuse linked layout"),
        "{log}"
    );
    fs::remove_file(image).unwrap();
    let (rebuilt, log) = build();
    assert!(
        updated == rebuilt && !log.contains("whole-program cache hit"),
        "{log}"
    );
}

#[test]
fn native_objects_relocate_across_source_offsets_and_report_blocks() {
    for target in [
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let project = Project::new(target);
        project.write(
            "main.kl",
            "import left\nimport right\nprintln(rightValue(leftValue(4)))\n",
        );
        let module = |name: &str, delta: &str| {
            format!(
                "module {name}\ndef step(n: Int): Int = {{\nmutable x = n\n{}x\n}}\nexport def {name}Value(x: Int): Int = step(x)\n",
                format!("x += {delta}\n").repeat(60)
            )
        };
        project.write("left.kl", &module("left", "1"));
        project.write("right.kl", &module("right", "2"));
        let mut args = vec![
            "build",
            "--explain-rebuild",
            "--target",
            target,
            "main.kl",
            "-o",
            "out.exe",
        ];
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{target}: {log}");
        let path = project.root.join("out.exe");
        for (edit, workers) in [("3", "1"), ("4", "4")] {
            project.write("left.kl", &module("left", edit));
            let mut incremental_args = args.clone();
            incremental_args.extend(["--jobs", workers]);
            let (status, _, log) = project.run(&incremental_args);
            assert_eq!(status, Some(0), "{target}: {log}");
            assert!(log.contains("reuse linked layout"), "{target}: {log}");
            let incremental = fs::read(&path).unwrap();
            let (status, _, repeated) = project.run(&args);
            assert_eq!(status, Some(0), "{repeated}");
            assert!(repeated.contains("whole-program cache hit"), "{repeated}");
            args.push("--no-cache");
            assert_eq!(project.run(&args).0, Some(0));
            args.pop();
            assert!(incremental == fs::read(&path).unwrap(), "{target}");
        }
        // Changes in separate modules can share the same link layout.
        project.write("left.kl", &module("left", "5"));
        project.write("right.kl", &module("right", "6"));
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{target}: {log}");
        assert_eq!(log.matches("reuse linked layout").count(), 2, "{log}");
        let incremental = fs::read(&path).unwrap();
        args.push("--no-cache");
        assert_eq!(project.run(&args).0, Some(0));
        args.pop();
        assert!(incremental == fs::read(&path).unwrap(), "{target}");
        // A diagnostic in one edit disqualifies the entire batch.
        project.write("left.kl", &module("left", "z"));
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(1), "{target}: {log}");
        assert!(!log.contains("reuse linked layout"));
        project.write("right.kl", &module("right", "2"));
        project.write("left.kl", &module("left", "100 - 12"));
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{target}: {log}");
        assert!(
            log.contains("reuse native object __mod_right__step"),
            "{target}: {log}"
        );
        assert!(
            log.contains("reuse checked function __mod_left__leftValue"),
            "{target}: {log}"
        );
        assert!(
            log.contains("emit native object __mod_left__step"),
            "{target}: {log}"
        );
        let path = project.root.join("out.exe");
        let built = fs::read(&path).unwrap();
        args.push("--no-cache");
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{target}: {log}");
        let clean = fs::read(path).unwrap();
        assert!(
            built == clean,
            "{target}: first difference at {:?}",
            built.iter().zip(&clean).position(|(a, b)| a != b)
        );
    }
}

#[test]
fn standard_units_are_shared_across_entry_points() {
    let project = Project::new("stdlib-units");
    for (name, n) in [("first.kl", 4), ("other.kl", 7)] {
        project.write(name, &format!("import std.list\nprintln(range(0, {n}))\n"));
        let mut args = vec![
            "build",
            "--target",
            "wasm32-wasip1",
            "--explain-rebuild",
            name,
            "-o",
            "app.wasm",
        ];
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(0), "{log}");
        if n == 7 {
            assert!(log.contains("reuse syntax <stdlib std.list>"), "{log}");
            assert!(log.contains("reuse Wasm object __mod_std_list"), "{log}");
        }
        let path = project.root.join("app.wasm");
        let bytes = fs::read(&path).unwrap();
        args.push("--no-cache");
        assert_eq!(project.run(&args).0, Some(0));
        assert!(bytes == fs::read(path).unwrap());
    }
}

#[test]
fn parallel_wasm_units_link_and_report_in_source_independent_order() {
    let project = Project::new("parallel-wasm");
    project.write("main.kl", "import foo\nimport bar\nprintln(a(42) + b(5))\n");
    for (module, name) in [("foo", "a"), ("bar", "b")] {
        project.write(
            &format!("{module}.kl"),
            &format!("module {module}\nexport def {name}(n: Int): String = \"{module}#{{n}}\"\n"),
        );
    }
    let run = |workers| {
        let (status, _, log) = project.run(&[
            "build",
            "--jobs",
            workers,
            "--target",
            "wasm32-wasip1",
            "--no-cache",
            "--explain-rebuild",
            "main.kl",
            "-o",
            "app.wasm",
        ]);
        assert_eq!(status, Some(0), "{log}");
        (fs::read(project.root.join("app.wasm")).unwrap(), log)
    };
    let (serial, single_log) = run("1");
    let (parallel, parallel_log) = run("4");
    assert_eq!(single_log, parallel_log);
    assert!(serial == parallel);
}

#[test]
fn signature_edges_distinguish_readers_before_and_after_shadowing() {
    // Keep the builtin spelling as well as an ordinary module binding.
    for name in ["at", "localPoint"] {
        let p = Project::new(&format!("shadowed-reader-{name}"));
        let source = "module places\ndef at(n: Int): Int = n + 1\ndef before(n: Int): Int = at(n)\nval at: Array<Int> = Array#new(2, 1)\nexport def after(n: Int): Int = before(n) + at[0]\n";
        p.write("places.kl", &source.replace(" at", &format!(" {name}")));
        p.write("main.kl", "import places\nprintln(after(3))\n");
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                "wasm32-wasip1",
                "--no-cache",
                "--explain-rebuild",
            ];
            p.run(&[&flags[..], args].concat())
        };
        let app = ["main.kl", "-o", "app.wasm"];
        assert_eq!(build(&app).0, Some(0));
        let clean = fs::read(p.root.join("app.wasm")).unwrap();
        let (status, _, log) = build(&["--emit-module", "places.kl"]);
        assert_eq!(status, Some(0), "{log}");
        fs::remove_file(p.root.join("places.kl")).unwrap();
        let (status, _, log) = build(&app);
        assert_eq!(status, Some(0), "{log}");
        if name == "localPoint" {
            assert!(
                log.contains("reuse checked function __mod_places__localPoint"),
                "{log}"
            );
        }
        for reader in ["before", "after"] {
            assert!(
                log.contains(&format!("reuse checked function __mod_places__{reader}")),
                "{log}"
            );
        }
        assert!(clean == fs::read(p.root.join("app.wasm")).unwrap());
    }
}

#[test]
fn cached_function_replaces_an_earlier_variable_of_the_same_name() {
    let p = Project::new("shadowed-variable");
    p.write("keys.kl", "module keys\nmutable held = 1\ndef before(n: Int): Int = held + n\ndef held(n: Int): Boolean = n < 0\nexport def after(n: Int): Boolean = held(before(n))\n");
    p.write("main.kl", "import keys\nprintln(after(3))\n");
    let build = |args: &[&str]| {
        let flags = [
            "build",
            "--target",
            "wasm32-wasip1",
            "--no-cache",
            "--explain-rebuild",
        ];
        p.run(&[&flags[..], args].concat())
    };
    let app = ["main.kl", "-o", "app.wasm"];
    let (status, _, log) = build(&app);
    assert_eq!(status, Some(0), "{log}");
    let clean = fs::read(p.root.join("app.wasm")).unwrap();
    let (status, _, log) = build(&["--emit-module", "keys.kl"]);
    assert_eq!(status, Some(0), "{log}");
    fs::remove_file(p.root.join("keys.kl")).unwrap();
    let (status, _, log) = build(&app);
    assert_eq!(status, Some(0), "{log}");
    for reader in ["before", "held", "after"] {
        assert!(
            log.contains(&format!("reuse checked function __mod_keys__{reader}")),
            "{log}"
        );
    }
    assert!(clean == fs::read(p.root.join("app.wasm")).unwrap());
}

#[test]
fn signature_invalidation_stops_at_the_first_unchanged_interface() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("reverse-graph-{target}"));
        p.write(
            "main.kl",
            "import last\nimport other\nprintln(last(3) + other(4))\n",
        );
        p.write(
            "last.kl",
            "module last\nimport middle\nexport def last(n: Int): Int = middle(n) + 1\n",
        );
        p.write(
            "middle.kl",
            "module middle\nimport base\nexport def middle(n: Int): Int = first(n) + 2\n",
        );
        p.write(
            "other.kl",
            "module other\nimport base\nexport def other(n: Int): Int = second(n) + 3\n",
        );
        let base = |signature: &str, body: &str| {
            p.write("base.kl", &format!(
            "module base\nexport def first({signature}): Int = {body}\nexport def second(n: Int): Int = n * 2\n"
        ))
        };
        let build = |flag: &str| {
            let (status, _, log) =
                p.run(&["build", "--target", target, flag, "main.kl", "-o", "app"]);
            assert_eq!(status, Some(0), "{log}");
            (fs::read(p.root.join("app")).unwrap(), log)
        };
        base("n: Int", "n + 1");
        build("--explain-rebuild");
        base("n: Int", "n + 5");
        let (image, log) = build("--explain-rebuild");
        assert!(
            log.contains("reuse checked function __mod_middle__middle"),
            "{log}"
        );
        assert!(
            !log.contains("invalidate checked __mod_middle__middle"),
            "{log}"
        );
        assert!(image == build("--no-cache").0);
        base("n: Int, offset: Int = 9", "n + offset");
        let (image, log) = build("--explain-rebuild");
        assert!(
            log.contains(
                "invalidate checked __mod_middle__middle: signature __mod_base__first changed"
            ),
            "{log}"
        );
        assert!(
            log.contains("signature __mod_base__first changed: 1 prior direct user"),
            "{log}"
        );
        for name in ["__mod_last__last", "__mod_other__other"] {
            assert!(
                log.contains(&format!("reuse checked function {name}")),
                "{log}"
            );
            assert!(
                !log.contains(&format!("invalidate checked {name}")),
                "{log}"
            );
        }
        assert!(image == build("--no-cache").0);
        p.write(
            "middle.kl",
            "module middle\nimport base\nexport def middle(n: Int): Int = second(n) + 2\n",
        );
        build("--explain-rebuild");
        base("n: Int", "n + 42");
        let (image, log) = build("--explain-rebuild");
        assert!(
            log.contains("reuse checked function __mod_middle__middle"),
            "{log}"
        );
        assert!(
            !log.contains("invalidate checked __mod_middle__middle"),
            "{log}"
        );
        assert!(image == build("--no-cache").0);
    }
}

#[test]
fn changing_a_public_signature_reuses_unrelated_units() {
    let project = Project::new("independent-api");
    project.write(
        "main.kl",
        "import left\nimport right\nprintln(a(42) + callB(5))\n",
    );
    project.write(
        "right.kl",
        // A small arithmetic function is inlined into the entry and has
        // no standalone machine object to reuse.
        &format!(
            "module right\nexport def b(n: Int): Int = {{\nmutable x = n\n{}x\n}}\nexport def callB(n: Int): Int = b(n)\n",
            "x += 1\n".repeat(60)
        ),
    );
    for (target, object) in [
        ("linux-x86_64", "native"),
        ("wasm32-wasip1", "Wasm"),
        ("wasm32-unknown-unknown", "Wasm"),
    ] {
        let run = |flags: &[&str]| {
            let args = [
                "build",
                "--target",
                target,
                "--explain-rebuild",
                "main.kl",
                "-o",
                "app",
            ];
            let (status, _, log) = project.run(&[&args[..], flags].concat());
            assert_eq!(status, Some(0), "{log}");
            (fs::read(project.root.join("app")).unwrap(), log)
        };
        project.write(
            "left.kl",
            "module left\nexport def a(n: Int): Int = n + 1\n",
        );
        run(&[]);
        project.write(
            "left.kl",
            "module left\nexport def a(n: Int, offset: Int = 3): Int = n + offset\n",
        );
        let (linked, log) = run(&[]);
        assert!(log.contains("reuse syntax right"), "{log}");
        assert!(log.contains("interface left: public API changed"), "{log}");
        assert!(
            log.contains("reuse checked function __mod_right__b"),
            "{log}"
        );
        assert!(
            log.contains(&format!("reuse {object} object __mod_right__b")),
            "{log}"
        );
        assert!(
            !log.contains(&format!("emit {object} object __mod_right__b")),
            "{log}"
        );
        assert!(linked == run(&["--no-cache"]).0);

        // Changing the nominal types in left makes name resolution visit
        // the call in right. Visiting empty type arguments must be a no-op.
        project.write(
            "left.kl",
            "module left\nexport def a(n: Int, offset: Int = 3): Int = n + offset\nexport enum Added { case First; case Second(value: Int) }\n",
        );
        let (linked, log) = run(&[]);
        assert!(
            log.contains("reuse checked function __mod_right__callB"),
            "{log}"
        );
        assert!(linked == run(&["--no-cache"]).0);
    }
}

#[test]
fn build_sessions_recheck_the_project_after_errors_and_recover() {
    use std::io::{BufRead, BufReader, Write};
    use std::process::Stdio;

    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let project = Project::new(&format!("session-{target}"));
        let args = ["build", "--target", target, "main.kl", "-o", "app"];
        project.write("main.kl", "import part\nprintln(value(2))\n");
        project.write(
            "part.kl",
            "module part\nexport def value(n: Int): Int = n + 1\n",
        );
        let mut child = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(args)
            .arg("--session")
            .env("KLASSIC_CACHE", &project.cache)
            .current_dir(&project.root)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut input = child.stdin.take().unwrap();
        let mut reader = BufReader::new(child.stdout.take().unwrap());
        let mut request = |command, expected| {
            writeln!(input, "{command}").unwrap();
            let mut response = String::new();
            reader.read_line(&mut response).unwrap();
            assert_eq!(response.trim(), expected);
        };
        let artifact = || fs::read(project.root.join("app")).unwrap();
        request("build", "ok");
        let before = artifact();
        request("clean", "invalid");
        request("build", "ok");
        assert!(before == artifact());
        project.write("part.kl", "module part\nexport def value(): Int = 1\n");
        request("build", "error");
        assert!(before == artifact());
        project.write(
            "part.kl",
            "module part\nexport def value(n: Int): Int = n + 2\n",
        );
        request("build", "ok");
        let after = artifact();
        assert!(after != before);
        drop(input);
        let result = child.wait_with_output().unwrap();
        assert!(result.status.success());
        assert!(String::from_utf8_lossy(&result.stderr).contains("main.kl:"));
        assert_eq!(
            project.run(&[&args[..], &["--no-cache"]].concat()).0,
            Some(0)
        );
        assert!(after == artifact());
    }
}

#[test]
fn output_sync_preserves_the_image_and_failure_atomicity() {
    let p = Project::new("sync-publication");
    let args = ["build", "main.kl", "-o", "program"];
    p.write("main.kl", "println(42)\n");
    let build = |sync| {
        Command::new(env!("CARGO_BIN_EXE_klassic"))
            .current_dir(&p.root)
            .env("KLASSIC_CACHE", &p.cache)
            .env("KLASSIC_SYNC_OUTPUT", sync)
            .args(args)
            .output()
            .unwrap()
    };
    let path = p.root.join("program");
    assert!(build("0").status.success());
    let expected = fs::read(&path).unwrap();
    for sync in ["1", "0"] {
        fs::write(&path, b"damaged").unwrap();
        p.write("main.kl", "println(42)\n");
        assert!(build(sync).status.success());
        assert!(expected == fs::read(&path).unwrap());
        p.write("main.kl", "println(\n");
        assert!(!build(sync).status.success());
        assert!(expected == fs::read(&path).unwrap());
    }
}

#[test]
fn concurrent_builds_publish_whole_images_and_recover_from_abandoned_staging() {
    let p = Project::new("concurrent-publish");
    let build = |source: &str, output: &str, clean: bool| {
        let mut args = vec!["build", source, "-o", output];
        if clean {
            args.push("--no-cache");
        }
        let (code, _, log) = p.run(&args);
        assert_eq!(code, Some(0), "{log}");
    };
    let sources = ["left.kl", "right.kl"];
    let expected = sources.map(|source| {
        p.write(source, &format!("println(\"{}\")\n", source.repeat(2048)));
        build(source, "app", true);
        fs::read(p.root.join("app")).unwrap()
    });
    assert!(expected[0] != expected[1]);
    let abandoned = p.root.join(".klassic-build-0-0-0");
    fs::write(&abandoned, &expected[0][..256]).unwrap();
    // Compilers compete for a previously missing destination and for the
    // same cache entries. The winning image must be complete.
    {
        let ready = std::sync::Barrier::new(4);
        let ready = &ready;
        std::thread::scope(|threads| {
            for i in 0..4 {
                let build = &build;
                threads.spawn(move || {
                    ready.wait();
                    build(sources[i % 2], "concurrent", false);
                });
            }
        });
    }
    let published = fs::read(p.root.join("concurrent")).unwrap();
    assert!(expected.contains(&published));
    for (source, image) in sources.into_iter().zip(expected.iter()) {
        build(source, "concurrent", false);
        assert!(*image == fs::read(p.root.join("concurrent")).unwrap());
    }
    assert_eq!(fs::read(&abandoned).unwrap(), expected[0][..256]);
}

#[test]
fn staged_output_cannot_replace_an_input_in_a_wide_build() {
    let project = Project::new("wide-alias");
    let mut main = String::new();
    for i in 0..24 {
        main.push_str(&format!("import part{i}\n"));
        project.write(
            &format!("part{i}.kl"),
            &format!("module part{i}\nexport def f{i}(): Int = {i}\n"),
        );
    }
    main.push_str("println(f0())\n");
    project.write("main.kl", &main);
    let input = project.root.join("part19.kl");
    let before = fs::read(&input).unwrap();
    let output = project.root.join("app");
    fs::hard_link(&input, &output).unwrap();
    for workers in ["1", "4"] {
        let (status, _, err) = project.run(&["build", "--jobs", workers, "main.kl", "-o", "app"]);
        assert_eq!(status, Some(1), "{err}");
        assert!(err.contains("refusing to overwrite build input"), "{err}");
        assert_eq!(fs::read(&input).unwrap(), before);
        assert_eq!(fs::read(&output).unwrap(), before);
        assert!(!fs::read_dir(&project.root).unwrap().flatten().any(|e| {
            e.file_name()
                .to_string_lossy()
                .starts_with(".klassic-build")
        }));
    }
}

#[test]
fn checked_type_parameters_survive_a_shift_in_inference_variables() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let project = Project::new(&format!("generics-{target}"));
        project.write("main.kl", "import early\nimport later\nprintln(pick(true, start(3), 9))\nprintln(pick(false, \"a\", \"b\"))\nprintln(keep([3, 4]))\nprintln(decrease(10, 2))\n");
        project.write(
            "early.kl",
            "module early\nexport def start(n: Int): Int = n + 1\n",
        );
        let later = "module later\nexport {\n  def pick<a>(flag: Boolean, yes: a, no: a): a = if(flag) yes else no\n  def keep<t>(xs: List<t>): List<t> = xs\n  def decrease<a>(x: a, y: a): a where Num<a> = x - y\n}\n";
        project.write("later.kl", later);
        let run = |option: &str| {
            project.run(&[
                "build", option, "--target", target, "main.kl", "-o", "program",
            ])
        };
        let (status, _, log) = run("--explain-rebuild");
        assert_eq!(status, Some(0), "{log}");
        project.write("early.kl", "module early\ndef identity<a>(v: a): a = v\nexport def start(n: Int, offset: Int = 2): Int = identity(n) + offset\n");
        let (status, _, log) = run("--explain-rebuild");
        assert_eq!(status, Some(0), "{log}");
        for name in ["pick", "keep", "decrease"] {
            assert!(
                log.contains(&format!("reuse checked function __mod_later__{name}")),
                "{log}"
            );
        }
        let file = project.root.join("program");
        let linked = fs::read(&file).unwrap();
        let (status, _, log) = run("--no-cache");
        assert_eq!(status, Some(0), "{log}");
        assert!(linked == fs::read(&file).unwrap(), "{target}");
        project.write("later.kl", &later.replace("else no", "else 42"));
        let (status, _, diagnostic) = run("--no-cache");
        assert_eq!(status, Some(1), "{diagnostic}");
        assert_eq!(
            project
                .run(&["build", "--target", target, "main.kl", "-o", "program"])
                .2,
            diagnostic
        );
    }
}

#[test]
fn independent_layout_changes_relocate_tags_and_reuse_typed_bodies() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
    ] {
        let project = Project::new(&format!("nominal-{target}"));
        project.write("main.kl", "import early\nimport later\nprintln(read(make(2)) + pick(choose(-3)) + pick(choose(0)) + pick(wrap(2)) + plus(1) + start(1))\n");
        let later = format!(
            "module later\nexport {{
            record Zebra {{ amount: Int }}
            enum Choice {{ case One(n: Int); case Zero }}
            def make(n: Int): Zebra = Zebra {{ amount = n }}
            def read(z: Zebra): Int = z.amount
            def wrap(n: Int): Choice = if(n > 0) One(n) else Zero
            def choose(n: Int): Choice = if(n < 0) choose(-n) else if(n > 0) One(n) else Zero
            def pick(c: Choice): Int = c match {{ case Zero => 0; case One(n) => n }}
            def plus(n: Int): Int = {{ mutable x = n\n{}if(x < 0) 1 else x + 4 }}
        }}\n",
            "x += 1\n".repeat(60)
        );
        project.write("later.kl", &later);
        let build = |option: &str| {
            project.run(&["build", option, "--target", target, "main.kl", "-o", "app"])
        };
        let file = project.root.join("app");
        let mut previous = None;
        for declaration in [
            "",
            "export record Aardvark { other: Int; amount: Int }\n",
            "export enum Animal { case Ant; case Bat(id: Int) }\n",
        ] {
            // Zero has tag 1. Use tag 0 in an earlier module so the
            // startup cell for Zero moves while its own schema stays put.
            let start = if declaration.contains("Animal") {
                "val animal: Animal = if(n > 0) Ant else Bat(n)\nanimal match { case Ant => n + 1; case Bat(id) => id }"
            } else {
                "n + 1"
            };
            project.write(
                "early.kl",
                &format!(
                    "module early\n{declaration}export def start(n: Int): Int = {{ {start} }}\n"
                ),
            );
            let (status, _, log) = build("--explain-rebuild");
            assert_eq!(status, Some(0), "{target}: {log}");
            let linked = fs::read(&file).unwrap();
            if let Some(old) = previous {
                for name in ["make", "read", "pick", "choose", "wrap", "plus"] {
                    assert!(
                        log.contains(&format!("reuse checked function __mod_later__{name}")),
                        "{target}: {log}"
                    );
                    if target.starts_with("wasm") {
                        assert!(
                            log.contains(&format!("reuse Wasm object __mod_later__{name}")),
                            "{target}: {log}"
                        );
                    }
                }
                if target.starts_with("wasm") {
                    assert!(old != linked, "expected different layout tables");
                } else {
                    assert!(
                        log.contains("reuse native object __mod_later__plus")
                            && log.contains("reuse native object __mod_later__choose"),
                        "{target}: {log}"
                    );
                }
                let (status, _, log) = build("--no-cache");
                assert_eq!(status, Some(0), "{target}: {log}");
                assert!(linked == fs::read(&file).unwrap(), "{target}");
            }
            previous = Some(linked);
        }
        // The body is unchanged, but its match no longer covers the type.
        project.write(
            "later.kl",
            &later.replace("case One(n: Int)", "case One(n: Int); case Two"),
        );
        let (status, _, diagnostic) = build("--no-cache");
        assert_eq!(status, Some(1), "{diagnostic}");
        assert!(diagnostic.contains("not exhaustive"), "{diagnostic}");
        let (status, _, incremental) =
            project.run(&["build", "--target", target, "main.kl", "-o", "app"]);
        assert_eq!(status, Some(1));
        assert_eq!(incremental, diagnostic);

        // A referenced field changed type. Old type facts must not mask the error.
        project.write(
            "later.kl",
            &later
                .replace("amount: Int", "amount: String")
                .replace("amount = n", "amount = \"changed\""),
        );
        let (status, _, diagnostic) = build("--no-cache");
        assert_eq!(status, Some(1), "{diagnostic}");
        let (status, _, incremental) =
            project.run(&["build", "--target", target, "main.kl", "-o", "app"]);
        assert_eq!(status, Some(1));
        assert_eq!(incremental, diagnostic);
    }
}

#[test]
fn inferred_bounds_and_receiver_choices_are_validated_on_reuse() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("constraint-{target}"));
        let main = "import early\nimport later\nprintln(start(2))\nprintln(fetch(Counter { value = 4 }))\nprintln(callit(2))\nprintln(decrease(8, 3))\n";
        let library = "module later\ndef helper(v) = v\ndef internal(n: Int) = n + 3\nexport {\n def decrease<a>(x: a, y: a): a = x - y\n record Counter { value: Int }\n extension (this: Counter) { def amount(): Int = this.value + 1 }\n def fetch(c: Counter): Int = c.amount()\n def callit(n: Int): Int = decrease(internal(helper(n)),n)\n}\n";
        p.write("main.kl", main);
        p.write("later.kl", library);
        let run = |mode: &str| p.run(&["build", "--target", target, mode, "main.kl", "-o", "out"]);
        p.write(
            "early.kl",
            "module early\nexport def start(n: Int): Int = n\n",
        );
        let (status, _, log) = run("--explain-rebuild");
        assert_eq!(status, Some(0), "{log}");
        p.write(
            "early.kl",
            "module early\nexport def start(n: Int, m: Int = 1): Int = n + m\n",
        );
        let (status, _, log) = run("--explain-rebuild");
        assert_eq!(status, Some(0), "{log}");
        for function in ["decrease", "fetch", "helper", "internal", "callit"] {
            assert!(
                log.contains(&format!("reuse checked function __mod_later__{function}")),
                "{log}"
            );
        }
        let linked = fs::read(p.root.join("out")).unwrap();
        assert_eq!(run("--no-cache").0, Some(0));
        assert!(linked == fs::read(p.root.join("out")).unwrap());
        for (source, module) in [
            (
                main.replace("decrease(8, 3)", "decrease(true, false)"),
                library.to_owned(),
            ),
            (
                main.to_owned(),
                library.replace(
                    "amount(): Int = this.value + 1",
                    "amount(): String = \"wrong\"",
                ),
            ),
            (main.to_owned(), library.replace("x - y", "x == y")),
        ] {
            p.write("main.kl", &source);
            p.write("later.kl", &module);
            let (status, _, diagnostic) = run("--no-cache");
            assert_eq!(status, Some(1), "{diagnostic}");
            let (status, _, incremental) =
                p.run(&["build", "--target", target, "main.kl", "-o", "out"]);
            assert_eq!(status, Some(1), "{incremental}");
            assert_eq!(incremental, diagnostic);
        }
    }
}

#[test]
fn switching_targets_keeps_each_linkers_objects() {
    let p = Project::new("alternate-targets");
    let targets = [
        "x86_64-unknown-linux-gnu",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ];
    p.write("lib.kl", &format!("module lib\nexport def scale(n: Double): Double = {{\nmutable x = n\n{}if(x < 0.0) 0.0 else x\n}}\n","x += 1.0\n".repeat(56)));
    let build = |target: &str, flag: &str| {
        p.run(&[
            "build", "--target", target, flag, "main.kl", "-o", "app.wasm",
        ])
    };
    for number in [1, 2] {
        p.write(
            "main.kl",
            &format!("import lib\nprintln(scale({number}.0))\n"),
        );
        for target in targets {
            let (status, _, log) = build(target, "--explain-rebuild");
            assert_eq!(status, Some(0), "{target}: {log}");
            if number == 2 {
                let kind = if target.starts_with("wasm") || target == "web" {
                    "Wasm"
                } else {
                    "native"
                };
                assert!(
                    log.contains(&format!("reuse {kind} object __mod_lib__scale")),
                    "{target}: {log}"
                );
                assert!(
                    log.contains("reuse checked function __mod_lib__scale"),
                    "{target}: {log}"
                );
                let path = p.root.join("app.wasm");
                let linked = fs::read(&path).unwrap();
                let (status, _, log) = build(target, "--no-cache");
                assert_eq!(status, Some(0), "{target}: {log}");
                assert!(linked == fs::read(&path).unwrap(), "{target}");
            }
        }
    }
}

fn is_native_host(target: &str) -> bool {
    (cfg!(all(target_os = "windows", target_arch = "x86_64")) && target == "x86_64-pc-windows-msvc")
        || (cfg!(all(target_os = "macos", target_arch = "aarch64"))
            && target == "aarch64-apple-darwin")
        || (cfg!(all(
            target_os = "linux",
            target_arch = "x86_64",
            target_env = "gnu"
        )) && target == "linux-x86_64")
        || (cfg!(all(
            target_os = "linux",
            target_arch = "aarch64",
            target_env = "gnu"
        )) && target == "aarch64-unknown-linux-gnu")
}

#[test]
fn replayed_threads_supply_globals_read_through_nested_calls() {
    // #1044 can reuse a task during the very first build. #1040 needs a
    // second process to import the stored worker after a source edit.
    for (name, symbol, source) in [
        (
            "folder",
            "__mod_std_concurrent__task",
            r#"
import std.terminal.{withRawTerminal, readKey}
import std.concurrent.{task}
def nextKey(f: () => String?): String? = {
  if(args().isEmpty()) return f()
  val input = task(f)
  input.await()
}
withRawTerminal(() => println(nextKey(() => readKey()) ?? ""))
"#,
        ),
        (
            "http",
            "__mod_std_workers__workersWatch",
            r#"
import std.http.{serveOn, respond}
import std.net.{listen}
val s = listen(0)
thread(() => serveOn(s, (r) => respond(200, r.path), threads = 2))
s.close()
"#,
        ),
    ] {
        let p = Project::new(&format!("thread-globals-{name}"));
        let build = |flags: &[&str]| {
            let args = ["build", "--explain-rebuild", "main.kl", "-o", "app.exe"];
            let (status, _, log) = p.run(&[&args[..], flags].concat());
            assert_eq!(status, Some(0), "{name}: {log}");
            log
        };
        p.write("main.kl", source);
        build(&[]);
        p.write("main.kl", &format!("{source}// unrelated edit\n"));
        let log = build(&[]);
        assert!(
            log.contains(&format!("reuse native object {symbol}")),
            "{name}: {log}"
        );
        let app = p.root.join("app.exe");
        let replayed = fs::read(&app).unwrap();
        build(&["--no-cache"]);
        assert!(replayed == fs::read(app).unwrap(), "{name}");
    }
}

#[test]
fn replayed_closures_supply_the_globals_of_their_callees() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("closure-globals-{target}"));
        p.write(
            "actions.kl",
            &format!(
                r#"module actions
mutable total = 0
val steps: Array<() => Unit> = Array#empty()
def attach(f: () => Unit): Unit = steps.push(__handler(f))
def add(n: Int): Unit = {{
  mutable i = n
{}  total += i
}}
export def left(n: Int): Unit = attach(() => add(n))
export def right(n: Int): Unit = attach(() => add(n))
export def runActions(): Int = {{
  val first = steps[0]
  val second = steps[1]
  first()
  second()
  total
}}
"#,
                "  i += 1\n".repeat(53)
            ),
        );
        let build = |options: &[&str]| {
            let args = [
                "build",
                "--target",
                target,
                "--explain-rebuild",
                "main.kl",
                "-o",
                "app.exe",
            ];
            let (status, _, log) = p.run(&[&args[..], options].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        // Two callbacks with identical code at distinct sites share an object
        // even on the first build. The next build loads it from disk.
        for n in [1, 12] {
            p.write(
                "main.kl",
                &format!("import actions\nleft({n})\nright(2)\nprintln(runActions())\n"),
            );
            let path = p.root.join("app.exe");
            build(&["--no-cache"]);
            let expected = fs::read(&path).unwrap();
            let log = build(&[]);
            assert!(
                log.contains("reuse native object $closure"),
                "{target}: {log}"
            );
            assert!(expected == fs::read(&path).unwrap(), "{target}: {log}");
            if is_native_host(target) {
                let output = Command::new(path).output().unwrap();
                assert!(output.status.success(), "{output:?}");
                assert_eq!(
                    String::from_utf8(output.stdout).unwrap().trim(),
                    (108 + n).to_string()
                );
            }
        }
    }
}

#[test]
fn callback_arrays_link_through_the_clients_dispatcher() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("dispatch-{target}"));
        p.write(
            "registry.kl",
            &format!(
                r#"module registry
val callbacks: Array<(Int) => Int> = Array#empty()
def fallback(v: Int): Int = v + 1
def fill(factor: Int): Unit = {{
  mutable adjusted = factor
  while(adjusted < 0) {{ adjusted += 1 }}
  callbacks.push((v) => v * adjusted)
  callbacks.push(fallback)
}}
export def runCallbacks(n:Int): Int = {{
  mutable x = n
  {}val action = callbacks[0]
  val next = callbacks[1]
  next(action(x))
}}
export def setup():Unit = fill(3)
"#,
                "x += 1\n".repeat(54)
            ),
        );
        p.write("lead.kl","module lead\nval more: Array<(String) => String> = Array#empty()\nexport def earlier():Int = {more.push((s) => s)\nArray#size(more)}\n");
        p.write(
            "main.kl",
            "import lead\nimport registry\nsetup()\nprintln(runCallbacks(earlier()))\n",
        );
        let run = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        let file = p.root.join("app.exe");
        run(&app);
        let clean = fs::read(&file).unwrap();
        let publish = run(&["--emit-module", "registry.kl"]);
        fs::remove_file(p.root.join("registry.kl")).unwrap();
        let log = run(&app);
        assert!(
            log.contains("reuse native object __mod_registry__runCallbacks")
                && log.contains("reuse native object $closure")
                && log.contains("reuse native object $open")
                && log.contains("reuse native object __mod_registry__fill"),
            "{target}: {publish}\n{log}"
        );
        assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = Command::new(&file).output().unwrap();
            assert!(output.status.success(), "{output:?}");
            assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), "166");
        }
    }
}

#[test]
fn lasting_callback_slots_and_hidden_function_names_relocate() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("callbacks-{target}"));
        p.write(
            "events.kl",
            r#"module events
def ticks(n: Int): Int = n + 1
export def nextTick(n: Int): Int = ticks(n) + remember(n)
val ticks: Array<Int> = Array#empty()
def remember(n: Int): Int = {
  ticks.push(n)
  ticks[0]
}
export def register(n: Int): Long = __lasting("i>i", (x: Int) => x * n)
"#,
        );
        let run = |args: &[&str]| {
            let flags = ["build", "--target", target, "--explain-rebuild"];
            let (code, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let output = p.root.join("app.exe");
        for i in [4, 123] {
            p.write(
                "main.kl",
                &format!("import events\nprintln(nextTick({i}))\nprintln(register(5) != 0L)\n"),
            );
            let log = run(&["main.kl", "-o", "app.exe"]);
            let image = fs::read(&output).unwrap();
            run(&["--no-cache", "main.kl", "-o", "app.exe"]);
            assert!(image == fs::read(&output).unwrap(), "{target}: {log}");
            if i == 123 {
                for name in [
                    "__mod_events__register",
                    "__mod_events__nextTick",
                    "$passed",
                    "$closure",
                ] {
                    assert!(
                        log.contains(&format!("reuse native object {name}")),
                        "{target} {name}: {log}"
                    );
                    assert!(
                        !log.contains(&format!("compile native body {name}")),
                        "{target} {name}: {log}"
                    );
                }
                if is_native_host(target) {
                    let result = Command::new(&output).output().unwrap();
                    assert!(result.status.success(), "{result:?}");
                    assert_eq!(result.stdout, b"247\ntrue\n");
                }
            }
        }
    }
}

#[test]
fn native_extern_imports_resolve_by_library_and_symbol_after_reordering() {
    for (target, library) in [
        ("linux-x86_64", "libc.so.6"),
        ("aarch64-unknown-linux-gnu", "libc.so.6"),
        ("aarch64-apple-darwin", "/usr/lib/libSystem.B.dylib"),
        ("x86_64-pc-windows-msvc", "msvcrt.dll"),
    ] {
        let p = Project::new(&format!("extern-{target}"));
        p.write("converter.kl",&format!("module converter\nextern \"{library}\" def magnitude(n:Int):Int = \"abs\"\nextern \"{library}\" def parseNumber(text:String):Int = \"atoi\"\nexport def convert(n:Int):Int = {{\nmutable x=n\n{}magnitude(x) + parseNumber(\"36\")\n}}\n","x += 1\n".repeat(54)));
        p.write("main.kl",&format!("import converter\nextern \"{library}\" def upper(n:Int):Int = \"toupper\"\nprintln(upper(97))\nprintln(convert(-60))\n"));
        let run = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        let file = p.root.join("app.exe");
        run(&app);
        let clean = fs::read(&file).unwrap();
        run(&["--emit-module", "converter.kl"]);
        fs::remove_file(p.root.join("converter.kl")).unwrap();
        let log = run(&app);
        assert!(
            log.contains("reuse native object __mod_converter__convert"),
            "{target}: {log}"
        );
        assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = std::process::Command::new(&file).output().unwrap();
            assert!(output.status.success(), "{output:?}");
            assert_eq!(
                String::from_utf8(output.stdout)
                    .unwrap()
                    .lines()
                    .collect::<Vec<_>>(),
                ["65", "42"]
            );
        }
    }
}

#[test]
fn array_checks_link_specializations_and_relocate_error_locations() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("arrays-{target}"));
        let source = format!(
            "module storage\nexport def fetch(a: Array<Int>, n: Int): Int = {{\n mutable x = n\n{}val text = \"index #{{n}} of #{{a.size()}}\"\nArray#get(a, n) + Array#get(a, n) + x + String#byteLength(text)\n}}\n",
            "x += 1\n".repeat(54)
        );
        p.write("storage.kl", &source);
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        let file = p.root.join("app.exe");
        for first in ["", "println(Array#get(xs, 1))\n"] {
            p.write("main.kl",&format!("import storage\nval xs = Array#new(4, 2)\n{first}println(fetch(xs, 2))\nprintln(fetch(xs, 4))\n"));
            build(&app);
            let clean = fs::read(&file).unwrap();
            build(&["--emit-module", "storage.kl"]);
            fs::remove_file(p.root.join("storage.kl")).unwrap();
            let log = build(&app);
            assert!(
                log.contains("reuse native object __mod_storage__fetch"),
                "{target}: {log}"
            );
            assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
            fs::remove_file(p.root.join("storage.klo")).unwrap();
            p.write("storage.kl", &source);
        }
    }
}

#[test]
fn nested_record_calls_relocate_hidden_values_and_local_types() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("nested-{target}"));
        let repeat = "x += 1\n".repeat(55);
        p.write(
            "main.kl",
            "import early\nimport later\nprintln(total(3) + start(1))\n",
        );
        for (step, fields) in [
            "value: Int; size: Int",
            "value: Int; size: Int",
            "size: Int; value: Int",
        ]
        .iter()
        .enumerate()
        {
            let extra = if step == 0 {
                ""
            } else {
                "export record Earlier { value: String }\n"
            };
            p.write(
                "early.kl",
                &format!("module early\n{extra}export def start(n:Int):Int = n + 2\n"),
            );
            p.write(
                "later.kl",
                &format!(
                    r#"module later
record Payload {{ {fields} }}
record Envelope {{ inner: Payload }}
val saved = Envelope {{ inner = Payload {{ value = 3; size = 4 }} }}
mutable count: Int = 2
def read(n:Int):Int = {{
    val inner = saved.inner
    mutable x = inner.value
    count += 1
    {repeat}x + count + n
}}
def boxed(v:Envelope, w:Envelope):Int = {{
    mutable x = v.inner.value
    {repeat}x + w.inner.size
}}
export def total(n:Int):Int = {{
    mutable x = n
    {repeat}read(x) + boxed(saved, saved)
}}
"#
                ),
            );
            let run =
                |flag: &str| p.run(&["build", "--target", target, flag, "main.kl", "-o", "app"]);
            let (status, _, log) = run("--explain-rebuild");
            assert_eq!(status, Some(0), "{target}: {log}");
            let verb = if step == 1 { "reuse" } else { "emit" };
            for name in ["read", "boxed", "total"] {
                assert!(
                    log.contains(&format!("{verb} native object __mod_later__{name}")),
                    "{target} step {step}: {log}"
                );
                if step == 2 {
                    assert!(
                        !log.contains(&format!("reuse native object __mod_later__{name}")),
                        "{target}: {log}"
                    );
                }
            }
            let file = p.root.join("app");
            let linked = fs::read(&file).unwrap();
            assert_eq!(run("--no-cache").0, Some(0));
            assert!(
                linked == fs::read(&file).unwrap(),
                "{target} step {step}: {log}"
            );
        }
    }
}

#[test]
fn native_field_loads_follow_the_record_schema_and_runtime_symbols() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("record-{target}"));
        p.write("main.kl","import early\nimport later\nval r = Zebra { extra = 1; amount = 7 }\nprintln(first(r) + second(r) + start(4))\n");
        let library = |fields: &str| {
            format!(
                "module later\nexport {{\n record Zebra {{ {fields} }}\n def first(z: Zebra): Int = {{ mutable x = z.amount\n{}x }}\n def second(z: Zebra): Int = {{ mutable x = z.extra\n{}x }}\n}}\n",
                "x += 1\n".repeat(64),
                "x += 2\n".repeat(64)
            )
        };
        let run = |flag: &str| p.run(&["build", "--target", target, flag, "main.kl", "-o", "app"]);
        p.write("later.kl", &library("extra: Int; amount: Int"));
        for (step, decl) in [
            "",
            "export record Apple { field: Int }\n",
            "export record Apple { field: Int }\n",
        ]
        .iter()
        .enumerate()
        {
            p.write(
                "early.kl",
                &format!("module early\n{decl}export def start(n: Int): Int = n + 1\n"),
            );
            if step == 2 {
                p.write("later.kl", &library("amount: Int; extra: Int"));
            }
            let (status, _, log) = run("--explain-rebuild");
            assert_eq!(status, Some(0), "{log}");
            let action = if step == 1 { "reuse" } else { "emit" };
            for f in ["first", "second"] {
                assert!(
                    log.contains(&format!("{action} native object __mod_later__{f}")),
                    "{target}: {log}"
                );
            }
            let path = p.root.join("app");
            let linked = fs::read(&path).unwrap();
            assert_eq!(run("--no-cache").0, Some(0));
            assert!(linked == fs::read(&path).unwrap(), "{target}");
        }
    }
}

#[test]
fn removing_and_moving_an_import_rechecks_the_graph() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("move-{target}"));
        p.write(
            "stable.kl",
            "module stable\nexport def add(n: Int): Int = n + 8\n",
        );
        let build = |flags: &[&str]| {
            let args = ["build", "--target", target, "main.kl", "-o", "app"];
            p.run(&[&args[..], flags].concat())
        };
        let output = p.root.join("app");
        let source = |module: &str| format!("module {module}\nexport def answer(): Int = 34\n");
        let entry =
            |module: &str| format!("import stable\nimport {module}\nprintln(add(answer()))\n");
        p.write("main.kl", &entry("original"));
        p.write("original.kl", &source("original"));
        let (status, _, log) = build(&[]);
        assert_eq!(status, Some(0), "{log}");
        let original = fs::read(&output).unwrap();
        fs::remove_file(p.root.join("original.kl")).unwrap();
        let missing = build(&[]);
        assert_eq!(missing.0, Some(1), "{missing:?}");
        assert_eq!(missing, build(&["--no-cache"]));
        assert!(original == fs::read(&output).unwrap());

        p.write("lib/renamed.kl", &source("lib.renamed"));
        p.write("main.kl", &entry("lib.renamed"));
        let (status, _, log) = build(&["--explain-rebuild"]);
        assert_eq!(status, Some(0), "{log}");
        assert!(log.contains("reuse syntax stable"), "{log}");
        assert!(
            log.contains("reuse checked function __mod_stable__add"),
            "{log}"
        );
        let linked = fs::read(&output).unwrap();
        assert_eq!(build(&["--no-cache"]).0, Some(0));
        assert!(linked == fs::read(&output).unwrap());
    }
}

#[test]
fn parallel_publication_preserves_library_bytes_and_diagnostic_order() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
        "web",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
    ] {
        let p = Project::new(&format!("publish-{target}"));
        p.write(
            "base.kl",
            "module base\nexport def f(n: Int): Int = n + 1\n",
        );
        p.write(
            "left.kl",
            "module left\nimport base\nexport def left(n: Int): Int = f(n)\n",
        );
        p.write(
            "right.kl",
            "module right\nimport base\nexport def right(n: Int): Int = f(f(n))\n",
        );
        p.write(
            "main.kl",
            "import left\nimport right\nprintln(left(2) + right(3))\n",
        );
        let run = |args: &[&str]| {
            let flags = ["build", "--no-cache", "--target", target];
            p.run(&[&flags[..], args].concat())
        };
        let app = ["main.kl", "-o", "out.wasm"];
        let read = |name| fs::read(p.root.join(name)).unwrap();
        let clean = run(&app);
        assert_eq!(clean.0, Some(0), "{clean:?}");
        let image = read("out.wasm");
        let publish = run(&["--emit-module", "base.kl"]);
        assert_eq!(publish.0, Some(0), "{publish:?}");
        fs::remove_file(p.root.join("base.kl")).unwrap();
        let batch = |jobs| {
            run(&[
                "--jobs",
                jobs,
                "--explain-rebuild",
                "--emit-module",
                "right.kl",
                "left.kl",
            ])
        };
        let serial = batch("1");
        assert_eq!(serial.0, Some(0), "{serial:?}");
        let files = || [read("left.klo"), read("right.klo")];
        let reference = files();
        for file in ["left.klo", "right.klo"] {
            fs::remove_file(p.root.join(file)).unwrap();
        }
        assert_eq!(serial, batch("4"));
        assert!(reference == files(), "{target}");
        let duplicate = run(&["--emit-module", "left.kl", "./left.kl"]);
        assert_eq!(duplicate.0, Some(1), "{duplicate:?}");
        assert!(duplicate.2.contains("duplicate module output"));
        p.write(
            "left.kl",
            "module left\nexport def left(): Int = missingLeft\n",
        );
        p.write(
            "right.kl",
            "module right\nexport def right(): Int = missingRight\n",
        );
        let errors = batch("4");
        assert_eq!(errors.0, Some(1), "{errors:?}");
        assert_eq!(errors, batch("1"));
        assert!(errors.2.find("missingRight").unwrap() < errors.2.find("missingLeft").unwrap());
        p.write(
            "right.kl",
            "module right\nexport def right(n: Int): Int = 9\n",
        );
        assert_eq!(batch("4").0, Some(1));
        assert!(reference == files(), "{target}");
        for file in ["left.kl", "right.kl"] {
            fs::remove_file(p.root.join(file)).unwrap();
        }
        let linked = run(&app);
        assert_eq!(linked.0, Some(0), "{linked:?}");
        assert!(image == read("out.wasm"), "{target}");
    }
}

#[test]
fn a_binary_diamond_initializes_once_and_rechecks_missing_and_cyclic_edges() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("diamond-{target}"));
        p.write(
            "base.kl",
            "module base\nexport val initial: Int = { println(11)\n 21 }\n",
        );
        p.write(
            "left.kl",
            "module left\nimport base\nexport val first: Int = { println(12)\n initial + 2 }\n",
        );
        p.write(
            "right.kl",
            "module right\nimport base\nexport val second: Int = { println(13)\n initial - 2 }\n",
        );
        p.write(
            "main.kl",
            "import left\nimport right\nprintln(first + second)\n",
        );
        let run = |args: &[&str]| {
            let flags = ["build", "--target", target];
            p.run(&[&flags[..], args].concat())
        };
        let file = if target == "web" || target.starts_with("wasm") {
            "app.wasm"
        } else {
            "app.exe"
        };
        let app = ["main.kl", "-o", file];
        let output = p.root.join(file);
        let clean = run(&[&app[..], &["--no-cache"]].concat());
        assert_eq!(clean.0, Some(0), "{target}: {clean:?}");
        let bytes = fs::read(&output).unwrap();
        for source in ["base.kl", "left.kl", "right.kl"] {
            let result = run(&["--emit-module", source]);
            assert_eq!(result.0, Some(0), "{target}: {result:?}");
            fs::remove_file(p.root.join(source)).unwrap();
        }
        fs::remove_file(&output).unwrap();
        let binary = run(&app);
        assert_eq!(binary.0, Some(0), "{target}: {binary:?}");
        assert!(bytes == fs::read(&output).unwrap(), "{target}");
        if is_native_host(target) {
            let result = Command::new(&output).output().unwrap();
            assert!(result.status.success(), "{result:?}");
            assert_eq!(result.stdout, b"11\n12\n13\n42\n");
        }
        let moved = p.root.join("relocated");
        fs::create_dir(&moved).unwrap();
        fs::rename(p.root.join("base.klo"), moved.join("base.klo")).unwrap();
        let failed = |message: &str| {
            let error = run(&app);
            assert_eq!(error.0, Some(1), "{target}: {error:?}");
            assert!(error.2.contains(message), "{target}: {error:?}");
            assert_eq!(error, run(&[&app[..], &["--no-cache"]].concat()));
            assert!(bytes == fs::read(&output).unwrap());
        };
        failed("unknown module");
        let linked = run(&[&app[..], &["--module-dir", "relocated"]].concat());
        assert_eq!(linked.0, Some(0), "{target}: {linked:?}");
        assert!(bytes == fs::read(&output).unwrap(), "{target}");
        p.write(
            "base.kl",
            "module base\nimport left\nexport val initial: Int = 21\n",
        );
        failed("import cycle");
    }
}

#[test]
fn compiled_modules_link_in_new_processes_without_sources_or_cache() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let project = Project::new(&format!("separate-{target}"));
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = project.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        project.write("lib/corelib.kl", &format!(
            "module lib.corelib\n// sentinel-private-source\nexport def scale(n: Int): Int = {{\nmutable x = n\n{}x\n}}\n",
            "x += 1\n".repeat(58)
        ));
        project.write("extra.kl", "module extra\nimport lib.corelib.{scale}\nexport def wrap(n: Int): Int = scale(n) + 1\n");
        project.write("main.kl", "import extra\nprintln(wrap(3))\n");
        let app = ["main.kl", "-o", "app.wasm"];
        build(&app);
        let output = project.root.join("app.wasm");
        let clean = fs::read(&output).unwrap();
        build(&["--emit-module", "lib/corelib.kl"]);
        let library = fs::read(project.root.join("lib/corelib.klo")).unwrap();
        assert!(!String::from_utf8_lossy(&library).contains("sentinel-private-source"));
        fs::remove_file(project.root.join("lib/corelib.kl")).unwrap();
        let producer = build(&["--emit-module", "extra.kl"]);
        fs::remove_file(project.root.join("extra.kl")).unwrap();
        fs::remove_file(&output).unwrap();
        let consumer = build(&app);
        let object = if target.starts_with("wasm") || target == "web" {
            "Wasm"
        } else {
            "native"
        };
        for log in [&producer, &consumer] {
            assert!(log.contains("load module lib.corelib"), "{log}");
            assert!(
                log.contains("reuse checked function __mod_lib_corelib__scale"),
                "{log}"
            );
            assert!(
                log.contains(&format!("reuse {object} object __mod_lib_corelib__scale")),
                "{log}"
            );
            assert!(
                !log.contains(&format!("emit {object} object __mod_lib_corelib__scale")),
                "{log}"
            );
        }
        assert!(
            consumer.contains("reuse checked function __mod_extra__wrap"),
            "{consumer}"
        );
        assert!(clean == fs::read(&output).unwrap(), "{target}");
        assert!(project.entries().is_empty());
    }
}

#[test]
fn runtime_services_relocate_after_a_different_first_caller() {
    for (target, call, service) in [
        ("aarch64-unknown-linux-gnu", "Dir#current()", "String"),
        ("aarch64-unknown-linux-gnu", "Time#nanos()", "Long"),
        ("x86_64-pc-windows-msvc", "Dir#list(\".\")", "List<String>"),
    ] {
        let p = Project::new(&format!("runtime-service-{target}"));
        let run = |args: &[&str]| {
            let (code, _, log) = p.run(
                &[
                    &[
                        "build",
                        "--no-cache",
                        "--target",
                        target,
                        "--explain-rebuild",
                    ][..],
                    args,
                ]
                .concat(),
            );
            assert_eq!(code, Some(0), "{target} {log}");
            log
        };
        // Keep a direct call even with the small-function inliner on.
        let work = "n += 1\n".repeat(55);
        let library = format!(
            "module service\nexport def query(): {service} = {{ mutable n=0\n{work}{call} }}\n"
        );
        p.write("service.kl", &library);
        let published = run(&["--emit-module", "service.kl"]);
        assert!(
            published.contains("emit native object __mod_service__query"),
            "{published}"
        );
        for first in ["println(0)".to_string(), format!("println({call})")] {
            p.write(
                "main.kl",
                &format!("import service\n{first}\nprintln(query())\n"),
            );
            let app = ["main.kl", "-o", "image"];
            run(&app);
            let expected = fs::read(p.root.join("image")).unwrap();
            fs::remove_file(p.root.join("service.kl")).unwrap();
            let linked = run(&app);
            assert!(
                linked.contains("reuse native object __mod_service__query"),
                "{linked}"
            );
            assert!(
                expected == fs::read(p.root.join("image")).unwrap(),
                "{target} {call}"
            );
            p.write("service.kl", &library);
        }
    }
}

#[test]
fn binary_type_identity_is_independent_of_later_declarations() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("binary-owner-{target}"));
        let run = |args: &[&str]| {
            let (code, _, log) = p.run(
                &[
                    &[
                        "build",
                        "--target",
                        target,
                        "--no-cache",
                        "--explain-rebuild",
                    ][..],
                    args,
                ]
                .concat(),
            );
            assert_eq!(code, Some(0), "{target} {log}");
            log
        };
        p.write("first.kl","module first\nexport record Item { n: Int }\nexport def firstItem(): Item = Item { n = 41 }\nexport def read(p: Item): Int = p.n\n");
        run(&["--emit-module", "first.kl"]);
        p.write("second.kl","module second\nexport record Item { value: String }\nexport def secondItem(): Item = Item { value = \"ok\" }\n");
        run(&["--emit-module", "second.kl"]);
        p.write("main.kl","import first\nimport second\nprintln(read(firstItem()) + 1)\nprintln(secondItem().value)\n");
        let args = ["main.kl", "-o", "out.wasm"];
        run(&args);
        let expected = fs::read(p.root.join("out.wasm")).unwrap();
        for file in ["first.kl", "second.kl", "out.wasm"] {
            fs::remove_file(p.root.join(file)).unwrap();
        }
        let log = run(&args);
        assert!(log.contains("load module first") && log.contains("load module second"));
        assert!(
            expected == fs::read(p.root.join("out.wasm")).unwrap(),
            "{target}"
        );
    }
}

#[test]
fn a_binary_client_requires_only_the_signatures_it_used() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("binary-contract-{target}"));
        let build = |args: &[&str]| {
            p.run(
                &[
                    &[
                        "build",
                        "--no-cache",
                        "--target",
                        target,
                        "--explain-rebuild",
                    ][..],
                    args,
                ]
                .concat(),
            )
        };
        let publish = |source: &str| {
            p.write("alpha.kl", source);
            let (code, _, log) = build(&["--emit-module", "alpha.kl"]);
            assert_eq!(code, Some(0), "{target} {log}");
            fs::remove_file(p.root.join("alpha.kl")).unwrap();
        };
        publish("module alpha\nexport def answer(): Int = 1\nexport def other(): Int = 3\n");
        p.write(
            "beta.kl",
            "module beta\nimport alpha\nexport def result(): Int = answer() + 1\n",
        );
        let (code, _, log) = build(&["--emit-module", "beta.kl"]);
        assert_eq!(code, Some(0), "{target} {log}");
        fs::remove_file(p.root.join("beta.kl")).unwrap();
        let published = fs::read(p.root.join("beta.klo")).unwrap();
        p.write("main.kl", "import beta\nprintln(result())\n");
        let app = ["main.kl", "-o", "app.wasm"];
        publish(
            "module alpha\ndef hidden(): Int = 41\nexport def answer(): Int = hidden()\nexport def other(): Boolean = true\n",
        );
        let (code, _, log) = build(&app);
        assert_eq!(code, Some(0), "{target} {log}");
        assert!(
            log.contains("reuse checked function __mod_beta__result"),
            "{log}"
        );
        let good = fs::read(p.root.join("app.wasm")).unwrap();
        publish(
            "module alpha\nexport def answer(): Boolean = false\nexport def other(): Int = 3\n",
        );
        let (code, _, log) = build(&app);
        assert_ne!(code, Some(0), "{target} {log}");
        assert!(
            log.contains("incompatible compiled dependency") && log.contains("answer"),
            "{target} {log}"
        );
        assert!(good == fs::read(p.root.join("app.wasm")).unwrap());
        assert!(published == fs::read(p.root.join("beta.klo")).unwrap());
    }
}

#[test]
fn binary_dispatch_depends_on_the_selected_instance_and_method() {
    let p = Project::new("dispatch-contract");
    let build = |args: &[&str]| p.run(&[&["build", "--no-cache"][..], args].concat());
    let publish = |name: &str, source: &str| {
        p.write(name, source);
        let (code, _, log) = build(&["--emit-module", name]);
        assert_eq!(code, Some(0), "{log}");
        fs::remove_file(p.root.join(name)).unwrap();
    };
    let provider = |instances: &str, method: &str| {
        format!(
            "module alpha\nexport {{\nrecord Item {{ n: Int }}\ntypeclass Score<a> where {{ score: (a) => Int }}\n{instances}\nextension (this: Item) {{ {method} }}\n}}\n"
        )
    };
    let original = "instance Score<Int> where { def score(n: Int): Int = n }";
    let method = "def twice(): Int = this.n * 2";
    publish("alpha.kl", &provider(original, method));
    publish(
        "beta.kl",
        "module beta\nimport alpha\nexport def result(): Int = score(3) + Item { n = 4 }.twice()\n",
    );
    p.write("main.kl", "import beta\nprintln(result())\n");
    let app = ["main.kl", "-o", "app.exe"];
    let other = "instance Score<String> where { def score(s: String): Int = 4 }";
    publish(
        "alpha.kl",
        &provider(
            &format!("{other}\n{original}"),
            "def twice(): Int = this.n + this.n",
        ),
    );
    let (code, _, log) = build(&app);
    assert_eq!(code, Some(0), "{log}");
    let good = fs::read(p.root.join("app.exe")).unwrap();
    for (instances, extension, reason) in [
        (other, method, "incompatible compiled instance"),
        (
            original,
            "def twice(): Boolean = true",
            "incompatible compiled member",
        ),
    ] {
        publish("alpha.kl", &provider(instances, extension));
        let (code, _, log) = build(&app);
        assert_ne!(code, Some(0), "{log}");
        assert!(log.contains(reason), "{log}");
        assert!(good == fs::read(p.root.join("app.exe")).unwrap());
    }
}

#[test]
fn metadata_is_readable_without_the_implementation_or_object_sections() {
    use klassic_native::{CompiledModule, ModuleDeclaration, ModuleMetadata};
    let p = Project::new("standalone-interface");
    p.write(
        "facts.kl",
        r#"module facts
def helper(): Int = 42
export {
    record Boxed { n: Int }
    enum Shape { case Empty; case Filled(value: Int) }
    typeclass Score<a> where { score: (a) => Int }
    instance Score<Shape> where { def score(s: Shape): Int = helper() }
    extension (this: Boxed) { def twice(): Int = this.n * 2 }
    type Count = Int
    val limit: Int = 5
    def identity<a>(x: a): a = x
    def decrease<a>(x: a, y: a): a where Num<a> = x - y
    def answer(): Int = helper()
}
"#,
    );
    let (code, _, log) = p.run(&["build", "--emit-module", "facts.kl"]);
    assert_eq!(code, Some(0), "{log}");
    let bytes = fs::read(p.root.join("facts.klo")).unwrap();
    let mut remainder = bytes.as_slice();
    let metadata = ModuleMetadata::read(&mut remainder).unwrap();
    assert!(!remainder.is_empty());
    let prefix = &bytes[..bytes.len() - remainder.len()];
    assert_eq!(
        ModuleMetadata::read(prefix).unwrap().interface,
        metadata.interface
    );
    assert!(CompiledModule::read(prefix, "facts").is_err());
    // A type consumer can be given a physically truncated file. Only the
    // public prefix is accessible, even if the producer's cache is gone.
    let contract = ModuleMetadata::read(prefix).unwrap().types;
    let client = |expr: &str| {
        let file = klassic_span::SourceFile::new("client", format!("import facts\n{expr}"));
        let tree = klassic_syntax::parse_source(&file).unwrap();
        klassic_types::ModuleTypes::check_client(&tree, &[&contract])
    };
    for expr in [
        "identity(limit)",
        "decrease(answer(), 1)",
        "score(Filled(3))",
        "def read(x: Boxed): Int = x.twice()\nlimit",
    ] {
        assert_eq!(
            client(expr).unwrap_or_else(|e| panic!("{expr} {e:?}")),
            "Int"
        );
    }
    for expr in [
        "helper()",
        "identity(1) + true",
        "decrease(true, false)",
        "score(1)",
    ] {
        assert!(client(expr).is_err(), "{expr}");
    }
    assert!(ModuleMetadata::read(&prefix[..prefix.len() - 1]).is_err());
    let mut damaged = prefix.to_vec();
    *damaged.last_mut().unwrap() ^= 1;
    assert!(ModuleMetadata::read(damaged.as_slice()).is_err());
    assert_eq!(metadata.interface.path, "facts");
    assert!(!metadata.interface.members.iter().any(|s| s == "helper"));
    let exports = &metadata.interface.exports;
    assert!(exports.iter().any(|d| matches!(d,
        ModuleDeclaration::Alias(name, vars, ty)
        if name == "Count" && vars.is_empty() && ty == "Int"
    )));
    assert!(exports.iter().any(|d| matches!(d,
        ModuleDeclaration::Value(name, false, Some(ty)) if name == "limit" && ty == "Int"
    )));
    assert!(exports.iter().any(|d| matches!(d,
        ModuleDeclaration::Function(name, vars, bounds, params, Some(result), _)
        if name == "decrease" && vars == &["a"] && result == "a"
            && matches!(bounds.as_slice(), [(class, args)] if class == "Num" && args == vars)
            && params.len() == 2 && params.iter().all(|(_, ty)| ty.as_deref() == Some("a"))
    )));
    assert!(exports.iter().any(
        |d| matches!(d, ModuleDeclaration::Record(name, _, _, fields)
        if name == "Boxed" && fields[0].1 == "Int")
    ));
    assert!(
        exports
            .iter()
            .any(|d| matches!(d, ModuleDeclaration::Enum(..)))
    );
    assert!(
        exports
            .iter()
            .any(|d| matches!(d, ModuleDeclaration::Class(..)))
    );
    assert!(
        exports
            .iter()
            .any(|d| matches!(d, ModuleDeclaration::Instance(..)))
    );
    assert!(
        exports
            .iter()
            .any(|d| matches!(d, ModuleDeclaration::Extension(..)))
    );
    assert!(exports.iter().any(
        |d| matches!(d, ModuleDeclaration::Function(name, vars, _, _, _, _)
        if name == "identity" && vars.len() == 1)
    ));
}

#[test]
fn explicit_artifacts_are_checked_inputs_and_survive_cache_eviction() {
    let p = Project::new("binary-input");
    p.write("main.kl", "import facts\nprintln(answer())\n");
    let compile = |n| {
        p.write(
            "facts.kl",
            &format!("module facts\nexport def answer(): Int = {n}\n"),
        );
        let result = p.run(&["build", "--emit-module", "facts.kl"]);
        assert_eq!(result.0, Some(0), "{}", result.2);
        fs::remove_file(p.root.join("facts.kl")).unwrap();
    };
    let run = || p.run(&["build", "--explain-rebuild", "main.kl", "-o", "app"]);
    let file = p.root.join("facts.klo");
    let app = p.root.join("app");
    compile(41);
    let first = fs::read(&file).unwrap();
    assert_eq!(run().0, Some(0));
    assert!(run().2.contains("whole-program cache hit"));
    let original = fs::read(&app).unwrap();
    compile(42);
    assert_eq!(run().0, Some(0));
    let current = fs::read(&app).unwrap();
    assert!(original != current);
    assert_eq!(p.run(&["clean"]).0, Some(0));
    assert_eq!(run().0, Some(0));
    let result = p.run(&["build", "--target", "wasm32-wasip1", "main.kl", "-o", "app"]);
    assert_eq!(result.0, Some(1));
    assert!(result.2.contains("different target"), "{}", result.2);
    let mut corrupted = first.clone();
    *corrupted.last_mut().unwrap() ^= 1;
    for bad in [&first[..6], &first[..first.len() / 2], &corrupted] {
        fs::write(&file, bad).unwrap();
        let result = run();
        assert_eq!(result.0, Some(1));
        assert!(result.2.contains("facts.klo"), "{}", result.2);
        assert!(current == fs::read(&app).unwrap());
    }
    fs::write(&file, &first).unwrap();
    let result = p.run(&["build", "main.kl", "-o", "facts.klo"]);
    assert_eq!(result.0, Some(1));
    assert!(first == fs::read(file).unwrap());
}

#[test]
fn wasm_publishes_constrained_templates_before_the_client_selects_an_instance() {
    let library = r#"module render
import std.list
val (first, last) = (10, 20)
export {
  typeclass Render<a> where { render: (a) => String }
  instance Render<Int> where {
    def render(x: Int): String = "[" + (x + first) + "]"
  }
  instance Render<List<'a>> where Render<'a> {
    def render(xs: List<'a>): String = xs.map(render).join("|")
  }
  def display(x: 'a): String where Render<'a> = render(x)
}
"#;
    for target in ["wasm32-wasip1", "wasm32-unknown-unknown", "web"] {
        let p = Project::new(&format!("templates-{target}"));
        p.write("render.kl", library);
        p.write("main.kl", "import render\nprintln(display([1, 2]))\n");
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--no-cache",
                "--explain-rebuild",
                "--target",
                target,
            ];
            let (status, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        let output = p.root.join("app.wasm");
        build(&app);
        let clean = fs::read(&output).unwrap();
        fs::remove_file(&output).unwrap();
        build(&["--emit-module", "render.kl"]);
        fs::remove_file(p.root.join("render.kl")).unwrap();
        let log = build(&app);
        assert!(clean == fs::read(&output).unwrap(), "{target}");
        assert!(
            log.contains("reuse Wasm initializer __mod_render____whole_"),
            "{log}"
        );
        assert!(
            log.contains("reuse Wasm object klassicSizedInstance__render__in_render__"),
            "{log}"
        );
        assert!(!log.contains("check function __mod_render__"), "{log}");
    }
}

#[test]
fn a_reused_scalar_tuple_can_flow_to_a_nullable_comparison() {
    let p = Project::new("nullable-tuple");
    p.write(
        "pairs.kl",
        r#"module pairs
export {
  def pair(n: Double): (Double, Int) = (n, 3)
  def choose(up: Boolean): (Int) => Int =
    if(up) (n: Int) => n + 1 else (n: Int) => n - 1
}
"#,
    );
    let (code, _, err) = p.run(&["build", "--gc-verify", "--emit-module", "pairs.kl"]);
    assert_eq!(code, Some(0), "{err}");
    fs::remove_file(p.root.join("pairs.kl")).unwrap();
    let main = r#"import pairs
val before = if(true) (x: Int) => x + 3 else (x: Int) => x - 3
val f = choose(true)
println(f(before(1)))
val t = pair(-0.0)
"#;
    for (comparison, expected) in [
        ("println(t == (0.0, 3))", "5\ntrue\n"),
        ("val d: Double? = 0.0\nprintln((d, 3) == t)", "5\ntrue\n"),
        ("val d: Double? = null\nprintln(t == (d, 3))", "5\nfalse\n"),
        ("println(t == (0.0, 3))", "5\ntrue\n"),
    ] {
        p.write("main.kl", &format!("{main}{comparison}\n"));
        for cold in [false, true] {
            let mut flags = vec!["build", "--gc-verify", "main.kl", "-o", "test.exe"];
            if cold {
                flags.push("--no-cache");
            }
            let (code, _, err) = p.run(&flags);
            assert_eq!(code, Some(0), "{err}");
            let output = Command::new(p.root.join("test.exe")).output().unwrap();
            assert!(output.status.success(), "{output:?}");
            assert_eq!(output.stdout, expected.as_bytes());
        }
    }
}

#[test]
fn precompiled_dispatch_closures_and_recursion_survive_module_relocation() {
    let library = r#"module corelib
export {
 record Boxed { n: Int }
 enum Shape { case Empty; case Filled(value: Int) }
 typeclass Score<a> where { score: (a) => Int }
 instance Score<Shape> where { def score(s: Shape): Int = s match { case Empty => 0; case Filled(v) => v } }
 extension (this: Boxed) { def twice(): Int = this.n * 2 }
 def identity<a>(x: a): a = x
 def recsum(n: Int): Int = if(n <= 0) 0 else n + recsum(n - 1)
 def addBy(n: Int): (Int) => Int = (m) => m + n
 def work(n: Int): Int = {
    val f = addBy(4)
    val b = Boxed { n = identity(n) }
    f(recsum(b.twice())) + score(Filled(n))
 }
}
"#;
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("dispatch-{target}"));
        p.write("corelib.kl", library);
        p.write("main.kl", "import corelib\nprintln(work(3))\n");
        let run = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        run(&app);
        let file = p.root.join("app.wasm");
        let clean = fs::read(&file).unwrap();
        run(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = run(&app);
        assert!(clean == fs::read(&file).unwrap(), "{target}");
        assert_eq!(log.matches("reuse checked methods ").count(), 2, "{log}");
        for name in ["identity", "recsum", "addBy", "work"] {
            assert!(
                log.contains(&format!("reuse checked function __mod_corelib__{name}")),
                "{log}"
            );
        }
        if target.starts_with("wasm") || target == "web" {
            for name in [
                "__mod_corelib__work",
                "__mod_corelib__recsum",
                "__ext_Boxed__in_corelib_twice",
                "klassicSizedInstance__score__in_corelib__for_",
            ] {
                assert!(log.contains(&format!("reuse Wasm object {name}")), "{log}");
            }
        } else {
            for name in ["recsum", "identity#0", "work"] {
                assert!(
                    log.contains(&format!("reuse native object __mod_corelib__{name}")),
                    "{log}"
                );
            }
        }
    }
}

#[test]
fn precompiled_tail_calls_keep_hidden_arguments_and_embedded_inputs() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("binary-tail-{target}"));
        p.write(
            "corelib.kl",
            r#"module corelib
val counter = 6
export {
 def sum(n: Int, acc: Int): Int = if(n <= 0) acc + counter else sum(n-1,acc+n)
 def note(): String = FileInput#embedded("note.txt")
}
"#,
        );
        p.write("note.txt", "first");
        p.write(
            "main.kl",
            "import corelib\nprintln(sum(10, 0))\nprintln(note())\n",
        );
        let run = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        let file = p.root.join("app.wasm");
        run(&app);
        let clean = fs::read(&file).unwrap();
        run(&["--emit-module", "corelib.kl"]);
        for path in ["corelib.kl", "note.txt"] {
            fs::remove_file(p.root.join(path)).unwrap();
        }
        let log = run(&app);
        assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
        assert!(
            log.contains("reuse checked function __mod_corelib__sum"),
            "{log}"
        );
        if !target.starts_with("wasm") && target != "web" {
            assert!(
                log.contains("reuse native object __mod_corelib__sum"),
                "{log}"
            );
        }
    }
}

#[test]
fn explicit_library_directories_resolve_standard_modules_and_reject_duplicates() {
    let math = concat!(env!("CARGO_MANIFEST_DIR"), "/stdlib/std/math.kl");
    for target in ["linux-x86_64", "wasm32-wasip1"] {
        let p = Project::new(&format!("binary-math-{target}"));
        p.write("main.kl", "import std.math\nprintln(sign(23))\n");
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            p.run(&[&flags[..], args].concat())
        };
        let app = ["main.kl", "-o", "result"];
        let (status, _, log) = build(&app);
        assert_eq!(status, Some(0), "{log}");
        let file = p.root.join("result");
        let clean = fs::read(&file).unwrap();
        for dir in ["a/std", "b/std"] {
            fs::create_dir_all(p.root.join(dir)).unwrap();
        }
        let (status, _, log) = build(&["--emit-module", math, "-o", "a/std/math.klo"]);
        assert_eq!(status, Some(0), "{log}");
        let (status, _, log) = build(&["--module-dir", "a", "main.kl", "-o", "result"]);
        assert_eq!(status, Some(0), "{log}");
        assert!(log.contains("load module std.math"), "{log}");
        assert!(clean == fs::read(&file).unwrap(), "{target}");
        fs::copy(p.root.join("a/std/math.klo"), p.root.join("b/std/math.klo")).unwrap();
        let (status, _, log) = build(&[
            "--module-dir",
            "a",
            "--module-dir",
            "b",
            "main.kl",
            "-o",
            "result",
        ]);
        assert_ne!(status, Some(0), "{log}");
        assert!(
            log.contains("std.math") && log.contains("a/std") && log.contains("b/std"),
            "{log}"
        );
        assert!(clean == fs::read(&file).unwrap());
    }
}

#[test]
fn emitting_again_copies_reused_definitions_into_the_published_library() {
    let p = Project::new("emit-again");
    let emit = |args: &[&str]| {
        let common = [
            "build",
            "--emit-module",
            "--target",
            "linux-x86_64",
            "--explain-rebuild",
            "corelib.kl",
        ];
        let (status, _, log) = p.run(&[&common[..], args].concat());
        assert_eq!(status, Some(0), "{log}");
        log
    };
    let source = "module corelib\nexport def sum(n: Int): Int = if(n <= 0) 0 else n + sum(n-1)\nexport def value(): Int = 3\n";
    p.write("corelib.kl", source);
    emit(&[]);
    assert!(emit(&[]).contains("compiled module cache hit"));
    p.write("corelib.kl", &source.replace("= 3", "= 4"));
    let log = emit(&[]);
    assert!(
        log.contains("reuse checked function __mod_corelib__sum"),
        "{log}"
    );
    assert!(
        log.contains("reuse native object __mod_corelib__sum"),
        "{log}"
    );
    emit(&["--no-cache", "-o", "clean.klo"]);
    assert!(
        fs::read(p.root.join("clean.klo")).unwrap()
            == fs::read(p.root.join("corelib.klo")).unwrap()
    );
    fs::remove_file(p.root.join("corelib.kl")).unwrap();
    p.write("main.kl", "import corelib\nprintln(sum(value()))\n");
    let (status, _, log) = p.run(&[
        "build",
        "--target",
        "linux-x86_64",
        "--no-cache",
        "--explain-rebuild",
        "main.kl",
        "-o",
        "app",
    ]);
    assert_eq!(status, Some(0), "{log}");
    assert!(
        log.contains("reuse native object __mod_corelib__sum"),
        "{log}"
    );
}

#[test]
fn run_the_two_project_example_from_the_book() {
    let p = Project::new("book-library");
    let chapter = include_str!("../docs/book/src/native/building.md").replace("\r\n", "\n");
    let (_, section) = chapter.split_once("## Building a library").unwrap();
    let mut programs = section
        .split("```klassic,norun\n")
        .skip(1)
        .map(|block| block.split_once("```").unwrap().0);
    p.write("metrics.kl", programs.next().unwrap());
    p.write("main.kl", programs.next().unwrap());
    fs::create_dir(p.root.join("binary")).unwrap();
    let (status, _, log) = p.run(&[
        "build",
        "--emit-module",
        "metrics.kl",
        "-o",
        "binary/metrics.klo",
    ]);
    assert_eq!(status, Some(0), "{log}");
    fs::remove_file(p.root.join("metrics.kl")).unwrap();
    let app = if cfg!(windows) { "app.exe" } else { "app" };
    let (status, _, log) = p.run(&["build", "--module-dir", "binary", "main.kl", "-o", app]);
    assert_eq!(status, Some(0), "{log}");
    let result = Command::new(p.root.join(app))
        .current_dir(&p.root)
        .output()
        .unwrap();
    assert!(result.status.success());
    assert_eq!(String::from_utf8(result.stdout).unwrap().trim(), "55");
}

#[test]
fn native_callers_link_by_symbol_and_revalidate_inlined_bodies() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("caller-{target}"));
        let repeat = "x += 1\n".repeat(58);
        let provider = |small, large| {
            format!(
                "module provider\nexport def plus(n: Int): Int = n + {small}\nexport def big(n: Int): Int = {{\nmutable x = n + {large}\n{repeat}x\n}}\n"
            )
        };
        let caller = format!(
            "module caller\nimport provider\nexport def total(n: Int): Int = {{\nmutable x = plus(n) + big(n)\n{repeat}x\n}}\n"
        );
        let app = ["main.kl", "-o", "app"];
        let file = p.root.join("app");
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        p.write("main.kl", "import caller\nprintln(total(3))\n");
        p.write("provider.kl", &provider(1, 2));
        p.write("caller.kl", &caller);
        build(&["--emit-module", "provider.kl"]);
        fs::remove_file(p.root.join("provider.kl")).unwrap();
        build(&["--emit-module", "caller.kl"]);
        fs::remove_file(p.root.join("caller.kl")).unwrap();
        for (small, large, hit) in [(1, 2, true), (1, 300, true), (7, 300, false)] {
            p.write("provider.kl", &provider(small, large));
            p.write("caller.kl", &caller);
            build(&app);
            let clean = fs::read(&file).unwrap();
            fs::remove_file(p.root.join("caller.kl")).unwrap();
            build(&["--emit-module", "provider.kl"]);
            fs::remove_file(p.root.join("provider.kl")).unwrap();
            let log = build(&app);
            assert!(
                log.contains("reuse checked function __mod_caller__total"),
                "{log}"
            );
            assert_eq!(
                log.contains("reuse native object __mod_caller__total"),
                hit,
                "{target}: {log}"
            );
            assert!(
                log.contains("reuse native object __mod_provider__big"),
                "{log}"
            );
            assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
        }
    }
}

#[test]
fn matching_precompiled_enums_relocates_gc_roots_and_reports() {
    let repeat = "x += 1\n".repeat(58);
    let library = format!(
        "module corelib
export {{
 enum Shape {{ case Empty; case Filled(value: Int) }}
 def score(s: Shape): Int = s match {{
    case Empty => 0
    case Filled(v) => {{
       mutable x = v
       {repeat}x
    }}
 }}
 def work(n: Int): Int = score(Filled(n))
}}
"
    );
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("enum-binary-{target}"));
        p.write("corelib.kl", &library);
        p.write(
            "main.kl",
            "import corelib\nval prefix = [4,5,6]\nprintln(prefix)\nprintln(work(4))\n",
        );
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        assert!(
            log.contains("reuse native object __mod_corelib__score"),
            "{target}: {log}"
        );
        assert!(clean == fs::read(p.root.join("app")).unwrap(), "{target}");
    }
}

#[test]
fn imported_generic_methods_keep_their_inferred_parameter_and_result_types() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("method-scheme-{target}"));
        p.write(
            "series.kl",
            r#"module series
export extension <a>(this: List<a>) {
  def frontOr(other) = if(isEmpty(this)) other else head(this)
  def difference(other) = head(this) - other
  def useFront(other) = this.frontOr(other)
}
"#,
        );
        p.write(
            "earlier.kl",
            "module earlier\nexport def pick<a>(x: a): a = x\n",
        );
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--no-cache",
                "--target",
                target,
                "--explain-rebuild",
            ];
            p.run(&[&flags[..], args].concat())
        };
        let (code, _, log) = build(&["--emit-module", "series.kl"]);
        assert_eq!(code, Some(0), "{target}: {log}");
        let entry = "import earlier\nimport series\nprintln([pick(9)].difference(4))\nprintln([\"a\"].frontOr(\"b\"))\nprintln([2].frontOr(0))\nprintln([2].useFront(0))\n";
        p.write("main.kl", entry);
        let args = ["main.kl", "-o", "app"];
        let (code, _, log) = build(&args);
        assert_eq!(code, Some(0), "{target}: {log}");
        let clean = fs::read(p.root.join("app")).unwrap();
        p.write("main.kl", &format!("{entry}println([\"a\"].frontOr(3))\n"));
        let (code, _, error) = build(&args);
        assert_eq!(code, Some(1), "{target}: {error}");
        fs::remove_file(p.root.join("series.kl")).unwrap();
        let (code, _, linked_error) = build(&args);
        assert_eq!(code, Some(1), "{target}: {linked_error}");
        let diagnostic = |text: &str| {
            text.lines()
                .filter(|s| s.contains("main.kl:"))
                .map(str::to_owned)
                .collect::<Vec<_>>()
        };
        assert!(!diagnostic(&error).is_empty(), "{error}");
        assert_eq!(diagnostic(&linked_error), diagnostic(&error));
        p.write("main.kl", entry);
        let (code, _, log) = build(&args);
        assert_eq!(code, Some(0), "{target}: {log}");
        assert!(log.contains("reuse checked methods"), "{target}: {log}");
        assert!(
            clean == fs::read(p.root.join("app")).unwrap(),
            "{target}: {log}"
        );
    }
}

#[test]
fn process_inputs_relocate_to_the_executables_startup_cells() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("process-inputs-{target}"));
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--no-cache",
                "--target",
                target,
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        p.write(
            "inputs.kl",
            r#"module inputs
export def setting(key: String): String = if(hasEnv(key)) getEnv(key) else "absent"
export def firstArgument(): String = {
  val words = CommandLine#args()
  if(isEmpty(words)) "absent" else head(words)
}
"#,
        );
        build(&["--emit-module", "inputs.kl"]);
        p.write(
            "main.kl",
            "import inputs\nprintln(setting(\"KLASSIC_TEST_INPUT\"))\nprintln(firstArgument())\n",
        );
        let app = ["main.kl", "-o", "app.exe"];
        let path = p.root.join("app.exe");
        build(&app);
        let clean = fs::read(&path).unwrap();
        fs::remove_file(p.root.join("inputs.kl")).unwrap();
        let log = build(&app);
        assert!(clean == fs::read(&path).unwrap(), "{target}: {log}");
        for name in ["setting", "firstArgument"] {
            assert!(
                log.contains(&format!("reuse native object __mod_inputs__{name}")),
                "{target}: {log}"
            );
        }
        if is_native_host(target) {
            let output = Command::new(&path)
                .current_dir(&p.root)
                .env("KLASSIC_TEST_INPUT", "client")
                .arg("sample")
                .output()
                .unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            let lines = String::from_utf8(output.stdout).unwrap();
            assert_eq!(lines.lines().next(), Some("client"));
            assert_eq!(lines.lines().nth(1), Some("sample"));
        }
    }
}

#[test]
fn cached_safe_access_keeps_its_operand_after_an_earlier_module_grows() {
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("relocate-null-{target}"));
        p.write(
            "main.kl",
            "import early\nimport later\nprintln(plus(width(\"Hi\")))\nprintln(width(null))\n",
        );
        p.write(
            "later.kl",
            "module later\nexport def width(text: String?): Int = text?.length() ?? 0\n",
        );
        let build = |extra: &[&str]| {
            let base = [
                "build",
                "--target",
                target,
                "--explain-rebuild",
                "main.kl",
                "-o",
                "app",
            ];
            let (status, _, log) = p.run(&[&base[..], extra].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            (log, fs::read(p.root.join("app")).unwrap())
        };
        p.write(
            "early.kl",
            "module early\nexport def plus(n: Int): Int = n + 1\n",
        );
        build(&[]);
        p.write("early.kl","module early\ndef helper(n: Int): Int = n + 2\nexport def plus(n: Int): Int = helper(n)\n");
        let (log, linked) = build(&[]);
        for reuse in [
            "reuse syntax later",
            "reuse checked function __mod_later__width",
        ] {
            assert!(log.contains(reuse), "{target}: {log}");
        }
        let backend = if target == "linux-x86_64" {
            "native"
        } else {
            "Wasm"
        };
        assert!(
            log.contains(&format!("reuse {backend} object __mod_later__width")),
            "{target}: {log}"
        );
        assert!(linked == build(&["--no-cache"]).1, "{target}: {log}");
    }
}

#[test]
fn receiver_and_argument_temporaries_are_local_to_their_definition() {
    let p = Project::new("temporary-names");
    let code = r#"module later
record Pair { a: Int; b: Int }
def next(n: Int): Int = n + 1
def subtract(a: Int, b: Int): Int = a - b
export def update(n: Int): Int = {
  val pair = Pair { a = 1; b = n }
  pair.copy(b = next(n)).b
}
export def ordered(n: Int): Int = subtract(b = next(n), a = next(next(n)))
export def fallback(text: String?): Int = text?.length() ?? 0
"#;
    let build = |args: &[&str]| {
        let opts = [
            "build",
            "--explain-rebuild",
            "--no-cache",
            "--target",
            "linux-x86_64",
        ];
        let (status, _, log) = p.run(&[&opts[..], args].concat());
        assert_eq!(status, Some(0), "{log}");
        log
    };
    p.write("later.kl", code);
    build(&["--emit-module", "later.kl"]);
    p.write(
        "early.kl",
        "module early\nexport def before(n: Int): Int = n + 2\n",
    );
    p.write(
        "main.kl",
        "import early\nimport later\nprintln(before(update(3)))\nprintln(ordered(4))\nprintln(fallback(\"hello\"))\nprintln(fallback(null))\n",
    );
    let app = ["main.kl", "-o", "app"];
    build(&app);
    let clean = fs::read(p.root.join("app")).unwrap();
    fs::remove_file(p.root.join("later.kl")).unwrap();
    let log = build(&app);
    for name in ["update", "ordered", "fallback"] {
        assert!(
            log.contains(&format!("reuse checked function __mod_later__{name}")),
            "{log}"
        );
    }
    assert!(clean == fs::read(p.root.join("app")).unwrap(), "{log}");
}

#[test]
fn pruned_writes_change_only_the_objects_that_consulted_the_name() {
    let p = Project::new("binding-query");
    p.write(
        "metrics.kl",
        r#"module metrics
export def fits(row: Int, data: Array<Int>): Boolean = {
  mutable pos = 0
  while(pos < row && pos < data.size()) { pos += 1 }
  row < data.size() && pos == row
}
export def independent(value: Int): Int = {
  mutable result = value
  while(result < 10) { result += 1 }
  result
}
export def walk(n: Int): Int = {
  mutable row = 0
  while(row < n) { row += 1 }
  row
}
"#,
    );
    p.write(
        "main.kl",
        "import metrics\nprintln(fits(3, Array#new(5, 0)))\nprintln(independent(6))\n",
    );
    let build = |args: &[&str]| {
        let common = [
            "build",
            "--target",
            "linux-x86_64",
            "--no-cache",
            "--explain-rebuild",
        ];
        let (code, _, log) = p.run(&[&common[..], args].concat());
        assert_eq!(code, Some(0), "{log}");
        log
    };
    let args = ["main.kl", "-o", "app"];
    build(&args);
    let clean = fs::read(p.root.join("app")).unwrap();
    build(&["--emit-module", "metrics.kl"]);
    fs::remove_file(p.root.join("metrics.kl")).unwrap();
    let log = build(&args);
    assert!(
        log.contains("reuse native object __mod_metrics__independent")
            && log.contains("emit native object __mod_metrics__fits"),
        "{log}"
    );
    assert!(clean == fs::read(p.root.join("app")).unwrap(), "{log}");
}

#[test]
fn windows_threaded_objects_relocate_the_mutator_tls_index() {
    let p = Project::new("tls-index");
    p.write(
        "totals.kl",
        r#"module totals
export def collect(n: Int): Int = {
  val items: Array<Int> = Array#empty()
  mutable at = 0
  while(at < n) { items.push(at)
    at += 1 }
  items[n - 1]
}
"#,
    );
    p.write(
        "main.kl",
        "import totals\nthread(() => println(9))\nprintln(collect(10))\n",
    );
    let run = |args: &[&str]| {
        let flags = [
            "build",
            "--target",
            "x86_64-pc-windows-msvc",
            "--no-cache",
            "--explain-rebuild",
        ];
        let (status, _, log) = p.run(&[&flags[..], args].concat());
        assert_eq!(status, Some(0), "{log}");
        log
    };
    let app = ["main.kl", "-o", "app.exe"];
    run(&app);
    let output = p.root.join("app.exe");
    let clean = fs::read(&output).unwrap();
    run(&["--emit-module", "totals.kl"]);
    fs::remove_file(p.root.join("totals.kl")).unwrap();
    let log = run(&app);
    assert!(
        log.contains("reuse native object __mod_totals__collect"),
        "{log}"
    );
    assert!(
        !log.contains("compile native body __mod_totals__collect"),
        "{log}"
    );
    assert!(clean == fs::read(&output).unwrap());
    if cfg!(windows) {
        let result = Command::new(output).output().unwrap();
        assert!(result.status.success(), "{result:?}");
        assert_eq!(result.stdout, b"9\n9\n");
    }
}

#[test]
fn collector_conventions_survive_pruning_and_new_thread_users() {
    let p = Project::new("collector-conventions");
    let build = |args: &[&str]| {
        let flags = [
            "build",
            "--target",
            "linux-x86_64",
            "--no-cache",
            "--explain-rebuild",
        ];
        let (status, _, log) = p.run(&[&flags[..], args].concat());
        assert_eq!(status, Some(0), "{log}");
        log
    };
    let app = ["main.kl", "-o", "app"];
    fs::create_dir_all(p.root.join("libs")).unwrap();
    let mut code = String::from(
        "module calc\nexport def total(n: Int): Int = {\n mutable sum = 0\n mutable i = 0\n while(i < n){ sum += i\n i += 1 }\n sum\n}\n",
    );
    for publisher_has_thread in [false, true] {
        if publisher_has_thread {
            code.push_str("def spawn(): Unit = { thread(() => println(45))\n println(0) }\nexport def start(): Unit = spawn()\n");
        }
        p.write("calc.kl", &code);
        p.write(
            "main.kl",
            if publisher_has_thread {
                "import calc\nprintln(total(10))\n"
            } else {
                "import calc\nthread(() => println(3))\nprintln(total(10))\n"
            },
        );
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "calc.kl", "-o", "libs/calc.klo"]);
        fs::remove_file(p.root.join("calc.kl")).unwrap();
        let log = build(&["--module-dir", "libs", "main.kl", "-o", "app"]);
        assert!(
            log.contains("reuse native object __mod_calc__total"),
            "{log}"
        );
        assert!(
            !log.contains("emit native object __mod_calc__total"),
            "{log}"
        );
        assert!(clean == fs::read(p.root.join("app")).unwrap(), "{log}");
    }
}

#[test]
fn precompiled_json_links_the_parser_and_renderer_without_reemission() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("std-json-{target}"));
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        fs::create_dir_all(p.root.join("binary/std")).unwrap();
        build(&["--emit-module", "std.json", "-o", "binary/std/json.klo"]);
        p.write("main.kl","import std.json\nval parsed = parse(\"[1.25,true]\")\nprintln(parsed match { case Ok(j) => stringify(j) case Err(msg) => msg })\n");
        build(&["main.kl", "-o", "app.exe"]);
        let path = p.root.join("app.exe");
        let clean = fs::read(&path).unwrap();
        let log = build(&["--module-dir", "binary", "main.kl", "-o", "app.exe"]);
        assert!(clean == fs::read(&path).unwrap(), "{target}: {log}");
        for name in ["parse", "jsonRender", "jsonValue", "jsonString"] {
            assert!(
                log.contains(&format!("reuse native object __mod_std_json__{name}")),
                "{target}: {log}"
            );
        }
        assert!(
            !log.contains("compile native body __mod_std_json__")
                && !log.contains("emit native object __mod_std_json__"),
            "{target}: {log}"
        );
        if is_native_host(target) {
            let output = Command::new(&path).current_dir(&p.root).output().unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            assert_eq!(
                String::from_utf8(output.stdout).unwrap().trim(),
                "[1.25,true]"
            );
        }
    }
}

#[test]
fn imported_stop_handlers_link_against_the_clients_storage() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("handler-relocation-{target}"));
        p.write(
            "main.kl",
            "import std.signal\nval s = stopSignal()\nprintln(s.isRequested())\n",
        );
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        build(&app);
        let file = p.root.join("app.exe");
        let expected = fs::read(&file).unwrap();
        fs::remove_file(&file).unwrap();
        fs::create_dir_all(p.root.join("lib/std")).unwrap();
        let log = build(&["--emit-module", "std.signal", "-o", "lib/std/signal.klo"]);
        assert!(
            !log.contains("compile native body __mod_std_signal__stopSignal:"),
            "{target}: {log}"
        );
        let log = build(&["--module-dir", "lib", "main.kl", "-o", "app.exe"]);
        assert!(log.contains("load module std.signal"), "{target}: {log}");
        assert!(
            log.contains("reuse checked function __mod_std_signal__stopSignal"),
            "{target}: {log}"
        );
        assert!(
            !log.contains("emit native object __mod_std_signal__stopSignal"),
            "{target}: {log}"
        );
        assert!(expected == fs::read(&file).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = Command::new(&file).current_dir(&p.root).output().unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), "false");
        }
        // The small std.signal wrapper may disappear into the caller.
        // Make the same operation reachable through a recursive symbol
        // and require a real object relocation with its source removed.
        p.write("signals.kl", "module signals\nexport def acquire(n: Int): Long = if(n <= 0) __stopCell() else acquire(n-1)\n");
        p.write("main.kl", "import signals\nprintln(acquire(3) == 0L)\n");
        build(&app);
        let expected = fs::read(&file).unwrap();
        fs::remove_file(&file).unwrap();
        build(&["--emit-module", "signals.kl", "-o", "lib/signals.klo"]);
        fs::remove_file(p.root.join("signals.kl")).unwrap();
        let log = build(&["--module-dir", "lib", "main.kl", "-o", "app.exe"]);
        assert!(
            log.contains("reuse native object __mod_signals__acquire"),
            "{target}: {log}"
        );
        assert!(expected == fs::read(&file).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = Command::new(&file).current_dir(&p.root).output().unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            assert_eq!(String::from_utf8(output.stdout).unwrap().trim(), "false");
        }
    }
}

#[test]
fn a_relocated_thread_keeps_its_parent_frame_and_entry_point() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("spawn-object-{target}"));
        p.write(
            "spawn.kl",
            r#"module spawn
export def launch(text: String): Unit = {
  val message = "thread " + text
  thread(() => println(message))
}
"#,
        );
        p.write("main.kl", "import spawn\nlaunch(\"ready\")\n");
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.exe"];
        build(&app);
        let file = p.root.join("app.exe");
        let expected = fs::read(&file).unwrap();
        build(&["--emit-module", "spawn.kl"]);
        fs::remove_file(p.root.join("spawn.kl")).unwrap();
        let log = build(&app);
        assert!(
            log.contains("reuse native object __mod_spawn__launch"),
            "{target}: {log}"
        );
        assert!(expected == fs::read(&file).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = Command::new(&file).current_dir(&p.root).output().unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            assert_eq!(
                String::from_utf8(output.stdout).unwrap().trim(),
                "thread ready"
            );
        }
    }
}

#[test]
fn intermediate_pair_layouts_relocate_when_importing_a_map_iteration() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("map-pairs-{target}"));
        let build = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        p.write(
            "stats.kl",
            r#"module stats
export def tally(entries: Map<String, Int>): Int = {
  mutable n = 0
  foreach((name, count) in entries) {
    if(name != "") n = n + count
  }
  n
}
"#,
        );
        p.write(
            "main.kl",
            r#"import stats
val pair = (3, "other")
println(pair)
println(tally(%["a": 17, "b": 25]))
"#,
        );
        let app = ["main.kl", "-o", "app.exe"];
        build(&app);
        let path = p.root.join("app.exe");
        let expected = fs::read(&path).unwrap();
        build(&["--emit-module", "stats.kl"]);
        fs::remove_file(p.root.join("stats.kl")).unwrap();
        let log = build(&app);
        assert!(
            log.contains("reuse native object __mod_stats__tally"),
            "{target}: {log}"
        );
        assert!(expected == fs::read(&path).unwrap(), "{target}: {log}");
        if is_native_host(target) {
            let output = Command::new(&path).current_dir(&p.root).output().unwrap();
            assert!(output.status.success(), "{target}: {output:?}");
            assert_eq!(
                String::from_utf8(output.stdout).unwrap().lines().last(),
                Some("42")
            );
        }
    }
}

#[test]
fn checked_deferred_operators_and_forward_bindings_keep_their_constraints() {
    let p = Project::new("delayed-comparison");
    p.write(
        "ranks.kl",
        r#"module ranks
export record Rank { x: Int }
export extension (this: Rank) {
  def compare(o: Rank): Int = this.x - o.x
  def extract(): Int = identity(this.x)
}
def identity(x: 'a): 'a = x
export def smaller(x: 'a, y: 'a): 'a = if(x < y) x else y
export def read(): (Rank) => Int = (r) => r.x
"#,
    );
    let source = "import ranks\nval result = smaller(Rank { x = 2 }, Rank { x = 1 })\nprintln(read()(result))\n";
    let build = |cached: bool| {
        let mut args = vec!["build", "--target", "linux-x86_64", "--explain-rebuild"];
        if !cached {
            args.push("--no-cache");
        }
        p.run(&[&args[..], &["main.kl", "-o", "app"]].concat())
    };
    p.write("main.kl", source);
    let (code, _, log) = build(true);
    assert_eq!(code, Some(0), "{log}");
    p.write("main.kl", &format!("{source}println(result.extract())\n"));
    let (code, _, log) = build(true);
    assert_eq!(code, Some(0), "{log}");
    for name in ["smaller", "read", "identity"] {
        assert!(
            log.contains(&format!("reuse checked function __mod_ranks__{name}")),
            "{log}"
        );
    }
    let bytes = fs::read(p.root.join("app")).unwrap();
    let (code, _, log) = build(false);
    assert_eq!(code, Some(0), "{log}");
    assert!(bytes == fs::read(p.root.join("app")).unwrap());
    // The bound on smaller must still be checked when the actual operands
    // select another type's comparison method.
    p.write("main.kl", &format!("{source}record Bad {{ n: Int }}\nextension (this: Bad) {{ def compare(x: Bad): String = \"bad\" }}\nprintln(smaller(Bad {{ n = 1 }}, Bad {{ n = 2 }}).n)\n"));
    let (status, _, error) = build(true);
    let (fresh, _, diagnostic) = build(false);
    assert_ne!(status, Some(0), "{error}");
    assert_eq!(status, fresh);
    assert_eq!(error.lines().last(), diagnostic.lines().last());
}

#[test]
fn checked_operators_follow_the_receiver_not_unrelated_overloads() {
    for target in ["linux-x86_64", "wasm32-unknown-unknown", "wasm32-wasip1"] {
        let p = Project::new(&format!("operator-edges-{target}"));
        p.write(
            "numbers.kl",
            "module numbers\nexport def triple(n: Int): Int = n + n + n\n",
        );
        p.write("vectors.kl", "module vectors\nexport record V { x: Int }\nexport extension (this: V) { def plus(o: V): V = V { x = this.x + o.x } }\nexport def combine(a: Int, b: Int): Int = {\nval c = V { x = a } + V { x = b }\nc.x\n}\n");
        p.write(
            "main.kl",
            "import numbers\nimport vectors\nimport labels\nprintln(combine(triple(3), label()))\n",
        );
        let run = |cached: bool| {
            let mut args = vec!["build", "--target", target, "--explain-rebuild"];
            if !cached {
                args.push("--no-cache");
            }
            let (code, _, log) = p.run(&[&args[..], &["main.kl", "-o", "app"]].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            (log, fs::read(p.root.join("app")).unwrap())
        };
        p.write("labels.kl", "module labels\nexport def label(): Int = 3\n");
        run(true);
        p.write(
            "labels.kl",
            "module labels\nexport def label(n: Int = 4): Int = n\n",
        );
        let (log, rebuilt) = run(true);
        for name in ["__mod_numbers__triple", "__mod_vectors__combine"] {
            assert!(
                log.contains(&format!("reuse checked function {name}")),
                "{target}: {log}"
            );
        }
        assert!(rebuilt == run(false).1, "{target}: {log}");

        // Changing the selected method must invalidate the unchanged sum.
        let source = fs::read_to_string(p.root.join("vectors.kl")).unwrap();
        p.write(
            "vectors.kl",
            &source
                .replace("plus(o: V)", "plus(o: Int)")
                .replace("this.x + o.x", "this.x + o"),
        );
        let (code, _, error) = p.run(&["build", "--target", target, "main.kl", "-o", "app"]);
        assert_ne!(code, Some(0), "{target}");
        let fresh = p.run(&[
            "build",
            "--target",
            target,
            "--no-cache",
            "main.kl",
            "-o",
            "app",
        ]);
        assert_eq!((code, error), (fresh.0, fresh.2), "{target}");
        assert!(rebuilt == fs::read(p.root.join("app")).unwrap());
    }
}

#[test]
fn predicted_callbacks_and_structural_results_survive_an_unrelated_edit() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("predicted-closures-{target}"));
        p.write(
            "main.kl",
            r#"import std.concurrent
import std.time
import labels

val guard = lock()
val entries = Array#new(2, 4)
println(guard.hold(() => entries[0] + 4))
println(guard.hold(() => entries[1] + 5))
println(formatIso(0L))
println(caption())
"#,
        );
        let build = |mode: &str| {
            let (code, _, log) =
                p.run(&["build", "--target", target, mode, "main.kl", "-o", "app"]);
            assert_eq!(code, Some(0), "{target}: {log}");
            (log, fs::read(p.root.join("app")).unwrap())
        };
        p.write(
            "labels.kl",
            "module labels\nexport def caption(): Int = 1\n",
        );
        build("--explain-rebuild");
        p.write(
            "labels.kl",
            "module labels\nexport def caption(n: Int = 2): Int = n\n",
        );
        let (log, bytes) = build("--explain-rebuild");
        for name in [
            "__method_hold",
            "__mod_std_time__timeDecompose",
            "__mod_std_time__formatIso",
        ] {
            assert!(
                log.contains(&format!("reuse native object {name}")),
                "{target}: {log}"
            );
        }
        assert!(bytes == build("--no-cache").1, "{target}: {log}");
    }
}

#[test]
fn list_operators_import_their_implicit_specializations() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("list-operators-{target}"));
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        p.write("selection.kl", "module selection\nexport def pick(xs: List<Int>, ys: List<Int>, i: Int): Int = {\n  val both = xs + ys\n  both[i]\n}\n");
        p.write("main.kl", "import selection\nval words = [\"a\"] + [\"b\"]\nprintln(words[1])\nprintln(pick([5, 6], [7, 8], 2))\n");
        build(&["main.kl", "-o", "app"]);
        let expected = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "selection.kl"]);
        fs::remove_file(p.root.join("selection.kl")).unwrap();
        let log = build(&["main.kl", "-o", "app"]);
        assert!(
            log.contains("reuse native object __mod_selection__pick"),
            "{target}: {log}"
        );
        assert!(
            expected == fs::read(p.root.join("app")).unwrap(),
            "{target}: {log}"
        );
    }
}

#[test]
fn standard_list_operations_reuse_native_objects_after_pruning_unused_exports() {
    for target in [
        "linux-x86_64",
        "aarch64-apple-darwin",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("std-list-{target}"));
        let run = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        fs::create_dir_all(p.root.join("binary/std")).unwrap();
        run(&["--emit-module", "std.list", "-o", "binary/std/list.klo"]);
        for suffix in ["", "val optional: Int? = null\nprintln(optional)\n"] {
            p.write("main.kl", &format!("import std.list\nprintln(sum([3,4,5]))\nprintln(product([6,7]))\nprintln(range(1,5))\nprintln(rangeInclusive(1,5))\n{suffix}"));
            run(&["main.kl", "-o", "app"]);
            let clean = fs::read(p.root.join("app")).unwrap();
            let log = run(&["--module-dir", "binary", "main.kl", "-o", "app"]);
            assert!(
                clean == fs::read(p.root.join("app")).unwrap(),
                "{target}: {log}"
            );
            for name in ["sum", "product", "rangeOnto", "rangeInclusive"] {
                assert!(
                    log.contains(&format!("reuse native object __mod_std_list__{name}")),
                    "{target}: {log}"
                );
                assert!(
                    !log.contains(&format!("emit native object __mod_std_list__{name}")),
                    "{target}: {log}"
                );
            }
        }
    }
}

#[test]
fn bundled_modules_select_the_target_and_resolve_only_reachable_host_calls() {
    for target in ["wasm32-wasip1", "wasm32-unknown-unknown", "web"] {
        let p = Project::new(&format!("host-relocs-{target}"));
        fs::create_dir_all(p.root.join("lib/std")).unwrap();
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            p.run(&[&common[..], args].concat())
        };
        for module in ["bytes", "concurrent", "image"] {
            let (status, _, log) = build(&[
                "--emit-module",
                &format!("std.{module}"),
                "-o",
                &format!("lib/std/{module}.klo"),
            ]);
            assert_eq!(status, Some(0), "{log}");
        }
        p.write(
            "main.kl",
            "import std.bytes\nprintln(bytesOf(\"Klassic\").toList())\n",
        );
        let (status, _, log) = build(&["main.kl", "-o", "app.wasm"]);
        assert_eq!(status, Some(0), "{log}");
        let path = p.root.join("app.wasm");
        let clean = fs::read(&path).unwrap();
        let client = ["--module-dir", "lib", "main.kl", "-o", "app.wasm"];
        let (status, _, log) = build(&client);
        assert_eq!(status, Some(0), "{log}");
        assert!(
            log.contains("reuse Wasm object __mod_std_bytes__bytesOf"),
            "{log}"
        );
        assert!(clean == fs::read(&path).unwrap());
        p.write(
            "main.kl",
            "import std.bytes\nappendBytes(\"log\",bytesOf(\"x\"))\n",
        );
        let (status, _, log) = build(&client);
        assert_ne!(status, Some(0), "{log}");
        assert!(
            log.contains("WebAssembly does not support call to 'FileOutput#append'"),
            "{log}"
        );
        assert!(clean == fs::read(&path).unwrap());
    }
}

#[test]
fn module_values_and_read_only_data_survive_a_different_link_layout() {
    let repeat = "x += 1\n".repeat(55);
    let library = format!(
        r#"module corelib
val base: Int = 17
mutable counter: Int = 2
export {{
 def greet(n:Int): String = {{
    mutable x=n
    {repeat}if(x>0) "Hi!" else "Bonjour"
 }}
 def work(n:Int):Int = {{
    counter += 1
    (greet(n)).length()+base+counter
 }}
}}
"#
    );
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("strings-{target}"));
        p.write("corelib.kl", &library);
        p.write(
            "main.kl",
            "import corelib\nprintln(\"offset\")\nprintln(work(4))\nprintln(work(-100))\n",
        );
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        build(&app);
        let clean = fs::read(p.root.join("app.wasm")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        assert!(
            clean == fs::read(p.root.join("app.wasm")).unwrap(),
            "{target}"
        );
        for name in ["base", "counter"] {
            if target.starts_with("wasm") || target == "web" {
                assert!(
                    log.contains(&format!("reuse Wasm initializer __mod_corelib__{name}")),
                    "{target}: {log}"
                );
            }
            assert!(
                log.contains(&format!("reuse checked binding __mod_corelib__{name}")),
                "{target}: {log}"
            );
        }
        let backend = if target.starts_with("wasm") || target == "web" {
            "Wasm"
        } else {
            "native"
        };
        assert!(
            log.contains(&format!("reuse {backend} object __mod_corelib__greet")),
            "{target}: {log}"
        );
    }
}

#[test]
fn checked_assignments_require_a_mutable_binding_and_a_compatible_type() {
    for target in ["linux-x86_64", "wasm32-wasip1"] {
        let p = Project::new(&format!("binding-{target}"));
        p.write("main.kl", "import counter\nprintln(next(8))\n");
        let module = |declaration: &str| {
            format!(
                "module counter\n{declaration}\nexport def next(n: Int): Int = {{ state = n\nn }}\n"
            )
        };
        p.write("counter.kl", &module("mutable state: Int = 0"));
        let args = ["build", "main.kl", "--target", target, "-o", "app"];
        let (code, _, log) = p.run(&args);
        assert_eq!(code, Some(0), "{target}: {log}");
        let good = fs::read(p.root.join("app")).unwrap();
        for bad in ["val state: Int = 0", "mutable state: String = \"\""] {
            p.write("counter.kl", &module(bad));
            let from_cache = p.run(&args);
            let clean = p.run(&[&args[..], &["--no-cache"]].concat());
            assert_ne!(clean.0, Some(0));
            assert_eq!(from_cache, clean, "{target}: {bad}");
            assert!(good == fs::read(p.root.join("app")).unwrap());
        }
    }
}

#[test]
fn a_library_exports_uncalled_methods_and_default_arguments() {
    let repeat = "x += 1\n".repeat(55);
    let source = format!(
        "module corelib
export {{
 record Boxed {{ n: Int }}
 typeclass Score<a> where {{ score: (a) => Int }}
 instance Score<Boxed> where {{
   def score(b: Boxed): Int = {{ mutable x=b.n\n{repeat}x }}
 }}
 extension (this: Boxed) {{
   def twice(): Int = {{ mutable x=this.n\n{repeat}x*2 }}
 }}
 def extra(n: Int = 42): Int = n
}}
"
    );
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("uncalled-{target}"));
        p.write("corelib.kl", &source);
        // This instance precedes corelib only in the consuming process.
        p.write(
            "ahead.kl",
            "module ahead\nexport {\ntypeclass Tag<a> where { tag: (a) => Int }\ninstance Tag<Int> where { def tag(x: Int): Int = x }\n}\n",
        );
        p.write(
            "main.kl",
            "import ahead\nimport corelib\nprintln(tag(7))\nval b=Boxed { n=2 }\nprintln(b.twice()+score(b)+extra())\n",
        );
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        build(&app);
        let clean = fs::read(p.root.join("app.wasm")).unwrap();
        let publish = build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        assert!(
            clean == fs::read(p.root.join("app.wasm")).unwrap(),
            "{target}"
        );
        let wasm = target.starts_with("wasm") || target == "web";
        let backend = if wasm { "Wasm" } else { "native" };
        for name in [
            "__ext_Boxed__in_corelib_twice",
            "klassicSizedInstance__score__in_corelib__for_",
            "__mod_corelib__extra__default_0",
        ] {
            assert!(
                publish.contains(&format!("emit {backend} object {name}")),
                "{target}: {publish}"
            );
            if wasm || !name.ends_with("default_0") {
                assert!(
                    log.contains(&format!("reuse {backend} object {name}")),
                    "{target}: {log}"
                );
            }
        }
    }
}

#[test]
fn a_checked_reader_preserves_the_element_type_shared_with_a_module_value() {
    let source = "module shelf\nval items: Array<a> = Array#empty()\ndef add(x: a): Unit = items.push(x)\nexport def store(n: Int): Unit = add(n)\nexport def first(): Int = items[0]\n";
    for target in ["linux-x86_64", "wasm32-wasip1", "wasm32-unknown-unknown"] {
        let p = Project::new(&format!("shared-inference-{target}"));
        p.write("shelf.kl", source);
        p.write("main.kl", "import shelf\nstore(3)\nprintln(first())\n");
        let run = |args: &[&str]| p.run(&[&["build", "--target", target][..], args].concat());
        let app = ["--explain-rebuild", "main.kl", "-o", "app"];
        let (status, _, log) = run(&app);
        assert_eq!(status, Some(0), "{log}");
        let expected = fs::read(p.root.join("app")).unwrap();
        let (status, _, log) = run(&["--no-cache", "--emit-module", "shelf.kl"]);
        assert_eq!(status, Some(0), "{log}");
        fs::remove_file(p.root.join("shelf.kl")).unwrap();
        let (status, _, log) = run(&[&["--no-cache"][..], &app].concat());
        assert_eq!(status, Some(0), "{log}");
        for name in ["add", "store", "first"] {
            assert!(
                log.contains(&format!("reuse checked function __mod_shelf__{name}")),
                "{log}"
            );
        }
        assert!(expected == fs::read(p.root.join("app")).unwrap(), "{log}");
        fs::remove_file(p.root.join("shelf.klo")).unwrap();
        p.write(
            "shelf.kl",
            &source.replace("first(): Int", "first(): String"),
        );
        let cached = run(&["main.kl", "-o", "app"]);
        let fresh = run(&["--no-cache", "main.kl", "-o", "app"]);
        assert_ne!(fresh.0, Some(0));
        assert_eq!(cached, fresh);
    }
}

#[test]
fn inferred_self_calls_reuse_a_fresh_signature_without_coupling_clients() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "x86_64-pc-windows-msvc",
        "aarch64-apple-darwin",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("local-recursion-{target}"));
        p.write(
            "walk.kl",
            r#"module walk
def finish(xs) = if(isEmpty(tail(xs))) head(xs) else finish(tail(xs))
export def lastNumber(xs: List<Int>): Int = finish(xs)
export def lastText(xs: List<String>): String = finish(xs)
"#,
        );
        p.write("lead.kl", "module lead\nexport def wrap<a>(x: a): a = x\n");
        p.write("main.kl","import lead\nimport walk\nprintln(lastNumber([wrap(2) 7]))\nprintln(lastText([wrap(\"one\") \"two\"]))\n");
        let run = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "out.wasm"];
        run(&app);
        let clean = fs::read(p.root.join("out.wasm")).unwrap();
        run(&["--emit-module", "walk.kl"]);
        fs::remove_file(p.root.join("walk.kl")).unwrap();
        let log = run(&app);
        assert!(
            log.contains("reuse checked function __mod_walk__finish"),
            "{target}: {log}"
        );
        assert!(
            clean == fs::read(p.root.join("out.wasm")).unwrap(),
            "{target}"
        );
    }
}

#[test]
fn checked_local_types_are_fresh_across_generic_calls_and_defaults() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("fresh-{target}"));
        p.write(
            "selecting.kl",
            r#"module selecting
export {
 def finalValue(xs: List<'a>): 'a = if(isEmpty(tail(xs))) head(xs) else finalValue(tail(xs))
 def absolute(x:Int):Int = {
    def invert(n:Int):Int = 0 - n
    if(x < 0) return invert(x)
    x
 }
 def defaulted(n:Int, offset:Int = 10):Int = {
    if(n < 0) __fail("negative")
    n + offset
 }
}
"#,
        );
        p.write(
            "other.kl",
            "module other\nexport def identity<a>(v:a):a = v\n",
        );
        p.write("main.kl","import other\nimport selecting\nprintln(finalValue([identity(1) 2]))\nprintln(finalValue([true false]))\nprintln(defaulted(absolute(-4)))\n");
        let run = |args: &[&str]| {
            let flags = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (status, _, log) = p.run(&[&flags[..], args].concat());
            assert_eq!(status, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app.wasm"];
        run(&app);
        let file = p.root.join("app.wasm");
        let clean = fs::read(&file).unwrap();
        run(&["--emit-module", "selecting.kl"]);
        fs::remove_file(p.root.join("selecting.kl")).unwrap();
        let log = run(&app);
        for f in [
            "absolute",
            "defaulted",
            "defaulted__default_1",
            "finalValue",
        ] {
            assert!(
                log.lines()
                    .any(|line| line == format!("reuse checked function __mod_selecting__{f}")),
                "{target}: {log}"
            );
        }
        assert!(clean == fs::read(&file).unwrap(), "{target}: {log}");
    }
}

#[test]
fn open_rows_rebind_after_loading_an_unrelated_generic() {
    for target in ["linux-x86_64", "wasm32-wasip1"] {
        let p = Project::new(&format!("rows-{target}"));
        p.write(
            "corelib.kl",
            "module corelib\nexport def readX(r: record { x: Int, ... }): Int = r.x\n",
        );
        p.write(
            "lead.kl",
            "module lead\nexport def identity<a>(t: a): a = t\n",
        );
        let client = |field: &str| {
            format!(
                "import lead\nimport corelib\nprintln(readX(record {{ x: {field}, y: identity(true) }}))\n"
            )
        };
        p.write("main.kl", &client("42"));
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        assert!(
            log.contains("reuse checked function __mod_corelib__readX"),
            "{log}"
        );
        assert!(clean == fs::read(p.root.join("app")).unwrap(), "{target}");
        if target.starts_with("wasm") {
            assert!(
                log.contains("reuse Wasm object __mod_corelib__readX"),
                "{log}"
            );
        }
        p.write("main.kl", &client("false"));
        let (code, _, log) = p.run(&[
            "build",
            "--target",
            target,
            "--no-cache",
            "main.kl",
            "-o",
            "app",
        ]);
        assert_ne!(code, Some(0), "{log}");
        assert!(log.contains("Boolean") && log.contains("Int"), "{log}");
    }
}

#[test]
fn linked_record_allocations_share_gc_helpers_with_other_modules() {
    let repeat = "x += 1\n".repeat(55);
    let source = format!(
        "module corelib
export {{
 record Packet {{ code:Int; label:String }}
 def packet(n:Int):Packet = {{
    mutable x=n
    {repeat} Packet {{ code=x; label=\"done\" }}
 }}
}}
"
    );
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        let p = Project::new(&format!("record-alloc-{target}"));
        p.write("corelib.kl", &source);
        p.write("main.kl","import corelib\nval prefix=[\"before\", \"more\"]\nprintln(prefix)\nval item=packet(5)\nprintln(item.label)\nprintln(item.code)\n");
        let build = |args: &[&str]| {
            let common = [
                "build",
                "--target",
                target,
                "--no-cache",
                "--explain-rebuild",
            ];
            let (code, _, log) = p.run(&[&common[..], args].concat());
            assert_eq!(code, Some(0), "{target}: {log}");
            log
        };
        let app = ["main.kl", "-o", "app"];
        build(&app);
        let clean = fs::read(p.root.join("app")).unwrap();
        build(&["--emit-module", "corelib.kl"]);
        fs::remove_file(p.root.join("corelib.kl")).unwrap();
        let log = build(&app);
        assert!(
            log.contains("reuse native object __mod_corelib__packet"),
            "{target}: {log}"
        );
        assert!(clean == fs::read(p.root.join("app")).unwrap(), "{target}");
    }
}

#[test]
fn closure_sets_and_specialized_runtime_calls_relocate_as_a_unit() {
    for target in [
        "linux-x86_64",
        "aarch64-unknown-linux-gnu",
        "aarch64-apple-darwin",
        "x86_64-pc-windows-msvc",
    ] {
        for (case, source, expected_symbol) in [
            (
                "arrays",
                include_str!("native-programs/arrays_of_functions.kl"),
                "klassicArrayPush",
            ),
            (
                "records",
                include_str!("native-programs/records_of_functions.kl"),
                "__mod_corpus__call#",
            ),
            (
                "workers",
                include_str!("native-programs/thread_mutables.kl"),
                "__mod_corpus__named",
            ),
        ] {
            let p = Project::new(&format!("callbacks-{case}-{target}"));
            p.write(
                "corpus.kl",
                &format!("module corpus\n{}\nexport def smoke(): Int = 9\n", source),
            );
            p.write("main.kl", "import corpus\nprintln(smoke())\n");
            let build = |args: &[&str]| {
                let flags = [
                    "build",
                    "--jobs",
                    "1",
                    "--target",
                    target,
                    "--no-cache",
                    "--explain-rebuild",
                ];
                let (code, _, log) = p.run(&[&flags[..], args].concat());
                assert_eq!(code, Some(0), "{case} {target}: {log}");
                log
            };
            let app = ["main.kl", "-o", "app"];
            build(&app);
            let expected = fs::read(p.root.join("app")).unwrap();
            build(&["--emit-module", "corpus.kl"]);
            fs::remove_file(p.root.join("corpus.kl")).unwrap();
            fs::remove_file(p.root.join("app")).unwrap();
            let log = build(&app);
            assert!(
                log.contains(&format!("reuse native object {expected_symbol}")),
                "{case} {target}: {log}"
            );
            assert!(
                log.contains(if case == "workers" {
                    "reuse native object __mod_corpus__until"
                } else {
                    "reuse native object $closure"
                }),
                "{case} {target}: {log}"
            );
            assert!(
                !log.contains("plan native compile ")
                    && !log.contains("compile native body ")
                    && !log.contains("emit native object "),
                "{case} {target}: {log}"
            );
            assert!(
                expected == fs::read(p.root.join("app")).unwrap(),
                "{target}"
            );
        }
    }
}

#[test]
fn resource_contracts_cross_binary_boundaries_and_invalidate_relays() {
    for target in [
        "linux-x86_64",
        "wasm32-unknown-unknown",
        "wasm32-wasip1",
        "web",
    ] {
        let p = Project::new(&format!("resource-{target}"));
        let publish = |module: &str, source: &str| {
            let file = format!("{module}.kl");
            p.write(&file, source);
            let (code, _, err) = p.run(&[
                "build",
                "--target",
                target,
                "--no-cache",
                "--emit-module",
                &file,
            ]);
            assert_eq!(code, Some(0), "{target} {err}");
            fs::remove_file(p.root.join(file)).unwrap();
            assert!(p.root.join(format!("{module}.klo")).is_file());
            if p.cache.exists() {
                fs::remove_dir_all(&p.cache).unwrap();
            }
        };
        let provider = r#"module provider
export record Ticket { name: String }
export instance Disposable<Ticket> where {
  def dispose(t: Ticket): Unit = println(t.name)
}
mutable saved = Ticket { name = "old" }
export def inspect(t: Ticket): String = { (); t.name }
export def keep(t: Ticket): String = { saved = t; t.name }
export extension (this: Ticket) {
  def label(): String = this.name
  def save(): String = keep(this)
}
export def apply(t: Ticket, f: (Ticket) => String): String = f(t)
export def finish<'a>(x: 'a): Unit where Disposable<'a> = { auto resource = x; () }
"#;
        let relay = r#"module relay
import provider
export def observe(t: Ticket): String = inspect(t)
export def leak(t: Ticket): String = keep(t)
export def read(t: Ticket): String = t.label()
export def store(t: Ticket): String = t.save()
export def via(t: Ticket, f: (Ticket) => String): String = apply(t, f)
"#;
        publish("provider", provider);
        publish("relay", relay);
        let app = r#"import provider
import relay
def work(): String = {
  auto t = Ticket { name = "ok" }
  observe(t)
}
println(work())
"#;
        let build = |src: &str, ok: bool, expected: &str, cache: bool| {
            p.write("main.kl", src);
            let mut args = vec![
                "build",
                "--target",
                target,
                "--explain-rebuild",
                "main.kl",
                "-o",
                if target == "web" { "app.wasm" } else { "app" },
            ];
            if !cache {
                args.push("--no-cache");
            }
            let (status, _, log) = p.run(&args);
            assert_eq!(status, Some(if ok { 0 } else { 1 }), "{target} {log}");
            assert!(
                log.contains(expected),
                "{target} expected {expected}\n{log}"
            );
        };
        build(
            app,
            true,
            "reuse checked function __mod_relay__observe",
            false,
        );
        build(
            &app.replace("observe(t)", "leak(t)"),
            false,
            "resource",
            false,
        );
        build(&app.replace("observe(t)", "read(t)"), true, "", false);
        build(
            &app.replace("observe(t)", "store(t)"),
            false,
            "resource",
            false,
        );
        build(
            &app.replace("observe(t)", "via(t, (x) => x.name)"),
            true,
            "",
            false,
        );
        build(
            &app.replace("observe(t)", "via(t, keep)"),
            false,
            "resource",
            false,
        );
        build(
            "import provider\nval t = Ticket { name = \"test\" }\nfinish(t)\nprintln(t.name)",
            false,
            "resource",
            false,
        );
        build(app, true, "", true);
        let changed = provider.replace("{ ();", "{ saved = t;");
        p.write("provider.kl", &changed);
        let (status, _, log) = p.run(&[
            "build",
            "--target",
            target,
            "--no-cache",
            "--emit-module",
            "provider.kl",
        ]);
        assert_eq!(status, Some(0), "{log}");
        fs::remove_file(p.root.join("provider.kl")).unwrap();
        build(app, false, "resource contract", true);
        build(app, false, "resource contract", false);
        publish("relay", relay);
        build(app, false, "resource", false);
        build(app, false, "resource", true);
    }
}

type BinaryClient<'a> = dyn Fn(&str, Result<&str, &str>) + 'a;

fn binary_modules(name: &str, run: impl Fn(&dyn Fn(&str, &str), &BinaryClient<'_>)) {
    for target in [
        "linux-x86_64",
        "wasm32-unknown-unknown",
        "wasm32-wasip1",
        "web",
    ] {
        let p = Project::new(&format!("{name}-{target}"));
        let publish = |module: &str, source: &str| {
            let file = format!("{module}.kl");
            p.write(&file, source);
            let (code, _, err) = p.run(&[
                "build",
                "--target",
                target,
                "--no-cache",
                "--emit-module",
                &file,
            ]);
            assert_eq!(code, Some(0), "{target} {err}");
            fs::remove_file(p.root.join(file)).unwrap();
            assert!(p.root.join(format!("{module}.klo")).is_file());
            if p.cache.exists() {
                fs::remove_dir_all(&p.cache).unwrap();
            }
        };
        let build = |source: &str, expected: Result<&str, &str>| {
            p.write("main.kl", source);
            let output = if target == "linux-x86_64" {
                "app"
            } else {
                "app.wasm"
            };
            let (code, _, err) = p.run(&[
                "build",
                "--no-cache",
                "--target",
                target,
                "main.kl",
                "-o",
                output,
            ]);
            assert_eq!(
                code,
                Some(if expected.is_ok() { 0 } else { 1 }),
                "{target} {err}"
            );
            let expected = match expected {
                Err(reason) => {
                    assert!(err.contains(reason), "{err}");
                    return;
                }
                Ok(text) => text,
            };
            let result = match target {
                "linux-x86_64" if cfg!(all(target_os = "linux", target_arch = "x86_64")) => {
                    Command::new(p.root.join(output)).output().unwrap()
                }
                "wasm32-wasip1" | "wasm32-unknown-unknown"
                    if Command::new("node").arg("-v").output().is_ok() =>
                {
                    let runner = if target == "wasm32-wasip1" {
                        "tools/run_wasi.mjs"
                    } else {
                        "tools/run_core.mjs"
                    };
                    Command::new("node")
                        .arg("--no-warnings")
                        .arg(runner)
                        .arg(p.root.join(output))
                        .output()
                        .unwrap()
                }
                _ => return,
            };
            assert!(
                result.status.success(),
                "{target} {}",
                String::from_utf8_lossy(&result.stderr)
            );
            assert_eq!(
                String::from_utf8_lossy(&result.stdout).replace("\r\n", "\n"),
                expected,
                "{target}"
            );
        };
        run(&publish, &build);
    }
}

#[test]
fn generic_evidence_crosses_four_binary_boundaries() {
    binary_modules("generics", |publish, build| {
        publish(
            "traits",
            r#"module traits
export typeclass Render<A> { def render(value: A): String }
export typeclass Styled<A, using Render<A>> { def style(value: A): String }
export typeclass Combine<Left, Right> {
  type Output
  type Label
  def combine(x: Left, y: Right): Output
  def labelOf(x: Left, y: Right): Label
}
export typeclass Convert<From, To> { def convert(value: From): To }
export typeclass Kind<A> { def kindName(): String }
export typeclass Mapping<F> { def transform<A, B>(values: F<A>, f: (A) => B): F<B> }
"#,
        );
        publish(
            "provider",
            r#"module provider
import traits
export instance Styled<Int> { def style(value: Int): String = "number" }
export instance Render<Int> { def render(value: Int): String = "int" }
export instance Combine<Int, Double> {
  type Output = Double
  type Label = String
  def combine(x: Int, y: Double): Double = y
  def labelOf(x: Int, y: Double): String = "combined"
}
export instance<A, using Render<A>> Render<List<A>> {
  def render(value: List<A>): String = render(head(value))
}
export instance Convert<Int, String> { def convert(value: Int): String = "text" }
export instance Convert<Int, Double> { def convert(value: Int): Double = 2.5 }
export instance Kind<Int> { def kindName(): String = "integer" }
export instance Kind<String> { def kindName(): String = "string" }
export instance Mapping<List> {
  def transform<A, B>(values: List<A>, f: (A) => B): List<B> = values.map(f)
}
"#,
        );
        publish(
            "relay",
            r#"module relay
import traits
export def display<A, using Render<A>>(value: A): String = render(value)
export def formatStyled<A, using Styled<A>>(x: A): String = render(x)
export def plus<A, B, using Combine<A, B>>(x: A, y: B): Combine<A, B>.Output = combine(x,y)
export def change<A, B, using Convert<A, B>>(value: A): B = convert(value)
export extension<A, using Render<A>>(this: List<A>) {
  def showFirst(): String = render(head(this))
}
"#,
        );
        let app = "import traits\nimport provider\nimport relay\nprintln(display(42))";
        build(app, Ok("int\n"));
        build(
            &format!("{app}\nprintln(kindName<Int>())"),
            Ok("int\ninteger\n"),
        );
        build(
            &format!(
                "{app}\nval n: Double = plus(1,2.5)\nprintln(n)\nprintln(labelOf(1,2.5))\nprintln(formatStyled(3))"
            ),
            Ok("int\n2.5\ncombined\nint\n"),
        );
        build(&app.replace("42", "true"), Err("Render"));
        build(
            &format!("{app}\nprintln(display([1]))\nprintln([1].showFirst())"),
            Ok("int\nint\nint\n"),
        );
        build(
            &format!(
                "{app}\nval a: String = change(1)\nprintln(a)\nprintln(convert<Int, Double>(2))"
            ),
            Ok("int\ntext\n2.5\n"),
        );
        build(
            &format!("{app}\nprintln(transform([2], (x) => x + 1))"),
            Ok("int\n[3]\n"),
        );
        build(
            &format!("{app}\nprintln(convert(1))"),
            Err("Convert<Int, String>"),
        );
    });
}

#[test]
fn operator_classes_cross_binary_boundaries() {
    binary_modules("operators", |publish, build| {
        publish(
            "vectors",
            "module vectors\nexport record Vec2 { x: Int; y: Int }",
        );
        publish(
            "products",
            r#"module products
import vectors
export instance Mul<Double, Vec2> {
  type Output = Int
  def mul(k: Double, v: Vec2): Int = v.x
}
export instance Mul<Vec2, Int> {
  type Output = Int
  def mul(v: Vec2, k: Int): Int = v.x * k
}
export extension(this: Vec2) {
  def plus(other: Vec2): Vec2 = Vec2 { x = this.x + other.x; y = this.y + other.y }
  operator def times(other: Vec2): Int = this.x * other.x + this.y * other.y
  operator def times(k: Double): Double = k + k
  operator def matMul(other: Vec2): Int = this.x * other.x - this.y * other.y
}
"#,
        );
        publish(
            "relay",
            r#"module relay
export def timesOf<A, B, using Mul<A, B>>(a: A, b: B): Mul<A, B>.Output = a * b
export def sumOf<A, using Add<A, A, Output = A>>(a: A, b: A): A = a + b
export def square<A, using Numeric<A>>(x: A): A = x * x
export def mask<A, using BitAnd<A, A, Output = A>>(a: A, b: A): A = a & b
export def lte<A, using Compare<A,A>>(a:A, b:A): Boolean = a <= b
export def dot<A, B, using MatMul<A,B>>(a:A, b:B): MatMul<A,B>.Output = a @ b
"#,
        );
        let app = "import vectors\nimport products\nimport relay\nval v = Vec2 { x = 3; y = 4 }\n";
        build(
            &format!(
                "{app}println(timesOf(v, 4))\nprintln(v * 3)\nprintln(mul(v, 5))\nprintln(square(7))"
            ),
            Ok("12\n9\n15\n49\n"),
        );
        build(
            &format!(
                "{app}println(sumOf(v, v).x)\nprintln(add(v, v).x)\nprintln(v.plus(v).x)\nprintln((v + v).x)"
            ),
            Ok("6\n6\n6\n6\n"),
        );
        build(
            &format!(
                "{app}println(v.times(v))\nprintln(v * 2.5)\nprintln(timesOf(v,v))\nprintln(mask(7, 3))\nprintln(lte(1,2))\nprintln(v @ v * 2)\nprintln(dot(v, v))"
            ),
            Ok("25\n5.0\n25\n3\ntrue\n-14\n-7\n"),
        );
        build(
            &format!("{app}println(2.5 * v)\nprintln(timesOf(2.5, v))\nprintln(v * 2.5)"),
            Ok("3\n3\n5.0\n"),
        );
        build(
            &format!(
                "{app}instance Mul<Vec2, Double> {{ type Output = Double; def mul(v: Vec2,k: Double): Double = k }}"
            ),
            Err("first instance of Mul"),
        );
        build(&format!("{app}println(timesOf(4, v))"), Err("Mul"));
        build(
            r#"import relay
instance Mul<Int, Int> { type Output = Int; def mul(a: Int, b: Int): Int = 7 }
println(2 * 3)
println(mul(2, 3))
println(timesOf(2, 3))"#,
            Ok("7\n7\n7\n"),
        );
    });
}

#[test]
fn operator_classes_pack_index_keys_and_update_once() {
    binary_modules("operator-index", |publish, build| {
        publish(
            "grids",
            r#"module grids
export record Grid { values: Array<Int> }
"#,
        );
        publish(
            "access",
            r#"module access
import grids
export extension(this: Grid) {
  operator def get(i: Int, j: Int): Int = this.values[i * 2 + j]
  operator def set(i: Int, j: Int, value: Int): Unit = this.values[i * 2 + j] = value
  operator def get(i: String): Int = this.values[0]
  operator def get(a:Int,b:Int,c:Int,d:Int,e:Int,f:Int,g:Int): Int = a+b+c+d+e+f+g
}
"#,
        );
        publish(
            "keys",
            r#"module keys
export def pick<C,K,using Index<C,K>>(c:C,k:K):Index<C,K>.Output = c[k]
export def write<C,K,V,using IndexSet<C,K,V>>(c:C,k:K,v:V):Unit = c[k]=v
"#,
        );
        let app = r#"import grids
import access
import keys
val grid=Grid { values=Array#new(4,0) }
grid[0,1] = 3
grid[0,1] += 2
println(grid[(0,1)])
write(grid,(1,0),8)
println(pick(grid,(1,0)))
println(grid[1,2,3,4,5,6,7])
println(grid.get(0,1))
println(grid["x"])"#;
        build(app, Ok("5\n8\n28\n5\n0\n"));
        build(&format!("{app}\ngrid[0,0] = \"oops\""), Err("IndexSet"));
        build(&format!("{app}\ngrid[\"key\"] = 5"), Err("IndexSet"));
        build(
            &format!("{app}\nprintln(pick([8],0))\nprintln(pick(\"K\",0))"),
            Ok("5\n8\n28\n5\n0\n8\nK\n"),
        );
    });
}

#[test]
fn operator_classes_ranges_slices_and_ownership() {
    binary_modules("operator-views", |publish, build| {
        publish(
            "owned",
            r#"module owned
export record Owner { data: Array<Int> }
export instance Disposable<Owner> { def dispose(value: Owner): Unit = () }
"#,
        );
        publish(
            "views",
            r#"module views
import owned
export def window(o: Owner, r: Range): MutableSlice<Int> = o.data[r]
export extension(this: Owner) {
  operator def get(r: Range): MutableSlice<Int> = window(this, r)
}
"#,
        );
        publish(
            "ranges",
            r#"module ranges
import owned
import views
export def region(o:Owner): MutableSlice<Int> = o[1..]
export def sum(r: Range): Long = {
  mutable total = 0L
  foreach(i in r) { if (i == 2) continue; total += long(i) }
  total
}
"#,
        );
        let app = r#"import owned
import views
import ranges
def read(): Int = {
  auto o = Owner { data = Array#new(3, 5) }
  region(o)[0]
}
"#;
        build(
            &format!(
                "{app}println(read())\nprintln(sum(0..<7 by 2))\nprintln(sum(10..0 by -2))\nprintln(sum(2147483646..2147483647))"
            ),
            Ok("5\n10\n28\n4294967293\n"),
        );
        build(
            &format!(
                "{app}def escape(): MutableSlice<Int> = {{ auto o = Owner {{ data = Array#new(3,5) }}; region(o) }}\nprintln(escape()[0])"
            ),
            Err("resource"),
        );
        build(
            &format!("{app}val a = Array#new(3,1)\na[..].readOnly()[0]=2"),
            Err("IndexSet"),
        );
        build(
            &format!(
                "{app}{}",
                r#"val a = Array#fromList([0,1,2,3,4])
val sub = a[1..<4]
sub[0] = 9
println(a)
println(sub[.. by -1].copy())
a[1..4] = a[0..3]
println(a)
a[0..4 by 2] = 7
println(a)
println(a[..].readOnly()[0])
println("abc"[.. by -1])
println([1,2,3,4][1..2])
val b=buffer(3,1)
b[1..]=2
println(b[..].copy())"#
            ),
            Ok(
                "[0, 9, 2, 3, 4]\n[3, 2, 9]\n[0, 0, 9, 2, 3]\n[7, 0, 7, 2, 7]\n7\ncba\n[2, 3]\n[1, 2, 2]\n",
            ),
        );
    });
}

#[test]
fn generic_evidence_rechecks_specializations_without_dependency_sources() {
    let original = "import traits\nexport instance<A> Pick<List<A>> { def pick(x: List<A>): String = \"general\" }";
    let extra = "export instance Pick<String> { def pick(x:String): String = \"string\" }";
    let special = "export instance Pick<List<Int>> { def pick(x:List<Int>): String = \"special\" }";
    let relay = "import traits\nimport provider\nexport def chosen(): String = pick([1])\nexport def choose<A, using Pick<A>>(x:A):String = pick(x)";
    specialization_edits(
        "specialize",
        "export typeclass Pick<A> { def pick(x:A): String }",
        original,
        extra,
        special,
        relay,
        "[1]",
    );
}

#[test]
fn operator_classes_recheck_derived_specializations() {
    specialization_edits(
        "operator-edits",
        "export record Parcel<A> { item: A }",
        "import traits\nexport extension<A>(this: Parcel<A>) { operator def times(k: Int): String = \"general\" }",
        "export instance Mul<Parcel<String>, Double> { type Output = String; def mul(v:Parcel<String>, k:Double): String = \"other\" }",
        "export instance Mul<Parcel<Int>, Int> { type Output = String; def mul(v:Parcel<Int>, k:Int): String = \"special\" }",
        "import traits\nimport provider\nexport def chosen(): String = Parcel { item = 1 } * 2\nexport def choose<A, using Mul<A, Int, Output = String>>(x:A):String = x * 2",
        "Parcel { item = 1 }",
    );
}

#[test]
fn operator_classes_recheck_primitive_specializations() {
    specialization_edits(
        "primitive-edits",
        "export record Tag {}",
        "import traits\nexport def label(n: Int): String = if(n == 6) \"general\" else \"special\"",
        "export instance Mul<Tag, Int> { type Output = Int; def mul(a:Tag, k:Int): Int = k }",
        "export instance Mul<Int, Int> { type Output = Int; def mul(a:Int, k:Int): Int = 7 }",
        "import traits\nimport provider\nexport def chosen(): String = label(2 * 3)\nexport def choose<A, using Mul<A, Int, Output = Int>>(x:A):String = label(x * 3)",
        "2",
    );
}

fn specialization_edits(
    name: &str,
    traits: &str,
    original: &str,
    extra: &str,
    special: &str,
    relay: &str,
    input: &str,
) {
    for target in [
        "linux-x86_64",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("{name}-{target}"));
        let publish = |name: &str, body: &str| {
            let file = format!("{name}.kl");
            p.write(&file, &format!("module {name}\n{body}\n"));
            let (code, _, log) = p.run(&[
                "build",
                "--target",
                target,
                "--emit-module",
                "--no-cache",
                &file,
            ]);
            assert_eq!(code, Some(0), "{target} {log}");
            fs::remove_file(p.root.join(file)).unwrap();
        };
        publish("traits", traits);
        publish("provider", original);
        publish("relay", relay);
        if p.cache.exists() {
            fs::remove_dir_all(&p.cache).unwrap();
        }
        p.write(
            "main.kl",
            &format!("import traits\nimport provider\nimport relay\nprintln(chosen())\nprintln(choose({input}))"),
        );
        let verify = |value: Option<&str>| {
            let mut clean = None;
            for cached in [true, false] {
                let output = if target == "linux-x86_64" {
                    "program"
                } else {
                    "program.wasm"
                };
                let mut args = vec!["build", "--target", target, "main.kl", "-o", output];
                if !cached {
                    args.push("--no-cache");
                }
                let (code, _, log) = p.run(&args);
                assert_eq!(
                    code,
                    Some(if value.is_some() { 0 } else { 1 }),
                    "{target} {value:?} {log}"
                );
                if let Some(expected) = value {
                    let bytes = fs::read(p.root.join(output)).unwrap();
                    if let Some(prior) = clean.replace(bytes.clone()) {
                        assert!(prior == bytes, "{target} clean and cached outputs differ");
                    }
                    if target == "linux-x86_64"
                        && cfg!(all(target_os = "linux", target_arch = "x86_64"))
                    {
                        let out = Command::new(p.root.join(output)).output().unwrap();
                        assert_eq!(
                            String::from_utf8_lossy(&out.stdout),
                            format!("{expected}\n{expected}\n")
                        );
                    }
                } else {
                    assert!(log.contains("incompatible compiled instance"), "{log}");
                }
            }
        };
        verify(Some("general"));
        publish("provider", &original.replace("general", "edited"));
        verify(Some("edited"));
        publish("provider", &format!("{original}\n{extra}"));
        verify(Some("general"));
        publish(
            "provider",
            &format!(
                "import traits\n{special}\n{}",
                original.strip_prefix("import traits\n").unwrap()
            ),
        );
        verify(None);
        publish("relay", relay);
        verify(Some("special"));
        publish("provider", original);
        verify(None);
        publish("relay", relay);
        verify(Some("general"));
    }
}

#[test]
fn generic_evidence_rejects_changed_contracts_and_new_overlap() {
    for target in [
        "linux-x86_64",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("contracts-{target}"));
        let publish = |name: &str, body: &str| {
            let file = format!("{name}.kl");
            p.write(&file, &format!("module {name}\n{body}\n"));
            let (code, _, log) = p.run(&[
                "build",
                "--target",
                target,
                "--emit-module",
                "--no-cache",
                &file,
            ]);
            assert_eq!(code, Some(0), "{target} {log}");
            fs::remove_file(p.root.join(file)).unwrap();
        };
        let traits = "export typeclass Marker<A> {}\nexport typeclass Pick<A, B> { type Value; def pick(x: A, y: B): String }";
        let provider = r#"import traits
export instance Marker<Int> {}
export instance<A> Pick<Int, A> { type Value = Boolean; def pick(x:Int, y:A): String = "first" }"#;
        let overlap = r#"export instance<B> Pick<B, String> { type Value = Boolean; def pick(x:B, y:String): String = "other" }"#;
        let relay = "import traits\nimport provider\nexport def chosen(): String = pick(1, \"x\")";
        publish("traits", traits);
        publish("provider", provider);
        publish("relay", relay);
        if p.cache.exists() {
            fs::remove_dir_all(&p.cache).unwrap();
        }
        p.write(
            "main.kl",
            "import traits\nimport provider\nimport relay\nprintln(chosen())",
        );
        let verify = |error: Option<&str>| {
            let mut diagnostic = None;
            for cached in [true, false] {
                let mut args = vec![
                    "build",
                    "--target",
                    target,
                    "main.kl",
                    "-o",
                    if target == "linux-x86_64" {
                        "app"
                    } else {
                        "app.wasm"
                    },
                ];
                if !cached {
                    args.push("--no-cache");
                }
                let (code, _, log) = p.run(&args);
                assert_eq!(
                    code,
                    Some(i32::from(error.is_some())),
                    "{target} {error:?} {log}"
                );
                if let Some(reason) = error {
                    assert!(log.contains(reason), "{log}");
                    if let Some(prior) = diagnostic.replace(log.clone()) {
                        assert_eq!(prior, log);
                    }
                }
            }
        };
        verify(None);
        publish("provider", &provider.replace("Boolean", "Double"));
        verify(Some("incompatible compiled instance"));
        publish("provider", &format!("{provider}\n{overlap}"));
        verify(Some("incompatible compiled instance"));
        publish(
            "traits",
            &traits.replace("Pick<A, B>", "Pick<A, B, using Marker<A>>"),
        );
        publish("provider", provider);
        verify(Some("incompatible compiled instance"));
        publish("relay", relay);
        verify(None);
    }
}

#[test]
fn associated_equalities_cross_binary_only_boundaries() {
    for target in [
        "linux-x86_64",
        "wasm32-wasip1",
        "wasm32-unknown-unknown",
        "web",
    ] {
        let p = Project::new(&format!("equal-{target}"));
        let publish = |name: &str, body: &str| {
            let file = format!("{name}.kl");
            p.write(&file, &format!("module {name}\n{body}\n"));
            let (code, _, err) = p.run(&[
                "build",
                "--target",
                target,
                "--no-cache",
                "--emit-module",
                &file,
            ]);
            assert_eq!(code, Some(0), "{target} {err}");
            fs::remove_file(p.root.join(file)).unwrap();
        };
        let traits = r#"export typeclass Check<A> { type Output }
export typeclass Mul<L, R> {
  type Output
  type Items
  def mul(left: L, right: R): Output
}
export typeclass Numeric<A, using Mul<A, A, Output = A>> {}"#;
        let provider = r#"import traits
export instance Mul<Int, Int> {
  type Output = Int
  type Items = List<Int>
  def mul(left: Int, right: Int): Int = left * right
}
export instance Check<Int> { type Output = Int }
export instance Numeric<Int> {}
export instance Mul<String, String> {
  type Output = Int
  type Items = List<String>
  def mul(left: String, right: String): Int = 0
}"#;
        let relay = r#"import traits
export def square<A, using Mul<A, A, Output = A, Items = List<A>>>(x: A): A = mul(x, x)
export def checked<A, using Check<A, Output = A>>(x: A): A = x
export def inherited<A, using Numeric<A>>(x: A): A = mul(x,x)"#;
        publish("traits", traits);
        publish("provider", provider);
        publish("relay", relay);
        if p.cache.exists() {
            fs::remove_dir_all(&p.cache).unwrap();
        }
        let build = |code: &str, error: Option<&str>| {
            p.write(
                "main.kl",
                &format!("import traits\nimport provider\nimport relay\n{code}"),
            );
            let mut prior = None;
            for cached in [true, false] {
                let file = if target == "linux-x86_64" {
                    "app"
                } else {
                    "app.wasm"
                };
                let mut args = vec!["build", "--target", target, "main.kl", "-o", file];
                if !cached {
                    args.push("--no-cache");
                }
                let (status, _, log) = p.run(&args);
                assert_eq!(
                    status,
                    Some(i32::from(error.is_some())),
                    "{target} {code} {log}"
                );
                let result = if let Some(why) = error {
                    assert!(log.contains(why), "{log}");
                    log.into_bytes()
                } else {
                    if target == "linux-x86_64"
                        && cfg!(all(target_os = "linux", target_arch = "x86_64"))
                    {
                        let output = Command::new(p.root.join(file)).output().unwrap();
                        assert_eq!(output.stdout, b"25\n");
                    }
                    fs::read(p.root.join(file)).unwrap()
                };
                if let Some(old) = prior.replace(result.clone()) {
                    assert!(old == result, "{target} {code}");
                }
            }
        };
        let checked = "println(checked(25))";
        build(checked, None);
        publish(
            "provider",
            &provider.replace(
                "Check<Int> { type Output = Int }",
                "Check<Int> { type Output = String }",
            ),
        );
        build(checked, Some("Output"));
        publish("provider", provider);
        build(checked, None);
        let call = "println(square(5))";
        build(call, None);
        build("println(inherited(5))", None);
        build("println(square(\"bad\"))", Some("Output"));
        build(call, None);
        publish("provider", &provider.replace("List<Int>", "List<Boolean>"));
        build(call, Some("Items"));
        publish(
            "relay",
            &relay.replace("Items = List<A>", "Items = List<Boolean>"),
        );
        build(call, None);
        publish(
            "provider",
            &format!("{provider}\nexport def unrelated(): Int = 3")
                .replace("List<Int>", "List<Boolean>"),
        );
        build(call, None);
        let stronger = traits.replace(
            "Numeric<A, using Mul<A, A, Output = A>>",
            "Numeric<A, using Mul<A, A, Output = A, Items = List<Boolean>>>",
        );
        publish("traits", &stronger);
        publish("provider", &provider.replace("List<Int>", "List<Boolean>"));
        build("println(inherited(5))", Some("incompatible compiled class"));
        publish(
            "relay",
            &relay.replace("Items = List<A>", "Items = List<Boolean>"),
        );
        build("println(inherited(5))", None);
    }
}
