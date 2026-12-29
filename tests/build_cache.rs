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
            args.push("--no-cache");
            assert_eq!(project.run(&args).0, Some(0));
            args.pop();
            assert!(incremental == fs::read(&path).unwrap(), "{target}");
        }
        project.write("left.kl", &module("left", "z"));
        let (status, _, log) = project.run(&args);
        assert_eq!(status, Some(1), "{target}: {log}");
        assert!(!log.contains("reuse linked layout"));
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
fn changing_a_public_signature_reuses_unrelated_units() {
    let project = Project::new("independent-api");
    project.write(
        "main.kl",
        "import left\nimport right\nprintln(a(42) + b(5))\n",
    );
    project.write(
        "right.kl",
        // A small arithmetic function is inlined into the entry and has
        // no standalone machine object to reuse.
        &format!(
            "module right\nexport def b(n: Int): Int = {{\nmutable x = n\n{}x\n}}\n",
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
