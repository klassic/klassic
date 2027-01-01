//! Language-level regression cases, compiled and run natively through
//! `klassic -e`. Each case pins the printed value of the program's final
//! expression, or the diagnostic it must be rejected with (the text after
//! the `<expression>` source name). The expected outputs were recorded from
//! the former tree-walking evaluator when it was retired, so these cases
//! also document that native behaviour matches what it used to do.

#![allow(clippy::needless_update)]

use std::path::{Path, PathBuf};
use std::process::{Command, Output};
use std::time::{SystemTime, UNIX_EPOCH};

fn klassic_bin() -> &'static str {
    env!("CARGO_BIN_EXE_klassic")
}

#[derive(Clone, Copy)]
enum Expect {
    /// The final expression prints exactly this.
    Value(&'static str),
    /// The build or the run fails with this diagnostic, `:line:col: message`.
    Error(&'static str),
}

#[derive(Clone, Copy)]
struct Case {
    source: &'static str,
    expect: Expect,
    deny_trust: bool,
}

impl Case {
    const DEFAULT: Case = Case {
        source: "",
        expect: Expect::Value(""),
        deny_trust: false,
    };
}

fn run_expression(source: &str, deny_trust: bool) -> Output {
    let mut command = Command::new(klassic_bin());
    if deny_trust {
        command.arg("--deny-trust");
    }
    command
        .arg("-e")
        .arg(source)
        .output()
        .expect("klassic should run")
}

fn mismatch(case: &Case, output: &Output) -> Option<String> {
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    let ok = match case.expect {
        Expect::Value(value) => output.status.success() && stdout.ends_with(&format!("{value}\n")),
        Expect::Error(message) => {
            // Without the lines of the source shown below each error.
            let said: Vec<&str> = stderr
                .lines()
                .filter(|line| {
                    let line = line.trim_start().trim_start_matches(char::is_numeric);
                    !line.trim_start().starts_with("| ")
                })
                .collect();
            let said = said.join("\n");
            !output.status.success()
                && said.strip_prefix("<expression>").unwrap_or(&said).trim() == message.trim()
        }
    };
    (!ok).then(|| {
        format!(
            "source:\n{}\nexpected: {}\nstatus: {:?}\nstdout: {stdout:?}\nstderr: {stderr:?}\n",
            case.source,
            match case.expect {
                Expect::Value(value) => format!("value {value:?}"),
                Expect::Error(message) => format!("error {message:?}"),
            },
            output.status.code(),
        )
    })
}

fn check(cases: &[Case]) {
    let failures = cases
        .iter()
        .filter_map(|case| mismatch(case, &run_expression(case.source, case.deny_trust)))
        .collect::<Vec<_>>();
    assert!(
        failures.is_empty(),
        "{} of {} cases differ:\n{}",
        failures.len(),
        cases.len(),
        failures.join("\n")
    );
}

/// The printed value of `source`'s final expression; panics on failure.
fn value_of(source: &str) -> String {
    let output = run_expression(source, false);
    assert!(
        output.status.success(),
        "{source}\nstderr: {}",
        String::from_utf8_lossy(&output.stderr)
    );
    let stdout = String::from_utf8_lossy(&output.stdout);
    stdout
        .trim_end_matches('\n')
        .rsplit('\n')
        .next()
        .unwrap_or("")
        .to_owned()
}

fn unique_temp_path(name: &str) -> PathBuf {
    let nanos = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("clock should be after epoch")
        .as_nanos();
    std::env::temp_dir().join(format!(
        "klassic-rust-{name}-{}-{nanos}",
        std::process::id()
    ))
}

fn path_string(path: &Path) -> String {
    path.to_string_lossy().replace('\\', "/")
}

#[test]
fn pragmatic_file_processing_spec_is_covered() {
    let csv = path_string(&unique_temp_path("data.csv"));
    let out = path_string(&unique_temp_path("out.txt"));
    let program = format!(
        r#"
        val csvContent = "Name,Age,City\nAlice,30,NYC\nBob,25,LA\nCarol,35,Chicago"
        FileOutput#write("{csv}", csvContent)

        val lines = FileInput#lines("{csv}")
        val data = tail(lines)
        val results = map(data)((row) => {{
          val fields = split(row, ",")
          val name = head(fields)
          val age = head(tail(fields))
          val city = head(tail(tail(fields)))
          toUpperCase(name) + " is " + age + " years old and lives in " + city
        }})

        FileOutput#writeLines("{out}", results)
        assert(FileOutput#exists("{out}"))

        FileOutput#delete("{csv}")
        FileOutput#delete("{out}")

        "Processing completed"
    "#
    );
    assert_eq!(value_of(&program), "Processing completed");
}

#[test]
fn file_input_specs_are_covered_more_directly() {
    let path = unique_temp_path("hello.txt");
    std::fs::write(&path, "Hello, World!").expect("temp input file should be writable");
    let path = path_string(&path);

    let open_all =
        format!("\"{path}\" FileInput#open {{(stream) =>\n  FileInput#readAll(stream)\n}}");
    assert_eq!(value_of(&open_all), "Hello, World!");
    let open_lines =
        format!("\"{path}\" FileInput#open {{(stream) =>\n  FileInput#readLines(stream)\n}}");
    assert_eq!(value_of(&open_lines), "[Hello, World!]");
    assert_eq!(
        value_of(&format!("FileInput#all(\"{path}\")")),
        "Hello, World!"
    );
    assert_eq!(
        value_of(&format!("FileInput#lines(\"{path}\")")),
        "[Hello, World!]"
    );
}

#[test]
fn file_output_specs_are_covered_more_directly() {
    let write_path = unique_temp_path("write.txt");
    let write_path_str = path_string(&write_path);
    value_of(&format!(
        r#"FileOutput#write("{write_path_str}", "Hello, World!")"#
    ));
    assert_eq!(
        std::fs::read_to_string(&write_path).unwrap(),
        "Hello, World!"
    );

    let append_path = unique_temp_path("append.txt");
    let append_path_str = path_string(&append_path);
    value_of(&format!(
        "FileOutput#write(\"{append_path_str}\", \"Line 1\")\nFileOutput#append(\"{append_path_str}\", \"\\nLine 2\")"
    ));
    assert_eq!(
        std::fs::read_to_string(&append_path).unwrap(),
        "Line 1\nLine 2"
    );

    let exists_path = unique_temp_path("exists.txt");
    let exists_path_str = path_string(&exists_path);
    let exists = format!(r#"FileOutput#exists("{exists_path_str}")"#);
    assert_eq!(value_of(&exists), "false");
    std::fs::write(&exists_path, "test").unwrap();
    assert_eq!(value_of(&exists), "true");

    let delete_path = unique_temp_path("delete.txt");
    std::fs::write(&delete_path, "test").unwrap();
    value_of(&format!(
        r#"FileOutput#delete("{}")"#,
        path_string(&delete_path)
    ));
    assert!(!delete_path.exists());

    let lines_path = unique_temp_path("lines.txt");
    value_of(&format!(
        "val lines = [\"Line 1\", \"Line 2\", \"Line 3\"]\nFileOutput#writeLines(\"{}\", lines)",
        path_string(&lines_path)
    ));
    assert_eq!(
        std::fs::read_to_string(&lines_path).unwrap().trim(),
        "Line 1\nLine 2\nLine 3"
    );

    let io_path_str = path_string(&unique_temp_path("io.txt"));
    assert_eq!(
        value_of(&format!(
            "FileOutput#write(\"{io_path_str}\", \"Test content\")\nval content = FileInput#all(\"{io_path_str}\")\nassert(content == \"Test content\")"
        )),
        "()"
    );
}

#[test]
fn dir_specs_are_covered_more_directly() {
    for source in ["Dir#current()", "Dir#home()", "Dir#temp()"] {
        assert!(!value_of(source).is_empty(), "{source}");
    }
    for source in ["CommandLine#args()", "args()"] {
        assert_eq!(value_of(source), "[]", "{source}");
    }

    let base = unique_temp_path("dir-base");
    let base_str = path_string(&base);
    assert_eq!(value_of(&format!(r#"Dir#exists("{base_str}")"#)), "false");
    value_of(&format!(r#"Dir#mkdir("{base_str}")"#));
    assert_eq!(
        value_of(&format!(r#"Dir#isDirectory("{base_str}")"#)),
        "true"
    );
    assert_eq!(value_of(&format!(r#"Dir#isFile("{base_str}")"#)), "false");

    let nested = base.join("child").join("grandchild");
    value_of(&format!(r#"Dir#mkdirs("{}")"#, path_string(&nested)));
    assert!(nested.exists());

    let list_dir = unique_temp_path("list-dir");
    std::fs::create_dir_all(&list_dir).unwrap();
    std::fs::write(list_dir.join("file1.txt"), "content1").unwrap();
    std::fs::write(list_dir.join("file2.txt"), "content2").unwrap();
    std::fs::create_dir_all(list_dir.join("subdir")).unwrap();
    let listed = value_of(&format!(r#"Dir#list("{}")"#, path_string(&list_dir)));
    for name in ["file1.txt", "file2.txt", "subdir"] {
        assert!(listed.contains(name), "{listed}");
    }

    let source = unique_temp_path("copy-source.txt");
    let target = unique_temp_path("copy-target.txt");
    std::fs::write(&source, "test content").unwrap();
    value_of(&format!(
        r#"Dir#copy("{}", "{}")"#,
        path_string(&source),
        path_string(&target)
    ));
    assert_eq!(std::fs::read_to_string(&target).unwrap(), "test content");

    let move_source = unique_temp_path("move-source.txt");
    let move_target = unique_temp_path("move-target.txt");
    std::fs::write(&move_source, "move content").unwrap();
    value_of(&format!(
        r#"Dir#move("{}", "{}")"#,
        path_string(&move_source),
        path_string(&move_target)
    ));
    assert!(!move_source.exists());
    assert_eq!(
        std::fs::read_to_string(&move_target).unwrap(),
        "move content"
    );
}

/// User modules are files next to the program: `import m` loads `m.kl`,
/// and `import user.util` loads `user/util.kl`.
#[test]
fn user_module_files_are_imported() {
    let dir = unique_temp_path("modules");
    std::fs::create_dir_all(dir.join("user")).unwrap();
    std::fs::write(
        dir.join("m.kl"),
        "module m\nexport def twice(x: Int): Int = x + x\n",
    )
    .unwrap();
    std::fs::write(
        dir.join("user").join("util.kl"),
        "module user.util\nexport def inc(x: Int): Int = x + 1\n",
    )
    .unwrap();
    for (program, expected) in [
        ("import m\nprintln(twice(21))\n", "42\n"),
        ("import user.util\nprintln(inc(41))\n", "42\n"),
    ] {
        let main = dir.join("main.kl");
        std::fs::write(&main, program).unwrap();
        let output = Command::new(klassic_bin())
            .arg(&main)
            .output()
            .expect("klassic should run");
        assert!(
            output.status.success(),
            "{program}\nstderr: {}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            expected,
            "{program}"
        );
    }
    let _ = std::fs::remove_dir_all(dir);
}

#[test]
fn user_module_members_are_callable_qualified() {
    let dir = unique_temp_path("modules-qualified");
    std::fs::create_dir_all(dir.join("user")).unwrap();
    std::fs::write(
        dir.join("user").join("util.kl"),
        "module user.util\nexport def inc(x: Int): Int = x + 1\n",
    )
    .unwrap();
    let main = dir.join("main.kl");
    std::fs::write(&main, "import user.util\nprintln(user.util#inc(41))\n").unwrap();
    let output = Command::new(klassic_bin())
        .arg(&main)
        .output()
        .expect("klassic should run");
    let _ = std::fs::remove_dir_all(dir);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    assert_eq!(String::from_utf8_lossy(&output.stdout), "42\n");
}

#[test]
fn everyday_list_methods_need_no_import() {
    check(&[
        Case {
            source: "[1 2 3].mkString(\"-\")",
            expect: Expect::Value("1-2-3"),
            ..Case::DEFAULT
        },
        Case {
            source: "[[1] [2 3]].flatten()",
            expect: Expect::Value("[1, 2, 3]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn bool_scrutinee_match_must_be_exhaustive() {
    check(&[
        Case {
            source: "def f(b: Boolean): Int = b match { case true => 1 }\nf(false)",
            expect: Expect::Error(":1:26: match on `Boolean` is not exhaustive: missing false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case false => 0 }\nf(true)",
            expect: Expect::Error(":1:26: match on `Boolean` is not exhaustive: missing true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case true if b => 1; case false => 0 }\nf(true)",
            expect: Expect::Error(":1:26: match on `Boolean` is not exhaustive: missing true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case true => 1; case false => 0 }\nf(true)",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case false => 0; case true => 1 }\nf(true)",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case true => 1; case _ => 0 }\nf(false)",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(b: Boolean): Int = b match { case x => 99 }\nf(true)",
            expect: Expect::Value("99"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn binary_expression_specs_are_covered() {
    check(&[
        Case {
            source: "1 & 0",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 & 1",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 | 0",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "0 | 0",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 ^ 0",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 ^ 1",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
        Case {
            source: "0 ^ 0",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn comment_specs_are_covered() {
    check(&[
        Case {
            source: "//line comment\n1",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 +\n//line comment\n2",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "1\n//line comment\n+ 2",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 + /* block comment */\n1",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "/*/**/*/\n1",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "1 /* nested\n     /* comment */\n   here */ + 2",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn constrained_binding_indirect_reference_carries_constraint() {
    check(&[
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"n:\" + x }\ndef display<Show 'a>(x: 'a): String = show(x)\nval f: (Boolean) => String = display\nf(true)",
            expect: Expect::Error(":4:30: missing instance for Show<Boolean>"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"n:\" + x }\ndef display<Show 'a>(x: 'a): String = show(x)\nval f: (Int) => String = display\nf(5)",
            expect: Expect::Value("n:5"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"i\" + x }\ndef display<Show 'a>(x: 'a): String = show(x)\nval g = display\ng(5)",
            expect: Expect::Value("i5"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn the_most_specific_instance_is_meant() {
    let general = "instance S<List<'a>> where { def show(x: List<'a>): String = \"list\" }\n";
    let special = "instance S<List<Int>> where { def show(x: List<Int>): String = \"ints\" }\n";
    let class = "typeclass S<a> where { show: (a) => String }\n";
    let uses = "def f(x: 'a): String where S<List<'a>> = show([x])\n\
                show([1]) + show([\"a\"]) + f(1) + f(\"a\")";
    for (first, second) in [(general, special), (special, general)] {
        let source = format!("{class}{first}{second}{uses}");
        assert_eq!(value_of(&source), "intslistintslist");
    }
    check(&[
        // Neither of the two goes before the other.
        Case {
            source: "typeclass S<a> where { show: (a) => String }\n\
                     instance S<(Int, 'a)> where { def show(x: (Int, 'a)): String = \"l\" }\n\
                     instance S<('a, Int)> where { def show(x: ('a, Int)): String = \"r\" }\n\
                     show((1, 2))",
            expect: Expect::Error(
                ":4:1: ambiguous instances of S: S<('a, Int)>, S<(Int, 'a)>. No single instance is more specific than all the others",
            ),
            ..Case::DEFAULT
        },
        // The method is called for lists of anything.
        Case {
            source: "typeclass S<a> where { twice: (a) => a }\n\
                     instance S<List<'a>> where { def twice(x: List<'a>): List<'a> = [1] }\n\
                     twice([\"a\"])",
            expect: Expect::Error(
                ":2:30: the body of `twice` needs `'a` to be `Int`, \
                 which its signature does not say",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def f<a>(x: a): a = 1\nf(2)",
            expect: Expect::Error(
                ":1:1: the body of `f` needs `a` to be `Int`, which its signature does not say",
            ),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn types_can_be_used_above_their_declaration() {
    check(&[
        Case {
            source: "def f(p: P): Int = p.x + 1\n\
                     def g(e: E): Int = e match { case A(n) => n; case B => 0 }\n\
                     val sum = f(P { x = 1 }) + g(A(3))\n\
                     record P { x: Int }\n\
                     enum E { case A(n: Int); case B }\n\
                     sum",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        // `b` is a type parameter in `f` only.
        Case {
            source: "def f<b>(x: b): b = x\nrecord R { x: b }\nf(1)",
            expect: Expect::Error(
                ":2:15: unknown type `b`; a type parameter is declared behind the name, `<b>`",
            ),
            ..Case::DEFAULT
        },
    ]);
}

/// Functions that call each other are used by their signature before their
/// body has been checked, so it has to say all the body needs.
#[test]
fn functions_that_call_each_other_keep_to_their_signatures() {
    check(&[
        Case {
            source: "def f<a>(x: a, n: Int): a = if(n == 0) x else g(x, n)\n\
                     def g<a>(x: a, n: Int): a = f(x, n - 1)\n\
                     f(\"a\", 3) + f(1, 2)",
            expect: Expect::Value("a1"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f<a, b>(x: a, y: b, n: Int): a = if(n == 0) g(x, y, 1) else x\n\
                     def g<a, b>(x: a, y: b, n: Int): a = if(n == 5) y else f(x, y, n - 1)\n\
                     f(\"a\", 1, 0)",
            expect: Expect::Error(
                ":2:1: the body of `g` needs `a` and `b` to be the same type, \
                 which its signature does not say",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<a> where { show: (a) => String }\n\
                     def f<a>(x: a, n: Int): String = if(n == 0) show(x) else g(x, n)\n\
                     def g<a>(x: a, n: Int): String = f(x, n - 1)\n\
                     f(1, 2)",
            expect: Expect::Error(
                ":2:1: the body of `f` needs `Show<a>`, which its `using` clause does not say",
            ),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn closures_keep_the_innermost_binding_of_a_captured_name() {
    check(&[Case {
        source: "val n = 3\nval captures = { val n = 100\n  (x) => x + n }\ncaptures(n)",
        expect: Expect::Value("103"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn exhaustiveness_checks_refutable_payload_subpatterns() {
    check(&[
        Case {
            source: "enum Step { case St(a: Int) }\nenum R<e> { case Good(s: Step); case Bad(m: e) }\ndef f(r: R<String>): Int = r match { case Good(St(a)) => a; case Bad(m) => 0 }\nf(Good(St(9)))",
            expect: Expect::Value("9"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum W { case Wrap(n: Int); case End }\ndef f(w: W): Int = w match { case Wrap(1) => 11; case End => 99 }\nf(Wrap(42))",
            expect: Expect::Error(":2:20: match on `W` is not exhaustive: missing Wrap(_)"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum Box { case Full(c: Box); case Empty }\ndef f(b: Box): Int = b match { case Full(Full(x)) => 1; case Empty => 2 }\nf(Full(Empty))",
            expect: Expect::Error(":2:22: match on `Box` is not exhaustive: missing Full(Empty)"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum O<a> { case Some(v: a); case None }\ndef f(o: O<O<Int>>): Int = o match { case Some(Some(v)) => v; case Some(None) => 0; case None => -1 }\nf(Some(Some(7)))",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum W { case Wrap(n: Int); case End }\ndef f(w: W): Int = w match { case Wrap(1) => 11; case Wrap(x) => x; case End => 99 }\nf(Wrap(42))",
            expect: Expect::Value("42"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum B { case Wrap(b: Boolean) }\ndef f(x: B): Int = x match { case Wrap(true) => 1; case Wrap(false) => 0 }\nf(Wrap(true))",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn embedded_macro_peg_block_spec_is_supported() {
    check(&[Case {
        source: "rule {\n  S = \"a\";\n}\n1",
        expect: Expect::Value("1"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn dynamic_escape_hatch_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "val s: * = (100 :> *)\ns",
            expect: Expect::Value("100"),
            ..Case::DEFAULT
        },
        Case {
            source: "\"x + y = #{(10 + 20) :> *}\"",
            expect: Expect::Value("x + y = 30"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn expression_specs_are_covered() {
    check(&[
        Case {
            source: "mutable a=1\na += 1\na",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "mutable i = 10\nwhile(i >= 0) {\n  i = i - 1\n}\ni",
            expect: Expect::Value("-1"),
            ..Case::DEFAULT
        },
        Case {
            source: "val add = (x, y) => x + y\nadd(3, 3)",
            expect: Expect::Value("6"),
            ..Case::DEFAULT
        },
        Case {
            source: "val i = -1\ni < 0 || i > 10",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "mutable sum = 0\nforeach(a in [1, 2, 3, 4, 5]) {\n  sum += a\n}\nsum",
            expect: Expect::Value("15"),
            ..Case::DEFAULT
        },
        Case {
            source: "if(false) 1.0 else 2.0",
            expect: Expect::Value("2.0"),
            ..Case::DEFAULT
        },
        Case {
            source: "val x = 2\nx < 2 then \"A\" else \"B\"",
            expect: Expect::Value("B"),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(x, y) = x + y\nadd(2, 3)",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def fact(n) = if(n < 2) 1 else (n * fact(n - 1))\nfact(4)",
            expect: Expect::Value("24"),
            ..Case::DEFAULT
        },
        Case {
            source: "def none() = 24 cleanup \"none\"\nnone()",
            expect: Expect::Value("24"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn free_map_and_set_builtins_are_element_typed() {
    check(&[
        Case {
            source: "val vs: List<Int> = Map#values(%[\"a\": 1 \"b\": 2])\nfoldLeft(vs)(0)((acc, v) => acc + v)",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "val ks: List<Int> = Map#keys(%[\"a\": 1 \"b\": 2])\nks",
            expect: Expect::Error(":1:21: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "Set#union(%(1 2 3), %(\"a\" \"b\"))",
            expect: Expect::Error(":1:21: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "val s: Set<Int> = Set#union(%(1 2), %(2 3))\nSet#toList(s).size()",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn function_specs_are_covered() {
    check(&[
        Case {
            source: "ceil(2.5)",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "int(-1.5)",
            expect: Expect::Value("-1"),
            ..Case::DEFAULT
        },
        Case {
            source: "double(3)",
            expect: Expect::Value("3.0"),
            ..Case::DEFAULT
        },
        Case {
            source: "floor(2.5)",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "abs(-1.5)",
            expect: Expect::Value("1.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "substring(\"FOO\", 1, 3)",
            expect: Expect::Value("OO"),
            ..Case::DEFAULT
        },
        Case {
            source: "at(\"FOO\", 1)",
            expect: Expect::Value("O"),
            ..Case::DEFAULT
        },
        Case {
            source: "matches(\"FOO\", \"FO\")",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "sqrt(4.0)",
            expect: Expect::Value("2.0"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn higher_kinded_typeclass_specs_are_covered() {
    check(&[Case {
        source: "\n        typeclass Functor<'f: * => *> where {\n          map: (('a) => 'b, 'f<'a>) => 'f<'b>\n        }\n\n        instance Functor<List> where {\n          def map(f: ('a) => 'b, xs: List<'a>): List<'b> = {\n            xs.map(f)\n          }\n        }\n\n        val numbers = [1, 2, 3]\n        map((x) => x * 2, numbers)\n    ",
        expect: Expect::Value("[2, 4, 6]"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn higher_kinded_typeclass_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "\n        typeclass Functor<'f: * => *> where {\n          map: (('a) => 'b, 'f<'a>) => 'f<'b>\n        }\n\n        typeclass Monad<'m: * => *> where {\n          bind: ('m<'a>, ('a) => 'm<'b>) => 'm<'b>;\n          unit: ('a) => 'm<'a>\n        }\n\n        1\n    ",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Functor<'f: * => *> where {\n          map: (('a) => 'b, 'f<'a>) => 'f<'b>\n        }\n\n        instance Functor<List> where {\n          def map(f: ('a) => 'b, xs: List<'a>): List<'b> = {\n            xs.map(f)\n          }\n        }\n\n        2\n    ",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Functor<'f: * => *> where {\n          map: (('a) => 'b, 'f<'a>) => 'f<'b>\n        }\n\n        instance Functor<List> where {\n          def map(f: ('a) => 'b, xs: List<'a>): List<'b> = {\n            xs.map(f)\n          }\n        }\n\n        val numbers = [1, 2, 3]\n        map((x) => x * 2, numbers)\n    ",
            expect: Expect::Value("[2, 4, 6]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn instance_method_body_is_checked_against_its_return_type() {
    check(&[
        Case {
            source: "typeclass Compute<'a> where { compute: ('a) => Int }\ninstance Compute<Boolean> where { def compute(x: Boolean): Int = \"not an int\" }\ncompute(true)",
            expect: Expect::Error(":2:66: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"i\" + x }\ninstance Show<String> where { def show(x: String): String = x }\nrecord Person { name: String; age: Int }\ninstance Show<Person> where { def show(p: Person): String = show(p.name) + \"/\" + show(p.age) }\nshow(Person { name = \"a\"; age = 7 })",
            expect: Expect::Value("a/i7"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn instance_method_signature_is_checked_against_the_class() {
    check(&[
        Case {
            source: "typeclass Compute<'a> where { compute: ('a) => Int }\ninstance Compute<String> where { def compute(x: Int): Int = x - 1 }\ncompute(\"hello\")",
            expect: Expect::Error(":2:34: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Eq<'a> where { equals: ('a, 'a) => Boolean }\ninstance Eq<Int> where { def equals(x: Int, y: String): Boolean = true }\nequals(1, 2)",
            expect: Expect::Error(":2:26: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"i\" }\ninstance Show<List<'a>> where Show<'a> { def show(xs: List<'a>): String = \"L\" }\nshow([1 2 3])",
            expect: Expect::Value("L"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn integer_ordering_preserves_adjacent_values_across_float_precision_boundaries() {
    check(&[
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(9223372036854775807, 9223372036854775806)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(9223372036854775807, 9223372036854775806)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(9223372036854775807, 9223372036854775806)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(9223372036854775807, 9223372036854775806)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(-9223372036854775808, -9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(-9223372036854775808, -9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(-9223372036854775808, -9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(-9223372036854775808, -9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(9007199254740993, 9007199254740992)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(9007199254740993, 9007199254740992)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(9007199254740993, 9007199254740992)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(9007199254740993, 9007199254740992)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(-9007199254740993, -9007199254740992)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(-9007199254740993, -9007199254740992)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(-9007199254740993, -9007199254740992)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(-9007199254740993, -9007199254740992)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(-9223372036854775808, 9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(-9223372036854775808, 9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(-9223372036854775808, 9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(-9223372036854775808, 9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(9223372036854775807, 9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(9223372036854775807, 9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(9223372036854775807, 9223372036854775807)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(9223372036854775807, 9223372036854775807)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a < b\norder(-9223372036854775808, -9223372036854775808)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a <= b\norder(-9223372036854775808, -9223372036854775808)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a > b\norder(-9223372036854775808, -9223372036854775808)",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "def order(a: Long, b: Long): Bool = a >= b\norder(-9223372036854775808, -9223372036854775808)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "9007199254740993 > 9007199254740992.0",
            expect: Expect::Error(
                ":1:1: integer literal 9007199254740993 is out of range for Int; write `9007199254740993L` for a Long",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "9007199254740993L > 9007199254740992.0",
            expect: Expect::Error(
                ":1:1: type mismatch: expected Long, found Double; `long(x)` converts",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "16777217 > 16777216.0",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "16777217 > 16777216.0F",
            expect: Expect::Error(":1:1: Float cannot represent 16777217 exactly"),
            ..Case::DEFAULT
        },
        Case {
            source: "16777217.0F < 16777217.0",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "double(16777217.0F) < 16777217.0",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn later_user_enum_shadows_an_earlier_user_enum_with_the_same_variant_names() {
    check(&[
        Case {
            source: "enum First<a> { case Some(v: a); case None }\nenum Second<a> { case Some(v: a); case None }\ndef check(o) = o match { case None => 0; case Some(v) => 1 }\ncheck(None)",
            expect: Expect::Value("0"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum First<a> { case Some(v: a); case None }\nenum Second<a> { case Some(v: a); case None }\ndef check(o) = o match { case None => 0; case Some(v) => 1 }\ncheck(Some(9))",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn list_function_specs_are_covered() {
    check(&[
        Case {
            source: "3 #cons (2 #cons (1 #cons []))",
            expect: Expect::Value("[3, 2, 1]"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1 2 3] map =>e + 1",
            expect: Expect::Value("[2, 3, 4]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn list_function_specs_are_covered_more_fully() {
    check(&[
        Case {
            source: "head([3 2 1])",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "tail([3 2 1])",
            expect: Expect::Value("[2, 1]"),
            ..Case::DEFAULT
        },
        Case {
            source: "cons(3)([2, 1])",
            expect: Expect::Value("[3, 2, 1]"),
            ..Case::DEFAULT
        },
        Case {
            source: "size([3 2 1])",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "isEmpty([3 2 1])",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "map([1 2 3])((x) => x + 1)",
            expect: Expect::Value("[2, 3, 4]"),
            ..Case::DEFAULT
        },
        Case {
            source: "contains([1 2 3])(2)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "val xs = [\"a\", \"b\"]\nxs.contains(\"c\")",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
        Case {
            source: "[] map x => x + 1",
            expect: Expect::Value("[]"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1 2 3 4] reduce 0 => r + e",
            expect: Expect::Value("10"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn literal_specs_are_covered() {
    check(&[
        Case {
            source: "\"\\r\\n\"",
            expect: Expect::Value("\r\n"),
            ..Case::DEFAULT
        },
        Case {
            source: "2",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "2L",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "2.5F",
            expect: Expect::Value("2.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "2.5",
            expect: Expect::Value("2.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "true",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "()",
            expect: Expect::Value("()"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1 2\n 3 4]",
            expect: Expect::Value("[1, 2, 3, 4]"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"a\":\"b\" \"c\":\"d\"]",
            expect: Expect::Value("%[a: b, c: d]"),
            ..Case::DEFAULT
        },
        Case {
            source: "%(1 2\n 3)",
            expect: Expect::Value("%(1, 2, 3)"),
            ..Case::DEFAULT
        },
        Case {
            source: "val x = 2\n\"value=#{x}\"",
            expect: Expect::Value("value=2"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn map_specs_are_covered() {
    check(&[
        Case {
            source: "%[\"name\": \"Kota Mizushima\" \"age\": \"33\"] Map#containsKey \"name\"",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"name\": \"Kota Mizushima\" \"age\": \"33\"] Map#containsValue \"33\"",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"name\": \"Kota Mizushima\" \"age\": \"33\"] Map#get \"age\"",
            expect: Expect::Value("33"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"name\": \"Kota Mizushima\" \"age\": \"33\"] Map#get \"hoge\"",
            expect: Expect::Value("null"),
            ..Case::DEFAULT
        },
        Case {
            source: "Map#isEmpty(%[])",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "Map#isEmpty(%[\"x\": 1 \"y\": 2])",
            expect: Expect::Value("false"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn module_import_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "module foo.bar\n1 + 1",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "module foo.bar;\n1 + 1",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "import Map\nsize(%[\"A\": 1, \"B\": 2])",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "import Set\ncontains(%(1, 2, 3))(2)",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "import Map as M\nimport Map.{size}\nsize(%[\"A\": 1])",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "import Map as M\nM#size(%[\"A\": 1])",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn match_resolves_constructors_against_the_scrutinee_enum() {
    check(&[
        Case {
            source: "enum Outcome<a, b> { case Ok(value: a); case Err(msg: b) }\ndef unwrap(r: Outcome<Int, String>): Int = r match { case Ok(v) => v; case Err(e) => 0 }\nunwrap(Ok(42))",
            expect: Expect::Value("42"),
            ..Case::DEFAULT
        },
        Case {
            source: "enum Maybe<a> { case Some(v: a); case None }\ndef f(m: Maybe<Int>): Int = m match { case Some(v) => v; case None => 0 }\nf(Some(7))",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn placeholder_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "val xs = [1 2 3]\nmap(xs)(_ + 1)",
            expect: Expect::Value("[2, 3, 4]"),
            ..Case::DEFAULT
        },
        Case {
            source: "val add = _ + _\nfoldLeft([1 2 3])(0)(add)",
            expect: Expect::Value("6"),
            ..Case::DEFAULT
        },
        Case {
            source: "foldLeft([1 2 3])(0)(_ + _)",
            expect: Expect::Value("6"),
            ..Case::DEFAULT
        },
        Case {
            source: "map([1 2 3])(- _)",
            expect: Expect::Value("[-1, -2, -3]"),
            ..Case::DEFAULT
        },
        Case {
            source: "map([1 2 3])(+ _)",
            expect: Expect::Value("[1, 2, 3]"),
            ..Case::DEFAULT
        },
        Case {
            source: "val id = _\nmap([1])(id)",
            expect: Expect::Value("[1]"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(x) = _\nmap([1])(f(1))",
            expect: Expect::Value("[1]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn record_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "record Person {\n  name: *\n  age: Int\n}\nPerson { name = \"Hoge\"; age = 7 }",
            expect: Expect::Value("Person { name = Hoge; age = 7 }"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Tuple<'a, 'b> {\n  _1: 'a\n  _2: 'b\n}\nval t = Tuple { _1 = 1; _2 = 2 }\nt._1",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Person {\n  name: *\n  age: Int\n}\nval p = Person { name = \"Hoge\"; age = 1.0 }",
            expect: Expect::Error(
                ":5:39: type mismatch: expected Int, found Double; `int(x)` converts",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "record Tuple<'a, 'b> {\n  _1: 'a\n  _2: 'b\n}\nval t = Tuple { _1 = 1; _2 = 2 }\nval k: Double = t._1",
            expect: Expect::Error(
                ":6:17: type mismatch: expected Double, found Int; `double(x)` converts",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "record Point {\n  x: Int\n  y: Int\n}\ndef sum(p: Point): Int = p.x + p.y\nsum(Point { x = 3; y = 4 })",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Point {\n  x: Int\n  y: Int\n}\nval q: Point = Point { x = 1; y = 2 }\nq.y",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Point {\n  x: Int\n  y: Int\n}\ndef mk(a: Int): Point = Point { x = a; y = a + 1 }\nmk(5).y",
            expect: Expect::Value("6"),
            ..Case::DEFAULT
        },
        Case {
            source: "def name_of(o: { name: String }): String = o.name\nname_of(record { name: \"Klassic\"; age: 7 })",
            expect: Expect::Value("Klassic"),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(r: { a: Int; b: Int }): Int = r.a + r.b\nadd(record { a: 1; b: 2; c: 3; d: 4 })",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "def need_x(r: { x: Int }): Int = r.x\nneed_x(record { y: 2 })",
            expect: Expect::Error(":2:8: field `x` is not available on this record"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Box<a> {\n  v: a\n}\nval b = Box { v = 5 }\nb.v",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Pair<a, b> {\n  fst: a\n  snd: b\n}\nval p = Pair { fst = 1; snd = \"two\" }\np.snd",
            expect: Expect::Value("two"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn each_match_pattern_binds_a_name_once() {
    check(&[
        Case {
            source: "(1, 2) match { case (x, x) => x }",
            expect: Expect::Error(":1:25: `x` is bound twice"),
            ..Case::DEFAULT
        },
        Case {
            source: "val (x, x) = (1, 2)",
            expect: Expect::Error(":1:9: `x` is bound twice"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1, 2, 3] match { case [_, _, ..._] => 7; case _ => 0 }",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
        Case {
            source: "(3, 0) match { case (0, x) | (x, 0) => x; case (x, _) => x + 1 }",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "Some((2, 3)) match { case Some((1 | 2, x)) => x; case _ => 0 }",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn choices_inside_patterns_and_open_operators_are_checked() {
    check(&[
        Case {
            source: "def f(x: Option<Int>): Int = x match { case Some(1 | a) => 1; case None => 2 }\nf(None)",
            expect: Expect::Error(
                ":1:54: `a` has to be bound in each of these patterns; or use `_`",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "val (a | b, c) = (1, 2)\na",
            expect: Expect::Error(
                ":1:5: only names, and tuples and records of names, can stand here; use `match`",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "record P { x: Int }\nextension (this: P) { def minus(o: P): P = o }\ndef diff(a, b) = a - b\ndiff(true, false)",
            expect: Expect::Error(":4:1: missing instance for Num<Boolean>"),
            ..Case::DEFAULT
        },
        Case {
            source: "record P { x: Int }\nextension (this: P) { def plus(o: Int): P = this }\ndef add(a, b) = a + b\nadd(P { x = 1 }, P { x = 2 })",
            expect: Expect::Error(":4:1: type mismatch: expected Int, found P"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn match_guards_do_not_reopen_values_and_complete_matches_cannot_continue() {
    for (source, location, reason) in [
        (
            "true match {\ncase true => 1\ncase true if false => 2\ncase false => 3\n}",
            "3:6",
            "`true` is already matched by a preceding arm",
        ),
        (
            "Some(2) match {\ncase Some(x) => x\ncase Some(2) if true => 3\ncase None => 0\n}",
            "3:6",
            "`Some` is already matched by a preceding arm",
        ),
        (
            "Some((1, 2)) match {\ncase Some((1, _)) => 1\ncase Some((1, 2)) if true => 2\ncase _ => 0\n}",
            "3:6",
            "a preceding pattern already matches these values",
        ),
        (
            "1 match {\ncase 1 => 1\ncase 1 if true => 2\ncase _ => 0\n}",
            "3:6",
            "`1` is already matched by a preceding arm",
        ),
        (
            "true match {\ncase true => 1\ncase false => 2\ncase _ => 3\n}",
            "4:6",
            "preceding patterns already match every value",
        ),
        (
            "enum Color { case Red; case Blue }\nRed match {\ncase Red | Blue => 1\ncase other => 2\n}",
            "4:6",
            "preceding patterns already match every value",
        ),
        (
            "Some(true) match {\ncase Some(true) => 1\ncase None => 2\ncase Some(false) => 3\n\
             case _ if true => 4\ncase _ => 5\n}",
            "5:6",
            "preceding patterns already match every value",
        ),
        (
            "def f(b: Boolean?) = b match {\ncase true => 1\ncase false => 2\ncase null => 3\ncase _ => 4\n}",
            "5:6",
            "preceding patterns already match every value",
        ),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "{source}");
        assert_eq!(
            stderr.lines().next().unwrap_or_default(),
            format!("<expression>:{location}: unreachable match arm: {reason}"),
            "{source}"
        );
    }
    for source in [
        "true match { case true if false => 1; case false => 2; case _ => 3 }",
        "def f(b: Boolean?) = b match { case true | false => 1; case _ => 3 }; f(null)",
        "Some(3) match { case Some(1 | 2) => 1; case Some(x) if x > 2 => x; case _ => 0 }",
        "Some(false) match { case Some(true) => 1; case None => 2; case _ => 3 }",
        "Some(3) match { case Some(x) if x < 2 => x; case Some(x) => x; case None => 0 }",
        "Some((3, 1)) match { case Some((1, _)) => 1; case Some((x, 1)) if x > 2 => x; case _ => 0 }",
    ] {
        assert_eq!(value_of(source), "3", "{source}");
    }
}

#[test]
fn repeated_literal_match_arm_is_unreachable() {
    check(&[
        Case {
            source: "def f(b: Boolean): Int = b match { case true => 1; case true => 2; case false => 0 }\nf(true)",
            expect: Expect::Error(
                ":1:57: unreachable match arm: `true` is already matched by a preceding arm",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(n: Int): Int = n match { case 1 => 10; case 1 => 20; case _ => 0 }\nf(1)",
            expect: Expect::Error(
                ":1:51: unreachable match arm: `1` is already matched by a preceding arm",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(s: String): Int = s match { case \"a\" => 1; case \"a\" => 2; case _ => 0 }\nf(\"a\")",
            expect: Expect::Error(
                ":1:55: unreachable match arm: `\"a\"` is already matched by a preceding arm",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(n: Int): Int = n match { case 1 => 10; case 2 => 20; case _ => 0 }\nf(2)",
            expect: Expect::Value("20"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(n: Int): Int = n match { case 1 if false => 10; case 1 => 20; case _ => 0 }\nf(1)",
            expect: Expect::Value("20"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn runtime_error_helper_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "assert(2 == 1 + 1)",
            expect: Expect::Value("()"),
            ..Case::DEFAULT
        },
        Case {
            source: "assertResult(\"A\")(\"A\")",
            expect: Expect::Value("()"),
            ..Case::DEFAULT
        },
        Case {
            source: "def fact(n) = if(n < 2) ToDo() else n * fact(n - 1)\nfact(0)",
            expect: Expect::Error(":1:25: fact: not implemented yet\n  at <expression>:2:1"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn space_separated_list_accepts_record_constructors() {
    check(&[
        Case {
            source: "record P { x: Int; y: Int }\n[P { x = 1; y = 2 } P { x = 3; y = 4 }].size()",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "record P { x: Int; y: Int }\nval xs = [P { x = 1; y = 2 } P { x = 3; y = 4 }]\nhead(xs).x + head(xs).y",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "record Q { v: Int }\n[Q { v = 1 } Q { v = 2 } Q { v = 3 }].size()",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(a: Int, b: Int): Int = a + b\n3 #add 4",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(a: Int, b: Int): Int = a + b\n3 #add(4)",
            expect: Expect::Value("7"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn string_utils_specs_are_covered() {
    check(&[
        Case {
            source: "join([\"hello\", \"world\"], \", \")",
            expect: Expect::Value("hello, world"),
            ..Case::DEFAULT
        },
        Case {
            source: "replaceAll(\"123-456-789\", \"[0-9]\", \"X\")",
            expect: Expect::Value("XXX-XXX-XXX"),
            ..Case::DEFAULT
        },
        Case {
            source: "reverse(\"hello\")",
            expect: Expect::Value("olleh"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn string_utils_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "split(\"hello,world,test\", \",\")",
            expect: Expect::Value("[hello, world, test]"),
            ..Case::DEFAULT
        },
        Case {
            source: "split(\"a b c\", \" \")",
            expect: Expect::Value("[a, b, c]"),
            ..Case::DEFAULT
        },
        Case {
            source: "join([\"a\", \"b\", \"c\"], \"-\")",
            expect: Expect::Value("a-b-c"),
            ..Case::DEFAULT
        },
        Case {
            source: "trimLeft(\"  hello  \")",
            expect: Expect::Value("hello  "),
            ..Case::DEFAULT
        },
        Case {
            source: "replace(\"hello world\", \"world\", \"klassic\")",
            expect: Expect::Value("hello klassic"),
            ..Case::DEFAULT
        },
        Case {
            source: "toUpperCase(\"hello\")",
            expect: Expect::Value("HELLO"),
            ..Case::DEFAULT
        },
        Case {
            source: "startsWith(\"hello world\", \"hello\")",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
        Case {
            source: "indexOf(\"hello world\", \"world\")",
            expect: Expect::Value("6"),
            ..Case::DEFAULT
        },
        Case {
            source: "repeat(\"ab\", 3)",
            expect: Expect::Value("ababab"),
            ..Case::DEFAULT
        },
        Case {
            source: "val text = \"  Hello, World!  \"\nval words = split(trim(text), \", \")\nval upper = map(words)((w) => toUpperCase(w))\njoin(upper, \" - \")",
            expect: Expect::Value("HELLO - WORLD!"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn tostring_method_works_on_collections() {
    check(&[
        Case {
            source: "[1 2 3].toString()",
            expect: Expect::Value("[1, 2, 3]"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"a\":1 \"b\":2].toString()",
            expect: Expect::Value("%[a: 1, b: 2]"),
            ..Case::DEFAULT
        },
        Case {
            source: "%(1 2 3).toString()",
            expect: Expect::Value("%(1, 2, 3)"),
            ..Case::DEFAULT
        },
        Case {
            source: "def render(xs: List<Int>): String = xs.toString()\nrender([5 6 7])",
            expect: Expect::Value("[5, 6, 7]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn tostring_method_works_on_every_numeric_type() {
    check(&[
        Case {
            source: "5L.toString()",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "2.5F.toString()",
            expect: Expect::Value("2.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "42.toString()",
            expect: Expect::Value("42"),
            ..Case::DEFAULT
        },
        Case {
            source: "3.5.toString()",
            expect: Expect::Value("3.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def render(n: Long): String = n.toString()\nrender(42L)",
            expect: Expect::Value("42"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn trust_flag_specs_are_covered_more_directly() {
    check(&[Case {
        source: "trust theorem foo(): { true } = assert(true)",
        expect: Expect::Error(":1:1: trusted proof 'foo' is not allowed (level 1)"),
        deny_trust: true,
        ..Case::DEFAULT
    }]);
}

#[test]
fn two_constraints_on_same_class_use_distinct_type_variables() {
    check(&[
        Case {
            source: "\n        typeclass Show<'a> where { show: ('a) => String }\n        instance Show<Int> where { def show(x: Int): String = \"i\" }\n        instance Show<String> where { def show(x: String): String = \"s\" }\n        def pair<Show 'a, Show 'b>(x: 'a, y: 'b): String = show(x) + show(y)\n        pair(1, \"two\")\n    ",
            expect: Expect::Value("is"),
            ..Case::DEFAULT
        },
        Case {
            source: "typeclass Show<'a> where { show: ('a) => String }\ninstance Show<Int> where { def show(x: Int): String = \"i\" }\ndef pair<Show 'a, Show 'b>(x: 'a, y: 'b): String = show(x) + show(y)\npair(1, true)",
            expect: Expect::Error(":4:1: missing instance for Show<Boolean>"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn typechecker_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "val a=1\na",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "mutable a=1\na = a + 1\na",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "mutable s=\"FOO\"\ns=s+s\ns",
            expect: Expect::Value("FOOFOO"),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(x: Int, y: Int): Int = x + y\nval f: (Int, Int) => Int = add\nf(2, 3)",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "mutable a = 1\na = 2\nforeach(b in [1, 2, 3]) {\n  (b :> Int) + 3\n}",
            expect: Expect::Value("()"),
            ..Case::DEFAULT
        },
        Case {
            source: "val a = 1\nval b = 2L\na + b",
            expect: Expect::Error(
                ":3:1: type mismatch: expected Int, found Long; `int(x)` converts",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "val a = 1\nval b: Long = a\nb",
            expect: Expect::Error(
                ":2:15: type mismatch: expected Long, found Int; `long(x)` converts",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "val a = 1\nforeach(a in [1, 2, 3]) {\n  b + 3\n}",
            expect: Expect::Error(":3:3: undefined variable `b`"),
            ..Case::DEFAULT
        },
        Case {
            source: "val a = 1\na = 2\na",
            expect: Expect::Error(":2:1: cannot assign to immutable binding `a`"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(x, y) = x + y\nf(10)",
            expect: Expect::Error(
                ":2:1: `f` expects 2 arguments but got 1 -- it is `f(x, y)`, a ('a, 'a) => 'a",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def add(x, y) = x + y\nadd(10)(20)",
            expect: Expect::Error(
                ":2:1: `add` expects 2 arguments but got 1; \
                 they go into one pair of parentheses: `add(a, b)`",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "[1 2 3].foldLeft(0)((sum, x) => sum + x)",
            expect: Expect::Error(
                ":1:1: method `foldLeft` expects 2 arguments but got 1; \
                 they go into one pair of parentheses: `foldLeft(a, b)`",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def id<a>(x: a): a = x\nid(5)",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def id<a>(x: a): a = x\nid(id(5))",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def const<a, b>(x: a, y: b): a = x\nconst(1, \"ignored\")",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(x: Int): Int = x\nf(1, 2)",
            expect: Expect::Error(
                ":2:1: `f` expects 1 argument but got 2 -- it is `f(x: Int)`, a (Int) => Int",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def g(x, y) = x + y\ng(1)",
            expect: Expect::Error(
                ":2:1: `g` expects 2 arguments but got 1 -- it is `g(x, y)`, a ('a, 'a) => 'a",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def hof(f: ('a) => 'b, x: 'a): 'b = f(x)\nhof((lst) => lst.size(), [1, 2, 3])",
            expect: Expect::Value("3"),
            ..Case::DEFAULT
        },
        Case {
            source: "map([1 2 3], (x) => x + 1)",
            expect: Expect::Value("[2, 3, 4]"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn typeclass_simple_specs_are_covered() {
    check(&[Case {
        source: "\n        typeclass Printable<'a> where {\n          print: ('a) => String\n        }\n\n        instance Printable<Int> where {\n          def print(x: Int): String = \"Int=\" + x\n        }\n\n        instance Printable<Boolean> where {\n          def print(x: Boolean): String = if(x) \"YES\" else \"NO\"\n        }\n\n        val s1 = print(42)\n        val s2 = print(true)\n        val s3 = print(false)\n\n        s1 + \", \" + s2 + \", \" + s3\n    ",
        expect: Expect::Value("Int=42, YES, NO"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn typeclass_bare_type_param_specs_are_covered() {
    check(&[Case {
        source: "\n        typeclass Show<a> where {\n          show: (a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"I\" + x\n        }\n\n        instance Show<Boolean> where {\n          def show(b: Boolean): String = if(b) \"Y\" else \"N\"\n        }\n\n        show(42) + \", \" + show(true)\n    ",
        expect: Expect::Value("I42, Y"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn typeclass_simple_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"number: \" + x\n        }\n\n        val result = show(42)\n        result\n    ",
            expect: Expect::Value("number: 42"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"[\" + x + \"]\"\n        }\n\n        instance Show<String> where {\n          def show(x: String): String = \"<<\" + x + \">>\"\n        }\n\n        val r1 = show(123)\n        val r2 = show(\"hello\")\n\n        r1 + \" and \" + r2\n    ",
            expect: Expect::Value("[123] and <<hello>>"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Display<'a> where {\n          display: ('a) => String\n        }\n\n        record Point {\n          x: Int\n          y: Int\n        }\n\n        instance Display<Point> where {\n          def display(p: Point): String = \"(\" + p.x + \",\" + p.y + \")\"\n        }\n\n        val p = Point { x = 3; y = 4 }\n        display(p)\n    ",
            expect: Expect::Value("(3,4)"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn typeclass_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n        1\n    ",
            expect: Expect::Value("1"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"Int: \" + x\n        }\n        2\n    ",
            expect: Expect::Value("2"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"Int(\" + x + \")\"\n        }\n\n        instance Show<String> where {\n          def show(x: String): String = \"String(\" + x + \")\"\n        }\n\n        show(42)\n    ",
            expect: Expect::Value("Int(42)"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Eq<'a> where {\n          equals: ('a, 'a) => Boolean\n          notEquals: ('a, 'a) => Boolean\n        }\n\n        instance Eq<Int> where {\n          def equals(x: Int, y: Int): Boolean = x == y\n          def notEquals(x: Int, y: Int): Boolean = x != y\n        }\n\n        instance Eq<String> where {\n          def equals(x: String, y: String): Boolean = x == y\n          def notEquals(x: String, y: String): Boolean = x != y\n        }\n\n        equals(5, 5)\n    ",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn typeclass_usage_specs_are_covered_more_directly() {
    check(&[
        Case {
            source: "\n        typeclass Show<'a> where {\n          show: ('a) => String\n        }\n\n        instance Show<Int> where {\n          def show(x: Int): String = \"Int: \" + x\n        }\n\n        instance Show<String> where {\n          def show(x: String): String = \"Str: \" + x\n        }\n\n        val result1 = show(42)\n        val result2 = show(\"hello\")\n\n        assert(result1 == \"Int: 42\")\n        assert(result2 == \"Str: hello\")\n\n        \"Type class methods work\"\n    ",
            expect: Expect::Value("Type class methods work"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Eq<'a> where {\n          equals: ('a, 'a) => Boolean\n        }\n\n        instance Eq<Int> where {\n          def equals(x: Int, y: Int): Boolean = x == y\n        }\n\n        instance Eq<String> where {\n          def equals(x: String, y: String): Boolean = x == y\n        }\n\n        record Person {\n          name: String\n          age: Int\n        }\n\n        instance Eq<Person> where {\n          def equals(p1: Person, p2: Person): Boolean =\n            equals(p1.name, p2.name) && equals(p1.age, p2.age)\n        }\n\n        val p1 = Person { name = \"Alice\"; age = 30 }\n        val p2 = Person { name = \"Alice\"; age = 30 }\n        val p3 = Person { name = \"Bob\"; age = 25 }\n\n        assert(equals(10, 10))\n        assert(!equals(10, 20))\n        assert(equals(\"foo\", \"foo\"))\n        assert(equals(p1, p2))\n        assert(!equals(p1, p3))\n\n        \"Multiple instances work\"\n    ",
            expect: Expect::Value("Multiple instances work"),
            ..Case::DEFAULT
        },
        Case {
            source: "\n        typeclass Serializable<'a> where {\n          serialize: ('a) => String\n          deserialize: (String) => 'a\n        }\n\n        instance Serializable<Int> where {\n          def serialize(x: Int): String = x.toString()\n          def deserialize(s: String): Int = int(double(1))\n        }\n\n        instance Serializable<List<Int>> where {\n          def serialize(xs: List<Int>): String =\n            \"[\" + join(map(xs)((x) => serialize(x)), \",\") + \"]\"\n          def deserialize(s: String): List<Int> =\n            [1, 2, 3]\n        }\n\n        val nums = [10, 20, 30]\n        val serialized = serialize(nums)\n        assert(serialized == \"[10,20,30]\")\n\n        \"Serialization works\"\n    ",
            expect: Expect::Value("Serialization works"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn user_enum_constructor_resolves_deterministically_against_unannotated_scrutinee() {
    check(&[Case {
        source: "enum Opt<a> { case Some(v: a); case None }\ndef check(o) = o match { case None => 0; case Some(v) => 1 }\ncheck(None)",
        expect: Expect::Value("0"),
        ..Case::DEFAULT
    }]);
}

#[test]
fn weak_handles_are_not_part_of_the_language() {
    check(&[
        Case {
            source: "val w = weakRef(1)\nw",
            expect: Expect::Error(":1:9: undefined variable `weakRef`"),
            ..Case::DEFAULT
        },
        Case {
            source: "weakAlive(1)",
            expect: Expect::Error(":1:1: undefined variable `weakAlive`"),
            ..Case::DEFAULT
        },
        Case {
            source: "weakGet(1, 2)",
            expect: Expect::Error(":1:1: undefined variable `weakGet`"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn implicit_type_vars_in_annotations_are_generalized() {
    // A lowercase name in a type annotation with no explicit `<a>` declaration
    // is a type variable and is generalized, so the function is polymorphic.
    assert_eq!(value_of("def identity(x: a): a = x; identity(42)"), "42");
    assert_eq!(
        value_of("def identity(x: a): a = x; identity(\"hello\")"),
        "hello"
    );
    // Two type variables that must remain distinct.
    assert_eq!(
        value_of("def first(x: a, y: b): a = x; first(1, true)"),
        "1"
    );
    // Generic container without an explicit `<a>`.
    assert_eq!(
        value_of(
            "enum MyOpt<a> { case MySome(value: a); case MyNone }\n\
             def getOr(o: MyOpt<a>, d: a): a = o match {\n\
               case MySome(v) => v\n\
               case MyNone => d\n\
             }\n\
             getOr(MySome(99), 0)"
        ),
        "99"
    );
}

#[test]
fn enum_name_conflicts_with_builtin_collection_type_gives_clear_diagnostic() {
    // Declaring an enum named List / Set / Map is rejected early with a
    // diagnostic that names the conflict, instead of a confusing mismatch.
    for name in ["List", "Set", "Map"] {
        let src = format!("enum {name}<a> {{ case Cons(head: a, tail: {name}<a>); case Nil }}");
        let output = run_expression(&src, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success()
                && stderr.contains(&format!("conflicts with the built-in `{name}`")),
            "enum {name}: unexpected result: {stderr}"
        );
    }
    // Enums with other names keep working.
    assert_eq!(
        value_of(
            "enum LinkedList<a> { case Cons(head: a, tail: LinkedList<a>); case Nil }\n\
             val xs = Cons(1, Cons(2, Nil))\n\
             xs match { case Cons(h, _) => h; case Nil => 0 }"
        ),
        "1"
    );
}

#[test]
fn percent_is_the_remainder_operator_and_opens_collection_literals() {
    for (source, expected) in [
        ("4 % 2", "0"),
        ("val p = (x) => x % 2; p(5)", "1"),
        ("10 % 3 == 1", "true"),
        ("[%(1 2) %(3 4)]", "[%(1, 2), %(3, 4)]"),
        ("[%[1: 2] %[3: 4]]", "[%[1: 2], %[3: 4]]"),
        ("7 % (1 + 2)", "1"),
        ("7%(1 + 2)", "1"),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    for (source, message) in [
        ("5.0 % 2.0", "`%` expects integers"),
        ("5 % 0", "division by zero"),
        ("1 << 32", "shift count out of range"),
        ("1 << -1", "shift count out of range"),
        ("1.5 << 1", "shift operator expects integers"),
        ("\"\\u12\"", "expected the number of a character"),
        ("\"\\u{D800}\"", "expected the number of a character"),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn exits_are_checked() {
    for (source, expected) in [
        ("def f(n: Int): Int = return n + 1; f(1)", "2"),
        (
            "def f(n) = { if(n <= 0) return n; f(n - 1) }; f(1000000)",
            "0",
        ),
        (
            "def f(n: Int): Long = { if(n > 0) return 5000000000; 1 }; f(1)",
            "5000000000",
        ),
        ("{ while(true) { break }; 3 }", "3"),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    for (source, message) in [
        ("break", "`break` outside of a loop"),
        ("continue", "`continue` outside of a loop"),
        ("return 1", "`return` outside of a `def`"),
        (
            "while(true) { def f() = break; f() }",
            "`break` outside of a loop",
        ),
        (
            "while(true) { val f = () => { break; 1 } }",
            "`break` cannot leave a lambda",
        ),
        (
            "def f(xs) = map(xs)((x) => { return x })",
            "`return` cannot leave a lambda; its value is its last expression",
        ),
        (
            "def f(n: Int): Int = { if(n == 0) return \"a\"; n }",
            "type mismatch",
        ),
        (
            "def f(n: Int): Int = { if(n == 0) return; n }",
            "type mismatch",
        ),
        ("val return = 1", "expected"),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn tuples_are_checked() {
    for (source, expected) in [
        ("val (a, b) = (1, \"x\"); b + a", "x1"),
        ("(2.5, (true, null))", "(2.5, (true, null))"),
        ("(1UL, (2.5F, \"a\"))", "(1, (2.5, a))"),
        (
            "val f: ((Int, Int)) => Int = ((x, y)) => x * y; f((2, 3))",
            "6",
        ),
        ("val f: (Int, Int) => Int = (x, y) => x + y; f(2, 3)", "5"),
        ("[(1, 2) (3, 4)]", "[(1, 2), (3, 4)]"),
        ("map([1 2])((_, 0))", "[(1, 0), (2, 0)]"),
        (
            "extension (this: (Int, Int)) { def total() = { val (a, b) = this; a + b } }; (1, 2).total()",
            "3",
        ),
        (
            "record P { f: (Int) => Int }; val p = P { f = (a) => a - 1 }; p.f(3)",
            "2",
        ),
        (
            "record P { x: Int; f: (P, Int) => Int }; val p = P { x = 1; f = (this, n) => this.x + n }; p.f(3)",
            "4",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    for (source, message) in [
        ("val x: (Int, String) = (1, 2)", "type mismatch"),
        ("val (a, b) = 3", "expected Int, found ('a, 'b)"),
        ("val (a, a) = (1, 2)", "`a` is bound twice"),
        (
            "val (a, Some(b)) = (1, Some(2))",
            "only names, and tuples and records of names, can stand here",
        ),
        ("(1, 2, 3, 4, 5, 6, 7)", "a tuple has 2 to 6 parts"),
        (
            "(1, true) match { case (0, _) => 1; case (_, true) => 2 }",
            "missing (_, false)",
        ),
        (
            "(1, 2) match { case (a, b) => a; case _ => 3 }",
            "unreachable match arm",
        ),
        (
            "def f(o: Option<Int>, b: Boolean) = (o, b) match { case (Some(_), true) => 1; case (None, _) => 2 }",
            "match on a tuple is not exhaustive: missing (Some(_), false)",
        ),
        (
            "enum S { case C; case R(w: Int, h: Int) }; def f(s: S) = s match { case C => 1; case R(0, _) => 2 }",
            "match on `S` is not exhaustive: missing R(_, _)",
        ),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn arrays_are_checked() {
    for (source, expected) in [
        ("val a = Array#new(2, 0); a[1] = 5; a", "[0, 5]"),
        ("val a = Array#empty(); a", "[]"),
        ("val a = Array#fromList([1 2]); a[0] += a[1]; a[0]", "3"),
        // After a space, `[` opens a list.
        ("val a = [1]; [a [2]]", "[[1], [2]]"),
        // An `if` without `else` can end a function.
        (
            "def f(a: Array<Int>): Unit = { if(a[0] == 1) { a[0] = 2 } }; val a = Array#new(1, 1); f(a); a",
            "[2]",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    for (source, message) in [
        (
            "val a = Array#new(2, 1); a[0] = \"x\"",
            "expected Int, found String",
        ),
        // An array has one element type, also when it starts empty.
        (
            "val a = Array#empty(); a.push(1); a.push(\"x\")",
            "expected Int, found String",
        ),
        (
            "record S<t> { items: Array<t> }; val s = S { items = Array#empty() }; s.items.push(1); s.items.push(\"x\")",
            "expected Int, found String",
        ),
        (
            "val a = Array#new(1, 1); val b: Array<Double> = a",
            "expected Array<Int>, found Array<Double>",
        ),
        ("val xs = [1 2]; xs[0] = 3", ", found List"),
        ("enum Array<a> { case X }; 1", "conflicts with the built-in"),
        ("1 + 1 = 2", "must be an identifier or an array element"),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn default_arguments_are_checked() {
    for (source, expected) in [
        ("def f(n: Int, m: Int = 2): Int = n * m; f(4)", "8"),
        (
            "def f(n = 1, m = 2) = [n m]; [f() f(5) f(5, 6)]",
            "[[1, 2], [5, 2], [5, 6]]",
        ),
        (
            "def f(n: Int = 1): Int = n; val g = (f) => f(2); g((x) => x + 1)",
            "3",
        ),
        ("foldLeft([])([1])((acc, x) => cons(x)(acc))", "[1]"),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    for (source, message) in [
        (
            "def f(n: Int, m: Int = 2): Int = n * m; f()",
            "`f` expects 2 arguments but got 0",
        ),
        ("def f(n: Int = \"x\"): Int = n; f(1)", "type mismatch"),
        (
            "def f(n: Int = 1, m: Int): Int = n; f(1, 2)",
            "needs one too",
        ),
        (
            "def f(n: Int, m: Int = n): Int = m; f(1)",
            "undefined variable `n`",
        ),
        (
            "typeclass P<a> where { p: (a) => a }; instance P<Int> where { def p(n: Int = 1) = n }",
            "a method of an instance cannot have default arguments",
        ),
        (
            "def f(n: Int = head([])): Int = n; f()",
            "f: head expects a non-empty list",
        ),
        (
            "def f() = { while(true) { def g(n: Int = break) = n; g() } }",
            "`break` outside of a loop",
        ),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn named_arguments_are_checked() {
    for (source, expected) in [
        (
            "def f(n: Int, m: Int = 2): Int = n - m; f(m = 1, n = 4)",
            "3",
        ),
        ("record P { x: Int; y: Int }; P { y = 1; x = 2 }.x", "2"),
        (
            "extension (this: Int) { def p(n: Int = 1): Int = this + n }; [3.p() 3.p(n = 5)]",
            "[4, 8]",
        ),
        (
            "def f(n: Int, m: Int): Int = n - m; map([1 2])(f(m = 1, n = _))",
            "[0, 1]",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
    let f = "def f(a: Int, b: Int = 1): Int = a + b; ";
    let p = "extension (this: Int) { def p(k: Int, n: Int = 1): Int = this + n }; ";
    for (before, call, message) in [
        (f, "f(c = 1)", "there is no parameter `c`; it has `a`, `b`"),
        (f, "f(1, a = 1)", "the parameter `a` gets two values"),
        (f, "f(b = 1)", "no argument for the parameter `a`"),
        (
            f,
            "f(a = 1, 2)",
            "an argument after a named one needs a name too",
        ),
        (
            f,
            "f(1, 2, 3, a = 2)",
            "there are 2 parameters but 3 arguments",
        ),
        (f, "println(x = 1)", "an assignment goes in braces"),
        (
            p,
            "3.p()",
            "method `p` expects 2 arguments but got 0 -- it is `p(k: Int, n: Int)`, a (Int, Int) => Int",
        ),
        (p, "3.p(n = 1)", "no argument for the parameter `k`"),
        (p, "3.p(1, m = 1)", "there is no parameter `m`"),
        (p, "3.p(1, n = \"a\")", "type mismatch"),
    ] {
        let source = format!("{before}{call}");
        let output = run_expression(&source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn the_fields_of_records_are_checked() {
    let declared = "record Point { x: Int; y: Int }; val p = Point { x = 1; y = 2 }; ";
    for (then, message) in [
        ("Point { x = 1 }", "the field `y` needs a value"),
        (
            "Point { x = 1; z = 1 }",
            "there is no field `z`; it has `x`, `y`",
        ),
        (
            "Point { x = 1; x = 2; y = 1 }",
            "the field `x` gets two values",
        ),
        (
            "Point { x: 1; y: 2 }",
            "the fields of a record get their values by `=`",
        ),
        ("Point { x = 1 y = 2 }", "expected `;` or `}`"),
        ("Point {}", "it is `Point { x: Int; y: Int }`"),
        ("Point { x = 1; y = \"a\" }", "type mismatch"),
        (
            "Point(1, 2)",
            "a record is made by `Point { x = ...; y = ... }`",
        ),
        (
            "Pint { x = 1 }",
            "unknown record `Pint`; did you mean `Point`?",
        ),
        ("val s: String = p", "expected String, found Point"),
        (
            "p match { case Point { x = 1 } => 1 }",
            "is not exhaustive: missing Point {}",
        ),
        (
            "p match { case Point { z } => 1 }",
            "record `Point` has no field `z`; it has `x`, `y`",
        ),
        (
            "p match { case Point { x; x } => 1 }",
            "the field `x` is here twice",
        ),
        ("p match { case Pint { x } => 1 }", "unknown record `Pint`"),
    ] {
        let source = format!("{declared}{then}");
        let output = run_expression(&source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

/// `map(xs)(f)` and the functions of `Map` and `Set` know the types of the
/// elements, as the methods do.
#[test]
fn functions_of_collections_are_checked() {
    for source in [
        "map([1 2])((x) => x.nosuch())",
        "val names: List<String> = map([1 2])((x) => x + 1); names",
        "Map#get(%[\"a\": 1], 1)",
        "Map#put(%[\"a\": 1], \"b\", \"c\")",
        "Set#add(%(1 2), \"a\")",
        "val s: Set<String> = Set#fromList([1 2]); s",
        "foreach(x in %(1 2)) { println(length(x)) }",
    ] {
        let output = run_expression(source, false);
        assert!(!output.status.success(), "{source} was accepted");
    }
    for (source, expected) in [
        (
            "Map#getOrElse(Map#put(Map#empty(), \"a\", 1), \"a\", 0) + 1",
            "2",
        ),
        ("Set#size(Set#add(Set#empty(), 1))", "1"),
        ("size(%(1 2)) + size([1]) + size(%[1: 2])", "4"),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
}

/// Where a generic function is declared does not matter to those who use it.
#[test]
fn generic_functions_are_generic_above_their_declaration() {
    for (source, expected) in [
        (
            "def f() = [\"#{same(1)}\" same(\"a\")]; def same(x) = twice(x); def twice(x) = { val g = (y) => y; g(g(x)) }; f()",
            "[1, a]",
        ),
        (
            "def f() = \"#{add(1, 2)}\" + add(\"a\", \"b\"); def add(x, y) = x + y; f()",
            "3ab",
        ),
        (
            "def f() = { def g() = \"#{h(1)}\" + h(\"s\"); def h(x) = x; g() }; f()",
            "1s",
        ),
        (
            "def even(n: Int): Boolean = if(n == 0) true else odd(n - 1); def odd(n: Int): Boolean = if(n == 0) false else even(n - 1); even(10)",
            "true",
        ),
        // A program's own function of a builtin's name, which its library
        // functions go on using.
        (
            "def f(): Int = size(\"abc\") + put(1); def size(s: String): Int = 40; def put(a: Int, by: Int = 10): Int = a + by; [f() [1 2].size()]",
            "[51, 2]",
        ),
        // A name keeps what it means at each place.
        (
            "val x = 1; def f() = x; val a = f(); val x = \"s\"; def g() = x; \"#{a}\" + g()",
            "1s",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
}

#[test]
fn very_large_and_very_small_doubles_have_an_exponent() {
    for (source, expected) in [
        ("1.0e16", "1.0e16"),
        ("9999999999999998.0", "9999999999999998.0"),
        ("0.0001", "0.0001"),
        ("0.00001", "1.0e-5"),
        ("-1.5e300 * 1.0", "-1.5e300"),
        ("val x = [1.0e20 2.5e-7]; toString(x)", "[1.0e20, 2.5e-7]"),
        ("1.0e20F", "1.0e20"),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
}

#[test]
fn local_functions_read_variables_at_their_own_type() {
    for (source, expected) in [
        (
            "def bits(n: Int): List<Long> = { val wide = long(n) * 8L; def at(i: Int): Long = (wide >> i) & 1L; def low(i: Int) = wide >> i; [at(3) low(1)] }; bits(5)",
            "[1, 20]",
        ),
        (
            "def f(n: Int) = { val b = uint8(n); mutable c = b; def next() = { c = c + b; c }; next(); next() }; f(80)",
            "240",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
}

#[test]
fn printing_without_a_line_end() {
    assert_eq!(
        value_of("print(1); print([\"a\"]); print(\"\"); 2"),
        "1[a]2"
    );
}

#[test]
fn a_chain_of_calls_goes_on_in_the_next_line() {
    for (source, expected) in [
        (
            "[1 2 3]\n  .map((x) => x + 1)\n\n  // and\n  .map((x) => x * 2)",
            "[4, 6, 8]",
        ),
        (
            "record P { x: Int }\nval p = P { x = 3 }\nval y = p\n  .x + 1\ny",
            "4",
        ),
    ] {
        assert_eq!(value_of(source), expected, "{source}");
    }
}

#[test]
fn list_patterns_are_checked() {
    check(&[
        Case {
            source: "def f(xs: List<Int>): Int = xs match { case [a] => a }\nf([1])",
            expect: Expect::Error(
                ":1:29: match on `List` is not exhaustive: missing [], [_, _, ..._]",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(xs: List<Int>): Int = xs match { case [] => 1; case [1, ...t] => 2 }\nf([1])",
            expect: Expect::Error(":1:29: match on `List` is not exhaustive: missing [_, ..._]"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(xs: List<Int>): Int = xs match { case [_, ...t] => 1; case [b] => 2; case [] => 3 }\nf([1])",
            expect: Expect::Error(
                ":1:66: unreachable match arm: a list with elements is already matched by a preceding arm",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "[1] match { case [...t, a] => 1 }",
            expect: Expect::Error(":1:25: expected `]`: nothing can follow the rest of a list"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1] match { case [\"a\"] => 1; case _ => 2 }",
            expect: Expect::Error(":1:19: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "[1] match { case [a] | [_, _] => 1; case _ => 2 }",
            expect: Expect::Error(
                ":1:19: `a` has to be bound in each of these patterns; or use `_`",
            ),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn what_a_map_answers_has_the_type_of_its_values() {
    check(&[
        Case {
            source: "val x: Int = %[\"a\": \"b\"].get(\"a\")\nx",
            expect: Expect::Error(":1:14: type mismatch: expected Int, found String?"),
            ..Case::DEFAULT
        },
        Case {
            source: "%[\"a\": \"b\"].get(\"a\") - 1",
            expect: Expect::Error(
                ":1:1: this may be null, its type is String?; test it with `if(x != null)` or a \
                 `match` with `case null` first",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "val m = %[\"a\": 1]\nm.get(\"b\") == null",
            expect: Expect::Value("true"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn the_caller_says_what_a_parameter_with_methods_is() {
    check(&[
        Case {
            source: "def count(xs) = xs.size() + 1\ncount([1 2]) + count(%[\"a\": 1])",
            expect: Expect::Value("5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def flip(xs) = xs.turned()\nextension (this: Int) { def turned() = -this }\nextension (this: String) { def turned() = this.reverse() }\ndef twice(xs) = flip(flip(xs))\ntwice(true)",
            expect: Expect::Error(":5:1: no method or field `turned` on Boolean"),
            ..Case::DEFAULT
        },
        Case {
            source: "def has(xs, x) = xs.contains(x)\nhas([1 2], \"a\")",
            expect: Expect::Error(":2:1: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
        Case {
            source: "def count(xs) = xs.size(1)\ncount([1])",
            expect: Expect::Error(":2:1: method `size` expects 0 arguments but got 1"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn num_can_be_required_of_a_type() {
    check(&[
        Case {
            source: "def big<a>(x: a, y: a): a where Num<a> = if(x > y) x else y\nbig(1.5, 2.5)",
            expect: Expect::Value("2.5"),
            ..Case::DEFAULT
        },
        Case {
            source: "def big<a>(x: a, y: a): a where Num<a> = if(x > y) x else y\ndef of(x, y) = big(x, y)\nof(true, false)",
            expect: Expect::Error(":3:1: missing instance for Num<Boolean>"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn what_foreach_and_indexes_take() {
    check(&[
        Case {
            source: "foreach(x in 3) println(x)",
            expect: Expect::Error(
                ":1:14: `foreach` walks a list, an array, a set, a map or a string, but this is Int",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "val s: String = abs(3)",
            expect: Expect::Error(":1:17: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "val s: String = Map#fromPairs([[1, 2]])",
            expect: Expect::Error(":1:17: type mismatch: expected String, found Map<Int, Int>"),
            ..Case::DEFAULT
        },
        Case {
            source: "val s: List<String> = [1 2].map(abs)",
            expect: Expect::Error(":1:23: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "abs(\"x\")",
            expect: Expect::Error(":1:1: missing instance for Num<String>"),
            ..Case::DEFAULT
        },
        Case {
            source: "val s: String = FileInput#open(\"a.txt\", (stream) => 3)",
            expect: Expect::Error(":1:17: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "val m = %[\"a\": 1]\nm[1]",
            expect: Expect::Error(":2:3: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "val n = 1\nn[0]",
            expect: Expect::Error(
                ":2:1: `x[i]` reads from an array, a list, a map or a string, but this is Int",
            ),
            ..Case::DEFAULT
        },
        Case {
            source: "[1] + [2.5]",
            expect: Expect::Error(":1:1: type mismatch: expected List<Int>, found List<Double>"),
            ..Case::DEFAULT
        },
        Case {
            source: "int(\"12\")",
            expect: Expect::Error(
                ":1:1: `int` expects a number, but got String; read it with `text.parseInt()`",
            ),
            ..Case::DEFAULT
        },
        Case {
            // What a pattern takes apart belongs to the parameter: one type.
            source: "def f(p) = { val a = p match { case (x, _) => x }\nval i: Int = a\nval s: String = a\n1 }",
            expect: Expect::Error(":3:17: type mismatch: expected String, found Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "def f(m: Map<'k, 'v>, g) = foreach((k, v) in m) g(k, v)\nf(%[\"a\": 1], (k, v) => v.nope)",
            expect: Expect::Error(":2:24: no method or field `nope` on Int"),
            ..Case::DEFAULT
        },
        Case {
            source: "(1, 2)._3",
            expect: Expect::Error(
                ":1:1: no method or field `_3` on (Int, Int); a tuple has `t._1`, `t._2` and so on, and is taken apart by `val (a, b) = t`",
            ),
            ..Case::DEFAULT
        },
        Case {
            // Everyday modules need no import, but one that is there counts.
            source: "import std.list.{sum}\nprintln(range(0, 2))",
            expect: Expect::Error(
                ":2:9: undefined variable `range` -- `import std.list` brings one",
            ),
            ..Case::DEFAULT
        },
        Case {
            // The declared field gives the parameter its type.
            source: "record H { h: (String) => String }\nval n = 3\nH { h = (s) => s + n }.h(\"a\")",
            expect: Expect::Value("a3"),
            ..Case::DEFAULT
        },
        Case {
            source: "record H { h: (String) => Int }\nH { h = (s) => s + 1 }.h(\"a\")",
            expect: Expect::Error(":2:9: type mismatch: expected Int, found String"),
            ..Case::DEFAULT
        },
    ]);
}

#[test]
fn errors_name_what_is_wrong_and_propose_what_was_meant() {
    let cases = [
        (
            "def f(x: Nope): Int = 1\nval y: Strng = \"a\"",
            ":1:10: unknown type `Nope`\n\
             <expression>:2:8: unknown type `Strng`; did you mean `String`?",
        ),
        (
            "record A<T> { x: T; f: (Missing) => T }",
            ":1:24: unknown type `Missing`",
        ),
        (
            "def f(x: Json): Int = 1",
            ":1:10: unknown type `Json` -- `import std.json` brings one",
        ),
        (
            "val total = 1\ntotla",
            ":2:1: undefined variable `totla`; did you mean `total`?",
        ),
        (
            "def f() = later\nval later = 1\nf()",
            ":1:11: undefined variable `later` -- it is made further down; a function can use it if it is written below it",
        ),
        (
            "\"abc\".lenght()",
            ":1:1: no method or field `lenght` on String; did you mean `length`?",
        ),
        (
            "record P { count: Int }\nP { count = 1 }.coutn",
            ":2:1: record `P` does not have a `coutn` field; did you mean `count`?",
        ),
        (
            "extension (this: Int) { def doubled() = this * 2 }\n1.dubled()",
            ":2:1: no method or field `dubled` on Int; did you mean `doubled`?",
        ),
        (
            "import std.lits",
            ":1:1: unknown module `std.lits`; did you mean `std.list`?",
        ),
        (
            "def f() = 1\ndef g() = { def h() = 1; def h() = 2; h() }\ndef f() = 2",
            ":2:26: function `h` is declared twice\n\
             <expression>:3:1: function `f` is declared twice",
        ),
        (
            "record P { x: Int }\nenum P { case A }",
            ":2:1: type `P` is declared twice",
        ),
    ];
    let cases: Vec<Case> = cases
        .iter()
        .map(|(source, message)| Case {
            source,
            expect: Expect::Error(message),
            ..Case::DEFAULT
        })
        .collect();
    check(&cases);
}

/// What the checker once let through.
#[test]
fn mistakes_are_found_wherever_they_are() {
    let class = "typeclass S<a> where { sh: (a) => String }\n\
                 instance S<Int> where { def sh(x: Int): String = \"i\" }\n";
    let two = "typeclass Z<a> where { zero: () => a }\n\
               instance Z<Int> where { def zero(): Int = 0 }\n\
               instance Z<String> where { def zero(): String = \"\" }\n";
    let cases = [
        // Loops that are left early.
        (
            "foreach(x in [1]) { val v: Int = \"a\"; if(true) break }".to_string(),
            ":1:34: type mismatch: expected Int, found String",
        ),
        (
            "while(true) { nope(1); if(true) continue }".to_string(),
            ":1:15: undefined variable `nope`",
        ),
        // Methods of type classes.
        (
            format!("{class}val i: Int = sh(1)"),
            ":3:14: type mismatch: expected Int, found String",
        ),
        (
            format!("{class}println(sh(\"a\"))"),
            ":3:9: missing instance for S<String>",
        ),
        (
            format!("{class}println([true].map(sh))"),
            ":3:20: missing instance for S<Boolean>",
        ),
        (
            format!("{class}println(sh(1, 2))"),
            ":3:9: `sh` expects 1 argument but got 2 -- it is `sh(x: Int)`, a ('a) => String",
        ),
        (
            format!("{two}println(zero())"),
            ":4:9: nothing here says which instance of `Z` is meant (ambiguous: Z<Int>, Z<String>); \
             give the value a type, as in `val x: T = ...`",
        ),
        (
            format!("{class}instance S<Int> where {{ def sh(x: Int): String = \"j\" }}"),
            ":3:1: there is an instance `S<Int>` already",
        ),
        (
            format!("{class}instance S<String> where {{ def shh(x: String): String = x }}"),
            ":3:28: `S` has no method `shh`; did you mean `sh`?",
        ),
        (
            format!("{class}instance S<String> where {{ }}"),
            ":3:1: this instance of `S` lacks the method `sh`",
        ),
        (
            format!(
                "{class}instance S<List<'a>> where {{ \
                 def sh(x: List<'a>): String = sh(head(x)) }}"
            ),
            ":3:60: this needs a `S<'a>`; add `using S<'a>` after the type parameters of the instance",
        ),
        // A parameter without a type that `foreach` walks.
        (
            "def f(xs) = { foreach(x in xs) { val y: Int = x } }\nf([\"a\"])".to_string(),
            ":2:1: type mismatch: expected String, found Int",
        ),
        (
            "def f(n: Int, m: Long): Long = if(n < 2) n else m".to_string(),
            ":1:42: type mismatch: expected Long, found Int; `long(x)` converts",
        ),
        (
            "def f(n: Int): String = n match { case 1 => n; case _ => \"b\" }".to_string(),
            ":1:45: type mismatch: expected String, found Int",
        ),
        (
            "def f(n: Int): Int = if(n < 2) n else \"b\"".to_string(),
            ":1:39: type mismatch: expected Int, found String",
        ),
        (
            "\"a\".isDigit()".to_string(),
            ":1:1: no method or field `isDigit` on String; `isDigits(text)` of `std.unicode` tells",
        ),
        (
            "import std.queue\npriorityQueue((a: Int, b: Int) => a < b)".to_string(),
            ":2:1: `priorityQueue` expects 0 arguments but got 1; `priorityQueueBy` takes 1",
        ),
        (
            "import std.json\nval r: Result<Int, String> = decode(\"1\")".to_string(),
            ":2:30: missing instance for JsonForm<Result<Int, String>>; `decode` answers \
             the value itself, `attempt(() => decode(text))` of `std.result` a `Result`",
        ),
        (
            "record Item { x: Int }\nItem { x = 1 }.x()".to_string(),
            ":2:1: `x` is no method but a value of the type Int, so write it without `()`",
        ),
        (
            "5 match { case 1 => 2; case n if n > 3 => 4 }".to_string(),
            ":1:1: match on `Int` is not exhaustive: it needs a `case _`",
        ),
        (
            "\"x\" match { case \"a\" => 1 }".to_string(),
            ":1:1: match on `String` is not exhaustive: it needs a `case _`",
        ),
        (
            "import std.concurrent\nval ch: Channel<Int> = channel()\nforeach(x in ch) println(x)"
                .to_string(),
            ":3:14: `foreach` walks a list, an array, a set, a map or a string, but this is Channel<Int>, which has a method for it: `.foreach((x) => ...)`",
        ),
        (
            "println(1, 2)".to_string(),
            ":1:1: `println` takes one value; `println(\"#{a} #{b}\")` shows several",
        ),
        ("type P<a> = (, a)\n1".to_string(), ":1:14: expected a type"),
        (
            "enum V { case C(env: Map<String,, Int>) }\n1".to_string(),
            ":1:33: expected a type",
        ),
        (
            "val x: Map<String Int> = %[]".to_string(),
            ":1:19: expected `>` in this type",
        ),
        (
            "val x: Int Int = 1".to_string(),
            ":1:12: this is not part of a type",
        ),
        (
            "val x: Map<String> = %[]".to_string(),
            ":1:8: `Map` takes 2 type arguments but got 1",
        ),
        (
            "val x: List = [1]".to_string(),
            ":1:8: `List` takes 1 type argument but got 0",
        ),
        (
            "record P { x: Int }\nval p: P<Int> = P { x = 1 }".to_string(),
            ":2:8: `P` takes no type arguments",
        ),
        (
            "type A = List<A>\n1".to_string(),
            ":1:1: the type `A` stands for itself; `enum` and `record` declare types that have themselves in them",
        ),
        (
            "type P<a> = (a, a)\nval x: P = (1, 2)".to_string(),
            ":2:8: `P` takes 1 type argument but got 0",
        ),
        ("type P = Foo\n1".to_string(), ":1:10: unknown type `Foo`"),
        (
            "type Int = Long\n1".to_string(),
            ":1:1: `Int` is a type of the language; choose a different name",
        ),
        (
            "type p = Int\n1".to_string(),
            ":1:6: the name of a type begins with a capital letter",
        ),
        (
            "type A = Int\nrecord A { x: Int }\n1".to_string(),
            ":2:1: type `A` is declared twice",
        ),
        (
            "type S = Map<String, Int>\nval x: S = [1]".to_string(),
            ":2:12: type mismatch: expected Map<String, Int>, found List<Int>",
        ),
        (
            "\"ab\".map((c) => c)".to_string(),
            ":1:1: no method or field `map` on String; `foreach(c in text) { ... }` walks its characters, `text.chars()` of `std.string` is a list of them",
        ),
        (
            "record P { x: Int; y: Boolean }\nP { x = 1; y = true } match { case P { x; y = true } => x }"
                .to_string(),
            ":2:1: match on `P` is not exhaustive: missing P { y = false }",
        ),
        (
            "record P { x: Int; y: Boolean }\n#P(1, true) match { case #P(x) => x }"
                .to_string(),
            ":2:26: record `P` expects 2 fields but got 1",
        ),
        (
            "record P { x: Int }\nP { x = 1 } match { case P(x) => x }".to_string(),
            ":2:26: `P` is a record, whose pattern is `P { field; ... }`",
        ),
        (
            "val t: (Int, Int)? = if(1 > 2) (1, 2) else null\nval (a, b) = t".to_string(),
            ":2:6: this may be null, its type is (Int, Int)?; test it with `if(x != null)` or a `match` with `case null` first",
        ),
        (
            "record Item { x: Int }\nItm { x = 1 }".to_string(),
            ":2:1: unknown record `Itm`; did you mean `Item`?",
        ),
        (
            "def f(): Int = { record In { v: Int }\nIn { v = 1 }.v }\nIn { v = 2 }".to_string(),
            ":3:1: unknown record `In`",
        ),
        (
            "def f(): Int = { record In { v: Int }\nIn { v = 1 }.w }".to_string(),
            ":2:1: record `In` does not have a `w` field; it has `v`",
        ),
        (
            "record A { x: Int = 1; y: Int }".to_string(),
            ":1:31: a field after one with a default value needs one too",
        ),
        (
            "record A { x: Int; y: Int = \"s\" }\nA { x = 1 }".to_string(),
            ":1:29: type mismatch: expected Int, found String",
        ),
        (
            "def f(xs) = { foreach(x in xs) { println(x) } }\nf(3)".to_string(),
            ":2:1: `foreach` walks a list, an array, a set, a map or a string, but this is Int",
        ),
        (
            "def f(r: { x: Int; ... }) = r.x\nf(record { x: \"a\"; y: 1 })".to_string(),
            ":2:3: type mismatch: expected Int, found String",
        ),
        (
            "parseDate(\"2024-02-28\")".to_string(),
            ":1:1: undefined variable `parseDate` -- `import std.date` brings one",
        ),
        (
            "extension <a>(this: List<a>) { def sum(): Int = 1 }\nrange(0, 3).sum()".to_string(),
            ":1:32: `List` has a method `sum` already, from the module `std.list`; the program \
             uses other names of it, which need no import",
        ),
        // One mistake is reported once, not at what follows from it as well.
        (
            "def f(s: String): Result<Int, String> = {\n  val n = s.nope()\n  Ok(n)\n}\n\
             f(\"1\").map((a) => a + 1).getOrElse(0)"
                .to_string(),
            ":2:11: no method or field `nope` on String",
        ),
        (
            "import std.sqlite\nwithDatabase(1)".to_string(),
            ":2:1: undefined variable `withDatabase`; `std.sqlite` has `openSqlite`, `decodeRows`",
        ),
        (
            "run(\"a\", [])".to_string(),
            ":1:1: undefined variable `run`; there is `Process#run`",
        ),
        (
            "foreach([a, b] in [[1, 2]]) println(a)".to_string(),
            ":1:9: a list cannot be taken apart here, since its length is not known: write \
             `xs match { case [a, b] => ...; case _ => ... }` or `xs[0]`",
        ),
        // The value type is one that arithmetic treats apart.
        (
            "val y: Long = %[\"a\": 1L].get(\"b\")".to_string(),
            ":1:15: type mismatch: expected Long, but this may be null, its type is Long?; \
             test it with `if(x != null)` or a `match` with `case null` first",
        ),
    ];
    let checked: Vec<Case> = cases
        .iter()
        .map(|(source, message)| Case {
            source: source.clone().leak(),
            expect: Expect::Error(message),
            ..Case::DEFAULT
        })
        .collect();
    check(&checked);
}

/// These once took minutes, each step four times as long as the one before.
#[test]
fn long_programs_compile_in_no_time() {
    let chain = ".map((x) => x + 1).filter((x) => x > 0).take(2)".repeat(13);
    let functions: String = (0..1000)
        .map(|i| format!("def f{i}(x) = x + {i}\n"))
        .collect();
    let start = std::time::Instant::now();
    assert_eq!(
        value_of(&format!("import std.list\n[1 2 3]{chain}")),
        "[14, 15]"
    );
    assert_eq!(value_of(&format!("{functions}f999(1)")), "1000");
    let taken = start.elapsed();
    assert!(taken.as_secs() < 60, "{taken:?}");
}

/// A program that nests deeper than the compiler goes is refused; it does not
/// end the compiler.
#[test]
fn deep_programs_are_refused() {
    // Just past the limits: Windows takes no command line beyond 32 KiB.
    let nested = |open: &str, close: &str| {
        format!("val x = {}1{}\n1", open.repeat(1100), close.repeat(1100))
    };
    let cases = [
        (
            nested("(", ")"),
            ":1:1009: this is nested more than 1000 levels deep",
        ),
        (
            nested("[", "]"),
            ":1:1009: this is nested more than 1000 levels deep",
        ),
        (
            nested("-", ""),
            ":1:1009: this is nested more than 1000 levels deep",
        ),
        (
            nested("(x) => ", ""),
            ":1:7009: this is nested more than 1000 levels deep",
        ),
        (
            nested("if(true) 2 else ", ""),
            ":1:16002: this is nested more than 1000 levels deep",
        ),
        (
            format!("val x = {}1", "1 + ".repeat(3100)),
            ":1:12011: this goes on for more than 3000 steps; give a part of it a name",
        ),
        (
            format!("val x = 1{}", ".a".repeat(3100)),
            ":1:6010: this goes on for more than 3000 steps; give a part of it a name",
        ),
        (
            format!(
                "def f(x: {}Int{}) = 1",
                "List<".repeat(500),
                ">".repeat(500)
            ),
            ":1:515: this type is nested more than 100 levels deep",
        ),
    ];
    let cases: Vec<Case> = cases
        .iter()
        .map(|(source, message)| Case {
            source: source.clone().leak(),
            expect: Expect::Error(message),
            ..Case::DEFAULT
        })
        .collect();
    check(&cases);
    assert_eq!(
        value_of(&format!("{}1{}", "(".repeat(900), ")".repeat(900))),
        "1"
    );
}

#[test]
fn match_guards_can_reassign_the_place_but_not_the_matched_value() {
    let may_be_null = "this may be null, its type is Int?; test it with `if(x != null)` or a \
        `match` with `case null` first";
    for (source, location) in [
        (
            "mutable x: Int? = 1\nx match {\n  case null => 0\n  \
             case _ if { x = null; false } => 0\n  case v => x + 1\n}",
            "5:13",
        ),
        (
            "record R { n: Int? }\nmutable r = R { n = 1 }\nr.n match {\n  case null => 0\n  \
             case _ if { r = R { n = null }; false } => 0\n  case v => r.n + 1\n}",
            "6:13",
        ),
        (
            "mutable x: Int? = 1\nx match {\n  case null => 0\n  \
             case _ if { x = null; false } => 0\n  case _ if x > 0 => 1\n  case v => v + 1\n}",
            "5:13",
        ),
        (
            "mutable x: Int? = 1\nx match {\n  case null => 0\n  \
             case _ if { x = null; true } => x + 1\n  case v => v + 1\n}",
            "4:35",
        ),
        (
            "mutable x: Int? = 1\nx match {\n  case null => 0\n  \
             case _ if { 1 match { case _ if { x = null; false } => true; case _ => false } } => 0\n  \
             case v => x + 1\n}",
            "5:13",
        ),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(!output.status.success(), "{source}");
        assert_eq!(
            stderr.lines().next().unwrap_or_default(),
            format!("<expression>:{location}: {may_be_null}"),
            "{source}"
        );
    }
    for source in [
        "mutable x: Int? = 1; x match { case null => 0; \
         case _ if { x = null; false } => 0; case v => v + 1 }",
        "mutable x: Int? = 1; x match { case null => 0; \
         case v if { x = null; true } => v + 1; case _ => 0 }",
        "record R { n: Int? }; mutable r = R { n = 1 }; r.n match { case null => 0; \
         case _ if { r = R { n = null }; false } => 0; case v => v + 1 }",
        "mutable x: Int? = 1; mutable y = 0; x match { case null => 0; \
         case _ if { y = 1; false } => 0; case _ => x + y }",
        "mutable x: Int? = 1; x match { case null => 0; \
         case _ if { mutable x: Int? = 1; x = null; false } => 0; case _ => x + 1 }",
        "mutable x: Int? = 1; x match { case null => 0; \
         case _ if { x = null; false } => 0; case v => if(x != null) x else v + 1 }",
    ] {
        assert_eq!(value_of(source), "2", "{source}");
    }
}

#[test]
fn null_goes_only_where_the_type_says_so() {
    let first = "test it with `if(x != null)` or a `match` with `case null` first";
    let cases = [
        (
            "val s: String = null",
            ":1:17: type mismatch: expected String, but this is null, which cannot be used here"
                .to_string(),
        ),
        (
            "val xs: List<Int> = [1, null]",
            ":1:25: type mismatch: expected Int, but this is null, which cannot be used here"
                .to_string(),
        ),
        (
            "def f(x: Int?): Int = x + 1",
            format!(":1:23: this may be null, its type is Int?; {first}"),
        ),
        (
            "def f(x: String?): Int = x.length()",
            format!(":1:26: this may be null, its type is String?; {first}"),
        ),
        (
            "println(size(null))",
            ":1:14: this is null, which cannot be used here".to_string(),
        ),
        (
            "def f(x: Int?): Int = x match { case 1 => 2; case _ => 3 }\n\
             def g(x: Int?): Int = x match { case 1 => 2; case n => n }",
            format!(
                ":2:23: type mismatch: expected Int, but this may be null, its type is Int?; {first}"
            ),
        ),
        // A loop that is left early says nothing about its condition.
        (
            "mutable i: Int? = null\nwhile(i == null) { break }\ni + 1",
            format!(":3:1: this may be null, its type is Int?; {first}"),
        ),
        // `f` can change what the condition found out.
        (
            "mutable i: Int? = 3\ndef f(): Unit = { i = null }\n\
             if(i != null) { f(); println(i + 1) }",
            format!(":3:30: this may be null, its type is Int?; {first}"),
        ),
        (
            "def h(f: (Int?) => Int): Int = f(null)\nh((x: Int) => x + 1)",
            ":2:3: type mismatch: expected Int?, found Int".to_string(),
        ),
        (
            "val n = 3\nn == null",
            ":2:1: this is never null, its type is Int".to_string(),
        ),
        (
            "val m = %[\"a\": 1]\nm[\"b\"] match { case null => 0; case n => n }",
            ":2:21: this is never null, its type is Int; for a key that a map may lack, use \
             `m.get(key)`"
                .to_string(),
        ),
    ];
    let cases: Vec<Case> = cases
        .iter()
        .map(|(source, message)| Case {
            source,
            expect: Expect::Error(message.clone().leak()),
            ..Case::DEFAULT
        })
        .collect();
    check(&cases);
}

/// What one statement keeps in the frame makes room for the next one.
#[test]
fn a_program_may_have_any_number_of_statements() {
    let statement = "println([1 2].map((x) => x + 1))\n\
        Some(3) match { case Some(v) => println([v v]); case None => println(0) }\n\
        foreach(x in [4]) println(\"#{x} #{[x]}\")\n";
    let source = format!("import std.list\n{}", statement.repeat(700));
    let path = unique_temp_path("statements.kl");
    std::fs::write(&path, source).expect("source should write");
    let output = Command::new(klassic_bin())
        .arg("-f")
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = std::fs::remove_file(&path);
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "[2, 3]\n[3, 3]\n4 [4]\n".repeat(700)
    );
}

/// A variable of a function that is called like a builtin hides that builtin
/// there, not in the rest of the program.
#[test]
fn a_variable_named_like_a_builtin_leaves_the_builtin_to_others() {
    check(&[Case {
        source: "def f(text: String): Int = { val tail = text; length(tail) }\n\
                 val xs = [1L 2L]\n\
                 println(f(\"abc\"))\n\
                 println(tail(xs))",
        expect: Expect::Value("3\n[2]\n()"),
        ..Case::DEFAULT
    }]);
}

/// Nothing of the text gets to the device. With threads, x86-64 took every
/// write for a success.
#[cfg(target_os = "linux")]
#[test]
fn a_program_with_threads_notices_a_full_disk() {
    let output = Command::new(klassic_bin())
        .args([
            "-e",
            "thread(() => 1); sleep(20); FileOutput#write(\"/dev/full\", \"text\")",
        ])
        .output()
        .expect("klassic should run");
    assert!(!output.status.success());
    let message = String::from_utf8_lossy(&output.stderr);
    assert!(
        message.contains("FileOutput#write failed to write file"),
        "{message}"
    );
}

#[test]
fn operators_of_own_types_say_which_method_they_need() {
    let record = "record V { x: Int }\n";
    for (rest, message) in [
        (
            "V { x = 1 } + V { x = 2 }",
            "got V -- an extension method `plus` for it would be used here",
        ),
        (
            "extension (this: V) { def plus(o: V): V = o }\nV { x = 1 } + 2",
            "expected V, found Int",
        ),
        (
            "extension (this: V) { def dividedBy(o: V, n: Int): V = o }\nV { x = 1 } / V { x = 2 }",
            "the operator needs a method `dividedBy` with one parameter, but that of V has 2",
        ),
        (
            "extension (this: V) { def compare(o: V): String = \"\" }\nV { x = 1 } < V { x = 2 }",
            "expected Int, found String",
        ),
        (
            "extension (this: V) { def plus(o: V): V = o }\ndef sub(a, b) = a - b\nsub(V { x = 1 }, V { x = 2 })",
            "missing instance for Num<V>",
        ),
    ] {
        let output = run_expression(&format!("{record}{rest}"), false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{rest}: {stderr}"
        );
    }
}

#[test]
fn a_type_can_say_how_it_is_shown_within_limits() {
    for (source, message) in [
        (
            "record V { x: Int }\nextension (this: V) { def toString(): Int = 3 }",
            "expected String, found Int",
        ),
        (
            "record V { x: Int }\nextension (this: V) { def toString(n: Int): String = \"\" }",
            "takes no parameters",
        ),
        (
            "record V<a> { x: a }\nextension <a>(this: V<a>) { def toString(): String = \"\" }",
            "a type with type parameters cannot have a `toString`",
        ),
        (
            "extension (this: Int) { def toString(): String = \"\" }",
            "`Int` has a method `toString` already",
        ),
        (
            "mutable n = 1\nrecord V { x: Int }\nextension (this: V) { def toString(): String = \"#{n}\" }\nprintln(V { x = 1 })",
            "reads `n`, a variable outside of functions",
        ),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

#[test]
fn types_that_never_stop_growing_are_refused() {
    for source in [
        "enum G<a> { case Z; case S(x: a, g: G<List<a>>) }\nprintln(S(1, Z))",
        "enum G<a> { case Z; case S(x: a, g: () => G<(a, a)>) }\nprintln(1)",
        "record G<a> { x: a; h: H<List<a>>? }\nrecord H<a> { g: G<a>? }\nprintln(1)",
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success()
                && stderr.contains(":1:1: `G` contains itself at types that never stop growing"),
            "{source}: {stderr}"
        );
    }
    // Arguments in another order come back to where they began.
    let source = "record P<a, b> { x: a; other: P<b, a>? }\nval p: P<Int, String> = P { x = 1; other = P { x = \"a\"; other = null } }\nprintln(p)";
    let output = run_expression(source, false);
    assert!(
        String::from_utf8_lossy(&output.stdout)
            .starts_with("P { x = 1; other = P { x = a; other = null } }\n")
    );
}

#[test]
fn shorter_null_tests_say_what_is_wrong() {
    for (source, message) in [
        ("1 ?? 2", ":1:1: this is never null, its type is Int"),
        (
            "val s = \"a\"\ns?.length()",
            ":2:1: this is never null, its type is String",
        ),
        (
            "val x: Int? = 1\nx ?? \"a\"",
            ":2:6: type mismatch: expected Int, found String",
        ),
        (
            "val x: String? = \"a\"\nx?.foo",
            ":2:1: no method or field `foo` on String",
        ),
        (
            "val x: String? = \"a\"\nx?.length() + 1",
            ":2:1: this may be null, its type is Int?",
        ),
        (
            "val x: Int? = 1\nx ?: 2",
            ":2:3: write `x ?? other` for a value to take instead of `null`",
        ),
        ("val x: Int? = 1\nx ??", "expected"),
        ("val x: Int? = 1\nx? ?0", ":2:2:"),
    ] {
        let output = run_expression(source, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(
            !output.status.success() && stderr.contains(message),
            "{source}: {stderr}"
        );
    }
}

/// Functions without calls to arrange are passed over while the arguments of
/// method calls are put in order. Their mistakes are reported all the same, and
/// what they decide about other types still counts.
#[test]
fn arranging_method_calls_overlooks_no_function() {
    let tell = "extension (this: Int) { def tell(n: Int = 7): Int = n + this }\n";
    let output = run_expression(
        &format!(
            "{tell}def bad(): Int = \"x\"\nprintln(3.tell())\n\
             def worse(): String = 4.tell()\ndef third(a: Int): Int = a.nothing()"
        ),
        false,
    );
    let stderr = String::from_utf8_lossy(&output.stderr);
    let places: Vec<_> = [":2:18:", ":4:23:", ":5:26:"]
        .iter()
        .map(|place| stderr.find(place))
        .collect();
    assert!(
        !output.status.success() && places.iter().all(Option::is_some) && places.is_sorted(),
        "{stderr}"
    );
    assert_eq!(
        value_of(&format!(
            "{tell}mutable cache = []\n\
             extension (this: String) {{ def keep(x) = {{ cache = [x]; 1 }} }}\n\
             def fill(): Int = \"a\".keep(4)\nfill()\ncache.at(0).tell()"
        )),
        "11"
    );
}
