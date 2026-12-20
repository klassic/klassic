use std::fs;
use std::process::Command;

struct Script(tempfile::TempDir);

impl Script {
    fn build(source: &str) -> Self {
        let dir = tempfile::tempdir().unwrap();
        fs::write(dir.path().join("main.kl"), source).unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .current_dir(dir.path())
            .args([
                "build",
                "main.kl",
                "--gc-hard-max=33554432",
                "-o",
                "app.exe",
            ])
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        Self(dir)
    }

    fn run(&self, input: &str, expected: &str, native: bool) {
        fs::write(self.0.path().join("input.json"), input).unwrap();
        let mut cmd = if native {
            Command::new(self.0.path().join("app.exe"))
        } else {
            let mut cmd = Command::new(env!("CARGO_BIN_EXE_klassic"));
            cmd.args(["run", "main.kl"]);
            cmd
        };
        let out = cmd.current_dir(self.0.path()).output().unwrap();
        assert!(
            out.status.success(),
            "native={native}: {}",
            String::from_utf8_lossy(&out.stderr)
        );
        assert_eq!(
            String::from_utf8(out.stdout).unwrap(),
            expected,
            "native={native}"
        );
    }

    fn both(&self, input: &str, expected: &str) {
        self.run(input, expected, false);
        self.run(input, expected, true);
    }
}

#[test]
fn mutable_builder_contents_survive_snapshots_clear_and_collections() {
    let script = Script::build(
        r#"import std.builder.{stringBuilder}
import std.file.{readAll}
val b = stringBuilder()
val other = stringBuilder()
val input = readAll("input.json")
val n = length(input)
mutable i = 0
while (i < n) {
  b.append(substring(input, i, i + 1))
  i += 1
}
val snapshot = b.build()
other.append("ok")
b.append("")
b.append("!")
println(b.length() == n + 1)
println(b.build() == input + "!")
b.clear()
println(b.length())
println(b.build() == "")
println(snapshot == input)
println(other.build())"#,
    );
    let expected = "true\ntrue\n0\ntrue\ntrue\nok\n";
    script.both("", expected);
    script.both(&"a東京🙂".repeat(50), expected);
    script.run(&"0123456789".repeat(4800), expected, true);
}

#[test]
fn json_long_strings_sequences_and_checked_integers() {
    let script = Script::build(
        r#"import std.json.{parse,stringify}
import std.file.{readAll}
parse(readAll("input.json")) match {
  case Ok(root) => println(stringify(root))
  case Err(e) => println(e)
}"#,
    );
    for document in [
        format!("\"{}\"", "a".repeat(16000)),
        format!("\"{}\"", "\\n".repeat(1500)),
        format!("[{}0]", "1,".repeat(512)),
        format!(
            "{{{}}}",
            (0..300)
                .map(|i| format!("\"k{i}\":{i}"))
                .collect::<Vec<_>>()
                .join(",")
        ),
        "[-9223372036854775808,9223372036854775807]".into(),
    ] {
        script.both(&document, &format!("{document}\n"));
    }
    for (input, expected) in [
        ("-01", "leading zero at position 2\n"),
        (
            "9223372036854775808",
            "integer out of range at position 18\n",
        ),
        (
            "-9223372036854775809",
            "integer out of range at position 19\n",
        ),
        ("\"a\nb\"", "unescaped control character at position 2\n"),
        ("[1,]", "unexpected character `]` at position 3\n"),
        ("{\"a\":1,}", "expected object key at position 7\n"),
    ] {
        script.both(input, expected)
    }
}

#[test]
fn json_pointers_distinguish_missing_null_duplicates_and_type_errors() {
    let script = Script::build(
        r#"import std.json.{parse,stringify,jsonAt,jsonStringAt,jsonIntAt,jsonBoolAt,jsonArraySizeAt}
import std.file.{readAll}
def show(doc: Json, path: String): String = jsonAt(doc, path) match {
  case Ok(v) => stringify(v)
  case Err(e) => e
}
parse(readAll("input.json")) match {
  case Ok(doc) => {
    println(show(doc, "/"))
    println(show(doc, "/a~1b/~01"))
    println(show(doc, "/missing"))
    println(show(doc, "/duplicate"))
    println(show(doc, "/ports/01"))
    println(show(doc, "/ports/9999999999999999999999999999"))
    println(show(doc, "/bad~2"))
    jsonIntAt(doc,"/ports/1") match { case Ok(n) => println(n); case Err(e) => println(e) }
    jsonArraySizeAt(doc,"/ports") match { case Ok(n) => println(n); case Err(e) => println(e) }
    jsonStringAt(doc,"/host") match { case Ok(s) => println(s); case Err(e) => println(e) }
    jsonBoolAt(doc,"/active") match { case Ok(b) => println(b); case Err(e) => println(e) }
    jsonIntAt(doc,"/host") match { case Ok(n) => println(n); case Err(e) => println(e) }
  }
  case Err(e) => println(e)
}"#,
    );
    script.both(r#"{"":0,"a/b":{"~1":null},"duplicate":1,"duplicate":2,"ports":[80,443],"active":false,"host":"東京"}"#,
        "0\nnull\nmissing key at /missing\nduplicate key at /duplicate\ninvalid array index at /ports/01\narray index out of bounds at /ports/9999999999999999999999999999\ninvalid JSON pointer escape at position 4\n443\n2\n東京\nfalse\nexpected integer at /host\n");
}
