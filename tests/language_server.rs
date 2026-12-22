//! `klassic lsp`, driven the way an editor does it. The answers are compared
//! as text; what is in them is covered by looking for its parts.

use std::fs;
use std::io::{BufRead, BufReader, Read, Write};
use std::path::PathBuf;
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};

struct Editor {
    server: Child,
    input: Option<ChildStdin>,
    output: BufReader<ChildStdout>,
    directory: PathBuf,
    requests: usize,
    /// The `publishDiagnostics` that came while waiting for an answer.
    published: Vec<String>,
}

fn quoted(text: &str) -> String {
    let escaped = text
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n");
    format!("\"{escaped}\"")
}

impl Editor {
    fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let directory =
            std::env::temp_dir().join(format!("klassic-lsp-{}-{name}", std::process::id()));
        for (path, text) in files {
            let path = directory.join(path);
            fs::create_dir_all(path.parent().expect("a directory")).expect("directory");
            fs::write(path, text).expect("file");
        }
        fs::create_dir_all(&directory).expect("directory");
        let mut server = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .arg("lsp")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("the server should start");
        let input = server.stdin.take();
        let output = BufReader::new(server.stdout.take().expect("piped"));
        let mut editor = Self {
            server,
            input,
            output,
            directory,
            requests: 0,
            published: Vec::new(),
        };
        let started = editor.request("initialize", "{}");
        assert!(started.contains("\"hoverProvider\":true"), "{started}");
        editor.notify("initialized", "{}");
        editor
    }

    fn uri(&self, file: &str) -> String {
        let path = self.directory.join(file).display().to_string();
        let path = path.replace('\\', "/");
        let root = if path.starts_with('/') { "" } else { "/" };
        format!("file://{root}{path}")
    }

    fn send(&mut self, body: &str) {
        let input = self.input.as_mut().expect("open");
        write!(input, "Content-Length: {}\r\n\r\n{body}", body.len()).expect("a message");
        input.flush().expect("a message");
    }

    fn receive(&mut self) -> String {
        let mut length = 0;
        loop {
            let mut line = String::new();
            assert!(self.output.read_line(&mut line).expect("a header") > 0);
            if line.trim().is_empty() {
                break;
            }
            if let Some(value) = line.strip_prefix("Content-Length: ") {
                length = value.trim().parse().expect("a length");
            }
        }
        let mut body = vec![0; length];
        self.output.read_exact(&mut body).expect("a body");
        String::from_utf8(body).expect("UTF-8")
    }

    fn notify(&mut self, method: &str, params: &str) {
        self.send(&format!(
            "{{\"jsonrpc\":\"2.0\",\"method\":\"{method}\",\"params\":{params}}}"
        ));
    }

    fn request(&mut self, method: &str, params: &str) -> String {
        self.requests += 1;
        let id = self.requests;
        self.send(&format!(
            "{{\"jsonrpc\":\"2.0\",\"id\":{id},\"method\":\"{method}\",\"params\":{params}}}"
        ));
        loop {
            let message = self.receive();
            if message.contains("textDocument/publishDiagnostics") {
                self.published.push(message);
            } else {
                assert!(message.contains(&format!("\"id\":{id},")), "{message}");
                return message;
            }
        }
    }

    /// Open `file` with the text of `marked` and ask about the place that
    /// `|` marks in it.
    fn ask(&mut self, method: &str, file: &str, marked: &str) -> String {
        let offset = marked.find('|').expect("a mark");
        let text = marked.replacen('|', "", 1);
        let line = text[..offset].matches('\n').count();
        let start = text[..offset].rfind('\n').map_or(0, |end| end + 1);
        let character = text[start..offset].encode_utf16().count();
        self.open(file, &text);
        let uri = self.uri(file);
        self.request(
            &format!("textDocument/{method}"),
            &format!(
                "{{\"textDocument\":{{\"uri\":\"{uri}\"}},\
                 \"position\":{{\"line\":{line},\"character\":{character}}}}}"
            ),
        )
    }

    fn open(&mut self, file: &str, text: &str) {
        let uri = self.uri(file);
        self.notify(
            "textDocument/didOpen",
            &format!(
                "{{\"textDocument\":{{\"uri\":\"{uri}\",\"text\":{}}}}}",
                quoted(text)
            ),
        );
    }

    /// What the server says about `text` on its own.
    fn problems(&mut self, file: &str, text: &str) -> String {
        self.published.clear();
        self.open(file, text);
        self.receive()
    }
}

impl Drop for Editor {
    fn drop(&mut self) {
        drop(self.input.take());
        let _ = self.server.wait();
        let _ = fs::remove_dir_all(&self.directory);
    }
}

const MODULE: &str = "module util.text\n\n// Loud.\ndef shout(s: String): String = s + \"!\"\n";

#[test]
fn it_reports_problems_as_they_come_and_go() {
    let mut editor = Editor::new("problems", &[("util/text.kl", MODULE)]);
    let wrong = editor.problems("a.kl", "val a = \"あ😀\" + x\nval n: Int = \"s\"\n");
    for part in [
        "{\"range\":{\"start\":{\"line\":0,\"character\":16},\"end\":{\"line\":0,\"character\":17}},\
         \"severity\":1,\"source\":\"klassic\",\"message\":\"undefined variable `x`\"}",
        "{\"line\":1,\"character\":13}",
    ] {
        assert!(wrong.contains(part), "{wrong}");
    }
    let good = editor.problems("a.kl", "import util.text.{shout}\nprintln(shout(\"a\"))\n");
    assert!(good.contains("\"diagnostics\":[]"), "{good}");
    let warned = editor.problems("a.kl", "@deprecated(\"no\") def f() = 1\nf()\n");
    assert!(warned.contains("\"severity\":2"), "{warned}");

    fs::write(
        editor.directory.join("util/text.kl"),
        "module util.text\ndef shout(s: String): String = nope\n",
    )
    .expect("module");
    let inside = editor.problems("a.kl", "\nimport util.text.{shout}\nshout(\"a\")\n");
    assert!(
        inside.contains("in `util.text`: undefined variable `nope`")
            && inside.contains("\"start\":{\"line\":1,\"character\":0}"),
        "{inside}"
    );
}

#[test]
fn it_shows_types_and_comments() {
    let mut editor = Editor::new("hover", &[("util/text.kl", MODULE)]);
    for (marked, expected) in [
        ("val xs = [1.5]\n|xs", "xs: List<Double>"),
        ("val |xs = [1.5]", "xs: List<Double>"),
        ("def f(a, b: Int) = |a + b", "a: Int"),
        ("def f(|a, b: Int) = a + b", "a: Int"),
        (
            "// Adds.\n// Twice.\ndef f(a: Int) = a\n|f(1)",
            "def f: (Int) => Int\\n```\\n\\nAdds.\\nTwice.",
        ),
        (
            "import util.text.{shout}\n|shout(\"\")",
            "def shout: (String) => String\\n```\\n\\nLoud.",
        ),
        (
            "import std.list\n[1].|take(1)",
            "def take: (Int) => List<Int>",
        ),
        ("record P { x: Int }\nval p = #|P(1)", "record P { x: Int }"),
        ("record P { x: Int }\n#P(1).|x", "x: Int"),
        ("foreach(i in [\"a\"]) println(\"#{|i}\")", "i: String"),
        // A mistake elsewhere does not matter.
        ("val y = nope\nval x = 1\n|x", "x: Int"),
    ] {
        let shown = editor.ask("hover", "a.kl", marked);
        assert!(shown.contains(expected), "{marked}: {shown}");
    }
    let nothing = editor.ask("hover", "a.kl", "1 |+ 2");
    assert!(nothing.contains("\"result\":null"), "{nothing}");
}

#[test]
fn it_finds_declarations_here_and_in_modules() {
    let mut editor = Editor::new("definition", &[("util/text.kl", MODULE)]);
    let here = editor.ask("definition", "a.kl", "def f() = 1\n{ |f() }");
    assert!(
        here.contains("a.kl\"") && here.contains("\"start\":{\"line\":0,\"character\":4}"),
        "{here}"
    );
    for marked in [
        "import util.text.{shout}\n|shout(\"\")",
        "import util.text as T\nT.|shout(\"\")",
    ] {
        let there = editor.ask("definition", "a.kl", marked);
        assert!(
            there.contains("util/text.kl\"")
                && there.contains("\"start\":{\"line\":3,\"character\":4}"),
            "{marked}: {there}"
        );
    }
}

#[test]
fn it_completes_names_and_members() {
    let mut editor = Editor::new("completion", &[("util/text.kl", MODULE)]);
    for (marked, expected, unexpected) in [
        (
            "record P { xx: Int }\nval p = #P(1)\np.|",
            "\"xx\"",
            "\"yy\"",
        ),
        // Unfinished in several ways.
        (
            "def f(s: String) = {\n  if(s.|",
            "\"toUpperCase\"",
            "\"foldLeft\"",
        ),
        ("println(\"#{[1].|", "\"foldLeft\"", "\"toUpperCase\""),
        (
            "import std.list\nprintln([1].ta|)\nval z = 1",
            "\"takeWhile\"",
            "\"z\"",
        ),
        ("val one = 1\n{ val two = 2 }\no|", "\"one\"", "\"two\""),
        ("import util.text.{shout}\ns|", "\"shout\"", "\"__here\""),
        ("import std.l|", "\"list\"", "\"std.list\""),
        ("import std.math.{|", "\"clamp\"", "\"foldLeft\""),
        ("import std.math as M\nM.|", "\"clamp\"", "\"M\""),
        ("val m = Map#g|", "\"Map#getOrElse\"", "\"Set#add\""),
    ] {
        let offered = editor.ask("completion", "a.kl", marked);
        assert!(offered.contains(expected), "{marked}: {offered}");
        assert!(!offered.contains(unexpected), "{marked}: {offered}");
    }
}

#[test]
fn it_formats_lists_symbols_and_shuts_down() {
    let mut editor = Editor::new("format", &[]);
    editor.open("a.kl", "val a = 1\nval  b=2\ndef c() = 3\n");
    let document = format!(
        "{{\"textDocument\":{{\"uri\":\"{}\"}}}}",
        editor.uri("a.kl")
    );
    let edits = editor.request("textDocument/formatting", &document);
    assert!(
        edits.contains(
            "[{\"range\":{\"start\":{\"line\":1,\"character\":0},\
             \"end\":{\"line\":2,\"character\":0}},\"newText\":\"val b = 2\\n\"}]"
        ),
        "{edits}"
    );
    let symbols = editor.request("textDocument/documentSymbol", &document);
    for name in ["a", "b", "c"] {
        assert!(
            symbols.contains(&format!("\"name\":\"{name}\"")),
            "{symbols}"
        );
    }
    let unknown = editor.request("textDocument/unheardOf", "{}");
    assert!(unknown.contains("\"code\":-32601"), "{unknown}");
    editor.request("shutdown", "null");
    editor.notify("exit", "null");
    assert!(editor.server.wait().expect("an end").success());
}
