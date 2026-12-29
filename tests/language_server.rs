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
        // An editor may know a folder by a link.
        #[cfg(unix)]
        let directory = {
            let link = directory.join("link");
            std::os::unix::fs::symlink(&directory, &link).expect("a link");
            link
        };
        let mut server = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .arg("lsp")
            // Where it puts copies of the standard library.
            .env("XDG_CACHE_HOME", &directory)
            .env("LOCALAPPDATA", &directory)
            .env("HOME", &directory)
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
        let folder = editor.uri("");
        let started = editor.request("initialize", &format!("{{\"rootUri\":\"{folder}\"}}"));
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
        let real = fs::canonicalize(&self.directory);
        let _ = fs::remove_dir_all(real.as_ref().unwrap_or(&self.directory));
    }
}

const MODULE: &str =
    "module util.text\n\n// Loud.\nexport def shout(s: String): String = s + \"!\"\n";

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
        "module util.text\nexport def shout(s: String): String = nope\n",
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
        ("record P { x: Int }\nP { x = 1 }.|x", "x: Int"),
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
                && there.contains("\"start\":{\"line\":3,\"character\":11}"),
            "{marked}: {there}"
        );
    }
}

#[test]
fn it_completes_names_and_members() {
    let mut editor = Editor::new("completion", &[("util/text.kl", MODULE)]);
    for (marked, expected, unexpected) in [
        (
            "record P { xx: Int }\nval p = P { xx = 1 }\np.|",
            "\"xx\"",
            "\"yy\"",
        ),
        (
            "record P { xx: Int }\nval p: P? = #P(1)\nprintln(p?.|)",
            "\"xx\"",
            "\"p\"",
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
        (
            "val x = 1; import /* note */ util . t|",
            "\"text\"",
            "\"util.text\"",
        ),
        ("import util . text . {\n  |", "\"shout\"", "\"foldLeft\""),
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

/// How an edit is written in an answer: on `line`, from one column to another,
/// all counted from 0.
fn edit(line: usize, from: usize, to: usize, text: &str) -> String {
    format!("{{{},\"newText\":{}}}", place(line, from, to), quoted(text))
}

fn place(line: usize, from: usize, to: usize) -> String {
    format!(
        "\"range\":{{\"start\":{{\"line\":{line},\"character\":{from}}},\
         \"end\":{{\"line\":{line},\"character\":{to}}}}}"
    )
}

fn assert_has(answer: &str, parts: &[String]) {
    for part in parts {
        assert!(answer.contains(part), "{part}\nis not in\n{answer}");
    }
}

const SHAPES: &str = "\
module lib.shapes
export {
  record Shape { width: Int; height: Int }
  enum Side { case Top; case Rim(at: Int) }
  typeclass Named<'a> where { nameOf: ('a) => String }
  def area(shape: Shape, times: Int = 1): Int = shape.width * shape.height * times
  extension (this: Shape) { def wider(by: Int) = this.copy(width = this.width + by) }
}
";

const DRAWING: &str = "\
import lib.shapes
record Other { width: Int }
instance Named<Shape> where { def nameOf(s: Shape): String = \"shape\" }
val shape = Shape { width = 1; height = 2 }
println(area(shape, times = 3))
println(shape.wider(by = 1).width + Other { width = 1 }.width)
println(Rim(2) match { case Rim(w) => w; case Top => 0 })
println(nameOf(shape))
";

impl Editor {
    fn ask_with(&mut self, method: &str, file: &str, marked: &str, more: &str) -> String {
        self.open(file, &marked.replacen('|', "", 1));
        let offset = marked.find('|').expect("a mark");
        let line = marked[..offset].matches('\n').count();
        let start = marked[..offset].rfind('\n').map_or(0, |end| end + 1);
        let character = marked[start..offset].encode_utf16().count();
        let uri = self.uri(file);
        self.request(
            &format!("textDocument/{method}"),
            &format!(
                "{{\"textDocument\":{{\"uri\":\"{uri}\"}},\
                 \"position\":{{\"line\":{line},\"character\":{character}}},{more}}}"
            ),
        )
    }

    fn rename(&mut self, file: &str, marked: &str, new: &str) -> String {
        self.ask_with("rename", file, marked, &format!("\"newName\":\"{new}\""))
    }

    /// The fixes for the whole of `text`.
    fn fixes(&mut self, file: &str, text: &str) -> String {
        self.open(file, text);
        let uri = self.uri(file);
        self.request(
            "textDocument/codeAction",
            &format!(
                "{{\"textDocument\":{{\"uri\":\"{uri}\"}},\"context\":{{\"diagnostics\":[]}},\
                 \"range\":{{\"start\":{{\"line\":0,\"character\":0}},\
                 \"end\":{{\"line\":999,\"character\":0}}}}}}"
            ),
        )
    }
}

#[test]
fn it_finds_uses_in_all_files() {
    let files = [("lib/shapes.kl", SHAPES), ("drawing.kl", DRAWING)];
    let mut editor = Editor::new("uses", &files);
    let library = editor.uri("lib/shapes.kl");
    let drawing = editor.uri("drawing.kl");
    let at = |uri: &str, line, from, to| format!("\"uri\":\"{uri}\",{}", place(line, from, to));

    // The width of a shape is not that of the other record.
    let marked = SHAPES.replacen("{ width", "{ wid|th", 1);
    let answer = editor.ask("references", "lib/shapes.kl", &marked);
    assert_has(
        &answer,
        &[
            at(&library, 2, 17, 22),
            at(&library, 5, 54, 59),
            at(&library, 6, 59, 64),
            at(&library, 6, 72, 77),
            at(&drawing, 3, 20, 25),
            at(&drawing, 5, 28, 33),
        ],
    );
    assert_eq!(answer.matches("\"uri\"").count(), 6, "{answer}");

    // The method of an instance is that of its class.
    let marked = DRAWING.replacen("println(nameOf", "println(name|Of", 1);
    let answer = editor.ask("references", "drawing.kl", &marked);
    assert_has(
        &answer,
        &[
            at(&library, 4, 30, 36),
            at(&drawing, 2, 34, 40),
            at(&drawing, 7, 8, 14),
        ],
    );
    let answer = editor.ask_with(
        "references",
        "drawing.kl",
        &marked,
        "\"context\":{\"includeDeclaration\":false}",
    );
    assert!(!answer.contains(&library), "{answer}");

    let marked = DRAWING.replacen("Rim(w) => w", "Rim(w) => |w", 1);
    let answer = editor.ask("documentHighlight", "drawing.kl", &marked);
    assert_has(&answer, &[place(6, 32, 33), place(6, 38, 39)]);

    let answer = editor.request("workspace/symbol", "{\"query\":\"wdr\"}");
    assert_has(&answer, &["\"wider\"".to_string(), library]);
    assert!(!answer.contains("\"area\""), "{answer}");
}

#[test]
fn it_renames_across_files() {
    let files = [("lib/shapes.kl", SHAPES), ("drawing.kl", DRAWING)];
    let mut editor = Editor::new("rename", &files);
    let library = editor.uri("lib/shapes.kl");
    let drawing = editor.uri("drawing.kl");

    let marked = SHAPES.replacen("times:", "tim|es:", 1);
    let answer = editor.rename("lib/shapes.kl", &marked, "count");
    assert_has(
        &answer,
        &[
            format!("\"{library}\":[{}", edit(5, 25, 30, "count")),
            edit(5, 77, 82, "count"),
            format!("\"{drawing}\":[{}]", edit(4, 20, 25, "count")),
        ],
    );
    let marked = DRAWING.replacen("wider", "wid|er", 1);
    let answer = editor.rename("drawing.kl", &marked, "stretched");
    assert_has(
        &answer,
        &[edit(6, 32, 37, "stretched"), edit(5, 14, 19, "stretched")],
    );
    let answer = editor.ask("prepareRename", "drawing.kl", &marked);
    assert_has(&answer, &["\"placeholder\":\"wider\"".to_string()]);
    let marked = DRAWING.replacen("Shape", "Sh|ape", 1);
    let answer = editor.rename("drawing.kl", &marked, "Box");
    assert_eq!(answer.matches("newText").count(), 6, "{answer}");
}

/// `x` in `P { x }` names a field and a variable, which get different names.
#[test]
fn it_renames_one_of_two_names_in_a_word() {
    let mut editor = Editor::new("shorthand", &[]);
    let program = "record P { x: Int }\ndef f(p: P): Int = p match { case P { x } => x }\n\
                   val x = 1\nprintln(f(P { x }))\n";
    for (at, first, others) in [
        (
            "record P { x|",
            edit(0, 11, 12, "n"),
            [(1, 38, "n = x"), (3, 14, "n = x")],
        ),
        (
            "=> x|",
            edit(1, 45, 46, "n"),
            [(1, 38, "x = n"), (1, 45, "n")],
        ),
        (
            "val x|",
            edit(2, 4, 5, "n"),
            [(3, 14, "x = n"), (2, 4, "n")],
        ),
    ] {
        let marked = program.replacen(&at.replace('|', ""), at, 1);
        let answer = editor.rename("main.kl", &marked, "n");
        assert_has(&answer, &[first]);
        assert_has(
            &answer,
            &others.map(|(line, at, text)| edit(line, at, at + 1, text)),
        );
        let count = if at.starts_with("record") { 3 } else { 2 };
        assert_eq!(answer.matches("newText").count(), count, "{answer}");
    }
}

#[test]
fn it_refuses_a_name_that_changes_the_program() {
    let mut editor = Editor::new("refused", &[("lib/shapes.kl", SHAPES)]);
    for (marked, new, reason) in [
        (
            "val a = 1\ndef f(b: Int) = |a + b",
            "b",
            "means something else",
        ),
        (
            "val a = 1\ndef f(b: Int) = a + |b",
            "a",
            "means something else",
        ),
        // `println` would be the function of the program.
        (
            "def f|(x: Int) = 1\nprintln(f(2))",
            "println",
            "means something else",
        ),
        // A pattern in small letters is a variable.
        (
            "import lib.shapes\nprintln(To|p match { case Rim(w) => w; case Top => 0 })",
            "top",
            "means something else",
        ),
        ("val a| = 1\nval b = 2\nprintln(a + b)", "b", ""),
        ("val a| = 1", "while", "is not a name"),
        ("val a| = 1", "a b", "is not a name"),
        ("print|ln(1)", "show", "no name here"),
        // Nobody says what `p` is.
        (
            "record P { x|: Int }\ndef f(p) = p.x\nprintln(f(P { x = 1 }))",
            "y",
            "is not known",
        ),
        (
            "import std.list\nprintln([1].head|Or(2))",
            "first",
            "outside",
        ),
    ] {
        let answer = editor.rename("main.kl", marked, new);
        assert!(!answer.contains("newText"), "{marked}: {answer}");
        assert!(
            answer.contains("\"error\"") && answer.contains(reason),
            "{marked}: {answer}"
        );
    }
}

#[test]
fn it_offers_fixes() {
    let shapes = SHAPES.replace(
        "module lib.shapes",
        "// geometry\nmodule /* name */ lib . shapes",
    );
    let mut editor = Editor::new("fixes", &[("lib/shapes.kl", &shapes)]);
    for (text, title, edit) in [
        (
            "prinltn(1)",
            "Change it to `println`",
            edit(0, 0, 7, "println"),
        ),
        (
            "val a = 1\nprintln(area(a))",
            "Import `area` from `lib.shapes`",
            edit(0, 0, 0, "import lib.shapes.{area}\n"),
        ),
        (
            "import std.list.{zip}\nprintln(zip([1], range(1, 2)))",
            "Import `range` from `std.list`",
            edit(0, 20, 20, ", range"),
        ),
        (
            "module m\nexport val a: Array<Byte> = \"a\".toBytes()\n",
            "Import `std.bytes`",
            edit(1, 0, 0, "\nimport std.bytes\n"),
        ),
        (
            "import std.list\nimport std.math\nprintln([1].headOr(2))",
            "Remove the import",
            "\"range\":{\"start\":{\"line\":1,\"character\":0},\
             \"end\":{\"line\":2,\"character\":0}},\"newText\":\"\""
                .to_string(),
        ),
        (
            "def f() = { val a = 1; 2 }",
            "Name it `_a`",
            edit(0, 16, 17, "_a"),
        ),
        (
            "Some(1) match { case Some(1) => 2 }",
            "Add the missing cases",
            edit(0, 33, 34, "; case Some(_) => ToDo(); case None => ToDo() "),
        ),
        (
            "Some(1) match {\n  case None => 2\n}",
            "Add the missing cases",
            edit(1, 16, 16, "\n  case Some(_) => ToDo()"),
        ),
    ] {
        let answer = editor.fixes("main.kl", text);
        assert_has(&answer, &[quoted(title), edit]);
    }
}

#[test]
fn it_shows_parameters_types_and_what_to_import() {
    let files = [("lib/shapes.kl", SHAPES), ("drawing.kl", DRAWING)];
    let mut editor = Editor::new("signature", &files);
    let head = "def area(shape: Shape, times: Int = 1): Int";
    for (marked, label, active) in [
        ("import lib.shapes\nprintln(area(|", head, 0),
        (
            "import lib.shapes\nprintln(area(Shape { width = 1; height = 2 }, |))",
            head,
            1,
        ),
        ("import lib.shapes\narea(times = |", head, 1),
        (
            "import lib.shapes\nShape { width = 1; height = 2 }.wider(|)",
            "def wider(by: Int)",
            0,
        ),
        (
            "import lib.shapes\nShape { width = 1; height = | }",
            "record Shape { width: Int; height: Int }",
            1,
        ),
        (
            "def f(g: (Int) => Int, x: Int) = 1\nf((n) => n, |)",
            "def f(g: (Int) => Int, x: Int)",
            1,
        ),
    ] {
        let answer = editor.ask("signatureHelp", "main.kl", marked);
        assert_has(
            &answer,
            &[
                format!("\"label\":{}", quoted(label)),
                format!("\"activeParameter\":{active}"),
            ],
        );
    }
    let answer = editor.ask("signatureHelp", "main.kl", "if(|");
    assert!(answer.contains("\"result\":null"), "{answer}");

    let answer = editor.ask("completion", "main.kl", "val shape = 1\nare|");
    assert_has(&answer, &[edit(0, 0, 0, "import lib.shapes.{area}\n")]);

    editor.open("main.kl", "val a = [1]\nval b: Int = 2\ndef f(x) = x + 1\n");
    let uri = editor.uri("main.kl");
    let answer = editor.request(
        "textDocument/inlayHint",
        &format!(
            "{{\"textDocument\":{{\"uri\":\"{uri}\"}},\
             \"range\":{{\"start\":{{\"line\":0,\"character\":0}},\
             \"end\":{{\"line\":3,\"character\":0}}}}}}"
        ),
    );
    assert_has(
        &answer,
        &["\": List<Int>\"".to_string(), "\": Int\"".to_string()],
    );
    assert_eq!(answer.matches("\"label\"").count(), 2, "{answer}");
}

#[test]
fn it_sees_changes_that_are_not_saved() {
    let mut editor = Editor::new(
        "unsaved",
        &[("lib/a.kl", "module lib.a\nexport def one(): Int = 1\n")],
    );
    let found = editor.problems("main.kl", "import /* note */ lib . a\nprintln(two())\n");
    assert!(found.contains("undefined variable `two`"));
    let first = editor.problems(
        "lib/a.kl",
        "// new\nmodule lib.a\nexport def two(): Int = 2\n",
    );
    let found = first + &editor.receive();
    assert_eq!(found.matches("\"diagnostics\":[]").count(), 2, "{found}");
    editor.notify(
        "textDocument/didClose",
        &format!(
            "{{\"textDocument\":{{\"uri\":\"{}\"}}}}",
            editor.uri("lib/a.kl")
        ),
    );
    let closed = editor.receive();
    assert!(closed.contains("lib/a.kl"), "{closed}");
    let restored = editor.receive();
    assert!(restored.contains("undefined variable `two`"), "{restored}");
    // To a declaration in the standard library.
    let answer = editor.ask("definition", "main.kl", "import std.list\n[1].head|Or(2)");
    assert!(answer.contains("std/list.kl"), "{answer}");
}
