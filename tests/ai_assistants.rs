//! What Klassic has for AI assistants: `klassic mcp`, driven the way a client
//! does it, `klassic guide`, and the plugins in `plugins/klassic`.

use std::fs;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::time::{Duration, Instant};

const MODERN: &str = "\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}";

struct Client {
    server: Child,
    input: Option<ChildStdin>,
    output: BufReader<ChildStdout>,
    directory: PathBuf,
    requests: usize,
}

fn quoted(text: &str) -> String {
    let escaped = text
        .replace('\\', "\\\\")
        .replace('"', "\\\"")
        .replace('\n', "\\n");
    format!("\"{escaped}\"")
}

impl Client {
    fn new(name: &str, files: &[(&str, &str)]) -> Self {
        let directory =
            std::env::temp_dir().join(format!("klassic-mcp-{}-{name}", std::process::id()));
        fs::create_dir_all(&directory).expect("directory");
        for (path, text) in files {
            fs::write(directory.join(path), text).expect("file");
        }
        let mut server = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .arg("mcp")
            .current_dir(&directory)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .spawn()
            .expect("the server should start");
        Self {
            input: server.stdin.take(),
            output: BufReader::new(server.stdout.take().expect("piped")),
            server,
            directory,
            requests: 0,
        }
    }

    fn send(&mut self, message: &str) {
        let input = self.input.as_mut().expect("open");
        writeln!(input, "{message}").expect("a message");
        input.flush().expect("a message");
    }

    fn receive(&mut self) -> String {
        let mut line = String::new();
        assert!(self.output.read_line(&mut line).expect("an answer") > 0);
        line.trim_end().to_owned()
    }

    /// Send a request and say which number it has.
    fn begin(&mut self, method: &str, params: &str) -> usize {
        self.requests += 1;
        let id = self.requests;
        self.send(&format!(
            "{{\"jsonrpc\":\"2.0\",\"id\":{id},\"method\":\"{method}\",\"params\":{{{params}}}}}"
        ));
        id
    }

    fn request(&mut self, method: &str, params: &str) -> String {
        let id = self.begin(method, params);
        let answer = self.receive();
        assert!(answer.contains(&format!("\"id\":{id},")), "{answer}");
        answer
    }

    fn call(&mut self, tool: &str, arguments: &str) -> String {
        self.request(
            "tools/call",
            &format!("\"name\":\"{tool}\",\"arguments\":{{{arguments}}}"),
        )
    }

    /// The answer to a call that has to go well.
    fn good(&mut self, tool: &str, arguments: &str) -> String {
        let answer = self.call(tool, arguments);
        assert!(answer.contains("\"isError\":false"), "{answer}");
        answer
    }

    /// The answer to a call that has to report a failure.
    fn bad(&mut self, tool: &str, arguments: &str) -> String {
        let answer = self.call(tool, arguments);
        assert!(answer.contains("\"isError\":true"), "{answer}");
        answer
    }

    fn text(&self, file: &str) -> String {
        fs::read_to_string(self.directory.join(file)).expect("file")
    }
}

impl Drop for Client {
    fn drop(&mut self) {
        drop(self.input.take());
        let _ = self.server.wait();
        let _ = fs::remove_dir_all(&self.directory);
    }
}

fn has(text: &str, part: &str) {
    assert!(text.contains(part), "no {part:?} in {text}");
}

#[test]
fn both_kinds_of_the_protocol_are_answered() {
    let mut client = Client::new("versions", &[]);
    let found = client.request("server/discover", MODERN);
    has(
        &found,
        "\"supportedVersions\":[\"2026-07-28\",\"2025-11-25\"",
    );
    has(&found, "\"resultType\":\"complete\"");
    has(&found, "topic `guide`");
    let tools = client.request("tools/list", MODERN);
    for part in [
        "\"ttlMs\":",
        "\"cacheScope\":",
        "\"resultType\":\"complete\"",
    ] {
        has(&tools, part);
    }
    for tool in ["check", "docs", "fix", "rename", "run", "test"] {
        has(&tools, &format!("\"name\":\"{tool}\""));
    }
    let unknown = MODERN.replace("2026-07-28", "1900-01-01");
    has(&client.request("tools/list", &unknown), "\"code\":-32022");

    let started = client.request("initialize", "\"protocolVersion\":\"2025-06-18\"");
    has(&started, "\"protocolVersion\":\"2025-06-18\"");
    client.send("{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}");
    let started = client.request("initialize", "\"protocolVersion\":\"1900-01-01\"");
    has(&started, "\"protocolVersion\":\"2025-11-25\"");
    let tools = client.request("tools/list", "");
    assert!(!tools.contains("resultType"), "{tools}");
    has(&client.request("ping", ""), "\"result\":{}");
    has(&client.request("nothing/known", ""), "\"code\":-32601");
    client.send("not JSON");
    has(&client.receive(), "\"code\":-32700");
}

#[test]
fn tools_check_fix_and_rename() {
    let program = "val xs=\"a\"\nprintln(xs.toBytes())\nprntln(xs)\nval q:Int=\"a\"\n";
    let tests = "def total(a: Int): Int = a\n\
         @test def good() = assertResult(1)(total(1))\n\
         @test def bad() = assertResult(1)(total(2))\n";
    let mut client = Client::new("edit", &[("a.kl", program), ("t.kl", tests)]);
    let checked = client.good("check", "\"paths\":[\"a.kl\"]");
    has(&checked, "a.kl:2:9: error: no method or field `toBytes`");
    has(&checked, "Import `std.bytes` (`fix` does it)");
    has(&checked, "a.kl:4:11: error: type mismatch");
    assert_eq!(client.text("a.kl"), program);

    let fixed = client.good("fix", "\"paths\":[\"a.kl\"]");
    has(&fixed, "a.kl:3: Change it to `println`");
    has(&fixed, "type mismatch");
    assert!(!fixed.contains("toBytes"), "{fixed}");
    let expected = "import std.bytes\nval xs = \"a\"\nprintln(xs.toBytes())\nprintln(xs)\n\
         val q: Int = \"a\"\n";
    assert_eq!(client.text("a.kl"), expected);

    has(
        &client.good("check", "\"source\":\"println(1)\""),
        "no problems",
    );
    let tested = client.bad("test", "\"paths\":[\"t.kl\"]");
    has(&tested, "expected 1 but got 2");
    has(&tested, "1 passed, 1 failed");
    let place = "\"path\":\"t.kl\",\"line\":1,\"old\":\"total\"";
    client.good("rename", &format!("{place},\"new\":\"sum\""));
    assert_eq!(client.text("t.kl"), tests.replace("total", "sum"));
    client.bad("rename", &format!("{place},\"new\":\"val\""));
    has(&client.call("nothing", ""), "\"code\":-32602");
}

#[test]
fn tools_look_things_up() {
    let mut client = Client::new("docs", &[]);
    has(&client.good("docs", ""), "std.list: ");
    has(
        &client.good("docs", "\"topic\":\"guide\""),
        "# Klassic in one page",
    );
    has(
        &client.good("docs", "\"topic\":\"std.map\""),
        "def get(key) // (Key) => Value?",
    );
    has(
        &client.good("docs", "\"topic\":\"builtins\""),
        "def println(value: 'a): Unit  // ",
    );
    let found = client.good("docs", "\"search\":\"sort by\"");
    has(&found, "\"text\":\"std.list: def sortBy<A, Key>(");
    has(
        &client.bad("docs", "\"topic\":\"std.nothing\""),
        "there is no `std.nothing`",
    );
}

#[test]
fn programs_run_and_are_stopped() {
    let mut client = Client::new("run", &[]);
    has(
        &client.good("run", "\"source\":\"println(1 + 2)\""),
        "\"text\":\"3\\n",
    );
    let source = "printlnError(\"x\")\nprintln(CommandLine#args())\nprintln(stdin())\nexit(3)";
    let answer = client.bad(
        "run",
        &format!(
            "\"source\":{},\"args\":[\"a\"],\"stdin\":\"hey\"",
            quoted(source)
        ),
    );
    for part in ["[a]\\nhey", "[stderr]\\nx", "[exit status: 3]"] {
        has(&answer, part);
    }
    has(
        &client.bad("run", "\"source\":\"val x: Int = true\""),
        "it does not compile",
    );

    let endless = "\"source\":\"while(true) { }\"";
    let answer = client.bad("run", &format!("{endless},\"timeout\":1"));
    has(&answer, "[stopped after 1 s]");

    // Another request is answered meanwhile, a cancelled one never.
    let begun = Instant::now();
    let arguments = format!("\"name\":\"run\",\"arguments\":{{{endless},\"timeout\":600}}");
    let id = client.begin("tools/call", &arguments);
    client.request("ping", "");
    client.send(&format!(
        "{{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\
         \"params\":{{\"requestId\":{id}}}}}"
    ));
    client.good("run", "\"source\":\"println(1)\"");
    // The end of the input stops what runs.
    client.begin("tools/call", &arguments);
    drop(client);
    assert!(begun.elapsed() < Duration::from_secs(300));
}

/// A line `println(...)  // text` of the guide prints `text`.
#[test]
fn the_guide_tells_the_truth() {
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg("guide")
        .output()
        .expect("klassic should run");
    let guide = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
    let directory = std::env::temp_dir().join(format!("klassic-guide-{}", std::process::id()));
    fs::create_dir_all(&directory).expect("directory");
    let mut count = 0;
    for block in guide.split("```klassic\n").skip(1) {
        let source = block.split("```").next().unwrap_or_default();
        let file = directory.join("block.kl");
        fs::write(&file, source).expect("file");
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .arg(&file)
            .output()
            .expect("klassic should run");
        let errors = String::from_utf8_lossy(&output.stderr);
        assert!(output.status.success(), "{source}\n{errors}");
        let expected: Vec<&str> = source
            .lines()
            .filter(|line| line.contains("println("))
            .filter_map(|line| Some(line.rsplit_once("// ")?.1))
            .collect();
        let printed = String::from_utf8_lossy(&output.stdout);
        assert_eq!(printed.lines().collect::<Vec<_>>(), expected, "{source}");
        count += 1;
    }
    let _ = fs::remove_dir_all(&directory);
    assert!(count >= 7, "only {count} blocks");
}

/// An assistant keeps the plugin it has until the version changes.
#[test]
fn plugins_have_the_version_of_the_compiler() {
    let plugin = Path::new(env!("CARGO_MANIFEST_DIR")).join("plugins/klassic");
    for assistant in ["claude", "codex", "antigravity"] {
        let manifest = plugin.join(format!(".{assistant}-plugin/plugin.json"));
        let text = fs::read_to_string(&manifest).expect("manifest");
        has(
            &text,
            &format!("\"version\": \"{}\"", env!("CARGO_PKG_VERSION")),
        );
    }
}
