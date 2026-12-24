//! `klassic mcp`: the commands of `klassic` as tools for an AI assistant,
//! through the Model Context Protocol over standard input and output.
//!
//! Every tool runs `klassic` itself in a process of its own. A program that
//! never ends, or a mistake in the compiler, ends with that process and not
//! with the server.
//!
//! The protocol comes in two kinds. Since 2026-07-28 every request says in
//! `_meta` which version it speaks. Before that a client began with
//! `initialize`. The server answers both.

use std::collections::HashMap;
use std::io::{self, BufRead, Read, Write};
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, PoisonError};
use std::time::{Duration, Instant};

use crate::json::Json;
use crate::{TemporaryExecutable, reference, unique_name};

/// The version in which each request stands for itself.
const MODERN: &str = "2026-07-28";
/// Those that begin with `initialize`, the newest first.
const LEGACY: [&str; 4] = ["2025-11-25", "2025-06-18", "2025-03-26", "2024-11-05"];

/// What a client is told about the server, for the assistant to read.
const INSTRUCTIONS: &str = "Tools for Klassic (.kl), a statically typed language that compiles to \
native code. It is not in your training data as it is now: read `docs` with topic `guide` once \
before you write any, and look library functions up with `docs` instead of guessing. After an \
edit call `fix`, which adds missing imports, corrects misspelled names, lays the file out and \
reports what is left. `run` takes a file or a piece of source.";

/// How much of the output of a program an answer holds.
const MOST_CHARACTERS: usize = 20_000;
/// How many problems it holds.
const MOST_PROBLEMS: usize = 30;

/// How long a command of `klassic` may take that runs no program.
const COMMAND_LIMIT: Duration = Duration::from_secs(300);

const USUAL_SECONDS: usize = 60;
const MOST_SECONDS: usize = 600;

type Running = Arc<Mutex<HashMap<String, Arc<AtomicBool>>>>;

pub fn serve() -> Result<(), u8> {
    let running = Running::default();
    let mut calls = Vec::new();
    for line in io::stdin().lock().lines() {
        let Ok(line) = line else {
            break;
        };
        if line.trim().is_empty() {
            continue;
        }
        let Some(message) = Json::parse(&line) else {
            send(&failure(Json::Null, -32700, "this is not JSON", None));
            continue;
        };
        let method = message.at(&["method"]).as_str().unwrap_or("").to_owned();
        let id = message.at(&["id"]).clone();
        if id == Json::Null {
            if method == "notifications/cancelled" {
                let id = message.at(&["params", "requestId"]).to_string();
                if let Some(cancelled) = lock(&running).get(&id) {
                    cancelled.store(true, Ordering::Relaxed);
                }
            }
            continue;
        }
        if method != "tools/call" {
            // An answer to a request this server never makes has no method.
            if !method.is_empty() {
                send(&answer(id, &method, message.at(&["params"])));
            }
            continue;
        }
        // Others can be answered while a program runs.
        let cancelled = Arc::new(AtomicBool::new(false));
        lock(&running).insert(id.to_string(), cancelled.clone());
        let running = running.clone();
        calls.retain(|call: &std::thread::JoinHandle<()>| !call.is_finished());
        calls.push(std::thread::spawn(move || {
            let answer = call(id.clone(), message.at(&["params"]), &cancelled);
            lock(&running).remove(&id.to_string());
            // Nobody waits for the answer to a call that was given up.
            if !cancelled.load(Ordering::Relaxed) {
                send(&answer);
            }
        }));
    }
    // The client is gone, and what runs for it has no use any more.
    for cancelled in lock(&running).values() {
        cancelled.store(true, Ordering::Relaxed);
    }
    for call in calls {
        let _ = call.join();
    }
    Ok(())
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex.lock().unwrap_or_else(PoisonError::into_inner)
}

/// Each message is a line.
fn send(message: &Json) {
    let mut output = io::stdout().lock();
    // A client that is gone also closed the input, which ends the server.
    let _ = writeln!(output, "{message}");
    let _ = output.flush();
}

fn failure(id: Json, code: i32, message: &str, data: Option<Json>) -> Json {
    let mut error = Json::object([
        ("code", Json::Number(f64::from(code))),
        ("message", message.into()),
    ]);
    if let Some(data) = data {
        error.set("data", data);
    }
    Json::object([("jsonrpc", "2.0".into()), ("id", id), ("error", error)])
}

fn success(id: Json, result: Json) -> Json {
    Json::object([("jsonrpc", "2.0".into()), ("id", id), ("result", result)])
}

fn server_info() -> Json {
    Json::object([
        ("name", "klassic".into()),
        ("version", env!("CARGO_PKG_VERSION").into()),
    ])
}

/// The version a request says it speaks, if it says so.
fn version_of(params: &Json) -> Option<&str> {
    params
        .at(&["_meta", "io.modelcontextprotocol/protocolVersion"])
        .as_str()
}

/// What a request in an unknown version is answered with.
fn refusal(id: &Json, params: &Json) -> Option<Json> {
    let requested = version_of(params).filter(|version| *version != MODERN)?;
    let data = Json::object([("supported", versions()), ("requested", requested.into())]);
    let message = "Unsupported protocol version";
    Some(failure(id.clone(), -32022, message, Some(data)))
}

fn versions() -> Json {
    let versions = std::iter::once(MODERN).chain(LEGACY);
    versions.map(Json::from).collect::<Vec<_>>().into()
}

/// Add what every result has in the version of the request.
fn finished(mut result: Json, params: &Json) -> Json {
    if version_of(params).is_some() {
        result.set("resultType", "complete".into());
        let info = Json::object([("io.modelcontextprotocol/serverInfo", server_info())]);
        result.set("_meta", info);
    }
    result
}

/// The tools stay the same as long as the server runs.
fn cacheable(mut result: Json, params: &Json) -> Json {
    if version_of(params).is_some() {
        result.set("ttlMs", 3_600_000.into());
        result.set("cacheScope", "public".into());
    }
    result
}

fn answer(id: Json, method: &str, params: &Json) -> Json {
    if let Some(refusal) = refusal(&id, params) {
        return refusal;
    }
    let capabilities = || Json::object([("tools", Json::object([]))]);
    let result = match method {
        "initialize" => {
            let wanted = params.at(&["protocolVersion"]).as_str().unwrap_or("");
            let version = LEGACY
                .into_iter()
                .find(|version| *version == wanted)
                .unwrap_or(LEGACY[0]);
            Json::object([
                ("protocolVersion", version.into()),
                ("capabilities", capabilities()),
                ("serverInfo", server_info()),
                ("instructions", INSTRUCTIONS.into()),
            ])
        }
        "server/discover" => {
            let result = Json::object([
                ("supportedVersions", versions()),
                ("capabilities", capabilities()),
                ("instructions", INSTRUCTIONS.into()),
            ]);
            cacheable(result, params)
        }
        "ping" => Json::object([]),
        "tools/list" => cacheable(Json::object([("tools", tools())]), params),
        _ => return failure(id, -32601, "method not supported", None),
    };
    success(id, finished(result, params))
}

/// A tool as the assistant sees it. Every word here is read in each session,
/// so there are few of them.
fn tool(name: &str, about: &str, reads_only: bool, required: &[&str], takes: &[&str]) -> Json {
    let parameters = takes.iter().map(|name| {
        let (kind, about) = parameter(name);
        let mut schema = Json::object([("type", kind.into())]);
        if kind == "array" {
            schema.set("items", Json::object([("type", "string".into())]));
        }
        schema.set("description", about.into());
        ((*name).to_owned(), schema)
    });
    let parameters = Json::Object(parameters.collect());
    let required: Vec<Json> = required.iter().map(|name| (*name).into()).collect();
    let mut schema = Json::object([("type", "object".into()), ("properties", parameters)]);
    if !required.is_empty() {
        schema.set("required", required.into());
    }
    schema.set("additionalProperties", false.into());
    Json::object([
        ("name", name.into()),
        ("description", about.into()),
        ("inputSchema", schema),
        (
            "annotations",
            Json::object([
                ("readOnlyHint", reads_only.into()),
                // Only a program that runs can do whatever it likes.
                ("destructiveHint", (name == "run" || name == "test").into()),
                ("openWorldHint", (name == "run" || name == "test").into()),
            ]),
        ),
    ])
}

fn parameter(name: &str) -> (&'static str, &'static str) {
    match name {
        "paths" => ("array", "files and directories"),
        "source" => ("string", "a whole program, instead of a file"),
        "path" => ("string", "the .kl file"),
        "args" => ("array", "arguments for the program"),
        "stdin" => ("string", "its standard input"),
        "timeout" => ("integer", "seconds, 60 if left out, at most 600"),
        "name" => ("string", "only tests with this text in their name"),
        "coverage" => ("boolean", "also say which lines no test ran"),
        "topic" => (
            "string",
            "`guide`, `builtins`, a module such as `std.list`, or a .kl file",
        ),
        "search" => (
            "string",
            "words that a declaration, its module or its comment has, such as `read file`",
        ),
        "line" => ("integer", "a line in which the name stands, from 1"),
        "old" => ("string", "the name"),
        "new" => ("string", "what to call it"),
        "directory" => ("string", "where to work, if not where the server runs"),
        _ => unreachable!("every parameter is described"),
    }
}

fn tools() -> Json {
    vec![
        tool(
            "check",
            "Report the errors and warnings of Klassic files or of a piece of source, \
             without running or changing anything.",
            true,
            &[],
            &["paths", "source", "directory"],
        ),
        tool(
            "docs",
            "Look up Klassic: the language on one page (topic `guide`), the declarations of a \
             module with their types, or a search over the standard library. Without arguments: \
             the list of modules.",
            true,
            &[],
            &["topic", "search", "directory"],
        ),
        tool(
            "fix",
            "Repair Klassic files after an edit: add missing imports, correct misspelled names, \
             remove unused imports, lay the files out. Reports the changes and the problems that \
             are left.",
            false,
            &["paths"],
            &["paths", "directory"],
        ),
        tool(
            "rename",
            "Give a function, variable, field, type or module member another name in every file \
             of the project. Refuses if that would break a program or change its meaning.",
            false,
            &["path", "line", "old", "new"],
            &["path", "line", "old", "new", "directory"],
        ),
        tool(
            "run",
            "Compile and run a Klassic file or a piece of source; answers its output and exit \
             status. Without either, the program of the project.",
            false,
            &[],
            &["path", "source", "args", "stdin", "timeout", "directory"],
        ),
        tool(
            "test",
            "Run the @test functions of Klassic files or directories, by default of the whole \
             directory.",
            false,
            &[],
            &["paths", "name", "coverage", "timeout", "directory"],
        ),
    ]
    .into()
}

/// What a tool answers: text, or why it could not do its work.
type Outcome = Result<String, String>;

fn call(id: Json, params: &Json, cancelled: &AtomicBool) -> Json {
    if let Some(refusal) = refusal(&id, params) {
        return refusal;
    }
    let work = Work {
        arguments: params.at(&["arguments"]),
        cancelled,
    };
    let outcome = match params.at(&["name"]).as_str().unwrap_or("") {
        "check" => work.check(),
        "docs" => work.docs(),
        "fix" => work.fix(),
        "rename" => work.rename(),
        "run" => work.run(),
        "test" => work.test(),
        name => {
            let message = format!("there is no tool `{name}`");
            return failure(id, -32602, &message, None);
        }
    };
    let (text, is_error) = match outcome {
        Ok(text) => (text, false),
        Err(text) => (text, true),
    };
    let content = Json::object([("type", "text".into()), ("text", text.into())]);
    let result = Json::object([
        ("content", vec![content].into()),
        ("isError", is_error.into()),
    ]);
    success(id, finished(result, params))
}

/// How a process ended.
struct Finished {
    output: String,
    errors: String,
    /// `None` if it was stopped.
    status: Option<std::process::ExitStatus>,
}

impl Finished {
    fn is_good(&self) -> bool {
        self.status.is_some_and(|status| status.success())
    }
}

/// What `klassic check` said.
struct Look {
    /// The changes it made.
    notes: String,
    problems: String,
}

/// One call of a tool.
struct Work<'a> {
    arguments: &'a Json,
    cancelled: &'a AtomicBool,
}

impl Work<'_> {
    fn text(&self, name: &str) -> Result<Option<&str>, String> {
        match self.arguments.at(&[name]) {
            Json::Null => Ok(None),
            Json::String(text) => Ok(Some(text)),
            _ => Err(format!("`{name}` has to be a string")),
        }
    }

    fn needed(&self, name: &str) -> Result<&str, String> {
        self.text(name)?
            .ok_or_else(|| format!("`{name}` is missing"))
    }

    fn texts(&self, name: &str) -> Result<Vec<&str>, String> {
        let wrong = || format!("`{name}` has to be a list of strings");
        match self.arguments.at(&[name]) {
            Json::Null => Ok(Vec::new()),
            Json::Array(items) => items
                .iter()
                .map(|item| item.as_str().ok_or_else(wrong))
                .collect(),
            // One is often written without the brackets.
            Json::String(text) => Ok(vec![text]),
            _ => Err(wrong()),
        }
    }

    /// Paths for a command, in which none is taken for an option.
    fn paths(&self, name: &str) -> Result<Vec<String>, String> {
        let paths = self.texts(name)?;
        Ok(paths.into_iter().map(path_argument).collect())
    }

    fn limit(&self) -> Result<Duration, String> {
        let seconds = match self.arguments.at(&["timeout"]) {
            Json::Null => USUAL_SECONDS,
            seconds => seconds
                .as_index()
                .filter(|seconds| (1..=MOST_SECONDS).contains(seconds))
                .ok_or_else(|| format!("`timeout` has to be 1 to {MOST_SECONDS} seconds"))?,
        };
        Ok(Duration::from_secs(seconds as u64))
    }

    fn klassic(
        &self,
        arguments: &[&str],
        input: &str,
        limit: Duration,
    ) -> Result<Finished, String> {
        let program = std::env::current_exe().map_err(|error| error.to_string())?;
        let mut command = Command::new(program);
        command.args(arguments);
        self.finish(command, input, limit)
    }

    /// Run `command` to its end, or to that of the time it has.
    fn finish(
        &self,
        mut command: Command,
        input: &str,
        limit: Duration,
    ) -> Result<Finished, String> {
        if let Some(directory) = self.text("directory")? {
            command.current_dir(directory);
        }
        command
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        // With a group of its own, what it starts can be ended along with it.
        #[cfg(unix)]
        std::os::unix::process::CommandExt::process_group(&mut command, 0);
        let mut child = command
            .spawn()
            .map_err(|error| format!("it cannot be started: {error}"))?;
        let output = gather(child.stdout.take());
        let errors = gather(child.stderr.take());
        if let Some(mut stdin) = child.stdin.take() {
            let input = input.to_owned();
            // It may never read, or end before it has read everything.
            std::thread::spawn(move || {
                let _ = stdin.write_all(input.as_bytes());
            });
        }
        let end = Instant::now() + limit;
        let mut pause = Duration::from_millis(1);
        let status = loop {
            if let Some(status) = child.try_wait().map_err(|error| error.to_string())? {
                break Some(status);
            }
            if Instant::now() >= end || self.cancelled.load(Ordering::Relaxed) {
                stop(&mut child);
                break None;
            }
            std::thread::sleep(pause);
            pause = (pause * 2).min(Duration::from_millis(20));
        };
        Ok(Finished {
            output: output.text(),
            errors: errors.text(),
            status,
        })
    }

    fn check(&self) -> Outcome {
        let paths = self.paths("paths")?;
        match self.text("source")? {
            Some(_) if !paths.is_empty() => Err("either `paths` or `source`, not both".to_owned()),
            Some(source) => Ok(self.look(&["-".to_owned()], source, &[])?.problems),
            None if paths.is_empty() => Err("`paths` or `source` is missing".to_owned()),
            None => Ok(self.look(&paths, "", &[])?.problems),
        }
    }

    /// What `klassic check` finds in `paths`, with these `options`.
    fn look(&self, paths: &[String], source: &str, options: &[&str]) -> Result<Look, String> {
        let mut arguments = vec!["check", "--json"];
        arguments.extend(options);
        arguments.extend(paths.iter().map(String::as_str));
        let finished = self.klassic(&arguments, source, COMMAND_LIMIT)?;
        let report = Json::parse(&finished.output);
        let Some(Json::Array(problems)) = report.as_ref().map(|report| report.at(&["problems"]))
        else {
            return Err(shortened(&finished.errors));
        };
        let is_error = |problem: &&Json| problem.at(&["severity"]).as_str() == Some("error");
        let errors = problems.iter().filter(is_error);
        let warnings = problems.iter().filter(|problem| !is_error(problem));
        let mut text = String::new();
        for problem in errors.chain(warnings).take(MOST_PROBLEMS) {
            text.push_str(&described(problem));
        }
        if problems.len() > MOST_PROBLEMS {
            text.push_str(&format!("and {} more\n", problems.len() - MOST_PROBLEMS));
        }
        if problems.is_empty() {
            text.push_str("no problems\n");
        }
        Ok(Look {
            notes: finished.errors,
            problems: text,
        })
    }

    fn fix(&self) -> Outcome {
        let paths = self.paths("paths")?;
        if paths.is_empty() {
            return Err("`paths` is missing".to_owned());
        }
        let mut look = self.look(&paths, "", &["--fix"])?;
        let mut arguments = vec!["fmt"];
        arguments.extend(paths.iter().map(String::as_str));
        // It leaves files with syntax errors alone, which `look` has reported.
        let formatted = self.klassic(&arguments, "", COMMAND_LIMIT)?;
        if !formatted.output.is_empty() {
            for file in formatted.output.lines() {
                look.notes.push_str(&format!("{file}: laid out\n"));
            }
            // The problems may stand in other lines now.
            look.problems = self.look(&paths, "", &[])?.problems;
        }
        Ok(shortened(&look.notes) + &look.problems)
    }

    fn rename(&self) -> Outcome {
        let line = self
            .arguments
            .at(&["line"])
            .as_index()
            .ok_or("`line` has to be a number")?;
        let place = format!("{}:{line}", path_argument(self.needed("path")?));
        let arguments = ["rename", &place, self.needed("old")?, self.needed("new")?];
        self.plain(&arguments)
    }

    /// The output of a command, or its errors.
    fn plain(&self, arguments: &[&str]) -> Outcome {
        let finished = self.klassic(arguments, "", COMMAND_LIMIT)?;
        if finished.is_good() {
            Ok(shortened(&finished.output))
        } else {
            Err(shortened(&finished.errors))
        }
    }

    fn docs(&self) -> Outcome {
        if let Some(words) = self
            .text("search")?
            .filter(|words| !words.trim().is_empty())
        {
            return self.plain(&["doc", "--search", words]);
        }
        match self.text("topic")?.map(str::trim) {
            None | Some("") => self.plain(&["doc"]),
            Some("guide") => self.plain(&["guide"]),
            Some(topic) if reference::is_page(topic) || topic.ends_with(".kl") => {
                self.plain(&["doc", "--brief", &path_argument(topic)])
            }
            Some(topic) => Err(format!(
                "there is no `{topic}`; there are `guide` and\n{}",
                self.plain(&["doc"])?
            )),
        }
    }

    fn run(&self) -> Outcome {
        let path = self.text("path")?.map(path_argument);
        let source = self.text("source")?;
        let limit = self.limit()?;
        // The program is built first, so that its time is its own.
        let executable = TemporaryExecutable(
            std::env::temp_dir().join(unique_name("klassic-run") + std::env::consts::EXE_SUFFIX),
        );
        let output = executable.0.display().to_string();
        let mut arguments = vec!["build"];
        match (&path, source) {
            (Some(_), Some(_)) => return Err("either `path` or `source`, not both".to_owned()),
            (Some(path), None) => arguments.push(path),
            (None, Some(_)) => arguments.push("-"),
            (None, None) => {}
        }
        arguments.extend(["-o", &output]);
        let built = self.klassic(&arguments, source.unwrap_or(""), COMMAND_LIMIT)?;
        if !built.is_good() {
            return Err(format!("it does not compile\n{}", shortened(&built.errors)));
        }
        let mut command = Command::new(&executable.0);
        command.args(self.texts("args")?);
        let finished = self.finish(command, self.text("stdin")?.unwrap_or(""), limit)?;
        let mut text = String::new();
        // Warnings are worth reading, and are no output of the program.
        if !built.errors.is_empty() {
            text.push_str(&format!("[compiler]\n{}", ended(&shortened(&built.errors))));
        }
        let is_plain = text.is_empty() && finished.errors.is_empty() && finished.is_good();
        if is_plain && !finished.output.is_empty() {
            return Ok(shortened(&finished.output));
        }
        for (name, said) in [("stdout", &finished.output), ("stderr", &finished.errors)] {
            if !said.is_empty() {
                text.push_str(&format!("[{name}]\n{}", ended(&shortened(said))));
            }
        }
        match finished.status {
            Some(status) => {
                // Windows words it in another way.
                let shown = match status.code() {
                    Some(code) => format!("exit status: {code}"),
                    None => status.to_string(),
                };
                text.push_str(&format!("[{shown}]\n"));
            }
            None => text.push_str(&format!("[stopped after {} s]\n", limit.as_secs())),
        }
        if finished.is_good() {
            Ok(text)
        } else {
            Err(text)
        }
    }

    fn test(&self) -> Outcome {
        let mut arguments = vec!["test"];
        if let Some(name) = self.text("name")? {
            arguments.extend(["--name", name]);
        }
        if *self.arguments.at(&["coverage"]) == Json::Bool(true) {
            arguments.push("--coverage");
        }
        let paths = self.paths("paths")?;
        arguments.extend(paths.iter().map(String::as_str));
        let limit = self.limit()?;
        let finished = self.klassic(&arguments, "", limit)?;
        // The errors of files that do not compile say why, so they go first.
        let mut text = shortened(&finished.errors);
        // Tests that passed are only counted, in the last line.
        let output: Vec<&str> = finished
            .output
            .lines()
            .filter(|line| !line.starts_with("  ok    "))
            .collect();
        text.push_str(&shortened(&(output.join("\n") + "\n")));
        if finished.status.is_none() {
            text.push_str(&format!("[stopped after {} s]\n", limit.as_secs()));
        }
        if finished.is_good() {
            Ok(text)
        } else {
            Err(text)
        }
    }
}

/// `-` alone is the standard input, and `--json` an option.
fn path_argument(path: &str) -> String {
    if path.starts_with('-') {
        PathBuf::from(".").join(path).display().to_string()
    } else {
        path.to_owned()
    }
}

/// End a process and those it has started.
fn stop(child: &mut Child) {
    let id = child.id().to_string();
    let mut command = if cfg!(windows) {
        let mut command = Command::new("taskkill");
        command.args(["/T", "/F", "/PID", &id]);
        command
    } else {
        let mut command = Command::new("kill");
        command.args(["-KILL", "--", &format!("-{id}")]);
        command
    };
    let _ = command
        .stdin(Stdio::null())
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status();
    let _ = child.kill();
    let _ = child.wait();
}

/// What a process writes, read while it runs. No more is kept than an answer
/// can hold.
struct Gathered {
    text: Arc<Mutex<Ends>>,
    reader: Option<std::thread::JoinHandle<()>>,
}

/// The beginning and the end of a long text.
#[derive(Default)]
struct Ends {
    first: Vec<u8>,
    last: Vec<u8>,
    left_out: usize,
}

/// How many bytes of each end are kept. It is more than what is shown, for the
/// reports of `klassic check`, which are not shown as they are.
const KEPT: usize = 8 * 1024 * 1024;

fn gather(pipe: Option<impl Read + Send + 'static>) -> Gathered {
    let text = Arc::new(Mutex::new(Ends::default()));
    let kept = text.clone();
    let reader = pipe.map(|mut pipe| {
        std::thread::spawn(move || {
            let mut buffer = vec![0; 64 * 1024];
            while let Ok(count @ 1..) = pipe.read(&mut buffer) {
                let mut ends = lock(&kept);
                let room = (KEPT - ends.first.len()).min(count);
                ends.first.extend(&buffer[..room]);
                ends.last.extend(&buffer[room..count]);
                if ends.last.len() > 2 * KEPT {
                    let extra = ends.last.len() - KEPT;
                    ends.last.drain(..extra);
                    ends.left_out += extra;
                }
            }
        })
    });
    Gathered { text, reader }
}

impl Gathered {
    fn text(mut self) -> String {
        // Something that the process has started may hold the pipe open.
        let end = Instant::now() + Duration::from_secs(2);
        while let Some(reader) = &self.reader {
            if reader.is_finished() || Instant::now() >= end {
                self.reader = None;
            } else {
                std::thread::sleep(Duration::from_millis(1));
            }
        }
        let ends = lock(&self.text);
        let mut text = String::from_utf8_lossy(&ends.first).into_owned();
        if ends.left_out > 0 {
            text.push_str(&format!("\n[{} bytes left out]\n", ends.left_out));
        }
        text.push_str(&String::from_utf8_lossy(&ends.last));
        text
    }
}

/// `text` without its middle if it is long. The end says how it ended.
fn shortened(text: &str) -> String {
    let count = text.chars().count();
    if count <= MOST_CHARACTERS {
        return text.to_owned();
    }
    let half = MOST_CHARACTERS / 2;
    let first: String = text.chars().take(half).collect();
    let last: String = text.chars().skip(count - half).collect();
    format!(
        "{first}\n[{} characters left out]\n{last}",
        count - 2 * half
    )
}

fn ended(text: &str) -> String {
    if text.ends_with('\n') {
        text.to_owned()
    } else {
        format!("{text}\n")
    }
}

/// A problem out of `klassic check --json`, with what may solve it.
fn described(problem: &Json) -> String {
    let part = |name: &str| problem.at(&[name]).as_str().unwrap_or("").to_owned();
    let number = |name: &str| problem.at(&[name]).as_index().unwrap_or(0);
    let mut text = String::new();
    let file = part("file");
    if !file.is_empty() {
        let file = if file == "-" { "source" } else { &file };
        text = format!("{file}:{}:{}: ", number("line"), number("column"));
    }
    text.push_str(&format!("{}: {}\n", part("severity"), part("message")));
    if !part("excerpt").is_empty() {
        text.push_str(&ended(&part("excerpt")));
    }
    if let Json::Array(fixes) = problem.at(&["fixes"]) {
        for fix in fixes {
            let title = fix.at(&["title"]).as_str().unwrap_or("");
            let how = match fix.at(&["sure"]) {
                Json::Bool(true) => " (`fix` does it)",
                _ => "",
            };
            text.push_str(&format!("  help: {title}{how}\n"));
        }
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_long_text_keeps_both_ends() {
        let text = format!("begin{}end", "あ".repeat(MOST_CHARACTERS));
        let short = shortened(&text);
        assert!(short.starts_with("begin") && short.ends_with("end"));
        assert!(short.contains("[8 characters left out]"), "{short}");
        assert_eq!(shortened("short"), "short");
    }

    #[test]
    fn a_path_is_no_option() {
        assert_eq!(path_argument("a.kl"), "a.kl");
        assert!(path_argument("--fix").starts_with('.'));
        assert!(path_argument("-").starts_with('.'));
    }
}
