//! `klassic dap`: an editor debugs a `.kl` file through the Debug Adapter
//! Protocol, which gdb and lldb speak themselves. This stands in between and
//! builds the program that the editor asks to start.

use std::io::{BufReader, Write};
use std::path::{Path, PathBuf};
use std::process::{ChildStdin, Command, Stdio};

use klassic_native::NativeCompilerConfig;

use crate::debug::{self, Debugger, ERRORS};
use crate::json::Json;
use crate::lsp::{read_message, send, write_message};
use crate::{build_program, unique_name};

pub fn serve(wanted: Option<Debugger>, config: NativeCompilerConfig) -> Result<(), u8> {
    let script = debug::script()?;
    let Adapter {
        debugger,
        mut command,
        starts_at_once,
    } = adapter(wanted, &script)?;
    let mut child = command
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .map_err(|error| {
            eprintln!("error: failed to run {command:?}: {error}");
            1
        })?;
    let mut input = child.stdin.take().expect("a pipe");
    let output = child.stdout.take().expect("a pipe");
    let directory = std::env::temp_dir().join(unique_name("klassic-debug"));

    // What the debugger says goes on as it is. When it has ended, nobody is
    // left to answer the editor.
    let program = directory.clone();
    let answers = std::thread::spawn(move || {
        let mut output = BufReader::new(output);
        // Nothing is said before the first answer: gdb talks about the settings
        // it was started with.
        let mut begun = false;
        while let Some(message) = read_message(&mut output) {
            begun |= message.at(&["type"]).as_str() == Some("response");
            if begun {
                send(&message);
            }
        }
        remove(&program);
        std::process::exit(0);
    });

    // The program must not run before its breakpoints are set.
    let mut held = None;
    let mut editor = std::io::stdin().lock();
    while let Some(message) = read_message(&mut editor) {
        let request = message.at(&["command"]).as_str();
        if request != Some("launch") {
            let configured = request == Some("configurationDone");
            pass_on(&mut input, &message);
            if let Some(launch) = held.take_if(|_| configured) {
                pass_on(&mut input, &launch);
            }
            continue;
        }
        match launch(message.clone(), debugger, &script, &directory, config) {
            Ok(message) if starts_at_once => held = Some(message),
            Ok(message) => pass_on(&mut input, &message),
            Err(error) => send(&refusal(&message, &error)),
        }
    }
    // The editor is gone, and the program is not to go on without it.
    drop(input);
    let _ = child.kill();
    let _ = answers.join();
    Ok(())
}

/// If the debugger does not listen any more, the other thread ends all.
fn pass_on(input: &mut ChildStdin, message: &Json) {
    let _ = write_message(input, message);
    let _ = input.flush();
}

/// The temporary program is in use while it runs, which Windows minds.
fn remove(directory: &Path) {
    for _ in 0..20 {
        if std::fs::remove_dir_all(directory).is_ok() || !directory.exists() {
            return;
        }
        std::thread::sleep(std::time::Duration::from_millis(50));
    }
}

/// How to start a debugger as an adapter.
struct Adapter {
    debugger: Debugger,
    command: Command,
    /// gdb before 16 starts the program when it is told which one, not when
    /// the editor has said that everything is set.
    starts_at_once: bool,
}

/// The debugger asked for, or one that is here and can be an adapter.
fn adapter(wanted: Option<Debugger>, script: &Path) -> Result<Adapter, u8> {
    let order = match wanted {
        Some(debugger) => vec![debugger],
        None => debug::usual_order().to_vec(),
    };
    for debugger in &order {
        let found = match debugger {
            Debugger::Gdb => gdb_adapter(script),
            Debugger::Lldb => lldb_adapter(),
        };
        if let Some(adapter) = found {
            return Ok(adapter);
        }
    }
    eprintln!("error: this needs gdb 14 or later, with Python, or lldb-dap");
    Err(1)
}

fn runs(command: &mut Command) -> bool {
    let run = command.stdin(Stdio::null()).output();
    run.is_ok_and(|output| output.status.success())
}

fn gdb_adapter(script: &Path) -> Option<Adapter> {
    const CHECK: &str = "python import gdb.dap.launch, inspect; \
                         print('adapter', 'Nothing to do' in inspect.getsource(gdb.dap.launch))";
    let output = debug::gdb(["-q", "-nx", "-batch", "-ex", CHECK])
        .stdin(Stdio::null())
        .output()
        .ok()?;
    let answer = String::from_utf8_lossy(&output.stdout).into_owned();
    let answer = answer
        .lines()
        .find_map(|line| line.strip_prefix("adapter "))?;
    let mut arguments = ["-q", "-i", "dap"].map(str::to_owned).to_vec();
    for setting in [
        "set debuginfod enabled off".to_owned(),
        format!("source {}", script.display()),
        "set klassic-trees on".to_owned(),
        "set breakpoint pending on".to_owned(),
        format!("break {ERRORS}"),
    ] {
        arguments.extend(["-iex".to_owned(), setting]);
    }
    Some(Adapter {
        debugger: Debugger::Gdb,
        command: debug::gdb(arguments),
        starts_at_once: answer == "True",
    })
}

fn lldb_adapter() -> Option<Adapter> {
    let adapter = |program: &str| Adapter {
        debugger: Debugger::Lldb,
        command: Command::new(program),
        starts_at_once: false,
    };
    let versions = (18..=30).rev().map(|version| format!("lldb-dap-{version}"));
    let mut names = std::iter::once("lldb-dap".to_owned()).chain(versions);
    if let Some(name) = names.find(|name| runs(Command::new(name).arg("--help"))) {
        return Some(adapter(&name));
    }
    // Where the tools of Xcode are not in the path.
    let found = Command::new("xcrun").args(["-f", "lldb-dap"]).output();
    let found = found.ok().filter(|output| output.status.success())?;
    let path = String::from_utf8(found.stdout).ok()?;
    Some(adapter(path.trim()))
}

/// The request to start a program, with the `.kl` file it names built.
fn launch(
    mut message: Json,
    debugger: Debugger,
    script: &Path,
    directory: &Path,
    config: NativeCompilerConfig,
) -> Result<Json, String> {
    let program = message.at(&["arguments", "program"]).as_str();
    let program = PathBuf::from(program.ok_or("`program` has to name a file")?);
    let Some(arguments) = message.member_mut("arguments") else {
        return Ok(message);
    };
    if program
        .extension()
        .is_some_and(|extension| extension == "kl")
    {
        let built = build_program(&program, directory, config)?;
        arguments.set("program", Json::from(&*built.display().to_string()));
    }
    if debugger == Debugger::Lldb {
        let import = format!("command script import \"{}\"", script.display());
        let stop = format!("breakpoint set -n {ERRORS}");
        for (when, command) in [("initCommands", import), ("preRunCommands", stop)] {
            let mut commands = match arguments.at(&[when]) {
                Json::Array(commands) => commands.clone(),
                _ => Vec::new(),
            };
            commands.push(Json::from(&*command));
            arguments.set(when, Json::Array(commands));
        }
    }
    Ok(message)
}

fn refusal(request: &Json, error: &str) -> Json {
    let shown = Json::object([
        ("id", Json::Number(1.0)),
        ("format", Json::from("{error}")),
        (
            "variables",
            Json::object([("error", Json::from(error.trim_end()))]),
        ),
        ("showUser", Json::Bool(true)),
    ]);
    Json::object([
        // Of the answers only this one is not the debugger's.
        ("seq", Json::Number(0.0)),
        ("type", Json::from("response")),
        ("request_seq", request.at(&["seq"]).clone()),
        ("success", Json::Bool(false)),
        ("command", Json::from("launch")),
        ("message", Json::from("the program was not built")),
        ("body", Json::object([("error", shown)])),
    ])
}
