//! `klassic debug`: a program in gdb or lldb, which `debugger.py` teaches how
//! Klassic writes its values.

use std::ffi::{OsStr, OsString};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use std::sync::OnceLock;

use crate::cache;

const SCRIPT: &str = include_str!("debugger.py");

/// Stops at every run-time error.
pub const ERRORS: &str = "klassic.error";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Debugger {
    Gdb,
    Lldb,
}

impl Debugger {
    pub fn named(name: &str) -> Option<Self> {
        match name {
            "gdb" => Some(Self::Gdb),
            "lldb" => Some(Self::Lldb),
            _ => None,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Self::Gdb => "gdb",
            Self::Lldb => "lldb",
        }
    }

    fn is_installed(self) -> bool {
        let run = Command::new(self.name()).arg("--version").output();
        run.is_ok_and(|output| output.status.success())
    }
}

fn script_text() -> String {
    let (word, mark) = klassic_native::moved_object_mark();
    // Sources that git has written on Windows have its ends of lines.
    SCRIPT
        .replace("\r\n", "\n")
        .replacen("\nMOVED_WORD = 0\n", &format!("\nMOVED_WORD = {word}\n"), 1)
        .replacen("\nMOVED = 0\n", &format!("\nMOVED = {mark}\n"), 1)
}

/// The file with the script that both debuggers can load.
pub fn script() -> Result<PathBuf, u8> {
    cache::file("klassic_debugger.py", &script_text()).ok_or_else(|| {
        eprintln!("error: the script for debuggers cannot be written to the user's cache");
        1
    })
}

pub fn usual_order() -> [Debugger; 2] {
    if cfg!(target_os = "macos") {
        [Debugger::Lldb, Debugger::Gdb]
    } else {
        [Debugger::Gdb, Debugger::Lldb]
    }
}

/// Which debugger to use: the one asked for, or one that is here.
pub fn choose(wanted: Option<Debugger>) -> Result<Debugger, u8> {
    let candidates = wanted.map_or(usual_order().to_vec(), |debugger| vec![debugger]);
    let found = candidates.iter().find(|debugger| debugger.is_installed());
    found.copied().ok_or_else(|| {
        let names: Vec<&str> = candidates.iter().map(|debugger| debugger.name()).collect();
        eprintln!(
            "error: {} cannot be started\n  help: `klassic debug` needs gdb or lldb",
            names.join(" or ")
        );
        1
    })
}

/// The debugger's own arguments, for `program` with `args`.
fn arguments(debugger: Debugger, script: &Path, program: &Path, args: &[String]) -> Vec<OsString> {
    let script = script.display();
    let mut out: Vec<OsString> = match debugger {
        Debugger::Gdb => [
            "-q",
            "-iex",
            "set debuginfod enabled off",
            "-iex",
            "set print thread-events off",
            "-iex",
            &format!("source {script}"),
            "-ex",
            &format!("break {ERRORS}"),
            "--args",
        ]
        .map(OsString::from)
        .to_vec(),
        Debugger::Lldb => [
            "-o",
            &format!("command script import \"{script}\""),
            "-o",
            &format!("breakpoint set -n {ERRORS}"),
            "--",
        ]
        .map(OsString::from)
        .to_vec(),
    };
    out.push(program.into());
    out.extend(args.iter().map(OsString::from));
    out
}

/// gdb with these arguments.
pub fn gdb<T: AsRef<OsStr>>(arguments: impl IntoIterator<Item = T>) -> Command {
    let mut command = Command::new("gdb");
    if cfg!(windows) && gdb_splits_arguments() {
        let arguments = arguments.into_iter();
        command.args(arguments.map(|it| quoted(&it.as_ref().to_string_lossy())));
    } else {
        command.args(arguments);
    }
    command
}

/// The gdb of some distributions for Windows is a small program that starts
/// the real one and puts spaces between the arguments, but no quotes around
/// them.
fn gdb_splits_arguments() -> bool {
    static SPLITS: OnceLock<bool> = OnceLock::new();
    *SPLITS.get_or_init(|| {
        let run = Command::new("gdb")
            .args(["-nx", "-batch", "-ex", "echo one two"])
            .stdin(Stdio::null())
            .output();
        run.is_ok_and(|output| !String::from_utf8_lossy(&output.stdout).contains("one two"))
    })
}

/// `argument` the way a command line of Windows has it.
fn quoted(argument: &str) -> String {
    if !argument.is_empty() && !argument.contains([' ', '\t', '"']) {
        return argument.to_owned();
    }
    let mut out = "\"".to_owned();
    let mut backslashes = 0;
    for char in argument.chars() {
        // Backslashes count only in front of a quote.
        if char == '"' {
            out.push_str(&"\\".repeat(backslashes + 1));
        }
        backslashes = if char == '\\' { backslashes + 1 } else { 0 };
        out.push(char);
    }
    out.push_str(&"\\".repeat(backslashes));
    out.push('"');
    out
}

/// Run `program`, which is alone in its directory, and remove both afterwards.
pub fn debug(debugger: Debugger, program: &Path, args: &[String]) -> Result<(), u8> {
    let script = script()?;
    let arguments = arguments(debugger, &script, program, args);
    let directory = program.parent().expect("the program is in a directory");
    let result = run(debugger, directory, &arguments);
    let _ = std::fs::remove_dir_all(directory);
    result.map_err(|error| {
        eprintln!("error: failed to run {}: {error}", debugger.name());
        1
    })?
}

/// Control-C is for the debugger, but reaches whoever waits for it as well. A
/// shell takes the place of this process, since it can wait without ending.
#[cfg(unix)]
fn run(
    debugger: Debugger,
    directory: &Path,
    arguments: &[OsString],
) -> std::io::Result<Result<(), u8>> {
    use std::os::unix::process::CommandExt;
    const WAIT: &str = "trap : INT; directory=$1; shift; \"$@\"; status=$?; \
                        rm -rf \"$directory\"; exit $status";
    Err(Command::new("/bin/sh")
        .args(["-c", WAIT, "klassic-debug"])
        .arg(directory)
        .arg(debugger.name())
        .args(arguments)
        .exec())
}

#[cfg(not(unix))]
fn run(
    debugger: Debugger,
    _directory: &Path,
    arguments: &[OsString],
) -> std::io::Result<Result<(), u8>> {
    let mut command = match debugger {
        Debugger::Gdb => gdb(arguments),
        Debugger::Lldb => {
            let mut command = Command::new(debugger.name());
            command.args(arguments);
            command
        }
    };
    let status = command.status()?;
    Ok(if status.success() { Ok(()) } else { Err(1) })
}

#[cfg(test)]
mod tests {
    use super::{quoted, script_text};

    #[test]
    fn the_script_knows_how_moved_objects_are_marked() {
        let (word, mark) = klassic_native::moved_object_mark();
        let text = script_text();
        assert!(text.contains(&format!("\nMOVED_WORD = {word}\n")));
        assert!(text.contains(&format!("\nMOVED = {mark}\n")));
    }

    #[test]
    fn arguments_are_quoted_for_windows() {
        for (argument, expected) in [
            ("-q", "-q"),
            ("", r#""""#),
            (r"C:\a\b", r"C:\a\b"),
            (r"C:\a b\", r#""C:\a b\\""#),
            (r#"say "x""#, r#""say \"x\"""#),
            (r#"\" "#, r#""\\\" ""#),
        ] {
            assert_eq!(quoted(argument), expected);
        }
    }
}
