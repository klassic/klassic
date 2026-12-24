//! `klassic debug`: a program in gdb or lldb, which `debugger.py` teaches how
//! Klassic writes its values.

use std::ffi::OsString;
use std::path::{Path, PathBuf};
use std::process::Command;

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

/// The file with the script that both debuggers can load.
pub fn script() -> Result<PathBuf, u8> {
    let (word, mark) = klassic_native::moved_object_mark();
    let text = SCRIPT
        .replacen("\nMOVED_WORD = 0\n", &format!("\nMOVED_WORD = {word}\n"), 1)
        .replacen("\nMOVED = 0\n", &format!("\nMOVED = {mark}\n"), 1);
    cache::file("klassic_debugger.py", &text).ok_or_else(|| {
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
    let status = Command::new(debugger.name()).args(arguments).status()?;
    Ok(if status.success() { Ok(()) } else { Err(1) })
}
