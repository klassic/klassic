//! `klassic profile`: runs a program that notes where it is, and says where
//! its time and its memory went.
//!
//! The notes and what the addresses in them mean are in a directory of their
//! own. The report is made from there by a second `klassic`, for which the
//! shell waits that ran the program: Control-C ends a server, not its report.

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::ffi::OsString;
use std::fmt::Write as _;
use std::io::Read;
use std::path::{Path, PathBuf};
use std::process::Command;

use klassic_native::{
    NativeCompilerConfig, PROFILE_VARIABLE, PROFILED_CALLS, ProfiledPlace, compile_with_profile,
};

use crate::modules::find_modules;
use crate::{STDLIB_PRELUDE, unique_name, write_executable_output};

const NOTES: &str = "notes";
const PLACES: &str = "places";
/// How many lines a table of the report has.
const ROWS: usize = 20;
/// The words of a note in front of its addresses.
const HEAD: usize = 3;

/// What to write besides the report: every way to a place with what was spent
/// there, one in a line, as programs that draw flame graphs read them.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct Stacks {
    pub time: Option<PathBuf>,
    pub memory: Option<PathBuf>,
}

pub fn profile(
    path: &Path,
    text: &str,
    stacks: &Stacks,
    args: &[String],
    config: NativeCompilerConfig,
) -> Result<(), u8> {
    let report = |error: String| {
        eprintln!("{error}");
        1
    };
    let found = find_modules(path, text).map_err(report)?;
    let files: HashMap<String, String> = found
        .iter()
        .map(|found| {
            let file = found.file.display().to_string();
            (found.module.path.clone(), file)
        })
        .collect();
    let modules: Vec<_> = found.into_iter().map(|found| found.module).collect();
    let name = path.display().to_string();
    let (bytes, places) = compile_with_profile(&name, STDLIB_PRELUDE, text, &modules, config)
        .map_err(|error| report(error.to_string()))?;

    let directory = std::env::temp_dir().join(unique_name("klassic-profile"));
    let run = || {
        let failed = |error: std::io::Error| report(format!("{}: {error}", directory.display()));
        std::fs::create_dir_all(&directory).map_err(failed)?;
        std::fs::write(directory.join(PLACES), write_places(&places, &files)).map_err(failed)?;
        let stem = path.file_stem().unwrap_or("program".as_ref());
        let mut program = directory.join(stem).into_os_string();
        program.push(".run");
        program.push(std::env::consts::EXE_SUFFIX);
        let program = PathBuf::from(program);
        write_executable_output(&program, &bytes)?;
        run_and_report(&directory, &program, stacks, args)
            .map_err(|error| report(format!("error: failed to run the program: {error}")))?
    };
    let result = run();
    let _ = std::fs::remove_dir_all(&directory);
    result
}

#[cfg(unix)]
fn run_and_report(
    directory: &Path,
    program: &Path,
    stacks: &Stacks,
    args: &[String],
) -> std::io::Result<Result<(), u8>> {
    use std::os::unix::process::CommandExt;
    const RUN: &str = "trap : INT; klassic=$1; directory=$2; time=$3; memory=$4; shift 4; \
                       \"$@\"; status=$?; \
                       \"$klassic\" profile --report \"$directory\" \"$time\" \"$memory\"; \
                       rm -rf \"$directory\"; exit $status";
    let file = |path: &Option<PathBuf>| {
        let path = path.as_ref();
        path.map_or(OsString::new(), |path| path.clone().into_os_string())
    };
    Err(Command::new("/bin/sh")
        .args(["-c", RUN, "klassic-profile"])
        .arg(std::env::current_exe()?)
        .arg(directory)
        .args([file(&stacks.time), file(&stacks.memory)])
        .arg(program)
        .args(args)
        .env(PROFILE_VARIABLE, directory.join(NOTES))
        .exec())
}

#[cfg(not(unix))]
fn run_and_report(
    directory: &Path,
    program: &Path,
    stacks: &Stacks,
    args: &[String],
) -> std::io::Result<Result<(), u8>> {
    let status = Command::new(program)
        .args(args)
        .env(PROFILE_VARIABLE, directory.join(NOTES))
        .status()?;
    let reported = report(directory, stacks);
    if status.success() {
        return Ok(reported);
    }
    let code = status.code().unwrap_or(1);
    Ok(Err(u8::try_from(code & 0xff).unwrap_or(1).max(1)))
}

/// One place in a line: address, whether a function begins there, the line,
/// the file, the function.
fn write_places(places: &[ProfiledPlace], files: &HashMap<String, String>) -> String {
    let mut text = String::new();
    for place in places {
        let (file, line) = match &place.place {
            Some((file, line)) => (files.get(file).unwrap_or(file).as_str(), *line),
            None => ("", 0),
        };
        let begins = u8::from(place.begins);
        let _ = writeln!(
            text,
            "{}\t{begins}\t{line}\t{file}\t{}",
            place.address, place.function
        );
    }
    text
}

/// A call, or the statement at the end of a chain of them.
#[derive(Clone, Debug, PartialEq, Eq)]
struct Place {
    begins: bool,
    /// 0 without a file.
    line: usize,
    file: String,
    function: String,
}

impl Place {
    /// Whether it is written in the user's files. The modules of the standard
    /// library have names for files.
    fn is_own(&self) -> bool {
        self.line > 0 && !self.file.starts_with("std.")
    }
}

fn read_places(text: &str) -> HashMap<u64, Place> {
    let read = |line: &str| {
        let mut parts = line.splitn(5, '\t');
        let address = parts.next()?.parse().ok()?;
        let place = Place {
            begins: parts.next()? == "1",
            line: parts.next()?.parse().ok()?,
            file: parts.next()?.to_owned(),
            function: parts.next()?.to_owned(),
        };
        Some((address, place))
    };
    text.lines().filter_map(read).collect()
}

/// The times that the program was found on one way to a place, the innermost
/// call first, and what it had spent before each.
struct Note<'a> {
    times: u64,
    nanoseconds: u64,
    bytes: u64,
    calls: Vec<&'a Place>,
    /// The outer calls are missing.
    cut: bool,
}

/// The notes as the program wrote them. The last one may be incomplete. There
/// are a thousand in a second, but most are on a way that was met before.
fn read_notes(
    mut input: impl Read,
    places: &HashMap<u64, Place>,
) -> std::io::Result<Vec<Note<'_>>> {
    let mut ways: HashMap<Vec<u64>, [u64; 3]> = HashMap::new();
    while let Some(head) = read_words(&mut input, HEAD)? {
        let count = usize::try_from(head[0]).unwrap_or(usize::MAX);
        if count > PROFILED_CALLS {
            break;
        }
        let Some(addresses) = read_words(&mut input, count)? else {
            break;
        };
        let spent = ways.entry(addresses).or_default();
        for (sum, more) in spent.iter_mut().zip([1, head[1], head[2]]) {
            *sum += more;
        }
    }
    let note = |(addresses, [times, nanoseconds, bytes]): (Vec<u64>, [u64; 3])| {
        let mut calls: Vec<&Place> = addresses.iter().filter_map(|at| places.get(at)).collect();
        if calls.len() > 1 && calls[0].begins {
            calls.remove(0);
        }
        Note {
            times,
            nanoseconds,
            bytes,
            calls,
            cut: addresses.len() == PROFILED_CALLS,
        }
    };
    Ok(ways.into_iter().map(note).collect())
}

fn read_words(input: &mut impl Read, count: usize) -> std::io::Result<Option<Vec<u64>>> {
    let mut bytes = vec![0; 8 * count];
    match input.read_exact(&mut bytes) {
        Ok(()) => {
            let words = bytes.chunks_exact(8);
            let word = |word: &[u8]| u64::from_le_bytes(word.try_into().expect("8 bytes"));
            Ok(Some(words.map(word).collect()))
        }
        Err(error) if error.kind() == std::io::ErrorKind::UnexpectedEof => Ok(None),
        Err(error) => Err(error),
    }
}

/// Make the report from what a program has left in `directory`.
pub fn report(directory: &Path, stacks: &Stacks) -> Result<(), u8> {
    let failed = |file: &Path, error: std::io::Error| {
        eprintln!("{}: {error}", file.display());
        1
    };
    let places = directory.join(PLACES);
    let places = std::fs::read_to_string(&places).map_err(|error| failed(&places, error))?;
    let places = read_places(&places);
    // Without the file the program ended before it began.
    let file = directory.join(NOTES);
    let notes = match std::fs::File::open(&file) {
        Ok(input) => read_notes(std::io::BufReader::new(input), &places)
            .map_err(|error| failed(&file, error))?,
        Err(_) => Vec::new(),
    };
    eprint!("{}", describe(&notes));
    let time: fn(&Note) -> u64 = |note| note.nanoseconds / 1000;
    let memory: fn(&Note) -> u64 = |note| note.bytes;
    for (file, spent) in [(&stacks.time, time), (&stacks.memory, memory)] {
        if let Some(file) = file {
            std::fs::write(file, folded(&notes, spent)).map_err(|error| failed(file, error))?;
        }
    }
    Ok(())
}

fn describe(notes: &[Note]) -> String {
    let time: u64 = notes.iter().map(|note| note.nanoseconds).sum();
    let bytes: u64 = notes.iter().map(|note| note.bytes).sum();
    let times: u64 = notes.iter().map(|note| note.times).sum();
    let mut text = format!("\nTime: {} (looked {times} times)\n", seconds(time));
    tables(&mut text, notes, time, |note| note.nanoseconds);
    if bytes > 0 {
        let _ = writeln!(text, "\nAllocated: {}", size(bytes));
        tables(&mut text, notes, bytes, |note| note.bytes);
    } else {
        text.push_str("\nAllocated: next to nothing\n");
    }
    if notes.iter().any(|note| note.cut) {
        let _ = writeln!(
            text,
            "\nOf more than {PROFILED_CALLS} calls inside each other only the innermost count."
        );
    }
    text
}

/// The functions and the lines on which the most was spent.
fn tables(text: &mut String, notes: &[Note], all: u64, spent: impl Fn(&Note) -> u64) {
    let mut functions: BTreeMap<&str, (u64, u64)> = BTreeMap::new();
    let mut lines: BTreeMap<(&str, usize), u64> = BTreeMap::new();
    for note in notes {
        let spent = spent(note);
        if spent == 0 {
            continue;
        }
        if let Some(innermost) = note.calls.first() {
            functions.entry(&innermost.function).or_default().0 += spent;
        }
        let names: HashSet<&str> = note.calls.iter().map(|call| &*call.function).collect();
        for name in names {
            functions.entry(name).or_default().1 += spent;
        }
        // What the library does is done for the line that called it.
        if let Some(own) = note.calls.iter().find(|call| call.is_own()) {
            *lines.entry((&own.file, own.line)).or_default() += spent;
        }
    }
    if functions.is_empty() {
        return;
    }
    let share = |part: u64| part as f64 * 100.0 / all.max(1) as f64;
    // Not worth a line.
    let counts = |part: u64| share(part) >= 0.1;

    text.push_str("\n    self   total  function\n");
    let mut functions: Vec<_> = functions.into_iter().collect();
    functions.sort_by_key(|(_, (own, total))| std::cmp::Reverse((*own, *total)));
    let mut shown: BTreeSet<&str> = BTreeSet::new();
    let worth = |(_, (own, total)): &&(&str, (u64, u64))| counts(*own) || share(*total) >= 5.0;
    for (name, (own, total)) in functions.iter().filter(worth).take(ROWS) {
        shown.insert(name);
        let _ = writeln!(
            text,
            "  {:5.1}%  {:5.1}%  {name}",
            share(*own),
            share(*total)
        );
    }
    let hidden = functions.len() - shown.len();
    if hidden > 0 {
        let _ = writeln!(text, "                  and {hidden} with less");
    }

    let mut lines: Vec<_> = lines
        .into_iter()
        .filter(|(_, part)| counts(*part))
        .collect();
    lines.sort_by_key(|(_, part)| std::cmp::Reverse(*part));
    if lines.is_empty() {
        return;
    }
    text.push_str("\n    line\n");
    let mut sources: HashMap<&str, Vec<String>> = HashMap::new();
    for ((file, line), part) in lines.into_iter().take(ROWS) {
        let source = sources.entry(file).or_insert_with(|| {
            let source = std::fs::read_to_string(file).unwrap_or_default();
            source.lines().map(|line| line.trim().to_owned()).collect()
        });
        let written = source.get(line - 1).map_or("", String::as_str);
        let _ = writeln!(text, "  {:5.1}%  {file}:{line}  {written}", share(part));
    }
}

/// `outer;inner 12` for every way to a place.
fn folded(notes: &[Note], spent: fn(&Note) -> u64) -> String {
    let mut ways: BTreeMap<String, u64> = BTreeMap::new();
    for note in notes {
        let names: Vec<&str> = note
            .calls
            .iter()
            .rev()
            .map(|call| &*call.function)
            .collect();
        if !names.is_empty() && spent(note) > 0 {
            *ways.entry(names.join(";")).or_default() += spent(note);
        }
    }
    ways.iter().fold(String::new(), |mut text, (way, spent)| {
        let _ = writeln!(text, "{way} {spent}");
        text
    })
}

fn seconds(nanoseconds: u64) -> String {
    match nanoseconds {
        1_000_000_000.. => format!("{:.2} s", nanoseconds as f64 / 1e9),
        _ => format!("{:.1} ms", nanoseconds as f64 / 1e6),
    }
}

fn size(bytes: u64) -> String {
    const UNITS: [&str; 3] = ["KiB", "MiB", "GiB"];
    let mut amount = bytes as f64 / 1024.0;
    let mut unit = 0;
    while amount >= 1024.0 && unit + 1 < UNITS.len() {
        amount /= 1024.0;
        unit += 1;
    }
    format!("{amount:.1} {}", UNITS[unit])
}

#[cfg(test)]
mod tests {
    use super::{describe, folded, read_notes, read_places};

    const PLACES: &str = "10\t0\t3\ta.kl\tmain\n20\t0\t1\ta.kl\twork\n21\t1\t1\ta.kl\twork\n\
                          30\t0\t9\tstd.list\tmap\n";

    fn notes(words: &[u64]) -> Vec<u8> {
        words.iter().flat_map(|word| word.to_le_bytes()).collect()
    }

    #[test]
    fn time_before_a_function_begins_is_its_callers() {
        let places = read_places(PLACES);
        // The last note was not written to its end.
        let bytes = notes(&[
            2, 500, 0, 20, 10, 2, 300, 0, 21, 10, 2, 200, 0, 20, 10, 2, 5, 5, 20,
        ]);
        let notes = read_notes(&*bytes, &places).unwrap();
        assert_eq!(notes.len(), 2);
        assert_eq!(
            folded(&notes, |note| note.nanoseconds),
            "main 300\nmain;work 700\n"
        );
    }

    #[test]
    fn the_line_that_calls_the_library_is_named() {
        let places = read_places(PLACES);
        let bytes = notes(&[2, 1000, 2048, 30, 10]);
        let text = describe(&read_notes(&*bytes, &places).unwrap());
        assert!(text.contains("  100.0%  100.0%  map\n"), "{text}");
        assert!(text.contains("    0.0%  100.0%  main\n"), "{text}");
        assert!(text.contains("  100.0%  a.kl:3"), "{text}");
        assert!(text.contains("\nAllocated: 2.0 KiB\n"), "{text}");
    }
}
