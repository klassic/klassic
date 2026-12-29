//! `klassic test --coverage`: collects which lines the tests have run.

use std::collections::{BTreeMap, BTreeSet};
use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use klassic_native::{NativeCompilerConfig, Probe, compile_with_coverage};

use crate::json::Json;
use crate::modules::find_modules;
use crate::{STDLIB_PRELUDE, TemporaryExecutable};

/// The probes of one file, in the order of the program: every program that
/// has the file has the same ones.
#[derive(Default)]
struct File {
    /// The line of each, and whether a test passed it.
    probes: Vec<(usize, bool)>,
}

pub struct Coverage {
    /// What the programs write to.
    hits: TemporaryExecutable,
    files: BTreeMap<PathBuf, File>,
    /// The files that are part of a program with tests.
    built: BTreeSet<PathBuf>,
    /// For each probe of the program built last, its file and its place there.
    program: Vec<Option<(PathBuf, usize)>>,
}

impl Coverage {
    pub fn new() -> Result<Self, u8> {
        Ok(Self {
            hits: TemporaryExecutable::write(b"")?,
            files: BTreeMap::new(),
            built: BTreeSet::new(),
            program: Vec::new(),
        })
    }

    pub fn hits_file(&self) -> &Path {
        &self.hits.0
    }

    /// Build the program `text` of `path`. What comes behind `last_line` is not
    /// in the file.
    pub fn build(
        &mut self,
        path: &Path,
        text: &str,
        last_line: usize,
        config: NativeCompilerConfig,
    ) -> Result<Vec<u8>, String> {
        let found = find_modules(path, text)?;
        let name = path.display().to_string();
        let files: Vec<(String, PathBuf)> = found
            .iter()
            .map(|found| (found.module.path.clone(), found.file.clone()))
            .collect();
        let modules: Vec<_> = found.into_iter().map(|found| found.module).collect();
        let (bytes, probes) = compile_with_coverage(&name, STDLIB_PRELUDE, text, &modules, config)
            .map_err(|error| error.to_string())?;
        let own = files.iter().map(|(_, file)| file.as_path());
        self.built.extend(own.chain([path]).map(plain));
        let file_of = |probe: &Probe| {
            if probe.file == name {
                return (probe.line <= last_line).then(|| path.to_path_buf());
            }
            let module = files.iter().find(|(module, _)| *module == probe.file);
            module.map(|(_, file)| file.clone())
        };
        self.add_program(probes, file_of);
        Ok(bytes)
    }

    fn add_program(&mut self, probes: Vec<Probe>, file_of: impl Fn(&Probe) -> Option<PathBuf>) {
        let mut seen: BTreeMap<PathBuf, usize> = BTreeMap::new();
        self.program.clear();
        for probe in probes {
            let file = file_of(&probe);
            let place = file.filter(|file| !is_package(file)).map(|file| {
                let file = plain(&file);
                let index = seen.entry(file.clone()).or_default();
                let known = &mut self.files.entry(file.clone()).or_default().probes;
                if known.len() == *index {
                    known.push((probe.line, false));
                }
                *index += 1;
                (file, *index - 1)
            });
            self.program.push(place);
        }
    }

    /// Take over what the tests of the program built last have written.
    pub fn read_hits(&mut self) -> Result<(), u8> {
        let report = |error| {
            eprintln!("{}: {error}", self.hits.0.display());
            1
        };
        let hits = std::fs::read_to_string(&self.hits.0).map_err(report)?;
        std::fs::write(&self.hits.0, "").map_err(report)?;
        for line in hits.lines() {
            let probe = line.parse::<usize>().ok();
            if let Some(Some((file, index))) = probe.and_then(|probe| self.program.get(probe))
                && let Some(file) = self.files.get_mut(file)
            {
                file.probes[*index].1 = true;
            }
        }
        Ok(())
    }

    /// Count each source line once, even if several test programs use it.
    pub fn summary(self, asked: &[PathBuf]) -> Summary {
        let mut summary = Summary::default();
        for (path, file) in self.files {
            let mut lines: BTreeMap<usize, (usize, usize)> = BTreeMap::new();
            for (line, passed) in file.probes {
                let counts = lines.entry(line).or_default();
                counts.0 += usize::from(passed);
                counts.1 += 1;
            }
            let run = lines.values().filter(|(run, all)| run == all).count();
            summary.run += run;
            summary.all += lines.len();
            summary.files.push(LineCounts { path, run, lines });
        }
        summary.untested = asked
            .iter()
            .map(|file| plain(file))
            .filter(|file| !self.built.contains(file))
            .collect();
        summary
    }
}

struct LineCounts {
    path: PathBuf,
    run: usize,
    lines: BTreeMap<usize, (usize, usize)>,
}

#[derive(Default)]
pub struct Summary {
    files: Vec<LineCounts>,
    run: usize,
    all: usize,
    untested: Vec<PathBuf>,
}

impl Summary {
    pub fn failure(&self, minimum: usize) -> Option<String> {
        if minimum == 0 {
            return None;
        }
        let reason = if !self.untested.is_empty() {
            "some files are in no test".to_owned()
        } else if self.all == 0 {
            "there are no lines to measure".to_owned()
        } else if percent(self.run, self.all) < minimum {
            format!("only {}% of lines ran", percent(self.run, self.all))
        } else {
            return None;
        };
        Some(format!(
            "coverage requires at least {minimum}% but {reason}"
        ))
    }

    pub fn print(&self) {
        println!("\nLines run by the tests:");
        for LineCounts { path, run, lines } in &self.files {
            let these = |wanted: &dyn Fn(usize, usize) -> bool| {
                let numbers = lines.iter().enumerate();
                ranges(numbers.map(|(at, (line, (run, all)))| (at, *line, wanted(*run, *all))))
            };
            let mut text = format!(
                "  {}: {run} of {} ({}%)",
                path.display(),
                lines.len(),
                percent(*run, lines.len())
            );
            let missed = these(&|run, _| run == 0);
            if !missed.is_empty() {
                let _ = write!(text, ", not {missed}");
            }
            let partly = these(&|run, all| run > 0 && run < all);
            if !partly.is_empty() {
                let _ = write!(text, ", partly {partly}");
            }
            println!("{text}");
        }
        println!(
            "  {} of {} ({}%)",
            self.run,
            self.all,
            percent(self.run, self.all)
        );
        for file in &self.untested {
            println!("  {}: in no test", file.display());
        }
    }

    pub fn json(&self) -> Json {
        let mut files = Vec::new();
        for LineCounts { path, run, lines } in &self.files {
            let mut missed = Vec::new();
            let mut partial = Vec::new();
            for (&line, &(hits, probes)) in lines {
                if hits == 0 {
                    missed.push(Json::from(line));
                } else if hits < probes {
                    partial.push(Json::from(line));
                }
            }
            files.push(Json::object([
                ("file", path.display().to_string().into()),
                ("covered", (*run).into()),
                ("total", lines.len().into()),
                ("missed", missed.into()),
                ("partial", partial.into()),
            ]));
        }
        let untested: Vec<Json> = self
            .untested
            .iter()
            .map(|p| p.display().to_string().into())
            .collect();
        Json::object([
            ("covered", self.run.into()),
            ("total", self.all.into()),
            (
                "percent",
                if self.all == 0 {
                    Json::Null
                } else {
                    percent(self.run, self.all).into()
                },
            ),
            ("files", files.into()),
            ("untested", untested.into()),
        ])
    }
}

/// Rounded down: only everything is 100%.
fn percent(part: usize, whole: usize) -> usize {
    (part * 100).checked_div(whole).unwrap_or(100)
}

/// `3, 7-12`: the chosen lines, where a range goes over lines without code.
/// Each is given with its number among the lines that have code.
fn ranges(lines: impl Iterator<Item = (usize, usize, bool)>) -> String {
    let mut found: Vec<(usize, usize, usize)> = Vec::new();
    for (at, line, _) in lines.filter(|(_, _, chosen)| *chosen) {
        match found.last_mut() {
            Some((last_at, _, last)) if *last_at + 1 == at => {
                *last_at = at;
                *last = line;
            }
            _ => found.push((at, line, line)),
        }
    }
    found
        .iter()
        .map(|(_, first, last)| match first == last {
            true => first.to_string(),
            false => format!("{first}-{last}"),
        })
        .collect::<Vec<_>>()
        .join(", ")
}

/// Whether `klassic fetch` brought the file: its tests are somewhere else.
fn is_package(file: &Path) -> bool {
    file.components().any(|part| part.as_os_str() == ".klassic")
}

/// One name for each file: relative to the current directory if it is in there.
fn plain(file: &Path) -> PathBuf {
    let whole = file.canonicalize().unwrap_or_else(|_| file.to_path_buf());
    let here = std::env::current_dir().and_then(|here| here.canonicalize());
    match here.as_ref().map(|here| whole.strip_prefix(here)) {
        Ok(Ok(inside)) => inside.to_path_buf(),
        _ => whole,
    }
}
