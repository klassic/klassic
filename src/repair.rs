//! `klassic check --json`, `klassic check --fix` and `klassic rename`: what an
//! editor gets from the language server, for those who work without one.

use std::collections::{BTreeMap, HashMap, HashSet};
use std::fs;
use std::path::{Path, PathBuf};

use klassic_native::{NativeCompilerConfig, Problem, find_problems};
use klassic_span::{Severity, SourceFile, Span};

use crate::in_order::{all_processors, in_order};
use crate::json::Json;
use crate::modules::find_modules;
use crate::packages::Project;
use crate::project::source_files;
use crate::quick_fixes::{Fix, fixes};
use crate::workspace::{FileKey, Library, Meaning, Workspace, real_path};
use crate::{STDLIB_PRELUDE, load_program};

/// How often a file is looked at again. An import can bring a deprecated name
/// to light, whose replacement needs another import, and so on.
const MOST_ROUNDS: usize = 8;

/// A file and what is wrong with it.
struct Checked {
    source: SourceFile,
    problems: Vec<Problem>,
    /// The files of the modules it imports, by their names.
    modules: HashMap<String, (PathBuf, String)>,
}

fn look_at(path: &Path, config: NativeCompilerConfig) -> Result<Checked, String> {
    let text = load_program(path)?;
    let name = path.display().to_string();
    let mut modules = HashMap::new();
    let problems = match find_modules(path, &text) {
        Ok(found) => {
            let mut sources = Vec::new();
            for found in found {
                let source = found.module.source.clone();
                modules.insert(found.module.path.clone(), (found.file, source));
                sources.push(found.module);
            }
            find_problems(&name, STDLIB_PRELUDE, &text, &sources, config)
        }
        Err(message) => vec![Problem {
            module: None,
            span: Span::new(0, 0),
            severity: Severity::Error,
            message,
        }],
    };
    Ok(Checked {
        source: SourceFile::new(name, text),
        problems,
        modules,
    })
}

/// The project around `path`, whose files can be imported in it.
fn project_root(path: &Path) -> Option<PathBuf> {
    let directory = std::path::absolute(path).ok()?;
    let project = Project::around(directory.parent()?).ok()??;
    Some(project.root().to_path_buf())
}

/// The changes that may remove a problem of the file at `path`.
fn fixes_for(path: &Path, checked: &Checked, library: &Library) -> Vec<Vec<Fix>> {
    // It may have come from standard input.
    let texts = BTreeMap::from([(real_path(path), checked.source.text().to_owned())]);
    let roots: Vec<PathBuf> = project_root(path).into_iter().collect();
    let workspace = Workspace::new(&texts, &roots, library);
    let unit = workspace.unit(path);
    let fixes_of = |problem: &Problem| match &unit {
        Some(unit) if problem.module.is_none() => fixes(&workspace, path, unit, problem),
        _ => Vec::new(),
    };
    checked.problems.iter().map(fixes_of).collect()
}

/// Write the problems of `paths` as JSON to standard output.
pub fn report(paths: &[PathBuf], config: NativeCompilerConfig) -> Result<(), u8> {
    let files = source_files(paths)?;
    let mut failed = false;
    let mut shown = Vec::new();
    // A module with a mistake is seen from every file that imports it.
    let mut known = HashSet::new();
    let library = Library::default();
    in_order(
        all_processors(),
        &files,
        |path| look_at(path, config),
        |path, checked: Result<Checked, String>| {
            let checked = match checked {
                Ok(checked) => checked,
                Err(message) => {
                    failed = true;
                    shown.push(Json::object([
                        ("severity", "error".into()),
                        ("message", message.into()),
                    ]));
                    return Ok(());
                }
            };
            if checked.problems.is_empty() {
                return Ok(());
            }
            let fixes = fixes_for(path, &checked, &library);
            for (problem, fixes) in checked.problems.iter().zip(fixes) {
                failed |= config.deny_warnings || problem.severity == Severity::Error;
                let in_module;
                let source = match problem
                    .module
                    .as_ref()
                    .and_then(|module| checked.modules.get(module))
                {
                    Some((file, text)) => {
                        in_module = SourceFile::new(file.display().to_string(), text.as_str());
                        &in_module
                    }
                    None => &checked.source,
                };
                let entry = entry(source, problem, &fixes);
                let place = ["file", "line", "column", "message"];
                if known.insert(place.map(|part| entry.at(&[part]).to_string())) {
                    shown.push(entry);
                }
            }
            Ok(())
        },
    )?;
    println!(
        "{}",
        Json::object([("files", files.len().into()), ("problems", shown.into())])
    );
    if failed { Err(1) } else { Ok(()) }
}

fn entry(source: &SourceFile, problem: &Problem, fixes: &[Fix]) -> Json {
    let severity = match problem.severity {
        Severity::Error => "error",
        Severity::Warning => "warning",
    };
    let mut entry = Json::object([("file", source.name().into())]);
    for (name, value) in range(source, problem.span) {
        entry.set(name, value);
    }
    entry.set("severity", severity.into());
    entry.set("message", problem.message.as_str().into());
    if let Some(excerpt) = source.excerpt(problem.span) {
        entry.set("excerpt", excerpt.into());
    }
    let fixes: Vec<Json> = fixes
        .iter()
        .map(|fix| {
            let edits: Vec<Json> = fix
                .edits
                .iter()
                .map(|(span, text)| {
                    let mut edit = Json::object([]);
                    for (name, value) in range(source, *span) {
                        edit.set(name, value);
                    }
                    edit.set("text", text.as_str().into());
                    edit
                })
                .collect();
            Json::object([
                ("title", fix.title.as_str().into()),
                ("sure", is_sure(fix).into()),
                ("edits", edits.into()),
            ])
        })
        .collect();
    if !fixes.is_empty() {
        entry.set("fixes", fixes.into());
    }
    entry
}

/// Lines and columns count from 1, columns in characters, as in messages.
fn range(source: &SourceFile, span: Span) -> [(&'static str, Json); 4] {
    let (line, column) = source.line_col(span.start);
    let (end_line, end_column) = source.line_col(span.end);
    [
        ("line", line.into()),
        ("column", column.into()),
        ("endLine", end_line.into()),
        ("endColumn", end_column.into()),
    ]
}

/// Whether `--fix` makes the change without asking.
fn is_sure(fix: &Fix) -> bool {
    fix.preferred && fix.complete
}

/// Make the changes in `paths` that leave no doubt, and say which: on standard
/// error if the output is for other programs.
pub fn repair(paths: &[PathBuf], quiet: bool, config: NativeCompilerConfig) -> Result<(), u8> {
    let library = Library::default();
    for path in source_files(paths)? {
        if path == Path::new("-") {
            eprintln!("error: --fix changes files, and standard input is none");
            return Err(1);
        }
        for _ in 0..MOST_ROUNDS {
            // What cannot be read is reported by the check that follows.
            let Ok(checked) = look_at(&path, config) else {
                break;
            };
            let has_errors = checked
                .problems
                .iter()
                .any(|problem| problem.severity == Severity::Error);
            let mut edits: Vec<(Span, String)> = Vec::new();
            let mut titles = Vec::new();
            let fixes = fixes_for(&path, &checked, &library);
            for (problem, fixes) in checked.problems.iter().zip(fixes) {
                // What an unfinished program does not use it may still need.
                if has_errors && problem.severity == Severity::Warning {
                    continue;
                }
                for fix in fixes.into_iter().filter(is_sure) {
                    // Two imports of one module are the same line, or become
                    // one in the next round.
                    let is_free = |(span, _): &(Span, String)| {
                        edits
                            .iter()
                            .all(|(taken, _)| span.end < taken.start || taken.end < span.start)
                    };
                    if fix.edits.iter().all(is_free) {
                        let (line, _) = checked.source.line_col(problem.span.start);
                        titles.push(format!("{}:{line}: {}", path.display(), fix.title));
                        edits.extend(fix.edits);
                    }
                }
            }
            if edits.is_empty() {
                break;
            }
            if let Err(error) = change(&path, edits) {
                eprintln!("{}: {error}", path.display());
                return Err(1);
            }
            for title in titles {
                if quiet {
                    eprintln!("{title}");
                } else {
                    println!("{title}");
                }
            }
        }
    }
    Ok(())
}

/// Write the texts at the places in the file at `path`. The places are those of
/// `load_program`, which are the same in the file itself.
fn change(path: &Path, mut edits: Vec<(Span, String)>) -> std::io::Result<()> {
    let mut text = fs::read_to_string(path)?;
    edits.sort_by_key(|(span, _)| span.start);
    for (span, new) in edits.iter().rev() {
        text.replace_range(span.start..span.end, new);
    }
    fs::write(path, text)
}

/// Give what `old` means in a line of the file at `path` the name `new`, in
/// every file of the project, or of its directory if there is no project.
pub fn rename(
    path: &Path,
    line: usize,
    old: &str,
    new: &str,
    config: NativeCompilerConfig,
) -> Result<(), String> {
    let text = load_program(path)?;
    let whole = std::path::absolute(path).map_err(|error| error.to_string())?;
    let directory = whole.parent().unwrap_or(&whole).to_path_buf();
    let roots = [project_root(path).unwrap_or(directory)].map(|root| {
        // The workspace knows files by their paths without links.
        real_path(&root)
    });
    let texts = BTreeMap::new();
    let library = Library::default();
    let workspace = Workspace::new(&texts, &roots, &library);
    let Some(unit) = workspace.unit(path) else {
        return Err(format!(
            "{} has a syntax error; `klassic check` shows it",
            path.display()
        ));
    };
    let source = SourceFile::new("", text);
    let mut unclear = false;
    let mut declared = None;
    let words = unit.names.words().iter();
    for word in words.filter(|word| word.text == old && source.line_col(word.span.start).0 == line)
    {
        match workspace.meaning(&unit, word) {
            Meaning::Declared(found) => {
                declared = Some(found);
                break;
            }
            Meaning::Open => unclear = true,
            Meaning::Nothing => {}
        }
    }
    let place = format!("{}:{line}", path.display());
    let Some(declared) = declared else {
        return Err(if unclear {
            format!(
                "{place}: it is not known what `{old}` belongs to here; name it where it is declared"
            )
        } else {
            format!("{place}: there is no `{old}` here that a file declares")
        });
    };
    if let FileKey::Library(module) = &declared.unit.file {
        return Err(format!(
            "`{old}` belongs to the standard library, `{module}`"
        ));
    }
    let current = std::env::current_dir().map(|path| real_path(&path));
    for uses in workspace.rename(&declared, new, config)? {
        let FileKey::Disk(file) = &uses.unit.file else {
            continue;
        };
        let count = uses.places.len();
        let edits = uses.places.iter();
        let edits = edits.map(|span| (*span, uses.text_at(*span, new)));
        let shown = match &current {
            Ok(current) => file.strip_prefix(current).unwrap_or(file),
            Err(_) => file,
        };
        change(file, edits.collect()).map_err(|error| format!("{}: {error}", shown.display()))?;
        let times = if count == 1 { "place" } else { "places" };
        println!("{}: {count} {times}", shown.display());
    }
    Ok(())
}
