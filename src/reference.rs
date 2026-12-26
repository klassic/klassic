//! What a program can use, for looking it up without a browser: `klassic doc
//! --brief`, `klassic doc --search` and `klassic guide`. It comes out of the
//! compiler that will build the program, so it always fits that version.

use std::fmt::Write as _;
use std::path::PathBuf;

use klassic_native::notes_for;
use klassic_runtime::STDLIB_MODULES;
use klassic_span::Span;
use klassic_types::builtin_names;

use crate::STDLIB_PRELUDE;
use crate::doc::{
    Entry, Page, Section, apart_from, first_sentence, library_introduction, library_page, pages_of,
};
use crate::in_order::{all_processors, in_order};

/// The language on a few pages, for someone who knows others.
pub const GUIDE: &str = include_str!("guide.md");

/// The name under which `klassic doc` shows what needs no import.
pub const BUILTINS: &str = "builtins";

/// How many results a search shows.
const MOST_RESULTS: usize = 40;

/// The types whose methods need no import, and one of each whose parameters
/// can be told apart in the types of its methods.
const BUILTIN_TYPES: [(&str, &str); 5] = [
    ("String", "String"),
    ("List<a>", "List<Int8>"),
    ("Map<k, v>", "Map<Int16, UInt16>"),
    ("Set<a>", "Set<Int8>"),
    ("Array<a>", "Array<Int8>"),
];

/// What needs no import: functions, and methods of builtin types.
pub fn builtins() -> Page {
    let mut names: Vec<String> = builtin_names()
        .into_iter()
        .filter(|name| !name.starts_with("__"))
        .collect();
    names.sort();
    let mut entries = Vec::new();
    let mut add = |section, name: &str, code: String| {
        entries.push(Entry {
            section,
            name: name.to_owned(),
            code,
            comment: String::new(),
            deprecated: None,
        });
    };
    // Each name alone is an expression whose type the checker writes down.
    let program = names.join("\n");
    let notes = notes_for(STDLIB_PRELUDE, &program, &[], None).types;
    let mut start = 0;
    for name in &names {
        let span = Span::new(start, start + name.len());
        start = span.end + 1;
        let Some(note) = notes.iter().find(|note| note.span == span) else {
            continue;
        };
        // `mkdir` is `Dir#mkdir`, which says more.
        let ending = format!("#{name}");
        let is_short_form = names.iter().any(|other| other.ends_with(&ending));
        if !is_short_form {
            add(Section::Functions, name, format!("{name}: {}", note.ty));
        }
    }
    for (ty, sample) in BUILTIN_TYPES {
        let members = |ty: &str| {
            let program = format!("def of<a, k, v>(it: {ty}) = it.__here");
            notes_for(STDLIB_PRELUDE, &program, &[], Some(program.len())).members
        };
        let sampled = members(sample);
        for member in members(ty) {
            if member.name.contains("__") {
                continue;
            }
            // Some fit only certain elements, like `join`.
            let known = sampled.iter().find(|known| known.name == member.name);
            let shown = known.map_or(member.ty, |known| {
                known
                    .ty
                    .replace("UInt16", "v")
                    .replace("Int16", "k")
                    .replace("Int8", "a")
            });
            let code = format!("{}: {}", member.name, apart_from(ty, &shown));
            add(Section::Methods(ty.to_owned()), &member.name, code);
        }
    }
    Page {
        module: BUILTINS.to_owned(),
        introduction: "What needs no import.".to_owned(),
        entries,
    }
}

/// The page called `name`, if it does not come from a file.
pub fn page(name: &str) -> Option<Page> {
    if name == BUILTINS {
        return Some(builtins());
    }
    library_page(name)
}

/// Whether there is such a page.
pub fn is_page(name: &str) -> bool {
    name == BUILTINS || STDLIB_MODULES.iter().any(|module| module.path == name)
}

/// The modules of the standard library that a program imports itself.
fn library() -> impl Iterator<Item = &'static str> {
    STDLIB_MODULES
        .iter()
        .map(|module| module.path)
        .filter(|path| path.split('.').count() == 2)
}

/// The modules of the standard library, with a sentence about each.
pub fn modules() -> String {
    let mut text = format!("{BUILTINS}: what needs no import\n");
    for module in library() {
        text.push_str(module);
        let about = first_sentence(&library_introduction(module).unwrap_or_default());
        if !about.is_empty() {
            let _ = write!(text, ": {about}");
        }
        text.push('\n');
    }
    text
}

/// One line for an entry: its declaration and a sentence about it.
fn line(entry: &Entry) -> String {
    let mut code = entry.code.split_whitespace().collect::<Vec<_>>().join(" ");
    // The type that the compiler has found stands in a comment already.
    let mut separator = if code.contains(" // ") { "; " } else { "  // " };
    let mut note = |text: &str| {
        code.push_str(separator);
        code.push_str(text);
        separator = "; ";
    };
    let about = first_sentence(&entry.comment);
    if !about.is_empty() {
        note(&about);
    }
    if let Some(instead) = &entry.deprecated {
        note(&format!("deprecated: {instead}"));
    }
    code
}

/// The declarations of a module, one on each line.
pub fn brief(page: &Page) -> String {
    let mut text = format!("# {}\n", page.module);
    if page.module != BUILTINS {
        let _ = writeln!(text, "import {}", page.module);
    }
    for (section, entries) in page.sections() {
        if let Section::Methods(receiver) = section {
            let _ = writeln!(text, "## methods of {receiver}");
        }
        for entry in entries.iter().filter(|entry| entry.deprecated.is_none()) {
            text.push_str(&line(entry));
            text.push('\n');
        }
    }
    text
}

/// How well an entry fits the words of a search: less is better.
fn distance(entry: &Entry, module: &str, words: &[String]) -> Option<usize> {
    let name = entry.name.to_lowercase();
    let receiver = match &entry.section {
        Section::Methods(receiver) => receiver.to_lowercase(),
        _ => String::new(),
    };
    let code = entry.code.to_lowercase();
    let comment = entry.comment.to_lowercase();
    let mut total = 0;
    for word in words {
        total += if name == *word {
            0
        } else if name.starts_with(word.as_str()) {
            1
        } else if name.contains(word.as_str()) {
            2
        } else if module.contains(word.as_str()) || receiver.contains(word.as_str()) {
            3
        } else if code.contains(word.as_str()) {
            4
        } else if comment.contains(word.as_str()) {
            5
        } else {
            return None;
        };
    }
    Some(total)
}

/// The declarations in the standard library, and in `paths`, that have all of
/// the words, the best ones first.
pub fn search(wanted: &str, paths: &[PathBuf]) -> Result<String, u8> {
    let words: Vec<String> = wanted
        .to_lowercase()
        .split_whitespace()
        .map(str::to_owned)
        .collect();
    let mut pages = Vec::new();
    let names: Vec<&str> = std::iter::once(BUILTINS).chain(library()).collect();
    in_order(
        all_processors(),
        &names,
        |name| page(name),
        |_, page| {
            pages.extend(page);
            Ok(())
        },
    )?;
    pages.extend(pages_of(paths)?.0);
    let mut found = Vec::new();
    for page in &pages {
        for entry in &page.entries {
            if entry.deprecated.is_none()
                && let Some(distance) = distance(entry, &page.module, &words)
            {
                let receiver = match &entry.section {
                    Section::Methods(receiver) => format!(", method of {receiver}"),
                    _ => String::new(),
                };
                let shown = format!("{}{receiver}: {}\n", page.module, line(entry));
                found.push((distance, shown));
            }
        }
    }
    // What fits equally well stays in the order of the modules.
    found.sort_by_key(|(distance, _)| *distance);
    let mut text: String = found
        .iter()
        .take(MOST_RESULTS)
        .map(|(_, shown)| shown.as_str())
        .collect();
    if found.is_empty() {
        let _ = writeln!(text, "nothing has all of these words: {}", words.join(", "));
    } else if found.len() > MOST_RESULTS {
        let _ = writeln!(text, "and {} more", found.len() - MOST_RESULTS);
    }
    Ok(text)
}
