//! What a program can use, for looking it up without a browser: `klassic doc
//! --brief`, `klassic doc --search` and `klassic guide`. It comes out of the
//! compiler that will build the program, so it always fits that version.

use std::fmt::Write as _;

use klassic_native::{EVERYDAY_MODULES, notes_for};
use klassic_runtime::STDLIB_MODULES;
use klassic_span::Span;
use klassic_types::{BuiltinDoc, builtin_doc, builtin_method_doc, builtin_names};

use crate::STDLIB_PRELUDE;
use crate::doc::{
    Entry, Page, Section, apart_from, first_sentence, library_introduction, library_page,
};

/// The language on a few pages, for someone who knows others.
pub const GUIDE: &str = include_str!("guide.md");

/// The name under which `klassic doc` shows what needs no import.
pub const BUILTINS: &str = "builtins";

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
    let mut add = |section, name: &str, ty: &str, doc: Option<BuiltinDoc>| {
        let (code, comment) = described(name, ty, doc);
        entries.push(Entry {
            section,
            name: name.to_owned(),
            code,
            comment,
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
            add(Section::Functions, name, &note.ty, builtin_doc(name));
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
            let doc = builtin_method_doc(receiver_name(ty), &member.name);
            let section = Section::Methods(ty.to_owned());
            add(section, &member.name, &apart_from(ty, &shown), doc);
        }
    }
    Page {
        module: BUILTINS.to_owned(),
        introduction: "What needs no import.".to_owned(),
        entries,
    }
}

/// `List` of `List<a>`.
pub fn receiver_name(ty: &str) -> &str {
    ty.split('<').next().unwrap_or(ty)
}

/// A builtin of type `ty` as a declaration, such as `def at(index: Int): String`,
/// and what it does.
fn described(name: &str, ty: &str, doc: Option<BuiltinDoc>) -> (String, String) {
    let Some(doc) = doc else {
        return (format!("{name}: {ty}"), String::new());
    };
    let mut code = format!("def {name}");
    let mut rest = ty;
    for group in doc.params.trim_matches(['(', ')']).split(")(") {
        let (types, result) = parameter_types(rest);
        rest = result;
        let names = group.split(", ").filter(|name| !name.is_empty());
        let params: Vec<String> = names
            .zip(types)
            .map(|(name, ty)| match name.contains(": ") {
                true => name.to_owned(),
                false => format!("{name}: {ty}"),
            })
            .collect();
        let _ = write!(code, "({})", params.join(", "));
    }
    let _ = write!(code, ": {}", doc.result.unwrap_or(rest));
    (code, doc.text.to_owned())
}

/// The types of the parameters and of the result of a function type.
fn parameter_types(ty: &str) -> (Vec<&str>, &str) {
    let mut depth = 0;
    let mut types = Vec::new();
    let mut start = 1;
    let mut before = ' ';
    for (at, c) in ty.char_indices() {
        match c {
            '(' | '<' | '{' => depth += 1,
            ')' | '}' => depth -= 1,
            '>' if before != '=' => depth -= 1,
            _ => {}
        }
        if (c == ',' && depth == 1) || depth == 0 {
            types.push(ty[start..at].trim());
            start = at + 1;
        }
        if depth == 0 {
            break;
        }
        before = c;
    }
    types.retain(|ty| !ty.is_empty());
    let result = ty.get(start..).unwrap_or_default();
    (types, result.trim_start_matches(" => "))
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
pub fn library() -> impl Iterator<Item = &'static str> {
    STDLIB_MODULES
        .iter()
        .map(|module| module.path)
        // What ends in `_data` are tables that others are made from.
        .filter(|path| path.split('.').count() == 2 && !path.ends_with("_data"))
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
pub fn line(entry: &Entry) -> String {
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

/// Whether a method of a builtin type says the same as this function: of
/// `Map#get(map, key)` and `map.get(key)`, one is enough.
pub fn is_method_too(entry: &Entry, page: &Page) -> bool {
    if entry.section != Section::Functions {
        return false;
    }
    let (receiver, name) = entry.name.split_once('#').unwrap_or(("", &entry.name));
    page.entries.iter().any(|other| match &other.section {
        Section::Methods(of) => {
            other.name == name && (receiver_name(of) == receiver || receiver.is_empty())
        }
        _ => false,
    })
}

/// The declarations of a module, one on each line.
pub fn brief(page: &Page) -> String {
    let mut text = format!("# {}\n", page.module);
    let is_builtins = page.module == BUILTINS;
    if is_builtins {
        text.push_str("Methods can be called as functions: `m.get(k)` is `Map#get(m, k)`.\n");
    } else {
        let _ = writeln!(text, "import {}", page.module);
        if EVERYDAY_MODULES.contains(&page.module.as_str()) {
            text.push_str("It needs no import: its names are known in every program.\n");
        }
    }
    for (section, entries) in page.sections() {
        if let Section::Methods(receiver) = section {
            let _ = writeln!(text, "## methods of {receiver}");
        }
        for entry in entries.iter().filter(|entry| entry.deprecated.is_none()) {
            if is_builtins && is_method_too(entry, page) {
                continue;
            }
            text.push_str(&line(entry));
            text.push('\n');
        }
    }
    text
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_module_has_a_summary_for_the_book_index() {
        for line in modules().lines() {
            let (name, about) = line.split_once(": ").expect(line);
            assert!(!name.is_empty() && !about.trim().is_empty(), "{line}");
        }
    }

    #[test]
    fn builtins_are_described_with_their_parameters() {
        let page = builtins();
        for entry in &page.entries {
            assert!(!entry.comment.is_empty(), "{} in builtins.txt", entry.code);
        }
        let has = |code: &str| assert!(page.entries.iter().any(|it| it.code == code), "{code}");
        has("def padStart(width: Int, fill: String = \" \"): String");
        has("def Map#keys(map: Map<'a, 'b>): List<'a>");
        has("def foldLeft(initial: 'b, f: ('b, a) => 'b): 'b");
        has("def assertResult(expected: 'a)(actual: 'a): Unit");
        has("def sqrt(x: Double): Double");
    }
}
