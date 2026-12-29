//! Changes an editor can offer for an error or a warning, and what can be
//! imported to get a name.

use std::path::Path;
use std::rc::Rc;

use klassic_native::Problem;
use klassic_runtime::STDLIB_MODULES;
use klassic_span::Span;
use klassic_syntax::names::{ImportedModule, Name, NameKind, Names, Word};
use klassic_syntax::old_records::without_hashes;

use crate::workspace::{FileKey, Unit, Workspace};

/// One change to the file the problem is in.
pub struct Fix {
    pub title: String,
    /// Where to write what, none of them overlapping.
    pub edits: Vec<(Span, String)>,
    /// Whether it is most likely what was meant.
    pub preferred: bool,
    /// Whether it leaves nothing for its author to think about, once it is
    /// `preferred`. One that hides a warning or adds an unfinished part does.
    pub complete: bool,
}

impl Fix {
    fn new(title: String, edits: Vec<(Span, String)>) -> Self {
        Self {
            title,
            edits,
            preferred: false,
            complete: true,
        }
    }
}

/// A module that declares a name, or an extension method of that name.
pub struct Source {
    pub module: String,
    /// `None` for a method, which comes with the whole module.
    pub member: Option<String>,
}

/// The changes that may remove `problem`, which is in `unit`.
pub fn fixes(workspace: &Workspace, path: &Path, unit: &Unit, problem: &Problem) -> Vec<Fix> {
    let message = problem.message.as_str();
    let text = unit.source.text();
    let mut found = Vec::new();
    let named = quoted(message);
    let word = named.and_then(|name| word_in(&unit.names, problem.span, name));

    if message.starts_with("undefined variable")
        || message.starts_with("unknown type")
        || message.starts_with("unknown record")
        || message.starts_with("no method or field")
        || message.contains("is not supported by the native compiler")
    {
        let is_method = message.starts_with("no method or field");
        for source in named.map_or(Vec::new(), |name| sources_of(workspace, path, name)) {
            if source.member.is_none() != is_method {
                continue;
            }
            let title = match &source.member {
                Some(member) => format!("Import `{member}` from `{}`", source.module),
                None => format!("Import `{}`", source.module),
            };
            if let Some(edit) = import_edit(text, &unit.names, &source) {
                found.push(Fix::new(title, vec![edit]));
            }
        }
    }
    if let Some((_, meant)) = message.split_once("did you mean `")
        && let Some((meant, _)) = meant.split_once('`')
        && let Some(word) = word
    {
        found.push(Fix::new(
            format!("Change it to `{meant}`"),
            vec![(word.span, meant.to_string())],
        ));
    }
    if message.starts_with("nothing uses")
        && let Some(import) = unit
            .names
            .imports
            .iter()
            .find(|import| import.span == problem.span)
    {
        found.push(without_unused(text, import, message));
    } else if message.starts_with("nothing uses")
        && message.contains("if that is meant")
        && let (Some(word), Some(name)) = (word, named)
    {
        found.push(Fix {
            complete: false,
            ..Fix::new(
                format!("Name it `_{name}`"),
                vec![(word.span, format!("_{name}"))],
            )
        });
    }
    if let Some((_, missing)) = message.split_once("is not exhaustive: missing ")
        && let Some(edit) = missing_arms(text, problem.span, &patterns(missing))
    {
        found.push(Fix {
            complete: false,
            ..Fix::new("Add the missing cases".to_string(), vec![edit])
        });
    }
    if message.contains("is the old way to write the record") {
        let edits = without_hashes(&unit.source, |name| fields_of(workspace, unit, name));
        if !edits.is_empty() {
            found.push(Fix::new("Write records without `#`".to_string(), edits));
        }
    }
    // Several modules may have a method of the name; the message says which one
    // has it for the type at hand.
    let named_module = message
        .split_once(" -- `import ")
        .and_then(|(_, rest)| rest.split_once("` brings one"))
        .map(|(module, _)| module);
    let from_module = |fix: &&mut Fix| {
        named_module.is_some_and(|module| {
            fix.title == format!("Import `{module}`")
                || fix.title.ends_with(&format!("from `{module}`"))
        })
    };
    if let [only] = found.as_mut_slice() {
        only.preferred = true;
    } else if let Some(fix) = found.iter_mut().find(from_module) {
        fix.preferred = true;
    }
    found
}

/// The fields of the record `name`, as it is known in `unit`.
fn fields_of(workspace: &Workspace, unit: &Unit, name: &str) -> Option<Vec<String>> {
    let declared_in = |names: &Names| {
        let is_it = |known: &&Name| known.kind == NameKind::Record && known.name == name;
        // Functions can have records of their own, with the same name.
        if names.names.iter().filter(is_it).count() != 1 {
            return None;
        }
        let fields = names
            .names
            .iter()
            .filter(|field| field.kind == NameKind::Field && field.owner.as_deref() == Some(name));
        Some(fields.map(|field| field.name.clone()).collect())
    };
    let mut modules = workspace.imported_by(unit);
    declared_in(&unit.names).or_else(|| {
        modules.find_map(|module| {
            if module.names.private.iter().any(|hidden| hidden == name) {
                return None;
            }
            declared_in(&module.names)
        })
    })
}

/// The first name a message puts in backquotes.
fn quoted(message: &str) -> Option<&str> {
    message.split('`').nth(1)
}

fn word_in<'a>(names: &'a Names, span: Span, text: &str) -> Option<&'a Word> {
    let inside = |word: &&Word| span.start <= word.span.start && word.span.end <= span.end;
    let mut words = names.words().iter().filter(inside);
    // `a.foo().foo`: the message is about the last one.
    words.rfind(|word| word.text == text)
}

/// The modules that a program at `path` could import for `name`.
pub fn sources_of(workspace: &Workspace, path: &Path, name: &str) -> Vec<Source> {
    let mut found = Vec::new();
    for (module, unit) in modules(workspace, path) {
        let names = &unit.names;
        for known in names.names.iter().filter(|known| known.name == name) {
            let is_method = known.kind == NameKind::Method;
            if (known.top_level || is_method) && names.is_exported(known) {
                found.push(Source {
                    module: module.clone(),
                    member: (!is_method).then(|| known.name.clone()),
                });
            }
        }
    }
    found.sort_by(|a, b| (&a.module, &a.member).cmp(&(&b.module, &b.member)));
    found.dedup_by(|a, b| a.module == b.module && a.member == b.member);
    found
}

/// Every module that a program at `path` can import, with what it declares.
pub fn modules<'w>(
    workspace: &'w Workspace,
    path: &Path,
) -> impl Iterator<Item = (String, Rc<Unit>)> + 'w {
    let library = STDLIB_MODULES.iter().filter_map(|module| {
        Some((
            module.path.to_string(),
            workspace.at(&FileKey::Library(module.path))?,
        ))
    });
    library.chain(workspace.importable(path))
}

/// How to import `source` in a file with `text`; `None` if it is already.
pub fn import_edit(text: &str, names: &Names, source: &Source) -> Option<(Span, String)> {
    let same = |import: &&ImportedModule| import.path == source.module && import.alias.is_none();
    if let Some(import) = names.imports.iter().find(same) {
        let member = source.member.as_ref()?;
        let members = import.members.as_ref()?;
        if members.contains(member) {
            return None;
        }
        let written = &text[import.span.start..import.span.end];
        let end = import.span.start + written[..written.rfind('}')?].trim_end().len();
        return Some((Span::new(end, end), format!(", {member}")));
    }
    let line = match &source.member {
        Some(member) => format!("import {}.{{{member}}}\n", source.module),
        None => format!("import {}\n", source.module),
    };
    let line_after = |at: usize| text[at..].find('\n').map(|end| at + end + 1);
    let (at, line) = match (names.imports.last(), &names.module) {
        (Some(last), _) => (line_after(last.span.end), line),
        (None, Some(header)) => (line_after(header.end), format!("\n{line}")),
        (None, None) if text.starts_with("//") => {
            // Behind the comment about the program.
            let comment = text
                .split_inclusive('\n')
                .take_while(|line| line.starts_with("//"));
            (Some(comment.map(str::len).sum()), line)
        }
        (None, None) => (Some(0), line),
    };
    Some(match at {
        Some(at) => (Span::new(at, at), line),
        None => (
            Span::new(text.len(), text.len()),
            format!("\n{}", line.trim_end()),
        ),
    })
}

/// `import` without what `message` says nothing uses.
fn without_unused(text: &str, import: &ImportedModule, message: &str) -> Fix {
    let unused: Vec<&str> = message.split('`').skip(1).step_by(2).collect();
    let left: Vec<&str> = match &import.members {
        Some(members) => members
            .iter()
            .map(String::as_str)
            .filter(|member| !unused.contains(member))
            .collect(),
        None => Vec::new(),
    };
    if !left.is_empty() {
        let kept = format!("import {}.{{{}}}", import.path, left.join(", "));
        return Fix::new(
            "Remove what is not used".to_string(),
            vec![(import.span, kept)],
        );
    }
    let start = text[..import.span.start].rfind('\n').map_or(0, |at| at + 1);
    let end = text[import.span.end..]
        .find('\n')
        .map_or(text.len(), |at| import.span.end + at + 1);
    let alone = text[start..import.span.start].trim().is_empty()
        && text[import.span.end..end].trim().is_empty();
    let line = if alone {
        Span::new(start, end)
    } else {
        import.span
    };
    Fix::new("Remove the import".to_string(), vec![(line, String::new())])
}

/// The patterns in a list of them, whose commas may be inside brackets.
fn patterns(list: &str) -> Vec<&str> {
    let mut found = Vec::new();
    let mut depth = 0usize;
    let mut start = 0;
    for (at, ch) in list.char_indices() {
        match ch {
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                found.push(list[start..at].trim());
                start = at + 1;
            }
            _ => {}
        }
    }
    found.push(list[start..].trim());
    found
}

/// Put cases for `patterns` at the end of the `match` at `span`.
fn missing_arms(text: &str, span: Span, patterns: &[&str]) -> Option<(Span, String)> {
    let written = text.get(span.start..span.end)?.strip_suffix('}')?;
    let filled = span.start + written.trim_end().len();
    let case = |pattern: &&str| format!("case {pattern} => ToDo()");
    let cases: Vec<String> = patterns.iter().map(case).collect();
    let is_empty = text[..filled].ends_with('{');
    let brace = span.end - 1;
    if !text[filled..brace].contains('\n') {
        let first = if is_empty { " " } else { "; " };
        let added = format!("{first}{} ", cases.join("; "));
        return Some((Span::new(filled, brace), added));
    }
    let line = text[..brace].rfind('\n').map_or(0, |at| at + 1);
    let indent = &text[line..brace];
    let mut added = String::new();
    for case in cases {
        added.push_str(&format!("\n{indent}  {case}"));
    }
    Some((Span::new(filled, filled), added))
}
