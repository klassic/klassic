//! `klassic doc`: Markdown about modules, out of their declarations and the
//! comments above them.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use klassic_native::notes_for;
use klassic_runtime::STDLIB_MODULES;
use klassic_span::{SourceFile, Span};
use klassic_syntax::{DefDetails, Expr, is_default_name, parse_source};
use klassic_types::TypeNote;

use crate::project::source_files;
use crate::reference;
use crate::{STDLIB_PRELUDE, read_program, user_modules_for};

/// A module as others see it.
pub struct Page {
    pub module: String,
    /// What the module says about itself.
    pub introduction: String,
    pub entries: Vec<Entry>,
}

/// What a module declares.
pub struct Entry {
    pub section: Section,
    pub name: String,
    /// The declaration without its body.
    pub code: String,
    /// The comment above it.
    pub comment: String,
    /// What to use instead; may be empty.
    pub deprecated: Option<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Section {
    Types,
    Values,
    Functions,
    /// Of values of this type.
    Methods(String),
}

impl Page {
    /// The entries in the order they are shown in, each kind together.
    pub fn sections(&self) -> Vec<(&Section, Vec<&Entry>)> {
        let mut sections = vec![
            (&Section::Types, Vec::new()),
            (&Section::Values, Vec::new()),
            (&Section::Functions, Vec::new()),
        ];
        for entry in &self.entries {
            match sections
                .iter_mut()
                .find(|(section, _)| **section == entry.section)
            {
                Some((_, entries)) => entries.push(entry),
                None => sections.push((&entry.section, vec![entry])),
            }
        }
        sections.retain(|(_, entries)| !entries.is_empty());
        sections
    }

    pub fn markdown(&self) -> String {
        let mut page = format!("# {}\n", self.module);
        if !self.introduction.is_empty() {
            let _ = write!(page, "\n{}\n", self.introduction);
        }
        for (section, entries) in self.sections() {
            let title = match section {
                Section::Types => "Types".to_owned(),
                Section::Values => "Values".to_owned(),
                Section::Functions => "Functions".to_owned(),
                Section::Methods(receiver) => format!("Methods of `{receiver}`"),
            };
            let _ = write!(page, "\n## {title}\n");
            for entry in entries {
                let _ = write!(
                    page,
                    "\n### {}\n\n```klassic\n{}\n```\n",
                    entry.name, entry.code
                );
                if !entry.comment.is_empty() {
                    let _ = write!(page, "\n{}\n", entry.comment);
                }
                if let Some(message) = &entry.deprecated {
                    let colon = if message.is_empty() { "" } else { ": " };
                    let _ = write!(page, "\n**Deprecated**{colon}{message}\n");
                }
            }
        }
        page
    }
}

/// How `klassic doc` shows the modules.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Form {
    /// On standard output.
    Whole,
    /// The same with one line for each declaration.
    Brief,
    /// A file for each in this directory, with an index.
    Files(PathBuf),
}

/// Describe the modules among `paths`, which can also name modules of the
/// standard library. Files that are no modules have nobody who would import
/// them and are passed over.
pub fn doc(paths: &[PathBuf], form: &Form) -> Result<(), u8> {
    let (mut pages, failed) = pages_of(paths)?;
    if pages.is_empty() && !failed {
        eprintln!("error: no modules found; a module begins with `module <name>`");
        return Err(1);
    }
    pages.sort_by(|a, b| a.module.cmp(&b.module));
    match form {
        Form::Whole => {
            let texts: Vec<String> = pages.iter().map(Page::markdown).collect();
            print!("{}", texts.join("\n"));
        }
        Form::Brief => {
            let texts: Vec<String> = pages.iter().map(reference::brief).collect();
            print!("{}", texts.join("\n"));
        }
        Form::Files(directory) => write_pages(&pages, directory).map_err(|error| {
            eprintln!("{}: {error}", directory.display());
            1
        })?,
    }
    if failed { Err(1) } else { Ok(()) }
}

/// The pages of the modules among `paths`, and whether there were mistakes in
/// some files, which are reported and left out.
pub fn pages_of(paths: &[PathBuf]) -> Result<(Vec<Page>, bool), u8> {
    let mut pages = Vec::new();
    let mut files = Vec::new();
    for path in paths {
        // A directory called `std.list` goes before the module.
        match reference::page(&path.to_string_lossy()).filter(|_| !path.exists()) {
            Some(page) => pages.push(page),
            None => files.push(path.clone()),
        }
    }
    let mut failed = false;
    for path in source_files(&files)? {
        match page_of(&path) {
            Ok(page) => pages.extend(page),
            Err(_) => failed = true,
        }
    }
    Ok((pages, failed))
}

fn write_pages(pages: &[Page], directory: &Path) -> std::io::Result<()> {
    std::fs::create_dir_all(directory)?;
    let mut index = String::from("# Modules\n\n");
    for page in pages {
        let module = &page.module;
        std::fs::write(directory.join(format!("{module}.md")), page.markdown())?;
        let _ = write!(index, "- [{module}]({module}.md)");
        let about = first_sentence(&page.introduction);
        if !about.is_empty() {
            let _ = write!(index, ": {about}");
        }
        index.push('\n');
    }
    std::fs::write(directory.join("index.md"), index)
}

pub fn first_sentence(text: &str) -> String {
    let paragraph = text.split("\n\n").next().unwrap_or_default();
    let line = paragraph.split_whitespace().collect::<Vec<_>>().join(" ");
    match line.find(". ") {
        Some(end) => line[..=end].to_owned(),
        None => line,
    }
}

/// The text and the syntax of a module of the standard library.
fn library_module(module: &str) -> Option<(&'static str, Expr)> {
    let known = STDLIB_MODULES.iter().find(|known| known.path == module)?;
    let source = SourceFile::new(known.path, known.source);
    Some((known.source, parse_source(&source).ok()?))
}

/// The page of a module of the standard library.
pub fn library_page(module: &str) -> Option<Page> {
    let (text, program) = library_module(module)?;
    let notes = notes_for(STDLIB_PRELUDE, text, &[], None).types;
    page_from(text, program, &notes)
}

/// The same without the types that the compiler finds out, which takes much
/// less time.
pub fn library_outline(module: &str) -> Option<Page> {
    let (text, program) = library_module(module)?;
    page_from(text, program, &[])
}

/// What the page of a module of the standard library begins with. Finding out
/// the types for the rest takes much longer.
pub fn library_introduction(module: &str) -> Option<String> {
    let (text, program) = library_module(module)?;
    let items = top_level(program);
    let (_, _, header) = module_header(&items)?;
    Some(introduction_of(text, &items, header))
}

/// The page of the module in `path`, if it is one.
fn page_of(path: &Path) -> Result<Option<Page>, u8> {
    let text = read_program(path)?;
    let source = SourceFile::new(path.display().to_string(), text.as_str());
    let program = parse_source(&source).map_err(|error| {
        eprintln!("{}", error.render_with_excerpt(&source));
        1
    })?;
    let modules = user_modules_for(path, &text)?;
    let notes = notes_for(STDLIB_PRELUDE, &text, &modules, None).types;
    Ok(page_from(&text, program, &notes))
}

/// The page of the module `program`, whose source is `text`, with the types in
/// `notes` where the source has none.
fn page_from(text: &str, program: Expr, notes: &[TypeNote]) -> Option<Page> {
    let items = top_level(program);
    let (module, hidden, header) = module_header(&items)?;
    let hidden: std::collections::HashSet<_> = hidden.iter().copied().collect();
    let mut entries = Vec::new();
    for item in &items {
        if hidden.contains(&item.span()) {
            continue;
        }
        match item {
            Expr::RecordDeclaration { name, span, .. }
            | Expr::EnumDeclaration { name, span, .. }
            | Expr::TypeAlias { name, span, .. }
            | Expr::TypeClassDeclaration { name, span, .. } => {
                let code = &text[span.start..span.end];
                entries.push(entry(Section::Types, name, code, text, *span));
            }
            Expr::VarDecl {
                name,
                mutable,
                annotation,
                span,
                ..
            } => {
                let keyword = if *mutable { "mutable" } else { "val" };
                let ty = match annotation {
                    Some(annotation) => Some(annotation.text.as_str()),
                    None => noted(notes, *span),
                };
                let code = match ty {
                    Some(ty) => format!("{keyword} {name}: {ty}"),
                    None => format!("{keyword} {name}"),
                };
                entries.push(entry(Section::Values, name, &code, text, *span));
            }
            Expr::DefDecl { .. } => {
                entries.extend(function(Section::Functions, item, text, notes));
            }
            Expr::TheoremDeclaration { name, body, .. } => {
                let code = declaration(text, item.span(), body.span());
                entries.push(entry(Section::Functions, name, code, text, item.span()));
            }
            Expr::AxiomDeclaration { name, span, .. } => {
                let code = &text[span.start..span.end];
                entries.push(entry(Section::Functions, name, code, text, *span));
            }
            Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                ..
            } => {
                let receiver = &text[receiver_type.span.start..receiver_type.span.end];
                for method in methods {
                    let section = Section::Methods(receiver.to_owned());
                    entries.extend(function(section, method, text, notes));
                }
            }
            _ => {}
        }
    }

    Some(Page {
        introduction: introduction_of(text, &items, header),
        module: module.to_owned(),
        entries,
    })
}

fn top_level(program: Expr) -> Vec<Expr> {
    match program {
        Expr::Block { expressions, .. } => expressions,
        single => vec![single],
    }
}

/// The module name, hidden declarations and header position.
fn module_header(items: &[Expr]) -> Option<(&str, &[Span], Span)> {
    items.iter().find_map(|item| match item {
        Expr::ModuleHeader {
            name, hidden, span, ..
        } if !name.is_empty() => Some((name.as_str(), hidden.as_slice(), *span)),
        _ => None,
    })
}

/// The comment between the header of a module and its first declaration.
fn introduction_of(text: &str, items: &[Expr], header: Span) -> String {
    let first = items
        .iter()
        .filter(|item| !matches!(item, Expr::Import { .. }))
        .map(Expr::span)
        .find(|span| span.start >= header.end)
        .map_or(text.len(), |span| span.start);
    introduction(&text[header.end..first])
}

fn function(section: Section, item: &Expr, text: &str, notes: &[TypeNote]) -> Option<Entry> {
    let Expr::DefDecl {
        name,
        details,
        body,
        span,
    } = item
    else {
        return None;
    };
    let DefDetails {
        param_annotations,
        return_annotation,
        deprecated,
        test: false,
        ..
    } = &**details
    else {
        return None;
    };
    if is_default_name(name) {
        return None;
    }
    let mut code = declaration(text, *span, body.span()).to_owned();
    if details.operator && !code.starts_with("operator ") {
        code.insert_str(0, "operator ");
    }
    let is_typed = return_annotation.is_some() && param_annotations.iter().all(Option::is_some);
    if !is_typed && let Some(ty) = noted(notes, *span) {
        let ty = match &section {
            Section::Methods(receiver) => apart_from(receiver, ty),
            _ => ty.to_owned(),
        };
        let _ = write!(code, "\n// {ty}");
    }
    Some(Entry {
        deprecated: deprecated.clone(),
        ..entry(section, name, &code, text, *span)
    })
}

/// `ty` with other names for its variables `'a`, `'b` where `receiver`, such as
/// `List<a>`, has parameters of these names.
pub fn apart_from(receiver: &str, ty: &str) -> String {
    let is_taken = |letter: char| {
        receiver
            .split(|c: char| !c.is_alphanumeric())
            .any(|word| word.chars().eq([letter]))
    };
    let free: Vec<char> = ('a'..='z').filter(|letter| !is_taken(*letter)).collect();
    let mut renamed = String::new();
    let mut rest = ty;
    while let Some((before, after)) = rest.split_once('\'') {
        renamed.push_str(before);
        renamed.push('\'');
        let letter = after.chars().next().filter(char::is_ascii_lowercase);
        let is_single = !after[1.min(after.len())..].starts_with(char::is_alphanumeric);
        rest = after;
        if let Some(letter) = letter.filter(|_| is_single)
            && let Some(new) = free.get(letter as usize - 'a' as usize)
        {
            renamed.push(*new);
            rest = &after[1..];
        }
    }
    renamed.push_str(rest);
    renamed
}

/// A declaration without the `=` and the body behind it.
fn declaration(text: &str, whole: Span, body: Span) -> &str {
    // The body of an `extern` function is made up.
    if body.start <= whole.start {
        return text[whole.start..whole.end].trim_end();
    }
    let head = text[whole.start..body.start].trim_end();
    head.strip_suffix('=').unwrap_or(head).trim_end()
}

fn noted(notes: &[TypeNote], declaration: Span) -> Option<&str> {
    notes
        .iter()
        .rev()
        .find(|note| note.span == declaration)
        .map(|note| note.ty.as_str())
}

fn entry(section: Section, name: &str, code: &str, text: &str, declaration: Span) -> Entry {
    Entry {
        section,
        name: name.to_owned(),
        code: code.to_owned(),
        comment: comment_above(text, declaration.start),
        deprecated: None,
    }
}

/// The comments between the header of a module and its first declaration,
/// without the one right above that declaration.
fn introduction(text: &str) -> String {
    let mut paragraphs: Vec<Vec<&str>> = vec![Vec::new()];
    // The last piece is the line the declaration is on.
    let lines = &text[..text.rfind('\n').map_or(0, |end| end + 1)];
    for line in lines.lines().map(str::trim) {
        match commented(line) {
            Some(comment) => paragraphs.last_mut().expect("there is one").push(comment),
            None => paragraphs.push(Vec::new()),
        }
    }
    paragraphs.pop();
    paragraphs.retain(|lines| !lines.is_empty());
    paragraphs
        .iter()
        .map(|lines| lines.join("\n"))
        .collect::<Vec<_>>()
        .join("\n\n")
}

/// What a line of nothing but a comment says, also one that begins with `///`.
fn commented(line: &str) -> Option<&str> {
    let text = line.strip_prefix("//")?.trim_start_matches('/');
    Some(text.strip_prefix(' ').unwrap_or(text))
}

/// The comment lines right above the declaration that starts at `start`.
pub fn comment_above(text: &str, start: usize) -> String {
    let start = text[..start].rfind('\n').map_or(0, |end| end + 1);
    let mut lines: Vec<&str> = text[..start]
        .lines()
        .rev()
        .map(str::trim)
        .skip_while(|line| line.starts_with('@'))
        .map_while(commented)
        // A rule between sections.
        .take_while(|line| !line.trim_start().starts_with("---"))
        .collect();
    lines.reverse();
    lines.join("\n")
}
