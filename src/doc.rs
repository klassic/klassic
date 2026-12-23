//! `klassic doc`: Markdown about modules, out of their declarations and the
//! comments above them.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};

use klassic_native::notes_for;
use klassic_span::{SourceFile, Span};
use klassic_syntax::{Expr, is_default_name, parse_source};
use klassic_types::TypeNote;

use crate::project::source_files;
use crate::{STDLIB_PRELUDE, read_program, user_modules_for};

struct Page {
    module: String,
    /// What the module says about itself.
    introduction: String,
    text: String,
}

/// Describe the modules among `paths`: on standard output, or in one file
/// each in `directory`, with an index. Files that are no modules have nobody
/// who would import them and are passed over.
pub fn doc(paths: &[PathBuf], directory: Option<&Path>) -> Result<(), u8> {
    let mut pages = Vec::new();
    let mut failed = false;
    for path in source_files(paths)? {
        match page_of(&path) {
            Ok(page) => pages.extend(page),
            Err(_) => failed = true,
        }
    }
    if pages.is_empty() && !failed {
        eprintln!("error: no modules found; a module begins with `module <name>`");
        return Err(1);
    }
    pages.sort_by(|a, b| a.module.cmp(&b.module));
    match directory {
        None => {
            let texts: Vec<&str> = pages.iter().map(|page| page.text.as_str()).collect();
            print!("{}", texts.join("\n"));
        }
        Some(directory) => write_pages(&pages, directory).map_err(|error| {
            eprintln!("{}: {error}", directory.display());
            1
        })?,
    }
    if failed { Err(1) } else { Ok(()) }
}

fn write_pages(pages: &[Page], directory: &Path) -> std::io::Result<()> {
    std::fs::create_dir_all(directory)?;
    let mut index = String::from("# Modules\n\n");
    for page in pages {
        let module = &page.module;
        std::fs::write(directory.join(format!("{module}.md")), &page.text)?;
        let _ = write!(index, "- [{module}]({module}.md)");
        let about = first_sentence(&page.introduction);
        if !about.is_empty() {
            let _ = write!(index, ": {about}");
        }
        index.push('\n');
    }
    std::fs::write(directory.join("index.md"), index)
}

fn first_sentence(text: &str) -> String {
    let paragraph = text.split("\n\n").next().unwrap_or_default();
    let line = paragraph.split_whitespace().collect::<Vec<_>>().join(" ");
    match line.find(". ") {
        Some(end) => line[..=end].to_owned(),
        None => line,
    }
}

/// The page of the module in `path`, if it is one.
fn page_of(path: &Path) -> Result<Option<Page>, u8> {
    let text = read_program(path)?;
    let source = SourceFile::new(path.display().to_string(), text.as_str());
    let program = parse_source(&source).map_err(|error| {
        eprintln!("{}", error.render_with_excerpt(&source));
        1
    })?;
    let items = match program {
        Expr::Block { expressions, .. } => expressions,
        single => vec![single],
    };
    let Some((module, private, header)) = items.iter().find_map(|item| match item {
        Expr::ModuleHeader {
            name,
            private,
            span,
        } if !name.is_empty() => Some((name.clone(), private, *span)),
        _ => None,
    }) else {
        return Ok(None);
    };
    let modules = user_modules_for(path, &text)?;
    let notes = notes_for(STDLIB_PRELUDE, &text, &modules, None).types;

    let mut types = String::new();
    let mut values = String::new();
    let mut functions = String::new();
    let mut methods: Vec<(String, String)> = Vec::new();
    for item in &items {
        match item {
            Expr::RecordDeclaration { name, span, .. }
            | Expr::EnumDeclaration { name, span, .. }
            | Expr::TypeClassDeclaration { name, span, .. } => {
                entry(&mut types, name, &text[span.start..span.end], &text, *span);
            }
            Expr::VarDecl {
                name,
                mutable,
                annotation,
                span,
                ..
            } if !private.contains(name) => {
                let keyword = if *mutable { "mutable" } else { "val" };
                let ty = match annotation {
                    Some(annotation) => Some(annotation.text.as_str()),
                    None => noted(&notes, *span),
                };
                let code = match ty {
                    Some(ty) => format!("{keyword} {name}: {ty}"),
                    None => format!("{keyword} {name}"),
                };
                entry(&mut values, name, &code, &text, *span);
            }
            Expr::DefDecl { name, .. } if !private.contains(name) => {
                function(&mut functions, item, &text, &notes);
            }
            Expr::TheoremDeclaration { name, body, .. } => {
                let code = declaration(&text, item.span(), body.span());
                entry(&mut functions, name, code, &text, item.span());
            }
            Expr::AxiomDeclaration { name, span, .. } => {
                let code = &text[span.start..span.end];
                entry(&mut functions, name, code, &text, *span);
            }
            Expr::ExtensionDeclaration {
                receiver_type,
                methods: declared,
                ..
            } => {
                let receiver = &text[receiver_type.span.start..receiver_type.span.end];
                let place = match methods.iter().position(|(known, _)| known == receiver) {
                    Some(place) => place,
                    None => {
                        methods.push((receiver.to_owned(), String::new()));
                        methods.len() - 1
                    }
                };
                for method in declared {
                    function(&mut methods[place].1, method, &text, &notes);
                }
            }
            _ => {}
        }
    }

    let first = items
        .iter()
        .filter(|item| !matches!(item, Expr::Import { .. }))
        .map(Expr::span)
        .find(|span| span.start >= header.end)
        .map_or(text.len(), |span| span.start);
    let introduction = introduction(&text[header.end..first]);
    let mut page = format!("# {module}\n");
    if !introduction.is_empty() {
        let _ = write!(page, "\n{introduction}\n");
    }
    let sections = [
        ("Types".to_owned(), types),
        ("Values".to_owned(), values),
        ("Functions".to_owned(), functions),
    ];
    let methods = methods
        .into_iter()
        .map(|(receiver, text)| (format!("Methods of `{receiver}`"), text));
    for (title, entries) in sections.into_iter().chain(methods) {
        if !entries.is_empty() {
            let _ = write!(page, "\n## {title}\n{entries}");
        }
    }
    Ok(Some(Page {
        module,
        introduction,
        text: page,
    }))
}

fn function(section: &mut String, item: &Expr, text: &str, notes: &[TypeNote]) {
    let Expr::DefDecl {
        name,
        param_annotations,
        return_annotation,
        body,
        deprecated,
        test: false,
        span,
        ..
    } = item
    else {
        return;
    };
    if is_default_name(name) {
        return;
    }
    let mut code = declaration(text, *span, body.span()).to_owned();
    let is_typed = return_annotation.is_some() && param_annotations.iter().all(Option::is_some);
    if !is_typed && let Some(ty) = noted(notes, *span) {
        let _ = write!(code, "\n// {ty}");
    }
    entry(section, name, &code, text, *span);
    if let Some(message) = deprecated {
        let colon = if message.is_empty() { "" } else { ": " };
        let _ = write!(section, "\n**Deprecated**{colon}{message}\n");
    }
}

/// A declaration without the `=` and the body behind it.
fn declaration(text: &str, whole: Span, body: Span) -> &str {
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

fn entry(section: &mut String, name: &str, code: &str, text: &str, declaration: Span) {
    let _ = write!(section, "\n### {name}\n\n```klassic\n{code}\n```\n");
    let comment = comment_above(text, declaration.start);
    if !comment.is_empty() {
        let _ = write!(section, "\n{comment}\n");
    }
}

/// The comments between the header of a module and its first declaration,
/// without the one right above that declaration.
fn introduction(text: &str) -> String {
    let mut paragraphs: Vec<Vec<&str>> = vec![Vec::new()];
    // The last piece is the line the declaration is on.
    let lines = &text[..text.rfind('\n').map_or(0, |end| end + 1)];
    for line in lines.lines().map(str::trim) {
        match line.strip_prefix("//") {
            Some(comment) => paragraphs
                .last_mut()
                .expect("there is one")
                .push(comment.strip_prefix(' ').unwrap_or(comment)),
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

/// The comment lines right above the declaration that starts at `start`.
pub fn comment_above(text: &str, start: usize) -> String {
    let start = text[..start].rfind('\n').map_or(0, |end| end + 1);
    let mut lines: Vec<&str> = text[..start]
        .lines()
        .rev()
        .map(str::trim)
        .skip_while(|line| line.starts_with('@'))
        .map_while(|line| line.strip_prefix("//"))
        // A rule between sections.
        .take_while(|line| !line.trim_start().starts_with("---"))
        .map(|line| line.strip_prefix(' ').unwrap_or(line))
        .collect();
    lines.reverse();
    lines.join("\n")
}
