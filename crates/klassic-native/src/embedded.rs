//! `FileInput#embedded("page.html")` and `Dir#embedded("static")`: files that
//! become part of the executable.
//!
//! Both are replaced right after parsing, by the text of a file or by a map
//! from names to texts. The text of a file stands in the program as
//! `__embedded("...")`, with one character below 256 for each byte, since a
//! file need not be text.

use std::path::{Component, Path, PathBuf};

use klassic_span::{Diagnostic, SourceFile, Span};
use klassic_syntax::{Expr, parse_source};

use crate::UserModuleSource;

const FILE: &str = "FileInput#embedded";
const DIRECTORY: &str = "Dir#embedded";
/// The builtin that stands for the text of a file.
pub(crate) const EMBEDDED: &str = "__embedded";

/// A file, with its name below the directory that was asked for.
struct Found {
    name: String,
    content: Vec<u8>,
}

/// Where the files that a program names are: next to it.
pub(crate) fn directory_of(program: &str) -> PathBuf {
    Path::new(program)
        .parent()
        .map(Path::to_path_buf)
        .unwrap_or_default()
}

/// Put the files in the place of what names them. They are looked for in
/// `directory`, that of the source.
pub(crate) fn embed_files(expr: &mut Expr, directory: &Path) -> Result<(), Diagnostic> {
    if let Expr::Call {
        type_args: _,
        callee,
        arguments,
        span,
    } = expr
        && let Expr::Identifier { name, .. } = &**callee
        && (name == FILE || name == DIRECTORY)
    {
        let span = *span;
        let [Expr::String { value: path, .. }] = &arguments[..] else {
            return Err(needs_literal(span, name));
        };
        let is_directory = name == DIRECTORY;
        let found = files(directory, path, is_directory)
            .map_err(|problem| Diagnostic::compile(span, problem))?;
        *expr = if is_directory {
            Expr::MapLiteral {
                entries: found
                    .into_iter()
                    .map(|file| {
                        let name = Expr::String {
                            value: file.name.clone(),
                            span,
                        };
                        (name, text_of(&file, span))
                    })
                    .collect(),
                span,
            }
        } else {
            text_of(&found[0], span)
        };
        return Ok(());
    }
    if let Expr::Identifier { name, span } = expr
        && (name == FILE || name == DIRECTORY)
    {
        return Err(needs_literal(*span, name));
    }
    let mut result = Ok(());
    expr.for_each_child_mut(&mut |child| {
        if result.is_ok() {
            result = embed_files(child, directory);
        }
    });
    result
}

fn needs_literal(span: Span, name: &str) -> Diagnostic {
    Diagnostic::compile(
        span,
        format!(
            "`{name}` needs the path as a literal, like `{name}(\"name\")`: the files are read when the program is built"
        ),
    )
}

fn text_of(file: &Found, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::Identifier {
            name: EMBEDDED.to_owned(),
            span,
        }),
        arguments: vec![Expr::String {
            value: file.content.iter().map(|byte| char::from(*byte)).collect(),
            span,
        }],
        span,
    }
}

/// The bytes that the argument of `__embedded` stands for.
pub(crate) fn bytes_of(text: &str) -> Vec<u8> {
    text.chars()
        .map(|character| u8::try_from(u32::from(character)).expect("one character for each byte"))
        .collect()
}

fn files(directory: &Path, path: &str, is_directory: bool) -> Result<Vec<Found>, String> {
    paths(directory, path, is_directory)?
        .into_iter()
        .map(|(name, path)| {
            Ok(Found {
                name,
                content: read(&path)?,
            })
        })
        .collect()
}

fn paths(
    directory: &Path,
    path: &str,
    is_directory: bool,
) -> Result<Vec<(String, PathBuf)>, String> {
    // A package must not take along what is not its own.
    let is_below = !path.is_empty()
        && !path.contains(['\\', ':'])
        && Path::new(path)
            .components()
            .all(|part| matches!(part, Component::Normal(_)));
    if !is_below {
        return Err(format!(
            "`{path}` cannot be embedded: name something in the directory of this source or below it, with `/` between the parts"
        ));
    }
    let place = directory.join(path);
    if !is_directory {
        return Ok(vec![(String::new(), place)]);
    }
    let mut found = Vec::new();
    add_directory(&place, "", &mut found)?;
    found.sort_by(|a, b| a.0.cmp(&b.0));
    Ok(found)
}

fn read(path: &Path) -> Result<Vec<u8>, String> {
    std::fs::read(path).map_err(|error| cannot(path, &error))
}

fn cannot(path: &Path, error: &std::io::Error) -> String {
    format!("`{}` cannot be embedded: {error}", path.display())
}

/// All files in `place` and below. What begins with a dot is hidden, and is
/// left out.
fn add_directory(
    place: &Path,
    before: &str,
    found: &mut Vec<(String, PathBuf)>,
) -> Result<(), String> {
    for entry in std::fs::read_dir(place).map_err(|error| cannot(place, &error))? {
        let entry = entry.map_err(|error| cannot(place, &error))?;
        let path = entry.path();
        let name = entry.file_name();
        let Some(name) = name.to_str() else {
            return Err(format!(
                "`{}` cannot be embedded: its name is not Unicode",
                path.display()
            ));
        };
        if name.starts_with('.') {
            continue;
        }
        let whole = format!("{before}{name}");
        if path.is_dir() {
            add_directory(&path, &format!("{whole}/"), found)?;
        } else {
            found.push((whole, path));
        }
    }
    Ok(())
}

/// The names and contents of all files that a program embeds, for telling
/// whether an earlier build of it is still the same.
pub fn embedded_files(name: &str, text: &str, modules: &[UserModuleSource]) -> Vec<Vec<u8>> {
    let mut all = Vec::new();
    visit_embedded(name, text, modules, |directory, path, is_directory| {
        all.push(path.as_bytes().to_vec());
        // What cannot be read is reported by the build.
        for file in files(directory, path, is_directory).unwrap_or_default() {
            all.push(file.name.into_bytes());
            all.push(file.content);
        }
    });
    all
}

/// Files that a build output must not replace, including files embedded by imports.
pub fn embedded_paths(
    name: &str,
    text: &str,
    modules: &[UserModuleSource],
) -> Result<Vec<PathBuf>, String> {
    let mut inputs = Ok(Vec::new());
    visit_embedded(name, text, modules, |directory, path, is_directory| {
        if let Ok(all) = &mut inputs {
            match paths(directory, path, is_directory) {
                Ok(files) => all.extend(files.into_iter().map(|(_, path)| path)),
                Err(error) => inputs = Err(error),
            }
        }
    });
    inputs
}

fn visit_embedded(
    name: &str,
    text: &str,
    modules: &[UserModuleSource],
    mut found: impl FnMut(&Path, &str, bool),
) {
    fn visit(expr: &mut Expr, directory: &Path, found: &mut impl FnMut(&Path, &str, bool)) {
        if let Expr::Call {
            callee, arguments, ..
        } = &*expr
            && let Expr::Identifier { name, .. } = &**callee
            && (name == FILE || name == DIRECTORY)
            && let [Expr::String { value: path, .. }] = &arguments[..]
        {
            found(directory, path, name == DIRECTORY);
        }
        expr.for_each_child_mut(&mut |child| visit(child, directory, found));
    }
    let program = (text, directory_of(name));
    let modules = modules
        .iter()
        .map(|module| (module.source.as_str(), module.directory.clone()));
    for (text, directory) in std::iter::once(program).chain(modules) {
        if text.contains("embedded")
            && let Ok(mut expr) = parse_source(&SourceFile::new("", text))
        {
            visit(&mut expr, &directory, &mut found);
        }
    }
}
