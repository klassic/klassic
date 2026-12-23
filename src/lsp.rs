//! `klassic lsp`: the Language Server Protocol over standard input and
//! output. It answers from the same parser, checker and formatter that
//! `klassic build` and `klassic fmt` use.

use std::collections::BTreeMap;
use std::io::{self, BufRead, Read, Write};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::Duration;

use klassic_native::{NativeCompilerConfig, UserModuleSource, find_problems, notes_for};
use klassic_runtime::STDLIB_MODULES;
use klassic_span::{Severity, SourceFile, Span};
use klassic_syntax::format::format_source;
use klassic_syntax::names::{Name, NameKind, Names, Word, close_brackets, names_of};
use klassic_types::{TypeNote, builtin_names};

use crate::json::Json;
use crate::modules::find_modules;
use crate::{STDLIB_PRELUDE, find_user_modules, strip_shebang};

/// How long the editor has to be quiet before the text is checked.
const QUIET: Duration = Duration::from_millis(150);

/// Completes the name in front of the cursor to one no program has.
const PLACEHOLDER: &str = "__here";

const KEYWORDS: &[&str] = &[
    "axiom",
    "break",
    "case",
    "cleanup",
    "continue",
    "def",
    "else",
    "enum",
    "extension",
    "false",
    "foreach",
    "if",
    "import",
    "in",
    "instance",
    "match",
    "module",
    "mutable",
    "null",
    "private",
    "record",
    "return",
    "theorem",
    "true",
    "trust",
    "typeclass",
    "val",
    "where",
    "while",
];

pub fn serve(config: NativeCompilerConfig) -> Result<(), u8> {
    let (sender, messages) = mpsc::channel();
    std::thread::spawn(move || {
        let mut input = io::stdin().lock();
        while let Some(message) = read_message(&mut input) {
            if sender.send(message).is_err() {
                return;
            }
        }
    });
    Server {
        config,
        documents: BTreeMap::new(),
        stopping: false,
    }
    .run(&messages)
}

/// The next message, or `None` at the end of the input. What is not JSON is
/// passed over.
fn read_message(input: &mut impl BufRead) -> Option<Json> {
    loop {
        let mut length = None;
        loop {
            let mut line = String::new();
            if input.read_line(&mut line).ok()? == 0 {
                return None;
            }
            let line = line.trim();
            if line.is_empty() {
                break;
            }
            if let Some((name, value)) = line.split_once(':')
                && name.eq_ignore_ascii_case("content-length")
            {
                length = value.trim().parse::<usize>().ok();
            }
        }
        let Some(length) = length else {
            continue;
        };
        let mut body = Vec::new();
        input.take(length as u64).read_to_end(&mut body).ok()?;
        if body.len() < length {
            return None;
        }
        if let Some(message) = std::str::from_utf8(&body).ok().and_then(Json::parse) {
            return Some(message);
        }
    }
}

fn send(message: &Json) {
    let body = message.to_string();
    let mut output = io::stdout().lock();
    // An editor that is gone also closed the input, which ends the server.
    let _ = write!(output, "Content-Length: {}\r\n\r\n{body}", body.len());
    let _ = output.flush();
}

struct Document {
    source: SourceFile,
    path: PathBuf,
    /// Whether it has to be checked again.
    changed: bool,
}

impl Document {
    fn new(uri: &str, text: String) -> Self {
        let path = path_of(uri);
        Self {
            source: SourceFile::new(path.display().to_string(), strip_shebang(text)),
            path,
            changed: true,
        }
    }

    fn text(&self) -> &str {
        self.source.text()
    }

    fn modules(&self) -> Vec<UserModuleSource> {
        find_user_modules(&self.path, self.text()).unwrap_or_default()
    }

    /// The offset of the position in the parameters of a request.
    fn offset(&self, params: &Json) -> Option<usize> {
        let line = params.at(&["position", "line"]).as_index()?;
        let units = params.at(&["position", "character"]).as_index()?;
        let mut offset = 0;
        for (index, text) in self.text().split_inclusive('\n').enumerate() {
            if index == line {
                let text = text.trim_end_matches(['\n', '\r']);
                return Some(offset + offset_in_line(text, units));
            }
            offset += text.len();
        }
        Some(self.text().len())
    }
}

/// The protocol counts the UTF-16 code units of a line.
fn offset_in_line(line: &str, units: usize) -> usize {
    let mut seen = 0;
    for (offset, ch) in line.char_indices() {
        if seen >= units {
            return offset;
        }
        seen += ch.len_utf16();
    }
    line.len()
}

fn position(source: &SourceFile, offset: usize) -> Json {
    let offset = (0..=offset.min(source.text().len()))
        .rev()
        .find(|&offset| source.text().is_char_boundary(offset))
        .unwrap_or(0);
    let (line, _) = source.line_col(offset);
    let line_start = source.text()[..offset].rfind('\n').map_or(0, |end| end + 1);
    let before = &source.text()[line_start..offset];
    Json::object([
        ("line", (line - 1).into()),
        ("character", before.encode_utf16().count().into()),
    ])
}

fn range(source: &SourceFile, span: Span) -> Json {
    Json::object([
        ("start", position(source, span.start)),
        ("end", position(source, span.end)),
    ])
}

fn path_of(uri: &str) -> PathBuf {
    let path = uri.strip_prefix("file://").unwrap_or(uri);
    let mut bytes = Vec::new();
    let mut rest = path.as_bytes();
    while let Some((&first, after)) = rest.split_first() {
        let escaped = after
            .get(..2)
            .filter(|_| first == b'%')
            .and_then(|digits| std::str::from_utf8(digits).ok())
            .and_then(|digits| u8::from_str_radix(digits, 16).ok());
        match escaped {
            Some(byte) => {
                bytes.push(byte);
                rest = &after[2..];
            }
            None => {
                bytes.push(first);
                rest = after;
            }
        }
    }
    let path = String::from_utf8_lossy(&bytes).into_owned();
    // `/c:/dir` on Windows.
    match path.strip_prefix('/') {
        Some(drive) if drive.as_bytes().get(1) == Some(&b':') => PathBuf::from(drive),
        _ => PathBuf::from(path),
    }
}

fn uri_of(path: &Path) -> String {
    let path = path.to_string_lossy().replace('\\', "/");
    let mut uri = String::from("file://");
    if !path.starts_with('/') {
        uri.push('/');
    }
    for byte in path.bytes() {
        if byte.is_ascii_alphanumeric() || b"/-_.~:".contains(&byte) {
            uri.push(char::from(byte));
        } else {
            uri.push_str(&format!("%{byte:02X}"));
        }
    }
    uri
}

/// A name declared in an imported module.
struct Imported {
    source: SourceFile,
    name: Name,
    /// `None` for a module of the standard library.
    file: Option<PathBuf>,
}

struct Server {
    config: NativeCompilerConfig,
    documents: BTreeMap<String, Document>,
    stopping: bool,
}

impl Server {
    fn run(&mut self, messages: &Receiver<Json>) -> Result<(), u8> {
        loop {
            let waiting = self.documents.values().any(|document| document.changed);
            let message = if waiting {
                match messages.recv_timeout(QUIET) {
                    Ok(message) => message,
                    Err(RecvTimeoutError::Timeout) => {
                        self.check_one();
                        continue;
                    }
                    Err(RecvTimeoutError::Disconnected) => return Err(1),
                }
            } else {
                messages.recv().map_err(|_| 1)?
            };
            let method = message.at(&["method"]).as_str().unwrap_or("");
            if method == "exit" {
                return if self.stopping { Ok(()) } else { Err(1) };
            }
            let params = message.at(&["params"]);
            let id = message.at(&["id"]).clone();
            if id == Json::Null {
                self.notified(method, params);
                continue;
            }
            // A bug in the compiler must not take the editor's server down.
            let answer = catch_unwind(AssertUnwindSafe(|| self.answer(method, params)));
            let outcome = match answer {
                Ok(Some(result)) => ("result", result),
                Ok(None) => ("error", failure(-32601, "method not supported")),
                Err(_) => ("error", failure(-32603, "the compiler failed")),
            };
            send(&Json::object([
                ("jsonrpc", "2.0".into()),
                ("id", id),
                outcome,
            ]));
        }
    }

    fn notified(&mut self, method: &str, params: &Json) {
        let Some(uri) = params.at(&["textDocument", "uri"]).as_str() else {
            return;
        };
        match method {
            "textDocument/didOpen" => {
                if let Some(text) = params.at(&["textDocument", "text"]).as_str() {
                    self.documents
                        .insert(uri.to_string(), Document::new(uri, text.to_string()));
                }
            }
            "textDocument/didChange" => {
                // The server asks for the whole text each time.
                if let Json::Array(changes) = params.at(&["contentChanges"])
                    && let Some(text) = changes.last().and_then(|last| last.at(&["text"]).as_str())
                {
                    self.documents
                        .insert(uri.to_string(), Document::new(uri, text.to_string()));
                }
            }
            "textDocument/didSave" => {
                // Other open files may import this one.
                for document in self.documents.values_mut() {
                    document.changed = true;
                }
            }
            "textDocument/didClose" => {
                self.documents.remove(uri);
                publish(uri, Vec::new());
            }
            _ => {}
        }
    }

    /// Check a document that changed, and tell the editor what is wrong.
    fn check_one(&mut self) {
        let Some((uri, document)) = self
            .documents
            .iter_mut()
            .find(|(_, document)| document.changed)
        else {
            return;
        };
        document.changed = false;
        let config = self.config;
        let found = catch_unwind(AssertUnwindSafe(|| problems(document, config)));
        publish(uri, found.unwrap_or_default());
    }

    /// The result of a request, or `None` if there is no such request.
    fn answer(&mut self, method: &str, params: &Json) -> Option<Json> {
        match method {
            "initialize" => return Some(capabilities()),
            "shutdown" => {
                self.stopping = true;
                return Some(Json::Null);
            }
            "textDocument/formatting"
            | "textDocument/documentSymbol"
            | "textDocument/hover"
            | "textDocument/definition"
            | "textDocument/completion" => {}
            _ => return None,
        }
        let document = params
            .at(&["textDocument", "uri"])
            .as_str()
            .and_then(|uri| self.documents.get(uri));
        let answer = document.and_then(|document| match method {
            "textDocument/formatting" => formatting(document),
            "textDocument/documentSymbol" => symbols(document),
            "textDocument/hover" => hover(document, document.offset(params)?),
            "textDocument/definition" => definition(document, document.offset(params)?),
            _ => completion(document, document.offset(params)?),
        });
        Some(answer.unwrap_or(Json::Null))
    }
}

fn failure(code: i32, message: &str) -> Json {
    Json::object([
        ("code", Json::Number(f64::from(code))),
        ("message", message.into()),
    ])
}

fn capabilities() -> Json {
    Json::object([
        (
            "capabilities",
            Json::object([
                (
                    "textDocumentSync",
                    Json::object([
                        ("openClose", true.into()),
                        ("change", 1.into()),
                        ("save", true.into()),
                    ]),
                ),
                ("hoverProvider", true.into()),
                ("definitionProvider", true.into()),
                ("documentSymbolProvider", true.into()),
                ("documentFormattingProvider", true.into()),
                (
                    "completionProvider",
                    Json::object([(
                        "triggerCharacters",
                        Json::Array(vec![".".into(), "#".into()]),
                    )]),
                ),
            ]),
        ),
        (
            "serverInfo",
            Json::object([
                ("name", "klassic".into()),
                ("version", env!("CARGO_PKG_VERSION").into()),
            ]),
        ),
    ])
}

fn publish(uri: &str, diagnostics: Vec<Json>) {
    send(&Json::object([
        ("jsonrpc", "2.0".into()),
        ("method", "textDocument/publishDiagnostics".into()),
        (
            "params",
            Json::object([("uri", uri.into()), ("diagnostics", diagnostics.into())]),
        ),
    ]));
}

fn problems(document: &Document, config: NativeCompilerConfig) -> Vec<Json> {
    let source = &document.source;
    let report = |span: Span, severity: usize, message: String| {
        // Underlining a whole function says less than its first line.
        let text = &source.text()[span.start..span.end];
        let line = text.find('\n').unwrap_or(text.len());
        let shown = text[..line].trim_end_matches('\r').len();
        Json::object([
            (
                "range",
                range(source, Span::new(span.start, span.start + shown)),
            ),
            ("severity", severity.into()),
            ("source", "klassic".into()),
            ("message", message.into()),
        ])
    };
    let modules = match find_user_modules(&document.path, document.text()) {
        Ok(modules) => modules,
        Err(message) => return vec![report(Span::new(0, 0), 1, message)],
    };
    find_problems(
        source.name(),
        STDLIB_PRELUDE,
        document.text(),
        &modules,
        config,
    )
    .into_iter()
    .map(|problem| {
        let severity = match problem.severity {
            Severity::Error => 1,
            Severity::Warning => 2,
        };
        match problem.module {
            None => report(problem.span, severity, problem.message),
            // Shown at the import, the module's file may not be open.
            Some(module) => report(
                import_of(document.text(), &module),
                severity,
                format!("in `{module}`: {}", problem.message),
            ),
        }
    })
    .collect()
}

/// The line that imports `module`, or the first one.
fn import_of(text: &str, module: &str) -> Span {
    let mut offset = 0;
    for line in text.split_inclusive('\n') {
        let line_end = offset + line.trim_end().len();
        if line.trim_start().starts_with("import ") && line.contains(module) {
            return Span::new(offset, line_end);
        }
        offset += line.len();
    }
    Span::new(0, text.lines().next().map_or(0, str::len))
}

fn formatting(document: &Document) -> Option<Json> {
    // The editor keeps the first line of a script, which reads as a comment.
    let source = &document.source;
    let formatted = format_source(source).ok()?;
    if formatted == source.text() {
        return Some(Vec::new().into());
    }
    // Only the lines that differ, so that the cursor stays where it is.
    let before: Vec<&str> = source.text().split_inclusive('\n').collect();
    let after: Vec<&str> = formatted.split_inclusive('\n').collect();
    let same = |(a, b): &(&&str, &&str)| a == b;
    let first = before.iter().zip(&after).take_while(same).count();
    let last = before[first..]
        .iter()
        .rev()
        .zip(after[first..].iter().rev())
        .take_while(same)
        .count();
    let length = |lines: &[&str]| lines.iter().map(|line| line.len()).sum::<usize>();
    let start = length(&before[..first]);
    let end = source.text().len() - length(&before[before.len() - last..]);
    Some(
        vec![Json::object([
            ("range", range(source, Span::new(start, end))),
            ("newText", after[first..after.len() - last].concat().into()),
        ])]
        .into(),
    )
}

fn symbols(document: &Document) -> Option<Json> {
    let names = names_of(&document.source).ok()?;
    let symbols = names
        .names
        .iter()
        .filter(|name| name.top_level || name.kind == NameKind::Method)
        .map(|name| {
            let kind: usize = match name.kind {
                NameKind::Method => 6,
                NameKind::Field => 8,
                NameKind::Enum => 10,
                NameKind::TypeClass => 11,
                NameKind::Function | NameKind::Theorem => 12,
                NameKind::Variable | NameKind::Parameter => 13,
                NameKind::Variant => 22,
                NameKind::Record => 23,
            };
            Json::object([
                ("name", name.name.as_str().into()),
                ("kind", kind.into()),
                ("range", range(&document.source, name.declaration)),
                ("selectionRange", range(&document.source, name.at)),
            ])
        })
        .collect::<Vec<_>>();
    Some(symbols.into())
}

fn hover(document: &Document, offset: usize) -> Option<Json> {
    let names = names_of(&document.source).ok()?;
    let word = names.word_at(offset)?;
    let own = names.definition_of(word);
    let modules = document.modules();
    let imported = match own {
        Some(_) => None,
        None => imported_name(document, &names, word, &modules),
    };
    let notes = notes_for(STDLIB_PRELUDE, document.text(), &modules, None).types;
    let mut shown = match own.or(imported.as_ref().map(|imported| &imported.name)) {
        Some(name)
            if matches!(
                name.kind,
                NameKind::Record
                    | NameKind::Enum
                    | NameKind::Variant
                    | NameKind::TypeClass
                    | NameKind::Theorem
            ) =>
        {
            let source = imported
                .as_ref()
                .map_or(&document.source, |imported| &imported.source);
            code(&source.text()[name.declaration.start..name.declaration.end])
        }
        name => {
            let ty = type_of(&names, word, own, &notes)?;
            let keyword = match name.map(|name| name.kind) {
                Some(NameKind::Function | NameKind::Method) => "def ",
                _ => "",
            };
            code(&format!("{keyword}{}: {ty}", word.text))
        }
    };
    let comment = match (own, &imported) {
        (Some(name), _) => comment_above(document.text(), name),
        (None, Some(imported)) => comment_above(imported.source.text(), &imported.name),
        _ => String::new(),
    };
    if !comment.is_empty() {
        shown.push_str("\n\n");
        shown.push_str(&comment);
    }
    Some(Json::object([
        (
            "contents",
            Json::object([("kind", "markdown".into()), ("value", shown.into())]),
        ),
        ("range", range(&document.source, word.span)),
    ]))
}

fn code(text: &str) -> String {
    format!("```klassic\n{text}\n```")
}

/// The type of `word`, from its own use or declaration, or else from another
/// use of what it names.
fn type_of<'a>(
    names: &Names,
    word: &Word,
    own: Option<&Name>,
    notes: &'a [TypeNote],
) -> Option<&'a str> {
    let at = |word: &Word| {
        notes.iter().rev().find(|note| {
            note.span == word.span || word.behind.is_some() && note.span.end == word.span.end
        })
    };
    if let Some(note) = at(word) {
        return Some(&note.ty);
    }
    let own = own?;
    if let Some(note) = notes
        .iter()
        .rev()
        .find(|note| note.span == own.declaration)
        .filter(|_| matches!(own.kind, NameKind::Function | NameKind::Variable))
    {
        return Some(&note.ty);
    }
    names
        .words()
        .iter()
        .filter(|other| names.definition_of(other) == Some(own))
        .find_map(at)
        .map(|note| note.ty.as_str())
}

/// The comment lines right above a declaration.
fn comment_above(text: &str, name: &Name) -> String {
    // Those are about the function or the record.
    if matches!(name.kind, NameKind::Parameter | NameKind::Field) {
        return String::new();
    }
    let start = text[..name.declaration.start]
        .rfind('\n')
        .map_or(0, |end| end + 1);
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

/// The declaration of `word` in a module the document imports.
fn imported_name(
    document: &Document,
    names: &Names,
    word: &Word,
    modules: &[UserModuleSource],
) -> Option<Imported> {
    names.imports.iter().find_map(|import| {
        // `M.name` with `import module as M`.
        let through_alias = matches!(&word.behind, Some(Some(before))
            if import.alias.as_ref() == Some(before));
        let user = modules.iter().find(|module| {
            module.path == import.path
                || import
                    .path
                    .rsplit_once('.')
                    .is_some_and(|(parent, _)| parent == module.path)
        });
        let (path, text) = match user {
            Some(module) => (module.path.as_str(), module.source.as_str()),
            None => STDLIB_MODULES
                .iter()
                .find(|module| {
                    module.path == import.path
                        || import.path == format!("{}.{}", module.path, word.text)
                })
                .map(|module| (module.path, module.source))?,
        };
        let source = SourceFile::new(path, text);
        let name = names_of(&source).ok()?.names.into_iter().find(|name| {
            name.name == word.text
                && if word.behind.is_some() && !through_alias {
                    matches!(name.kind, NameKind::Method | NameKind::Field)
                } else {
                    name.top_level
                }
        })?;
        let file = user.and_then(|module| {
            find_modules(&document.path, document.text())
                .ok()?
                .into_iter()
                .find(|found| found.module.path == module.path)
                .map(|found| found.file)
        });
        Some(Imported { source, name, file })
    })
}

fn definition(document: &Document, offset: usize) -> Option<Json> {
    let names = names_of(&document.source).ok()?;
    let word = names.word_at(offset)?;
    let (path, source, at) = match names.definition_of(word) {
        Some(name) => (document.path.clone(), document.source.clone(), name.at),
        None => {
            let imported = imported_name(document, &names, word, &document.modules())?;
            (imported.file?, imported.source, imported.name.at)
        }
    };
    Some(Json::object([
        ("uri", uri_of(&path).into()),
        ("range", range(&source, at)),
    ]))
}

/// The kinds of completion items.
mod item {
    pub const METHOD: usize = 2;
    pub const FUNCTION: usize = 3;
    pub const FIELD: usize = 5;
    pub const VARIABLE: usize = 6;
    pub const CLASS: usize = 7;
    pub const INTERFACE: usize = 8;
    pub const MODULE: usize = 9;
    pub const ENUM: usize = 13;
    pub const KEYWORD: usize = 14;
    pub const ENUM_MEMBER: usize = 20;
}

fn item(label: &str, kind: usize) -> Json {
    Json::object([("label", label.into()), ("kind", kind.into())])
}

fn item_kind(kind: NameKind) -> usize {
    match kind {
        NameKind::Variable | NameKind::Parameter => item::VARIABLE,
        NameKind::Function | NameKind::Theorem => item::FUNCTION,
        NameKind::Method => item::METHOD,
        NameKind::Field => item::FIELD,
        NameKind::Record => item::CLASS,
        NameKind::Enum => item::ENUM,
        NameKind::Variant => item::ENUM_MEMBER,
        NameKind::TypeClass => item::INTERFACE,
    }
}

fn completion(document: &Document, offset: usize) -> Option<Json> {
    let text = document.text();
    let line = &text[text[..offset].rfind('\n').map_or(0, |end| end + 1)..offset];
    let modules = document.modules();
    if let Some(import) = line.trim_start().strip_prefix("import ") {
        return Some(import_completion(import, &modules).into());
    }
    let is_name = |ch: char| ch.is_alphanumeric() || ch == '_';
    let start = text[..offset].trim_end_matches(is_name).len();
    let before = text[..start].chars().next_back();
    if before == Some('#') {
        // `Map#get`, one name for the program and three words for the editor.
        let family = text[..start - 1].trim_end_matches(is_name).len();
        let prefix = &text[family..start];
        let mut names: Vec<String> = builtin_names()
            .into_iter()
            .filter(|name| prefix.len() > 1 && name.starts_with(prefix))
            .collect();
        names.sort();
        let items = names.iter().map(|name| {
            Json::object([
                ("label", name.as_str().into()),
                ("kind", item::FUNCTION.into()),
                (
                    "textEdit",
                    Json::object([
                        ("range", range(&document.source, Span::new(family, offset))),
                        ("newText", name.as_str().into()),
                    ]),
                ),
            ])
        });
        return Some(items.collect::<Vec<_>>().into());
    }

    // The text as it would be with a name at the cursor, or only up to
    // there if what follows does not parse.
    let rest = text[offset..].trim_start_matches(is_name);
    let up_to_here = format!("{}{PLACEHOLDER}", &text[..offset]);
    let named_end = up_to_here.len() + (text[offset..].len() - rest.len());
    let whole = format!("{up_to_here}{}", &text[offset..]);
    let candidates = [
        Some((whole, named_end)),
        close_brackets(&up_to_here).map(|text| (text, up_to_here.len())),
    ];
    let (source, names, end) = candidates.into_iter().flatten().find_map(|(text, end)| {
        let source = SourceFile::new("", text);
        let names = names_of(&source).ok()?;
        Some((source, names, end))
    })?;

    if before == Some('.') {
        let alias = names.word_at(end)?.behind.clone().flatten();
        let module = names
            .imports
            .iter()
            .find(|import| import.alias.is_some() && import.alias == alias);
        if let Some(import) = module {
            return Some(exported_items(&import.path, &modules).into());
        }
        let members = notes_for(STDLIB_PRELUDE, source.text(), &modules, Some(end)).members;
        let items = members.iter().filter(|member| !member.name.contains("__"));
        return Some(
            items
                .map(|member| {
                    let kind = if member.is_method {
                        item::METHOD
                    } else {
                        item::FIELD
                    };
                    Json::object([
                        ("label", member.name.as_str().into()),
                        ("kind", kind.into()),
                        ("detail", member.ty.as_str().into()),
                    ])
                })
                .collect::<Vec<_>>()
                .into(),
        );
    }

    let mut items: BTreeMap<String, usize> = BTreeMap::new();
    for keyword in KEYWORDS {
        items.insert((*keyword).to_string(), item::KEYWORD);
    }
    for name in builtin_names() {
        if !name.contains('#') && !name.starts_with("__") {
            items.insert(name, item::FUNCTION);
        }
    }
    for import in &names.imports {
        if let Some(alias) = &import.alias {
            items.insert(alias.clone(), item::MODULE);
            continue;
        }
        for (name, kind) in exports_of(&import.path, &modules) {
            let imported = import
                .members
                .as_ref()
                .is_none_or(|members| members.contains(&name));
            if imported {
                items.insert(name, kind);
            }
        }
    }
    for name in names.visible_at(end) {
        items.insert(name.name.clone(), item_kind(name.kind));
    }
    items.retain(|name, _| !name.contains(PLACEHOLDER));
    Some(
        items
            .iter()
            .map(|(name, kind)| item(name, *kind))
            .collect::<Vec<_>>()
            .into(),
    )
}

/// What can follow `import `, of which `written` is there.
fn import_completion(written: &str, modules: &[UserModuleSource]) -> Vec<Json> {
    if let Some((path, _)) = written.split_once(".{") {
        return exported_items(path.trim(), modules);
    }
    let prefix = written.rsplit_once('.').map_or("", |(before, _)| before);
    let mut next: Vec<&str> = STDLIB_MODULES
        .iter()
        .map(|module| module.path)
        .chain(modules.iter().map(|module| module.path.as_str()))
        .filter_map(|path| match prefix {
            "" => Some(path),
            _ => path.strip_prefix(prefix)?.strip_prefix('.'),
        })
        .collect();
    next.sort_unstable();
    next.dedup();
    next.iter().map(|name| item(name, item::MODULE)).collect()
}

fn exported_items(path: &str, modules: &[UserModuleSource]) -> Vec<Json> {
    exports_of(path, modules)
        .iter()
        .map(|(name, kind)| item(name, *kind))
        .collect()
}

/// The names the module at `path` declares, with the kind of item they are.
fn exports_of(path: &str, modules: &[UserModuleSource]) -> Vec<(String, usize)> {
    let text = modules
        .iter()
        .find(|module| module.path == path)
        .map(|module| module.source.as_str())
        .or_else(|| {
            STDLIB_MODULES
                .iter()
                .find(|module| module.path == path)
                .map(|module| module.source)
        });
    let Some(names) = text.and_then(|text| names_of(&SourceFile::new(path, text)).ok()) else {
        return Vec::new();
    };
    names
        .names
        .into_iter()
        .filter(|name| name.top_level)
        .map(|name| (name.name, item_kind(name.kind)))
        .collect()
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use klassic_span::SourceFile;

    use super::{offset_in_line, path_of, position, uri_of};
    use crate::json::Json;

    #[test]
    fn positions_count_utf16_units() {
        let source = SourceFile::new("", "a\n\"😀あ\" x\n");
        let at = source.text().find('x').expect("x");
        assert_eq!(
            position(&source, at),
            Json::object([("line", 1.into()), ("character", 6.into())])
        );
        assert_eq!(offset_in_line("\"😀あ\" x", 6), at - 2);
        assert_eq!(offset_in_line("ab", 9), 2);
    }

    #[test]
    fn paths_and_uris() {
        assert_eq!(
            path_of("file:///a%20b/%E3%81%82.kl"),
            PathBuf::from("/a b/あ.kl")
        );
        assert_eq!(
            uri_of(&PathBuf::from("/a b/あ.kl")),
            "file:///a%20b/%E3%81%82.kl"
        );
        assert_eq!(path_of("file:///c%3A/x.kl"), PathBuf::from("c:/x.kl"));
        assert_eq!(uri_of(&PathBuf::from("c:\\x.kl")), "file:///c:/x.kl");
    }
}
