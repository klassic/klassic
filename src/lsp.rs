//! `klassic lsp`: the Language Server Protocol over standard input and
//! output. It answers from the same parser, checker and formatter that
//! `klassic build` and `klassic fmt` use.

use std::collections::{BTreeMap, HashMap};
use std::io::{self, BufRead, Read, Write};
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::path::{Path, PathBuf};
use std::sync::mpsc::{self, Receiver, RecvTimeoutError};
use std::time::Duration;

use klassic_native::{
    NativeCompilerConfig, Problem, UserModuleSource, find_problems, notes_in_editor,
};
use klassic_runtime::STDLIB_MODULES;
use klassic_span::{Severity, SourceFile, Span};
use klassic_syntax::format::format_source;
use klassic_syntax::names::{Name, NameKind, Names, Role, Word, close_brackets, names_of};
use klassic_types::{TypeNote, builtin_names};

use crate::cache;
use crate::doc::comment_above;
use crate::json::Json;
use crate::modules::find_modules_with;
use crate::quick_fixes::{fixes, import_edit, modules as importable_modules};
use crate::workspace::{Declared, FileKey, Library, Meaning, Workspace, real_path};
use crate::{STDLIB_PRELUDE, strip_shebang};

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
    "export",
    "extension",
    "false",
    "finally",
    "foreach",
    "if",
    "import",
    "in",
    "instance",
    "match",
    "module",
    "mutable",
    "null",
    "operator",
    "private",
    "record",
    "return",
    "theorem",
    "true",
    "trust",
    "typeclass",
    "using",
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
        texts: BTreeMap::new(),
        roots: Vec::new(),
        written_roots: HashMap::new(),
        library: Library::default(),
        stopping: false,
    }
    .run(&messages)
}

/// The next message, or `None` at the end of the input. What is not JSON is
/// passed over.
pub fn read_message(input: &mut impl BufRead) -> Option<Json> {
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

pub fn send(message: &Json) {
    let mut output = io::stdout().lock();
    // An editor that is gone also closed the input, which ends the server.
    let _ = write_message(&mut output, message);
    let _ = output.flush();
}

pub fn write_message(output: &mut impl Write, message: &Json) -> io::Result<()> {
    let body = message.to_string();
    write!(output, "Content-Length: {}\r\n\r\n{body}", body.len())
}

struct Document {
    source: SourceFile,
    paths: klassic_syntax::ModulePaths,
    path: PathBuf,
    /// Whether it has to be checked again.
    changed: bool,
    /// What the last check found.
    problems: Vec<Problem>,
}

/// The texts of the open files, by their paths without links.
type Texts = BTreeMap<PathBuf, String>;

impl Document {
    fn new(uri: &str, text: String) -> Self {
        let path = real_path(&path_of(uri));
        let text = strip_shebang(text);
        Self {
            paths: klassic_syntax::module_paths(&text),
            source: SourceFile::new(path.display().to_string(), text),
            path,
            changed: true,
            problems: Vec::new(),
        }
    }

    fn text(&self) -> &str {
        self.source.text()
    }

    /// The modules it imports, as they are in the editor.
    fn find_modules(&self, texts: &Texts) -> Result<Vec<UserModuleSource>, String> {
        let changed = |file: &Path| texts.get(&real_path(file)).cloned();
        let found = find_modules_with(&self.path, self.text(), &changed)?;
        Ok(found.into_iter().map(|found| found.module).collect())
    }

    fn modules(&self, texts: &Texts) -> Vec<UserModuleSource> {
        self.find_modules(texts).unwrap_or_default()
    }

    /// The offset of the position in the parameters of a request.
    fn offset(&self, params: &Json) -> Option<usize> {
        self.offset_at(params.at(&["position"]))
    }

    fn offset_at(&self, position: &Json) -> Option<usize> {
        let line = position.at(&["line"]).as_index()?;
        let units = position.at(&["character"]).as_index()?;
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

struct Server {
    config: NativeCompilerConfig,
    documents: BTreeMap<String, Document>,
    texts: Texts,
    /// The folders that the editor has open.
    roots: Vec<PathBuf>,
    /// What the editor calls each of `roots`: a path through a link, or a
    /// short name of Windows, is another one than the folder's own.
    written_roots: HashMap<PathBuf, PathBuf>,
    library: Library,
    stopping: bool,
}

/// What a request is answered with.
struct Context<'a> {
    config: NativeCompilerConfig,
    documents: &'a BTreeMap<String, Document>,
    texts: &'a Texts,
    written_roots: &'a HashMap<PathBuf, PathBuf>,
    workspace: Workspace<'a>,
}

impl Context<'_> {
    /// The name the editor has for a file. One of the standard library is
    /// written where an editor can open it.
    fn uri(&self, file: &FileKey) -> Option<String> {
        match file {
            FileKey::Disk(path) => {
                let open = self
                    .documents
                    .iter()
                    .find(|(_, document)| document.path == *path);
                if let Some((uri, _)) = open {
                    return Some(uri.clone());
                }
                let written = path.ancestors().find_map(|root| {
                    let written = self.written_roots.get(root)?;
                    Some(written.join(path.strip_prefix(root).ok()?))
                });
                Some(uri_of(written.as_ref().unwrap_or(path)))
            }
            FileKey::Library(module) => library_file(module).map(|path| uri_of(&path)),
        }
    }
}

/// An answer, or why there is none.
type Answer = Result<Option<Json>, String>;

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
                Ok(Some(Ok(result))) => ("result", result.unwrap_or(Json::Null)),
                Ok(Some(Err(message))) => ("error", failure(-32803, &message)),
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

    fn opened(&mut self, uri: &str, text: &str) {
        let document = Document::new(uri, text.to_string());
        if let Some(old) = self.documents.remove(uri) {
            self.invalidate_importers(&old);
        }
        self.invalidate_importers(&document);
        self.texts
            .insert(document.path.clone(), document.text().to_string());
        self.documents.insert(uri.to_string(), document);
    }

    fn invalidate_importers(&mut self, document: &Document) {
        if let Some(module) = &document.paths.header {
            for other in self.documents.values_mut() {
                other.changed |= other.paths.import_of(module).is_some();
            }
        }
    }

    fn change_folders(&mut self, folders: &Json, is_added: bool) {
        let Json::Array(folders) = folders else {
            return;
        };
        for folder in folders {
            if let Some(uri) = folder.at(&["uri"]).as_str() {
                let written = path_of(uri);
                let path = real_path(&written);
                self.roots.retain(|known| *known != path);
                if is_added {
                    self.add_folder(written);
                }
            }
        }
    }

    fn add_folder(&mut self, written: PathBuf) {
        let path = real_path(&written);
        self.roots.push(path.clone());
        self.written_roots.insert(path, written);
    }

    fn notified(&mut self, method: &str, params: &Json) {
        if method == "workspace/didChangeWorkspaceFolders" {
            self.change_folders(params.at(&["event", "removed"]), false);
            self.change_folders(params.at(&["event", "added"]), true);
            return;
        }
        let Some(uri) = params.at(&["textDocument", "uri"]).as_str() else {
            return;
        };
        match method {
            "textDocument/didOpen" => {
                if let Some(text) = params.at(&["textDocument", "text"]).as_str() {
                    self.opened(uri, text);
                }
            }
            "textDocument/didChange" => {
                // The server asks for the whole text each time.
                if let Json::Array(changes) = params.at(&["contentChanges"])
                    && let Some(text) = changes.last().and_then(|last| last.at(&["text"]).as_str())
                {
                    self.opened(uri, text);
                }
            }
            "textDocument/didSave" => {
                // Other open files may import this one.
                for document in self.documents.values_mut() {
                    document.changed = true;
                }
            }
            "textDocument/didClose" => {
                if let Some(document) = self.documents.remove(uri) {
                    self.texts.remove(&document.path);
                    self.invalidate_importers(&document);
                }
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
        let texts = &self.texts;
        let found = catch_unwind(AssertUnwindSafe(|| problems(document, texts, config)));
        document.problems = found.unwrap_or_default();
        let shown = document.problems.iter();
        publish(
            uri,
            shown.map(|problem| diagnostic(document, problem)).collect(),
        );
    }

    /// The answer to a request, or `None` if there is no such request.
    fn answer(&mut self, method: &str, params: &Json) -> Option<Answer> {
        match method {
            "initialize" => {
                self.change_folders(params.at(&["workspaceFolders"]), true);
                if self.roots.is_empty()
                    && let Some(root) = params.at(&["rootUri"]).as_str()
                {
                    self.add_folder(path_of(root));
                }
                return Some(Ok(Some(capabilities())));
            }
            "shutdown" => {
                self.stopping = true;
                return Some(Ok(None));
            }
            _ => {}
        }
        // What to fix is only known for the text that was checked.
        let uri = params.at(&["textDocument", "uri"]).as_str().unwrap_or("");
        if method == "textDocument/codeAction"
            && let Some(document) = self.documents.get_mut(uri)
            && document.changed
        {
            document.problems = problems(document, &self.texts, self.config);
        }
        let context = Context {
            config: self.config,
            documents: &self.documents,
            texts: &self.texts,
            written_roots: &self.written_roots,
            workspace: Workspace::new(&self.texts, &self.roots, &self.library),
        };
        if method == "workspace/symbol" {
            let query = params.at(&["query"]).as_str().unwrap_or("");
            return Some(Ok(Some(all_symbols(&context, query))));
        }
        let handler: fn(&Context, &Document, &Json) -> Answer = match method {
            "textDocument/formatting" => |_, document, _| Ok(formatting(document)),
            "textDocument/documentSymbol" => |_, document, _| Ok(symbols(document)),
            "textDocument/hover" => {
                |context, document, params| Ok(hover(context, document, params))
            }
            "textDocument/definition" => {
                |context, document, params| Ok(definition(context, document, params))
            }
            "textDocument/completion" => {
                |context, document, params| Ok(completion(context, document, params))
            }
            "textDocument/references" => {
                |context, document, params| Ok(references(context, document, params))
            }
            "textDocument/documentHighlight" => {
                |context, document, params| Ok(highlights(context, document, params))
            }
            "textDocument/prepareRename" => prepare_rename,
            "textDocument/rename" => rename,
            "textDocument/signatureHelp" => {
                |context, document, params| Ok(signature(context, document, params))
            }
            "textDocument/codeAction" => {
                |context, document, params| Ok(code_actions(context, document, params))
            }
            "textDocument/inlayHint" => {
                |context, document, params| Ok(inlay_hints(context, document, params))
            }
            _ => return None,
        };
        Some(match self.documents.get(uri) {
            Some(document) => handler(&context, document, params),
            None => Ok(None),
        })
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
                ("referencesProvider", true.into()),
                ("documentHighlightProvider", true.into()),
                (
                    "renameProvider",
                    Json::object([("prepareProvider", true.into())]),
                ),
                (
                    "signatureHelpProvider",
                    Json::object([(
                        "triggerCharacters",
                        Json::Array(vec!["(".into(), ",".into()]),
                    )]),
                ),
                (
                    "codeActionProvider",
                    Json::object([("codeActionKinds", Json::Array(vec!["quickfix".into()]))]),
                ),
                ("inlayHintProvider", true.into()),
                ("workspaceSymbolProvider", true.into()),
                (
                    "workspace",
                    Json::object([(
                        "workspaceFolders",
                        Json::object([
                            ("supported", true.into()),
                            ("changeNotifications", true.into()),
                        ]),
                    )]),
                ),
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

/// What a build of the document would complain about. A problem in a module is
/// put at the import, since the module's file may not be open.
fn problems(document: &Document, texts: &Texts, config: NativeCompilerConfig) -> Vec<Problem> {
    let modules = match document.find_modules(texts) {
        Ok(modules) => modules,
        Err(message) => {
            return vec![Problem {
                module: None,
                span: Span::new(0, 0),
                severity: Severity::Error,
                message,
            }];
        }
    };
    let mut found = find_problems(
        document.source.name(),
        STDLIB_PRELUDE,
        document.text(),
        &modules,
        config,
    );
    for problem in &mut found {
        if let Some(module) = &problem.module {
            problem.span = document.paths.import_of(module).unwrap_or_else(|| {
                Span::new(0, document.text().lines().next().map_or(0, str::len))
            });
            problem.message = format!("in `{module}`: {}", problem.message);
        }
    }
    found
}

fn diagnostic(document: &Document, problem: &Problem) -> Json {
    let source = &document.source;
    let span = problem.span;
    // Underlining a whole function says less than its first line.
    let text = &source.text()[span.start..span.end];
    let line = text.find('\n').unwrap_or(text.len());
    let shown = text[..line].trim_end_matches('\r').len();
    let severity: usize = match problem.severity {
        Severity::Error => 1,
        Severity::Warning => 2,
    };
    let shown = range(source, Span::new(span.start, span.start + shown));
    let mut members = vec![
        ("range".to_string(), shown),
        ("severity".to_string(), severity.into()),
        ("source".to_string(), "klassic".into()),
        ("message".to_string(), problem.message.as_str().into()),
    ];
    // Editors show what nothing uses in grey and what is deprecated struck out.
    let tag = if problem.message.starts_with("nothing uses")
        || problem.message.contains("never reached")
    {
        Some(1usize)
    } else {
        problem.message.contains("is deprecated").then_some(2)
    };
    if let Some(tag) = tag {
        members.push(("tags".to_string(), vec![tag.into()].into()));
    }
    Json::Object(members)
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

fn symbol_kind(kind: NameKind) -> usize {
    match kind {
        NameKind::Method | NameKind::InstanceMethod => 6,
        NameKind::Field => 8,
        NameKind::Enum => 10,
        NameKind::TypeClass => 11,
        NameKind::Function | NameKind::Theorem => 12,
        NameKind::Variable | NameKind::Parameter => 13,
        NameKind::Variant => 22,
        NameKind::Record => 23,
    }
}

fn symbols(document: &Document) -> Option<Json> {
    let names = names_of(&document.source).ok()?;
    let symbols = names
        .names
        .iter()
        .filter(|name| {
            name.top_level || matches!(name.kind, NameKind::Method | NameKind::InstanceMethod)
        })
        .map(|name| {
            Json::object([
                ("name", name.name.as_str().into()),
                ("kind", symbol_kind(name.kind).into()),
                ("range", range(&document.source, name.declaration)),
                ("selectionRange", range(&document.source, name.at)),
            ])
        })
        .collect::<Vec<_>>();
    Some(symbols.into())
}

/// The word at the place that a request is about, and what it means.
fn word_at(context: &Context, document: &Document, params: &Json) -> Option<(Word, Meaning)> {
    let unit = context.workspace.unit(&document.path)?;
    let word = unit.names.word_at(document.offset(params)?)?.clone();
    let meaning = context.workspace.meaning(&unit, &word);
    Some((word, meaning))
}

fn declaration_at(context: &Context, document: &Document, params: &Json) -> Option<Declared> {
    match word_at(context, document, params)?.1 {
        Meaning::Declared(declared) => Some(declared),
        Meaning::Open | Meaning::Nothing => None,
    }
}

fn is_function(kind: NameKind) -> bool {
    matches!(
        kind,
        NameKind::Function | NameKind::Method | NameKind::InstanceMethod
    )
}

fn hover(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let (word, meaning) = word_at(context, document, params)?;
    let names = names_of(&document.source).ok()?;
    let declared = match &meaning {
        Meaning::Declared(declared) => Some(declared),
        Meaning::Open | Meaning::Nothing => None,
    };
    let modules = document.modules(context.texts);
    let notes = notes_in_editor(STDLIB_PRELUDE, document.text(), &modules, None).types;
    let mut shown = match declared {
        Some(declared)
            if declared.name.is_type()
                || matches!(declared.name.kind, NameKind::Variant | NameKind::Theorem) =>
        {
            let place = declared.name.declaration;
            code(&declared.unit.source.text()[place.start..place.end])
        }
        _ => {
            let own = names.definition_of(&word);
            let ty = type_of(&names, &word, own, &notes);
            let keyword = if declared.is_some_and(|declared| is_function(declared.name.kind)) {
                "def "
            } else {
                ""
            };
            match (ty, declared) {
                (_, Some(item))
                    if is_function(item.name.kind) && heading(item).contains(", using ") =>
                {
                    code(&heading(item))
                }
                (Some(ty), _) => code(&format!("{keyword}{}: {ty}", word.text)),
                (None, Some(declared)) => code(&heading(declared)),
                (None, None) => return None,
            }
        }
    };
    if let Some(declared) = declared {
        let comment = comment_of(declared.unit.source.text(), &declared.name);
        if !comment.is_empty() {
            shown.push_str("\n\n");
            shown.push_str(&comment);
        }
    }
    Some(Json::object([
        ("contents", markdown(shown)),
        ("range", range(&document.source, word.span)),
    ]))
}

fn markdown(text: String) -> Json {
    Json::object([("kind", "markdown".into()), ("value", text.into())])
}

/// A declaration up to its value: `def f(x: Int): Int`. For a parameter or a
/// field, itself with its type.
fn heading(declared: &Declared) -> String {
    let name = &declared.name;
    let text = declared.unit.source.text();
    let is_part = matches!(name.kind, NameKind::Parameter | NameKind::Field);
    let start = if is_part {
        name.at.start
    } else {
        name.declaration.start
    };
    let mut depth = 0usize;
    let rest = &text[start..name.declaration.end];
    let mut end = rest.len();
    let mut previous = ' ';
    for (at, ch) in rest.char_indices() {
        let next = rest[at + ch.len_utf8()..].chars().next();
        let is_end = match ch {
            '=' => next != Some('>') && next != Some('=') && previous != '=',
            ',' | ';' | ')' | '}' | '\n' => is_part,
            _ => false,
        };
        if depth == 0 && is_end {
            end = at;
            break;
        }
        match ch {
            '(' | '[' | '{' | '<' => depth += 1,
            ')' | ']' | '}' => depth = depth.saturating_sub(1),
            '>' if previous != '=' => depth = depth.saturating_sub(1),
            _ => {}
        }
        previous = ch;
    }
    rest[..end].split_whitespace().collect::<Vec<_>>().join(" ")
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

/// The comment above a declaration.
fn comment_of(text: &str, name: &Name) -> String {
    // Those are about the function or the record.
    if matches!(name.kind, NameKind::Parameter | NameKind::Field) {
        return String::new();
    }
    comment_above(text, name.declaration.start)
}

fn location(context: &Context, file: &FileKey, source: &SourceFile, at: Span) -> Option<Json> {
    Some(Json::object([
        ("uri", context.uri(file)?.into()),
        ("range", range(source, at)),
    ]))
}

fn definition(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let declared = declaration_at(context, document, params)?;
    let unit = &declared.unit;
    location(context, &unit.file, &unit.source, declared.name.at)
}

/// Where an editor can open the source of a module of the standard library:
/// a copy in the user's cache, since the original is inside the compiler.
fn library_file(module: &str) -> Option<PathBuf> {
    let known = STDLIB_MODULES.iter().find(|known| known.path == module)?;
    cache::file(format!("{}.kl", module.replace('.', "/")), known.source)
}

fn references(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let declared = declaration_at(context, document, params)?;
    let with_declaration = *params.at(&["context", "includeDeclaration"]) != Json::Bool(false);
    let mut found = Vec::new();
    for uses in context.workspace.uses(&declared) {
        let unit = &uses.unit;
        for at in uses.places {
            let is_declaration = unit.file == declared.unit.file && at == declared.name.at;
            if with_declaration || !is_declaration {
                found.extend(location(context, &unit.file, &unit.source, at));
            }
        }
    }
    Some(found.into())
}

fn highlights(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let declared = declaration_at(context, document, params)?;
    let unit = context.workspace.unit(&document.path)?;
    let places = context.workspace.uses_in(&unit, &declared);
    let place = |at: &Span| Json::object([("range", range(&unit.source, *at))]);
    Some(places.iter().map(place).collect::<Vec<_>>().into())
}

/// Whether the name at the cursor can be changed, and where it is.
fn prepare_rename(context: &Context, document: &Document, params: &Json) -> Answer {
    let Some((word, meaning)) = word_at(context, document, params) else {
        return Ok(None);
    };
    match meaning {
        Meaning::Declared(declared) if context.workspace.may_change(&declared.unit.file) => {
            Ok(Some(Json::object([
                ("range", range(&document.source, word.span)),
                ("placeholder", word.text.as_str().into()),
            ])))
        }
        Meaning::Declared(declared) => Err(match &declared.unit.file {
            FileKey::Library(module) => {
                format!(
                    "`{}` belongs to the standard library, `{module}`",
                    word.text
                )
            }
            FileKey::Disk(_) => {
                format!("`{}` is declared outside of the open folders", word.text)
            }
        }),
        Meaning::Open => Err(format!(
            "it is not known what `{}` belongs to here",
            word.text
        )),
        Meaning::Nothing => Err(format!("`{}` is not declared in a file", word.text)),
    }
}

fn rename(context: &Context, document: &Document, params: &Json) -> Answer {
    let Some(declared) = declaration_at(context, document, params) else {
        return Err("there is no name here that can be changed".to_string());
    };
    let new = params.at(&["newName"]).as_str().unwrap_or("");
    let mut changes = Vec::new();
    for uses in context.workspace.rename(&declared, new, context.config)? {
        let unit = &uses.unit;
        let uri = context
            .uri(&unit.file)
            .ok_or("a file has no name for the editor")?;
        let edits = uses
            .places
            .iter()
            .map(|at| text_edit(&unit.source, *at, &uses.text_at(*at, new)));
        changes.push((uri, edits.collect::<Vec<_>>().into()));
    }
    Ok(Some(Json::object([("changes", Json::Object(changes))])))
}

fn text_edit(source: &SourceFile, at: Span, text: &str) -> Json {
    Json::object([("range", range(source, at)), ("newText", text.into())])
}

/// The declarations of all files whose names have the letters of `query` in
/// their order.
fn all_symbols(context: &Context, query: &str) -> Json {
    const ENOUGH: usize = 500;
    let query = query.to_lowercase();
    let fits = |name: &Name| {
        let lower = name.name.to_lowercase();
        let mut letters = lower.chars();
        (name.top_level || is_function(name.kind))
            && query.chars().all(|wanted| letters.any(|ch| ch == wanted))
    };
    let found = context.workspace.declarations(fits);
    let shown = found.iter().take(ENOUGH).filter_map(|declared| {
        let unit = &declared.unit;
        let mut members = vec![
            ("name".to_string(), declared.name.name.as_str().into()),
            ("kind".to_string(), symbol_kind(declared.name.kind).into()),
            (
                "location".to_string(),
                location(context, &unit.file, &unit.source, declared.name.at)?,
            ),
        ];
        if let Some(owner) = &declared.name.owner {
            members.push(("containerName".to_string(), owner.as_str().into()));
        }
        Some(Json::Object(members))
    });
    shown.collect::<Vec<_>>().into()
}

/// The text up to the cursor with a name there and with every bracket closed,
/// and the offset of the end of that name.
fn text_so_far(document: &Document, offset: usize) -> Option<(SourceFile, Names, usize)> {
    let text = format!("{}{PLACEHOLDER}", &document.text()[..offset]);
    let end = text.len();
    let source = SourceFile::new("", close_brackets(&text)?);
    let names = names_of(&source).ok()?;
    Some((source, names, end))
}

/// The parameters of the function whose arguments are being written.
fn signature(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let offset = document.offset(params)?;
    let call = enclosing_call(&document.text()[..offset])?;
    // While it is written the program has errors: ask about what is there.
    let (source, names, _) = text_so_far(document, offset)
        .filter(|(_, names, _)| names.word_at(call.callee).is_some())?;
    let mut texts = context.texts.clone();
    texts.insert(document.path.clone(), source.text().to_string());
    let workspace = context.workspace.with(&texts);
    let unit = workspace.unit(&document.path)?;
    let word = names.word_at(call.callee)?;
    let (label, comment, parameters) = match workspace.meaning(&unit, word) {
        Meaning::Declared(declared) => {
            let label = heading(&declared);
            let comment = comment_of(declared.unit.source.text(), &declared.name);
            let parameters = declared.unit.names.names.iter().filter(|name| {
                matches!(name.kind, NameKind::Parameter | NameKind::Field)
                    && name.declaration == declared.name.declaration
            });
            let parameters: Vec<String> = parameters.map(|name| name.name.clone()).collect();
            (label, comment, parameters)
        }
        Meaning::Open | Meaning::Nothing => {
            let modules = document.modules(context.texts);
            let notes = notes_in_editor(STDLIB_PRELUDE, source.text(), &modules, None).types;
            let ty = type_of(&names, word, None, &notes)?;
            (format!("{}: {ty}", word.text), String::new(), Vec::new())
        }
    };
    // Where each parameter is in the label, in UTF-16 units.
    let units = |end: usize| Json::from(label[..end].encode_utf16().count());
    let mut from = label.find(['(', '{']).unwrap_or(0);
    let mut shown = Vec::new();
    for name in &parameters {
        let is_part = |ch: char| ch.is_alphanumeric() || ch == '_';
        let at = label[from..].match_indices(name.as_str()).find(|(at, _)| {
            let after = label[from + at + name.len()..].chars().next();
            let before = label[..from + at].chars().next_back();
            !after.is_some_and(is_part) && !before.is_some_and(is_part)
        });
        let Some((at, _)) = at else {
            continue;
        };
        let start = from + at;
        from = start + name.len();
        shown.push(Json::object([(
            "label",
            Json::Array(vec![units(start), units(from)]),
        )]));
    }
    let active = match &call.label {
        Some(label) => parameters.iter().position(|name| name == label),
        None => Some(call.argument),
    };
    let mut signature = vec![
        ("label".to_string(), label.as_str().into()),
        ("parameters".to_string(), shown.into()),
    ];
    if !comment.is_empty() {
        signature.push(("documentation".to_string(), markdown(comment)));
    }
    Some(Json::object([
        ("signatures", vec![Json::Object(signature)].into()),
        ("activeSignature", 0.into()),
        ("activeParameter", active.map_or(Json::Null, Json::from)),
    ]))
}

struct Call {
    /// Where the name of what is called ends.
    callee: usize,
    /// Which argument the cursor is in, from 0.
    argument: usize,
    /// The name in front of its `=`.
    label: Option<String>,
}

/// The innermost call whose arguments `text` ends in.
fn enclosing_call(text: &str) -> Option<Call> {
    let brackets = klassic_syntax::names::open_brackets(text)?;
    let (at, commas) = brackets.last()?;
    let is_name = |ch: char| ch.is_alphanumeric() || ch == '_';
    let of_record = text[*at..].starts_with('{');
    if !of_record && !text[*at..].starts_with('(') {
        return None;
    }
    let callee = if of_record {
        text[..*at].trim_end_matches(' ')
    } else {
        &text[..*at]
    };
    let callee = if callee.ends_with('>') {
        let mut depth = 0usize;
        let start = callee.char_indices().rev().find_map(|(i, ch)| {
            match ch {
                '>' if !callee[..i].ends_with(['=', '-']) => depth += 1,
                '<' => {
                    depth = depth.checked_sub(1)?;
                    if depth == 0 {
                        return Some(i);
                    }
                }
                _ => {}
            }
            None
        })?;
        &callee[..start]
    } else {
        callee
    };
    let name = callee.len() - callee.trim_end_matches(is_name).len();
    // `if(`, `foreach(` and `def f(` are no calls.
    let word = &callee[callee.len() - name..];
    let before = callee[..callee.len() - name].trim_end();
    if name == 0 || KEYWORDS.contains(&word) || before.ends_with("def") {
        return None;
    }
    // `Point { x = 1; `, but not `record Point { ` and the like.
    let declares = ["record", "enum", "typeclass", "instance"];
    if of_record
        && (!word.starts_with(char::is_uppercase)
            || declares.iter().any(|keyword| before.ends_with(keyword)))
    {
        return None;
    }
    let argument = &text[commas.last().map_or(at + 1, |divider| divider + 1)..];
    let label = argument.split_once('=').and_then(|(label, rest)| {
        let label = label.trim();
        let is_label = !label.is_empty() && label.chars().all(is_name);
        (is_label && !rest.starts_with(['=', '>'])).then(|| label.to_string())
    });
    Some(Call {
        callee: callee.len(),
        argument: commas.len(),
        label,
    })
}

fn code_actions(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let start = document.offset_at(params.at(&["range", "start"]))?;
    let end = document.offset_at(params.at(&["range", "end"]))?;
    let unit = context.workspace.unit(&document.path)?;
    let uri = context.uri(&unit.file)?;
    let mut actions = Vec::new();
    for problem in &document.problems {
        let is_here = problem.span.start <= end && start <= problem.span.end;
        if !is_here || problem.module.is_some() {
            continue;
        }
        for fix in fixes(&context.workspace, &document.path, &unit, problem) {
            let edits = fix.edits.iter();
            let edits = edits.map(|(at, text)| text_edit(&document.source, *at, text));
            let changes = vec![(uri.clone(), edits.collect::<Vec<_>>().into())];
            actions.push(Json::object([
                ("title", fix.title.into()),
                ("kind", "quickfix".into()),
                ("diagnostics", vec![diagnostic(document, problem)].into()),
                ("isPreferred", fix.preferred.into()),
                ("edit", Json::object([("changes", Json::Object(changes))])),
            ]));
        }
    }
    Some(actions.into())
}

/// The types of variables and parameters that are written without one.
fn inlay_hints(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let start = document.offset_at(params.at(&["range", "start"]))?;
    let end = document.offset_at(params.at(&["range", "end"]))?;
    let names = names_of(&document.source).ok()?;
    let modules = document.modules(context.texts);
    let notes = notes_in_editor(STDLIB_PRELUDE, document.text(), &modules, None).types;
    let text = document.text();
    let mut hints = Vec::new();
    for name in &names.names {
        if !matches!(name.kind, NameKind::Variable | NameKind::Parameter)
            || name.at.start < start
            || name.at.end > end
            || text[name.at.end..].trim_start().starts_with(':')
        {
            continue;
        }
        let word = Word {
            text: name.name.clone(),
            span: name.at,
            behind: None,
            role: Role::Value,
        };
        let Some(ty) = type_of(&names, &word, Some(name), &notes) else {
            continue;
        };
        let ty = shortened(ty);
        hints.push(Json::object([
            ("position", position(&document.source, name.at.end)),
            ("label", format!(": {ty}").into()),
            ("kind", 1.into()),
        ]));
    }
    Some(hints.into())
}

fn shortened(ty: &str) -> String {
    const LONGEST: usize = 40;
    if ty.chars().count() <= LONGEST {
        return ty.to_string();
    }
    let kept: String = ty.chars().take(LONGEST - 3).collect();
    format!("{kept}...")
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
        NameKind::Method | NameKind::InstanceMethod => item::METHOD,
        NameKind::Field => item::FIELD,
        NameKind::Record => item::CLASS,
        NameKind::Enum => item::ENUM,
        NameKind::Variant => item::ENUM_MEMBER,
        NameKind::TypeClass => item::INTERFACE,
    }
}

fn completion(context: &Context, document: &Document, params: &Json) -> Option<Json> {
    let offset = document.offset(params)?;
    let text = document.text();
    let modules = document.modules(context.texts);
    if let Some(import) = klassic_syntax::import_prefix(&text[..offset]) {
        let mut found = import_completion(&import, &modules);
        if !import.contains(".{") {
            let others = context.workspace.importable(&document.path);
            let prefix = import.rsplit_once('.').map_or("", |(before, _)| before);
            for (path, _) in &others {
                let rest = match prefix {
                    "" => Some(path.as_str()),
                    _ => path
                        .strip_prefix(prefix)
                        .and_then(|rest| rest.strip_prefix('.')),
                };
                let known = |rest| {
                    found
                        .iter()
                        .any(|item| item.at(&["label"]).as_str() == Some(rest))
                };
                if let Some(rest) = rest
                    && !known(rest)
                {
                    found.push(item(rest, item::MODULE));
                }
            }
        }
        return Some(found.into());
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
        let members = notes_in_editor(STDLIB_PRELUDE, source.text(), &modules, Some(end)).members;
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
    let mut shown: Vec<Json> = items.iter().map(|(name, kind)| item(name, *kind)).collect();
    shown.extend(items_to_import(
        context,
        document,
        &text[start..offset],
        &items,
    ));
    Some(shown.into())
}

/// The names that begin with `written` in modules which are not imported yet,
/// with the import they need.
fn items_to_import(
    context: &Context,
    document: &Document,
    written: &str,
    known: &BTreeMap<String, usize>,
) -> Vec<Json> {
    // Nothing fits one letter less than another.
    if written.chars().count() < 2 {
        return Vec::new();
    }
    let imports = names_of(&document.source).ok();
    let mut found = Vec::new();
    for (module, unit) in importable_modules(&context.workspace, &document.path) {
        let names = &unit.names;
        for name in names.names.iter().filter(|name| {
            name.top_level
                && name.name.starts_with(written)
                && !known.contains_key(&name.name)
                && names.is_exported(name)
        }) {
            let source = crate::quick_fixes::Source {
                module: module.clone(),
                member: Some(name.name.clone()),
            };
            // While a name is being written the file may not parse.
            let Some((at, text)) = imports
                .as_ref()
                .and_then(|imports| import_edit(document.text(), imports, &source))
            else {
                continue;
            };
            found.push(Json::object([
                ("label", name.name.as_str().into()),
                ("kind", item_kind(name.kind).into()),
                ("detail", format!("import {module}").into()),
                // Behind everything that is already there.
                ("sortText", format!("~{}", name.name).into()),
                (
                    "additionalTextEdits",
                    vec![text_edit(&document.source, at, &text)].into(),
                ),
            ]));
        }
    }
    found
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
        .iter()
        .filter(|name| name.top_level && names.is_exported(name))
        .map(|name| (name.name.clone(), item_kind(name.kind)))
        .collect()
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use klassic_span::SourceFile;

    use super::{offset_in_line, path_of, position, uri_of};
    use crate::json::Json;

    #[test]
    fn explicit_generic_call_help() {
        let call = super::enclosing_call("convert<List<Int>, String>(42, ").unwrap();
        assert_eq!(call.callee, "convert".len());
        assert_eq!(call.argument, 1);
    }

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
