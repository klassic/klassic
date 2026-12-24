pub mod collections;

use std::fmt;
use std::sync::Arc;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

impl Span {
    pub const fn new(start: usize, end: usize) -> Self {
        Self { start, end }
    }

    pub fn merge(self, other: Self) -> Self {
        Self {
            start: self.start.min(other.start),
            end: self.end.max(other.end),
        }
    }
}

/// How many characters of a line an excerpt shows.
const EXCERPT_WIDTH: usize = 120;

/// Whether a terminal gives the character two columns: the scripts of East
/// Asia, their full-width forms, and emoji.
fn is_wide(ch: char) -> bool {
    matches!(u32::from(ch),
        0x1100..=0x115F | 0x2E80..=0x303E | 0x3041..=0xA4CF | 0xAC00..=0xD7A3
        | 0xF900..=0xFAFF | 0xFE30..=0xFE6F | 0xFF00..=0xFF60 | 0xFFE0..=0xFFE6
        | 0x1F300..=0x1F64F | 0x1F900..=0x1F9FF | 0x20000..=0x3FFFD)
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SourceFile {
    name: String,
    text: String,
    line_starts: Vec<usize>,
}

impl SourceFile {
    pub fn new(name: impl Into<String>, text: impl Into<String>) -> Self {
        let name = name.into();
        let text = text.into();
        let mut line_starts = vec![0];
        for (index, ch) in text.char_indices() {
            if ch == '\n' {
                line_starts.push(index + 1);
            }
        }
        Self {
            name,
            text,
            line_starts,
        }
    }

    pub fn name(&self) -> &str {
        &self.name
    }

    pub fn text(&self) -> &str {
        &self.text
    }

    /// The line and the column, in characters, both counted from 1.
    pub fn line_col(&self, offset: usize) -> (usize, usize) {
        let clamped = offset.min(self.text.len());
        let line_index = self
            .line_starts
            .partition_point(|line_start| *line_start <= clamped)
            .saturating_sub(1);
        let line_start = self.line_starts[line_index];
        let before = self.text.as_bytes()[line_start..clamped]
            .iter()
            .filter(|byte| **byte & 0xC0 != 0x80)
            .count();
        (line_index + 1, before + 1)
    }

    /// The line `span` starts in, with the part of it `span` covers marked
    /// below. `None` when there is nothing to show.
    pub fn excerpt(&self, span: Span) -> Option<String> {
        let (line, column) = self.line_col(span.start);
        let line_start = self.line_starts[line - 1];
        let text = self.text[line_start..].lines().next()?;
        if text.trim().is_empty() || span.start > line_start + text.len() {
            return None;
        }
        let covered = |(at, _): &(usize, char)| line_start + at < span.end;
        let marked = text
            .char_indices()
            .skip(column - 1)
            .take_while(covered)
            .count()
            .max(1);
        // A long line is cut to the surroundings of the mark.
        let first = if column + marked > EXCERPT_WIDTH {
            column.saturating_sub(EXCERPT_WIDTH / 3).max(1) - 1
        } else {
            0
        };
        let shown: Vec<char> = text.chars().skip(first).take(EXCERPT_WIDTH).collect();
        let lead = if first > 0 { "..." } else { "" };
        let trail = if text.chars().count() > first + EXCERPT_WIDTH {
            "..."
        } else {
            ""
        };
        let before = &shown[..(column - 1 - first).min(shown.len())];
        let under = &shown[before.len()..(before.len() + marked).min(shown.len())];
        let indent: String = before
            .iter()
            .map(|ch| {
                if *ch == '\t' {
                    "\t"
                } else {
                    [" ", "  "][usize::from(is_wide(*ch))]
                }
            })
            .collect();
        let marks: usize = under.iter().map(|ch| 1 + usize::from(is_wide(*ch))).sum();
        let number = line.to_string();
        Some(format!(
            "  {number} | {lead}{}{trail}\n  {:width$} | {:pad$}{indent}{}",
            shown.iter().collect::<String>(),
            "",
            "",
            "^".repeat(marks.max(1)),
            width = number.len(),
            pad = lead.len(),
        ))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DiagnosticKind {
    Parse,
    Type,
    Compile,
    Runtime,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Severity {
    Error,
    Warning,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Diagnostic {
    pub kind: DiagnosticKind,
    pub severity: Severity,
    pub span: Option<Span>,
    pub message: String,
    pub incomplete_input: bool,
    /// The source file `span` actually indexes into, when known. A
    /// runtime error raised inside a stdlib/imported module's
    /// function body carries a span in that module's own byte space;
    /// tagging it here lets rendering pick the right `SourceFile`
    /// instead of misrendering against whichever file happens to be
    /// evaluating when the error surfaces (issue #450).
    pub source: Option<Arc<SourceFile>>,
    /// The name the user actually called to reach the def whose body
    /// raised this error, when known — e.g. `last` for a `head`
    /// failure raised deep inside `def last(xs) = ... head(xs) ...`.
    /// Rendered as a `{name}: ` prefix on the message so the error
    /// names what the user called instead of only the innermost
    /// builtin (issue #450, second half).
    pub call_name: Option<String>,
    /// Other errors found in the same run, in source order.
    pub further: Vec<Diagnostic>,
}

impl Diagnostic {
    pub fn parse(span: Span, message: impl Into<String>) -> Self {
        Self {
            kind: DiagnosticKind::Parse,
            severity: Severity::Error,
            span: Some(span),
            message: message.into(),
            incomplete_input: false,
            source: None,
            call_name: None,
            further: Vec::new(),
        }
    }

    pub fn runtime(span: Span, message: impl Into<String>) -> Self {
        Self {
            kind: DiagnosticKind::Runtime,
            severity: Severity::Error,
            span: Some(span),
            message: message.into(),
            incomplete_input: false,
            source: None,
            call_name: None,
            further: Vec::new(),
        }
    }

    pub fn compile(span: Span, message: impl Into<String>) -> Self {
        Self {
            kind: DiagnosticKind::Compile,
            severity: Severity::Error,
            span: Some(span),
            message: message.into(),
            incomplete_input: false,
            source: None,
            call_name: None,
            further: Vec::new(),
        }
    }

    pub fn without_span(kind: DiagnosticKind, message: impl Into<String>) -> Self {
        Self {
            kind,
            severity: Severity::Error,
            span: None,
            message: message.into(),
            incomplete_input: false,
            source: None,
            call_name: None,
            further: Vec::new(),
        }
    }

    pub fn with_incomplete_input(mut self) -> Self {
        self.incomplete_input = true;
        self
    }

    pub fn is_incomplete(&self) -> bool {
        self.incomplete_input
    }

    fn formatted_message(&self) -> String {
        match &self.call_name {
            Some(name) => format!("{name}: {}", self.message),
            None => self.message.clone(),
        }
    }

    pub fn render(&self, source: &SourceFile) -> String {
        let message = self.formatted_message();
        match self.span {
            Some(span) => {
                let (line, column) = source.line_col(span.start);
                format!("{}:{}:{}: {}", source.name(), line, column, message)
            }
            None => format!("{}: {}", source.name(), message),
        }
    }

    /// `render`, and below it the line of the source it is about.
    pub fn render_with_excerpt(&self, source: &SourceFile) -> String {
        let mut text = self.render(source);
        if let Some(excerpt) = self.span.and_then(|span| source.excerpt(span)) {
            text.push('\n');
            text.push_str(&excerpt);
        }
        text
    }

    /// Render against `self.source` when tagged (a runtime error that
    /// crossed into a different module's function body), falling back
    /// to `fallback` (the file actually being evaluated) otherwise.
    pub fn render_with_fallback(&self, fallback: &SourceFile) -> String {
        match &self.source {
            Some(source) => self.render(source),
            None => self.render(fallback),
        }
    }
}

impl fmt::Display for Diagnostic {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.span {
            Some(span) => write!(
                f,
                "{:?} {}..{}: {}",
                self.kind, span.start, span.end, self.message
            ),
            None => write!(f, "{:?}: {}", self.kind, self.message),
        }
    }
}

impl std::error::Error for Diagnostic {}

#[cfg(test)]
mod tests {
    use super::{Diagnostic, SourceFile, Span};

    #[test]
    fn line_col_is_one_based() {
        let file = SourceFile::new("test.kl", "1 + 2\n3 + 4\n");
        assert_eq!(file.line_col(0), (1, 1));
        assert_eq!(file.line_col(5), (1, 6));
        assert_eq!(file.line_col(6), (2, 1));
    }

    #[test]
    fn columns_count_characters() {
        let file = SourceFile::new("test.kl", "\"\u{3042}\" + x\n");
        assert_eq!(file.line_col(8), (1, 7));
    }

    #[test]
    fn an_excerpt_marks_what_the_span_covers() {
        let file = SourceFile::new("test.kl", "val a = 1\n\tf(\"\u{3042}\", bad)\r\n");
        assert_eq!(
            file.excerpt(Span::new(20, 23)).as_deref(),
            Some("  2 | \tf(\"\u{3042}\", bad)\n    | \t        ^^^")
        );
        // To the end of the line at most.
        assert_eq!(
            file.excerpt(Span::new(4, 23)).as_deref(),
            Some("  1 | val a = 1\n    |     ^^^^^")
        );
        // Right behind the last character, where something is missing.
        assert_eq!(
            file.excerpt(Span::new(9, 9)).as_deref(),
            Some("  1 | val a = 1\n    |          ^")
        );
        assert_eq!(file.excerpt(Span::new(26, 26)), None);
    }

    #[test]
    fn an_excerpt_of_a_long_line_is_cut() {
        let file = SourceFile::new(
            "test.kl",
            format!("{}bad{}", "a".repeat(500), "b".repeat(500)),
        );
        let excerpt = file.excerpt(Span::new(500, 503)).expect("there is a line");
        let (line, marks) = excerpt.split_once('\n').expect("two lines");
        assert!(line.len() < 140 && line.ends_with("..."), "{excerpt}");
        let at = marks.find("^^^").expect("marks");
        assert_eq!(&line[at..at + 3], "bad", "{excerpt}");
    }

    #[test]
    fn diagnostic_render_uses_source_positions() {
        let file = SourceFile::new("test.kl", "1 + 2");
        let diagnostic = Diagnostic::parse(Span::new(4, 5), "unexpected token");
        assert_eq!(diagnostic.render(&file), "test.kl:1:5: unexpected token");
    }
}
