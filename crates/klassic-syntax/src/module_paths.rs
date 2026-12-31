//! Module discovery before a whole file can be parsed, including in editors.

use crate::{Lexer, Parser, Span, Token, TokenKind};

#[derive(Debug, Default)]
pub struct ModulePaths {
    pub header: Option<String>,
    /// The dotted name and the span from the import keyword through the name.
    pub imports: Vec<(String, Span)>,
}

impl ModulePaths {
    /// A direct import or a single member imported with a dotted name.
    pub fn import_of(&self, module: &str) -> Option<Span> {
        self.imports.iter().find_map(|(path, span)| {
            (path == module
                || path
                    .rsplit_once('.')
                    .is_some_and(|(parent, _)| parent == module))
            .then_some(*span)
        })
    }
}

/// Read paths with the same lexer and dotted-name grammar as a normal build.
/// An incomplete expression or string after an import must not hide it from
/// the editor. The normal parse is responsible for reporting syntax errors.
pub fn module_paths(text: &str) -> ModulePaths {
    let mut paths = ModulePaths::default();
    if !text.contains("import") && !text.contains("module") {
        return paths;
    }
    let mut tokens = Vec::new();
    if Lexer::from_text(text).lex_into(&mut tokens).is_err() {
        tokens.push(Token {
            kind: TokenKind::Eof,
            span: Span::new(text.len(), text.len()),
        });
    }
    let mut parser = Parser::new(tokens, 0);
    parser.consume_separators();
    if matches!(parser.peek().kind, TokenKind::Module) {
        parser.bump();
        paths.header = parser.parse_identifier_path().ok().map(|(name, _)| name);
    }
    while !matches!(parser.peek().kind, TokenKind::Eof) {
        let token = parser.bump();
        let start = token.span;
        if matches!(token.kind, TokenKind::Import)
            && let Ok((path, span)) = parser.parse_identifier_path()
        {
            paths.imports.push((path, start.merge(span)));
        }
    }
    paths
}

/// An unfinished import at the cursor. Return just the path, including
/// a trailing dot or the opening of a member list, with trivia removed.
pub fn import_prefix(text: &str) -> Option<String> {
    if !text.contains("import") {
        return None;
    }
    let tokens = Lexer::from_text(text).lex().ok()?;
    let start = tokens
        .iter()
        .rposition(|t| matches!(t.kind, TokenKind::Import))?;
    let mut prefix = String::new();
    let mut members = false;
    for token in &tokens[start + 1..] {
        match &token.kind {
            TokenKind::Eof => return Some(prefix),
            TokenKind::LBrace if prefix.ends_with('.') => {
                prefix.push('{');
                members = true;
            }
            TokenKind::Newline | TokenKind::Comma | TokenKind::FatArrow if members => {}
            TokenKind::Identifier(name) => {
                if !members {
                    prefix.push_str(name);
                }
            }
            TokenKind::Dot if !members => prefix.push('.'),
            _ => return None,
        }
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn import_prefix_only_completes_real_imports() {
        assert_eq!(
            import_prefix("val x = 1; import\tstd /* here */ .").as_deref(),
            Some("std.")
        );
        assert_eq!(
            import_prefix("import a . b . {\n  f, g").as_deref(),
            Some("a.b.{")
        );
        for text in [
            "// import fake.",
            "import a\nval y = 1",
            "import m.{f}",
            "val s = \"import m.\"",
        ] {
            assert_eq!(import_prefix(text), None);
        }
    }

    #[test]
    fn module_paths_follow_the_grammar_in_unfinished_files() {
        let text = r#"// import fake
            module /* why */ app . main
            /* nested /* import fake */ import fake */
            val s = """
            import fake
            """
            def import(x: Int) = x
            import /* why */ a . if as A; import b.c.{d}
            val s = "unfinished"#;
        let paths = module_paths(text);
        assert_eq!(paths.header.as_deref(), Some("app.main"));
        let imports: Vec<_> = paths
            .imports
            .iter()
            .map(|(name, span)| (name.as_str(), &text[span.start..span.end]))
            .collect();
        assert_eq!(
            imports,
            [("a.if", "import /* why */ a . if"), ("b.c", "import b.c")]
        );
    }
}
