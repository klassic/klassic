//! Source migration for legacy modules, whose unmarked definitions were public.
//! Walk statements with the parser so that comments, strings, attributes and
//! declarations expanded to several expressions keep their original spelling.

use super::{Diagnostic, Expr, Lexer, Parser, SourceFile, Span, TokenKind, visibility};

/// Return a candidate for review. Scripts and modules with any explicit export
/// are left alone. The caller parses the result again before writing anything.
pub fn explicit_exports(source: &SourceFile) -> Result<Option<String>, Diagnostic> {
    let text = source.text();
    let mut parser = Parser::new(Lexer::new(source).lex()?, 0);
    parser.consume_separators();
    if !matches!(parser.peek().kind, TokenKind::Module) {
        return Ok(None);
    }
    parser.blocks = 1;
    let mut statements = Vec::new();
    let mut edits = Vec::new();
    let mut groups: Vec<Vec<Span>> = Vec::new();
    let mut consecutive = false;
    while !matches!(parser.peek().kind, TokenKind::Eof) {
        if visibility::is_export(&parser.tokens, parser.index) {
            return Ok(None);
        }
        let first = parser.peek().span;
        let start = statements.len();
        parser.parse_statement(&mut statements, false)?;
        let end = parser.tokens[parser.index - 1].span.end;
        let declares = statements[start..].iter().any(|item| match item {
            Expr::DefDecl { details, .. } => !details.test,
            Expr::VarDecl { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::TypeAlias { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::ExtensionDeclaration { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::TheoremDeclaration { .. } => true,
            _ => false,
        });
        let private = declares && &text[first.start..first.end] == "private";
        if private {
            let space = usize::from(text[first.end..].starts_with(' '));
            edits.push((first.start..first.end + space, ""));
        } else if declares {
            if !consecutive {
                groups.push(Vec::new());
            }
            groups.last_mut().unwrap().push(Span::new(first.start, end));
        }
        consecutive = declares && !private;
        if !parser.consume_separators() && !matches!(parser.peek().kind, TokenKind::Eof) {
            return Err(Diagnostic::parse(
                parser.peek().span,
                "expected a newline or `;` between expressions",
            ));
        }
    }

    // Keep a module that only had private definitions private on a second run.
    let crlf = text.contains("\r\n");
    if groups.is_empty() && !edits.is_empty() {
        edits.push((
            text.len()..text.len(),
            if crlf {
                "\r\nexport {}\r\n"
            } else {
                "\nexport {}\n"
            },
        ));
    }
    for group in groups {
        let first = group[0].start;
        if group.len() == 1 {
            edits.push((first..first, "export "));
        } else {
            // Keep the first declaration's documentation inside the group.
            let mut first = first;
            let line = text[..first].rfind('\n').map_or(0, |end| end + 1);
            if text[line..first].trim().is_empty() {
                let mut start = line;
                for comment in text[..line].split_inclusive('\n').rev() {
                    if !comment.trim_start().starts_with("//") {
                        break;
                    }
                    start -= comment.len();
                    first = start;
                }
            }
            let last = group.last().unwrap().end;
            edits.push((
                first..first,
                if crlf { "export {\r\n" } else { "export {\n" },
            ));
            edits.push((last..last, if crlf { "\r\n}" } else { "\n}" }));
        }
    }
    if edits.is_empty() {
        return Ok(None);
    }
    edits.sort_by_key(|(range, _)| range.start);
    let mut result = String::with_capacity(text.len());
    let mut from = 0;
    for (range, replacement) in edits {
        result.push_str(&text[from..range.start]);
        result.push_str(replacement);
        from = range.end;
    }
    result.push_str(&text[from..]);
    Ok(Some(result))
}
