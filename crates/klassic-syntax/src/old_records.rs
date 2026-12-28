//! `#Point(1, 2)` and the type `#Point`, which were the only way to write records
//! before `Point { x = 1; y = 2 }` and `Point`: where they stand in a file, and
//! what to write instead.

use klassic_span::{SourceFile, Span};

use crate::{Lexer, Token, TokenKind};

/// The places of `#Name` that stand for a record in `source`.
pub fn old_records(source: &SourceFile) -> Vec<Span> {
    let mut hashes = source.text().match_indices('#');
    if !hashes.any(|(at, _)| source.text()[at + 1..].starts_with(char::is_uppercase)) {
        return Vec::new();
    }
    let tokens = Lexer::new(source).lex().unwrap_or_default();
    places(&tokens)
        .map(|at| tokens[at].span.merge(tokens[at + 1].span))
        .collect()
}

/// The indexes of these `#`: not those of `Map#get` and `x #f y`.
fn places(tokens: &[Token]) -> impl Iterator<Item = usize> {
    (0..tokens.len()).filter(|at| {
        let touches = |at: usize| {
            matches!((tokens.get(at), tokens.get(at + 1)),
                (Some(one), Some(next)) if one.span.end == next.span.start)
        };
        tokens[*at].kind == TokenKind::Hash
            && touches(*at)
            && matches!(&tokens[at + 1].kind,
                TokenKind::Identifier(name) if name.starts_with(char::is_uppercase))
            && !(*at > 0
                && touches(at - 1)
                && matches!(tokens[at - 1].kind, TokenKind::Identifier(_)))
    })
}

/// The changes that write the records of `source` without `#`. `fields` answers
/// with the names of the fields of a record; one that it does not know stays.
pub fn without_hashes(
    source: &SourceFile,
    fields: impl Fn(&str) -> Option<Vec<String>>,
) -> Vec<(Span, String)> {
    let tokens = Lexer::new(source).lex().unwrap_or_default();
    let mut edits = Vec::new();
    for at in places(&tokens) {
        let TokenKind::Identifier(name) = &tokens[at + 1].kind else {
            continue;
        };
        let is_value = tokens[at + 2].kind == TokenKind::LParen
            && tokens[at + 1].span.end == tokens[at + 2].span.start;
        if is_value {
            let changes = fields(name).and_then(|fields| in_braces(&tokens, at + 2, &fields));
            let Some(changes) = changes else { continue };
            edits.extend(changes);
        }
        edits.push((tokens[at].span, String::new()));
    }
    edits.sort_by_key(|(span, _)| (span.start, span.end));
    edits
}

/// The changes that make the arguments behind the `(` at `open` fields in
/// braces. `None` if there are not as many as the record can have.
fn in_braces(tokens: &[Token], open: usize, fields: &[String]) -> Option<Vec<(Span, String)>> {
    let kind = |at: usize| tokens.get(at).map(|token| &token.kind);
    let is_line_end = |at: usize| matches!(kind(at), Some(TokenKind::Newline));
    let mut edits = Vec::new();
    let mut field = 0;
    let mut at = open + 1;
    loop {
        while is_line_end(at) {
            at += 1;
        }
        if kind(at)? == &TokenKind::RParen {
            break;
        }
        let begin = at;
        let mut depth = 0usize;
        loop {
            match kind(at)? {
                TokenKind::LParen | TokenKind::LBracket | TokenKind::LBrace => depth += 1,
                TokenKind::RParen if depth == 0 => break,
                TokenKind::RParen | TokenKind::RBracket | TokenKind::RBrace => {
                    depth = depth.checked_sub(1)?;
                }
                TokenKind::Comma if depth == 0 => break,
                TokenKind::Eof => return None,
                _ => {}
            }
            at += 1;
        }
        let mut last = at - 1;
        while is_line_end(last) {
            last -= 1;
        }
        let named = matches!(kind(begin), Some(TokenKind::Identifier(_)))
            && kind(begin + 1) == Some(&TokenKind::Assign);
        if named {
            let same = begin + 2 == last && kind(begin) == kind(last);
            if same {
                edits.push((
                    Span::new(tokens[begin].span.end, tokens[last].span.end),
                    String::new(),
                ));
            }
        } else {
            let name = fields.get(field)?;
            let same = begin == last
                && matches!(kind(begin), Some(TokenKind::Identifier(text)) if text == name);
            if !same {
                let start = tokens[begin].span.start;
                edits.push((Span::new(start, start), format!("{name} = ")));
            }
        }
        field += 1;
        if kind(at)? == &TokenKind::Comma {
            let mut next = at + 1;
            let divided = is_line_end(next);
            while is_line_end(next) {
                next += 1;
            }
            let ends = divided || kind(next)? == &TokenKind::RParen;
            edits.push((tokens[at].span, if ends { "" } else { ";" }.to_string()));
            at += 1;
        }
    }
    let opened = if field == 0 || is_line_end(open + 1) {
        " {"
    } else {
        " { "
    };
    let closed = if field == 0 || is_line_end(at - 1) {
        "}"
    } else {
        " }"
    };
    edits.push((tokens[open].span, opened.to_string()));
    edits.push((tokens[at].span, closed.to_string()));
    Some(edits)
}
