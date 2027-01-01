//! `klassic fmt`: one layout for the space between tokens.
//!
//! The author decides where lines break; the formatter decides everything
//! else about white space: the indentation, the spaces inside a line, and
//! where empty lines go. It works on tokens rather than on the syntax tree,
//! which has neither comments nor the spelling of literals.

use klassic_span::{Diagnostic, SourceFile, Span};

use crate::{Lexer, Token, TokenKind, parse_source};

const STEP: usize = 2;

/// `source` in the standard layout. Fails if it has a syntax error.
pub fn format_source(source: &SourceFile) -> Result<String, Diagnostic> {
    parse_source(source)?;
    let tokens = Lexer::new(source).lex()?;
    let lines = split_lines(source.text(), &tokens);
    let mut formatted = Layout::default().lay_out(&lines);
    if source.text().contains("\r\n") {
        formatted = formatted.replace("\r\n", "\n").replace('\n', "\r\n");
    }
    // The layout must not change what the program says.
    let name = source.name().to_string();
    let after = Lexer::new(&SourceFile::new(name, formatted.clone())).lex()?;
    match first_difference(&tokens, &after) {
        None => Ok(formatted),
        Some(span) => Err(Diagnostic::parse(
            span,
            "the formatter cannot lay this out without changing its meaning; please report it",
        )),
    }
}

/// The first token of `before` that `after` does not have in the same way.
/// Only the number of line ends in a row may differ.
fn first_difference(before: &[Token], after: &[Token]) -> Option<Span> {
    let left = significant(before);
    let right = significant(after);
    let differs = |(token, glued): &(&Token, bool), (other, other_glued): &(&Token, bool)| {
        token.kind != other.kind || glued != other_glued
    };
    match left.iter().zip(&right).find(|(a, b)| differs(a, b)) {
        Some(((token, _), _)) => Some(token.span),
        None if left.len() == right.len() => None,
        None => left
            .get(right.len())
            .map(|(token, _)| token.span)
            .or(before.last().map(|token| token.span)),
    }
}

/// The tokens without repeated line ends and those at either end of the file.
/// Each comes with whether it touches the one before, if that says something:
/// `a[1]` is an element, `a [1]` two values, and `>>` one operator.
fn significant(tokens: &[Token]) -> Vec<(&Token, bool)> {
    let mut found: Vec<(&Token, bool)> = Vec::new();
    for token in tokens {
        let before = found.last().map(|(before, _)| *before);
        let newline = matches!(token.kind, TokenKind::Newline);
        if newline && before.is_none_or(|before| matches!(before.kind, TokenKind::Newline)) {
            continue;
        }
        let glued = before.is_some_and(|before| {
            before.span.end == token.span.start
                && match token.kind {
                    TokenKind::LBracket => matches!(
                        before.kind,
                        TokenKind::Identifier(_)
                            | TokenKind::RParen
                            | TokenKind::RBracket
                            | TokenKind::RBrace
                    ),
                    TokenKind::Less => matches!(before.kind, TokenKind::Less),
                    TokenKind::Greater => matches!(
                        before.kind,
                        TokenKind::Greater | TokenKind::Minus | TokenKind::Colon
                    ),
                    _ => false,
                }
        });
        found.push((token, glued));
    }
    while found
        .last()
        .is_some_and(|(token, _)| matches!(token.kind, TokenKind::Newline | TokenKind::Eof))
    {
        found.pop();
    }
    found
}

/// What a piece is to the ones beside it.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Role {
    /// A name, a literal, or whatever else can be the end of a value.
    Value,
    Keyword,
    /// `if`, `while`, `foreach`: a condition in parentheses follows.
    ConditionKeyword,
    /// An operator between two values, `=` and `=>`.
    Binary,
    /// The first of the two characters of `<<`, `>>`, `:>` and `->`.
    BinaryStart,
    /// An operator in front of its value, `#`, `@`, and the `%` of `%(`.
    Prefix,
    /// The `#` of `Map#get`.
    Selector,
    Dot,
    Comma,
    Semicolon,
    Colon,
    Open,
    /// `(` behind `if`.
    ConditionOpen,
    /// `{`, with spaces inside when closed on the same line.
    BraceOpen,
    /// `{` of `import a.{b}`.
    SelectorOpen,
    GenericOpen,
    Close,
    ConditionClose,
    BraceClose,
    SelectorClose,
    /// `>` behind type arguments, and the `?` behind a type.
    GenericClose,
    LineComment,
    BlockComment,
}

impl Role {
    fn is_comment(self) -> bool {
        matches!(self, Self::LineComment | Self::BlockComment)
    }

    /// Whether an operator behind this has its left operand.
    fn ends_value(self) -> bool {
        matches!(
            self,
            Self::Value | Self::Close | Self::BraceClose | Self::GenericClose
        )
    }

    fn opens(self) -> bool {
        matches!(
            self,
            Self::Open | Self::ConditionOpen | Self::BraceOpen | Self::SelectorOpen
        )
    }

    fn closes(self) -> bool {
        matches!(
            self,
            Self::Close | Self::ConditionClose | Self::BraceClose | Self::SelectorClose
        )
    }
}

/// A token, a string with everything in it, or a comment.
struct Piece<'a> {
    text: &'a str,
    /// The first token, if it is not a comment.
    kind: Option<&'a TokenKind>,
    role: Role,
    /// How many characters of white space the author left in front.
    gap: usize,
}

struct Line<'a> {
    pieces: Vec<Piece<'a>>,
    /// Whether an empty line comes before.
    after_blank: bool,
}

impl<'a> Line<'a> {
    fn tokens(&self) -> impl DoubleEndedIterator<Item = &Piece<'a>> {
        self.pieces.iter().filter(|piece| !piece.role.is_comment())
    }
}

fn split_lines<'a>(text: &'a str, tokens: &'a [Token]) -> Vec<Line<'a>> {
    let mut lines = Vec::new();
    let mut pieces = Vec::new();
    let mut blank = false;
    let mut position = 0;
    let mut roles = Roles::new(tokens);
    let mut index = 0;
    while index < tokens.len() {
        let token = &tokens[index];
        push_comments(&text[position..token.span.start], &mut pieces);
        position = token.span.end;
        if matches!(token.kind, TokenKind::Newline | TokenKind::Eof) {
            roles.line_ends();
            if pieces.is_empty() {
                blank = true;
            } else {
                lines.push(Line {
                    pieces: std::mem::take(&mut pieces),
                    after_blank: std::mem::take(&mut blank),
                });
            }
            index += 1;
            continue;
        }
        let end = whole_piece(tokens, index);
        position = tokens[end].span.end;
        let before = text[..token.span.start].trim_end_matches([' ', '\t', '\r']);
        pieces.push(Piece {
            text: &text[token.span.start..position],
            kind: Some(&token.kind),
            role: roles.next(index),
            gap: token.span.start - before.len(),
        });
        index = end + 1;
    }
    lines
}

/// The index of the last token of the piece that starts at `index`: a string
/// with values in it and a block of grammar rules stay as they are.
fn whole_piece(tokens: &[Token], index: usize) -> usize {
    let rules = match tokens[index].kind {
        TokenKind::StringStart(_) => false,
        TokenKind::Rule => true,
        _ => return index,
    };
    let mut depth = 0usize;
    for (at, token) in tokens.iter().enumerate().skip(index) {
        match token.kind {
            TokenKind::StringStart(_) if !rules => depth += 1,
            TokenKind::LBrace if rules => depth += 1,
            TokenKind::StringEnd(_) if !rules => depth -= 1,
            TokenKind::RBrace if rules => depth -= 1,
            _ => continue,
        }
        if depth == 0 {
            return at;
        }
    }
    index
}

/// The comments in `gap`, which holds nothing else but white space.
fn push_comments<'a>(gap: &'a str, pieces: &mut Vec<Piece<'a>>) {
    let mut rest = gap;
    loop {
        let trimmed = rest.trim_start_matches([' ', '\t', '\r']);
        if trimmed.is_empty() {
            return;
        }
        let space = rest.len() - trimmed.len();
        let (role, end) = if trimmed.starts_with("//") {
            (Role::LineComment, trimmed.len())
        } else {
            (Role::BlockComment, block_comment_end(trimmed))
        };
        pieces.push(Piece {
            text: trimmed[..end].trim_end(),
            kind: None,
            role,
            gap: space,
        });
        rest = &trimmed[end..];
    }
}

fn block_comment_end(text: &str) -> usize {
    let mut depth = 0usize;
    let mut position = 0;
    while position < text.len() {
        let rest = &text.as_bytes()[position..];
        if rest.starts_with(b"/*") {
            depth += 1;
            position += 2;
        } else if rest.starts_with(b"*/") {
            depth -= 1;
            position += 2;
            if depth == 0 {
                return position;
            }
        } else {
            position += 1;
        }
    }
    text.len()
}

/// Tells the uses of a token apart: `-` in `a - b` and `-b`, `<` in `a < b`
/// and `List<b>`.
struct Roles<'a> {
    tokens: &'a [Token],
    /// The signs that start an element of a collection.
    element_signs: klassic_span::collections::HashSet<usize>,
    /// The role of the token before, or `None` where a statement starts.
    before: Option<Role>,
    /// The brackets that are open.
    open: Vec<Role>,
    /// The `>` that close type arguments.
    generic_closes: Vec<usize>,
}

impl<'a> Roles<'a> {
    fn new(tokens: &'a [Token]) -> Self {
        Self {
            tokens,
            element_signs: super::element_signs(tokens),
            before: None,
            open: Vec::new(),
            generic_closes: Vec::new(),
        }
    }

    fn line_ends(&mut self) {
        self.before = None;
    }

    fn next(&mut self, index: usize) -> Role {
        let role = self.role(index);
        if role.opens() {
            self.open.push(role);
        }
        self.before = Some(role);
        role
    }

    fn kind(&self, index: usize) -> Option<&'a TokenKind> {
        self.tokens.get(index).map(|token| &token.kind)
    }

    /// Whether the token at `index` touches the one before.
    fn touches(&self, index: usize) -> bool {
        index > 0
            && self
                .tokens
                .get(index)
                .is_some_and(|token| self.tokens[index - 1].span.end == token.span.start)
    }

    fn role(&mut self, index: usize) -> Role {
        let before = self.before;
        let after_value = before.is_some_and(Role::ends_value);
        match &self.tokens[index].kind {
            TokenKind::Identifier(name)
                if name == "by"
                    && (after_value || before == Some(Role::Dot))
                    && self.tokens[..index]
                        .windows(2)
                        .rev()
                        .take_while(|pair| {
                            !matches!(
                                pair[1].kind,
                                TokenKind::Newline | TokenKind::Semicolon | TokenKind::Comma
                            )
                        })
                        .any(|pair| {
                            matches!(pair[0].kind, TokenKind::Dot)
                                && matches!(pair[1].kind, TokenKind::Dot)
                        }) =>
            {
                Role::Keyword
            }
            TokenKind::Identifier(name)
                if name == "case"
                    && matches!(before, None | Some(Role::BraceOpen | Role::Semicolon)) =>
            {
                Role::Keyword
            }
            TokenKind::Identifier(_)
            | TokenKind::Int(..)
            | TokenKind::IntOutOfRange(..)
            | TokenKind::Double(..)
            | TokenKind::String(_)
            | TokenKind::StringStart(_)
            | TokenKind::StringMid(_)
            | TokenKind::StringEnd(_)
            | TokenKind::True
            | TokenKind::False
            | TokenKind::Null
            | TokenKind::Rule
            | TokenKind::Newline
            | TokenKind::Eof => Role::Value,
            TokenKind::If | TokenKind::While | TokenKind::Foreach => Role::ConditionKeyword,
            TokenKind::Val
            | TokenKind::Mutable
            | TokenKind::Def
            | TokenKind::Module
            | TokenKind::Import
            | TokenKind::As
            | TokenKind::Record
            | TokenKind::TypeClass
            | TokenKind::Instance
            | TokenKind::Theorem
            | TokenKind::Trust
            | TokenKind::Axiom
            | TokenKind::Extension
            | TokenKind::Enum
            | TokenKind::Match
            | TokenKind::Where
            | TokenKind::Cleanup
            | TokenKind::Else
            | TokenKind::In
            | TokenKind::Then
            | TokenKind::Break
            | TokenKind::Continue
            | TokenKind::Return => Role::Keyword,
            TokenKind::Semicolon => Role::Semicolon,
            TokenKind::Comma => Role::Comma,
            TokenKind::Dot => Role::Dot,
            TokenKind::Colon => {
                let cast = matches!(self.kind(index + 1), Some(TokenKind::Greater))
                    && self.touches(index + 1);
                if cast { Role::BinaryStart } else { Role::Colon }
            }
            TokenKind::Minus if self.is_arrow(index) => Role::BinaryStart,
            TokenKind::Star if before.is_some() && !after_value => Role::Value, // `:> *`
            TokenKind::Plus | TokenKind::Minus | TokenKind::Star if !after_value => Role::Prefix,
            TokenKind::Plus | TokenKind::Minus if self.element_signs.contains(&index) => {
                Role::Prefix
            }
            TokenKind::At if after_value => Role::Binary,
            TokenKind::Less
                if index >= 2
                    && matches!(self.kind(index - 1), Some(TokenKind::Dot))
                    && matches!(self.kind(index - 2), Some(TokenKind::Dot)) =>
            {
                Role::Dot
            }
            TokenKind::Bang | TokenKind::At => Role::Prefix,
            TokenKind::Question => match self.kind(index + 1) {
                _ if before == Some(Role::BinaryStart) => Role::Binary,
                Some(TokenKind::Question) if self.touches(index + 1) => Role::BinaryStart,
                Some(TokenKind::Dot) if self.touches(index + 1) => Role::Dot,
                _ => Role::GenericClose,
            },
            TokenKind::Hash => {
                let selects = before == Some(Role::Value)
                    && self.touches(index)
                    && matches!(self.kind(index + 1), Some(TokenKind::Identifier(_)));
                if selects {
                    Role::Selector
                } else {
                    Role::Prefix
                }
            }
            TokenKind::Percent => {
                let literal = matches!(
                    self.kind(index + 1),
                    Some(TokenKind::LParen | TokenKind::LBracket)
                ) && self.touches(index + 1)
                    && !(after_value && self.touches(index));
                if literal || !after_value {
                    Role::Prefix
                } else {
                    Role::Binary
                }
            }
            TokenKind::Less => {
                if let Some(end) = self.type_arguments_end(index) {
                    self.generic_closes.push(end);
                    Role::GenericOpen
                } else if self.is_doubled(index) {
                    Role::BinaryStart
                } else {
                    Role::Binary
                }
            }
            TokenKind::Greater => {
                if self.generic_closes.last() == Some(&index) {
                    self.generic_closes.pop();
                    Role::GenericClose
                } else if self.is_doubled(index) {
                    Role::BinaryStart
                } else {
                    Role::Binary
                }
            }
            TokenKind::Plus
            | TokenKind::Minus
            | TokenKind::Star
            | TokenKind::Slash
            | TokenKind::Caret
            | TokenKind::Ampersand
            | TokenKind::Pipe
            | TokenKind::PercentEqual
            | TokenKind::PlusEqual
            | TokenKind::MinusEqual
            | TokenKind::StarEqual
            | TokenKind::SlashEqual
            | TokenKind::Assign
            | TokenKind::EqualEqual
            | TokenKind::BangEqual
            | TokenKind::LessEqual
            | TokenKind::GreaterEqual
            | TokenKind::AndAnd
            | TokenKind::OrOr
            | TokenKind::FatArrow => Role::Binary,
            TokenKind::LParen if before == Some(Role::ConditionKeyword) => Role::ConditionOpen,
            TokenKind::LParen | TokenKind::LBracket => Role::Open,
            TokenKind::LBrace if before == Some(Role::Dot) => Role::SelectorOpen,
            TokenKind::LBrace => Role::BraceOpen,
            TokenKind::RParen | TokenKind::RBracket | TokenKind::RBrace => match self.open.pop() {
                Some(Role::ConditionOpen) => Role::ConditionClose,
                Some(Role::SelectorOpen) => Role::SelectorClose,
                Some(Role::BraceOpen) => Role::BraceClose,
                _ => Role::Close,
            },
        }
    }

    /// The `-` of `->`.
    fn is_arrow(&self, index: usize) -> bool {
        matches!(self.kind(index), Some(TokenKind::Minus))
            && matches!(self.kind(index + 1), Some(TokenKind::Greater))
            && self.touches(index + 1)
    }

    /// The first `<` of `<<`, or the first `>` of `>>`.
    fn is_doubled(&self, index: usize) -> bool {
        self.before != Some(Role::BinaryStart)
            && self.kind(index + 1) == self.kind(index)
            && self.touches(index + 1)
    }

    /// Where the type arguments or parameters that open at `index` end, or
    /// `None` if the `<` compares.
    fn type_arguments_end(&self, index: usize) -> Option<usize> {
        let before = |by: usize| index.checked_sub(by).and_then(|at| self.kind(at));
        let declares = matches!(before(1), Some(TokenKind::Extension | TokenKind::Instance))
            || matches!(
                before(2),
                Some(TokenKind::Record | TokenKind::Enum | TokenKind::TypeClass | TokenKind::Def)
            );
        if !declares && !self.touches(index) {
            return None;
        }
        let mut angles = 0usize;
        let mut parens = 0usize;
        let mut braces = 0usize;
        for at in index.. {
            match self.kind(at)? {
                TokenKind::Less => angles += 1,
                TokenKind::Minus if self.is_arrow(at) => {}
                TokenKind::Greater if self.is_arrow(at - 1) => {}
                TokenKind::Greater => {
                    angles -= 1;
                    if angles == 0 {
                        return (parens == 0 && braces == 0).then_some(at);
                    }
                }
                TokenKind::LParen => parens += 1,
                TokenKind::RParen => parens = parens.checked_sub(1)?,
                TokenKind::LBrace => braces += 1,
                TokenKind::RBrace => braces = braces.checked_sub(1)?,
                TokenKind::Semicolon if braces > 0 => {}
                TokenKind::Assign
                    if {
                        // Only a named argument after a comma can introduce an
                        // equality. An assignment on the next line after a
                        // shift must not turn the second '<' into a type list.
                        let mut previous = (index..at)
                            .rev()
                            .filter_map(|i| self.kind(i))
                            .filter(|kind| !matches!(kind, TokenKind::Newline));
                        matches!(previous.next(), Some(TokenKind::Identifier(_)))
                            && matches!(previous.next(), Some(TokenKind::Comma))
                    } => {}
                TokenKind::Identifier(_)
                | TokenKind::Comma
                | TokenKind::Colon
                | TokenKind::Dot
                | TokenKind::Hash
                | TokenKind::Star
                | TokenKind::Question
                | TokenKind::Newline
                | TokenKind::FatArrow => {}
                _ => return None,
            }
        }
        None
    }
}

/// How many spaces go between two pieces of a line.
fn space(before: &Piece, piece: &Piece) -> usize {
    use Role::*;
    let written = piece.gap.min(1);
    match (before.role, piece.role) {
        // Comments behind the code of several lines may be aligned.
        (_, LineComment) => piece.gap.max(1),
        (BlockComment, _) | (_, BlockComment) => written,
        (_, Comma | Semicolon | Close | ConditionClose | SelectorClose) => 0,
        (Open | ConditionOpen | SelectorOpen, _) => 0,
        // `1 .f()`: a number would take the dot.
        (Value, Dot) if matches!(before.kind, Some(TokenKind::Int(..))) => written,
        // The rest of a list: `[first, ...rest]`.
        (Comma, Dot) => 1,
        (Dot, Keyword) if piece.text == "by" => 1,
        (Dot, _) | (_, Dot) => 0,
        (Selector, _) | (_, Selector) => 0,
        (Prefix, _) => 0,
        (Comma | Semicolon, _) => 1,
        (BraceOpen, BraceClose) => 0,
        (BinaryStart, _) => 0,
        (_, GenericClose) | (GenericOpen, _) => 0,
        (_, Colon) => 0,
        (Colon | Binary, _) | (_, Binary | BinaryStart) => 1,
        (Keyword, GenericOpen)
            if matches!(
                before.kind,
                Some(TokenKind::Extension | TokenKind::Instance)
            ) =>
        {
            0
        }
        (Keyword, GenericOpen) => 1,
        (_, GenericOpen) => 0,
        (ConditionKeyword, ConditionOpen) => 0,
        // `f(x)` or two values of a list, `[f (x)]`; the parser decides, and
        // for `[` by the space.
        (Value | Close | GenericClose | BraceClose, Open) => written,
        (ConditionClose, Open) if matches!(piece.kind, Some(TokenKind::LBracket)) => written,
        _ => 1,
    }
}

/// An open bracket, or the file.
struct Frame {
    /// The indentation of what is inside.
    inner: usize,
    /// The indentation of the closing bracket in a line of its own.
    close: usize,
    /// Whether an expression may go on at the indentation it started with,
    /// because no statement can start there.
    lone: bool,
    statement: Statement,
}

/// How far the statement at hand has come.
#[derive(Default)]
struct Statement {
    /// Its indentation, or that of the part behind the last `=` or the like
    /// if that has lines of its own.
    start: usize,
    /// The indentation for the next line, if the statement must go on there.
    next: Option<usize>,
    /// Whether `next` comes from an operator.
    in_operators: bool,
    /// Whether the part at hand started in a line of its own.
    own_line: bool,
    /// Where the `else` of each `if` that has none yet belongs.
    ifs: Vec<usize>,
}

struct Layout {
    text: String,
    frames: Vec<Frame>,
}

impl Default for Layout {
    fn default() -> Self {
        Self {
            text: String::new(),
            frames: vec![Frame {
                inner: 0,
                close: 0,
                lone: false,
                statement: Statement::default(),
            }],
        }
    }
}

impl Layout {
    fn lay_out(mut self, lines: &[Line]) -> String {
        let mut opened = true;
        for (index, line) in lines.iter().enumerate() {
            let closes = line.pieces.first().is_some_and(|piece| piece.role.closes());
            if line.after_blank && !opened && !closes {
                self.text.push('\n');
            }
            let first = line.tokens().next();
            let indent = match first {
                Some(first) => self.indentation(line, first),
                // A comment goes with what follows.
                None => {
                    let next = lines[index + 1..]
                        .iter()
                        .find_map(|line| line.tokens().next().map(|first| (line, first)));
                    match next {
                        Some((line, first)) if !first.role.closes() => {
                            self.indentation(line, first)
                        }
                        _ => self.frame().inner,
                    }
                }
            };
            self.write(line, indent);
            if first.is_some() {
                self.follow(line, indent);
            }
            opened = line
                .tokens()
                .next_back()
                .is_some_and(|last| last.role.opens());
        }
        self.text
    }

    fn frame(&self) -> &Frame {
        self.frames.last().expect("the file is never closed")
    }

    fn write(&mut self, line: &Line, indent: usize) {
        self.text.extend(std::iter::repeat_n(' ', indent));
        let mut before: Option<&Piece> = None;
        for piece in &line.pieces {
            if let Some(before) = before {
                self.text
                    .extend(std::iter::repeat_n(' ', space(before, piece)));
            }
            self.text.push_str(piece.text);
            before = Some(piece);
        }
        self.text.push('\n');
    }

    fn indentation(&self, line: &Line, first: &Piece) -> usize {
        if first.role.closes() {
            let closed = line
                .tokens()
                .take_while(|piece| piece.role.closes())
                .count()
                .min(self.frames.len() - 1);
            return self.frames[self.frames.len() - closed].close;
        }
        let frame = self.frame();
        let statement = &frame.statement;
        match first.kind {
            Some(TokenKind::Else) => statement.ifs.last().copied().unwrap_or(statement.start),
            Some(TokenKind::Where | TokenKind::Dot | TokenKind::Question) => statement.start + STEP,
            _ => statement.next.unwrap_or(frame.inner),
        }
    }

    /// Go over `line`, which was written at `indent`.
    fn follow(&mut self, line: &Line, indent: usize) {
        let first = line.tokens().next().expect("a line with a token");
        let goes_on = first.role.closes()
            || matches!(
                first.kind,
                Some(
                    TokenKind::Else
                        | TokenKind::Then
                        | TokenKind::Where
                        | TokenKind::Dot
                        | TokenKind::Question
                )
            );
        let statement = &mut self.frames.last_mut().expect("the file").statement;
        if statement.next.is_none() && !goes_on {
            *statement = Statement {
                start: indent,
                ..Statement::default()
            };
        } else if statement.next.is_some() && !statement.in_operators && !goes_on {
            statement.start = indent;
            statement.own_line = true;
        }

        // What a bracket or an `=` in this line indents from.
        let mut base = indent;
        let mut before: Option<&Piece> = None;
        for piece in line.tokens() {
            if piece.role.opens() {
                let deep = piece.role == Role::ConditionOpen;
                self.frames.push(Frame {
                    inner: base + if deep { 2 * STEP } else { STEP },
                    close: base,
                    lone: !matches!(piece.role, Role::BraceOpen),
                    statement: Statement {
                        start: base + if deep { 2 * STEP } else { STEP },
                        ..Statement::default()
                    },
                });
            } else if piece.role.closes() && self.frames.len() > 1 {
                let closed = self.frames.pop().expect("an open bracket");
                base = closed.close;
            } else {
                let frame = self.frames.last_mut().expect("the file");
                let statement = &mut frame.statement;
                match piece.kind {
                    Some(TokenKind::If) if piece.role == Role::ConditionKeyword => {
                        let starts = before
                            .is_none_or(|before| matches!(before.kind, Some(TokenKind::Else)));
                        statement.ifs.push(if starts { base } else { base + STEP });
                    }
                    Some(TokenKind::Else) => {
                        statement.ifs.pop();
                    }
                    Some(TokenKind::Comma | TokenKind::Semicolon) => {
                        *statement = Statement {
                            start: statement.start,
                            ..Statement::default()
                        };
                    }
                    _ => {}
                }
            }
            before = Some(piece);
        }

        let last = before.expect("a line with a token");
        let frame = self.frames.last_mut().expect("the file");
        let lone = frame.lone;
        let statement = &mut frame.statement;
        let introduces = match last.kind {
            Some(
                TokenKind::Assign
                | TokenKind::PlusEqual
                | TokenKind::MinusEqual
                | TokenKind::StarEqual
                | TokenKind::SlashEqual
                | TokenKind::PercentEqual
                | TokenKind::FatArrow
                | TokenKind::Else
                | TokenKind::Then
                | TokenKind::In
                | TokenKind::Cleanup
                | TokenKind::Colon,
            ) => true,
            _ => last.role == Role::ConditionClose,
        };
        if introduces {
            statement.next = Some(base + STEP);
            statement.in_operators = false;
        } else if matches!(last.role, Role::Binary | Role::Prefix) {
            if !statement.in_operators {
                let more = if lone || statement.own_line { 0 } else { STEP };
                statement.next = Some(statement.start + more);
                statement.in_operators = true;
            }
        } else if !last.role.opens() {
            statement.next = None;
            statement.in_operators = false;
        }
    }
}

#[cfg(test)]
mod tests {
    use std::path::{Path, PathBuf};

    use klassic_span::SourceFile;

    use super::format_source;
    use crate::parse_source;

    fn formatted(text: &str) -> String {
        match format_source(&SourceFile::new("test.kl", text)) {
            Ok(formatted) => formatted,
            Err(error) => panic!("{}: {text}", error.message),
        }
    }

    #[test]
    fn operators_and_steps_keep_their_context() {
        let ordinary = "m.push(x * by + (if(ok) x else y))\nval z = a.by\n";
        assert_eq!(formatted(ordinary), ordinary);
        let text = "val row=m[0..<4,.. by -1]\nval y=a@b*2\n@test\ndef sample()=()\n";
        let expected =
            "val row = m[0..<4, .. by -1]\nval y = a @ b * 2\n@test\ndef sample() = ()\n";
        assert_eq!(formatted(text), expected);
        assert_eq!(formatted(expected), expected);
    }

    #[test]
    fn export_groups_and_single_declarations() {
        let text = "module demo\nexport{\ndef f(x:Int):Int=x\n}\nexport val x:Int=f(1)";
        let expected =
            "module demo\nexport {\n  def f(x: Int): Int = x\n}\nexport val x: Int = f(1)\n";
        assert_eq!(formatted(text), expected);
        assert_eq!(formatted(expected), expected);
    }

    #[test]
    fn constraints_and_explicit_arguments() {
        let shifted = "value += (byte & 127) << shift\ngoesOn = byte > 127\n";
        assert_eq!(formatted(shifted), shifted);
        assert_eq!(
            formatted("def square<A,using Mul<A,A,Output=A>>(x:A):A=mul(x,x)"),
            "def square<A, using Mul<A, A, Output = A>>(x: A): A = mul(x, x)\n"
        );
        let text = "def render<A,using Show<List<A>>>(xs:List<A>):String=show<List<A>>(xs)";
        let expected =
            "def render<A, using Show<List<A>>>(xs: List<A>): String = show<List<A>>(xs)\n";
        assert_eq!(formatted(text), expected);
        assert_eq!(formatted(expected), expected);
        assert_eq!(
            formatted("instance<A,using Show<A>> Show<List<A>> {}"),
            "instance<A, using Show<A>> Show<List<A>> {}\n"
        );
    }

    #[test]
    fn spaces_inside_a_line() {
        for (written, expected) in [
            ("val  x=1+2 *3", "val x = 1 + 2 * 3"),
            ("f( a ,b )", "f(a, b)"),
            ("if (a<b&&! c) - 1 else -x", "if(a < b && !c) -1 else -x"),
            ("while (i<n) { i+=1;f( ) }", "while(i < n) { i += 1; f() }"),
            ("{x}", "{ x }"),
            ("xs.map{x=>x*2}", "xs.map { x => x * 2 }"),
            (
                "val m = %[ \"a\" : 1 \"b\":2 ]",
                "val m = %[\"a\": 1 \"b\": 2]",
            ),
            ("[%(1 2)  %(3)]", "[%(1 2) %(3)]"),
            ("7%(2+1)", "7 % (2 + 1)"),
            ("a[i-1]=[a [1]]", "a[i - 1] = [a [1]]"),
            ("1<<2>>3", "1 << 2 >> 3"),
            ("f(x:>*)", "f(x :> *)"),
            ("Map#get( m,\"a\" )", "Map#get(m, \"a\")"),
            ("y  #cons  x", "y #cons x"),
            (
                "def f<a>(x:List<List<a>>,y:Int=3):Map<a,Int> =g",
                "def f<a>(x: List<List<a>>, y: Int = 3): Map<a, Int> = g",
            ),
            (
                "val f: List<{ a:Int;b:(Int)=>Int }> = []",
                "val f: List<{ a: Int; b: (Int) => Int }> = []",
            ),
            ("val f:(Int)->Int = g", "val f: (Int) -> Int = g"),
            (
                "import std.math.{ mod,clamp }",
                "import std.math.{mod, clamp}",
            ),
            ("\"a#{ x+1 }b\"+c", "\"a#{ x+1 }b\" + c"),
            ("f(x)   // why  ", "f(x)   // why"),
            ("f(/* no */ x)", "f(/* no */ x)"),
        ] {
            assert_eq!(formatted(written), format!("{expected}\n"));
        }
    }

    #[test]
    fn indentation() {
        for text in [
            "def f(x: Int): Int =\n  if(x > 1) 1\n  else if(x > 0)\n    2\n  else {\n    3\n  }\n",
            "val a = xs.map((x) => {\n  // twice\n  x * 2\n})\n",
            "val a = 1 +\n  2 +\n  3\nval b =\n  1 +\n  2\n",
            "def f(\n  a: Int,\n  b: Int\n): Int = {\n  a\n}\n",
            "if(a &&\n    b) {\n  c\n}\n",
            "x match {\n  case 1 =>\n    f(x)\n  case _ => -1\n}\n",
            "val v = if(a) 1\n  else 2\n",
            "val a = xs\n  .map((x) => {\n    x\n  })\n  .size()\nb\n",
            "def f(x: a): String\n  where Show<a> = x\n",
            "@test\ndef t() = {\n  open() cleanup\n    close()\n}\n",
            "a\n\n/* one\n     two */\nb\n",
        ] {
            assert_eq!(formatted(text), text);
            let flat: String = text
                .split_inclusive('\n')
                .map(|line| {
                    if line.contains("two */") {
                        line
                    } else {
                        line.trim_start_matches(' ')
                    }
                })
                .collect();
            assert_eq!(formatted(&flat), text);
        }
    }

    #[test]
    fn empty_lines_and_line_ends() {
        assert_eq!(
            formatted("\n\na\n\n\n\ndef b() = {\n\n  c\n\n}\n\n"),
            "a\n\ndef b() = {\n  c\n}\n"
        );
        assert_eq!(formatted("a\r\nb"), "a\r\nb\r\n");
        assert_eq!(formatted("// only a comment"), "// only a comment\n");
        assert_eq!(formatted(""), "");
    }

    /// The syntax tree without the positions in it.
    fn meaning(path: &Path, text: &str) -> Option<String> {
        let tree = parse_source(&SourceFile::new(path.display().to_string(), text)).ok()?;
        let mut meaning = String::new();
        let shown = format!("{tree:?}");
        for (index, part) in shown.split("Span { start: ").enumerate() {
            let rest = if index == 0 {
                part
            } else {
                part.split_once(" }").expect("the end of a span").1
            };
            meaning.push_str(rest);
        }
        // Names the parser makes up carry the position they were made for.
        for prefix in ["__whole_", "__argument_"] {
            let mut parts = meaning.split(prefix);
            let mut plain = parts.next().unwrap_or_default().to_string();
            for part in parts {
                plain.push_str(prefix);
                plain.push_str(part.trim_start_matches(|ch: char| ch.is_ascii_digit()));
            }
            meaning = plain;
        }
        Some(meaning)
    }

    fn programs(directory: &Path, found: &mut Vec<PathBuf>) {
        for entry in std::fs::read_dir(directory).expect("a directory of programs") {
            let path = entry.expect("an entry").path();
            if path.is_dir() {
                programs(&path, found);
            } else if path.extension().is_some_and(|extension| extension == "kl") {
                found.push(path);
            }
        }
    }

    #[test]
    fn programs_keep_their_meaning_and_their_layout_is_final() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("../..");
        let mut paths = Vec::new();
        for directory in ["stdlib", "test-programs", "examples", "tests"] {
            programs(&root.join(directory), &mut paths);
        }
        assert!(paths.len() > 100);
        for path in paths {
            let text = std::fs::read_to_string(&path).expect("a program");
            let Some(before) = meaning(&path, &text) else {
                continue;
            };
            let once = formatted(&text);
            assert_eq!(meaning(&path, &once), Some(before), "{}", path.display());
            assert_eq!(formatted(&once), once, "{}", path.display());
        }
    }
}
