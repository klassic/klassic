//! What to write instead, for syntax errors that come from the habits of
//! another language: `let x = 1`, `for x in xs`, `c ? a : b`.
//!
//! This looks at the tokens around an error after the parser has given up, so
//! it cannot change what a correct program means. Where it is not sure, the
//! error stays as it is.

use klassic_span::{Diagnostic, Span};

use crate::{Token, TokenKind};

/// Words that begin something elsewhere, with what Klassic has for it. In
/// Klassic they are names, so what follows them comes as a surprise.
const BEGINNINGS: &[(&[&str], &str)] = &[
    (
        &["let", "const", "var", "final", "auto"],
        "a variable is declared by `val x = 1`, or `mutable x = 1` if it changes",
    ),
    (
        &["fn", "fun", "func", "function"],
        "a function is `def f(x: Int): Int = x + 1`, or `(x) => x + 1` without a name",
    ),
    (&["lambda"], "a function without a name is `(x) => x + 1`"),
    (
        &["for"],
        "a loop over elements is `foreach(x in xs) { ... }`, one over numbers \
         `foreach(i in range(0, n)) { ... }` after `import std.list`",
    ),
    (&["loop"], "a loop without an end is `while(true) { ... }`"),
    (&["until"], "a loop is `while(condition) { ... }`"),
    (&["unless"], "write `if(!condition) { ... }`"),
    (
        &["class", "struct", "data", "object"],
        "data is declared by `record Point { x: Int; y: Int }`, methods by \
         `extension (this: Point) { def ... }`",
    ),
    (
        &["trait", "interface", "protocol"],
        "what types have in common is declared by `typeclass Show<a> where { show: (a) => String }`",
    ),
    (
        &["impl"],
        "methods are added by `extension (this: Point) { def ... }`, an instance of a type \
         class by `instance Show<Int> where { def show(x) = ... }`",
    ),
    (
        &["type", "typealias", "typedef", "newtype"],
        "another name of a type is declared by `type Row = List<Int>`; `record` and `enum` \
         declare new types",
    ),
    (
        &["switch", "when"],
        "choose by `x match { case 1 => ...; case _ => ... }`",
    ),
    (
        &["new"],
        "a record is made by `Point { x = 1; y = 2 }`, a case of an enum by `Circle(1.0)`",
    ),
    (
        &["try"],
        "a run-time error is received by `attempt(() => ...)` of `std.result`, which answers \
         `Ok(value)` or `Err(message)`",
    ),
    (
        &["throw", "raise"],
        "`fail(message)` of `std.result` stops with an error; a function that can fail better \
         answers `Err(message)` or `Ok(value)`",
    ),
    (
        &["use", "using", "from", "include", "require"],
        "a module is imported by `import std.list`, some names of it by \
         `import std.list.{range, sum}`",
    ),
    (
        &["async", "await", "go", "spawn"],
        "work beside the program is started by the functions of `std.concurrent`; there is no \
         special kind of function for it",
    ),
    (
        &["public", "pub", "export", "static", "protected", "internal"],
        "definitions are public unless `private` stands in front of them",
    ),
    (&["not"], "write `!condition`"),
];

/// Words that stand between or behind things elsewhere.
const LINKS: &[(&[&str], &str)] = &[
    (
        &["elif", "elsif", "elseif"],
        "write `else if(condition) { ... }`",
    ),
    (
        &["catch", "except", "finally", "rescue"],
        "a run-time error is received by `attempt(() => ...)` of `std.result`; what has to run \
         in any case stands in `cleanup { ... }` behind the expression",
    ),
    (&["and"], "write `a && b`"),
    (&["or"], "write `a || b`"),
    (
        &["to", "until"],
        "numbers in a row are `range(0, 10)`, without the 10, after `import std.list`",
    ),
    (
        &["is", "instanceof"],
        "cases are told apart by `x match { case ... => ... }`",
    ),
];

const ARROW: &str = "`->` is not used";
const FUNCTION: &str = "a function without a name is `(x) => x + 1`";

struct Error<'a> {
    tokens: &'a [Token],
    /// The text that begins at `base`.
    text: &'a str,
    base: usize,
    /// The token at which the parser gave up.
    at: usize,
    message: &'a str,
}

/// Say in `error` what to write, if the tokens tell.
pub(crate) fn explain(
    mut error: Diagnostic,
    tokens: &[Token],
    text: &str,
    base: usize,
) -> Diagnostic {
    // The others say more than what stands here.
    let is_plain = ["expected ", "unterminated type annotation"]
        .iter()
        .any(|start| error.message.starts_with(start));
    let Some(span) = error.span.filter(|_| is_plain) else {
        return error;
    };
    let Some(at) = tokens
        .iter()
        .position(|token| token.span.start >= span.start)
    else {
        return error;
    };
    let habit = Error {
        tokens,
        text,
        base,
        at,
        message: &error.message,
    }
    .habit();
    if let Some((first, last, message)) = habit {
        error.span = Some(first.merge(last));
        error.message = message;
        // More input does not make it right.
        error.incomplete_input = false;
    }
    error
}

fn meaning<'a>(table: &'a [(&[&str], &str)], word: &str) -> Option<&'a str> {
    let known = table.iter().find(|(words, _)| words.contains(&word))?;
    Some(known.1)
}

impl Error<'_> {
    /// The kind of the token `offset` places behind the error.
    fn kind(&self, offset: isize) -> &TokenKind {
        self.token(offset)
            .map_or(&TokenKind::Eof, |token| &token.kind)
    }

    fn token(&self, offset: isize) -> Option<&Token> {
        self.tokens.get(self.at.checked_add_signed(offset)?)
    }

    fn span(&self, offset: isize) -> Span {
        let token = self.token(offset).or(self.tokens.last());
        token.map_or(Span::new(0, 0), |token| token.span)
    }

    fn word(&self, offset: isize) -> Option<&str> {
        match self.kind(offset) {
            TokenKind::Identifier(word) => Some(word),
            _ => None,
        }
    }

    /// Whether nothing stands between this token and the next one.
    fn touches(&self, offset: isize) -> bool {
        self.token(offset + 1)
            .is_some_and(|next| next.span.start == self.span(offset).end)
    }

    /// Whether the two tokens from `offset` on are one sign elsewhere.
    fn sign(&self, offset: isize, first: &TokenKind, second: &TokenKind) -> bool {
        self.kind(offset) == first && self.kind(offset + 1) == second && self.touches(offset)
    }

    fn written(&self, offset: isize) -> &str {
        let span = self.span(offset);
        let range = span.start.saturating_sub(self.base)..span.end.saturating_sub(self.base);
        self.text.get(range).unwrap_or_default()
    }

    /// How far back the first token of this line is.
    fn line_start(&self) -> isize {
        let ends = |kind: &TokenKind| matches!(kind, TokenKind::Newline | TokenKind::Semicolon);
        let mut offset = 0;
        while self
            .token(offset - 1)
            .is_some_and(|token| !ends(&token.kind))
        {
            offset -= 1;
        }
        offset
    }

    fn habit(&self) -> Option<(Span, Span, String)> {
        let here = |message: &str| Some((self.span(0), self.span(0), message.to_string()));
        let from = |first: isize, last: isize, message: String| {
            Some((self.span(first), self.span(last), message))
        };
        if self.message.starts_with("unterminated type annotation") {
            return self.body_without_assign();
        }
        // Said about the inside of a type.
        if self.message.ends_with("in this type")
            || matches!(
                self.message,
                "expected a type" | "this is not part of a type"
            )
        {
            return None;
        }
        self.signs()
            .or_else(|| self.words())
            .or_else(|| match (self.kind(-1), self.kind(0)) {
                (TokenKind::RParen, TokenKind::LParen) if self.message == "expected `=`" => {
                    here("a `def` has one list of parameters; one that answers a function is \
                          `def add(x: Int) = (y: Int) => x + y`")
                }
                (_, TokenKind::Match) if self.message == "expected an expression" => {
                    here("the value stands in front: `x match { case ... => ... }`")
                }
                (TokenKind::LBrace | TokenKind::Comma, _)
                    if self.message == "expected `case` or `}`" =>
                {
                    here("each case of an enum begins with `case`: `enum Color { case Red; case Green }`")
                }
                (_, TokenKind::Comma) if self.is_behind_arm() => {
                    here("arms stand on lines of their own or are separated by `;`")
                }
                (_, _) if self.message == "expected `case`" => {
                    here("each arm of a match begins with `case`: `case Some(n) => n`")
                }
                (TokenKind::Identifier(_), TokenKind::LBracket)
                    if *self.kind(-2) == TokenKind::Def =>
                {
                    here("type parameters stand in `<...>`: `def id<a>(x: a): a = x`")
                }
                (TokenKind::Identifier(_), TokenKind::LParen)
                    if *self.kind(-2) == TokenKind::Record =>
                {
                    here("the fields of a record stand in braces: `record Point { x: Int; y: Int }`")
                }
                (_, TokenKind::As) if self.message == "expected `}`" => here(
                    "single names keep theirs; a module gets another one by `import std.list as L`",
                ),
                (TokenKind::Extension, TokenKind::Identifier(_)) => {
                    let ty = self.written(0);
                    here(&format!("write `extension (this: {ty}) {{ def ... }}`"))
                }
                (TokenKind::Identifier(name), TokenKind::LBrace)
                    if name.starts_with(char::is_uppercase) =>
                {
                    from(
                        -1,
                        -1,
                        format!("a record is made by `{name} {{ field = value; ... }}`"),
                    )
                }
                (TokenKind::String(_), TokenKind::Colon) => from(
                    -1,
                    0,
                    "a map is written `%[\"a\": 1, \"b\": 2]`".to_string(),
                ),
                (TokenKind::Identifier(name), TokenKind::Colon)
                    if *self.kind(-2) == TokenKind::LBrace =>
                {
                    from(
                        -1,
                        0,
                        format!("a record without a name is written `record {{ {name}: ... }}`"),
                    )
                }
                (TokenKind::Val | TokenKind::Mutable, TokenKind::LBracket | TokenKind::LBrace) => {
                    here("only tuples are taken apart here, `val (a, b) = t`; a list is by \
                          `xs match { case [a, b] => ...; case _ => ... }`")
                }
                _ => None,
            })
    }

    /// Signs that Klassic does not have.
    fn signs(&self) -> Option<(Span, Span, String)> {
        use TokenKind::*;
        let found = |first: isize, last: isize, message: &str| {
            Some((self.span(first), self.span(last), message.to_string()))
        };
        // Behind `i++` the parser still waits for an operand.
        for first in [-2, -1, 0] {
            let is = |a: &TokenKind, b: &TokenKind| self.sign(first, a, b);
            let found = |message: &str| found(first, first + 1, message);
            if is(&Minus, &Greater) {
                return found(&format!("{ARROW}; {}", self.arrow(first)));
            }
            if is(&Plus, &Plus) || is(&Minus, &Minus) {
                return found(
                    "a variable is counted up by `i += 1`; lists and strings are joined by `+`",
                );
            }
            if is(&Star, &Star) {
                return found("a power is `pow(a, b)`, which is a `Double`");
            }
            if is(&Dot, &Dot) {
                return found(
                    "numbers in a row are `range(0, 10)`, without the 10, after `import std.list`",
                );
            }
            if is(&Pipe, &Greater) {
                return found("write `f(x)`, or `x.f()` for a method");
            }
            if is(&Less, &Greater) {
                return found("write `a != b`");
            }
            if is(&EqualEqual, &Assign) || is(&BangEqual, &Assign) {
                return found("write `a == b` or `a != b`, which compare what is in the values");
            }
            if is(&Colon, &Colon) {
                return found(
                    "a list with one more element in front is `[x] + xs`, a function of a module \
                     is `import std.list` and then its name",
                );
            }
            if is(&Greater, &GreaterEqual) || is(&Less, &LessEqual) {
                return found("write `x = x >> 1`");
            }
            if is(&Question, &Question) || is(&Question, &Colon) || is(&Question, &Dot) {
                return found(
                    "a value that may be missing is tested: `if(x != null) x else other`",
                );
            }
        }
        match (self.kind(-1), self.kind(0)) {
            (_, Question) => found(0, 0, "write `if(condition) a else b`"),
            (Identifier(name), FatArrow) => Some((
                self.span(-1),
                self.span(-1),
                format!("the parameters of a function stand in parentheses: `({name}) => ...`"),
            )),
            (_, Pipe) if self.word(1).is_some() && matches!(self.kind(2), Pipe | Comma) => {
                found(0, 2, FUNCTION)
            }
            (Identifier(_), String(_) | StringStart(_)) if self.touches(-1) => found(
                -1,
                0,
                "a string holds values as they are, `\"x is #{x}\"`, without a letter in front",
            ),
            (_, Dot) if matches!(self.kind(1), Int(..)) => {
                found(0, 1, "the parts of a tuple are `t._1`, `t._2` and so on")
            }
            _ => self.comment(),
        }
    }

    fn arrow(&self, at: isize) -> &'static str {
        let start = self.line_start();
        match (self.kind(start), self.kind(at - 1)) {
            (TokenKind::Identifier(word), _) if word == "case" => {
                "an arm is written `case Some(n) => n`"
            }
            (TokenKind::Def, _) => {
                "the type of a result stands behind `:`, `def f(x: Int): Int = x`"
            }
            (_, TokenKind::String(_) | TokenKind::Int(..)) => {
                "a map is written `%[\"a\": 1, \"b\": 2]`"
            }
            _ => FUNCTION,
        }
    }

    /// `# text`, where the line begins with it.
    fn comment(&self) -> Option<(Span, Span, String)> {
        let start = self.line_start();
        let is_comment = *self.kind(start) == TokenKind::Hash && !self.touches(start);
        is_comment.then(|| {
            let hash = self.span(start);
            (hash, hash, "a comment begins with `//`".to_string())
        })
    }

    fn words(&self) -> Option<(Span, Span, String)> {
        let found = |offset: isize, instead: &str| {
            let word = self.written(offset);
            let span = self.span(offset);
            Some((
                span,
                span,
                format!("`{word}` is not a word of Klassic; {instead}"),
            ))
        };
        if let Some(instead) = self.word(0).and_then(|word| meaning(LINKS, word)) {
            return found(0, instead);
        }
        // `let x`, `case class`
        for offset in [-1, 0] {
            if let Some(instead) = self.word(offset).and_then(|word| meaning(BEGINNINGS, word)) {
                return found(offset, instead);
            }
        }
        // `for (x <- xs) { }`: here the word looks like a function.
        let start = self.line_start();
        let looks_called = matches!(self.kind(start + 1), TokenKind::LParen);
        if start < -1
            && looks_called
            && let Some(instead) = self.word(start).and_then(|word| meaning(BEGINNINGS, word))
        {
            return found(start, instead);
        }
        None
    }

    /// Whether this line, up to the error, begins with an arm of a `match`.
    fn is_behind_arm(&self) -> bool {
        let mut offset = 0;
        while let Some(token) = self.token(offset - 1) {
            offset -= 1;
            match &token.kind {
                TokenKind::Identifier(word) if word == "case" => return true,
                TokenKind::Newline | TokenKind::Semicolon => return false,
                _ => {}
            }
        }
        false
    }

    /// `def f(): Int { ... }`: the type goes on to the end of the file.
    fn body_without_assign(&self) -> Option<(Span, Span, String)> {
        let mut head = false;
        let mut previous = &TokenKind::Eof;
        for token in self.tokens {
            match token.kind {
                TokenKind::Def => head = true,
                TokenKind::Assign | TokenKind::Newline => head = false,
                TokenKind::LBrace if head && !matches!(previous, TokenKind::Record) => {
                    let message =
                        "the body of a function stands behind `=`: `def f(): Int = { ... }`";
                    return Some((token.span, token.span, message.to_string()));
                }
                _ => {}
            }
            previous = &token.kind;
        }
        None
    }
}

#[cfg(test)]
mod tests {
    use klassic_span::SourceFile;

    use crate::parse_source;

    /// Programs with what is marked in them, and a part of the message.
    const HABITS: &[(&str, &str, &str)] = &[
        ("let x = 1", "let", "`val x = 1`"),
        ("let mut x = 1", "let", "`mutable x = 1`"),
        (
            "fn f(a: Int) -> Int { a }",
            "fn",
            "`def f(x: Int): Int = x + 1`",
        ),
        ("def f(a: Int) -> Int = a", "->", "`def f(x: Int): Int = x`"),
        ("def f(): Int { 1 }\nf()", "{", "stands behind `=`"),
        ("def f[T](x: T): T = x", "[", "`def id<a>(x: a): a = x`"),
        ("for x in [1] { }", "for", "`foreach(x in xs) { ... }`"),
        (
            "for (x <- [1]) println(x)",
            "for",
            "`foreach(x in xs) { ... }`",
        ),
        ("foreach(i in 0..9) { }", "..", "`range(0, 10)`"),
        ("foreach(i in 0 to 9) { }", "to", "`range(0, 10)`"),
        (
            "if(true) { 1 } elif(true) { 2 }",
            "elif",
            "`else if(condition)",
        ),
        ("println(true and false)", "and", "`a && b`"),
        ("println(not true)", "not", "`!condition`"),
        ("println(true ? 1 : 2)", "?", "`if(condition) a else b`"),
        ("println(a ?: b)", "?:", "`if(x != null) x else other`"),
        ("println(a?.b)", "?.", "`if(x != null) x else other`"),
        ("mutable i = 0\ni++\ni", "++", "`i += 1`"),
        ("println(2 ** 3)", "**", "`pow(a, b)`"),
        ("mutable x = 8\nx >>= 1", ">>=", "`x = x >> 1`"),
        (
            "def f(x: Int)(y: Int) = x",
            "(",
            "`def add(x: Int) = (y: Int) => x + y`",
        ),
        ("println(1 <> 2)", "<>", "`a != b`"),
        ("val f = x => x", "x", "`(x) => ...`"),
        ("val f = |x| x", "|x|", "`(x) => x + 1`"),
        ("[1].map((x) -> x)", "->", "`(x) => x + 1`"),
        ("println(f\"{x}\")", "f\"{x}\"", "`\"x is #{x}\"`"),
        ("switch(x) { case 1: 2 }", "switch", "`x match {"),
        ("match x { case 1 => 2 }", "match", "`x match {"),
        ("x match { Some(n) => n }", "Some", "`case Some(n) => n`"),
        ("x match {\n case 1 -> 2 }", "->", "`case Some(n) => n`"),
        ("class A(x: Int)", "class", "`record Point"),
        ("case class A(x: Int)", "class", "`record Point"),
        ("record A(x: Int)", "(", "`record Point { x: Int; y: Int }`"),
        (
            "enum A { B, C }",
            "B",
            "`enum Color { case Red; case Green }`",
        ),
        ("extension Int { }", "Int", "`extension (this: Int)"),
        ("val p = new A(1)", "new", "`Point { x = 1; y = 2 }`"),
        ("val p = A { 1, 2 }", "A", "`A { field = value; ... }`"),
        ("val p = A { x: 1 }", ":", "get their values by `=`"),
        ("val m = {\"a\": 1}", "\"a\":", "`%[\"a\": 1, \"b\": 2]`"),
        ("val m = Map(\"a\" -> 1)", "->", "`%[\"a\": 1, \"b\": 2]`"),
        ("val [a, b] = [1, 2]", "[", "`val (a, b) = t`"),
        ("println(t.0)", ".0", "`t._1`"),
        ("try { 1 } catch (e) { 2 }", "try", "`attempt(() => ...)`"),
        ("throw \"x\"", "throw", "`fail(message)`"),
        ("from a import b", "from", "`import std.list`"),
        ("use a::b", "use", "`import std.list`"),
        ("import a.{b as c}", "as", "`import std.list as L`"),
        ("public def f() = 1", "public", "`private`"),
        ("# text\n1", "#", "`//`"),
    ];

    #[test]
    fn habits_of_other_languages_are_answered() {
        for (text, marked, part) in HABITS {
            let source = SourceFile::new("test.kl", *text);
            let error = parse_source(&source).expect_err(text);
            let span = error.span.expect("a place");
            assert_eq!(
                &text[span.start..span.end],
                *marked,
                "{text}: {}",
                error.message
            );
            assert!(error.message.contains(part), "{text}: {}", error.message);
            assert!(!error.is_incomplete(), "{text}");
        }
    }

    #[test]
    fn such_words_are_names_still() {
        let text = "val let = 1\nval from = (x) => x\nval type = from(let)\nmutable to = - -1\n\
                    def loop(new: Int): Int = new\nloop(to)";
        parse_source(&SourceFile::new("test.kl", text)).expect("a program");
    }

    #[test]
    fn other_errors_stay_as_they_are() {
        for (text, message) in [
            ("val x 1", "expected `=`"),
            ("f(1 2)", "expected `)`"),
            ("a b", "expected a newline or `;` between expressions"),
        ] {
            let error = parse_source(&SourceFile::new("test.kl", text)).expect_err(text);
            assert_eq!(error.message, message, "{text}");
        }
        let error = parse_source(&SourceFile::new("test.kl", "def f() = {")).expect_err("open");
        assert!(error.is_incomplete());
    }
}
