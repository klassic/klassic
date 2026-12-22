//! Where the names of one file are declared, for editors.
//!
//! The syntax tree has the span of a whole declaration; which of its tokens
//! is the name is looked up among the tokens.

use klassic_span::{Diagnostic, SourceFile, Span};

use crate::{Expr, Lexer, Pattern, Token, TokenKind, is_default_name, parse_source};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NameKind {
    Variable,
    Parameter,
    Function,
    /// An extension method, or a method of an instance.
    Method,
    Field,
    Record,
    Enum,
    Variant,
    TypeClass,
    Theorem,
}

/// A declared name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Name {
    pub name: String,
    pub kind: NameKind,
    /// The name itself.
    pub at: Span,
    /// Everything that belongs to the declaration.
    pub declaration: Span,
    /// Where the name can be used.
    pub scope: Span,
    pub top_level: bool,
}

impl Name {
    /// Whether it is written behind a `.`.
    fn is_member(&self) -> bool {
        matches!(self.kind, NameKind::Method | NameKind::Field)
    }
}

/// `import path.{members} as alias`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportedModule {
    pub path: String,
    pub alias: Option<String>,
    pub members: Option<Vec<String>>,
}

/// A place in the text that is spelled like a name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Word {
    pub text: String,
    pub span: Span,
    /// The word in front of the `.` in front of this one: `Some(None)` if
    /// there is a `.` behind something else.
    pub behind: Option<Option<String>>,
}

pub struct Names {
    pub names: Vec<Name>,
    pub imports: Vec<ImportedModule>,
    words: Vec<Word>,
}

/// The names of `source`. Fails if it has a syntax error.
pub fn names_of(source: &SourceFile) -> Result<Names, Diagnostic> {
    let mut program = parse_source(source)?;
    let tokens = Lexer::new(source).lex()?;
    let everything = Span::new(0, source.text().len());
    let mut finder = Finder {
        tokens: &tokens,
        names: Vec::new(),
        imports: Vec::new(),
    };
    if let Expr::Block { expressions, .. } = &mut program {
        for expression in expressions {
            finder.visit(expression, everything, true);
        }
    } else {
        finder.visit(&mut program, everything, true);
    }
    Ok(Names {
        names: finder.names,
        imports: finder.imports,
        words: words_of(&tokens),
    })
}

impl Names {
    /// The word `offset` is in or at the end of.
    pub fn word_at(&self, offset: usize) -> Option<&Word> {
        self.words
            .iter()
            .find(|word| word.span.start <= offset && offset <= word.span.end)
    }

    pub fn words(&self) -> &[Word] {
        &self.words
    }

    /// What `word` refers to in this file.
    pub fn definition_of(&self, word: &Word) -> Option<&Name> {
        if let Some(own) = self.names.iter().find(|name| name.at == word.span) {
            return Some(own);
        }
        self.names
            .iter()
            .filter(|name| {
                name.name == word.text
                    && name.is_member() == word.behind.is_some()
                    && name.scope.start <= word.span.start
                    && word.span.end <= name.scope.end
            })
            // The innermost, and of those the last declared.
            .min_by_key(|name| {
                (
                    name.scope.end - name.scope.start,
                    usize::MAX - name.at.start,
                )
            })
    }

    /// The names that can be used at `offset` without a `.` in front.
    pub fn visible_at(&self, offset: usize) -> impl Iterator<Item = &Name> {
        self.names.iter().filter(move |name| {
            !name.is_member() && name.scope.start <= offset && offset <= name.scope.end
        })
    }
}

fn words_of(tokens: &[Token]) -> Vec<Word> {
    let identifier = |index: usize| match tokens.get(index).map(|token| &token.kind) {
        Some(TokenKind::Identifier(name)) => Some(name.clone()),
        _ => None,
    };
    (0..tokens.len())
        .filter_map(|index| {
            let behind_dot =
                index > 0 && matches!(tokens[index - 1].kind, TokenKind::Dot) && index > 1;
            Some(Word {
                text: identifier(index)?,
                span: tokens[index].span,
                behind: behind_dot.then(|| identifier(index - 2)),
            })
        })
        .collect()
}

/// `text`, which may stop anywhere in a program, with what is open closed.
/// `None` if it stops inside a string or a comment.
pub fn close_brackets(text: &str) -> Option<String> {
    let tokens = Lexer::new(&SourceFile::new("", text)).lex().ok()?;
    let mut open = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        match token.kind {
            TokenKind::LParen => {
                let before = index.checked_sub(1).map(|before| &tokens[before].kind);
                let condition = matches!(
                    before,
                    Some(TokenKind::If | TokenKind::While | TokenKind::Foreach)
                );
                // A condition needs something behind it.
                open.push(if condition { ") ()" } else { ")" });
            }
            TokenKind::LBracket => open.push("]"),
            TokenKind::LBrace => open.push("}"),
            TokenKind::StringStart(_) => open.push("}\""),
            TokenKind::RParen
            | TokenKind::RBracket
            | TokenKind::RBrace
            | TokenKind::StringEnd(_) => {
                open.pop();
            }
            _ => {}
        }
    }
    let mut closed = text.to_string();
    closed.extend(open.into_iter().rev());
    Some(closed)
}

struct Finder<'a> {
    tokens: &'a [Token],
    names: Vec<Name>,
    imports: Vec<ImportedModule>,
}

impl Finder<'_> {
    /// Collect what `expr` declares for `scope`, the block around it, and
    /// what is declared inside.
    fn visit(&mut self, expr: &mut Expr, scope: Span, top_level: bool) {
        let span = expr.span();
        let rest = Span::new(span.end.min(scope.end), scope.end);
        match expr {
            Expr::Import {
                path,
                alias,
                members,
                ..
            } => self.imports.push(ImportedModule {
                path: path.clone(),
                alias: alias.clone(),
                members: members.clone(),
            }),
            Expr::VarDecl { name, .. } => {
                self.declare(name, NameKind::Variable, span, rest, top_level);
            }
            Expr::DefDecl { name, params, .. } => {
                if !is_default_name(name) {
                    self.declare(name, NameKind::Function, span, scope, top_level);
                    self.parameters(params, span);
                }
            }
            Expr::Lambda { params, .. } => self.parameters(params, span),
            Expr::Foreach { binding, .. } => {
                self.declare(binding, NameKind::Variable, span, span, false);
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.pattern(&arm.pattern, arm.span);
                }
            }
            Expr::RecordDeclaration { name, fields, .. } => {
                self.declare(name, NameKind::Record, span, scope, top_level);
                for field in fields {
                    self.declare(&field.name, NameKind::Field, span, scope, false);
                }
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                self.declare(name, NameKind::Enum, span, scope, top_level);
                for variant in variants {
                    self.declare(
                        &variant.name,
                        NameKind::Variant,
                        variant.span,
                        scope,
                        top_level,
                    );
                    for (field, _) in &variant.params {
                        self.declare(field, NameKind::Field, variant.span, scope, false);
                    }
                }
            }
            Expr::TypeClassDeclaration { name, methods, .. } => {
                self.declare(name, NameKind::TypeClass, span, scope, top_level);
                for method in methods {
                    self.declare(&method.name, NameKind::Function, span, scope, top_level);
                }
            }
            Expr::TheoremDeclaration { name, params, .. }
            | Expr::AxiomDeclaration { name, params, .. } => {
                self.declare(name, NameKind::Theorem, span, scope, top_level);
                self.parameters(params, span);
            }
            Expr::ExtensionDeclaration { methods, .. } => {
                for method in methods {
                    self.method(method, scope);
                }
                return;
            }
            Expr::InstanceDeclaration { methods, .. } => {
                // The class declares what can be called.
                for method in methods {
                    self.method(method, span);
                }
                return;
            }
            Expr::Block { expressions, .. } => {
                for expression in expressions {
                    self.visit(expression, span, false);
                }
                return;
            }
            _ => {}
        }
        expr.for_each_child_mut(&mut |child| {
            let inner = child.span();
            self.visit(child, inner, false);
        });
    }

    fn method(&mut self, method: &mut Expr, scope: Span) {
        let span = method.span();
        let Expr::DefDecl {
            name, params, body, ..
        } = method
        else {
            return;
        };
        if !is_default_name(name) {
            self.declare(name, NameKind::Method, span, scope, false);
            self.parameters(params, span);
        }
        let inner = body.span();
        self.visit(body, inner, false);
    }

    fn parameters(&mut self, params: &[String], function: Span) {
        for param in params {
            self.declare(param, NameKind::Parameter, function, function, false);
        }
    }

    fn pattern(&mut self, pattern: &Pattern, arm: Span) {
        match pattern {
            Pattern::Constructor { args, .. } => {
                args.iter().for_each(|arg| self.pattern(arg, arm));
            }
            Pattern::Variable { name, span } => {
                self.declare(name, NameKind::Variable, *span, arm, false);
            }
            _ => {}
        }
    }

    fn declare(
        &mut self,
        name: &str,
        kind: NameKind,
        declaration: Span,
        scope: Span,
        top_level: bool,
    ) {
        // The parser makes up names for the tuples it takes apart.
        if name.starts_with("__") {
            return;
        }
        if let Some(at) = self.name_token(name, kind, declaration) {
            self.names.push(Name {
                name: name.to_string(),
                kind,
                at,
                declaration,
                scope,
                top_level,
            });
        }
    }

    /// The first token in `declaration` that spells `name`. A function may
    /// have a parameter of its own name, and a field follows its record's.
    fn name_token(&self, name: &str, kind: NameKind, declaration: Span) -> Option<Span> {
        let first = self
            .tokens
            .partition_point(|token| token.span.start < declaration.start);
        let mut tokens = self.tokens[first..]
            .iter()
            .take_while(|token| token.span.end <= declaration.end)
            .peekable();
        if matches!(kind, NameKind::Parameter | NameKind::Field) {
            // Up to the bracket the parameters or fields are in. A lambda
            // may be `x => ...` in braces.
            let opens = |token: &&Token| {
                matches!(
                    token.kind,
                    TokenKind::LParen | TokenKind::LBrace | TokenKind::FatArrow
                )
            };
            let mut rest = tokens.clone();
            if rest
                .find(opens)
                .is_some_and(|token| token.kind != TokenKind::FatArrow)
            {
                tokens = rest;
            }
        }
        tokens
            .find(|token| matches!(&token.kind, TokenKind::Identifier(text) if text == name))
            .map(|token| token.span)
    }
}

#[cfg(test)]
mod tests {
    use klassic_span::SourceFile;

    use super::names_of;

    /// For the name at `|`, the line and column of its declaration.
    fn declared_at(marked: &str) -> Option<(usize, usize)> {
        let offset = marked.find('|').expect("a mark");
        let source = SourceFile::new("test.kl", marked.replacen('|', "", 1));
        let names = names_of(&source).expect("a program without mistakes");
        let word = names.word_at(offset).expect("a name");
        names
            .definition_of(word)
            .map(|name| source.line_col(name.at.start))
    }

    #[test]
    fn a_name_leads_to_its_declaration() {
        for (marked, expected) in [
            ("val x = 1\n|x + 1", (1, 5)),
            ("val |x = 1", (1, 5)),
            ("val x = 1\nval x = 2\n|x", (2, 5)),
            ("val x = 1\ndef f(x: Int) = |x\nx", (2, 7)),
            ("def f(f) = |f(1)", (1, 7)),
            ("def g() = |f()\ndef f() = 1", (2, 5)),
            ("val x = 1\n{ val x = 2; |x }", (2, 7)),
            ("val x = 1\n{ val x = 2; x }\n|x", (1, 5)),
            ("val f = (a, b) => a + |b", (1, 13)),
            ("[1 2].map { n => |n }", (1, 13)),
            ("foreach(i in [1]) println(\"#{|i}\")", (1, 9)),
            ("val (a, b) = (1, 2)\n|b", (1, 9)),
            (
                "Some(1) match { case Some(v) => |v; case None => 0 }",
                (1, 27),
            ),
            (
                "enum T { case Leaf; case Node(l: T) }\n|Node(Leaf)",
                (1, 26),
            ),
            ("record P { x: Int }\nval p = #|P(1)", (1, 8)),
            ("record P { x: Int }\nval p = #P(1)\np.|x", (1, 12)),
            (
                "extension (this: Int) { def up() = this + 1 }\n1.|up()",
                (1, 29),
            ),
            ("def f(p: |P) = 1\nrecord P { x: Int }", (2, 8)),
        ] {
            assert_eq!(declared_at(marked), Some(expected), "{marked}");
        }
        assert_eq!(declared_at("val a = 1\nfoo.|a"), None);
        assert_eq!(declared_at("{ val a = 1; a }\n|a"), None);
    }

    #[test]
    fn visible_names_are_those_in_scope() {
        let source = SourceFile::new("test.kl", "val a = 1\ndef f(b) = b\nval c = 2\n");
        let names = names_of(&source).expect("a program");
        let visible = |offset| -> Vec<&str> {
            names
                .visible_at(offset)
                .map(|name| name.name.as_str())
                .collect()
        };
        assert_eq!(visible(21), ["a", "f", "b"]);
        assert_eq!(visible(33), ["a", "f", "c"]);
    }
}
