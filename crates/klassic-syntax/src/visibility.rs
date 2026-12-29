//! Export groups are lists of declarations in the surrounding module. Keep
//! their visibility separate from the expression tree so bindings and helper
//! functions have the very same order and scope as standalone declarations.

use klassic_span::collections::HashSet;

use crate::{Diagnostic, Expr, Parser, Span, Token, TokenKind};

#[derive(Default)]
pub(super) struct Visibility {
    first: Option<Span>,
    private_at: Vec<Span>,
    exported: HashSet<Span>,
}

impl Visibility {
    pub(super) fn note_private(&mut self, at: Span) {
        self.first.get_or_insert(at);
        self.private_at.push(at);
    }

    pub(super) fn finish(self, items: &mut Vec<Expr>) {
        // A prelude may precede the module. Plain scripts have no header at all.
        let index = match items
            .iter()
            .position(|expr| matches!(expr, Expr::ModuleHeader { .. }))
        {
            Some(index) => index,
            None => {
                let Some(span) = self.first else { return };
                // The formatter accepts individual files of a multi-file module.
                // Compiling one of them alone needs a diagnostic on the modifier.
                items.insert(
                    0,
                    Expr::ModuleHeader {
                        name: Box::default(),
                        private: Default::default(),
                        private_at: Default::default(),
                        hidden: Default::default(),
                        span,
                    },
                );
                0
            }
        };
        let root = items[0].span().merge(items.last().unwrap().span());
        let (header, declarations) = items[index..].split_first_mut().unwrap();
        let Expr::ModuleHeader {
            name: module,
            private,
            private_at,
            hidden,
            ..
        } = header
        else {
            unreachable!()
        };
        *private_at = self.private_at.into();
        for decl in declarations {
            let span = decl.span();
            if self.exported.contains(&span) {
                continue;
            }
            match decl {
                Expr::DefDecl { name, .. }
                | Expr::VarDecl { name, .. }
                | Expr::RecordDeclaration { name, .. }
                | Expr::TypeAlias { name, .. } => private.push(name.clone()),
                Expr::EnumDeclaration { name, variants, .. } => {
                    private.push(name.clone());
                    private.extend(variants.iter().map(|variant| variant.name.clone()));
                }
                Expr::TypeClassDeclaration { name, methods, .. } => {
                    private.push(name.clone());
                    private.extend(methods.iter().map(|method| method.name.clone()));
                }
                Expr::AxiomDeclaration { name, .. } | Expr::TheoremDeclaration { name, .. } => {
                    private.push(name.to_string())
                }
                Expr::ExtensionDeclaration { private_to, .. }
                | Expr::InstanceDeclaration { private_to, .. } => {
                    *private_to = Some(Box::new((module.to_string(), root)));
                }
                _ => continue,
            }
            hidden.push(span);
        }
    }
}

/// `export` remains a name everywhere except in front of a declaration or group.
pub(super) fn is_export(tokens: &[Token], index: usize) -> bool {
    if !matches!(&tokens[index].kind, TokenKind::Identifier(word) if word == "export") {
        return false;
    }
    match tokens.get(index + 1).map(|token| &token.kind) {
        Some(TokenKind::Identifier(word)) => {
            matches!(word.as_str(), "type" | "extern" | "private" | "export")
        }
        Some(
            TokenKind::LBrace
            | TokenKind::Def
            | TokenKind::Val
            | TokenKind::Mutable
            | TokenKind::Record
            | TokenKind::Enum
            | TokenKind::TypeClass
            | TokenKind::Instance
            | TokenKind::Extension
            | TokenKind::At
            | TokenKind::Trust
            | TokenKind::Theorem
            | TokenKind::Axiom,
        ) => true,
        _ => false,
    }
}

impl Parser {
    pub(super) fn parse_statement(
        &mut self,
        into: &mut Vec<Expr>,
        exporting: bool,
    ) -> Result<(), Diagnostic> {
        let modifier = is_export(&self.tokens, self.index);
        if modifier {
            let at = self.bump().span;
            if self.blocks != 1 || exporting {
                return Err(Diagnostic::parse(
                    at,
                    "`export` belongs at the top level of a module",
                ));
            }
            self.visibility.first.get_or_insert(at);
            if matches!(self.peek().kind, TokenKind::LBrace) {
                self.bump();
                into.extend(
                    self.parse_statements_until(|kind| matches!(kind, TokenKind::RBrace), true)?,
                );
                self.bump();
                return Ok(());
            }
        }
        let public = exporting || modifier;
        let at = self.peek().span;
        if self.parse_private()? && public {
            return Err(Diagnostic::parse(
                at,
                "an exported declaration cannot be `private`",
            ));
        }
        if matches!(self.peek().kind, TokenKind::Val | TokenKind::Mutable)
            && self.parts_ahead(self.index + 1)
        {
            let first = into.len();
            self.parse_parts_declaration(into)?;
            if public {
                // The annotation belongs to the whole. Only its named parts
                // are public, never the temporary that holds the whole.
                check_export(&into[first], at)?;
                self.visibility
                    .exported
                    .extend(into[first + 1..].iter().map(Expr::span));
            }
        } else {
            let expr = self.parse_expression()?;
            if public {
                check_export(&expr, at)?;
                self.visibility.exported.insert(expr.span());
            }
            into.append(&mut self.default_values);
            into.push(expr);
        }
        Ok(())
    }
}

/// The top-level API must specify its types. Nested declarations can infer
/// theirs as usual, including the methods of extensions and instances.
fn check_export(expr: &Expr, at: Span) -> Result<(), Diagnostic> {
    match expr {
        Expr::DefDecl { name, details, .. } => {
            for (param, annotation) in details.params.iter().zip(&details.param_annotations) {
                if annotation.is_none() {
                    let which = if param.starts_with("__whole_") {
                        "a destructured parameter".to_owned()
                    } else {
                        format!("parameter `{param}`")
                    };
                    return Err(Diagnostic::parse(
                        at,
                        format!("{which} of exported `{name}` needs an explicit type annotation"),
                    ));
                }
            }
            if details.return_annotation.is_none() {
                return Err(Diagnostic::parse(
                    at,
                    format!("exported function `{name}` needs an explicit return type"),
                ));
            }
        }
        Expr::VarDecl {
            annotation: None, ..
        } => {
            return Err(Diagnostic::parse(
                at,
                "an exported `val` or `mutable` needs an explicit type annotation",
            ));
        }
        Expr::TheoremDeclaration {
            params,
            param_annotations,
            ..
        }
        | Expr::AxiomDeclaration {
            params,
            param_annotations,
            ..
        } => {
            for (param, annotation) in params.iter().zip(param_annotations) {
                if annotation.is_none() {
                    return Err(Diagnostic::parse(
                        at,
                        format!(
                            "parameter `{param}` of an exported proof needs an explicit type annotation"
                        ),
                    ));
                }
            }
        }
        Expr::VarDecl { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::ExtensionDeclaration { .. }
        | Expr::InstanceDeclaration { .. } => {}
        _ => {
            return Err(Diagnostic::parse(
                at,
                "`export` must contain only declarations",
            ));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use crate::names::{NameKind, names_of};
    use crate::{Expr, SourceFile, Span, parse_source, parse_source_at};

    fn source(text: &str) -> SourceFile {
        SourceFile::new("demo.kl", text)
    }

    #[test]
    fn groups_flatten_and_unmarked_declarations_stay_local() {
        let file = source(
            "module demo
             import helper
             def local(x) = x
             export {
               val answer: Int = local(42)
               def get(): Int = { val v = answer; v }
             }
             private mutable state = answer
             export def set(n: Int): Int = n
             private val cache = get()",
        );
        let base = 50;
        let Expr::Block { expressions, .. } = parse_source_at(&file, base).unwrap() else {
            panic!()
        };
        let Expr::ModuleHeader {
            private,
            hidden,
            private_at,
            ..
        } = &expressions[0]
        else {
            panic!()
        };
        assert_eq!(expressions.len(), 8);
        assert!(matches!(&expressions[3], Expr::VarDecl { name, .. } if name == "answer"));
        assert!(matches!(&expressions[4], Expr::DefDecl { name, .. } if name == "get"));
        assert_eq!(private.as_slice(), ["local", "state", "cache"]);
        assert_eq!(hidden.as_slice(), [2, 5, 7].map(|i| expressions[i].span()));
        let modifiers = file
            .text()
            .match_indices("private")
            .map(|(at, word)| Span::new(base + at, base + at + word.len()))
            .collect::<Vec<_>>();
        assert_eq!(private_at.as_slice(), modifiers);
    }

    #[test]
    fn types_and_their_constructors_and_methods_share_visibility() {
        let names = names_of(&source(
            "module demo
             record Point { x: Int }
             type Key = String
             enum Code { case Ok; case Error(value: Int) }
             typeclass Show<'a> where { show: ('a) => String }
             axiom identity(): { true }
             export {
               record Public { y: Int }
               type Id = Int
               enum Result { case Finished }
               typeclass Read<'a> where { read: ('a) => String }
               trust theorem equal(x: Int): { true } = assert(true)
             }",
        ))
        .unwrap();
        assert_eq!(
            names.private,
            [
                "Point", "Key", "Code", "Ok", "Error", "Show", "show", "identity"
            ]
        );
        for word in [
            "Point", "x", "Key", "Code", "Ok", "Error", "value", "Show", "show", "identity",
        ] {
            let declared = names.names.iter().find(|name| name.name == word).unwrap();
            assert!(!names.is_exported(declared), "{word}");
        }
        for word in [
            "Public", "y", "Id", "Result", "Finished", "Read", "read", "equal",
        ] {
            let declared = names.names.iter().find(|name| name.name == word).unwrap();
            assert!(names.is_exported(declared), "{word}");
        }
    }

    #[test]
    fn methods_with_the_same_name_have_their_own_visibility() {
        let file = source(
            "module demo
             extension (this: Int) { def twice() = this + this }
             export extension (this: String) { def twice() = this + this }
             instance Show<Int> where { def show(x) = x }
             export instance Show<String> where { def show(x) = x }",
        );
        let Expr::Block { expressions, span } = parse_source(&file).unwrap() else {
            panic!()
        };
        for (i, decl) in expressions.iter().enumerate().skip(1) {
            let (Expr::ExtensionDeclaration { private_to, .. }
            | Expr::InstanceDeclaration { private_to, .. }) = decl
            else {
                panic!()
            };
            assert_eq!(
                private_to.as_deref(),
                (i % 2 == 1).then_some(&("demo".to_owned(), span))
            );
        }
        let names = names_of(&file).unwrap();
        assert!(names.private.is_empty());
        let methods = names
            .names
            .iter()
            .filter(|name| matches!(name.kind, NameKind::Method | NameKind::InstanceMethod))
            .map(|name| names.is_exported(name))
            .collect::<Vec<_>>();
        assert_eq!(methods, [false, true, false, true]);
    }

    #[test]
    fn generated_helpers_do_not_become_part_of_an_export() {
        let file = source(
            "module demo
             export {
               def add(x: Int = 1): Int = x
               record Item { id: Int = 2 }
               val (first, second): (Int, Int) = (1, 2)
             }
             extern \"c\" def sum(x: Int): Int
             export def sum(x: Int): Int = x",
        );
        let names = names_of(&file).unwrap();
        assert_eq!(names.private[0], "add__default_0");
        assert_eq!(names.private[1], "__record_Item__default_0");
        assert!(names.private[2].starts_with("__whole_"));
        for word in ["add", "Item", "first", "second"] {
            let declared = names.names.iter().find(|name| name.name == word).unwrap();
            assert!(names.is_exported(declared), "{word}");
        }
        let visible = names
            .names
            .iter()
            .filter(|name| name.name == "sum")
            .map(|name| names.is_exported(name))
            .collect::<Vec<_>>();
        assert_eq!(visible, [false, true]);
    }

    #[test]
    fn export_is_contextual_and_a_fragment_marks_its_first_modifier() {
        let script = source("def export(x) = x\nval private = export(42)");
        let names = names_of(&script).unwrap();
        assert!(names.module.is_none() && names.hidden.is_empty());
        assert!(names.word_at(4).is_some());
        let fragment = source("export val x: Int = 1");
        let Expr::Block { expressions, .. } = parse_source(&fragment).unwrap() else {
            panic!()
        };
        assert!(
            matches!(&expressions[0], Expr::ModuleHeader { name, span, .. } if name.is_empty() && *span == Span::new(0, 6))
        );
        assert!(names_of(&fragment).unwrap().word_at(1).is_none());
    }

    #[test]
    fn exported_signatures_are_explicit() {
        for (decl, message) in [
            ("def f(x: Int, y): Int = x", "parameter `y`"),
            ("def f(x = 0): Int = x", "parameter `x`"),
            ("def f((a, b)): Int = a", "destructured parameter"),
            ("def f(x: Int) = x", "return type"),
            ("val x = 42", "type annotation"),
            ("mutable x = 42", "type annotation"),
            ("val (a, b) = (1, 2)", "type annotation"),
        ] {
            for exported in [format!("export {decl}"), format!("export {{ {decl} }}")] {
                let file = source(&format!("module demo\n{exported}"));
                let error = parse_source(&file).unwrap_err();
                assert!(error.message.contains(message), "{exported}: {error:?}");
                assert_eq!(error.span.unwrap().start, file.text().find(decl).unwrap());
            }
            parse_source(&source(&format!("module demo\n{decl}"))).unwrap();
        }
    }

    #[test]
    fn exports_cannot_be_nested_or_contain_expressions() {
        for text in [
            "{ export val x: Int = 42 }",
            "export { export def f(): Int = 42 }",
            "export { private val x = 42 }",
            "export { import math }",
            "export { println(42) }",
            "export { 42 }",
        ] {
            let error = parse_source(&source(&format!("module demo\n{text}"))).unwrap_err();
            assert!(error.message.contains("export"), "{text}: {error:?}");
        }
        assert!(
            parse_source(&source("module demo\nexport {"))
                .unwrap_err()
                .incomplete_input
        );
    }
}
