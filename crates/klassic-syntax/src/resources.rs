//! Resource bindings expand into existing block and cleanup expressions.
//! Keep the body in the original function and loop for non-local exits.

use super::{Diagnostic, Expr, Parser, TokenKind};

impl Parser {
    fn after_newlines(&self, mut index: usize) -> usize {
        while matches!(self.tokens[index].kind, TokenKind::Newline) {
            index += 1;
        }
        index
    }

    /// Across a line break or after a bare `return`, require a block so
    /// that a call to a function named `finally` remains a call.
    pub(super) fn finally_block(&self, index: usize) -> bool {
        matches!(&self.tokens[index].kind, TokenKind::Identifier(word) if word == "finally")
            && matches!(
                self.tokens[self.after_newlines(index + 1)].kind,
                TokenKind::LBrace
            )
    }

    pub(super) fn take_cleanup_suffix(&mut self) -> Option<klassic_span::Span> {
        let next = self.after_newlines(self.index);
        if self.finally_block(next) {
            self.index = next;
        } else if !matches!(self.peek().kind, TokenKind::Cleanup) {
            // A suffix can also be a single expression. Keep an identifier
            // in a collection such as [x finally] available as a value.
            if !matches!(&self.peek().kind, TokenKind::Identifier(word) if word == "finally")
                || self.element_signs.contains(&self.index)
                || matches!(
                    self.tokens[self.index + 1].kind,
                    TokenKind::Eof
                        | TokenKind::RBracket
                        | TokenKind::RBrace
                        | TokenKind::RParen
                        | TokenKind::Comma
                        | TokenKind::Semicolon
                )
            {
                return None;
            }
        }
        Some(self.bump().span)
    }

    pub(super) fn using_ahead(&self) -> bool {
        let open = self.index + 1;
        if !matches!(self.tokens[open].kind, TokenKind::LParen) {
            return false;
        }
        // Ordinary calls named using, including trailing lambdas, still parse.
        if matches!(
            self.tokens[self.after_newlines(open + 1)].kind,
            TokenKind::Val | TokenKind::Mutable
        ) {
            return true;
        }
        self.closing_paren(open).is_some_and(|close| {
            let body = self.after_newlines(close + 1);
            matches!(self.tokens[body].kind, TokenKind::LBrace) && !self.brace_lambda_at(body)
        })
    }

    pub(super) fn parse_using(&mut self) -> Result<Expr, Diagnostic> {
        let at = self.bump().span;
        self.expect_lparen()?;
        self.consume_separators();
        let binding = match self.peek().kind {
            TokenKind::Val => self.parse_variable_declaration(false)?,
            TokenKind::Mutable => {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "a `using` binding must be immutable. Write `val` instead of `mutable`",
                ));
            }
            TokenKind::RParen => {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected a resource in `using (...)`",
                ));
            }
            _ => {
                // Capture even an identifier, since it may be reassigned inside
                // the body. The synthetic name cannot be written in source.
                let value = self.parse_expression()?;
                Expr::VarDecl {
                    name: format!("$using{}", at.start),
                    mutable: false,
                    annotation: None,
                    span: value.span(),
                    value: Box::new(value),
                }
            }
        };
        self.consume_separators();
        self.expect_rparen()?;
        self.consume_separators();
        if !matches!(self.peek().kind, TokenKind::LBrace) {
            let error = Diagnostic::parse(self.peek().span, "expected a block after `using (...)`");
            return Err(if matches!(self.peek().kind, TokenKind::Eof) {
                error.with_incomplete_input()
            } else {
                error
            });
        }
        let body = self.parse_primary()?;
        let span = at.merge(body.span());
        let Expr::VarDecl { name, .. } = &binding else {
            unreachable!()
        };
        // The implicit call has no spelling of its own. Point method lookup
        // errors at the using keyword, not at a token in the user's body.
        let close = Expr::Call {
            callee: Box::new(Expr::FieldAccess {
                target: Box::new(Expr::Identifier {
                    name: name.clone(),
                    span: at,
                }),
                field: "close".to_owned(),
                span: at,
            }),
            arguments: Vec::new(),
            span: at,
        };
        let guarded = Expr::Cleanup {
            body: Box::new(body),
            cleanup: Box::new(close),
            using: true,
            span,
        };
        Ok(Expr::Block {
            expressions: vec![binding, guarded],
            span,
        })
    }
}

#[cfg(test)]
mod tests {
    use crate::{Expr, SourceFile, format::format_source, parse_source};

    #[test]
    fn finally_keeps_the_cleanup_tree_and_source_span() {
        for suffix in [
            " cleanup close()",
            " finally close()",
            "\nfinally { close() }",
        ] {
            let text = format!("{{ work() }}{suffix}");
            let source = SourceFile::new("test.kl", text.as_str());
            let expr = parse_source(&source).unwrap();
            assert!(matches!(expr, Expr::Cleanup { using: false, .. }));
            assert_eq!(expr.span(), klassic_span::Span::new(0, text.len()));
        }
    }

    #[test]
    fn long_suffix_chains_reach_the_parser_link_limit() {
        for keyword in ["finally", "cleanup"] {
            let text = format!(
                "1{}",
                format!(" {keyword} {{}}").repeat(crate::MAX_LINKS + 1)
            );
            let err = parse_source(&SourceFile::new("test.kl", text)).unwrap_err();
            assert!(err.message.contains("steps"), "{err:?}");
        }
    }

    #[test]
    fn using_names_are_contextual_and_formatting_preserves_them() {
        let source = SourceFile::new(
            "test.kl",
            "def using(x: Int) = x\nval finally = using(3)\n[1 finally]\nusing (val f = open()) { f.read() }\nfinally { done() }",
        );
        let formatted = format_source(&source).unwrap();
        let Expr::Block { expressions, .. } =
            parse_source(&SourceFile::new("test.kl", formatted)).unwrap()
        else {
            panic!("expected a program")
        };
        assert!(
            matches!(&expressions[1], Expr::VarDecl { value, .. } if matches!(**value, Expr::Call { .. }))
        );
        assert!(
            matches!(&expressions[2], Expr::ListLiteral { elements, .. } if elements.len() == 2)
        );
        let Expr::Cleanup { body, .. } = &expressions[3] else {
            panic!("expected finally")
        };
        let Expr::Block { expressions, .. } = body.as_ref() else {
            panic!("expected a resource scope")
        };
        assert!(matches!(
            &expressions[..],
            [Expr::VarDecl { .. }, Expr::Cleanup { using: true, .. }]
        ));
    }
}
