//! Where a span of the compiled program was written.
//!
//! The compiler works on one text: the prelude, the builtin helpers, then the
//! user's program. The modules it imports are parsed on their own, with their
//! spans moved past the end of that text, so every span names one place.

use klassic_span::{SourceFile, Span};
use klassic_syntax::{Expr, is_default_name};

use crate::debug_info::Place;

#[derive(Clone, Debug)]
pub(crate) struct UserSourceView {
    pub(crate) source: SourceFile,
    pub(crate) prelude_byte_offset: usize,
    /// Imported modules and the offset their spans start at, ascending.
    modules: Vec<(usize, SourceFile)>,
    /// Every `def` of the user's program and its modules, by where it starts.
    functions: Vec<Function>,
}

#[derive(Clone, Debug)]
struct Function {
    span: Span,
    name: String,
    /// The furthest end of this function and those before it.
    reach: usize,
}

impl UserSourceView {
    pub(crate) fn new(source: SourceFile, prelude_byte_offset: usize) -> Self {
        Self {
            source,
            prelude_byte_offset,
            modules: Vec::new(),
            functions: Vec::new(),
        }
    }

    /// Add an imported module, and return the offset to parse it at.
    pub(crate) fn add_module(&mut self, source: SourceFile) -> usize {
        let base = self.end();
        self.modules.push((base, source));
        base
    }

    pub(crate) fn module_bases(&self) -> impl Iterator<Item = (&str, usize)> {
        self.modules.iter().map(|(base, file)| {
            let name = file.name();
            let path = name
                .strip_prefix("<stdlib ")
                .and_then(|s| s.strip_suffix('>'))
                .unwrap_or(name);
            (path, *base)
        })
    }

    /// Module-relative locations for expressions outside named functions.
    /// An imported binary supplies only the coordinate map here.
    pub(crate) fn module_space(&self, name: &str) -> Option<(usize, &str)> {
        self.modules
            .iter()
            .find(|(_, file)| file.name() == name)
            .map(|(base, file)| (*base, file.text()))
    }

    /// The first position behind the program and its modules. What the
    /// compiler makes up has its place from here on: types are looked up by
    /// place, so nothing may share one with written code.
    pub(crate) fn end(&self) -> usize {
        match self.modules.last() {
            Some((base, last)) => base + last.text().len() + 1,
            None => self.prelude_byte_offset + self.source.text().len() + 1,
        }
    }

    /// `file:line:column` of a position in the user's program or a module;
    /// `None` for one in the prelude.
    pub(crate) fn locate(&self, span: Span) -> Option<String> {
        let (source, start) = self.origin(span.start)?;
        let (line, column) = source.line_col(start);
        Some(format!("{}:{line}:{column}", source.name()))
    }

    /// The line `span` is in, marked; `None` for one in the prelude.
    pub(crate) fn excerpt(&self, span: Span) -> Option<String> {
        let (source, start) = self.origin(span.start)?;
        source.excerpt(Span::new(
            start,
            start + (span.end.saturating_sub(span.start)),
        ))
    }

    /// The file a position is in and the offset there; `None` for one in the
    /// prelude or in made-up code.
    pub(crate) fn origin(&self, position: usize) -> Option<(&SourceFile, usize)> {
        let after = self.modules.partition_point(|(base, _)| *base <= position);
        let (base, source) = match after.checked_sub(1) {
            Some(index) => {
                let (base, source) = &self.modules[index];
                (*base, source)
            }
            None => (self.prelude_byte_offset, &self.source),
        };
        let offset = position.checked_sub(base)?;
        (offset <= source.text().len()).then_some((source, offset))
    }

    /// Record where the functions of the program or a module were written,
    /// before they are renamed or moved.
    pub(crate) fn note_functions(&mut self, expr: &Expr) {
        fn visit(expr: &Expr, first: usize, out: &mut Vec<Function>) {
            if let Expr::CompiledBinding { header, .. } = expr {
                out.extend(header.inputs.functions.iter().map(|(span, name)| Function {
                    span: *span,
                    name: name.clone(),
                    reach: 0,
                }));
            }
            if let Expr::DefDecl { name, span, .. } = expr
                && span.start >= first
                && !is_default_name(name)
            {
                out.push(Function {
                    span: *span,
                    name: name.clone(),
                    reach: 0,
                });
            }
            expr.for_each_child(&mut |child| visit(child, first, out));
        }
        visit(expr, self.prelude_byte_offset, &mut self.functions);
        self.functions.sort_by_key(|function| function.span.start);
        let mut reach = 0;
        for function in &mut self.functions {
            reach = reach.max(function.span.end);
            function.reach = reach;
        }
    }

    /// The innermost function `span` is written in.
    pub(crate) fn function_at(&self, span: Span) -> Option<&str> {
        self.definition_at(span).map(|(_, name)| name)
    }

    /// The same with the place of the whole definition.
    pub(crate) fn definition_at(&self, span: Span) -> Option<(Span, &str)> {
        let after = self
            .functions
            .partition_point(|function| function.span.start <= span.start);
        self.functions[..after]
            .iter()
            .rev()
            .take_while(|function| span.start < function.reach)
            .filter(|function| span.start < function.span.end)
            .min_by_key(|function| function.span.end - function.span.start)
            .map(|function| (function.span, function.name.as_str()))
    }

    /// The start of `span`; `None` for one in the prelude.
    pub(crate) fn place(&self, span: Span) -> Option<Place> {
        let (source, start) = self.origin(span.start)?;
        let (line, column) = source.line_col(start);
        Some(Place {
            file: source.name().to_owned(),
            line,
            column,
        })
    }
}
