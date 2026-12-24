//! What the generator notes down for `debug_info.rs` while it writes code:
//! where each function is and which expression an instruction belongs to.

use klassic_span::collections::HashMap;

use klassic_span::Span;

use super::Emitter;
use crate::debug_info::{DebugInfo, Frame, Function, Place};
use crate::machine::Machine;

/// A function or a routine of the runtime, whose code ends where the next one
/// begins.
struct Noted {
    name: String,
    span: Option<Span>,
    start: usize,
    frame: Frame,
}

#[derive(Default)]
pub(super) struct DebugNotes {
    functions: Vec<Noted>,
    /// The expression that the code from an address on belongs to.
    lines: Vec<(usize, Option<Span>)>,
}

impl<M: Machine> Emitter<M> {
    /// The code from here on belongs to the function `name`, written at
    /// `span`.
    pub(super) fn debug_function(&mut self, name: String, span: Option<Span>, frame: Frame) {
        let start = self.asm.code_end();
        self.debug.functions.push(Noted {
            name,
            span,
            start,
            frame,
        });
        self.debug_line(span);
    }

    /// The code from here on is the routine `name` of the runtime.
    pub(super) fn debug_routine(&mut self, name: &str) {
        self.debug_function(format!("klassic.{name}"), None, Frame::Unknown);
    }

    /// Say how the function begun last finds its caller, once that is known.
    pub(super) fn debug_frame(&mut self, frame: Frame) {
        let function = self.debug.functions.last_mut();
        function.expect("a function was begun").frame = frame;
    }

    /// The code from here on was written at `span`.
    pub(super) fn debug_line(&mut self, span: Option<Span>) {
        let at = self.asm.code_end();
        // Nothing was written since, or it was taken back.
        while self.debug.lines.last().is_some_and(|(from, _)| *from >= at) {
            self.debug.lines.pop();
        }
        if self
            .debug
            .lines
            .last()
            .is_none_or(|(_, last)| *last != span)
        {
            self.debug.lines.push((at, span));
        }
    }

    /// The name and the definition of the function around `span`.
    pub(super) fn debug_name(&self, span: Span, internal: &str) -> (String, Option<Span>) {
        let view = self.source.user_view.as_ref();
        match view.and_then(|view| view.definition_at(span)) {
            Some((definition, name)) => (name.to_owned(), Some(definition)),
            None => (internal.to_owned(), None),
        }
    }

    pub(super) fn take_debug_info(&mut self) -> DebugInfo {
        let notes = std::mem::take(&mut self.debug);
        let mut places: HashMap<(usize, usize), Option<Place>> = HashMap::default();
        let mut place = |span: Option<Span>| {
            let span = span?;
            let view = self.source.user_view.as_ref()?;
            let locate = || view.place(span);
            places
                .entry((span.start, span.end))
                .or_insert_with(locate)
                .clone()
        };
        let mut lines: Vec<(usize, Option<Place>)> = Vec::new();
        for (at, span) in notes.lines {
            let place = place(span);
            if lines.last().is_none_or(|(_, last)| *last != place) {
                lines.push((at, place));
            }
        }
        let ends: Vec<usize> = notes.functions.iter().skip(1).map(|it| it.start).collect();
        let functions = notes.functions.into_iter().enumerate();
        let functions = functions.map(|(index, noted)| Function {
            place: place(noted.span),
            name: noted.name,
            start: noted.start,
            // The last one goes on to the end of the code.
            end: ends.get(index).copied().unwrap_or(usize::MAX),
            frame: noted.frame,
        });
        DebugInfo {
            functions: functions.collect(),
            lines,
        }
    }
}
