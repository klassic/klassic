//! What an editor asks the compiler: the mistakes in a program, and the types
//! in it. Positions are offsets in the text the editor has.

use klassic_span::{Diagnostic, Severity, Span};
use klassic_types::{ProgramNotes, Receiver, TypeNote, arrange_calls_up_to_error, program_notes};

use crate::{
    Clashes, NativeCompileError, NativeCompilerConfig, NativeTarget, ProgramTexts, TakenModule,
    UserModuleSource, arguments, bundle, compile_internal, everyday, resolve_names,
};

/// An error or a warning.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Problem {
    /// The imported module it is in, or `None` for the program itself.
    pub module: Option<String>,
    pub span: Span,
    pub severity: Severity,
    pub message: String,
}

/// Everything a build of the program would complain about.
pub fn find_problems(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Vec<Problem> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    let mut found = Vec::new();
    if let Err(error) = compile_internal(program, config, &mut found, None) {
        found.push(error);
    }
    found.iter().flat_map(problems_of).collect()
}

fn problems_of(error: &NativeCompileError) -> impl Iterator<Item = Problem> {
    std::iter::once(&error.diagnostic)
        .chain(&error.diagnostic.further)
        .map(|diagnostic| problem(error, diagnostic))
}

fn problem(error: &NativeCompileError, diagnostic: &Diagnostic) -> Problem {
    let place = diagnostic.span.and_then(|span| {
        let (file, start) = error.user_view.origin(span.start)?;
        let end = (start + (span.end - span.start)).min(file.text().len());
        let own = file.name() == error.user_view.source.name();
        Some((
            (!own).then(|| file.name().to_string()),
            Span::new(start, end),
        ))
    });
    let (module, span) = place.unwrap_or((None, Span::new(0, 0)));
    Problem {
        module,
        span,
        severity: diagnostic.severity,
        message: diagnostic.message.clone(),
    }
}

/// The types of the names in `user_text`, and the members that fit in place
/// of the field that ends at `members_at`. Empty if it has a syntax error.
pub fn notes_for(
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    members_at: Option<usize>,
) -> ProgramNotes {
    let program = ProgramTexts {
        session: Default::default(),
        name: "",
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    notes_with(program, &[], members_at)
}

/// The same with the names of the everyday modules, which need no import.
pub fn notes_in_editor(
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    members_at: Option<usize>,
) -> ProgramNotes {
    let program = ProgramTexts {
        session: Default::default(),
        name: "",
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    notes_with(program, &everyday::take_all(program), members_at)
}

fn notes_with(
    program: ProgramTexts<'_>,
    taken: &[TakenModule],
    members_at: Option<usize>,
) -> ProgramNotes {
    let user_modules = program.modules;
    let target = NativeTarget::host().unwrap_or(NativeTarget::LinuxX86_64);
    let (source, mut view) = bundle(program, taken, target, None);
    let offset = view.prelude_byte_offset;
    let Ok(expr) = resolve_names(
        &source,
        &mut view,
        user_modules,
        (taken, &mut None, Default::default()),
        target,
        Clashes::Ignored,
        &mut Vec::new(),
    ) else {
        return ProgramNotes::default();
    };
    // A program that is being written has mistakes; what is in front of them
    // is of use.
    let mut expr = match arguments::arrange_arguments(expr.clone()) {
        Ok(arranged) => arranged,
        Err(_) => expr,
    };
    let _ = arrange_calls_up_to_error(&mut expr);
    let notes = program_notes(&expr, members_at.map(|at| at + offset));
    ProgramNotes {
        types: notes
            .types
            .into_iter()
            .filter(|note| note.span.start >= offset && note.span.end <= source.text().len())
            .map(|note| TypeNote {
                span: Span::new(note.span.start - offset, note.span.end - offset),
                ty: note.ty,
            })
            .collect(),
        members: notes.members,
        receivers: notes
            .receivers
            .into_iter()
            .filter(|receiver| receiver.end > offset && receiver.end <= source.text().len())
            .map(|receiver| Receiver {
                end: receiver.end - offset,
                ty: receiver.ty,
            })
            .collect(),
    }
}
