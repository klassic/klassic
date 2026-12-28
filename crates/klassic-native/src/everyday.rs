//! The everyday modules of the standard library, whose names need no import.
//!
//! What a program declares or imports itself comes first: only a name that
//! nothing else explains is taken from these modules. So the program is
//! compiled as it stands, and only if that fails for such names once more with
//! the imports, as if they had been written. A program that imports what it
//! uses pays nothing for this, and a new function in one of the modules does
//! not change what an existing program means.

use std::sync::OnceLock;

use klassic_span::collections::HashSet;
use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use crate::{NativeCompileError, ParsedModule, ProgramTexts, module_member_names, parse_source};

pub use klassic_types::EVERYDAY_MODULES;

/// An import that a file does not have but needs.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct TakenModule {
    /// The module of the user that needs it, or `None` for the program.
    pub(crate) importer: Option<String>,
    pub(crate) module: &'static str,
    /// The functions it needs. Extension methods come with every import.
    names: Vec<String>,
}

/// Whether the file has an import of the module. Then it says itself what it
/// wants from there.
fn imports(text: &str, module: &str) -> bool {
    text.lines().any(|line| {
        line.trim_start()
            .strip_prefix("import ")
            .and_then(|rest| rest.trim_start().strip_prefix(module))
            .is_some_and(|rest| !rest.starts_with(|c: char| c.is_alphanumeric() || c == '_'))
    })
}

/// Add what `error` misses from the everyday modules to `taken`, and say
/// whether there was something new.
pub(crate) fn take_missing(
    error: &NativeCompileError,
    program: ProgramTexts<'_>,
    taken: &mut Vec<TakenModule>,
) -> bool {
    let mut is_new = false;
    for diagnostic in std::iter::once(&error.diagnostic).chain(&error.diagnostic.further) {
        let Some((module, name)) = missing(diagnostic) else {
            continue;
        };
        let Some((file, _)) = diagnostic
            .span
            .and_then(|span| error.user_view.origin(span.start))
        else {
            continue;
        };
        let importer = program.modules.iter().find(|own| own.path == file.name());
        let text = match importer {
            Some(own) => own.source.as_str(),
            None if file.name() == program.name => program.user,
            None => continue,
        };
        let importer = importer.map(|own| own.path.clone());
        let known = taken
            .iter_mut()
            .find(|known| known.importer == importer && known.module == module);
        if known.is_none() && imports(text, module) {
            continue;
        }
        match known {
            Some(known) => {
                if let Some(name) = name
                    && !known.names.contains(&name)
                {
                    known.names.push(name);
                    is_new = true;
                }
            }
            None => {
                taken.push(TakenModule {
                    importer,
                    module,
                    names: name.into_iter().collect(),
                });
                is_new = true;
            }
        }
    }
    is_new
}

/// The everyday module that a message names, and the function if it is not a
/// method that is missing.
fn missing(diagnostic: &Diagnostic) -> Option<(&'static str, Option<String>)> {
    let (what, rest) = diagnostic.message.split_once(" -- `import ")?;
    let (module, _) = rest.split_once("` brings one")?;
    let module = EVERYDAY_MODULES.iter().find(|known| **known == module)?;
    let name = what
        .strip_prefix("undefined variable `")
        .and_then(|rest| rest.split_once('`'))
        .map(|(name, _)| name.to_owned());
    Some((module, name))
}

/// Say what the modules that a file imports have, at names that mean nothing
/// and are not like any other: the names in a module are easy to guess wrong.
/// And say why a method clashes with one of a module that nobody imported.
pub(crate) fn explain(
    error: &mut NativeCompileError,
    program: ProgramTexts<'_>,
    taken: &[TakenModule],
) {
    /// More than this is no help in a message.
    const MOST_NAMES: usize = 12;
    let NativeCompileError {
        diagnostic,
        user_view,
        ..
    } = error;
    let mut shown = false;
    let further = std::mem::take(&mut diagnostic.further);
    let mut all = vec![std::mem::replace(
        diagnostic,
        Diagnostic::compile(Span::new(0, 0), ""),
    )];
    all.extend(further);
    for diagnostic in &mut all {
        if let Some((_, module)) = diagnostic.message.split_once(" already, from the module `")
            && let Some(module) = module.strip_suffix('`')
            && taken.iter().any(|taken| taken.module == module)
        {
            diagnostic.message += "; the program uses other names of it, which need no import";
        }
        let is_bare = diagnostic
            .message
            .strip_prefix("undefined variable `")
            .and_then(|rest| rest.strip_suffix('`'))
            .is_some_and(|name| !name.contains('`'));
        let file = diagnostic
            .span
            .and_then(|span| user_view.origin(span.start));
        let Some((file, _)) =
            file.filter(|(file, _)| is_bare && !shown && file.name() == program.name)
        else {
            continue;
        };
        let modules = klassic_runtime::STDLIB_MODULES.iter().filter(|module| {
            !EVERYDAY_MODULES.contains(&module.path) && imports(file.text(), module.path)
        });
        for module in modules {
            let mut names: Vec<&str> = module
                .source
                .lines()
                .filter_map(|line| line.strip_prefix("def "))
                .filter_map(|rest| rest.split(['(', '<', ':', ' ']).next())
                .collect();
            names.dedup();
            diagnostic.message += &if names.len() > MOST_NAMES || names.is_empty() {
                format!(
                    "; `klassic doc --brief {}` lists what is there",
                    module.path
                )
            } else {
                format!("; `{}` has `{}`", module.path, names.join("`, `"))
            };
        }
        shown = true;
    }
    let mut all = all.into_iter();
    if let Some(first) = all.next() {
        *diagnostic = first;
        diagnostic.further = all.collect();
    }
}

/// All that a program could take, for a look at one that is being written.
pub(crate) fn take_all(program: ProgramTexts<'_>) -> Vec<TakenModule> {
    static BUILTINS: OnceLock<HashSet<String>> = OnceLock::new();
    let builtins = BUILTINS.get_or_init(klassic_types::builtin_names);
    let modules = EVERYDAY_MODULES.iter();
    modules
        .filter(|module| !imports(program.user, module))
        .filter_map(|module| {
            let source = crate::stdlib_module_source(module)?;
            let file = klassic_span::SourceFile::new(*module, source);
            let parsed = parse_source(&file).ok()?;
            let mut names = module_member_names(module, &parsed);
            names.retain(|name| program.user.contains(name.as_str()) && !builtins.contains(name));
            Some(TakenModule {
                importer: None,
                module,
                names,
            })
        })
        .collect()
}

/// Put the imports into the program and its modules.
pub(crate) fn import_taken(
    program: &mut Expr,
    modules: &mut [ParsedModule],
    taken: &[TakenModule],
    program_offset: usize,
) {
    for taken in taken {
        let (file, base) = match &taken.importer {
            None => (&mut *program, program_offset),
            Some(path) => {
                let importer = modules.iter_mut().find(|module| module.path == *path);
                let Some(ParsedModule {
                    base,
                    parsed: Ok(parsed),
                    ..
                }) = importer
                else {
                    continue;
                };
                (parsed, *base)
            }
        };
        let Expr::Block { expressions, .. } = file else {
            continue;
        };
        let header = |expr: &Expr| matches!(expr, Expr::ModuleHeader { .. });
        let at = expressions.iter().position(header).map_or(0, |at| at + 1);
        expressions.insert(
            at,
            Expr::Import {
                path: taken.module.to_owned().into(),
                alias: None,
                members: Some(taken.names.clone().into()),
                excludes: Vec::new().into(),
                span: Span::new(base, base),
            },
        );
    }
}
