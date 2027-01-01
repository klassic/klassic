//! Import suggestions must follow the same declarations as an actual import.
//! Cache just the names and receivers, not the syntax trees of the library.

use super::{Expr, HashMap, HashSet};
use klassic_runtime::{EmbeddedModule, STDLIB_MODULES};
use klassic_span::SourceFile;
use std::sync::{LazyLock, OnceLock};

#[derive(Default)]
pub(super) struct Exports {
    pub types: HashSet<String>,
    pub functions: Vec<String>,
    pub constructors: HashSet<String>,
    pub methods: HashMap<String, Vec<(String, Vec<String>)>>,
}

pub(super) fn of(module: &EmbeddedModule) -> &'static Exports {
    static LIBRARY: LazyLock<HashMap<&'static str, OnceLock<Exports>>> = LazyLock::new(|| {
        STDLIB_MODULES
            .iter()
            .map(|module| (module.path, OnceLock::new()))
            .collect()
    });
    LIBRARY[module.path].get_or_init(|| collect(module))
}

/// The ordinary free functions to show when an imported module's name is
/// known but the caller guessed the wrong function.
pub fn stdlib_function_names(path: &str) -> &'static [String] {
    STDLIB_MODULES
        .iter()
        .find(|module| module.path == path)
        .map_or(&[], |module| of(module).functions.as_slice())
}

fn collect(module: &EmbeddedModule) -> Exports {
    let mut result = Exports::default();
    let file = SourceFile::new(module.diagnostic_name, module.source);
    let Ok(Expr::Block { expressions, .. }) = klassic_syntax::parse_source(&file) else {
        return result;
    };
    let Some(Expr::ModuleHeader { hidden, .. }) = expressions.first() else {
        return result;
    };
    let hidden: HashSet<_> = hidden.iter().copied().collect();
    for item in expressions {
        if hidden.contains(&item.span()) {
            continue;
        }
        match item {
            Expr::DefDecl { name, body, .. } => {
                // Both default arguments and extern declarations generate
                // DefDecl nodes. Keep the list about the source-level defs.
                let foreign = matches!(&*body, Expr::Call { callee, .. }
                    if matches!(&**callee, Expr::Identifier { name, .. } if name == "__extern"));
                if !foreign && !klassic_syntax::is_default_name(&name) {
                    result.functions.push(name);
                }
            }
            Expr::TypeAlias { name, .. }
            | Expr::RecordDeclaration { name, .. }
            | Expr::TypeClassDeclaration { name, .. } => {
                result.types.insert(name);
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                result.types.insert(name);
                result
                    .constructors
                    .extend(variants.into_iter().map(|variant| variant.name));
            }
            Expr::ExtensionDeclaration {
                receiver_type,
                type_params,
                methods,
                ..
            } => {
                for method in methods {
                    if let Expr::DefDecl { name, .. } = method {
                        result
                            .methods
                            .entry(name)
                            .or_default()
                            .push((receiver_type.text.clone(), type_params.to_vec()));
                    }
                }
            }
            _ => {}
        }
    }
    result.functions.dedup();
    result
}
