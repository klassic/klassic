//! Offline declaration lookup. Only parse the requested module; never
//! execute its initializers or require a working native toolchain.
use klassic_runtime::STDLIB_MODULES;
use klassic_span::SourceFile;
use klassic_syntax::{Expr, parse_source};
use std::path::Path;

pub fn show(name: Option<&str>) -> Result<(), String> {
    let Some(name) = name else {
        let mut names = STDLIB_MODULES.iter().map(|m| m.path).collect::<Vec<_>>();
        names.sort_unstable();
        println!("{}", names.join("\n"));
        return Ok(());
    };
    let source = if let Some(module) = STDLIB_MODULES.iter().find(|m| m.path == name) {
        SourceFile::new(module.diagnostic_name, module.source)
    } else {
        if name.starts_with("std.")
            || !name.split('.').all(|word| {
                !word.is_empty() && word.chars().all(|c| c.is_alphanumeric() || c == '_')
            })
        {
            return Err(format!("unknown module {name}"));
        }
        let roots = if Path::new("klassic.toml").is_file() {
            crate::project::Project::load(Path::new("."))?.roots
        } else {
            vec![".".into()]
        };
        let file = crate::project::module_file(&roots, name)?
            .ok_or_else(|| format!("unknown module {name}"))?;
        let text =
            std::fs::read_to_string(&file).map_err(|e| format!("{}: {e}", file.display()))?;
        SourceFile::new(file.display().to_string(), crate::strip_shebang(text))
    };
    let ast = parse_source(&source).map_err(|e| e.render(&source))?;
    let declarations = match &ast {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        expr => std::slice::from_ref(expr),
    };
    for decl in declarations {
        print_declaration(decl, source.text(), "");
    }
    Ok(())
}

fn print_declaration(expr: &Expr, text: &str, indent: &str) {
    let span = expr.span();
    let item = &text[span.start..span.end];
    match expr {
        Expr::DefDecl { body, .. } | Expr::VarDecl { value: body, .. } => {
            // The final '=' before the body separates the signature
            // from its definition, even with function-typed parameters.
            let header = &text[span.start..body.span().start];
            let signature = header.rsplit_once('=').map_or(header, |(left, _)| left);
            println!("{indent}{}", signature.trim());
        }
        Expr::ExtensionDeclaration { methods, .. } | Expr::InstanceDeclaration { methods, .. } => {
            let header = item.split_once('{').map_or(item, |(left, _)| left);
            println!("{} {{", header.trim());
            for method in methods {
                print_declaration(method, text, "  ");
            }
            println!("}}");
        }
        Expr::ModuleHeader { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. } => println!("{item}"),
        _ => {}
    }
}
