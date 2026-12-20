//! Compare module declarations in two project trees. No user initializer
//! runs, and each module has its own thread-local type environment.
use crate::project::{Project, discover};
use klassic_span::SourceFile;
use klassic_syntax::{Expr, TypeAnnotation, TypeClassConstraint, parse_source};
use semver::Version;
use std::{collections::BTreeMap, fs, path::Path};
use toml_edit::DocumentMut;

type Surface = BTreeMap<String, String>;

fn annotation(t: &TypeAnnotation) -> String {
    t.text.split_whitespace().collect()
}

fn constraints(items: &[TypeClassConstraint]) -> String {
    let mut bounds = items
        .iter()
        .map(|c| {
            format!(
                "{}<{}>",
                c.class_name,
                c.arguments
                    .iter()
                    .map(annotation)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        })
        .collect::<Vec<_>>();
    bounds.sort();
    if bounds.is_empty() {
        String::new()
    } else {
        format!(" where {}", bounds.join(", "))
    }
}

fn insert(api: &mut Surface, name: String, signature: String) -> Result<(), String> {
    if api.insert(name.clone(), signature).is_some() {
        return Err(format!("duplicate API key {name}"));
    }
    Ok(())
}

fn module_api(
    source: &SourceFile,
    roots: &[std::path::PathBuf],
    expected: &str,
) -> Result<Surface, String> {
    let tree = parse_source(source).map_err(|e| e.render(source))?;
    let declarations = match &tree {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        expr => std::slice::from_ref(expr),
    };
    let Some(Expr::ModuleHeader { name: module, .. }) = declarations.first() else {
        if expected == "main" {
            return Ok(Surface::new());
        }
        return Err("expected a module header".into());
    };
    if module != expected {
        return Err(format!("module {module} does not match path {expected}"));
    }
    let evaluator = crate::prepare_evaluator(Default::default())
        .map_err(|_| "cannot initialize standard library")?;
    let mut imports = vec![];
    crate::collect_user_modules(roots, source.text(), &mut vec![], &mut imports)?;
    for import in imports {
        evaluator
            .check_text(&import.module.path, &import.module.source)
            .map_err(|e| e.to_string())?;
    }
    evaluator
        .check_text(module, source.text())
        .map_err(|e| e.to_string())?;
    let bindings = klassic_types::module_binding_types(module);
    let ty = |name: &str| {
        bindings
            .get(name)
            .ok_or_else(|| format!("no inferred type for {module}.{name}"))
    };
    let mut api = Surface::new();
    for expr in declarations {
        let (name, signature) = match expr {
            Expr::DefDecl {
                name,
                constraints: bounds,
                ..
            } => (name, format!("def {}{}", ty(name)?, constraints(bounds))),
            Expr::VarDecl { name, mutable, .. } => (
                name,
                format!("{} {}", if *mutable { "mutable" } else { "val" }, ty(name)?),
            ),
            Expr::RecordDeclaration {
                name,
                type_params,
                fields,
                ..
            } => {
                let fields = fields
                    .iter()
                    .map(|f| {
                        format!(
                            "{}: {}",
                            f.name,
                            f.annotation
                                .as_ref()
                                .map(annotation)
                                .unwrap_or_else(|| "*".into())
                        )
                    })
                    .collect::<Vec<_>>();
                (
                    name,
                    format!(
                        "record {} {{ {} }}",
                        type_params.join(", "),
                        fields.join(", ")
                    ),
                )
            }
            Expr::EnumDeclaration {
                name,
                type_params,
                variants,
                ..
            } => {
                let cases = variants
                    .iter()
                    .map(|v| {
                        let fields = v
                            .params
                            .iter()
                            .map(|(key, t)| format!("{key}: {}", annotation(t)))
                            .collect::<Vec<_>>();
                        format!("{}({})", v.name, fields.join(", "))
                    })
                    .collect::<Vec<_>>();
                (
                    name,
                    format!(
                        "enum {} {{ {} }}",
                        type_params.join(", "),
                        cases.join(" | ")
                    ),
                )
            }
            Expr::TypeClassDeclaration {
                name,
                type_params,
                methods,
                ..
            } => {
                let mut methods = methods
                    .iter()
                    .map(|m| format!("{}: {}", m.name, annotation(&m.annotation)))
                    .collect::<Vec<_>>();
                methods.sort();
                (
                    name,
                    format!(
                        "class {} {{ {} }}",
                        type_params.join(", "),
                        methods.join(", ")
                    ),
                )
            }
            Expr::ExtensionDeclaration {
                receiver_type,
                methods,
                ..
            } => {
                let receiver = annotation(receiver_type);
                for method in methods {
                    let Expr::DefDecl {
                        name,
                        param_annotations,
                        return_annotation: Some(result),
                        constraints: bounds,
                        ..
                    } = method
                    else {
                        return Err(
                            "extension methods require explicit signatures for API comparison"
                                .into(),
                        );
                    };
                    let args = param_annotations
                        .iter()
                        .map(|a| a.as_ref().map(annotation))
                        .collect::<Option<Vec<_>>>()
                        .ok_or(
                            "extension parameters require type annotations for API comparison",
                        )?;
                    insert(
                        &mut api,
                        format!("{module}.{receiver}.{name}"),
                        format!(
                            "({}) => {}{}",
                            args.join(", "),
                            annotation(result),
                            constraints(bounds)
                        ),
                    )?;
                }
                continue;
            }
            Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                constraints: bounds,
                ..
            } => {
                insert(
                    &mut api,
                    format!(
                        "{module}.instance {class_name} {}",
                        annotation(for_type_annotation)
                    ),
                    format!("instance{}", constraints(bounds)),
                )?;
                continue;
            }
            Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::PegRuleBlock { .. } => {
                return Err("proof and PEG declarations are unsupported in API comparison".into());
            }
            _ => continue,
        };
        insert(&mut api, format!("{module}.{name}"), signature)?;
    }
    Ok(api)
}

struct Library {
    name: String,
    version: Option<Version>,
    api: Surface,
}

fn library(dir: &Path) -> Result<Library, String> {
    let project = Project::load(dir)?;
    let manifest = fs::read_to_string(dir.join("klassic.toml"))
        .map_err(|e| e.to_string())?
        .parse::<DocumentMut>()
        .map_err(|e| e.to_string())?;
    let version = manifest["package"]
        .get("version")
        .map(|s| {
            Version::parse(s.as_str().unwrap_or(""))
                .map_err(|e| format!("invalid package.version: {e}"))
        })
        .transpose()?;
    let root = &project.roots[0];
    let mut files = vec![];
    discover(root, &mut files).map_err(|e| e.to_string())?;
    files.sort();
    let mut api = Surface::new();
    for path in files {
        let expected = path
            .strip_prefix(root)
            .unwrap()
            .with_extension("")
            .to_str()
            .ok_or("expected UTF-8 module path")?
            .replace(std::path::MAIN_SEPARATOR, ".");
        let text = fs::read_to_string(&path).map_err(|e| e.to_string())?;
        let source = SourceFile::new(path.display().to_string(), crate::strip_shebang(text));
        let entries = std::thread::scope(|scope| {
            std::thread::Builder::new()
                .stack_size(8 * 1024 * 1024)
                .spawn_scoped(scope, || module_api(&source, &project.roots, &expected))
                .map_err(|e| e.to_string())?
                .join()
                .map_err(|_| "API check thread failed".to_owned())?
        })
        .map_err(|e| format!("{}: {e}", path.display()))?;
        for (key, sig) in entries {
            insert(&mut api, key, sig)?;
        }
    }
    Ok(Library {
        name: project.name,
        version,
        api,
    })
}

pub fn compare(previous: &Path, check: bool) -> Result<(), String> {
    let old = library(previous)?;
    let new = library(Path::new("."))?;
    if old.name != new.name {
        return Err(format!("different packages: {} and {}", old.name, new.name));
    }
    let mut breaking = false;
    let mut added = false;
    for (key, before) in &old.api {
        match new.api.get(key) {
            Some(after) if before == after => continue,
            Some(after) => println!("changed {key}: {before} -> {after}"),
            None => println!("removed {key}: {before}"),
        }
        breaking = true;
    }
    for (key, after) in &new.api {
        if !old.api.contains_key(key) {
            println!("added {key}: {after}");
            added = true;
        }
    }
    println!(
        "API: {}",
        if breaking {
            "breaking"
        } else if added {
            "additive"
        } else {
            "unchanged"
        }
    );
    if !check {
        return Ok(());
    }
    let (Some(before), Some(after)) = (old.version, new.version) else {
        return Err("api check requires package.version in both manifests".into());
    };
    if !before.pre.is_empty() || !after.pre.is_empty() {
        return Err("api check requires stable versions; use api diff for prereleases".into());
    }
    // Mirror the first non-zero component used by caret requirements.
    let (bump, ok) = if breaking && before.major > 0 {
        ("major", after.major > before.major)
    } else if (breaking && before.minor > 0) || (added && before.major > 0) {
        (
            "minor",
            (after.major, after.minor) > (before.major, before.minor),
        )
    } else {
        ("patch", after.cmp_precedence(&before).is_gt())
    };
    if !ok {
        return Err(format!(
            "insufficient version bump for {}: {before} -> {after}; at least a {bump} bump is required",
            new.name
        ));
    }
    println!("{}: {before} -> {after}", new.name);
    Ok(())
}
