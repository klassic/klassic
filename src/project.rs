//! Offline projects. Each dependency contributes its src/ directory to
//! the same dotted module namespace as the application's own sources.
use std::collections::{BTreeMap, BTreeSet};
use std::fs;
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use toml_edit::{DocumentMut, Item, Table, value};

use crate::cli::{ExecutionConfig, ParsedCommand, RunAction};
use klassic_native::NativeTarget;

const MANIFEST: &str = "klassic.toml";
pub mod snapshot;

fn valid_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_ascii_alphabetic())
        && name
            .bytes()
            .all(|b| b.is_ascii_alphanumeric() || b == b'-' || b == b'_')
}

pub fn create(path: &Path, library: bool) -> Result<(), String> {
    let name = path.file_name().and_then(|s| s.to_str()).unwrap_or("");
    if !valid_name(name) {
        return Err("project name must start with a letter and contain only ASCII letters, digits, '-' or '_'".into());
    }
    // Claim the directory before writing anything. Never merge a template
    // into an existing project.
    fs::create_dir(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let write = || -> std::io::Result<()> {
        fs::create_dir(path.join("src"))?;
        fs::create_dir(path.join("tests"))?;
        fs::write(
            path.join(MANIFEST),
            format!("[package]\nname = \"{name}\"\n\n[dependencies]\n"),
        )?;
        fs::write(path.join(".gitignore"), "/build/\n")?;
        let module = if library {
            library_module(name)
        } else {
            "greeting".into()
        };
        fs::write(
            path.join("src").join(format!("{module}.kl")),
            format!(
                "module {module}\n\ndef hello(name: String): String = \"Hello, \" + name + \"!\"\n"
            ),
        )?;
        if !library {
            fs::write(
                path.join("src/main.kl"),
                "import greeting.{hello}\n\nprintln(hello(\"Klassic\"))\n",
            )?;
        }
        fs::write(
            path.join("tests/greeting_test.kl"),
            format!(
                "import {module}.{{hello}}\nimport std.test.{{expectEqualsString}}\n\nexpectEqualsString(\"greeting\", \"Hello, Klassic!\", hello(\"Klassic\"))\n"
            ),
        )
    };
    write().map_err(|e| format!("{}: {e}", path.display()))?;
    println!(
        "Created {}. Run klassic check and klassic test in that directory.",
        path.display()
    );
    Ok(())
}

pub struct Project {
    pub name: String,
    pub roots: Vec<PathBuf>,
}

impl Project {
    pub fn load(dir: &Path) -> Result<Self, String> {
        let mut roots = vec![];
        let mut packages = BTreeMap::new();
        let name = visit(dir, &mut vec![], &mut roots, &mut packages)?;
        snapshot::validate_requirements(&name, &packages)?;
        Ok(Self { name, roots })
    }
}

fn visit(
    dir: &Path,
    active: &mut Vec<PathBuf>,
    roots: &mut Vec<PathBuf>,
    packages: &mut BTreeMap<String, PathBuf>,
) -> Result<String, String> {
    visit_under(dir, active, roots, packages, None)
}

fn visit_under(
    dir: &Path,
    active: &mut Vec<PathBuf>,
    roots: &mut Vec<PathBuf>,
    packages: &mut BTreeMap<String, PathBuf>,
    boundary: Option<&Path>,
) -> Result<String, String> {
    let file = dir.join(MANIFEST);
    let base = dir
        .canonicalize()
        .map_err(|e| format!("{}: {e}", file.display()))?;
    if let Some(root) = boundary
        && !base.starts_with(root)
    {
        return Err(format!(
            "dependency outside Git repository: {}",
            file.display()
        ));
    }
    if active.contains(&base) {
        return Err(format!("dependency cycle at {}", file.display()));
    }
    let text = fs::read_to_string(&file).map_err(|e| format!("{}: {e}", file.display()))?;
    let table = text
        .parse::<DocumentMut>()
        .map_err(|e| format!("{}: {e}", file.display()))?;
    let name = table
        .get("package")
        .and_then(|p| p.get("name"))
        .and_then(|n| n.as_str())
        .filter(|n| valid_name(n))
        .ok_or_else(|| format!("{}: missing or invalid package.name", file.display()))?;
    if let Some(other) = packages.insert(name.to_owned(), base.clone())
        && other != base
    {
        return Err(format!(
            "package {name} resolves to both {} and {}",
            other.display(),
            base.display()
        ));
    }
    let src = base.join("src");
    if !src.is_dir() {
        return Err(format!("{}: missing src directory", base.display()));
    }
    if !roots.contains(&src) {
        active.push(base.clone());
        roots.push(src);
        if let Some(deps) = table.get("dependencies") {
            for (key, value) in deps
                .as_table()
                .ok_or_else(|| format!("{}: expected [dependencies]", file.display()))?
            {
                // A library's generated choices belong to its own checkout.
                // The consuming root solves the library's requirements anew.
                if (boundary.is_some() || active.len() > 1) && snapshot::managed(value) {
                    continue;
                }
                let path = value
                    .as_str()
                    .or_else(|| value.as_inline_table()?.get("path")?.as_str())
                    .filter(|p| !p.is_empty())
                    .ok_or_else(|| {
                        format!(
                            "{}: dependency {key} must be a local directory path",
                            file.display()
                        )
                    })?;
                if boundary.is_some() && (path.starts_with('/') || path.contains([':', '\\'])) {
                    return Err(format!(
                        "expected portable relative dependency path for {key}"
                    ));
                }
                let actual = visit_under(&base.join(path), active, roots, packages, boundary)?;
                if value.is_inline_table() {
                    snapshot::validate_spec(key, value, &base.join(path))?;
                }
                if actual != *key {
                    return Err(format!(
                        "{}: expected package {key}, found {actual}",
                        file.display()
                    ));
                }
            }
        }
        active.pop();
    }
    Ok(name.into())
}

pub fn module_file(roots: &[PathBuf], name: &str) -> Result<Option<PathBuf>, String> {
    let mut found = BTreeSet::new();
    for root in roots {
        for stem in [name.replace('.', "/"), name.to_string()] {
            let file = root.join(format!("{stem}.kl"));
            if file.is_file() {
                found.insert(file);
                break;
            }
        }
    }
    if found.len() > 1 {
        return Err(format!(
            "ambiguous module {name}: {}",
            found
                .iter()
                .map(|p| p.display().to_string())
                .collect::<Vec<_>>()
                .join(", ")
        ));
    }
    Ok(found.pop_first())
}

pub(crate) fn discover(dir: &Path, files: &mut Vec<PathBuf>) -> std::io::Result<()> {
    for item in fs::read_dir(dir)? {
        let entry = item?;
        let ty = entry.file_type()?;
        let path = entry.path();
        if ty.is_dir() {
            discover(&path, files)?
        } else if ty.is_file() && path.extension().is_some_and(|s| s == "kl") {
            files.push(path)
        }
    }
    Ok(())
}

pub fn test(config: &ExecutionConfig, native: bool) -> Result<(), String> {
    Project::load(Path::new("."))?;
    let mut files = vec![];
    discover(Path::new("tests"), &mut files).map_err(|e| format!("tests: {e}"))?;
    files.sort();
    if files.is_empty() {
        return Err("no .kl tests found under tests/".into());
    }
    let exe = std::env::current_exe().map_err(|e| e.to_string())?;
    let mut failures = 0;
    for path in &files {
        let mut child = Command::new(&exe);
        if config.deny_trust {
            child.arg("--deny-trust");
        }
        if config.warn_trust {
            child.arg("--warn-trust");
        }
        if native {
            let mut binary = Path::new("build").join(path);
            binary.set_extension(std::env::consts::EXE_EXTENSION);
            let parent = binary.parent().expect("test artifact has a parent");
            fs::create_dir_all(parent).map_err(|e| format!("{}: {e}", parent.display()))?;
            let status = child
                .arg("build")
                .arg(path)
                .arg("-o")
                .arg(&binary)
                .stdin(Stdio::null())
                .status()
                .map_err(|e| e.to_string())?;
            if !status.success() {
                failures += 1;
                println!("FAILED {} (compilation)", path.display());
                continue;
            }
            child = Command::new(binary);
        } else {
            child.arg("run").arg(path);
        }
        let result = child
            .stdin(Stdio::null())
            .output()
            .map_err(|e| format!("{}: {e}", path.display()))?;
        std::io::stdout()
            .write_all(&result.stdout)
            .map_err(|e| e.to_string())?;
        std::io::stderr()
            .write_all(&result.stderr)
            .map_err(|e| e.to_string())?;
        // std.test currently reports failed expectations on stderr and
        // continues the suite, including for standalone (non-test) scripts.
        let failed = !result.status.success()
            || result
                .stderr
                .split(|b| *b == b'\n')
                .any(|line| line.starts_with(b"[FAIL] "));
        failures += usize::from(failed);
        println!(
            "{} {}",
            if failed { "FAILED" } else { "ok" },
            path.display()
        );
    }
    println!("{} passed, {failures} failed", files.len() - failures);
    if failures > 0 {
        return Err("test suite failed".into());
    }
    Ok(())
}

fn library_module(name: &str) -> String {
    format!("lib_{}", name.replace('-', "_"))
}

/// Normalize project commands before the common evaluator/build dispatch.
/// Standalone files outside projects resolve imports beside the entry point.
pub fn resolve(cmd: &mut ParsedCommand) -> Result<Vec<PathBuf>, String> {
    match &cmd.action {
        RunAction::RunProject | RunAction::CheckProject | RunAction::BuildProject(_) => {
            let project = Project::load(Path::new("."))?;
            let input = PathBuf::from("src/main.kl");
            cmd.action = match &cmd.action {
                RunAction::CheckProject if !input.is_file() => {
                    let module = library_module(&project.name);
                    RunAction::CheckFile(Path::new("src").join(format!("{module}.kl")))
                }
                RunAction::CheckProject => RunAction::CheckFile(input),
                RunAction::BuildProject(out) => {
                    let output = if let Some(out) = out {
                        out.clone()
                    } else {
                        if !input.is_file() {
                            return Err(
                                "missing src/main.kl: use klassic check for libraries".into()
                            );
                        }
                        fs::create_dir_all("build").map_err(|e| format!("build: {e}"))?;
                        let mut path = Path::new("build").join(project.name);
                        let windows = if cmd.config.explicit_target {
                            cmd.config.native_target == NativeTarget::WindowsX86_64
                        } else {
                            cfg!(windows)
                        };
                        if windows {
                            path.set_extension("exe");
                        }
                        path
                    };
                    RunAction::BuildFile { input, output }
                }
                _ => RunAction::EvaluateFile(input),
            };
            Ok(project.roots)
        }
        RunAction::BuildFile { input, .. }
        | RunAction::EvaluateFile(input)
        | RunAction::CheckFile(input) => {
            let base = input
                .parent()
                .filter(|p| !p.as_os_str().is_empty())
                .unwrap_or(Path::new("."));
            let absolute = base.canonicalize().unwrap_or_else(|_| base.to_owned());
            if let Some(dir) = absolute.ancestors().find(|d| d.join(MANIFEST).is_file()) {
                // Test entry points are not libraries. tests/foo.kl
                // must be able to import foo from src/foo.kl.
                Ok(Project::load(dir)?.roots)
            } else {
                Ok(vec![base.to_owned()])
            }
        }
        _ => Ok(vec![]),
    }
}

/// Preserve comments, order and other sections. Never replace a dependency
/// implicitly or write an edit that would introduce a dependency cycle.
pub fn edit_dependency(argument: &str, remove: bool) -> Result<(), String> {
    let file = Path::new(MANIFEST);
    let original = fs::read_to_string(file).map_err(|e| format!("{MANIFEST}: {e}"))?;
    let mut doc = original
        .parse::<DocumentMut>()
        .map_err(|e| format!("{MANIFEST}: {e}"))?;
    if remove && doc.get("requires").and_then(|r| r.get(argument)).is_some() {
        return snapshot::remove_named(argument, doc);
    }
    let key = if remove {
        argument.to_owned()
    } else {
        let mut roots = Vec::new();
        let mut packages = BTreeMap::new();
        visit(Path::new("."), &mut vec![], &mut roots, &mut packages)?;
        let here = std::env::current_dir()
            .and_then(|p| p.canonicalize())
            .map_err(|e| e.to_string())?;
        // Revisit the proposed graph with this package on the active path.
        visit(
            Path::new(argument),
            &mut vec![here],
            &mut vec![],
            &mut packages,
        )?
    };
    if !doc.contains_key("dependencies") {
        doc["dependencies"] = Item::Table(Table::new());
    }
    let deps = doc["dependencies"]
        .as_table_mut()
        .ok_or("expected [dependencies]")?;
    if remove {
        if deps
            .get(&key)
            .and_then(|item| item.get("resolved"))
            .and_then(Item::as_bool)
            == Some(true)
        {
            return Err(format!(
                "{key} is managed by klassic resolve; edit [requires] and run klassic resolve"
            ));
        }
        deps.remove(&key)
            .ok_or_else(|| format!("no dependency named {key}"))?;
    } else {
        if deps.contains_key(&key) {
            return Err(format!("dependency {key} already exists"));
        }
        deps.insert(&key, value(argument));
    }
    save(file, &doc.to_string())?;
    println!("{} {key}", if remove { "Removed" } else { "Added" });
    Ok(())
}

fn save(file: &Path, contents: &str) -> Result<(), String> {
    let tmp = file.with_extension(format!("{}.tmp", std::process::id()));
    let mut out = fs::File::create_new(&tmp).map_err(|e| e.to_string())?;
    let save = || -> std::io::Result<()> {
        out.write_all(contents.as_bytes())?;
        out.sync_all()?;
        drop(out);
        fs::rename(&tmp, file)
    };
    if let Err(e) = save() {
        let _ = fs::remove_file(&tmp);
        return Err(format!("{}: {e}", file.display()));
    }
    Ok(())
}
