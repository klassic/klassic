//! Finding the files of the modules a program imports: next to it, among the
//! modules of its project, or in the packages its `klassic.toml` names.

use std::fs;
use std::path::{Path, PathBuf};

use klassic_native::UserModuleSource;

use crate::packages::{Package, Project};
use crate::strip_shebang;

/// A module and the file it was read from.
pub struct FoundModule {
    pub file: PathBuf,
    pub module: UserModuleSource,
}

/// The modules that the program at `path` imports, directly or through others,
/// each behind those it imports itself.
pub fn find_modules(path: &Path, text: &str) -> Result<Vec<FoundModule>, String> {
    find_modules_with(path, text, &|_| None)
}

/// The same, where `changed` may have another text for a file than the disk.
pub fn find_modules_with(
    path: &Path,
    text: &str,
    changed: &dyn Fn(&Path) -> Option<String>,
) -> Result<Vec<FoundModule>, String> {
    let base = import_base(path, text);
    let mut search = Search {
        base,
        changed,
        project: None,
        loading: Vec::new(),
        found: Vec::new(),
    };
    search.add_imports(text, None)?;
    Ok(search.found)
}

struct Search<'a> {
    base: &'a Path,
    changed: &'a dyn Fn(&Path) -> Option<String>,
    /// Read when an import is not next to the program: most need no manifest.
    project: Option<Option<Project>>,
    loading: Vec<String>,
    found: Vec<FoundModule>,
}

impl Search<'_> {
    /// Add what `text`, from `package` or from the program, imports.
    ///
    /// `import util.text` means `util/text.kl` or `util.text.kl`, and as a
    /// selective import (`import mylib.{f}` / `import mylib.f`) also the module
    /// without the last part. Bundled `std.*` modules and paths without a file
    /// are left to the type checker, which reports an unknown module.
    fn add_imports(&mut self, text: &str, package: Option<&Package>) -> Result<(), String> {
        for line in text.lines() {
            let Some(rest) = line.trim_start().strip_prefix("import ") else {
                continue;
            };
            let token = rest.split_whitespace().next().unwrap_or("");
            let token = token.split(".{").next().unwrap_or(token);
            let token = token.strip_suffix("._").unwrap_or(token);
            let token = token.trim_end_matches(';');
            if token.is_empty() || token.starts_with("std.") || token == "std" {
                continue;
            }
            let parent = token.rsplit_once('.').map(|(parent, _)| parent);
            for module_path in [Some(token), parent].into_iter().flatten() {
                if let Some((file, owner)) = self.find(module_path, package)? {
                    self.add(module_path, file, owner.as_ref())?;
                    break;
                }
            }
        }
        Ok(())
    }

    fn add(
        &mut self,
        module_path: &str,
        file: PathBuf,
        package: Option<&Package>,
    ) -> Result<(), String> {
        if let Some(known) = self
            .found
            .iter()
            .find(|found| found.module.path == module_path)
        {
            // The same file can be reached on two ways.
            return if known.file == file || same_file(&known.file, &file) {
                Ok(())
            } else {
                Err(ambiguous(module_path, &known.file, &file))
            };
        }
        if self.loading.iter().any(|loading| loading == module_path) {
            return Err(format!(
                "import cycle detected through module `{module_path}`"
            ));
        }
        let source = match (self.changed)(&file) {
            Some(source) => source,
            None => match fs::read_to_string(&file) {
                Ok(source) => strip_shebang(source),
                Err(error) => return Err(format!("{}: {error}", file.display())),
            },
        };
        self.loading.push(module_path.to_owned());
        self.add_imports(&source, package)?;
        self.loading.pop();
        let directory = file.parent().map(Path::to_path_buf).unwrap_or_default();
        self.found.push(FoundModule {
            file,
            module: UserModuleSource {
                path: module_path.to_owned(),
                source,
                directory,
            },
        });
        Ok(())
    }

    /// The file of a module for a file of `package`, and the package that it
    /// is in: the same one, or one of those it names.
    fn find(
        &mut self,
        module_path: &str,
        package: Option<&Package>,
    ) -> Result<Option<(PathBuf, Option<Package>)>, String> {
        let own = package.map_or(self.base, |package| &package.modules);
        if let Some(file) = module_file(own, module_path) {
            return Ok(Some((file, package.cloned())));
        }
        if self.project.is_none() {
            self.project = Some(Project::around(self.base)?);
        }
        let Some(Some(project)) = &self.project else {
            return Ok(None);
        };
        let packages = match package {
            None => {
                // A program in `examples/` or a test in `tests/`.
                if let Some(file) = module_file(&project.modules(), module_path) {
                    return Ok(Some((file, None)));
                }
                project.packages()?
            }
            Some(package) => project.packages_for(package)?,
        };
        let mut result: Option<(PathBuf, Option<Package>)> = None;
        for package in packages {
            let Some(file) = module_file(&package.modules, module_path) else {
                continue;
            };
            if let Some((other, _)) = &result
                && !same_file(other, &file)
            {
                return Err(ambiguous(module_path, other, &file));
            }
            result = Some((file, Some(package)));
        }
        Ok(result)
    }
}

fn same_file(a: &Path, b: &Path) -> bool {
    matches!((fs::canonicalize(a), fs::canonicalize(b)), (Ok(a), Ok(b)) if a == b)
}

fn ambiguous(module_path: &str, a: &Path, b: &Path) -> String {
    format!(
        "two modules are called `{module_path}`: {} and {}",
        a.display(),
        b.display()
    )
}

/// The file of the module `a.b`: `a/b.kl` or `a.b.kl`.
fn module_file(base: &Path, module_path: &str) -> Option<PathBuf> {
    [module_path.replace('.', "/"), module_path.to_string()]
        .map(|name| base.join(format!("{name}.kl")))
        .into_iter()
        .find(|file| file.is_file())
}

/// Where the imports of the program at `path` start from: its directory, or
/// for a module `a.b` in `a/b.kl` the directory that holds `a`.
fn import_base<'a>(path: &'a Path, text: &str) -> &'a Path {
    let directory = path.parent().unwrap_or_else(|| Path::new("."));
    let Some(module) = text.trim_start().strip_prefix("module ") else {
        return directory;
    };
    let module = module.split_whitespace().next().unwrap_or("");
    let file = format!("{}.kl", module.replace('.', "/"));
    if path.ends_with(&file) {
        path.ancestors()
            .nth(module.split('.').count())
            .unwrap_or(directory)
    } else {
        directory
    }
}
