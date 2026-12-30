//! Finding the files of the modules a program imports: next to it, among the
//! modules of its project, or in the packages its `klassic.toml` names.

use std::fs;
use std::path::{Path, PathBuf};

use klassic_native::UserModuleSource;
use klassic_syntax::module_paths;

use crate::packages::{Package, Project};
use crate::strip_shebang;

/// A module and the file it was read from.
pub struct FoundModule {
    pub library: Option<klassic_native::CompiledModule>,
    pub file: PathBuf,
    #[cfg(windows)]
    pub id: Option<[u64; 3]>,
    pub module: UserModuleSource,
}

/// The modules that the program at `path` imports, directly or through others,
/// each behind those it imports itself.
pub fn find_modules(path: &Path, text: &str) -> Result<Vec<FoundModule>, String> {
    find_modules_with(path, text, &|_| None)
}

struct Prefetched {
    file: PathBuf,
    source: String,
    imports: klassic_syntax::ModulePaths,
    #[cfg(windows)]
    id: Option<[u64; 3]>,
}

/// Fetch a wide first level in parallel. Commit the results in the ordinary
/// depth-first walk so package ownership, cycle and ambiguity diagnostics
/// stay identical. A file that isn't a direct local import takes the normal
/// resolver path, including the selective-import fallback.
pub fn find_for_build(
    path: &Path,
    text: &str,
    jobs: Option<usize>,
    module_dirs: &[PathBuf],
) -> Result<Vec<FoundModule>, String> {
    let paths = module_paths(text);
    let base = import_base(path, paths.header.as_deref());
    let prefetched = crate::ordered_map(&paths.imports, jobs, |(name, _)| {
        let token = name.strip_suffix("._").unwrap_or(name);
        if token.starts_with("std.") || token == "std" {
            return None;
        }
        let file = if !cfg!(windows) || token.contains('.') {
            module_file(base, token)?
        } else {
            base.join(format!("{token}.kl"))
        };
        let input = fs::File::open(&file).ok()?;
        #[cfg(windows)]
        let id = crate::build_output::file_identity(&input).ok();
        let source = strip_shebang(std::io::read_to_string(input).ok()?);
        let imports = nested_imports(&source);
        Some((
            token.to_owned(),
            Prefetched {
                file,
                source,
                imports,
                #[cfg(windows)]
                id,
            },
        ))
    })
    .into_iter()
    .flatten()
    .collect();
    let mut search = Search {
        base,
        binaries: true,
        module_dirs,
        changed: &|_| None,
        project: None,
        loading: Vec::new(),
        found: Vec::new(),
        positions: Default::default(),
        prefetched,
    };
    search.add_imports(paths, None)?;
    Ok(search.found)
}

// An imported file already has a resolved path. Its own module header
// is checked in the frontend. A leaf needs no lexer pass during discovery.
fn nested_imports(text: &str) -> klassic_syntax::ModulePaths {
    if text.contains("import") {
        module_paths(text)
    } else {
        Default::default()
    }
}

/// The same, where `changed` may have another text for a file than the disk.
pub fn find_modules_with(
    path: &Path,
    text: &str,
    changed: &dyn Fn(&Path) -> Option<String>,
) -> Result<Vec<FoundModule>, String> {
    let paths = module_paths(text);
    let base = import_base(path, paths.header.as_deref());
    let mut search = Search {
        base,
        binaries: false,
        module_dirs: &[],
        changed,
        project: None,
        loading: Vec::new(),
        found: Vec::new(),
        positions: Default::default(),
        prefetched: Default::default(),
    };
    search.add_imports(paths, None)?;
    Ok(search.found)
}

struct Search<'a> {
    binaries: bool,
    module_dirs: &'a [PathBuf],
    base: &'a Path,
    changed: &'a dyn Fn(&Path) -> Option<String>,
    /// Read when an import is not next to the program: most need no manifest.
    project: Option<Option<Project>>,
    loading: Vec<String>,
    found: Vec<FoundModule>,
    positions: std::collections::HashMap<String, usize>,
    prefetched: std::collections::HashMap<String, Prefetched>,
}

impl Search<'_> {
    /// Add the imports of a file in `package` or of the program.
    ///
    /// `import util.text` means `util/text.kl` or `util.text.kl`, and as a
    /// selective import (`import mylib.{f}` / `import mylib.f`) also the module
    /// without the last part. Bundled `std.*` modules and paths without a file
    /// are left to the type checker, which reports an unknown module.
    fn add_imports(
        &mut self,
        paths: klassic_syntax::ModulePaths,
        package: Option<&Package>,
    ) -> Result<(), String> {
        for (path, _) in paths.imports {
            let token = path.strip_suffix("._").unwrap_or(&path);
            let standard = token.starts_with("std.") || token == "std";
            if standard && self.module_dirs.is_empty() {
                continue;
            }
            let parent = token.rsplit_once('.').map(|(parent, _)| parent);
            for module_path in [Some(token), parent].into_iter().flatten() {
                if !standard && let Some((file, owner)) = self.find(module_path, package)? {
                    self.add(module_path, file, owner.as_ref())?;
                    break;
                }
                // Only explicitly selected binary directories can provide
                // std modules. Never let a local file shadow the host adapter.
                let mut selected: Option<PathBuf> = None;
                for directory in self.module_dirs {
                    let nested = directory.join(format!("{}.klo", module_path.replace('.', "/")));
                    let dotted = directory.join(format!("{module_path}.klo"));
                    for candidate in [nested, dotted].into_iter().filter(|p| p.is_file()) {
                        if let Some(other) = &selected
                            && !same_file(other, &candidate)
                        {
                            return Err(ambiguous(module_path, other, &candidate));
                        }
                        selected = Some(candidate);
                    }
                }
                if let Some(file) = selected {
                    self.add(module_path, file, None)?;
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
        if let Some(&position) = self.positions.get(module_path) {
            let known = &self.found[position];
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
        let cached = self
            .prefetched
            .remove(module_path)
            .filter(|item| item.file == file);
        #[cfg(windows)]
        let id = cached.as_ref().and_then(|item| item.id);
        let mut library = None;
        let (source, imports) = if file.extension().is_some_and(|s| s == "klo") {
            let bytes = fs::read(&file).map_err(|e| format!("{}: {e}", file.display()))?;
            let unit = klassic_native::CompiledModule::read_owned(bytes, module_path)
                .map_err(|e| format!("{}: {e}", file.display()))?;
            let data = (unit.locations(), unit.paths());
            library = Some(unit);
            data
        } else if let Some(item) = cached {
            (item.source, item.imports)
        } else {
            let source = match (self.changed)(&file) {
                Some(source) => source,
                None => match fs::read_to_string(&file) {
                    Ok(source) => strip_shebang(source),
                    Err(error) => return Err(format!("{}: {error}", file.display())),
                },
            };
            let imports = nested_imports(&source);
            (source, imports)
        };
        self.loading.push(module_path.to_owned());
        self.add_imports(imports, package)?;
        self.loading.pop();
        let directory = file.parent().map(Path::to_path_buf).unwrap_or_default();
        self.positions
            .insert(module_path.to_owned(), self.found.len());
        self.found.push(FoundModule {
            library,
            file,
            #[cfg(windows)]
            id,
            module: UserModuleSource {
                path: module_path.to_owned(),
                source,
                directory,
            },
        });
        Ok(())
    }

    fn module_file(&self, directory: &Path, path: &str) -> Option<PathBuf> {
        module_file(directory, path).or_else(|| {
            if !self.binaries {
                return None;
            }
            [path.replace('.', "/"), path.into()]
                .into_iter()
                .map(|name| directory.join(format!("{name}.klo")))
                .find(|p| p.is_file())
        })
    }

    /// The file of a module for a file of `package`, and the package that it
    /// is in: the same one, or one of those it names.
    fn find(
        &mut self,
        module_path: &str,
        package: Option<&Package>,
    ) -> Result<Option<(PathBuf, Option<Package>)>, String> {
        if package.is_none()
            && let Some(item) = self.prefetched.get(module_path)
        {
            return Ok(Some((item.file.clone(), None)));
        }
        let own = package.map_or(self.base, |package| &package.modules);
        if let Some(file) = self.module_file(own, module_path) {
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
                if let Some(file) = self.module_file(&project.modules(), module_path) {
                    return Ok(Some((file, None)));
                }
                project.packages()?
            }
            Some(package) => project.packages_for(package)?,
        };
        let mut result: Option<(PathBuf, Option<Package>)> = None;
        for package in packages {
            let Some(file) = self.module_file(&package.modules, module_path) else {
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
fn import_base<'a>(path: &'a Path, module: Option<&str>) -> &'a Path {
    let directory = path.parent().unwrap_or_else(|| Path::new("."));
    let Some(module) = module else {
        return directory;
    };
    let file = format!("{}.kl", module.replace('.', "/"));
    if path.ends_with(&file) {
        path.ancestors()
            .nth(module.split('.').count())
            .unwrap_or(directory)
    } else {
        directory
    }
}
