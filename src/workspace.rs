//! What the names in the files of an editor's folders refer to, across files:
//! for finding the uses of a name and for changing it.

use std::cell::{OnceCell, RefCell};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::path::{Path, PathBuf};
use std::rc::Rc;

use klassic_native::{
    EVERYDAY_MODULES, NativeCompilerConfig, UserModuleSource, find_problems, notes_in_editor,
};
use klassic_runtime::STDLIB_MODULES;
use klassic_span::{Severity, SourceFile, Span};
use klassic_syntax::names::{LabelOwner, Name, NameKind, Names, Role, Word};
use klassic_syntax::names::{is_name, names_of};
use klassic_syntax::separate_name;
use klassic_types::usual_type_name;

use crate::modules::find_modules_with;
use crate::{STDLIB_PRELUDE, strip_shebang};

/// Directories that hold what other tools put there.
const NOT_OURS: &[&str] = &["node_modules", "target"];

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum FileKey {
    /// By the path without links.
    Disk(PathBuf),
    /// A module of the standard library.
    Library(&'static str),
}

/// A file that was read and parsed.
pub struct Unit {
    pub file: FileKey,
    pub source: SourceFile,
    pub names: Names,
    /// Every module that the file imports, directly or through others.
    modules: Vec<(String, FileKey)>,
    sources: Vec<UserModuleSource>,
    /// The type in front of each `.name`, by where the name ends.
    receivers: OnceCell<HashMap<usize, Option<String>>>,
}

impl Unit {
    fn receivers(&self) -> &HashMap<usize, Option<String>> {
        self.receivers.get_or_init(|| {
            notes_in_editor(STDLIB_PRELUDE, self.source.text(), &self.sources, None)
                .receivers
                .into_iter()
                .map(|receiver| (receiver.end, receiver.ty))
                .collect()
        })
    }

    fn imports(&self, file: &FileKey) -> bool {
        self.modules.iter().any(|(_, module)| module == file)
    }
}

/// A declaration in a file.
#[derive(Clone)]
pub struct Declared {
    pub unit: Rc<Unit>,
    pub name: Name,
}

impl Declared {
    fn is(&self, other: &Self) -> bool {
        self.unit.file == other.unit.file && self.name.at == other.name.at
    }
}

/// What a word refers to.
pub enum Meaning {
    Declared(Declared),
    /// A field or method of a value whose type is not known where it is used,
    /// such as a parameter without a type.
    Open,
    /// Nothing a file declares: a builtin, a mistake, a part of a path.
    Nothing,
}

/// The uses of one name in a file, its declaration included.
pub struct Uses {
    pub unit: Rc<Unit>,
    pub places: Vec<Span>,
    /// Whether the name is that of a field.
    is_field: bool,
}

impl Uses {
    /// What to write at one of the places to give the name the text `new`.
    pub fn text_at(&self, place: Span, new: &str) -> String {
        self.unit.names.renamed(place, self.is_field, new)
    }
}

type Units<K> = RefCell<HashMap<K, Option<Rc<Unit>>>>;

/// The files as they are at one moment.
pub struct Workspace<'a> {
    /// The texts that differ from the disk, or may.
    texts: &'a BTreeMap<PathBuf, String>,
    roots: &'a [PathBuf],
    units: Units<PathBuf>,
    /// The parsed standard library, which stays the same.
    library: &'a Library,
}

#[derive(Default)]
pub struct Library(Units<&'static str>);

impl<'a> Workspace<'a> {
    pub fn new(
        texts: &'a BTreeMap<PathBuf, String>,
        roots: &'a [PathBuf],
        library: &'a Library,
    ) -> Self {
        Self {
            texts,
            roots,
            units: Units::default(),
            library,
        }
    }

    /// The same with other texts.
    pub fn with<'b>(&self, texts: &'b BTreeMap<PathBuf, String>) -> Workspace<'b>
    where
        'a: 'b,
    {
        Workspace::new(texts, self.roots, self.library)
    }

    /// The file at `path`; `None` if it cannot be read or has a syntax error.
    pub fn unit(&self, path: &Path) -> Option<Rc<Unit>> {
        let path = real_path(path);
        if let Some(known) = self.units.borrow().get(&path) {
            return known.clone();
        }
        let unit = self.read(&path).map(Rc::new);
        self.units.borrow_mut().insert(path, unit.clone());
        unit
    }

    fn read(&self, path: &Path) -> Option<Unit> {
        let text = text_of(self.texts, path)?;
        let source = SourceFile::new(path.display().to_string(), text);
        let names = names_of(&source).ok()?;
        let changed = |file: &Path| self.texts.get(&real_path(file)).cloned();
        let found = find_modules_with(path, source.text(), &changed).unwrap_or_default();
        let mut modules = Vec::new();
        let mut sources = Vec::new();
        for import in &names.imports {
            self.add_library(&import.path, &mut modules);
        }
        for module in found {
            let source = SourceFile::new("", module.module.source.as_str());
            for import in names_of(&source)
                .map(|names| names.imports)
                .unwrap_or_default()
            {
                self.add_library(&import.path, &mut modules);
            }
            let file = FileKey::Disk(real_path(&module.file));
            modules.push((module.module.path.clone(), file));
            sources.push(module.module);
        }
        for everyday in EVERYDAY_MODULES {
            self.add_library(everyday, &mut modules);
        }
        Some(Unit {
            file: FileKey::Disk(path.to_path_buf()),
            source,
            names,
            modules,
            sources,
            receivers: OnceCell::new(),
        })
    }

    /// Add the module of the standard library that `import path` means, and
    /// those it imports.
    fn add_library(&self, path: &str, modules: &mut Vec<(String, FileKey)>) {
        let parent = path.rsplit_once('.').map(|(parent, _)| parent);
        let Some(module) = STDLIB_MODULES
            .iter()
            .find(|module| module.path == path)
            .or_else(|| {
                STDLIB_MODULES
                    .iter()
                    .find(|module| Some(module.path) == parent)
            })
        else {
            return;
        };
        let file = FileKey::Library(module.path);
        if modules.iter().any(|(_, known)| *known == file) {
            return;
        }
        modules.push((module.path.to_string(), file.clone()));
        if let Some(unit) = self.at(&file) {
            for import in &unit.names.imports {
                self.add_library(&import.path, modules);
            }
        }
    }

    pub fn at(&self, file: &FileKey) -> Option<Rc<Unit>> {
        let path = match file {
            FileKey::Disk(path) => return self.unit(path),
            FileKey::Library(path) => *path,
        };
        if let Some(known) = self.library.0.borrow().get(path) {
            return known.clone();
        }
        let unit = STDLIB_MODULES
            .iter()
            .find(|module| module.path == path)
            .and_then(|module| {
                let source = SourceFile::new(path, module.source);
                Some(Rc::new(Unit {
                    file: file.clone(),
                    names: names_of(&source).ok()?,
                    source,
                    modules: Vec::new(),
                    sources: Vec::new(),
                    receivers: OnceCell::new(),
                }))
            });
        self.library.0.borrow_mut().insert(path, unit.clone());
        unit
    }

    /// The Klassic files in the folders of the editor, and those it has open.
    fn paths(&self) -> Vec<PathBuf> {
        let mut found = Vec::new();
        for root in self.roots {
            add_files(root, &mut found);
        }
        found.extend(self.texts.keys().cloned());
        found.sort();
        found.dedup();
        found
    }

    /// The modules in the files that a program at `path` can import, by the
    /// names it has for them.
    pub fn importable(&self, path: &Path) -> Vec<(String, Rc<Unit>)> {
        let own = real_path(path);
        let changed = |file: &Path| self.texts.get(&real_path(file)).cloned();
        let text = text_of(self.texts, &own).unwrap_or_default();
        let header = klassic_syntax::module_paths(&text)
            .header
            .map(|name| format!("module {name}\n"))
            .unwrap_or_default();
        let mut found = Vec::new();
        for other in self.paths().iter().filter(|other| **other != own) {
            let Some(unit) = self.unit(other) else {
                continue;
            };
            let Some(span) = unit.names.module else {
                continue;
            };
            let written = &unit.source.text()[span.start..span.end];
            let Some(name) = klassic_syntax::module_paths(written).header else {
                continue;
            };
            // The file has to be where an import looks for it.
            let program = format!("{header}import {name}\n");
            let leads_here = find_modules_with(&own, &program, &changed).is_ok_and(|modules| {
                modules
                    .iter()
                    .any(|module| module.module.path == name && real_path(&module.file) == *other)
            });
            if leads_here {
                found.push((name, unit));
            }
        }
        found
    }

    /// The modules that `unit` imports.
    pub fn imported_by<'u>(&'u self, unit: &'u Unit) -> impl Iterator<Item = Rc<Unit>> + 'u {
        unit.modules.iter().filter_map(|(_, file)| self.at(file))
    }

    /// The files with `name` somewhere in them.
    fn units_with(&self, name: &str) -> Vec<Rc<Unit>> {
        self.paths()
            .iter()
            .filter(|path| text_of(self.texts, path).is_some_and(|text| text.contains(name)))
            .filter_map(|path| self.unit(path))
            .collect()
    }

    /// The declared names of all files that `wanted` accepts.
    pub fn declarations(&self, wanted: impl Fn(&Name) -> bool) -> Vec<Declared> {
        let mut found = Vec::new();
        for unit in self.paths().iter().filter_map(|path| self.unit(path)) {
            for name in unit.names.names.iter().filter(|name| wanted(name)) {
                found.push(Declared {
                    unit: unit.clone(),
                    name: name.clone(),
                });
            }
        }
        found
    }

    /// What `word`, a word of `unit`, refers to.
    pub fn meaning(&self, unit: &Rc<Unit>, word: &Word) -> Meaning {
        let known = |found: Option<Declared>| found.map_or(Meaning::Nothing, Meaning::Declared);
        // `x` in `P { x }` is the label of a field and declares a variable.
        if let Some(own) = unit.names.declared_at(word.span)
            && !matches!(word.role, Role::Label(_))
        {
            return known(self.first_of(unit, own));
        }
        match &word.role {
            Role::Import => known(unit.names.imports.iter().find_map(|import| {
                let text =
                    &unit.source.text()[import.span.start..word.span.start.max(import.span.start)];
                let is_member = import.span.end >= word.span.end && text.contains(".{");
                self.exported(unit, &import.path, &word.text, |_| true)
                    .filter(|_| is_member)
            })),
            Role::Value | Role::Type => {
                if let Some(own) = unit.names.definition_of(word) {
                    return known(self.first_of(unit, own));
                }
                known(self.imported(unit, &word.text, word.role == Role::Type))
            }
            Role::Label(LabelOwner::Nothing) => Meaning::Nothing,
            Role::Label(LabelOwner::Record(record)) => {
                let record = match unit
                    .names
                    .names
                    .iter()
                    .find(|name| name.kind == NameKind::Record && name.name == *record)
                {
                    Some(own) => self.first_of(unit, own),
                    None => self.imported(unit, record, true),
                };
                known(record.and_then(|record| argument_of(&record, &word.text)))
            }
            Role::Label(LabelOwner::Call(callee)) => self.labelled(unit, *callee, &word.text),
            Role::Member => {
                if let Some(Some(before)) = &word.behind
                    && let Some(import) = unit
                        .names
                        .imports
                        .iter()
                        .find(|import| import.alias.as_ref() == Some(before))
                {
                    let is_value = |name: &Name| !name.is_type();
                    return known(self.exported(unit, &import.path, &word.text, is_value));
                }
                match unit.receivers().get(&word.span.end) {
                    Some(Some(ty)) => known(self.member(unit, ty, &word.text)),
                    _ => Meaning::Open,
                }
            }
        }
    }

    /// The parameter or field `label` of what the word at `callee` names.
    fn labelled(&self, unit: &Rc<Unit>, callee: Span, label: &str) -> Meaning {
        let Some(callee) = unit.names.words().iter().find(|word| word.span == callee) else {
            return Meaning::Nothing;
        };
        let found = match self.meaning(unit, callee) {
            Meaning::Declared(callee) => argument_of(&callee, label),
            Meaning::Open => return Meaning::Open,
            // `p.copy(x = 1)` names a field of `p`.
            Meaning::Nothing if callee.role == Role::Member && callee.text == "copy" => {
                match unit.receivers().get(&callee.span.end) {
                    Some(Some(ty)) => self.member(unit, ty, label),
                    _ => return Meaning::Open,
                }
            }
            Meaning::Nothing => None,
        };
        found.map_or(Meaning::Nothing, Meaning::Declared)
    }

    /// The declaration that stands for `name` and others of the same meaning.
    fn first_of(&self, unit: &Rc<Unit>, name: &Name) -> Option<Declared> {
        let own = |name: &Name| Declared {
            unit: unit.clone(),
            name: name.clone(),
        };
        let owner = name.owner.as_deref();
        match name.kind {
            // An instance fills in what its class declares.
            NameKind::InstanceMethod => {
                let names = &unit.names.names;
                let class = names
                    .iter()
                    .find(|class| class.kind == NameKind::TypeClass && Some(&*class.name) == owner)
                    .map(own)
                    .or_else(|| self.imported(unit, owner?, true))?;
                let methods = class.unit.names.names.iter();
                let method = methods.clone().find(|method| {
                    method.kind == NameKind::Function
                        && method.name == name.name
                        && method.declaration == class.name.declaration
                })?;
                Some(Declared {
                    unit: class.unit.clone(),
                    name: method.clone(),
                })
            }
            // One name for `List<Int>` and for `List<String>`.
            NameKind::Method => unit
                .names
                .names
                .iter()
                .find(|other| {
                    other.kind == NameKind::Method
                        && other.name == name.name
                        && other.owner.as_deref().map(usual_type_name) == owner.map(usual_type_name)
                })
                .map(own),
            _ => Some(own(name)),
        }
    }

    /// What an import of `unit` brings under the name `name`.
    fn imported(&self, unit: &Rc<Unit>, name: &str, is_type: bool) -> Option<Declared> {
        let of_kind = |found: &Name| found.is_type() == is_type;
        let direct = unit.names.imports.iter().find_map(|import| {
            let listed = |names: &[String]| names.iter().any(|known| known == name);
            if import.alias.is_some()
                || listed(&import.excludes)
                || import
                    .members
                    .as_ref()
                    .is_some_and(|members| !listed(members))
            {
                return None;
            }
            self.exported(unit, &import.path, name, of_kind)
        });
        // The names of everyday modules need no import.
        let everyday = || {
            let modules = EVERYDAY_MODULES.iter();
            let mut left = modules.filter(|module| {
                unit.names
                    .imports
                    .iter()
                    .all(|import| import.path != **module)
            });
            left.find_map(|module| self.exported(unit, module, name, of_kind))
        };
        // Types, constructors and type classes come along with every module,
        // whatever its import lists.
        direct.or_else(everyday).or_else(|| {
            unit.modules.iter().find_map(|(_, file)| {
                let module = self.at(file)?;
                let names = &module.names.names;
                let found = names.iter().find(|found| {
                    let in_class = || {
                        names.iter().any(|class| {
                            class.kind == NameKind::TypeClass
                                && class.declaration == found.declaration
                        })
                    };
                    found.name == name
                        && found.top_level
                        && module.names.is_exported(found)
                        && of_kind(found)
                        && (is_type || found.kind == NameKind::Variant || in_class())
                })?;
                Some(Declared {
                    name: found.clone(),
                    unit: module.clone(),
                })
            })
        })
    }

    /// What the module `import` declares as `name` for others.
    fn exported(
        &self,
        unit: &Rc<Unit>,
        import: &str,
        name: &str,
        wanted: impl Fn(&Name) -> bool,
    ) -> Option<Declared> {
        let (_, file) = unit.modules.iter().find(|(path, _)| path == import)?;
        let module = self.at(file)?;
        let found = module.names.names.iter().find(|found| {
            found.top_level
                && found.name == name
                && wanted(found)
                && module.names.is_exported(found)
        })?;
        Some(Declared {
            name: found.clone(),
            unit: module.clone(),
        })
    }

    /// The field or method `name` of the type `ty`.
    fn member(&self, unit: &Rc<Unit>, ty: &str, name: &str) -> Option<Declared> {
        let own = [(None, unit.clone())];
        let modules = unit.modules.iter();
        let modules = modules.filter_map(|(path, file)| Some((Some(path), self.at(file)?)));
        let units: Vec<(Option<&String>, Rc<Unit>)> = own.into_iter().chain(modules).collect();
        let field = units.iter().find_map(|(path, unit)| {
            let names = &unit.names.names;
            let owner = names.iter().find(|owner| {
                matches!(owner.kind, NameKind::Record | NameKind::Enum)
                    && (path.is_none() || unit.names.is_exported(owner))
                    && (owner.name == ty
                        || path.is_some_and(|path| separate_name(path, &owner.name) == ty))
            })?;
            let field = names.iter().find(|field| {
                field.kind == NameKind::Field
                    && field.name == name
                    && owner.declaration.start <= field.at.start
                    && field.at.end <= owner.declaration.end
            })?;
            Some((unit.clone(), field.clone()))
        });
        let method = || {
            units.iter().find_map(|(path, unit)| {
                let method = unit.names.names.iter().find(|method| {
                    let Some(owner) = &method.owner else {
                        return false;
                    };
                    method.kind == NameKind::Method
                        && method.name == name
                        && (path.is_none() || unit.names.is_exported(method))
                        && (usual_type_name(owner) == ty
                            || path.is_some_and(|path| separate_name(path, owner) == ty)
                            || owner == klassic_syntax::written_name(ty))
                })?;
                Some((unit.clone(), method.clone()))
            })
        };
        let (unit, name) = field.or_else(method)?;
        Some(Declared { unit, name })
    }

    /// Where the files use `declared`, by the file.
    pub fn uses(&self, declared: &Declared) -> Vec<Uses> {
        let mut units = self.units_with(&declared.name.name);
        if !units.iter().any(|unit| unit.file == declared.unit.file) {
            units.push(declared.unit.clone());
        }
        let mut found = Vec::new();
        for unit in units {
            if unit.file != declared.unit.file && !unit.imports(&declared.unit.file) {
                continue;
            }
            let places = self.uses_in(&unit, declared);
            if !places.is_empty() {
                found.push(Uses {
                    unit,
                    places,
                    is_field: declared.name.kind == NameKind::Field,
                });
            }
        }
        found
    }

    pub fn uses_in(&self, unit: &Rc<Unit>, declared: &Declared) -> Vec<Span> {
        let words = self.words(unit, &declared.name.name).filter(|word| {
            matches!(self.meaning(unit, word), Meaning::Declared(found)
                if found.is(declared))
        });
        words.map(|word| word.span).collect()
    }

    fn words<'u>(&self, unit: &'u Unit, text: &str) -> impl Iterator<Item = &'u Word> {
        let words = unit.names.words().iter();
        words.filter(move |word| word.text == text)
    }

    /// Whether the files of the editor include `file`: only those are its
    /// owner's to change.
    pub fn may_change(&self, file: &FileKey) -> bool {
        matches!(file, FileKey::Disk(path) if self.paths().contains(path))
    }

    /// The places to write `new` at to give `declared` that name, or why that
    /// would change what the program means.
    pub fn rename(
        &self,
        declared: &Declared,
        new: &str,
        config: NativeCompilerConfig,
    ) -> Result<Vec<Uses>, String> {
        let old = &declared.name.name;
        if !is_name(new) || new.starts_with("__") {
            return Err(format!("`{new}` is not a name"));
        }
        if !self.may_change(&declared.unit.file) {
            return Err(format!("`{old}` is declared outside of the open folders"));
        }
        if new == old {
            return Ok(Vec::new());
        }
        let uses = self.uses(declared);
        for unit in self.units_with(old) {
            if unit.file != declared.unit.file && !unit.imports(&declared.unit.file) {
                continue;
            }
            for word in self.words(&unit, old) {
                let could_be = match word.role {
                    Role::Member => declared.name.is_member(),
                    Role::Label(_) => {
                        matches!(declared.name.kind, NameKind::Parameter | NameKind::Field)
                    }
                    _ => false,
                };
                if could_be && matches!(self.meaning(&unit, word), Meaning::Open) {
                    return Err(format!(
                        "{}: it is not known what `{old}` belongs to here; \
                         a type for the value in front of it, or removing an error, helps",
                        place(&unit, word.span)
                    ));
                }
            }
        }

        let mut texts = self.texts.clone();
        let mut edited = HashSet::new();
        for used in &uses {
            let FileKey::Disk(path) = &used.unit.file else {
                continue;
            };
            if !self.may_change(&used.unit.file) {
                return Err(format!("{} is not in the open folders", path.display()));
            }
            let mut text = used.unit.source.text().to_string();
            for span in used.places.iter().rev() {
                text.replace_range(span.start..span.end, &used.text_at(*span, new));
            }
            texts.insert(path.clone(), text);
            edited.insert(used.unit.file.clone());
        }
        let after = self.with(&texts);
        let mut affected = Vec::new();
        for path in self.paths() {
            let Some(before) = self.unit(&path) else {
                continue;
            };
            if edited.contains(&before.file) || edited.iter().any(|file| before.imports(file)) {
                let after = after
                    .unit(&path)
                    .ok_or_else(|| format!("{}: `{new}` does not fit here", path.display()))?;
                affected.push((before, after));
            }
        }
        for (unit, renamed) in &affected {
            self.same_meanings(unit, &after, renamed, new)?;
        }
        same_problems(&affected, config)?;
        Ok(uses)
    }

    /// Whether each word of `unit` still means the same in `renamed`, the file
    /// after the change.
    fn same_meanings(
        &self,
        unit: &Rc<Unit>,
        after: &Workspace,
        renamed: &Rc<Unit>,
        new: &str,
    ) -> Result<(), String> {
        let number = |meaning: Meaning| match meaning {
            Meaning::Declared(Declared { unit, name }) => {
                let at = unit
                    .names
                    .names
                    .iter()
                    .position(|other| other.at == name.at);
                Some((unit.file.clone(), at))
            }
            Meaning::Open | Meaning::Nothing => None,
        };
        let words = unit.names.words();
        let words_after = renamed.names.words();
        let changed = if words.len() != words_after.len()
            || unit.names.names.len() != renamed.names.names.len()
        {
            Some(
                unit.names
                    .names
                    .first()
                    .map_or(Span::new(0, 0), |name| name.at),
            )
        } else {
            words
                .iter()
                .zip(words_after)
                // Other names mean what they did.
                .filter(|(before, after)| before.text != after.text || after.text == new)
                .find(|(before, word)| {
                    number(self.meaning(unit, before)) != number(after.meaning(renamed, word))
                })
                .map(|(before, _)| before.span)
        };
        match changed {
            None => Ok(()),
            Some(span) => Err(format!(
                "{}: `{new}` means something else here",
                place(unit, span)
            )),
        }
    }
}

/// Compile the files before and after a change. A new error is a reason not to
/// make it.
fn same_problems(
    affected: &[(Rc<Unit>, Rc<Unit>)],
    config: NativeCompilerConfig,
) -> Result<(), String> {
    struct Job<'a> {
        before: (&'a SourceFile, &'a [UserModuleSource]),
        after: (&'a SourceFile, &'a [UserModuleSource]),
    }
    let jobs: Vec<Job> = affected
        .iter()
        .map(|(before, after)| Job {
            before: (&before.source, &before.sources),
            after: (&after.source, &after.sources),
        })
        .collect();
    let errors = |(source, modules): (&SourceFile, &[UserModuleSource])| {
        let mut found = find_problems(
            source.name(),
            STDLIB_PRELUDE,
            source.text(),
            modules,
            config,
        );
        found.retain(|problem| problem.severity == Severity::Error);
        found
    };
    let check = |job: &Job| {
        let after = errors(job.after);
        if after.is_empty() || after.len() <= errors(job.before).len() {
            return Ok(());
        }
        let problem = &after[0];
        let (line, _) = job.after.0.line_col(problem.span.start);
        let file = match &problem.module {
            Some(module) => format!("module `{module}`"),
            None => format!("{}:{line}", job.after.0.name()),
        };
        Err(format!("{file} would not compile: {}", problem.message))
    };
    let threads = std::thread::available_parallelism().map_or(1, usize::from);
    let share = jobs.len().div_ceil(threads).max(1);
    std::thread::scope(|scope| {
        let workers: Vec<_> = jobs
            .chunks(share)
            .map(|jobs| {
                std::thread::Builder::new()
                    .stack_size(crate::COMPILER_STACK_BYTES)
                    .spawn_scoped(scope, || jobs.iter().try_for_each(check))
            })
            .collect();
        workers.into_iter().try_for_each(|worker| {
            let failed = |_| "the compiler failed".to_string();
            worker
                .map_err(|error| error.to_string())?
                .join()
                .map_err(failed)?
        })
    })
}

fn argument_of(callee: &Declared, label: &str) -> Option<Declared> {
    let name = callee.unit.names.argument_of(&callee.name, label)?;
    Some(Declared {
        unit: callee.unit.clone(),
        name: name.clone(),
    })
}

fn place(unit: &Unit, span: Span) -> String {
    let (line, column) = unit.source.line_col(span.start);
    format!("{}:{line}:{column}", unit.source.name())
}

fn text_of(texts: &BTreeMap<PathBuf, String>, path: &Path) -> Option<String> {
    match texts.get(path) {
        Some(text) => Some(text.clone()),
        None => std::fs::read_to_string(path).ok().map(strip_shebang),
    }
}

/// `path` without links and `..`, also for a file that is not saved yet.
pub fn real_path(path: &Path) -> PathBuf {
    if let Ok(path) = std::fs::canonicalize(path) {
        return without_prefix(path);
    }
    match (path.parent().map(std::fs::canonicalize), path.file_name()) {
        (Some(Ok(parent)), Some(name)) => without_prefix(parent).join(name),
        _ => path.to_path_buf(),
    }
}

/// Windows answers `\\?\C:\dir`, which no editor understands.
fn without_prefix(path: PathBuf) -> PathBuf {
    match path.to_str().and_then(|path| path.strip_prefix(r"\\?\")) {
        Some(plain) if plain.as_bytes().get(1) == Some(&b':') => PathBuf::from(plain),
        _ => path,
    }
}

/// The `.kl` files under `directory`. What cannot be read is left out.
fn add_files(directory: &Path, files: &mut Vec<PathBuf>) {
    let Ok(entries) = std::fs::read_dir(directory) else {
        return;
    };
    for entry in entries.flatten() {
        let name = entry.file_name();
        let name = name.to_string_lossy();
        let path = entry.path();
        // Not through links, which can lead in circles.
        if entry.file_type().is_ok_and(|kind| kind.is_dir()) {
            if !name.starts_with('.') && !NOT_OURS.contains(&&*name) {
                add_files(&path, files);
            }
        } else if name.ends_with(".kl") {
            files.push(real_path(&path));
        }
    }
}
