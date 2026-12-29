//! `klassic.toml`: what a project is called, and the packages it takes modules
//! from; and `klassic fetch`, which brings those from git repositories here.
//!
//! A package is a directory of modules. Its versions are the tags of its
//! repository. Building never reaches for the network: a package that has not
//! been fetched is an error that says so.

mod integrity;

use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, HashSet};
use std::fmt;
use std::fmt::Write as _;
use std::fs;
use std::io::Write as _;
use std::path::{Component, Path, PathBuf};
use std::process::Command;

use crate::cli::ProgramKind;
use crate::versions::{Requirement, Version};

pub const MANIFEST: &str = "klassic.toml";
const LOCK: &str = "klassic.lock";
/// Where `klassic fetch` puts packages, next to the manifest.
const STORE: &str = ".klassic";
/// How many versions `klassic fetch` tries before it gives up. Packages that
/// fit together are found within a few; the number of ways to combine many that
/// do not has no useful limit.
const MOST_TRIES: usize = 1000;

/// Which commit of a repository is meant.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Wanted {
    /// A tag, a branch or a commit.
    Rev(String),
    /// The newest version that fits everybody who wants the package.
    Version(Requirement),
}

/// Where a package comes from.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Origin {
    /// Relative to the manifest that names it.
    Path(PathBuf),
    Git {
        url: String,
        wanted: Wanted,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Dependency {
    origin: Origin,
    /// The directory in the package that holds its modules, if this is not left
    /// to the manifest of the package.
    directory: Option<PathBuf>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Manifest {
    name: Option<String>,
    /// The program that `klassic build` and `klassic run` are about.
    main: Option<PathBuf>,
    /// Whether the program has windows and needs no console.
    windowed: bool,
    /// The picture of its icon, which only a windowed program has.
    icon: Option<PathBuf>,
    /// The directory that holds the modules.
    directory: PathBuf,
    dependencies: BTreeMap<String, Dependency>,
}

/// A directory with a manifest, or a package without one.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Package {
    pub name: String,
    /// Where its manifest is, or would be.
    root: PathBuf,
    /// Where its modules are.
    pub modules: PathBuf,
}

/// The project a program belongs to: its manifest decides about packages, also
/// about those that packages want.
#[derive(Debug)]
pub struct Project {
    root: PathBuf,
    manifest: Manifest,
    lock: Lock,
    /// Check each checkout once per module search, not once per import.
    checked: RefCell<HashSet<(PathBuf, String)>>,
}

/// The program of a project.
pub struct MainProgram {
    pub source: PathBuf,
    pub project_files: Vec<PathBuf>,
    /// Where its executable goes, without the ending that Windows wants.
    pub executable: PathBuf,
    pub kind: ProgramKind,
}

fn project_root(directory: &Path) -> Result<Option<PathBuf>, String> {
    let absolute = std::path::absolute(if directory.as_os_str().is_empty() {
        Path::new(".")
    } else {
        directory
    })
    .map_err(|error| format!("{}: {error}", directory.display()))?;
    Ok(absolute
        .ancestors()
        .find(|directory| directory.join(MANIFEST).is_file())
        .map(Path::to_owned))
}

fn project_files(root: &Path) -> impl Iterator<Item = PathBuf> {
    [MANIFEST, LOCK]
        .map(|name| root.join(name))
        .into_iter()
        .filter(|path| path.is_file())
}

/// A file build may not need to parse any manifest. Protect the metadata
/// of its sources without making an unrelated parse error stop the build.
pub fn source_project_files(sources: &[PathBuf]) -> Result<Vec<PathBuf>, String> {
    let directories: BTreeSet<_> = sources.iter().filter_map(|path| path.parent()).collect();
    let mut roots = BTreeSet::new();
    for directory in directories {
        if let Some(root) = project_root(directory)? {
            roots.insert(root);
        }
    }
    Ok(roots.iter().flat_map(|root| project_files(root)).collect())
}

impl Project {
    /// The project of a file in `directory`: that of the closest manifest in
    /// it or above.
    pub fn around(directory: &Path) -> Result<Option<Self>, String> {
        let Some(root) = project_root(directory)? else {
            return Ok(None);
        };
        Ok(Some(Self {
            manifest: read_manifest(&root)?,
            lock: Lock::read(&root)?,
            root,
            checked: RefCell::default(),
        }))
    }

    /// The project here, for the commands that need one.
    fn here(directory: &Path) -> Result<Self, String> {
        Self::around(directory)?
            .ok_or_else(|| format!("there is no {MANIFEST} here or in a directory above"))
    }

    pub fn root(&self) -> &Path {
        &self.root
    }

    /// Where the modules of the project itself are.
    pub fn modules(&self) -> PathBuf {
        self.root.join(&self.manifest.directory)
    }

    /// The packages the project itself names.
    pub fn packages(&self) -> Result<Vec<Package>, String> {
        self.packages_of(&self.root, &self.manifest)
    }

    /// The packages that `package` names.
    pub fn packages_for(&self, package: &Package) -> Result<Vec<Package>, String> {
        self.packages_of(&package.root, &read_manifest(&package.root)?)
    }

    fn packages_of(&self, root: &Path, manifest: &Manifest) -> Result<Vec<Package>, String> {
        manifest
            .dependencies
            .iter()
            .map(|(name, dependency)| {
                let (root, dependency) = self.chosen(name, root, dependency);
                let directory = match &dependency.origin {
                    Origin::Path(path) => existing(name, &root.join(path))?,
                    Origin::Git { url, wanted } => self.checked_package(name, url, wanted)?,
                };
                package(name, directory, &dependency)
            })
            .collect()
    }

    fn checked_package(&self, name: &str, url: &str, wanted: &Wanted) -> Result<PathBuf, String> {
        let missing = || format!("package `{name}` is not here yet; run `klassic fetch`");
        let commit = self.lock.commit(url, wanted).ok_or_else(missing)?;
        let directory = self.stored(url, commit);
        let key = (directory.clone(), commit.to_owned());
        if !self.checked.borrow().contains(&key) {
            if !integrity::verified(&directory, commit)
                .map_err(|error| format!("package `{name}`: {error}"))?
            {
                return Err(if directory.is_dir() {
                    format!("package `{name}` has no checksum; run `klassic fetch` to verify it")
                } else {
                    missing()
                });
            }
            self.checked.borrow_mut().insert(key);
        }
        Ok(directory)
    }

    /// What `name` means: the project's own manifest has the last word, so that
    /// it can settle what two packages want differently. Only versions are not
    /// a matter of who has the last word: the one taken has to fit everybody.
    fn chosen(&self, name: &str, root: &Path, dependency: &Dependency) -> (PathBuf, Dependency) {
        let theirs = || (root.to_path_buf(), dependency.clone());
        let versions_of_one = |own: &Origin| match (own, &dependency.origin) {
            (
                Origin::Git {
                    url: a,
                    wanted: Wanted::Version(_),
                },
                Origin::Git {
                    url: b,
                    wanted: Wanted::Version(_),
                },
            ) => a == b,
            _ => false,
        };
        if let Some(own) = self.manifest.dependencies.get(name) {
            return if versions_of_one(&own.origin) {
                theirs()
            } else {
                (self.root.clone(), own.clone())
            };
        }
        // The same repository under another name.
        let Origin::Git { url: wanted, .. } = &dependency.origin else {
            return theirs();
        };
        let own = self
            .manifest
            .dependencies
            .values()
            .find(|own| matches!(&own.origin, Origin::Git { url, .. } if url == wanted));
        match own {
            Some(own) => (
                self.root.clone(),
                Dependency {
                    origin: if versions_of_one(&own.origin) {
                        dependency.origin.clone()
                    } else {
                        own.origin.clone()
                    },
                    directory: dependency.directory.clone(),
                },
            ),
            None => theirs(),
        }
    }

    /// Where a commit is kept. Whoever wants it, under whatever name, gets the
    /// same directory.
    fn stored(&self, url: &str, commit: &str) -> PathBuf {
        let last = url.trim_end_matches('/').rsplit(['/', ':']).next();
        let last = last.unwrap_or_default();
        let name: String = last
            .strip_suffix(".git")
            .unwrap_or(last)
            .chars()
            .filter(|c| is_name_part(*c))
            .collect();
        self.root
            .join(STORE)
            .join("packages")
            .join(format!("{name}-{}", &commit[..12]))
    }
}

fn existing(name: &str, directory: &Path) -> Result<PathBuf, String> {
    if directory.is_dir() {
        Ok(directory.to_path_buf())
    } else {
        Err(format!(
            "package `{name}`: there is no directory {}",
            directory.display()
        ))
    }
}

fn package(name: &str, root: PathBuf, dependency: &Dependency) -> Result<Package, String> {
    let modules = match &dependency.directory {
        Some(directory) => root.join(directory),
        None => root.join(read_manifest(&root)?.directory),
    };
    Ok(Package {
        name: name.to_owned(),
        modules: existing(name, &modules)?,
        root,
    })
}

/// The program that the project around `directory` is about.
pub fn main_program(directory: &Path) -> Result<MainProgram, String> {
    let project = Project::here(directory)?;
    let Some(main) = &project.manifest.main else {
        return Err(format!(
            "{} does not say which program is meant; write `main = \"main.kl\"` below `[package]`",
            project.root.join(MANIFEST).display()
        ));
    };
    // Paths in messages are easier to read from here.
    let here = std::path::absolute(directory).unwrap_or_default();
    let root = project.root.strip_prefix(here).unwrap_or(&project.root);
    let name = match &project.manifest.name {
        Some(name) => name.as_ref(),
        None => main.file_stem().unwrap_or_default(),
    };
    Ok(MainProgram {
        source: root.join(main),
        project_files: project_files(root).collect(),
        executable: root.join("build").join(name),
        kind: match (&project.manifest.icon, project.manifest.windowed) {
            (None, false) => ProgramKind::Console,
            (icon, _) => ProgramKind::Windowed {
                icon: icon.as_ref().map(|icon| root.join(icon)),
            },
        },
    })
}

// ---------- klassic fetch ----------------------------------------------------

/// What `klassic fetch` does about packages that `klassic.lock` has already.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum FetchMode {
    /// Take the commits that are written there.
    Keep,
    /// The same, and fail if they are not all that is needed.
    Locked,
    /// Look again at what tags, branches and versions stand for: for these
    /// packages of the project, or for all if none is named.
    Update(Vec<String>),
}

/// Bring the packages of the project around `directory` here and write down
/// which commits they are.
pub fn fetch(directory: &Path, mode: &FetchMode) -> Result<(), String> {
    let project = Project::here(directory)?;
    let mut old = project.lock.clone();
    if let FetchMode::Update(names) = mode {
        if names.is_empty() {
            old = Lock::default();
        }
        for name in names {
            match project.manifest.dependencies.get(name) {
                Some(Dependency {
                    origin: Origin::Git { url, .. },
                    ..
                }) => old.0.retain(|(other, _), _| other != url),
                Some(_) => return Err(format!("package `{name}` is not from git")),
                None => return Err(format!("{MANIFEST} names no package `{name}`")),
            }
        }
    }
    let mut resolver = Resolver {
        project: &project,
        old,
        locked: *mode == FetchMode::Locked,
        commits: Lock::default(),
        versions: BTreeMap::new(),
        tries: 0,
    };
    let lock = resolver.settle(&mut BTreeMap::new())?;
    if *mode != FetchMode::Locked {
        lock.write(&project.root)
    } else if lock == project.lock {
        Ok(())
    } else {
        Err(stale_lock())
    }
}

fn stale_lock() -> String {
    format!("{LOCK} does not fit {MANIFEST}; run `klassic fetch` without `--locked`")
}

/// Why packages do not come together.
enum Failure {
    /// These versions do not fit; others may.
    Misfit(String),
    /// No other version would help, as when a server cannot be reached.
    Final(String),
}

impl From<Failure> for String {
    fn from(failure: Failure) -> Self {
        match failure {
            Failure::Misfit(message) | Failure::Final(message) => message,
        }
    }
}

/// Finds versions that fit everybody. The versions a package has are known only
/// from its repository, and what one of them wants only from its manifest, so it
/// tries the best one, looks, and goes back if that leads nowhere.
struct Resolver<'a> {
    project: &'a Project,
    /// The commits to take where they fit.
    old: Lock,
    /// Whether nothing else may be taken.
    locked: bool,
    /// What has been looked up so far.
    commits: Lock,
    /// The versions of each repository, newest first.
    versions: BTreeMap<String, Vec<(Version, String)>>,
    tries: usize,
}

/// Who wants which versions of a repository.
type Wishes = Vec<(String, Requirement)>;

impl Resolver<'_> {
    /// The commits of all packages, given the versions `taken` of some
    /// repositories.
    fn settle(&mut self, taken: &mut BTreeMap<String, Version>) -> Result<Lock, Failure> {
        let (lock, wishes) = self.walk(taken)?;
        for (url, wishes) in &wishes {
            if let Some(version) = taken.get(url)
                && wishes.iter().any(|(_, wish)| !wish.allows(*version))
            {
                return Err(Failure::Misfit(no_version(url, wishes)));
            }
        }
        let Some((url, wishes)) = wishes.iter().find(|(url, _)| !taken.contains_key(*url)) else {
            return Ok(lock);
        };
        let fits = |version: Version| wishes.iter().all(|(_, wish)| wish.allows(version));
        let mut failure = None;
        // The version written down goes first, without asking the repository.
        let old = self.old.version(url).filter(|version| fits(*version));
        if let Some(version) = old {
            match self.with(taken, url, version) {
                Err(Failure::Misfit(message)) => failure = Some(message),
                result => return result,
            }
        }
        if self.locked {
            return Err(Failure::Final(failure.unwrap_or_else(stale_lock)));
        }
        for version in self.versions_of(url)? {
            if !fits(version) || Some(version) == old {
                continue;
            }
            match self.with(taken, url, version) {
                Err(Failure::Misfit(message)) => failure = failure.or(Some(message)),
                result => return result,
            }
        }
        Err(Failure::Misfit(
            failure.unwrap_or_else(|| no_version(url, wishes)),
        ))
    }

    fn with(
        &mut self,
        taken: &mut BTreeMap<String, Version>,
        url: &str,
        version: Version,
    ) -> Result<Lock, Failure> {
        self.tries += 1;
        if self.tries > MOST_TRIES {
            return Err(Failure::Final(format!(
                "found no versions that fit together among {MOST_TRIES}; \
                 name some of them with `rev` in {MANIFEST}"
            )));
        }
        taken.insert(url.to_owned(), version);
        let result = self.settle(taken);
        taken.remove(url);
        result
    }

    /// Go through all packages that are known with the versions `taken`: their
    /// commits, and who wants which versions.
    fn walk(
        &mut self,
        taken: &BTreeMap<String, Version>,
    ) -> Result<(Lock, BTreeMap<String, Wishes>), Failure> {
        let project = self.project;
        let mut lock = Lock::default();
        let mut wishes = BTreeMap::<String, Wishes>::new();
        let mut seen = HashSet::new();
        let mut waiting = vec![(
            "this project".to_owned(),
            project.root.clone(),
            project.manifest.clone(),
        )];
        while let Some((who, root, manifest)) = waiting.pop() {
            for (name, dependency) in &manifest.dependencies {
                let (root, dependency) = project.chosen(name, &root, dependency);
                let directory = match &dependency.origin {
                    Origin::Path(path) => {
                        existing(name, &root.join(path)).map_err(Failure::Misfit)?
                    }
                    Origin::Git { url, wanted } => {
                        let pin = match wanted {
                            Wanted::Rev(rev) => Pin::Rev(rev.clone()),
                            Wanted::Version(requirement) => {
                                let wish = (who.clone(), requirement.clone());
                                let wishes = wishes.entry(url.clone()).or_default();
                                if !wishes.contains(&wish) {
                                    wishes.push(wish);
                                }
                                match taken.get(url) {
                                    Some(version) => Pin::Version(*version),
                                    None => continue,
                                }
                            }
                        };
                        let commit = self.bring(name, url, &pin).map_err(Failure::Final)?;
                        let directory = project.stored(url, &commit);
                        lock.0.insert((url.clone(), pin), commit);
                        directory
                    }
                };
                let package = package(name, directory, &dependency).map_err(Failure::Misfit)?;
                let identity = fs::canonicalize(&package.root).map_err(|error| {
                    Failure::Final(format!("{}: {error}", package.root.display()))
                })?;
                if seen.insert(identity) {
                    let manifest = read_manifest(&package.root).map_err(Failure::Misfit)?;
                    waiting.push((format!("`{name}`"), package.root, manifest));
                }
            }
        }
        Ok((lock, wishes))
    }

    /// The versions of a repository, newest first.
    fn versions_of(&mut self, url: &str) -> Result<Vec<Version>, Failure> {
        if !self.versions.contains_key(url) {
            let versions = tagged_versions(&self.project.root, url)
                .map_err(|error| Failure::Final(format!("{url}: {error}")))?;
            self.versions.insert(url.to_owned(), versions);
        }
        Ok(self.versions[url]
            .iter()
            .map(|(version, _)| *version)
            .collect())
    }

    /// Make sure that the package is in the store, and return its commit.
    fn bring(&mut self, name: &str, url: &str, pin: &Pin) -> Result<String, String> {
        let key = (url.to_owned(), pin.clone());
        if let Some(commit) = self.commits.0.get(&key) {
            return Ok(commit.clone());
        }
        let old = self.old.0.get(&key).cloned();
        if old.is_none() && self.locked {
            return Err(stale_lock());
        }
        let commit = match (&old, pin) {
            (Some(commit), _) => Some(commit.clone()),
            (None, Pin::Rev(_)) => None,
            (None, Pin::Version(version)) => self.versions.get(url).and_then(|versions| {
                let found = versions.iter().find(|(other, _)| other == version);
                found.map(|(_, commit)| commit.clone())
            }),
        };
        let report = |error: String| format!("package `{name}`: {error}");
        let commit = match commit {
            Some(commit)
                if integrity::verified(&self.project.stored(url, &commit), &commit)
                    .map_err(report)? =>
            {
                commit
            }
            commit => self
                .project
                .download(name, url, pin, commit.as_deref())
                .map_err(report)?,
        };
        self.commits.0.insert(key, commit.clone());
        Ok(commit)
    }
}

fn no_version(url: &str, wishes: &Wishes) -> String {
    let mut message = format!("no version of {url} fits everybody:");
    for (who, wish) in wishes {
        let _ = write!(message, "\n  {who} wants {wish}");
    }
    let _ = write!(
        message,
        "\n  help: `rev` instead of `version` in the {MANIFEST} of this project settles it"
    );
    message
}

impl Project {
    /// Put a package into the store and return its commit, which has to be
    /// `commit` if that is given.
    fn download(
        &self,
        name: &str,
        url: &str,
        pin: &Pin,
        commit: Option<&str>,
    ) -> Result<String, String> {
        let store = self.root.join(STORE);
        let packages = store.join("packages");
        let report = |error: std::io::Error| format!("{}: {error}", store.display());
        fs::create_dir_all(&packages).map_err(report)?;
        // A fetch, including migration of an old checkout, must leave
        // existing ignore rules and other fetches' working files alone.
        match fs::File::create_new(store.join(".gitignore")) {
            Ok(mut file) => file.write_all(b"*\n").map_err(report)?,
            Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => {}
            Err(error) => return Err(report(error)),
        }
        let work = store.join(crate::unique_name("fetching"));
        fs::create_dir(&work).map_err(report)?;
        println!("fetching {name} {pin} from {url}");
        let rev = match (commit, pin) {
            (Some(commit), _) => commit.to_owned(),
            (None, pin) => pin.to_string(),
        };
        let result = checkout(&work, &self.root, url, &rev).and_then(|found| {
            if commit.is_some_and(|commit| commit != found) {
                return Err(format!("{url} answered {found} when asked for {rev}"));
            }
            fs::remove_dir_all(work.join(".git")).map_err(report)?;
            integrity::install(&work, &self.stored(url, &found), &found)?;
            Ok(found)
        });
        let _ = fs::remove_dir_all(&work);
        result
    }
}

/// What git says to `arguments` in `directory`.
fn git(directory: &Path, arguments: &[&str]) -> Result<String, String> {
    let output = Command::new("git")
        .arg("-C")
        .arg(directory)
        .args(arguments)
        // Set while git runs a hook, and then about another repository.
        .env_remove("GIT_DIR")
        .env_remove("GIT_WORK_TREE")
        .env_remove("GIT_INDEX_FILE")
        .output()
        .map_err(|error| format!("cannot run git: {error}"))?;
    if output.status.success() {
        Ok(String::from_utf8_lossy(&output.stdout).trim().to_owned())
    } else {
        Err(String::from_utf8_lossy(&output.stderr).trim().to_owned())
    }
}

/// A relative `url` starts from the project.
fn address(root: &Path, url: &str) -> String {
    if url.starts_with("./") || url.starts_with("../") {
        root.join(url).display().to_string()
    } else {
        url.to_owned()
    }
}

/// The tags of a repository that name versions, `v1.2.3` or `1.2.3`, with their
/// commits, newest first.
fn tagged_versions(root: &Path, url: &str) -> Result<Vec<(Version, String)>, String> {
    let answer = git(root, &["ls-remote", "--tags", "--", &address(root, url)])?;
    let mut versions = BTreeMap::new();
    for line in answer.lines() {
        let Some((commit, tag)) = line.split_once("\trefs/tags/") else {
            continue;
        };
        // An annotated tag is an object of its own. A second line, which
        // follows, has the commit.
        let tag = tag.strip_suffix("^{}").unwrap_or(tag);
        if is_commit(commit)
            && let Some(version) = Version::parse(tag.strip_prefix('v').unwrap_or(tag))
        {
            versions.insert(version, commit.to_owned());
        }
    }
    Ok(versions.into_iter().rev().collect())
}

/// Put the files of `rev` into the new directory `work` and return its commit.
fn checkout(work: &Path, root: &Path, url: &str, rev: &str) -> Result<String, String> {
    let url = address(root, url);
    let git = |arguments: &[&str]| git(work, arguments);
    git(&["init", "--quiet"])?;
    git(&["config", "core.autocrlf", "false"])?;
    // Not every server hands out a commit by its name alone. Then its whole
    // history has to come.
    if let Err(reason) = git(&["fetch", "--quiet", "--depth", "1", "--", &url, rev]) {
        if !is_commit(rev) {
            return Err(reason);
        }
        let everything = ["+refs/heads/*:refs/heads/*", "+refs/tags/*:refs/tags/*"];
        git(&[&["fetch", "--quiet", "--", &url], &everything[..]].concat())?;
        git(&["checkout", "--quiet", "--detach", rev])?;
    } else {
        git(&["checkout", "--quiet", "--detach", "FETCH_HEAD"])?;
    }
    git(&["rev-parse", "HEAD"])
}

fn is_commit(text: &str) -> bool {
    matches!(text.len(), 40 | 64) && text.bytes().all(|byte| byte.is_ascii_hexdigit())
}

// ---------- klassic.lock -----------------------------------------------------

/// What stands for a commit.
#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Pin {
    Rev(String),
    Version(Version),
}

impl fmt::Display for Pin {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        match self {
            Pin::Rev(rev) => f.write_str(rev),
            Pin::Version(version) => version.fmt(f),
        }
    }
}

/// The commits of the packages from git, by URL and what stands for them. A
/// repository has at most one version here.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Lock(BTreeMap<(String, Pin), String>);

impl Lock {
    fn read(root: &Path) -> Result<Self, String> {
        let file = root.join(LOCK);
        if !file.is_file() {
            return Ok(Self::default());
        }
        let text =
            fs::read_to_string(&file).map_err(|error| format!("{}: {error}", file.display()))?;
        let mut lock = Self::default();
        for (index, line) in text.lines().enumerate() {
            if line.trim().is_empty() || line.starts_with('#') {
                continue;
            }
            let words: Vec<&str> = line.split_whitespace().collect();
            let entry = match words.as_slice() {
                [url, kind, pin, commit] if is_commit(commit) => match *kind {
                    "rev" => Some(Pin::Rev((*pin).to_owned())),
                    "version" if lock.version(url).is_none() => {
                        Version::parse(pin).map(Pin::Version)
                    }
                    _ => None,
                }
                .map(|pin| (((*url).to_owned(), pin), (*commit).to_owned())),
                _ => None,
            };
            let Some((key, commit)) = entry else {
                return Err(format!(
                    "{}:{}: this is not what `klassic fetch` writes; it writes the file \
                     anew if there is none",
                    file.display(),
                    index + 1
                ));
            };
            lock.0.insert(key, commit);
        }
        Ok(lock)
    }

    fn version(&self, url: &str) -> Option<Version> {
        self.0.keys().find_map(|(other, pin)| match pin {
            Pin::Version(version) if other == url => Some(*version),
            _ => None,
        })
    }

    fn commit(&self, url: &str, wanted: &Wanted) -> Option<&str> {
        let pin = match wanted {
            Wanted::Rev(rev) => Pin::Rev(rev.clone()),
            Wanted::Version(requirement) => Pin::Version(
                self.version(url)
                    .filter(|version| requirement.allows(*version))?,
            ),
        };
        self.0.get(&(url.to_owned(), pin)).map(String::as_str)
    }

    fn write(&self, root: &Path) -> Result<(), String> {
        let file = root.join(LOCK);
        if self.0.is_empty() && !file.is_file() {
            return Ok(());
        }
        let mut text = "# Written by `klassic fetch`. Keep it with the sources.\n".to_owned();
        for ((url, pin), commit) in &self.0 {
            let kind = match pin {
                Pin::Rev(_) => "rev",
                Pin::Version(_) => "version",
            };
            let _ = writeln!(text, "{url} {kind} {pin} {commit}");
        }
        fs::write(&file, text).map_err(|error| format!("{}: {error}", file.display()))
    }
}

// ---------- klassic add, klassic remove ---------------------------------------

/// What `klassic add` is told about a package.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum NewOrigin {
    Path(String),
    Rev {
        url: String,
        rev: String,
    },
    /// Without a requirement, from the newest version on.
    Version {
        url: String,
        version: Option<String>,
    },
}

/// Add a package to the manifest around `directory`, or change it there, and
/// fetch it.
pub fn add(
    directory: &Path,
    name: &str,
    origin: &NewOrigin,
    modules: Option<&str>,
) -> Result<(), String> {
    let project = Project::here(directory)?;
    let mut keys = match origin {
        NewOrigin::Path(path) => {
            // It is relative to where one stands, not to the manifest.
            let here = std::path::absolute(directory).unwrap_or_default();
            let between = here.strip_prefix(&project.root).unwrap_or(Path::new(""));
            let mut written = String::new();
            if Path::new(path).is_relative() {
                for part in between.components() {
                    let _ = write!(written, "{}/", part.as_os_str().display());
                }
            }
            written.push_str(path);
            vec![("path", written)]
        }
        NewOrigin::Rev { url, rev } => vec![("git", url.clone()), ("rev", rev.clone())],
        NewOrigin::Version { url, version } => {
            let version = match version {
                Some(version) => version.clone(),
                None => {
                    let versions = tagged_versions(&project.root, url)
                        .map_err(|error| format!("{url}: {error}"))?;
                    let Some((newest, _)) = versions.first() else {
                        return Err(format!(
                            "{url} has no tag like `v1.2.3`; say what to take with `--rev`"
                        ));
                    };
                    newest.to_string()
                }
            };
            vec![("git", url.clone()), ("version", version)]
        }
    };
    if let Some(modules) = modules {
        keys.push(("directory", modules.to_owned()));
    }
    let keys: Vec<String> = keys
        .iter()
        .map(|(key, value)| {
            let value = value.replace('\\', "\\\\").replace('"', "\\\"");
            format!("{key} = \"{value}\"")
        })
        .collect();
    let line = format!("{name} = {{ {} }}", keys.join(", "));
    // A name or a value that the line cannot hold must not spoil the file.
    parse_manifest(&format!("[dependencies]\n{line}")).map_err(|(_, message)| message)?;
    project.change(name, Some(&line))
}

/// Take a package out of the manifest around `directory`.
pub fn remove(directory: &Path, name: &str) -> Result<(), String> {
    let project = Project::here(directory)?;
    if !project.manifest.dependencies.contains_key(name) {
        return Err(format!("{MANIFEST} names no package `{name}`"));
    }
    project.change(name, None)
}

impl Project {
    /// Put `line` in the place of the one about the package `name`, and fetch.
    /// If that fails, the manifest stays as it was.
    fn change(&self, name: &str, line: Option<&str>) -> Result<(), String> {
        let file = self.root.join(MANIFEST);
        let report = |error: std::io::Error| format!("{}: {error}", file.display());
        let before = fs::read_to_string(&file).map_err(report)?;
        fs::write(&file, with_dependency(&before, name, line)).map_err(report)?;
        fetch(&self.root, &FetchMode::Keep).inspect_err(|_| {
            let _ = fs::write(&file, before);
        })
    }
}

/// The manifest `text` with `line` about the package `name`, or without one.
/// Everything else stays as it is.
fn with_dependency(text: &str, name: &str, line: Option<&str>) -> String {
    let mut lines: Vec<&str> = text.lines().collect();
    let table = |line: &str| {
        let mut line = Scanner(line);
        line.skip_blanks();
        line.take('[').then(|| {
            line.skip_blanks();
            line.word().to_owned()
        })
    };
    let start = lines
        .iter()
        .position(|line| table(line).as_deref() == Some("dependencies"));
    let start = match (start, line) {
        (Some(start), _) => start + 1,
        (None, None) => return text.to_owned(),
        (None, Some(_)) => {
            if lines.last().is_some_and(|last| !last.trim().is_empty()) {
                lines.push("");
            }
            lines.push("[dependencies]");
            lines.len()
        }
    };
    let end = lines[start..]
        .iter()
        .position(|line| table(line).is_some())
        .map_or(lines.len(), |length| start + length);
    let place = lines[start..end].iter().position(|line| {
        let mut line = Scanner(line);
        line.skip_blanks();
        line.word() == name
    });
    match (place, line) {
        (Some(place), Some(line)) => lines[start + place] = line,
        (Some(place), None) => {
            lines.remove(start + place);
        }
        (None, Some(line)) => {
            // Behind the last package, in front of blank lines.
            let last = lines[start..end]
                .iter()
                .rposition(|line| !line.trim().is_empty())
                .map_or(start, |last| start + last + 1);
            lines.insert(last, line);
        }
        (None, None) => {}
    }
    let end = if text.contains("\r\n") { "\r\n" } else { "\n" };
    lines.iter().flat_map(|line| [*line, end]).collect()
}

// ---------- klassic new ------------------------------------------------------

/// Begin a project in `directory`, which may exist: a program, or with
/// `library` a package for others.
pub fn new(directory: &Path, library: bool) -> Result<(), String> {
    let report = |path: &Path, error: std::io::Error| format!("{}: {error}", path.display());
    let whole = std::path::absolute(directory).map_err(|error| report(directory, error))?;
    let name = whole
        .components()
        .next_back()
        .and_then(|part| part.as_os_str().to_str())
        .filter(|name| is_name(name) && name.starts_with(|c: char| c.is_ascii_alphabetic()))
        .ok_or_else(|| {
            format!(
                "{} cannot be the name of a project: it takes letters, digits, `-` and `_`, \
                 a letter first",
                whole.display()
            )
        })?;
    // The name of a module has no `-`. Its file has the same name.
    let module = if library {
        name.replace('-', "_").to_ascii_lowercase()
    } else {
        "greeting".to_owned()
    };
    let version = env!("CARGO_PKG_VERSION");
    let mut manifest = format!("[package]\nname = \"{name}\"\nklassic = \"{version}\"\n");
    manifest.push_str("directory = \"src\"\n");
    if !library {
        manifest.push_str("main = \"src/main.kl\"\n");
    }
    manifest.push_str("\n[dependencies]\n");
    let mut files = vec![
        (MANIFEST.to_owned(), manifest),
        (".gitignore".to_owned(), "/build/\n/.klassic/\n".to_owned()),
        (
            format!("src/{module}.kl"),
            format!(
                "module {module}\n\n\
                 // What this module offers: a greeting for `name`.\n\
                 export def greet(name: String): String = \"Hello, #{{name}}!\"\n\n\
                 @test\n\
                 def greetsByName() = assertResult(\"Hello, Klassic!\")(greet(\"Klassic\"))\n"
            ),
        ),
    ];
    if !library {
        files.push((
            "src/main.kl".to_owned(),
            "import greeting.{greet}\n\nprintln(greet(\"world\"))\n".to_owned(),
        ));
    }
    // Nothing of what is there is lost, and nothing is left half done.
    let taken: Vec<&str> = files
        .iter()
        .map(|(file, _)| file.as_str())
        .filter(|file| *file != ".gitignore" && directory.join(file).exists())
        .collect();
    if !taken.is_empty() {
        return Err(format!(
            "{} has {} already",
            directory.display(),
            taken.join(", ")
        ));
    }
    fs::create_dir_all(directory.join("src")).map_err(|error| report(directory, error))?;
    for (file, text) in files {
        let path = directory.join(&file);
        if !path.exists() {
            fs::write(&path, text).map_err(|error| report(&path, error))?;
            println!("{}", path.display());
        }
    }
    Ok(())
}

// ---------- klassic.toml -----------------------------------------------------

/// The manifest in `root`; an empty one if there is none.
fn read_manifest(root: &Path) -> Result<Manifest, String> {
    let file = root.join(MANIFEST);
    if !file.is_file() {
        return Ok(Manifest::default());
    }
    let text = fs::read_to_string(&file).map_err(|error| format!("{}: {error}", file.display()))?;
    parse_manifest(&text).map_err(|(line, message)| format!("{}:{line}: {message}", file.display()))
}

/// The part of TOML that a manifest needs: `[package]` with a string a line,
/// and `[dependencies]` with a package a line, `name = { key = "value", ... }`.
/// An error comes with its line.
fn parse_manifest(text: &str) -> Result<Manifest, (usize, String)> {
    let mut manifest = Manifest::default();
    let mut table = "";
    let mut tables = BTreeSet::new();
    let mut keys = BTreeSet::new();
    for (index, line) in text.lines().enumerate() {
        let at = |message: String| (index + 1, message);
        let mut line = Scanner(line);
        line.skip_blanks();
        if line.is_done() {
            continue;
        }
        if line.take('[') {
            line.skip_blanks();
            table = line.word();
            line.skip_blanks();
            if !["package", "dependencies"].contains(&table) || !line.take(']') || !line.ends() {
                return Err(at(
                    "expected `[package]` or `[dependencies]`, the only tables there are".into(),
                ));
            }
            if !tables.insert(table) {
                return Err(at(format!("table `[{table}]` is here twice")));
            }
            continue;
        }
        if table.is_empty() {
            return Err(at("expected `[package]` or `[dependencies]` first".into()));
        }
        let name = line.word();
        if table == "package" {
            if !keys.insert(name) {
                return Err(at(format!("`{name}` is here twice")));
            }
            parse_package_line(&mut manifest, name, &mut line).map_err(at)?;
            continue;
        }
        if !is_name(name) {
            return Err(at("expected the name of a package".into()));
        }
        let dependency = parse_dependency(&mut line).map_err(at)?;
        if manifest
            .dependencies
            .insert(name.to_owned(), dependency)
            .is_some()
        {
            return Err(at(format!("package `{name}` is here twice")));
        }
    }
    Ok(manifest)
}

fn parse_package_line(
    manifest: &mut Manifest,
    key: &str,
    line: &mut Scanner,
) -> Result<(), String> {
    if !["name", "klassic", "main", "windowed", "icon", "directory"].contains(&key) {
        return Err(format!(
            "`{key}` is none of `name`, `klassic`, `main`, `windowed`, `icon` and `directory`"
        ));
    }
    line.expect('=')?;
    line.skip_blanks();
    if key == "windowed" {
        manifest.windowed = match line.word() {
            "true" => true,
            "false" => false,
            _ => return Err("expected `true` or `false`".into()),
        };
        if !line.ends() {
            return Err("expected nothing behind `true` or `false`".into());
        }
        return Ok(());
    }
    let value = line.string()?;
    if !line.ends() {
        return Err("expected nothing behind the string".into());
    }
    match key {
        "name" if is_name(&value) => manifest.name = Some(value),
        "name" => {
            return Err("`name` takes letters, digits, `-` and `_`".into());
        }
        "klassic" => {
            let oldest = Version::parse_short(&value)
                .ok_or_else(|| format!("`{value}` is no version like `0.11` or `0.11.2`"))?;
            let this = env!("CARGO_PKG_VERSION");
            if Version::parse(this).is_some_and(|this| this < oldest) {
                return Err(format!(
                    "this needs Klassic {oldest} or newer, and here is {this}"
                ));
            }
        }
        "main" if value.is_empty() => return Err("`main` is empty".into()),
        "main" => manifest.main = Some(inside(key, value)?),
        "icon" => manifest.icon = Some(inside(key, value)?),
        _ => manifest.directory = inside(key, value)?,
    }
    Ok(())
}

/// The path `value` of `key`, which may not lead out of the package.
fn inside(key: &str, value: String) -> Result<PathBuf, String> {
    let path = PathBuf::from(value);
    if path
        .components()
        .all(|part| matches!(part, Component::Normal(_) | Component::CurDir))
    {
        Ok(path)
    } else {
        Err(format!("`{key}` has to lie in the package"))
    }
}

fn parse_dependency(line: &mut Scanner) -> Result<Dependency, String> {
    line.expect('=')?;
    line.expect('{')?;
    let mut values = BTreeMap::new();
    loop {
        line.skip_blanks();
        if values.is_empty() && line.take('}') {
            break;
        }
        let key = line.word().to_owned();
        if !["path", "git", "version", "rev", "directory"].contains(&key.as_str()) {
            return Err(format!(
                "`{key}` is none of `path`, `git`, `version`, `rev` and `directory`"
            ));
        }
        line.expect('=')?;
        line.skip_blanks();
        let value = line.string()?;
        if values.insert(key.clone(), value).is_some() {
            return Err(format!("`{key}` is here twice"));
        }
        line.skip_blanks();
        if !line.take(',') {
            line.expect('}')?;
            break;
        }
    }
    if !line.ends() {
        return Err("expected nothing behind the `}`".into());
    }
    let directory = values
        .remove("directory")
        .map(|directory| inside("directory", directory))
        .transpose()?;
    let mut take = |key| values.remove(key);
    let origin = match (take("path"), take("git"), take("version"), take("rev")) {
        (Some(path), None, None, None) => Origin::Path(path.into()),
        (None, Some(url), Some(version), None) => Origin::Git {
            url: git_word("git", url)?,
            wanted: Wanted::Version(Requirement::parse(&version)?),
        },
        (None, Some(url), None, Some(rev)) => {
            let rev = git_word("rev", rev)?;
            if rev.contains(':') || rev.starts_with('+') {
                return Err(format!("`rev` cannot be `{rev}`"));
            }
            Origin::Git {
                url: git_word("git", url)?,
                wanted: Wanted::Rev(rev),
            }
        }
        (None, Some(_), None, None) => {
            return Err("`git` needs a `version`, or a `rev`: a tag, a branch or a commit".into());
        }
        _ => return Err("expected either `path`, or `git` and one of `version` and `rev`".into()),
    };
    Ok(Dependency { origin, directory })
}

/// A value that is handed to git, and may not look like an option there. The
/// lock separates them by spaces.
fn git_word(key: &str, value: String) -> Result<String, String> {
    if value.is_empty()
        || value.starts_with('-')
        || value.contains(|c: char| c.is_whitespace() || c.is_control())
    {
        return Err(format!("`{key}` cannot be `{value}`"));
    }
    Ok(value)
}

fn is_name(text: &str) -> bool {
    !text.is_empty() && text.chars().all(is_name_part)
}

fn is_name_part(c: char) -> bool {
    c.is_ascii_alphanumeric() || c == '_' || c == '-'
}

/// What is left of a line.
struct Scanner<'a>(&'a str);

impl<'a> Scanner<'a> {
    fn skip_blanks(&mut self) {
        self.0 = self.0.trim_start();
    }

    fn is_done(&self) -> bool {
        self.0.is_empty() || self.0.starts_with('#')
    }

    fn ends(&mut self) -> bool {
        self.skip_blanks();
        self.is_done()
    }

    fn take(&mut self, c: char) -> bool {
        match self.0.strip_prefix(c) {
            Some(rest) => {
                self.0 = rest;
                true
            }
            None => false,
        }
    }

    fn expect(&mut self, c: char) -> Result<(), String> {
        self.skip_blanks();
        if self.take(c) {
            Ok(())
        } else {
            Err(format!("expected `{c}`"))
        }
    }

    fn word(&mut self) -> &'a str {
        let end = self.0.find(|c| !is_name_part(c)).unwrap_or(self.0.len());
        let (word, rest) = self.0.split_at(end);
        self.0 = rest;
        word
    }

    /// `"with \\ escapes"` or `'as it is'`.
    fn string(&mut self) -> Result<String, String> {
        let quote = if self.take('"') {
            '"'
        } else if self.take('\'') {
            '\''
        } else {
            return Err("expected a string".into());
        };
        let mut value = String::new();
        let mut rest = self.0.chars();
        while let Some(c) = rest.next() {
            if c == quote {
                self.0 = rest.as_str();
                return Ok(value);
            }
            if c == '\\' && quote == '"' {
                match rest.next() {
                    Some(c @ ('\\' | '"')) => value.push(c),
                    _ => return Err("only `\\\\` and `\\\"` can be escaped here".into()),
                }
            } else {
                value.push(c);
            }
        }
        Err("a string without its end".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_dependencies() {
        let manifest = parse_manifest(
            "# mine\n\n[dependencies] # all\n\
             shapes = { path = \"../sha\\\\pes\" }\n\
             text-tools={git='https://example.com/t.git',rev=\"v1\", directory = \"src/kl\"} # x\n",
        )
        .expect("manifest should parse");
        assert_eq!(
            manifest.dependencies["shapes"],
            Dependency {
                origin: Origin::Path("../sha\\pes".into()),
                directory: None,
            }
        );
        assert_eq!(
            manifest.dependencies["text-tools"],
            Dependency {
                origin: Origin::Git {
                    url: "https://example.com/t.git".into(),
                    wanted: Wanted::Rev("v1".into()),
                },
                directory: Some("src/kl".into()),
            }
        );
    }

    #[test]
    fn says_what_is_wrong_and_where() {
        for (line, message) in [
            ("a = 1", "expected `{`"),
            ("a = {}", "expected either `path`"),
            (
                "a = { path = \"x\", git = \"y\" }",
                "expected either `path`",
            ),
            ("a = { git = \"y\" }", "needs a `version`"),
            (
                "a = { git = \"--upload-pack=x\", rev = \"y\" }",
                "cannot be",
            ),
            ("a = { git = \"y\", rev = \"-x\" }", "cannot be"),
            ("a = { git = \"y\", rev = \"a:b\" }", "cannot be"),
            (
                "a = { path = \"x\", directory = \"../y\" }",
                "has to lie in",
            ),
            ("a = { path = \"x\", directory = \"/y\" }", "has to lie in"),
            ("a = { path = \"x }", "without its end"),
            ("a = { path = \"x\" } b", "nothing behind"),
            ("a = { branch = \"x\" }", "`branch` is none of"),
            ("../a = { path = \"x\" }", "the name of a package"),
            ("[tool]", "the only tables"),
            ("a = { git = \"y\", version = \"one\" }", "`one`"),
            (
                "a = { git = \"y\", version = \"1\", rev = \"x\" }",
                "one of `version` and `rev`",
            ),
        ] {
            let (at, error) = parse_manifest(&format!("[dependencies]\n{line}\n"))
                .expect_err("manifest should not parse");
            assert_eq!(at, 2, "{line}");
            assert!(error.contains(message), "{line}: {error}");
        }
    }

    #[test]
    fn reads_what_the_package_says() {
        let manifest = parse_manifest(
            "[package]\nname = \"tool\" # x\nklassic='0.1'\nmain = \"src/a.kl\"\ndirectory = \"src\"\n",
        )
        .expect("manifest should parse");
        assert_eq!(manifest.name.as_deref(), Some("tool"));
        assert_eq!(manifest.main, Some("src/a.kl".into()));
        assert_eq!(manifest.directory, PathBuf::from("src"));
        for (line, message) in [
            ("klassic = \"999.0\"", "needs Klassic 999.0.0 or newer"),
            ("klassic = \"new\"", "no version"),
            ("name = \"a/b\"", "takes letters"),
            ("main = \"../a.kl\"", "has to lie in"),
            ("main = \"\"", "is empty"),
            ("name = \"a\" b", "nothing behind"),
            ("version = \"1.0.0\"", "`version` is none of"),
        ] {
            let (at, error) =
                parse_manifest(&format!("[package]\n{line}\n")).expect_err("should not parse");
            assert_eq!(at, 2, "{line}");
            assert!(error.contains(message), "{line}: {error}");
        }
        assert!(parse_manifest("[package]\nname = \"a\"\nname = \"a\"\n").is_err());
    }

    #[test]
    fn changes_only_the_line_of_a_package() {
        let text = "# top\n[dependencies] # all\n# about a\na = { path = \"a\" }\n\n[package]\nname = \"b\"\n";
        assert_eq!(
            with_dependency(text, "b", Some("b = 1")),
            "# top\n[dependencies] # all\n# about a\na = { path = \"a\" }\nb = 1\n\n[package]\nname = \"b\"\n"
        );
        assert_eq!(
            with_dependency(text, "a", Some("a = 1")),
            text.replace("{ path = \"a\" }", "1")
        );
        assert_eq!(
            with_dependency(text, "a", None),
            text.replace("a = { path = \"a\" }\n", "")
        );
        assert_eq!(
            with_dependency("[package]\r\n", "a", Some("a = 1")),
            "[package]\r\n\r\n[dependencies]\r\na = 1\r\n"
        );
    }
}
