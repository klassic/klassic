//! `klassic.toml`: the packages a program takes modules from, and
//! `klassic fetch`, which brings those from git repositories here.
//!
//! A package is a directory of modules. Building never reaches for the
//! network: a package that has not been fetched is an error that says so.

use std::collections::{BTreeMap, HashSet};
use std::fmt::Write as _;
use std::fs;
use std::path::{Component, Path, PathBuf};
use std::process::Command;

pub const MANIFEST: &str = "klassic.toml";
const LOCK: &str = "klassic.lock";
/// Where `klassic fetch` puts packages, next to the manifest.
const STORE: &str = ".klassic";

/// Where a package comes from.
#[derive(Clone, Debug, PartialEq, Eq)]
enum Origin {
    /// Relative to the manifest that names it.
    Path(PathBuf),
    Git {
        url: String,
        /// A tag, a branch or a commit.
        rev: String,
    },
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Dependency {
    origin: Origin,
    /// The directory in the package that holds its modules.
    directory: PathBuf,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
struct Manifest {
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
}

impl Project {
    /// The project of a file in `directory`: that of the closest manifest in
    /// it or above.
    pub fn around(directory: &Path) -> Result<Option<Self>, String> {
        let directory = std::path::absolute(if directory.as_os_str().is_empty() {
            Path::new(".")
        } else {
            directory
        })
        .map_err(|error| format!("{}: {error}", directory.display()))?;
        let Some(root) = directory
            .ancestors()
            .find(|directory| directory.join(MANIFEST).is_file())
        else {
            return Ok(None);
        };
        Ok(Some(Self {
            root: root.to_path_buf(),
            manifest: read_manifest(root)?,
            lock: Lock::read(root)?,
        }))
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
                    Origin::Git { url, rev } => self
                        .lock
                        .commit(name, url, rev)
                        .map(|commit| self.stored(name, commit))
                        .filter(|directory| directory.is_dir())
                        .ok_or_else(|| {
                            format!("package `{name}` is not here yet; run `klassic fetch`")
                        })?,
                };
                package(name, directory, dependency)
            })
            .collect()
    }

    /// What `name` means: the project's own manifest has the last word, so that
    /// it can settle what two packages want differently.
    fn chosen<'a>(
        &'a self,
        name: &str,
        root: &'a Path,
        dependency: &'a Dependency,
    ) -> (&'a Path, &'a Dependency) {
        match self.manifest.dependencies.get(name) {
            Some(own) => (&self.root, own),
            None => (root, dependency),
        }
    }

    fn stored(&self, name: &str, commit: &str) -> PathBuf {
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
    Ok(Package {
        name: name.to_owned(),
        modules: existing(name, &root.join(&dependency.directory))?,
        root,
    })
}

/// Bring the packages of the project around `directory` here and write down
/// which commits they are. With `update`, look again at what tags and branches
/// stand for.
pub fn fetch(directory: &Path, update: bool) -> Result<(), String> {
    let project = Project::around(directory)?
        .ok_or_else(|| format!("there is no {MANIFEST} here or in a directory above"))?;
    let mut lock = Lock::default();
    let mut seen = HashSet::new();
    let mut waiting = vec![(project.root.clone(), project.manifest.clone())];
    while let Some((root, manifest)) = waiting.pop() {
        for (name, dependency) in &manifest.dependencies {
            let (root, dependency) = project.chosen(name, &root, dependency);
            let directory = match &dependency.origin {
                Origin::Path(path) => existing(name, &root.join(path))?,
                Origin::Git { url, rev } => {
                    let commit = match lock.commit(name, url, rev) {
                        Some(commit) => commit.to_owned(),
                        None => {
                            let locked = project.lock.commit(name, url, rev).filter(|_| !update);
                            project.bring(name, url, rev, locked)?
                        }
                    };
                    let directory = project.stored(name, &commit);
                    lock.add(name, url, rev, &commit);
                    directory
                }
            };
            let package = package(name, directory, dependency)?;
            let identity = fs::canonicalize(&package.root)
                .map_err(|error| format!("{}: {error}", package.root.display()))?;
            if seen.insert(identity) {
                let manifest = read_manifest(&package.root)?;
                waiting.push((package.root, manifest));
            }
        }
    }
    lock.write(&project.root)
}

impl Project {
    /// Make sure that the package is in the store, and return its commit. It
    /// has to be `locked` if that is given.
    fn bring(
        &self,
        name: &str,
        url: &str,
        rev: &str,
        locked: Option<&str>,
    ) -> Result<String, String> {
        if let Some(commit) = locked
            && self.stored(name, commit).is_dir()
        {
            return Ok(commit.to_owned());
        }
        let store = self.root.join(STORE);
        let packages = store.join("packages");
        let report = |error: std::io::Error| format!("{}: {error}", store.display());
        fs::create_dir_all(&packages).map_err(report)?;
        // What is in the store can be fetched again, so git leaves it out.
        fs::write(store.join(".gitignore"), "*\n").map_err(report)?;
        let work = store.join(format!("fetching-{}", std::process::id()));
        let _ = fs::remove_dir_all(&work);
        println!("fetching {name} {rev} from {url}");
        let commit = checkout(&work, &self.root, url, locked.unwrap_or(rev)).and_then(|commit| {
            // A half-copied package must never be taken for a whole one.
            let place = self.stored(name, &commit);
            if !place.is_dir() {
                fs::remove_dir_all(work.join(".git"))
                    .and_then(|()| fs::rename(&work, &place))
                    .map_err(report)?;
            }
            Ok(commit)
        });
        let _ = fs::remove_dir_all(&work);
        commit.map_err(|error| format!("package `{name}`: {error}"))
    }
}

/// Put the files of `rev` into the new directory `work` and return its commit.
/// A relative `url` starts from `root`.
fn checkout(work: &Path, root: &Path, url: &str, rev: &str) -> Result<String, String> {
    fs::create_dir_all(work).map_err(|error| format!("{}: {error}", work.display()))?;
    let url = if url.starts_with("./") || url.starts_with("../") {
        root.join(url).display().to_string()
    } else {
        url.to_owned()
    };
    let git = |arguments: &[&str]| {
        let output = Command::new("git")
            .arg("-C")
            .arg(work)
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
    };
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

/// Which commit each package from git is: name, URL, rev, commit.
#[derive(Debug, Default)]
struct Lock(Vec<[String; 4]>);

impl Lock {
    fn read(root: &Path) -> Result<Self, String> {
        let file = root.join(LOCK);
        if !file.is_file() {
            return Ok(Self::default());
        }
        let text =
            fs::read_to_string(&file).map_err(|error| format!("{}: {error}", file.display()))?;
        let mut entries = Vec::new();
        for (index, line) in text.lines().enumerate() {
            if line.trim().is_empty() || line.starts_with('#') {
                continue;
            }
            let words: Vec<String> = line.split_whitespace().map(str::to_owned).collect();
            match <[String; 4]>::try_from(words) {
                // The name and the commit become the name of a directory.
                Ok(entry) if is_name(&entry[0]) && is_commit(&entry[3]) => entries.push(entry),
                _ => {
                    return Err(format!(
                        "{}:{}: this is not what `klassic fetch` writes",
                        file.display(),
                        index + 1
                    ));
                }
            }
        }
        Ok(Self(entries))
    }

    fn commit(&self, name: &str, url: &str, rev: &str) -> Option<&str> {
        self.0
            .iter()
            .find(|entry| entry[0] == name && entry[1] == url && entry[2] == rev)
            .map(|entry| entry[3].as_str())
    }

    fn add(&mut self, name: &str, url: &str, rev: &str, commit: &str) {
        if self.commit(name, url, rev).is_none() {
            self.0.push([name, url, rev, commit].map(str::to_owned));
        }
    }

    fn write(&mut self, root: &Path) -> Result<(), String> {
        let file = root.join(LOCK);
        if self.0.is_empty() && !file.is_file() {
            return Ok(());
        }
        self.0.sort();
        let mut text = "# Written by `klassic fetch`. Keep it with the sources.\n".to_owned();
        for entry in &self.0 {
            let _ = writeln!(text, "{}", entry.join(" "));
        }
        fs::write(&file, text).map_err(|error| format!("{}: {error}", file.display()))
    }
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

/// The part of TOML that a manifest needs: `[dependencies]`, and one package a
/// line, `name = { key = "value", ... }`. An error comes with its line.
fn parse_manifest(text: &str) -> Result<Manifest, (usize, String)> {
    let mut manifest = Manifest::default();
    let mut in_dependencies = false;
    for (index, line) in text.lines().enumerate() {
        let at = |message: String| (index + 1, message);
        let mut line = Scanner(line);
        line.skip_blanks();
        if line.is_done() {
            continue;
        }
        if line.take('[') {
            line.skip_blanks();
            let table = line.word();
            line.skip_blanks();
            if table != "dependencies" || !line.take(']') || !line.ends() {
                return Err(at(
                    "expected `[dependencies]`, the only table there is".into()
                ));
            }
            in_dependencies = true;
            continue;
        }
        if !in_dependencies {
            return Err(at("expected `[dependencies]` first".into()));
        }
        let name = line.word().to_owned();
        if !is_name(&name) {
            return Err(at("expected the name of a package".into()));
        }
        let dependency = parse_dependency(&mut line).map_err(at)?;
        if manifest
            .dependencies
            .insert(name.clone(), dependency)
            .is_some()
        {
            return Err(at(format!("package `{name}` is here twice")));
        }
    }
    Ok(manifest)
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
        if !["path", "git", "rev", "directory"].contains(&key.as_str()) {
            return Err(format!(
                "`{key}` is none of `path`, `git`, `rev` and `directory`"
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
    let directory = PathBuf::from(values.remove("directory").unwrap_or_default());
    if !directory
        .components()
        .all(|part| matches!(part, Component::Normal(_) | Component::CurDir))
    {
        return Err("`directory` has to lie in the package".into());
    }
    let origin = match (
        values.remove("path"),
        values.remove("git"),
        values.remove("rev"),
    ) {
        (Some(path), None, None) => Origin::Path(path.into()),
        (None, Some(url), Some(rev)) => {
            for (key, value) in [("git", &url), ("rev", &rev)] {
                // Neither may look like an option to git.
                if value.is_empty()
                    || value.starts_with('-')
                    || value.contains(|c: char| c.is_whitespace() || c.is_control())
                {
                    return Err(format!("`{key}` cannot be `{value}`"));
                }
            }
            if rev.contains(':') || rev.starts_with('+') {
                return Err(format!("`rev` cannot be `{rev}`"));
            }
            Origin::Git { url, rev }
        }
        (None, Some(_), None) => {
            return Err("`git` needs a `rev`: a tag, a branch or a commit".into());
        }
        _ => return Err("expected either `path`, or `git` and `rev`".into()),
    };
    Ok(Dependency { origin, directory })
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
                directory: PathBuf::new(),
            }
        );
        assert_eq!(
            manifest.dependencies["text-tools"],
            Dependency {
                origin: Origin::Git {
                    url: "https://example.com/t.git".into(),
                    rev: "v1".into(),
                },
                directory: "src/kl".into(),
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
            ("a = { git = \"y\" }", "needs a `rev`"),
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
            ("a = { version = \"1\" }", "`version` is none of"),
            ("../a = { path = \"x\" }", "the name of a package"),
            ("[package]", "the only table"),
        ] {
            let (at, error) = parse_manifest(&format!("[dependencies]\n{line}\n"))
                .expect_err("manifest should not parse");
            assert_eq!(at, 2, "{line}");
            assert!(error.contains(message), "{line}: {error}");
        }
    }
}
