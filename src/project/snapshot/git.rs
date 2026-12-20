use super::super::{MANIFEST, save};
use super::{copy_package, load_graph, redirect};
use semver::{Version, VersionReq};
use std::{fs, path::Path, process::Command};
use toml_edit::{DocumentMut, InlineTable, Item, Table, value};
pub mod registry;
mod solver;
pub use solver::{add_named, remove_named};
pub use solver::{managed, resolve_packages, strip_choices, validate_requirements};

fn read(path: &Path) -> Result<DocumentMut, String> {
    fs::read_to_string(path)
        .map_err(|e| format!("{}: {e}", path.display()))?
        .parse()
        .map_err(|e: toml_edit::TomlError| e.to_string())
}

fn field<'a>(item: &'a Item, key: &str) -> Result<&'a str, String> {
    item.get(key)
        .and_then(Item::as_str)
        .filter(|v| !v.is_empty())
        .ok_or_else(|| format!("missing Git dependency field {key}"))
}

fn matches_version(requirement: &str, version: &str) -> Result<Version, String> {
    let req = VersionReq::parse(requirement).map_err(|e| e.to_string())?;
    let v = Version::parse(version).map_err(|e| e.to_string())?;
    if !req.matches(&v) {
        return Err(format!("version {v} is outside {req}"));
    }
    Ok(v)
}

pub fn validate_spec(name: &str, spec: &Item, dir: &Path) -> Result<(), String> {
    field(spec, "git")?;
    let dep = read(&dir.join(MANIFEST))?;
    let pin = dep
        .get("klassic-git")
        .ok_or_else(|| format!("{name} lacks a Git pin"))?;
    matches_version(field(spec, "version")?, field(pin, "version")?)?;
    let path = field(spec, "path")?;
    if path.starts_with("packages/") && path != format!("packages/{}/{name}", field(pin, "commit")?)
    {
        return Err(format!("commit mismatch for {name}"));
    }
    Ok(())
}

struct Release {
    name: String,
    version: Version,
    commit: String,
    packages: std::collections::BTreeMap<String, super::Package>,
    _checkout: tempfile::TempDir,
}

fn git(dir: &Path, args: &[&str]) -> Result<String, String> {
    let result = Command::new("git")
        .current_dir(dir)
        .env("GIT_TERMINAL_PROMPT", "0")
        .env("GIT_ALLOW_PROTOCOL", "https:file")
        .args(args)
        .output()
        .map_err(|e| format!("git: {e}"))?;
    if !result.status.success() {
        return Err(format!(
            "git {}: {}",
            args[0],
            String::from_utf8_lossy(&result.stderr).trim()
        ));
    }
    String::from_utf8(result.stdout).map_err(|e| format!("git: {e}"))
}

fn resolve<'a>(tags: &'a str, req: &VersionReq) -> Result<(Version, &'a str, &'a str), String> {
    tags.lines()
        .filter_map(|line| {
            let (oid, reference) = line.split_once('\t')?;
            let tag = reference.strip_prefix("refs/tags/")?;
            let version = Version::parse(tag.strip_prefix('v').unwrap_or(tag)).ok()?;
            req.matches(&version).then_some((version, reference, oid))
        })
        .max()
        .ok_or_else(|| format!("no Git release tag matches {req}"))
}

#[test]
fn version_ranges_respect_zero_major_and_prerelease_boundaries() {
    let tags = [
        "0.2.3",
        "0.2.9",
        "0.3.0",
        "1.2.3",
        "1.2.4",
        "1.2.9",
        "1.3.0",
        "1.4.0",
        "1.5.0",
        "1.12.0",
        "1.13.0-beta.1",
        "2.0.0",
    ]
    .map(|v| format!("oid\trefs/tags/v{v}"))
    .join("\n");
    for (req, expected) in [
        ("^0.2.3", "0.2.9"),
        ("^1.2", "1.12.0"),
        ("~1.2.3", "1.2.9"),
        ("=1.2.3", "1.2.3"),
        (">=1.2, <1.5", "1.4.0"),
        ("=1.13.0-beta.1", "1.13.0-beta.1"),
    ] {
        assert_eq!(
            resolve(&tags, &VersionReq::parse(req).unwrap())
                .unwrap()
                .0
                .to_string(),
            expected
        );
    }
}

fn source_path(url: &str) -> Result<String, String> {
    if let Some(rest) = url.strip_prefix("https://") {
        if rest.contains(['@', '?', '#']) || rest.chars().any(char::is_whitespace) {
            return Err("use a plain HTTPS repository URL without credentials".into());
        }
        Ok(url.to_owned())
    } else {
        if !Path::new(url).is_dir() {
            return Err("expected HTTPS URL or local Git directory".into());
        }
        let local = std::path::absolute(url).map_err(|e| e.to_string())?;
        Ok(local
            .to_str()
            .ok_or("expected UTF-8 repository path")?
            .to_owned())
    }
}

pub fn outdated() -> Result<(), String> {
    super::lock(true)?;
    let doc = read(Path::new(MANIFEST))?;
    let lock = read(Path::new("klassic.lock"))?;
    println!("Package\tCurrent\tAllowed\tLatest stable");
    if let Some(deps) = doc.get("dependencies").and_then(Item::as_table) {
        for (name, item) in deps {
            if !item.is_inline_table() {
                continue;
            }
            let tags = if item.get("registry").and_then(Item::as_bool) == Some(true) {
                let index = registry::load()?;
                let package = index
                    .get(name)
                    .ok_or_else(|| format!("{name} is missing from the index"))?;
                if package.git != field(item, "git")? {
                    return Err(format!("registry source changed for {name}"));
                }
                package
                    .available()
                    .map(|v| format!("{}\trefs/tags/{v}\n", package.releases[v]))
                    .collect()
            } else {
                let source = source_path(field(item, "git")?)?;
                git(
                    Path::new("."),
                    &["ls-remote", "--tags", "--refs", "--", &source],
                )?
            };
            let req = VersionReq::parse(field(item, "version")?).map_err(|e| e.to_string())?;
            let current = field(&lock["packages"][name], "version")?;
            let best = |constraint| {
                resolve(&tags, constraint)
                    .map(|(v, _, _)| v.to_string())
                    .unwrap_or_else(|_| "-".into())
            };
            println!(
                "{name}\t{current}\t{}\t{}",
                best(&req),
                best(&VersionReq::STAR)
            );
        }
    }
    Ok(())
}

fn download(url: &str, requirement: &str, pinned: Option<(&str, &str)>) -> Result<Release, String> {
    download_with_tags(url, requirement, pinned, None)
}

fn download_with_tags(
    url: &str,
    requirement: &str,
    pinned: Option<(&str, &str)>,
    tags: Option<&str>,
) -> Result<Release, String> {
    let req =
        VersionReq::parse(requirement).map_err(|e| format!("invalid version requirement: {e}"))?;
    let path = source_path(url)?;
    let source = path.as_str();
    let tmp = tempfile::tempdir().map_err(|e| e.to_string())?;
    git(tmp.path(), &["init", "--quiet", "repo"])?;
    let repo = tmp
        .path()
        .join("repo")
        .canonicalize()
        .map_err(|e| e.to_string())?;
    let (version, commit) = if let Some((ver, oid)) = pinned {
        let v = matches_version(requirement, ver)?;
        if oid.len() != 40 || !oid.bytes().all(|c| c.is_ascii_hexdigit()) {
            return Err("invalid locked Git commit".into());
        }
        git(
            &repo,
            &[
                "fetch",
                "--quiet",
                "--no-tags",
                "--depth=1",
                "--",
                source,
                oid,
            ],
        )?;
        (v, oid.to_owned())
    } else {
        let fetched;
        let tags = if let Some(tags) = tags {
            tags
        } else {
            fetched = git(tmp.path(), &["ls-remote", "--tags", "--refs", "--", source])?;
            &fetched
        };
        let (version, tag, oid) = resolve(tags, &req)?;
        git(
            &repo,
            &[
                "fetch",
                "--quiet",
                "--no-tags",
                "--depth=1",
                "--",
                source,
                &format!("{tag}:{tag}"),
            ],
        )?;
        if git(&repo, &["rev-parse", "--verify", tag])?.trim() != oid {
            return Err(format!(
                "{tag} changed while fetching; retry after checking the release"
            ));
        }
        let commit = git(
            &repo,
            &["rev-parse", "--verify", &format!("{tag}^{{commit}}")],
        )?;
        (version, commit.trim().to_owned())
    };
    let commit = commit.as_str();
    // Refuse symlinks and gitlinks before materializing anything. Packages
    // must bring their entire dependency graph inside the tagged tree.
    let tree = git(&repo, &["ls-tree", "-r", commit])?;
    if tree
        .lines()
        .any(|line| !line.starts_with("100644 ") && !line.starts_with("100755 "))
    {
        return Err("Git packages must not contain symlinks or submodules".into());
    }
    git(&repo, &["checkout", "--detach", "--quiet", commit])?;
    let (root, packages) = load_graph(&repo, Some(&repo))?;
    let declared = packages[&root].manifest["package"].get("version");
    if let Some(field) = declared
        && field.as_str() != Some(&version.to_string())
    {
        return Err(format!("package.version does not match tag {version}"));
    }
    Ok(Release {
        name: root,
        version,
        commit: commit.to_string(),
        packages,
        _checkout: tmp,
    })
}

// A previous checkout may still exist after a rollback. Reuse it only
// if the entire tree still matches the fresh export, including manifests.
fn same_tree(a: &Path, b: &Path) -> std::io::Result<bool> {
    let left = a.symlink_metadata()?;
    let right = b.symlink_metadata()?;
    if left.is_file() && right.is_file() {
        return Ok(fs::read(a)? == fs::read(b)?);
    }
    if !left.is_dir() || !right.is_dir() {
        return Ok(false);
    }
    let names = |dir: &Path| -> std::io::Result<std::collections::BTreeSet<_>> {
        fs::read_dir(dir)?
            .map(|entry| entry.map(|e| e.file_name()))
            .collect()
    };
    let entries = names(a)?;
    if entries != names(b)? {
        return Ok(false);
    }
    for entry in entries {
        if !same_tree(&a.join(&entry), &b.join(&entry))? {
            return Ok(false);
        }
    }
    Ok(true)
}

fn install(release: &mut Release) -> Result<(), String> {
    let Release {
        name: root,
        version,
        commit,
        packages,
        ..
    } = release;
    let commit = commit.as_str();
    let parent = Path::new("packages");
    if let Err(e) = fs::create_dir(parent)
        && e.kind() != std::io::ErrorKind::AlreadyExists
    {
        return Err(format!("packages: {e}"));
    }
    if !parent
        .symlink_metadata()
        .map_err(|e| e.to_string())?
        .is_dir()
    {
        return Err("packages must be a directory without symlinks".into());
    }
    let staging = tempfile::tempdir_in(parent).map_err(|e| e.to_string())?;
    for (name, package) in packages {
        redirect(package, "..");
        if name == root {
            package.manifest["klassic-git"] = Item::Table(Table::new());
            package.manifest["klassic-git"]["commit"] = value(commit);
            package.manifest["klassic-git"]["version"] = value(version.to_string());
        }
        copy_package(package, &staging.path().join(name)).map_err(|e| format!("{name}: {e}"))?;
    }
    let target = parent.join(commit);
    if target.try_exists().map_err(|e| e.to_string())? {
        if same_tree(staging.path(), &target).map_err(|e| e.to_string())? {
            return Ok(());
        }
        return Err(format!(
            "{} differs from the release; refusing to overwrite it",
            target.display()
        ));
    }
    fs::rename(staging.path(), &target).map_err(|e| e.to_string())?;
    let _ = staging.keep();
    Ok(())
}

fn spec(url: &str, requirement: &str, release: &Release) -> Item {
    let mut table = InlineTable::new();
    table.insert("git", url.into());
    table.insert("version", requirement.into());
    table.insert(
        "path",
        format!("packages/{}/{}", release.commit, release.name).into(),
    );
    value(table)
}

pub fn add_git(url: &str, requirement: &str) -> Result<(), String> {
    let (_, current) = super::graph()?;
    let path = Path::new(MANIFEST);
    let mut doc = read(path)?;
    let mut release = download(url, requirement, None)?;
    if let Some(name) = release.packages.keys().find(|n| current.contains_key(*n)) {
        return Err(format!("package {name} already exists in this project"));
    }
    if !doc.contains_key("dependencies") {
        doc["dependencies"] = Item::Table(Table::new());
    }
    doc["dependencies"][&release.name] = spec(url, requirement, &release);
    install(&mut release)?;
    save(path, &doc.to_string())?;
    println!(
        "Resolved {} {} ({})",
        release.name, release.version, release.commit
    );
    Ok(())
}

pub fn fetch_locked() -> Result<(), String> {
    let doc = read(Path::new(MANIFEST))?;
    let lock = read(Path::new("klassic.lock"))?;
    if lock.get("format").and_then(Item::as_integer) != Some(1)
        || lock.get("root").and_then(Item::as_str)
            != doc
                .get("package")
                .and_then(|p| p.get("name"))
                .and_then(Item::as_str)
    {
        return Err("wrong lock format or project".into());
    }
    if let Some(deps) = doc.get("dependencies").and_then(Item::as_table) {
        for (name, item) in deps {
            if !item.is_inline_table() {
                continue;
            }
            let pin = lock
                .get("packages")
                .and_then(|p| p.get(name))
                .ok_or_else(|| format!("missing lock entry for {name}"))?;
            let url = field(item, "git")?;
            let req = field(item, "version")?;
            if field(pin, "git")? != url || field(pin, "requirement")? != req {
                return Err(format!(
                    "Git source or version requirement changed for {name}"
                ));
            }
            let path = field(item, "path")?;
            if Path::new(path).exists() {
                continue;
            }
            let commit = field(pin, "commit")?;
            if path != format!("packages/{commit}/{name}") {
                return Err(format!(
                    "expected locked package path for {name}, found {path}"
                ));
            }
            let mut release = download(url, req, Some((field(pin, "version")?, commit)))?;
            if release.name != name {
                return Err(format!("expected package {name}, found {}", release.name));
            }
            for (dep, package) in &release.packages {
                let entry = lock
                    .get("packages")
                    .and_then(|p| p.get(dep))
                    .ok_or_else(|| format!("missing lock entry for {dep}"))?;
                if super::source_hash(package)? != field(entry, "sha256")? {
                    return Err(format!("source hash mismatch for {dep}"));
                }
            }
            install(&mut release)?;
            println!("Restored {name} {commit}");
        }
    }
    super::lock(true)
}

pub fn update(name: &str, requested: Option<&str>) -> Result<(), String> {
    super::lock(true)?;
    let path = Path::new(MANIFEST);
    let mut doc = read(path)?;
    let original = doc.to_string();
    let dep = doc
        .get("dependencies")
        .and_then(|d| d.get(name))
        .filter(|d| d.is_inline_table())
        .ok_or_else(|| format!("no direct Git dependency named {name}"))?;
    let url = field(dep, "git")?;
    let req = requested.unwrap_or(field(dep, "version")?);
    let old_path = Path::new(field(dep, "path")?);
    if !old_path.starts_with("packages") {
        return Err("cannot update a vendored package in place".into());
    }
    if managed(dep) {
        return solver::update_named(name, requested, doc);
    }
    let old = read(&old_path.join(MANIFEST))?;
    let pin = old.get("klassic-git").ok_or("missing Git pin")?;
    let previous = Version::parse(field(pin, "version")?).map_err(|e| e.to_string())?;
    let mut release = download(url, req, None)?;
    if release.name != name {
        return Err(format!("expected {name}, found {}", release.name));
    }
    if requested.is_none() && release.version < previous {
        return Err(format!("refusing implicit downgrade of {name}"));
    }
    if release.commit != field(pin, "commit")? {
        if release.version == previous {
            return Err(format!("release {previous} moved to a different commit"));
        }
        install(&mut release)?;
    } else if release.version != previous {
        return Err("same commit tagged with multiple release versions".into());
    }
    let updated = spec(url, req, &release);
    doc["dependencies"][name] = updated;
    save(path, &doc.to_string())?;
    if let Err(error) = super::lock(false) {
        save(path, &original)?;
        return Err(error);
    }
    println!("{name}: {previous} -> {}", release.version);
    Ok(())
}
