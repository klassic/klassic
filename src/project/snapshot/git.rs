use super::{copy_package, load_graph, redirect};
use semver::{Version, VersionReq};
use std::{fs, path::Path, process::Command};
use toml_edit::{Item, Table, value};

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

pub fn add_git(url: &str, requirement: &str) -> Result<(), String> {
    let req =
        VersionReq::parse(requirement).map_err(|e| format!("invalid version requirement: {e}"))?;
    let (_, current) = super::graph()?;
    let local;
    let source = if let Some(rest) = url.strip_prefix("https://") {
        if rest.contains(['@', '?', '#']) || rest.chars().any(char::is_whitespace) {
            return Err("use a plain HTTPS repository URL without credentials".into());
        }
        url
    } else {
        if !Path::new(url).is_dir() {
            return Err("expected HTTPS URL or local Git directory".into());
        }
        local = std::path::absolute(url).map_err(|e| e.to_string())?;
        local.to_str().ok_or("expected UTF-8 repository path")?
    };
    let tmp = tempfile::tempdir().map_err(|e| e.to_string())?;
    let tags = git(tmp.path(), &["ls-remote", "--tags", "--refs", "--", source])?;
    let (version, tag, oid) = resolve(&tags, &req)?;
    git(tmp.path(), &["init", "--quiet", "repo"])?;
    let repo = tmp
        .path()
        .join("repo")
        .canonicalize()
        .map_err(|e| e.to_string())?;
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
    let commit = commit.trim();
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
    let (root, mut packages) = load_graph(&repo, Some(&repo))?;
    let declared = packages[&root].manifest["package"].get("version");
    if let Some(field) = declared
        && field.as_str() != Some(&version.to_string())
    {
        return Err(format!("package.version does not match tag {tag}"));
    }
    if let Some(name) = packages.keys().find(|name| current.contains_key(*name)) {
        return Err(format!("package {name} already exists in this project"));
    }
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
    for (name, package) in &mut packages {
        redirect(package, "..");
        if name == &root {
            package.manifest["klassic-git"] = Item::Table(Table::new());
            package.manifest["klassic-git"]["commit"] = value(commit);
            package.manifest["klassic-git"]["version"] = value(version.to_string());
        }
        copy_package(package, &staging.path().join(name)).map_err(|e| format!("{name}: {e}"))?;
    }
    let target = parent.join(commit);
    if target.try_exists().map_err(|e| e.to_string())? {
        return Err(format!(
            "{} already exists; use klassic add packages/{commit}/{root} to reuse it",
            target.display()
        ));
    }
    fs::rename(staging.path(), &target).map_err(|e| e.to_string())?;
    let _ = staging.keep();
    super::super::edit_dependency(&format!("packages/{commit}/{root}"), false)?;
    println!("Resolved {root} {version} ({commit})");
    Ok(())
}
