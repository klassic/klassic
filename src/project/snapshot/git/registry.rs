//! A reviewed release index. Search and version selection read a local
//! snapshot. Fetching a package always uses an indexed commit directly.
use super::{download, git, save, source_path};
use crate::project::valid_name;
use semver::Version;
use sha2::{Digest, Sha256};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    path::Path,
};
use toml_edit::{DocumentMut, Item, Table, value};

pub(super) const FILE: &str = "klassic.registry.toml";
const HEADER: &str = "# Synced by klassic registry sync from ";

pub(super) struct Package {
    pub git: String,
    description: String,
    pub releases: BTreeMap<Version, String>,
    yanked: BTreeSet<Version>,
}

impl Package {
    pub fn available(&self) -> impl DoubleEndedIterator<Item = &Version> {
        self.releases.keys().filter(|v| !self.yanked.contains(*v))
    }
}

pub(super) type Index = BTreeMap<String, Package>;

fn parse(text: &str, remote: bool) -> Result<Index, String> {
    let doc = text
        .parse::<DocumentMut>()
        .map_err(|e| format!("{FILE}: {e}"))?;
    if doc.get("format").and_then(Item::as_integer) != Some(1) {
        return Err(format!("{FILE}: expected format = 1"));
    }
    let packages = doc
        .get("packages")
        .and_then(Item::as_table)
        .ok_or("expected [packages]")?;
    let mut index = Index::new();
    for (name, item) in packages {
        if !valid_name(name) {
            return Err(format!("invalid registry name {name}"));
        }
        let url = super::field(item, "git")?;
        if url.starts_with("https://") {
            source_path(url)?;
        } else if remote
            || !(url.starts_with("./") || url.starts_with("../"))
            || url.contains(['\\', ':'])
            || url.chars().any(char::is_control)
        {
            return Err(format!(
                "{name}: use HTTPS in shared indexes or a relative ./ or ../ Git path in a local index"
            ));
        }
        let description = match item.get("description") {
            None => String::new(),
            Some(d) => d
                .as_str()
                .filter(|s| !s.chars().any(char::is_control))
                .ok_or_else(|| format!("{name}: expected single-line description"))?
                .to_owned(),
        };
        let mut releases = BTreeMap::new();
        for (v, sha) in item
            .get("releases")
            .and_then(Item::as_table)
            .ok_or_else(|| format!("{name}: expected [packages.{name}.releases]"))?
        {
            let ver = Version::parse(v).map_err(|e| format!("{name} {v}: {e}"))?;
            let commit = sha
                .as_str()
                .filter(|s| s.len() == 40 && s.bytes().all(|c| c.is_ascii_hexdigit()))
                .ok_or_else(|| format!("{name} {v}: expected a full Git commit ID"))?;
            releases.insert(ver, commit.to_ascii_lowercase());
        }
        if releases.is_empty() {
            return Err(format!("no releases for {name}"));
        }
        let mut yanked = BTreeSet::new();
        if let Some(list) = item.get("yanked") {
            for v in list
                .as_array()
                .ok_or_else(|| format!("{name}: expected a yanked array"))?
            {
                let v = Version::parse(v.as_str().unwrap_or_default())
                    .map_err(|e| format!("{name}: invalid yanked version: {e}"))?;
                if !releases.contains_key(&v) {
                    return Err(format!("unknown yanked release {name}@{v}"));
                }
                yanked.insert(v);
            }
        }
        index.insert(
            name.to_owned(),
            Package {
                git: url.to_owned(),
                description,
                releases,
                yanked,
            },
        );
    }
    Ok(index)
}

pub(super) fn load() -> Result<Index, String> {
    let text = fs::read_to_string(FILE)
        .map_err(|e| format!("{FILE}: {e}; run klassic registry sync <git>"))?;
    parse(&text, text.starts_with(&format!("{HEADER}https://")))
}

pub fn check() -> Result<(), String> {
    let index = load()?;
    println!(
        "{} packages, {} releases",
        index.len(),
        index.values().map(|p| p.releases.len()).sum::<usize>()
    );
    Ok(())
}

pub fn search(query: &str) -> Result<(), String> {
    let query = query.to_lowercase();
    for (name, p) in load()? {
        if name.to_lowercase().contains(&query) || p.description.to_lowercase().contains(&query) {
            let Some(latest) = p
                .available()
                .rev()
                .find(|v| v.pre.is_empty())
                .or_else(|| p.available().next_back())
            else {
                continue;
            };
            println!("{name}\t{latest}\t{}", p.description);
        }
    }
    Ok(())
}

pub fn info(name: &str) -> Result<(), String> {
    let index = load()?;
    let p = index
        .get(name)
        .ok_or_else(|| format!("unknown registry package {name}"))?;
    println!("{name}\n{}\n{}", p.description, p.git);
    for (v, sha) in p.releases.iter().rev() {
        let status = if p.yanked.contains(v) { "\tyanked" } else { "" };
        println!("{v}\t{sha}{status}")
    }
    Ok(())
}

pub fn sync(url: &str) -> Result<(), String> {
    if url.chars().any(char::is_control) {
        return Err("invalid index URL".into());
    }
    let source = source_path(url)?;
    let file = Path::new(FILE);
    let prefix = format!("{HEADER}{url}");
    let previous = if file.try_exists().map_err(|e| e.to_string())? {
        let text = fs::read_to_string(file).map_err(|e| e.to_string())?;
        if text.lines().next() != Some(&prefix) {
            return Err(format!("refusing to overwrite {FILE} from another source"));
        }
        let normalized = text.replace("\r\n", "\n");
        let mut lines = normalized.splitn(4, '\n');
        let checksum = lines.nth(2).unwrap_or_default();
        let body = lines.next().unwrap_or_default();
        if checksum != format!("# SHA256 {:x}", Sha256::digest(body.as_bytes())) {
            return Err(format!("refusing to overwrite local edits to {FILE}"));
        }
        Some(load()?)
    } else {
        None
    };
    let tmp = tempfile::tempdir().map_err(|e| e.to_string())?;
    git(tmp.path(), &["init", "--bare", "--quiet"])?;
    git(
        tmp.path(),
        &[
            "fetch",
            "--quiet",
            "--depth=1",
            "--no-tags",
            "--",
            &source,
            "HEAD",
        ],
    )?;
    let commit = git(tmp.path(), &["rev-parse", "FETCH_HEAD"])?;
    let text = git(tmp.path(), &["show", &format!("FETCH_HEAD:{FILE}")])?.replace("\r\n", "\n");
    let index = parse(&text, url.starts_with("https://"))?;
    if let Some(old) = previous {
        for (name, before) in &old {
            for version in before.releases.keys() {
                if !index
                    .get(name)
                    .is_some_and(|p| p.releases.contains_key(version))
                {
                    return Err(format!(
                        "registry removed {name}@{version}; mark it yanked instead"
                    ));
                }
            }
        }
        for (name, p) in &index {
            if let Some(before) = old.get(name) {
                if before.git != p.git {
                    return Err(format!("registry source changed for {name}"));
                }
                for (version, sha) in &p.releases {
                    if before.releases.get(version).is_some_and(|old| old != sha) {
                        return Err(format!("registry release {name}@{version} changed commits"));
                    }
                }
            }
        }
    }
    save(
        file,
        &format!(
            "{prefix}\n# Index commit {}\n# SHA256 {:x}\n{text}",
            commit.trim(),
            Sha256::digest(text.as_bytes())
        ),
    )?;
    println!("Synced {} packages at {}", index.len(), commit.trim());
    Ok(())
}

pub fn entry(url: &str, version: &str) -> Result<(), String> {
    let v = Version::parse(version).map_err(|e| e.to_string())?;
    let release = download(url, &format!("={v}"), None)?;
    if release.version != v {
        return Err(format!("expected {v}, found {}", release.version));
    }
    let mut doc = DocumentMut::new();
    doc["format"] = value(1);
    doc["packages"] = Item::Table(Table::new());
    let name = &release.name;
    doc["packages"][name] = Item::Table(Table::new());
    let item = &mut doc["packages"][name];
    item["git"] = value(url);
    if let Some(desc) = release.packages[name].manifest["package"]
        .get("description")
        .and_then(Item::as_str)
    {
        item["description"] = value(desc);
    }
    item["releases"] = Item::Table(Table::new());
    item["releases"][version] = value(release.commit);
    let text = doc.to_string();
    parse(&text, false)?;
    print!("{text}");
    Ok(())
}
