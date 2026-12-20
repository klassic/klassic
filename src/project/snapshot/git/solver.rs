//! Shared requirements are solved in the application's single module namespace.
//! Only the root chooses repositories. A tag can introduce more constraints,
//! so trying the highest version independently for each package is insufficient.
use super::{
    MANIFEST, Release, download_with_tags, field, git, install, read, save, source_path, spec,
};
use crate::project::{valid_name, visit};
use semver::{Version, VersionReq};
use std::{
    collections::{BTreeMap, BTreeSet},
    path::{Path, PathBuf},
};
use toml_edit::{DocumentMut, Item, Table, value};

type Graph = BTreeMap<String, DocumentMut>;
type Bounds = BTreeMap<String, Vec<(String, VersionReq)>>;

fn table<'a>(doc: &'a DocumentMut, key: &str) -> Result<Option<&'a Table>, String> {
    doc.get(key)
        .map(|t| t.as_table().ok_or_else(|| format!("expected [{key}]")))
        .transpose()
}

fn version(doc: &DocumentMut) -> Option<&str> {
    doc.get("klassic-git")
        .or_else(|| doc.get("package"))?
        .get("version")?
        .as_str()
}

fn bounds(graph: &Graph) -> Result<Bounds, String> {
    let mut result = Bounds::new();
    for (parent, doc) in graph {
        let Some(requirements) = table(doc, "requires")? else {
            continue;
        };
        for (name, item) in requirements {
            if !valid_name(name) {
                return Err(format!("invalid package name {name} in {parent}"));
            }
            let req = VersionReq::parse(
                item.as_str()
                    .ok_or_else(|| format!("{parent} requires a version string for {name}"))?,
            )
            .map_err(|e| format!("{parent} requires {name}: {e}"))?;
            let label = version(doc).map_or_else(|| parent.clone(), |v| format!("{parent}@{v}"));
            result
                .entry(name.to_owned())
                .or_default()
                .push((label, req));
        }
    }
    Ok(result)
}

fn describe(name: &str, reqs: &[(String, VersionReq)]) -> String {
    reqs.iter()
        .map(|(parent, req)| format!("{parent} requires {name} {req}"))
        .collect::<Vec<_>>()
        .join("; ")
}

fn check_cycles(
    name: &str,
    graph: &Graph,
    stack: &mut Vec<String>,
    seen: &mut BTreeSet<String>,
) -> Result<(), String> {
    if stack.iter().any(|s| s == name) {
        return Err(format!(
            "dependency cycle: {} -> {name}",
            stack.join(" -> ")
        ));
    }
    if !seen.insert(name.to_owned()) {
        return Ok(());
    }
    let Some(doc) = graph.get(name) else {
        return Ok(());
    };
    stack.push(name.to_owned());
    for key in ["dependencies", "requires"] {
        if let Some(deps) = table(doc, key)? {
            for (target, _) in deps {
                check_cycles(target, graph, stack, seen)?;
            }
        }
    }
    stack.pop();
    Ok(())
}

fn inspect(root: &str, graph: &Graph) -> Result<Bounds, String> {
    let mut pending = bounds(graph)?;
    check_cycles(root, graph, &mut vec![], &mut BTreeSet::new())?;
    for (name, reqs) in &pending {
        if let Some(pkg) = graph.get(name) {
            let v = version(pkg).ok_or_else(|| {
                format!("{name} has no package.version; {}", describe(name, reqs))
            })?;
            let v = Version::parse(v).map_err(|e| format!("{name}: {e}"))?;
            if !reqs.iter().all(|(_, r)| r.matches(&v)) {
                return Err(format!(
                    "version conflict for {name}@{v}: {}",
                    describe(name, reqs)
                ));
            }
        }
    }
    pending.retain(|name, _| !graph.contains_key(name));
    Ok(pending)
}

pub fn validate_requirements(root: &str, paths: &BTreeMap<String, PathBuf>) -> Result<(), String> {
    let graph = paths
        .iter()
        .map(|(name, path)| {
            let mut doc = read(&path.join(MANIFEST))?;
            if name != root {
                strip_choices(&mut doc);
            }
            Ok((name.clone(), doc))
        })
        .collect::<Result<Graph, String>>()?;
    if let Some((name, reqs)) = inspect(root, &graph)?.first_key_value() {
        return Err(format!("{}; run klassic resolve", describe(name, reqs)));
    }
    if let Some(deps) = table(&graph[root], "dependencies")? {
        let requirements = bounds(&graph)?;
        for (name, item) in deps {
            if managed(item) && !requirements.contains_key(name) {
                return Err(format!(
                    "unused resolved package {name}; run klassic resolve"
                ));
            }
            if managed(item)
                && graph[root]
                    .get("sources")
                    .and_then(|s| s.get(name))
                    .and_then(Item::as_str)
                    != Some(field(item, "git")?)
            {
                return Err(format!("source changed for {name}; run klassic resolve"));
            }
        }
    }
    Ok(())
}

pub fn managed(item: &Item) -> bool {
    item.get("resolved").and_then(Item::as_bool) == Some(true)
}

pub fn strip_choices(doc: &mut DocumentMut) {
    if let Some(deps) = doc.get_mut("dependencies").and_then(Item::as_table_mut) {
        deps.retain(|_, v| !managed(v));
    }
}

#[derive(Default)]
struct Solver {
    tags: BTreeMap<String, String>,
    candidates: BTreeMap<(String, Version), Release>,
}

type Choices = BTreeMap<String, Version>;

enum Failure {
    Conflict(String),
    // A network or filesystem failure is not evidence against a candidate.
    Fatal(String),
}

impl From<String> for Failure {
    fn from(e: String) -> Self {
        Self::Fatal(e)
    }
}

impl Solver {
    fn solve(
        &mut self,
        root: &str,
        graph: &Graph,
        chosen: &Choices,
    ) -> Result<(Choices, Bounds), Failure> {
        let pending = inspect(root, graph).map_err(Failure::Conflict)?;
        let Some((name, reqs)) = pending.first_key_value() else {
            return Ok((chosen.clone(), bounds(graph)?));
        };
        let url = table(&graph[root], "sources")?
            .and_then(|s| s.get(name))
            .and_then(Item::as_str)
            .ok_or_else(|| {
                Failure::Conflict(format!(
                    "{}; missing [sources] entry for {name}",
                    describe(name, reqs)
                ))
            })?;
        if !self.tags.contains_key(name) {
            let source = source_path(url)?;
            let tags = git(
                Path::new("."),
                &["ls-remote", "--tags", "--refs", "--", &source],
            )?;
            self.tags.insert(name.clone(), tags);
        }
        let available = self.tags[name]
            .lines()
            .filter_map(|line| {
                let tag = line.split_once("\trefs/tags/")?.1;
                Version::parse(tag.strip_prefix('v').unwrap_or(tag)).ok()
            })
            .collect::<BTreeSet<_>>();
        let mut errors = vec![];
        for v in available
            .iter()
            .rev()
            .filter(|v| reqs.iter().all(|(_, r)| r.matches(v)))
        {
            let key = (name.clone(), v.clone());
            if !self.candidates.contains_key(&key) {
                let mut release =
                    download_with_tags(url, &format!("={v}"), None, Some(&self.tags[name]))?;
                if release.name != *name {
                    return Err(Failure::Fatal(format!(
                        "expected {name}, found {}",
                        release.name
                    )));
                }
                let manifest = &mut release.packages.get_mut(name).unwrap().manifest;
                manifest["klassic-git"] = Item::Table(Table::new());
                manifest["klassic-git"]["version"] = value(v.to_string());
                self.candidates.insert(key.clone(), release);
            }
            let release = &self.candidates[&key];
            if let Some(other) = release.packages.keys().find(|p| graph.contains_key(*p)) {
                errors.push(format!("{name}@{v} bundles duplicate package {other}"));
                continue;
            }
            let mut next = graph.clone();
            next.extend(
                release
                    .packages
                    .iter()
                    .map(|(n, p)| (n.clone(), p.manifest.clone())),
            );
            let mut choices = chosen.clone();
            choices.insert(name.clone(), v.clone());
            match self.solve(root, &next, &choices) {
                Err(Failure::Conflict(e)) => errors.push(format!("{name}@{v}: {e}")),
                other => return other,
            }
        }
        let reason = if errors.is_empty() {
            format!(
                "available tags: {}",
                available
                    .iter()
                    .map(ToString::to_string)
                    .collect::<Vec<_>>()
                    .join(", ")
            )
        } else {
            errors.join("\n  ")
        };
        Err(Failure::Conflict(format!(
            "no compatible release for {name}: {}\n  {reason}",
            describe(name, reqs)
        )))
    }
}

pub fn resolve_packages() -> Result<(), String> {
    let file = Path::new(MANIFEST);
    let mut doc = read(file)?;
    let original = doc.to_string();
    let root = field(doc.get("package").ok_or("missing [package]")?, "name")?.to_owned();
    if !valid_name(&root) {
        return Err("invalid package.name".into());
    }
    let mut paths = BTreeMap::new();
    let here = Path::new(".").canonicalize().map_err(|e| e.to_string())?;
    let mut roots = vec![];
    if let Some(deps) = table(&doc, "dependencies")? {
        for (key, item) in deps {
            if managed(item) {
                continue;
            }
            let path = match item.as_str() {
                Some(path) => path,
                None => field(item, "path")?,
            };
            let actual = visit(
                Path::new(path),
                &mut vec![here.clone()],
                &mut roots,
                &mut paths,
            )?;
            if actual != key || paths.contains_key(&root) {
                return Err(format!("package conflict for {key}"));
            }
        }
        strip_choices(&mut doc);
    } else {
        doc["dependencies"] = Item::Table(Table::new());
    }
    let mut graph = Graph::new();
    for (name, path) in paths {
        let mut manifest = read(&path.join(MANIFEST))?;
        strip_choices(&mut manifest);
        graph.insert(name, manifest);
    }
    graph.insert(root.clone(), doc.clone());
    let mut solver = Solver::default();
    let (choices, requirements) = solver
        .solve(&root, &graph, &Choices::new())
        .map_err(|err| match err {
            Failure::Conflict(e) | Failure::Fatal(e) => e,
        })?;
    let previous = Path::new("klassic.lock");
    let lock = previous
        .try_exists()
        .map_err(|e| e.to_string())?
        .then(|| read(previous))
        .transpose()?;
    for (name, v) in choices {
        let release = solver
            .candidates
            .get_mut(&(name.clone(), v.clone()))
            .unwrap();
        let url = doc["sources"][&name].as_str().unwrap();
        if let Some(pin) = lock
            .as_ref()
            .and_then(|d| d.get("packages"))
            .and_then(|p| p.get(&name))
            && pin.get("git").and_then(Item::as_str) == Some(url)
            && field(pin, "version")? == v.to_string()
            && field(pin, "commit")? != release.commit
        {
            return Err(format!("release {name}@{v} moved to a different commit"));
        }
        let mut requirement = requirements[&name]
            .iter()
            .flat_map(|(_, r)| r.comparators.iter().map(ToString::to_string))
            .collect::<BTreeSet<_>>()
            .into_iter()
            .collect::<Vec<_>>()
            .join(", ");
        if requirement.is_empty() {
            requirement = "*".into();
        } else if VersionReq::parse(&requirement).is_err() {
            // A single serialized version requirement has a parser limit.
            // Keep all original parent constraints in the lock regardless.
            requirement = format!("={v}");
        }
        let mut entry = spec(url, &requirement, release);
        entry["resolved"] = value(true);
        install(release)?;
        doc["dependencies"][&name] = entry;
        println!("Selected {name} {v}");
    }
    save(file, &doc.to_string())?;
    if let Err(e) = super::super::lock(false) {
        save(file, &original)?;
        return Err(e);
    }
    Ok(())
}
