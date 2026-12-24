//! Files that other programs read and `klassic` has inside: kept in the
//! user's cache, by the version of the compiler.

use std::path::{Path, PathBuf};

/// A file in the cache with this content, written if it is not there.
pub fn file(name: impl AsRef<Path>, content: &str) -> Option<PathBuf> {
    let file = directory()?
        .join("klassic")
        .join(env!("CARGO_PKG_VERSION"))
        .join(name);
    if std::fs::read_to_string(&file).is_ok_and(|text| text == content) {
        return Some(file);
    }
    std::fs::create_dir_all(file.parent()?).ok()?;
    std::fs::write(&file, content).ok()?;
    Some(file)
}

fn directory() -> Option<PathBuf> {
    let variable = |name: &str| std::env::var_os(name).filter(|value| !value.is_empty());
    if cfg!(windows) {
        return variable("LOCALAPPDATA").map(PathBuf::from);
    }
    variable("XDG_CACHE_HOME").map(PathBuf::from).or_else(|| {
        let home = PathBuf::from(variable("HOME")?);
        Some(home.join(if cfg!(target_os = "macos") {
            "Library/Caches"
        } else {
            ".cache"
        }))
    })
}
