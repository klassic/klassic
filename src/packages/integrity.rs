//! Keep a local checksum of each fresh Git checkout, outside the checkout.
//! This detects edits to cached files as long as the checksum itself is
//! intact. The lock file still determines which commit to use.

use std::fs;
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};

use klassic_native::sha256;

/// The packages and checksums directories are siblings in the project store.
fn checksum_file(directory: &Path) -> PathBuf {
    directory
        .parent()
        .expect("a package is in the store")
        .with_file_name("checksums")
        .join(directory.file_name().expect("a package has a name"))
        .with_extension("sha256")
}

fn problem(directory: &Path, reason: impl std::fmt::Display) -> String {
    format!(
        "cannot verify the cached checkout at {}: {reason}\n  \
         help: move this directory aside to keep any changes, then run `klassic fetch`",
        directory.display()
    )
}

/// Check the entry itself, including a dangling link, before deciding
/// whether a new checkout can be put in its place.
fn present(directory: &Path) -> io::Result<bool> {
    match fs::symlink_metadata(directory) {
        Ok(metadata) if metadata.is_dir() => Ok(true),
        Ok(_) => Err(io::Error::other("expected a package directory")),
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(false),
        Err(error) => Err(error),
    }
}

/// Missing checkouts and those from before checksums need a fresh fetch.
/// A mismatch must stop resolution before any cached manifest is read.
pub(super) fn verified(directory: &Path, commit: &str) -> Result<bool, String> {
    let report = |error| problem(directory, error);
    if !present(directory).map_err(report)? {
        return Ok(false);
    }
    let file = checksum_file(directory);
    // A full commit, one space, a hexadecimal SHA-256 and a newline.
    let length = (commit.len() + 1 + 64 + 1) as u64;
    match fs::symlink_metadata(&file) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(false),
        Err(error) => return Err(report(error)),
        Ok(info) if !info.is_file() || info.len() != length => {
            return Err(problem(directory, "invalid checksum file"));
        }
        Ok(_) => {}
    }
    let expected = fs::read_to_string(file).map_err(report)?;
    check_against(directory, commit, &expected)?;
    Ok(true)
}

fn check_against(directory: &Path, commit: &str, expected: &str) -> Result<(), String> {
    if checksum(directory, commit).map_err(|error| problem(directory, error))? != expected {
        return Err(problem(
            directory,
            "the files differ from the fetched package",
        ));
    }
    Ok(())
}

/// Publish a complete checkout. An older cache may be adopted only after
/// comparison with the freshly fetched commit. Never overwrite local edits.
pub(super) fn install(work: &Path, directory: &Path, commit: &str) -> Result<(), String> {
    let report = |error| problem(directory, error);
    let expected = checksum(work, commit)
        .map_err(|error| format!("cannot checksum the fresh checkout: {error}"))?;
    if present(directory).map_err(report)? {
        check_against(directory, commit, &expected)?;
    } else {
        fs::rename(work, directory).map_err(report)?;
    }
    // If interrupted before the rename, the next fetch can verify the
    // directory again. Readers never see a partial checksum.
    let file = checksum_file(directory);
    fs::create_dir_all(file.parent().expect("the checksums directory")).map_err(report)?;
    let temporary = file.with_extension(format!("{}.tmp", std::process::id()));
    let mut output = fs::File::create_new(&temporary).map_err(report)?;
    let written = output.write_all(expected.as_bytes());
    drop(output);
    let result = written.and_then(|()| fs::rename(&temporary, file));
    if result.is_err() {
        let _ = fs::remove_file(&temporary);
    }
    result.map_err(report)
}

fn checksum(directory: &Path, commit: &str) -> io::Result<String> {
    let root = directory.canonicalize()?;
    let hash = tree(directory, &root)?;
    let hex: String = hash.iter().map(|byte| format!("{byte:02x}")).collect();
    // The checkout directory name abbreviates the commit. Bind the
    // checksum to the full identifier from the lock file.
    Ok(format!("{commit} {hex}\n"))
}

/// Each directory lists its children in name order. Lengths separate names
/// and the kind byte distinguishes a file, a link and a subdirectory.
fn tree(directory: &Path, root: &Path) -> io::Result<[u8; 32]> {
    if !fs::symlink_metadata(directory)?.is_dir() {
        return Err(io::Error::other("expected a package directory"));
    }
    let mut entries = fs::read_dir(directory)?.collect::<io::Result<Vec<_>>>()?;
    entries.sort_unstable_by_key(|entry| entry.file_name());
    let mut bytes = Vec::new();
    for entry in entries {
        let path = entry.path();
        let name = entry.file_name();
        let name = name.as_encoded_bytes();
        bytes.extend_from_slice(&(name.len() as u64).to_le_bytes());
        bytes.extend_from_slice(name);
        let kind = entry.file_type()?;
        let (tag, hash) = if kind.is_dir() {
            (b'd', tree(&path, root)?)
        } else if kind.is_file() {
            (b'f', contents(&path)?)
        } else if kind.is_symlink() {
            // A link within the checkout points at files checked elsewhere
            // in the same tree. Never follow it during traversal.
            let target = path.read_link()?;
            if target.is_absolute() || !path.canonicalize()?.starts_with(root) {
                return Err(io::Error::other(format!(
                    "link outside package: {}",
                    path.display()
                )));
            }
            (b'l', sha256(target.as_os_str().as_encoded_bytes()))
        } else {
            return Err(io::Error::other(format!(
                "unsupported file: {}",
                path.display()
            )));
        };
        bytes.push(tag);
        bytes.extend_from_slice(&hash);
    }
    Ok(sha256(&bytes))
}

/// Hash fixed-size chunks so that packages can also contain large assets.
fn contents(path: &Path) -> io::Result<[u8; 32]> {
    let mut file = fs::File::open(path)?;
    let mut chunks = Vec::new();
    let mut buffer = Vec::new();
    loop {
        buffer.clear();
        let mut chunk = (&mut file).take(1024 * 1024);
        if chunk.read_to_end(&mut buffer)? == 0 {
            break;
        }
        chunks.extend_from_slice(&sha256(&buffer));
    }
    Ok(sha256(&chunks))
}
