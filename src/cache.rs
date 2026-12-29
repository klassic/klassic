//! What earlier runs built, so that a program that has not changed is not
//! compiled again: `klassic file.kl`, `build`, `check` and `test` look here
//! first.
//!
//! An entry holds everything its result depends on, and counts only if all of
//! that is the same: the compiler, its options, the program and the modules it
//! imports, down to the last byte. Nothing has to be told that a file changed.

use std::fs;
use std::hash::Hasher;
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{SystemTime, UNIX_EPOCH};

use klassic_native::{NativeCompilerConfig, UserModuleSource, embedded_files};
use klassic_span::collections::NameHasher;

/// Names another directory for the entries, or is `off`.
pub const CACHE_VARIABLE: &str = "KLASSIC_CACHE";

/// How much the entries may take before the oldest go.
const MOST_BYTES: u64 = 512 * 1024 * 1024;

const MAGIC: &[u8; 16] = b"klassic cache 1\n";
const EXTENSION: &str = "built";

/// What is wanted of a program.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Wanted {
    Executable,
    /// Only whether it can be built.
    Problems,
}

/// What a build that went well has left.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Built {
    /// Empty if only the problems were wanted.
    pub executable: Vec<u8>,
    /// As they are shown.
    pub warnings: String,
}

pub struct Cache {
    directory: PathBuf,
    compiler: String,
    most_bytes: u64,
}

impl Cache {
    /// The one of this user; `None` if it is switched off or has no place.
    pub fn open() -> Option<Self> {
        let directory = match std::env::var_os(CACHE_VARIABLE) {
            Some(name) if name == "off" => return None,
            Some(name) if !name.is_empty() => PathBuf::from(name),
            _ => usual_directory()?,
        };
        Some(Self {
            directory,
            compiler: compiler_identity()?,
            most_bytes: MOST_BYTES,
        })
    }

    /// Everything that the result of building a program depends on.
    pub fn key(
        &self,
        wanted: Wanted,
        name: &str,
        text: &str,
        modules: &[UserModuleSource],
        config: &NativeCompilerConfig,
    ) -> Vec<u8> {
        let options = format!("{wanted:?} {config:?}");
        let mut key = Vec::new();
        let program = [self.compiler.as_str(), &options, name, text];
        let files = embedded_files(name, text, modules);
        let modules = modules
            .iter()
            .flat_map(|module| [module.path.as_str(), &module.source]);
        let texts = program.into_iter().chain(modules).map(str::as_bytes);
        for part in texts.chain(files.iter().map(Vec::as_slice)) {
            // With its length, so that no two lists of parts look the same.
            key.extend((part.len() as u64).to_le_bytes());
            key.extend(part);
        }
        key
    }

    fn file(&self, key: &[u8]) -> PathBuf {
        self.directory
            .join(format!("{:016x}.{EXTENSION}", hash(key)))
    }

    /// What was built for exactly this key.
    pub fn find(&self, key: &[u8]) -> Option<Built> {
        let path = self.file(key);
        let metadata = fs::symlink_metadata(&path).ok()?;
        if !metadata.is_file() || metadata.len() > MOST_BYTES / 4 {
            return None;
        }
        let mut file = fs::File::options()
            .read(true)
            .write(true)
            .open(&path)
            .or_else(|_| fs::File::open(&path))
            .ok()?;
        let mut bytes = Vec::new();
        file.read_to_end(&mut bytes).ok()?;
        let built = decode(&bytes, key)?;
        // The time says what was used last. It does not matter if this fails.
        let _ = file.set_modified(SystemTime::now());
        Some(built)
    }

    /// Keep what was built. A cache that cannot be written is no error: the
    /// next run just builds again.
    pub fn keep(&self, key: &[u8], executable: &[u8], warnings: &str) {
        let entry = encode(key, executable, warnings);
        if entry.len() as u64 <= self.most_bytes / 4 && self.write(key, &entry).is_ok() {
            let _ = self.make_room();
        }
    }

    fn write(&self, key: &[u8], entry: &[u8]) -> io::Result<()> {
        create_private_directory(&self.directory)?;
        let destination = self.file(key);
        match fs::symlink_metadata(&destination) {
            Ok(metadata) if metadata.is_file() && is_entry(&destination, metadata.len()) => {}
            Ok(_) => return Err(io::ErrorKind::AlreadyExists.into()),
            Err(e) if e.kind() == io::ErrorKind::NotFound => {}
            Err(e) => return Err(e),
        }
        static NEXT: AtomicU64 = AtomicU64::new(0);
        let temporary = self.directory.join(format!(
            "{:016x}.klassic-{}-{}.new",
            hash(key),
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        publish(&temporary, &destination, entry)
    }

    /// Remove what was not used for the longest time, once there is too much.
    fn make_room(&self) -> io::Result<()> {
        let mut entries = Vec::new();
        for entry in fs::read_dir(&self.directory)? {
            let entry = entry?;
            let name = entry.file_name();
            let Some((key, suffix)) = name.to_str().and_then(|s| s.split_once('.')) else {
                continue;
            };
            if key.len() != 16 || !key.bytes().all(|b| matches!(b, b'0'..=b'9' | b'a'..=b'f')) {
                continue;
            }
            // DirEntry::metadata does not follow symbolic links.
            let Ok(metadata) = entry.metadata() else {
                continue;
            };
            if !metadata.is_file() {
                continue;
            }
            if suffix == EXTENSION {
                let used = metadata.modified().unwrap_or(UNIX_EPOCH);
                entries.push((used, metadata.len(), entry.path()));
            } else if metadata.len() >= MAGIC.len() as u64 && is_temporary(suffix) {
                remove_abandoned(&entry.path());
            }
        }
        // Normally the names and sizes alone prove we have room. Only
        // under pressure open the candidates and count confirmed entries.
        if entries
            .iter()
            .map(|(_, len, _)| u128::from(*len))
            .sum::<u128>()
            <= u128::from(self.most_bytes)
        {
            return Ok(());
        }
        entries.retain(|(_, length, path)| is_entry(path, *length));
        let mut total: u64 = entries.iter().map(|(_, length, _)| length).sum();
        if total <= self.most_bytes {
            return Ok(());
        }
        entries.sort();
        for (used, length, path) in entries {
            // Some more than needed, or the next entry would be back here.
            if total <= self.most_bytes / 4 * 3 {
                break;
            }
            if let Ok(metadata) = fs::symlink_metadata(&path)
                && metadata.is_file()
                && metadata.len() == length
                && metadata.modified().ok() == Some(used)
                && fs::remove_file(path).is_ok()
            {
                total -= length;
            }
        }
        Ok(())
    }
}

fn publish(temporary: &Path, destination: &Path, entry: &[u8]) -> io::Result<()> {
    // Never clean up a name we failed to create. Lock before writing the
    // signature, and hold the lock until the file has its final name.
    let mut file = fs::File::create_new(temporary)?;
    let written = file
        .try_lock()
        .map_err(io::Error::from)
        .and_then(|()| file.write_all(entry))
        .and_then(|()| fs::rename(temporary, destination));
    if written.is_err() {
        let _ = fs::remove_file(temporary);
    }
    written
}

fn is_temporary(suffix: &str) -> bool {
    let Some((pid, serial)) = suffix
        .strip_prefix("klassic-")
        .and_then(|s| s.strip_suffix(".new"))
        .and_then(|s| s.split_once('-'))
    else {
        return false;
    };
    pid.parse::<u32>().is_ok() && serial.parse::<u64>().is_ok()
}

fn remove_abandoned(path: &Path) {
    let mut magic = [0; MAGIC.len()];
    if let Ok(mut file) = fs::File::options().read(true).write(true).open(path)
        && file.try_lock().is_ok()
        && file.read_exact(&mut magic).is_ok()
        && &magic == MAGIC
    {
        let _ = fs::remove_file(path);
    }
}

/// Check the header, lengths and file name without reading the executable.
fn is_entry(path: &Path, length: u64) -> bool {
    if length > MOST_BYTES / 4 {
        return false;
    }
    let Ok(mut file) = fs::File::open(path) else {
        return false;
    };
    let mut header = [0; MAGIC.len() + 32];
    if file.read_exact(&mut header).is_err() || !header.starts_with(MAGIC) {
        return false;
    }
    let (lengths, _) = header[MAGIC.len()..MAGIC.len() + 24].as_chunks::<8>();
    let total = lengths.iter().try_fold(header.len() as u64, |size, part| {
        size.checked_add(u64::from_le_bytes(*part))
    });
    if total != Some(length) {
        return false;
    }
    let mut key = vec![0; u64::from_le_bytes(lengths[0]) as usize];
    file.read_exact(&mut key).is_ok()
        && path.file_stem().and_then(|s| s.to_str()) == Some(&format!("{:016x}", hash(&key)))
}

/// Where programs of this system keep what they can make again.
fn usual_directory() -> Option<PathBuf> {
    let from = |name: &str| {
        let path = PathBuf::from(std::env::var_os(name)?);
        path.is_absolute().then_some(path)
    };
    if cfg!(windows) {
        return Some(from("LOCALAPPDATA")?.join("klassic").join("cache"));
    }
    if cfg!(target_os = "macos") {
        return Some(from("HOME")?.join("Library/Caches/klassic"));
    }
    let caches = from("XDG_CACHE_HOME").or_else(|| Some(from("HOME")?.join(".cache")))?;
    Some(caches.join("klassic"))
}

/// A file that other programs read and `klassic` has inside, kept by the
/// version of the compiler. It is written if it is not there.
pub fn file(name: impl AsRef<Path>, content: &str) -> Option<PathBuf> {
    let file = usual_directory()?
        .join(env!("CARGO_PKG_VERSION"))
        .join(name);
    if fs::read_to_string(&file).is_ok_and(|text| text == content) {
        return Some(file);
    }
    create_private_directory(file.parent()?).ok()?;
    fs::write(&file, content).ok()?;
    Some(file)
}

/// Others must not be able to put programs there that this user then runs.
fn create_private_directory(path: &Path) -> io::Result<()> {
    let mut builder = fs::DirBuilder::new();
    builder.recursive(true);
    #[cfg(unix)]
    std::os::unix::fs::DirBuilderExt::mode(&mut builder, 0o700);
    builder.create(path)
}

/// Tells this compiler from every other one, also from one built a moment ago
/// out of the same version.
fn compiler_identity() -> Option<String> {
    let path = std::env::current_exe().ok()?;
    let metadata = fs::metadata(&path).ok()?;
    let changed = metadata.modified().ok()?.duration_since(UNIX_EPOCH).ok()?;
    Some(format!(
        "{} {} {} {}",
        env!("CARGO_PKG_VERSION"),
        metadata.len(),
        changed.as_nanos(),
        path.display()
    ))
}

fn hash(bytes: &[u8]) -> u64 {
    let mut hasher = NameHasher::default();
    hasher.write(bytes);
    hasher.finish()
}

/// The lengths of the key, the warnings and the executable, a check sum, and
/// then those three.
fn encode(key: &[u8], executable: &[u8], warnings: &str) -> Vec<u8> {
    let parts = [key, warnings.as_bytes(), executable];
    let content = parts.concat();
    let mut entry = Vec::with_capacity(MAGIC.len() + 32 + content.len());
    entry.extend(MAGIC);
    for part in parts {
        entry.extend((part.len() as u64).to_le_bytes());
    }
    entry.extend(hash(&content).to_le_bytes());
    entry.extend(content);
    entry
}

/// `None` for an entry of another key, and for one that is damaged.
fn decode(entry: &[u8], wanted: &[u8]) -> Option<Built> {
    let rest = entry.strip_prefix(MAGIC)?;
    let (numbers, content) = rest.split_at_checked(32)?;
    let (numbers, _) = numbers.as_chunks::<8>();
    let [key, warnings, executable, sum] = numbers else {
        return None;
    };
    let length = |number: &[u8; 8]| usize::try_from(u64::from_le_bytes(*number)).ok();
    let (found, rest) = content.split_at_checked(length(key)?)?;
    let (warnings, built) = rest.split_at_checked(length(warnings)?)?;
    if found != wanted
        || built.len() != length(executable)?
        || hash(content) != u64::from_le_bytes(*sum)
    {
        return None;
    }
    Some(Built {
        executable: built.to_vec(),
        warnings: String::from_utf8(warnings.to_vec()).ok()?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cache(name: &str, most_bytes: u64) -> Cache {
        let stamp = SystemTime::now().duration_since(UNIX_EPOCH).unwrap();
        let directory =
            std::env::temp_dir().join(format!("klassic-cache-{name}-{}", stamp.as_nanos()));
        Cache {
            directory,
            compiler: "a compiler".to_owned(),
            most_bytes,
        }
    }

    const WARNING: &str = "a warning\n";

    fn built(length: usize) -> Built {
        Built {
            executable: vec![7; length],
            warnings: WARNING.to_owned(),
        }
    }

    #[test]
    fn an_entry_answers_only_its_own_key() {
        let cache = cache("key", MOST_BYTES);
        let config = NativeCompilerConfig::default();
        let module = |path: &str, source: &str| UserModuleSource {
            path: path.to_owned(),
            source: source.to_owned(),
            directory: PathBuf::new(),
        };
        let modules = [module("a", "bc")];
        let key = cache.key(Wanted::Executable, "p.kl", "text", &modules, &config);
        assert_eq!(cache.find(&key), None);
        cache.keep(&key, &[7; 100], WARNING);
        assert_eq!(cache.find(&key), Some(built(100)));
        let stricter = NativeCompilerConfig {
            deny_warnings: !config.deny_warnings,
            ..config
        };
        for other in [
            cache.key(Wanted::Problems, "p.kl", "text", &modules, &config),
            cache.key(Wanted::Executable, "q.kl", "text", &modules, &config),
            cache.key(Wanted::Executable, "p.kl", "text2", &modules, &config),
            cache.key(
                Wanted::Executable,
                "p.kl",
                "text",
                &[module("ab", "c")],
                &config,
            ),
            cache.key(Wanted::Executable, "p.kl", "text", &modules, &stricter),
        ] {
            assert_ne!(key, other);
            assert_eq!(cache.find(&other), None);
            // Not even if the names of the files were the same.
            assert_eq!(decode(&encode(&key, &[7; 100], WARNING), &other), None);
        }
        fs::remove_dir_all(&cache.directory).unwrap();
    }

    #[test]
    fn a_damaged_entry_is_none() {
        let entry = encode(b"key", &[7; 50], WARNING);
        assert_eq!(decode(&entry, b"key"), Some(built(50)));
        for length in 0..entry.len() {
            assert_eq!(decode(&entry[..length], b"key"), None);
        }
        for at in 0..entry.len() {
            let mut damaged = entry.clone();
            damaged[at] ^= 0x10;
            assert_eq!(decode(&damaged, b"key"), None, "byte {at}");
        }
    }

    #[test]
    fn eviction_counts_only_regular_files_with_matching_entries() {
        let cache = cache("shared", 1000);
        create_private_directory(&cache.directory).unwrap();
        let other = cache.file(b"occupied");
        let names = [
            cache.directory.join("notes.new"),
            cache.directory.join("notes.built"),
            cache.directory.join("0000000000000000.klassic-1-2.new"),
            other.clone(),
        ];
        let unrelated = vec![1; 1200];
        for path in &names {
            fs::write(path, &unrelated).unwrap();
        }
        let wrong_key = cache.file(b"wrong");
        let different = encode(b"other", &[4; 1200], "");
        fs::write(&wrong_key, &different).unwrap();
        let incomplete = cache.file(b"broken");
        fs::write(&incomplete, &different[..60]).unwrap();
        let folder = cache.file(b"folder");
        fs::create_dir(&folder).unwrap();
        cache.keep(b"occupied", b"new executable", "");

        // Each entry takes 229 bytes. Four fit and a fifth triggers
        // eviction down to the three most recently used.
        for number in 0..4u8 {
            cache.keep(&[number], &[7; 180], "");
            let file = fs::File::options()
                .write(true)
                .open(cache.file(&[number]))
                .unwrap();
            file.set_modified(
                UNIX_EPOCH + std::time::Duration::from_secs(1000 + u64::from(number)),
            )
            .unwrap();
        }
        for number in 0..4 {
            assert!(cache.file(&[number]).is_file());
        }
        assert!(cache.find(&[0]).is_some()); // now more recent than 1 and 2
        cache.keep(&[4], &[7; 180], "");
        for number in 0..5 {
            assert_eq!(cache.find(&[number]).is_some(), matches!(number, 0 | 3 | 4));
        }
        for path in &names {
            assert_eq!(fs::read(path).unwrap(), unrelated);
        }
        assert_eq!(fs::read(wrong_key).unwrap(), different);
        assert_eq!(fs::read(incomplete).unwrap(), &different[..60]);
        assert!(folder.is_dir());
        fs::remove_dir_all(&cache.directory).unwrap();
    }

    #[test]
    fn incomplete_writes_are_removed_only_after_the_writer_is_gone() {
        let cache = cache("writer", 1000);
        create_private_directory(&cache.directory).unwrap();
        let temporary = cache.directory.join("0123456789abcdef.klassic-1-42.new");
        let mut writer = fs::File::create_new(&temporary).unwrap();
        writer.try_lock().unwrap();
        writer.write_all(MAGIC).unwrap();
        writer.write_all(&[3; 1100]).unwrap();
        let result = publish(&temporary, &cache.file(b"other"), b"other");
        assert_eq!(result.unwrap_err().kind(), io::ErrorKind::AlreadyExists);
        cache.keep(b"key", &[7; 180], "");
        assert!(cache.find(b"key").is_some());
        assert!(temporary.is_file());
        drop(writer);
        cache.make_room().unwrap();
        assert!(!temporary.exists());
        fs::remove_dir_all(&cache.directory).unwrap();
    }

    #[cfg(any(unix, windows))]
    #[test]
    fn a_link_is_not_a_cache_entry() {
        #[cfg(unix)]
        use std::os::unix::fs::symlink;
        #[cfg(windows)]
        use std::os::windows::fs::symlink_file as symlink;

        let cache = cache("link", 1000);
        create_private_directory(&cache.directory).unwrap();
        let target = cache.directory.join("other");
        let content = encode(b"linked", &[7; 1200], "");
        fs::write(&target, &content).unwrap();
        let link = cache.file(b"linked");
        let created = symlink(&target, &link);
        // Windows may require Developer Mode or elevation to create symlinks.
        #[cfg(windows)]
        if created
            .as_ref()
            .is_err_and(|e| e.raw_os_error() == Some(1314))
        {
            fs::remove_dir_all(&cache.directory).unwrap();
            return;
        }
        created.unwrap();
        assert_eq!(cache.find(b"linked"), None);
        cache.keep(b"linked", b"replacement", "");
        cache.keep(b"key", b"executable", "");
        assert!(cache.find(b"key").is_some());
        assert!(link.is_symlink());
        assert_eq!(fs::read(target).unwrap(), content);
        fs::remove_dir_all(&cache.directory).unwrap();
    }

    #[test]
    fn the_entries_used_last_stay() {
        let cache = cache("room", 10_000);
        let key = |number: u8| vec![number; 10];
        let other = cache.directory.join("notes.txt");
        for number in 0..20 {
            cache.keep(&key(number), &[7; 2000], WARNING);
            if number == 0 {
                fs::write(&other, vec![0; 20_000]).unwrap();
            }
            // Later than what is there, however coarse the clock is.
            let file = fs::File::options()
                .append(true)
                .open(cache.file(&key(number)));
            let time = UNIX_EPOCH + std::time::Duration::from_secs(1000 + u64::from(number));
            file.unwrap().set_modified(time).unwrap();
        }
        assert!(cache.find(&key(19)).is_some());
        assert!(cache.find(&key(0)).is_none());
        assert!(other.is_file());
        fs::remove_dir_all(&cache.directory).unwrap();
    }
}
