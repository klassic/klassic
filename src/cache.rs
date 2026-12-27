//! What earlier runs built, so that a program that has not changed is not
//! compiled again: `klassic file.kl`, `build`, `check` and `test` look here
//! first.
//!
//! An entry holds everything its result depends on, and counts only if all of
//! that is the same: the compiler, its options, the program and the modules it
//! imports, down to the last byte. Nothing has to be told that a file changed.

use std::fs;
use std::hash::Hasher;
use std::io::{self, Write};
use std::path::{Path, PathBuf};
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
        let built = decode(&fs::read(&path).ok()?, key)?;
        // The time says what was used last. It does not matter if this fails.
        if let Ok(file) = fs::File::options().append(true).open(&path) {
            let _ = file.set_modified(SystemTime::now());
        }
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
        // Another process may be reading or writing the same entry.
        let stamp = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map_or(0, |time| time.as_nanos());
        let thread = std::thread::current().id();
        let temporary = self.directory.join(format!(
            "{:016x}-{}-{stamp}-{thread:?}.new",
            hash(key),
            std::process::id()
        ));
        let written = fs::File::create_new(&temporary)
            .and_then(|mut file| file.write_all(entry))
            .and_then(|()| fs::rename(&temporary, self.file(key)));
        if written.is_err() {
            let _ = fs::remove_file(&temporary);
        }
        written
    }

    /// Remove what was not used for the longest time, once there is too much.
    fn make_room(&self) -> io::Result<()> {
        let mut entries = Vec::new();
        for entry in fs::read_dir(&self.directory)? {
            let path = entry?.path();
            // Files of others are none of our business, whatever directory
            // was named. One being written, or left by a run that was ended,
            // has the other ending.
            let ours = path
                .extension()
                .is_some_and(|extension| extension == EXTENSION || extension == "new");
            if ours && let Ok(metadata) = fs::metadata(&path) {
                let used = metadata.modified().unwrap_or(UNIX_EPOCH);
                entries.push((used, metadata.len(), path));
            }
        }
        let mut total: u64 = entries.iter().map(|(_, length, _)| length).sum();
        if total <= self.most_bytes {
            return Ok(());
        }
        entries.sort();
        for (_, length, path) in entries {
            // Some more than needed, or the next entry would be back here.
            if total <= self.most_bytes / 4 * 3 {
                break;
            }
            if fs::remove_file(path).is_ok() {
                total -= length;
            }
        }
        Ok(())
    }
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
