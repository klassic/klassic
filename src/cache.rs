//! What earlier runs built, so that a program that has not changed is not
//! compiled again: `klassic file.kl`, `build`, `check` and `test` look here
//! first.
//!
//! An entry holds everything its result depends on, and counts only if all of
//! that is the same: the compiler, its options, the program and the modules it
//! imports, down to the last byte. Nothing has to be told that a file changed.

use std::fs;
use std::io::{self, Read, Write};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{SystemTime, UNIX_EPOCH};

use klassic_native::{NativeCompilerConfig, UserModuleSource, embedded_files};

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
    Module,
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

/// A validated replacement can be cached without a second full image.
pub struct Relinked {
    key: Vec<u8>,
    patch: Vec<u8>,
}

impl Relinked {
    pub fn save(&self, cache: &Cache) {
        cache.keep(&self.key, &self.patch, "");
    }
}

/// The last relinkable image and the exact inputs used to produce it.
/// This is only a read-ahead hint. The first part of the checked index
/// is also the full key validated by find when loading the image.
pub struct Previous {
    index: Vec<u8>,
    image: Option<Built>,
}

impl Previous {
    pub fn take_if_matching(&mut self, input: &[u8]) -> Option<Built> {
        let (key, _) = part(&self.index)?;
        if key != input {
            return None;
        }
        self.image.take()
    }
}

pub struct Cache {
    directory: PathBuf,
    compiler: String,
    most_bytes: u64,
}

/// One atomic publication for a project's independent artifacts. Multiple
/// compilers can publish in either order. All lookups compare the full key
/// of the requested unit, so a competing writer can only cost a cache miss.
type Records = std::collections::HashMap<Vec<u8>, (Vec<u8>, bool)>;

pub struct Units<'a> {
    cache: &'a Cache,
    archive: Vec<u8>,
    records: std::sync::Mutex<Records>,
    graph: std::sync::Mutex<klassic_native::DependencyGraph>,
    objects_key: Vec<u8>,
    objects: std::sync::OnceLock<std::sync::Mutex<Records>>,
    standard: std::sync::OnceLock<std::sync::Mutex<Records>>,
}

impl<'a> Units<'a> {
    pub fn open(cache: &'a Cache, name: &str, config: NativeCompilerConfig) -> Self {
        let path = std::path::absolute(name).unwrap_or_else(|_| name.into());
        let archive = cache.module_key("archive-1", path.as_os_str().as_encoded_bytes());
        let mut records = Self::load(cache, &archive);
        let graph = records
            .remove(&unit_key("dependencies-1", &[]))
            .map(|(bytes, _)| klassic_native::DependencyGraph::load(&bytes))
            .unwrap_or_default();
        Self {
            cache,
            graph: std::sync::Mutex::new(graph),
            records: std::sync::Mutex::new(records),
            objects_key: cache.objects_key(&archive, config),
            objects: std::sync::OnceLock::new(),
            archive,
            standard: std::sync::OnceLock::new(),
        }
    }

    // Load the shared standard library only when a build actually imports
    // it. The full target, source, ABI and dependency keys still apply.
    fn records(&self, kind: &str) -> &std::sync::Mutex<Records> {
        if kind.starts_with("native-text-")
            || kind.starts_with("wasm-object-")
            || kind.starts_with("wasm-init-")
        {
            return self
                .objects
                .get_or_init(|| std::sync::Mutex::new(Self::load(self.cache, &self.objects_key)));
        }
        if !kind.starts_with("std-") {
            return &self.records;
        }
        self.standard.get_or_init(|| {
            let key = self.cache.module_key("stdlib-1", &[]);
            std::sync::Mutex::new(Self::load(self.cache, &key))
        })
    }

    fn load(cache: &Cache, archive: &[u8]) -> Records {
        let mut records = Records::new();
        if let Some(entry) = cache.find(archive) {
            let mut bytes = entry.executable.as_slice();
            while !bytes.is_empty() {
                let Some((key, rest)) = part(bytes) else {
                    records.clear();
                    break;
                };
                let Some((value, rest)) = part(rest) else {
                    records.clear();
                    break;
                };
                records.insert(key.to_vec(), (value.to_vec(), false));
                bytes = rest;
            }
        }
        records
    }

    pub fn publish(self, input: &[u8], warnings: &str) {
        let Ok(mut entries) = self.records.into_inner() else {
            return;
        };
        if let Some((layout, true)) = entries.remove(&unit_key(klassic_native::NATIVE_LAYOUT, &[]))
            && warnings.is_empty()
            // Check once when recording the layout, not for every relink.
            && !input.windows(5).any(|word| matches!(word, b"proof" | b"macro" | b"using"))
            // A same-size edit can change a callee's escape contract.
            // Keep checked functions and objects, but recheck the caller.
            && !input.windows(4).any(|word| word == b"auto")
        {
            let key = self
                .cache
                .module_key(klassic_native::NATIVE_LAYOUT, &self.objects_key);
            let mut data = (input.len() as u64).to_le_bytes().to_vec();
            data.extend_from_slice(input);
            data.extend_from_slice(&layout);
            if data.len() <= (self.cache.most_bytes / 5) as usize {
                let _ = self.cache.write(&key, &data, "");
            }
        }
        if let Ok(graph) = self.graph.into_inner()
            && let Some(bytes) = graph.save()
        {
            entries.insert(unit_key("dependencies-1", &[]), (bytes, true));
        }
        Self::save(self.cache, &self.archive, entries, false);
        if let Some(objects) = self.objects.into_inner()
            && let Ok(entries) = objects.into_inner()
        {
            Self::save(self.cache, &self.objects_key, entries, false);
        }
        if let Some(records) = self.standard.into_inner()
            && let Ok(entries) = records.into_inner()
            && entries.values().any(|(_, changed)| *changed)
        {
            let key = self.cache.module_key("stdlib-1", &[]);
            Self::save(self.cache, &key, entries, true);
        }
    }

    fn save(cache: &Cache, archive: &[u8], entries: Records, shared: bool) {
        let mut bytes = Vec::new();
        for (key, (value, used)) in entries {
            if !used && !shared {
                continue;
            }
            for part in [key, value] {
                if bytes.len() + part.len() + 8 > (cache.most_bytes / 5) as usize {
                    return;
                }
                bytes.extend_from_slice(&(part.len() as u64).to_le_bytes());
                bytes.extend_from_slice(&part);
            }
        }
        if !bytes.is_empty() {
            let _ = cache.write(archive, &bytes, "");
        }
    }
}
fn part(bytes: &[u8]) -> Option<(&[u8], &[u8])> {
    let (len, rest) = bytes.split_at_checked(8)?;
    rest.split_at_checked(usize::try_from(u64::from_le_bytes(len.try_into().ok()?)).ok()?)
}
fn unit_key(kind: &str, key: &[u8]) -> Vec<u8> {
    [kind.as_bytes(), b"\0", key].concat()
}
impl klassic_native::ModuleStore for Units<'_> {
    fn provide(&self, kind: &str, provider: &str, stamp: &[u8]) -> usize {
        self.graph
            .lock()
            .map_or(0, |mut graph| graph.provide(kind, provider, stamp))
    }

    fn depends(&self, kind: &str, provider: &str, consumer: &str, stamp: &[u8]) -> bool {
        self.graph
            .lock()
            .is_ok_and(|mut g| g.depends(kind, provider, consumer, stamp))
    }

    fn read(&self, kind: &str, key: &[u8]) -> Option<Vec<u8>> {
        let key = unit_key(kind, key);
        let mut map = self.records(kind).lock().ok()?;
        let (value, used) = map.get_mut(&key)?;
        if !kind.starts_with("std-") {
            *used = true;
        }
        Some(value.clone())
    }
    fn write(&self, kind: &str, key: &[u8], bytes: &[u8]) {
        if let Ok(mut map) = self.records(kind).lock() {
            map.insert(unit_key(kind, key), (bytes.to_vec(), true));
        }
    }
}

impl Cache {
    // A build for another host must not evict this target's objects or
    // machine layout. Syntax and checked signatures are still shared.
    fn objects_key(&self, archive: &[u8], config: NativeCompilerConfig) -> Vec<u8> {
        let kind = match config.wasm {
            Some(target) => format!("objects-1-wasm-{target:?}"),
            None => format!("objects-1-native-{:?}", config.target),
        };
        self.module_key(&kind, archive)
    }

    fn module_key(&self, kind: &str, key: &[u8]) -> Vec<u8> {
        let mut prefix = format!("klassic-unit\0{}\0{kind}\0", self.compiler).into_bytes();
        prefix.extend_from_slice(key);
        prefix
    }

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

    /// Evict only verified compiler entries, even in a shared directory.
    pub fn clean(mut self) -> io::Result<()> {
        self.most_bytes = 0;
        match self.make_room() {
            Err(e) if e.kind() == io::ErrorKind::NotFound => Ok(()),
            result => result,
        }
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
        let program = [self.compiler.as_str(), &options, name, text];
        let files = embedded_files(name, text, modules);
        let size = program.iter().map(|s| s.len() + 8).sum::<usize>()
            + modules
                .iter()
                .map(|m| m.path.len() + m.source.len() + 16)
                .sum::<usize>()
            + files.iter().map(|b| b.len() + 8).sum::<usize>();
        let mut key = Vec::with_capacity(size);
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

    pub fn previous(
        &self,
        name: &str,
        config: NativeCompilerConfig,
        eager: bool,
    ) -> Option<Previous> {
        let path = std::path::absolute(name).ok()?;
        let archive = self.module_key("archive-1", path.as_os_str().as_encoded_bytes());
        let objects = self.objects_key(&archive, config);
        let index = self
            .find(&self.module_key(klassic_native::NATIVE_LAYOUT, &objects))?
            .executable;
        let (key, _) = part(&index)?;
        let image = if eager {
            self.find(key).filter(|b| b.warnings.is_empty())
        } else {
            None
        };
        Some(Previous { index, image })
    }

    pub fn restore_relinked(
        &self,
        input: &[u8],
        config: NativeCompilerConfig,
        previous: Option<&mut Previous>,
    ) -> Option<Built> {
        let entry = self.find(&self.module_key("relinked-1", input))?;
        let (key, patches) = klassic_native::NativePatch::decode_batch(&entry.executable, config)?;
        let mut built = previous
            .and_then(|p| p.take_if_matching(key))
            .or_else(|| self.find(key).filter(|b| b.warnings.is_empty()))?;
        for patch in patches {
            patch.apply(&mut built.executable)?;
        }
        Some(built)
    }

    pub fn relink(
        &self,
        previous: Previous,
        input: &[u8],
        modules: &[UserModuleSource],
        config: NativeCompilerConfig,
        jobs: Option<usize>,
        explain: bool,
    ) -> Option<(Built, Relinked)> {
        if config.wasm.is_some() || modules.is_empty() {
            return None;
        }
        let (key, layout) = part(&previous.index)?;
        let (mut old, mut new) = (key, input);
        // Compiler, options, entry name and source must match byte for byte.
        for _ in 0..4 {
            let (a, rest) = part(old)?;
            let (b, next) = part(new)?;
            if a != b {
                return None;
            }
            old = rest;
            new = next;
        }
        let mut changed = Vec::new();
        for module in modules {
            let (a, rest) = part(old)?;
            let (b, next) = part(new)?;
            if a != b || a != module.path.as_bytes() {
                return None;
            }
            let (a, rest) = part(rest)?;
            let (b, next) = part(next)?;
            if a != b {
                if module.source.contains("proof") || module.source.contains("macro") {
                    return None;
                }
                changed.push((module, std::str::from_utf8(a).ok()?));
            }
            old = rest;
            new = next;
        }
        // Keep source-dependent macros, proofs and external files on the
        // normal path, including newly added or removed embedded inputs.
        if changed.is_empty() || !old.is_empty() || !new.is_empty() {
            return None;
        }
        let load = || self.find(key).filter(|b| b.warnings.is_empty());
        let compile = || {
            changed
                .iter()
                .map(|(module, previous)| {
                    // Each replacement must prove it is closed, out of line
                    // and preserves every relocation of the original image.
                    klassic_native::prepare_relink(
                        layout,
                        config,
                        &module.path,
                        previous,
                        &module.source,
                    )
                })
                .collect::<Option<Vec<_>>>()
        };
        // No patch can be published until both the old full image and the
        // new unit have been validated. Their work is independent.
        let (patch, mut built) = if let Some(image) = previous.image {
            (compile()?, image)
        } else if jobs == Some(1) {
            (compile()?, load()?)
        } else {
            std::thread::scope(|scope| {
                let reader = std::thread::Builder::new().spawn_scoped(scope, load).ok()?;
                let patch = compile()?;
                Some((patch, reader.join().ok()??))
            })?
        };
        let record = Relinked {
            key: self.module_key("relinked-1", input),
            patch: klassic_native::NativePatch::encode_batch(key, &patch)?,
        };
        for unit in patch {
            unit.apply(&mut built.executable)?;
        }
        if explain {
            for (module, _) in changed {
                eprintln!(
                    "recompile {}: implementation changed, reuse linked layout",
                    module.path
                );
            }
        }
        Some((built, record))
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
        // The modification time is only an eviction hint. Coalesce
        // repeated touches within a second and open recent entries
        // read-only. Always compare the full key and checksum the data.
        let recent = metadata
            .modified()
            .ok()
            .and_then(|t| t.elapsed().ok())
            .is_some_and(|age| age.as_secs() == 0);
        let mut file = if recent {
            fs::File::open(&path)
        } else {
            fs::File::options()
                .read(true)
                .write(true)
                .open(&path)
                .or_else(|_| fs::File::open(&path))
        }
        .ok()?;
        let built = decode(&mut file, metadata.len(), key)?;
        if !recent {
            let _ = file.set_modified(SystemTime::now());
        }
        Some(built)
    }

    /// Keep what was built. A cache that cannot be written is no error: the
    /// next run just builds again.
    pub fn keep(&self, key: &[u8], executable: &[u8], warnings: &str) {
        let size = MAGIC.len() + 32 + key.len() + executable.len() + warnings.len();
        if size as u64 <= self.most_bytes / 4 && self.write(key, executable, warnings).is_ok() {
            let _ = self.make_room();
        }
    }

    fn write(&self, key: &[u8], executable: &[u8], warnings: &str) -> io::Result<()> {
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
        let header = entry_header(key, executable, warnings);
        publish(
            &temporary,
            &destination,
            &[&header, key, warnings.as_bytes(), executable],
        )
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
            {
                if self.most_bytes == 0 {
                    fs::remove_file(path)?;
                } else if fs::remove_file(path).is_err() {
                    continue;
                }
                total -= length;
            }
        }
        Ok(())
    }
}

fn publish(temporary: &Path, destination: &Path, parts: &[&[u8]]) -> io::Result<()> {
    // Never clean up a name we failed to create. Lock before writing the
    // signature, and hold the lock until the file has its final name.
    let mut file = fs::File::create_new(temporary)?;
    let written = file
        .try_lock()
        .map_err(io::Error::from)
        .and_then(|()| parts.iter().try_for_each(|part| file.write_all(part)))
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
    if file.read_exact(&mut key).is_err() {
        return false;
    }
    let stem = path.file_stem().and_then(|s| s.to_str());
    if stem == Some(&format!("{:016x}", hash(&key))) {
        return true;
    }
    // Allow clean and eviction to recognize older compiler entries.
    use std::hash::Hasher;
    let mut old = klassic_span::collections::NameHasher::default();
    old.write(&key);
    stem == Some(&format!("{:016x}", old.finish()))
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
        "{} {} {} {} {}",
        env!("CARGO_PKG_VERSION"),
        klassic_native::COMPILER_ABI,
        metadata.len(),
        changed.as_nanos(),
        path.display()
    ))
}

fn hash(bytes: &[u8]) -> u64 {
    xxhash_rust::xxh3::xxh3_64(bytes)
}

/// The lengths of the key, the warnings and the executable, a check sum, and
/// then those three.
fn entry_header(key: &[u8], executable: &[u8], warnings: &str) -> Vec<u8> {
    // Only the header is assembled in memory. The source key and machine
    // image are already contiguous, and can go straight to the private file.
    let parts = [key, warnings.as_bytes(), executable];
    let mut header = Vec::with_capacity(MAGIC.len() + 32);
    header.extend(MAGIC);
    for part in parts {
        header.extend((part.len() as u64).to_le_bytes());
    }
    let mut digest = xxhash_rust::xxh3::Xxh3::new();
    digest.update(&header);
    for part in parts {
        digest.update(part);
    }
    header.extend(digest.digest().to_le_bytes());
    header
}

#[cfg(test)]
fn encode(key: &[u8], executable: &[u8], warnings: &str) -> Vec<u8> {
    let mut bytes = entry_header(key, executable, warnings);
    bytes.extend(key);
    bytes.extend(warnings.as_bytes());
    bytes.extend(executable);
    bytes
}

// Read directly into the final allocation. The checksum includes the lengths
// so that a damaged boundary cannot move bytes between warnings and code.
fn decode(mut reader: impl Read, size: u64, wanted: &[u8]) -> Option<Built> {
    let mut header = [0; MAGIC.len() + 32];
    reader.read_exact(&mut header).ok()?;
    let (lengths, _) = header.strip_prefix(MAGIC)?.as_chunks::<8>();
    let [key, warnings, image, sum] = lengths else {
        return None;
    };
    let len = |p: &[u8; 8]| usize::try_from(u64::from_le_bytes(*p)).ok();
    let (k, w, n) = (len(key)?, len(warnings)?, len(image)?);
    if k != wanted.len()
        || k.checked_add(w)?
            .checked_add(n)?
            .checked_add(header.len())? as u64
            != size
    {
        return None;
    }
    let mut digest = xxhash_rust::xxh3::Xxh3::new();
    digest.update(&header[..header.len() - 8]);
    // The key can include entire module archives. Compare in place instead
    // of allocating a second owned copy before verifying the checksum.
    let mut block = [0u8; 32768];
    for expected in wanted.chunks(block.len()) {
        let chunk = &mut block[..expected.len()];
        reader.read_exact(chunk).ok()?;
        if chunk != expected {
            return None;
        }
    }
    digest.update(wanted);
    let mut read = |length: usize| {
        let mut bytes = Vec::with_capacity(length);
        (&mut reader)
            .take(length as u64)
            .read_to_end(&mut bytes)
            .ok()?;
        digest.update(&bytes);
        (bytes.len() == length).then_some(bytes)
    };
    let warnings = String::from_utf8(read(w)?).ok()?;
    let executable = read(n)?;
    if digest.digest() != u64::from_le_bytes(*sum) || reader.read(&mut [0]).ok()? != 0 {
        return None;
    }
    Some(Built {
        executable,
        warnings,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn decode(data: &[u8], wanted: &[u8]) -> Option<Built> {
        super::decode(data, data.len() as u64, wanted)
    }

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
        let result = publish(&temporary, &cache.file(b"other"), &[b"other"]);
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
