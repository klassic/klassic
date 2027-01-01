//! Importable modules are explicit build inputs. They outlive the compiler's
//! disposable cache and contain neither an executable nor the source file.
use crate::{ModuleStore, NativeCompilerConfig, interface::Interface};
use klassic_span::{SourceFile, Span};
use klassic_syntax::{ModulePaths, module_paths, parse_source};
use klassic_types::ModuleTypes;
use std::collections::{BTreeMap, BTreeSet};
use std::io::Read;
use std::path::Path;
use std::sync::Mutex;

const VERSION: &str = concat!(env!("CARGO_PKG_VERSION"), "-", env!("KLASSIC_ABI"));
const MAGIC: &[u8] = b"Klassic module\x00\x08";
const LIMIT: usize = 128 * 1024 * 1024;
// An archive is a symbol directory. A definition can have several
// materializations (target ABI, collector convention or specialization).
// Keep each lookup key with its own dependency manifest and code.
type Sections<S, B> = BTreeMap<S, BTreeMap<B, B>>;
type Directory<S, B> = BTreeMap<S, Sections<S, B>>;
type Records = Directory<String, Vec<u8>>;

/// The independently readable prefix of a library. No syntax tree, data
/// section or object code needs to be loaded to inspect a dependency.
#[derive(Debug, serde::Serialize, serde::Deserialize)]
pub struct ModuleMetadata {
    pub version: String,
    pub options: String,
    pub imports: Vec<(String, Span)>,
    pub interface: Interface,
    pub types: ModuleTypes,
}

impl ModuleMetadata {
    pub fn read(mut input: impl Read) -> Result<Self, String> {
        let mut magic = [0; MAGIC.len()];
        let mut size = [0; 4];
        let mut sum = [0; 16];
        let bad = "invalid module header";
        input.read_exact(&mut magic).map_err(|_| bad)?;
        if magic != MAGIC {
            return Err("unknown module format or version".into());
        }
        input.read_exact(&mut size).map_err(|_| bad)?;
        input.read_exact(&mut sum).map_err(|_| bad)?;
        let size = u32::from_le_bytes(size) as usize;
        if size > LIMIT {
            return Err(bad.into());
        }
        let mut encoded = Vec::new();
        input
            .take(size as u64)
            .read_to_end(&mut encoded)
            .map_err(|_| bad)?;
        if encoded.len() != size || xxhash_rust::xxh3::xxh3_128(&encoded).to_le_bytes() != sum {
            return Err("damaged module interface".into());
        }
        let header: Self = postcard::from_bytes(&encoded).map_err(|_| bad)?;
        if header.version != VERSION || header.interface.version != Interface::VERSION {
            return Err("incompatible compiler version, rebuild the module".into());
        }
        if header.types.path() != header.interface.path {
            return Err("compiled type interface belongs to another module".into());
        }
        for (name, _) in &header.imports {
            if name
                .split('.')
                .any(|part| part.is_empty() || part.contains(['/', '\\', ':', '\0']))
            {
                return Err("invalid import in compiled module".into());
            }
        }
        Ok(header)
    }
}

// Read dependencies directly from the checked file buffer. The tree and
// object table are not needed on a whole-image hit. Keep their offsets,
// never pointers into movable storage.
struct Input {
    bytes: Vec<u8>,
    checked: std::ops::Range<usize>,
    tree: std::ops::Range<usize>,
    records: std::ops::Range<usize>,
    ir: std::sync::OnceLock<Vec<u8>>,
}

// Symbol -> provider -> section -> exact instantiation and ABI -> payload.
// The symbol alone is insufficient for local symbols such as closures.
type Variants<'a> = Directory<&'a str, &'a [u8]>;
type ObjectIndex<'a> = BTreeMap<&'a str, BTreeMap<&'a str, Variants<'a>>>;

const SHARED: &str = "@runtime/";

pub(crate) fn symbol_group(name: &str) -> &str {
    // The instantiation key includes the capture layout, the code and
    // the concrete signature. Link-time indices are not identities.
    for family in ["$closure", "$open", "@runtime/$closure", "@runtime/$open"] {
        if name.starts_with(family) {
            return family;
        }
    }
    name.rsplit_once('#')
        .filter(|(_, n)| n.parse::<usize>().is_ok())
        .map_or(name, |(base, _)| base)
}

/// Source ownership is established when parsing the library. A check
/// can be retried after implicit imports change, so publish its final result.
pub struct Publication {
    pub(crate) path: String,
    pub(crate) prefix: String,
    pub(crate) visible: BTreeSet<usize>,
    pub(crate) types: Mutex<Option<(ModuleTypes, usize, klassic_types::CheckedUnit)>>,
}

pub struct CompiledModule {
    publication: Option<Publication>,
    types: Option<ModuleTypes>,
    checked: Vec<u8>,
    version: String,
    options: String,
    path: String,
    imports: Vec<(String, Span)>,
    // Line and column information for diagnostics and debugger locations.
    coordinates: String,
    math: bool,
    patterns: bool,
    // Prepared outputs include the tree. Imports defer assembly until parsing.
    input: Option<Input>,
    ir: Vec<u8>,
    records: Records,
}

fn options(mut config: NativeCompilerConfig) -> String {
    // Warnings belong to a compilation request, not to a calling convention.
    config.deny_warnings = false;
    config.warn_trust = false;
    format!("{config:?}")
}

pub(crate) fn coordinates(text: &str) -> String {
    text.chars()
        .map(|c| match c {
            '\n' | '\r' | '\t' => c,
            _ => match c.len_utf8() {
                1 => ' ',
                2 => '\u{a0}',
                3 => '\u{3000}',
                _ => '\u{10000}',
            },
        })
        .collect()
}

impl CompiledModule {
    pub fn prepare(text: &str, file: &Path, config: NativeCompilerConfig) -> Result<Self, String> {
        let mut paths = module_paths(text);
        let path = paths
            .header
            .ok_or_else(|| format!("{}: --emit-module requires a module header", file.display()))?;
        if path.starts_with("std.") && !crate::stdlib_module_is_inlinable(&path) {
            return Err(format!("unknown standard module {path}"));
        }
        let patterns = crate::builtin_helpers::uses_matches(text);
        if patterns {
            // Compiler-generated imports must participate in dependency
            // discovery too. Their declarations live in the helper prelude.
            for (dependency, _) in module_paths(crate::builtin_helpers::MATCHES_HELPER).imports {
                if dependency != path && !paths.imports.iter().any(|(p, _)| p == &dependency) {
                    paths.imports.push((dependency, Span::new(0, 0)));
                }
            }
        }
        let source = SourceFile::new(&path, text);
        let mut tree = parse_source(&source).map_err(|d| d.render_with_excerpt(&source))?;
        let directory = file.parent().unwrap_or_else(|| Path::new("."));
        crate::embedded::embed_files(&mut tree, directory)
            .map_err(|d| d.render_with_excerpt(&source))?;
        crate::operator_instances::derive(&mut tree).map_err(|d| d.render_with_excerpt(&source))?;
        let api = Interface::from_module(&path, &tree);
        let items = crate::deprecation::top_level(&tree);
        let hidden = match items.first() {
            Some(klassic_syntax::Expr::ModuleHeader { hidden, .. }) => hidden.as_slice(),
            _ => &[],
        };
        let visible = items
            .iter()
            .map(|item| item.span())
            .filter(|span| !hidden.contains(span))
            .map(|span| span.start)
            .collect();
        let publication = Publication {
            prefix: crate::mangled_def_name(&path, ""),
            path: path.clone(),
            visible,
            types: Mutex::default(),
        };
        let mut ir = postcard::to_allocvec(&api).map_err(|e| e.to_string())?;
        ir.extend(postcard::to_allocvec(&tree).map_err(|e| e.to_string())?);
        Ok(Self {
            path,
            publication: Some(publication),
            types: None,
            checked: Vec::new(),
            imports: paths.imports,
            ir,
            version: VERSION.into(),
            options: options(config),
            coordinates: coordinates(text),
            math: crate::builtin_helpers::uses_math(text),
            patterns,
            input: None,
            records: Records::new(),
        })
    }

    pub fn path(&self) -> &str {
        &self.path
    }
    pub fn locations(&self) -> String {
        self.coordinates.clone()
    }
    pub fn paths(&self) -> ModulePaths {
        ModulePaths {
            header: Some(self.path.clone()),
            imports: self.imports.clone(),
        }
    }
    pub fn compatible(&self, config: NativeCompilerConfig) -> bool {
        self.options == options(config)
    }

    fn module_ir(&self) -> &[u8] {
        match &self.input {
            None => &self.ir,
            Some(input) => input.ir.get_or_init(|| {
                let mut ir = Vec::with_capacity(self.ir.len() + input.tree.len());
                ir.extend(&self.ir);
                ir.extend(&input.bytes[input.tree.clone()]);
                ir
            }),
        }
    }

    /// Exact bytes for the project cache, including all object sections.
    pub fn original_bytes(&self) -> Option<&[u8]> {
        self.input.as_ref().map(|input| input.bytes.as_slice())
    }

    fn split(&self) -> Result<(Interface, &[u8]), String> {
        postcard::take_from_bytes(self.module_ir()).map_err(|_| "invalid module interface".into())
    }

    pub fn read(bytes: &[u8], expected: &str) -> Result<Self, String> {
        Self::read_owned(bytes.to_vec(), expected)
    }

    pub fn read_owned(bytes: Vec<u8>, expected: &str) -> Result<Self, String> {
        let (data, sum) = bytes
            .split_at_checked(
                bytes
                    .len()
                    .checked_sub(16)
                    .ok_or("truncated compiled module")?,
            )
            .ok_or("invalid compiled module")?;
        if data.len() > LIMIT || xxhash_rust::xxh3::xxh3_128(data).to_le_bytes() != sum {
            return Err("damaged compiled module".into());
        }
        let mut rest = data;
        let ModuleMetadata {
            version,
            options,
            imports,
            interface,
            types,
        } = ModuleMetadata::read(&mut rest)?;
        if interface.path != expected {
            return Err(format!(
                "expected module {expected}, found {}",
                interface.path
            ));
        }
        let ((coordinates, math, patterns, checked, body), records) =
            postcard::take_from_bytes::<(String, bool, bool, &[u8], &[u8])>(rest)
                .map_err(|_| "invalid compiled module")?;
        let end = data.len() - records.len();
        let tree = end - body.len()..end;
        let ir = postcard::to_allocvec(&interface).map_err(|e| e.to_string())?;
        let start = checked.as_ptr() as usize - data.as_ptr() as usize;
        let checked = start..start + checked.len();
        let input = Input {
            checked,
            tree,
            records: end..data.len(),
            bytes,
            ir: std::sync::OnceLock::new(),
        };
        Ok(Self {
            version,
            options,
            path: interface.path,
            publication: None,
            types: Some(types),
            checked: Vec::new(),
            imports,
            coordinates,
            math,
            patterns,
            ir,
            input: Some(input),
            records: Records::new(),
        })
    }

    pub fn types(&self) -> Option<&ModuleTypes> {
        self.types.as_ref()
    }

    pub fn encode(&self) -> Result<Vec<u8>, String> {
        if let Some(input) = &self.input {
            return Ok(input.bytes.clone());
        }
        let (interface, tree) = self.split()?;
        let types = self
            .types
            .as_ref()
            .ok_or("cannot publish a module before type checking")?;
        let header = postcard::to_allocvec(&(
            &self.version,
            &self.options,
            &self.imports,
            &interface,
            types,
        ))
        .map_err(|e| e.to_string())?;
        // Serialize by reference to avoid cloning the object archive.
        let data = postcard::to_allocvec(&(
            &self.coordinates,
            self.math,
            self.patterns,
            &self.checked,
            tree,
            &self.records,
        ))
        .map_err(|e| e.to_string())?;
        if header.len() + data.len() + MAGIC.len() + 20 > LIMIT {
            return Err("compiled module exceeds 128 MiB".into());
        }
        let mut bytes = Vec::with_capacity(MAGIC.len() + 36 + header.len() + data.len());
        bytes.extend(MAGIC);
        bytes.extend((header.len() as u32).to_le_bytes());
        bytes.extend(xxhash_rust::xxh3::xxh3_128(&header).to_le_bytes());
        bytes.extend(header);
        bytes.extend(data);
        bytes.extend(xxhash_rust::xxh3::xxh3_128(&bytes).to_le_bytes());
        Ok(bytes)
    }
}

/// Overlay explicit inputs on the project's disposable cache. Never copy
/// a dependency's object records into a newly published module.
pub struct LibraryStore<'a> {
    cache: Option<&'a dyn ModuleStore>,
    inputs: &'a BTreeMap<String, CompiledModule>,
    output: Option<CompiledModule>,
    roots: Vec<String>,
    captured: Mutex<Records>,
    symbols: Mutex<BTreeSet<String>>,
    shared: Mutex<BTreeSet<String>>,
    imports: Vec<String>,
    index: ObjectIndex<'a>,
    providers: Mutex<BTreeMap<String, &'a str>>,
    helpers: (bool, bool),
}

impl<'a> LibraryStore<'a> {
    pub fn new(
        cache: Option<&'a dyn ModuleStore>,
        inputs: &'a BTreeMap<String, CompiledModule>,
        output: Option<CompiledModule>,
    ) -> Result<Self, String> {
        let mut roots = Vec::new();
        if let Some(module) = &output {
            let (api, _) = module.split()?;
            roots = api
                .members
                .iter()
                .map(|n| crate::mangled_def_name(&module.path, n))
                .collect();
        }
        let mut imports = Vec::new();
        let mut index = ObjectIndex::new();
        for module in inputs.values() {
            let Some(input) = &module.input else { continue };
            let symbols: Directory<&str, &[u8]> =
                postcard::from_bytes(&input.bytes[input.records.clone()])
                    .map_err(|_| format!("invalid object directory for {}", module.path))?;
            for (name, sections) in symbols {
                // Shared and module-owned families both retain all
                // concrete definitions, including their relocation sets.
                let family = symbol_group(name);
                let provider = index
                    .entry(family)
                    .or_default()
                    .entry(&module.path)
                    .or_default();
                // Concrete specializations can share a signature and
                // body but own different relocations. Preserve each
                // definition within its family until symbol selection.
                provider.insert(name, sections);
            }
        }
        let mut helpers = (false, false);
        for input in inputs.values().chain(output.iter()) {
            for (path, _) in &input.imports {
                imports.push(path.clone());
            }
            helpers.0 |= input.math;
            helpers.1 |= input.patterns;
        }
        Ok(Self {
            cache,
            inputs,
            output,
            roots,
            captured: Mutex::default(),
            symbols: Mutex::default(),
            shared: Mutex::default(),
            imports,
            index,
            providers: Mutex::default(),
            helpers,
        })
    }
    fn capture(&self, name: &str, kind: &str, key: &[u8], bytes: &[u8]) {
        // CheckedUnit is authoritative. Function-cache candidates have
        // process-specific inference inputs and are never link inputs.
        if matches!(kind, "checked-10" | "std-checked-10") {
            return;
        }
        if let Some(unit) = &self.output {
            let entry = if name.starts_with(&crate::mangled_def_name(&unit.path, ""))
                || self.symbols.lock().unwrap().contains(name)
            {
                name.to_owned()
            } else if self.shared.lock().unwrap().contains(name) {
                format!("{SHARED}{name}")
            } else {
                return;
            };
            self.captured
                .lock()
                .unwrap()
                .entry(entry)
                .or_default()
                .entry(kind.into())
                .or_default()
                .insert(archive_block(kind, key), archive_block(kind, bytes));
        }
    }
    pub fn publication(&self) -> Option<&Publication> {
        self.output.as_ref()?.publication.as_ref()
    }

    pub fn finish(self) -> Result<Vec<u8>, String> {
        let mut unit = self.output.ok_or("no module selected")?;
        let publication = unit.publication.take().ok_or("expected a source module")?;
        let (api, base, checked) = publication
            .types
            .into_inner()
            .map_err(|_| "module check interrupted")?
            .ok_or("missing checked module")?;
        let (interface, original) = unit.split()?;
        let mut outline = klassic_span::with_span_base(base, || postcard::from_bytes(original))
            .map_err(|_| "invalid module declarations")?;
        crate::local_types::lift_local_types(&mut outline, base);
        checked.outline(&mut outline, &publication.prefix)?;
        let mut ir = postcard::to_allocvec(&interface).map_err(|e| e.to_string())?;
        ir.extend(
            klassic_span::with_span_base(base, || postcard::to_allocvec(&outline))
                .map_err(|e| e.to_string())?,
        );
        unit.ir = ir;
        unit.types = Some(api);
        unit.checked = klassic_span::with_span_base(base, || postcard::to_allocvec(&checked))
            .map_err(|e| format!("invalid checked section for {}: {e}", unit.path))?;
        unit.records = self
            .captured
            .into_inner()
            .map_err(|_| "module output interrupted")?;
        unit.encode()
    }
}

// Each native key and each object is independently compressed. Keys
// compare losslessly without decoding, and reading one body does not
// need to inflate the other collector convention. This is local to
// explicit modules, so project cache lookups do not pay for compression.
fn native_block(kind: &str) -> bool {
    matches!(kind, "native-text-7" | "std-native-text-7")
}

fn archive_block(kind: &str, bytes: &[u8]) -> Vec<u8> {
    if native_block(kind) {
        lz4_flex::block::compress_prepend_size(bytes)
    } else {
        bytes.to_vec()
    }
}

fn load_block(kind: &str, bytes: &[u8]) -> Option<Vec<u8>> {
    if !native_block(kind) {
        return Some(bytes.to_vec());
    }
    let (size, payload) = lz4_flex::block::uncompressed_size(bytes).ok()?;
    if size > LIMIT {
        return None;
    }
    let mut result = vec![0; size];
    let actual = lz4_flex::block::decompress_into(payload, &mut result).ok()?;
    (actual == size).then_some(result)
}

impl<'a> ModuleStore for LibraryStore<'a> {
    fn publishing(&self) -> Option<&str> {
        self.output.as_ref().map(CompiledModule::path)
    }
    fn module_ir(&self, path: &str) -> Option<&[u8]> {
        self.output
            .as_ref()
            .filter(|o| o.path == path)
            .or_else(|| self.inputs.get(path))
            .map(CompiledModule::module_ir)
    }
    fn resource_contracts(&self, path: &str) -> Option<Vec<u8>> {
        self.inputs.get(path)?.types()?.resource_contracts()
    }
    fn checked_unit(&self, path: &str) -> Option<&[u8]> {
        let module = self.inputs.get(path)?;
        if let Some(input) = &module.input {
            return input.bytes.get(input.checked.clone());
        }
        Some(&module.checked)
    }
    fn library_helpers(&self) -> (bool, bool) {
        self.helpers
    }
    fn library_locations(&self, path: &str) -> Option<&str> {
        self.output
            .as_ref()
            .filter(|unit| unit.path == path)
            .or_else(|| self.inputs.get(path))
            .map(|m| m.coordinates.as_str())
    }
    fn own_symbol(&self, module: &str, symbol: &str) {
        let module = module
            .strip_prefix("<stdlib ")
            .and_then(|n| n.strip_suffix('>'))
            .unwrap_or(module);
        if self.output.as_ref().is_some_and(|unit| unit.path == module) {
            self.symbols.lock().unwrap().insert(symbol.to_owned());
        } else if let Some(input) = self.inputs.get(module) {
            self.providers
                .lock()
                .unwrap()
                .insert(symbol.to_owned(), &input.path);
        }
    }
    fn shared_symbol(&self, symbol: &str) {
        self.shared.lock().unwrap().insert(symbol.to_owned());
    }
    fn library_imports(&self) -> &[String] {
        &self.imports
    }
    fn roots(&self) -> &[String] {
        &self.roots
    }
    fn link_roots(&self) -> Vec<String> {
        let mut roots = self.roots.clone();
        if self.output.is_some() {
            let owned = self.symbols.lock().unwrap();
            roots.extend(
                owned
                    .iter()
                    .filter(|n| {
                        n.starts_with("__ext_")
                            || n.starts_with("klassicSizedInstance")
                            || n.starts_with("klassicSizedExt")
                            || klassic_syntax::is_default_name(n)
                    })
                    .cloned(),
            );
        }
        roots
    }
    fn provide(&self, kind: &str, provider: &str, stamp: &[u8]) -> usize {
        self.cache
            .map_or(0, |cache| cache.provide(kind, provider, stamp))
    }

    fn depends(&self, kind: &str, provider: &str, consumer: &str, stamp: &[u8]) -> bool {
        // An explicitly supplied library can carry a newer record than
        // the one this project used last time. Always try its exact key.
        self.cache
            .is_some_and(|c| c.depends(kind, provider, consumer, stamp))
            && self.inputs.is_empty()
    }
    fn read(&self, kind: &str, key: &[u8]) -> Option<Vec<u8>> {
        self.cache?.read(kind, key)
    }
    fn published_object(&self, name: &str, kind: &str, key: &[u8]) -> Option<Vec<u8>> {
        let symbol = symbol_group(name);
        if self.shared.lock().unwrap().contains(name) {
            let family = format!("{SHARED}{symbol}");
            return self.index.get(family.as_str()).and_then(|providers| {
                let exact = archive_block(kind, key);
                let full = format!("{SHARED}{name}");
                let lookup = |sections: &Sections<&str, &'a [u8]>| {
                    load_block(kind, sections.get(kind)?.get(exact.as_slice())?)
                };
                providers.values().find_map(|variants| {
                    variants
                        .get(full.as_str())
                        .and_then(lookup)
                        .or_else(|| variants.values().find_map(lookup))
                })
            });
        }
        self.index
            .get(symbol)
            .and_then(|providers| {
                if let Some(owner) = self.providers.lock().unwrap().get(name).copied() {
                    return providers.get(owner);
                }
                // A backend can request a qualified initializer or
                // specialization without first declaring a function.
                let mut candidates = providers
                    .iter()
                    .filter(|(path, _)| symbol.starts_with(&crate::mangled_def_name(path, "")));
                let (_, found) = candidates.next()?;
                candidates.next().is_none().then_some(found)
            })
            .and_then(|variants| {
                let packed;
                let key = if native_block(kind) {
                    packed = archive_block(kind, key);
                    packed.as_slice()
                } else {
                    key
                };
                let lookup =
                    |sections: &Sections<&str, &'a [u8]>| sections.get(kind)?.get(key).copied();
                variants
                    .get(name)
                    .and_then(lookup)
                    .or_else(|| variants.values().find_map(lookup))
            })
            .and_then(|v| load_block(kind, v))
    }
    fn write(&self, kind: &str, key: &[u8], bytes: &[u8]) {
        if let Some(cache) = self.cache {
            cache.write(kind, key, bytes);
        }
    }
    fn reused(&self, name: &str, kind: &str, key: &[u8], bytes: &[u8]) {
        self.capture(name, kind, key, bytes);
    }
    fn write_named(&self, name: &str, kind: &str, key: &[u8], bytes: &[u8]) {
        self.capture(name, kind, key, bytes);
        self.write(kind, key, bytes);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn check_imports_before_opening_checked_code() {
        use crate::{BuildSession, UserModuleSource, compile_program_in};
        use klassic_syntax::Expr;
        let config = NativeCompilerConfig::default();
        let text = r#"module lib
def secret(): Int = 41
export {
    record Point { x: Int }
    typeclass Cost<a> where { cost: (a) => Int }
    instance Cost<Point> where { def cost(p: Point): Int = p.x }
    extension (this: Point) { def plus(n: Int): Int = this.x + n }
    val offset: Int = secret()
    def id<a>(x: a): a = x
    def answer(n: Int = 1): Int = offset + n
}
"#;
        let source = |text: &str| UserModuleSource {
            path: "lib".into(),
            source: text.to_owned(),
            directory: ".".into(),
        };
        let output = CompiledModule::prepare(text, Path::new("lib.kl"), config).unwrap();
        let inputs = BTreeMap::new();
        let store = LibraryStore::new(None, &inputs, Some(output)).unwrap();
        let prelude = include_str!("../../../stdlib/prelude.kl");
        let session = BuildSession {
            store: Some(&store),
            publication: store.publication(),
            objects_only: true,
            ..Default::default()
        };
        compile_program_in(
            "<expression>",
            prelude,
            "import lib\n()",
            &[source(text)],
            config,
            session,
        )
        .0
        .unwrap();
        let bytes = store.finish().unwrap();
        let mut module = CompiledModule::read_owned(bytes, "lib").unwrap();
        let tree: Expr = postcard::from_bytes(module.split().unwrap().1).unwrap();
        fn inspect(expr: &Expr, count: &mut usize) {
            assert!(!matches!(expr, Expr::DefDecl { .. } | Expr::VarDecl { .. }));
            *count += usize::from(matches!(expr, Expr::CompiledBinding { .. }));
            expr.for_each_child(&mut |child| inspect(child, count));
        }
        let mut count = 0;
        inspect(&tree, &mut count);
        assert!(count >= 7);
        let locations = module.locations();
        // The container has passed integrity checks. Simulate a reader
        // that can provide declarations but no checked implementation.
        module.input.as_mut().unwrap().checked = 0..0;
        let inputs = BTreeMap::from([("lib".to_owned(), module)]);
        let store = LibraryStore::new(None, &inputs, None).unwrap();
        let check = |expr: &str| {
            let session = BuildSession {
                store: Some(&store),
                ..Default::default()
            };
            compile_program_in(
                "client.kl",
                prelude,
                &format!("import lib\n{expr}"),
                &[source(&locations)],
                config,
                session,
            )
            .0
            .unwrap_err()
            .to_string()
        };
        for invalid in [
            "answer(true)",
            "cost(true)",
            "id(1) + false",
            "secret()",
            "def bad(p: Point): Int = p.plus(false)",
        ] {
            let message = check(invalid);
            assert!(
                message.contains("client.kl") && !message.contains("invalid checked unit"),
                "{invalid} {message}"
            );
        }
        let message = check("def use(p: Point): Int = p.plus(cost(p))\nprintln(id(answer()))");
        assert!(message.contains("invalid checked unit lib"), "{message}");
    }

    #[test]
    fn native_archive_blocks_are_independent_and_bounded() {
        let k = "std-native-text-7";
        let raw = b"same instructions and operand offsets".repeat(300);
        let mut block = archive_block(k, &raw);
        assert!(block.len() < raw.len());
        assert_eq!(load_block(k, &block).unwrap(), raw);
        assert_eq!(load_block("checked-6", &block).unwrap(), block);
        assert!(load_block(k, &block[..3]).is_none());
        block[..4].copy_from_slice(&((raw.len() + 1) as u32).to_le_bytes());
        assert!(load_block(k, &block).is_none());
        block[..4].copy_from_slice(&u32::MAX.to_le_bytes());
        assert!(load_block(k, &block).is_none());
    }

    #[test]
    fn changing_the_toolchain_or_options_rejects_an_otherwise_intact_artifact() {
        let config = NativeCompilerConfig::default();
        let mut unit = CompiledModule::prepare(
            "module lib\nexport def answer(): Int = 42\n",
            Path::new("lib.kl"),
            config,
        )
        .unwrap();
        assert!(unit.encode().is_err());
        let tree = postcard::from_bytes(unit.split().unwrap().1).unwrap();
        unit.types = Some(ModuleTypes::check(&tree, &[]).unwrap());
        let bytes = unit.encode().unwrap();
        let loaded = CompiledModule::read(&bytes, "lib").unwrap();
        assert_eq!(loaded.original_bytes(), Some(bytes.as_slice()));
        assert!(loaded.compatible(config));
        assert!(!loaded.compatible(NativeCompilerConfig {
            keep_variables: !config.keep_variables,
            ..config
        }));
        assert!(CompiledModule::read(&bytes, "other").is_err());
        let mut previous = unit.encode().unwrap();
        for version in [5, 6, 7] {
            previous[MAGIC.len() - 1] = version;
            assert!(ModuleMetadata::read(previous.as_slice()).is_err());
        }
        unit.version.push_str("-obsolete");
        let obsolete = unit.encode().unwrap();
        assert!(matches!(CompiledModule::read(&obsolete, "lib"),
            Err(msg) if msg.contains("incompatible compiler")));
    }
}
