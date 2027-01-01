pub mod application;
pub mod gc_abi;
#[cfg(test)]
mod gc_atomic_tests;
#[cfg(all(test, target_os = "linux", target_arch = "x86_64"))]
mod gc_barrier_harness_tests;
mod gc_codegen;
#[cfg(test)]
mod gc_load_fast_tests;
mod gc_model;
#[cfg(test)]
mod gc_store_fast_tests;
#[cfg(test)]
mod gc_test_program;
#[cfg(test)]
mod gc_windows_tests;

pub mod icon;

use klassic_span::collections::{HashMap, HashSet};
use std::cell::RefCell;
use std::fmt;

pub use embedded::{embedded_files, embedded_paths};
use type_names::{TypeNames, Unit, unclear_message};

use klassic_rewrite::rewrite_expression;
use klassic_runtime::{
    STD_DNS_UNIX_SOURCE, STD_DNS_WINDOWS_SOURCE, STD_FILE_LINUX_SOURCE, STD_FILE_MACOS_SOURCE,
    STD_FILE_WINDOWS_SOURCE, STD_FONT_LINUX_SOURCE, STD_FONT_MACOS_SOURCE, STD_FONT_WIN32_SOURCE,
    STD_GUI_APPKIT_SOURCE, STD_GUI_GTK_SOURCE, STD_GUI_WIN32_SOURCE, STD_NET_LINUX_SOURCE,
    STD_NET_MACOS_SOURCE, STD_NET_WINDOWS_SOURCE, STD_PARALLEL_LINUX_SOURCE,
    STD_PARALLEL_MACOS_SOURCE, STD_PARALLEL_WINDOWS_SOURCE, STD_TERMINAL_LINUX_SOURCE,
    STD_TERMINAL_MACOS_SOURCE, STD_TERMINAL_WINDOWS_SOURCE, STD_TLS_UNIX_SOURCE,
    STD_TLS_WINDOWS_SOURCE, STD_WINDOWS_UNIX_SOURCE, STD_WINDOWS_WIN32_SOURCE, STDLIB_MODULES,
};
use klassic_span::{Diagnostic, SourceFile, Span};
use klassic_syntax::{
    DefDetails, Expr, MODULE_PREFIX, MatchArm, Pattern, StringPart, TypeAnnotation, module_ending,
    parse_source, with_written_names,
};
use klassic_types::proof::{ProofConfig, analyze_proofs};
use klassic_types::{CheckedProgram, arrange_method_calls, typecheck_program_isolated_typed};

pub use klassic_wasm::WasmTarget;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct NativeCompilerConfig {
    pub wasm: Option<WasmTarget>,
    pub target: NativeTarget,
    pub deny_trust: bool,
    pub warn_trust: bool,
    /// Only whether the program can be built is wanted, not the executable.
    pub problems_only: bool,
    /// `--deny-warnings`: a program with warnings does not build.
    pub deny_warnings: bool,
    /// For a debugger: every variable has its value until its scope ends, also
    /// when the program does not read it any more.
    pub keep_variables: bool,
    /// `--gc-log`: the emitted program prints one line of GC statistics
    /// to stderr at exit (collections, allocations, bytes, max/total
    /// pause nanoseconds). Off by default; zero cost when off.
    pub gc_log: bool,
    /// Write the generational GC report as a JSON object.
    pub gc_log_json: bool,
    /// Validate heap invariants at the end of a direct generational run.
    pub gc_verify: bool,
    /// Keep individual global stop timings for the exit report.
    pub gc_pause_samples: bool,
    /// Return the physical backing of retired ordinary Linux heap pages.
    pub gc_discard_retired: bool,
    /// `--gc-stress`: the emitted `gc_alloc` runs a full collection
    /// before every allocation attempt. Turns any pointer left
    /// unrooted across an allocation into a deterministic crash rather
    /// than a size-dependent heisenbug — the standing bug-shaker for
    /// the collector's staging invariants.
    pub gc_stress: bool,
    /// Touch the direct generational heap before managed execution.
    pub gc_pre_touch: bool,
    /// `--gc-epoch-stress`: start the generational collector's 32-bit
    /// epochs just below their wrap points (`production/epoch_wrap.rs`).
    pub gc_epoch_stress: bool,
    /// `--gc-hard-max`: the direct generational heap's size in bytes (0:
    /// the default, 4 GiB). Validated against the supported range
    /// (`gc_codegen::production::HeapGeometry`).
    pub gc_hard_max: u64,
    /// `--gc-soft-max` (0: unset): lowers the direct generational mark
    /// triggers (`gc_codegen::production::HeapBounds`).
    pub gc_soft_max: u64,
    /// Maximum GC workers on a direct generational build (1..=4).
    /// CPU availability and the mark backlog still govern participation.
    pub gc_workers: Option<u8>,
    pub gc_live_limit: u64,
    pub gc_young_rate_limit: u64,
    pub gc_allocation_rate_limit: u64,
    /// `--gc-min-heap` (0: unset): committed bytes delayed uncommit keeps.
    pub gc_min_heap: u64,
    /// `--gc-uncommit-delay-ms` in nanoseconds: release idle free heap
    /// pages after this long (None: keep them committed).
    pub gc_uncommit_delay_ns: Option<u64>,
    pub gc_large_pages: GcLargePages,
    /// `--gc-poison`: heap-stored pointers are colored with the BAD
    /// color, so the load-barrier slow path runs on every load and any
    /// unbarriered dereference faults on a non-canonical address.
    pub gc_poison: bool,
    /// `--gc=generational`: select the opt-in generational collector.
    pub gc_generational: bool,
    /// Print the value of the user's final top-level expression, the way
    /// `klassic -e` and the REPL show a result. A final declaration prints
    /// `()`.
    pub print_final_value: bool,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum GcLargePages {
    #[default]
    Off,
    Try,
    Required,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Default, serde::Serialize, serde::Deserialize)]
pub enum NativeTarget {
    #[default]
    LinuxX86_64,
    LinuxAarch64,
    MacosAarch64,
    WindowsX86_64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeArchitecture {
    X86_64,
    Aarch64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeBackend {
    DirectX86_64,
    DirectAarch64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeEndianness {
    Little,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct NativeDataLayout {
    pub pointer_width_bits: u8,
    pub endianness: NativeEndianness,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeOperatingSystem {
    Linux,
    MacOs,
    Windows,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeAbi {
    Gnu,
    Apple,
    Msvc,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct NativeTargetSpec {
    pub target: NativeTarget,
    pub canonical_name: &'static str,
    pub standard_triple: &'static str,
    pub aliases: &'static [&'static str],
    pub architecture: NativeArchitecture,
    pub backend: NativeBackend,
    pub data_layout: NativeDataLayout,
    pub operating_system: NativeOperatingSystem,
    pub abi: NativeAbi,
    pub executable_format: NativeExecutableFormat,
    /// Support tier as documented in docs/native-coverage.md: "0" is
    /// the must-stay-green tier, "1" is supported but younger.
    pub tier: &'static str,
}

// Linux executables need no C library, so there is one kind for all of them.
const LINUX_X86_64_ALIASES: &[&str] = &[
    "linux-x86_64",
    "x86_64-unknown-linux-gnu",
    "x86_64-unknown-linux-musl",
];
const X86_64_DATA_LAYOUT: NativeDataLayout = NativeDataLayout {
    pointer_width_bits: 64,
    endianness: NativeEndianness::Little,
};
const AARCH64_DATA_LAYOUT: NativeDataLayout = X86_64_DATA_LAYOUT;

const LINUX_AARCH64_ALIASES: &[&str] = &[
    "linux-aarch64",
    "aarch64-unknown-linux-gnu",
    "aarch64-unknown-linux-musl",
];
const MACOS_AARCH64_ALIASES: &[&str] = &["macos-aarch64", "aarch64-apple-darwin"];
const WINDOWS_X86_64_ALIASES: &[&str] = &["windows-x86_64", "x86_64-pc-windows-msvc"];

const NATIVE_TARGET_SPECS: &[NativeTargetSpec] = &[
    NativeTargetSpec {
        target: NativeTarget::LinuxX86_64,
        canonical_name: "linux-x86_64",
        standard_triple: "x86_64-unknown-linux-gnu",
        aliases: LINUX_X86_64_ALIASES,
        architecture: NativeArchitecture::X86_64,
        backend: NativeBackend::DirectX86_64,
        data_layout: X86_64_DATA_LAYOUT,
        operating_system: NativeOperatingSystem::Linux,
        abi: NativeAbi::Gnu,
        executable_format: NativeExecutableFormat::Elf64,
        tier: "0",
    },
    NativeTargetSpec {
        target: NativeTarget::LinuxAarch64,
        canonical_name: "linux-aarch64",
        standard_triple: "aarch64-unknown-linux-gnu",
        aliases: LINUX_AARCH64_ALIASES,
        architecture: NativeArchitecture::Aarch64,
        backend: NativeBackend::DirectAarch64,
        data_layout: AARCH64_DATA_LAYOUT,
        operating_system: NativeOperatingSystem::Linux,
        abi: NativeAbi::Gnu,
        executable_format: NativeExecutableFormat::Elf64,
        tier: "1",
    },
    NativeTargetSpec {
        target: NativeTarget::MacosAarch64,
        canonical_name: "macos-aarch64",
        standard_triple: "aarch64-apple-darwin",
        aliases: MACOS_AARCH64_ALIASES,
        architecture: NativeArchitecture::Aarch64,
        backend: NativeBackend::DirectAarch64,
        data_layout: AARCH64_DATA_LAYOUT,
        operating_system: NativeOperatingSystem::MacOs,
        abi: NativeAbi::Apple,
        executable_format: NativeExecutableFormat::MachO64,
        tier: "1",
    },
    // Reuses the entire DirectX86_64 (Linux) codegen: the generated
    // machine code is identical Win64-compatible x86_64 instructions,
    // this target only swaps the OS boundary (syscalls -> kernel32
    // imports via Win64 shims, see `emit_syscall_number`'s Windows
    // tripwire) and the container format (PE64 instead of ELF64, see
    // `pe.rs`).
    NativeTargetSpec {
        target: NativeTarget::WindowsX86_64,
        canonical_name: "windows-x86_64",
        standard_triple: "x86_64-pc-windows-msvc",
        aliases: WINDOWS_X86_64_ALIASES,
        architecture: NativeArchitecture::X86_64,
        backend: NativeBackend::DirectX86_64,
        data_layout: X86_64_DATA_LAYOUT,
        operating_system: NativeOperatingSystem::Windows,
        abi: NativeAbi::Msvc,
        executable_format: NativeExecutableFormat::Pe64,
        tier: "0",
    },
];

/// A target that is acknowledged by the compiler but not yet wired up
/// to a working backend. Listing planned targets here lets `--target`
/// produce a "recognized but not implemented yet" diagnostic instead of
/// a generic "unknown target" error, which matches the roadmap's
/// `TargetSpec`-style diagnostic policy.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PlannedTarget {
    pub triple: &'static str,
    pub aliases: &'static [&'static str],
    pub backend: &'static str,
    pub artifact: &'static str,
    pub tier: u8,
}

const PLANNED_TARGETS: &[PlannedTarget] = &[PlannedTarget {
    triple: "wasm32-wasi",
    aliases: &["wasm-wasi"],
    backend: "wasm",
    artifact: "wasm-module",
    tier: 2,
}];

/// Result of recognising a `--target` argument. Distinguishing
/// `Supported`, `Planned`, and `Unknown` lets the CLI emit the right
/// diagnostic without inventing one per call site.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TargetRecognition {
    Supported(NativeTarget),
    Planned(&'static PlannedTarget),
    Unknown,
}

impl NativeTarget {
    pub const SUPPORTED_NAMES: &'static [&'static str] = &[
        "linux-x86_64",
        "x86_64-unknown-linux-gnu",
        "x86_64-unknown-linux-musl",
        "linux-aarch64",
        "aarch64-unknown-linux-gnu",
        "aarch64-unknown-linux-musl",
        "macos-aarch64",
        "aarch64-apple-darwin",
        "windows-x86_64",
        "x86_64-pc-windows-msvc",
        "native",
    ];

    pub fn supported_names() -> &'static [&'static str] {
        Self::SUPPORTED_NAMES
    }

    pub fn supported_names_vec() -> Vec<&'static str> {
        let mut names = Self::supported_specs()
            .iter()
            .flat_map(|spec| spec.aliases.iter().copied())
            .collect::<Vec<_>>();
        if Self::host().is_some() {
            names.push("native");
        }
        names
    }

    pub fn supported_names_csv() -> String {
        Self::supported_names_vec().join(", ")
    }

    pub fn supported_specs() -> &'static [NativeTargetSpec] {
        NATIVE_TARGET_SPECS
    }

    pub fn parse(name: &str) -> Option<Self> {
        if name == "native" {
            return Self::host();
        }
        Self::supported_specs()
            .iter()
            .find(|spec| spec.aliases.contains(&name))
            .map(|spec| spec.target)
    }

    /// The direct-backend target this build of the compiler runs on,
    /// if any. A target-less `build` compiles for the detected host.
    pub fn host() -> Option<Self> {
        if cfg!(all(target_os = "linux", target_arch = "x86_64")) {
            Some(Self::LinuxX86_64)
        } else if cfg!(all(target_os = "linux", target_arch = "aarch64")) {
            Some(Self::LinuxAarch64)
        } else if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
            Some(Self::MacosAarch64)
        } else if cfg!(all(target_os = "windows", target_arch = "x86_64")) {
            Some(Self::WindowsX86_64)
        } else {
            None
        }
    }

    pub fn name(self) -> &'static str {
        self.spec().canonical_name
    }

    pub fn standard_triple(self) -> &'static str {
        self.spec().standard_triple
    }

    pub fn architecture(self) -> NativeArchitecture {
        self.spec().architecture
    }

    pub fn backend(self) -> NativeBackend {
        self.spec().backend
    }

    pub fn data_layout(self) -> NativeDataLayout {
        self.spec().data_layout
    }

    pub fn pointer_width_bits(self) -> u8 {
        self.data_layout().pointer_width_bits
    }

    pub fn endianness(self) -> NativeEndianness {
        self.data_layout().endianness
    }

    pub fn operating_system(self) -> NativeOperatingSystem {
        self.spec().operating_system
    }

    pub fn abi(self) -> NativeAbi {
        self.spec().abi
    }

    pub fn executable_format(self) -> NativeExecutableFormat {
        self.spec().executable_format
    }

    pub fn spec(self) -> &'static NativeTargetSpec {
        Self::supported_specs()
            .iter()
            .find(|spec| spec.target == self)
            .expect("every NativeTarget variant must have a NativeTargetSpec")
    }

    /// Returns metadata for every target the compiler acknowledges, in
    /// the order they appear in the target matrix.
    pub fn planned_targets() -> &'static [PlannedTarget] {
        PLANNED_TARGETS
    }

    /// Recognises a `--target` argument as supported, planned, or
    /// unknown. Used to pick the right diagnostic at the call site.
    pub fn recognize(name: &str) -> TargetRecognition {
        if name == "native" {
            return match Self::host() {
                Some(target) => TargetRecognition::Supported(target),
                None => TargetRecognition::Unknown,
            };
        }
        if let Some(target) = Self::parse(name) {
            return TargetRecognition::Supported(target);
        }
        if let Some(planned) = PLANNED_TARGETS
            .iter()
            .find(|planned| planned.triple == name || planned.aliases.contains(&name))
        {
            return TargetRecognition::Planned(planned);
        }
        TargetRecognition::Unknown
    }

    /// Renders the target matrix as a human-readable table. Used by the
    /// `klassic targets` subcommand. Format mirrors
    /// `docs/native-coverage.md#target-matrix`.
    pub fn target_matrix() -> String {
        let mut lines = Vec::new();
        lines.push(format!(
            "{:<32}{:<15}{:<14}{:<6}{}",
            "TARGET", "BACKEND", "ARTIFACT", "TIER", "STATUS"
        ));
        for spec in Self::supported_specs() {
            lines.push(format!(
                "{:<32}{:<15}{:<14}{:<6}{}",
                spec.standard_triple,
                spec.backend.name(),
                "executable",
                spec.tier,
                "supported"
            ));
        }
        for planned in PLANNED_TARGETS {
            lines.push(format!(
                "{:<32}{:<15}{:<14}{:<6}{}",
                planned.triple, planned.backend, planned.artifact, planned.tier, "planned"
            ));
        }
        lines.join("\n")
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NativeExecutableFormat {
    Elf64,
    MachO64,
    Pe64,
}

impl NativeArchitecture {
    fn elf_machine(self) -> u16 {
        match self {
            NativeArchitecture::X86_64 => 62,
            NativeArchitecture::Aarch64 => 183,
        }
    }
}

impl NativeBackend {
    pub fn name(self) -> &'static str {
        match self {
            NativeBackend::DirectX86_64 => "direct-x86_64",
            NativeBackend::DirectAarch64 => "direct-aarch64",
        }
    }

    pub fn architecture(self) -> NativeArchitecture {
        match self {
            NativeBackend::DirectX86_64 => NativeArchitecture::X86_64,
            NativeBackend::DirectAarch64 => NativeArchitecture::Aarch64,
        }
    }
}

impl NativeEndianness {
    fn elf_data_encoding(self) -> u8 {
        match self {
            NativeEndianness::Little => 1,
        }
    }
}

/// The text a run-time error's position refers to.
#[derive(Clone, Debug)]
struct ProgramSource {
    source: SourceFile,
    user_view: Option<UserSourceView>,
}

impl From<SourceFile> for ProgramSource {
    fn from(source: SourceFile) -> Self {
        Self {
            source,
            user_view: None,
        }
    }
}

impl Default for ProgramSource {
    fn default() -> Self {
        SourceFile::new("", "").into()
    }
}

impl ProgramSource {
    /// `file:line:column in function` of a call; `None` for one that is not
    /// in the user's program or a module.
    fn place_of_call(&self, span: Span) -> Option<String> {
        let view = self.user_view.as_ref()?;
        let place = view.locate(span)?;
        Some(match view.function_at(span) {
            Some(function) => format!("{place} in {function}"),
            None => place,
        })
    }

    /// `file:line:column: ` of the start of `span`, followed by the innermost
    /// function it is written in.
    fn error_prefix(&self, span: Span) -> String {
        if let Some(view) = &self.user_view
            && let Some(place) = view.locate(span)
        {
            return match view.function_at(span) {
                Some(function) => format!("{place}: {function}: "),
                None => format!("{place}: "),
            };
        }
        let (line, column) = self.source.line_col(span.start);
        format!("{}:{line}:{column}: ", self.source.name())
    }
}

#[derive(Clone, Debug)]
pub struct NativeCompileError {
    source: SourceFile,
    user_view: UserSourceView,
    diagnostic: Diagnostic,
}

impl NativeCompileError {
    fn with_view(
        source: SourceFile,
        user_view: UserSourceView,
        mut diagnostic: Diagnostic,
    ) -> Self {
        diagnostic.message = with_written_names(&diagnostic.message);
        for further in &mut diagnostic.further {
            further.message = with_written_names(&further.message);
        }
        Self {
            source,
            user_view,
            diagnostic,
        }
    }

    pub fn diagnostic(&self) -> &Diagnostic {
        &self.diagnostic
    }
}

impl NativeCompileError {
    fn write_one(&self, f: &mut fmt::Formatter<'_>, diagnostic: &Diagnostic) -> fmt::Result {
        if let Some(span) = diagnostic.span
            && let Some(place) = self.user_view.locate(span)
        {
            let severity = match diagnostic.severity {
                klassic_span::Severity::Error => "",
                klassic_span::Severity::Warning => "warning: ",
            };
            write!(f, "{place}: {severity}{}", diagnostic.message)?;
            return match self.user_view.excerpt(span) {
                Some(excerpt) => write!(f, "\n{excerpt}"),
                None => Ok(()),
            };
        }
        write!(f, "{}", diagnostic.render(&self.source))
    }
}

/// For each error a line that says where and what, and the source below it.
impl fmt::Display for NativeCompileError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.write_one(f, &self.diagnostic)?;
        for further in &self.diagnostic.further {
            writeln!(f)?;
            self.write_one(f, further)?;
        }
        Ok(())
    }
}

#[allow(clippy::result_large_err)]
pub fn compile_source_to_elf(
    name: &str,
    text: &str,
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, NativeCompileError> {
    let config = NativeCompilerConfig {
        target: NativeTarget::LinuxX86_64,
        ..config
    };
    compile_source_for_target(name, text, config)
}

mod artifacts;
mod dependency_graph;
pub use dependency_graph::DependencyGraph;
mod library;
/// Build-time identity of the compiler sources, runtime and bundled library.
/// Shared by published modules and the disposable project cache.
pub const COMPILER_ABI: &str = env!("KLASSIC_ABI");
pub use interface::{Declaration as ModuleDeclaration, Interface as ModuleInterface};
pub use library::{CompiledModule, LibraryStore, ModuleMetadata};
mod interface;
pub use artifacts::{BuildSession, ModuleStore};
mod arguments;
mod builtin_helpers;
mod cipher_instructions;
mod coverage;
mod debug_info;
mod deprecation;
mod divide_by_constant;
mod double_format;
mod double_parse;
mod duplicates;
mod embedded;
mod expr_walk;
mod extension_clashes;
mod foreign_abi;
mod function_values;
mod gc_layout;
mod gc_options;
mod gc_shape;
mod indexed;
mod inspect;
mod json_forms;
mod late_bindings;
mod legacy_gc;
mod lints;
mod local_functions;
mod local_types;
#[allow(clippy::result_large_err)]
mod monomorphize;
mod numeric_fold;
mod operator_instances;
mod own_names;
mod owned_tables;

mod generator;
pub use generator::generator_object::{NATIVE_LAYOUT, NativePatch, prepare_relink};
#[allow(clippy::result_large_err)]
mod generic_lambdas;
mod machine;
mod macho;
pub use macho::sha256;
mod pe;
mod portable_asm;
mod reachable;
mod record_copies;
mod root_lifetimes;
mod source_view;
mod type_aliases;
mod type_names;
mod windows_console;
mod windows_system;
pub use coverage::{COVERAGE_VARIABLE, Probe};
pub use generator::generator_profile::{PROFILE_VARIABLE, PROFILED_CALLS, ProfiledPlace};

/// What a program tells about its run, and what the numbers in that mean.
enum Measure<'a> {
    Coverage(&'a mut Vec<Probe>),
    Profile(&'a mut Vec<ProfiledPlace>),
}

impl Measure<'_> {
    /// The same for another attempt to compile the program.
    fn again(&mut self) -> Measure<'_> {
        match self {
            Measure::Coverage(probes) => Measure::Coverage(probes),
            Measure::Profile(places) => Measure::Profile(places),
        }
    }
}

pub use everyday::EVERYDAY_MODULES;
use everyday::TakenModule;
pub use inspect::{Problem, find_problems, notes_for, notes_in_editor};
use source_view::UserSourceView;
mod elf;
mod everyday;
mod x64_asm;
mod x64_machine;
mod x64_runtime;
use x64_asm::*;
use x64_runtime::*;

/// Heap bounds for a direct generational build
/// (`--gc-hard-max`, `--gc-soft-max`, `--gc-min-heap`,
/// `--gc-uncommit-delay-ms`).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct GenerationalBackendConfig {
    pub hard_max: u64,
    pub min_heap: u64,
    pub soft_max: u64,
    pub uncommit_delay_ns: Option<u64>,
}

#[allow(clippy::result_large_err)]
pub fn compile_source_for_target(
    name: &str,
    text: &str,
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, NativeCompileError> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: "",
        user: text,
        modules: &[],
    };
    compile_and_warn(program, config, None).map(|(bytes, _)| bytes)
}

/// How to tell that the collector has moved an object, for debuggers: where
/// from its start there is a word, and what the lower half of it is then. The
/// other bits count from the start of the heap to the new place.
pub fn moved_object_mark() -> (i32, i32) {
    use gc_codegen::production::{MOVED, MOVED_WORD};
    (MOVED_WORD, MOVED)
}

/// Compile `user_text` as if `prelude_text` were prepended in front of it.
/// User-facing diagnostics and runtime error messages are remapped so user
/// line numbers stay 1-based — the prelude is invisible to the user.
#[allow(clippy::result_large_err)]
pub fn compile_source_with_prelude_to_elf(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, NativeCompileError> {
    let config = NativeCompilerConfig {
        target: NativeTarget::LinuxX86_64,
        ..config
    };
    compile_source_with_prelude_for_target(name, prelude_text, user_text, config)
}

/// Compile `user_text` as if `prelude_text` were prepended in front of it for
/// the selected native target.
#[allow(clippy::result_large_err)]
pub fn compile_source_with_prelude_for_target(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, NativeCompileError> {
    compile_source_with_prelude_and_modules_for_target(name, prelude_text, user_text, &[], config)
}

/// The program, its modules, and what they import from the standard library.
fn texts_of_program<'a>(
    program: ProgramTexts<'a>,
    taken: &[TakenModule],
    target: NativeTarget,
    wasm: Option<WasmTarget>,
) -> Vec<&'a str> {
    // Discover helpers in exactly the implementation that gets compiled.
    // In particular the browser GUI does not use native drawing routines.
    let implementation = |path: &str| target_library_text(path, target, wasm, None).ok();
    let mut texts = vec![program.user];
    texts.extend(program.modules.iter().map(|module| module.source.as_str()));
    texts.extend(
        taken
            .iter()
            .filter(|taken| {
                program
                    .session
                    .store
                    .is_none_or(|s| s.module_ir(taken.module).is_none())
            })
            .filter_map(|taken| implementation(taken.module)),
    );
    let mut seen = HashSet::default();
    let mut next = 0;
    let mut imports = program
        .session
        .store
        .map_or(&[][..], ModuleStore::library_imports);
    while next < texts.len() {
        let source = klassic_syntax::module_paths(texts[next]);
        for module in source
            .imports
            .iter()
            .map(|(name, _)| name.as_str())
            .chain(imports.iter().map(String::as_str))
        {
            // `std.math.sin` names a member of `std.math`.
            let outer = module.rsplit_once('.').map_or("", |(outer, _)| outer);
            for path in [module, outer] {
                if program
                    .session
                    .store
                    .is_none_or(|s| s.module_ir(path).is_none())
                    && let Some(source) = implementation(path)
                    && !seen.contains(path)
                {
                    seen.insert(path.to_owned());
                    texts.push(source);
                }
            }
        }
        imports = &[];
        next += 1;
    }
    texts
}

/// What is compiled, as it was written.
#[derive(Clone, Copy)]
struct ProgramTexts<'a> {
    session: BuildSession<'a>,
    name: &'a str,
    prelude: &'a str,
    user: &'a str,
    modules: &'a [UserModuleSource],
}

/// The text the compiler works on, and where the user's program is in it.
fn bundle(
    program: ProgramTexts<'_>,
    taken: &[TakenModule],
    target: NativeTarget,
    wasm: Option<WasmTarget>,
) -> (SourceFile, UserSourceView) {
    let ProgramTexts {
        name,
        prelude: prelude_text,
        user: user_text,
        ..
    } = program;
    if prelude_text.is_empty() {
        let source = SourceFile::new(name, user_text);
        return (source.clone(), UserSourceView::new(source, 0));
    }
    let mut bundled = String::with_capacity(prelude_text.len() + user_text.len() + 1);
    bundled.push_str(prelude_text);
    if !prelude_text.ends_with('\n') {
        bundled.push('\n');
    }
    // Builtins with no hand-emitted lowering, written in Klassic instead.
    bundled.push_str(builtin_helpers::HELPERS);
    let texts = texts_of_program(program, taken, target, wasm);
    let helpers = program
        .session
        .store
        .map_or((false, false), ModuleStore::library_helpers);
    if helpers.0 || texts.iter().any(|text| builtin_helpers::uses_math(text)) {
        bundled.push_str(builtin_helpers::MATH_HELPERS);
    }
    if helpers.1 || texts.iter().any(|text| builtin_helpers::uses_matches(text)) {
        bundled.push_str(builtin_helpers::MATCHES_HELPER);
    }
    if !prelude_text.ends_with('\n') {
        bundled.push('\n');
    }
    let prelude_byte_offset = bundled.len();
    bundled.push_str(user_text);
    let source = SourceFile::new("<bundled>", bundled);
    let user_view = UserSourceView::new(SourceFile::new(name, user_text), prelude_byte_offset);
    (source, user_view)
}

/// A user module discovered next to the program being compiled: its
/// dotted import path (`mylib`, `util.text`) and the file's source.
#[derive(Clone, Debug)]
pub struct UserModuleSource {
    pub path: String,
    pub source: String,
    /// Where the file is: what it embeds is looked for there.
    pub directory: std::path::PathBuf,
}

#[allow(clippy::result_large_err)]
pub fn compile_source_with_prelude_and_modules_for_target(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, NativeCompileError> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    compile_and_warn(program, config, None).map(|(bytes, _)| bytes)
}

/// Like `compile_source_with_prelude_and_modules_for_target`, but returns the
/// warnings instead of writing them to standard error.
#[allow(clippy::result_large_err)]
pub fn compile_program(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> (Result<Vec<u8>, NativeCompileError>, Vec<NativeCompileError>) {
    compile_program_in(
        name,
        prelude_text,
        user_text,
        user_modules,
        config,
        Default::default(),
    )
}

#[allow(clippy::result_large_err)]
pub fn compile_program_in(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
    session: BuildSession<'_>,
) -> (Result<Vec<u8>, NativeCompileError>, Vec<NativeCompileError>) {
    let program = ProgramTexts {
        session,
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    let (result, warnings) = compile_with_warnings(program, config, None);
    (result.map(|(bytes, _)| bytes), warnings)
}

/// Like `compile_source_with_prelude_and_modules_for_target`, but the program
/// notes which of the returned probes it passes: see `COVERAGE_VARIABLE`.
#[allow(clippy::result_large_err)]
pub fn compile_with_coverage(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Result<(Vec<u8>, Vec<Probe>), NativeCompileError> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    let mut probes = Vec::new();
    compile_and_warn(program, config, Some(Measure::Coverage(&mut probes)))
        .map(|(bytes, _)| (bytes, probes))
}

/// The same for a program that notes where it is: see `PROFILE_VARIABLE`.
/// The places are those the notes can name.
#[allow(clippy::result_large_err)]
pub fn compile_with_profile(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Result<(Vec<u8>, Vec<ProfiledPlace>), NativeCompileError> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    let mut places = Vec::new();
    let measure = Some(Measure::Profile(&mut places));
    compile_and_warn(program, config, measure).map(|(bytes, _)| (bytes, places))
}

/// Like `compile_source_with_prelude_and_modules_for_target`, but also
/// returns the displayed static type of the user's final top-level
/// expression (`()` style `Unit` for a declaration). The REPL prints it
/// next to the value; set `config.print_final_value` to have the
/// executable print that value.
#[allow(clippy::result_large_err)]
pub fn compile_source_with_prelude_and_modules_typed(
    name: &str,
    prelude_text: &str,
    user_text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Result<(Vec<u8>, String), NativeCompileError> {
    let program = ProgramTexts {
        session: Default::default(),
        name,
        prelude: prelude_text,
        user: user_text,
        modules: user_modules,
    };
    compile_and_warn(program, config, None)
        .map(|(bytes, ty)| (bytes, ty.unwrap_or_else(|| "Unit".to_owned())))
}

/// Whether a top-level expression only declares something, so printing
/// "its value" means printing `()`.
fn is_top_level_declaration(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::VarDecl { .. }
            | Expr::DefDecl { .. }
            | Expr::ModuleHeader { .. }
            | Expr::Import { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::ExtensionDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeAlias { .. }
            | Expr::PegRuleBlock { .. }
    )
}

fn println_call(argument: Expr, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::Identifier {
            name: "println".to_owned(),
            span,
        }),
        arguments: vec![argument],
        span,
    }
}

/// Wrap the user's final top-level expression in `println(...)`; a final
/// declaration (or an empty program) gets a trailing `println(())`.
/// Expressions that start before `user_offset` belong to the prelude.
fn print_final_value(expr: Expr, user_offset: usize) -> Expr {
    let (mut expressions, span) = match expr {
        Expr::Block { expressions, span } => (expressions, span),
        other => {
            let span = other.span();
            (vec![other], span)
        }
    };
    let end = Span::new(span.end, span.end);
    match expressions.pop() {
        // A loop or an assignment is a statement whose value is always
        // unit: run it, then print `()`, rather than asking a backend to
        // display the statement itself.
        Some(last)
            if last.span().start >= user_offset
                && matches!(
                    last,
                    Expr::Foreach { .. } | Expr::While { .. } | Expr::Assign { .. }
                ) =>
        {
            let span = last.span();
            expressions.push(last);
            expressions.push(println_call(Expr::Unit { span }, span));
        }
        Some(last) if last.span().start >= user_offset && !is_top_level_declaration(&last) => {
            let span = last.span();
            expressions.push(println_call(last, span));
        }
        Some(last) => {
            expressions.push(last);
            expressions.push(println_call(Expr::Unit { span: end }, end));
        }
        None => expressions.push(println_call(Expr::Unit { span: end }, end)),
    }
    Expr::Block { expressions, span }
}

/// `compile_internal`, with the warnings on standard error.
#[allow(clippy::result_large_err)]
fn compile_and_warn(
    program: ProgramTexts<'_>,
    config: NativeCompilerConfig,
    measure: Option<Measure>,
) -> Compilation {
    let (result, warnings) = compile_with_warnings(program, config, measure);
    for warning in warnings {
        eprintln!("{warning}");
    }
    result
}

/// An executable, and the names of its functions if they are wanted.
type Compilation = Result<(Vec<u8>, Option<String>), NativeCompileError>;

/// `compile_internal`, where the warnings are errors if the options say so.
#[allow(clippy::result_large_err)]
fn compile_with_warnings(
    program: ProgramTexts<'_>,
    config: NativeCompilerConfig,
    measure: Option<Measure>,
) -> (Compilation, Vec<NativeCompileError>) {
    let mut warnings = Vec::new();
    let result = compile_internal(program, config, &mut warnings, measure);
    if config.deny_warnings && result.is_ok() && !warnings.is_empty() {
        let mut denied = warnings.remove(0);
        denied.diagnostic.severity = klassic_span::Severity::Error;
        denied
            .diagnostic
            .further
            .extend(warnings.into_iter().map(|warning| Diagnostic {
                severity: klassic_span::Severity::Error,
                ..warning.diagnostic
            }));
        return (Err(denied), Vec::new());
    }
    (result, warnings)
}

/// The name the REPL gives its program, made of everything entered so far.
pub const REPL_SOURCE: &str = "<repl>";

/// What an attempt to compile a program found in its text and those of its
/// modules, for the next one.
struct Parsed {
    text: String,
    program: Expr,
    modules: Vec<ParsedModule>,
}

/// A module of the user as it was parsed.
#[derive(Clone)]
struct ParsedModule {
    path: String,
    interface: Option<std::sync::Arc<interface::Interface>>,
    /// Where its spans start.
    base: usize,
    parsed: Result<Expr, Diagnostic>,
}

/// Stack for a thread that parses; only the pages used are committed.
const PARSER_STACK_BYTES: usize = 256 * 1024 * 1024;

/// Texts shorter than this together are parsed before a thread has started.
const WORTH_THREADS: usize = 100_000;

/// Parse the modules, on several threads if there is much to parse, unless they
/// are `known` from an attempt with the same texts.
fn parse_modules(
    user_modules: &[UserModuleSource],
    view: &mut UserSourceView,
    known: Option<Vec<ParsedModule>>,
    session: BuildSession<'_>,
) -> Vec<ParsedModule> {
    let files: Vec<(SourceFile, usize)> = user_modules
        .iter()
        .map(|module| {
            let file = SourceFile::new(module.path.clone(), module.source.clone());
            let base = view.add_module(file.clone());
            (file, base)
        })
        .collect();
    if let Some(known) = known {
        return known;
    }
    let next = std::sync::atomic::AtomicUsize::new(0);
    let parse_some = || {
        let mut parsed = Vec::new();
        while let Some((file, base)) =
            files.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
        {
            let (tree, interface, hit) = session.parse(file, *base, file.name());
            parsed.push((
                hit,
                ParsedModule {
                    path: file.name().to_owned(),
                    base: *base,
                    parsed: tree,
                    interface,
                },
            ));
        }
        parsed
    };
    let length: usize = files.iter().map(|(file, _)| file.text().len()).sum();
    let helpers = if length < WORTH_THREADS {
        0
    } else {
        let processors = std::thread::available_parallelism().map_or(1, usize::from);
        session
            .jobs
            .unwrap_or(processors.min(8))
            .clamp(1, 64)
            .min(files.len())
            .saturating_sub(1)
    };
    let mut modules = std::thread::scope(|scope| {
        // Without the threads the work is done here all the same.
        let threads: Vec<_> = (0..helpers)
            .filter_map(|_| {
                std::thread::Builder::new()
                    .stack_size(PARSER_STACK_BYTES)
                    .spawn_scoped(scope, parse_some)
                    .ok()
            })
            .collect();
        let mut modules = parse_some();
        for thread in threads {
            match thread.join() {
                Ok(parsed) => modules.extend(parsed),
                Err(panic) => std::panic::resume_unwind(panic),
            }
        }
        modules
    });
    modules.sort_by_key(|(_, module)| module.base);
    modules
        .into_iter()
        .map(|(hit, module)| {
            session.report(&module.path, hit);
            if let Some(api) = &module.interface {
                session.record_interface(api, hit);
            }
            module
        })
        .collect()
}

/// Parse the program with everything it imports, and give names and
/// arguments the form the type checker expects.
fn resolve_program(
    source: &SourceFile,
    view: &mut UserSourceView,
    user_modules: &[UserModuleSource],
    attempt: &mut Attempt<'_>,
    target: NativeTarget,
    warnings: &mut Vec<Diagnostic>,
) -> Result<Expr, Diagnostic> {
    let clashes = Clashes::Refused;
    let expr = resolve_names(
        source,
        view,
        user_modules,
        (attempt.taken, &mut *attempt.parsed, attempt.session),
        target,
        clashes,
        warnings,
    )?;
    let expr = arguments::arrange_arguments(expr)?;
    let (expr, skimmed) = arrange_method_calls(expr, attempt.skims)?;
    attempt.skimmed = skimmed;
    Ok(expr)
}

/// What to do about two extension methods of one name for the same type.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Clashes {
    Refused,
    /// For a look at a program: the types of everything else are known still.
    Ignored,
}

/// The same with the arguments of calls in the order they are written in.
fn resolve_names(
    source: &SourceFile,
    view: &mut UserSourceView,
    user_modules: &[UserModuleSource],
    (taken, parsed, session): (&[TakenModule], &mut Option<Parsed>, BuildSession<'_>),
    target: NativeTarget,
    clashes: Clashes,
    warnings: &mut Vec<Diagnostic>,
) -> Result<Expr, Diagnostic> {
    let prelude_offset = view.prelude_byte_offset;
    let known = parsed.take().filter(|parsed| parsed.text == source.text());
    let (mut expr, known) = match known {
        Some(known) => (known.program, Some(known.modules)),
        None => (parse_source(source)?, None),
    };
    if let Expr::Block { expressions, .. } = &mut expr {
        for item in expressions {
            if let Expr::InstanceDeclaration {
                for_type_annotation,
                span,
                ..
            } = item
                && span.start < prelude_offset
            {
                for_type_annotation.primitive = true;
            }
        }
    }
    require_module_header(&expr)?;
    // An entry of the REPL may declare a name again.
    if view.source.name() != REPL_SOURCE {
        duplicates::reject_duplicates(&expr, prelude_offset)?;
    }
    let mut modules = parse_modules(user_modules, view, known, session);
    // The next attempt has the same text, as a rule.
    if taken.is_empty() {
        *parsed = Some(Parsed {
            text: source.text().to_owned(),
            program: expr.clone(),
            modules: modules.clone(),
        });
    }
    // With modules to take, the program has been looked at before.
    if taken.is_empty() {
        warnings.extend(deprecation::deprecation_warnings(&expr, view, &modules));
        warnings.extend(lints::warnings(&expr, source, view, &modules));
    }
    everyday::import_taken(&mut expr, &mut modules, taken, prelude_offset);
    // A look at a program is of use also when a file is missing.
    let refuses = clashes == Clashes::Refused;
    let directory = embedded::directory_of(view.source.name());
    if let Err(error) = embedded::embed_files(&mut expr, &directory)
        && refuses
    {
        return Err(error);
    }
    for (module, source) in modules.iter_mut().zip(user_modules) {
        if let Ok(parsed) = &mut module.parsed
            && let Err(error) = embedded::embed_files(parsed, &source.directory)
            && refuses
        {
            module.parsed = Err(error);
        }
    }
    local_types::lift_local_types(&mut expr, 0);
    for module in &mut modules {
        if let Ok(parsed) = &mut module.parsed {
            local_types::lift_local_types(parsed, module.base);
        }
    }
    let expr = rewrite_expression(expr);
    view.note_functions(&expr);
    let mut expr = inline_module_imports(expr, prelude_offset, modules, view, target, session)?;
    operator_instances::include_slices(&mut expr, view, prelude_offset)?;
    type_aliases::expand_aliases(&mut expr)?;
    if deprecation::top_level(&expr).iter().any(|e| matches!(e,Expr::TypeClassDeclaration{name,span,..} if name=="Add" && span.start<prelude_offset)) {
        operator_instances::derive(&mut expr)?;
    }
    if clashes == Clashes::Refused && view.source.name() != REPL_SOURCE {
        extension_clashes::reject_clashes(&expr, view)?;
    }
    let mut expr = own_names::rename_own_builtins(expr, prelude_offset..source.text().len());
    operator_instances::bind_infix(&mut expr);
    let expr = record_copies::declare_copies(expr, view.end());
    Ok(json_forms::declare_json_forms(expr, view))
}

/// Whether what is at `span` comes from the prelude or the standard library, or
/// was made up.
fn is_library_place(view: &UserSourceView, span: Span) -> bool {
    view.origin(span.start)
        .is_none_or(|(source, _)| source.name().starts_with("<stdlib"))
}

/// One of the times a program is compiled until it is known what to say.
struct Attempt<'a> {
    session: BuildSession<'a>,
    taken: &'a [TakenModule],
    parsed: &'a mut Option<Parsed>,
    /// Whether functions without calls to arrange may be passed over at first:
    /// see `arrange_method_calls`.
    skims: bool,
    /// Whether some were, and have not been checked since.
    skimmed: bool,
}

const NEEDS_BROWSER: &str = "std.browser requires a browser target";

/// Compile the program. If it uses names of the everyday modules without an
/// import, it is compiled again with them: see `everyday.rs`.
#[allow(clippy::result_large_err)]
fn compile_internal(
    program: ProgramTexts<'_>,
    config: NativeCompilerConfig,
    warnings: &mut Vec<NativeCompileError>,
    mut measure: Option<Measure>,
) -> Compilation {
    let mut taken = Vec::new();
    // They are about what is written, so that the first look finds them all.
    let mut first_found = None;
    let mut skims = true;
    let mut parsed = None;
    loop {
        let (source, view) = bundle(program, &taken, config.target, config.wasm);
        let mut found = Vec::new();
        let mut attempt = Attempt {
            session: BuildSession {
                wasm: config.wasm,
                ..program.session
            },
            taken: &taken,
            parsed: &mut parsed,
            skims,
            skimmed: false,
        };
        let mut result = klassic_types::as_new_program(|| {
            let measure = measure.as_mut().map(Measure::again);
            let modules = program.modules;
            compile_new_program(
                source,
                view,
                modules,
                &mut attempt,
                config,
                &mut found,
                measure,
            )
        });
        // A mistake is reported as the look at everything finds it.
        if result.is_err() && attempt.skimmed {
            skims = false;
            continue;
        }
        if let Err(error) = &mut result {
            // A directory checked without a target can contain web entries
            // alongside native ones. Resolve the platform libraries afresh.
            if config.problems_only
                && config.wasm.is_none()
                && error.diagnostic.message == NEEDS_BROWSER
            {
                return compile_internal(
                    program,
                    NativeCompilerConfig {
                        wasm: Some(WasmTarget::Web),
                        ..config
                    },
                    warnings,
                    measure,
                );
            }
            if everyday::take_missing(error, program, &mut taken) {
                first_found.get_or_insert(found);
                continue;
            }
            everyday::explain(error, program, &taken);
        }
        warnings.extend(first_found.unwrap_or(found));
        return result;
    }
}

#[allow(clippy::result_large_err)]
fn compile_new_program(
    source: SourceFile,
    mut user_view: UserSourceView,
    user_modules: &[UserModuleSource],
    attempt: &mut Attempt<'_>,
    config: NativeCompilerConfig,
    warnings: &mut Vec<NativeCompileError>,
    measure: Option<Measure>,
) -> Compilation {
    if config.gc_large_pages != GcLargePages::Off
        && (!config.gc_generational || config.target != NativeTarget::LinuxX86_64)
    {
        return Err(NativeCompileError::with_view(
            source,
            user_view,
            Diagnostic::compile(
                Span::new(0, 0),
                "GC large pages require a direct Linux x86-64 generational build",
            ),
        ));
    }
    if config.gc_discard_retired
        && (!config.gc_generational
            || config.target != NativeTarget::LinuxX86_64
            || config.gc_large_pages != GcLargePages::Off)
    {
        return Err(NativeCompileError::with_view(
            source,
            user_view,
            Diagnostic::compile(
                Span::new(0, 0),
                "immediate GC uncommit requires a direct Linux x86-64 generational heap with ordinary pages",
            ),
        ));
    }
    if config.gc_uncommit_delay_ns.is_some() && config.gc_large_pages != GcLargePages::Off {
        return Err(NativeCompileError::with_view(
            source,
            user_view,
            Diagnostic::compile(
                Span::new(0, 0),
                "delayed GC uncommit requires a direct generational heap with ordinary pages",
            ),
        ));
    }
    gc_options::GcOptions::from_config(&config).map_err(|message| {
        NativeCompileError::with_view(
            source.clone(),
            user_view.clone(),
            Diagnostic::compile(Span::new(0, 0), message),
        )
    })?;
    let prelude_offset = user_view.prelude_byte_offset;
    let mut found = Vec::new();
    let phase = std::time::Instant::now();
    let resolved = resolve_program(
        &source,
        &mut user_view,
        user_modules,
        attempt,
        config.target,
        &mut found,
    );
    warnings.extend(
        found.into_iter().map(|warning| {
            NativeCompileError::with_view(source.clone(), user_view.clone(), warning)
        }),
    );
    let mut expr = resolved.map_err(|diagnostic| {
        NativeCompileError::with_view(source.clone(), user_view.clone(), diagnostic)
    })?;
    let mut profile = None;
    match measure {
        Some(Measure::Coverage(probes)) => {
            *probes = coverage::add_probes(&mut expr, &user_view);
        }
        Some(Measure::Profile(places)) => {
            coverage::begin_profile(&mut expr, &user_view);
            profile = Some(places);
        }
        None => {}
    }
    let phase = attempt.session.measure("parse and resolve", phase);
    let mut final_type = None;
    let expr = if config.print_final_value {
        final_type = Some(
            typecheck_program_isolated_typed(&expr).map_err(|diagnostic| {
                NativeCompileError::with_view(source.clone(), user_view.clone(), diagnostic)
            })?,
        );
        print_final_value(expr, prelude_offset)
    } else {
        expr
    };
    let mut published_methods = Vec::new();
    let mut roots = Vec::new();
    if let Some(store) = attempt.session.store
        && let Some(output) = store.publishing()
        && let Expr::Block { expressions, .. } = &expr
    {
        roots.extend_from_slice(store.roots());
        for item in expressions {
            let Some((source, _)) = user_view.origin(item.span().start) else {
                continue;
            };
            let file = source.name();
            if file != output
                && file
                    .strip_prefix("<stdlib ")
                    .and_then(|n| n.strip_suffix('>'))
                    != Some(output)
            {
                continue;
            }
            match item {
                Expr::ExtensionDeclaration {
                    private_to: None,
                    methods,
                    ..
                }
                | Expr::InstanceDeclaration {
                    private_to: None,
                    methods,
                    ..
                } => {
                    published_methods.extend(methods.iter().map(Expr::span));
                }
                Expr::DefDecl { name, .. } if klassic_syntax::is_default_name(name) => {
                    roots.push(name.clone())
                }
                _ => {}
            }
            if matches!(
                item,
                Expr::InstanceDeclaration { .. } | Expr::ExtensionDeclaration { .. }
            ) {
                store.own_symbol(file, &format!("methods@{}", item.span().start));
            }
        }
    }
    let publication = attempt.session.publication;
    let owner_offset = |span: klassic_span::Span| {
        let (source, offset) = user_view.origin(span.start)?;
        let name = source.name();
        let name = name
            .strip_prefix("<stdlib ")
            .and_then(|n| n.strip_suffix('>'))
            .unwrap_or(name);
        publication.filter(|p| p.path == name).map(|p| (p, offset))
    };
    let owned = |span| owner_offset(span).is_some();
    let visible = |span| owner_offset(span).is_some_and(|(p, offset)| p.visible.contains(&offset));
    let mut imported = Vec::new();
    let mut own_base = 0;
    for (path, base) in user_view.module_bases() {
        if publication.is_some_and(|p| p.path == path) {
            own_base = base;
        } else if let Some(bytes) = attempt.session.store.and_then(|s| s.checked_unit(path)) {
            imported.push((path, base, bytes));
        }
    }
    let publish = |types, body| {
        if let Some(p) = publication {
            *p.types.lock().unwrap() = Some((types, own_base, body));
        }
    };
    let output = publication.map(|p| klassic_types::PublicTypes {
        path: &p.path,
        prefix: &p.prefix,
        owned: &owned,
        visible: &visible,
        publish: &publish,
    });
    let checked = CheckedProgram::check_unit(
        expr,
        attempt.session.store,
        attempt.session.explain,
        output,
        imported,
    )
    .map_err(|failed| NativeCompileError::with_view(source.clone(), user_view.clone(), failed.1))?;
    let phase = attempt.session.measure("type check", phase);
    attempt.skimmed = false;
    let expr = lower_checked(
        checked,
        prelude_offset,
        &roots,
        &published_methods,
        ProofConfig {
            deny_trust: config.deny_trust,
            warn_trust: config.warn_trust,
        },
    )
    .map_err(|diagnostic| {
        NativeCompileError::with_view(source.clone(), user_view.clone(), diagnostic)
    })?;
    // Lowering assigns extension and type-class methods their own symbols.
    // Their source origin determines which module owns the generated code.
    if let Some(store) = attempt.session.store
        && let Expr::Block { expressions, .. } = &expr
    {
        for item in expressions {
            if let Expr::DefDecl { name, body, .. } = item {
                let start = body.span().start;
                if let Some((file, _)) = user_view.origin(start) {
                    store.own_symbol(file.name(), name);
                } else if start >= user_view.end() {
                    // Derived methods such as record copy and its defaults
                    // live beyond all source files. Match by symbol and ABI.
                    store.shared_symbol(name);
                }
            }
        }
    }
    let program = ProgramSource {
        source: source.clone(),
        user_view: Some(user_view.clone()),
    };
    let phase = attempt.session.measure("shared lowering", phase);
    let bytes = if let Some(target) = config.wasm {
        klassic_wasm::emit(
            expr,
            target,
            |span| program.error_prefix(span),
            attempt.session.store,
            attempt.session.explain,
            attempt.session.jobs,
        )
    } else {
        emit_native(expr, config, program, profile, attempt.session)
    }
    .map_err(|diagnostic| NativeCompileError::with_view(source, user_view, diagnostic))?;
    attempt.session.measure("code generation and link", phase);
    Ok((bytes, final_type))
}

/// Shared lowering after name resolution and type checking. Keep diagnostics
/// in source coordinates until the driver attaches the module view.
fn lower_checked(
    mut checked: CheckedProgram,
    prelude_offset: usize,
    roots: &[String],
    published_methods: &[Span],
    proofs: ProofConfig,
) -> Result<Expr, Diagnostic> {
    reachable::keep_reachable(&mut checked, prelude_offset, roots, published_methods);
    // What it cannot say in other words is left to the generator to refuse.
    if let Some(shared) = late_bindings::share_late(checked.expr())
        && let Ok(again) = checked.lowering_inputs().check(shared)
    {
        checked = again;
    }
    // Recursive generic functions get one monomorphic copy per concrete use;
    // the backends cannot expand them at each call site. The sized numeric
    // types are then expressed through `Int` and `Double`, which is all the
    // backends know.
    let expr = monomorphize::specialize_and_lower_numerics(checked, published_methods)?;
    let expr = builtin_helpers::lower_builtin_helpers(expr);
    let expr = desugar_extensions(expr);
    analyze_proofs(&expr, proofs)?;
    Ok(function_values::declare_proofs_used_as_values(expr))
}

fn emit_native(
    expr: Expr,
    config: NativeCompilerConfig,
    program: ProgramSource,
    profile: Option<&mut Vec<ProfiledPlace>>,
    session: BuildSession<'_>,
) -> Result<Vec<u8>, Diagnostic> {
    let emit = match config.target {
        NativeTarget::LinuxAarch64 | NativeTarget::MacosAarch64 => {
            generator::emit_program::<generator::Arm64>
        }
        NativeTarget::WindowsX86_64 => generator::emit_program::<x64_machine::X64Windows>,
        NativeTarget::LinuxX86_64 => generator::emit_program::<x64_machine::X64Linux>,
    };
    emit(expr, config, program, profile, session)
}

/// Rewrite every `Expr::ExtensionDeclaration` into a `Expr::Block` of
/// plain top-level `Expr::DefDecl`s so the native code generator can
/// emit them through the regular function path. Each contained
/// method becomes `def __ext_<TypeName>_<methodName>(this, <orig
/// params>) = <body>`, mirroring how the typechecker
/// tracks extension methods internally.
///
/// Call sites of the form `target.method(args)` are also rewritten
/// to `__ext_<TypeName>_method(target, args)` when `method` resolves
/// unambiguously to a single registered extension type — typecheck
/// has already verified the receiver / method pair, so a unique name
/// match is safe to dispatch statically. Ambiguous names (the same
/// method declared on multiple types) are left to native's existing
/// method dispatch, which will emit a `not supported yet` diagnostic
/// for cases the static analyser can't reduce on its own.
/// Select the same composed implementation for a standalone library and a
/// source import. In particular the host need not be the compilation target.
pub fn standard_module(path: &str, config: NativeCompilerConfig) -> Result<String, &'static str> {
    target_library(path, config.target, config.wasm, None)
}

fn target_library(
    path: &str,
    target: NativeTarget,
    wasm: Option<WasmTarget>,
    binary: Option<&str>,
) -> Result<String, &'static str> {
    /// The library that `std.sqlite` names. Windows and macOS have the same
    /// one by names of their own.
    const SQLITE_ON_LINUX: &str = "libsqlite3.so.0";
    let source = target_library_text(path, target, wasm, binary)?;
    Ok(match (path, target) {
        ("std.sqlite", NativeTarget::WindowsX86_64) => {
            source.replace(SQLITE_ON_LINUX, "winsqlite3.dll")
        }
        ("std.sqlite", NativeTarget::MacosAarch64) => {
            source.replace(SQLITE_ON_LINUX, "/usr/lib/libsqlite3.dylib")
        }
        _ => source.to_string(),
    })
}
fn target_library_text<'a>(
    path: &str,
    target: NativeTarget,
    wasm: Option<WasmTarget>,
    binary: Option<&'a str>,
) -> Result<&'a str, &'static str> {
    // Select the target's implementation, including when cross-compiling.
    let source = match (path, target) {
        ("std.concurrent", _) if binary.is_none() && wasm.is_some() => {
            include_str!("../../../stdlib/std/concurrent/wasm.kl")
        }
        ("std.gui", _)
            if binary.is_none() && matches!(wasm, Some(WasmTarget::Core | WasmTarget::Web)) =>
        {
            include_str!("../../../stdlib/std/gui/browser.kl")
        }
        ("std.gui", _) if wasm == Some(WasmTarget::Wasi) => {
            return Err("std.gui requires a browser or native window system");
        }
        ("std.browser", _) if !matches!(wasm, Some(WasmTarget::Core | WasmTarget::Web)) => {
            return Err(NEEDS_BROWSER);
        }
        _ if binary.is_some() => binary.unwrap(),
        ("std.gui", NativeTarget::LinuxX86_64 | NativeTarget::LinuxAarch64) => STD_GUI_GTK_SOURCE,
        ("std.gui", NativeTarget::WindowsX86_64) => STD_GUI_WIN32_SOURCE,
        ("std.gui", NativeTarget::MacosAarch64) => STD_GUI_APPKIT_SOURCE,
        ("std.dns", NativeTarget::WindowsX86_64) => STD_DNS_WINDOWS_SOURCE,
        ("std.dns", _) => STD_DNS_UNIX_SOURCE,
        ("std.parallel", NativeTarget::WindowsX86_64) => STD_PARALLEL_WINDOWS_SOURCE,
        ("std.parallel", NativeTarget::MacosAarch64) => STD_PARALLEL_MACOS_SOURCE,
        ("std.parallel", _) => STD_PARALLEL_LINUX_SOURCE,
        ("std.file", NativeTarget::LinuxX86_64 | NativeTarget::LinuxAarch64) => {
            STD_FILE_LINUX_SOURCE
        }
        ("std.file", NativeTarget::WindowsX86_64) => STD_FILE_WINDOWS_SOURCE,
        ("std.file", NativeTarget::MacosAarch64) => STD_FILE_MACOS_SOURCE,
        ("std.font", NativeTarget::WindowsX86_64) => STD_FONT_WIN32_SOURCE,
        ("std.font", NativeTarget::MacosAarch64) => STD_FONT_MACOS_SOURCE,
        ("std.font", _) => STD_FONT_LINUX_SOURCE,
        ("std.windows", NativeTarget::WindowsX86_64) => STD_WINDOWS_WIN32_SOURCE,
        ("std.windows", _) => STD_WINDOWS_UNIX_SOURCE,
        ("std.net", NativeTarget::LinuxX86_64 | NativeTarget::LinuxAarch64) => STD_NET_LINUX_SOURCE,
        ("std.net", NativeTarget::WindowsX86_64) => STD_NET_WINDOWS_SOURCE,
        ("std.net", NativeTarget::MacosAarch64) => STD_NET_MACOS_SOURCE,
        ("std.terminal", NativeTarget::WindowsX86_64) => STD_TERMINAL_WINDOWS_SOURCE,
        ("std.terminal", NativeTarget::MacosAarch64) => STD_TERMINAL_MACOS_SOURCE,
        ("std.terminal", _) => STD_TERMINAL_LINUX_SOURCE,
        ("std.tls", NativeTarget::WindowsX86_64) => STD_TLS_WINDOWS_SOURCE,
        ("std.tls", _) => STD_TLS_UNIX_SOURCE,
        _ => stdlib_module_source(path).ok_or("unknown standard module")?,
    };
    Ok(source)
}

fn stdlib_module_is_inlinable(path: &str) -> bool {
    STDLIB_MODULES.iter().any(|module| module.path == path)
}

fn stdlib_module_source(path: &str) -> Option<&'static str> {
    STDLIB_MODULES
        .iter()
        .find(|module| module.path == path)
        .map(|module| module.source)
}

/// One import of an inlinable module, with the selector information the
/// namespacing rewrite needs. `members = Some(..)` selects only those
/// names (`import a.{x, y}`); `excludes` hides names from a bulk import
/// (`import a.{x => _}`); `alias = Some("M")` names the module so
/// `M.func` / `M#func` access can be resolved.
#[derive(Clone, Debug)]
struct InlineImport {
    path: String,
    alias: Option<String>,
    // The selector fields let the namespacing rewrite honor
    // `import a.{x, y}` / `import a.{x => _}` when resolving a reference.
    members: Option<Vec<String>>,
    excludes: Vec<String>,
    // Source span of the `import`, so a selective import of a name the
    // module does not export can be rejected there.
    span: Span,
}

fn collect_inlinable_imports(expr: &Expr, user_paths: &[String], out: &mut Vec<InlineImport>) {
    match expr {
        Expr::Import {
            path,
            alias,
            members,
            excludes,
            span,
            ..
        } if stdlib_module_is_inlinable(path) || user_paths.contains(path) => {
            out.push(InlineImport {
                path: (**path).clone(),
                alias: alias.as_deref().cloned(),
                members: members.as_deref().cloned(),
                excludes: excludes.clone().into(),
                span: *span,
            });
        }
        Expr::Block { expressions, .. } => {
            for sub in expressions {
                collect_inlinable_imports(sub, user_paths, out);
            }
        }
        _ => {}
    }
}

/// Drop the `module <path>` header of a parsed stdlib module, returning
/// its top-level declarations so they can be spliced into the program.
fn stdlib_module_decls(parsed: Expr) -> Vec<Expr> {
    match parsed {
        Expr::Block { expressions, .. } => expressions
            .into_iter()
            .filter(|expr| !matches!(expr, Expr::ModuleHeader { .. }))
            .collect(),
        Expr::ModuleHeader { .. } => Vec::new(),
        other => vec![other],
    }
}

/// The mangled name a module's free top-level `def`, `val` or `mutable`
/// `name` takes once it is spliced into the single native translation unit.
fn mangled_def_name(path: &str, name: &str) -> String {
    format!("{MODULE_PREFIX}{}__{name}", module_ending(path))
}

/// What gets a mangled name in a parsed module: its free `def`s and the
/// variables outside of functions. Used both to build the self-mangle map for
/// the module and to resolve what an importer of that module sees.
fn module_own_names(parsed: &Expr) -> Vec<String> {
    let mut names = module_free_def_names(parsed);
    let items = match parsed {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        single => std::slice::from_ref(single),
    };
    names.extend(items.iter().filter_map(|item| match item {
        Expr::VarDecl { name, .. } | Expr::CompiledBinding { name, .. } => Some(name.clone()),
        _ => None,
    }));
    names
}

/// Visibility modifiers require a module, including in an entry file.
fn require_module_header(parsed: &Expr) -> Result<(), Diagnostic> {
    let items = match parsed {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        single => std::slice::from_ref(single),
    };
    match items.first() {
        Some(Expr::ModuleHeader {
            name,
            span,
            private_at,
            ..
        }) if name.is_empty() => {
            let message = if private_at.first() == Some(span) {
                "`private` hides a definition of a module, and this file has no `module name` on its first line"
            } else {
                "`export` needs a module. Put `module name` on the first line of the file"
            };
            Err(Diagnostic::parse(*span, message))
        }
        _ => Ok(()),
    }
}

/// Module-level names outside an export.
fn private_names(parsed: &Expr) -> Vec<String> {
    let header = match parsed {
        Expr::Block { expressions, .. } => expressions.first(),
        single => Some(single),
    };
    match header {
        Some(Expr::ModuleHeader { private, .. }) => private.clone().into(),
        _ => Vec::new(),
    }
}

/// The free top-level `def` names a parsed module declares. Extension
/// methods desugar to `__ext_*` separately, and enum / record declarations
/// introduce constructors rather than free defs.
fn module_free_def_names(parsed: &Expr) -> Vec<String> {
    let items = match parsed {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        single => std::slice::from_ref(single),
    };
    let names = items.iter().filter_map(|item| match item {
        Expr::DefDecl { name, .. } => Some(name.clone()),
        Expr::AxiomDeclaration { name, .. } | Expr::TheoremDeclaration { name, .. } => {
            Some(name.to_string())
        }
        _ => None,
    });
    names.collect()
}

/// Every name that a selective `import` may say: functions, variables, types
/// and their constructors, type classes and their methods. Extension methods
/// have none. Used only to validate the members of `import a.{x}`.
fn module_member_names(path: &str, parsed: &Expr) -> Vec<String> {
    fn collect(expr: &Expr, out: &mut Vec<String>) {
        match expr {
            Expr::DefDecl { name, .. }
            | Expr::VarDecl { name, .. }
            | Expr::CompiledBinding { name, .. } => out.push(name.clone()),
            Expr::AxiomDeclaration { name, .. } | Expr::TheoremDeclaration { name, .. } => {
                out.push(name.to_string())
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                for variant in variants {
                    out.push(variant.name.clone());
                }
                out.push(name.clone());
            }
            Expr::RecordDeclaration { name, .. } | Expr::TypeAlias { name, .. } => {
                out.push(name.clone());
            }
            Expr::TypeClassDeclaration { name, methods, .. } => {
                out.push(name.clone());
                out.extend(methods.iter().map(|method| method.name.clone()));
            }
            Expr::Block { expressions, .. } => {
                for sub in expressions {
                    collect(sub, out);
                }
            }
            _ => {}
        }
    }
    let mut out = Vec::new();
    collect(parsed, &mut out);
    out.extend(prelude_names_of(path).iter().map(|name| name.to_string()));
    out
}

/// The types and constructors that belong to a module of the library but are
/// declared in the prelude. Naming them in an import or behind an alias works
/// as for the names that the module declares itself.
fn prelude_names_of(path: &str) -> &'static [&'static str] {
    match path {
        "std.option" => &["Option", "Some", "None"],
        "std.result" => &["Result", "Ok", "Err"],
        _ => &[],
    }
}

/// What a name resolves to inside one rewrite scope (one user module, or
/// the main program). Built once per scope and consulted as the
/// scope-aware walker descends.
struct RenameScope {
    /// The module's own functions and variables -> their mangled form. Empty for
    /// the main program. Takes priority over `imported` (own defs shadow
    /// imports of the same name).
    own: HashMap<String, String>,
    /// Bare names the scope imports from another *mangled* module -> that
    /// name's mangled form, honoring this scope's own members/excludes per
    /// import. Every inlined module (stdlib and user) is mangled.
    imported: HashMap<String, String>,
    /// Alias -> mangled module path prefix, for aliases that name a
    /// mangled module: `M.func` / `M#func` collapse to `__mod_<path>__func`.
    user_aliases: HashMap<String, String>,
    /// `module.path#name` for each free def of an imported module -> its
    /// mangled form.
    qualified: HashMap<String, String>,
    /// `module.path#name` for each constructor and method of a type class in
    /// an imported module -> its name in the whole program.
    members: HashMap<String, String>,
    /// Constructors and methods that several units declare -> why this scope
    /// cannot tell which one is meant.
    unclear: HashMap<String, String>,
    errors: RefCell<Vec<Diagnostic>>,
    /// What the imported modules keep to themselves, as `module.path#name`.
    private: HashSet<String>,
    /// Aliases that name a module which is *not* mangled (none today; kept
    /// as a defensive path so an aliased import of a future non-mangled
    /// inlinable module still collapses `M.func` to a bare `func`).
    stdlib_aliases: HashSet<String>,
    /// Inlined module paths whose `import` nodes are deleted.
    inlined: Vec<String>,
}

/// Build the per-scope rename map from the importing scope's own imports.
///
/// `unit` is what the scope belongs to, and `imports` are the inlinable
/// imports it makes.
/// `mangled_modules` maps each mangled module path to its set of free def
/// names so an importer can expand a bulk import and resolve a selective
/// one. `inlined` is every spliced module path, used to drop import nodes.
fn build_rename_scope(
    imports: &[InlineImport],
    mangled_modules: &HashMap<String, Vec<String>>,
    private: &HashMap<String, Vec<String>>,
    type_names: &TypeNames,
    unit: Unit,
    inlined: &[String],
) -> RenameScope {
    let mut own = HashMap::default();
    if let Unit::Module(path) = unit
        && let Some(names) = mangled_modules.get(path)
    {
        let names = names.iter();
        own.extend(names.map(|name| (name.clone(), mangled_def_name(path, name))));
    }

    let mut imported: HashMap<String, String> = HashMap::default();
    let mut user_aliases: HashMap<String, String> = HashMap::default();
    let mut stdlib_aliases: HashSet<String> = HashSet::default();
    let mut qualified: HashMap<String, String> = HashMap::default();
    let mut sources: HashMap<&str, (&str, bool)> = HashMap::default();
    let mut twice = HashMap::default();
    let mut hidden = HashSet::default();
    let mut members = HashMap::default();
    for import in imports {
        if let Some(names) = private.get(&import.path) {
            hidden.extend(names.iter().map(|name| format!("{}#{name}", import.path)));
        }
        let Some(defs) = mangled_modules.get(&import.path) else {
            // Importing an unmangled (stdlib) module: an alias collapses
            // to bare names, selective/bulk forms already resolve bare.
            if let Some(alias) = &import.alias {
                stdlib_aliases.insert(alias.clone());
            }
            continue;
        };
        if let Some(alias) = &import.alias {
            user_aliases.insert(alias.clone(), import.path.clone());
        }
        let is_public = |name: &&String| !hidden.contains(&format!("{}#{name}", import.path));
        members.extend(
            prelude_names_of(&import.path)
                .iter()
                .map(|name| (format!("{}#{name}", import.path), name.to_string())),
        );
        members.extend(type_names.values_of(&import.path));
        qualified.extend(defs.iter().filter(is_public).map(|name| {
            (
                format!("{}#{name}", import.path),
                mangled_def_name(&import.path, name),
            )
        }));
        // Selected names: explicit members, or every free def minus
        // excludes for a bulk import. Aliased imports do not bind bare
        // names (only `alias.name` access).
        if import.alias.is_some() {
            continue;
        }
        let selected: Vec<&String> = match &import.members {
            Some(members) => defs.iter().filter(|name| members.contains(name)).collect(),
            None => defs
                .iter()
                .filter(is_public)
                .filter(|name| !import.excludes.contains(name))
                .collect(),
        };
        for name in selected {
            // An import that says the name counts more than one that brings in
            // everything.
            let said = import.members.is_some();
            match sources.get(name.as_str()) {
                Some((path, known)) if *known == said && *path != import.path => {
                    let message = unclear_message(name, path, &import.path);
                    twice.insert(name.clone(), message);
                    continue;
                }
                Some((_, true)) if !said => continue,
                _ => {}
            }
            twice.remove(name);
            sources.insert(name, (import.path.as_str(), said));
            imported.insert(name.clone(), mangled_def_name(&import.path, name));
        }
    }

    // What the unit declares itself comes before what it imports.
    imported.retain(|name, _| !type_names.declares_value(unit, name));
    imported.retain(|name, _| !twice.contains_key(name));
    let (values, mut unclear) = type_names.values(unit);
    unclear.extend(twice);
    unclear.retain(|name, _| !type_names.declares_value(unit, name));
    for (name, renamed) in values {
        if type_names.declares_value(unit, &name) {
            own.entry(name).or_insert(renamed);
        } else {
            imported.entry(name).or_insert(renamed);
        }
    }

    RenameScope {
        own,
        imported,
        user_aliases,
        qualified,
        members,
        unclear,
        errors: RefCell::default(),
        private: hidden,
        stdlib_aliases,
        inlined: inlined.to_vec(),
    }
}

/// Resolve a bare identifier reference under `scope`, given the set of
/// names locally bound at this point. Locals shadow everything; then the
/// scope's own free defs; then names imported from a mangled module.
/// Anything else (prelude helpers, builtins, stdlib names, constructors)
/// is left unchanged.
fn resolve_bare_name(scope: &RenameScope, locals: &Locals<'_>, name: &str) -> Option<String> {
    if locals.contains(name) {
        return None;
    }
    if let Some(mangled) = scope.own.get(name) {
        return Some(mangled.clone());
    }
    if let Some(mangled) = scope.imported.get(name) {
        return Some(mangled.clone());
    }
    None
}

impl RenameScope {
    /// The name in the whole program of `member` in the module `path`, which an
    /// alias stands for.
    fn member(&self, path: &str, member: &str, span: Span) -> String {
        let qualified = format!("{path}#{member}");
        if self.private.contains(&qualified) {
            self.errors
                .borrow_mut()
                .push(Diagnostic::compile(span, private_message(path, member)));
        }
        match self.members.get(&qualified) {
            Some(name) => name.clone(),
            None => mangled_def_name(path, member),
        }
    }

    /// Note an error if a bare name may be that of several modules.
    fn require_clear(&self, name: &str, span: Span) {
        if let Some(message) = self.unclear.get(name)
            && !self.own.contains_key(name)
            && !self.imported.contains_key(name)
        {
            self.errors
                .borrow_mut()
                .push(Diagnostic::compile(span, message.clone()));
        }
    }
}

fn private_message(path: &str, name: &str) -> String {
    format!(
        "`{name}` is private to the module `{path}`. Put its declaration in `export {{ ... }}` to make it public"
    )
}

/// The names bound around an expression. A scope holds only its own, since each
/// function of a program has one and all the functions are visible in it.
#[derive(Default)]
struct Locals<'a> {
    outer: Option<&'a Locals<'a>>,
    names: HashSet<String>,
}

impl<'a> Locals<'a> {
    fn inside(outer: &'a Locals<'a>) -> Self {
        Self {
            outer: Some(outer),
            names: HashSet::default(),
        }
    }

    fn insert(&mut self, name: String) {
        self.names.insert(name);
    }

    fn contains(&self, name: &str) -> bool {
        std::iter::successors(Some(self), |scope| scope.outer)
            .any(|scope| scope.names.contains(name))
    }
}

/// Scope-aware rename pass. Mangles the scope's own free top-level `def`
/// declarations, rewrites identifier references to mangled module names,
/// collapses aliased module access to the right (mangled or bare) target,
/// and deletes inlined `import` nodes. Threads the set of locally bound
/// names so a local never shadows into a mangled rewrite.
fn rename_scope_expr(expr: Expr, scope: &RenameScope, locals: &Locals<'_>) -> Expr {
    match expr {
        // Proof names and the references in their propositions follow the same
        // module boundary as functions. A proof parameter can shadow an import.
        mut proof @ (Expr::TheoremDeclaration { .. } | Expr::AxiomDeclaration { .. }) => {
            let mut inner = Locals::inside(locals);
            if let Expr::TheoremDeclaration { name, params, .. }
            | Expr::AxiomDeclaration { name, params, .. } = &mut proof
            {
                if !locals.contains(name)
                    && let Some(whole) = scope.own.get(name.as_str())
                {
                    **name = whole.clone();
                }
                inner.names.extend(params.iter().cloned());
            }
            proof.for_each_child_mut(&mut |part| {
                let old = std::mem::replace(part, Expr::Unit { span: part.span() });
                *part = rename_scope_expr(old, scope, &inner);
            });
            proof
        }
        // Inlined imports vanish (they were spliced as decls already).
        Expr::Import { path, span, .. } if scope.inlined.contains(&path) => Expr::Block {
            expressions: Vec::new(),
            span,
        },
        // A bare identifier. The `#` form (`M#func`) is one identifier;
        // resolve it against the scope's aliases first.
        Expr::Identifier { name, span } => {
            let known = scope.qualified.get(&name);
            if let Some(mangled) = known.or_else(|| scope.members.get(&name)) {
                return Expr::Identifier {
                    name: mangled.clone(),
                    span,
                };
            }
            if let Some((prefix, member)) = name.split_once('#') {
                if let Some(target) = scope.user_aliases.get(prefix) {
                    return Expr::Identifier {
                        name: scope.member(target, member, span),
                        span,
                    };
                }
                if scope.private.contains(&name) {
                    scope.member(prefix, member, span);
                }
                if scope.stdlib_aliases.contains(prefix) {
                    return Expr::Identifier {
                        name: member.to_string(),
                        span,
                    };
                }
                return Expr::Identifier { name, span };
            }
            if !locals.contains(&name) {
                scope.require_clear(&name, span);
            }
            match resolve_bare_name(scope, locals, &name) {
                Some(mangled) => Expr::Identifier {
                    name: mangled,
                    span,
                },
                None => Expr::Identifier { name, span },
            }
        }
        // `M.field`: collapse aliased module access to the spliced decl.
        Expr::FieldAccess {
            target,
            field,
            span,
        } => {
            if let Expr::Identifier { name, .. } = target.as_ref()
                && !locals.contains(name)
            {
                if let Some(path) = scope.user_aliases.get(name) {
                    return Expr::Identifier {
                        name: scope.member(path, &field, span),
                        span,
                    };
                }
                if scope.stdlib_aliases.contains(name) {
                    return Expr::Identifier { name: field, span };
                }
            }
            Expr::FieldAccess {
                target: Box::new(rename_scope_expr(*target, scope, locals)),
                field,
                span,
            }
        }
        Expr::Block { expressions, span } => {
            // A `def` binds its name in the whole block, a `val` or `mutable`
            // for the expressions that follow it.
            let mut locals = Locals::inside(locals);
            locals
                .names
                .extend(expressions.iter().filter_map(|item| match item {
                    Expr::DefDecl { name, .. } => Some(name.clone()),
                    _ => None,
                }));
            let mut out = Vec::with_capacity(expressions.len());
            for sub in expressions {
                let binds = block_binding_name(&sub);
                let rewritten = rename_scope_expr(sub, scope, &locals);
                if let Some(name) = binds {
                    locals.insert(name);
                }
                out.push(rewritten);
            }
            Expr::Block {
                expressions: out,
                span,
            }
        }
        Expr::CompiledBinding { name, header, span } => Expr::CompiledBinding {
            name: scope.own.get(&name).cloned().unwrap_or(name),
            header,
            span,
        },
        Expr::DefDecl {
            name,
            details,
            body,
            span,
        } => {
            let DefDetails {
                operator,
                evidence_owner,
                deprecated: _,
                test,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
            } = *details;
            // A function of the module gets its new name, and its body goes on
            // finding it there; one of a block is among the locals.
            let mangled = match scope.own.get(&name) {
                Some(mangled) if !locals.contains(&name) => mangled.clone(),
                _ => name,
            };
            let mut body_locals = Locals::inside(locals);
            for param in &params {
                body_locals.insert(param.clone());
            }
            Expr::DefDecl {
                name: mangled,
                details: Box::new(DefDetails {
                    operator,
                    evidence_owner,
                    deprecated: None,
                    test,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                }),
                body: Box::new(rename_scope_expr(*body, scope, &body_locals)),
                span,
            }
        }
        Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        } => {
            let mut body_locals = Locals::inside(locals);
            for param in &params {
                body_locals.insert(param.clone());
            }
            Expr::Lambda {
                params,
                param_annotations,
                body: Box::new(rename_scope_expr(*body, scope, &body_locals)),
                span,
            }
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        } => {
            let iterable = Box::new(rename_scope_expr(*iterable, scope, locals));
            let mut body_locals = Locals::inside(locals);
            body_locals.insert(binding.clone());
            Expr::Foreach {
                binding,
                iterable,
                body: Box::new(rename_scope_expr(*body, scope, &body_locals)),
                span,
            }
        }
        Expr::Match {
            scrutinee,
            arms,
            span,
        } => Expr::Match {
            scrutinee: Box::new(rename_scope_expr(*scrutinee, scope, locals)),
            arms: arms
                .into_iter()
                .map(|arm| {
                    let mut arm_locals = Locals::inside(locals);
                    collect_pattern_bindings(&arm.pattern, &mut arm_locals.names);
                    MatchArm {
                        pattern: arm.pattern,
                        guard: arm.guard.map(|g| rename_scope_expr(g, scope, &arm_locals)),
                        body: rename_scope_expr(arm.body, scope, &arm_locals),
                        span: arm.span,
                    }
                })
                .collect(),
            span,
        },
        Expr::If {
            condition,
            then_branch,
            else_branch,
            span,
        } => Expr::If {
            condition: Box::new(rename_scope_expr(*condition, scope, locals)),
            then_branch: Box::new(rename_scope_expr(*then_branch, scope, locals)),
            else_branch: else_branch.map(|b| Box::new(rename_scope_expr(*b, scope, locals))),
            span,
        },
        Expr::While {
            condition,
            body,
            span,
        } => Expr::While {
            condition: Box::new(rename_scope_expr(*condition, scope, locals)),
            body: Box::new(rename_scope_expr(*body, scope, locals)),
            span,
        },
        Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        } => Expr::Call {
            type_args,
            callee: Box::new(rename_scope_expr(*callee, scope, locals)),
            arguments: arguments
                .into_iter()
                .map(|a| rename_scope_expr(a, scope, locals))
                .collect(),
            span,
        },
        Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            span,
        } => Expr::VarDecl {
            mutable,
            name,
            annotation,
            value: Box::new(rename_scope_expr(*value, scope, locals)),
            span,
        },
        Expr::Assign { name, value, span } => Expr::Assign {
            name: resolve_bare_name(scope, locals, &name).unwrap_or(name),
            value: Box::new(rename_scope_expr(*value, scope, locals)),
            span,
        },
        Expr::NamedArgument { name, value, span } => Expr::NamedArgument {
            name,
            value: Box::new(rename_scope_expr(*value, scope, locals)),
            span,
        },
        Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
            kind,
            body: Box::new(rename_scope_expr(*body, scope, locals)),
            span,
        },
        Expr::Exit { kind, value, span } => Expr::Exit {
            kind,
            value: Box::new(rename_scope_expr(*value, scope, locals)),
            span,
        },
        Expr::Cleanup {
            using,
            body,
            cleanup,
            span,
        } => Expr::Cleanup {
            using,
            body: Box::new(rename_scope_expr(*body, scope, locals)),
            cleanup: Box::new(rename_scope_expr(*cleanup, scope, locals)),
            span,
        },
        Expr::Unary { op, expr, span } => Expr::Unary {
            op,
            expr: Box::new(rename_scope_expr(*expr, scope, locals)),
            span,
        },
        Expr::Binary { lhs, op, rhs, span } => Expr::Binary {
            lhs: Box::new(rename_scope_expr(*lhs, scope, locals)),
            op,
            rhs: Box::new(rename_scope_expr(*rhs, scope, locals)),
            span,
        },
        Expr::ListLiteral { elements, span } => Expr::ListLiteral {
            elements: elements
                .into_iter()
                .map(|e| rename_scope_expr(e, scope, locals))
                .collect(),
            span,
        },
        Expr::MapLiteral { entries, span } => Expr::MapLiteral {
            entries: entries
                .into_iter()
                .map(|(k, v)| {
                    (
                        rename_scope_expr(k, scope, locals),
                        rename_scope_expr(v, scope, locals),
                    )
                })
                .collect(),
            span,
        },
        Expr::SetLiteral { elements, span } => Expr::SetLiteral {
            elements: elements
                .into_iter()
                .map(|e| rename_scope_expr(e, scope, locals))
                .collect(),
            span,
        },
        Expr::RecordConstructor {
            name,
            arguments,
            span,
        } => Expr::RecordConstructor {
            name,
            arguments: arguments
                .into_iter()
                .map(|a| rename_scope_expr(a, scope, locals))
                .collect(),
            span,
        },
        Expr::RecordLiteral { fields, span } => Expr::RecordLiteral {
            fields: fields
                .into_iter()
                .map(|(name, value)| (name, rename_scope_expr(value, scope, locals)))
                .collect(),
            span,
        },
        Expr::ExtensionDeclaration {
            private_to,
            type_params,
            this_name,
            receiver_type,
            methods,
            span,
        } => Expr::ExtensionDeclaration {
            private_to,
            type_params,
            this_name: this_name.clone(),
            receiver_type,
            methods: methods
                .into_iter()
                .map(|m| rename_method(m, scope, locals, &this_name))
                .collect(),
            span,
        },
        Expr::InstanceDeclaration {
            private_to,
            class_name,
            for_type_annotation,
            constraints,
            methods,
            span,
        } => Expr::InstanceDeclaration {
            private_to,
            class_name,
            for_type_annotation,
            constraints,
            methods: methods
                .into_iter()
                .map(|m| rename_method(m, scope, locals, ""))
                .collect(),
            span,
        },
        // A `#{...}` hole is ordinary code and can reference anything the
        // surrounding scope can, so the rewrite has to descend into it. Not
        // doing so left every interpolated reference inside an inlined module
        // pointing at a name that no longer exists -- std.json's `stringify`
        // calls its `jsonJoin` helper from inside an interpolation, and that
        // is what made the whole module unusable from a compiled program.
        Expr::StringInterpolation { parts, span } => Expr::StringInterpolation {
            parts: parts
                .into_iter()
                .map(|part| match part {
                    StringPart::Literal(text) => StringPart::Literal(text),
                    StringPart::Interpolation(inner) => StringPart::Interpolation(Box::new(
                        rename_scope_expr(*inner, scope, locals),
                    )),
                })
                .collect(),
            span,
        },
        other => other,
    }
}

/// Rewrite an extension- or instance-method `def`'s body while leaving its
/// name untouched. Method names dispatch by their declared name, not as
/// free module defs, so they must NOT be mangled even when the module also
/// declares a free def of the same name. The receiver (`this`) and the
/// method's params are local to the body.
fn rename_method(method: Expr, scope: &RenameScope, locals: &Locals<'_>, this_name: &str) -> Expr {
    match method {
        Expr::CompiledBinding { .. } => method,
        Expr::DefDecl {
            name,
            details,
            body,
            span,
        } => {
            let DefDetails {
                operator,
                evidence_owner,
                deprecated: _,
                test,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
            } = *details;
            let mut body_locals = Locals::inside(locals);
            if !this_name.is_empty() {
                body_locals.insert(this_name.to_string());
            }
            for param in &params {
                body_locals.insert(param.clone());
            }
            Expr::DefDecl {
                name,
                details: Box::new(DefDetails {
                    operator,
                    evidence_owner,
                    deprecated: None,
                    test,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                }),
                body: Box::new(rename_scope_expr(*body, scope, &body_locals)),
                span,
            }
        }
        other => rename_scope_expr(other, scope, locals),
    }
}

/// The name that an element of a block binds for those that follow it.
fn block_binding_name(expr: &Expr) -> Option<String> {
    match expr {
        Expr::VarDecl { name, .. } => Some(name.clone()),
        _ => None,
    }
}

/// Collect the variable bindings a match pattern introduces.
fn collect_pattern_bindings(pattern: &Pattern, out: &mut HashSet<String>) {
    match pattern {
        Pattern::Variable { name, .. } => {
            out.insert(name.clone());
        }
        Pattern::Constructor { args, .. } => {
            for argument in args {
                collect_pattern_bindings(argument, out);
            }
        }
        Pattern::Field { value, .. } => collect_pattern_bindings(value, out),
        Pattern::Wildcard { .. }
        | Pattern::LiteralNull { .. }
        | Pattern::LiteralInt { .. }
        | Pattern::LiteralString { .. }
        | Pattern::LiteralBool { .. } => {}
    }
}

/// Inline non-generic `std.*` module imports before type checking.
///
/// Native builds compile a single translation unit; there is no module
/// loader. Instead, for every import of an inlinable
/// stdlib module, this pass splices that module's top-level declarations
/// into the program and drops the import node. Selective and bulk imports
/// resolve directly (the stdlib modules use bare, collision-free
/// identifiers); aliased imports (`import std.x as M`) additionally have
/// their `M.func` access rewritten to a bare `func`. The native code
/// generator's lazy emission only materializes the functions actually
/// called. The ADT modules (`std.option` / `std.result`) are not
/// inlinable, so their unsupported diagnostics still fire.
///
/// `prelude_offset` is the byte position where the user program begins in
/// the bundled source. Native name resolution is order-sensitive (a `def`
/// can only call earlier `def`s), and stdlib modules call prelude helpers,
/// so the spliced declarations are inserted *after* the prelude and
/// *before* the user program — i.e. `[prelude][modules][user]`.
/// Order inlined module paths so that every module's own inlinable imports
/// precede it. A module references the mangled defs and bare vals of what it
/// imports, and native splices them into a single ordered translation unit
/// where a `val` is not visible before its declaration — so a dependency
/// must be spliced first (`std.result` imports `std.option`'s `val none`).
fn topo_order_module_paths(
    paths: &[String],
    module_imports: &HashMap<String, Vec<InlineImport>>,
) -> Vec<String> {
    let mut ordered = Vec::with_capacity(paths.len());
    // 0 = unseen, 1 = on the current DFS path, 2 = emitted.
    let mut state: HashMap<String, u8> = HashMap::default();
    for root in paths {
        let mut stack: Vec<(String, bool)> = vec![(root.clone(), false)];
        while let Some((path, processed)) = stack.pop() {
            if processed {
                if state.get(&path) != Some(&2) {
                    state.insert(path.clone(), 2);
                    ordered.push(path);
                }
                continue;
            }
            match state.get(&path).copied().unwrap_or(0) {
                2 => continue,
                1 => continue, // already on the path: break the cycle.
                _ => {}
            }
            state.insert(path.clone(), 1);
            stack.push((path.clone(), true));
            if let Some(imports) = module_imports.get(&path) {
                for import in imports {
                    if paths.contains(&import.path)
                        && state.get(&import.path).copied().unwrap_or(0) == 0
                    {
                        stack.push((import.path.clone(), false));
                    }
                }
            }
        }
    }
    ordered
}

fn inline_module_imports(
    expr: Expr,
    prelude_offset: usize,
    modules: Vec<ParsedModule>,
    view: &mut UserSourceView,
    target: NativeTarget,
    session: BuildSession<'_>,
) -> Result<Expr, Diagnostic> {
    let prepare = |parsed: Expr, base: usize, view: &mut UserSourceView| {
        require_module_header(&parsed)?;
        duplicates::reject_duplicates(&parsed, base)?;
        // Match CompiledModule::prepare. Derive while the original
        // method names and declaration visibility are still available.
        let mut parsed = parsed;
        operator_instances::derive(&mut parsed)?;
        let parsed = rewrite_expression(parsed);
        view.note_functions(&parsed);
        Ok::<_, Diagnostic>(parsed)
    };
    let mut main_imports = Vec::new();
    let user_paths: Vec<String> = modules.iter().map(|module| module.path.clone()).collect();
    collect_inlinable_imports(&expr, &user_paths, &mut main_imports);
    // Every user module has been parsed. Their parsed ASTs feed both
    // import discovery (a std or user module imported only from inside a
    // user module still needs splicing) and the splice loop below, so
    // selective `import a.{x, y}` members survive instead of being lost
    // to a line scan. Each module's own imports are kept separately so the
    // namespacing rewrite resolves a reference against the importing
    // module's selectors, not a flattened union.
    let mut interfaces = HashMap::default();
    let mut parsed_by_path: HashMap<String, Expr> = HashMap::default();
    let mut module_imports: HashMap<String, Vec<InlineImport>> = HashMap::default();
    for module in modules {
        if let Some(api) = module.interface {
            interfaces.insert(module.path.clone(), api);
        }
        let parsed = prepare(module.parsed?, module.base, view)?;
        if !matches!(
            deprecation::top_level(&parsed).first(),
            Some(Expr::ModuleHeader { .. })
        ) {
            return Err(Diagnostic::compile(
                parsed.span(),
                format!(
                    "an imported file must start with `module {}` before it can export declarations",
                    module.path
                ),
            ));
        }
        let mut own = Vec::new();
        collect_inlinable_imports(&parsed, &user_paths, &mut own);
        module_imports.insert(module.path.clone(), own);
        parsed_by_path.insert(module.path, parsed);
    }
    if main_imports.is_empty()
        && module_imports.values().all(|imports| imports.is_empty())
        && !deprecation::top_level(&expr).iter().any(|e| {
            e.span().start >= prelude_offset && matches!(e, Expr::TypeClassDeclaration { .. })
        })
    {
        return Ok(expr);
    }

    // Splice order: bundled std modules first, then every discovered
    // user module in dependency order — user modules may import std
    // modules and each other, and native name resolution is
    // order-sensitive. User modules arrive transitively discovered, so
    // splice them all even when the main program only imports the top
    // of the graph.
    let mut paths: Vec<String> = Vec::new();
    let all_imports = main_imports.iter().chain(module_imports.values().flatten());
    for import in all_imports {
        if !paths.contains(&import.path) && !user_paths.contains(&import.path) {
            paths.push(import.path.clone());
        }
    }
    for path in &user_paths {
        if !paths.contains(path) {
            paths.push(path.clone());
        }
    }

    // Every inlined module — stdlib and user alike — is mangled into its
    // own private namespace so that two modules defining the same free def
    // name with different types can no longer collide. Parse each stdlib
    // module now (user modules are already parsed) so we can record its
    // free def names and its own imports of other inlined modules.
    // Worklist over `paths`: parsing a stdlib module can reveal further
    // stdlib imports (e.g. `std.result` imports `std.option`), so append any
    // newly-discovered inlinable module and keep going until the transitive
    // closure is spliced. Without this a transitively-imported module is
    // recorded in `module_imports` but never added to `paths`, so its decls
    // are never spliced and references to it fail to resolve.
    let mut index = 0;
    while index < paths.len() {
        let path = paths[index].clone();
        index += 1;
        if parsed_by_path.contains_key(&path) {
            continue;
        }
        let import_span = || {
            main_imports
                .iter()
                .chain(module_imports.values().flatten())
                .filter(|import| import.path == path)
                .map(|import| import.span)
                .min_by_key(|span| span.start)
                .unwrap_or_else(|| expr.span())
        };
        let binary = session.store.and_then(|s| s.library_locations(&path));
        let source = target_library(&path, target, session.wasm, binary)
            .map_err(|message| Diagnostic::compile(import_span(), message))?;
        let file = SourceFile::new(format!("<stdlib {path}>"), source);
        // Spans of a module follow those of everything before it.
        let base = view.add_module(file.clone());
        let (tree, api, hit) = session.parse(&file, base, &path);
        if let Some(api) = api {
            interfaces.insert(path.clone(), api);
        }
        session.report(if binary.is_some() { &path } else { file.name() }, hit);
        let parsed = prepare(tree?, base, view)?;
        let mut own = Vec::new();
        collect_inlinable_imports(&parsed, &user_paths, &mut own);
        for import in &own {
            if !paths.contains(&import.path) && !user_paths.contains(&import.path) {
                paths.push(import.path.clone());
            }
        }
        module_imports.insert(path.clone(), own);
        parsed_by_path.insert(path.clone(), parsed);
    }

    // Splice dependencies before dependents so a module's bare `val` imports
    // (e.g. `std.option`'s `none`) are declared before `std.result` references
    // them; native resolves a `val` only after its declaration.
    let paths = topo_order_module_paths(&paths, &module_imports);

    // `mangled_modules` records each module's free def names so an importer
    // can expand a bulk import and resolve a selective one.
    let mut mangled_modules: HashMap<String, Vec<String>> = HashMap::default();
    let mut private: HashMap<String, Vec<String>> = HashMap::default();
    for (path, parsed) in &parsed_by_path {
        mangled_modules.insert(path.clone(), module_own_names(parsed));
        private.insert(path.clone(), private_names(parsed));
    }

    // Reject a selective import of a name the target module does not export.
    // Without this the rename scope silently drops the unknown member.
    // The export set is the module's root value bindings (free defs, top-level vals, enum constructors), not just the free defs
    // mangling keys off. Only inlined modules are checked.
    let module_members: HashMap<&str, Vec<String>> = parsed_by_path
        .iter()
        .map(|(path, parsed)| {
            let exported = interfaces
                .get(path)
                .map(|api| api.members.clone())
                .unwrap_or_else(|| module_member_names(path, parsed));
            (path.as_str(), exported)
        })
        .collect();
    for import in main_imports.iter().chain(module_imports.values().flatten()) {
        let (Some(members), Some(exports)) =
            (&import.members, module_members.get(import.path.as_str()))
        else {
            continue;
        };
        for member in members {
            if import.excludes.contains(member) {
                continue;
            }
            if private[&import.path].contains(member) {
                return Err(Diagnostic::compile(
                    import.span,
                    private_message(&import.path, member),
                ));
            }
            if !exports.contains(member) {
                return Err(Diagnostic::compile(
                    import.span,
                    format!("module `{}` has no member `{}`", import.path, member),
                ));
            }
        }
    }

    // The prelude and the helpers of builtins come first in the same text. An
    // import of the program must not change what their names mean.
    let (own_imports, user_imports): (Vec<_>, Vec<_>) = main_imports
        .into_iter()
        .partition(|import| import.span.start < prelude_offset);
    let type_names = TypeNames::new(
        &expr,
        prelude_offset,
        &parsed_by_path,
        &module_imports,
        &user_imports,
    );

    let builtins = klassic_types::builtin_names();
    let mut errors = Vec::new();
    let mut module_decls = Vec::new();
    for path in &paths {
        let mut parsed = parsed_by_path
            .get(path)
            .cloned()
            .expect("every spliced path is parsed");
        let unit = Unit::Module(path);
        type_names.rename(unit, &mut parsed)?;
        // Mangle this module's free defs and rewrite its internal
        // references through its own selectors. `stdlib_module_decls`
        // only strips the `module` header here; `rename_scope_expr`
        // deletes the module's own inlined `import` nodes.
        let imports = module_imports.get(path).cloned().unwrap_or_default();
        let mut scope = build_rename_scope(
            &imports,
            &mangled_modules,
            &private,
            &type_names,
            unit,
            &paths,
        );
        let locals = Locals::default();
        let declarations = stdlib_module_decls(parsed);
        // Above a variable, and in its own value, its name still means what is
        // imported or built in.
        let mut variables = HashMap::default();
        let functions: HashSet<_> = declarations
            .iter()
            .filter_map(|e| e.function_header().map(|(name, _)| name))
            .collect();
        for decl in &declarations {
            if let Expr::VarDecl { name, .. } = decl
                && !functions.contains(name)
                && (scope.imported.contains_key(name) || builtins.contains(name))
                && let Some(mangled) = scope.own.remove(name)
            {
                variables.insert(name.clone(), mangled);
            }
        }
        for decl in declarations {
            let mut decl = rename_scope_expr(decl, &scope, &locals);
            if let Expr::VarDecl { name, .. } = &mut decl {
                if let Some(mangled) = variables.remove(name) {
                    scope.own.insert(name.clone(), mangled);
                }
                if let Some(mangled) = scope.own.get(name) {
                    name.clone_from(mangled);
                }
            }
            module_decls.push(decl);
        }
        errors.append(&mut scope.errors.borrow_mut());
    }

    let span = expr.span();
    // The main program: rewrite references to names it imports from any
    // inlined module to that module's mangled name. Main's own top-level
    // defs are locals so they never get mangled.
    let main_defs = module_free_def_names(&expr);
    let main_locals = Locals {
        outer: None,
        names: main_defs.into_iter().collect(),
    };
    let expressions = match expr {
        Expr::Block { expressions, .. } => expressions,
        single => vec![single],
    };
    let (own, user): (Vec<_>, Vec<_>) = expressions
        .into_iter()
        .partition(|expression| expression.span().start < prelude_offset);
    let mut rename = |expressions: Vec<Expr>, unit: Unit, imports: &[InlineImport]| {
        let mut block = Expr::Block { expressions, span };
        type_names.rename(unit, &mut block)?;
        let scope = build_rename_scope(
            imports,
            &mangled_modules,
            &private,
            &type_names,
            unit,
            &paths,
        );
        let renamed = rename_scope_expr(block, &scope, &main_locals);
        errors.append(&mut scope.errors.borrow_mut());
        Ok::<_, Diagnostic>(match renamed {
            Expr::Block { expressions, .. } => expressions,
            other => vec![other],
        })
    };
    let mut combined = rename(own, Unit::Prelude, &own_imports)?;
    combined.append(&mut module_decls);
    combined.append(&mut rename(user, Unit::Program, &user_imports)?);
    let mut errors = errors.into_iter();
    if let Some(mut error) = errors.next() {
        error.further = errors.collect();
        return Err(error);
    }
    Ok(Expr::Block {
        expressions: combined,
        span,
    })
}

/// Whether `path` names a module the compiler provides, such as `Map`.
fn is_builtin_module(path: &str) -> bool {
    matches!(
        path,
        "Map"
            | "Set"
            | "Array"
            | "FileInput"
            | "FileOutput"
            | "StandardInput"
            | "Environment"
            | "CommandLine"
            | "Process"
            | "Dir"
            | "Time"
            | "Math"
            | "Random"
            | "String"
    )
}

/// The name a program calls a builtin by, for messages. Expressing the sized
/// numeric types through `Int` and `Double` renames some calls.
fn written_builtin_name(name: &str) -> &str {
    match name {
        "__parseInt64" => "String#parseLong",
        "__startChild" | "__childRead" | "__childWrite" | "__childWait" | "__childEnded"
        | "__childStop" => "std.process",
        other => other,
    }
}

// --- Synthetic-AST builders shared by the enum lowering. ---

fn en_ident(name: &str, span: Span) -> Expr {
    Expr::Identifier {
        name: name.to_string(),
        span,
    }
}

fn en_call(name: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(en_ident(name, span)),
        arguments,
        span,
    }
}

fn en_block(expressions: Vec<Expr>, span: Span) -> Expr {
    Expr::Block { expressions, span }
}

fn en_vardecl(name: &str, value: Expr, span: Span) -> Expr {
    Expr::VarDecl {
        mutable: false,
        name: name.to_string(),
        annotation: None,
        value: Box::new(value),
        span,
    }
}

fn en_if(condition: Expr, then_branch: Expr, else_branch: Expr, span: Span) -> Expr {
    Expr::If {
        condition: Box::new(condition),
        then_branch: Box::new(then_branch),
        else_branch: Some(Box::new(else_branch)),
        span,
    }
}

fn desugar_extensions(expr: Expr) -> Expr {
    let mut registry: HashMap<String, Vec<String>> = HashMap::default();
    collect_extension_methods(&expr, &mut registry);
    note_function_fields(&expr, &mut registry);
    desugar_extensions_with(expr, &registry)
}

/// `x.stop()` can also call a function in a field `stop` of a record. Such a
/// method gets another owner, so that the generator decides by the type of `x`.
fn note_function_fields(expr: &Expr, registry: &mut HashMap<String, Vec<String>>) {
    match expr {
        Expr::Block { expressions, .. } => {
            for sub in expressions {
                note_function_fields(sub, registry);
            }
        }
        Expr::RecordDeclaration { fields, .. } => {
            for field in fields {
                let holds_function = field
                    .annotation
                    .as_ref()
                    .is_some_and(|annotation| annotation.text.contains("=>"));
                if holds_function && let Some(owners) = registry.get_mut(&field.name) {
                    owners.push(String::new());
                }
            }
        }
        _ => {}
    }
}

fn collect_extension_methods(expr: &Expr, registry: &mut HashMap<String, Vec<String>>) {
    match expr {
        Expr::ExtensionDeclaration {
            receiver_type,
            methods,
            ..
        } => {
            let type_key = normalise_native_receiver(&receiver_type.text);
            for method in methods {
                if let Expr::DefDecl { name, .. } = method {
                    let entry = registry.entry(name.clone()).or_default();
                    if !entry.iter().any(|t| t == &type_key) {
                        entry.push(type_key.clone());
                    }
                }
            }
        }
        Expr::Block { expressions, .. } => {
            for sub in expressions {
                collect_extension_methods(sub, registry);
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            collect_extension_methods(condition, registry);
            collect_extension_methods(then_branch, registry);
            if let Some(else_branch) = else_branch {
                collect_extension_methods(else_branch, registry);
            }
        }
        Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } => {
            collect_extension_methods(body, registry);
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            collect_extension_methods(callee, registry);
            for arg in arguments {
                collect_extension_methods(arg, registry);
            }
        }
        Expr::FieldAccess { target, .. } => {
            collect_extension_methods(target, registry);
        }
        _ => {}
    }
}

/// Method names the native backend dispatches as builtin value methods
/// on lists / strings / maps / sets (see `compile_static_method_call`'s
/// helper table). An extension method that reuses one of these names
/// (e.g. `Option.map`) must NOT be statically rewritten to
/// `__ext_<Type>_<name>` by the desugar, because the receiver at a given
/// call site might instead be a list/string that needs the builtin. Such
/// calls are left for codegen, where `try_compile_enum_extension_method`
/// dispatches an enum receiver to its extension and every other receiver
/// falls through to the builtin.
fn is_native_builtin_method_name(name: &str) -> bool {
    matches!(
        name,
        "map"
            | "foldLeft"
            | "bind"
            | "toString"
            | "substring"
            | "at"
            | "matches"
            | "split"
            | "join"
            | "trim"
            | "trimLeft"
            | "trimRight"
            | "replace"
            | "replaceAll"
            | "toLowerCase"
            | "toUpperCase"
            | "startsWith"
            | "endsWith"
            | "contains"
            | "containsKey"
            | "containsValue"
            | "get"
            | "head"
            | "tail"
            | "size"
            | "isEmpty"
            | "isEmptyString"
            | "indexOf"
            | "lastIndexOf"
            | "length"
            | "repeat"
            | "reverse"
            | "toList"
            | "add"
            | "remove"
            | "union"
            | "intersect"
            | "subtract"
            | "put"
            | "keys"
            | "values"
            | "getOrElse"
    )
}

fn desugar_extensions_with(expr: Expr, registry: &HashMap<String, Vec<String>>) -> Expr {
    match expr {
        Expr::ExtensionDeclaration {
            this_name,
            receiver_type,
            methods,
            span,
            ..
        } => {
            let type_key = normalise_native_receiver(&receiver_type.text);
            let expressions = methods
                .into_iter()
                .filter_map(|method| {
                    desugar_extension_method(
                        &this_name,
                        &receiver_type,
                        &type_key,
                        method,
                        registry,
                    )
                })
                .collect();
            Expr::Block { expressions, span }
        }
        Expr::Block { expressions, span } => {
            // The methods of an extension join the block it stands in: the
            // generator looks for functions in the outermost block only. A
            // block of the program stays one, since its names end with it.
            let mut flattened = Vec::with_capacity(expressions.len());
            for sub in expressions {
                let is_extension = matches!(sub, Expr::ExtensionDeclaration { .. });
                match desugar_extensions_with(sub, registry) {
                    Expr::Block {
                        expressions: inner, ..
                    } if is_extension => flattened.extend(inner),
                    other => flattened.push(other),
                }
            }
            Expr::Block {
                expressions: flattened,
                span,
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            span,
        } => Expr::If {
            condition: Box::new(desugar_extensions_with(*condition, registry)),
            then_branch: Box::new(desugar_extensions_with(*then_branch, registry)),
            else_branch: else_branch
                .map(|branch| Box::new(desugar_extensions_with(*branch, registry))),
            span,
        },
        Expr::While {
            condition,
            body,
            span,
        } => Expr::While {
            condition: Box::new(desugar_extensions_with(*condition, registry)),
            body: Box::new(desugar_extensions_with(*body, registry)),
            span,
        },
        Expr::DefDecl {
            name,
            details,
            body,
            span,
        } => {
            let DefDetails {
                operator,
                evidence_owner,
                deprecated,
                test,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
            } = *details;
            Expr::DefDecl {
                name,
                details: Box::new(DefDetails {
                    operator,
                    evidence_owner,
                    deprecated,
                    test,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                }),
                body: Box::new(desugar_extensions_with(*body, registry)),
                span,
            }
        }
        Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        } => Expr::Lambda {
            params,
            param_annotations,
            body: Box::new(desugar_extensions_with(*body, registry)),
            span,
        },
        // Call site: `target.method(args)` rewrites to
        // `__ext_<TypeName>_method(target, args)` when `method` is
        // declared on exactly one extension type. Ambiguous or
        // unrelated calls fall through to native's existing dispatch.
        Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        } => {
            if let Expr::FieldAccess {
                target,
                field,
                span: fa_span,
            } = *callee
            {
                if let Some(types) = registry.get(&field)
                    && types.len() == 1
                    && !is_native_builtin_method_name(&field)
                {
                    let type_key = &types[0];
                    let mangled = format!("__ext_{type_key}_{field}");
                    let new_target = desugar_extensions_with(*target, registry);
                    let mut new_args = Vec::with_capacity(arguments.len() + 1);
                    new_args.push(new_target);
                    for arg in arguments {
                        new_args.push(desugar_extensions_with(arg, registry));
                    }
                    return Expr::Call {
                        type_args,
                        callee: Box::new(Expr::Identifier {
                            name: mangled,
                            span: fa_span,
                        }),
                        arguments: new_args,
                        span,
                    };
                }
                // Reconstruct the original Call when no rewrite applies.
                Expr::Call {
                    type_args,
                    callee: Box::new(Expr::FieldAccess {
                        target: Box::new(desugar_extensions_with(*target, registry)),
                        field,
                        span: fa_span,
                    }),
                    arguments: arguments
                        .into_iter()
                        .map(|a| desugar_extensions_with(a, registry))
                        .collect(),
                    span,
                }
            } else {
                Expr::Call {
                    type_args,
                    callee: Box::new(desugar_extensions_with(*callee, registry)),
                    arguments: arguments
                        .into_iter()
                        .map(|a| desugar_extensions_with(a, registry))
                        .collect(),
                    span,
                }
            }
        }
        Expr::FieldAccess {
            target,
            field,
            span,
        } => Expr::FieldAccess {
            target: Box::new(desugar_extensions_with(*target, registry)),
            field,
            span,
        },
        Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            span,
        } => Expr::VarDecl {
            mutable,
            name,
            annotation,
            value: Box::new(desugar_extensions_with(*value, registry)),
            span,
        },
        Expr::Assign { name, value, span } => Expr::Assign {
            name,
            value: Box::new(desugar_extensions_with(*value, registry)),
            span,
        },
        Expr::NamedArgument { name, value, span } => Expr::NamedArgument {
            name,
            value: Box::new(desugar_extensions_with(*value, registry)),
            span,
        },
        Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
            kind,
            body: Box::new(desugar_extensions_with(*body, registry)),
            span,
        },
        Expr::Exit { kind, value, span } => Expr::Exit {
            kind,
            value: Box::new(desugar_extensions_with(*value, registry)),
            span,
        },
        Expr::Cleanup {
            using,
            body,
            cleanup,
            span,
        } => Expr::Cleanup {
            using,
            body: Box::new(desugar_extensions_with(*body, registry)),
            cleanup: Box::new(desugar_extensions_with(*cleanup, registry)),
            span,
        },
        Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        } => Expr::Foreach {
            binding,
            iterable: Box::new(desugar_extensions_with(*iterable, registry)),
            body: Box::new(desugar_extensions_with(*body, registry)),
            span,
        },
        Expr::Unary { op, expr, span } => Expr::Unary {
            op,
            expr: Box::new(desugar_extensions_with(*expr, registry)),
            span,
        },
        Expr::Binary { lhs, op, rhs, span } => Expr::Binary {
            lhs: Box::new(desugar_extensions_with(*lhs, registry)),
            op,
            rhs: Box::new(desugar_extensions_with(*rhs, registry)),
            span,
        },
        Expr::ListLiteral { elements, span } => Expr::ListLiteral {
            elements: elements
                .into_iter()
                .map(|e| desugar_extensions_with(e, registry))
                .collect(),
            span,
        },
        Expr::MapLiteral { entries, span } => Expr::MapLiteral {
            entries: entries
                .into_iter()
                .map(|(k, v)| {
                    (
                        desugar_extensions_with(k, registry),
                        desugar_extensions_with(v, registry),
                    )
                })
                .collect(),
            span,
        },
        Expr::SetLiteral { elements, span } => Expr::SetLiteral {
            elements: elements
                .into_iter()
                .map(|e| desugar_extensions_with(e, registry))
                .collect(),
            span,
        },
        Expr::Match {
            scrutinee,
            arms,
            span,
        } => Expr::Match {
            scrutinee: Box::new(desugar_extensions_with(*scrutinee, registry)),
            arms,
            span,
        },
        other => other,
    }
}

fn desugar_extension_method(
    this_name: &str,
    receiver_type: &TypeAnnotation,
    type_key: &str,
    method: Expr,
    registry: &HashMap<String, Vec<String>>,
) -> Option<Expr> {
    let Expr::DefDecl {
        name,
        details,
        body,
        span,
    } = method
    else {
        return None;
    };
    let DefDetails {
        operator,
        evidence_owner,
        deprecated: _,
        test: _,
        type_params,
        constraints,
        params,
        param_annotations,
        return_annotation,
    } = *details;
    let mangled = format!("__ext_{type_key}_{name}");
    let mut new_params = Vec::with_capacity(params.len() + 1);
    new_params.push(this_name.to_string());
    new_params.extend(params);
    let mut new_annotations = Vec::with_capacity(param_annotations.len() + 1);
    new_annotations.push(Some(receiver_type.clone()));
    new_annotations.extend(param_annotations);
    Some(Expr::DefDecl {
        name: mangled,
        details: Box::new(DefDetails {
            operator,
            evidence_owner,
            deprecated: None,
            test: false,
            type_params,
            constraints,
            params: new_params,
            param_annotations: new_annotations,
            return_annotation,
        }),
        body: Box::new(desugar_extensions_with(*body, registry)),
        span,
    })
}

/// Mirror of `klassic_types::normalise_receiver_annotation` — peel off
/// the optional `#` prefix and stop at the first `<` / whitespace so
/// `List<Int>` and `List<a>` both collapse to `List`. The mangled
/// name space therefore matches the typechecker's
/// `USER_EXTENSION_METHODS` keying.
fn normalise_native_receiver(text: &str) -> String {
    let trimmed = text.trim();
    let stripped = trimmed.strip_prefix('#').unwrap_or(trimmed);
    stripped
        .split(|ch: char| ch == '<' || ch.is_whitespace())
        .next()
        .unwrap_or("")
        .to_string()
}

fn write_executable_for_target(target: NativeTargetContext, object: ObjectFile) -> Vec<u8> {
    match target.spec.executable_format {
        NativeExecutableFormat::Elf64 => elf::write_executable(object, target.spec),
        // Mach-O images are laid out and signed by the aarch64 backend
        // itself (`Machine::into_executable`); the ObjectFile path
        // is ELF-only for Mach-O.
        NativeExecutableFormat::MachO64 => {
            unreachable!("Mach-O executables are written by the aarch64 backend")
        }
        // PE64 images reuse the DirectX86_64 ObjectFile the same way
        // ELF does (unlike Mach-O, the Windows target goes through
        // this generic path since it shares the Linux codegen).
        NativeExecutableFormat::Pe64 => pe::write_executable(object, &Default::default()),
    }
}

fn expr_references_any_name(expr: &Expr, names: &HashSet<String>) -> bool {
    if names.is_empty() {
        return false;
    }
    let shadowed = HashSet::default();
    expr_references_any_name_with_shadowing(expr, names, &shadowed)
}

fn expr_references_any_name_with_shadowing(
    expr: &Expr,
    names: &HashSet<String>,
    shadowed: &HashSet<String>,
) -> bool {
    match expr {
        Expr::StringInterpolation { parts, .. } => parts.iter().any(|part| {
            matches!(part, StringPart::Interpolation(hole)
                if expr_references_any_name_with_shadowing(hole, names, shadowed))
        }),
        Expr::Identifier { name, .. } => names.contains(name) && !shadowed.contains(name),
        Expr::VarDecl { name, value, .. } => {
            if expr_references_any_name_with_shadowing(value, names, shadowed) {
                return true;
            }
            names.contains(name) && !shadowed.contains(name)
        }
        Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } => {
            let mut nested_shadowed = shadowed.clone();
            for param in expr.parameters() {
                nested_shadowed.insert(param.clone());
            }
            expr_references_any_name_with_shadowing(body, names, &nested_shadowed)
        }
        Expr::Assign { name, value, .. } => {
            (names.contains(name) && !shadowed.contains(name))
                || expr_references_any_name_with_shadowing(value, names, shadowed)
        }
        Expr::NamedArgument { value, .. }
        | Expr::ExitTarget { body: value, .. }
        | Expr::Exit { value, .. } => {
            expr_references_any_name_with_shadowing(value, names, shadowed)
        }
        Expr::Cleanup { body, cleanup, .. } => {
            expr_references_any_name_with_shadowing(body, names, shadowed)
                || expr_references_any_name_with_shadowing(cleanup, names, shadowed)
        }
        Expr::While {
            condition, body, ..
        } => {
            expr_references_any_name_with_shadowing(condition, names, shadowed)
                || expr_references_any_name_with_shadowing(body, names, shadowed)
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            if expr_references_any_name_with_shadowing(iterable, names, shadowed) {
                return true;
            }
            let mut nested_shadowed = shadowed.clone();
            nested_shadowed.insert(binding.clone());
            expr_references_any_name_with_shadowing(body, names, &nested_shadowed)
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            expr_references_any_name_with_shadowing(condition, names, shadowed)
                || expr_references_any_name_with_shadowing(then_branch, names, shadowed)
                || else_branch.as_deref().is_some_and(|branch| {
                    expr_references_any_name_with_shadowing(branch, names, shadowed)
                })
        }
        Expr::Unary { expr, .. } | Expr::FieldAccess { target: expr, .. } => {
            expr_references_any_name_with_shadowing(expr, names, shadowed)
        }
        Expr::Binary { lhs, rhs, .. } => {
            expr_references_any_name_with_shadowing(lhs, names, shadowed)
                || expr_references_any_name_with_shadowing(rhs, names, shadowed)
        }
        Expr::Call {
            callee, arguments, ..
        } => {
            expr_references_any_name_with_shadowing(callee, names, shadowed)
                || arguments.iter().any(|argument| {
                    expr_references_any_name_with_shadowing(argument, names, shadowed)
                })
        }
        Expr::Block { expressions, .. } => expressions
            .iter()
            .any(|expression| expr_references_any_name_with_shadowing(expression, names, shadowed)),
        Expr::RecordConstructor { arguments, .. }
        | Expr::ListLiteral {
            elements: arguments,
            ..
        } => arguments
            .iter()
            .any(|argument| expr_references_any_name_with_shadowing(argument, names, shadowed)),
        Expr::RecordLiteral { fields, .. } => fields
            .iter()
            .any(|(_, value)| expr_references_any_name_with_shadowing(value, names, shadowed)),
        Expr::MapLiteral { entries, .. } => entries.iter().any(|(key, value)| {
            expr_references_any_name_with_shadowing(key, names, shadowed)
                || expr_references_any_name_with_shadowing(value, names, shadowed)
        }),
        Expr::SetLiteral { elements, .. } => elements
            .iter()
            .any(|element| expr_references_any_name_with_shadowing(element, names, shadowed)),
        Expr::TheoremDeclaration {
            proposition, body, ..
        } => {
            expr_references_any_name_with_shadowing(proposition, names, shadowed)
                || expr_references_any_name_with_shadowing(body, names, shadowed)
        }
        Expr::AxiomDeclaration { proposition, .. } => {
            expr_references_any_name_with_shadowing(proposition, names, shadowed)
        }
        Expr::InstanceDeclaration { methods, .. } => methods
            .iter()
            .any(|method| expr_references_any_name_with_shadowing(method, names, shadowed)),
        // Generic-enum matches survive into codegen as `Expr::Match`
        // (monomorphic ones are desugared into if-chains earlier), so a
        // function recursing only inside a match arm must still be
        // detected — treating `match` as reference-free let such
        // functions through to call-site inlining, which recursed the
        // compiler off its stack. Pattern bindings shadow like params.
        Expr::Match {
            scrutinee, arms, ..
        } => {
            if expr_references_any_name_with_shadowing(scrutinee, names, shadowed) {
                return true;
            }
            arms.iter().any(|arm| {
                let mut nested_shadowed = shadowed.clone();
                collect_pattern_binding_names(&arm.pattern, &mut nested_shadowed);
                arm.guard.as_ref().is_some_and(|guard| {
                    expr_references_any_name_with_shadowing(guard, names, &nested_shadowed)
                }) || expr_references_any_name_with_shadowing(&arm.body, names, &nested_shadowed)
            })
        }
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::CompiledBinding { .. }
        | Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::RecordDeclaration { .. }
        | Expr::TypeClassDeclaration { .. }
        | Expr::ExtensionDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::PegRuleBlock { .. } => false,
    }
}

/// Collect the variable names a pattern binds (recursing through
/// constructor arguments), for shadowing-aware expression walks.
fn collect_pattern_binding_names(pattern: &Pattern, names: &mut HashSet<String>) {
    match pattern {
        Pattern::Variable { name, .. } => {
            names.insert(name.clone());
        }
        Pattern::Constructor { args, .. } => {
            for arg in args {
                collect_pattern_binding_names(arg, names);
            }
        }
        Pattern::Field { value, .. } => collect_pattern_binding_names(value, names),
        Pattern::Wildcard { .. }
        | Pattern::LiteralNull { .. }
        | Pattern::LiteralInt { .. }
        | Pattern::LiteralString { .. }
        | Pattern::LiteralBool { .. } => {}
    }
}

/// How many arguments a builtin takes when it is called as a function value.
fn builtin_callable_arity(name: &str) -> Option<usize> {
    match name {
        "ToDo"
        | "StandardInput#all"
        | "StandardInput#lines"
        | "Environment#vars"
        | "CommandLine#args"
        | "Dir#current"
        | "Dir#home"
        | "Dir#temp"
        | "Time#nowMillis"
        | "Time#nanos"
        | "Map#empty"
        | "Set#empty"
        | "Array#empty" => Some(0),
        "println"
        | "print"
        | "printlnError"
        | "printError"
        | "sleep"
        | "thread"
        | "stopwatch"
        | "__attempt"
        | "__fail"
        | "assert"
        | "toString"
        | "trim"
        | "trimLeft"
        | "trimRight"
        | "toLowerCase"
        | "toUpperCase"
        | "isEmptyString"
        | "length"
        | "reverse"
        | "double"
        | "sqrt"
        | "int"
        | "floor"
        | "ceil"
        | "abs"
        | "size"
        | "Map#size"
        | "Map#keys"
        | "Map#values"
        | "Set#toList"
        | "Array#fromList"
        | "Array#toList"
        | "Array#size"
        | "Array#revision"
        | "Array#pop"
        | "Set#fromList"
        | "Set#size"
        | "isEmpty"
        | "Map#isEmpty"
        | "Set#isEmpty"
        | "head"
        | "tail"
        | "FileOutput#exists"
        | "FileOutput#delete"
        | "Environment#get"
        | "Environment#exists"
        | "Process#exit"
        | "FileInput#all"
        | "FileInput#lines"
        | "FileInput#readAll"
        | "FileInput#readLines"
        | "Dir#exists"
        | "Dir#mkdir"
        | "Dir#mkdirs"
        | "Dir#isDirectory"
        | "Dir#isFile"
        | "Dir#list"
        | "Dir#listFull"
        | "Dir#delete"
        | "Math#sqrtInt"
        | "String#parseInt"
        | "__parseInt64"
        | "__isInt64"
        | "__float32ToString"
        | "__float64ToInt64"
        | "__zoneOffset"
        | "__doubleBits"
        | "__doubleFromBits"
        | "Random#seed"
        | "String#isInt"
        | "String#isDouble"
        | "String#parseDouble"
        | "Random#nextInt" => Some(1),
        "at"
        | "matches"
        | "split"
        | "startsWith"
        | "endsWith"
        | "indexOf"
        | "lastIndexOf"
        | "repeat"
        | "join"
        | "contains"
        | "Set#contains"
        | "Array#new"
        | "Array#get"
        | "Array#push"
        | "Set#add"
        | "Map#containsKey"
        | "containsKey"
        | "Map#containsValue"
        | "containsValue"
        | "Map#get"
        | "get"
        | "FileOutput#write"
        | "FileOutput#append"
        | "FileOutput#writeLines"
        | "FileInput#open"
        | "Dir#copy"
        | "Dir#move"
        | "Map#fromLists"
        | "Math#powInt"
        | "Math#gcd" => Some(2),
        "substring" | "replace" | "replaceAll" | "Map#put" | "Map#getOrElse" | "Array#set" => {
            Some(3)
        }
        _ => None,
    }
}

use machine::Label as TextLabel;

#[cfg(test)]
mod tests {
    use klassic_span::collections::HashSet;

    use super::{
        NativeAbi, NativeArchitecture, NativeBackend, NativeCompilerConfig, NativeEndianness,
        NativeExecutableFormat, NativeOperatingSystem, NativeTarget, NativeTargetContext,
        PLATFORM_CONSTANTS_BY_TARGET, PlatformSyscall, TargetPlatform, compile_source_for_target,
        compile_source_to_elf,
    };

    #[test]
    fn emits_elf_header_for_println_int_program() {
        let bytes =
            compile_source_to_elf("<test>", "println(1 + 2)", NativeCompilerConfig::default())
                .expect("program should compile");
        assert_eq!(&bytes[..4], b"\x7fELF");
        assert_eq!(bytes[4], 2);
        assert_eq!(bytes[5], 1);
        assert_eq!(u16::from_le_bytes([bytes[18], bytes[19]]), 62);
    }

    #[test]
    fn linux_x86_64_target_selects_elf_executable_output() {
        let config = NativeCompilerConfig {
            target: NativeTarget::LinuxX86_64,
            ..NativeCompilerConfig::default()
        };
        assert_eq!(
            config.target.executable_format(),
            NativeExecutableFormat::Elf64
        );
        let bytes = compile_source_for_target("<test>", "println(1)", config)
            .expect("program should compile for linux x86_64");
        assert_eq!(&bytes[..4], b"\x7fELF");
    }

    #[test]
    fn parses_native_target_names() {
        assert_eq!(
            NativeTarget::parse("linux-x86_64"),
            Some(NativeTarget::LinuxX86_64)
        );
        assert_eq!(
            NativeTarget::parse("x86_64-unknown-linux-gnu"),
            Some(NativeTarget::LinuxX86_64)
        );
        assert_eq!(NativeTarget::parse("native"), NativeTarget::host());
        assert_eq!(
            NativeTarget::parse("linux-aarch64"),
            Some(NativeTarget::LinuxAarch64)
        );
        assert_eq!(
            NativeTarget::parse("aarch64-apple-darwin"),
            Some(NativeTarget::MacosAarch64)
        );
        assert_eq!(
            NativeTarget::parse("macos-aarch64"),
            Some(NativeTarget::MacosAarch64)
        );
        assert_eq!(
            NativeTarget::parse("windows-x86_64"),
            Some(NativeTarget::WindowsX86_64)
        );
        assert_eq!(
            NativeTarget::parse("x86_64-pc-windows-msvc"),
            Some(NativeTarget::WindowsX86_64)
        );
        assert_eq!(
            NativeTarget::supported_names(),
            &[
                "linux-x86_64",
                "x86_64-unknown-linux-gnu",
                "x86_64-unknown-linux-musl",
                "linux-aarch64",
                "aarch64-unknown-linux-gnu",
                "aarch64-unknown-linux-musl",
                "macos-aarch64",
                "aarch64-apple-darwin",
                "windows-x86_64",
                "x86_64-pc-windows-msvc",
                "native"
            ]
        );
    }

    #[test]
    fn native_target_metadata_is_registry_backed() {
        let specs = NativeTarget::supported_specs();
        assert_eq!(specs.len(), 4);
        let linux = NativeTarget::LinuxX86_64;
        let spec = linux.spec();
        assert_eq!(spec.target, linux);
        assert_eq!(spec.canonical_name, "linux-x86_64");
        assert_eq!(spec.standard_triple, "x86_64-unknown-linux-gnu");
        assert_eq!(spec.aliases, crate::LINUX_X86_64_ALIASES);
        assert_eq!(spec.backend, NativeBackend::DirectX86_64);
        assert_eq!(spec.data_layout.pointer_width_bits, 64);
        assert_eq!(spec.data_layout.endianness, NativeEndianness::Little);
        assert_eq!(linux.name(), "linux-x86_64");
        assert_eq!(linux.standard_triple(), "x86_64-unknown-linux-gnu");
        assert_eq!(linux.architecture(), NativeArchitecture::X86_64);
        assert_eq!(linux.backend().name(), "direct-x86_64");
        assert_eq!(linux.backend().architecture(), NativeArchitecture::X86_64);
        assert_eq!(linux.backend(), NativeBackend::DirectX86_64);
        assert_eq!(linux.pointer_width_bits(), 64);
        assert_eq!(linux.endianness(), NativeEndianness::Little);
        assert_eq!(linux.operating_system(), NativeOperatingSystem::Linux);
        assert_eq!(linux.abi(), NativeAbi::Gnu);
        assert_eq!(linux.executable_format(), NativeExecutableFormat::Elf64);

        let linux_arm = NativeTarget::LinuxAarch64;
        assert_eq!(linux_arm.spec().target, linux_arm);
        assert_eq!(linux_arm.name(), "linux-aarch64");
        assert_eq!(linux_arm.standard_triple(), "aarch64-unknown-linux-gnu");
        assert_eq!(linux_arm.backend(), NativeBackend::DirectAarch64);
        assert_eq!(linux_arm.operating_system(), NativeOperatingSystem::Linux);
        assert_eq!(linux_arm.abi(), NativeAbi::Gnu);
        assert_eq!(linux_arm.executable_format(), NativeExecutableFormat::Elf64);

        let macos = NativeTarget::MacosAarch64;
        let spec = macos.spec();
        assert_eq!(spec.target, macos);
        assert_eq!(spec.canonical_name, "macos-aarch64");
        assert_eq!(spec.standard_triple, "aarch64-apple-darwin");
        assert_eq!(macos.architecture(), NativeArchitecture::Aarch64);
        assert_eq!(macos.backend(), NativeBackend::DirectAarch64);
        assert_eq!(macos.backend().name(), "direct-aarch64");
        assert_eq!(macos.operating_system(), NativeOperatingSystem::MacOs);
        assert_eq!(macos.abi(), NativeAbi::Apple);
        assert_eq!(macos.executable_format(), NativeExecutableFormat::MachO64);

        let windows = NativeTarget::WindowsX86_64;
        let spec = windows.spec();
        assert_eq!(spec.target, windows);
        assert_eq!(spec.canonical_name, "windows-x86_64");
        assert_eq!(spec.standard_triple, "x86_64-pc-windows-msvc");
        assert_eq!(spec.aliases, &["windows-x86_64", "x86_64-pc-windows-msvc"]);
        // Reuses the entire DirectX86_64 (Linux) codegen -- only the
        // OS boundary and executable format differ.
        assert_eq!(windows.architecture(), NativeArchitecture::X86_64);
        assert_eq!(windows.backend(), NativeBackend::DirectX86_64);
        assert_eq!(windows.backend().name(), "direct-x86_64");
        assert_eq!(windows.pointer_width_bits(), 64);
        assert_eq!(windows.endianness(), NativeEndianness::Little);
        assert_eq!(windows.operating_system(), NativeOperatingSystem::Windows);
        assert_eq!(windows.abi(), NativeAbi::Msvc);
        assert_eq!(windows.executable_format(), NativeExecutableFormat::Pe64);
    }

    #[test]
    fn native_target_context_pairs_spec_and_platform_constants() {
        let context = NativeTargetContext::for_target(NativeTarget::LinuxX86_64);
        assert_eq!(context.spec.target, NativeTarget::LinuxX86_64);
        assert_eq!(context.spec.backend, NativeBackend::DirectX86_64);
        assert_eq!(context.platform.target, NativeTarget::LinuxX86_64);
    }

    #[test]
    fn native_target_registry_aliases_match_supported_names() {
        let mut aliases = Vec::new();
        let mut seen = HashSet::default();
        for spec in NativeTarget::supported_specs() {
            assert!(spec.aliases.contains(&spec.canonical_name));
            assert!(spec.aliases.contains(&spec.standard_triple));
            assert_eq!(spec.backend.architecture(), spec.architecture);
            for alias in spec.aliases {
                assert!(
                    seen.insert(*alias),
                    "duplicate native target alias: {alias}"
                );
                aliases.push(*alias);
                assert_eq!(NativeTarget::parse(alias), Some(spec.target));
            }
        }
        let mut all_aliases = aliases.clone();
        all_aliases.push("native");
        assert_eq!(NativeTarget::supported_names(), all_aliases.as_slice());
        let mut host_aware_aliases = aliases.clone();
        if NativeTarget::host().is_some() {
            host_aware_aliases.push("native");
        }
        assert_eq!(NativeTarget::supported_names_vec(), host_aware_aliases);
        assert_eq!(
            NativeTarget::supported_names_csv(),
            NativeTarget::supported_names_vec().join(", ")
        );
    }

    #[test]
    fn linux_x86_64_platform_names_os_abi_constants() {
        let platform = TargetPlatform::for_target(NativeTarget::LinuxX86_64);
        assert_eq!(platform.target, NativeTarget::LinuxX86_64);
        assert_eq!(PLATFORM_CONSTANTS_BY_TARGET.len(), 2);
        assert_eq!(
            PLATFORM_CONSTANTS_BY_TARGET[0].target,
            NativeTarget::LinuxX86_64
        );
        assert_eq!(platform.stderr_fd(), 2);
        assert_eq!(platform.open_read_flags(), 0);
        assert_eq!(platform.open_write_flags(false), 1 | 64 | 512);
        assert_eq!(platform.open_write_flags(true), 1 | 64 | 1024);
        assert_eq!(platform.open_directory_flags(), 0o200000);
        assert_eq!(platform.errno_no_entry(), -2);
        assert_eq!(platform.errno_exists(), -17);
        assert_eq!(platform.mmap_prot_read_write(), 3);
        assert_eq!(platform.mmap_private_anonymous_flags(), 0x22);
        assert_eq!(platform.mmap_anonymous_fd(), (-1_i64) as u64);
    }

    #[test]
    #[should_panic(expected = "missing Windows gate")]
    fn windows_syscall_number_is_a_compile_time_tripwire() {
        // Windows has no raw syscall ABI: every codegen call site that
        // could reach `emit_syscall_number` must branch on
        // `is_windows` first. This asserts the tripwire itself fires
        // -- a regression here would mean an un-gated syscall site
        // could silently emit a Linux syscall number into a Windows
        // binary instead of failing loudly at compile time.
        let platform = TargetPlatform::for_target(NativeTarget::WindowsX86_64);
        let _ = platform.syscall_number(PlatformSyscall::Write);
    }

    #[test]
    fn windows_target_stdio_fds_match_linux() {
        // The OS-independent fd numbers are meaningful on Windows
        // (the Win64 shims interpret them to pick a cached
        // GetStdHandle result), as are `errno_no_entry`/
        // `errno_exists` (read by the directory-family shims' Windows
        // `GetLastError()` translation) -- every other field in
        // WINDOWS_X86_64_PLATFORM_CONSTANTS remains an unread
        // placeholder.
        let platform = TargetPlatform::for_target(NativeTarget::WindowsX86_64);
        assert_eq!(platform.stderr_fd(), 2);
    }

    #[test]
    fn target_matrix_reports_documented_tiers_and_aligned_columns() {
        // `klassic targets` used to hardcode tier "0" for every
        // supported target (docs/native-coverage.md documents
        // aarch64-apple-darwin as tier 1) and pad the backend column
        // to exactly 14 chars, so the 14-char "direct-aarch64" ran
        // straight into the artifact column.
        let matrix = NativeTarget::target_matrix();
        let mac_row = matrix
            .lines()
            .find(|line| line.starts_with("aarch64-apple-darwin"))
            .expect("matrix should list aarch64-apple-darwin");
        assert!(
            mac_row.contains("direct-aarch64 "),
            "backend column should be whitespace-separated: {mac_row}"
        );
        let columns: Vec<&str> = mac_row.split_whitespace().collect();
        assert_eq!(
            columns,
            [
                "aarch64-apple-darwin",
                "direct-aarch64",
                "executable",
                "1",
                "supported"
            ]
        );
        let windows_row = matrix
            .lines()
            .find(|line| line.starts_with("x86_64-pc-windows-msvc"))
            .expect("matrix should list x86_64-pc-windows-msvc");
        let columns: Vec<&str> = windows_row.split_whitespace().collect();
        assert_eq!(
            columns,
            [
                "x86_64-pc-windows-msvc",
                "direct-x86_64",
                "executable",
                "0",
                "supported"
            ]
        );
    }

    #[test]
    fn compiles_dynamic_runtime_list_assignment_after_typecheck() {
        let source = r#"
            mutable xs = [1]
            mutable i = 0
            while(i < 2) {
              xs = [i]
              i += 1
            }
            println(xs)
        "#;
        let bytes = compile_source_to_elf("<test>", source, NativeCompilerConfig::default())
            .expect("dynamic runtime-list assignment should compile");
        assert_eq!(&bytes[..4], b"\x7fELF");
    }
}
