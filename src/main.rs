mod api;
mod canonical_backend;
mod cli;
mod docs;
mod project;
use project::snapshot::registry;

use std::fs;
use std::io::{self, Write};
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::process::ExitCode;

use cli::{
    ExecutionConfig, ParsedCommand, RunAction, parse_command_line, render_command_line_error,
};
use klassic_eval::{Evaluator, EvaluatorConfig, set_script_args};
use klassic_native::{
    GcLargePages, GenerationalBackendConfig, GenerationalModuleSource, NativeBackend,
    NativeCompilerConfig, NativeTarget, UserModuleSource, compile_source_to_c,
    compile_source_to_c_generational_with_modules, compile_source_to_llvm,
    compile_source_to_llvm_generational_with_modules,
    compile_source_with_prelude_and_modules_for_target,
};
use std::path::{Path, PathBuf};

/// Build through the portable C backend: emit the translation unit
/// and, unless the output name ends in `.c`, compile and link it with
/// the system C compiler against the bundled runtime staticlib.
fn build_with_c_backend(input: &Path, text: &str, output: &Path) -> Result<(), u8> {
    let c_source = match compile_source_to_c(&input.display().to_string(), text) {
        Ok(c_source) => c_source,
        Err(error) => {
            eprintln!("{error}");
            return Err(1);
        }
    };
    if output.extension().is_some_and(|extension| extension == "c") {
        if let Err(error) = fs::write(output, c_source) {
            eprintln!("{}: {error}", output.display());
            return Err(1);
        }
        return Ok(());
    }
    link_c_program(&c_source, output)
}

/// Build through the LLVM backend: emit an LLVM IR module and, unless
/// the output name ends in `.ll`, compile and link it with clang against
/// the bundled runtime staticlib (migration plan
/// `docs/llvm-backend-plan.md`).
fn build_with_llvm_backend(
    input: &Path,
    text: &str,
    output: &Path,
    gc_log: bool,
) -> Result<(), u8> {
    let ir = match compile_source_to_llvm(&input.display().to_string(), text) {
        Ok(ir) => ir,
        Err(error) => {
            eprintln!("{error}");
            return Err(1);
        }
    };
    if output
        .extension()
        .is_some_and(|extension| extension == "ll")
    {
        if let Err(error) = fs::write(output, ir) {
            eprintln!("{}: {error}", output.display());
            return Err(1);
        }
        return Ok(());
    }
    link_llvm_program(&ir, output, gc_log)
}

fn write_executable_output(output: &Path, bytes: &[u8]) -> Result<(), u8> {
    if let Err(error) = fs::write(output, bytes) {
        eprintln!("{}: {error}", output.display());
        return Err(1);
    }
    #[cfg(unix)]
    if let Err(error) = fs::set_permissions(output, fs::Permissions::from_mode(0o755)) {
        eprintln!("{}: {error}", output.display());
        return Err(1);
    }
    Ok(())
}

/// The standard prelude is bundled into the compiler at build time. It is
/// loaded as a separate translation unit so user code is parsed in its own
/// SourceFile — line numbers in diagnostics and runtime error messages
/// stay 1-based for the user's view of their .kl file.
const STDLIB_PRELUDE: &str = include_str!("../stdlib/prelude.kl");
const STDLIB_PRELUDE_NAME: &str = "<stdlib>";

/// If the source begins with a `#!` shebang line, replace the leading
/// `#!` bytes with `//` so the rest of the line is read as a normal
/// Klassic comment. Byte offsets stay identical, so spans and line /
/// column numbers in diagnostics are unaffected.
fn strip_shebang(text: String) -> String {
    if !text.starts_with("#!") {
        return text;
    }
    let mut bytes = text.into_bytes();
    bytes[0] = b'/';
    bytes[1] = b'/';
    String::from_utf8(bytes).expect("replacing two ASCII bytes preserves UTF-8")
}

fn main() -> ExitCode {
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    let command = match parse_command_line(&args) {
        Ok(command) => command,
        Err(error) => {
            eprint!("{}", render_command_line_error(&error));
            return ExitCode::from(1);
        }
    };

    set_script_args(command.script_args.clone());

    match run(command) {
        Ok(()) => ExitCode::SUCCESS,
        Err(code) => ExitCode::from(code),
    }
}

fn project_error(message: String) -> u8 {
    eprintln!("{message}");
    1
}

fn run(mut command: ParsedCommand) -> Result<(), u8> {
    let roots = project::resolve(&mut command).map_err(project_error)?;
    let build = matches!(command.action, RunAction::BuildFile { .. });
    let direct_target = if command.config.explicit_target {
        Some(command.config.native_target)
    } else {
        NativeTarget::host()
    };
    let uses_canonical_gc =
        command.config.gc_generational && (command.config.c_backend || command.config.llvm_backend);
    let direct_generational_build = build && command.config.gc_generational && !uses_canonical_gc;
    // A direct generational build takes every heap bound: --gc-hard-max
    // sizes the heap, --gc-soft-max lowers the mark triggers, and
    // --gc-uncommit-delay-ms / --gc-min-heap release idle pages (the
    // backend validates the combination). On Linux with ordinary pages, a
    // zero delay without a min heap also discards retired payload as soon
    // as reclamation reaches it.
    let direct_heap_options = if direct_generational_build {
        command.config.canonical_gc_options.unwrap_or_default()
    } else {
        GenerationalBackendConfig::default()
    };
    if !direct_generational_build
        && (command.config.gc_live_limit != 0
            || command.config.gc_young_rate_limit != 0
            || command.config.gc_allocation_rate_limit != 0)
    {
        eprintln!("error: GC assumptions require a direct --gc=generational build");
        return Err(1);
    }
    let direct_hard_max = direct_heap_options.hard_max;
    let discards_retired_pages = direct_generational_build
        && direct_target == Some(NativeTarget::LinuxX86_64)
        && command.config.gc_large_pages == GcLargePages::Off
        && direct_heap_options.uncommit_delay_ns == Some(0)
        && direct_heap_options.min_heap == 0;
    if command.config.gc_log_json && (!build || !command.config.gc_generational) {
        eprintln!("error: --gc-log-format=json requires a --gc=generational build");
        return Err(1);
    }
    if command.config.gc_verify && (!build || !command.config.gc_generational) {
        eprintln!("error: --gc-verify requires a --gc=generational build");
        return Err(1);
    }
    if command.config.gc_epoch_stress
        && (!build || !command.config.gc_generational || uses_canonical_gc)
    {
        eprintln!("error: --gc-epoch-stress requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_pause_samples
        && (!build || !command.config.gc_generational || uses_canonical_gc)
    {
        eprintln!("error: --gc-pause-samples requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_pre_touch
        && (!build || !command.config.gc_generational || uses_canonical_gc)
    {
        eprintln!("error: --gc-pre-touch requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_large_pages != GcLargePages::Off
        && (!build
            || !command.config.gc_generational
            || uses_canonical_gc
            || direct_target != Some(NativeTarget::LinuxX86_64))
    {
        eprintln!("error: GC large pages require a direct Linux x86-64 generational build");
        return Err(1);
    }
    if command.config.canonical_gc_options.is_some()
        && !(build && (uses_canonical_gc || direct_generational_build))
    {
        eprintln!("error: GC heap bounds and delayed uncommit require a generational build");
        eprintln!("       (a direct --gc=generational build, or --backend c/llvm)");
        return Err(1);
    }
    let check_only = matches!(command.action, RunAction::CheckFile(_));
    match command.action {
        RunAction::BuildFile { input, output } => {
            let text = match fs::read_to_string(&input) {
                Ok(text) => strip_shebang(text),
                Err(error) => {
                    eprintln!("{}: {error}", input.display());
                    return Err(1);
                }
            };
            if uses_canonical_gc {
                if command.config.gc_poison {
                    eprintln!("error: --gc-poison is not accepted with --gc=generational");
                    return Err(1);
                }
                if command.config.native_target != NativeTarget::LinuxX86_64 {
                    eprintln!("error: canonical C/LLVM currently targets Linux x86-64");
                    return Err(1);
                }
                let extension = if command.config.llvm_backend {
                    "ll"
                } else {
                    "c"
                };
                let modules = user_modules_for(&roots, &text)?
                    .into_iter()
                    .map(|module| {
                        let source_name = module.file;
                        let module = module.module;
                        GenerationalModuleSource::new(
                            module.path,
                            source_name.display().to_string(),
                            module.source,
                        )
                    })
                    .collect::<Vec<_>>();
                let config = GenerationalBackendConfig {
                    flags: u64::from(command.config.gc_stress)
                        | (u64::from(command.config.gc_log) << 1)
                        | (u64::from(command.config.gc_verify) << 2)
                        | (u64::from(command.config.gc_log_json) << 3),
                    ..command.config.canonical_gc_options.unwrap_or_default()
                };
                let generated = if command.config.llvm_backend {
                    compile_source_to_llvm_generational_with_modules(
                        &input.display().to_string(),
                        &text,
                        &modules,
                        config,
                    )
                } else {
                    compile_source_to_c_generational_with_modules(
                        &input.display().to_string(),
                        &text,
                        &modules,
                        config,
                    )
                }
                .map_err(|error| {
                    eprintln!("{error}");
                    1u8
                })?;
                if output.extension().is_none_or(|value| value != extension) {
                    return canonical_backend::link(&generated, &output, &command.config);
                }
                return fs::write(&output, generated).map_err(|error| {
                    eprintln!("{}: {error}", output.display());
                    1
                });
            }
            if command.config.gc_generational {
                // The generational GC is wired into every direct backend
                // (x86-64 ELF/PE, AArch64 Mach-O); --backend c/llvm (and a
                // host with no direct backend, which routes to C) keep the
                // legacy collector, so decline rather than silently use it.
                let direct = !command.config.c_backend
                    && !command.config.llvm_backend
                    && (command.config.explicit_target || NativeTarget::host().is_some());
                if !direct {
                    eprintln!(
                        "error: --gc=generational is only supported by the direct native backends\n  \
                         note: --backend c/llvm keep the legacy collector"
                    );
                    return Err(1);
                }
            }
            if command.config.c_backend {
                return build_with_c_backend(&input, &text, &output);
            }
            if command.config.llvm_backend {
                // Gate the GC tuning flags rather than silently ignore them.
                // --gc-log is supported (below); the C collector always stores
                // colored (non-canonical) heap pointers, so an unbarriered
                // dereference already faults -- --gc-poison is inherent. Only
                // --gc-stress is not yet ported to the C collector.
                if command.config.gc_stress || command.config.gc_poison {
                    eprintln!(
                        "error: --gc-stress / --gc-poison are not accepted with --backend llvm\n  \
                         note: the C collector always colors heap pointers, so barrier coverage \
                         (the --gc-poison guarantee) is inherent; --gc-stress is not yet ported"
                    );
                    return Err(1);
                }
                return build_with_llvm_backend(&input, &text, &output, command.config.gc_log);
            }
            // The default target is the detected host (macOS arm64 →
            // the direct Mach-O backend, Linux x86_64 → direct ELF);
            // an explicit --target selects a cross build. Hosts with
            // no direct backend route through the portable C path.
            let Some(target) = direct_target else {
                return build_with_c_backend(&input, &text, &output);
            };
            let config = NativeCompilerConfig {
                target,
                deny_trust: command.config.deny_trust,
                warn_trust: command.config.warn_trust,
                gc_log: command.config.gc_log,
                gc_log_json: command.config.gc_log_json,
                gc_verify: command.config.gc_verify,
                gc_pause_samples: command.config.gc_pause_samples,
                gc_discard_retired: discards_retired_pages,
                gc_stress: command.config.gc_stress,
                gc_pre_touch: command.config.gc_pre_touch,
                gc_epoch_stress: command.config.gc_epoch_stress,
                gc_hard_max: direct_hard_max,
                gc_soft_max: direct_heap_options.soft_max,
                gc_live_limit: command.config.gc_live_limit,
                gc_young_rate_limit: command.config.gc_young_rate_limit,
                gc_allocation_rate_limit: command.config.gc_allocation_rate_limit,
                gc_min_heap: direct_heap_options.min_heap,
                gc_uncommit_delay_ns: direct_heap_options.uncommit_delay_ns,
                gc_large_pages: command.config.gc_large_pages,
                gc_poison: command.config.gc_poison,
                gc_generational: command.config.gc_generational,
                // Kept in step with the fallback branch below: a backend that
                // has to choose between a partial implementation and
                // declining needs to know which of the two the driver will
                // turn into a working program.
                // Allow the existing C fallback on the host when the
                // generational collector was selected by default. For
                // generational-only diagnostics the caller needs a direct
                // executable, since C cannot supply those diagnostics here.
                fallback_backend_available: !command.config.explicit_target
                    && !command.config.gc_generational_explicit
                    && !command.config.gc_log_json
                    && !command.config.gc_verify
                    && !command.config.gc_pause_samples
                    && !command.config.gc_pre_touch
                    && !command.config.gc_epoch_stress
                    && direct_heap_options == GenerationalBackendConfig::default()
                    && command.config.gc_live_limit == 0
                    && command.config.gc_young_rate_limit == 0
                    && command.config.gc_allocation_rate_limit == 0
                    && target.backend() == NativeBackend::DirectAarch64,
            };
            let user_modules: Vec<_> = user_modules_for(&roots, &text)?
                .into_iter()
                .map(|m| m.module)
                .collect();
            let bytes = match compile_source_with_prelude_and_modules_for_target(
                &input.display().to_string(),
                STDLIB_PRELUDE,
                &text,
                &user_modules,
                config,
            ) {
                Ok(bytes) => bytes,
                Err(error) => {
                    // The aarch64 direct backend is still growing; on
                    // the host default (not an explicit --target) a
                    // program outside its subset falls back to the
                    // portable C backend, which covers more today.
                    if config.fallback_backend_available {
                        return build_with_c_backend(&input, &text, &output);
                    }
                    eprintln!("{error}");
                    return Err(1);
                }
            };
            write_executable_output(&output, &bytes)
        }
        RunAction::EvaluateExpression(expression) => {
            let mut evaluator = prepare_evaluator(EvaluatorConfig {
                deny_trust: command.config.deny_trust,
                warn_trust: command.config.warn_trust,
            })?;
            match evaluator.evaluate_text("<expression>", &expression) {
                Ok(value) => {
                    println!("{value}");
                    Ok(())
                }
                Err(error) => {
                    eprintln!("{error}");
                    Err(1)
                }
            }
        }
        RunAction::EvaluateFile(path) | RunAction::CheckFile(path) => {
            let text = match fs::read_to_string(&path) {
                Ok(text) => strip_shebang(text),
                Err(error) => {
                    eprintln!("{}: {error}", path.display());
                    return Err(1);
                }
            };
            let mut evaluator = prepare_evaluator(EvaluatorConfig {
                deny_trust: command.config.deny_trust,
                warn_trust: command.config.warn_trust,
            })?;
            let mut process = |name: &str, source: &str| {
                if check_only {
                    evaluator.check_text(name, source)
                } else {
                    evaluator.evaluate_text(name, source).map(|_| ())
                }
                .map_err(|e| project_error(e.to_string()))
            };
            for module in user_modules_for(&roots, &text)? {
                process(&module.module.path, &module.module.source)?;
            }
            process(&path.display().to_string(), &text)
        }
        RunAction::NewProject { path, library } => {
            project::create(&path, library).map_err(project_error)
        }
        RunAction::AddDependency(path) => {
            project::edit_dependency(&path, false).map_err(project_error)
        }
        RunAction::Vendor => project::snapshot::vendor().map_err(project_error),
        RunAction::AddGit { url, requirement } => {
            project::snapshot::add_git(&url, &requirement).map_err(project_error)
        }
        RunAction::Lock { check } => project::snapshot::lock(check).map_err(project_error),
        RunAction::FetchLocked => project::snapshot::fetch_locked().map_err(project_error),
        RunAction::Outdated => project::snapshot::outdated().map_err(project_error),
        RunAction::ResolvePackages => project::snapshot::resolve_packages().map_err(project_error),
        RunAction::RegistrySync(url) => registry::sync(&url).map_err(project_error),
        RunAction::RegistryCheck => registry::check().map_err(project_error),
        RunAction::RegistryEntry(url, version) => {
            registry::entry(&url, &version).map_err(project_error)
        }
        RunAction::Search(query) => registry::search(&query).map_err(project_error),
        RunAction::Info(name) => registry::info(&name).map_err(project_error),
        RunAction::AddNamed(name, req) => {
            project::snapshot::add_named(&name, &req).map_err(project_error)
        }
        RunAction::ApiDiff { previous, check } => {
            api::compare(&previous, check).map_err(project_error)
        }
        RunAction::UpdateGit(name, req) => {
            project::snapshot::update(&name, req.as_deref()).map_err(project_error)
        }
        RunAction::RemoveDependency(name) => {
            project::edit_dependency(&name, true).map_err(project_error)
        }
        RunAction::TestProject { native } => {
            project::test(&command.config, native).map_err(project_error)
        }
        RunAction::BuildProject(_) | RunAction::CheckProject | RunAction::RunProject => {
            unreachable!()
        }
        RunAction::StartRepl => {
            start_repl(command.config);
            Ok(())
        }
        RunAction::Doc(name) => docs::show(name.as_deref()).map_err(project_error),
        RunAction::ListTargets => {
            println!("{}", NativeTarget::target_matrix());
            Ok(())
        }
        RunAction::ShowHelp => {
            println!("{}", cli::usage());
            Ok(())
        }
        RunAction::ShowVersion => {
            println!("klassic {}", env!("CARGO_PKG_VERSION"));
            Ok(())
        }
    }
}

/// Discover user module files imported (directly or transitively) by
/// `text`. A dotted import path resolves under the configured source roots:
/// `import util.text` tries `util/text.kl` then `util.text.kl`, and a
/// selective import (`import mylib.{f}` / `import mylib.f`) retries
/// with the final segment dropped. Bundled `std.*` modules and paths
/// with no matching file are skipped (the type checker keeps its
/// `unknown module` diagnostic for those). Modules are returned in
/// dependency order; an import cycle is reported as an error.
fn collect_user_modules(
    roots: &[PathBuf],
    text: &str,
    loading: &mut Vec<String>,
    out: &mut Vec<ResolvedModule>,
) -> Result<(), String> {
    for line in text.lines() {
        let trimmed = line.trim_start();
        let Some(rest) = trimmed
            .strip_prefix("import")
            .and_then(|s| s.strip_prefix(char::is_whitespace))
        else {
            continue;
        };
        let token = rest.split_whitespace().next().unwrap_or("");
        let token = token.split(".{").next().unwrap_or(token);
        let token = token.strip_suffix("._").unwrap_or(token);
        let token = token.trim_end_matches(';');
        if token.is_empty() || token.starts_with("std.") || token == "std" {
            continue;
        }
        let mut candidates = vec![token.to_string()];
        if let Some((parent, _)) = token.rsplit_once('.') {
            candidates.push(parent.to_string());
        }
        let mut resolved = None;
        for name in candidates {
            if let Some(file) = project::module_file(roots, &name)? {
                resolved = Some((name, file));
                break;
            }
        }
        let Some((module_path, file)) = resolved else {
            continue;
        };
        if out.iter().any(|module| module.module.path == module_path) {
            continue;
        }
        if loading.contains(&module_path) {
            return Err(format!(
                "import cycle detected through module `{module_path}`"
            ));
        }
        let source = match fs::read_to_string(&file) {
            Ok(source) => strip_shebang(source),
            Err(error) => return Err(format!("{}: {error}", file.display())),
        };
        loading.push(module_path.clone());
        collect_user_modules(roots, &source, loading, out)?;
        loading.pop();
        out.push(ResolvedModule {
            file,
            module: UserModuleSource {
                path: module_path,
                source,
            },
        });
    }
    Ok(())
}

/// Locate `libklassic_runtime.a` for the C backend: an explicit
/// `KLASSIC_RT_LIB` wins, then the directory next to the `klassic`
/// executable (release tarballs ship the library beside the binary,
/// and a cargo build leaves it in the same `target/<profile>/`
/// directory).
/// Locate the C garbage collector's source (`runtime/gc/klassic_gc.c`) so
/// clang can compile and link it into a heap-using program. `KLASSIC_GC_SRC`
/// overrides; otherwise it is found relative to the source tree.
fn find_gc_source() -> Option<std::path::PathBuf> {
    if let Ok(explicit) = std::env::var("KLASSIC_GC_SRC") {
        let path = std::path::PathBuf::from(explicit);
        if path.is_file() {
            return Some(path);
        }
    }
    let manifest = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("runtime/gc/klassic_gc.c");
    if manifest.is_file() {
        return Some(manifest);
    }
    let exe = std::env::current_exe().ok()?;
    let dir = exe.parent()?;
    [
        dir.join("runtime/gc/klassic_gc.c"),
        dir.join("../../runtime/gc/klassic_gc.c"),
    ]
    .into_iter()
    .find(|candidate| candidate.is_file())
}

fn find_runtime_staticlib() -> Option<std::path::PathBuf> {
    if let Ok(explicit) = std::env::var("KLASSIC_RT_LIB") {
        let path = std::path::PathBuf::from(explicit);
        if path.is_file() {
            return Some(path);
        }
    }
    let exe = std::env::current_exe().ok()?;
    let dir = exe.parent()?;
    [
        dir.join("libklassic_runtime.a"),
        dir.join("lib").join("libklassic_runtime.a"),
    ]
    .into_iter()
    .find(|candidate| candidate.is_file())
}

/// Compile generated C and link it with the runtime staticlib using
/// the system C compiler.
/// Distinguishes intermediate files written by this process. Two builds
/// started in the same nanosecond -- which the test suite does, running in
/// parallel threads -- otherwise chose the same path and compiled each
/// other's source.
static INTERMEDIATE_SEQUENCE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

fn next_intermediate_id() -> String {
    let stamp = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|duration| duration.as_nanos())
        .unwrap_or_default();
    let seq = INTERMEDIATE_SEQUENCE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{}-{stamp}-{seq}", std::process::id())
}

fn link_c_program(c_source: &str, output: &Path) -> Result<(), u8> {
    let Some(runtime) = find_runtime_staticlib() else {
        eprintln!(
            "error: libklassic_runtime.a not found\n  help: set KLASSIC_RT_LIB to its path, or \
             pass an output ending in .c and link it yourself"
        );
        return Err(1);
    };
    let compiler = ["cc", "clang", "gcc"].iter().find(|name| {
        std::process::Command::new(name)
            .arg("--version")
            .stdout(std::process::Stdio::null())
            .stderr(std::process::Stdio::null())
            .status()
            .is_ok_and(|status| status.success())
    });
    let Some(compiler) = compiler else {
        eprintln!(
            "error: no C compiler found (tried cc, clang, gcc)\n  help: pass an output ending \
             in .c to get the C source and compile it yourself"
        );
        return Err(1);
    };
    let c_path =
        std::env::temp_dir().join(format!("klassic-cbackend-{}.c", next_intermediate_id()));
    if let Err(error) = fs::write(&c_path, c_source) {
        eprintln!("{}: {error}", c_path.display());
        return Err(1);
    }
    let mut command = std::process::Command::new(compiler);
    command
        .arg("-O2")
        .arg("-o")
        .arg(output)
        .arg(&c_path)
        .arg(&runtime);
    // The Rust staticlib needs the platform's usual system libraries.
    if std::env::consts::OS == "linux" {
        command.args(["-lpthread", "-ldl", "-lm"]);
    }
    let status = command.status();
    let _ = fs::remove_file(&c_path);
    match status {
        Ok(status) if status.success() => Ok(()),
        Ok(_) => {
            eprintln!("error: {compiler} failed to compile the generated C");
            Err(1)
        }
        Err(error) => {
            eprintln!("error: failed to run {compiler}: {error}");
            Err(1)
        }
    }
}

/// Find a clang that accepts opaque-pointer LLVM IR (LLVM >= 15). The
/// migration pins that floor; `KLASSIC_CLANG` overrides the search.
fn find_opaque_pointer_clang() -> Option<String> {
    if let Ok(explicit) = std::env::var("KLASSIC_CLANG") {
        return Some(explicit);
    }
    ["clang-18", "clang-17", "clang-16", "clang-15", "clang"]
        .into_iter()
        .find(|name| {
            std::process::Command::new(name)
                .arg("--version")
                .stdout(std::process::Stdio::null())
                .stderr(std::process::Stdio::null())
                .status()
                .is_ok_and(|status| status.success())
        })
        .map(str::to_owned)
}

/// Compile a textual LLVM IR module with clang and link it against the
/// bundled runtime staticlib (migration plan `docs/llvm-backend-plan.md`).
fn link_llvm_program(ir: &str, output: &Path, gc_log: bool) -> Result<(), u8> {
    let Some(runtime) = find_runtime_staticlib() else {
        eprintln!(
            "error: libklassic_runtime.a not found\n  help: set KLASSIC_RT_LIB to its path, or \
             pass an output ending in .ll and compile it yourself"
        );
        return Err(1);
    };
    let Some(clang) = find_opaque_pointer_clang() else {
        eprintln!(
            "error: no clang found (tried clang-18..15, clang)\n  help: install clang >= 15, set \
             KLASSIC_CLANG, or pass an output ending in .ll to get the IR and compile it yourself"
        );
        return Err(1);
    };
    let ir_path = std::env::temp_dir().join(format!("klassic-llvm-{}.ll", next_intermediate_id()));
    if let Err(error) = fs::write(&ir_path, ir) {
        eprintln!("{}: {error}", ir_path.display());
        return Err(1);
    }
    let mut command = std::process::Command::new(&clang);
    command
        .arg("-O2")
        .arg("-o")
        .arg(output)
        .arg(&ir_path)
        .arg(&runtime);
    // Programs that touch the heap call the C garbage collector; compile and
    // link it in alongside the IR (clang builds the .c). Key on an actual call
    // site, not the (unconditional) declaration, so a scalar program is not
    // forced to find the collector source it never uses.
    if ir.contains("call ptr @klassic_gc_alloc(") {
        let Some(gc_src) = find_gc_source() else {
            eprintln!(
                "error: runtime/gc/klassic_gc.c not found\n  help: set KLASSIC_GC_SRC to its \
                 path, or pass an output ending in .ll and compile it yourself"
            );
            let _ = fs::remove_file(&ir_path);
            return Err(1);
        };
        command.arg(&gc_src);
        // --gc-log compiles the collector's statistics + at-exit report in
        // (zero cost otherwise: the timing lives behind this define).
        if gc_log {
            command.arg("-DKLASSIC_GC_LOG=1");
        }
    }
    if std::env::consts::OS == "linux" {
        command.args(["-lpthread", "-ldl", "-lm"]);
    }
    let status = command.status();
    let _ = fs::remove_file(&ir_path);
    match status {
        Ok(status) if status.success() => Ok(()),
        Ok(_) => {
            eprintln!("error: {clang} failed to compile the generated LLVM IR");
            Err(1)
        }
        Err(error) => {
            eprintln!("error: failed to run {clang}: {error}");
            Err(1)
        }
    }
}

struct ResolvedModule {
    file: PathBuf,
    module: UserModuleSource,
}
fn user_modules_for(roots: &[PathBuf], text: &str) -> Result<Vec<ResolvedModule>, u8> {
    let mut modules = Vec::new();
    let mut loading = Vec::new();
    if let Err(error) = collect_user_modules(roots, text, &mut loading, &mut modules) {
        eprintln!("{error}");
        return Err(1);
    }
    Ok(modules)
}

fn prepare_evaluator(config: EvaluatorConfig) -> Result<Evaluator, u8> {
    let mut evaluator = Evaluator::with_config(config);
    if let Err(error) = evaluator.evaluate_text(STDLIB_PRELUDE_NAME, STDLIB_PRELUDE) {
        eprintln!("{error}");
        return Err(1);
    }
    for module in klassic_runtime::STDLIB_MODULES {
        if let Err(error) = evaluator.evaluate_text(module.diagnostic_name, module.source) {
            eprintln!("{error}");
            return Err(1);
        }
    }
    Ok(evaluator)
}

const REPL_HELP: &str = ":help          show this help\n\
                        :quit | :exit  leave the REPL\n\
                        :history       print previously evaluated input\n\
                        :load <path>   evaluate <path> in the current session\n\
                        :reset         reload the stdlib prelude and modules\n";

fn start_repl(config: ExecutionConfig) {
    let mut history = Vec::<String>::new();
    let mut buffer = String::new();
    let evaluator_config = EvaluatorConfig {
        deny_trust: config.deny_trust,
        warn_trust: config.warn_trust,
    };
    let mut evaluator = match prepare_evaluator(evaluator_config) {
        Ok(evaluator) => evaluator,
        Err(_) => return,
    };

    loop {
        print!("{}", if buffer.is_empty() { "> " } else { "| " });
        let _ = io::stdout().flush();

        let mut line = String::new();
        match io::stdin().read_line(&mut line) {
            Ok(0) | Err(_) => break,
            Ok(_) => {}
        }

        let trimmed = line.trim_end_matches(['\r', '\n']);
        if buffer.is_empty() {
            if trimmed == ":exit" || trimmed == ":quit" {
                break;
            }
            if trimmed == ":help" {
                print!("{REPL_HELP}");
                continue;
            }
            if trimmed == ":history" {
                for (index, command) in history.iter().enumerate() {
                    println!("{}: {}", index + 1, command);
                }
                continue;
            }
            if trimmed == ":reset" {
                evaluator = match prepare_evaluator(evaluator_config) {
                    Ok(evaluator) => evaluator,
                    Err(_) => return,
                };
                println!("(stdlib reloaded)");
                continue;
            }
            if let Some(path) = trimmed.strip_prefix(":load ").map(str::trim)
                && !path.is_empty()
            {
                match fs::read_to_string(path) {
                    Ok(text) => {
                        let text = strip_shebang(text);
                        match evaluator.evaluate_text(path, &text) {
                            Ok(value) => println!("loaded {path} = {value}"),
                            Err(error) => println!("Error: {error}"),
                        }
                    }
                    Err(error) => println!("{path}: {error}"),
                }
                continue;
            }
        }

        buffer.push_str(trimmed);
        buffer.push('\n');

        match evaluator.evaluate_text_typed("<repl>", &buffer) {
            Ok((value, ty)) => {
                println!("{value}: {ty}");
                history.push(buffer.trim_end().to_string());
                buffer.clear();
            }
            Err(error) if error.is_incomplete() => {}
            Err(error) => {
                println!("Error: {error}");
                buffer.clear();
            }
        }
    }
}
