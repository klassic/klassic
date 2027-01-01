/// `print!` of the standard library panics when whoever reads the output has
/// stopped, as in `klassic doc src | head`. The commands go on without a
/// reader: what they write to files and their exit status still count.
macro_rules! print {
    ($($text:tt)*) => {{
        use std::io::Write as _;
        let _ = write!(std::io::stdout(), $($text)*);
    }};
}

/// Like `print!`, with the end of the line.
macro_rules! println {
    ($($text:tt)*) => {{
        use std::io::Write as _;
        let _ = writeln!(std::io::stdout(), $($text)*);
    }};
}

mod allocator;
mod build_output;
mod cache;
mod cli;
mod coverage;
mod dap;
mod debug;
mod doc;
mod in_order;
mod json;
mod lsp;
mod mcp;
mod module_batch;
mod modules;
mod packages;
mod profile;
mod project;
mod quick_fixes;
mod reference;
mod repair;
mod search;
mod setup;
mod test_report;
mod versions;
mod web;
mod workspace;

use std::fs;
use std::io::{self, Write};
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::process::ExitCode;

use cache::{Cache, Wanted};
use cli::{
    ExecutionConfig, ParsedCommand, ProgramKind, RunAction, parse_command_line,
    render_command_line_error,
};
use klassic_native::{
    GcLargePages, GenerationalBackendConfig, NativeCompilerConfig, NativeTarget, REPL_SOURCE,
    UserModuleSource, compile_program_in, compile_source_with_prelude_and_modules_for_target,
    compile_source_with_prelude_and_modules_typed,
};
use std::path::{Path, PathBuf};

#[global_allocator]
static ALLOCATOR: allocator::CompilerAllocator = allocator::CompilerAllocator;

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

/// Stack for the thread that compiles; only the pages used are committed.
const COMPILER_STACK_BYTES: usize = 256 * 1024 * 1024;

// Use the same performance counter as the Windows benchmark parent. The
// system clock can have a different resolution in the two processes.
#[cfg(windows)]
fn entry_counter() -> i64 {
    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn QueryPerformanceCounter(ticks: *mut i64) -> i32;
    }
    let mut ticks = 0;
    // SAFETY: the output points to a writable LARGE_INTEGER for this call.
    unsafe { QueryPerformanceCounter(&mut ticks) };
    ticks
}

struct Invocation {
    #[cfg(windows)]
    counter: i64,
    #[cfg(not(windows))]
    entered: std::time::SystemTime,
    start: std::time::Instant,
}

impl Invocation {
    fn report_publication(&self, started: std::time::Instant, writing: std::time::Instant) {
        let published = std::time::Instant::now();
        let elapsed_ms = |t| published.duration_since(t).as_secs_f64() * 1000.0;
        eprintln!("check and publish output: {:.3} ms", elapsed_ms(writing));
        eprintln!("build including output: {:.3} ms", elapsed_ms(started));
        eprintln!(
            "driver through publication: {:.3} ms",
            elapsed_ms(self.start)
        );
        #[cfg(windows)]
        eprintln!("driver entry (QPC ticks): {}", self.counter);
        #[cfg(not(windows))]
        if let Ok(stamp) = self.entered.duration_since(std::time::UNIX_EPOCH) {
            eprintln!("driver entry (unix ns): {}", stamp.as_nanos());
        }
    }

    fn begin() -> Self {
        Self {
            #[cfg(windows)]
            counter: entry_counter(),
            #[cfg(not(windows))]
            entered: std::time::SystemTime::now(),
            start: std::time::Instant::now(),
        }
    }
}

fn main() -> ExitCode {
    let invocation = Invocation::begin();
    let args = std::env::args().skip(1).collect::<Vec<_>>();
    let command = match parse_command_line(&args) {
        Ok(command) => command,
        Err(error) => {
            eprint!("{}", render_command_line_error(&error));
            return ExitCode::from(1);
        }
    };

    if command.config.build_options.session {
        return build_session(command);
    }
    compile_command(command, invocation)
}

// A pipe owned by the editor, with no listening port. Each request starts a
// new compiler thread (including fresh thread-local type environments) and
// resolves the project and its dependencies again. Never accept a command
// line or an entry path from the wire.
fn build_session(command: ParsedCommand) -> ExitCode {
    let mut output = io::stdout();
    for line in io::stdin().lines() {
        let Ok(line) = line else {
            return ExitCode::FAILURE;
        };
        let response = match line.as_str() {
            "build" => {
                if compile_command(command.clone(), Invocation::begin()) == ExitCode::SUCCESS {
                    "ok"
                } else {
                    "error"
                }
            }
            "quit" => break,
            _ => "invalid",
        };
        if writeln!(output, "{response}")
            .and_then(|()| output.flush())
            .is_err()
        {
            return ExitCode::FAILURE;
        }
    }
    ExitCode::SUCCESS
}

fn compile_command(command: ParsedCommand, invocation: Invocation) -> ExitCode {
    // The compiler recurses over the syntax tree, and the main thread's stack
    // is only 1 MiB on Windows, so compile on a thread of a known size.
    let compiler = std::thread::Builder::new()
        .name("klassic".to_string())
        .stack_size(COMPILER_STACK_BYTES)
        .spawn(move || run(command, invocation));
    match compiler.map(|thread| thread.join()) {
        Ok(Ok(Ok(()))) => ExitCode::SUCCESS,
        Ok(Ok(Err(code))) => ExitCode::from(code),
        // The panic message is already on stderr; 101 is Rust's own status.
        Ok(Err(_)) => ExitCode::from(101),
        Err(error) => {
            eprintln!("klassic: failed to start the compiler thread: {error}");
            ExitCode::from(1)
        }
    }
}

fn run(command: ParsedCommand, invocation: Invocation) -> Result<(), u8> {
    // Every action but `targets` / `--version` compiles natively; the GC
    // options below apply to all of them.
    let build = command.action.compiles_natively();
    let direct_target = if command.config.explicit_target {
        Some(command.config.native_target)
    } else {
        NativeTarget::host()
    };
    let direct_generational_build = build && command.config.gc_generational;
    // A direct generational build takes every heap bound: --gc-hard-max
    // sizes the heap, --gc-soft-max lowers the mark triggers, and
    // --gc-uncommit-delay-ms / --gc-min-heap release idle pages (the
    // backend validates the combination). On Linux with ordinary pages, a
    // zero delay without a min heap also discards retired payload as soon
    // as reclamation reaches it.
    let direct_heap_options = if direct_generational_build {
        command.config.gc_heap_options.unwrap_or_default()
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
    if command.config.gc_epoch_stress && (!build || !command.config.gc_generational) {
        eprintln!("error: --gc-epoch-stress requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_pause_samples && (!build || !command.config.gc_generational) {
        eprintln!("error: --gc-pause-samples requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_pre_touch && (!build || !command.config.gc_generational) {
        eprintln!("error: --gc-pre-touch requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_large_pages != GcLargePages::Off
        && (!build
            || !command.config.gc_generational
            || direct_target != Some(NativeTarget::LinuxX86_64))
    {
        eprintln!("error: GC large pages require a direct Linux x86-64 generational build");
        return Err(1);
    }
    if command.config.gc_workers.is_some() && !direct_generational_build {
        eprintln!("error: --gc-workers requires a direct --gc=generational build");
        return Err(1);
    }
    if command.config.gc_heap_options.is_some() && !direct_generational_build {
        eprintln!("error: GC heap bounds and delayed uncommit require a generational build");
        return Err(1);
    }
    let keep_variables = matches!(
        command.action,
        RunAction::DebugFile { .. } | RunAction::ServeDebugger(_)
    );
    let native_config = |target: NativeTarget| NativeCompilerConfig {
        target,
        wasm: command.config.build_options.wasm,
        problems_only: false,
        deny_trust: command.config.deny_trust,
        deny_warnings: command.config.deny_warnings,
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
        gc_workers: command.config.gc_workers,
        gc_live_limit: command.config.gc_live_limit,
        gc_young_rate_limit: command.config.gc_young_rate_limit,
        gc_allocation_rate_limit: command.config.gc_allocation_rate_limit,
        gc_min_heap: direct_heap_options.min_heap,
        gc_uncommit_delay_ns: direct_heap_options.uncommit_delay_ns,
        gc_large_pages: command.config.gc_large_pages,
        gc_poison: command.config.gc_poison,
        gc_generational: command.config.gc_generational,
        print_final_value: false,
        keep_variables,
    };
    let mut build_inputs = build_output::Inputs::default();
    let action = match command.action {
        RunAction::BuildProject { output, kind } => {
            let program = main_program()?;
            build_inputs.paths = program.project_files;
            let kind = if kind.windowed {
                kind
            } else {
                ProgramKind {
                    version_info: kind.version_info,
                    ..program.kind
                }
            };
            let output = match output {
                Some(output) => output,
                None => {
                    let mut output = program.executable;
                    if let Some(directory) = output.parent()
                        && let Err(error) = fs::create_dir_all(directory)
                    {
                        eprintln!("{}: {error}", directory.display());
                        return Err(1);
                    }
                    if command.config.build_options.wasm.is_some() {
                        output.set_extension("wasm");
                    } else if direct_target == Some(NativeTarget::WindowsX86_64) {
                        output.as_mut_os_string().push(".exe");
                    }
                    output
                }
            };
            RunAction::BuildFile {
                input: program.source,
                output,
                kind,
            }
        }
        RunAction::RunProject => RunAction::EvaluateFile(main_program()?.source),
        action => action,
    };
    match action {
        RunAction::BuildModules(paths) => {
            let target = direct_target
                .ok_or_else(|| report("no native backend for this host, pass --target".into()))?;
            module_batch::build(
                paths,
                &command.config.module_dirs,
                command.config.build_options,
                native_config(target),
                invocation,
            )
        }
        RunAction::BuildProject { .. } | RunAction::RunProject => {
            unreachable!("the program of the project has been looked up")
        }
        RunAction::BuildFile {
            input,
            output,
            kind,
        } => {
            let started = std::time::Instant::now();
            // The default target is the detected host (macOS arm64 ->
            // the direct Mach-O backend, Linux x86_64 -> direct ELF);
            // an explicit --target selects a cross build.
            let Some(target) = direct_target else {
                eprintln!(
                    "error: no native backend for this host\n  \
                     help: pass --target to cross-build (see `klassic targets`)"
                );
                return Err(1);
            };
            let options = command.config.build_options;
            if kind.version_info.is_some()
                && (target != NativeTarget::WindowsX86_64 || options.wasm.is_some())
            {
                return Err(report(
                    "--version-info requires a Windows executable".into(),
                ));
            }
            let config = native_config(target);
            let bundled = options.emit_module
                && input.components().count() == 1
                && input
                    .to_str()
                    .is_some_and(|name| name.starts_with("std.") && !name.ends_with(".kl"))
                && !input.exists();
            let text = if bundled {
                klassic_native::standard_module(input.to_str().unwrap(), config)
                    .map_err(|message| report(format!("{}: {message}", input.display())))?
            } else {
                read_program(&input)?
            };
            let name = input.display().to_string();
            let find =
                |jobs| modules::find_for_build(&input, &text, jobs, &command.config.module_dirs);
            // Read the last native link in parallel with source discovery.
            // Always resolve all imports, then validate the complete input
            // key. A stale hint cannot select a different entry.
            let workers = options
                .jobs
                .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, usize::from));
            let (found, previous) = if workers > 1
                && !options.emit_module
                && config.wasm.is_none()
                && text.contains("import")
                && let Some(cache) = build_cache(options, config)
            {
                std::thread::scope(|scope| {
                    let earlier = std::thread::Builder::new()
                        .spawn_scoped(scope, || cache.previous(&name, config, true));
                    match earlier {
                        Ok(reader) => (
                            find(Some((workers - 1).min(options.jobs.unwrap_or(8)))),
                            reader.join().unwrap(),
                        ),
                        Err(_) => (find(options.jobs), None),
                    }
                })
            } else {
                (find(options.jobs), None)
            };
            let found = found.map_err(|error| {
                eprintln!("{error}");
                1
            })?;
            let mut libraries = std::collections::BTreeMap::new();
            let user_modules: Vec<_> = found
                .into_iter()
                .filter_map(|found| {
                    #[cfg(windows)]
                    if let Some(id) = found.id {
                        build_inputs.modules.insert(found.file.clone(), id);
                    }
                    if let Some(unit) = found.library {
                        libraries.insert(found.module.path.clone(), unit);
                    }
                    build_inputs.paths.push(found.file);
                    (!found.module.path.starts_with("std.")).then_some(found.module)
                })
                .collect();
            if options.timings {
                eprintln!(
                    "module discovery ({}): {:.3} ms",
                    user_modules.len(),
                    started.elapsed().as_secs_f64() * 1000.0
                );
            }
            let compiling = std::time::Instant::now();
            for (path, unit) in &libraries {
                if !unit.compatible(config) {
                    return Err(report(format!(
                        "module {path} was built for a different target or compiler configuration"
                    )));
                }
            }
            let wanted = if options.emit_module {
                Wanted::Module
            } else {
                Wanted::Executable
            };
            let mut compiled = compile_with_libraries(
                options,
                wanted,
                &name,
                &text,
                config,
                Resolved {
                    user_modules: &user_modules,
                    libraries: &libraries,
                    previous,
                },
            );
            let pending = compiled.relinked.take();
            let bytes = compiled.report()?;
            if options.timings {
                eprintln!(
                    "compile, link and cache: {:.3} ms",
                    compiling.elapsed().as_secs_f64() * 1000.0
                );
            }
            let writing = std::time::Instant::now();
            if !bundled && input != Path::new("-") {
                build_inputs.paths.push(input);
            }
            build_inputs
                .paths
                .extend(packages::source_project_files(&build_inputs.paths).map_err(report)?);
            build_inputs.paths.extend(
                klassic_native::embedded_paths(&name, &text, &user_modules).map_err(report)?,
            );
            if options.emit_module {
                build_output::library(output, &bytes, build_inputs, options.jobs)?;
            } else if let Some(wasm) = command.config.build_options.wasm {
                if kind.windowed {
                    return Err(report(
                        "native window options cannot be used for Wasm".into(),
                    ));
                }
                build_output::wasm(output, wasm, bytes, build_inputs, options.jobs)?;
            } else {
                build_output::write(
                    output,
                    kind,
                    target,
                    bytes,
                    build_inputs,
                    options.jobs,
                    pending,
                )?;
            }
            if options.timings {
                invocation.report_publication(started, writing);
            }
            Ok(())
        }
        RunAction::EvaluateExpression(expression) => {
            let target = run_target(&command.config)?;
            let config = NativeCompilerConfig {
                print_final_value: true,
                ..native_config(target)
            };
            let bytes = compile_and_report("<expression>", &expression, &[], config)?;
            run_in_place(&bytes, &command.script_args)
        }
        RunAction::EvaluateFile(path) => {
            let target = run_target(&command.config)?;
            let text = read_program(&path)?;
            let user_modules = user_modules_for(&path, &text)?;
            let bytes = compile_or_find(
                cli::BuildOptions::default(),
                Wanted::Executable,
                &path.display().to_string(),
                &text,
                &user_modules,
                native_config(target),
            )
            .report()?;
            run_in_place(&bytes, &command.script_args)
        }
        RunAction::DebugFile { path, debugger } => {
            let target = run_target(&command.config)?;
            let debugger = debug::choose(debugger)?;
            let directory = std::env::temp_dir().join(unique_name("klassic-debug"));
            let program =
                build_program(&path, &directory, native_config(target)).map_err(|error| {
                    eprintln!("{error}");
                    1
                })?;
            debug::debug(debugger, &program, &command.script_args)
        }
        RunAction::ServeDebugger(debugger) => {
            dap::serve(debugger, native_config(run_target(&command.config)?))
        }
        RunAction::ProfileFile { path, stacks } => {
            let config = native_config(run_target(&command.config)?);
            if !config.gc_generational {
                eprintln!("error: `klassic profile` needs --gc=generational");
                return Err(1);
            }
            let text = read_program(&path)?;
            profile::profile(&path, &text, &stacks, &command.script_args, config)
        }
        RunAction::ReportProfile { directory, stacks } => profile::report(&directory, &stacks),
        RunAction::ShowDebuggerScript => {
            println!("{}", debug::script()?.display());
            Ok(())
        }
        RunAction::CheckFiles { paths, json, fix } => {
            let Some(target) = direct_target else {
                eprintln!("error: no native backend for this host\n  help: pass --target");
                return Err(1);
            };
            if fix {
                repair::repair(&paths, json, native_config(target))?;
            }
            if json {
                repair::report(&paths, native_config(target))
            } else {
                project::check(&paths, native_config(target))
            }
        }
        RunAction::Rename {
            path,
            line,
            old,
            new,
        } => {
            let config = native_config(direct_target.unwrap_or_default());
            repair::rename(&path, line, &old, &new, config).map_err(report)
        }
        RunAction::TestFiles { paths, options } => {
            let config = native_config(run_target(&command.config)?);
            let args = &command.script_args;
            project::test(&paths, &options, config, args)
        }
        RunAction::FormatFiles { paths, check } => project::format(&paths, check),
        RunAction::MigrateExports(paths) => project::migrate_exports(&paths),
        RunAction::DescribeModules { paths, form } => doc::doc(&paths, &form),
        RunAction::ListModules => {
            print!("{}", reference::modules());
            Ok(())
        }
        RunAction::SearchModules { words, paths } => {
            print!("{}", search::search(&words, &paths)?);
            Ok(())
        }
        RunAction::ShowGuide => {
            print!("{}", reference::GUIDE);
            Ok(())
        }
        RunAction::ServeAssistant => mcp::serve(),
        RunAction::NewProject { directory, library } => {
            packages::new(&directory, library).map_err(report)
        }
        RunAction::FetchPackages(mode) => packages::fetch(Path::new("."), &mode).map_err(report),
        RunAction::AddPackage {
            name,
            origin,
            modules,
        } => packages::add(Path::new("."), &name, &origin, modules.as_deref()).map_err(report),
        RunAction::RemovePackage(name) => packages::remove(Path::new("."), &name).map_err(report),
        RunAction::Upgrade(version) => setup::upgrade(version.as_deref()).map_err(report),
        RunAction::InstallExtension(editor) => {
            setup::install_extension(editor.as_deref()).map_err(report)
        }
        RunAction::ServeEditor => lsp::serve(native_config(direct_target.unwrap_or_default())),
        RunAction::StartRepl => {
            let target = run_target(&command.config)?;
            start_repl(native_config(target), &command.script_args);
            Ok(())
        }
        RunAction::ServeWeb(path) => {
            let path = match path {
                Some(path) => path,
                None if Path::new("klassic.toml").is_file() => main_program()?.source,
                None => "main.kl".into(),
            };
            let text = read_program(&path)?;
            let modules = user_modules_for(&path, &text)?;
            let mut config = native_config(NativeTarget::default());
            config.wasm = Some(klassic_native::WasmTarget::Web);
            let bytes = compile_or_find(
                Default::default(),
                Wanted::Executable,
                &path.display().to_string(),
                &text,
                &modules,
                config,
            )
            .report()?;
            web::serve(bytes).map_err(|e| report(format!("serve: {e}")))
        }
        RunAction::Clean => {
            if let Some(cache) = Cache::open() {
                cache
                    .clean()
                    .map_err(|e| report(format!("cannot clean cache: {e}")))?;
            }
            Ok(())
        }
        RunAction::ListTargets => {
            println!("{}", NativeTarget::target_matrix());
            println!("wasm32-unknown-unknown\nwasm32-wasip1\nweb");
            Ok(())
        }
        RunAction::ShowVersion => {
            println!("klassic {}", env!("CARGO_PKG_VERSION"));
            Ok(())
        }
    }
}

/// Build the program at `path` in `directory`, which is made for it. The
/// executable has the name of the file, which a debugger shows.
fn build_program(
    path: &Path,
    directory: &Path,
    config: NativeCompilerConfig,
) -> Result<PathBuf, String> {
    let text = fs::read_to_string(path).map_err(|error| format!("{}: {error}", path.display()))?;
    let text = strip_shebang(text);
    let modules = find_user_modules(path, &text)?;
    let name = path.display().to_string();
    let bytes = compile_source_with_prelude_and_modules_for_target(
        &name,
        STDLIB_PRELUDE,
        &text,
        &modules,
        config,
    )
    .map_err(|error| error.to_string())?;
    let mut program = directory.join(path.file_stem().unwrap_or("program".as_ref()));
    program
        .as_mut_os_string()
        .push(std::env::consts::EXE_SUFFIX);
    fs::create_dir_all(directory).map_err(|error| format!("{}: {error}", directory.display()))?;
    write_executable_output(&program, &bytes)
        .map_err(|_| format!("{} cannot be written", program.display()))?;
    Ok(program)
}

fn report(error: String) -> u8 {
    eprintln!("error: {error}");
    1
}

fn main_program() -> Result<packages::MainProgram, u8> {
    packages::main_program(Path::new(".")).map_err(report)
}

fn user_modules_for(path: &Path, text: &str) -> Result<Vec<UserModuleSource>, u8> {
    find_user_modules(path, text).map_err(|error| {
        eprintln!("{error}");
        1
    })
}

fn find_user_modules(path: &Path, text: &str) -> Result<Vec<UserModuleSource>, String> {
    let found = modules::find_modules(path, text)?;
    Ok(found.into_iter().map(|found| found.module).collect())
}

fn read_program(path: &Path) -> Result<String, u8> {
    load_program(path).map_err(|error| {
        eprintln!("{error}");
        1
    })
}

/// The program at `path`, or on standard input if that is `-`.
fn load_program(path: &Path) -> Result<String, String> {
    let text = if path == Path::new("-") {
        io::read_to_string(io::stdin())
    } else {
        fs::read_to_string(path)
    };
    match text {
        Ok(text) => Ok(strip_shebang(text)),
        Err(error) => Err(format!("{}: {error}", path.display())),
    }
}

/// `klassic file.kl`, `-e` and the REPL build for the host and run the
/// result right away, so they need a native backend for this machine.
fn run_target(config: &ExecutionConfig) -> Result<NativeTarget, u8> {
    let Some(host) = NativeTarget::host() else {
        eprintln!(
            "error: no native backend for this host, so programs cannot run here\n  \
             help: use `klassic --target <target> build` to cross-build (see `klassic targets`)"
        );
        return Err(1);
    };
    if config.explicit_target && config.native_target != host {
        eprintln!(
            "error: --target only applies to `build`; a program that runs here is built for this host"
        );
        return Err(1);
    }
    Ok(host)
}

fn compile_and_report(
    name: &str,
    text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Result<Vec<u8>, u8> {
    compile_source_with_prelude_and_modules_for_target(
        name,
        STDLIB_PRELUDE,
        text,
        user_modules,
        config,
    )
    .map_err(|error| {
        eprintln!("{error}");
        1
    })
}

/// What building a program led to, with nothing said about it yet.
struct Compiled {
    // Only native build requests can reuse a linked layout. Publish their
    // new cache entry alongside the executable, before reporting completion.
    relinked: Option<(&'static Cache, cache::Relinked)>,
    executable: Result<Vec<u8>, String>,
    warnings: String,
}

impl Compiled {
    fn failed(error: String) -> Self {
        Self {
            relinked: None,
            executable: Err(error),
            warnings: String::new(),
        }
    }

    /// The executable, with the warnings or the errors on standard error.
    fn report(self) -> Result<Vec<u8>, u8> {
        eprint!("{}", self.warnings);
        self.executable.map_err(|error| {
            eprintln!("{error}");
            1
        })
    }
}

/// Compile a program, unless an earlier run has built the very same one.
fn compile_or_find(
    options: cli::BuildOptions,
    wanted: Wanted,
    name: &str,
    text: &str,
    user_modules: &[UserModuleSource],
    config: NativeCompilerConfig,
) -> Compiled {
    compile_with_libraries(
        options,
        wanted,
        name,
        text,
        config,
        Resolved {
            user_modules,
            libraries: &Default::default(),
            previous: None,
        },
    )
}

struct Resolved<'a> {
    user_modules: &'a [UserModuleSource],
    libraries: &'a std::collections::BTreeMap<String, klassic_native::CompiledModule>,
    previous: Option<cache::Previous>,
}

fn build_cache(options: cli::BuildOptions, config: NativeCompilerConfig) -> Option<&'static Cache> {
    static CACHE: std::sync::OnceLock<Option<Cache>> = std::sync::OnceLock::new();
    if options.no_cache || config.warn_trust {
        return None;
    }
    CACHE.get_or_init(Cache::open).as_ref()
}

fn compile_with_libraries(
    options: cli::BuildOptions,
    wanted: Wanted,
    name: &str,
    text: &str,
    config: NativeCompilerConfig,
    resolved: Resolved<'_>,
) -> Compiled {
    let Resolved {
        user_modules,
        libraries,
        mut previous,
    } = resolved;
    let cache = build_cache(options, config);
    let key = cache.and_then(|cache| {
        let mut key = cache.key(wanted, name, text, user_modules, &config);
        for module in libraries.values() {
            let bytes = module.original_bytes()?;
            key.extend((bytes.len() as u64).to_le_bytes());
            key.extend_from_slice(bytes);
        }
        Some(key)
    });
    let can_relink = options.build
        && libraries.is_empty()
        && wanted == Wanted::Executable
        && config.wasm.is_none()
        && !user_modules.is_empty();
    if let (Some(cache), Some(key)) = (cache, &key)
        && let Some(built) = previous
            .as_mut()
            .and_then(|p| p.take_if_matching(key))
            .or_else(|| cache.find(key))
            .or_else(|| {
                if can_relink {
                    cache.restore_relinked(key, config, previous.as_mut())
                } else {
                    None
                }
            })
    {
        if options.explain {
            let hit = if wanted == Wanted::Module {
                "compiled module"
            } else {
                "whole-program"
            };
            klassic_syntax::build_log!("reuse {name}: {hit} cache hit");
        }
        return Compiled {
            relinked: None,
            executable: Ok(built.executable),
            warnings: built.warnings,
        };
    }
    if options.explain {
        let reason = if options.no_cache {
            "--no-cache"
        } else if config.warn_trust {
            "trust diagnostics"
        } else if cache.is_none() {
            "cache unavailable"
        } else if wanted == Wanted::Module {
            "compiled module cache miss"
        } else {
            "whole-program cache miss"
        };
        klassic_syntax::build_log!("rebuild {name}: {reason}");
    }
    let config = NativeCompilerConfig {
        problems_only: wanted == Wanted::Problems,
        ..config
    };
    if can_relink
        && let (Some(cache), Some(input)) = (cache, &key)
        && let Some(previous) = previous.or_else(|| cache.previous(name, config, false))
        && let Some((built, record)) = cache.relink(
            previous,
            input,
            user_modules,
            config,
            options.jobs,
            options.explain,
        )
    {
        // A second build of the edited source must not compile the same
        // replacement body again. Keep the original layout for other edits.
        return Compiled {
            relinked: Some((cache, record)),
            executable: Ok(built.executable),
            warnings: built.warnings,
        };
    }
    let units = cache
        .filter(|_| options.build)
        .map(|cache| cache::Units::open(cache, name, config));
    let cache_store = units
        .as_ref()
        .map(|c| c as &dyn klassic_native::ModuleStore);
    let mut modules = Vec::new();
    let mut entry = None;
    let output = if wanted == Wanted::Module {
        let file = Path::new(name);
        let unit = match klassic_native::CompiledModule::prepare(text, file, config) {
            Ok(unit) => unit,
            Err(e) => return Compiled::failed(e),
        };
        let path = unit.path();
        if libraries.contains_key(path) || user_modules.iter().any(|m| m.path == path) {
            return Compiled::failed(format!("import cycle detected through module `{path}`"));
        }
        if !path.starts_with("std.") {
            modules.extend_from_slice(user_modules);
            modules.push(UserModuleSource {
                path: path.into(),
                source: text.into(),
                directory: file.parent().unwrap_or(Path::new(".")).to_path_buf(),
            });
        }
        entry = Some(format!("import {path}\n()"));
        Some(unit)
    } else {
        None
    };
    let overlay = if libraries.is_empty() && output.is_none() {
        None
    } else {
        match klassic_native::LibraryStore::new(cache_store, libraries, output) {
            Ok(overlay) => Some(overlay),
            Err(error) => return Compiled::failed(error),
        }
    };
    let session = klassic_native::BuildSession {
        publication: overlay.as_ref().and_then(|o| o.publication()),
        wasm: config.wasm,
        store: overlay
            .as_ref()
            .map(|s| s as &dyn klassic_native::ModuleStore)
            .or(cache_store),
        jobs: options.jobs,
        explain: options.explain,
        timings: options.timings,
        objects_only: wanted == Wanted::Module,
    };
    let (result, warnings) = compile_program_in(
        if entry.is_some() {
            "<expression>"
        } else {
            name
        },
        STDLIB_PRELUDE,
        entry.as_deref().unwrap_or(text),
        if modules.is_empty() {
            user_modules
        } else {
            &modules
        },
        config,
        session,
    );
    let warnings: String = warnings
        .iter()
        .map(|warning| format!("{warning}\n"))
        .collect();
    let executable = match (result, wanted) {
        (Ok(bytes), Wanted::Executable) => Ok(bytes),
        (Ok(_), Wanted::Module) => overlay.expect("module output").finish(),
        (Ok(_), Wanted::Problems) => Ok(Vec::new()),
        (Err(error), _) => Err(error.to_string()),
    };
    if let (Some(cache), Some(key), Ok(bytes)) = (cache, &key, &executable) {
        if let Some(units) = units {
            units.publish(key, &warnings);
        }
        cache.keep(key, bytes, &warnings);
    }
    Compiled {
        relinked: None,
        executable,
        warnings,
    }
}

/// Distinguishes temporary executables written by this process.
static RUN_SEQUENCE: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// A name for a temporary file.
fn unique_name(prefix: &str) -> String {
    let stamp = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|duration| duration.as_nanos())
        .unwrap_or_default();
    let sequence = RUN_SEQUENCE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    format!("{prefix}-{}-{stamp}-{sequence}", std::process::id())
}

/// Removes the temporary executable however the run ends.
struct TemporaryExecutable(std::path::PathBuf);

impl Drop for TemporaryExecutable {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.0);
    }
}

impl TemporaryExecutable {
    fn write(bytes: &[u8]) -> Result<Self, u8> {
        let name = unique_name("klassic-run") + std::env::consts::EXE_SUFFIX;
        let path = std::env::temp_dir().join(name);
        write_executable_output(&path, bytes)?;
        Ok(Self(path))
    }
}

/// Write `bytes` to a temporary executable, run it with `args` and give back
/// what it wrote to stdout.
fn run_executable(bytes: &[u8], args: &[String]) -> Result<std::process::Output, u8> {
    let executable = TemporaryExecutable::write(bytes)?;
    std::process::Command::new(&executable.0)
        .args(args)
        .stdin(std::process::Stdio::inherit())
        .stderr(std::process::Stdio::inherit())
        .output()
        .map_err(cannot_run)
}

fn cannot_run(error: std::io::Error) -> u8 {
    eprintln!("error: failed to run the compiled program: {error}");
    1
}

/// Go on as the program: whoever stops `klassic server.kl` by a signal has to
/// reach the server, and a process that waited for it could not pass on each.
#[cfg(unix)]
fn run_in_place(bytes: &[u8], args: &[String]) -> Result<(), u8> {
    use std::os::unix::process::CommandExt;
    let executable = TemporaryExecutable::write(bytes)?;
    let _until_replaced = remove_once_replaced(&executable.0).map_err(cannot_run)?;
    let error = std::process::Command::new(&executable.0).args(args).exec();
    Err(cannot_run(error))
}

/// Have the file `path` removed when this process has become another program.
/// That closes the end of the pipe that this returns, for which a shell waits.
/// The shell is no child of the program, which might wait for its children.
#[cfg(unix)]
fn remove_once_replaced(path: &Path) -> std::io::Result<std::io::PipeWriter> {
    // The system may look at the file of a program for a moment after its start.
    const PAUSE: &str = if cfg!(target_os = "macos") { "5" } else { "0" };
    const REMOVE: &str = "exec 3<&0; \
                          (read -r _ <&3; sleep \"$2\"; rm -f \"$1\") >/dev/null 2>&1 &";
    let (reader, writer) = std::io::pipe()?;
    std::process::Command::new("/bin/sh")
        .args(["-c", REMOVE, "klassic-run"])
        .arg(path)
        .arg(PAUSE)
        .stdin(reader)
        .status()?;
    Ok(writer)
}

#[cfg(not(unix))]
fn run_in_place(bytes: &[u8], args: &[String]) -> Result<(), u8> {
    let executable = TemporaryExecutable::write(bytes)?;
    let status = std::process::Command::new(&executable.0)
        .args(args)
        .status()
        .map_err(cannot_run)?;
    if status.success() {
        return Ok(());
    }
    let code = status.code().unwrap_or(1);
    Err(u8::try_from(code & 0xff).unwrap_or(1).max(1))
}

const REPL_HELP: &str = ":help          show this help\n\
                        :quit | :exit  leave the REPL\n\
                        :history       print previously evaluated input\n\
                        :load <path>   add the definitions in <path> to the session\n\
                        :reset         forget every definition in the session\n";

/// Printed between the replayed session and the new entry, so the REPL
/// shows only what the new entry prints.
const REPL_MARKER: &str = "<<klassic-repl-output>>";

/// The REPL compiles each entry natively together with the definitions
/// accepted so far, runs it, and prints the entry's value and type.
struct ReplSession {
    config: NativeCompilerConfig,
    args: Vec<String>,
    /// Accepted entries whose last top-level item declares something;
    /// they are replayed (silently) in front of every new entry.
    definitions: Vec<String>,
}

impl ReplSession {
    fn program_with(&self, entry: &str) -> String {
        let mut program = String::new();
        for definition in &self.definitions {
            program.push_str(definition);
            program.push('\n');
        }
        program.push_str(&format!("println(\"{REPL_MARKER}\")\n"));
        program.push_str(entry);
        program
    }

    /// Evaluate `entry`; on success print what it printed plus
    /// `value: Type` and remember it if it declares something.
    fn evaluate(&mut self, entry: &str) -> Result<(), String> {
        let program = self.program_with(entry);
        let config = NativeCompilerConfig {
            print_final_value: true,
            ..self.config
        };
        let (bytes, ty) = compile_source_with_prelude_and_modules_typed(
            REPL_SOURCE,
            STDLIB_PRELUDE,
            &program,
            &[],
            config,
        )
        .map_err(|error| error.to_string())?;
        let output = run_executable(&bytes, &self.args).map_err(|_| String::new())?;
        let stdout = String::from_utf8_lossy(&output.stdout);
        let shown = stdout
            .split_once(&format!("{REPL_MARKER}\n"))
            .map_or(stdout.as_ref(), |(_, after)| after);
        // The value line is the last line the program printed.
        let shown = shown.strip_suffix('\n').unwrap_or(shown);
        let (printed, value) = shown.rsplit_once('\n').unwrap_or(("", shown));
        if !printed.is_empty() {
            println!("{printed}");
        }
        if !output.status.success() {
            return Err(format!("program exited with {}", output.status));
        }
        println!("{value}: {ty}");
        if ty == "Unit" && value == "()" {
            self.definitions.push(entry.to_owned());
        }
        Ok(())
    }

    /// Check that `text` compiles as a definition block before keeping it.
    fn load(&mut self, text: &str) -> Result<(), String> {
        let program = self.program_with(text);
        compile_source_with_prelude_and_modules_for_target(
            REPL_SOURCE,
            STDLIB_PRELUDE,
            &program,
            &[],
            self.config,
        )
        .map_err(|error| error.to_string())?;
        self.definitions.push(text.to_owned());
        Ok(())
    }
}

/// Whether the buffered input could still be completed by more lines:
/// unbalanced brackets or an unterminated string.
fn input_is_incomplete(buffer: &str) -> bool {
    let mut depth = 0i64;
    let mut in_string = false;
    let mut escaped = false;
    for ch in buffer.chars() {
        if in_string {
            match (escaped, ch) {
                (true, _) => escaped = false,
                (false, '\\') => escaped = true,
                (false, '"') => in_string = false,
                _ => {}
            }
            continue;
        }
        match ch {
            '"' => in_string = true,
            '(' | '[' | '{' => depth += 1,
            ')' | ']' | '}' => depth -= 1,
            _ => {}
        }
    }
    in_string || depth > 0
}

fn start_repl(config: NativeCompilerConfig, args: &[String]) {
    let mut history = Vec::<String>::new();
    let mut buffer = String::new();
    let mut session = ReplSession {
        config,
        args: args.to_vec(),
        definitions: Vec::new(),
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
                session.definitions.clear();
                println!("(session reset)");
                continue;
            }
            if let Some(path) = trimmed.strip_prefix(":load ").map(str::trim)
                && !path.is_empty()
            {
                match fs::read_to_string(path) {
                    Ok(text) => match session.load(&strip_shebang(text)) {
                        Ok(()) => println!("loaded {path}"),
                        Err(error) => println!("Error: {error}"),
                    },
                    Err(error) => println!("{path}: {error}"),
                }
                continue;
            }
        }

        buffer.push_str(trimmed);
        buffer.push('\n');
        if input_is_incomplete(&buffer) {
            continue;
        }

        let entry = buffer.trim_end().to_string();
        buffer.clear();
        if entry.is_empty() {
            continue;
        }
        match session.evaluate(&entry) {
            Ok(()) => history.push(entry),
            Err(error) if error.is_empty() => {}
            Err(error) => println!("Error: {error}"),
        }
    }
}

/// Limit concurrent disk operations, keeping the caller's ordering even
/// when an individual worker cannot be started.
fn ordered_map<T: Sync, U: Send>(
    items: &[T],
    jobs: Option<usize>,
    apply: impl Fn(&T) -> U + Sync,
) -> Vec<U> {
    ordered_work(items, jobs, 8, None, apply)
}

// The batch compiler uses the same bounded queue with compiler-sized
// stacks and enough work in a single unit to occupy one worker.
fn ordered_work<T: Sync, U: Send>(
    items: &[T],
    jobs: Option<usize>,
    minimum: usize,
    stack: Option<usize>,
    apply: impl Fn(&T) -> U + Sync,
) -> Vec<U> {
    let workers = jobs
        .unwrap_or_else(|| {
            std::thread::available_parallelism()
                .map_or(1, usize::from)
                .min(8)
        })
        .clamp(1, 64)
        .min(items.len().div_ceil(minimum));
    if workers <= 1 {
        return items.iter().map(apply).collect();
    }
    let run = |batch: &[T]| batch.iter().map(&apply).collect::<Vec<_>>();
    std::thread::scope(|scope| {
        let mut batches = items.chunks(items.len().div_ceil(workers));
        let first = batches.next().unwrap();
        let others: Vec<_> = batches
            .map(|batch| {
                let run = &run;
                let mut thread = std::thread::Builder::new();
                if let Some(size) = stack {
                    thread = thread.stack_size(size);
                }
                (batch, thread.spawn_scoped(scope, move || run(batch)))
            })
            .collect();
        let mut result = run(first);
        for (batch, worker) in others {
            result.extend(match worker {
                Ok(t) => t.join().unwrap(),
                Err(_) => run(batch),
            });
        }
        result
    })
}
