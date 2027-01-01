use std::path::PathBuf;

use crate::debug::Debugger;
use crate::doc::Form;
use crate::profile::Stacks;
use klassic_native::{
    GcLargePages, GenerationalBackendConfig, NativeTarget, PlannedTarget, TargetRecognition,
};

use crate::packages::{FetchMode, NewOrigin};

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct BuildOptions {
    pub emit_module: bool,
    pub jobs: Option<usize>,
    pub build: bool,
    pub wasm: Option<klassic_native::WasmTarget>,
    pub no_cache: bool,
    pub timings: bool,
    pub session: bool,
    pub explain: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExecutionConfig {
    pub build_options: BuildOptions,
    pub module_dirs: Vec<PathBuf>,
    pub deny_trust: bool,
    pub deny_warnings: bool,
    pub warn_trust: bool,
    pub native_target: NativeTarget,
    /// True when `--target` was given on the command line. On a host
    /// with no native backend a target-less `build` is an error rather
    /// than a silent cross-build for the default Linux target.
    pub explicit_target: bool,
    /// `--gc-log`: emitted programs print GC statistics to stderr at
    /// exit.
    pub gc_log: bool,
    pub gc_log_json: bool,
    pub gc_verify: bool,
    pub gc_pause_samples: bool,
    /// `--gc-stress`: emitted `gc_alloc` collects before every
    /// allocation (deterministic detector for pointers left unrooted
    /// across an allocation).
    pub gc_stress: bool,
    /// Touch the direct generational heap before the program starts.
    pub gc_pre_touch: bool,
    /// `--gc-epoch-stress`: start direct generational GC epochs near their wrap.
    pub gc_epoch_stress: bool,
    pub gc_large_pages: GcLargePages,
    /// `--gc-poison`: heap-stored pointers are colored BAD, so any
    /// unbarriered dereference faults on a non-canonical address and the
    /// load-barrier slow path runs on every load.
    pub gc_poison: bool,
    /// Whether the selected build uses the generational collector.
    pub gc_generational: bool,
    /// Whether the user requires the generational collector.
    pub gc_generational_explicit: bool,
    pub gc_workers: Option<u8>,
    pub gc_live_limit: u64,
    pub gc_young_rate_limit: u64,
    pub gc_allocation_rate_limit: u64,
    pub gc_heap_options: Option<GenerationalBackendConfig>,
}

impl ExecutionConfig {
    pub const fn new(deny_trust: bool, warn_trust: bool, native_target: NativeTarget) -> Self {
        Self {
            module_dirs: Vec::new(),
            build_options: BuildOptions {
                emit_module: false,
                jobs: None,
                build: false,
                wasm: None,
                timings: false,
                session: false,
                explain: false,
                no_cache: false,
            },
            deny_trust,
            deny_warnings: false,
            warn_trust,
            native_target,
            explicit_target: false,
            gc_log: false,
            gc_log_json: false,
            gc_verify: false,
            gc_pause_samples: false,
            gc_stress: false,
            gc_pre_touch: false,
            gc_epoch_stress: false,
            gc_large_pages: GcLargePages::Off,
            gc_poison: false,
            gc_generational: false,
            gc_generational_explicit: false,
            gc_workers: None,
            gc_live_limit: 0,
            gc_young_rate_limit: 0,
            gc_allocation_rate_limit: 0,
            gc_heap_options: None,
        }
    }
}

/// What `build` makes of a program.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ProgramKind {
    pub windowed: bool,
    pub icon: Option<PathBuf>,
    pub version_info: Option<PathBuf>,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct TestOptions {
    pub name: Option<String>,
    pub coverage: bool,
    pub minimum: Option<usize>,
    pub json: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RunAction {
    BuildModules(Vec<PathBuf>),
    BuildFile {
        input: PathBuf,
        output: PathBuf,
        kind: ProgramKind,
    },
    /// `build` without a file: the program that `klassic.toml` names.
    BuildProject {
        output: Option<PathBuf>,
        kind: ProgramKind,
    },
    /// `run` without a file.
    RunProject,
    EvaluateExpression(String),
    EvaluateFile(PathBuf),
    /// `debug`: run the program in a debugger.
    DebugFile {
        path: PathBuf,
        debugger: Option<Debugger>,
    },
    /// `dap`: debug programs for an editor.
    ServeDebugger(Option<Debugger>),
    /// `profile`: run the program and say where its time and memory went.
    ProfileFile {
        path: PathBuf,
        stacks: Stacks,
    },
    /// What `profile` starts to report on a program that has ended.
    ReportProfile {
        directory: PathBuf,
        stacks: Stacks,
    },
    /// `debug --script`: say where the script for debuggers is.
    ShowDebuggerScript,
    /// `check`: report the errors of these files and directories.
    CheckFiles {
        paths: Vec<PathBuf>,
        /// `--json`: as data for other programs.
        json: bool,
        /// `--fix`: first make the changes that are sure.
        fix: bool,
    },
    /// `rename`: give what a file calls `old` in a line another name, in every
    /// file that uses it.
    Rename {
        path: PathBuf,
        line: usize,
        old: String,
        new: String,
    },
    /// `test`: run the `@test` functions of these files and directories.
    TestFiles {
        paths: Vec<PathBuf>,
        options: TestOptions,
    },
    /// `fmt`: lay out these files and directories, or with `--check` only
    /// name the files whose layout would change.
    FormatFiles {
        paths: Vec<PathBuf>,
        check: bool,
    },
    /// Make visibility explicit in modules written before the default changed.
    MigrateExports(Vec<PathBuf>),
    /// `new`: begin a project.
    NewProject {
        directory: PathBuf,
        library: bool,
    },
    /// `fetch`: bring the packages here that `klassic.toml` names.
    FetchPackages(FetchMode),
    /// `add`: name a package in `klassic.toml` and fetch it.
    AddPackage {
        name: String,
        origin: NewOrigin,
        modules: Option<String>,
    },
    /// `remove`: take a package out of `klassic.toml`.
    RemovePackage(String),
    /// `upgrade`: replace this compiler by the newest release, or by this one.
    Upgrade(Option<String>),
    /// `vscode`: put the extension into the editors that are here, or into the
    /// one with this command.
    InstallExtension(Option<String>),
    /// Describe the modules in Markdown.
    DescribeModules {
        paths: Vec<PathBuf>,
        form: Form,
    },
    /// `doc`: name the modules of the standard library.
    ListModules,
    /// `doc --search`: look for declarations that fit these words.
    SearchModules {
        words: String,
        paths: Vec<PathBuf>,
    },
    /// `guide`: the language on a few pages.
    ShowGuide,
    /// `mcp`: serve the commands to an assistant over standard input and
    /// output.
    ServeAssistant,
    /// `lsp`: answer an editor over standard input and output.
    ServeEditor,
    StartRepl,
    ServeWeb(Option<PathBuf>),
    Clean,
    ListTargets,
    ShowVersion,
}

impl RunAction {
    /// Whether the action compiles programs natively: `build` writes the executable, `check` drops it, the others
    /// run it from a temporary file.
    pub fn compiles_natively(&self) -> bool {
        !matches!(
            self,
            RunAction::FormatFiles { .. }
                | RunAction::MigrateExports(_)
                | RunAction::DescribeModules { .. }
                | RunAction::ListModules
                | RunAction::SearchModules { .. }
                | RunAction::ShowGuide
                | RunAction::ServeAssistant
                | RunAction::NewProject { .. }
                | RunAction::FetchPackages(_)
                | RunAction::AddPackage { .. }
                | RunAction::RemovePackage(_)
                | RunAction::Upgrade(_)
                | RunAction::InstallExtension(_)
                | RunAction::ServeWeb(_)
                | RunAction::Clean
                | RunAction::ListTargets
                | RunAction::ShowDebuggerScript
                | RunAction::ReportProfile { .. }
                | RunAction::ShowVersion
        )
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParsedCommand {
    pub action: RunAction,
    pub config: ExecutionConfig,
    /// Arguments that should be visible to the user's program via
    /// `CommandLine#args()`: anything after the file to run, or after the
    /// `--` separator elsewhere.
    pub script_args: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CommandLineError {
    /// Arguments don't match any recognised invocation. Driver should
    /// print the standard usage block.
    Usage,
    InvalidCoverage,
    /// `--target` was given without a value.
    MissingTargetArgument,
    /// `--backend` was given. Klassic only builds through its own native
    /// backends; the C and LLVM backends were removed.
    RemovedBackendOption,
    /// `--target X` named a target the compiler knows about but doesn't
    /// have a backend for yet.
    PlannedTarget {
        argument: String,
        planned: &'static PlannedTarget,
    },
    /// `--target X` named something the compiler does not recognise at
    /// all (typo, future triple).
    UnknownTarget(String),
    /// `--gc=<mode>` named something other than `legacy` or
    /// `generational`.
    UnknownGcMode(String),
    InvalidGcOption(String),
}

pub fn parse_command_line(args: &[String]) -> Result<ParsedCommand, CommandLineError> {
    let mut deny_trust = false;
    let mut deny_warnings = false;
    let mut warn_trust = false;
    let mut native_target = NativeTarget::default();
    let mut explicit_target = false;
    let mut gc_log = false;
    let mut gc_log_json = false;
    let mut gc_verify = false;
    let mut gc_pause_samples = false;
    let mut gc_stress = false;
    let mut gc_pre_touch = false;
    let mut gc_epoch_stress = false;
    let mut gc_large_pages = GcLargePages::Off;
    let mut gc_poison = false;
    let mut gc_mode = None;
    let mut gc_heap_options = None;
    let mut gc_workers = None;
    let mut gc_live_limit = 0;
    let mut gc_young_rate_limit = 0;
    let mut gc_allocation_rate_limit = 0;
    let mut module_dirs = Vec::new();
    let mut options = BuildOptions::default();
    let mut others = Vec::new();
    let mut script_args = Vec::new();
    let mut seen_separator = false;
    let mut index = 0usize;

    while index < args.len() {
        if seen_separator {
            script_args.push(args[index].clone());
            index += 1;
            continue;
        }
        match args[index].as_str() {
            "--" => {
                seen_separator = true;
                index += 1;
            }
            "--deny-warnings" => {
                deny_warnings = true;
                index += 1;
            }
            "--deny-trust" => {
                deny_trust = true;
                index += 1;
            }
            "--warn-trust" => {
                warn_trust = true;
                index += 1;
            }
            "--gc-log" => {
                gc_log = true;
                index += 1;
            }
            "--gc-pause-samples" => {
                gc_pause_samples = true;
                gc_log = true;
                index += 1;
            }
            flag if flag.starts_with("--gc-log-format=") => {
                gc_log_json = match &flag["--gc-log-format=".len()..] {
                    "text" => false,
                    "json" => true,
                    _ => return Err(CommandLineError::InvalidGcOption(flag.to_owned())),
                };
                gc_log = true;
                index += 1;
            }
            "--gc-stress" => {
                gc_stress = true;
                index += 1;
            }
            "--gc-verify" => {
                gc_verify = true;
                index += 1;
            }
            "--gc-pre-touch" => {
                gc_pre_touch = true;
                index += 1;
            }
            "--gc-epoch-stress" => {
                gc_epoch_stress = true;
                index += 1;
            }
            flag if flag.starts_with("--gc-large-pages=") => {
                gc_large_pages = match &flag["--gc-large-pages=".len()..] {
                    "off" => GcLargePages::Off,
                    "try" => GcLargePages::Try,
                    "required" => GcLargePages::Required,
                    _ => return Err(CommandLineError::InvalidGcOption(flag.to_owned())),
                };
                index += 1;
            }
            "--gc-poison" => {
                gc_poison = true;
                index += 1;
            }
            mode if mode.starts_with("--gc=") => {
                match &mode["--gc=".len()..] {
                    "legacy" => gc_mode = Some(false),
                    "generational" => gc_mode = Some(true),
                    other => return Err(CommandLineError::UnknownGcMode(other.to_owned())),
                }
                index += 1;
            }
            flag if flag.starts_with("--gc-workers=") => {
                let count = flag["--gc-workers=".len()..]
                    .parse::<u8>()
                    .map_err(|_| CommandLineError::InvalidGcOption(flag.to_owned()))?;
                if !(1..=4).contains(&count) {
                    return Err(CommandLineError::InvalidGcOption(flag.to_owned()));
                }
                gc_workers = Some(count);
                index += 1;
            }
            flag if flag.starts_with("--gc-assume-live-bytes=")
                || flag.starts_with("--gc-assume-young-bytes-per-ms=")
                || flag.starts_with("--gc-assume-allocation-bytes-per-ms=") =>
            {
                let (name, value) = flag.split_once('=').expect("GC assumption with value");
                let value = value
                    .parse::<u64>()
                    .map_err(|_| CommandLineError::InvalidGcOption(flag.to_owned()))?;
                match name {
                    "--gc-assume-live-bytes" => gc_live_limit = value,
                    "--gc-assume-young-bytes-per-ms" => gc_young_rate_limit = value,
                    "--gc-assume-allocation-bytes-per-ms" => gc_allocation_rate_limit = value,
                    _ => unreachable!("recognized GC assumption"),
                }
                index += 1;
            }
            flag if flag.starts_with("--gc-hard-max=")
                || flag.starts_with("--gc-soft-max=")
                || flag.starts_with("--gc-min-heap=")
                || flag.starts_with("--gc-uncommit-delay-ms=") =>
            {
                let (name, value) = flag.split_once('=').expect("GC option with value");
                let invalid = || CommandLineError::InvalidGcOption(flag.to_owned());
                let value = value.parse::<u64>().map_err(|_| invalid())?;
                let config = gc_heap_options.get_or_insert_with(GenerationalBackendConfig::default);
                match name {
                    "--gc-hard-max" => config.hard_max = value,
                    "--gc-soft-max" => config.soft_max = value,
                    "--gc-min-heap" => config.min_heap = value,
                    "--gc-uncommit-delay-ms" => {
                        config.uncommit_delay_ns =
                            Some(value.checked_mul(1_000_000).ok_or_else(invalid)?);
                    }
                    _ => unreachable!("recognized GC option"),
                }
                index += 1;
            }
            flag @ ("--emit-module" | "--no-cache" | "--timings" | "--explain-rebuild"
            | "--session") => {
                match flag {
                    "--emit-module" => options.emit_module = true,
                    "--no-cache" => options.no_cache = true,
                    "--session" => options.session = true,
                    "--timings" => options.timings = true,
                    _ => options.explain = true,
                }
                index += 1;
            }
            "--module-dir" => {
                module_dirs.push(PathBuf::from(
                    args.get(index + 1).ok_or(CommandLineError::Usage)?,
                ));
                index += 2;
            }
            "--jobs" => {
                options.jobs = Some(
                    args.get(index + 1)
                        .and_then(|s| s.parse().ok())
                        .filter(|n| (1..=64).contains(n))
                        .ok_or(CommandLineError::Usage)?,
                );
                index += 2;
            }
            "--backend" => return Err(CommandLineError::RemovedBackendOption),
            "--target" => {
                let Some(target_name) = args.get(index + 1) else {
                    return Err(CommandLineError::MissingTargetArgument);
                };
                use klassic_native::WasmTarget;
                options.wasm = match target_name.as_str() {
                    "wasm32-unknown-unknown" => Some(WasmTarget::Core),
                    "wasm32-wasip1" => Some(WasmTarget::Wasi),
                    "web" => Some(WasmTarget::Web),
                    _ => None,
                };
                if options.wasm.is_some() {
                    explicit_target = true;
                    index += 2;
                    continue;
                }
                native_target = match NativeTarget::recognize(target_name) {
                    TargetRecognition::Supported(target) => target,
                    TargetRecognition::Planned(planned) => {
                        return Err(CommandLineError::PlannedTarget {
                            argument: target_name.clone(),
                            planned,
                        });
                    }
                    TargetRecognition::Unknown => {
                        return Err(CommandLineError::UnknownTarget(target_name.clone()));
                    }
                };
                explicit_target = true;
                index += 2;
            }
            other => {
                others.push(other.to_owned());
                index += 1;
                // What follows the program to run is for the program, options
                // too. A `--` in between is allowed and dropped.
                let runs_program = match others.as_slice() {
                    [file_name] => file_name.ends_with(".kl"),
                    [command, file] if command == "debug" => !file.starts_with('-'),
                    [command, flag, _, _] if command == "debug" => flag == "--with",
                    [command, options @ .., file] if command == "profile" => {
                        !file.starts_with('-')
                            && options.len().is_multiple_of(2)
                            && options
                                .iter()
                                .step_by(2)
                                .all(|flag| flag.starts_with("--stacks"))
                    }
                    [command, _] => command == "run" || command == "-f",
                    _ => false,
                };
                if runs_program {
                    seen_separator = true;
                    if args.get(index).is_some_and(|next| next == "--") {
                        index += 1;
                    }
                }
            }
        }
    }

    let mut config = ExecutionConfig::new(deny_trust, warn_trust, native_target);
    config.deny_warnings = deny_warnings;
    config.explicit_target = explicit_target;
    config.gc_log = gc_log;
    config.gc_log_json = gc_log_json;
    config.gc_verify = gc_verify;
    config.gc_pause_samples = gc_pause_samples;
    config.gc_stress = gc_stress;
    config.gc_pre_touch = gc_pre_touch;
    config.gc_epoch_stress = gc_epoch_stress;
    config.gc_large_pages = gc_large_pages;
    config.gc_poison = gc_poison;
    config.gc_workers = gc_workers;
    config.gc_live_limit = gc_live_limit;
    config.gc_young_rate_limit = gc_young_rate_limit;
    config.gc_allocation_rate_limit = gc_allocation_rate_limit;
    config.gc_heap_options = gc_heap_options;
    let action = match others.as_slice() {
        [command] if command == "serve" => RunAction::ServeWeb(None),
        [command, path] if command == "serve" => RunAction::ServeWeb(Some(path.into())),
        [command] if command == "clean" => RunAction::Clean,
        [command] if command == "targets" => RunAction::ListTargets,
        [flag] if flag == "--version" || flag == "-V" => RunAction::ShowVersion,
        // Editors like to say that they use standard input and output.
        [command, rest @ ..]
            if command == "lsp"
                && matches!(rest, [] | [_])
                && rest.iter().all(|flag| flag == "--stdio") =>
        {
            RunAction::ServeEditor
        }
        [command, rest @ ..] if command == "fetch" => RunAction::FetchPackages(match rest {
            [] => FetchMode::Keep,
            [flag] if flag == "--locked" => FetchMode::Locked,
            [flag, names @ ..]
                if flag == "--update" && !names.iter().any(|name| name.starts_with('-')) =>
            {
                FetchMode::Update(names.to_vec())
            }
            _ => return Err(CommandLineError::Usage),
        }),
        [command, rest @ ..] if command == "new" => {
            let (directory, library) = match rest {
                [directory] => (directory, false),
                [flag, directory] if flag == "--lib" => (directory, true),
                _ => return Err(CommandLineError::Usage),
            };
            if directory.starts_with('-') {
                return Err(CommandLineError::Usage);
            }
            RunAction::NewProject {
                directory: directory.into(),
                library,
            }
        }
        [command, name, options @ ..] if command == "add" => {
            parse_add(name, options).ok_or(CommandLineError::Usage)?
        }
        [command, name] if command == "remove" => RunAction::RemovePackage(name.clone()),
        [command, rest @ ..]
            if command == "upgrade"
                && matches!(rest, [] | [_])
                && !rest.iter().any(|version| version.starts_with('-')) =>
        {
            RunAction::Upgrade(rest.first().cloned())
        }
        [command, rest @ ..]
            if command == "vscode"
                && matches!(rest, [] | [_])
                && !rest.iter().any(|editor| editor.starts_with('-')) =>
        {
            RunAction::InstallExtension(rest.first().cloned())
        }
        [] => RunAction::StartRepl,
        [file_name] if file_name.ends_with(".kl") => {
            RunAction::EvaluateFile(PathBuf::from(file_name))
        }
        [flag, file_name] if flag == "-f" => RunAction::EvaluateFile(PathBuf::from(file_name)),
        [flag, expression] if flag == "-e" => RunAction::EvaluateExpression(expression.clone()),
        [command, rest @ ..] if command == "check" => {
            let is_option = |arg: &&String| arg.starts_with("--");
            let options: Vec<&str> = rest
                .iter()
                .take_while(is_option)
                .map(String::as_str)
                .collect();
            let paths = &rest[options.len()..];
            if paths.is_empty()
                || paths.iter().any(|path| path.starts_with("--"))
                || !options
                    .iter()
                    .all(|option| ["--json", "--fix"].contains(option))
            {
                return Err(CommandLineError::Usage);
            }
            RunAction::CheckFiles {
                paths: paths.iter().map(PathBuf::from).collect(),
                json: options.contains(&"--json"),
                fix: options.contains(&"--fix"),
            }
        }
        [command, place, old, new] if command == "rename" => {
            let (path, line) = place.rsplit_once(':').ok_or(CommandLineError::Usage)?;
            RunAction::Rename {
                path: path.into(),
                line: line.parse().map_err(|_| CommandLineError::Usage)?,
                old: old.clone(),
                new: new.clone(),
            }
        }
        [command, rest @ ..] if command == "test" => {
            let mut paths = rest;
            let mut options = TestOptions::default();
            loop {
                match paths {
                    [flag, text, rest @ ..] if flag == "--name" && !text.starts_with("--") => {
                        options.name = Some(text.clone());
                        paths = rest;
                    }
                    [flag, rest @ ..] if flag == "--coverage" => {
                        options.coverage = true;
                        paths = rest;
                    }
                    [flag, rest @ ..] if flag == "--json" => {
                        options.json = true;
                        paths = rest;
                    }
                    [flag, text, rest @ ..]
                        if flag == "--min-coverage" && options.minimum.is_none() =>
                    {
                        let minimum = text
                            .parse::<usize>()
                            .ok()
                            .filter(|&n| n <= 100 && text.bytes().all(|c| c.is_ascii_digit()))
                            .ok_or(CommandLineError::InvalidCoverage)?;
                        options.minimum = Some(minimum);
                        options.coverage = true;
                        paths = rest;
                    }
                    [flag, ..] if flag == "--min-coverage" => {
                        return Err(CommandLineError::InvalidCoverage);
                    }
                    _ => break,
                }
            }
            if paths.iter().any(|path| path.starts_with("--")) {
                return Err(CommandLineError::Usage);
            }
            RunAction::TestFiles {
                paths: if paths.is_empty() {
                    vec![PathBuf::from(".")]
                } else {
                    paths.iter().map(PathBuf::from).collect()
                },
                options,
            }
        }
        [command, flag, paths @ ..]
            if command == "fmt" && flag == "--check" && !paths.is_empty() =>
        {
            RunAction::FormatFiles {
                paths: paths.iter().map(PathBuf::from).collect(),
                check: true,
            }
        }
        [command, paths @ ..]
            if command == "fmt"
                && !paths.is_empty()
                && !paths.iter().any(|path| path.starts_with("--")) =>
        {
            RunAction::FormatFiles {
                paths: paths.iter().map(PathBuf::from).collect(),
                check: false,
            }
        }
        [command, paths @ ..]
            if command == "migrate-exports"
                && !paths.is_empty()
                && !paths.iter().any(|path| path.starts_with('-')) =>
        {
            RunAction::MigrateExports(paths.iter().map(PathBuf::from).collect())
        }
        [command] if command == "guide" => RunAction::ShowGuide,
        [command] if command == "mcp" => RunAction::ServeAssistant,
        [command] if command == "doc" => RunAction::ListModules,
        [command, flag, words, paths @ ..] if command == "doc" && flag == "--search" => {
            if words.trim().is_empty() || paths.iter().any(|path| path.starts_with('-')) {
                return Err(CommandLineError::Usage);
            }
            RunAction::SearchModules {
                words: words.clone(),
                paths: paths.iter().map(PathBuf::from).collect(),
            }
        }
        [command, rest @ ..] if command == "doc" => {
            let (form, paths) = match rest {
                [flag, directory, paths @ ..] if flag == "-o" => {
                    (Form::Files(directory.into()), paths)
                }
                [flag, paths @ ..] if flag == "--brief" => (Form::Brief, paths),
                paths => (Form::Whole, paths),
            };
            if paths.is_empty() || paths.iter().any(|path| path.starts_with('-')) {
                return Err(CommandLineError::Usage);
            }
            RunAction::DescribeModules {
                paths: paths.iter().map(PathBuf::from).collect(),
                form,
            }
        }
        [command] if command == "dap" => RunAction::ServeDebugger(None),
        [command, flag, debugger] if command == "dap" && flag == "--with" => {
            RunAction::ServeDebugger(Some(
                Debugger::named(debugger).ok_or(CommandLineError::Usage)?,
            ))
        }
        [command, flag] if command == "debug" && flag == "--script" => {
            RunAction::ShowDebuggerScript
        }
        [command, file_name] if command == "debug" && !file_name.starts_with('-') => {
            RunAction::DebugFile {
                path: PathBuf::from(file_name),
                debugger: None,
            }
        }
        [command, flag, debugger, file_name] if command == "debug" && flag == "--with" => {
            RunAction::DebugFile {
                path: PathBuf::from(file_name),
                debugger: Some(Debugger::named(debugger).ok_or(CommandLineError::Usage)?),
            }
        }
        [command, flag, directory, time, memory] if command == "profile" && flag == "--report" => {
            let file = |name: &String| (!name.is_empty()).then(|| PathBuf::from(name));
            RunAction::ReportProfile {
                directory: PathBuf::from(directory),
                stacks: Stacks {
                    time: file(time),
                    memory: file(memory),
                },
            }
        }
        [command, options @ .., file_name]
            if command == "profile"
                && !file_name.starts_with('-')
                && options.len().is_multiple_of(2) =>
        {
            let mut stacks = Stacks::default();
            for [name, file] in options.as_chunks().0 {
                let file = Some(PathBuf::from(file));
                match name.as_str() {
                    "--stacks" => stacks.time = file,
                    "--stacks-memory" => stacks.memory = file,
                    _ => return Err(CommandLineError::Usage),
                }
            }
            RunAction::ProfileFile {
                path: PathBuf::from(file_name),
                stacks,
            }
        }
        [command] if command == "run" => RunAction::RunProject,
        [command, inputs @ ..]
            if command == "build"
                && options.emit_module
                && inputs.len() > 1
                && inputs
                    .iter()
                    .all(|arg| !arg.starts_with('-') && arg.ends_with(".kl")) =>
        {
            RunAction::BuildModules(inputs.iter().map(PathBuf::from).collect())
        }
        [command, rest @ ..] if command == "build" => {
            parse_build(rest, options.wasm, options.emit_module).ok_or(CommandLineError::Usage)?
        }
        [command, file_name] if command == "run" => {
            RunAction::EvaluateFile(PathBuf::from(file_name))
        }
        _ => return Err(CommandLineError::Usage),
    };
    if (options != BuildOptions::default() || !module_dirs.is_empty())
        && !matches!(
            action,
            RunAction::BuildFile { .. }
                | RunAction::BuildProject { .. }
                | RunAction::BuildModules(_)
        )
    {
        return Err(CommandLineError::Usage);
    }
    if options.session
        && matches!(&action, RunAction::BuildFile { input, .. } if input == std::path::Path::new("-"))
    {
        return Err(CommandLineError::Usage);
    }
    options.build = matches!(
        action,
        RunAction::BuildFile { .. } | RunAction::BuildProject { .. } | RunAction::BuildModules(_)
    );
    config.module_dirs = module_dirs;
    config.build_options = options;
    config.gc_generational = gc_mode.unwrap_or(
        action.compiles_natively() && (explicit_target || NativeTarget::host().is_some()),
    );
    config.gc_generational_explicit = gc_mode == Some(true);

    Ok(ParsedCommand {
        action,
        config,
        script_args,
    })
}

/// `build` with a file, for which an output is needed, or without one.
fn parse_build(
    arguments: &[String],
    wasm: Option<klassic_native::WasmTarget>,
    emit_module: bool,
) -> Option<RunAction> {
    let mut input = None;
    let mut output = None;
    let mut icon = None;
    let mut version_info = None;
    let mut windowed = false;
    let mut rest = arguments.iter();
    while let Some(argument) = rest.next() {
        let earlier = match argument.as_str() {
            "-o" => output.replace(PathBuf::from(rest.next()?)),
            "--version-info" => version_info.replace(PathBuf::from(rest.next()?)),
            "--icon" => icon.replace(PathBuf::from(rest.next()?)),
            "--windowed" => {
                windowed = true;
                continue;
            }
            // `-` alone is the standard input.
            flag if flag.starts_with('-') && flag != "-" => return None,
            file => input.replace(PathBuf::from(file)),
        };
        if earlier.is_some() {
            return None;
        }
    }
    let kind = ProgramKind {
        windowed: windowed || icon.is_some(),
        icon,
        version_info,
    };
    if emit_module && (input.is_none() || kind != ProgramKind::default()) {
        return None;
    }
    Some(match input {
        Some(input) => RunAction::BuildFile {
            output: output
                .or_else(|| {
                    emit_module.then(|| {
                        if input.components().count() == 1
                            && input.to_str().is_some_and(|name| {
                                name.starts_with("std.") && !name.ends_with(".kl")
                            })
                        {
                            let mut output = input.clone().into_os_string();
                            output.push(".klo");
                            PathBuf::from(output)
                        } else {
                            input.with_extension("klo")
                        }
                    })
                })
                .or_else(|| wasm.map(|_| input.with_extension("wasm")))?,
            input,
            kind,
        },
        None => RunAction::BuildProject { output, kind },
    })
}

/// `add <name>` with its options, in any order.
fn parse_add(name: &str, options: &[String]) -> Option<RunAction> {
    let mut values = std::collections::BTreeMap::new();
    let (pairs, []) = options.as_chunks::<2>() else {
        return None;
    };
    for [flag, value] in pairs {
        if !["--path", "--git", "--version", "--rev", "--directory"].contains(&flag.as_str())
            || values.insert(flag.as_str(), value.clone()).is_some()
        {
            return None;
        }
    }
    let modules = values.remove("--directory");
    let mut take = |flag| values.remove(flag);
    let origin = match (
        take("--path"),
        take("--git"),
        take("--version"),
        take("--rev"),
    ) {
        (Some(path), None, None, None) => NewOrigin::Path(path),
        (None, Some(url), None, Some(rev)) => NewOrigin::Rev { url, rev },
        (None, Some(url), version, None) => NewOrigin::Version { url, version },
        _ => return None,
    };
    Some(RunAction::AddPackage {
        name: name.to_owned(),
        origin,
        modules,
    })
}

pub fn usage() -> String {
    format!(
        "Usage: klassic [--deny-warnings] [--deny-trust] [--warn-trust] [--target <target>] \
         (-f <fileName> [<args>...] | -e <expression> [-- <args>...] | \
         run <fileName> [<args>...] | <fileName> [<args>...] | \
         serve [file.kl] | clean | build --emit-module [--jobs N] <file.kl>... | build [--emit-module] [--module-dir <directory>] [--session] [--jobs N] [--timings] [--explain-rebuild] [--no-cache] [--windowed] [--icon <picture>] [--version-info <file.json>] [<fileName>] [-o <output>] | run [-- <args>...] | \
         debug [--with gdb|lldb] <fileName> [<args>...] | \
         profile [--stacks <file>] [--stacks-memory <file>] <fileName> [<args>...] | \
         check [--fix] [--json] <path>... | test [--name <text>] [--coverage] [--min-coverage <percent>] [--json] [<path>...] | \
         fmt [--check] <path>... | migrate-exports <path>... | rename <file>:<line> <name> <new name> | \
         doc [-o <directory> | --brief] [<path or module>...] | \
         doc --search <words> [<path>...] | guide | new [--lib] <directory> | \
         add <name> (--git <url> [--version <version> | --rev <rev>] | --path <path>) [--directory <directory>] | \
         remove <name> | fetch [--locked | --update [<name>...]] | lsp | dap [--with gdb|lldb] | mcp | \
         vscode [<editor>] | upgrade [<version>] | targets)\n\
     Options:\n\
       --deny-warnings    : reject programs that have warnings\n\
       --deny-trust       : reject programs that depend on trusted proofs\n\
       --warn-trust       : warn when trusted proofs are used\n\
       --target <target>  : build target ({}, wasm32-unknown-unknown, wasm32-wasip1, web)\n\
       --gc=<mode>        : legacy or generational (default for direct native builds)\n\
       --gc-pre-touch     : touch the direct generational heap at startup\n\
       --gc-large-pages=off|try|required : use Linux 2 MiB huge pages for the direct generational heap\n\
       --gc-log-format=text|json : enable GC logging (JSON requires generational GC)\n\
       --gc-verify        : validate generational heap invariants\n\
       --gc-poison        : force slow field barriers in a direct generational build\n\
       --gc-epoch-stress  : start direct generational GC epochs near their 32-bit wrap (diagnostic)\n\
       --gc-pause-samples : record individual stops, parks and allocation stalls\n\
       --gc-hard-max=<bytes> : generational heap size; direct builds accept 33554432 (32 MiB)\n\
                          to 17179869184 (16 GiB) and default to 4 GiB (1 GiB with pre-touch or huge pages)\n\
       --gc-soft-max=<bytes> : start concurrent marking earlier to stay below this size\n\
                          (at most the hard max)\n\
       --gc-uncommit-delay-ms=<ms> : return free pages idle this long to the OS\n\
       --gc-min-heap=<bytes> : committed heap that uncommit keeps (at most the soft max)\n\
       --gc-workers=<count> : cap generational GC workers at 1 to 4 (default 4)\n\
       --gc-assume-live-bytes=<bytes> : report when a GC trace exceeds this live footprint\n\
       --gc-assume-young-bytes-per-ms=<rate> : report when the Young refill rate exceeds this bound\n\
       --gc-assume-allocation-bytes-per-ms=<rate> : report when total heap allocation exceeds this rate\n\
       <fileName>         : compile <fileName> natively for this host and run it with <args>\n\
       run <fileName>     : same as <fileName>\n\
       -e <expression>    : compile and run <expression>, printing its value\n\
       build <fileName> -o <output>: compile <fileName> to a native executable \
for the detected host (or for an explicit --target), written directly by \
klassic with no external compiler, assembler, or linker; with --windowed it is an application \
without a console: on Windows no console window opens, on macOS <output>.app is a bundle; --icon \
gives it the square <picture>, a PNG or ICO file, as its icon\n\
--version-info <file.json> embeds Windows version details for a Windows executable\n\
       debug <fileName>   : run <fileName> with <args> in gdb or lldb, whichever is here, with \
its values shown as Klassic writes them; debug --script names the file that \
teaches them to a debugger that is started in another way\n\
       profile <fileName> : run <fileName> with <args> and report the functions and lines that took \
its time and allocated its memory; --stacks and --stacks-memory write the calls to a file that \
programs for flame graphs read\n\
       check <path>...    : report the errors of these files, and of every .kl file \
in these directories, without running anything; with --fix first make the changes that \
leave no doubt, such as a missing import, with --json report for other programs\n\
       rename <file>:<line> <name> <new name> : change a name that stands in that line, in every \
file of the project that means the same thing by it\n\
       test [<path>...]   : run the @test functions of these files and directories \
(default: the current directory); --name filters by name, --coverage reports lines run, \
--min-coverage requires a percentage of lines run, --json prints the report as data\n\
       fmt <path>...      : lay out these files, and every .kl file in these \
directories, in the standard way; with --check only name the files that would change\n\
       migrate-exports <path>... : mark public declarations in legacy modules in place\n\
       doc <path>...      : describe the modules among these files and directories in \
Markdown, from their declarations and comments; with -o write a file for each, with --brief give each \
declaration one line; a module of the standard library goes by its name, `std.list`, and what needs \
no import by `builtins`; without a path name them all\n\
       doc --search <words> : the declarations of the standard library, and of <path>..., \
that fit these words best\n\
       guide              : the language on a few pages, for those who know another one\n\
       new <directory>    : begin a project there: a program, or with --lib a package for others\n\
       build, run         : without a file, the program that klassic.toml names as `main`; \
it is built as build/<name>\n\
       add <name>         : name a package in klassic.toml, from its newest version on if none \
is given, and fetch it\n\
       remove <name>      : take a package out of klassic.toml\n\
       fetch              : bring the packages here that klassic.toml names, as \
klassic.lock has them; with --update look for newer ones, with --locked fail if klassic.lock \
does not have all of them\n\
       lsp                : serve an editor through the Language Server Protocol\n\
       dap                : let an editor debug .kl files through the Debug Adapter Protocol, with \
gdb or lldb\n\
       vscode             : put the extension of this release into Visual Studio Code and the \
editors made from it that are here, or into the one with the command <editor>\n\
       upgrade            : replace this klassic by the newest release, or by <version>\n\
       mcp                : let an AI assistant check, run, test and look things up, through the \
Model Context Protocol\n\
       targets            : list known native targets and their support status\n\
       --                 : after -e <expression>, separates klassic flags from the arguments \
of the program (CommandLine#args())\n",
        NativeTarget::supported_names_csv()
    )
}

/// Render the error that the driver should print on stderr before
/// exiting with a non-zero status.
pub fn render_command_line_error(error: &CommandLineError) -> String {
    match error {
        CommandLineError::Usage => usage(),
        CommandLineError::InvalidCoverage => {
            "error: --min-coverage takes one integer from 0 to 100\n".to_owned()
        }
        CommandLineError::MissingTargetArgument => {
            format!("error: --target requires an argument\n{}", usage())
        }
        CommandLineError::RemovedBackendOption => "error: --backend is no longer supported\n  \
             help: klassic builds executables with its own native backends only; \
             drop --backend and use --target to pick a platform\n"
            .to_owned(),
        CommandLineError::PlannedTarget { argument, planned } => format!(
            "error: target {} is recognized but not implemented yet\n  \
             help: tier {} target via the {} backend producing a {}\n  \
             help: supported targets: {}\n",
            argument,
            planned.tier,
            planned.backend,
            planned.artifact,
            NativeTarget::supported_names_csv(),
        ),
        CommandLineError::UnknownTarget(argument) => format!(
            "error: unknown target '{}'\n  help: run `klassic targets` to list known targets\n",
            argument
        ),
        CommandLineError::UnknownGcMode(argument) => format!(
            "error: unknown --gc mode '{argument}'\n  help: supported modes: legacy, generational\n"
        ),
        CommandLineError::InvalidGcOption(argument) if argument.starts_with("--gc-workers=") => {
            format!("error: invalid GC option value in '{argument}', expected 1 to 4 workers\n")
        }
        CommandLineError::InvalidGcOption(argument) => {
            format!("error: invalid GC option value in '{argument}'\n")
        }
    }
}

#[cfg(test)]
mod tests {
    use std::path::PathBuf;

    use klassic_native::NativeTarget;

    use crate::debug::Debugger;
    use crate::doc::Form;
    use crate::profile::Stacks;

    use super::{
        CommandLineError, RunAction, TestOptions, parse_command_line, render_command_line_error,
        usage,
    };

    #[test]
    fn parses_expression_invocation() {
        let args = vec!["-e".to_string(), "1 + 2".to_string()];
        let parsed = parse_command_line(&args).expect("command should parse");
        assert_eq!(
            parsed.action,
            RunAction::EvaluateExpression("1 + 2".to_string())
        );
    }

    #[test]
    fn parses_positional_file_invocation() {
        let args = vec!["sample.kl".to_string()];
        let parsed = parse_command_line(&args).expect("command should parse");
        match parsed.action {
            RunAction::EvaluateFile(path) => assert_eq!(path.to_string_lossy(), "sample.kl"),
            other => panic!("unexpected action: {other:?}"),
        }
    }

    #[test]
    fn parses_check_and_test() {
        let parse = |args: &[&str]| {
            parse_command_line(&args.iter().map(ToString::to_string).collect::<Vec<_>>())
                .map(|command| command.action)
        };
        assert_eq!(
            parse(&["check", "a.kl", "lib"]),
            Ok(RunAction::CheckFiles {
                paths: vec!["a.kl".into(), "lib".into()],
                json: false,
                fix: false,
            })
        );
        assert_eq!(
            parse(&["check", "--fix", "--json", "a.kl"]),
            Ok(RunAction::CheckFiles {
                paths: vec!["a.kl".into()],
                json: true,
                fix: true,
            })
        );
        assert_eq!(
            parse(&["check", "--fix", "--other", "a.kl"]),
            Err(CommandLineError::Usage)
        );
        assert_eq!(parse(&["check", "--fix"]), Err(CommandLineError::Usage));
        assert_eq!(parse(&["check"]), Err(CommandLineError::Usage));
        let tests = |path: &str, name: Option<&str>| {
            Ok(RunAction::TestFiles {
                paths: vec![path.into()],
                options: TestOptions {
                    name: name.map(str::to_owned),
                    ..TestOptions::default()
                },
            })
        };
        assert_eq!(
            parse(&["test", "--coverage", "--name", "add"]),
            Ok(RunAction::TestFiles {
                paths: vec![".".into()],
                options: TestOptions {
                    name: Some("add".into()),
                    coverage: true,
                    ..TestOptions::default()
                },
            })
        );
        assert_eq!(parse(&["test"]), tests(".", None));
        assert_eq!(parse(&["test", "a.kl"]), tests("a.kl", None));
        assert_eq!(parse(&["test", "--name", "add"]), tests(".", Some("add")));
        assert_eq!(
            parse(&["test", "--name", "add", "a.kl"]),
            tests("a.kl", Some("add"))
        );
        assert_eq!(parse(&["test", "--name"]), Err(CommandLineError::Usage));
        assert_eq!(
            parse(&[
                "test",
                "--json",
                "--min-coverage",
                "80",
                "--name",
                "one",
                "src"
            ]),
            Ok(RunAction::TestFiles {
                paths: vec!["src".into()],
                options: TestOptions {
                    name: Some("one".into()),
                    coverage: true,
                    minimum: Some(80),
                    json: true
                },
            })
        );
        for value in ["", "-1", "1.5", "80%", "101", "lots"] {
            assert_eq!(
                parse(&["test", "--min-coverage", value]),
                Err(CommandLineError::InvalidCoverage)
            );
        }
        assert_eq!(
            parse(&["test", "--min-coverage"]),
            Err(CommandLineError::InvalidCoverage)
        );
        assert_eq!(
            parse(&["test", "--min-coverage", "0", "--min-coverage", "100"]),
            Err(CommandLineError::InvalidCoverage)
        );
        assert!(parse(&["test", "--min-coverage", "100"]).is_ok());
        assert_eq!(
            parse(&["doc", "-o", "out", "a.kl"]),
            Ok(RunAction::DescribeModules {
                paths: vec!["a.kl".into()],
                form: Form::Files("out".into()),
            })
        );
        assert_eq!(parse(&["doc"]), Ok(RunAction::ListModules));
        assert_eq!(
            parse(&["doc", "--search", "read file", "lib"]),
            Ok(RunAction::SearchModules {
                words: "read file".to_owned(),
                paths: vec!["lib".into()],
            })
        );
        assert_eq!(
            parse(&["rename", "lib/a.kl:12", "x", "y"]),
            Ok(RunAction::Rename {
                path: "lib/a.kl".into(),
                line: 12,
                old: "x".to_owned(),
                new: "y".to_owned(),
            })
        );
        assert_eq!(
            parse(&["rename", "lib/a.kl", "x", "y"]),
            Err(CommandLineError::Usage)
        );
        assert_eq!(parse(&["doc", "-o", "out"]), Err(CommandLineError::Usage));
        assert_eq!(
            parse(&["test", "a.kl", "--name", "add"]),
            Err(CommandLineError::Usage)
        );
    }

    #[test]
    fn parses_dash_f_file_invocation() {
        let args = vec!["-f".to_string(), "sample.kl".to_string()];
        let parsed = parse_command_line(&args).expect("command should parse");
        match parsed.action {
            RunAction::EvaluateFile(path) => assert_eq!(path.to_string_lossy(), "sample.kl"),
            other => panic!("unexpected action: {other:?}"),
        }
    }

    #[test]
    fn parses_no_args_as_repl() {
        let args = vec![];
        let parsed = parse_command_line(&args).expect("repl command should parse");
        assert_eq!(parsed.action, RunAction::StartRepl);
    }

    #[test]
    fn parses_native_build_invocation() {
        let args = vec![
            "build".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("build command should parse");
        match parsed.action {
            RunAction::BuildFile { input, output, .. } => {
                assert_eq!(input.to_string_lossy(), "sample.kl");
                assert_eq!(output.to_string_lossy(), "sample");
                assert_eq!(parsed.config.native_target, NativeTarget::LinuxX86_64);
                assert!(!parsed.config.explicit_target);
            }
            other => panic!("unexpected action: {other:?}"),
        }
    }

    #[test]
    fn parses_gc_log_and_gc_stress_flags() {
        let args = vec![
            "--gc-log".to_string(),
            "--gc-stress".to_string(),
            "build".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("build command should parse");
        assert!(parsed.config.gc_log);
        assert!(parsed.config.gc_stress);
        assert!(matches!(parsed.action, RunAction::BuildFile { .. }));
    }

    #[test]
    fn parses_gc_poison_flag() {
        let args = vec![
            "--gc-poison".to_string(),
            "build".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("build command should parse");
        assert!(parsed.config.gc_poison);
        assert!(matches!(parsed.action, RunAction::BuildFile { .. }));
        assert_eq!(
            parsed.config.gc_generational,
            NativeTarget::host().is_some()
        );
        let mut legacy = vec!["--gc=legacy".to_string()];
        legacy.extend(args);
        let parsed = parse_command_line(&legacy).unwrap();
        assert!(parsed.config.gc_poison);
        assert!(!parsed.config.gc_generational);
    }

    #[test]
    fn parses_gc_mode_selector() {
        let build = |flag: &str| {
            vec![
                flag.to_string(),
                "build".to_string(),
                "sample.kl".to_string(),
                "-o".to_string(),
                "sample".to_string(),
            ]
        };
        let parsed = parse_command_line(&build("--gc=generational")).expect("should parse");
        assert!(parsed.config.gc_generational);
        assert!(parsed.config.gc_generational_explicit);
        let parsed = parse_command_line(&build("--gc=legacy")).expect("should parse");
        assert!(!parsed.config.gc_generational);
        assert!(!parsed.config.gc_generational_explicit);
        match parse_command_line(&build("--gc=nope")) {
            Err(error @ CommandLineError::UnknownGcMode(_)) => {
                assert!(render_command_line_error(&error).contains("unknown --gc mode 'nope'"));
            }
            other => panic!("expected UnknownGcMode, got {other:?}"),
        }
    }

    #[test]
    fn gc_flags_default_to_the_host_collector_without_diagnostics() {
        let args = vec![
            "build".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("build command should parse");
        assert!(!parsed.config.gc_log);
        assert!(!parsed.config.gc_stress);
        assert!(!parsed.config.gc_poison);
        assert_eq!(
            parsed.config.gc_generational,
            NativeTarget::host().is_some()
        );
        assert!(!parsed.config.gc_generational_explicit);
    }

    #[test]
    fn parses_native_build_invocation_with_explicit_target() {
        for (target, expected) in [
            ("linux-x86_64", NativeTarget::LinuxX86_64),
            ("x86_64-unknown-linux-gnu", NativeTarget::LinuxX86_64),
            ("x86_64-unknown-linux-musl", NativeTarget::LinuxX86_64),
            ("aarch64-unknown-linux-musl", NativeTarget::LinuxAarch64),
            ("x86_64-pc-windows-msvc", NativeTarget::WindowsX86_64),
            ("aarch64-unknown-linux-gnu", NativeTarget::LinuxAarch64),
            ("aarch64-apple-darwin", NativeTarget::MacosAarch64),
        ] {
            let args = vec![
                "build".to_string(),
                "--target".to_string(),
                target.to_string(),
                "sample.kl".to_string(),
                "-o".to_string(),
                "sample".to_string(),
            ];
            let parsed = parse_command_line(&args).expect("build command should parse");
            assert_eq!(parsed.config.native_target, expected);
            assert!(parsed.config.explicit_target);
            assert!(parsed.config.gc_generational);
            match parsed.action {
                RunAction::BuildFile { input, output, .. } => {
                    assert_eq!(input.to_string_lossy(), "sample.kl");
                    assert_eq!(output.to_string_lossy(), "sample");
                }
                other => panic!("unexpected action: {other:?}"),
            }
        }
    }

    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    #[test]
    fn parses_native_build_invocation_with_native_target_alias() {
        let args = vec![
            "build".to_string(),
            "--target".to_string(),
            "native".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("build command should parse");
        assert_eq!(parsed.config.native_target, NativeTarget::host().unwrap());
        match parsed.action {
            RunAction::BuildFile { input, output, .. } => {
                assert_eq!(input.to_string_lossy(), "sample.kl");
                assert_eq!(output.to_string_lossy(), "sample");
            }
            other => panic!("unexpected action: {other:?}"),
        }
    }

    #[test]
    fn rejects_unknown_native_target() {
        let args = vec![
            "build".to_string(),
            "--target".to_string(),
            "nope-not-a-triple".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        match parse_command_line(&args).unwrap_err() {
            CommandLineError::UnknownTarget(name) => assert_eq!(name, "nope-not-a-triple"),
            other => panic!("unexpected error: {other:?}"),
        }
    }

    #[test]
    fn flags_planned_native_target() {
        let args = vec![
            "build".to_string(),
            "--target".to_string(),
            "wasm32-wasi".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        match parse_command_line(&args).unwrap_err() {
            CommandLineError::PlannedTarget { argument, planned } => {
                assert_eq!(argument, "wasm32-wasi");
                assert_eq!(planned.triple, "wasm32-wasi");
                assert_eq!(planned.tier, 2);
            }
            other => panic!("unexpected error: {other:?}"),
        }
    }

    #[test]
    fn parses_targets_subcommand() {
        let args = vec!["targets".to_string()];
        let parsed = parse_command_line(&args).expect("targets command should parse");
        assert_eq!(parsed.action, RunAction::ListTargets);
    }

    #[test]
    fn parses_version_flag() {
        for flag in ["--version", "-V"] {
            let args = vec![flag.to_string()];
            let parsed = parse_command_line(&args).expect("version flag should parse");
            assert_eq!(parsed.action, RunAction::ShowVersion);
        }
    }

    #[test]
    fn renders_planned_target_error_with_help() {
        let args = vec![
            "build".to_string(),
            "--target".to_string(),
            "wasm32-wasi".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        let rendered = render_command_line_error(&parse_command_line(&args).unwrap_err());
        assert!(rendered.contains("wasm32-wasi"));
        assert!(rendered.contains("recognized but not implemented yet"));
        assert!(rendered.contains("tier 2"));
        assert!(rendered.contains("wasm"));
    }

    #[test]
    fn usage_lists_supported_native_targets_from_registry() {
        assert!(usage().contains(&NativeTarget::supported_names_csv()));
    }

    #[test]
    fn parses_debug_with_what_follows_the_program() {
        let parse = |args: &[&str]| {
            let args: Vec<String> = args.iter().map(|arg| arg.to_string()).collect();
            parse_command_line(&args).map(|parsed| (parsed.action, parsed.script_args))
        };
        let debug = |debugger| RunAction::DebugFile {
            path: PathBuf::from("a.kl"),
            debugger,
        };
        assert_eq!(
            parse(&["debug", "a.kl", "--with", "x"]),
            Ok((debug(None), vec!["--with".to_string(), "x".to_string()]))
        );
        assert_eq!(
            parse(&["debug", "--with", "lldb", "a.kl", "1"]),
            Ok((debug(Some(Debugger::Lldb)), vec!["1".to_string()]))
        );
        assert_eq!(
            parse(&["debug", "--script"]),
            Ok((RunAction::ShowDebuggerScript, vec![]))
        );
        assert_eq!(parse(&["debug"]), Err(CommandLineError::Usage));
        assert_eq!(
            parse(&["debug", "--with", "dbx", "a.kl"]),
            Err(CommandLineError::Usage)
        );
    }

    #[test]
    fn parses_profile_with_files_for_stacks() {
        let parse = |args: &[&str]| {
            let args: Vec<String> = args.iter().map(|arg| arg.to_string()).collect();
            parse_command_line(&args).map(|parsed| (parsed.action, parsed.script_args))
        };
        let profile = |time: Option<&str>, memory: Option<&str>| RunAction::ProfileFile {
            path: PathBuf::from("a.kl"),
            stacks: Stacks {
                time: time.map(PathBuf::from),
                memory: memory.map(PathBuf::from),
            },
        };
        assert_eq!(
            parse(&["profile", "a.kl", "--stacks", "x"]),
            Ok((
                profile(None, None),
                vec!["--stacks".to_string(), "x".to_string()]
            ))
        );
        assert_eq!(
            parse(&[
                "profile",
                "--stacks-memory",
                "m",
                "--stacks",
                "t",
                "a.kl",
                "1"
            ]),
            Ok((profile(Some("t"), Some("m")), vec!["1".to_string()]))
        );
        assert_eq!(
            parse(&["profile", "--other", "t", "a.kl"]),
            Err(CommandLineError::Usage)
        );
        assert_eq!(parse(&["profile"]), Err(CommandLineError::Usage));
    }

    #[test]
    fn parses_run_subcommand_with_script_args() {
        let args = vec![
            "run".to_string(),
            "scripts/wc.kl".to_string(),
            "--".to_string(),
            "README.md".to_string(),
            "--verbose".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("run command should parse");
        match parsed.action {
            RunAction::EvaluateFile(path) => assert_eq!(path.to_string_lossy(), "scripts/wc.kl"),
            other => panic!("unexpected action: {other:?}"),
        }
        assert_eq!(
            parsed.script_args,
            vec!["README.md".to_string(), "--verbose".to_string()]
        );
    }

    #[test]
    fn positional_file_invocation_accepts_script_args_after_double_dash() {
        let args = vec![
            "sample.kl".to_string(),
            "--".to_string(),
            "alpha".to_string(),
            "beta".to_string(),
        ];
        let parsed = parse_command_line(&args).expect("positional invocation should parse");
        match parsed.action {
            RunAction::EvaluateFile(path) => assert_eq!(path.to_string_lossy(), "sample.kl"),
            other => panic!("unexpected action: {other:?}"),
        }
        assert_eq!(
            parsed.script_args,
            vec!["alpha".to_string(), "beta".to_string()]
        );
    }

    #[test]
    fn arguments_behind_the_file_belong_to_the_program() {
        for before in [
            &["sample.kl"][..],
            &["run", "sample.kl"],
            &["-f", "sample.kl"],
        ] {
            let args: Vec<String> = ["--gc-log"]
                .iter()
                .chain(before)
                .chain(&["alpha", "--gc-stress", "--", "x.kl"])
                .map(|arg| arg.to_string())
                .collect();
            let parsed = parse_command_line(&args).expect("invocation should parse");
            assert_eq!(
                parsed.action,
                RunAction::EvaluateFile(PathBuf::from("sample.kl"))
            );
            assert!(parsed.config.gc_log && !parsed.config.gc_stress);
            assert_eq!(parsed.script_args, ["alpha", "--gc-stress", "--", "x.kl"]);
        }
    }

    #[test]
    fn expression_invocation_without_separator_has_no_script_args() {
        let args = vec!["-e".to_string(), "1 + 2".to_string()];
        let parsed = parse_command_line(&args).expect("expression invocation should parse");
        assert!(parsed.script_args.is_empty());
    }
}
