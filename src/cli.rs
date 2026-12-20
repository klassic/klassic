use std::path::PathBuf;

use klassic_native::{
    GcLargePages, GenerationalBackendConfig, NativeTarget, PlannedTarget, TargetRecognition,
};

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ExecutionConfig {
    pub deny_trust: bool,
    pub warn_trust: bool,
    pub native_target: NativeTarget,
    /// `--backend c`: `build` emits a portable C translation unit at
    /// the output path instead of a direct ELF executable.
    pub c_backend: bool,
    /// `--backend llvm`: `build` emits LLVM IR and compiles it with
    /// clang (migration plan `docs/llvm-backend-plan.md`). An output
    /// ending in `.ll` writes the IR instead of an executable.
    pub llvm_backend: bool,
    /// True when `--target` was given on the command line. Hosts with
    /// no direct native backend route a target-less
    /// `build` through the portable C backend instead of silently
    /// cross-building for the default Linux target.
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
    pub gc_live_limit: u64,
    pub gc_young_rate_limit: u64,
    pub gc_allocation_rate_limit: u64,
    pub canonical_gc_options: Option<GenerationalBackendConfig>,
}

impl ExecutionConfig {
    pub const fn new(deny_trust: bool, warn_trust: bool, native_target: NativeTarget) -> Self {
        Self {
            deny_trust,
            warn_trust,
            native_target,
            c_backend: false,
            llvm_backend: false,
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
            gc_live_limit: 0,
            gc_young_rate_limit: 0,
            gc_allocation_rate_limit: 0,
            canonical_gc_options: None,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum RunAction {
    NewProject { path: PathBuf, library: bool },
    TestProject { native: bool },
    AddDependency(String),
    AddGit { url: String, requirement: String },
    FetchLocked,
    Outdated,
    ResolvePackages,
    RegistrySync(String),
    RegistryCheck,
    RegistryEntry(String, String),
    Search(String),
    Info(String),
    AddNamed(String, String),
    ApiDiff { previous: PathBuf, check: bool },
    UpdateGit(String, Option<String>),
    Vendor,
    Lock { check: bool },
    RemoveDependency(String),
    RunProject,
    CheckProject,
    CheckFile(PathBuf),
    BuildProject(Option<PathBuf>),
    BuildFile { input: PathBuf, output: PathBuf },
    EvaluateExpression(String),
    EvaluateFile(PathBuf),
    StartRepl,
    ListTargets,
    Doc(Option<String>),
    ShowVersion,
    ShowHelp,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParsedCommand {
    pub action: RunAction,
    pub config: ExecutionConfig,
    /// Arguments that should be visible to the user's program via
    /// `CommandLine#args()`. Populated from anything after the `--`
    /// separator on the command line (and intentionally empty for any
    /// invocation that lacks one).
    pub script_args: Vec<String>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CommandLineError {
    /// Arguments don't match any recognised invocation. Driver should
    /// print the standard usage block.
    Usage,
    /// `--target` was given without a value.
    MissingTargetArgument,
    /// `--backend` was given without a value or with an unknown one.
    UnknownBackend(String),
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
    let mut c_backend = false;
    let mut llvm_backend = false;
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
    let mut canonical_gc_options = None;
    let mut gc_live_limit = 0;
    let mut gc_young_rate_limit = 0;
    let mut gc_allocation_rate_limit = 0;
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
                let config =
                    canonical_gc_options.get_or_insert_with(GenerationalBackendConfig::default);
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
            "--backend" => {
                let Some(backend) = args.get(index + 1) else {
                    return Err(CommandLineError::UnknownBackend(String::new()));
                };
                match backend.as_str() {
                    "c" => c_backend = true,
                    "llvm" => llvm_backend = true,
                    _ => return Err(CommandLineError::UnknownBackend(backend.clone())),
                }
                index += 2;
            }
            "--target" => {
                let Some(target_name) = args.get(index + 1) else {
                    return Err(CommandLineError::MissingTargetArgument);
                };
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
            }
        }
    }

    let mut config = ExecutionConfig::new(deny_trust, warn_trust, native_target);
    config.c_backend = c_backend;
    config.llvm_backend = llvm_backend;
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
    config.gc_live_limit = gc_live_limit;
    config.gc_young_rate_limit = gc_young_rate_limit;
    config.gc_allocation_rate_limit = gc_allocation_rate_limit;
    config.canonical_gc_options = canonical_gc_options;
    let action = match others.as_slice() {
        [command, path] if command == "new" => RunAction::NewProject {
            path: path.into(),
            library: false,
        },
        [command, flag, path] if command == "new" && flag == "--lib" => RunAction::NewProject {
            path: path.into(),
            library: true,
        },
        [command, path] if command == "add" => RunAction::AddDependency(path.clone()),
        [command, name, flag, req] if command == "add" && flag == "--version" => {
            RunAction::AddNamed(name.clone(), req.clone())
        }
        [command, sub, url] if command == "registry" && sub == "sync" => {
            RunAction::RegistrySync(url.clone())
        }
        [command, sub] if command == "registry" && sub == "check" => RunAction::RegistryCheck,
        [command, sub, url, version] if command == "registry" && sub == "entry" => {
            RunAction::RegistryEntry(url.clone(), version.clone())
        }
        [command] if command == "search" => RunAction::Search(String::new()),
        [command, query] if command == "search" => RunAction::Search(query.clone()),
        [command, name] if command == "info" => RunAction::Info(name.clone()),
        [command, git, url, version, requirement]
            if command == "add" && git == "--git" && version == "--version" =>
        {
            RunAction::AddGit {
                url: url.clone(),
                requirement: requirement.clone(),
            }
        }
        [command] if command == "vendor" => RunAction::Vendor,
        [command] if command == "lock" => RunAction::Lock { check: false },
        [command, flag] if command == "fetch" && flag == "--locked" => RunAction::FetchLocked,
        [command] if command == "outdated" => RunAction::Outdated,
        [command] if command == "resolve" => RunAction::ResolvePackages,
        [command, mode, previous]
            if command == "api" && matches!(mode.as_str(), "diff" | "check") =>
        {
            RunAction::ApiDiff {
                previous: previous.into(),
                check: mode == "check",
            }
        }
        [command, name] if command == "update" => RunAction::UpdateGit(name.clone(), None),
        [command, name, flag, version] if command == "update" && flag == "--version" => {
            RunAction::UpdateGit(name.clone(), Some(version.clone()))
        }
        [command, flag] if command == "lock" && flag == "--check" => {
            RunAction::Lock { check: true }
        }
        [command, name] if command == "remove" => RunAction::RemoveDependency(name.clone()),
        [command] if command == "test" => RunAction::TestProject { native: false },
        [command, flag] if command == "test" && flag == "--native" => {
            RunAction::TestProject { native: true }
        }
        [command] if command == "check" => RunAction::CheckProject,
        [command, file] if command == "check" => RunAction::CheckFile(file.into()),
        [command] if command == "run" => RunAction::RunProject,
        [command] if command == "build" => RunAction::BuildProject(None),
        [command, flag, path] if command == "build" && flag == "-o" => {
            RunAction::BuildProject(Some(path.into()))
        }
        [command] if command == "doc" => RunAction::Doc(None),
        [command, name] if command == "doc" => RunAction::Doc(Some(name.clone())),
        [command] if command == "targets" => RunAction::ListTargets,
        [flag] if flag == "--version" || flag == "-V" => RunAction::ShowVersion,
        [flag] if flag == "--help" || flag == "-h" => RunAction::ShowHelp,
        [] => RunAction::StartRepl,
        [file_name] if file_name.ends_with(".kl") => {
            RunAction::EvaluateFile(PathBuf::from(file_name))
        }
        [flag, file_name] if flag == "-f" => RunAction::EvaluateFile(PathBuf::from(file_name)),
        [flag, expression] if flag == "-e" => RunAction::EvaluateExpression(expression.clone()),
        [command, file_name] if command == "run" => {
            RunAction::EvaluateFile(PathBuf::from(file_name))
        }
        [command, input, output_flag, output] if command == "build" && output_flag == "-o" => {
            RunAction::BuildFile {
                input: PathBuf::from(input),
                output: PathBuf::from(output),
            }
        }
        _ => return Err(CommandLineError::Usage),
    };
    config.gc_generational = gc_mode.unwrap_or(
        matches!(
            action,
            RunAction::BuildFile { .. } | RunAction::BuildProject(_)
        ) && !c_backend
            && !llvm_backend
            && !gc_poison
            && (explicit_target || NativeTarget::host().is_some()),
    );
    config.gc_generational_explicit = gc_mode == Some(true);

    Ok(ParsedCommand {
        action,
        config,
        script_args,
    })
}

pub fn usage() -> String {
    format!(
        "Usage: klassic [--deny-trust] [--warn-trust] [--target <target>] \
         (-f <fileName> | -e <expression> | run <fileName> | <fileName> | \
         build <fileName> -o <output> | targets) [-- <script args>...]\n\
     \nProjects\n\
     \x20 klassic new [--lib] <directory>       Create an application or library\n\
     \x20 klassic run [-- <args>...]            Run the application\n\
     \x20 klassic check [file.kl]               Type-check without running user code\n\
     \x20 klassic build [-o <output>]           Build a native executable\n\
     \x20 klassic test [--native]               Run tests under tests/\n\
     \x20 klassic doc [module]                  Browse library declarations\n\
     \nDependencies\n\
     \x20 klassic add <path>                    Add a local package\n\
     \x20 klassic add <name> --version <range>  Resolve a named dependency\n\
     \x20 klassic add --git <url> --version <range>\n\
     \x20 klassic remove <name>                 Remove a dependency\n\
     \x20 klassic lock [--check]                Record or verify dependencies\n\
     \x20 klassic fetch --locked                Restore pinned Git packages\n\
     \x20 klassic vendor                        Copy dependencies into vendor/\n\
     \nPackage registry\n\
     \x20 klassic registry sync <git>           Download a shared release index\n\
     \x20 klassic registry check                Validate klassic.registry.toml\n\
     \x20 klassic registry entry <git> <version>  Print a release entry\n\
     \x20 klassic search [text]                 Find indexed packages offline\n\
     \x20 klassic info <name>                   List indexed releases and commits\n\
     \nVersions and releases\n\
     \x20 klassic outdated                      Compare current, allowed and latest versions\n\
     \x20 klassic resolve                       Solve shared version requirements\n\
     \x20 klassic update <name> [--version <range>]\n\
     \x20 klassic api diff <previous-dir>       Compare library declarations\n\
     \x20 klassic api check <previous-dir>      Verify the release version bump\n\n\
     Options:\n\
       --deny-trust       : reject programs that depend on trusted proofs\n\
       --warn-trust       : warn when trusted proofs are used\n\
       --target <target>  : native build target (supported: {})\n\
       --backend c        : `build` emits a portable C translation unit instead of an ELF executable\n\
       --backend llvm     : `build` emits LLVM IR and compiles it with clang (>= 15); an .ll output writes the IR\n\
       --gc=<mode>        : legacy or generational (default for direct native builds)\n\
       --gc-pre-touch     : touch the direct generational heap at startup\n\
       --gc-large-pages=off|try|required : use Linux 2 MiB huge pages for the direct generational heap\n\
       --gc-log-format=text|json : enable GC logging (JSON requires generational GC)\n\
       --gc-verify        : validate generational heap invariants\n\
       --gc-poison        : force slow field barriers in a direct generational build\n\
       --gc-epoch-stress  : start direct generational GC epochs near their 32-bit wrap (diagnostic)\n\
       --gc-pause-samples : record individual pauses in a direct generational build\n\
       --gc-hard-max=<bytes> : generational heap size; direct builds accept 33554432 (32 MiB)\n\
                          to 2147483648 (2 GiB) and default to 192 MiB\n\
       --gc-soft-max=<bytes> : start concurrent marking earlier to stay below this size\n\
                          (at most the hard max)\n\
       --gc-uncommit-delay-ms=<ms> : return free pages idle this long to the OS\n\
       --gc-min-heap=<bytes> : committed heap that uncommit keeps (at most the soft max)\n\
       --gc-assume-live-bytes=<bytes> : report when a GC trace exceeds this live footprint\n\
       --gc-assume-young-bytes-per-ms=<rate> : report when the Young refill rate exceeds this bound\n\
       --gc-assume-allocation-bytes-per-ms=<rate> : report when total heap allocation exceeds this rate\n\
       <fileName>         : read a program from <fileName> and execute it\n\
       run <fileName>     : same as <fileName>; pairs naturally with `-- <args>`\n\
       -e <expression>    : evaluate <expression>\n\
       build <fileName> -o <output>: compile <fileName> to a native executable \
for the detected host (or for an explicit --target); the portable C backend \
covers hosts and constructs the direct backends do not handle yet\n\
       targets            : list known native targets and their support status\n\
       --                 : separates klassic flags from arguments visible to \
the user script via CommandLine#args()\n",
        NativeTarget::supported_names_csv()
    )
}

/// Render the error that the driver should print on stderr before
/// exiting with a non-zero status.
pub fn render_command_line_error(error: &CommandLineError) -> String {
    match error {
        CommandLineError::Usage => usage(),
        CommandLineError::MissingTargetArgument => {
            format!("error: --target requires an argument\n{}", usage())
        }
        CommandLineError::UnknownBackend(argument) if argument.is_empty() => {
            format!("error: --backend requires an argument\n{}", usage())
        }
        CommandLineError::UnknownBackend(argument) => format!(
            "error: unknown backend '{argument}'\n  help: supported backends: c (and the default direct ELF backend)\n"
        ),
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
        CommandLineError::InvalidGcOption(argument) => {
            format!("error: invalid GC option value in '{argument}'\n")
        }
    }
}

#[cfg(test)]
mod tests {
    use klassic_native::NativeTarget;

    use super::{
        CommandLineError, RunAction, parse_command_line, render_command_line_error, usage,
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
            RunAction::BuildFile { input, output } => {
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
            ("x86_64-pc-windows-msvc", NativeTarget::WindowsX86_64),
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
                RunAction::BuildFile { input, output } => {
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
            RunAction::BuildFile { input, output } => {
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
            "aarch64-unknown-linux-gnu".to_string(),
            "sample.kl".to_string(),
            "-o".to_string(),
            "sample".to_string(),
        ];
        match parse_command_line(&args).unwrap_err() {
            CommandLineError::PlannedTarget { argument, planned } => {
                assert_eq!(argument, "aarch64-unknown-linux-gnu");
                assert_eq!(planned.triple, "aarch64-unknown-linux-gnu");
                assert_eq!(planned.tier, 1);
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
    fn expression_invocation_without_separator_has_no_script_args() {
        let args = vec!["-e".to_string(), "1 + 2".to_string()];
        let parsed = parse_command_line(&args).expect("expression invocation should parse");
        assert!(parsed.script_args.is_empty());
    }
}
