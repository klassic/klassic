//! `klassic check`, `klassic test` and `klassic fmt`: commands over many files.

use std::fmt::Write as _;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

use klassic_native::{COVERAGE_VARIABLE, NativeCompilerConfig};
use klassic_span::SourceFile;
use klassic_syntax::{Expr, format::format_source, parse_source};

use crate::cache::Wanted;
use crate::coverage::Coverage;
use crate::in_order::{all_processors, in_order};
use crate::{
    Compiled, TemporaryExecutable, compile_or_find, find_user_modules, load_program, read_program,
};

/// Tells a program built by `klassic test` which of its tests to run.
const TEST_VARIABLE: &str = "KLASSIC_TEST";

/// How `std.test` reports a check that did not hold. It goes on after one, so
/// the program's exit status does not show it.
const FAILED_CHECK: &str = "[FAIL] ";

/// Report the errors of `paths`.
pub fn check(paths: &[PathBuf], config: NativeCompilerConfig) -> Result<(), u8> {
    let mut failed = false;
    in_order(
        compiler_threads(&config),
        &source_files(paths)?,
        |path| {
            let text = load_program(path)?;
            Ok(build(Wanted::Problems, path, &text, config))
        },
        |_, checked: Result<Compiled, String>| {
            failed |= checked.map_err(report)?.report().is_err();
            Ok(())
        },
    )?;
    if failed { Err(1) } else { Ok(()) }
}

/// Run the `@test` functions of `paths`, each in a process of its own: all, or
/// those with `wanted` in their name. With `measure`, say which lines have run.
pub fn test(
    paths: &[PathBuf],
    wanted: Option<&str>,
    measure: bool,
    config: NativeCompilerConfig,
    args: &[String],
) -> Result<(), u8> {
    let mut passed = 0usize;
    let mut failed = 0usize;
    let mut broken = 0usize;
    let mut coverage = if measure {
        Some(Coverage::new()?)
    } else {
        None
    };
    let files = source_files(paths)?;
    let is_wanted = |name: &String| wanted.is_none_or(|wanted| name.contains(wanted));
    let prepare = |path: &PathBuf| -> Result<Option<TestProgram>, String> {
        let text = load_program(path)?;
        if !text.contains("@test") {
            return Ok(None);
        }
        let tests = match test_names(path, &text) {
            Some(tests) if !tests.iter().any(is_wanted) => return Ok(None),
            Some(tests) => tests,
            None => Vec::new(), // Building it reports the syntax error.
        };
        let program = with_test_calls(&text, &tests);
        // Programs that measure count together, so they are built in turn.
        let compiled = (!measure).then(|| build(Wanted::Executable, path, &program, config));
        Ok(Some(TestProgram {
            last_line: text.split('\n').count(),
            tests,
            program,
            compiled,
        }))
    };
    in_order(
        compiler_threads(&config),
        &files,
        prepare,
        |path, prepared| {
            let Some(TestProgram {
                last_line,
                tests,
                program,
                compiled,
            }) = prepared.map_err(report)?
            else {
                return Ok(());
            };
            println!("{}", path.display());
            let built = match (compiled, &mut coverage) {
                (Some(compiled), _) => compiled.report(),
                (None, Some(coverage)) => coverage.build(path, &program, last_line, config),
                (None, None) => unreachable!("only a program that measures is not built yet"),
            };
            let Ok(bytes) = built else {
                broken += 1;
                println!("  FAIL  does not compile");
                return Ok(());
            };
            let executable = TemporaryExecutable::write(&bytes)?;
            let is_added = |line: &str| {
                line.strip_prefix(&format!("  at {}:", path.display()))
                    .and_then(|place| place.split(':').next()?.parse::<usize>().ok())
                    .is_some_and(|line| line > last_line)
            };
            for (index, name) in tests.iter().enumerate() {
                if !is_wanted(name) {
                    continue;
                }
                match run_test(&executable, index, coverage.as_ref(), args)? {
                    None => {
                        passed += 1;
                        println!("  ok    {name}");
                    }
                    Some(output) => {
                        failed += 1;
                        println!("  FAIL  {name}");
                        for line in output.lines().filter(|line| !is_added(line)) {
                            println!("        {line}");
                        }
                    }
                }
            }
            if let Some(coverage) = &mut coverage {
                coverage.read_hits()?;
            }
            Ok(())
        },
    )?;
    if passed + failed + broken == 0 {
        match wanted {
            Some(wanted) => eprintln!("error: no `@test` function has `{wanted}` in its name"),
            None => eprintln!("error: no `@test` functions found"),
        }
        return Err(1);
    }
    let mut summary = format!("{passed} passed, {failed} failed");
    if broken > 0 {
        let files = if broken == 1 { "file does" } else { "files do" };
        let _ = write!(summary, ", {broken} {files} not compile");
    }
    println!("{summary}");
    if let Some(coverage) = coverage {
        coverage.report(&files);
    }
    if failed + broken == 0 { Ok(()) } else { Err(1) }
}

/// Lay out `paths` in the standard way. With `only_check`, name the files
/// that are not and fail if there are any.
pub fn format(paths: &[PathBuf], only_check: bool) -> Result<(), u8> {
    let mut failed = false;
    for path in source_files(paths)? {
        let report = |error| {
            eprintln!("{}: {error}", path.display());
            1
        };
        let written = std::fs::read_to_string(&path).map_err(report)?;
        let source = SourceFile::new(path.display().to_string(), read_program(&path)?);
        let mut text = match format_source(&source) {
            Ok(text) => text,
            Err(error) => {
                eprintln!("{}", error.render_with_excerpt(&source));
                failed = true;
                continue;
            }
        };
        if written.starts_with("#!") {
            text.replace_range(..2, "#!");
        }
        if text == written {
            continue;
        }
        println!("{}", path.display());
        if only_check {
            failed = true;
        } else {
            std::fs::write(&path, text).map_err(report)?;
        }
    }
    if failed { Err(1) } else { Ok(()) }
}

/// Validate the whole migration first. In particular, never leave a project
/// half converted because a public signature needs a type annotation.
pub fn migrate_exports(paths: &[PathBuf]) -> Result<(), u8> {
    let mut changes = Vec::new();
    for path in source_files(paths)? {
        let name = path.display().to_string();
        let written = std::fs::read_to_string(&path).map_err(|e| report(format!("{name}: {e}")))?;
        let shebang = written.starts_with("#!");
        let source = SourceFile::new(&name, crate::strip_shebang(written));
        let Some(mut candidate) = klassic_syntax::migrate::explicit_exports(&source)
            .map_err(|e| report(e.render_with_excerpt(&source)))?
        else {
            continue;
        };
        let after = SourceFile::new(&name, candidate.as_str());
        candidate = format_source(&after).map_err(|e| {
            report(format!("{}\nAdd any missing public types to the original module and retry. No files changed.", e.render_with_excerpt(&after)))
        })?;
        if shebang {
            candidate.replace_range(..2, "#!");
        }
        changes.push((path, candidate));
    }
    for (path, text) in changes {
        std::fs::write(&path, text).map_err(|e| report(format!("{}: {e}", path.display())))?;
        println!("{}", path.display());
    }
    Ok(())
}

/// The report about trusted proofs is written while compiling, and those of
/// several programs must not mix.
fn compiler_threads(config: &NativeCompilerConfig) -> usize {
    if config.warn_trust {
        1
    } else {
        all_processors()
    }
}

fn report(error: String) -> u8 {
    eprintln!("{error}");
    1
}

/// A file with tests, and the program that runs them.
struct TestProgram {
    /// The calls of the tests come behind it and are not in the file.
    last_line: usize,
    tests: Vec<String>,
    program: String,
    compiled: Option<Compiled>,
}

fn build(wanted: Wanted, path: &Path, text: &str, config: NativeCompilerConfig) -> Compiled {
    match find_user_modules(path, text) {
        Ok(modules) => {
            let name = path.display().to_string();
            compile_or_find(wanted, &name, text, &modules, config)
        }
        Err(error) => Compiled::failed(error),
    }
}

/// The names of the `@test` functions in `text`, or `None` if it has a syntax
/// error.
fn test_names(path: &Path, text: &str) -> Option<Vec<String>> {
    let source = SourceFile::new(path.display().to_string(), text);
    let expressions = match parse_source(&source).ok()? {
        Expr::Block { expressions, .. } => expressions,
        single => vec![single],
    };
    Some(
        expressions
            .into_iter()
            .filter_map(|expression| match expression {
                Expr::DefDecl { name, details, .. } if details.test => Some(name),
                _ => None,
            })
            .collect(),
    )
}

/// The program `text`, which ends by calling the test it is asked for. The
/// calls come last, so everything before keeps its line number.
fn with_test_calls(text: &str, tests: &[String]) -> String {
    let mut program = format!("{text}\n");
    for (index, name) in tests.iter().enumerate() {
        let _ = writeln!(
            program,
            "if(Environment#get(\"{TEST_VARIABLE}\") == \"{index}\") {{ {name}(); () }}"
        );
    }
    program
}

/// What a test had to say if it failed.
fn run_test(
    executable: &TemporaryExecutable,
    index: usize,
    coverage: Option<&Coverage>,
    args: &[String],
) -> Result<Option<String>, u8> {
    let mut command = Command::new(&executable.0);
    if let Some(coverage) = coverage {
        command.env(COVERAGE_VARIABLE, coverage.hits_file());
    }
    let output = command
        .args(args)
        .env(TEST_VARIABLE, index.to_string())
        .stdin(Stdio::null())
        .output()
        .map_err(|error| {
            eprintln!("error: failed to run the compiled program: {error}");
            1
        })?;
    let errors = String::from_utf8_lossy(&output.stderr);
    if output.status.success() && !errors.lines().any(|line| line.starts_with(FAILED_CHECK)) {
        return Ok(None);
    }
    let mut said = format!("{}{errors}", String::from_utf8_lossy(&output.stdout));
    if errors.is_empty() {
        let _ = writeln!(said, "{}", output.status);
    }
    Ok(Some(said))
}

/// The files among `paths` and every `.kl` file in the directories among
/// them, without hidden directories.
pub fn source_files(paths: &[PathBuf]) -> Result<Vec<PathBuf>, u8> {
    let mut files = Vec::new();
    for path in paths {
        if path.is_dir() {
            let before = files.len();
            add_directory(path, &mut files)?;
            files[before..].sort();
        } else {
            files.push(path.clone());
        }
    }
    Ok(files)
}

fn add_directory(directory: &Path, files: &mut Vec<PathBuf>) -> Result<(), u8> {
    let report = |error| {
        eprintln!("{}: {error}", directory.display());
        1
    };
    for entry in std::fs::read_dir(directory).map_err(report)? {
        let entry = entry.map_err(report)?;
        // `./a.kl` is written `a.kl`, the way one would name it.
        let path = match entry.path().strip_prefix(".") {
            Ok(path) => path.to_path_buf(),
            Err(_) => entry.path(),
        };
        // Not through links, which can lead in circles.
        if entry.file_type().map_err(report)?.is_dir() {
            if !entry.file_name().to_string_lossy().starts_with('.') {
                add_directory(&path, files)?;
            }
        } else if path.extension().is_some_and(|extension| extension == "kl") {
            files.push(path);
        }
    }
    Ok(())
}
