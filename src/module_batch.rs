//! Compile independent library roots with one compiler per worker.
//! No worker reads another worker's in-progress output. Each resolves
//! the existing source and binary graph before the publication barrier.
use std::collections::{BTreeMap, HashSet};
use std::path::{Path, PathBuf};

use crate::{
    COMPILER_STACK_BYTES, Compiled, NativeCompilerConfig, Resolved, Wanted, build_output,
    cli::BuildOptions, compile_with_libraries, load_program, modules, ordered_work, packages,
    report,
};

fn compile(
    path: &Path,
    dirs: &[PathBuf],
    mut options: BuildOptions,
    config: NativeCompilerConfig,
) -> Result<(Compiled, Vec<PathBuf>), String> {
    // Parallelism belongs to the outer batch. Count this thread as one job.
    options.jobs = Some(1);
    let source = load_program(path)?;
    let name = path.display().to_string();
    let mut inputs = vec![path.to_owned()];
    let mut modules = Vec::new();
    let mut libraries = BTreeMap::new();
    for found in modules::find_for_build(path, &source, options.jobs, dirs)? {
        inputs.push(found.file);
        if let Some(unit) = found.library {
            if !unit.compatible(config) {
                return Err(format!(
                    "module {} was built for a different target or compiler configuration",
                    found.module.path
                ));
            }
            libraries.insert(found.module.path.clone(), unit);
        }
        if !found.module.path.starts_with("std.") {
            modules.push(found.module);
        }
    }
    inputs.extend(packages::source_project_files(&inputs)?);
    inputs.extend(klassic_native::embedded_paths(&name, &source, &modules)?);
    let compiled = compile_with_libraries(
        options,
        Wanted::Module,
        &name,
        &source,
        config,
        Resolved {
            user_modules: &modules,
            libraries: &libraries,
            previous: None,
        },
    );
    Ok((compiled, inputs))
}

pub fn build(
    paths: Vec<PathBuf>,
    dirs: &[PathBuf],
    options: BuildOptions,
    config: NativeCompilerConfig,
    invocation: crate::Invocation,
) -> Result<(), u8> {
    let started = std::time::Instant::now();
    let mut destinations = HashSet::new();
    for path in &paths {
        let parent = path
            .parent()
            .filter(|p| !p.as_os_str().is_empty())
            .unwrap_or(Path::new("."));
        let dir = parent
            .canonicalize()
            .map_err(|e| report(format!("{}: {e}", path.display())))?;
        let output = path.with_extension("klo");
        let key = dir.join(output.file_name().expect("file with extension"));
        #[cfg(windows)]
        let key = key.to_string_lossy().to_lowercase();
        if !destinations.insert(key) {
            return Err(report(format!(
                "duplicate module output {}",
                output.display()
            )));
        }
    }
    let results = ordered_work(
        &paths,
        options.jobs,
        1,
        Some(COMPILER_STACK_BYTES),
        |path| klassic_syntax::build_log::capture(|| compile(path, dirs, options, config)),
    );
    let mut outputs = Vec::new();
    let mut inputs = build_output::Inputs::default();
    let mut failed = false;
    for (path, (result, trace)) in paths.into_iter().zip(results) {
        eprint!("{trace}");
        match result.map_err(report).and_then(|(compiled, sources)| {
            inputs.paths.extend(sources);
            compiled.report()
        }) {
            Ok(bytes) => outputs.push((path.with_extension("klo"), bytes)),
            Err(_) => failed = true,
        }
    }
    if failed {
        return Err(1);
    }
    inputs.paths.sort();
    inputs.paths.dedup();
    let writing = std::time::Instant::now();
    build_output::libraries(outputs, inputs, options.jobs)?;
    if options.timings {
        invocation.report_publication(started, writing);
    }
    Ok(())
}
