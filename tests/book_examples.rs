//! Every Klassic example printed in the Book has to run.
//!
//! The Book is the first thing a reader copies from, so a block that does not
//! run as printed is a defect even when the surrounding prose is right. Four
//! blocks were once missing the `import` line they needed, which nothing
//! caught because nothing ran them.
//!
//! Blocks tagged ```klassic or ```kl are run. A block whose info string is
//! ```klassic,norun or ```kl,norun is extracted but not run --
//! for programs that need arguments or stdin to mean anything. Every other
//! block must build natively and exit zero.
//!
//! `KNOWN_NATIVE_GAPS` lists blocks the native compiler cannot build yet
//! (they ran under the former evaluator). Those must still fail, so the list
//! shrinks as soon as one starts working.

use std::path::{Path, PathBuf};
use std::process::Command;
use std::time::{SystemTime, UNIX_EPOCH};

fn klassic_bin() -> &'static str {
    env!("CARGO_BIN_EXE_klassic")
}

fn book_src() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("docs")
        .join("book")
        .join("src")
}

/// Every `.md` under the Book's source directory, in a stable order.
fn markdown_files(root: &Path) -> Vec<PathBuf> {
    let mut found = Vec::new();
    let mut stack = vec![root.to_path_buf()];
    while let Some(dir) = stack.pop() {
        let Ok(entries) = std::fs::read_dir(&dir) else {
            continue;
        };
        for entry in entries.flatten() {
            let path = entry.path();
            if path.is_dir() {
                stack.push(path);
            } else if path.extension().is_some_and(|ext| ext == "md") {
                found.push(path);
            }
        }
    }
    found.sort();
    found
}

struct Block {
    file: String,
    index: usize,
    run: bool,
    source: String,
}

/// Fenced blocks whose info string is `klassic` or `kl`, optionally with a
/// comma modifier such as `,norun`.
fn klassic_blocks(text: &str, file: &str) -> Vec<Block> {
    let mut blocks = Vec::new();
    let mut lines = text.lines();
    let mut index = 0;
    while let Some(line) = lines.next() {
        let Some(info) = line.strip_prefix("```") else {
            continue;
        };
        let info = info.trim();
        let is_klassic = info == "klassic" || info.starts_with("klassic,");
        let is_kl = info == "kl" || info.starts_with("kl,");
        if !is_klassic && !is_kl {
            continue;
        }
        let mut source = String::new();
        for body in lines.by_ref() {
            if body.trim_end() == "```" {
                break;
            }
            source.push_str(body);
            source.push('\n');
        }
        blocks.push(Block {
            file: file.to_string(),
            index,
            run: !info.contains("norun"),
            source,
        });
        index += 1;
    }
    blocks
}

/// Book blocks (`page#index`) the native compiler does not handle yet.
const KNOWN_NATIVE_GAPS: &[&str] = &[
    "reference/stdlib-modules.md#1",
    "reference/stdlib-modules.md#2",
    "reference/stdlib-modules.md#3",
    "reference/stdlib-modules.md#4",
    "reference/stdlib-modules.md#6",
    "reference/stdlib-modules.md#7",
    "reference/stdlib-modules.md#14",
    "reference/stdlib-modules.md#19",
    "reference/stdlib-modules.md#20",
    "introduction.md#0",
    "reference/pending-builtins.md#0",
    "reference/pending-builtins.md#1",
    "tour/collections.md#6",
    "tour/collections.md#8",
    "tour/strings.md#4",
    "tour/strings.md#7",
    "tour/strings.md#8",
];

/// Further gaps of the x86_64 backend (ELF and PE) that the separate AArch64
/// backend already builds.
const X86_64_ONLY_NATIVE_GAPS: &[&str] = &[
    "tour/strings.md#6",
    "reference/stdlib-modules.md#16",
    "reference/stdlib-modules.md#28",
    "reference/stdlib-modules.md#30",
    "reference/stdlib-modules.md#31",
];

/// Further gaps of the Linux ELF output that the Windows PE output (same
/// x86_64 code generator, different OS layer) already builds. The AArch64
/// list repeats entries that also fail there.
const LINUX_ONLY_NATIVE_GAPS: &[&str] = &["tour/strings.md#5"];

/// Further gaps of the AArch64 backend (Mach-O) that the x86_64 backend
/// already builds.
const AARCH64_ONLY_NATIVE_GAPS: &[&str] = &[
    "tour/strings.md#5",
    "tour/cleanup.md#0",
    "tour/collections.md#3",
    "tour/collections.md#7",
    "tour/collections.md#10",
    "tour/functions.md#5",
    "tour/records.md#3",
    "reference/stdlib-modules.md#9",
    "reference/stdlib-modules.md#10",
    "reference/stdlib-modules.md#11",
    "reference/stdlib-modules.md#15",
    "reference/stdlib-modules.md#21",
    "reference/stdlib-modules.md#22",
    "reference/stdlib-modules.md#23",
    "reference/stdlib-modules.md#24",
];

fn is_known_native_gap(id: &str) -> bool {
    KNOWN_NATIVE_GAPS.contains(&id)
        || (cfg!(target_arch = "x86_64") && X86_64_ONLY_NATIVE_GAPS.contains(&id))
        || (cfg!(target_arch = "aarch64") && AARCH64_ONLY_NATIVE_GAPS.contains(&id))
        || (cfg!(target_os = "linux") && LINUX_ONLY_NATIVE_GAPS.contains(&id))
}

#[test]
fn every_book_example_runs() {
    let root = book_src();
    let mut blocks = Vec::new();
    for path in markdown_files(&root) {
        let text = std::fs::read_to_string(&path).expect("book page should be readable");
        let name = path
            .strip_prefix(&root)
            .unwrap_or(&path)
            .to_string_lossy()
            .to_string();
        blocks.extend(klassic_blocks(&text, &name));
    }

    assert!(
        blocks.len() >= 30,
        "expected the Book to carry Klassic examples, found {}",
        blocks.len()
    );

    let stamp = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("clock should be after the epoch")
        .as_nanos();
    let dir = std::env::temp_dir().join(format!("klassic-book-examples-{stamp}"));
    std::fs::create_dir_all(&dir).expect("temp directory should be creatable");

    let mut failures = Vec::new();
    let mut fixed = Vec::new();
    for block in &blocks {
        if !block.run {
            continue;
        }
        let stem = block.file.replace(['/', '\\', '.'], "_");
        let path = dir.join(format!("{stem}_{}.kl", block.index));
        std::fs::write(&path, &block.source).expect("example should be writable");
        let output = Command::new(klassic_bin())
            .arg(&path)
            .current_dir(&dir)
            .output()
            .expect("klassic should run");
        let id = format!("{}#{}", block.file.replace('\\', "/"), block.index);
        if is_known_native_gap(&id) {
            if output.status.success() {
                fixed.push(id);
            }
            continue;
        }
        if !output.status.success() {
            let stderr = String::from_utf8_lossy(&output.stderr);
            let stdout = String::from_utf8_lossy(&output.stdout);
            let detail = if stderr.trim().is_empty() {
                stdout.trim().to_string()
            } else {
                stderr.trim().to_string()
            };
            failures.push(format!(
                "{}#{}: {}",
                block.file,
                block.index,
                detail.lines().next().unwrap_or("(no output)")
            ));
        }
    }

    let _ = std::fs::remove_dir_all(&dir);
    assert!(
        fixed.is_empty(),
        "these Book examples run now; remove them from KNOWN_NATIVE_GAPS:\n{}",
        fixed.join("\n")
    );
    assert!(
        failures.is_empty(),
        "Book examples that do not run as printed:\n{}",
        failures.join("\n")
    );
}
