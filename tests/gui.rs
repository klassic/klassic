//! `std.gui`.
//!
//! `widgets_answer_the_same_on_every_system` opens real windows. On Linux that
//! needs GTK 3 and a display, so it is ignored there and CI runs it under
//! `xvfb-run cargo test --test gui -- --include-ignored`.

use std::fs;
use std::path::PathBuf;
use std::process::Command;

fn repository(path: &str) -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join(path)
}

/// The programs in `tests/gui` are run on each system by the tests below, so
/// that only the examples are left to be built.
#[test]
fn gui_programs_build_for_every_target() {
    std::thread::scope(|threads| {
        for target in [
            "x86_64-unknown-linux-gnu",
            "x86_64-pc-windows-msvc",
            "aarch64-apple-darwin",
        ] {
            threads.spawn(move || {
                for example in [
                    "counter", "notes", "gallery", "editor", "sketch", "expenses",
                ] {
                    build(&format!("examples/gui_{example}.kl"), target);
                }
            });
        }
        threads.spawn(|| build("examples/gui_gallery.kl", "aarch64-unknown-linux-gnu"));
    });
}

fn build(source: &str, target: &str) {
    let executable = std::env::temp_dir().join(format!(
        "klassic-gui-{}-{target}-{}",
        std::process::id(),
        source.replace(['/', '.'], "-")
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["--target", target, "build"])
        .arg(repository(source))
        .arg("-o")
        .arg(&executable)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&executable);
    assert!(
        output.status.success(),
        "{source} for {target}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[cfg(any(
    target_os = "linux",
    all(target_os = "windows", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64")
))]
#[test]
#[cfg_attr(target_os = "linux", ignore = "needs GTK 3 and a display")]
fn widgets_answer_the_same_on_every_system() {
    // Where the programs remember their windows.
    let settings =
        std::env::temp_dir().join(format!("klassic-gui-settings-{}", std::process::id()));
    fs::create_dir_all(&settings).expect("temporary directory");
    // All of them are run, since some systems are hard to get at.
    let mut failures = Vec::new();
    for program in [
        "widgets",
        "forms",
        "fields",
        "printing",
        "moving",
        "tray",
        "rich",
        "rows",
        "limits",
        "paragraphs",
        "charts",
        "random",
        "random_windows",
    ] {
        let expected = fs::read_to_string(repository(&format!("tests/gui/{program}.out")))
            .expect("fixture should have an expected output")
            .replace("\r\n", "\n");
        for flags in [&[][..], &["--gc-stress", "--gc-verify"]] {
            let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
                .args(flags)
                .arg(repository(&format!("tests/gui/{program}.kl")))
                .env("XDG_CONFIG_HOME", &settings)
                .env("APPDATA", &settings)
                .output()
                .expect("klassic should run");
            let stderr = String::from_utf8_lossy(&output.stderr);
            let printed = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
            if printed != expected || !output.status.success() {
                failures.push(format!(
                    "{program} {flags:?}: {}\n{printed}\n-- expected:\n{expected}\n-- errors:\n{stderr}",
                    output.status
                ));
            }
        }
    }
    let _ = fs::remove_dir_all(&settings);
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}
