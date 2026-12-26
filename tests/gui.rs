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

#[test]
fn gui_programs_build_for_every_target() {
    std::thread::scope(|threads| {
        for target in [
            "x86_64-unknown-linux-gnu",
            "aarch64-unknown-linux-gnu",
            "x86_64-pc-windows-msvc",
            "aarch64-apple-darwin",
        ] {
            threads.spawn(move || {
                for source in [
                    "tests/gui/widgets.kl",
                    "tests/gui/forms.kl",
                    "tests/gui/fields.kl",
                    "tests/gui/printing.kl",
                    "tests/gui/moving.kl",
                    "tests/gui/tray.kl",
                    "tests/gui/rich.kl",
                    "tests/gui/rows.kl",
                    "examples/gui_counter.kl",
                    "examples/gui_notes.kl",
                    "examples/gui_gallery.kl",
                    "examples/gui_editor.kl",
                    "examples/gui_sketch.kl",
                    "examples/gui_expenses.kl",
                ] {
                    build(source, target);
                }
            });
        }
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
    for program in ["widgets", "forms", "fields", "printing", "moving", "tray"] {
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
            assert_eq!(
                String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
                expected,
                "{program} {flags:?}\n{stderr}"
            );
            assert!(output.status.success(), "{program} {flags:?}\n{stderr}");
        }
    }
    let _ = fs::remove_dir_all(&settings);
}
