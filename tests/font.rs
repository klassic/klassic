//! Text outlines are also available in a CLI process without a GUI.
#![cfg(any(
    target_os = "linux",
    all(target_os = "windows", target_arch = "x86_64"),
    all(target_os = "macos", target_arch = "aarch64")
))]

use std::{fs, process::Command};

#[test]
#[cfg_attr(
    target_os = "linux",
    ignore = "requires PangoCairo and a sans-serif font"
)]
fn offline_text_keeps_the_counter_and_moves_the_baseline() {
    for flags in [&[][..], &["--gc-stress", "--gc-verify"]] {
        let binary = std::env::temp_dir().join(format!(
            "klassic-font-{}-{}.exe",
            std::process::id(),
            flags.len()
        ));
        let built = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(flags)
            .args(["build", "tests/font.kl", "-o"])
            .arg(&binary)
            .output()
            .expect("build outlines");
        assert!(
            built.status.success(),
            "{}",
            String::from_utf8_lossy(&built.stderr)
        );
        let run = Command::new(&binary)
            .env_remove("DISPLAY")
            .env_remove("WAYLAND_DISPLAY")
            .output()
            .expect("run offline");
        let _ = fs::remove_file(binary);
        assert!(
            run.status.success(),
            "{flags:?}: {}{}",
            String::from_utf8_lossy(&run.stdout),
            String::from_utf8_lossy(&run.stderr)
        );
        assert_eq!(run.stdout, b"ok\n");
    }
}
