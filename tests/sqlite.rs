//! `std.sqlite`, with the SQLite of the system.

use std::path::PathBuf;
use std::process::Command;

#[test]
fn a_program_keeps_its_data_in_a_file() {
    let sources = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/sqlite");
    let expected = include_str!("sqlite/client.out").replace("\r\n", "\n");
    let modes: &[&[&str]] = &[&[], &["--gc-stress", "--gc-verify"], &["--gc=legacy"]];
    for (index, flags) in modes.iter().enumerate() {
        let directory =
            std::env::temp_dir().join(format!("klassic-sqlite-{}-{index}", std::process::id()));
        std::fs::create_dir_all(&directory).expect("a directory");
        let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(*flags)
            .arg(sources.join("client.kl"))
            .arg(directory.join("データ.db"))
            .current_dir(&directory)
            .output()
            .expect("klassic should run");
        let _ = std::fs::remove_dir_all(&directory);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(
            String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
            expected,
            "{flags:?}\n{stderr}"
        );
        assert!(output.status.success(), "{flags:?}\n{stderr}");
    }
}
