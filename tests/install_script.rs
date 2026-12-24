//! `install.sh`, with a directory in the place of the releases.
#![cfg(any(
    all(
        target_os = "linux",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ),
    all(target_os = "macos", target_arch = "aarch64")
))]

use std::fs;
use std::path::Path;
use std::process::Command;

fn run(command: &mut Command) -> (bool, String) {
    let output = command.output().expect("command should start");
    let text = [output.stdout, output.stderr].concat();
    (
        output.status.success(),
        String::from_utf8_lossy(&text).into_owned(),
    )
}

#[test]
fn installs_only_what_has_the_checksum_of_the_release() {
    let root = std::env::temp_dir().join(format!("klassic-install-{}", std::process::id()));
    let release = root.join("releases/v99.0.0");
    fs::create_dir_all(&release).expect("directory should be created");
    let target = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", _) => "aarch64-apple-darwin".to_owned(),
        (_, arch) => format!("{arch}-unknown-linux-musl"),
    };
    let archive = format!("klassic-v99.0.0-{target}.tar.gz");
    let compiler = Path::new(env!("CARGO_BIN_EXE_klassic"));
    let (packed, text) = run(Command::new("tar")
        .arg("czf")
        .arg(release.join(&archive))
        .arg("-C")
        .arg(compiler.parent().expect("directory of the compiler"))
        .arg("klassic"));
    assert!(packed, "{text}");
    let install = || {
        run(Command::new("sh")
            .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("install.sh"))
            .env("KLASSIC_VERSION", "v99.0.0")
            .env("KLASSIC_HOME", root.join("home"))
            .env(
                "KLASSIC_DOWNLOAD_URL",
                format!("file://{}", root.join("releases").display()),
            ))
    };
    let sums = |sum: &str| {
        fs::write(
            release.join("SHA256SUMS"),
            format!("{}  other.tar.gz\n{sum}  {archive}\n", "1".repeat(64)),
        )
        .expect("checksums should write");
    };
    let installed = || {
        fs::read_dir(root.join("home/bin"))
            .expect("directory should be there")
            .map(|entry| entry.expect("entry").file_name())
            .collect::<Vec<_>>()
    };

    let (good, text) = install();
    assert!(
        !good && text.contains("cannot download the checksums"),
        "{text}"
    );
    sums(&"0".repeat(64));
    let (good, text) = install();
    assert!(
        !good && text.contains("does not have the checksum"),
        "{text}"
    );
    assert!(installed().is_empty(), "{:?}", installed());

    let (_, sum) = run(Command::new("sh")
        .arg("-c")
        .arg("sha256sum \"$0\" 2>/dev/null || shasum -a 256 \"$0\"")
        .arg(release.join(&archive)));
    sums(&sum[..64]);
    // The second time it replaces the first.
    for _ in 0..2 {
        let (good, text) = install();
        assert!(good && text.contains("installed: klassic "), "{text}");
        assert_eq!(installed(), ["klassic"]);
    }
    let _ = fs::remove_dir_all(&root);
}
