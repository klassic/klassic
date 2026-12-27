//! `install.sh` and `install.ps1`, `klassic upgrade` and `klassic vscode`, with
//! a directory in the place of the releases.
#![cfg(any(
    all(
        target_os = "linux",
        any(target_arch = "x86_64", target_arch = "aarch64")
    ),
    all(target_os = "macos", target_arch = "aarch64"),
    all(windows, target_arch = "x86_64")
))]

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const COMPILER: &str = env!("CARGO_BIN_EXE_klassic");
const THIS_RELEASE: &str = concat!("v", env!("CARGO_PKG_VERSION"));

fn run(command: &mut Command) -> (bool, String) {
    let output = command.output().expect("command should start");
    let mut text = [output.stdout, output.stderr].concat();
    if output.status.code().is_none() {
        // Ended by a signal, which says nothing itself.
        text.extend(output.status.to_string().bytes());
    }
    (
        output.status.success(),
        String::from_utf8_lossy(&text).into_owned(),
    )
}

/// A directory for one test, with releases and the home of a user.
struct Place(PathBuf);

impl Place {
    fn new(name: &str) -> Self {
        let root = std::env::temp_dir().join(format!("klassic-{name}-{}", std::process::id()));
        fs::create_dir_all(root.join("home")).expect("directory should be created");
        Self(root)
    }

    fn release(&self, version: &str) -> PathBuf {
        let release = self.0.join("releases").join(version);
        fs::create_dir_all(&release).expect("directory should be created");
        release
    }

    /// This command as the user of this place would run it.
    fn command(&self, program: impl AsRef<std::ffi::OsStr>) -> Command {
        let mut command = Command::new(program);
        let releases = self.0.join("releases").display().to_string();
        let slash = if cfg!(windows) { "/" } else { "" };
        command
            .env("HOME", self.0.join("home"))
            .env("SHELL", "/bin/sh")
            .env_remove("ZDOTDIR")
            .env_remove("XDG_CONFIG_HOME")
            .env(
                "KLASSIC_DOWNLOAD_URL",
                format!("file://{slash}{}", releases.replace('\\', "/")),
            );
        command
    }
}

impl Drop for Place {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn sha256(file: &Path) -> String {
    let content = fs::read(file).expect("file should be there");
    let sum = klassic_native::sha256(&content);
    sum.iter().map(|byte| format!("{byte:02x}")).collect()
}

/// Pack this compiler as release v99.0.0.
fn pack(release: &Path) -> String {
    let compiler = Path::new(COMPILER);
    if cfg!(windows) {
        let archive = "klassic-v99.0.0-x86_64-pc-windows-msvc.zip".to_owned();
        let (packed, text) = run(Command::new("powershell")
            .env_remove("PSModulePath")
            .args(["-NoProfile", "-Command"])
            .arg(format!(
                "Compress-Archive -Path '{}' -DestinationPath '{}'",
                compiler.display(),
                release.join(&archive).display()
            )));
        assert!(packed, "{text}");
        return archive;
    }
    let target = match (std::env::consts::OS, std::env::consts::ARCH) {
        ("macos", _) => "aarch64-apple-darwin".to_owned(),
        (_, arch) => format!("{arch}-unknown-linux-musl"),
    };
    let archive = format!("klassic-v99.0.0-{target}.tar.gz");
    let (packed, text) = run(Command::new("tar")
        .arg("czf")
        .arg(release.join(&archive))
        .arg("-C")
        .arg(compiler.parent().expect("directory of the compiler"))
        .arg("klassic"));
    assert!(packed, "{text}");
    archive
}

fn write_sums(release: &Path, sum: &str, name: &str) {
    let other = "1".repeat(64);
    fs::write(
        release.join("SHA256SUMS"),
        format!("{other}  other.tar.gz\n{sum}  {name}\n"),
    )
    .expect("checksums should write");
}

#[cfg(unix)]
#[test]
fn installs_only_what_has_the_checksum_of_the_release() {
    let place = Place::new("install");
    let release = place.release("v99.0.0");
    let archive = pack(&release);
    let install = || {
        run(place
            .command("sh")
            .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("install.sh"))
            .env("KLASSIC_VERSION", "v99.0.0")
            .env("KLASSIC_HOME", place.0.join("klassic")))
    };
    let installed = || {
        fs::read_dir(place.0.join("klassic/bin"))
            .expect("directory should be there")
            .map(|entry| entry.expect("entry").file_name())
            .collect::<Vec<_>>()
    };

    let (good, text) = install();
    assert!(
        !good && text.contains("cannot download the checksums"),
        "{text}"
    );
    write_sums(&release, &"0".repeat(64), &archive);
    let (good, text) = install();
    assert!(
        !good && text.contains("does not have the checksum"),
        "{text}"
    );
    assert!(installed().is_empty(), "{:?}", installed());
    let profile = place.0.join("home/.profile");
    assert!(!profile.exists());

    write_sums(&release, &sha256(&release.join(&archive)), &archive);
    // The second time it replaces the first.
    for _ in 0..2 {
        let (good, text) = install();
        assert!(good && text.contains("installed: klassic "), "{text}");
        assert_eq!(installed(), ["klassic"]);
    }
    let text = fs::read_to_string(&profile).expect("profile should be written");
    assert_eq!(text.matches("# Klassic").count(), 1, "{text}");
}

/// Runs the installer with these shells, whose files are to give a PATH with
/// the compiler. The archive is small, since `klassic` in it is a script.
#[cfg(unix)]
#[test]
fn puts_the_compiler_on_the_path_of_the_shell() {
    use std::os::unix::fs::PermissionsExt;

    let place = Place::new("path");
    let release = place.release("v0.10.0");
    let system = if cfg!(target_os = "macos") {
        "aarch64-apple-darwin".to_owned()
    } else {
        format!("{}-unknown-linux-musl", std::env::consts::ARCH)
    };
    let packed = place.0.join("packed");
    fs::create_dir_all(&packed).expect("directory should be created");
    let script = packed.join("klassic");
    fs::write(&script, "#!/bin/sh\necho klassic is alive\n").expect("script should write");
    fs::set_permissions(&script, fs::Permissions::from_mode(0o755)).expect("mode should change");
    let (good, text) = run(Command::new("tar")
        .arg("czf")
        .arg(release.join(format!("klassic-v0.10.0-{system}.tar.gz")))
        .arg("-C")
        .arg(&packed)
        .arg("klassic"));
    assert!(good, "{text}");
    let home = place.0.join("home");
    let install = |shell: &str, directory: &str, keep: &str| {
        let (good, text) = run(place
            .command("sh")
            .arg(Path::new(env!("CARGO_MANIFEST_DIR")).join("install.sh"))
            .env("SHELL", shell)
            .env("KLASSIC_NO_MODIFY_PATH", keep)
            .env("KLASSIC_VERSION", "v0.10.0")
            .env("KLASSIC_HOME", place.0.join(directory)));
        assert!(good, "{text}");
        text
    };
    let files = || {
        let mut names: Vec<_> = fs::read_dir(&home)
            .expect("home should be there")
            .map(|entry| {
                entry
                    .expect("entry")
                    .file_name()
                    .into_string()
                    .expect("name")
            })
            .collect();
        names.sort();
        names
    };

    let text = install("/bin/bash", "klassic", "1");
    assert!(text.contains("It is not on your PATH yet"), "{text}");
    assert!(files().is_empty(), "{:?}", files());
    // A shell would read this name as something else.
    let text = install("/bin/bash", "with$name", "");
    assert!(text.contains("It is not on your PATH yet"), "{text}");
    assert!(files().is_empty(), "{:?}", files());

    install("/bin/zsh", "klassic", "");
    assert_eq!(files(), [".zshrc"]);
    install("/usr/bin/fish", "klassic", "");
    let fish = home.join(".config/fish/conf.d/klassic.fish");
    let text = fs::read_to_string(fish).expect("file for fish should be there");
    assert!(text.contains("fish_add_path -g \""), "{text}");

    // An old file without an end of line, which a login shell reads instead
    // of .profile.
    fs::write(home.join(".bash_profile"), "export OLD=1").expect("file should write");
    install("/bin/bash", "klassic", "");
    install("/bin/bash", "klassic", "");
    assert_eq!(files(), [".bash_profile", ".bashrc", ".config", ".zshrc"]);
    // Read twice, it is on the PATH once.
    let (good, text) = run(place.command("sh").arg("-c").arg(
        "PATH=/usr/bin:/bin; . \"$HOME/.bash_profile\"; . \"$HOME/.bashrc\"; . \"$HOME/.zshrc\"
         echo \"$OLD $PATH\"; klassic",
    ));
    let directory = place.0.join("klassic/bin");
    let expected = format!(
        "1 {}:/usr/bin:/bin\nklassic is alive\n",
        directory.display()
    );
    assert!(good && text == expected, "{text}");
}

#[test]
fn upgrades_itself() {
    let place = Place::new("upgrade");
    let release = place.release("v99.0.0");
    let archive = pack(&release);
    write_sums(&release, &sha256(&release.join(&archive)), &archive);
    let directory = place.0.join("klassic").join("bin");
    fs::create_dir_all(&directory).expect("directory should be created");
    let name = format!("klassic{}", std::env::consts::EXE_SUFFIX);
    let klassic = directory.join(&name);
    fs::copy(COMPILER, &klassic).expect("compiler should copy");
    let upgrade = |version: &str| run(place.command(&klassic).args(["upgrade", version]));

    let (good, text) = upgrade(THIS_RELEASE);
    assert!(good && text.contains("is already installed"), "{text}");
    let (good, text) = upgrade("98.0.0");
    assert!(
        !good && text.contains("v98.0.0") && text.contains("error: the installer failed"),
        "{text}"
    );
    // A byte more, to see that the file is another one afterwards.
    let mut old = fs::read(COMPILER).expect("compiler should be there");
    let size = old.len();
    old.push(0);
    // In a new file: macOS remembers the signature of a program that has run by
    // its file, and may kill one that was changed in place.
    fs::remove_file(&klassic).expect("compiler should go");
    fs::write(&klassic, old).expect("compiler should write");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        fs::set_permissions(&klassic, fs::Permissions::from_mode(0o755))
            .expect("compiler should become executable");
    }
    let (good, text) = upgrade("99.0.0");
    assert!(good && text.contains("installed: klassic "), "{text}");
    // On Windows the one that was running stays until the next time.
    let new = fs::metadata(&klassic).expect("compiler should be there");
    assert_eq!(new.len(), size as u64);
    assert!(!place.0.join("home/.profile").exists());

    let (good, text) = run(place.command(COMPILER).arg("upgrade"));
    assert!(!good && text.contains("in the way it came"), "{text}");
}

#[test]
fn puts_the_extension_into_an_editor() {
    let place = Place::new("vscode");
    let release = place.release(THIS_RELEASE);
    let extension = release.join("klassic-vscode.vsix");
    fs::write(&extension, "an extension").expect("extension should write");
    let editors = place.0.join("editors");
    fs::create_dir_all(&editors).expect("directory should be created");
    if cfg!(windows) {
        fs::write(editors.join("codium.cmd"), "@echo editor %*\r\n")
    } else {
        fs::write(editors.join("codium"), "#!/bin/sh\necho editor \"$@\"\n")
    }
    .expect("editor should write");
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let mode = fs::Permissions::from_mode(0o755);
        fs::set_permissions(editors.join("codium"), mode).expect("mode should change");
    }
    let path = std::env::join_paths(
        std::iter::once(editors.clone()).chain(std::env::split_paths(
            &std::env::var_os("PATH").expect("PATH"),
        )),
    )
    .expect("PATH should join");
    let install = || {
        run(place
            .command(COMPILER)
            .env("PATH", &path)
            .args(["vscode", "codium"]))
    };

    write_sums(&release, &"0".repeat(64), "klassic-vscode.vsix");
    let (good, text) = install();
    assert!(
        !good && text.contains("does not have the checksum") && !text.contains("editor --"),
        "{text}"
    );
    write_sums(&release, &sha256(&extension), "klassic-vscode.vsix");
    let (good, text) = install();
    // `%*` of a .cmd still has the quotes around the path.
    let text = text.replace('"', "");
    assert!(
        good && text.contains("editor --install-extension ")
            && text.contains("klassic-vscode.vsix --force"),
        "{text}"
    );
}
