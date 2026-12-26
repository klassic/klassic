//! `klassic upgrade`, which replaces this compiler by a newer release, and
//! `klassic vscode`, which puts the extension of this release into the editors
//! that are here.

use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const RELEASES: &str = "https://github.com/klassic/klassic/releases/download";
const THIS_RELEASE: &str = concat!("v", env!("CARGO_PKG_VERSION"));
const EXTENSION: &str = "klassic-vscode.vsix";
const INSTALLER: &str = if cfg!(windows) {
    include_str!("../install.ps1")
} else {
    include_str!("../install.sh")
};

/// How a klassic at this place is replaced: by the installer, which is told
/// the directory above `bin`, or else in the way that the message says.
fn installation(program: &Path) -> Result<&Path, String> {
    let is_below = |name: &str| program.iter().any(|part| part.eq_ignore_ascii_case(name));
    let other = if is_below("Cellar") {
        "brew upgrade klassic"
    } else if is_below("scoop") {
        "scoop update klassic"
    } else if is_below(".cargo") {
        "cargo install --git https://github.com/klassic/klassic"
    } else {
        let directory = program.parent();
        return directory
            .filter(|directory| directory.ends_with("bin"))
            .and_then(Path::parent)
            .ok_or_else(|| {
                format!(
                    "{} was not put there by the installer of Klassic\n  help: replace it in the way it came, or see https://klassic.github.io/klassic/getting-started/install.html",
                    program.display()
                )
            });
    };
    Err(format!(
        "{} belongs to another program\n  help: use `{other}`",
        program.display()
    ))
}

/// Install the newest release, or this one, in the place of this program.
pub fn upgrade(version: Option<&str>) -> Result<(), String> {
    let mut program =
        env::current_exe().map_err(|error| format!("cannot find this program: {error}"))?;
    // On Windows this would turn C:\ into \\?\C:\, which few programs read.
    if !cfg!(windows) {
        program = program.canonicalize().unwrap_or(program);
    }
    let home = installation(&program)?;
    let scratch = Scratch::new()?;
    let mut installer = if cfg!(windows) {
        let script = scratch.0.join("install.ps1");
        fs::write(&script, INSTALLER)
            .map_err(|error| format!("cannot write {}: {error}", script.display()))?;
        let mut command = Command::new("powershell");
        command.args(["-NoProfile", "-ExecutionPolicy", "Bypass", "-File"]);
        command.arg(script);
        // The modules of PowerShell 7, if it is what we were started from,
        // do not work in the one that every Windows has.
        command.env_remove("PSModulePath");
        command
    } else {
        let mut command = Command::new("sh");
        command.args(["-c", INSTALLER]);
        command
    };
    installer
        .env("KLASSIC_HOME", home)
        .env("KLASSIC_CURRENT", THIS_RELEASE)
        .env("KLASSIC_NO_MODIFY_PATH", "1");
    if let Some(version) = version {
        let number = version.strip_prefix('v').unwrap_or(version);
        installer.env("KLASSIC_VERSION", format!("v{number}"));
    }
    succeed(&mut installer, "the installer")
}

/// A directory that is gone when the work is done.
struct Scratch(PathBuf);

impl Scratch {
    fn new() -> Result<Self, String> {
        let path = env::temp_dir().join(format!("klassic-setup-{}", std::process::id()));
        // Fails if somebody else has made it.
        fs::create_dir(&path)
            .map_err(|error| format!("cannot create {}: {error}", path.display()))?;
        Ok(Self(path))
    }
}

impl Drop for Scratch {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn succeed(command: &mut Command, name: &str) -> Result<(), String> {
    match command.status() {
        Ok(status) if status.success() => Ok(()),
        Ok(_) => Err(format!("{name} failed")),
        Err(error) => Err(format!("cannot start {name}: {error}")),
    }
}

/// The commands of Visual Studio Code and of editors made from it, with the
/// places where they are when they are not in PATH: applications of macOS, and
/// directories of programs on Windows.
const EDITORS: [(&str, &str, &str); 6] = [
    ("code", "Visual Studio Code", "Microsoft VS Code"),
    (
        "code-insiders",
        "Visual Studio Code - Insiders",
        "Microsoft VS Code Insiders",
    ),
    ("codium", "VSCodium", "VSCodium"),
    ("cursor", "Cursor", "cursor"),
    ("windsurf", "Windsurf", "Windsurf"),
    ("antigravity", "Antigravity", "Antigravity"),
];

fn find_editor((command, application, directory): (&str, &str, &str)) -> Option<PathBuf> {
    let file = if cfg!(windows) {
        format!("{command}.cmd")
    } else {
        command.to_owned()
    };
    let mut places: Vec<PathBuf> = env::var_os("PATH")
        .map(|path| env::split_paths(&path).collect())
        .unwrap_or_default();
    if cfg!(target_os = "macos") {
        let inside = format!("Applications/{application}.app/Contents/Resources/app/bin");
        places.push(Path::new("/").join(&inside));
        places.extend(env::var_os("HOME").map(|home| Path::new(&home).join(&inside)));
    }
    if cfg!(windows) {
        let programs = |name, below: &str| Some(Path::new(&env::var_os(name)?).join(below));
        for root in [
            programs("LOCALAPPDATA", "Programs"),
            programs("ProgramFiles", ""),
        ] {
            let root = root.map(|root| root.join(directory));
            places.extend(root.iter().map(|root| root.join("bin")));
            places.extend(root.iter().map(|root| root.join("resources/app/bin")));
        }
    }
    places
        .iter()
        .map(|place| place.join(&file))
        .find(|path| path.is_file())
}

/// Put the extension into the editor with this command, or into all that are
/// found.
pub fn install_extension(editor: Option<&str>) -> Result<(), String> {
    let editors: Vec<PathBuf> = match editor {
        Some(editor) => vec![
            EDITORS
                .into_iter()
                .find(|(command, ..)| *command == editor)
                .and_then(find_editor)
                .unwrap_or_else(|| editor.into()),
        ],
        None => EDITORS.into_iter().filter_map(find_editor).collect(),
    };
    if editors.is_empty() {
        let names: Vec<&str> = EDITORS.iter().map(|(command, ..)| *command).collect();
        return Err(format!(
            "none of {} is here\n  help: name the command of your editor, as in `klassic vscode /opt/editor/bin/code`",
            names.join(", ")
        ));
    }
    let scratch = Scratch::new()?;
    let sums = download("SHA256SUMS", &scratch.0)?;
    let extension = download(EXTENSION, &scratch.0)?;
    let sums = fs::read_to_string(&sums)
        .map_err(|error| format!("cannot read {}: {error}", sums.display()))?;
    let expected = sums
        .lines()
        .filter_map(|line| line.split_once("  "))
        .find(|(_, name)| *name == EXTENSION)
        .map(|(sum, _)| sum);
    let content = fs::read(&extension)
        .map_err(|error| format!("cannot read {}: {error}", extension.display()))?;
    let actual: String = klassic_native::sha256(&content)
        .iter()
        .map(|byte| format!("{byte:02x}"))
        .collect();
    if expected != Some(&actual) {
        return Err(format!(
            "{EXTENSION} does not have the checksum of the release"
        ));
    }
    // One editor that refuses is no reason to leave out the others.
    let mut result = Ok(());
    for editor in editors {
        println!("{}:", editor.display());
        let mut command = Command::new(&editor);
        // `--force` replaces an older one without asking.
        command
            .arg("--install-extension")
            .arg(&extension)
            .arg("--force");
        result = result.and(succeed(&mut command, &editor.display().to_string()));
    }
    result
}

/// Bring a file of this release here.
fn download(name: &str, directory: &Path) -> Result<PathBuf, String> {
    let releases = env::var("KLASSIC_DOWNLOAD_URL").unwrap_or_else(|_| RELEASES.to_owned());
    let address = format!("{releases}/{THIS_RELEASE}/{name}");
    let path = directory.join(name);
    let mut curl = Command::new("curl");
    curl.args(["-fsSL", "-o"]).arg(&path).arg(&address);
    succeed(&mut curl, "curl").map_err(|error| format!("cannot download {address}: {error}"))?;
    Ok(path)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn says_how_this_klassic_is_replaced() {
        let home = installation(Path::new("/home/me/.klassic/bin/klassic"));
        assert_eq!(home, Ok(Path::new("/home/me/.klassic")));
        for (program, advice) in [
            (
                "/opt/homebrew/Cellar/klassic/0.11.0/bin/klassic",
                "`brew upgrade klassic`",
            ),
            (
                "/home/me/scoop/apps/klassic/current/klassic.exe",
                "`scoop update klassic`",
            ),
            ("/home/me/.cargo/bin/klassic", "`cargo install"),
            ("/src/klassic/target/release/klassic", "the way it came"),
        ] {
            let error = installation(Path::new(program)).expect_err(program);
            assert!(error.contains(advice), "{error}");
        }
    }
}
