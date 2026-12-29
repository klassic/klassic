//! std.windows shell operations, without starting a program or changing the user's folders.

use std::fs;
use std::path::Path;
use std::process::Command;

fn output(command: &mut Command) -> String {
    let result = command.output().expect("start process");
    assert!(
        result.status.success(),
        "{command:?}\n{}\n{}",
        String::from_utf8_lossy(&result.stdout),
        String::from_utf8_lossy(&result.stderr)
    );
    String::from_utf8(result.stdout)
        .unwrap()
        .replace("\r\n", "\n")
}

#[cfg(windows)]
fn shell(directory: &Path, commands: &str) -> String {
    // WScript.Shell can reject a shortcut path outside the system code page.
    // The Shell folder's GetLink interface preserves the full Unicode path.
    output(
        Command::new("powershell.exe")
            .args(["-NoProfile", "-NonInteractive", "-Command"])
            .arg(format!(
                "$ErrorActionPreference = 'Stop'\n\
                 [Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)\n\
                 $folder = (New-Object -ComObject Shell.Application).Namespace($pwd.Path)\n{commands}"
            ))
            .current_dir(directory),
    )
}

#[cfg(windows)]
fn check_shell(directory: &Path) {
    // The shell expands 8.3 names such as the username in %TEMP%. Pass the
    // long spelling to both programs, without the extended-length prefix.
    let full = directory.canonicalize().unwrap();
    let full = full.to_str().unwrap();
    let normalized = full.replacen(r"\\?\UNC\", r"\\", 1);
    let directory = Path::new(normalized.trim_start_matches(r"\\?\"));
    // The test's own binary is a real executable. No test ever starts the shortcut.
    fs::copy(
        std::env::current_exe().unwrap(),
        directory.join("日本語 app.exe"),
    )
    .unwrap();
    let reference = shell(
        directory,
        r#"
        New-Item -ItemType File -Path 'other.lnk' | Out-Null
        $link = $folder.ParseName('other.lnk').GetLink
        $link.Path = Join-Path $PSHOME 'powershell.exe'
        $link.WorkingDirectory = $pwd.Path
        $link.Save()
        [Environment]::GetFolderPath('LocalApplicationData')
        [Environment]::GetFolderPath('DesktopDirectory')
        [Environment]::GetFolderPath('Programs')
        [IO.DriveInfo]::new($pwd.Drive.Name).AvailableFreeSpace
        "#,
    );
    let original = fs::read(directory.join("other.lnk")).unwrap();
    let actual = output(
        Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(["--gc-stress", "--gc-verify", "shell.kl"])
            .current_dir(directory),
    );
    let reference = reference.lines().collect::<Vec<_>>();
    let actual = actual.lines().collect::<Vec<_>>();
    assert_eq!(actual.len(), 4, "{actual:?}");
    assert_eq!(reference.len(), 4, "{reference:?}");
    for index in 0..3 {
        if reference[index].is_empty() {
            assert!(actual[index].starts_with("Err("));
        } else {
            assert_eq!(actual[index], format!("Ok({})", reference[index]));
        }
    }
    let bytes = actual[3].parse::<u64>().unwrap();
    let on_volume = reference[3].parse::<u64>().unwrap();
    // The amount varies as other tests write to the volume.
    if on_volume > 5 << 30 {
        assert!(bytes > u64::from(u32::MAX), "{bytes} vs {on_volume}");
    }
    assert_eq!(fs::read(directory.join("other.lnk")).unwrap(), original);
    // Read the generated file through a different shell interface.
    shell(
        directory,
        r#"
        $link = $folder.ParseName('test.lnk').GetLink
        $target = (Get-ChildItem -Filter '*.exe').FullName
        if ($link.Path -ne $target -or $link.WorkingDirectory -ne $pwd.Path) {
            throw "wrong shortcut $($link.Path) in $($link.WorkingDirectory)"
        }
        "#,
    );
}

#[cfg(not(windows))]
fn check_shell(directory: &Path) {
    let actual = output(
        Command::new(env!("CARGO_BIN_EXE_klassic"))
            .arg("shell.kl")
            .current_dir(directory),
    );
    assert_eq!(actual, "unavailable\n");
}

#[test]
fn shell_paths_and_shortcuts() {
    let directory =
        std::env::temp_dir().join(format!("klassic shell 日本語 🐦 {}", std::process::id()));
    fs::create_dir(&directory).unwrap();
    fs::write(directory.join("shell.kl"), include_str!("windows/shell.kl")).unwrap();
    // Also compile the implementation other than the one we're running.
    let other = if cfg!(windows) {
        "x86_64-unknown-linux-gnu"
    } else {
        "x86_64-pc-windows-msvc"
    };
    output(
        Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args([
                "--target",
                other,
                "build",
                "shell.kl",
                "-o",
                "other-platform",
            ])
            .current_dir(&directory),
    );
    check_shell(&directory);
    fs::remove_dir_all(&directory).unwrap();
}
