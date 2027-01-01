//! `std.gui`.
//!
//! `widgets_answer_the_same_on_every_system` opens real windows. On Linux that
//! needs GTK 3 and a display, so it is ignored there and CI runs it under
//! `xvfb-run cargo test --release --test gui -- --include-ignored`.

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
    let quick = std::env::var("KLASSIC_CI_QUICK_GUI").as_deref() == Ok("true");
    if quick && !cfg!(all(target_os = "linux", target_arch = "x86_64")) {
        return;
    }
    std::thread::scope(|threads| {
        for target in [
            "x86_64-unknown-linux-gnu",
            "x86_64-pc-windows-msvc",
            "aarch64-apple-darwin",
        ] {
            threads.spawn(move || {
                for example in [
                    "counter",
                    "notes",
                    "gallery",
                    "editor",
                    "sketch",
                    "expenses",
                    "files",
                    "dashboard",
                ] {
                    if !quick || example == "gallery" {
                        build(&format!("examples/gui_{example}.kl"), target);
                    }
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

fn widget_runs(
    settings: &std::path::Path,
    quick: bool,
) -> Vec<(String, &'static [&'static str], PathBuf)> {
    let programs = [
        "widgets",
        "forms",
        "window_options",
        #[cfg(windows)]
        "resizable_windows",
        "fields",
        "printing",
        "moving",
        "tray",
        "rich",
        "rows",
        #[cfg(windows)]
        "clipboard_windows",
        "limits",
        "paragraphs",
        "pictures",
        "surfaces",
        #[cfg(target_os = "linux")]
        "surface_pixels_linux",
        #[cfg(windows)]
        "window_icons_windows",
        #[cfg(windows)]
        "gdi_windows",
        "disposal",
        "pointer",
        "composition",
        #[cfg(windows)]
        "canvas_messages_windows",
        #[cfg(target_os = "linux")]
        "pointer_linux",
        #[cfg(target_os = "macos")]
        "pointer_macos",
        #[cfg(windows)]
        "native_host_windows",
        "charts",
        "parts",
        "columns",
        "views",
        "nodes",
        "alike",
        "embedded",
        "tab",
        "cells",
        "narrow",
        "tiles",
        "treetable",
        "documents",
        "calendar",
        "figures",
        "schedule",
        "board",
        "random",
        "random_windows",
    ];
    let mut runs: Vec<(String, &[&str], PathBuf)> = programs
        .iter()
        .copied()
        .filter(|program| {
            !quick
                || matches!(
                    *program,
                    "widgets"
                        | "fields"
                        | "pointer"
                        | "composition"
                        | "canvas_messages_windows"
                        | "pointer_linux"
                        | "pointer_macos"
                        | "disposal"
                        | "clipboard_windows"
                        | "native_host_windows"
                        | "surface_pixels_linux"
                )
        })
        .flat_map(|program| {
            [&[][..], &["--gc-stress", "--gc-verify"]]
                .into_iter()
                .filter(move |flags| !quick || flags.is_empty() || program == "disposal")
                .map(move |flags: &[&str]| {
                    let name = format!("{program}-{}.exe", flags.len());
                    (program.to_string(), flags, settings.join(name))
                })
        })
        .collect();
    // Retaining even half of the discarded display lists exhausts this heap.
    runs.push((
        "drawing_lifetime".into(),
        &["--gc-hard-max=33554432", "--gc-verify"],
        settings.join("drawing_lifetime.exe"),
    ));
    // Image tests replace the clipboard. Run them in CI or on an explicitly
    // isolated display, never as a side effect on a developer's own desktop.
    if std::env::var_os("GITHUB_ACTIONS").is_some()
        || std::env::var_os("KLASSIC_TEST_IMAGE_CLIPBOARD").is_some()
    {
        runs.push((
            "clipboard_images".to_string(),
            &[],
            settings.join("clipboard_images.exe"),
        ));
    }
    if quick {
        return runs;
    }
    // Programs with one kind of widget each: `std.gui` leaves out what a program
    // does not make, and must not leave out more than that.
    let mut alone: Vec<String> = fs::read_dir(repository("tests/gui/alone"))
        .expect("the directory should be there")
        .map(|entry| entry.expect("an entry").file_name())
        .filter_map(|name| Some(name.to_str()?.strip_suffix(".kl")?.to_owned()))
        .collect();
    alone.sort();
    runs.extend(alone.into_iter().map(|name| {
        let executable = settings.join(format!("alone-{name}.exe"));
        (format!("alone/{name}"), &[][..], executable)
    }));
    runs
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
    let quick = std::env::var("KLASSIC_CI_QUICK_GUI").as_deref() == Ok("true");
    let runs = widget_runs(&settings, quick);
    // Built at once, but run one after the other: only one window has the
    // keyboard.
    let next = std::sync::atomic::AtomicUsize::new(0);
    let workers = std::thread::available_parallelism().map_or(2, |count| count.get());
    std::thread::scope(|threads| {
        for _ in 0..workers {
            threads.spawn(|| {
                while let Some((program, flags, executable)) =
                    runs.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed))
                {
                    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
                        .args(*flags)
                        .arg("build")
                        .arg(repository(&format!("tests/gui/{program}.kl")))
                        .arg("-o")
                        .arg(executable)
                        .output()
                        .expect("klassic should run");
                    assert!(
                        output.status.success(),
                        "{program} {flags:?}\n{}",
                        String::from_utf8_lossy(&output.stderr)
                    );
                }
            });
        }
    });
    // All of them are run, since some systems are hard to get at.
    let mut failures = Vec::new();
    for (program, flags, executable) in &runs {
        let expected = fs::read_to_string(repository(&format!("tests/gui/{program}.out")))
            .expect("fixture should have an expected output")
            .replace("\r\n", "\n");
        let mut command = Command::new(executable);
        if program == "surface_pixels_linux" {
            // The pixel-count assertions use one device pixel per logical unit.
            command.env("GDK_SCALE", "1");
        }
        if program == "clipboard_windows" || program == "clipboard_images" {
            // It runs a second copy to use the same clipboard.
            command.arg(executable);
        }
        let output = command
            .env("XDG_CONFIG_HOME", &settings)
            .env("APPDATA", &settings)
            .output()
            .expect("the program should run");
        let stderr = String::from_utf8_lossy(&output.stderr);
        let printed = String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n");
        // What the system refused to show is only told on standard error.
        let refused = stderr.contains("std.gui:");
        if printed != expected || refused || !output.status.success() {
            failures.push(format!(
                "{program} {flags:?}: {}\n{printed}\n-- expected:\n{expected}\n-- errors:\n{stderr}",
                output.status
            ));
        }
    }
    let _ = fs::remove_dir_all(&settings);
    assert!(failures.is_empty(), "{}", failures.join("\n\n"));
}

#[test]
fn quick_widgets_cover_interaction_and_lifetimes() {
    let quick = widget_runs(std::path::Path::new(""), true);
    let full = widget_runs(std::path::Path::new(""), false);
    assert!(quick.iter().all(|case| full.contains(case)));
    for name in [
        "widgets",
        "fields",
        "pointer",
        "composition",
        "disposal",
        "drawing_lifetime",
    ] {
        assert!(quick.iter().any(|case| case.0 == name));
    }
    if std::env::var_os("GITHUB_ACTIONS").is_some() {
        assert!(quick.iter().any(|case| case.0 == "clipboard_images"));
    }
    assert!(
        quick
            .iter()
            .any(|case| case.1 == ["--gc-stress", "--gc-verify"])
    );
    assert!(full.iter().any(|case| case.0.starts_with("alone/")));
}
