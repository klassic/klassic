//! What a program shows on a Windows console, and what it reads from one, is
//! the same text whatever the console's code page.
#![cfg(all(target_os = "windows", target_arch = "x86_64"))]

use std::ffi::c_void;
use std::fs::{self, File};
use std::os::windows::io::{AsRawHandle, FromRawHandle};
use std::path::PathBuf;
use std::process::{Command, Stdio};

type Handle = *mut c_void;

const GENERIC_READ_WRITE: u32 = 0xc000_0000;
const SHARE_READ_WRITE: u32 = 3;
const TEXT_MODE: u32 = 1;
const KEY_EVENT: u16 = 1;
/// The screen, larger than any window, as the system demands.
const WIDTH: i16 = 400;
const HEIGHT: i16 = 200;
/// How much of it is read, which is more than the program writes.
const READ: usize = 16_000;

/// `COORD` of the system, two 16-bit numbers in one word.
#[repr(C)]
#[derive(Clone, Copy)]
struct Place {
    x: i16,
    y: i16,
}

/// `INPUT_RECORD` with a `KEY_EVENT_RECORD` in it.
#[repr(C)]
#[derive(Clone, Copy)]
struct Key {
    kind: u16,
    padding: u16,
    down: i32,
    repeat: u16,
    key_code: u16,
    scan_code: u16,
    unit: u16,
    control_keys: u32,
}

#[link(name = "kernel32")]
unsafe extern "system" {
    fn AllocConsole() -> i32;
    fn CreateConsoleScreenBuffer(
        access: u32,
        share: u32,
        security: *const c_void,
        flags: u32,
        data: *const c_void,
    ) -> Handle;
    fn SetConsoleScreenBufferSize(screen: Handle, size: Place) -> i32;
    fn ReadConsoleOutputCharacterW(
        screen: Handle,
        units: *mut u16,
        length: u32,
        from: Place,
        read: *mut u32,
    ) -> i32;
    fn WriteConsoleInputW(input: Handle, keys: *const Key, length: u32, written: *mut u32) -> i32;
    fn FlushConsoleInputBuffer(input: Handle) -> i32;
}

fn build(name: &str, text: &str) -> PathBuf {
    let place = std::env::temp_dir().join(format!("klassic-console-{name}-{}", std::process::id()));
    let source = place.with_extension("kl");
    let program = place.with_extension("exe");
    fs::write(&source, text).expect("the source should be written");
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg("build")
        .arg(&source)
        .arg("-o")
        .arg(&program)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&source);
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    program
}

/// Without blanks, which fill the lines, and with a character that takes two
/// places once, however often the console names it.
fn compact(text: &str) -> String {
    let mut characters: Vec<char> = text
        .chars()
        .filter(|c| !c.is_whitespace() && *c != '\0')
        .collect();
    characters.dedup();
    characters.into_iter().collect()
}

// One test, since a process has one console.
#[test]
fn consoles_show_and_read_unicode() {
    // SAFETY: no arguments; it fails if there is a console, which is as good.
    unsafe { AllocConsole() };

    // Longer than what is converted at once, with characters of one, two and
    // three bytes at every place where a piece can end.
    let shown: String = (0..400).map(|n| format!("{}あé日", n % 7)).collect();
    let program = build(
        "write",
        &format!("println(\"{shown}\")\nprint(\"途中\")\nprintlnError(\"誤り\")\n"),
    );
    // SAFETY: the pointers may be null, and the handle has no other owner.
    let screen = unsafe {
        let handle = CreateConsoleScreenBuffer(
            GENERIC_READ_WRITE,
            SHARE_READ_WRITE,
            std::ptr::null(),
            TEXT_MODE,
            std::ptr::null(),
        );
        assert!(
            handle as isize != -1,
            "no console: {}",
            std::io::Error::last_os_error()
        );
        File::from_raw_handle(handle)
    };
    let size = Place {
        x: WIDTH,
        y: HEIGHT,
    };
    // SAFETY: the handle is open.
    let sized = unsafe { SetConsoleScreenBufferSize(screen.as_raw_handle(), size) };
    assert!(sized != 0, "{}", std::io::Error::last_os_error());
    let status = Command::new(&program)
        .stdout(screen.try_clone().expect("the handle should be copied"))
        .stderr(screen.try_clone().expect("the handle should be copied"))
        .status()
        .expect("the program should run");
    let _ = fs::remove_file(&program);
    assert!(status.success());
    let mut units = vec![0u16; READ];
    let mut read = 0;
    // SAFETY: the buffer has as many units as the call is told.
    let done = unsafe {
        ReadConsoleOutputCharacterW(
            screen.as_raw_handle(),
            units.as_mut_ptr(),
            units.len() as u32,
            Place { x: 0, y: 0 },
            &mut read,
        )
    };
    assert!(done != 0, "{}", std::io::Error::last_os_error());
    assert_eq!(
        compact(&String::from_utf16_lossy(&units[..read as usize])),
        compact(&format!("{shown}途中誤り"))
    );

    let program = build(
        "read",
        "foreach(line in stdinLines()) { println(\"<#{line}> #{line.length()}\") }\n",
    );
    let input = File::options()
        .read(true)
        .write(true)
        .open("CONIN$")
        .expect("the console should have an input");
    // The last line is Ctrl-Z, the end of the input.
    let keys: Vec<Key> = "日本語 é\r\rab\r\u{1a}\r"
        .encode_utf16()
        .flat_map(|unit| {
            [1, 0].map(|down| Key {
                kind: KEY_EVENT,
                padding: 0,
                down,
                repeat: 1,
                key_code: if unit == 13 { 13 } else { 0 },
                scan_code: 0,
                unit,
                control_keys: 0,
            })
        })
        .collect();
    let mut written = 0;
    // SAFETY: the array has as many records as the call is told.
    let typed = unsafe {
        FlushConsoleInputBuffer(input.as_raw_handle());
        WriteConsoleInputW(
            input.as_raw_handle(),
            keys.as_ptr(),
            keys.len() as u32,
            &mut written,
        )
    };
    assert!(typed != 0, "{}", std::io::Error::last_os_error());
    let output = Command::new(&program)
        .stdin(input)
        .stdout(Stdio::piped())
        .output()
        .expect("the program should run");
    let _ = fs::remove_file(&program);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "<日本語 é> 5\n<> 0\n<ab> 2\n"
    );
}
