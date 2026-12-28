//! `std.terminal` in a terminal, which `script` makes for it.
#![cfg(unix)]

use std::io::{Read, Write};
use std::process::{Command, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::time::{Duration, Instant};

struct Screen {
    output: Receiver<Vec<u8>>,
    /// What the program and the terminal have shown so far.
    shown: String,
    /// Up to where that was waited for.
    seen: usize,
}

impl Screen {
    fn wait_for(&mut self, text: &str) {
        let end = Instant::now() + Duration::from_secs(60);
        loop {
            if let Some(at) = self.shown[self.seen..].find(text) {
                self.seen += at + text.len();
                return;
            }
            let left = end.saturating_duration_since(Instant::now());
            match self.output.recv_timeout(left) {
                // Only ASCII is typed here and shown.
                Ok(bytes) => self.shown.push_str(&String::from_utf8_lossy(&bytes)),
                Err(_) => panic!("no `{text}` in {:?}", self.shown),
            }
        }
    }
}

#[test]
fn a_terminal_answers_questions_and_sends_keys() {
    let program = std::env::temp_dir().join(format!("klassic-terminal-{}", std::process::id()));
    let source = concat!(env!("CARGO_MANIFEST_DIR"), "/tests/terminal/questions.kl");
    let built = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(["build", source, "-o"])
        .arg(&program)
        .output()
        .expect("klassic should run");
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let mut script = Command::new("script");
    if cfg!(target_os = "macos") {
        script.args(["-q", "/dev/null"]).arg(&program);
    } else {
        script.arg("-qec").arg(&program).arg("/dev/null");
    }
    let mut child = script
        .env("TERM", "xterm")
        .env_remove("NO_COLOR")
        .env_remove("FORCE_COLOR")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .expect("script should run");
    let mut keys = child.stdin.take().expect("stdin");
    let mut stdout = child.stdout.take().expect("stdout");
    let (sender, output) = channel();
    std::thread::spawn(move || {
        let mut buffer = [0; 1024];
        while let Ok(count) = stdout.read(&mut buffer) {
            if count == 0 || sender.send(buffer[..count].to_vec()).is_err() {
                break;
            }
        }
    });
    let mut screen = Screen {
        output,
        shown: String::new(),
        seen: 0,
    };
    screen.wait_for("[true, true, true, true]");
    for (before, typed, after) in [
        ("password? ", "secret\r", "password was secret"),
        ("name? ", "Ann\r", "name was Ann"),
        ("sure? [y/N] ", "what\r", "what"),
        ("sure? [y/N] ", "Yes\r", "sure was true"),
        ("ready", "a", "<a>"),
        ("", "\x1b[A", "<up>"),
        ("", "\x1bOP", "<f1>"),
        ("", "\x1b[15~", "<f5>"),
        ("", "\x1b[1;5C", "<right>"),
        ("", "\x1b", "<escape>"),
        ("", "\x01", "<ctrl-a>"),
        ("", "\r", "<enter>"),
        ("", "q", "<q>"),
        ("more", "xy", "[x]"),
        ("[y]", "\x1b[6~", "[page down]"),
        ("", "\x1b", "[escape]"),
        ("raw", "\x03", "{ctrl-c}"),
        ("", "\x13", "{ctrl-s}"),
        ("", "\x11", "{ctrl-q}"),
        ("", "\x16", "{ctrl-v}"),
        ("", "\x1b[200~q\t!\x1b[201~", "{paste:q\t!}"),
        ("", "q", "{q}"),
        ("last? ", "bye\r", "last was bye"),
    ] {
        screen.wait_for(before);
        // The question stands there a moment before the terminal is told to be
        // silent, and nobody types that quickly.
        std::thread::sleep(Duration::from_millis(300));
        keys.write_all(typed.as_bytes()).expect("keys");
        screen.wait_for(after);
    }
    assert!(child.wait().expect("script should end").success());
    let _ = std::fs::remove_file(&program);
    // Shown once, by the program and not by the terminal.
    assert_eq!(
        screen.shown.matches("secret").count(),
        1,
        "{:?}",
        screen.shown
    );
}
