//! Talking to programs with `std.process`, and being asked to end with
//! `std.signal`.

use std::io::Write;
use std::path::PathBuf;
use std::process::{Command, Stdio};

/// Build a program of `tests/child-processes`; `variant` keeps the executables
/// of different tests apart.
fn build(name: &str, variant: &str, flags: &[&str]) -> PathBuf {
    let source = format!(
        "{}/tests/child-processes/{name}.kl",
        env!("CARGO_MANIFEST_DIR")
    );
    let target = std::env::temp_dir().join(format!(
        "klassic-{name}-{variant}-{}{}",
        std::process::id(),
        std::env::consts::EXE_SUFFIX
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .args(flags)
        .args(["build", &source, "-o"])
        .arg(&target)
        .output()
        .expect("klassic should run");
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    target
}

fn talk(variant: &str, flags: &[&str]) {
    let helper = build("helper", variant, &[]);
    let parent = build("parent", variant, flags);
    let mut child = Command::new(&parent)
        .arg(&helper)
        .env("KLASSIC_OUTER", "outer")
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .expect("the program should start");
    child
        .stdin
        .take()
        .expect("a pipe")
        .write_all(b"in\n")
        .expect("it reads its input");
    let output = child.wait_with_output().expect("the program should end");
    let expected = include_str!("child-processes/parent.out").replace("\r\n", "\n");
    assert_eq!(String::from_utf8_lossy(&output.stdout), expected);
    assert_eq!(String::from_utf8_lossy(&output.stderr), "");
    assert!(output.status.success());
    for path in [helper, parent] {
        let _ = std::fs::remove_file(path);
    }
}

#[test]
fn standard_input_replies_before_eof_and_recovers_after_bad_lines() {
    use std::io::{BufRead, BufReader};
    use std::sync::mpsc;
    use std::time::Duration;

    let program = build("stdin", "pipe", &["--gc-stress", "--gc-verify"]);
    let mut child = Command::new(&program)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let mut input = child.stdin.take().unwrap();
    let output = BufReader::new(child.stdout.take().unwrap());
    let (send, replies) = mpsc::channel();
    let reader = std::thread::spawn(move || {
        for line in output.lines() {
            if send.send(line.unwrap()).is_err() {
                break;
            }
        }
    });
    let mut expect = |line: &str| {
        let reply = replies.recv_timeout(Duration::from_secs(10));
        if reply.as_deref() != Ok(line) {
            let _ = child.kill();
            let _ = child.wait();
            panic!("expected {line:?} with pipe still open, got {reply:?}");
        }
    };
    input.write_all(b"first\r\n").unwrap();
    expect("Some(first)");
    // The acknowledgement of byte FF proves that the first byte of the
    // following UTF-8 sequence can already be buffered before the second write.
    input.write_all(b"\n\xff\xe3").unwrap();
    expect("Some()");
    expect("ff");
    input.write_all(b"\x81\x82\r\n\xff\nabc\nok\nend").unwrap();
    expect("Some(あ)");
    expect("true");
    expect("true");
    expect("Some(ok)");
    drop(input);
    expect("Some(end)");
    expect("None");
    expect("0");
    assert!(child.wait().unwrap().success());
    reader.join().unwrap();
    let _ = std::fs::remove_file(program);
}

#[test]
fn a_program_talks_to_others() {
    talk("plain", &[]);
}

#[test]
fn a_program_talks_to_others_while_everything_moves() {
    talk("stress", &["--gc-stress", "--gc-verify"]);
}

/// The first request to end is noted and the second one ends the program.
/// There is no `kill` on Windows to send them with.
#[cfg(unix)]
#[test]
fn a_program_ends_in_its_own_way_when_asked_to() {
    use std::io::{BufRead, BufReader};

    fn ask(child: &std::process::Child, signal: &str) {
        let sent = Command::new("kill")
            .args([signal, &child.id().to_string()])
            .status()
            .expect("kill should run");
        assert!(sent.success());
    }

    let helper = build("helper", "signal", &[]);
    let start = |mode| {
        let mut child = Command::new(&helper)
            .arg(mode)
            .stdout(Stdio::piped())
            .spawn()
            .expect("the program should start");
        let output = BufReader::new(child.stdout.take().expect("a pipe"));
        (child, output.lines().map(|line| line.expect("a line")))
    };
    for signal in ["-TERM", "-INT"] {
        let (mut child, mut lines) = start("stop");
        assert_eq!(lines.next().as_deref(), Some("false"));
        ask(&child, signal);
        assert_eq!(lines.next().as_deref(), Some("stopping"));
        assert_eq!(lines.next(), None);
        assert_eq!(child.wait().expect("it ends").code(), Some(0));
    }
    let (mut child, mut lines) = start("deaf");
    assert_eq!(lines.next().as_deref(), Some("busy"));
    ask(&child, "-TERM");
    assert_eq!(lines.next().as_deref(), Some("noted"));
    ask(&child, "-INT");
    assert_eq!(child.wait().expect("it ends").code(), Some(128 + 2));
    let _ = std::fs::remove_file(helper);
}

/// Starting others makes a program ignore SIGPIPE, but it must still end once
/// nobody reads its output.
#[cfg(unix)]
#[test]
fn a_program_that_starts_others_ends_with_its_reader() {
    use std::io::Read;

    let helper = build("helper", "endless", &[]);
    let mut child = Command::new(&helper)
        .arg("endless")
        .stdout(Stdio::piped())
        .spawn()
        .expect("the program should start");
    let mut start = [0; 4];
    let mut output = child.stdout.take().expect("a pipe");
    output.read_exact(&mut start).expect("some output");
    assert_eq!(&start, b"y\ny\n");
    drop(output);
    assert_eq!(child.wait().expect("it ends").code(), Some(128 + 13));
    let _ = std::fs::remove_file(helper);
}
