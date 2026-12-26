//! `std.mail` against a server that follows a script.

use std::io::{BufRead, BufReader, Write};
use std::net::{TcpListener, TcpStream};
use std::process::Command;

struct Client {
    lines: BufReader<TcpStream>,
}

impl Client {
    fn expect(&mut self, line: &str, answer: &str) {
        assert_eq!(self.line(), line);
        self.answer(answer);
    }

    fn line(&mut self) -> String {
        let mut line = String::new();
        self.lines.read_line(&mut line).expect("a line");
        line.strip_suffix("\r\n")
            .expect("lines end in \\r\\n")
            .to_string()
    }

    fn answer(&mut self, answer: &str) {
        let stream = self.lines.get_mut();
        write!(stream, "{answer}\r\n").expect("the client should listen");
    }

    /// The lines of a message, as they came.
    fn message(&mut self) -> Vec<String> {
        self.expect("DATA", "354 go on");
        let mut lines = Vec::new();
        loop {
            let line = self.line();
            if line == "." {
                self.answer("250 taken");
                return lines;
            }
            lines.push(line);
        }
    }
}

#[test]
fn messages_reach_a_server() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a port should be free");
    let port = listener.local_addr().expect("address").port();
    let server = std::thread::spawn(move || {
        let stream = listener.accept().expect("the client should connect").0;
        let mut client = Client {
            lines: BufReader::new(stream),
        };
        client.answer("220-hello\r\n220 there");
        client.expect(
            "EHLO [127.0.0.1]",
            "250-here\r\n250-AUTH LOGIN PLAIN\r\n250 SIZE 1000",
        );
        // NUL, "me", NUL, "p@ss".
        client.expect("AUTH PLAIN AG1lAHBAc3M=", "235 welcome");
        client.expect("MAIL FROM:<shop@example.com>", "250 ok");
        client.expect("RCPT TO:<zoe@example.com>", "250 ok");
        client.expect("RCPT TO:<hidden@example.com>", "250 ok");
        let first = client.message();
        client.expect("MAIL FROM:<a@example.com>", "250 ok");
        client.expect("RCPT TO:<nobody@example.com>", "550 no such user");
        client.expect("RSET", "250 ok");
        client.expect("MAIL FROM:<a@example.com>", "250 ok");
        client.expect("RCPT TO:<b@example.com>", "250 ok");
        let second = client.message();
        assert_eq!(client.line(), "QUIT");
        (first, second)
    });
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(concat!(env!("CARGO_MANIFEST_DIR"), "/tests/mail/send.kl"))
        .arg(format!("smtp://me:p%40ss@127.0.0.1:{port}"))
        .output()
        .expect("klassic should run");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
        include_str!("mail/send.out").replace("\r\n", "\n"),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let (first, second) = server.join().expect("the script should be followed");
    for line in [
        "From: \"Shop\" <shop@example.com>",
        "To: =?UTF-8?B?Wm/Dqw==?= <zoe@example.com>",
        "Subject: =?UTF-8?B?R3LDvMOfZQ==?=",
        "MIME-Version: 1.0",
        "Content-Type: multipart/mixed;",
        "Content-Type: text/plain; charset=utf-8",
        "Price =3D 5 =E2=82=AC",
        // The first dot is only there on the way.
        "..dot",
        "Content-Disposition: attachment;",
        " filename=\"note.txt\"",
        "YSBub3Rl",
    ] {
        assert!(first.iter().any(|each| each == line), "{line}: {first:#?}");
    }
    assert!(!first.iter().any(|line| line.contains("hidden")));
    assert_eq!(second.last().map(String::as_str), Some("just text"));
}
