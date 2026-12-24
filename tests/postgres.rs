//! `std.postgres`, against a script of the protocol on every system and against
//! a PostgreSQL server where one is installed.

use std::fs;
use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::Path;
use std::process::{Command, Output};
use std::thread;

/// Compile and run the program at `path`.
fn run(path: &Path, arguments: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(path)
        .args(arguments)
        .output()
        .expect("klassic should run")
}

fn message(kind: u8, body: &[u8]) -> Vec<u8> {
    let length = u32::try_from(body.len() + 4).expect("a short message");
    [&[kind][..], &length.to_be_bytes(), body].concat()
}

/// The next message of the client; the first one has no letter.
fn receive(stream: &mut TcpStream, first: bool) -> (u8, Vec<u8>) {
    let mut kind = [0];
    if !first {
        stream.read_exact(&mut kind).expect("a letter");
    }
    let mut length = [0; 4];
    stream.read_exact(&mut length).expect("a length");
    let mut body = vec![0; u32::from_be_bytes(length) as usize - 4];
    stream.read_exact(&mut body).expect("a body");
    (kind[0], body)
}

/// What the client sends, byte for byte, and what it makes of the answers.
#[test]
fn a_statement_travels_apart_from_its_values() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a port");
    let port = listener.local_addr().expect("an address").port();
    let server = thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("a client");
        let (_, hello) = receive(&mut stream, true);
        assert_eq!(
            hello,
            b"\0\x03\0\0user\0me\0database\0shop\0client_encoding\0UTF8\0DateStyle\0ISO\0\0"
        );
        stream
            .write_all(
                &[
                    message(b'R', &[0, 0, 0, 0]),
                    message(b'S', b"server_version\x0016\0"),
                    message(b'Z', b"I"),
                ]
                .concat(),
            )
            .expect("an answer");
        let sent: Vec<(u8, Vec<u8>)> = (0..5).map(|_| receive(&mut stream, false)).collect();
        assert_eq!(sent[0], (b'P', b"\0select $1, $2\0\0\0".to_vec()));
        assert_eq!(
            sent[1],
            (
                b'B',
                b"\0\0\0\0\0\x02\0\0\0\x02it\xff\xff\xff\xff\0\0".to_vec()
            )
        );
        assert_eq!(sent[2], (b'D', b"P\0".to_vec()));
        assert_eq!(sent[3], (b'E', b"\0\0\0\0\0".to_vec()));
        assert_eq!(sent[4], (b'S', Vec::new()));
        let column = |name: &str| [name.as_bytes(), &[0; 19]].concat();
        let answer = [
            message(b'1', b""),
            message(b'2', b""),
            message(b'T', &[&[0, 2][..], &column("a"), &column("b")].concat()),
            message(b'N', b"SNOTICE\0Mhello\0\0"),
            message(b'D', b"\0\x02\0\0\0\x02it\xff\xff\xff\xff"),
            message(b'C', b"SELECT 1\0"),
            message(b'Z', b"I"),
        ]
        .concat();
        // In pieces that end anywhere.
        for piece in answer.chunks(7) {
            stream.write_all(piece).expect("an answer");
            stream.flush().expect("an answer");
        }
        // A row that ends too early, and then what would be the next answer.
        for _ in 0..5 {
            receive(&mut stream, false);
        }
        let _ = stream.write_all(
            &[
                message(b'T', &[&[0, 1][..], &column("a")].concat()),
                message(b'D', b"\0\x01\0\0\0\x09it"),
                message(b'Z', b"I"),
            ]
            .concat(),
        );
        let _ = stream.read_to_end(&mut Vec::new());
    });
    let path = std::env::temp_dir().join(format!("klassic-postgres-{}.kl", std::process::id()));
    fs::write(
        &path,
        "import std.postgres\n\
         import std.result\n\
         val db = connectPostgres(\"postgres://me@127.0.0.1:\" + CommandLine#args()[0] + \"/shop\")\n\
         val nothing: String? = null\n\
         foreach(row in db.query(\"select $1, $2\", [\"it\", nothing])) println([row.text(\"a\"), \"#{row.get(\"b\")}\"])\n\
         println(attempt(() => db.query(\"x\")).isErr())\n\
         println(attempt(() => db.query(\"x\")))\n",
    )
    .expect("source should write");
    let output = run(&path, &[&port.to_string()]);
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "[it, null]\ntrue\nErr(PostgreSQL: the connection is closed)\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    server.join().expect("the server saw what it expected");
}

/// Run `script`, as the user `postgres` where this is root, whom the server
/// refuses to serve.
#[cfg(target_os = "linux")]
fn shell(script: &str) {
    let user = Command::new("id").arg("-u").output().expect("id");
    let output = if user.stdout == b"0\n" {
        Command::new("su")
            .args(["postgres", "-s", "/bin/sh", "-c", script])
            .output()
    } else {
        Command::new("sh").args(["-c", script]).output()
    }
    .expect("a shell");
    assert!(
        output.status.success(),
        "{script}\n{}{}",
        String::from_utf8_lossy(&output.stdout),
        String::from_utf8_lossy(&output.stderr)
    );
}

/// Signing in, types, errors, transactions, pools and encryption with a real
/// server.
#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs the programs of a PostgreSQL server"]
fn client_works_with_a_postgresql_server() {
    struct Stop(String);
    impl Drop for Stop {
        fn drop(&mut self) {
            shell(&self.0);
        }
    }
    let port = TcpListener::bind("127.0.0.1:0")
        .and_then(|listener| listener.local_addr())
        .expect("a free port")
        .port();
    let directory = format!("/tmp/klassic-postgres-{}", std::process::id());
    let path = "PATH=\"$(ls -d /usr/lib/postgresql/*/bin | tail -1):$PATH\"";
    shell(&format!(
        "set -e; {path}; mkdir {directory}; cd {directory}; echo secret > password; \
         initdb -D data -U app -A scram-sha-256 --pwfile=password -E UTF8 --locale=C; \
         openssl req -new -x509 -days 30 -nodes -newkey rsa:2048 -subj /CN=localhost \
           -addext subjectAltName=DNS:localhost -keyout data/server.key -out certificate; \
         cp certificate data/server.crt; chmod 600 data/server.key; \
         sed -i '1i host all old 127.0.0.1/32 md5' data/pg_hba.conf; \
         pg_ctl -w -D data -l log -o '-p {port} -k {directory} -c ssl=on -c fsync=off -c listen_addresses=127.0.0.1' start"
    ));
    let _stop = Stop(format!(
        "{path}; pg_ctl -D {directory}/data -m immediate stop; rm -r {directory}"
    ));
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/postgres");
    let output = run(
        &root.join("client.kl"),
        &[&port.to_string(), &format!("{directory}/certificate")],
    );
    let expected = fs::read_to_string(root.join("client.out")).expect("the expected output");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        expected,
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
