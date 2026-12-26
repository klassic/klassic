//! `std.mysql`, against a script of the protocol on every system and against a MySQL
//! server where one is installed.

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

fn packet(number: u8, body: &[u8]) -> Vec<u8> {
    let length = u32::try_from(body.len()).expect("a short packet");
    [&length.to_le_bytes()[..3], &[number], body].concat()
}

/// The next packet of the client, which has the number `number`.
fn receive(stream: &mut TcpStream, number: u8) -> Vec<u8> {
    let mut head = [0; 4];
    stream.read_exact(&mut head).expect("a packet");
    assert_eq!(head[3], number);
    let mut body = vec![0; u32::from_le_bytes([head[0], head[1], head[2], 0]) as usize];
    stream.read_exact(&mut body).expect("a body");
    body
}

/// The description of a column.
fn column(name: &str, kind: u8, flags: u16, digits: u8) -> Vec<u8> {
    let mut body = b"\x03def\0\0\0".to_vec();
    body.push(name.len() as u8);
    body.extend(name.as_bytes());
    body.extend(b"\0\x0c\x2d\0\0\x01\0\0");
    body.push(kind);
    body.extend(flags.to_le_bytes());
    body.extend([digits, 0, 0]);
    body
}

const OK: &[u8] = b"\0\0\0\x02\0\0\0";
const END: &[u8] = b"\xfe\0\0\x02\0";

/// What the client sends, byte for byte, and what it makes of the answers.
#[test]
fn a_statement_travels_apart_from_its_values() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a port");
    let port = listener.local_addr().expect("an address").port();
    let server = thread::spawn(move || {
        let (mut stream, _) = listener.accept().expect("a client");
        let mut greeting = b"\x0a8.0.0\0\x01\0\0\0".to_vec();
        greeting.extend(b"12345678\0\xff\xf7\x2d\x02\0\xff\xdf\x15");
        greeting.extend([0; 10]);
        greeting.extend(b"abcdefghijkl\0mysql_native_password\0");
        stream.write_all(&packet(0, &greeting)).expect("a greeting");
        let hello = receive(&mut stream, 1);
        // Neither files of the client nor several statements in one.
        let abilities = u32::from_le_bytes(hello[..4].try_into().expect("four bytes"));
        assert_eq!(abilities & (0x80 | 0x1_0000), 0);
        // SHA1(password) XOR SHA1(nonce + SHA1(SHA1(password)))
        let proof = [
            0x4f, 0x15, 0x22, 0xd6, 0xeb, 0x54, 0x73, 0x7e, 0xda, 0x41, 0x3b, 0x3e, 0x21, 0x9c,
            0xa6, 0xca, 0xeb, 0xe3, 0xdf, 0x2c,
        ];
        assert_eq!(
            hello[32..],
            [&b"me\0\x14"[..], &proof, b"shop\0mysql_native_password\0"].concat()
        );
        stream.write_all(&packet(2, OK)).expect("an answer");
        assert_eq!(
            receive(&mut stream, 0),
            b"\x03set names utf8mb4, time_zone = '+00:00'"
        );
        stream.write_all(&packet(1, OK)).expect("an answer");

        assert_eq!(receive(&mut stream, 0), b"\x16select ?, ?, ?");
        let unknown = column("?", 253, 0, 0);
        let answer = [
            packet(1, b"\0\x07\0\0\0\x05\0\x03\0\0\0\0"),
            packet(2, &unknown),
            packet(3, &unknown),
            packet(4, &unknown),
            packet(5, END),
            packet(6, &unknown),
            packet(7, &unknown),
            packet(8, &unknown),
            packet(9, &unknown),
            packet(10, &unknown),
            packet(11, END),
        ]
        .concat();
        stream.write_all(&answer).expect("an answer");
        // The second one is null, and the third is bytes rather than text.
        assert_eq!(
            receive(&mut stream, 0),
            b"\x17\x07\0\0\0\0\x01\0\0\0\x02\x01\xfd\0\x06\0\xfc\0\x02it\x01\xff"
        );
        let answer = [
            packet(1, b"\x05"),
            packet(2, &column("a", 253, 0, 0)),
            packet(3, &column("b", 8, 32, 0)),
            packet(4, &column("c", 12, 0, 3)),
            packet(5, &column("d", 5, 0, 31)),
            packet(6, &column("e", 253, 0, 0)),
            packet(7, END),
            packet(
                8,
                &[
                    &b"\0\x40\x02it"[..],
                    &u64::MAX.to_le_bytes(),
                    b"\x0b\xea\x07\x0c\x18\x05\x06\x07\x48\xe8\x01\0",
                    &(-0.1_f64).to_le_bytes(),
                ]
                .concat(),
            ),
            packet(9, END),
        ]
        .concat();
        // In pieces that end anywhere.
        for piece in answer.chunks(7) {
            stream.write_all(piece).expect("an answer");
            stream.flush().expect("an answer");
        }

        // A server that asks for a file gets nothing.
        assert_eq!(receive(&mut stream, 0), b"\x03file");
        stream
            .write_all(&packet(1, b"\xfb/etc/passwd"))
            .expect("an answer");
        assert_eq!(receive(&mut stream, 2), b"");
        stream.write_all(&packet(3, OK)).expect("an answer");

        // A row that ends too early.
        assert_eq!(receive(&mut stream, 0), b"\x03cut");
        let answer = [
            packet(1, b"\x01"),
            packet(2, &column("a", 253, 0, 0)),
            packet(3, END),
            packet(4, b"\x09it"),
            packet(5, END),
        ]
        .concat();
        stream.write_all(&answer).expect("an answer");
        let _ = stream.read_to_end(&mut Vec::new());
    });
    let path = std::env::temp_dir().join(format!("klassic-mysql-{}.kl", std::process::id()));
    fs::write(
        &path,
        "import std.mysql\n\
         import std.result\n\
         val db = connectMysql(\"mysql://me:secret@127.0.0.1:\" + CommandLine#args()[0] + \"/shop\")\n\
         val nothing: String? = null\n\
         val bytes = mysqlBytes(Array#fromList([255BY]))\n\
         foreach(row in db.query(\"select ?, ?, ?\", [\"it\", nothing, bytes])) {\n\
           println(row.columns().map((name) => \"#{row.get(name)}\"))\n\
         }\n\
         println(attempt(() => db.query(\"file\")))\n\
         println(attempt(() => db.query(\"cut\")))\n\
         println(attempt(() => db.query(\"x\")))\n",
    )
    .expect("source should write");
    let output = run(&path, &[&port.to_string()]);
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "[it, 18446744073709551615, 2026-12-24 05:06:07.125, -0.1, null]\n\
         Err(MySQL: `load data local` is not supported)\n\
         Err(MySQL: the server sent something that makes no sense)\n\
         Err(MySQL: the connection is closed)\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    server.join().expect("the server saw what it expected");
}

/// Every way of signing in, types, errors, transactions, pools and encryption with a
/// real server.
#[cfg(target_os = "linux")]
#[test]
#[ignore = "needs the programs of a MySQL 8 server"]
fn client_works_with_a_mysql_server() {
    use std::process::{Child, Stdio};
    use std::time::Duration;

    struct Stop(Child, std::path::PathBuf);
    impl Drop for Stop {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
            let _ = fs::remove_dir_all(&self.1);
        }
    }
    let port = TcpListener::bind("127.0.0.1:0")
        .and_then(|listener| listener.local_addr())
        .expect("a free port")
        .port();
    let directory = std::env::temp_dir().join(format!("klassic-mysql-{}", std::process::id()));
    fs::create_dir(&directory).expect("a directory");
    let place = directory.display().to_string();
    let user = Command::new("id").arg("-un").output().expect("id");
    let user = String::from_utf8_lossy(&user.stdout).trim().to_string();
    // `KLASSIC_MYSQLD` names the program where it is not installed.
    let program = std::env::var("KLASSIC_MYSQLD").unwrap_or_else(|_| "mysqld".to_string());
    let shell = |script: &str| {
        let mut command = Command::new("sh");
        command.args(["-c", script]).current_dir(&directory);
        command
    };
    fs::write(
        directory.join("users.sql"),
        "create database shop character set utf8mb4;\n\
         create user app@'%' identified by 'se@cret';\n\
         create user nat@'%' identified with mysql_native_password by 'pw';\n\
         create user s256@'%' identified with sha256_password by 'pw';\n\
         create user nopw@'%' identified by '';\n\
         grant all on *.* to app@'%', nat@'%', s256@'%', nopw@'%';\n",
    )
    .expect("a file");
    // MySQL 8.4 signs nobody in by the old way unless asked to.
    let common = format!(
        "{program} --no-defaults --user={user} --datadir={place}/data --log-error={place}/log.err \
           --loose-mysql-native-password=ON"
    );
    let made = shell(&format!(
        "openssl req -new -x509 -days 30 -nodes -newkey rsa:2048 -subj /CN=localhost \
           -addext subjectAltName=DNS:localhost -keyout key -out certificate 2>/dev/null && \
         {common} --initialize-insecure --init-file={place}/users.sql"
    ))
    .status()
    .expect("a shell");
    let log = || fs::read_to_string(directory.join("log.err")).unwrap_or_default();
    assert!(made.success(), "{}", log());
    let server = shell(&format!(
        "exec {common} --port={port} --bind-address=127.0.0.1 --socket={place}/socket \
           --mysqlx=OFF --skip-log-bin --secure-file-priv=NULL --max-allowed-packet=64M \
           --ssl-cert={place}/certificate --ssl-key={place}/key"
    ))
    .stdout(Stdio::null())
    .spawn()
    .expect("a server");
    let _stop = Stop(server, directory.clone());
    for _ in 0..300 {
        if TcpStream::connect(("127.0.0.1", port)).is_ok() {
            break;
        }
        thread::sleep(Duration::from_millis(100));
    }
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/mysql");
    let output = run(
        &root.join("client.kl"),
        &[
            &port.to_string(),
            &format!("{place}/certificate"),
            "app:se%40cret",
            "nat:pw",
            "s256:pw",
            "nopw",
        ],
    );
    let expected = fs::read_to_string(root.join("client.out")).expect("the expected output");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        expected,
        "{}{}",
        String::from_utf8_lossy(&output.stderr),
        log()
    );
}
