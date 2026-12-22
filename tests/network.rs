//! `std.net` and `std.http` against sockets of this test, so that the other
//! side of each connection is not Klassic too.

use std::fs;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::PathBuf;
use std::process::{Child, Command, Stdio};
use std::sync::atomic::{AtomicU64, Ordering};
use std::thread;
use std::time::Duration;

fn source_file(source: &str) -> PathBuf {
    static NEXT: AtomicU64 = AtomicU64::new(0);
    let unique = NEXT.fetch_add(1, Ordering::Relaxed);
    let path = std::env::temp_dir().join(format!(
        "klassic-network-{}-{unique}.kl",
        std::process::id()
    ));
    fs::write(&path, source).expect("source should write");
    path
}

/// A program that is stopped when the test is done with it.
struct Running {
    program: Child,
    files: [PathBuf; 2],
}

impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.program.kill();
        let _ = self.program.wait();
        for file in &self.files {
            let _ = fs::remove_file(file);
        }
    }
}

/// Start the server in `source`, which prints its port first.
fn start_server(source: &str) -> (Running, u16) {
    let path = source_file(source);
    let executable = path.with_extension(std::env::consts::EXE_EXTENSION);
    let executable = if executable.extension().is_none() {
        path.with_extension("bin")
    } else {
        executable
    };
    let built = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg("build")
        .arg(&path)
        .arg("-o")
        .arg(&executable)
        .output()
        .expect("klassic should run");
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    let mut program = Command::new(&executable)
        .stdout(Stdio::piped())
        .spawn()
        .expect("the server should start");
    let mut line = String::new();
    BufReader::new(program.stdout.take().expect("a pipe"))
        .read_line(&mut line)
        .expect("the server should print its port");
    let running = Running {
        program,
        files: [path, executable],
    };
    (running, line.trim().parse().expect("a port"))
}

/// Send the parts one after another and return the whole answer.
fn exchange(port: u16, parts: &[&[u8]]) -> String {
    let mut stream = TcpStream::connect(("127.0.0.1", port)).expect("the server should listen");
    stream
        .set_read_timeout(Some(Duration::from_secs(30)))
        .expect("a time limit");
    stream.set_nodelay(true).expect("no delay");
    for part in parts {
        stream.write_all(part).expect("the request should be sent");
        thread::sleep(Duration::from_millis(20));
    }
    let mut answer = Vec::new();
    stream
        .read_to_end(&mut answer)
        .expect("the answer should end");
    String::from_utf8_lossy(&answer).into_owned()
}

const SERVER: &str = "import std.net.{listen}\n\
    import std.http\n\
    val listener = listen(0)\n\
    println(listener.port)\n\
    serveOn(listener, (r) => respond(200, \"#{r.method} #{r.path} #{r.query} #{r.body}\"), maxBody = 10)\n";

#[test]
fn http_server_reads_requests_however_they_arrive() {
    let (_running, port) = start_server(SERVER);
    let ok = |body: &str| {
        format!(
            "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: {}\r\nConnection: close\r\n\r\n{body}",
            body.len()
        )
    };
    assert_eq!(
        exchange(port, &[b"GET /a?b=1 HTTP/1.1\r\nHost: x\r\n\r\n"]),
        ok("GET /a b=1 ")
    );
    // In pieces that end anywhere, with a body in chunks.
    assert_eq!(
        exchange(
            port,
            &[
                b"PO",
                b"ST / HTTP/1.1\r\nTransfer-Enc",
                b"oding: chunked\r\n\r\n3\r",
                b"\nab",
                b"c\r\n2;x=y\r\nde\r\n0\r\n",
                b"\r\n"
            ]
        ),
        ok("POST /  abcde")
    );
    // An answer to HEAD has the length but no body.
    let head = exchange(port, &[b"HEAD /a HTTP/1.1\r\n\r\n"]);
    assert!(head.contains("Content-Length: 9\r\n"), "{head}");
    assert!(head.ends_with("\r\n\r\n"), "{head}");
}

#[test]
fn http_server_refuses_what_it_cannot_read_and_goes_on() {
    let (_running, port) = start_server(SERVER);
    let refused: [(&[u8], &str); 7] = [
        (b"nonsense\r\n\r\n", "not an HTTP request"),
        (
            b"POST / HTTP/1.1\r\nContent-Length: -1\r\n\r\n",
            "not a number",
        ),
        (
            b"POST / HTTP/1.1\r\nContent-Length: 11\r\n\r\n",
            "too large",
        ),
        (
            b"POST / HTTP/1.1\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\n",
            "two lengths",
        ),
        (
            b"POST / HTTP/1.1\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n",
            "two lengths",
        ),
        (
            b"POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\nFFFFFFFFFFFFFFFF\r\n",
            "not a number",
        ),
        (b"GET / HTTP/1.1\r\nbad header: 1\r\n\r\n", "without a name"),
    ];
    for (request, reason) in refused {
        let answer = exchange(port, &[request]);
        assert!(answer.starts_with("HTTP/1.1 400 "), "{answer}");
        assert!(answer.contains(reason), "{reason}: {answer}");
    }
    // Clients that leave without a word.
    for _ in 0..40 {
        drop(TcpStream::connect(("127.0.0.1", port)).expect("the server should listen"));
    }
    assert!(exchange(port, &[b"GET / HTTP/1.1\r\n\r\n"]).ends_with("GET /  "));
}

#[test]
fn http_client_reads_answers_of_other_servers() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a free port");
    let port = listener.local_addr().expect("an address").port();
    let answers: [&[u8]; 4] = [
        b"HTTP/1.1 301 Moved\r\nLocation: ../b\r\nContent-Length: 0\r\n\r\n",
        b"HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nX-A: 1\r\nx-a: 2\r\n\r\n\
          5\r\nhello\r\n0\r\nTrailer: t\r\n\r\n",
        b"HTTP/1.0 200 OK\r\n\r\nto the end",
        b"HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\nshort",
    ];
    let server = thread::spawn(move || {
        let mut requests = Vec::new();
        for answer in answers {
            let (mut stream, _) = listener.accept().expect("a connection");
            let mut request = String::new();
            let mut reader = BufReader::new(stream.try_clone().expect("the same connection"));
            while !request.ends_with("\r\n\r\n") {
                assert_ne!(reader.read_line(&mut request).expect("a line"), 0);
            }
            stream.write_all(answer).expect("the answer should be sent");
            requests.push(request);
        }
        requests
    });
    let path = source_file(&format!(
        "import std.http\n\
         import std.result\n\
         val base = \"http://127.0.0.1:{port}\"\n\
         val r = get(base + \"/x/y/a?q\")\n\
         println(\"#{{r.status}} #{{r.header(\"X-A\")}} #{{r.body}}\")\n\
         println(get(base).body)\n\
         println(attempt(() => get(base + \"/short\")).isErr())\n"
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "200 Some(1, 2) hello\nto the end\ntrue\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let requests = server.join().expect("the server should finish");
    assert!(
        requests[0].starts_with(&format!(
            "GET /x/y/a?q HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n"
        )),
        "{}",
        requests[0]
    );
    assert!(requests[1].starts_with("GET /x/b "), "{}", requests[1]);
    assert!(requests[2].starts_with("GET / "), "{}", requests[2]);
}

/// `openssl s_server` with a certificate of its own, which goes into a file.
/// It answers every request with a page that names the cipher.
#[cfg(not(target_os = "macos"))]
fn start_openssl(name: &str, key: &[&str], ciphers: &str) -> (Running, u16) {
    let file = |extension: &str| {
        std::env::temp_dir().join(format!(
            "klassic-tls-{}-{name}.{extension}",
            std::process::id()
        ))
    };
    let (config, certificate) = (file("cnf"), file("pem"));
    fs::write(
        &config,
        "[req]\ndistinguished_name=name\nx509_extensions=v3\nprompt=no\n[name]\nCN=test\n\
         [v3]\nsubjectAltName=DNS:localhost\n",
    )
    .expect("the configuration should write");
    let made = Command::new("openssl")
        .args(["req", "-x509", "-nodes", "-days", "2", "-config"])
        .arg(&config)
        .arg("-newkey")
        .args(key)
        .arg("-keyout")
        .arg(file("key"))
        .arg("-out")
        .arg(&certificate)
        .output()
        .expect("this test needs openssl");
    assert!(
        made.status.success(),
        "{}",
        String::from_utf8_lossy(&made.stderr)
    );
    let mut program = Command::new("openssl")
        .args(["s_server", "-www", "-accept", "0", "-ciphersuites", ciphers])
        .arg("-cert")
        .arg(&certificate)
        .arg("-key")
        .arg(file("key"))
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("the server should start");
    let _ = fs::remove_file(&config);
    let mut lines = BufReader::new(program.stdout.take().expect("a pipe")).lines();
    let port = lines
        .by_ref()
        .map_while(Result::ok)
        .find_map(|line| {
            let address = line.strip_prefix("ACCEPT ")?;
            address.rsplit(':').next()?.trim().parse().ok()
        })
        .expect("the server should print its port");
    // It goes on printing.
    thread::spawn(move || lines.for_each(drop));
    let running = Running {
        program,
        files: [certificate, file("key")],
    };
    (running, port)
}

/// `https` against another implementation of TLS: both ciphers, the kinds of
/// keys that servers have, and a server that nobody vouches for.
#[cfg(not(target_os = "macos"))]
#[test]
fn https_requests_reach_openssl() {
    let source = source_file(
        "import std.http\nimport std.result.{attempt}\n\
         println(attempt(() => get(head(args())).body))\n",
    );
    let chacha = "TLS_CHACHA20_POLY1305_SHA256";
    let aes = "TLS_AES_128_GCM_SHA256";
    let p256 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-256"];
    let p384 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-384"];
    let mut last = None;
    for (name, key, ciphers) in [
        ("rsa", &["rsa:2048"][..], chacha),
        ("p256", &p256[..], aes),
        ("p384", &p384[..], chacha),
    ] {
        let (server, port) = start_openssl(name, key, ciphers);
        let request = |roots: &PathBuf| {
            let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
                .arg(&source)
                .arg("--")
                .arg(format!("https://localhost:{port}/"))
                .env("SSL_CERT_FILE", roots)
                .output()
                .expect("klassic should run");
            String::from_utf8_lossy(&output.stdout).into_owned()
        };
        let page = request(&server.files[0]);
        assert!(page.starts_with("Ok(") && page.contains(ciphers), "{page}");
        if let Some(other) = last.replace(server) {
            let refused = request(&other.files[0]);
            assert!(refused.contains("nobody this system trusts"), "{refused}");
        }
    }
    let _ = fs::remove_file(&source);
}
