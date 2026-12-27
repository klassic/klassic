//! `std.net` and `std.http` against sockets of this test, so that the other
//! side of each connection is not Klassic too.

use std::fs;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{TcpListener, TcpStream};
use std::path::PathBuf;
use std::process::{Child, ChildStdout, Command, Stdio};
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
    output: Option<BufReader<ChildStdout>>,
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

/// Build the program at `path`; where the executable is.
fn build(path: &PathBuf) -> PathBuf {
    let executable = path.with_extension(std::env::consts::EXE_EXTENSION);
    let executable = if executable.extension().is_none() {
        path.with_extension("bin")
    } else {
        executable
    };
    let built = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg("build")
        .arg(path)
        .arg("-o")
        .arg(&executable)
        .output()
        .expect("klassic should run");
    assert!(
        built.status.success(),
        "{}",
        String::from_utf8_lossy(&built.stderr)
    );
    executable
}

/// Start the server in `source`, which prints its port first.
fn start_server(source: &str) -> (Running, u16) {
    let path = source_file(source);
    let executable = build(&path);
    let mut program = Command::new(&executable)
        .stdout(Stdio::piped())
        .spawn()
        .expect("the server should start");
    let mut line = String::new();
    let mut output = BufReader::new(program.stdout.take().expect("a pipe"));
    output
        .read_line(&mut line)
        .expect("the server should print its port");
    let running = Running {
        program,
        output: Some(output),
        files: [path, executable],
    };
    (running, line.trim().parse().expect("a port"))
}

/// Send the parts one after another and return everything up to the end of the
/// connection, so one of them has to ask for that.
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
    serveOn(listener, (r) => respond(200, \"#{r.method} #{r.path} #{r.query} #{r.body}\"), maxBody = 10, idle = 1500)\n";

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
        exchange(
            port,
            &[b"GET /a?b=1 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"]
        ),
        ok("GET /a b=1 ")
    );
    // In pieces that end anywhere, with a body in chunks.
    assert_eq!(
        exchange(
            port,
            &[
                b"PO",
                b"ST / HTTP/1.1\r\nHost: x\r\nConnection: x, Close\r\nTransfer-Enc",
                b"oding: chunked\r\n\r\n3\r",
                b"\nab",
                b"c\r\n2;x=y\r\nde\r\n0\r\n",
                b"\r\n"
            ]
        ),
        ok("POST /  abcde")
    );
    // An answer to HEAD has the length but no body.
    let head = exchange(port, &[b"HEAD /a HTTP/1.0\r\n\r\n"]);
    assert!(head.contains("Content-Length: 9\r\n"), "{head}");
    assert!(head.ends_with("\r\n\r\n"), "{head}");
}

#[test]
fn http_server_answers_several_requests_on_a_connection() {
    let (_running, port) = start_server(SERVER);
    // The second one is sent before the first is answered, and there is an
    // empty line too many. The last one ends it.
    let answers = exchange(
        port,
        &[
            b"POST /1 HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nab\r\nGET /2 HTTP/1.1\r\nHost: x\r\n\r\n",
            b"GET /3 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\nGET /4 HTTP/1.1\r\nHost: x\r\n\r\n",
        ],
    );
    let bodies = ["POST /1  ab", "GET /2  ", "GET /3  "];
    let expected: String = bodies
        .iter()
        .enumerate()
        .map(|(at, body)| {
            format!(
                "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: {}\r\n{}\r\n{body}",
                body.len(),
                if at == 2 { "Connection: close\r\n" } else { "" }
            )
        })
        .collect();
    assert_eq!(answers, expected);
    // Many clients that keep their connections do not lock others out.
    let mut idle = Vec::new();
    for _ in 0..40 {
        let mut stream = TcpStream::connect(("127.0.0.1", port)).expect("a connection");
        stream
            .write_all(b"GET /idle HTTP/1.1\r\nHost: x\r\n\r\n")
            .expect("the request should be sent");
        stream
            .set_read_timeout(Some(Duration::from_secs(4)))
            .expect("a time limit");
        let mut start = [0; 15];
        stream.read_exact(&mut start).expect("an answer in time");
        assert_eq!(&start, b"HTTP/1.1 200 OK");
        idle.push(stream);
    }
    // Nothing more comes, so the server ends them.
    for mut stream in idle {
        stream
            .set_read_timeout(Some(Duration::from_secs(30)))
            .expect("a time limit");
        stream
            .read_to_end(&mut Vec::new())
            .expect("the connection should end");
    }
}

#[test]
fn http_server_writes_a_header_for_each_cookie() {
    let (_running, port) = start_server(
        "import std.http\n\
         import std.net\n\
         import std.web\n\
         val listener = listen(0)\n\
         println(listener.port)\n\
         val app = router().get(\"/{name}\", (r) =>\n  \
           text(r.place(\"name\") + r.cookie(\"b\")).withCookie(\"x\", \"1\", secure = false).withoutCookie(\"y\"))\n\
         serveOn(listener, app.handler())\n",
    );
    let answer = exchange(
        port,
        &[b"GET /a%20b HTTP/1.1\r\nHost: x\r\nCookie: a=1; b=2\r\nConnection: close\r\n\r\n"],
    );
    assert_eq!(
        answer,
        "HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\n\
         Set-Cookie: x=1; Path=/; HttpOnly; SameSite=Lax\r\n\
         Set-Cookie: y=; Max-Age=0; Path=/; Secure; HttpOnly; SameSite=Lax\r\n\
         Content-Length: 4\r\nConnection: close\r\n\r\na b2"
    );
}

#[test]
fn http_server_refuses_what_it_cannot_read_and_goes_on() {
    let (_running, port) = start_server(SERVER);
    let refused: [(&[u8], &str); 9] = [
        (b"nonsense\r\n\r\n", "not an HTTP request"),
        (
            b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: -1\r\n\r\n",
            "not a number",
        ),
        (
            b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 11\r\n\r\n",
            "too large",
        ),
        (
            b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\n",
            "two lengths",
        ),
        (
            b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n",
            "two lengths",
        ),
        (
            b"POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nFFFFFFFFFFFFFFFF\r\n",
            "not a number",
        ),
        (b"GET / HTTP/1.1\r\nHost: x\r\nbad header: 1\r\n\r\n", "without a name"),
        (b"GET / HTTP/1.1\r\nAccept: */*\r\n\r\n", "names no host"),
        (
            b"GET / HTTP/1.1\r\nHost: a\r\nHost: b\r\n\r\n",
            "names two hosts",
        ),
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
    assert!(exchange(port, &[b"GET / HTTP/1.0\r\n\r\n"]).ends_with("GET /  "));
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

#[test]
fn http_session_uses_connections_again() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a free port");
    let port = listener.local_addr().expect("an address").port();
    let plain: &'static [u8] = b"HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok";
    let chunked: &'static [u8] =
        b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n2\r\nok\r\n0\r\n\r\n";
    let last: &'static [u8] =
        b"HTTP/1.1 200 OK\r\nConnection: Close\r\nContent-Length: 2\r\n\r\nok";
    let to_the_end: &'static [u8] = b"HTTP/1.1 200 OK\r\n\r\nok";
    let nothing: &'static [u8] = b"";
    // What each connection answers before it ends.
    let connections: [Vec<&'static [u8]>; 5] = [
        vec![plain, chunked, last],
        vec![to_the_end],
        // Ends without having said so, and once with the request unanswered.
        vec![plain],
        vec![plain, nothing],
        vec![plain],
    ];
    let server = thread::spawn(move || {
        let mut requests = Vec::new();
        for answers in connections {
            let (mut stream, _) = listener.accept().expect("a connection");
            let mut reader = BufReader::new(stream.try_clone().expect("the same connection"));
            let mut lines = Vec::new();
            for answer in answers {
                let mut request = String::new();
                while !request.ends_with("\r\n\r\n") {
                    assert_ne!(reader.read_line(&mut request).expect("a line"), 0);
                }
                assert!(!request.contains("Connection:"), "{request}");
                lines.push(request.lines().next().expect("a line").to_owned());
                stream.write_all(answer).expect("the answer should be sent");
            }
            requests.push(lines);
        }
        requests
    });
    let path = source_file(&format!(
        "import std.http\n\
         val s = session()\n\
         val base = \"http://127.0.0.1:{port}/\"\n\
         foreach(name in [\"1\" \"2\" \"3\" \"4\" \"5\"]) {{ println(s.get(base + name).body) }}\n\
         sleep(300)\n\
         println(s.post(base + \"6\", \"\").body)\n\
         println(s.get(base + \"7\").body)\n\
         s.close()\n"
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "ok\n".repeat(7),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    let line = |method: &str, name: u32| format!("{method} /{name} HTTP/1.1");
    assert_eq!(
        server.join().expect("the server should finish"),
        [
            vec![line("GET", 1), line("GET", 2), line("GET", 3)],
            vec![line("GET", 4)],
            vec![line("GET", 5)],
            // The one without an answer is sent again.
            vec![line("POST", 6), line("GET", 7)],
            vec![line("GET", 7)],
        ]
    );
}

/// Files with a new certificate for `localhost` and its key.
fn make_certificate(name: &str, key: &[&str]) -> [PathBuf; 2] {
    let file = |extension: &str| {
        std::env::temp_dir().join(format!(
            "klassic-tls-{}-{name}.{extension}",
            std::process::id()
        ))
    };
    let (config, certificate, secret) = (file("cnf"), file("pem"), file("key"));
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
        .arg(&secret)
        .arg("-out")
        .arg(&certificate)
        .output()
        .expect("this test needs openssl");
    assert!(
        made.status.success(),
        "{}",
        String::from_utf8_lossy(&made.stderr)
    );
    let _ = fs::remove_file(&config);
    [certificate, secret]
}

/// `openssl s_server` with a certificate of its own, which goes into a file.
/// It answers every request with a page that names the cipher.
#[cfg(not(target_os = "macos"))]
fn start_openssl(name: &str, key: &[&str], options: &[&str]) -> (Running, u16) {
    let [certificate, secret] = make_certificate(name, key);
    let mut program = Command::new("openssl")
        .args(["s_server", "-www", "-accept", "0"])
        .args(options)
        .arg("-cert")
        .arg(&certificate)
        .arg("-key")
        .arg(&secret)
        .stdout(Stdio::piped())
        .stderr(Stdio::null())
        .spawn()
        .expect("the server should start");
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
        output: None,
        files: [certificate, secret],
    };
    (running, port)
}

/// `https` against another implementation of TLS: both versions and ciphers,
/// the kinds of keys that servers have, servers that want another key exchange,
/// and one that nobody vouches for.
#[cfg(not(target_os = "macos"))]
#[test]
fn https_requests_reach_openssl() {
    let source = source_file(
        "import std.http\nimport std.result.{attempt}\n\
         println(attempt(() => get(head(args())).body))\n",
    );
    let program = build(&source);
    let chacha = "TLS_CHACHA20_POLY1305_SHA256";
    let aes = "TLS_AES_128_GCM_SHA256";
    let p256 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-256"];
    let p384 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-384"];
    let rsa = ["rsa:2048"];
    let mut last = None;
    for (name, key, options, cipher) in [
        ("rsa", &rsa[..], &["-ciphersuites", chacha][..], chacha),
        ("p256", &p256, &["-ciphersuites", aes], aes),
        ("p384", &p384, &["-ciphersuites", chacha], chacha),
        ("retry", &rsa, &["-groups", "P-256"], chacha),
        (
            "rsa-older",
            &rsa,
            &["-tls1_2", "-cipher", "ECDHE-RSA-AES128-GCM-SHA256"],
            "ECDHE-RSA-AES128-GCM-SHA256",
        ),
        (
            "p256-older",
            &p256,
            &["-tls1_2", "-groups", "P-384:P-256"],
            "ECDHE-ECDSA-CHACHA20-POLY1305",
        ),
    ] {
        let (server, port) = start_openssl(name, key, options);
        let request = |roots: &PathBuf| {
            let output = Command::new(&program)
                .arg(format!("https://localhost:{port}/"))
                .env("SSL_CERT_FILE", roots)
                .output()
                .expect("the program should run");
            String::from_utf8_lossy(&output.stdout).into_owned()
        };
        let page = request(&server.files[0]);
        assert!(page.starts_with("Ok(") && page.contains(cipher), "{page}");
        if let Some(other) = last.replace(server) {
            let refused = request(&other.files[0]);
            assert!(refused.contains("nobody this system trusts"), "{refused}");
        }
    }
    let _ = fs::remove_file(&program);
    let _ = fs::remove_file(&source);
}

/// The server's side against the same, with the keys it can have.
#[cfg(target_os = "linux")]
#[test]
fn https_server_answers_openssl() {
    let p256 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-256"];
    for (name, key, options) in [
        ("serve-rsa", &["rsa:2048"][..], &[][..]),
        (
            "serve-p256",
            &p256,
            // Its first share is for a group the server does not have.
            &[
                "-groups",
                "P-521:P-256",
                "-ciphersuites",
                "TLS_AES_128_GCM_SHA256",
            ],
        ),
    ] {
        let [certificate, secret] = make_certificate(name, key);
        let (_running, port) = start_server(&format!(
            "import std.net.{{listen}}\n\
             import std.http\n\
             import std.tls.{{identity}}\n\
             def start(greeting: String): Unit = {{\n\
               val who = identity(FileInput#all({certificate:?}), FileInput#all({secret:?}))\n\
               val listener = listen(0)\n\
               println(listener.port)\n\
               serveTlsOn(listener, (r) => respond(200, greeting + r.path), who)\n\
             }}\n\
             start(\"hello \")\n"
        ));
        let client = |options: &[&str]| {
            let mut program = Command::new("openssl")
                .args(["s_client", "-verify_return_error", "-ign_eof", "-connect"])
                .arg(format!("localhost:{port}"))
                .arg("-CAfile")
                .arg(&certificate)
                .args(options)
                .stdin(Stdio::piped())
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .expect("this test needs openssl");
            let mut input = program.stdin.take().expect("a pipe");
            // It may have given up already.
            let _ = input
                .write_all(b"GET /1 HTTP/1.1\r\nHost: x\r\n\r\nGET /2 HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n");
            let output = program.wait_with_output().expect("openssl should end");
            String::from_utf8_lossy(&output.stdout).into_owned()
        };
        let answer = client(options);
        assert!(answer.contains("Verify return code: 0"), "{answer}");
        assert!(answer.contains("hello /1"), "{answer}");
        assert!(answer.contains("hello /2"), "{answer}");
        assert!(!client(&["-tls1_2"]).contains("hello"));
        // What is spoken is chosen while the encryption is agreed on.
        for (offer, chosen) in [
            ("x,http/1.1,h2", "ALPN protocol: h2"),
            ("http/1.1", "ALPN protocol: http/1.1"),
            ("x", "No ALPN negotiated"),
        ] {
            let mut offering = options.to_vec();
            offering.extend(["-alpn", offer]);
            let answer = client(&offering);
            assert!(answer.contains(chosen), "{offer}: {answer}");
        }
        for file in [certificate, secret] {
            let _ = fs::remove_file(file);
        }
    }
}

/// A session speaks HTTP/2 with servers that do: many threads, one connection.
#[cfg(not(target_os = "macos"))]
#[test]
fn http_session_shares_one_connection_over_http2() {
    let p256 = ["ec", "-pkeyopt", "ec_paramgen_curve:P-256"];
    let [certificate, secret] = make_certificate("session-two", &p256);
    let (_running, port) = start_server(&format!(
        "import std.net.{{listen}}\n\
         import std.http\n\
         import std.option\n\
         import std.tls.{{identity}}\n\
         val who = identity(FileInput#all({certificate:?}), FileInput#all({secret:?}))\n\
         val listener = listen(0)\n\
         println(listener.port)\n\
         serveTlsOn(listener, (r) => {{\n\
           if(r.path == \"/move\") respond(302, \"\").withHeader(\"Location\", \"/there\").withHeader(\"Set-Cookie\", \"a=1\")\n\
           else if(r.path == \"/lines\") respondStream(200, \"text/plain\", (out) => foreach(n in [1 2 3]) out.write(\"#{{n}}\\n\"))\n\
           else respond(200, \"#{{r.method}} #{{r.path}} #{{length(r.body)}} #{{r.header(\"cookie\").getOrElse(\"-\")}}\")\n\
         }}, who, idle = 1500)\n"
    ));
    let path = source_file(&format!(
        "import std.concurrent\n\
         import std.http\n\
         import std.list\n\
         val s = session()\n\
         val base = \"https://localhost:{port}\"\n\
         println(s.get(base + \"/a?b\").body)\n\
         println(s.post(base + \"/b\", \"x\".repeat(300000)).body)\n\
         println(s.get(base + \"/move\").status)\n\
         println(s.get(base + \"/there\").body)\n\
         println(s.request(\"HEAD\", base + \"/c\").body == \"\")\n\
         println(s.getStream(base + \"/lines\", (r, reader) => reader.readAll().replaceAll(\"\\n\", \";\")))\n\
         val asked = range(0, 8).map((i) => task(() => s.post(base + \"/#{{i}}\", \"abc\").body))\n\
         println(asked.map((t) => t.await()))\n\
         println(\"#{{s.shared.size()}} #{{s.open.size()}}\")\n\
         sleep(2500)\n\
         println(s.post(base + \"/later\", \"abc\").body)\n\
         s.close()\n\
         println(s.shared.size())\n"
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .env("SSL_CERT_FILE", &certificate)
        .output()
        .expect("klassic should run");
    assert_eq!(
        String::from_utf8_lossy(&output.stdout),
        "GET /a 0 -\nPOST /b 300000 -\n200\nGET /there 0 a=1\ntrue\n1;2;3;\n\
         [POST /0 3 a=1, POST /1 3 a=1, POST /2 3 a=1, POST /3 3 a=1, POST /4 3 a=1, \
         POST /5 3 a=1, POST /6 3 a=1, POST /7 3 a=1]\n1 0\nPOST /later 3 a=1\n0\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    for file in [path, certificate, secret] {
        let _ = fs::remove_file(file);
    }
}

/// One frame of a WebSocket client.
fn client_frame(first: u8, data: &[u8]) -> Vec<u8> {
    let mask = [1, 2, 3, 4];
    let mut frame = vec![first, 128 | data.len() as u8];
    frame.extend(mask);
    frame.extend(data.iter().zip(mask.iter().cycle()).map(|(a, b)| a ^ b));
    frame
}

const ECHO: &str = "import std.net.{listen}\n\
    import std.http\n\
    import std.websocket\n\
    val listener = listen(0)\n\
    println(listener.port)\n\
    def echo(s: WebSocket): Unit = {\n\
      mutable more = true\n\
      while(more) {\n\
        val message = s.receive()\n\
        if(message == null) more = false\n\
        else message match {\n\
          case TextMessage(text) => s.send(text)\n\
          case BinaryMessage(bytes) => s.sendBytes(bytes)\n\
        }\n\
      }\n\
    }\n\
    serveOn(listener, (r) => webSocket(r, (s) => echo(s), protocols = [\"two\"], maxMessage = 100000), threads = 2)\n";

/// The same without a thread for each socket.
const ECHO_BY_EVENTS: &str = "import std.net.{listen}\n\
    import std.http\n\
    import std.websocket\n\
    val listener = listen(0)\n\
    println(listener.port)\n\
    def answer(s: WebSocket, message: Message): Unit = message match {\n\
      case TextMessage(\"fail\") => __fail(\"asked to\")\n\
      case TextMessage(\"leave\") => { s.close(4001, \"asked to\"); s.close() }\n\
      case TextMessage(text) => s.send(text)\n\
      case BinaryMessage(bytes) => s.sendBytes(bytes)\n\
    }\n\
    serveOn(listener, (r) => webSocketEvents(r, (s, message) => answer(s, message),\n  \
      opened = (s) => if(r.path == \"/greet\") s.send(\"welcome\"), ended = (s) => println(\"ended #{s.closeCode()}\"),\n  \
      protocols = [\"two\"], maxMessage = 100000), threads = 2)\n";

#[test]
fn web_sockets_follow_the_protocol() {
    for server in [ECHO, ECHO_BY_EVENTS] {
        check_web_socket_protocol(server);
    }
}

#[test]
fn many_web_sockets_share_a_few_threads() {
    let (mut running, port) = start_server(ECHO_BY_EVENTS);
    let path = source_file(&format!(
        "import std.websocket\n\
         val url = \"ws://127.0.0.1:{port}/greet\"\n\
         val many: Array<WebSocket> = Array#empty()\n\
         while(many.size() < 400) many.push(connectWebSocket(url))\n\
         mutable greeted = 0\n\
         foreach(s in many) if(s.receiveText() == \"welcome\") greeted += 1\n\
         foreach(s in many) s.send(\"a\")\n\
         foreach(s in many) s.send(\"b\")\n\
         mutable answered = 0\n\
         foreach(s in many) if(s.receiveText() == \"a\" && s.receiveText() == \"b\") answered += 1\n\
         println(\"#{{greeted}} #{{answered}}\")\n\
         foreach(word in [\"fail\", \"leave\"]) {{\n\
           val s = many.pop()\n\
           s.send(word)\n\
           println(\"#{{s.receive()}} #{{s.closeCode()}}\")\n\
         }}\n\
         foreach(s in many) s.close()\n"
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace('\r', ""),
        "400 400\nnull 1011\nnull 4001\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    // Each of them ends once.
    let mut ends = Vec::new();
    let lines = running.output.take().expect("the output of the server");
    for line in lines.lines().take(400) {
        ends.push(line.expect("a line").trim().to_owned());
    }
    ends.sort();
    assert_eq!(ends[0], "ended 1000");
    assert_eq!(ends[397], "ended 1000");
    assert_eq!(ends[398..], ["ended 1011", "ended 4001"]);
}

fn check_web_socket_protocol(server: &str) {
    let (_running, port) = start_server(server);
    let open = "GET / HTTP/1.1\r\nHost: here\r\nUpgrade: WebSocket\r\n\
        Connection: keep-alive, Upgrade\r\nSec-WebSocket-Version: 13\r\n\
        Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n";
    let talk = |frames: &[Vec<u8>]| {
        let mut parts = vec![format!("{open}\r\n").into_bytes()];
        parts.extend(frames.iter().cloned());
        let parts: Vec<&[u8]> = parts.iter().map(Vec::as_slice).collect();
        let answer = exchange(port, &parts);
        let (head, rest) = answer.split_once("\r\n\r\n").expect("a head");
        assert!(head.starts_with("HTTP/1.1 101 "), "{head}");
        // The example of RFC 6455.
        assert!(head.contains("s3pPLMBiTxaQ9kYGzzhZRbK+xOo="), "{head}");
        rest.to_owned()
    };
    // A ping between the parts of a message, then the end.
    let answer = talk(&[
        client_frame(0x01, b"Hel"),
        client_frame(0x89, b"p"),
        client_frame(0x80, b"lo"),
        client_frame(0x88, &[3, 232]),
    ]);
    assert!(answer.contains("\u{1}p"), "{answer:?}");
    assert!(answer.contains("\u{5}Hello"), "{answer:?}");
    for (frame, reason) in [
        (vec![0x81, 1, b'a'], "not masked"),
        (client_frame(0xc1, b"a"), "flags"),
        (client_frame(0x83, b""), "unknown kind"),
        (client_frame(0x80, b"a"), "out of order"),
        (client_frame(0x81, &[0xff]), "not UTF-8"),
        (client_frame(0x09, b""), "divided"),
        (client_frame(0x88, &[3, 237]), "impossible code"),
    ] {
        let answer = talk(&[frame]);
        assert!(answer.contains(reason), "{reason}: {answer:?}");
    }
    let foreign = format!("{open}Origin: http://elsewhere\r\n\r\n");
    let refused = exchange(port, &[foreign.replace("keep-alive", "close").as_bytes()]);
    assert!(refused.starts_with("HTTP/1.1 403 "), "{refused}");
    let plain = exchange(
        port,
        &[b"GET / HTTP/1.1\r\nHost: here\r\nConnection: close\r\n\r\n"],
    );
    assert!(plain.starts_with("HTTP/1.1 426 "), "{plain}");
}

#[test]
fn web_socket_clients_and_servers_understand_each_other() {
    let (_running, port) = start_server(ECHO);
    let path = source_file(&format!(
        "import std.websocket\n\
         import std.result.{{attempt}}\n\
         def lengthOf(text: String?): Int = if(text == null) -1 else length(text)\n\
         val s = connectWebSocket(\"ws://127.0.0.1:{port}/\", protocols = [\"one\", \"two\"])\n\
         println(s.protocol)\n\
         foreach(n in [0, 125, 126, 65535, 65536]) {{\n\
           s.send(repeat(\"x\", n))\n\
           println(lengthOf(s.receiveText()))\n\
         }}\n\
         s.sendBytes(Array#fromList([0BY, 255BY]))\n\
         println(s.receive())\n\
         s.send(repeat(\"x\", 100001))\n\
         println(s.receive())\n\
         println(s.closeCode())\n\
         println(attempt(() => s.send(\"late\")))\n\
         // More at once than the server has threads.\n\
         val many = map([1, 2, 3, 4, 5, 6, 7, 8])((n) => connectWebSocket(\"ws://127.0.0.1:{port}/\"))\n\
         foreach(each in many) each.send(\"hi\")\n\
         foreach(each in many) print(each.receiveText())\n\
         foreach(each in many) each.close()\n\
         println(\"\")\n"
    ));
    let executable = build(&path);
    let output = Command::new(&executable).output().expect("it should run");
    let _ = fs::remove_file(&path);
    let _ = fs::remove_file(&executable);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace('\r', ""),
        "two\n0\n125\n126\n65535\n65536\nBinaryMessage([0, 255])\nnull\n1009\n\
         Err(the WebSocket is closed)\nhihihihihihihihi\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn tokens_are_signed_with_keys_of_openssl() {
    for (name, key, algorithm) in [
        ("token-rsa", &["rsa:2048"][..], "RS256"),
        (
            "token-p256",
            // The openssl of macOS may write the curve itself instead of its name.
            &[
                "ec",
                "-pkeyopt",
                "ec_paramgen_curve:P-256",
                "-pkeyopt",
                "ec_param_enc:named_curve",
            ][..],
            "ES256",
        ),
    ] {
        let [certificate, secret] = make_certificate(name, key);
        let path = source_file(&format!(
            "import std.jwt\n\
             import std.result.{{attempt}}\n\
             record Claims {{ sub: String }}\n\
             def read(token: String, key: TokenKey): Claims = readToken(token, key)\n\
             val signing = signingKey(FileInput#all({secret:?}))\n\
             val checking = verifyingKey(FileInput#all({certificate:?}))\n\
             println(signing.algorithm)\n\
             val token = signToken(Claims {{ sub = \"ann\" }}, signing, 60L)\n\
             println(read(token, checking))\n\
             println(read(token, signing))\n\
             println(attempt(() => read(substring(token, 0, length(token) - 8) + \"AAAAAAAA\", checking)))\n\
             println(attempt(() => signToken(Claims {{ sub = \"ann\" }}, checking)))\n"
        ));
        let executable = build(&path);
        let output = Command::new(&executable).output().expect("it should run");
        for file in [&path, &executable, &certificate, &secret] {
            let _ = fs::remove_file(file);
        }
        assert_eq!(
            String::from_utf8_lossy(&output.stdout).replace('\r', ""),
            format!(
                "{algorithm}\nClaims {{ sub = ann }}\nClaims {{ sub = ann }}\n\
                 Err(the token is not signed with this key)\nErr(this key can only check tokens)\n"
            ),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
    }
}

#[test]
fn http_sessions_keep_cookies_and_unpack_answers() {
    let (_running, port) = start_server(
        "import std.http\n\
         import std.net\n\
         import std.web\n\
         val listener = listen(0)\n\
         println(listener.port)\n\
         val app = (r: Request) => {\n\
           val said = \"#{r.path} \" + r.cookies() + repeat(\" more\", 300)\n\
           if(r.path == \"/login\") respond(302, \"\").withHeader(\"Location\", \"/a/home\")\n\
             .withCookie(\"id\", \"1\", secure = false).withCookie(\"deep\", \"2\", path = \"/a\", secure = false)\n\
             .withCookie(\"hidden\", \"3\").withCookie(\"far\", \"4\", domain = \"example.org\", secure = false)\n\
           else if(r.path == \"/logout\") respond(200, said).withoutCookie(\"id\")\n\
           else respond(200, said)\n\
         }\n\
         serveOn(listener, compressed(app))\n",
    );
    let path = source_file(&format!(
        "import std.http\n\
         val base = \"http://127.0.0.1:{port}\"\n\
         val s = session()\n\
         def show(r: Response): Unit = println(\"#{{length(r.body)}} #{{substring(r.body, 0, 40)}} #{{Map#containsKey(r.headers, \"content-encoding\")}}\")\n\
         show(s.get(base + \"/login\"))\n\
         show(s.get(base + \"/ab\"))\n\
         show(s.get(base + \"/logout\"))\n\
         show(s.get(base + \"/a\"))\n\
         show(get(base + \"/a\"))\n\
         val raw = get(base + \"/a\", %[\"Accept-Encoding\": \"gzip\"])\n\
         println(\"#{{raw.headers[\"content-encoding\"]}} #{{raw.bytes().size() < 200}}\")\n\
         s.keepCookie(\"https://a.example.org/x/y\", \"l=ja; Domain=.Example.org; Expires=Wed, 21-Oct-99 07:28:00 GMT\")\n\
         s.keepCookie(\"https://a.example.org/x/y\", \"l=ja; Domain=.Example.org; Expires=Wed, 21 Oct 2099 07:28:00 GMT\")\n\
         s.keepCookie(\"https://a.example.org/\", \"one=1; Domain=org\")\n\
         s.keepCookie(\"https://a.example.org/\", \"two=2; Domain=b.example.org\")\n\
         s.keepCookie(\"https://a.example.org/\", \"three=3; Secure\")\n\
         println([s.cookies(\"http://example.org/x/z\"), s.cookies(\"http://example.org/xy\"), s.cookies(\"https://a.example.org/x\"), s.cookies(\"http://a.example.org/x\")])\n\
         s.forgetCookies()\n\
         println(s.cookies(\"https://a.example.org/x\"))\n\
         s.close()\n"
    ));
    let output = Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(&path)
        .output()
        .expect("klassic should run");
    let _ = fs::remove_file(&path);
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace('\r', ""),
        "1528 /a/home [(deep, 2), (id, 1)] more more m false\n\
         1513 /ab [(id, 1)] more more more more more m false\n\
         1517 /logout [(id, 1)] more more more more mo false\n\
         1523 /a [(deep, 2), (id, 1)] more more more m false\n\
         1505 /a [] more more more more more more more false\n\
         gzip true\n\
         [[(l, ja)], [], [(l, ja), (three, 3)], [(l, ja)]]\n\
         []\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
