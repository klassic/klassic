//! `std.redis` against a server that follows a script, and against a real one if
//! asked: `cargo test --test redis -- --include-ignored`, which needs
//! `redis-server`.

use std::io::{Read, Write};
use std::net::{TcpListener, TcpStream};
use std::process::{Command, Output};
use std::thread::sleep;
use std::time::Duration;

fn run(name: &str, url: &str) -> Output {
    Command::new(env!("CARGO_BIN_EXE_klassic"))
        .arg(format!(
            "{}/tests/redis/{name}.kl",
            env!("CARGO_MANIFEST_DIR")
        ))
        .arg(url)
        .output()
        .expect("klassic should run")
}

/// Read what the client is expected to say and answer it, a few bytes at a time.
fn exchange(stream: &mut TcpStream, expected: &str, answer: &str) {
    let mut said = vec![0; expected.len()];
    stream
        .read_exact(&mut said)
        .expect("the client should say so");
    assert_eq!(String::from_utf8_lossy(&said), expected);
    for part in answer.as_bytes().chunks(7) {
        stream.write_all(part).expect("the client should listen");
        sleep(Duration::from_millis(2));
    }
}

#[test]
fn a_client_speaks_the_protocol_of_redis() {
    let listener = TcpListener::bind("127.0.0.1:0").expect("a port should be free");
    let port = listener.local_addr().expect("address").port();
    let server = std::thread::spawn(move || {
        let next = || listener.accept().expect("the client should connect").0;
        let mut stream = next();
        let select = "*2\r\n$6\r\nSELECT\r\n$1\r\n2\r\n";
        exchange(&mut stream, select, "+OK\r\n");
        exchange(
            &mut stream,
            "*5\r\n$3\r\nSET\r\n$5\r\na key\r\n$13\r\ntwo\r\nlines \u{e9}\r\n$2\r\nEX\r\n$1\r\n9\r\n",
            "+OK\r\n",
        );
        exchange(
            &mut stream,
            "*2\r\n$3\r\nGET\r\n$5\r\na key\r\n",
            "$13\r\ntwo\r\nlines \u{e9}\r\n",
        );
        exchange(
            &mut stream,
            "*2\r\n$4\r\nINCR\r\n$1\r\nn\r\n*2\r\n$4\r\nLPOP\r\n$1\r\nn\r\n*4\r\n$6\r\nLRANGE\r\n$1\r\nl\r\n$1\r\n0\r\n$2\r\n-1\r\n",
            ":-7\r\n-WRONGTYPE no list\r\n*3\r\n$1\r\nx\r\n$-1\r\n*1\r\n$0\r\n\r\n",
        );
        exchange(
            &mut stream,
            "*2\r\n$3\r\nGET\r\n$3\r\ncut\r\n",
            "$100\r\nonly this",
        );
        drop(stream);
        let mut stream = next();
        exchange(&mut stream, select, "+OK\r\n");
        exchange(
            &mut stream,
            "*2\r\n$3\r\nGET\r\n$5\r\nagain\r\n",
            "$2\r\nok\r\n",
        );
        exchange(
            &mut stream,
            "*2\r\n$3\r\nGET\r\n$8\r\nnonsense\r\n",
            "HTTP/1.1 400\r\n",
        );
        let mut stream = next();
        exchange(&mut stream, select, "+OK\r\n");
        exchange(
            &mut stream,
            "*2\r\n$9\r\nSUBSCRIBE\r\n$4\r\nnews\r\n",
            "*3\r\n$9\r\nsubscribe\r\n$4\r\nnews\r\n:1\r\n*3\r\n$7\r\nmessage\r\n$4\r\nnews\r\n$2\r\nhi\r\n",
        );
        let mut stream = next();
        exchange(
            &mut stream,
            "*3\r\n$4\r\nAUTH\r\n$4\r\nuser\r\n$5\r\nwrong\r\n*2\r\n$6\r\nSELECT\r\n$1\r\n2\r\n",
            "-WRONGPASS invalid\r\n",
        );
    });
    let output = run("script", &format!("redis://127.0.0.1:{port}/2"));
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace('\r', ""),
        "true\n\
         two\nlines \u{e9}\n\
         [RedisInt(-7), RedisError(WRONGTYPE no list), RedisList([RedisText(x), RedisNull, RedisList([RedisText()])])]\n\
         Err(Redis: the server closed the connection)\n\
         ok\n\
         Err(Redis: the server does not speak its protocol)\n\
         news: hi\n\
         Err(Redis: WRONGPASS invalid)\n",
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    server.join().expect("the script should be followed");
}

#[test]
#[ignore = "needs redis-server"]
fn client_works_with_a_redis_server() {
    let port = {
        let listener = TcpListener::bind("127.0.0.1:0").expect("a port should be free");
        listener.local_addr().expect("address").port()
    };
    let mut server = Command::new("redis-server")
        .args(["--port", &port.to_string(), "--save", "", "--requirepass"])
        .args(["p@ss", "--dir"])
        .arg(std::env::temp_dir())
        .stdout(std::process::Stdio::null())
        .spawn()
        .expect("redis-server should run");
    for _ in 0..100 {
        if TcpStream::connect(("127.0.0.1", port)).is_ok() {
            break;
        }
        sleep(Duration::from_millis(100));
    }
    let output = run("commands", &format!("redis://:p%40ss@127.0.0.1:{port}/3"));
    let _ = server.kill();
    let _ = server.wait();
    assert_eq!(
        String::from_utf8_lossy(&output.stdout).replace("\r\n", "\n"),
        include_str!("redis/commands.out").replace("\r\n", "\n"),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}
