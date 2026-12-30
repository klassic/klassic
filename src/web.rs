//! Only serve the generated application. Never expose project files.
use std::io::{self, Read, Write};
use std::net::TcpListener;
use std::time::Duration;

pub fn bundle(stem: &str) -> (String, String) {
    (
        include_str!("browser.html").replace("KLASSIC_SCRIPT", &format!("{stem}.js")),
        include_str!("browser.js").replace("KLASSIC_BINARY", &format!("{stem}.wasm")),
    )
}

pub fn serve(bytes: Vec<u8>) -> io::Result<()> {
    let (html, js) = bundle("main");
    let listener = TcpListener::bind(("127.0.0.1", 8080))?;
    eprintln!("Serving http://127.0.0.1:8080/");
    for connection in listener.incoming() {
        let Ok(mut stream) = connection else { continue };
        stream.set_read_timeout(Some(Duration::from_secs(3)))?;
        stream.set_write_timeout(Some(Duration::from_secs(5)))?;
        let mut buf = [0; 8192];
        let Ok(n) = stream.read(&mut buf) else {
            continue;
        };
        let path = std::str::from_utf8(&buf[..n])
            .ok()
            .and_then(|s| s.strip_prefix("GET "))
            .and_then(|s| s.split_once(' '))
            .map(|(path, _)| path.split_once('?').map_or(path, |(p, _)| p));
        let (status, mime, data) = match path {
            Some("/" | "/main.html") => ("200 OK", "text/html; charset=utf-8", html.as_bytes()),
            Some("/main.js") => ("200 OK", "text/javascript", js.as_bytes()),
            Some("/main.wasm") => ("200 OK", "application/wasm", bytes.as_slice()),
            _ => ("404 Not Found", "text/plain", &[][..]),
        };
        let _=write!(stream,"HTTP/1.1 {status}\r\nContent-Type: {mime}\r\nContent-Length: {}\r\nCache-Control: no-store\r\nConnection: close\r\n\r\n",data.len()).and_then(|_|stream.write_all(data));
    }
    Ok(())
}
