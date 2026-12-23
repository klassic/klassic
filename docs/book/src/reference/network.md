# Networking

`std.net` has connections over TCP, `std.tls` encrypts them, and `std.http` has
a client and a server for HTTP. All are written in Klassic over the system calls, on every target, and a Linux
program that uses them stays one static executable.

An operation that fails is a run-time error. Wrap it in
[`attempt`](./stdlib-modules.md#stdresult) to go on.

## HTTP requests

```klassic,norun
import std.http

val r = get("https://example.com/")
println(r.status)                        // 200
println(r.header("Content-Type"))        // Some(text/html)
println(r.body)

post("http://localhost:8080/items", "{\"name\": \"pen\"}")
request("DELETE", "http://localhost:8080/items/1", %["X-Token": "abc"])
```

- `get(url, headers)` follows up to ten redirections. To another server it
  does not take the headers `Authorization` and `Cookie` along.
- `post(url, body, contentType)` sends JSON unless told otherwise.
- `request(method, url, headers, body, timeout)` sends anything, and follows
  nothing. `timeout` is how many milliseconds may pass without progress, 30000
  if left out.

The answer has a `status`, `headers` (names in lower case) and a `body`. A
status like 404 is an answer, not an error; `isOk()` tells whether it is 200 to
299. `bytes()` returns a body that is not text. `encodeUrl(text)` and
`decodeUrl(text)` write and read text as part of an address.

An address with `https` is encrypted, as the next but one section describes.

### Several requests to one server

Connecting takes time, with `https` often more than the request itself. A
session keeps its connections and uses them again:

```klassic,norun
import std.http

val s = session()
foreach(id in [1 2 3]) {
  println(s.get("https://example.com/items/#{id}").status)
}
s.close()
```

It has `get`, `post` and `request` like the functions above. A server may end a
connection that is not in use; the session then opens another one. If that
happens just while a `GET`, `HEAD`, `PUT`, `DELETE` or `OPTIONS` is on its way,
it is sent again; anything else fails. A session is for one thread at a time.

## An HTTP server

```klassic,norun
import std.http
import std.option

serve(8080, (r) =>
  if(r.path == "/hello") respond(200, "Hello, #{r.parameter("name").getOrElse("you")}!")
  else if(r.method == "POST") respond(201, r.body, "application/json")
  else respond(404, "nothing here"))
```

The function gets a request with `method`, `path`, `query`, `headers` and
`body`, and returns the answer. `r.parameter("name")` reads the query and
`r.header("Accept")` a header. `respond(...).withHeader(name, value)` adds a
header.

- Only programs on the same machine can connect. `serve(8080, f, host =
  "0.0.0.0")` lets others in.
- Requests are answered on 16 threads, so the function runs several times at
  once: what it changes needs a [lock](../native/concurrency.md#locks).
  `serveOn(listen(8080), f, threads = 4, maxBody = 1000000)` sets the
  number, and the longest body in bytes.
- An error in the function is reported on standard error and answered with 500.
- A connection serves further requests until the client is done, or sends
  nothing for five seconds. While most threads are busy, it is ended after an
  answer, so that new clients get their turn.

### With encryption

```klassic,norun
import std.http
import std.tls

val who = identity(FileInput#all("fullchain.pem"), FileInput#all("privkey.pem"))
serveTls(443, (r) => respond(200, "hello"), who, host = "0.0.0.0")
```

`identity(certificates, key)` takes the texts of two PEM files: the certificate
of the server, followed by those that lead to an authority, and its secret key,
RSA of 2048 bits or more or P-256, without a password. These are the files that
Let's Encrypt hands out. `serveTlsOn(listener, f, who, threads, maxBody)` is to
`serveTls` what `serveOn` is to `serve`.

Clients must speak TLS 1.3, as browsers have since 2020. The program reads the
certificate once, so it has to be started again when there is a new one. Read
the next section before others depend on it.

## Encryption

`https` and `std.tls` use TLS 1.3, and requests to servers that know nothing
newer TLS 1.2, written in Klassic like the rest.

> **Nobody but its author has reviewed this code.** It is tested against OpenSSL,
> published test vectors, and servers and certificates that break the rules.
> That finds mistakes, but it is no audit. Where much depends on secrecy, use a
> library that has had one.

```klassic,norun
import std.tls

val c = connectTls("example.com", 443)
c.write("GET / HTTP/1.0\r\nHost: example.com\r\n\r\n")
println(c.readLine())          // Some(HTTP/1.0 200 OK)
c.close()
```

- `connectTls(host, port, roots, timeout)` returns a connection like those of
  `std.net`. `secure(connection, host, roots)` encrypts one that is open
  already, for example through a proxy; if it fails, the connection is closed.
- The server must have a certificate for `host` that leads to an authority the
  system trusts. There is no way to turn that off.
- Linux programs read the list of authorities from
  `/etc/ssl/certs/ca-certificates.crt` or where other distributions keep it,
  macOS programs from `/etc/ssl/cert.pem`. On Windows the system itself judges the
  certificates.
- To trust an authority of your own, pass the text of a PEM file as `roots`, or
  name the file in the environment variable `SSL_CERT_FILE`. Either replaces the
  list of the system.
- Keys are agreed on with X25519, P-256 or P-384, and the ciphers are
  ChaCha20-Poly1305 and AES-128-GCM. In TLS 1.2, nothing else is accepted
  either: no key exchange without forward secrecy, no CBC. Certificates signed
  with SHA-1 are refused, and RSA keys below 2048 bits.
- `secureAs(connection, who)` is the other side: it encrypts a connection that a
  listener accepted, with an `identity` as above.
- Whether a certificate has been revoked is not checked.

## Connections

```klassic,norun
import std.net

val server = listen(7000)
thread(() => {
  val c = server.accept()
  println(c.readLine())        // Some(hello)
  c.write("bye\n")
  c.close()
})

val c = connect("localhost", 7000)
c.write("hello\n")
println(c.readAll())           // bye
c.close()
```

- `connect(host, port)` tries the addresses of `host`, IPv4 or IPv6, in turn.
- `listen(port, host)` waits at a port; port 0 takes a free one, which
  `server.port` tells. `accept()` returns the next connection.
- `readLine()` returns `None` at the end, `readAll()` everything up to it,
  `readBytes(n)` and `readText(n)` the next `n` bytes, and `readSome()` what
  has arrived. `ready(millis)` waits up to that long and tells whether there is
  something to read, or the end.
- `write(text)` and `writeBytes(bytes)` send all of it. `finish()` tells the
  other side that nothing more follows.
- `timeout(millis)` ends reading and writing that makes no progress.
- `resolve(host)` lists the addresses of a name. Linux programs read
  `/etc/hosts` and ask the name servers of `/etc/resolv.conf` themselves.

A connection is not closed by itself: call `close()`, best in a
[`cleanup`](../tour/cleanup.md) clause.

With `--gc=legacy` a thread starts only after the main program, so a program
cannot be both sides there.
