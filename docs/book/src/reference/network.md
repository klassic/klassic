# Networking

`std.net` has connections over TCP, `std.http` a client and a server for HTTP.
Both are written in Klassic over the system calls, on every target, and a Linux
program that uses them stays one static executable.

An operation that fails is a run-time error. Wrap it in
[`attempt`](./stdlib-modules.md#stdresult) to go on.

## HTTP requests

```klassic,norun
import std.http

val r = get("http://example.com/")
println(r.status)                        // 200
println(r.header("Content-Type"))        // Some(text/html)
println(r.body)

post("http://localhost:8080/items", "{\"name\": \"pen\"}")
request("DELETE", "http://localhost:8080/items/1", %["X-Token": "abc"])
```

- `get(url, headers)` follows up to ten redirections.
- `post(url, body, contentType)` sends JSON unless told otherwise.
- `request(method, url, headers, body, timeout)` sends anything, and follows
  nothing. `timeout` is how many milliseconds may pass without progress, 30000
  if left out.

The answer has a `status`, `headers` (names in lower case) and a `body`. A
status like 404 is an answer, not an error; `isOk()` tells whether it is 200 to
299. `bytes()` returns a body that is not text. `encodeUrl(text)` and
`decodeUrl(text)` write and read text as part of an address.

**There is no encryption:** an address with `https` is refused.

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
  once. `serveOn(listen(8080), f, threads = 4, maxBody = 1000000)` sets the
  number, and the longest body in bytes.
- An error in the function is reported on standard error and answered with 500.
- Each connection serves one request.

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
  has arrived.
- `write(text)` and `writeBytes(bytes)` send all of it. `finish()` tells the
  other side that nothing more follows.
- `timeout(millis)` ends reading and writing that makes no progress.
- `resolve(host)` lists the addresses of a name. Linux programs read
  `/etc/hosts` and ask the name servers of `/etc/resolv.conf` themselves.

A connection is not closed by itself: call `close()`, best in a
[`cleanup`](../tour/cleanup.md) clause.

With `--gc=legacy` a thread starts only after the main program, so a program
cannot be both sides there.
