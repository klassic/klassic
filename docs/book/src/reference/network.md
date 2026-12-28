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
it is sent again; anything else fails unless the server cannot have seen it.

Several threads can share a session. If an `https` server speaks HTTP/2, the requests
of all of them go over one connection at the same time; otherwise each has a
connection of its own while it is under way. The program sees no difference.

A session also keeps the cookies that servers send, and takes them along to the
addresses they are for, as a browser does. `s.cookies(url)` lists them,
`s.keepCookie(url, "language=en; Path=/")` adds one, `s.forgetCookies()` drops all.
A request with a `Cookie` header of its own is sent with that one.

### Large files, and answers without an end

`download(url, path)` puts what a server sends into a file, whatever its size, and returns
the answer without its body. If the status is not that of a success or something fails on the
way, the file stays as it was.

`getStream` lets a function read an answer while it arrives:

```klassic,norun
import std.http

val lines = getStream("https://example.com/large.csv", (answer, body) => {
  mutable count = 0
  while(body.readLine() != null) count += 1
  count
})
println(lines)
```

- `answer` has the status and the headers. `body.readLine()` is the next line, or `null` at
  the end; `body.readSome()` waits until something arrives and returns it, `""` at the end;
  `body.readAll()` returns the rest.
- `getStream` returns what the function does. The connection is closed then, so a function
  need not read all.
- `requestStream(method, url, use, headers, body)` does the same for any request. With
  `write = (out) => ...` it sends a long body piece by piece, as
  [`respondStream`](#answers-in-pieces) does for a server.
- Sessions have both, too. These answers come as they are, not compressed.

### Compressed answers

Every request says that the answer may be compressed with gzip, and `body` holds it
as it was before. A request that names an `Accept-Encoding` or a `Range` itself gets
the answer as the server sent it.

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
- There can be thousands of connections at once. One that waits for a request takes
  no thread.
- Clients that ask for HTTP/2 get it, as browsers do from `serveTls`: they send many
  requests at once over one connection, and a long answer does not hold up a short
  one. The function sees no difference. WebSockets, and what else takes the connection
  over, need HTTP/1.1, which browsers use for them by themselves.
- An error in the function is reported on standard error and answered with 500.
- A connection serves further requests until the client is done, or sends
  nothing for a minute; `serveOn` has `idle` for another number of milliseconds.

### WebSocket

With `std.websocket` a page and a server send each other messages at any time.
`webSocket` answers the request that opens one; its function has the socket to
itself, on a thread of its own, and the socket is closed when it ends:

```klassic,norun
import std.http
import std.websocket

def greet(socket: WebSocket): Unit = {
  mutable name = socket.receiveText()
  while(name != null) {
    socket.send("Hello, #{name}!")
    name = socket.receiveText()
  }
}

serve(8080, (r) =>
  if(r.path == "/greetings") webSocket(r, (socket) => greet(socket))
  else respond(200, "<script>...</script>", "text/html"))
```

`connectWebSocket` is the other side:

```klassic,norun
import std.websocket

val socket = connectWebSocket("ws://127.0.0.1:8080/greetings")  // or wss://
socket.send("Ann")
println(socket.receiveText())  // Hello, Ann!
socket.close()
```

- `receive()` answers a `TextMessage(text)`, a `BinaryMessage(bytes)`, or null when
  the other side has closed; `closeCode()` tells with what code. `receiveText()` is
  for sides that send nothing but texts.
- `send(text)` and `sendBytes(bytes)` can be called by several threads at once, for
  example to send what one client says to all others.
- A browser may open a socket only from a page of the same server.
  `origins = ["https://example.com"]` lets in others.
- `protocols` are names of what is spoken over the socket: the first one of the
  server that the client offers as well is agreed on and stands in `protocol`.
- A side that is silent for 30 seconds (`idle`) is asked whether it is still there
  and given up if it does not answer. A message of more than 16 MiB (`maxMessage`)
  ends the connection, as does everything that breaks the rules.
- A server has at most 40 of these sockets open at once and refuses more with
  status 503.

For more, `webSocketEvents` calls a function with each message instead, on the
threads of the server. Thousands of sockets can be open, such as in this chat:

```klassic,norun
import std.concurrent
import std.http
import std.result
import std.websocket

val guard = lock()
val people: Array<WebSocket> = Array#empty()

def tellAll(message: Message): Unit = {
  val now = guard.hold(() => people.toList())
  message match {
    // Sending fails if somebody has just left.
    case TextMessage(text) => foreach(one in now) attempt(() => one.send(text))
    case BinaryMessage(_) => ()
  }
}

def leave(socket: WebSocket): Unit = guard.hold(() => {
  val rest = people.toList().filter((one) => one != socket)
  while(people.size() > 0) people.pop()
  foreach(one in rest) people.push(one)
})

serve(8080, (r) => webSocketEvents(r,
  received = (socket, message) => tellAll(message),
  opened = (socket) => guard.hold(() => people.push(socket)),
  ended = (socket) => leave(socket)))
```

The messages of one socket come one after another, those of several at the same
time. The functions should return soon, since they keep a thread of the server.

`takeOver(headers, talk)` in `std.http` is for other protocols that begin as a
request: it answers with status 101 and hands the connection to `talk`.
`takeOverWith` does so without a thread, for [workers](../native/concurrency.md#workers).

### Web applications

`std.web` has what a server of several pages needs. A router finds the handler
for a method and a path:

```klassic
import std.http
import std.web

val app = router()
  .get("/", (r) => html("<h1>Hello</h1>"))
  .get("/users/{id}", (r) => text("user " + r.place("id")))
  .post("/users", (r) => {
    val name = r.formValue("name")
    if(name == null) text("a name is missing\n", 422) else redirect("/users/" + name)
  })
  .files("/static", "public")
  .around((inside) => compressed(inside))
  .around((inside) => logged(inside, (line) => println(line)))

val handler = app.handler()   // serve(8080, app.handler())
println(handler(Request { method = "GET"; path = "/users/7"; query = ""; headers = %[]; body = "" }).body)   // user 7
```

- In a path `{name}` stands for one part and `{name...}`, at the end, for all
  that are left. Where several routes fit, a written part goes before a place:
  `/users/me` before `/users/{id}`.
- `get`, `post`, `put`, `patch` and `delete` add a route, `route(method, path, f)`
  one for any method. `HEAD` and `OPTIONS` are answered by themselves, a path
  with another method by 405, all else by 404 or by the `fallback` handler.
- `mount("/admin", other)` puts another router below a path, with what is around
  it.
- `around(layer)` puts something around all handlers: a function from the handler
  inside to the one outside. It can answer itself, or change the request or the
  answer. The first one is the outermost. `compressed` and `logged` are of this
  kind.
- `embedded(path, Dir#embedded("public"))` serves files that are part of the program, like
  `files` those of a directory.
- `favicon(FileInput#embedded("icon.png"))` gives the pages an icon: it answers
  `/favicon.ico` with an ICO, PNG or SVG file.
- `events(f)` is an answer that a page listens to with `new EventSource("/news")`:
  `app.get("/news", (r) => events((out) => out.send("hello")))`. `send` takes a `name` and
  an `id` as well, and `ping()` finds out whether anybody still listens. The function goes on
  for as long as there is something to tell.
- `files(path, directory)` serves the files of a directory, `index.html` for the
  directory itself. It answers requests for parts of a file, and says when the
  client has the present version already. Names that lead out of the directory are
  not found; symbolic links in it are followed.

Answers are made by `text`, `html`, `json` and `redirect`, each with a `status` if it
is not the usual one, or by `respond`. Put texts from outside into HTML by
`escapeHtml(text)`.

`r.formValue(name)` and `r.form()` read the fields of a form. For files,
`r.formParts()` lists records with `name`, `fileName`, `contentType` and `body`.

`r.cookie(name)` answers a `String?`. An answer sets one by

```klassic
import std.http
import std.web

val answer = text("welcome").withCookie("session", "4f1c", maxAge = 3600)
println(answer.headers["Set-Cookie"])
```

Browsers send it back only over `https` and hide it from scripts, unless it was
made with `secure = false` or `httpOnly = false`. `withoutCookie(name)` deletes it.

### Watching a server

`measured` counts the answers and the time they take, by method, route and status, in
the [metrics](stdlib-modules.md#stdmetrics) of the program, and `metricsPage` shows
them to Prometheus. `traced` makes a [span](stdlib-modules.md#stdtrace) of each answer,
which belongs to the trace of whoever asks:

```klassic
import std.http
import std.metrics
import std.trace
import std.web

val all = metrics()
val steps = tracerTo("shop", (json) => ())   // tracer("shop", "http://localhost:4318")
val app = router()
  .get("/users/{id}", (r) => steps.span("look up", (span) => text("user " + r.place("id")), r.traceParent()))
  .get("/metrics", (r) => metricsPage(all))
  .around((inside) => measured(inside, all))
  .around((inside) => traced(inside, steps))

val handler = app.handler()   // serve(8080, app.handler())
println(handler(Request { method = "GET"; path = "/users/7"; query = ""; headers = %[]; body = "" }).body)   // user 7
println(all.text().contains("http_route=\"/users/{id}\""))        // true
```

A layer of your own learns the route that answers from `r.route()`.

### Addresses

`std.url` takes addresses apart and puts them together:

```klassic
import std.url

val u = parseUrl("https://example.com:8443/a/b?q=1&q=2#top")
println("#{u.scheme} #{u.host} #{u.port} #{u.path} #{u.query} #{u.fragment}")
println(u.parameters())                        // [(q, 1), (q, 2)]
println(u.resolve("../c?x=y").text())          // https://example.com:8443/c?x=y
println(u.withParameter("name", "a b").text())
println(encodePart("a b/c"))                   // a%20b%2Fc
```

`port` is -1 if none is written; `portOrUsual()` knows the usual ones.
`parseQuery` and `formatQuery` turn `a=1&b=2` into a list of pairs and back.
`parseUrl` stops with an error, which `attempt` receives, if a text cannot be an
address.

### Answers in pieces

`respond` takes the whole body. `respondStream` takes a function that writes it, so that a
long one need not be in memory, and the client has the beginning before the end exists:

```klassic,norun
import std.file
import std.http

serve(8080, (r) => respondStream(200, "text/csv", (out) =>
  withFile(openFile("large.csv"), (file) => {
    mutable text = file.readSome()
    while(text != "") {
      out.write(text)
      text = file.readSome()
    }
  })))
```

- `out.write(text)` waits until the client takes the text, and fails once the client is
  gone. `out.writeBytes(bytes)` does the same with bytes.
- If the function fails, the answer has status 500, or, once something has been sent,
  stops in a way that the client notices.
- With `.withHeader("Content-Length", ...)` the client knows how much there will be. The
  function has to write exactly that many bytes.
- Up to 40 such answers have a thread of their own when the others are busy. Further ones
  wait, and get status 503 after 20 seconds.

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
- AES is used where the processor has instructions for it, as nearly all have, and
  ChaCha20-Poly1305 elsewhere, unless the other side knows only one of them.
- `secureAs(connection, who)` is the other side: it encrypts a connection that a
  listener accepted, with an `identity` as above. `protocols = ["h2", "http/1.1"]`
  names what may be spoken over it, the best first.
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

## Calls with gRPC

`std.grpc` calls functions of other programs, in whatever language those are
written, and lets them call yours. The `.proto` file says what there is to call;
the program reads it, and nothing has to be generated. How messages become
records stands at [`std.protobuf`](stdlib-modules.md#stdprotobuf).

```klassic
import std.grpc
import std.http.{serveOn}
import std.net.{listen}
import std.protobuf

record Question { name: String }
record Greeting { text: String }

val schema = parseProto("""
syntax = "proto3";
package demo;
message Question { string name = 1; }
message Greeting { string text = 1; }
service Greeter { rpc Greet (Question) returns (Greeting); }
""")

val listener = listen(0)   // any port that is free
thread(() => serveOn(listener, grpcHandler(schema, %[
  "demo.Greeter/Greet": answering((q: Question) => {
    if(q.name == "") grpcFail("INVALID_ARGUMENT", "a name is needed")
    Greeting { text = "Hello, #{q.name}" }
  })
])))

val client = grpcClient("http://localhost:#{listener.port}", schema)
val answer: Greeting = callGrpc(client, "demo.Greeter/Greet", Question { name = "Mika" })
println(answer.text)   // Hello, Mika
listener.close()
```

| The method | calling it | answering it |
| --- | --- | --- |
| takes one message, gives one | `callGrpc(client, name, request)` | `answering((request) => ...)` |
| gives any number | `callGrpcEach(client, name, request, (answer) => ...)` | `answeringEach((request, send) => ...)` |
| takes any number | `callGrpcMany(client, name, (send) => ...)` | `answeringMany((requests) => ...)` |
| both | `callGrpcTalk(client, name, (talk) => ...)`, with `talk.send`, `talk.end` and `talk.receive` | `answeringTalk((talk) => ...)` |

- A call that fails is a run-time error whose message begins with the code:
  `NOT_FOUND: no such book`. `attempt` receives it, `grpcCode(message)` gives the
  code, and `grpcFail(code, message)` ends a call that way in a server. Any other
  error of a server reaches the client as `INTERNAL` without its message, which
  goes to the standard error of the server.
- Each call has a `timeout` in milliseconds as its last argument, 0 for none.
- Several threads can use one client. It has one connection, which the first call
  makes, and makes another when that one is lost. `client.close()` ends it.
- `grpcClient("https://...", schema, headers, roots)` encrypts; `headers` go with
  each call, for example `%["authorization": "Bearer ..."]`. A server encrypts
  with `serveTls`.
- `receive` of a talk waits for the next message and gives null behind the last one.
  An answer with `answeringTalk` ends when the function does; `answeringMany` begins
  once the client has sent its last message.
- A call that goes on keeps one of the threads of the server, of which `serveOn`
  has as many as its `threads` says.

## Messages over UDP

`udpSocket(port, host)` of `std.net` is a socket that sends and receives single messages.
Without a port it takes a free one, `socket.port`:

```klassic
import std.net

val server = udpSocket()
val client = udpSocket()
client.send("127.0.0.1", server.port, "ping")
val message = server.receive()
println(message.text)                    // ping
server.answer(message, "pong")
println(client.receiveWithin(1000))
```

- Like `listen`, it is only for programs on this machine unless `host` is `"0.0.0.0"`, or
  `"::"` for IPv6.
- A message has its `text`, or `bytes()`, and the `host` and `port` it came from.
  `sendBytes(host, port, bytes)` sends what is not text, up to 65507 bytes.
- `receiveWithin(millis)` is `None` if nothing arrives. That is normal: messages can get
  lost, arrive twice or in another order, and nothing tells the sender.
- `allowBroadcast()` allows messages to `255.255.255.255`; `joinGroup("224.0.0.251")`
  receives what is sent to a group.

## Questions to name servers

`resolve(name)` of `std.net` finds the addresses of a name. `std.dns` finds what else is
known about it:

```klassic,norun
import std.dns

mailServers("example.com")               // [MailServer { name = mail.example.com; priority = 10 }]
servicePlaces("_ldap._tcp.example.com")  // host, port, priority and weight
dnsTexts("example.com")                  // the TXT records
nameServers("example.com")
realName("www.example.com")              // Some(name) if it is another name for one
namesOf("192.0.2.1")                     // the names of an address
dnsRecords("example.com", "CAA")         // any kind, with how long it may be kept
```

What does not exist is an empty list; no answer is a run-time error. The name servers of
the machine are asked, or the one in the last argument, such as `"192.0.2.53"` or
`"192.0.2.53:5353"`. `asciiName("例え.jp")` is `xn--r8jz45g.jp`, as servers know names in
other scripts.

## Mail

`std.mail` writes messages and hands them to a mail server, encrypted:

```klassic,norun
import std.bytes.{readBytes}
import std.mail

val message = mail("Shop <shop@example.com>", ["ann@example.com"], "Your order", "It is on its way.")
  .withHtml("<p>It is on its way. <img src='cid:logo'></p>")
  .withPicture("logo", "logo.png", readBytes("logo.png"))
  .withFile("invoice.pdf", readBytes("invoice.pdf"))
sendMail("smtps://shop:secret@smtp.example.com", message)
```

- An address starts with `smtps://` if the server encrypts from the beginning (port 465)
  and with `smtp://` if it starts to with the first commands (port 587). A server that
  does not encrypt is an error, except on this machine or with `?encrypted=no`. Write
  `@`, `:` and `/` in a user or password as `%40`, `%3A` and `%2F`.
- `withCopies(addresses)`, `withHiddenCopies(addresses)`, `withReplyTo(address)`,
  `withHeader(name, value)` add the rest. `message.encoded()` is the whole message, to
  look at or to pass on in another way.
- Text of any script can be in names, the subject and the content. A line end in an
  address, a subject or a header is an error, so that a text from outside cannot add
  receivers.
- For several messages, `val mailer = connectMail(address)`, `mailer.send(message)` and
  `mailer.close()` use one connection. If a server refuses one address of a message,
  nobody gets it, and `send` is a run-time error.
