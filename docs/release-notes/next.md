## Added

- Klassic works with AI assistants: there are plugins for Claude Code, Codex and
  Antigravity, and `klassic mcp` serves every other assistant that speaks the Model
  Context Protocol. It checks, fixes, runs and tests programs, renames, and looks
  the library up. See "AI Assistants" in the Book.
- `klassic check --fix` adds missing imports, corrects misspelled names and removes
  unused imports. `klassic check --json` prints problems, and how to fix them, as
  data.
- `klassic rename main.kl:3 old new` gives a name another one in the whole project.
- `klassic guide` prints the language in one page. `klassic doc` lists the modules
  of the standard library, `doc --brief std.list` shows one with types, and
  `doc --search "sort by"` finds functions by words.
- **Library:** `std.sqlite`, databases in a file, by the SQLite of the system;
  `std.sorted`, maps and sets in order; `std.queue`, a queue with two ends and
  one by priority. `std.file` reads and writes piece by piece, locks files and
  knows their size, time and permissions; `std.dir` has `glob`, `walk` and
  `deleteTree`; `std.cli` reads options, arguments and subcommands from a
  description, with `--help`. `std.web` has routes, forms, cookies, files from a
  directory and compressed answers for `std.http`; `std.url` takes addresses
  apart.
- **Library:** `std.websocket`, for servers and clients; `takeOver` and `upgrade` in
  `std.http` for other protocols that begin as a request; `sha1` and `md5` in
  `std.hash` for protocols that ask for them.
- **Library:** the server of `std.http` keeps thousands of connections open on its 16
  threads and answers several times as many requests in a second. With
  `webSocketEvents` in `std.websocket` it has thousands of WebSockets, too.
  `std.workers` is what both stand on: threads that take work and wait for
  connections.
- **Library:** `std.property`, tests with values made at random that say what the
  smallest example is for which they fail; `std.benchmark`, for measuring speed.
- **Library:** `zone("Europe/Berlin")` in `std.zone` gives a time zone by its name on
  every system, Windows included, and `zoneNames()` says which there are.
- **Library:** `std.statistics`: mean, median, quantiles, deviation, correlation, a line
  through points, histograms. `generator(seed)` in `std.random` makes whole numbers of
  any range, values of a bell curve and other distributions, and shuffles and samples
  lists.
- **Library:** `std.template` fills texts such as web pages and mails from records, in
  the language of Mustache. `std.diff` says what changed between two texts or lists,
  writes and applies the format of `diff -u`, and finds the name that somebody meant.
- **Library:** `std.unicode`: the normal forms of Unicode, capital and small letters of
  all scripts, what readers take for one character, how wide text is in a terminal, and
  breaking lines by it.
- **Library:** `std.terminal`: colors, tables, a line that shows progress, questions,
  passwords that are not shown, and single keys.
- **Library:** `std.redis` speaks to Redis and Valkey: values, queues, rankings, several
  commands at once, transactions and messages.
- **Library:** `udpSocket` of `std.net` sends and receives messages over UDP. `std.dns`
  asks name servers for mail servers, texts, services and more.
- **Library:** `std.mysql`, a client for MySQL and MariaDB without a library to install.
- **Library:** `std.mail` writes messages, with HTML, pictures and attached files, and
  hands them to a server by SMTP.
- **Library:** `std.uuid`; `std.password`, for storing passwords; `std.jwt`, for
  signed tokens; `std.archive`, zip and tar files; `std.bigint`,
  whole numbers of any size; `std.date`, days of the calendar and lengths of time.
  Zones read dates by a pattern: `zone.parse(text, "%d.%m.%Y")`.
- **Library:** `std.toml`, `std.yaml` and `std.xml` read and write these formats,
  the first two straight into records, like `std.json`.
- **JSON for the types of a program:** `encode(user)` and
  `val user: #User = decode(text)` in `std.json` work for every record and enum
  whose parts JSON can hold, without code for it. A document that does not fit is
  an error that says where: `$.friends[2].age needs a whole number, not "x"`.
  `decodeCsv` and `encodeCsv` in `std.csv` do the same for tables, and `decodeRows`
  in `std.sqlite` and `std.postgres` for the rows of a database.
- **Operators for the types of a program:** `a + b`, `a < b` and the like call the
  extension methods `plus`, `compare` and so on of a record or an enum, so
  `Decimal`s are calculated like other numbers. An extension method `toString`
  decides how the values of a type are shown.

## Changed

- The client of `std.http` asks for compressed answers and unpacks them, and a
  `session()` keeps cookies and sends them back.
- The server of `std.http` ends a connection after a minute without a request, not
  after five seconds. `serveOn` has `idle` for another time.
- **Can break a program:** `string`, `int`, `bool` and other names that types have in
  other languages are errors in annotations. They were taken for type parameters,
  so `def f(x: string)` accepted everything. Declared, as in `def f<text>(x: text)`,
  they still work.
- Errors say what to write instead of what other languages have: `let x = 1`,
  `for x in xs`, `c ? a : b`, `x => x + 1`, `List[Int]`, `len(xs)` and many
  more. A mismatch of numeric types names the conversion.
- New warnings: `"${x}"` where `x` is a variable, and a `main` that nothing calls.
- `println` and `#{...}` show a `Decimal` as `1.5`, not as `#Decimal(1.5)`.
- `'a` in the body of a function means the `'a` of its signature. Before,
  `val y: 'a = 3` was accepted in `def f(x: 'a)` whatever `x` was; now that
  makes `f` a function of `Int`s.
- Several `Set-Cookie` headers of an answer are divided by line ends in
  `Response.headers`, not by commas, which cookies can hold.
- Numbers, booleans and characters in lists, maps, sets, tuples, records and
  enums no longer take an object each: a list of 6 million `Int`s is built in
  0.8 seconds instead of 2, and a map of 1.2 million items in 1.5 instead of
  3.6, with less memory. Making a map or a set from a list takes about half the
  time besides.
- Programs that build large data take up to a third less time and half the
  processor time, because helping the collector no longer wakes its threads each
  time.
- `push` and `pop` of arrays take a third of the time, and with them `gunzip`
  less than half.
- Programs that work with records, trees and strings take 15 to 30% less time:
  a reference is made known to the collector only if the collector may run
  before it is used again.

## Fixed

- `sin`, `exp`, `log` and the like can be used in modules of the standard library.
- A program could crash when a closure kept a function that had been made in the
  program, and some `mutable` elsewhere had the same name as the variable of it.
- On Windows every program took 2.2 GB from the system at its start, however
  small it was, so that a few of them at once could fail. It is 0.6 GB now, and
  more only when the program needs it. The default heap is as large there as on
  the other systems, so a program can keep about 1.9 GB of data alive instead of
  380 MB.
- On Windows, a program read its arguments, paths and environment variables in
  the code page of the system, where other characters turned into `?`. They are
  UTF-8 now, from Windows 10 version 1903 on.
- An array that starts full of `null`, made in a function called from a method
  with type parameters, could not be built.
- `return` in a method or an instance of a type class can answer `null` for a
  `T?`, and a value from a `foreach` over a map, an array or a text.
- A `mutable` in a block that makes a value could be refused because of one of
  the same name elsewhere.
- A method that a type class chooses by its result can be used for a `val` inside
  of an instance or a generic function: `val items: List<'a> = make(text)`.
- In `(inside) => (r) => ...`, passed where such a function is expected, the type
  of `r` is known.
