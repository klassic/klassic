## Incompatible changes

- `std.gui`: a `row` gives its widgets the width they need instead of equal
  widths; `.grow()` shares what is left. Windows are laid out anew and have a look
  of their own, light or dark like the system; `setTheme("light")` keeps them
  light. *Changes how programs look.*
- `std.gui`: a run-time error in a handler of a program that was not started from
  a terminal shows a dialog, in which the user can go on.

- `std.http`: the record `Response` has a fourth field, `stream`. Make answers with
  `respond`, which is as it was, instead of `#Response(...)`.

## Windows and widgets

`std.gui` is written anew on all three systems, for
[programs that people use](https://github.com/klassic/klassic/blob/main/docs/book/src/reference/gui.md):

- Layouts that follow the text and the window: `grid`, `card`, `splitPane`,
  `scrollPane`, `toolbar`, and `.grow()`, `.align()`, `.minWidth()` and more behind
  any widget.
- `toggle`, `datePicker`, `link`, `paragraph`, `icon` with fifty built-in icons,
  `image`; `setError` marks a field.
- Tables that the user sorts and edits, with several chosen rows; trees that lose
  single nodes and are filled in when opened.
- Menus in menus, context menus, marks and keys for menu items, `shortcut`.
- Dialogs with details and words of your own on the buttons, dialogs you build
  yourself, `popup`, the clipboard, kinds of files, folders.
- Dark and light themes, an accent color, tones that follow the theme.
- Canvases: the mouse with dragging and the wheel, keys, round corners, polygons,
  parts of rings, smooth edges on every system.
- `inBackground` for work that takes long, `onFailure` for errors.
- Sharp on Windows screens of any density, also when a window moves between them.

`klassic build --windowed` and `--icon picture.png`, or `windowed` and `icon` in
`klassic.toml`, make a program without a console window on Windows and an
application on macOS.

## Language and library

- A function value can use top-level variables that are made after it, through a
  function: a button can be told to call a function that uses widgets further
  down. This was refused.
- `std.array`: `insertAt`, `removeAt`, `clear`.
- `extern` functions without a library call the address they are given.

## Added

- The installers put Klassic on your `PATH`: `install.sh` in the file of your
  shell, `install.ps1` in the `PATH` of the user. `KLASSIC_NO_MODIFY_PATH=1`
  leaves both alone.
- `klassic upgrade` replaces the compiler by the latest release, or by the one
  that is named.
- `klassic vscode` installs the extension of the release into Visual Studio
  Code, VSCodium, Cursor, Windsurf and Antigravity.
- The extension offers to install Klassic when it finds none, and also looks
  where the installer puts it.
- Klassic works with AI assistants: there are plugins for Claude Code, Codex and
  Antigravity, and `klassic mcp` serves every other assistant that speaks the Model
  Context Protocol. It checks, fixes, runs and tests programs, renames, and looks
  the library up. See "AI Assistants" in the Book.
- `klassic check --fix` adds missing imports, corrects misspelled names and removes
  unused imports. `klassic check --json` prints problems, and how to fix them, as
  data.
- `klassic rename main.kl:3 old new` gives a name another one in the whole project.
- `Result` with `Ok` and `Err` needs no import any more, as `Option` did not.
  `std.result` still has `attempt` and the methods. An
  `import std.result` only for `Ok` and `Err` now gets the warning of an unused
  import, which `klassic check --fix` removes.
- `xs.sliding(n)` and `xss.flatten()` in `std.list`; `filter`, `indexOf` and
  `contains` for arrays in `std.array`.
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
- `std.tls` encrypts with the AES instructions of the processor, which moves hundreds of
  megabytes a second instead of a few.
- **Library:** `respondStream` of `std.http` writes the body of an answer piece by piece,
  and `events` of `std.web` tells a page what happens. `files` no longer reads large
  files into memory.
- **Library:** `serve` and `serveTls` of `std.http` speak HTTP/2 with clients that ask
  for it, as browsers do; `secureAs` of `std.tls` takes the `protocols` that may be spoken.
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
- **Library:** `std.metrics` counts and measures for Prometheus, `std.trace` sends the
  steps of requests to Jaeger and others by OpenTelemetry's protocol; `measured` and
  `traced` of `std.web` do both for a server.
- `FileInput#embedded("page.html")` and `Dir#embedded("static")` make files part of the
  executable, and `embedded` of a router of `std.web` serves them.
- **Library:** `std.image` reads and writes PNG and JPEG files, and changes the size of
  images.
- `gunzip`, `unzlib` and `inflate` of `std.compress` take half the time.
- **Library:** `std.parallel` works on the elements of a list on all processors:
  `xs.parallelMap(f)`.
- `startProcess` of `std.process` takes the `directory` to begin in and variables for
  the `environment`.
- `Time#nanos()`, nanoseconds on a clock that only goes forward.
- **Library:** `std.zstd` packs and unpacks Zstandard, which is smaller than gzip.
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
- **Can break a program:** a server of `std.http` answers a request of HTTP/1.1
  that names no host, or two, with 400, as the standard demands. It took them.
- **Can break a program:** `string`, `int`, `bool` and other names that types have in
  other languages are errors in annotations. They were taken for type parameters,
  so `def f(x: string)` accepted everything. Declared, as in `def f<text>(x: text)`,
  they still work.
- Errors say what to write instead of what other languages have: `let x = 1`,
  `for x in xs`, `c ? a : b`, `x => x + 1`, `List[Int]`, `len(xs)` and many
  more. A mismatch of numeric types names the conversion.
- `println` and `#{...}` show a `Decimal` as `1.5`, not as `#Decimal(1.5)`.
- `'a` in the body of a function means the `'a` of its signature. Before,
  `val y: 'a = 3` was accepted in `def f(x: 'a)` whatever `x` was; now that
  makes `f` a function of `Int`s.
- Several `Set-Cookie` headers of an answer are divided by line ends in
  `Response.headers`, not by commas, which cookies can hold.
- New warnings: `"${x}"` where `x` is a variable, a `main` that nothing calls, and
  patterns such as `"[^a-z]"` or `"\\s+"` given to `replaceAll` or `split`, which take
  text as it stands.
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
- `map` and `filter` of `std.list` make each element of the result once instead
  of twice, and take about a third less time.
- Loops that pass `Double`s from one variable to another take up to 45% less
  time.
- Making records and enum values that hold numbers, and reading the numbers,
  takes a third less time.
- Reading a long string by places, as `text[i]` and `substring` in a loop do,
  no longer starts from its beginning each time: 300,000 reads from 2 MB of text
  take 0.02 seconds instead of 46.
- `foreach` over an array whose body changes an array copies the elements in one
  piece, in a tenth of the time or less. It made a linked list of them.
- `sortBy` calls the function for the key once for each element.
- `String#parseInt` and its like name the text that is not a number, and an
  unknown type the import that brings it.
- Programs that work with records, trees and strings take 15 to 30% less time:
  a reference is made known to the collector only if the collector may run
  before it is used again.

## Fixed

- A list, map or set out of a `T?` that was checked for null could not be put into a
  tuple or an `Option`: "a function body of a different type than its return
  annotation".
- `sleep` and `stopwatch` went by the time of day, so that setting the clock changed
  them, and `sleep(n)` could end up to a millisecond early.
- `sin`, `exp`, `log` and the like can be used in modules of the standard library.
- A program could crash when a closure kept a function that had been made in the
  program, and some `mutable` elsewhere had the same name as the variable of it.
- `return x` in a method of an `extension` or an `instance` that answers a `T?`, or
  another type wider than that of `x`, was refused with a type mismatch.
- `"12".isInteger()` and `"1.5".isDouble()` were refused unless `std.string` was
  imported.
- `klassic doc` gave the types in methods the names of the type parameters of the
  receiver, as in `flatMap: ((a) => List<'a>) => List<'a>`.
- The collector could overwrite the end of an object in old memory when a
  program freed and reused many scattered pages there. It was found by the check
  at exit (`--gc-verify`), in one of ten runs of a test; a program without the
  check could have read wrong data or crashed. v0.10.0 and v0.11.0 have the
  defect.
- A program whose live data came near half of its heap limit could end with "out
  of memory" although the data fitted: a full collection could leave tens of
  megabytes unused between the objects.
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
- A Windows console shows text beyond ASCII as it is, and gives a program what is
  typed there, whatever its code page: `println("日本語")` came out garbled. Files
  and pipes hold UTF-8, as before.
