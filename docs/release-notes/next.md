## Incompatible changes

- `floor` rounds down, as in other languages: `floor(-2.5)` is `-3`. It was `-2`, the
  same as `int(-2.5)`, which still drops the digits behind the point.
- `std.http`: the record `Response` has a fourth field, `stream`. Make answers with
  `respond`, which is as it was, instead of making a `Response` yourself.
- `'a` in the body of a function means the `'a` of its signature. Before,
  `val y: 'a = 3` was accepted in `def f(x: 'a)` whatever `x` was; now that
  makes `f` a function of `Int`s.
- Several `Set-Cookie` headers of an answer are divided by line ends in
  `Response.headers`, not by commas, which cookies can hold.
- The server of `std.http` ends a connection after a minute without a request, not
  after five seconds. `serveOn` has `idle` for another time.
- Sets and maps are equal when they hold the same, whatever the order they were
  filled in: `%(1 2) == %(2 1)` is now `true`, also inside other values and as
  the key of a map or an element of a set. It was `false`, unlike in most
  languages. To compare the order as well, compare `s.toList()`.
- `xs.zipWithIndex()` answers tuples `(x, i)`, as `zip` does, not records with `item`
  and `index`: write `foreach((x, i) in xs.zipWithIndex())`.
- `xs.groupBy(key)` answers a map with a list for each key, not a list of records with
  `key` and `items`: write `foreach((key, items) in xs.groupBy(f))`. This is what
  `groupToMap` was, which is deprecated now.

- A record is shown as it is written now, `Point { x = 1; y = 2 }`, by `println`,
  `#{...}` and `toString`. It was `#Point(1, 2)`.
- There is no record `Point` any more unless the program declares one:
  `record Point { x: Int; y: Int }`.

## Windows and widgets

More for `std.gui`:

- Menu items have icons.
- Icons and small pictures in tables, lists and trees: `setRowIcon`,
  `setNodeIcon`; check boxes before their rows with `setCheckable`, and colors for
  rows and cells with `setRowStyle`.
- `comboBox` is a field with a list of answers, `colorPicker` and `askColor` let
  the user choose a color, and `flow` lays widgets out on as many lines as they
  need.
- Tables and lists copy the chosen rows with Ctrl+C, go to the row whose beginning
  is typed, and say something when they are empty (`setPlaceholder`);
  `fitColumns`, or a double click on the edge of a title, fits the columns to
  their contents, and `columnWidths` tells their widths.
- `searchField` has a cross that empties it; `messageBar` tells something along
  the top of a window, with a button such as "Undo" if you like.
- `timePicker`; `setLimit` and `setAllowed` for what may be written in a field;
  `setColumnChoices` for tables whose cells take one of a few texts; Alt and a
  letter open menus on Windows and Linux.
- Screen readers name fields by the labels in front of them and buttons with only
  an icon by their tooltips; `setAccessibleName` names a canvas. In tables they say
  whether a check box is checked and how far a bar is.
- `dragRows` lets the user drag rows and nodes, to sort them or to take them to
  another list, table or tree; `moveRow`, `moveNode`, and a place for `addRow`.
- `onFilesDropped` for files dragged onto a window, `notify` for messages in a
  corner of the screen.
- Fields take back as many changes as were made, on every system; `undo`, `redo`,
  `selection`, `setSelection` and `insertText` for menus and buttons.
- `richText` is a text area whose words can have colors, sizes and other looks, for
  logs, colored sources and editors: `setStyle`, `styleSelection`, `styledParts`.
  It has lists, paragraphs in the middle or at the right, and links as well:
  `setParagraphs`, `styleParagraphs`, `onLink`, and pictures between its words:
  `insertPicture`. `appendText` adds to any text area, `setChecked` keeps a button
  pressed.
- `trayIcon` puts an icon beside the clock, with a menu, and `hide` takes a window
  away, so that a program can go on in the background.
- `rememberWindow` lets a window appear where the user left it, `setBusy` shows
  work of unknown length, `openLink` and `openDocument` open what other programs
  show.
- Charts: `columnChart`, `barChart`, `lineChart` and `pieChart` draw themselves in
  the colors of the theme and show the numbers under the mouse.
- `printPages` prints: pages are drawn like canvases.
- `setCustomizable` lets the user move the columns of a table and choose which are
  shown; `setColumnOrder` and `setColumnVisible` do it from the program.
  `selectRows` chooses several rows, and list boxes can have several chosen too.
- Tables show only the rows with certain words (`filterRows`, `filterRowsBy`), put
  them in groups that open and close (`groupRows`), and have a line with totals
  below (`setTotals`). `shownRows` lists the rows that are shown.
- Pictures can be part of the program: `embeddedPicture(FileInput#embedded("logo.png"))`
  goes wherever the path of a picture does. `setIcon(window, picture)` gives a window
  an icon. `klassic build --icon` takes ICO files too, and on Linux the windows of the
  program have the icon.
- `documents` holds pages whose tabs the user can close, add and drag to other
  places, as in an editor or a browser: `onClosePage`, `onNewPage`, `setUnsaved`.
  `showPage` turns to a page, `pages` lists them. `examples/gui_editor.kl` opens
  several texts this way.
- `setBackground` colors columns, rows and grids on Linux too.
- `tiles` shows large icons with a text below, as a file manager does, and
  `treeTable` a tree with columns; `examples/gui_files.kl` is a file browser made of
  both.
- `setColumnChecks` shows a column of a table as check boxes, and `setColumnBars` one
  as bars for numbers from 0 to 100.
- `calendar` shows a month whose days can be chosen; `setDateRange` limits it, and
  date pickers. The calendar of a date picker now works with the keyboard, begins
  the week as the system does, and leads to the months of a year.
- Tab goes from an open cell of a table to the next one on Linux as well.
- Tab goes through a window in the order in which the program makes its widgets, on
  Linux and macOS too; there it went by their places. The arrow keys move among
  `segments`, and the focus is seen on colored buttons on Linux.
  `pressKey(window, "Tab")` does the same in a test, and `hasFocus` tells where the
  keyboard is.
- `onFocus` on a time picker no longer keeps it from reading the time that was
  written.
- Parts of modern programs: `navigation` has pages with their titles and icons in a
  list at the side, of which narrow windows show only the icons, `segments` a few
  choices side by side, `expander` opens and closes what is below its title,
  `menuButton` opens a menu, and `footer` is a bar along the bottom that holds other
  widgets.

## Language

- **Records without `#`:** `Point { x = 1; y = 2 }` makes a record, and its type is
  `Point`. The fields stand in any order, and `x` alone is short for `x = x`.
  Patterns look the same and may leave fields out: `case Point { x; y = 0 } =>`,
  `val Point { x } = p`. `#Point(1, 2)` and the type `#Point` still work, with a
  warning; `klassic check --fix` rewrites them.

- The methods of a type class can be written like functions, `def show(x: a): String`
  for `show: (a) => String`, and the `where` before the `{` of a type class or
  an instance may be left out.
- **JSON for the types of a program:** `encode(user)` and
  `val user: User = decode(text)` in `std.json` work for every record and enum
  whose parts JSON can hold, without code for it. A document that does not fit is
  an error that says where: `$.friends[2].age needs a whole number, not "x"`.
  `decodeCsv` and `encodeCsv` in `std.csv` do the same for tables, and `decodeRows`
  in `std.sqlite` and `std.postgres` for the rows of a database.
- **Operators for the types of a program:** `a + b`, `a < b` and the like call the
  extension methods `plus`, `compare` and so on of a record or an enum, so
  `Decimal`s are calculated like other numbers. An extension method `toString`
  decides how the values of a type are shown.
- `println` and `#{...}` show a `Decimal` as `1.5`, not as a record.
- `FileInput#embedded("page.html")` and `Dir#embedded("static")` make files part of the
  executable, and `embedded` of a router of `std.web` serves them; `favicon` gives the
  pages an icon.
- `Time#nanos()`, nanoseconds on a clock that only goes forward.
- A program can have about 4,000 variables outside of its functions, and a
  function as many. It was 500, which a window with 200 widgets reached.
- On arm64, a function that read more than 250 variables of the program could
  crash it.
- Where the system allows a stack of more than 8 MB, a recursion without end over
  functions with many texts, lists or records ended the program with "runtime
  invariant violated". It is a "stack overflow" as elsewhere, which `attempt`
  receives.
- `|` can stand inside a pattern: `case Some(1 | 2)`, `case (0 | 1, "a" | "b")`.
- `def twice(a, b) = a + b + b` works for records and enums with a `plus` of their
  own, and for a `Decimal`; so do the other operators, and `val add = (a, b) => a + b`.
  It was refused with "missing instance for Plus".
- A field of a record can have a default value: `record Window { title: String;
  width: Int = 640 }`, `Window { title = "a" }`. `decode` of `std.json` and its relatives take
  it for a member that is not there.
- **Other names for types:** `type Stock = Map<String, Int>`, `type Pair<a> = (a, a)`,
  in modules and functions as well.
- `List<((Int) => Int)>` and other types in parentheses that they do not need were
  taken for unknown types.
- `ch.foreach(f)` of `std.concurrent` takes what comes over a channel until it is
  closed.
- `transpose` of `std.list`, the columns of a table.
- **Records are taken apart like enums:** `case Point { x; y = 0 } =>` in a `match`,
  `val Point { x; y } = p`, `foreach(Point { x } in points)`, and in the parameters of
  functions and lambdas. The compiler names a value that no `case` covers.
- A `match` on a number or a string has to have a `case _`, or another one that takes
  every value. Without it the program ended at the first value that no `case` took.
- Taking apart a tuple that may be null is an error of the check now, also inside
  of another value: `case Some((a, b))` alone does not cover `Some(null)`.
- A function or another block can declare records, enums and extension methods of
  its own. It was refused when one of them was used.
- A field or method that a small type does not have: the message lists those it has.
- A placeholder makes a function of the whole expression: `xs.map(_ * 2 + 1)`,
  `xs.map(_.trim().length())`, `xs.map(f(_) + 1)`. Only the smallest part around it
  was one before, so that these were type errors.
- `text.substring(1)` goes to the end of the text, `text.padStart(5)` and
  `text.padEnd(5)` fill up with spaces.
- `val first: Lens<Person, String> = Lens { get = (p) => p.name; ... }`: the declared type says
  what the lambdas in a constructor take, so that `p.copy(name = n)` works in them.
- Where the type of an `if` or a `match` is declared, an error about its branches is
  shown at the branch that is of another type, not always at the later one.
- `Itm { n = 1 }` for a record that is not there is an "unknown record `Itm`", with what
  may have been meant.
- A type that is not written right is refused where the mistake is: "expected a type"
  for `Map<String,, Int>`, "`Map` takes 2 type arguments but got 1" for `Map<String>`.
  Some of these went unnoticed before, such as `Option<Int, Int>`, and `(, a)` ended the
  compiler with a panic.
- The fields of a record type may have commas between them where a parameter is declared as
  well: `def sum(p: { x: Int, y: Int })`.
- `["no", "yes"][n]`: a list or map that is written out can be read from right away.

## Looking things up

- `klassic doc --search` takes ordinary words: `unique elements` finds `distinct`,
  `current date` finds `today`. It shows the few that fit best, modules too, in about
  half a second instead of three.
- `klassic doc --brief builtins` names the parameters of each function and says what
  it does.
- A call with too few or too many arguments is answered with the declaration: "`area`
  expects 2 arguments but got 1 -- it is `area(width: Int, height: Int)`, a (Int, Int)
  => Int".
- `format("%d", [n])`, which fills in nothing, is a warning; the place for a value is
  `{}`.

## New in the library

- `x ?? other` is `x`, or `other` if `x` is null, and `x?.name` or `x?.f()` goes on only
  if `x` is there: `person.home?.name ?? "nowhere"`. Behind `??` may stand `return`,
  `break` or `continue`.
- Run-time errors of `m[key]`, `xs[i]` and `text[i]` say what was missing: `the map does
  not have the key "b"`, `index 7 is out of range for a list of size 1`.
- `std.test` has `assertEquals(a, b)` for values of every type, `assertNotEquals`,
  `assertNear` and `assertFails(() => ...)`. The report of a test that failed always
  names its line; before, a test that was a single call was missing in it.
- `klassic doc` and editors read comments that begin with `///` as those with `//`.
- `xs.toArray()` of `std.array` makes an array of a list.
- `text.indexOf(part, from)` looks for a part from a character on, and
  `text.parseInt()`, `parseLong()` and `parseDouble()` need no import.
- `m.groups()` of `std.regex`, the texts of all groups of a match.
- `findIndex(p)` of lists and arrays; arrays also have `find`, `any` and `all`.
- `text.take(n)` and `text.drop(n)` of `std.string`, as for lists. `takeChars` and
  `dropChars` are deprecated.
- `std.sorted`, maps and sets in order; `std.queue`, a queue with two ends and
  one by priority. `std.file` reads and writes piece by piece, locks files and
  knows their size, time and permissions; `std.dir` has `glob`, `walk` and
  `deleteTree`; `std.cli` reads options, arguments and subcommands from a
  description, with `--help`. `std.web` has routes, forms, cookies, files from a
  directory and compressed answers for `std.http`; `std.url` takes addresses
  apart.
- `respondStream` of `std.http` writes the body of an answer piece by piece,
  and `events` of `std.web` tells a page what happens. `files` no longer reads large
  files into memory.
- `getStream` and `requestStream` of `std.http` read an answer while it arrives, and
  `download(url, path)` puts one into a file, whatever its size.
- `serve` and `serveTls` of `std.http` speak HTTP/2 with clients that ask
  for it, as browsers do; `secureAs` of `std.tls` takes the `protocols` that may be spoken.
- `std.websocket`, for servers and clients; `takeOver` and `upgrade` in
  `std.http` for other protocols that begin as a request; `sha1` and `md5` in
  `std.hash` for protocols that ask for them.
- The server of `std.http` keeps thousands of connections open on its 16
  threads and answers several times as many requests in a second. With
  `webSocketEvents` in `std.websocket` it has thousands of WebSockets, too.
  `std.workers` is what both stand on: threads that take work and wait for
  connections.
- `std.property`, tests with values made at random that say what the
  smallest example is for which they fail; `std.benchmark`, for measuring speed.
- `zone("Europe/Berlin")` in `std.zone` gives a time zone by its name on
  every system, Windows included, and `zoneNames()` says which there are.
- `std.statistics`: mean, median, quantiles, deviation, correlation, a line
  through points, histograms. `generator(seed)` in `std.random` makes whole numbers of
  any range, values of a bell curve and other distributions, and shuffles and samples
  lists.
- `std.template` fills texts such as web pages and mails from records, in
  the language of Mustache. `std.diff` says what changed between two texts or lists,
  writes and applies the format of `diff -u`, and finds the name that somebody meant.
- `std.unicode`: the normal forms of Unicode, capital and small letters of
  all scripts, what readers take for one character, how wide text is in a terminal, and
  breaking lines by it.
- `std.terminal`: colors, tables, a line that shows progress, questions,
  passwords that are not shown, and single keys.
- `std.redis` speaks to Redis and Valkey: values, queues, rankings, several
  commands at once, transactions and messages.
- `udpSocket` of `std.net` sends and receives messages over UDP. `std.dns`
  asks name servers for mail servers, texts, services and more.
- `std.metrics` counts and measures for Prometheus, `std.trace` sends the
  steps of requests to Jaeger and others by OpenTelemetry's protocol; `measured` and
  `traced` of `std.web` do both for a server.
- `std.image` reads and writes PNG and JPEG files, and changes the size of
  images.
- `std.parallel` works on the elements of a list on all processors:
  `xs.parallelMap(f)`.
- `std.zstd` packs and unpacks Zstandard, which is smaller than gzip.
- `std.mysql`, a client for MySQL and MariaDB without a library to install.
- `std.mail` writes messages, with HTML, pictures and attached files, and
  hands them to a server by SMTP.
- `std.uuid`; `std.password`, for storing passwords; `std.jwt`, for
  signed tokens; `std.archive`, zip and tar files; `std.bigint`,
  whole numbers of any size; `std.date`, days of the calendar and lengths of time.
  Zones read dates by a pattern: `zone.parse(text, "%d.%m.%Y")`.
- `std.toml`, `std.yaml` and `std.xml` read and write these formats,
  the first two straight into records, like `std.json`.
- `std.cache` keeps values that are costly to make, as many as fit and each for a
  while; threads that want the same one get it made once.
- `std.protobuf` reads and writes the messages of Protocol Buffers. It reads the
  `.proto` file itself, and turns messages into records of the program and back.
- `watch` of `std.dir` tells what changes in a directory and below it.
- `std.msgpack` reads and writes MessagePack.
- `std.grpc` calls the methods of gRPC services and answers such calls, with the
  messages of `std.protobuf`: one message or any number of them, with deadlines,
  codes for errors, compression and encryption.
- An answer of `std.http` in pieces can end with fields: `out.trailer(name, value)`.
  `connectTlsFor` offers protocols to the server and says which one it takes, and `Lock` has
  `wait(millis)`, which lets others in until something may have changed.

## Changed

- Several threads can share a `session()` of `std.http`, and it speaks HTTP/2 with
  `https` servers that do: all requests to a server go over one connection.
- The client of `std.http` asks for compressed answers and unpacks them, and a
  `session()` keeps cookies and sends them back.
- `startProcess` of `std.process` takes the `directory` to begin in and variables for
  the `environment`.
- Tuples, records and lists as keys are found faster: a set of pairs is filled and
  asked in two thirds of the time.
- A program that keeps little of what it makes uses less memory, about 100 MB in
  place of 300 MB for one that makes many short-lived objects, and is up to a
  fifth faster: the space for new objects starts with 32 MB and grows only when
  much of it stays alive.
- Threads that make objects at the same time no longer slow each other down: with
  four threads, making records, arrays, strings or lists is 3.8 to 5.7 times as
  fast. A `mutable` that no function uses costs no more in a program with
  threads than in one without.
- Making small objects takes less time: a program that does little but make
  records is 14% faster.
- Windows loads programs at another address each time (ASLR), which makes them
  harder to attack.
- `xs.foldLeft(0)(f)` is answered with how to write it: both arguments go into one
  pair of parentheses.

## Speed

- `m = m.put(k, m.getOrElse(k, 0) + 1)` goes down into the map once where it did three
  times, and every lookup once instead of twice: counting words takes 9% less time.
- Programs that import a large module compile faster: one that only imports
  `std.http` takes a seventh of the time, one that gets a page with it less than
  half. All others take 15 to 20 % less, and `klassic check` 25 % less.
- Functions that make no objects, only read them, no longer note for the collector
  what they need after a call: counting the leaves of a tree takes a third less time.
- On Linux x86-64 the heap asks for pages of 2 MB, so that the first use of its
  storage costs less: programs that make many objects take up to 30 % less time.
  They can use some 10 MB to 30 MB more memory; small programs do not.
- Some programs for x86-64 whose threads change maps or sets were up to 30 times slower
  than others like them. A number that the threads share could lie across the border of
  a cache line, depending on what else was in the executable.
- `m = m.put(k, v)`, `s = s.add(x)` and `m = m.remove(k)` change the map or set in
  place when nothing else has got hold of it. Filling and counting that way takes
  a third to a fifth of the time. What a program prints stays the same.
- `getOrElse` of `std.map` looks for the key once instead of twice, and lookups
  no longer note what they work with for the collector: half the time.
- `m = m.put(k, m.getOrElse(k, 0) + 1)`, also with `get` or `m[k]`, looks for the
  key once, and writes the new value where the old one was: counting words takes 40%
  less time.
- Maps and sets of up to eight items have no index, and their keys need no hash:
  making a map of three items and looking one up takes 14 to 28% less time.
- Calls whose arguments are variables or constants take up to 10% less time, and
  turning whole numbers into text needs no division.
- Making an object takes up to 20% less time in programs without threads, also
  while the collector is at work: building and walking trees takes 10% less time.
- An object takes 16 bytes less: the node of a binary tree 48 instead of 64, a record of
  one number 32 instead of 48. Walking trees takes about 20% less time, and a
  program that makes and keeps many small objects takes up to a sixth less time and
  memory, since the collector has less to do.
- A loop that only computes no longer makes an object for each record of numbers in
  it: `p = step(p)` with a `Point` of two `Double`s takes a tenth of the time. A
  debugger shows the fields as variables `p.x` and `p.y` in such a loop.
- `xs.map(f).filter(p).sum()` and the like, with `foldLeft`, `count`, `product` or
  `sumBy` at the end, make no lists in between when the functions only compute
  with numbers: a tenth of the time. Loops over lists of numbers and loops that
  call a lambda by its name are faster, too.
- Strings are compared eight bytes at a time.
- A program starts in 2 ms instead of 18, and takes 22 MB less memory from the
  start: the collector no longer clears a table that is empty anyway.
- `||` and `!` in the condition of an `if` or a loop branch directly, as `&&` did:
  loops with such conditions take up to 10% less time.
- A turn of a loop that only computes takes a jump less, and `k += 1` in a loop
  `while(k < n)` needs no check for an overflow: 4 to 10% less time.
- Loops that compute with the `Double`s of arrays read them straight into the registers
  for such numbers: multiplying matrices takes 6% less time.
- An array of numbers or `Boolean`s takes as many bytes for each element as its
  type has instead of eight: one for a `Byte` or a `Boolean`, four for an `Int` or
  a `Float`. A sieve of five million numbers takes a third of the time.
- An enum case without fields, as `None` or the leaf of a tree, is one object for
  the whole program instead of a new one at each use. Building and walking binary
  trees takes 40% less time.
- `std.tls` encrypts with the AES instructions of the processor, which moves hundreds of
  megabytes a second instead of a few.
- `bytesOf`, `rawText`, `textOf` and `slice` of `std.bytes` copy memory instead of one
  byte after the other: a string from 32 MB takes 15 ms instead of 2.9 s.
- `gunzip`, `unzlib` and `inflate` of `std.compress` take half the time.
- Executables are smaller on Linux and Windows for x86-64: 5 to 20% without
  windows, and a window with a few buttons takes 2.6 MB instead of 3.2 on Linux and
  3.8 instead of 5.1 on Windows. On macOS it takes 4.3 instead of 3.9, since
  `std.gui` does more. Of its widgets only the kinds that a program makes are put
  into it.
- A program that waits, for its user or the network, uses hardly any processor
  time: the threads of the collector no longer wake 1000 times a second, and
  `sleep` in a program without threads of its own sleeps instead of watching the
  clock.

## Fixed

- On Linux and macOS, `klassic server.kl` stopped by a signal, as `kill` and service
  managers send one, left the program running. Now it is the program.
- `null` in a list beside a plain value could end the program, as in
  `Several([1, null], 3)` for `case Several(xs: List<a>, y: a)`.
- `val xs: Array<List<Int>?> = Array#new(2, [1])` holds null where it is told to:
  v0.12.1 refuses `xs[1] = null`, and older versions made an empty list of it.
  `Array<Int?>` can be made like that too.
- The declared type of a value says what may be null in it, so that
  `val b: Box<Int?> = Box { first = 3; others = [null, 2] }` is accepted. Before, the 3 decided.
- On Windows a tree chose its first node, and called `onSelect` for it, as soon as
  it got the keyboard.
- Shift+Tab goes back from a text area. It typed a tab, as Tab does there.
- On Linux, the text of a field looked bolder once the keyboard had been there.
- On Linux, GTK complained on standard error about tables and scrolled areas in
  windows that were smaller than their contents.
- A table with 100,000s of rows took seconds on Linux to take out a row or all of
  them.
- Lines that several threads write with `println` at once came out mixed, unless they
  were text known while compiling or whole numbers. Lists and records are written at
  once, too, which is much faster than an element at a time.
- A list, map or set out of a `T?` that was checked for null could not be put into a
  tuple or an `Option`: "a function body of a different type than its return
  annotation".
- `val s: String? = if(c) decode(text) else name` refused a `null` in the text: what
  `if` and `match` choose between is now read as the declared type.
- An enum with type parameters and a function that answers the enum again, as a lazy
  list has it (`case Cons(head: a, tail: () => Stream<a>)`), was refused in many
  programs, or the compiler did not come to an end.
- `sleep` and `stopwatch` went by the time of day, so that setting the clock changed
  them, and `sleep(n)` could end up to a millisecond early.
- `sin`, `exp`, `log` and the like can be used in modules of the standard library.
- A program could crash when a closure kept a function that had been made in the
  program, and some `mutable` elsewhere had the same name as the variable of it.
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
- Many programs that use one name for several variables and functions can be
  built that were refused before.
- A function whose parameter is a record of functions, as in
  `def go(r, x) = r.act(x)`, needs no written result type to be built, and the
  functions in the record may read variables of the function they were written
  in.
- `sumBy` with a function that answers a `Long`, and generic functions that call a
  method declared for lists of several numeric types, as `def total(xs) = xs.sum()`
  at a `List<Long>`, can be built.
- Generic functions can be built in many more places: `val f = (x) => x` used at a
  `UInt8` and a `String`, a type variable written inside a generic function that is
  used at a sized number, generic functions that are given and answer a function,
  and a `match` that chooses the function for `map`.
- `if(c) bytes() else [x, x]` with a list of `UInt8` and an `x` of type `UInt8?` is a
  list of `UInt8?`, as it is for `Int`. It was refused.
- A generic function that answers `'a?` can be used at a list or a map inside a tuple
  or another list, and one that is given two functions for one `'a` may answer
  either.
- When the compiler cannot build a use of a generic function, it says so. It could
  report a type mismatch at some other place.
- With `record Box<a> { v: a; n: Int }`, a function on boxes kept in a box, as in
  `Box { f = (x: Box<Int>) => x.v; v = 1 }`, lost its argument when it was read: `(b.v)(c)`
  was refused.
- A `Double` or `Float32` that lies in the middle between two texts of the same
  length is shown with the even last digit, as in Python, Go and JavaScript:
  900719925474099.25 is `900719925474099.2`, not `900719925474099.3`. Both are
  read as the same number.
- With `--gc-hard-max` close above what a program needs, almost every collection
  copied the whole heap. It now does so only if the objects found alive demand it,
  which makes such programs up to 1.9 times as fast. When the live data nearly
  fills a third of the heap they are still slow: give them a larger one.
- A lambda inside a lambda that is handed on as a value could not call a function
  that reads a variable of the program: the compiler refused it.
- `[[1 -1][2 -2]]`, rows without a space between them, took the sign in the second
  row for a subtraction: it was `[[1, -1], [0]]` without a word. This is so in the
  versions before as well.
- A method of a type of one's own could not use methods and functions that make
  arrays, such as `this.data.copy()`: "not supported by the native compiler yet".
- `xs.foldRight(0, f)`, `xs.scanLeft(0, f)` and other calls that hand all arguments at once
  to a function which answers a function were accepted by the check, but not by the
  compiler. They now mean the same as `xs.foldRight(0)(f)`.
- The body of an `instance` can call extension methods that are declared below it, if
  their types are written.
- A record like `Heap<a> { items: Array<a> }` can be handed to functions at `Long`,
  `Float` and the other sized numbers as well.
- `println` of a record that contains itself and a `Float` or `UInt64` crashed the
  compiler, and an enum was refused. Both are shown now.
- `enum G<a> { case Z; case S(x: a, rest: G<List<a>>) }`, which contains itself at ever
  larger types, is an error. The compiler did not come to an end with it.
