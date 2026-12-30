# Building portable Klassic programs

The WebAssembly backend is experimental. Run the same tests on every
target you intend to ship. The parser, visibility rules, type checker,
specialization and numeric lowering are shared. A successful type check on
its own says nothing about host imports or target-specific operations.

## A program you can run

From the repository root, build the same source for native and WASI.

```sh
klassic build examples/everywhere/cli.kl -o progress
./progress Reading 8 0 3 8
klassic build --target wasm32-wasip1 examples/everywhere/cli.kl -o progress.wasm
node --no-warnings tools/run_wasi.mjs progress.wasm Reading 8 0 3 8
```

Both print the label followed by three percentages. The total must be a
positive integer at most 21,474,836 to keep the percentage calculation
within Int. Use `progress.exe` for the native file on Windows.

Run `klassic serve examples/everywhere/main.kl` and visit
`http://127.0.0.1:8080/`. Add a glass, reload, then reset. The page uses
the CLI's `score` module. Its progress bar is painted on a canvas. The count
is saved by origin in local storage. The server serves only the generated
bundle and has no project file API. For static hosting, use
`klassic build --target web examples/everywhere/main.kl -o tracker.wasm`
and publish tracker.html, tracker.js and tracker.wasm together.

## Engine and host contract

| Target | Entry and host |
| --- | --- |
| wasm32-unknown-unknown | The host instantiates a core module, supplies the requested imports and calls `_start`. See `tools/run_core.mjs` for an example. |
| wasm32-wasip1 | WASI Preview 1 command with `_start`. The Node test host passes command arguments and PATH, with no preopened directories. |
| web | Core Wasm plus the generated DOM host. The page calls `_start` once and then dispatches events. |

The engine must implement mutable globals, bulk memory, multiple results,
indirect calls, tail calls and exception handling with `try_table`. Host
JavaScript uses BigInt for i64 values. This implementation uses a single
unshared 32-bit linear memory. It does not need Wasm GC, atomics, WASI
Preview 2 or components. The compiler resolves symbolic function references
and encodes the module in process. Engines independently validate the
result. The name section identifies functions. `klassic.locations` maps
named symbols to declaration locations. It does not yet map every
instruction to a source range.

A value crossing a generated binding is a tagged i64. The string payload
is a 32-bit pointer to a little-endian byte count followed by UTF-8.
Refresh memory views after allocating. A retained closure needs its
environment pinned, and the host releases the pin when the callback
expires. Ordinary application code uses the Klassic API.
`std.browser` covers labels, buttons, timers, text requests with success
and failure callbacks, local storage, a canvas and filled rectangles.
Browser origin, storage and HTTP restrictions still apply. General native
foreign functions cannot be imported into the browser.

## Library inventory

The table classifies dependencies. A portable algorithm can still use an
operation missing from the current backend. Modules with both algorithms
and I/O appear under the dependency required by the operation.

| Group | Modules under std | Coverage or migration |
| --- | --- | --- |
| Common in-memory data | array, list, map, option, result, set, queue, sorted, sorting, string, bytes, format, diff, template | Use the same source. The shared tests exercise generic collections, mutation, patterns, closures, Unicode and formatting. Collection iteration preserves insertion order. Array iteration takes a snapshot. |
| Common computation | bigint, decimal, math, statistics, random, property, test, regex, unicode, unicode_data, hash | Pure computation can be shared. Check wide numeric conversions, generic dispatch and specialized builtins individually. |
| In-memory formats | archive, compress, csv, encoding, image, json, msgpack, protobuf, toml, url, xml, yaml, zstd | Separate parsing and transformation from file access. JSON has shared fixtures. Binary codecs and image paths need further coverage. |
| Platform adapters | cli, env, time, process, path, date, zone, zone_data, uuid, cache, benchmark, log, metrics, trace | Arguments, monotonic and wall clocks, standard streams, selected environment variables and exit are available. WASI and the Node core host support sleep. Named zone files and process creation require other adapters. |
| Graphical hosts | browser, gui, font, windows, terminal | Browser GUI covers windows as page sections, row and column layout, labels, buttons, single-line and multiline input. See `examples/everywhere/widgets.kl`. Desktop handles, fonts, printing, menus and native dialogs require desktop hosts. |
| Files, network and services | dir, file, dns, net, tls, grpc, http, http2, mail, mysql, postgres, redis, sqlite, web, websocket | Native host APIs. On web, use `std.browser` for HTTP and storage. The WASI adapter does not implement filesystem or socket APIs yet. |
| Host infrastructure | crypto, jwt, password, x509, concurrent, parallel, workers, signal | The host supplies random bytes. Pure hash, password and token routines have shared tests. Locks and queued channel operations run on one agent. Spawning threads, waiting for another agent and native signal handling are unavailable. |

## Host capabilities

On WASI, the runtime writes standard output and standard error to distinct
descriptors and uses the monotonic clock for elapsed time. Delays use
Preview 1 clock subscriptions. After an early wake the runtime checks
elapsed time and waits for the balance, rounding a final sub-millisecond
wait up to one millisecond. The Core test host provides the same
services through JavaScript imports. Browser applications must use a
timer instead of blocking the page. Random bytes come from WASI
`random_get` or the host's `crypto.getRandomValues`. A host failure is
reported to the caller. Compile-time files and directories can travel in
the module through `FileInput#embedded` and `Dir#embedded`.

A single event loop can enqueue values and later drain them. Sending to
a full bounded channel or receiving from an empty open channel would
block that same loop. Those operations report an error. Poll with
`receiveWithin(0)` or drain a closed channel. Do not start a task or
assume that another thread can wake the current one.

## Memory and control flow

The collector is nonmoving mark and sweep. It scans shadow roots, mutable
globals, pinned callback environments and string cursors. The polling
threshold starts at 256 KiB and grows with the heap.
Managed calls and loop back edges poll for collection. Live values can form
cycles. Freed blocks can be reused within the instance. Collection does
not shrink memory already obtained from the host. The root area is 1 MiB.
The memory maximum is 32,767 pages of 64 KiB. The runtime raises a catchable
stack overflow at 3,200 managed calls. A host with a smaller stack may
trap first. Tail calls reuse the current frame.

Use `finally` or `using` for resources requiring deterministic release.
Catchable Klassic failures use a Wasm exception tag. An engine trap, an
out-of-memory failure or host termination can bypass cleanup. Run
`python tools/test_wasm.py path/to/klassic` to exercise the shared fixtures
and the long-running allocation check. With Playwright installed, run
`node tools/test_browser.cjs path/to/klassic` to test callback lifetime,
HTTP, storage, input and canvas output. Set `KLASSIC_CHROME=1` to use the
installed Google Chrome channel in place of bundled Chromium.
