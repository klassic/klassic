# Klassic Architecture

How the compiler is put together today. The user-facing description is the
[Klassic Book](book/src/SUMMARY.md); what the native compiler accepts is in
[native-coverage.md](native-coverage.md); the garbage collector has its own
documents, starting at [gc/README.md](gc/README.md).

## Pipeline

1. `klassic-span`: source files, spans, diagnostics.
2. `klassic-syntax`: lexer, recursive-descent parser, untyped syntax tree.
   Tuples are gone after it: values, types and patterns name the `__TupleN`
   enums of the prelude.
   The parser treats `finally` as `cleanup`. In `resources.rs` it lowers
   `using` to a local `val` followed by a body whose cleanup calls
   `close()` on that value. The type checker requires this call to return
   `Unit`.
   An expression is 64 bytes, one cache line: what is large or rare stands
   behind a `Box` or in a `Few` (`few.rs`).
3. `klassic-rewrite`: placeholder desugaring and normalization.
4. `klassic-types`: Hindley-Milner inference, records, type classes, proof
   and trust checks, sized numeric types.
5. `klassic-native`: rewrites on the checked tree, then machine code and the
   executable file.
6. The root package: command line (`src/cli.rs`), running a freshly built
   executable for `klassic file.kl`, `-e` and the REPL (`src/main.rs`), and what
   earlier runs built (`src/cache.rs`).

There is no interpreter. `klassic-runtime` holds the standard library's sources;
`klassic-macro-peg` is a separate library.

## From a checked program to an executable

`compile_internal` in `klassic-native/src/lib.rs` is the driver. Every target
takes the same path:

1. `deprecation.rs` reports uses of `@deprecated` names.
2. Imports are inlined, each module's functions and variables kept apart by a
   prefix. `type_names.rs` gives types, constructors and type classes an ending
   where several units declare the same name. `extension_clashes.rs` rejects a
   second extension method of one name for a type.
   `source_view.rs` lets a span name one place in one file, so an error inside
   a module is reported there.
3. `own_names.rs` renames the program's functions and variables that are named
   like a builtin. `arguments.rs` puts named arguments in order and fills in
   default values; for methods, `arrange_method_calls` in `klassic-types` does
   it by the type of the receiver, and turns operators that stand for extension
   methods into calls of them (`operators.rs`). That needs a type check of its
   own, which passes over closed functions with nothing to arrange; if a mistake
   turns up later, the program is compiled again without passing over any.
   For `klassic test --coverage`, `coverage.rs` then puts a probe in front of
   every statement and body a user wrote, as ordinary code.
4. The checker runs on the whole program. `check_order.rs` has it check a
   function when something first needs its type. Then `reachable.rs` drops the
   functions and methods that nothing reaches, most of the standard library in
   a usual program, so the steps below see only what is used. A method counts as
   reached by `value.name` where the checker found its type for `value`. Variables
   of the library go as well, so making their values must not do anything that
   shows.
   A `mutable` of a module that begins as `true` or `false` and that nothing
   reached assigns is a constant there, and what only runs otherwise is dropped
   too. `std.gui` has one such switch for each kind of widget (`guiMakesTree`),
   set by the function that makes it (`guiATree`).
5. `monomorphize.rs` makes a copy of each recursive generic function per
   concrete use and expresses the sized numeric types through `Int` and
   `Double`; `local_functions.rs` moves nested functions to the top level;
   `function_values.rs` expands functions that return lambdas;
   `builtin_helpers.rs` adds helpers written in Klassic for builtins a program
   uses.
6. Extension methods become plain functions.
7. The generator writes machine code, and `elf.rs` (ELF64), `pe.rs` (PE64) or
   `macho.rs` (ad-hoc-signed Mach-O) the file around it.
   `generator_debug.rs` notes which function and expression each piece of code
   belongs to and where the variables are, and `debug_info.rs` writes that as
   DWARF 4, which each file format carries in sections of its own beside a symbol
   table. An ELF file also gets a section for each loaded part, so that `strip`
   works. The types describe how objects are laid out, with members such as
   `$head`; `src/debugger.py`, which `klassic debug` loads into gdb or lldb,
   turns those back into Klassic's notation by reading memory alone. gdb and
   lldb speak the Debug Adapter Protocol themselves; `klassic dap` (`src/dap.rs`)
   stands between them and an editor, and builds the program to start.

`klassic profile` compiles with looks at a flag, at the end of each statement and
where functions begin and end (`generator_profile.rs`). A thread sets the flag
every millisecond, and the allocator when 256 KiB are full. The routine behind
it walks the frames with the table of calls that run-time errors use, and
appends the return addresses to a file; `src/profile.rs` makes the report from
that. There are no signals, which would cut system calls short.

## How long a build takes

A program is compiled as a whole: functions are copied for the types they are
used at, and only what is reached gets machine code. So there are no object
files and no linker. Machine code is a small part of the time anyway, and most
of it goes into checking types. What keeps it short:

- `CheckedProgram` (`klassic-types/src/checked.rs`) is a program with what its
  check found out. The passes after the check ask it instead of checking again;
  only a pass that changed the program makes a new one.
  After copying generic functions and resolving methods, only what changed is checked
  (`check_changed`): a function that is the same and uses names of the same types keeps
  what was found out about it (`again.rs` in `klassic-types`). A debug build checks
  everything as well and compares the two.
- The generator goes through a program twice, first to find out which references
  need a place in the frame (`Known`). `klassic check` leaves out the second time.
  What both need to know about the whole program is found out once (`Facts`). The
  code of the first time is a draft (`is_draft`), written without texts and places.
- What is asked for millions of times has a place by number, not a hash: the types that
  type variables stand for (`Substitutions`), and in `root_lifetimes.rs` the blocks of
  all functions and the ways between them (`Flow`). What a name means (`Binding`) and
  the text of a file are shared, not copied.
- `src/allocator.rs` hands out small objects from lists by size.
- The modules of a large program are parsed on several threads, and `klassic
  check` and `klassic test` compile several files at once (`src/in_order.rs`,
  which reports the results in the order of the files).
- `src/cache.rs` keeps executables, and the warnings that came with them. An
  entry holds everything the build depended on (the compiler, the options, the
  text of the program and of each module) and is used only if all of it is the
  same. So the output must depend on nothing else: the compiler uses the
  `HashMap` and `HashSet` of `klassic_span::collections`, whose order is the same
  in every run, and not those of the standard library.

## One generator, four targets

`generator.rs` holds the only code generator, `Emitter<M: Machine>`. It gives
every expression a `ValueType` and writes code through the `Machine` trait
(`machine.rs`), which names each instruction, stack, operating-system and
collector operation the generator needs. The registers and conditions in that
trait have AArch64 names, which is where the generator started.

| Target | `Machine` | Operating system |
| --- | --- | --- |
| Apple Silicon macOS | `arm64_asm.rs` | `os_darwin.rs` |
| Linux arm64 | `arm64_asm.rs` | `os_darwin.rs` and `os_linux.rs`: system calls |
| Linux x86-64 | `x64_machine.rs`, `X64<false>` | system calls |
| Windows x86-64 | `x64_machine.rs`, `X64<true>` | `win_*` routines over `kernel32.dll` |

A new language feature goes into the generator, or into a rewrite before it,
and then exists on every target. A machine file changes only for a new
instruction or operating-system call. A program one target builds, every target
builds.

The two arm64 targets are one `Machine`, told by `prepare_for` which system it
writes for. The collector there calls Darwin's library for threads and waiting;
`os_linux.rs` has a routine of its own for each of those functions, so a Linux
executable depends on nothing but the kernel.

For large ARM64 executables the assembler reserves branch islands after
returns or behind jumps. The first 64 KiB pool appears near 64 MiB of code,
then another about every 16 MiB. A `B` or `BL` outside its signed 26-bit word
range uses one or more intermediate `B` instructions. Only the original
`BL` writes the return address. The pools keep all previously recorded code
positions valid, including the debug and incremental link tables. If the
assembler cannot reach a free slot it reports a compile error.

What differs between machines is stated in the trait: `push_group` lays saved
registers out as the machine likes, `ATOMIC_TEMPORARIES` names registers only
AArch64's atomic sequences use, `HAS_COLOR_REGISTERS` says whether the legacy
collector may keep its colours in registers.

The generator's parts:

- `generator_calls.rs`: functions are compiled out of line. What one reads
  besides its arguments (the program's own bindings, what lambda arguments
  captured) travels as hidden trailing arguments. A `mutable` binding that a
  function uses lives in a box both sides share. A function that would settle
  the type of another's `mutable` (one that starts as `null`, say) is reported
  as unsupported.
- `emit_box_scalar` and `emit_unbox_scalar` in `generator.rs`: a number,
  boolean or character where a reference stands, as in a list, a map, an enum or
  a value that may be null. With the generational collector it is the word
  itself: bit 62 is set, which no address has, and the collector passes it
  over. A `Long` that needs more than 62 bits and a `Double` whose exponent is
  very large or very small are kept in an object, as every scalar is with
  `--gc=legacy`. The box of a `mutable` that is written to is always an object.
- `generator_closures.rs`: a function is a value whose type is the set of
  lambdas it can be. Under generational GC the first word holds the raw
  lambda number. The collector follows only the captures. Functions without
  captures share aligned read-only entries indexed by the final, relocated
  lambda number. The program initializes the table before starting user code.
- Arguments are evaluated in order and wait on the machine stack for the call.
  Constants, and variables that no later argument assigns, are read last, right
  into their registers (`late_argument` in `generator_calls.rs`).
- `generator_tail.rs`: a call in tail position jumps instead of calling. Its
  exit drops the frame's roots and the frame, and is written after the
  function, when both are known. A call with more than eight arguments, or
  whose result is represented differently from the caller's, stays a call.
- `generator_loops.rs`: loops that only compute. A loop without calls and
  allocations keeps the variables it uses most in registers, and looks up the
  storage of an array it does not replace once, in front of the loop. It can walk
  over lists of numbers, too, in programs without threads. Nothing in
  such a loop can move an object except the wait for the collector in programs
  with threads, so those programs look the storage up at each access; the wait
  keeps the registers. A loop whose variables an `attempt` or `cleanup` around it
  could see after a run-time error is compiled the ordinary way.
  The condition stands behind the body, and a variable that it says is below
  something is counted up by one without a check for an overflow.
- `generator_inline.rs`: a call in such a loop is replaced by the body of its
  function if that is small, has no loop and does not call itself. The body
  stands in a call of its own, `__inlined`, by which a run-time error in there
  still names the calls around it.
  Outside of such loops, `call_written_out` does the same for calls in any loop
  or recursion, for smaller functions everywhere, and for calls whose value or
  argument is in parts (see the next item). A recursion is written out in itself
  once. How much a function may grow by this is limited (`IN_FUNCTION`), since
  larger programs also take longer to build.
- `generator_escape.rs`: a value that is made only to be taken apart in the same
  function, such as the tuple in `val (q, r) = divide(a, b)`, gets a frame slot
  per field and no object. The source is looked at before all types are known;
  where the guess was wrong, the place is noted in `whole` and the program is
  compiled again with an object there. Fields that are references are roots, like
  any variable.
- `generator_fusion.rs`: `xs.map(f).filter(p).foldLeft(z, g)`, also as `sum`,
  `count` or another function that is a fold, becomes one loop without lists in
  between if that loop only computes. The functions then take turns for each
  element, which only shows in which of several run-time errors comes first. So
  an error in such a loop is not reported: it leads to the fold compiled the
  ordinary way, which begins again.
- `generator_parts.rs`: records in such a loop are taken apart: each field is a
  variable of its own, so that `p = Point { x = p.y; y = p.x }` makes no object. A record
  from outside is read once in front of the loop, and made anew once behind it
  if the loop changes it. That goes for records whose fields are numbers,
  Booleans or such records, as long as the loop only reads their fields, assigns
  them to variables and passes them to functions that are written out.
- `generator_exits.rs`: `break`, `continue` and `return`. The parser wraps what
  an exit leaves in an `ExitTarget`, which notes the stack pointer and the top
  of the roots in the frame; an exit goes back to both and jumps to the
  target's end. A `cleanup` clause in between is a target too: it runs, then
  leaves again.
- `generator_recover.rs`: `attempt` keeps a record in its frame of how to come
  back, and the thread points to the innermost one. A run-time error drops the
  frames and roots above it; a `cleanup` clause has a record of its own. An
  error that no `attempt` receives is reported where it happens and then goes
  through the clauses, up to the end of the program. A program without either
  contains none of this.
- `generator_system.rs`: directory listings, `Process#run`, the programs of
  `std.process`, catching requests to end and the like,
  written as short Klassic programs over primitives that wrap one or two system
  calls. `windows_system.rs` holds the Windows side of those primitives.
  `windows_console.rs` hands text to a Windows console as UTF-16.
- `generator_gc.rs`: the generator's side of the generational collector.
  In a program without threads a new object usually goes into the rest of a page
  that `alloc` has opened (`emit_in_window` in `gc_codegen/production/alloc.rs`):
  whether the collector needs something is asked once a page.

Details worth knowing:

- Values that hold references are rooted in frame slots or on the machine
  stack. Expression operands and stack-passed arguments use the target's
  push stride, 8 bytes on x86-64 and 16 on AArch64. Only AArch64 reserves
  a separate 16-byte link save. On x86-64 a C call saves the argument base,
  aligns the stack to 16 bytes and restores the exact base after the call.
  `push_rooted` followed directly by `pop_rooted` costs nothing.
- Each mutator keeps a LIFO array of 8-byte `FrameRoot` cells. A pause records
  the top of each array. The collector scans and heals the cells concurrently.
  A load tests the relocation flag published to the thread with the field masks.
  Scope exits and unwinding drop multiple cells in one `root_pop_n` call, recording
  pending snapshot values before clearing the slots. The strong handle table
  still uses 32-byte `RootCell` entries with reuse generations.
- Only a reference that is read again after the
  collector may have run needs one. To know which do, `emit_program` compiles a
  program twice: the first time every root has a cell, and the assembler notes
  jumps, calls and what happens to the roots; `root_lifetimes.rs` follows these
  notes; the second time the other roots are plain slots. Code that reads or
  drops roots in a way the notes do not show has to say so
  (`keep_slot_in_cell`, `keep_pushed_roots`, `keep_roots_in_cells`).
  `klassic debug` and `klassic dap` keep all cells, so that every variable can
  be shown wherever the program stops.
- A concatenation chain or an interpolation evaluates all its pieces and then
  allocates one string (`emit_joined_text`).
- A `match` reads the tag once. Patterns, guards and enums are compiled
  directly; there is no lowering to records before the generator.
- The generational collector accepts literal strings directly in read-only
  data. The length prefix matches the one on a managed string. The legacy
  collector still needs a managed copy.
- An enum starts with its numeric tag. Records have only their fields.
  Under generational GC a record or variant payload made entirely of
  non-nullable scalars uses `RawBytes`. Each field occupies a full word,
  including extreme integers and floating-point bit patterns. A record with
  references uses `PointerRecord`. A variant with references uses `PointerList`
  so the collector skips the tag. The layout depends on the instantiated
  fields of the active variant, independently of its siblings. When scalar
  and nullable instantiations join, both use traced fields. Native objects
  record which layouts they require and which joins they introduce. Reuse
  checks those decisions for callers and constructors alike.
  A case without fields is one object for the whole program, made at its start
  and rooted there (`emit_shared_cases`), except in programs with threads.
- The parts of a new object wait on the machine stack, numbers as they are
  (`push_part`). They become words for reference slots only in the object
  (`emit_fill_object`), so that evaluating a field allocates nothing for them.
  `emit_load_field` reads such a word back without the load barrier.
- Lists are chains of two-field cells. Builtins that make a new chain append to
  it (`ChainSlots`), so no cell is written twice.
- Maps and sets are persistent hash tables that keep insertion order. They are
  written in Klassic, in `tables.kl`, on a few operations on raw objects that
  `generator_tables.rs` provides; the generator compiles those functions for
  each key type a program uses. The hash of a key depends on random numbers
  chosen at the start of each run, so that nobody can prepare keys that all end
  up in one place. A table of up to eight items has no index: its keys are
  compared one after the other. Whatever needs all of a table (printing,
  iteration, equality) lists its items first. With generational GC, the
  counts word of a table and the first word of a linked index entry are
  raw. The remaining fields are traced. The layout of list cells is unchanged.
- `m = m.put(k, v)` changes nodes in place where only `m` can reach them.
  `owned_tables.rs` puts a variable `m$owner` beside each `m` that is updated like
  this, and sets it to 0 before any statement that may keep the map (`val old =
  m`, `f(m)` unless `f` only asks it something). The update takes a new number if
  it finds 0, copies nodes that have another owner, and writes its number into the
  copies; nodes that have it already are its own. The items of a map have an owner
  as well, so another value for a key that is there is one store.
  When the new value asks the same map for the same key, that lookup leaves the
  number of the key for the update (`note_find` in `generator_tables.rs`).
- Values are compared by their types, not by what the heap looks like: two equal
  tables may differ in structure, and 0.0 has other bits than -0.0.
  `emit_values_same` serves `==` as well as the keys of tables, and compiles one
  function for each type with parts. Long lists and chains of records or enums
  need no stack.
- A mutable array is an object of its size and a reference to its storage, which
  is replaced by a larger one when it is full. Numbers and Booleans take as many
  bytes there as their type has, other elements are references. Outside of
  arrays the generator knows only `Int` and `Double`; the lowering of the
  numeric types (`numeric.rs`) writes the width into the types of arrays and
  into the calls that make them (`ValueType::Packed`). Its type is the prelude's
  `enum Array<a>`, so the checker and the generator treat it like any generic
  enum; `generator_arrays.rs` has the operations. How an array is stored
  depends on the element type, so a function that makes one is copied for each
  type it is used at (`monomorphize.rs`).
- Keys of maps and elements of sets compare by content. A lookup that finds
  nothing gives null, which prints as `null`.
- Elements of a list, map or set may have any type; elements of different but
  compatible types merge (`ListElem::Other`).
- A type class instance is picked while compiling, by the first argument that
  mentions the class's type, `'f<'a>` included.
- `rename_instance_methods` gives an instance method that is named like a
  builtin a name of its own first. A call that no instance method of that name
  fits still means the builtin (`builtin_behind_instance`).
- A run-time error names its place, `file:line:column: message`
  (`ErrorSite`). Recursion past the end of the stack stops with
  `klassic: stack overflow`, on every thread.

## The x86-64 run-time routines

`X64Runtime` in `x64_runtime.rs` is what an x86-64 executable carries besides the
program: the start-up code, the `win_*` routines, the thread, wait and mapping
leaves of the generational collector, and the assembler (`x64_asm.rs`)
that `x64_machine.rs` writes through. A `win_*` routine takes its arguments and
reports failure the way the Linux system call it stands in for does, so callers
need not tell the systems apart. `TargetPlatform::syscall_number` panics for
Windows: reaching it means such a routine is missing.

## Routines shared through `PortableAsm`

`portable_asm.rs` defines a small instruction set both assemblers implement.
Run-time routines are written once on top of it: both collectors, the number
formatter (`double_format.rs`) and the number parser (`double_parse.rs`).

- `gc_codegen/production/` emits the generational collector, the default.
  `host.rs` turns the flags into labels, lists the threads to start and writes
  the `--gc-log` report. A machine supplies the leaves for threads, waits and
  mappings.
- `legacy_gc.rs` describes the collector behind `--gc=legacy`: its cells, its
  start-up and how its routines call each other.
- `gc_options.rs` resolves the flags once, for both.

With `--gc=legacy` a program has one thread: a `thread` body runs after the
main program, so a `thread` inside another construct is refused.

## Foreign functions

`extern` parses to a function whose body is `__extern(library, symbol,
signature, arguments...)`. `generator_ffi.rs` emits the call, copying `String`
arguments into a static area and telling the collector the thread is away.
`foreign_abi.rs` knows the calling conventions: `Convention::plan` says into
which register or stack slot each argument, or part of a structure, goes, and
`Machine::foreign_call` moves it there. The imports go into the executable
itself:

- ELF: a program with an `extern` is dynamic (`write_dynamic_executable`:
  interpreter, `PT_DYNAMIC`, `GLOB_DAT` relocations). The C library owns FS,
  so such a program on x86-64 keeps its thread record in GS. Others stay
  static.
- PE: one import descriptor per DLL.
- Mach-O: one `LC_LOAD_DYLIB` per library, bound by ordinal.

A function passed to C is a stub (`emit_passed_function`) that saves the
registers of C, ends the state in which the thread is away and calls the
function value, which the foreign call keeps rooted while it runs.

The callbacks of a user interface are kept by the library. `__lasting(signature,
f)` makes a stub of the same kind for each place in the program that calls it,
whose function value stays rooted in the frame of the main program. An `extern`
without a library calls an address, which is how window procedures, methods of
COM objects and messages to Objective-C objects of any signature are called.
`__handler` turns any `() => Unit` into one type that can be stored.

## Windows and widgets

`stdlib/std/gui/` is one module: `core.kl` (every widget is a row of numbers and
texts), `layout.kl`, `looks.kl` (themes and tones), `widgets.kl`, `data.kl`
(lists, tables, trees), `rows.kl` (their check boxes and colors), `drawing.kl`, `charts.kl`,
`dialogs.kl` and smaller ones, followed by
the backend of the target, `gtk.kl`, `win32.kl` or `appkit.kl`, which defines the `backend...`
functions that the others call. Sizes and places are computed in Klassic, the
same way for all; a backend only measures and moves. What the system reports is
queued and given to the handlers by `step`, so a handler never runs inside a call
of the system.

The systems differ in what their fields know about styles and changes, so
`fields.kl` keeps the changes that can be taken back and `rich.kl` the styles of a
rich text area, as runs of characters. A backend tells of each change and is told
which parts to show in which style, only where that is another one than it shows.
`paragraphs.kl` does the same for paragraphs, whose looks are runs of characters
too, each line with its end. GTK and AppKit have no lists, so the marks beside the
lines are painted there.

`icon.rs` reads and scales the PNG picture of `--icon`, and `application.rs` puts
it into the resources of a PE file (`pe.rs`) or into the bundle of a macOS
application.

## Variables made later

Top-level functions may use variables that are declared further down. A function
value takes along the variables it reads, so one that is made before such a
variable, like the handler of a button, would miss it. `late_bindings.rs` moves
these variables into arrays that exist from the start; reading one too early is a
run-time error.

## Sockets

`std.net` does not use `extern`, which would tie a Linux program to the C
library and work on the main thread only. `__net("connect", ...)`
(`generator_net.rs`) makes one call of `Machine::net_call`: a system call on
Linux and macOS, a function of `ws2_32.dll` on Windows. Its answer is a number
or a negated error number, and other threads collect while it waits. Structures
and data are in memory outside the managed heap (`__net("allocate", n)`,
`__pokeText`, `__bytesAt`).

`__net` also stands for AES-GCM by the instructions that processors have for it
(`cipher_instructions.rs`), which work on that memory: `std.crypto` asks
`__net("hasCiphers")` whether they are there, and calculates otherwise. `std.tls`
encrypts data in the memory it is sent from and decrypts it where it has arrived.

The rest is Klassic: `stdlib/std/net/base.kl` and `common.kl` for every system,
and one file per system for its constants, structures and error numbers.
Windows and macOS look names up with `getaddrinfo`; on Linux `linux.kl` reads
`/etc/hosts` and asks the name servers over UDP.

TLS is Klassic too, for the same reasons as sockets: no library for it is on
every Linux system. `std.crypto` has the ciphers, X25519 and the checking of
signatures, `std.x509` reads and judges certificates, and `std.tls` has the
protocol, 1.3 for both sides and 1.2 for clients. A connection of `std.net` can have a layer, functions that read,
write, end and close; `std.tls` puts one there, so `std.http` does not see a
difference. What a system has to supply is random bytes and its list of
authorities. Windows does not have a complete list, so there `crypt32.dll`
judges the chain (`stdlib/std/tls/windows.kl`).

## Threads that wait for each other

`std.concurrent` is Klassic on three more calls of `__net`: an atomic exchange
of a word outside the managed heap, sleeping while such a word has a given
value, and waking those that sleep there. The latter two are `futex` on Linux,
`ulock_wait` and `ulock_wake` on macOS, and `WaitOnAddress` on Windows. A
sleeping thread is outside managed execution, so the collector does not wait
for it.

`std.workers` has one thread that waits for all connections nobody is reading from,
by `poll` over a table of their sockets, and gives what is to be done to the others.
A UDP socket that is connected to itself stands first in the table; one byte through
it makes that thread look at what was added. `std.http` keeps a connection there from
one request to the next, and until the headers of a request are complete.

## What AI assistants use

`klassic mcp` (`src/mcp.rs`) answers the Model Context Protocol, one JSON message on
a line. Each tool runs `klassic` in a process group of its own, so a program that
does not end, or a crash of the compiler, never takes the server along, and the
tools can do nothing that the command line cannot. Answers are kept short: a page
of the library has a line for each declaration, long output loses its middle.

Two kinds of clients exist. Since version 2026-07-28 each request names the version
it speaks and `server/discover` takes the place of `initialize`; older clients begin
with `initialize`. The server keeps no state, so it answers both.

`src/reference.rs` makes the short pages out of what `klassic doc` finds, for the
builtins out of the types the checker has for them and the sentences in
`builtins.txt` of `klassic-types`. `src/search.rs` answers `doc --search`: words are
compared without endings and with those that mean the same, a rare word counts more,
and the name of a function counts more than its comment. It parses the library but
checks only the modules it shows, since that is what takes time. `src/repair.rs` looks for fixes
with the code of the language server (`src/quick_fixes.rs`). `check --fix` makes only
those that are `preferred` (there is no other candidate) and `complete` (nothing is
left to fill in), and those for warnings only when there are no errors, since an
unfinished program may still need what it does not use yet.

An assistant writes Klassic with the habits of the languages it knows better. Two
tables called `habits.rs` answer them: the one in `klassic-syntax` looks at the tokens
around a syntax error, after the parser has failed, so it never changes what a
program means; the one in `klassic-types` knows names, methods and types. A wrong
number of arguments is answered with the declaration (`signatures.rs`).

The most frequent mistake was a missing import, so nine everyday modules need none
(`everyday.rs` in `klassic-native`). The names are not simply in scope, which would
cost every program the time to check them and let a new function in a module change
what an old program means. Instead a program that fails is compiled again with the
imports that its error messages ask for; what was parsed is kept for that (`Parsed`).
The editor's look at a program
(`notes_in_editor`) offers all of them.

`tools/book.py assistants` writes `llms.txt` and the declarations of each module for the
site, for assistants that cannot run `klassic`.

## Tests

- `tests/cli_smoke.rs`: builds and runs one program per scenario.
- `tests/native-programs/`, `tests/native-collections/`: programs with their
  expected output, run on every host, also under `--gc-stress` and
  `--gc-verify`.
- `tests/sample_programs.rs`: everything in `test-programs/`.
- `tests/book_examples.rs`: every example in the Book.
- `tests/language_regressions.rs`, `tests/numeric_types.rs`: language rules
  with pinned results.
- `tests/gc_*.rs` and the `gc_*_tests.rs` modules of `klassic-native`: the
  collector, partly through `gc_test_program.rs`, which wraps one hand-written
  routine in the run-time system.
- `benchmarks/`: small programs in Klassic, Go and Rust that do the same;
  `python3 benchmarks/run.py` builds them and compares results and times.
- `tests/cross-exec/`: executables cross-built on Linux and run on the target.
