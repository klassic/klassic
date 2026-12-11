# Klassic Rust Architecture

## Summary

Klassic is a Rust workspace with small crates for the language pipeline. The
root package builds the native `klassic` binary.
The native backend direction is tracked in
[`docs/native-backend-strategy.md`](native-backend-strategy.md): keep the direct
backend as the bootstrap path, while preserving a target/backend boundary for a
future optional LLVM backend.

```bash
cargo build
cargo test
cargo run -- -e "1 + 2"
```

## Pipeline

1. Source text
2. `klassic-span`: source files, spans, and diagnostics
3. `klassic-syntax`: lexer, parser, and AST
4. `klassic-rewrite`: placeholder desugaring and syntax normalization
5. `klassic-types`: type inference, records, typeclass constraints, and proof checks
6. `klassic-eval`: evaluator, modules, builtins, and REPL/session state
7. `klassic-native`: Linux x86_64 native compiler, x64 emitter, and ELF64 writer
8. Root binary: CLI argument handling and diagnostic presentation

## Crate Layout

### `klassic-span`
- Source file storage
- Byte spans
- Line/column mapping
- Human-readable diagnostics

### `klassic-syntax`
- Lexer
- Recursive-descent parser
- Untyped AST
- Functions, modules/imports, records, typeclass/instance declarations,
  theorem/trust/axiom declarations, collection literals, and type annotations

### `klassic-rewrite`
- Placeholder desugaring
- Syntax lowering / normalization

### `klassic-types`
- Types, schemes, substitutions, row-polymorphic records, constraints, and typed checks
- Immutable-binding generalization / instantiation
- Builtin and module signatures
- Nominal and structural record typing
- Contextual lambda checking for call arguments, including curried reducers
- Typeclass and higher-kinded constraints
- Theorem and trust-surface checks

### `klassic-eval`
- Parse -> rewrite -> typecheck -> evaluate wrapper
- Runtime values and evaluator
- Builtins, modules, records, typeclass dictionaries, and thread/file/dir helpers
- REPL/session state

### `klassic-native`
- Batch native compilation through `klassic build [--target linux-x86_64|x86_64-unknown-linux-gnu|macos-aarch64|aarch64-apple-darwin|windows-x86_64|x86_64-pc-windows-msvc|native] <file.kl> -o <output>`
- Reuses the Rust parser, rewrite pass, typechecker, and proof/trust analysis
- Emits target-native machine code directly; `LinuxX86_64`, `MacOsAArch64`, and `WindowsX86_64` are implemented
- Also emits ad-hoc-signed Mach-O arm64 executables for `aarch64-apple-darwin` (direct backend, growing subset)
- `WindowsX86_64` reuses the `LinuxX86_64` codegen backend (`DirectX86_64`) wholesale and only swaps the OS boundary (Win64 import-call shims) and container format (PE64)
- Carries an explicit `NativeTarget`; the implemented targets are `LinuxX86_64`, `MacOsAArch64`, and `WindowsX86_64`
- Keeps supported targets in a metadata registry containing the compact name,
  standard triple, architecture, direct-codegen backend, data layout,
  operating system, ABI, and executable format
- Exposes supported target names from the native target API so CLI help and
  target parsing stay aligned with the registry
- Resolves a per-compile native target context that pairs the selected target
  spec with its platform constants before entering codegen
- Keeps target-specific syscall numbers and OS constants such as fds, open
  modes, errno values, stat masks, clocks, mmap flags, and sendfile limits in a
  target-keyed platform constants registry; `TargetPlatform::syscall_number`
  panics for the Windows target as a deliberate tripwire (see below)
- Writes ELF64 executables (Linux x86_64), ad-hoc-signed Mach-O arm64 executables (Apple Silicon), and PE64 executables (Windows x86_64) directly without invoking `cc`, `as`, `ld`, Java, Scala, or the JVM
- Current native codegen covers the first vertical slice: integer and boolean
  expressions, string literal printing, `println` / `printlnError`, `assert`,
  curried `assertResult`, `if`, `while`, mutable integer/boolean locals,
  assignment, static integer-list `foreach` unrolling, top-level recursive
  integer functions, static and runtime integer-millisecond `sleep` via Linux `nanosleep`,
  zero-argument literal or lambda-value `stopwatch` via Linux `clock_gettime`, annotated
  boolean-returning / boolean-argument functions, queued `thread` bodies from
  literal or lambda-value jobs for the current native sample surface, simple unannotated
  integer/boolean return inference, stack-passed arguments beyond the first six
  integer/boolean native function parameters, call-site inlined unannotated
  pass-through and string-literal concatenation `def`s over runtime `String` /
  `List<String>` values even when only the return is annotated, annotated
  runtime `String` / `List<String>` parameters for scalar-returning recursive functions, including
  reentrant and self-calls staged before shared parameter buffers are updated,
  fixed-buffer annotated `String` / `List<String>` returns copied into call-site buffers, function
  value aliases, annotated supported record parameters and returns with staged
  record arguments and call-site return copies, including recursive
  runtime-record returns, static record fields, runtime `String` / `List<String>`,
  dynamic `Int` / `Boolean`, and nested runtime record fields, direct or method-style static-list
  `head` lookups including `tail` and `cons` chains, static `Map#get` / `.get`
  lookups with literal or folded static keys preserving those runtime return
  hints and record display paths, and runtime string/int/bool key
  lookups from static maps when the compatible values are strings, string lists,
  ints, booleans, supported static records, or non-string static lists, plus block, cleanup,
  and same-runtime-return conditional callees
  preserving those hints,
  immediate calls on conditional function values lowered to branch-local calls,
  pure conditional callable branches in immutable bindings or static aggregates
  lowered to synthesized branch-local-call lambdas for user callables and
  supported builtin function values with matching arity, with conditional
  builtin display metadata preserving selected-branch `<builtin:name>` output
  through printing, interpolation, string concatenation, and `toString`,
  including for returned callables and static aggregates in bound interpolation
  strings,
  top-level and inline lambda calls with the same annotated parameter matching,
  and top-level lambda bindings lowered as static functions or inlined at call
  sites when they capture mutable locals.
  Temporary stack pushes used while evaluating native call arguments are tracked
  alongside local slots, so nested argument expressions can allocate closure
  captures without overwriting saved argument values.
  Startup computes a stack floor from `getrlimit(RLIMIT_STACK)` (initial
  rsp minus the limit plus a 256 KiB margin) and every emitted function
  prologue probes rsp against it, so recursing past the stack reports
  `klassic: stack overflow` and exits 1 instead of dying on the guard
  page with a bare SIGSEGV. The probe is inert when the limit is
  unlimited (floor zero) and skipped entirely for programs that spawn
  threads, whose stacks live at unrelated addresses.
  `println` / `printlnError` stream simple
  string-concatenation and interpolation expressions directly until a heap string
  runtime is added. That streaming fast path is skipped when a fragment performs
  its own console output (a `println` reached directly or transitively through a
  called function): such concats / interpolations are materialized first so the
  nested output lands before the surrounding text, matching the evaluator instead
  of interleaving it. Interpolated strings can also be folded into static native
  values when all fragments resolve through immutable static bindings, including
  fragments with mutable block prefixes when their final values remain
  recoverable. A hole that assigns to a variable it also displays declines the
  fold (which would show the pre-mutation value) and runs through the runtime
  path so the displayed value reflects the mutation in order. Interpolation
  fragments that resolve to native runtime strings,
  or to dynamic native `Int` / `Boolean` values, produce fixed-buffer
  `RuntimeString` values. Because that fixed buffer and its offset cell are a
  single static slot per interpolation site, a hole that can re-enter the site
  (a call into a function that itself interpolates, including direct or mutual
  recursion) snapshots the in-progress prefix into a GC heap string, evaluates
  the hole, then restores the prefix and offset before appending the fragment;
  without that snapshot the inner build resets the offset to 0 and the outer
  resumed appending at the wrong position. Collection-literal holes keep their
  in-place short-circuit and never reach the snapshot path.
  Static string and integer list values can be bound with `val`; static string
  helpers, including `split` and `join`, are folded at compile time for native
  codegen, and static string concatenation can produce immutable static values
  from literals, static bindings, and static helper calls. Runtime string
  concatenation can also format dynamic native `Int` / `Boolean` operands into
  fixed-buffer runtime strings, and `toString` uses the same display path for
  dynamic native `Int` / `Boolean` values plus displayable static-native values
  that survive dynamic/effectful evaluation.
  Int `abs`, `int`, `floor`, and `ceil` are emitted directly. Static
  Double/Float literals and numeric helpers such as `double`, `sqrt`, `abs`,
  `floor`, and `ceil` are folded into printable native constants, with Float
  values kept at f32 precision for evaluator-matching display; helper arguments
  with mutable block prefixes can still be evaluated before recovering the final
  static numeric value. Static integer
  list literals, including simple constant arithmetic and bitwise elements, are
  stored in the native data section and support
  printing plus `size`, `isEmpty`, `contains`, `head`, `tail`, and static `cons` / `map` /
  `foldLeft`. Static non-integer lists live in a compile-time arena and support
  printing, `size`, `isEmpty`, `contains`, `head`, `tail`, `join`, and equality, plus static
  `foreach` unrolling, static `map` over static mappers, and static `foldLeft`
  over static numeric/string accumulator reducers. Static `cons` also covers
  generic static lists. Known Int-list `foreach` bindings are exposed as static
  facts inside the unrolled body, and Int-list `foldLeft` can produce static list
  accumulators. Immutable aliases to directly supported builtin functions, such
  as `val sub = substring`, are resolved back to their builtin call target during
  native codegen, and builtin function values keep evaluator-style
  `<builtin:name>` display when printed directly or inside static aggregates.
  Builtin values stored in static record fields or lists can also be called when
  the recovered arguments stay static. Mutable builtin aliases can be rebound to
  compatible builtin aliases on the straight-line static path.
  Static `if` expressions with recoverable boolean conditions
  can compile only the selected branch, preserving condition side effects before
  producing static native aggregate values, and simple mutable-loop effects are
  tracked for later static folds without folding the generated loop condition.
  Straight-line mutable static strings and generic static lists can be reassigned
  when the new value is also static; straight-line mutable function values can
  likewise be rebound to static lambda / `def` / builtin values. Dynamic `if`
  codegen compiles each branch against an isolated binding, virtual File/Dir,
  and queued-thread state, then merges only facts that are representably
  identical on both paths. Identical static aggregate returns, assignments, or
  virtual file contents can survive a runtime branch. Divergent string and
  runtime line-list branch results are materialized into shared fixed runtime
  buffers so the selected value can flow past the join, and divergent static
  string-list branches can join with each other or with runtime line-list
  branches through the same buffer. When neither branch directly yields a
  runtime line-list (both branches are static string-list literals), the
  join prefers the runtime-list buffer over the line-list buffer so
  downstream `map` / `foldLeft` callers can return non-string results
  through the runtime-list helper path. When the input source is itself a
  runtime line-list (for example, `FileInput#lines` joined with a static
  string list), `map` over the line list also accepts non-string scalar
  mapper bodies whose return type is provably `Int` or `Boolean`; the
  scalar-output path materializes the result into a fixed runtime list of
  back-to-back `i64` slots indexed at runtime.
  Divergent static list-like branches whose
  element types match (for example, two `Int` lists or two `String` lists of
  the same length) are also materialized through a runtime-list buffer so the
  joined value flows past the join. Divergent integer-list branches with
  different lengths share the same buffer with dynamic length tracking by
  padding the shorter branch's slots, so `[1, 2]` and `[3, 4, 5]` can join
  through one runtime list even though their lengths differ. The same buffer
  padding works for boolean-list and string-list branches whose lengths
  differ; padded scalar slots use a default value and padded string slots use
  an empty static string, both kept beyond the dynamic length the consumer
  observes. The branch shape detector and length predictor recognize `cons`
  and `tail` over static lists, so branches like `cons(99)([1, 2, 3])` versus
  `[4, 5]` and `tail([1, 2, 3])` versus `[40, 50, 60]` route through the same
  runtime-list buffer. The detector also accepts `map(...)(...)` calls and
  method-style `xs.map(f)` calls over static-list inputs, so
  `if(...) map([1, 2])(f) else map([3, 4, 5])(g)` and
  `if(...) [1, 2].map(f) else [10, 20, 30].map(g)` join through the runtime
  buffer using each branch's known input length. The same recognizer extends
  to `map(xs)(f)` and `xs.map(f)` over runtime-list inputs, so a runtime-list
  map result can be one branch of a dynamic if whose other branch is a static
  list literal. When one branch is a literal `null` and the other branch is
  list-like (static or runtime), the merge allocates the runtime-list buffer
  using the list branch's predicted length, sets the dynamic length to a
  sentinel of `-1` for the null branch, and answers `xs == null` /
  `null == xs` (and the `!=` variants) by checking the dynamic length for
  that sentinel; downstream operations (`size`, `head`, iteration) observe
  the actual length on the non-null path. Divergent static-set branches
  (`if(...) %(1, 2) else %(3, 4, 5)`) also merge through a runtime-list
  buffer that holds each branch's elements, with `size` / `Set#size` /
  `isEmpty` / `Set#isEmpty` / `contains` answering from the per-branch
  dynamic length and slot contents. `s.toList()` projects a static set's
  element vector into a fresh static list.
  Divergent static-map branches (any entry count, including
  `if(...) %["x": 1] else %["y": 2, "z": 3]`) also merge through a
  runtime-list buffer where keys and values alternate, with the buffer
  tagged so `Map#size` (and `size`) divide the dynamic length by 2 to
  return the entry count, and `Map#isEmpty` reuses the same length probe.
  The branch buffer padding uses a stride of 2 so the alternating
  key/value pattern survives even when one branch has fewer entries than
  the other. `Map#get` over a runtime map uses an unrolled linear search
  that compares each key slot (gated by the dynamic length so unused
  entries are skipped) and returns the corresponding value when matched,
  or zero/null/empty-string when not found, for static-string keys and
  scalar/string values. `Map#containsKey`, `Map#containsValue`, and
  `Map#get(...) == null` / `!= null` reuse the same unrolled search and
  cache the lookup needle in a fresh data slot so the comparison loop can
  reload the needle between iterations without losing it to register
  reuse. The two-argument method `m.getOrElse(k, d)` lowers to a
  temp-bound `{ val m' = m; val k' = k; if (m'.containsKey(k')) m'.get(k')
  else d }`, reusing the supported `containsKey` / `get` / `if` codegen
  while evaluating `m` and `k` exactly once. `m.keys()` / `m.values()`
  reuse the `__gc_smap_keys`/`__gc_smap_values` list builders for a runtime
  map and project a static map literal's compile-time entries into a fresh
  static list. `m.put(k, v)` builds a fresh static map from a static map's
  entries — updating an existing key in place or appending a new one — so
  the original map is untouched. `m.remove(k)`, `s.add(x)`, and `s.remove(x)`
  build a fresh static map/set the same way (a set add dedups), interning the
  filtered or extended entries, and `a.union(b)` / `a.intersect(b)` /
  `a.subtract(b)` combine two static sets — taking the receiver's element
  order as the base — into a fresh interned set. The kind tag also drives display: `println` and string
  interpolation emit `%(v1, v2, ...)` for runtime sets and
  `%[k: v, ...]` for runtime maps, matching the static-collection display
  rather than falling back to the bracketed list form.
  The per-element branch buffer also promotes static
  inner lists, static records, static maps, and static sets into runtime
  list / runtime record / kind-tagged runtime list buffers, so
  `[[1, 2], [3, 4]]` versus `[[5, 6]]`, `[#Pt(1, 2)]` versus `[#Pt(3, 4)]`,
  `[%["x": 1, "y": 2], %["z": 9]]` versus `[%["a": 100, "b": 200, "c": 300]]`,
  and `[%(1, 2), %(3, 4, 5)]` versus `[%(99)]` all join through the same
  runtime list of nested buffers. The
  per-position inner-length predictor pairs each outer-list position from
  both branches, takes the maximum inner length, and sizes the inner runtime
  list buffer accordingly, so `[[1, 2, 3], [4]]` and `[[5], [6, 7, 8]]` join
  even though their per-position inner lengths differ. When the outer
  branches have different lengths, the predictor falls back to the global
  maximum inner length so every padded outer slot can still hold either
  branch's longest inner list. The outer-list padding template also accepts
  static records, static int-lists, and static lists, so divergent
  record-list and nested-list branches with different outer lengths can use
  the same padding path. A separate global `deep_min_capacity` tracks the
  maximum capacity found anywhere in either branch's nested list, set, or
  map literals (counting map entries with the alternating key-value stride)
  and propagates uniformly to every nested level, so three-or-more-level
  nested list branches with mismatched deepest inner lengths (such as
  `[[[1, 2]]]` versus `[[[3, 4, 5]]]`), and lists of maps or sets with
  different inner sizes, all join through one padded buffer.
  Function values are merged by structural lambda equality or canonical builtin identity rather than
  raw label identity, so equivalent branch-local function values remain usable.
  When both dynamic branches return equivalent closures that capture branch-local
  mutable slots, their preserved stack depth must match and is carried across
  the join so later closure calls do not reuse the captured storage. Closure
  equality compares only captures that are actually referenced by the lambda
  body, which keeps returned records of equivalent closures mergeable even when
  their surrounding static environments contain unused branch-local names.
  Queued thread bodies use the same structural comparison and stack-depth rule,
  so equivalent branch-local thread captures can also survive a runtime `if`.
  Divergent aggregate / function mutation and divergent queued native threads
  remain compile-time errors. Divergent virtual file state is retained as an
  unknown path; later `FileInput#all` reads and existence/type checks use
  runtime syscalls instead of folding stale build-time facts.
  Logical `&&` and `||` keep normal short-circuit behavior
  and merge static facts conservatively across the skipped/executed RHS.
  Static `map`, `foldLeft`, fold-like three-stage curried calls, direct static
  typeclass methods, and List `bind` / `unit` calls support lambdas that can be
  folded into native constants or data sections. Mapper and reducer callables
  may also be placeholder-derived lambda aliases or top-level functions,
  including static functions that return lambda values, lambda bodies that call
  those returned static closures, and lambda fields that capture dictionary
  records in the typeclass dictionary-passing examples. Top-level lambda
  bindings and top-level `def` declarations are also kept as printable static
  function values. Static lambda values, including mutable aliases and rebinding
  cases, can also be called with runtime integer/boolean arguments by inlining
  the stored body and captured static environment. Non-identifier callees that
  evaluate to a static lambda or builtin function value preserve callee side
  effects before applying the returned callable, including side-effecting builtin
  values like `println`, `sleep`, `assert`, `thread`, and File/Dir helpers that
  update or inspect the native virtual file-system facts, plus string/list
  helpers such as `toUpperCase`, `split`, `join`, and `contains` when their
  arguments are runtime strings or runtime line lists. Supported curried helpers
  returned from effectful callee expressions, such as `assertResult`, `cons`,
  `contains`, `map`, imported `Set#contains`, and three-stage `foldLeft`, preserve
  those callee effects too. Collection and Map/Set helper builtin values such as
  `size`, `head`, `tail`, `isEmpty`, `contains`, `Map#get`, and
  `Set#contains` use the same static helper path when they are called through
  effectful value expressions. Runtime line-list values can also be compared
  against static string-list collection entries, and effectful query values that
  settle back to static values can still use static collection membership.
  Runtime record values copied from static map lookups can be compared
  structurally against static record entries through static list/set `contains`
  and map `containsValue`.
  Map literal `Map#get` / `.get` can return runtime native values from static
  or runtime keys after preserving map-entry and key effects, including
  variable-length runtime-list results selected from static or map-literal
  entries and nested record fields. Those variable-length labels keep helper
  iteration on the selected prefix for `contains`, `cons`, `foreach`, `map`,
  scalar/string/line-list/record `foldLeft`, runtime-list accumulator
  `foldLeft`, `join`, display, printing, and runtime-list equality.
  Static maps can lower `Map#get` / `.get` with runtime string/int/bool keys to
  native comparisons when the compatible values are uniformly string,
  string-list, int, boolean, supported static record, non-string static-list,
  `null`, or `()`, or when
  every compatible entry returns an equivalent static value, including the same callable value.
  A runtime key whose type has no compatible static keys returns static `null`.
  All-`null` compatible values also collapse to static `null`, because hits and
  misses are indistinguishable at the value level. Runtime misses among
  compatible keys report a native diagnostic when the selected value must be
  materialized, but direct `Map#get(...) == null` / `!= null` checks lower to
  key-match tests instead of materializing a dynamic tagged `null`.
  Immediate calls through runtime-key lookups of static callable maps, such as
  `Map#get(fns, key)(...)` and `fns.get(key)(...)`, dispatch to the selected
  lambda or builtin branch and merge the supported native return shapes.
  Runtime string/int/bool-key lookups over all-callable static maps can also be
  stored in immutable values, called later, and formatted through printing,
  interpolation, string concatenation, or `toString` with the same branch
  dispatch; equality involving these function values keeps the evaluator's
  always-false function comparison semantics. Recursive functions can capture
  bound callable dispatch values whose selector and candidates do not depend on
  the recursive function frame.
  Lambdas also remember the native stack slots for captured runtime bindings;
  when a block, inline lambda, or call-site inlined function returns such a
  lambda, the captured slots are kept alive so block/function-local mutable
  closure state survives across repeated calls. Static
  records/lists/maps/sets are checked recursively for returned closures, so
  multiple closures stored in a returned record can share the same captured
  mutable slot. Queued native `thread` bodies carry the same runtime capture
  metadata, allowing block-local mutable state to survive until queued thread
  bodies are emitted and run. `thread` itself can queue zero-argument lambda
  values as well as literal lambdas. Functions or static lambdas whose bodies queue
  threads directly or through immutable aliases are compiled on the caller's
  effectful path so queued bodies are attached to the current native execution
  stream rather than to the later function-emission pass or a static fold.
  Recursive functions that would otherwise require unsupported call-site
  inlining are still allowed to fold when called with static arguments, covering
  pure helpers over static lists, including `cons`-built list returns and static
  callable arguments, without entering the emitted recursive ABI path.
  Non-recursive top-level `def` declarations that close over top-level bindings
  are call-site inlined; recursive `def` declarations can still capture immutable
  static top-level values, builtin aliases, static lambda values, and immutable
  runtime string / line-list / selected-length runtime-list / runtime-record
  bindings by rebinding them inside the emitted function frame. Capturing a
  top-level `mutable` binding from a recursive (out-of-line) function is refused
  with a clean diagnostic rather than compiled: such a global lives in the
  top-level frame's slot, which the callee frame cannot address, so rebinding it
  would snapshot a stale value and discard writes. The non-recursive case is
  inlined and reaches the real slot, so it keeps working. Direct calls and value aliases for
  user-defined functions shadow same-named native builtins.
  A closure created inside a `foreach`/`while` body captures a loop-controlled
  or loop-body-local binding by frame-relative stack slot, not by value: a
  compile-time-unrolled foreach reuses that slot on every iteration once the
  iteration's scope is popped, and a `while` loop (or a runtime-length
  foreach) compiles its body once and shares the single slot across every
  runtime iteration. That is invisible as long as the closure is only called
  within the iteration that created it, but assigning it -- directly, or
  nested in a list/record/map/set -- into a binding that outlives every
  currently-open loop lets it later read whatever the slot happens to hold
  instead of the value it captured, so such an assignment is refused with a
  clean diagnostic rather than compiled. The check only counts a capture the
  closure body actually reads as a free variable, so a closure that merely
  happens to be compiled alongside an unrelated loop-scoped binding (e.g. it
  only reads a pre-loop `val`) still escapes cleanly, and a closure called
  within the same iteration (directly or via a helper) never triggers it
  since the slot is still live at that point.
  Immutable aliases to curried helpers such as `assertResult`, `cons`, `map`,
  and `foldLeft` resolve through the same native special-call paths as direct
  helper calls.
  Direct inline lambda calls are compiled at the call site when their arguments
  are runtime integer/boolean values, and impure lambda bodies are kept on the
  runtime path instead of being folded into static constants. Static record
  lambda methods also preserve effectful receivers and arguments when their
  final values remain static. Static lambda values returned from functions can
  be bound and called when captures and arguments are statically recoverable;
  unannotated functions that return runtime-capturing lambdas are inlined at the
  call site so their captured local slots stay alive after the function returns.
  When an enclosing lambda parameter is bound to a static constant during such
  inline lowering, an inner returned closure captures it by that static value
  rather than a frame-relative runtime slot: the parameter is immutable, and a
  runtime capture would both fail to survive the closure escaping its frame and
  shadow the correct value, so a parameter shadowing an outer `val` of the same
  name no longer makes the closure read the outer binding. Mutable captures keep
  their live runtime slot.
  Static `if` values, static binary folds, and
  static call folds use the same purity gate before native folding, and
  dynamic-control assignments invalidate static facts for runtime integer/boolean
  locals. Call-body folding is budgeted per top-level attempt: a fuel
  tank (1024 body evaluations, refilled at depth zero) bounds total
  fold time even when sibling strategies re-evaluate the same subtree,
  and a 128-level nesting cap bounds the compiler's own stack; a fold
  that exhausts either budget compiles to regular runtime code, so a
  deep recursive call like `down(200000)` neither overflows the
  compiler's stack nor hangs it. Numeric Float/Double binary expressions and string concatenation can
  still preserve mutable block-prefix effects when their operands ultimately
  yield static values.
  Static equality and `assertResult` over aggregates preserve effectful
  expected/actual expressions while comparing recovered static values, including
  compact Int-list values against generic static lists of Ints and
  side-effecting mixed numeric comparisons whose final values are recoverable.
  User-visible equality treats function and builtin-function values like the
  evaluator does: they compare false even when their native static
  representation is identical. Dynamic branch merging keeps a separate
  structural comparison for closures and builtin function values. Failing
  native `ToDo`, `assert`, `assertResult`, empty-list `head`, negative `sleep`,
  negative string-helper index/count paths, FileOutput open/write syscall
  failures, runtime `Dir#copy` source/target/copy failures, and Dir
  mkdir/delete/move syscall failures write evaluator-style
  source-located diagnostics to stderr before exiting non-zero. Failing
  `assertResult` messages reuse the dynamic print path for conditional builtin
  callable displays. Cleanup expressions preserve
  their body result while still emitting cleanup effects.
  Recoverably false `while` conditions emit their condition effects and skip the
  body, so unreachable native-unsupported constructs do not block compilation.
  Dynamic `while` loops that cannot be simulated to completion also invalidate
  static facts for locals assigned in their condition or body before later
  native folds run. Runtime-list locals assigned in those loops are copied into
  mutable selected-length storage before the loop begins, allowing assignments
  to update the visible list length within the materialized capacity.
  Static-list `foreach` (over `StaticIntList` or `StaticList`) also pre-grows
  any mutable runtime-list bindings assigned in its body by the iterable's
  length, so loops that cons each iteration's value onto a mutable list, such
  as `mutable acc: List<Int> = []; foreach(x in xs) { acc = cons(x)(acc) }`,
  fit within the materialized capacity even when the body's `if` arms differ
  in resulting length. `while` loops also pre-grow such mutable bindings by
  the predicted iteration count when the condition is `counter < N` or
  `counter <= N` over a static counter, falling back to a generous default
  cap when the bound cannot be predicted; the runtime-list assignment path
  then truncates oversized cons sources to the buffer capacity using a
  reverse-direction copy so in-place prepends preserve the prior contents.
  When the materialized list starts empty the predictor scans the body for
  `name = cons(head)(name)` and infers the slot kind (`Int`, `Boolean`, or a
  runtime string scratch) from the head expression, so an empty
  `mutable strs: List<String> = []` grows correctly when the body conses
  string values. Runtime int-to-string concatenation also resets its scratch
  buffer offset before each call so loop bodies see the fresh per-iteration
  digit rendering rather than appending to the prior iteration's trailing
  bytes.
  Static-list `map` and `foldLeft` can unroll lambdas with mutable prefix
  effects when their final result expression is still statically recoverable;
  method-style `xs.map(f)` and `xs.foldLeft(initial, reducer)` use the same path.
  When the mapper or reducer lambda's body references a dynamic captured
  local (its result is not statically recoverable for at least one element),
  static-list `map` and `foldLeft` lower each element into a runtime list
  buffer and call the lambda per element through the runtime-list helper
  path, so `map([10, 20, 30])((x) => x + n)` with a dynamic `n`,
  `map(["alpha", "beta"])((s) => s + suffix)` with a dynamic `suffix`, and
  `foldLeft([1, 2, 3])(0)((acc, x) => acc + x * n)` with a dynamic `n` work
  in native builds. The dynamic-capture detector is transitive across
  user-defined function calls, so `def addN(x) = x + n; map(xs)(addN)` and
  `foldLeft(xs)(0)((acc, x) => addN(x) + acc)` are both routed through the
  runtime path when `n` is dynamic.
  Static string/Map/Set helper calls may still fold their final helper result
  after emitting impure argument blocks, when those resulting argument values
  are statically recoverable.
  Static `join`, FileInput/FileOutput helpers, and Dir helpers use the same
  side-effect-preserving argument recovery for static paths/content/lists.
  Builtin module aliases, selective imports, and aliased helper values resolve
  to the same native helper paths, so `import Map as M`, `import Map.{size}`, and
  `val readAll = FI#readAll` work in native builds.
  Static `cons` construction and static list/map/set/record literals use that
  argument recovery rule too. When the head argument cannot be folded to a
  static value but the tail is a static list-like, native `cons` promotes the
  tail to a runtime list, prepends the runtime head, and returns a
  dynamic-length runtime list, so calls like `cons(n)([1, 2, 3])` with a
  dynamic `n` lower without folding away head-side effects.
  Static nominal and structural records,
  static map literals, and static set literals with static contents support
  construction, printing, nesting, static map/set helper calls, and equality
  through `assertResult`; records also support field selection, fixed-buffer
  runtime `String` / `List<String>`, dynamic `Int` / `Boolean`, and nested runtime
  record fields, compatible record equality and runtime string display for those fields,
  dynamic `if` merging for compatible runtime record branch results, mutable
  runtime record assignments from runtime or supported static initializers,
  annotated record function parameters/returns over the same field storage,
  runtime line-list `foldLeft` record accumulators, and
  static lambda method fields.
  Direct `head` over list literals can return runtime native values while
  preserving every list element's evaluation effects.
  Direct `tail` over list literals can return runtime line-list values from
  runtime string elements, or runtime-list values for non-string tails, on the
  same evaluated-elements path.
  Literal `contains` / `containsKey` / `containsValue` selectors can compare
  runtime native values directly without materializing a first-class runtime
  collection.
  Literal list/map/set `size` and list/map/set `isEmpty` selectors preserve
  effects and return collection cardinality or emptiness on the same path;
  set literal `size` counts only distinct runtime values.
  List literal `foreach` can unroll over runtime native values after evaluating
  all elements before the body.
  List literal `map` can unroll over runtime native values into runtime
  line-list results when every mapper result is string-compatible, or
  runtime-list results for non-string mapper outputs.
  List literal `join` can join runtime string values into a runtime string on
  the same evaluated-elements path.
  List literal display / `toString` can render supported runtime native values
  into a runtime string.
  List literal `foldLeft` can reduce those values into native scalar, string,
  line-list, runtime-list, or record accumulators.
  Map literal `Map#get` / `.get` can select runtime native values from static or
  runtime keys on the same evaluated-entry path, including runtime-list results
  whose selected length is tracked at runtime.
  Static file input/output helpers for static paths are supported
  with Linux syscalls and compile-time virtual file tracking; `FileOutput#write`
  / `FileOutput#append` can also write fixed-buffer runtime string content.
  Static-path `FileInput#open` callback bodies and callable callback values bind
  the stream path before normal native compilation, allowing them to return
  supported runtime values as well as folded static values.
  Paths whose contents become unknown through runtime writes or dynamic branches
  fall back to runtime `FileInput#all`, `FileInput#lines` / `readLines`,
  `FileOutput#exists`, `Dir#exists`, `Dir#isFile`, `Dir#isDirectory`,
  `Dir#list`, and `Dir#listFull` syscalls.
  Runtime string values can also
  be copied into NUL-terminated syscall path buffers for `FileInput#all` and
  direct file-input printing. `FileInput#open` callbacks with runtime paths bind
  the stream parameter as a runtime string, so callback bodies and callable
  callback values can return it or pass it through supported runtime string and
  file helpers such as `readAll`, `readLines`, `length`, and `cleanup`.
  Mutable runtime string and line-list bindings copy assignments into fixed
  buffers, allowing loop-carried string accumulators, line-list cursors, and
  closures that observe later assignments.
  Direct printing or immutable printable bindings of `FileInput#lines` / `readLines`
  are also supported, with `size`, `isEmpty`, `head`, `tail`,
  `cons`, inline or aliased-lambda and builtin-function-value `map` producing
  string line lists,
  String/Int/Bool/Null/Unit/List<String>-accumulator direct or method-style `foldLeft` with inline or aliased reducers, `join`,
  `split` / `join` with static or runtime string delimiters on runtime strings,
  runtime `foreach`, and
  equality / `assertResult` support
  against static string lists or other runtime line lists, plus
  `FileOutput#writeLines` write-back for runtime line lists,
  `FileOutput#write` / `append` / `writeLines` / `exists`, and
  `FileOutput#delete`, plus `Dir#mkdir` / `mkdirs` / `delete` / `copy` /
  `move` and `Dir#exists` / `isFile` / `isDirectory` / `list` / `listFull`.
  Runtime directory listings are represented as runtime line lists and sorted to
  match static/evaluator directory listing order.
  Direct
  `println(FileInput#all(path))` / `println(FileInput#readAll(path))` streams
  runtime file content without requiring the file to exist at native build time.
  Immutable runtime `FileInput#all(path)` / `readAll(path)` bindings can be
  printed or concatenated through a fixed native string buffer, compared with
  `==` / `!=` or `assertResult`, and queried with `isEmptyString` / `length`;
  method-style `toString`, `substring` / `at` with static or runtime integer
  indexes, ASCII-whitespace `trim` / `trimLeft` / `trimRight`, `repeat` with
  static or runtime integer counts,
  ASCII `toLowerCase` / `toUpperCase`,
  simple `matches` with static or runtime patterns, first-occurrence `replace`
  with static or runtime literal operands, all-occurrence `replaceAll` with
  static or runtime pattern and replacement strings, UTF-8 `reverse`,
  `startsWith`, `endsWith`, method-style `contains`, `indexOf`, and
  `lastIndexOf` are also supported. Oversized results fail with
  source-located runtime diagnostics. `FileInput#open`
  callback folding preserves mutable callback effects when final values remain
  statically recoverable. `Dir#current()` emits runtime `getcwd` and returns a
  runtime string so generated executables observe their execution cwd.
  `Dir#home()` reads runtime `HOME`, while `Dir#temp()` reads runtime `TMPDIR`
  with `/tmp` as its Linux fallback.
  `CommandLine#args()` reads the generated executable's argv at runtime,
  excludes argv[0], and exposes the result as a runtime line list for direct,
  unqualified, aliased-helper, and function-local native calls.
  `Process#exit(code)` evaluates its code argument and emits the Linux process
  exit syscall, giving generated native CLI tools explicit status codes. Static
  strings also route `substring` / `at` through the runtime slice emitter when
  the index expressions are mutable or otherwise dynamic integers, and static
  string `split` plus static string-list `join` accept runtime string
  delimiters through the same runtime string buffer path. Static
  first-occurrence `replace` can also use runtime string pattern and replacement
  operands, and static `repeat` accepts runtime integer counts.
  `StandardInput#all()` / `stdin()` read stdin into a fixed-buffer runtime
  string, and `StandardInput#lines()` / `stdinLines()` expose stdin through the
  runtime line-list representation shared with file and argv helpers. Static
  `Environment#vars()` / `env()` expose the generated executable's environment
  as `KEY=VALUE` runtime line-list entries for direct, aliased-helper, and
  generated-function native calls. `Environment#get(name)` / `getEnv(name)` and
  `Environment#exists(name)` / `hasEnv(name)` scan that same saved envp table for
  direct variable lookup and existence checks with static or runtime string keys.
  Static
  `Dir` helpers cover existence/type checks, mkdir/mkdirs, list/listFull,
  delete, copy, and move on static paths. Static `null` is available for
  immutable bindings, printing, equality, and `Map#get` misses. `()` is
  available for immutable bindings, printing, static string concatenation,
  equality, and `assertResult`. Native
  `assertResult` covers integers, booleans, static strings, static integer
  lists, static records, static maps, static sets, static nulls, and unit.
  Ordinary `==` / `!=` covers runtime integers/booleans and static aggregate
  values. `ToDo()` emits the evaluator-compatible native runtime failure text.
  Monomorphic `enum` declarations, variant constructors, and postfix
  `match` are lowered (after type checking, before codegen) onto the
  existing `__gc_*` heap primitives: an enum value is a
  `__gc_record(1 + fields)` whose slot 0 holds the boxed variant tag and
  whose remaining slots hold boxed integer / boolean payloads (booleans as
  0/1), GC heap-string payloads, or directly-stored nested-enum pointers,
  so the collector traces every slot as a pointer. String payloads merge
  through `compile_if`'s heap-string branch path (both arms are coerced to
  heap strings into a rooted slot) and compare against string literals via
  heap-string equality coercion.
  `match` becomes a chain of `if` tests with short-circuited tag checks
  guarding payload reads, supporting nested constructor patterns,
  integer/string literal and variable/wildcard patterns, and guards;
  literal/variable `match` over non-enum scrutinees lowers the same way,
  and a fully non-matching scrutinee aborts through `__match_fail()`.
  Enum **values** also display like the evaluator: `println` / `toString`
  / string interpolation of an enum format it as `Variant(field, ...)`
  (strings unquoted, nullary variants bare, nested enums recursing) by
  emitting a shape-driven formatting routine — monomorphic shapes are
  carried from the lowering pass and generic shapes from the
  `ConcreteEnumShape` side-table — rather than printing the raw heap
  pointer.
  Enums are real nominal types in `klassic-types` now: a declaration
  registers an `EnumSchema` (type parameters + per-variant field types)
  and declares each constructor as a polymorphic function into
  `Type::Enum(name, args)` — quantified positions are fresh inference
  variables, not `Type::Generic` (which unification treats as
  dynamic-like and would let payload constraints evaporate). `match`
  pins the scrutinee to the pattern's enum at fresh type arguments and
  types payload bindings at the instantiated field types, so
  `takeInt(Full("oops"))` against `Box<Int>` is a call-site type error
  and `case Full(v) => v + 1` knows `v : Int`. Annotations reach the
  checker as `Named` / applied `Named` and normalize to `Type::Enum`
  inside `resolve`. Every type walker (free-variable collection,
  instantiation, generic substitution, var renumbering, occurs check)
  descends through enum type arguments — missing any one of them
  silently desynchronizes quantification from instantiation. Native
  codegen's shape compatibility check remains as a backstop.
  Generic enums with scalar payloads compile by per-instantiation
  specialization at codegen time: a generic `enum` declaration is
  registered (variant tags + each field classified as a fixed repr or a
  type parameter), a construction projects each argument's `NativeValue`
  to a field repr and records the instance's concrete shape on the bound
  slot, and a `match` reads payloads through that shape — reusing the same
  `en_build_construct` / `en_build_match` lowering as monomorphic enums,
  so the heap layout is byte-identical. String and bool payloads are
  carried the same way: the constructor argument's `NativeValue` resolves
  the type parameter to a string / bool repr, the recorded shape rides
  through `val` bindings (and into function parameters) so the matcher
  reads the payload with the right boxing. A value constructed only from a
  nullary variant (`None`) cannot fix its type parameter, so matching it
  with a non-integer result reports a clean type error rather than
  miscompiling. Nested generic enums (`Some(Some(7))`) also compile: the
  per-instance shape is recursive, so each `EnumField` payload records the
  shape of the enum it points to, the outer construction captures the
  inner value's shape, and a nested constructor pattern descends into it
  with the inner instantiation's reprs (verified at two and three levels).
  Because the shape rides on the value rather than the declaration, one
  program may instantiate the same generic enum at several types (and use
  several generic enums) without interference — each inlined call site
  resolves its own reprs. Generic enums whose payload is an applied
  generic (`List<a>` / a record)
  remain unsupported and keep their compile-time diagnostics.
  Functions whose parameter or return annotations name a lowered
  monomorphic enum use a per-frame by-pointer calling convention: the
  enum's `__gc_record` pointer travels as a qword in the System V
  argument registers (or the caller stack-push convention past six)
  alongside scalars, the caller pins each evaluated heap argument in
  the GC root table while later arguments evaluate (unpinning just
  before the call), and the callee prologue spills pointer arguments
  to frame slots that it registers on the GC shadow stack — after all
  argument registers are spilled, because the shadow push clobbers
  rcx/r8/r9 — and pops again before returning. That makes recursive
  functions over monomorphic enum arguments, and enum-returning
  recursion, compile and run.
  Annotated `String` parameters and returns ride the same by-pointer
  convention as GC heap strings (`[i64 byte_len][bytes]`), retiring
  the fixed 64KB scratch-buffer convention at function boundaries:
  every recursion frame owns its own string, and strings larger than
  64KB cross calls. Static and fixed-buffer arguments are lifted onto
  the heap at the call site; consumers inside bodies either handle
  heap strings directly (`length` counts UTF-8 characters in place,
  `isEmptyString` reads the length prefix, `assertResult` and `==`
  compare through the heap-string equality, and the slicing emitters
  behind `substring` / `at` read a heap input in place from a rooted
  slot — only the slice *result* still lands in a fixed buffer, so a
  result over 64KB is the remaining cap) or materialize into a fresh
  fixed buffer transitionally (`String#parseInt`, where an input past
  64KB cannot be a number anyway). The
  every evaluated heap argument is spilled into a shadow-tracked stack
  slot for the rest of the argument evaluation, so the GC shadow stack
  is the collector's sole root source (there is no separate pin table).
  The GC tables (shadow stack, mark worklist) are sized so deep
  recursion with per-frame heap values runs thousands of frames before
  the clean overflow abort. The tables come from one anonymous mmap at
  startup (mmap memory is zero-filled, their required initial state);
  only a base-pointer qword per table lives in .data, so the table
  zeros never land in the emitted binary — a trivial executable is a
  few tens of KB. The object heap is a separate up-front 64 MiB
  reservation of 512 x 128 KiB regions: objects bump-allocate within
  the current region, a full-dead region is reclaimed whole onto a
  free-region pool (an oversized object takes a contiguous region run),
  and a soft budget — 8 regions initially, doubling on allocation stall
  up to 512 — bounds how many regions the mutator touches before a
  collection. A reclaimed region is zeroed on reuse so an object's
  padding qwords (walked by the mark trace) read as null.
  Annotations naming a *fully-applied* generic enum (`Option<Int>`,
  `Option<String>`, `Option<Option<Int>>`) ride the same ABI: the
  annotation text alone fixes every type parameter, so the parameter's
  concrete shape is derived at predeclaration time and bound to the
  spilled slot in the prologue — no call-site shape tracking, hence
  recursion works. A return annotation of that form publishes the
  shape at each call site, so matching directly on a call's result
  works too, and a generic `match` whose scrutinee is any expression
  that published a shape (a fresh construction or such a call) now
  binds it to a scoped temp instead of demanding an identifier. The
  caller checks a tracked argument shape against the parameter's
  annotation-derived shape where both are resolved and rejects
  mismatches (`Some("x")` into `Option<Int>`) at compile time.
  Generic-enum constructions also evaluate their argument temps in a
  dedicated scope now: the slots used to outlive the construct, and
  an enclosing expression with operands spilled on the machine stack
  (a binary op's lhs) popped a temp instead of its operand once the
  construct appeared as a by-pointer call argument. Self-referential
  generic enums (`enum MyList<a> { case Cons(h: a, t: MyList<a>);
  case Nil }`) register too: an applied-generic field annotation
  classifies as a heap-pointer field whose nested shape is not tracked
  through the field — a deep pattern into it is diagnosed — because
  recursive traversals re-attach the concrete shape through the
  function parameter's annotation on every frame. The annotation
  scanner in `klassic-syntax` tracks angle-bracket depth alongside
  parentheses, so multi-parameter applied annotations
  (`Result<Int, String>`, `Map<String, Int>`) parse — a comma inside
  `<...>` previously terminated the annotation.
  A pattern variable binding an enum-typed payload whose nested shape
  is tracked (`case Some(inner) => inner match { ... }`) wraps its
  field read in a synthesized `__enum_shape_hint(value, id)` call;
  codegen compiles the value and publishes the indexed shape as
  pending, so the binding's slot records the payload's shape and a
  later `match` on the bound name resolves. Enum String payloads (GC
  heap strings) materialize into the fixed runtime-string buffer when
  passed to a String-annotated parameter or returned through a String
  return annotation, instead of rejecting the call. Recursion over
  generic parameters *without* a concrete annotation (true
  per-call-site monomorphization) remains diagnosed.
  Imports of the plain-Klassic `std.*` modules are inlined before type
  checking: the imported module's declarations are spliced between the
  bundled prelude and the user program (native name resolution is
  order-sensitive, and the modules call prelude helpers), the import node
  is dropped, and lazy codegen only emits the functions actually called.
  Because every module's declarations share one flat translation unit,
  each inlined module's free `def`s are name-mangled to
  `__mod_<path>_<name>` and references are rewritten scope-aware (local
  bindings shadow, so they are never mangled), so same-named but
  differently-typed free functions across modules — user or `std.*` —
  no longer collide (#449). Selective and bulk imports resolve to the
  mangled name; aliased imports (`import std.x as M`) collapse their
  `M.func` access to the target module's mangled name. A selective
  `import a.{x}` of a name the module does not export is rejected before
  splicing with the same `module `a` has no member `x`` diagnostic the
  evaluator gives — the export set mirrors the evaluator's root value
  bindings (free defs, top-level `val`s, enum constructors), so the unknown
  member is no longer silently dropped into an accepted build. The ADT-backed
  modules (`std.option` / `std.result`)
  now inline as well, on top of the generic-enum specialization above:
  their constructors (`some` / `ok`), consumers (`getOrElse` / `unwrapOr`
  / `isSome` / `isErr`) and method-style extensions compile to native.
  Helpers that *return* a freshly constructed generic enum through a
  `match` (`map` / `flatMap` / `orElse`) work too:
  a generic-enum shape produced inside a branch is captured per branch and
  the `if` lowering publishes the merged shape of its two branches, so the
  joined value carries it to its binding. The merge prefers a resolved
  field repr over a defaulted one (a defaulted field is only ever read in a
  tag-guarded dead arm, so trusting the resolved branch is sound), letting
  a string-payload `map` read back as a string rather than the
  `None` arm's defaulted scalar. Import discovery is transitive: a module
  imported only from inside another inlined module (`std.result` imports
  `std.option`) is found by a worklist over the parsed modules and spliced
  too, and the spliced modules are ordered so each module's imports precede
  it — a dependency's bare `val` (such as `std.option`'s `none`) must be
  declared before the dependent references it. A chained enum extension
  method that converts to a different enum (`Result.toOption` yields an
  `Option`) is dispatched against its own return enum rather than the
  receiver's: the extension function's body is read for the enum it
  produces, resolving constructor-alias helpers (`some` / `none` / `ok` /
  `err`) through a one-pass `def` / `val` -> enum map, so a following
  `getOrElse` routes to the right type.

  A portable C backend (roadmap PR 9 / PR 10) lives behind
  `--backend c`: `klassic --backend c build program.kl -o program.c`
  emits one C99 translation unit for a growing subset — `Int` /
  `Double` / `Bool` / `String` values, arithmetic / comparison /
  logical operators, string concatenation / equality / `length` /
  `substring` / `at` / `toString`, `val` / `mutable` / assignment,
  `if` / `while`, `println`, and annotated top-level `def`s including
  recursion. Strings are `KStr` values served by the `klassic_rt_*`
  C-ABI shims in `klassic-runtime` (built as `libklassic_runtime.a`
  and bundled with releases); the shims are written against Rust
  `str` exactly like the evaluator's builtins, so semantics match by
  construction, and the root-stack ABI is already reserved for the
  future collector. An output name not ending in `.c` makes the CLI
  find the system C compiler and link the runtime automatically — the
  macOS native-binary path (no Mach-O direct emission, per the
  roadmap). Anything outside the subset is a source-located
  diagnostic, never wrong code, and the direct ELF path is untouched.
  The emitter is `crates/klassic-native/src/cbackend.rs`. On hosts
  with no direct native backend (macOS today), a target-less
  `klassic build` routes through this C path automatically — the
  v0.2.0 behavior of silently cross-emitting a Linux ELF the host
  could not execute was a bug; an explicit `--target` still selects a
  cross build.

  A direct AArch64 backend for `aarch64-apple-darwin` lives in
  `crates/klassic-native/src/aarch64.rs` (A64 instruction encoding and
  codegen) and `crates/klassic-native/src/macho.rs` (the Mach-O arm64
  executable writer). Like the ELF path it needs no external
  toolchain: the generated code talks to the kernel via `svc #0x80`
  (Darwin syscall numbers in `x16`), and the writer embeds the ad-hoc
  code signature — a SHA-256 CodeDirectory computed in-process — that
  the Apple Silicon kernel demands before executing any arm64
  binary. Code is
  position-independent (`adrp`+`add` data addressing) because the
  kernel slides `MH_PIE` images. One Darwin reality check learned on
  first contact: the kernel rejects fully static `LC_UNIXTHREAD`
  arm64 mains with EBADEXEC, so the image is dyld-linked
  (`MH_DYLDLINK` + `LC_LOAD_DYLINKER` + `LC_MAIN`, plus the empty
  `LC_SYMTAB`/`LC_DYSYMTAB` pair dyld dereferences) even though the
  generated code imports nothing. The backend starts from the same
  kind of small vertical slice the x86_64 backend grew from. The
  current subset: Int/Bool/String expressions (arithmetic with an
  evaluator-matching division-by-zero abort, comparisons,
  short-circuit logic, heap string concatenation off an x19/x20
  bump allocator the kernel feeds via mmap), `val`/`mutable` locals
  addressed off a frame pointer, `if`/`while`, annotated `def`s as
  real AAPCS64 functions with per-frame recursion, the string
  builtins (length/substring/at/toString/isEmptyString with
  evaluator clamping semantics), monomorphic enums and `match`
  (riding the shared `desugar_enums` lowering — the emitter just
  implements its `__gc_*` primitive surface), cons lists (curried
  `cons`, head/tail/isEmpty/size, list-typed recursion the x86_64
  backend still rejects), records (nominal and structural, nested
  field access), and evaluator-format `println` for all of the
  above. Unsupported constructs fail with source-located
  diagnostics. `--target
  aarch64-apple-darwin` selects it from any host (cross builds work).
  A target-less `build` compiles for the detected host — Apple
  Silicon defaults to this backend and falls back to the portable C
  backend for programs outside the direct subset; Linux x86_64 keeps
  the full-featured direct ELF backend with no fallback.

  M11 (issue #538) adds `Cond::Cc` (carry clear), the AArch64
  condition Darwin's `svc #0x80` sets on syscall success — the mirror
  image of Linux's negative-rax convention. `Dir#exists` /
  `FileOutput#exists` are its first user: `access(path, F_OK)`
  followed by `cset x0, cc` turns the syscall's carry flag directly
  into the `Bool` result, no branch needed. `Cond::Cs` (carry set /
  failure) and an abort-on-failure helper are still deferred to
  whichever later milestone first needs to bail out of a failed
  syscall (M14 file I/O, M15 dir ops), to avoid dead-code churn.

  M12 (issue #538) desugars `#{...}` string interpolation: `Expr::
  StringInterpolation`'s parts fold left to right through the
  existing `emit_str_concat`, converting each hole's value to `Str`
  first via `emit_int_to_str`/`emit_bool_to_str` (a hole that's
  already a `Str` needs no conversion). Aarch64 strings are exact-size
  heap objects, so unlike the x86_64 backend's fixed-buffer
  interpolation path there's no capacity to track — every
  intermediate concat result is a fresh, correctly-sized allocation.
  A nested interpolation or an enum/record/list hole is deferred with
  a source-located diagnostic rather than guessed at.

  M13 (issue #538, first slice) adds `toUpperCase`/`toLowerCase`
  (ASCII-only case shift, matching the x86_64 backend's accepted
  precedent -- no full Unicode case tables), UTF-8-aware `reverse`
  (scans backward to find each character's start byte, top bits != 2
  once shifted right 6, then copies that character's bytes forward
  into the output at the current write cursor -- characters are
  discovered in reverse order, so writing them in discovery order
  reverses the string), `startsWith`/`endsWith` (length-gated byte
  comparison), and ASCII-only `trim`/`trimLeft`/`trimRight`. All of
  these allocate a fresh, exact-size heap string via `emit_alloc`
  rather than writing into a fixed-capacity scratch buffer, so there's
  no capacity limit to enforce. Two new `Assembler` primitives back
  this: `ldrb_reg_offset`/`strb_reg_offset` (register-offset byte
  load/store, the same size-field flip from `ldr_reg_offset` that
  `ldrb_post_increment` already applies to `ldr_post_increment`) and
  `is_ascii_whitespace_into` (tests a byte against the same
  space/tab/LF/CR/VT/FF set as the x86_64 backend's
  `emit_jump_if_ascii_whitespace`). One bug caught by macOS CI's own
  execution test: an early version of `trim` computed the result
  slice's start pointer into a scratch register *before* calling
  `emit_alloc`, whose heap-grow path only preserves `x0`-`x5` across
  the mmap it performs -- once a program trimmed enough strings to
  fill the bump allocator's 64 MiB segment and a grow actually fired,
  that pointer was silently clobbered (`SIGSEGV`). Fixed by saving the
  value across the call via push/pop and deferring the pointer
  computation until after `emit_alloc` returns; a regression test
  sized to force an actual heap-grow (100,000 `trim` calls on a
  1000-byte string) guards against a repeat.

  M13 slice 2 (issue #538) adds `join`: two passes over the cons-list
  (walk once to total element byte lengths and count them, so the
  separator's contribution is known before allocating; walk again,
  copying each element into a single exact-size allocation with the
  separator interspersed between elements). This is the first M13
  routine to walk a cons-list rather than operate on a single string.
  `replaceAll` (M13's remaining slice, added later in issue #538 --
  literal non-overlapping substring replacement; deliberately not the
  evaluator's `"[0-9]"` pseudo-regex special case, and an empty
  pattern aborts rather than replicating Rust's `str::replace("")`
  between-every-character semantics, both explicit scope reductions
  from x86_64 parity) needed the same six fixed values live
  simultaneously across a two-pass count-then-copy algorithm that
  stalled an earlier attempt at this routine (byte-base pointers and
  lengths for input/pattern/replacement) -- more than the register
  file holds without a deliberate spill scheme. Rather than spill to
  individual stack slots, this writes all six values once into a
  single 48-byte scratch heap object right after computing them, then
  re-loads whichever value is needed from it by a fixed byte offset
  wherever it's needed later, so only one pointer (to that object)
  has to stay resident in a register across each subsequent
  `emit_alloc` call, the same one-value-survives-the-call discipline
  every other M13 routine already uses. Introduces the general
  `bytes_equal` helper (walks two pointers byte-by-byte, sets a
  0/1 result) for the pattern-match test.

  `split` (issue #538) generalized the same scratch-struct approach,
  confirming it was the register pressure that blocked progress and
  not anything `replaceAll`-specific. Two paths: an empty delimiter
  splits per UTF-8 character (the same lead-byte/continuation-byte
  boundary test `emit_str_char_count` already uses); a non-empty
  delimiter scans for non-overlapping matches, Rust
  `str::split`-equivalent (so `split("", ",")` is a one-element list
  `[""]`, while `split("", "")` is genuinely empty -- the two paths
  deliberately diverge on empty input, matching the evaluator).  Both
  paths share a `emit_split_build_segment_and_push` helper: build one
  segment's exact-size string object and push its pointer onto the
  *machine* stack, incrementing a running count, so the eight values
  that must survive its `emit_alloc` call (six fixed registers plus
  the computed length and start offset) get one push/pop bracket
  instead of being threaded through by hand at each of the two call
  sites. Once every segment is found, the routine pops them back off
  the stack in reverse (last found first) and `cons`es each onto a
  growing list via the existing `emit_cons_cell` -- since `cons`
  prepends, popping last-to-first reassembles the original
  left-to-right order.

  M14 (issue #538) adds file I/O: `FileOutput#write`/`#append`
  (opens with `O_WRONLY|O_CREAT|` `O_TRUNC` or `O_APPEND`, writes the
  content bytes, closes), `FileInput#all` (opens `O_RDONLY`, reads up
  to a 1 MiB cap into a scratch heap buffer, closes, then allocates a
  second exact-size string object and copies just the bytes actually
  read), and `FileOutput#delete` (unlinks, tolerating `ENOENT` as
  success like the evaluator's `std::io::ErrorKind::NotFound`
  leniency). Introduces `emit_abort_if_syscall_failed`, the
  abort-on-failure counterpart to M11's `cset_syscall_succeeded` that
  M11 deferred until a caller needed it. Darwin syscall numbers/flags
  differ from Linux's (`open`=5, `read`=3, `close`=6, `unlink`=10;
  `O_WRONLY`=1, `O_APPEND`=0x8, `O_CREAT`=0x200, `O_TRUNC`=0x400) --
  reusing Linux's values would silently corrupt file-open semantics.
  Every value that must survive an `emit_alloc` call across these
  routines is pushed/popped explicitly rather than kept resident in a
  register, since `emit_alloc` unconditionally clobbers `x6` (even on
  its fast, no-heap-grow path) and only preserves `x0`-`x5` across its
  slower heap-grow path -- the exact lesson M13 slice 1's `trim` bug
  taught. Remaining plan after M14: M15 (directory ops), M16
  (environment/time), plus `replaceAll`/`split` above.

  M15 (issue #538) adds directory ops: `Dir#mkdir`/`#mkdirs`
  (`mkdir`=136, mode `0o755`), `Dir#delete` (`rmdir`=137),
  `Dir#isDirectory` (`fstatat64`=470 with `AT_FDCWD`=-2, testing
  `stat64.st_mode`'s file-type nibble against `S_IFDIR` -- Darwin
  places `st_mode` as a 2-byte halfword at offset 4, not 8 bytes at
  offset 24 like Linux), and `Dir#move` (`rename`=128). `Dir#mkdirs`
  cannot mutate the path's `/` bytes at runtime to walk prefixes the
  way the x86_64 backend does, because aarch64's rodata lives in the
  Mach-O `__TEXT` segment (read-only, unlike ELF's writable `.data`);
  since the path is already constrained to a compile-time literal,
  the backend instead computes every `/`-separated prefix in Rust and
  emits one `mkdir` (tolerating `EEXIST`, errno 17) per prefix. An
  empty path emits no prefixes at all (a no-op), matching the
  evaluator's `fs::create_dir_all("")` (which succeeds) rather than
  `mkdir("")`'s own `ENOENT` failure.
  `Dir#isDirectory` reads its 144-byte stat buffer from a fresh
  bump-heap allocation -- safe today because this backend has no
  collector yet to mistake the raw stat bytes for a pointer -- and
  reports `false` rather than aborting on a failed stat, matching the
  evaluator's `Path::is_dir()`. Introduces `ldrh_imm` (halfword load)
  to the assembler.

  M16 (issue #538) adds `Environment#exists`, plus a program-prologue
  change it depends on. dyld calls the Mach-O `LC_MAIN` entry as a
  plain AAPCS64 call -- `x0`=argc, `x1`=argv, `x2`=envp, `x3`=apple --
  so `emit_macho_program` now copies `x0`-`x2` into three newly
  reserved callee-saved registers (`x21`-`x23`) before anything else
  can clobber them, exactly the way `x19`/`x20` already carry the bump
  allocator's state across the whole program without ever being
  spilled. `Environment#exists` walks the NUL-terminated `envp` array
  pointed to by `x23` (each entry a `"KEY=VALUE"` C string) comparing
  a compile-time literal key's bytes against each entry's prefix,
  requiring the byte right after the match to be `'='` so `"FOO"`
  can't false-match an entry for `"FOOBAR"`.

  `Time#nowMillis` was attempted once and withdrawn after a
  real-hardware crash (see issue #570), then re-landed with the actual
  bug fixed. `gettimeofday` is syscall 116; `syscalls.master`
  (apple-oss-distributions/xnu) defines it as a **3-argument**
  syscall marked `NO_SYSCALL_STUB`: `int gettimeofday(struct timeval
  *tp, struct timezone *tzp, uint64_t *mach_absolute_time)`. The first
  attempt called it with only 2 arguments, leaving `x2` (the third
  argument) holding whatever a prior computation left there -- the
  kernel likely misinterpreted that garbage as a pointer to write
  `mach_absolute_time` through, which explains the exact symptom
  observed: the same binary produced a clean syscall-failure abort in
  one CI run's call ordering and a SIGSEGV in another. The fix is one
  instruction: explicitly zero `x2` before the trap. Reads the
  resulting 16-byte `struct timeval` (`tv_sec: i64` at offset 0,
  `tv_usec: i32` at offset 8 followed by 4 bytes of padding -- read
  with the 32-bit `ldr_imm32` load introduced for this so the result
  never depends on those padding bytes) and computes
  `tv_sec*1000 + tv_usec/1000`.

  `x86_64-pc-windows-msvc` (`--target x86_64-pc-windows-msvc` /
  `windows-x86_64`) is the one target that does *not* get its own
  codegen module: it reuses the entire `DirectX86_64` (Linux) code
  generator as-is, since the generated x86_64 machine code is already
  Win64-ABI-compatible; only the OS boundary and the container format
  differ. `NativeCodeGenerator` carries an `is_windows` flag that gates
  every syscall-emission site (`write`, `mmap`, `exit`, `sleep`,
  `stopwatch`, `Time#nowMillis`) to call one of a small set of Win64
  import-call shims (`__win_write`, `__win_mmap`, `__win_exit`,
  `__win_sleep`, `__win_time_now_millis`, `__win_qpc`, `__win_qpf`,
  plus a `__win_init` startup routine that caches `GetStdHandle`
  results) instead of a bare Linux `syscall` instruction, and skips
  the two pieces of Linux-initial-stack-layout
  setup (`argc`/`argv`/`envp`, the `getrlimit`-based stack-overflow
  probe) that have no Windows equivalent at this raw an entry point.
  `TargetPlatform::syscall_number` panics unconditionally for a
  Windows target as a compile-time tripwire, so any not-yet-gated
  syscall path fails loudly instead of silently emitting a Linux
  syscall number into a Windows binary. Each shim forces 16-byte `rsp`
  alignment via `and rsp, -16` before its own `call [rip+iat]`
  regardless of how it was entered — the reused Linux codegen was
  never written to maintain the Win64 "aligned before every call"
  invariant, so a shim reached from deep inside a closure/GC-allocation
  call chain can see `rsp` at either parity, and assuming a fixed
  incoming alignment reliably crashed inside `KERNELBASE.dll` on first
  contact. The PE64 writer is `crates/klassic-native/src/pe.rs`: a
  minimal three-section (`.text`/`.rdata`/`.data`) unsigned image
  importing every `kernel32.dll` function named in `ImportSymbol::ALL`
  (`GetStdHandle`, `WriteFile`, `ExitProcess`, `VirtualAlloc`,
  `GetSystemTimeAsFileTime`, `Sleep`, `QueryPerformanceCounter`,
  `QueryPerformanceFrequency` as of this writing), with a fixed
  `ImageBase` and no `.reloc` section (mirrors the "no external
  toolchain" property of the ELF and Mach-O writers). The ILT/IAT/
  hint-name table layout is derived entirely from `ImportSymbol::ALL`
  (order and count), and `ImportSymbol::iat_index` derives each
  symbol's IAT slot from its position in `ALL` rather than a
  hand-maintained match arm, so adding a new imported function is a
  three-line change (a variant, an `ALL` entry, a `name()` arm) that
  never touches `pe.rs`. Verified end-to-end under WSL2 binfmt
  interop (`./program.exe` launches the real Windows loader from
  Linux) against hello-world, recursive `def`s, string/enum/record/list
  operations, closures, and a GC-churn stress program, all matching
  the evaluator's output byte-for-byte.

  Every native-codegen path that could otherwise reach the
  `syscall_number` tripwire on Windows now has its own Win64 shim, so
  the tripwire is unreachable in practice; the `unsupported_on_target`
  diagnostic helper that used to raise a `` `Feature` is not yet
  supported when targeting x86_64-pc-windows-msvc `` error for
  not-yet-implemented builtins was removed once the last gate was
  replaced (it is referenced only in a comment now). `sleep`,
  `stopwatch`, and `Time#nowMillis` were the first to gain real
  codegen: `compile_sleep` stages the millisecond count into `rdi` and
  calls the `emit_win_sleep_runtime` shim, which moves it into `ecx`
  and calls `Sleep` directly (no seconds/nanos split needed, unlike
  Linux's `nanosleep`); `compile_time_now_millis` calls
  `emit_win_time_now_millis_runtime`, which wraps
  `GetSystemTimeAsFileTime` and converts its 100ns-tick FILETIME output
  to unix epoch millis via the fixed `116_444_736_000_000_000`
  1601/1970 epoch offset; and `compile_stopwatch` calls
  `emit_win_qpc_runtime` (wrapping `QueryPerformanceCounter`) before
  and after the timed body, then `emit_win_elapsed_millis_qpc` calls
  `emit_win_qpf_runtime` (wrapping `QueryPerformanceFrequency`) and
  computes `elapsed_ticks * 1000 / frequency`. All three shims follow
  the same save-every-register/self-aligning-`rsp` pattern as the
  original four Win64 shims (`__win_write`/`__win_mmap`/`__win_exit`/
  `__win_init`).

  The rest of the `Dir#` family (`#mkdir`/`#mkdirs`/`#delete`/`#move`/
  `#copy`/`#current`/`#exists`/`#isDirectory`/`#isFile`/`#temp`/
  `#list`/`#listFull`/`#home`) is backed by Win64 shims built on the
  same save-registers/align-stack/epilogue scaffold as `__win_write`:
  `__win_mkdir`/`__win_rmdir`/`__win_move`/`__win_copy_file` wrap
  `CreateDirectoryA`/`RemoveDirectoryA`/`MoveFileExA`/`CopyFileA`
  (the last replacing the Linux open/`sendfile`-loop/close sequence
  with one call) and share a `GetLastError()`-translating BOOL-result
  normalizer that maps `ERROR_FILE_NOT_FOUND`/`ERROR_PATH_NOT_FOUND`
  to `-errno_no_entry()` and `ERROR_ALREADY_EXISTS`/`ERROR_FILE_EXISTS`
  to `-errno_exists()` (both real Windows sentinels, `-2`/`-17`,
  rather than the placeholder `0` every other
  `WINDOWS_X86_64_PLATFORM_CONSTANTS` field carries) so the reused
  Linux `emit_runtime_error_if_rax_negative[_except_errno]` call sites
  need no changes; `__win_getcwd` wraps `GetCurrentDirectoryA` and
  absorbs its "length excludes NUL" ABI delta with a `+1` so
  `Dir#current`'s existing `dec_reg(Rax)` stays untouched;
  `__win_get_temp_path` wraps `GetTempPathA` and strips the one
  trailing `\` it always appends, for parity with the no-trailing-
  separator `Dir#temp`/`"/tmp"` convention; and `__win_get_file_attributes`
  wraps `GetFileAttributesA`, explicitly detecting the
  `INVALID_FILE_ATTRIBUTES` (`0xFFFFFFFF`) sentinel via a 64-bit
  register compare rather than a sign-extending immediate compare
  (the zero-extended DWORD would otherwise read as a large *positive*
  value and silently defeat every `cmp rax,0;jge ok`-style caller),
  backing `Dir#exists`/`#isDirectory`/`#isFile`'s shared
  `emit_runtime_path_exists_label`/`emit_runtime_path_type_check_label`
  helpers. `Dir#list`/`#listFull` use a `FindFirstFileA`/
  `FindNextFileA`/`FindClose` loop that mirrors the Linux `getdents64`
  output contract (newline buffer, dot-entry skip, `listFull` prefix,
  shared sort pass), with the same 65536-byte listing cap as Linux.
  `StandardInput#all`/`#lines` read through a `ReadFile` shim against a
  stdin handle cached at startup. Two related, non-codegen fixes ship
  alongside these shims: `emit_dir_mkdirs_label`'s runtime path-prefix
  scanner gained a parallel `\`-handling block (Windows paths may use
  either separator) that restores the original separator byte rather
  than hardcoding `/`; and `compile_dir_exists`/`_is_directory`/
  `_is_file` force the runtime (non-folded) path check whenever
  `self.is_windows`, since their existing compile-time constant fold
  for a statically-known path argument queries the *compiling host's*
  filesystem — correct for a same-target build, silently wrong for a
  Windows cross-build.

  `Environment#vars`/`#get`/`#exists` and `CommandLine#args` never
  reached a raw syscall in the first place — they walk the
  `environment_base`/`command_line_argc`/`command_line_argv1_base`
  slots that `emit_store_command_line_state` used to leave zeroed on
  Windows, so an ungated build would have silently compiled a binary
  that always observed an empty environment/argument list rather than
  failing to build; they were gated for that "wrong answer, not a
  crash" reason rather than the syscall-tripwire reason.
  `emit_store_command_line_state`'s Windows branch now synthesizes
  that layout at startup instead: `GetEnvironmentStringsA`'s flat
  block is walked once into a synthesized `char*` pointer array
  (`environment_base`, never freed — its entries point directly into
  the still-live `GetEnvironmentStringsA` block, mirroring the GC
  heap's own "never free" policy), and `GetCommandLineA`'s single ANSI
  string is hand-tokenized by a two-state (in-quotes / not) FSA into a
  NUL-separated buffer plus a matching pointer array
  (`command_line_argc`/`command_line_argv1_base`). The tokenizer
  deliberately does not implement `CommandLineToArgvW`'s
  `""`-unescaping or backslash-escaping rules — backslash is always
  literal — so a quoted Windows path ending in a backslash before its
  closing quote does not tokenize identically to the real CRT. Both
  slots keep the exact shape every existing
  `emit_command_line_args`/`emit_environment_*`/
  `emit_find_environment_*` consumer already assumed, so
  `CommandLine#args`, `Environment#vars`/`#get`/`#exists`, and (via a
  `USERPROFILE`-instead-of-`HOME` key swap) `Dir#home` needed no
  further changes to those consumers. Single-key `Environment#get`/
  `#exists` lookups additionally go through a `GetEnvironmentVariableA`
  shim so the OS resolves the name — Windows stores variables with
  OS-native casing (`Path=`, not `PATH=`) and resolves them
  case-insensitively, which a byte-for-byte envp-array walk does not;
  `Environment#vars` keeps the block walk since it only enumerates.

  `FileOutput#write`/`#append`/`#writeLines`/`#exists`/`#delete` and
  `FileInput#all`/`#readAll`/`#lines`/`#readLines` (`std.file`) branch
  their `Open`/`Read`/`Write`/`Close`/`Unlink`/`Access` syscall sites
  to Win64 shims: `win_create_file` (wraps `CreateFileA`, selecting
  `GENERIC_READ`+`OPEN_EXISTING` / `GENERIC_WRITE`+`CREATE_ALWAYS` /
  `FILE_APPEND_DATA`+`OPEN_ALWAYS` from a small selector carried in
  the target's `open_read_flags`/`open_write_flags` constants),
  `win_read` and `win_write_handle` (twins of `win_write` wrapping
  `ReadFile`/`WriteFile` against a raw file `HANDLE` rather than
  `win_write`'s cached-stdout/stderr selector), `win_close_handle`
  (wraps `CloseHandle`), `win_delete_file` (wraps `DeleteFileA`,
  translating a `GetLastError()` failure via
  `emit_win_translate_last_error_to_errno` so
  `ERROR_FILE_NOT_FOUND`/`ERROR_PATH_NOT_FOUND` map to the same
  `errno_no_entry` sentinel the Linux `Unlink` path already tolerates),
  and `win_get_file_attributes` (wraps `GetFileAttributesA`; its
  `INVALID_FILE_ATTRIBUTES` sentinel zero-extends to a *positive*
  64-bit value, so the shim compares against the exact 64-bit constant
  rather than a sign-extended `-1`). Two `compile_*` entry points
  (`FileOutput#exists`, `FileInput#all`/`#lines`) also fold a
  statically-known-constant path's existence/content from the
  *compiling host's* filesystem at compile time as an optimization;
  that fold is forced off whenever `self.is_windows`, since a Windows
  build's path only makes sense to check against the eventual Windows
  target's filesystem at runtime, not the Linux/macOS build machine's.
  `emit_print_expr_fragment`'s `println(FileInput#all(...))`/
  `println(FileInput#lines(...))`/
  `println(FileInput#open(path, s => s.readLines()))` print-fusion
  fast paths stream a file straight to the target fd without going
  through `compile_file_input_all`/`compile_file_input_lines`; each
  fast path's own `!self.is_windows` guard still skips it on Windows
  (the fast paths themselves still call the raw-syscall-only
  `emit_file_stream_to_fd_path_label`), falling through to the
  ordinary (Windows-safe) call dispatch instead — so those `println`
  calls still work on Windows, just through the general path rather
  than the fused fast path.

  All of the shims above use only the kernel32 "A" (ANSI) functions,
  reusing the existing UTF-8 path-staging code as-is, so non-ASCII
  paths and environment values/keys are unsupported (best-effort /
  undefined) on this target — the one documented Windows limitation.
  `thread { ... }` needs no gate of its own: a queued thread body is
  compiled into the tail of `main` via the same `compile_expr`
  dispatch as any other call site (no real OS thread, no syscall of
  its own). `Process#run`/`#nrun` (process spawning) has no
  native-backend implementation on any target yet, so there is
  nothing Windows-specific to gate there.

  The native runtime owns a dedicated GC heap, a ZGC-style incremental,
  region-based, moving collector (see `docs/zgc-plan.md` for the
  milestone history; the earlier stop-the-world segment/free-list
  collector was rewritten milestone by milestone). It is single-mutator
  today, but every single-thread simplification is localized to a named
  routine with a documented multi-thread upgrade path (the plan's
  thread-readiness table) rather than baked into the codegen.

  Both hand-emitted backends now run it. The aarch64/Mach-O backend
  reuses the same collector through the `PortableAsm` trait: after the
  24 runtime routines were made architecture-independent, the AArch64
  assembler implemented the trait and the backend adopted the object
  model (16-byte header, type tags, boxed scalars so every record slot
  is a pointer), the mutator contract (precise shadow-stack roots for
  bindings, parameters and machine-stack temporaries; a load barrier on
  every heap-pointer read; colour-on-store) and the moving collector.
  Two AArch64-specific hazards had to be handled: `bl` overwrites the
  link register, so the trait's `call_label` brackets every portable
  call with a frame-record save/restore to restore the x86 property that
  a nested call cannot destroy the caller's return address; and a 16-byte
  push stride (x86 pushes 8) makes a routine's frame slots overlap
  registers it saved in its prologue, which is harmless where it occurs
  but was found by a mechanical sweep rather than by testing. String
  literals are materialised as heap copies because image constants have
  no object header, and transient syscall scratch lives on the machine
  stack so the sweep's block-by-block region walk never meets a
  header-less block. Verification is the macOS/arm64 CI: an
  allocation-heavy corpus spanning every object shape runs under
  `--gc-stress` (collect before every allocation) and `--gc-poison`
  (every non-good colour bad, so an unbarriered read faults), with
  `--gc-log` asserting the collection and relocation counts are non-zero
  so a silently idle collector cannot pass.

  Heap layout. At startup the prologue reserves the whole heap up front:
  one `mmap` of 64 MiB (512 regions of 128 KiB). Linux demand-pages it,
  so only touched regions cost physical memory; a soft budget
  (`gc_budget_regions`, initially 8, doubling on stall up to 512) bounds
  how many regions the mutator may touch before a collection. Allocation
  is bump-only within the current region; a per-region watermark array
  (`gc_region_top[512]`) records each region's fill, and whole regions
  are the unit of reclamation. Objects carry a 16-byte header: word 0
  low bits are `[FWD:1][mark0:1][mark1:1][pad:1]` and the rest is the
  16-aligned block size (so the size is `word0 & -16`); word 1 is the
  type tag (`RAW_BYTES`, `POINTER_RECORD`, `POINTER_LIST` — tags
  `>= POINTER_RECORD` have an all-pointer payload). The two mark bits
  alternate parity each cycle (the current parity lives in a
  `gc_header_mark` cell), so a survivor is re-marked each cycle and the
  sweep clears the stale parity. When an object is evacuated its word 0
  becomes `new_user_ptr | FWD` (a forwarding pointer) and its word 1
  holds the size for the relocation walk.

  Colored pointers and the load barrier. Heap-slot pointers carry a
  color in bits 60-62 (`M0`, `M1`, `R`); registers, rbp-slots, roots,
  and the shadow stack always hold raw (stripped) pointers. Three
  reserved callee-saved registers hold `r13` = strip mask, `r14` = the
  current good color, `r15` = the bad-color test mask. Every
  heap-pointer read compiles to a load-barrier fast path (`test
  rax, r15; jz ok; call gc_load_barrier_slow; ok: and rax, r13`): a
  pointer whose color is "bad" is non-canonical, so an unbarriered
  dereference faults — the barrier-coverage guarantee. `--gc-poison`
  forces every colored pointer bad so every load exercises the slow
  path (a bug shaker). The slow path strips, follows any forwarding
  word, evacuates-on-demand during Relocate, self-heals the slot to the
  good-colored remapped address, and (during Mark) marks the target.

  Phase machine. A cycle runs Idle -> MarkStart -> Mark -> MarkEnd ->
  Relocate -> Idle, driven from `gc_alloc` (proactively when allocation
  pressure crosses half the soft budget, and at exhaustion). MarkStart
  and MarkEnd are the only stop-the-world pauses and are O(roots) plus
  the (still stop-the-world) sweep; the Mark and Relocate phases run
  incrementally in bounded quanta at allocation points. Marking needs no
  store barrier: klassic performs no in-place heap mutation (assignment
  rewrites a mutable local's shadow-stack slot, a root; the only
  heap-pointer stores are during object construction), so every raw
  pointer the mutator can hold during Mark comes from a fresh allocation
  (allocate-black), a barriered load (marked by the slow path), or a
  root (marked at MarkStart) — the strong tricolor invariant holds
  directly.

  Evacuation. After marking, `gc_relocate_start` selects the sparsest
  non-current, non-large, non-empty regions as from-space, subject to a
  headroom invariant (selected live bytes fit in the free regions even
  at worst-case bump-packing), fixes up the roots to their to-space
  copies, and enters Relocate. Evacuation copies each live block into a
  dedicated to-space bump and installs the forwarding word; the load
  barrier makes the mutator assist (a load into from-space evacuates on
  demand and follows forwarding). The soundness linchpin is the R-color
  scheme: Idle and Relocate use good = `R`, so any pointer still at a
  mark color — hence possibly referencing a not-yet-freed ghost —
  slow-paths and is remapped, while each Mark recolors every live slot
  back to the mark color. From-space (ghost) regions are freed at the
  *next* MarkEnd, after that cycle's mark reaches fixpoint, so no live
  slot references them when they are reclaimed. If the mark worklist
  overflows, the cycle degrades to a from-scratch stop-the-world re-mark
  (logged); a genuine over-capacity live frontier still aborts. If even
  a post-collection retry plus budget growth cannot satisfy an
  allocation, the runtime writes `klassic gc: out of memory` and exits.

  Observability. `--gc-log` prints a stats line at exit (collections,
  allocations, bytes, max/total pause ns, stop-the-world fallbacks, peak
  committed regions, live objects relocated); `--gc-stress` collects
  before every allocation (turning any pointer left unrooted across an
  allocation into a deterministic crash); `--gc-poison` is the barrier
  bug-shaker above. An internal compile-time `gc_evac_off` switch
  reproduces the non-moving mark-sweep collector for bisection.

  The allocator and collector are tagged into the language through
  a `NativeValue::HeapPointer` variant. `__gc_alloc(size)` and
  `__gc_record(num_fields)` return that variant rather than a plain
  `Int`, so a `val a = __gc_alloc(...)` binding tells the codegen
  the slot it just emitted holds a tracked GC pointer. The
  `allocate_slot` helper then zero-initializes the slot and pushes
  its rbp-relative address onto a precise shadow stack — an 8192-
  entry data buffer with its own top-of-stack global. Each scope
  remembers how many entries it pushed so `pop_scope` can drop
  exactly that many entries on its way out, and
  `pop_scope_preserving_allocations` transfers the count up to the
  parent so entries belonging to slots whose stack memory survives
  are never lost. The shadow stack is the collector's sole root
  source (there is no separate static root table): the mark phase
  walks it, dereferencing each entry to read the slot's current heap
  pointer and feeding it into the shared `gc_mark_visit` worklist,
  and RelocateStart walks it again to rewrite each root in place to
  its to-space copy. Identifier loads, val/mutable
  bindings, function-argument binding sites, assertions, binary
  comparisons, and printing now all treat `HeapPointer` like `Int`
  so `val a = __gc_alloc(...); println(a > 0)` compiles cleanly.

  The debug builtins originally exposed the raw heap surface end to
  end: allocation, tagged records/arrays, heap-string construction
  and every string/list/map operation, pin/unpin, and introspection
  (pointer/segment/collection counts). That surface has since been
  removed from the user-facing language (the typechecker no longer
  declares them, so a Klassic program cannot reference them; a large
  Rust-side test and codegen suite for the removed primitives was
  deleted alongside it). Eleven primitives remain as
  compiler-internal-only dispatch tags, reachable exclusively through
  the desugar passes that synthesize them (never from parsed user
  source, since nothing declares them to the typechecker):
  `__gc_alloc`, `__gc_record`, `__gc_write` (enum construction),
  `__gc_read` / `__gc_read_ptr` / `__gc_read_string` /
  `__gc_read_double` (enum field access), `__gc_string` /
  `__gc_string_concat` (normalizing a Display/interpolation result
  into a traced heap string), and `__gc_int_to_string` /
  `__gc_double_to_string` (interpolation number formatting). Ordinary
  `String`, `List`, and `Map` values -- built through the runtime
  scratch-buffer representations described elsewhere in this
  document, not the tagged-heap-object primitives above -- remain
  the only heap-backed values a Klassic program can construct
  directly; the GC manages all of them without any explicit API.
- Monomorphic enums support a `Double` payload field
  (`EnumFieldRepr::DoubleField`): a new `NativeValue::RuntimeDouble`
  carries raw IEEE-754 bits in Rax (mirroring `Int`), boxed into an
  enum's `__gc_record` slot exactly like a scalar and unboxed via a new
  `__gc_read_double` builtin; minimal SSE2 codegen (`movq`
  xmm&lt;-&gt;gpr, `addsd`/`subsd`/`mulsd`/`divsd`, `ucomisd`,
  `cvttsd2si`/`cvtsi2sd`) backs `+ - * / == != < <= > >=`, with the four
  ordering comparisons made NaN-safe by swapping operands into the
  existing CF-based `Above`/`AboveOrEqual` conditions and `==`/`!=` using
  a new `Condition::Parity` guard. Formatting has a whole-number fast
  path (`<digits>.0`) and an exact-binary-fraction path (`<digits>.
  <digits>`, e.g. `2.5`), shared by direct `println` and the string-
  interpolation materialize path via
  `emit_append_whole_runtime_double_to_runtime_buffer_offset_label` (see
  the later `emit_load_runtime_double_ascii` entry below for how the
  fraction path recovers exact digits); a value outside both paths (NaN,
  Infinity, or a fractional value whose exact decimal expansion is too
  long, e.g. `0.1`) traps with a clean runtime error rather than risk
  wrong or mismatched-length digits, since there is no general
  shortest-round-trip formatter here. A `Double` literal's `Expr::Double`
  arm now also
  materializes its bits into Rax (previously purely a compile-time
  `StaticDouble` tag with no codegen) so an `if`/`match` branch merging a
  literal Double arm with a genuinely runtime one unifies soundly to
  `RuntimeDouble`. Generic enums keep rejecting `Double` fields
  (`classify_generic_field`) since per-instantiation shape tracking for
  them isn't wired up yet.
  `.map`/`.foldLeft` over a genuinely runtime (non-constant-folded) list
  compile their mapper/reducer body once per element via a Rust-side loop
  (`compile_compiled_literal_values_map`/`_fold_left`) whose
  `push_scope`/`pop_scope` pair reuses the same frame-relative stack slot
  for the element parameter on every iteration -- the same slot-reuse
  hazard the loop-escape check above guards for `foreach`/`while` bodies,
  but that checker never inspected this codegen-synthesized loop. A
  closure returned from the mapper/reducer that captures the element
  parameter and is folded into the mapped list or the accumulator (both of
  which outlive the iteration) escaped into a stale/reused slot, a silent
  miscompile rather than a diagnostic. Both loops now run the same
  `native_value_escapes_loop_scope` check against the per-element scope's
  base offset on the compiled per-iteration result and refuse with a clean
  diagnostic when it escapes, leaving lambdas that return plain values or
  closures over pre-loop bindings unaffected.
- Runtime `Double` formatting now also handles exact binary fractions
  (`2.5`, `3.25`, `0.125`, ...), not just whole numbers. The whole-number
  check and both formatting sites (`emit_print_runtime_double`,
  `emit_append_whole_runtime_double_to_runtime_buffer_offset_label`) were
  refactored to share one `emit_load_runtime_double_ascii` routine that
  leaves `Rsi`/`Rcx` pointing at the formatted ASCII bytes. When the
  whole-number round trip fails, it recovers the IEEE-754 mantissa/
  exponent directly from the raw bits (all GPR bit ops, no floating-point
  re-multiplication), strips the mantissa's trailing zero bits to find
  the odd `M` and exponent `k` such that `value == M / 2^k`, and computes
  the exact numerator `M * 5^k` with an overflow-checked `imul` loop
  (`NoOverflow`-gated, same idiom as `emit_integer_overflow_check`) bounded
  at `k <= 27` (`5^28` alone exceeds `2^64`, so no larger `k` can avoid
  overflow regardless of `M`). A second, independent bound rejects any
  result whose significant-digit count exceeds 15: a double's exact
  terminating expansion can run longer than what the type actually
  distinguishes (e.g. `1 / 2^27` has a 19-significant-digit exact
  expansion but prints as a 16-digit `to_string()`), and per the
  IEEE-754 `DBL_DIG == 15` guarantee, any <=15-significant-digit decimal
  round-trips through a double injectively, so a `D <= 15` exact
  expansion is guaranteed to equal Rust's shortest form (verified against
  `to_string()` for thousands of generated cases; empirically the first
  mismatch appears at `D == 17`). Values outside either bound (`0.1`,
  `0.3`, `123.456`, NaN, Infinity) keep tripping the existing clean
  runtime-error trap rather than ever emitting a wrong or mismatched-
  length digit string.

### `klassic-runtime`
- Shared runtime crate scaffold for behavior that should move out of `klassic-eval`
  as the implementation is split further.

### `klassic-macro-peg`
- Standalone macro PEG parser, AST, evaluator, and evaluation-strategy support

### Root Binary `klassic`
- Command-line parsing
- File execution
- REPL
- Exit-code policy and error presentation

### Map entries, records in lists, and values that may not be there

A map read as entries is where several representations meet, and closing it
took one change per representation. On the aarch64 backend a list element can
now be a record (`ListElem::Record`), which is what `toPairs()` hands back; a
record field can be a nullable, which is what `Map#get` puts in one; printing a
record is split into an inline form so a nested one renders without a newline
(a record that transitively holds itself is rejected rather than printed
forever); and appending a nullable to a string writes the value or the word
`null`, matching the evaluator. The compile-time inference that decides a
function's return type gained three cases it was silently failing on --
`#Name(...)` construction, `Map#keys`/`Map#values`, and a *lambda* passed to a
def, which is not a value and so could not be typed as one. Without the last
of those, any function handing a lambda on to another (`words()` calling
`stdlibFilter`) could not be typed at all. On the x86-64 backend `Map#keys`
and `Map#values` read the compile-time entries into a static list, which is
what lets the same `toPairs()` compile there. Runtime-grown maps
(`Map#empty`/`Map#put` in a loop) remain aarch64-only: x86-64 holds a map as a
compile-time `StaticMap` or a fixed-capacity `RuntimeList`, neither of which
can grow by an amount only known while running.

### Sets, and enum values as values

The `Set#*` family the stdlib's extension methods call was uneven across the
backends: aarch64 had none of it (a set literal worked, but `Set#size` did
not), and x86-64 had the method spellings (`s.add(x)`, `s.toList()`) without
the function ones. Both are complete now. On aarch64 a set is the same
insertion-ordered chain a list is, so `Set#toList` is a type change, `Set#size`
is the length walk, and `Set#add`/`Set#fromList` are the set literal's own
dedupe loop over a chain only known while running -- `add` copies the chain
backwards, prepends, and reverses, so the new element comes out last the way
the evaluator prints it. On x86-64 the same four are compile-time
transformations of a `StaticSet`, alongside the function spellings of
`Map#put`, `Map#empty` and `Map#getOrElse`.

The aarch64 backend can also print an enum value as a value now -- `Some(3)`,
`None`, `Ok(1)` -- both to stdout and into a string, so `println(result)` and
`"#{result}"` agree with the evaluator, and a list of enums renders like any
other list. It is a comparison per variant against the tag the constructor
stored; a variant whose payload the shape records as `Never` is skipped, which
is the same reading `match` takes of it.

### Strings, doubles, cleanup, and methods that need their receiver

Four more gaps the aarch64 backend had against the other two, all found by
building the same probes for all three targets:

- **`indexOf` / `lastIndexOf` / `repeat` / `replace`.** The first two answer
  with a *byte* offset and -1, which is what the evaluator's `find`/`rfind`
  answer with; scanning forward and keeping the last match is `rfind`.
  `replace` touches the first occurrence only, like the evaluator's
  `replacen(from, to, 1)` -- `replaceAll` is the pattern-matching one.
- **Printing a double.** A whole number prints as `3.0`, and the backend was
  formatting a printed literal with a plain float formatter, which would have
  dropped the decimal and printed a Double as if it were an Int. Doubles that
  can be worked out while compiling now print, through the same rule the
  x86-64 backend formats static doubles with; only `val` bindings are folded,
  because what a `mutable` holds depends on the paths taken to reach it.
- **`cleanup`.** The clause runs after the expression it is attached to and
  the expression's value is still the value; a heap result is parked as a
  root, because the clause can allocate.
- **Methods that need their receiver's type.** The shared desugar rewrites
  `x.m(...)` to `__ext_<Type>_m(x, ...)` only when `m` is declared on exactly
  one extension type. `getOrElse` is declared on `Option`, `Result` and
  `Map`, so it arrives as a method call, and the backend now picks the
  extension by what the receiver's type turns out to be -- inferred without
  emitting anything, so asking is free.

### Two bugs the arm64 runner found, and what they have in common

Both were invisible on a Linux host, and both were found the same way: build
for arm64, let CI run it, read what the collector said.

- **A root pushed on one path only.** `Set#add(s, x)` rooted the two slots its
  copy needs *after* the branch that skips the copy when `x` is already in the
  set. The shadow stack is popped by a count worked out while compiling, so
  the skip path popped two roots it never pushed: "klassic gc: shadow stack
  underflow". Every root a function pushes has to be pushed before any
  runtime branch, or popped again on each path -- checking that is now part of
  writing one.
- **A loop body compiled against a stale type.** A `mutable` takes its type
  from what is assigned to it, and the declaration site settles that by
  prediction. A loop cannot be settled there: `m = Map#put(m, k, ...)`
  mentions the loop's own variable, which does not exist yet at the
  declaration -- so the prediction failed, `m` stayed the empty map it started
  as, and `Map#getOrElse(m, k, 0)` inside the loop compiled to its fallback.
  It counted every word as 1. The fixpoint is taken again when the loop body
  is about to be compiled, with the loop variable bound, because every turn
  after the first reads what the previous one wrote.

### Integer math, the generator, and a register never written

`Math#gcd` / `Math#powInt` / `Math#sqrtInt` and `Random#seed` /
`Random#nextInt` are on the aarch64 backend now, by the evaluator's own
algorithms: Euclid on the absolute values, square-and-multiply, Newton's
iteration, and the 64-bit LCG whose high half is the answer. The generator's
state is a `__DATA` cell reserved on first use, so a program that never asks
for a random number carries no cell for one. A seeded program prints the same
sequence on every target, which is the whole point of seeding.

Writing the arm64 side turned up a bug in the x86-64 one: `Math#sqrtInt`
returns its answer out of `r9`, and the `n == 0` fast path jumped to the exit
without writing it. `Math#sqrtInt(0)` therefore answered with whatever the
*previous* square root in the same program left in that register. A single
call could not show it -- the fixture takes a root of 17 first, then of 0.

### A fold whose function arrives under a name

`std.list`'s sort is `foldLeft(xs)([])(insertSorted)` -- the fold's function is
a *definition*, not a lambda written at the call site. The aarch64 backend
only understood the literal form, in the emitter and in the inference alike,
so `[3, 1, 2].sorted()` could not be compiled. A definition passed where a
function is expected is now wrapped in a lambda that forwards its arguments,
which is what makes it a value on a backend with no way to pass one. The
string side gained the inference cases its extension methods need
(`startsWith`/`endsWith`, `String#parseInt`, `capitalize`, `stripPrefix`,
`stripSuffix`), so `words()`, `toInt()` and the rest of `std.string` compile.

Two limits are worth stating plainly, because they are the same limit twice.
The x86-64 backend cannot pass a runtime list to a function
(`this backend cannot pass \`xs\` (\`List<'a>\`) by itself`) and cannot grow a
map while the program runs. Both follow from its design: it partially
evaluates, holding collections as compile-time values or fixed-capacity
buffers, where the aarch64 backend holds everything as a boxed pointer and
passes it like any other. Closing them means giving x86-64 a runtime
collection ABI, not adding a builtin. `String#isInt` / `String#isDouble` are
missing on every native backend equally -- matching the evaluator means
matching `parse::<i64>()`, overflow included.

### Asking whether a string is a number

`String#isInt` and `String#isDouble` were missing from every native backend,
because matching the evaluator means matching `parse::<i64>()` and
`parse::<f64>()` on the trimmed text -- range included. Both hand-emitted
backends have them now, twice over: the text known while compiling is decided
by Rust's own parse, and the text only known while running is decided by a
byte scanner.

The range needs no wide arithmetic. Leading zeros are dropped, then the digit
count decides: more than nineteen is out of range, fewer is in, and exactly
nineteen compares against the limit's own digits -- `9223372036854775807`
positive, `9223372036854775808` negative, which is why the sign is remembered
before the digits are read. The double side is the grammar rather than the
range, since a value too large parses as infinity: an optional sign, then
`inf`/`infinity`/`nan` in either case, or digits with an optional point and an
optional exponent that needs a digit of its own. `.5` and `5.` are numbers;
`1e` is not.

### One buffer per call site is one buffer per recursion

A list built by `cons` out of a list that only exists while the program runs
has, on the x86-64 backend, a result buffer chosen while compiling -- one per
call site. A recursive function has one call site and many activations, so
they all shared it, and

    def copyAll(xs: List<String>): List<String> =
      if (isEmpty(xs)) [] else cons(head(xs))(copyAll(tail(xs)))
    println(copyAll(split("a b c", " ")))

printed `[c, c, c]` where the evaluator prints `[a, b, c]`. No warning, no
crash: a wrong answer. The build is refused now, with a diagnostic that says
which construct it is, and a cli_smoke test pins that.

Refusing is the fix available today; the fix that would make it *work* is the
same one the other two open gaps need. Runtime-grown maps, generic recursive
definitions over collections, and this are one missing piece seen from three
sides: the x86-64 backend has no heap representation for a collection whose
size is only known while running. Its collections are compile-time values or
fixed-capacity buffers addressed by compile-time index, which is why
`FileInput#lines` can be *passed* to a recursive function (it is a buffer pair
and reading it is fine) but a list *built* inside one cannot be returned.
Closing all three means giving the backend a GC-allocated list -- cells,
rooting, and the load barrier -- not another builtin.

### The heap representation the x86-64 backend already had

Reading the three open gaps as "x86-64 has no heap collection" was one level
too pessimistic. It has one: a self-referential enum is a chain of
`__gc_record` cells, built by the shared lowering, and it works under
recursion -- `CountsCons(k, v, countsPut(rest, ...))` allocates a cell per
activation, which is exactly what a compile-time buffer cannot do.

What stopped it being *usable* as a key/value store was one missing
conversion: appending a number to a heap string. `acc + key + ": " + value`
is the shape every rendering of such a chain takes, and the heap-string
concatenation refused an `Int` or a `Boolean` operand. It renders them the
way `toString` does and copies the text onto the heap now, and with that the
word counter -- grow a chain in a loop, replace on a repeated key, render it
afterwards -- compiles and runs on all three targets, and agrees with the
evaluator under `--gc-stress`.

So the remaining gap is narrower than it looked: the builtin `Map` and `List`
types still use compile-time values or fixed-capacity buffers on x86-64, but
the representation that would replace them exists and is proven. Routing the
builtins through it is a middle-end lowering (map operations to an internal
enum chain plus the helpers that walk it), not new machine code.

### A string the backend held in the wrong shape

An extension method's `this: String` parameter arrives as a *heap* string,
while the x86-64 string builtins wanted the other shape of string -- a pair of
data labels. So `def startsWithText(prefix) = this.startsWith(prefix)`, and
every `std.string` method written that way, was refused there while compiling
fine on arm64. The predicate helpers copy a heap string into a scratch pair
now, which is what the environment-key path already did.

`contains` means two things -- membership in a set, and a substring in a
string -- and the aarch64 backend only had the first, so `containsText` failed
there. It dispatches on the receiver now, reusing the byte search `indexOf`
runs.

### Collections whose size is only known while running

A `Map` or `List` that grows while the program runs is built out of a
self-referential enum -- a chain of GC cells -- and that works on every
backend now, generically. Fixture 31 grows one from the *empty case* in a
loop, at two different key/value type pairs, and agrees with the evaluator on
all three targets, including under `--gc-stress`; fixture 30 does the same
with fully applied annotations and a hundred entries.

Getting there took one inference, which both hand-emitted backends were
missing in their own way. A call like `put(KMNil, "a", 1)` fixes nothing
through its first argument -- the empty case of an enum carries no payloads,
so the other variant's payload reprs stay open -- and both backends then read
that variant against defaults: x86-64 compared a defaulted scalar to a
string, aarch64 derived a return shape its own body did not produce. The
arguments that *do* fix the type variables sit in the same argument list, so
both now **solve the definition's type variables across every argument**
(`key: 'k` given a string fixes `'k`) and give an enum-typed parameter whose
own argument left them open the shape those solutions imply, read off the
annotation it was declared with.

The two implementations differ where the backends do. aarch64 specialises per
argument-type tuple, so the solving happens while the specialisation's
signature is built. x86-64 inlines, so it happens in the binding loop -- and
the solving has to sit *before* the per-value-kind binding paths, because a
string argument binds as a constant and never reaches the slot-allocating arm
that a heap pointer takes, and a string argument is exactly what fixes a
`'k`. The body reads a parameter's shape out of its slot's entry, so the
rewritten shape is published there once the whole argument list has been
seen.

#### A map grown while the program runs, on every target

`Map#empty()` followed by `Map#put` in a loop -- the word counter as anyone
would write it -- builds on all three targets now. A map created that way is
lowered onto a chain of GC cells and the helpers in
`crates/klassic-native/src/map_chain.rs`, which are Klassic source prepended
to the prelude and compiled like any other definition: a generic
self-referential enum and `while`-loop helpers, so nothing recurses and every
backend can compile them (`tests/cross-exec/32-map-chain-helpers.kl` runs
them on their own, `33-builtin-map-grown-in-a-loop.kl` runs the counter).

The pass is all-or-nothing per program. A map is lowered only when it is
created by `Map#empty()` and *every* use of it is one of put, `getOrElse`,
`containsKey`, size, emptiness or printing -- in either the function or the
method spelling. A map that is handed to a function, asked for its keys or
walked as entries leaves the whole program alone, so what compiled before
still compiles the way it did. The walk that decides this enumerates every
kind of expression rather than falling back to a wildcard: an unlisted one
would report "no children" and let a use slip past, which is exactly how the
first version of it half-lowered a program that used `toPairs`.

Three backend holes had to be closed to make the helpers compilable at all,
one per concern:

- **A binding seeded with a nullary constructor takes its payload types from
  what is assigned to it.** `mutable acc = KMNil` knows nothing; the first
  `acc = KMCons(k, v, acc)` says everything. x86-64 merges the assigned
  value's shape into the slot's, resolved reprs winning over defaulted ones.
- **A string built by appending in a loop is assignable back.** `out = out + k
  + ": " + v` produces a heap string while a `mutable` string binding is a
  fixed buffer; the heap string is copied into it now.
- **The record of which slots have been matched on belongs to one function.**
  It is keyed by frame offset and every frame starts at the same place, so a
  slot matched in one function was blocking widening for an unrelated slot at
  the same offset in the next -- which is what refused `acc = KMCons(...)` on
  aarch64.

#### `words()`, and walking a map's entries

`words()` used to filter the pieces a split leaves behind, which means
building a list while the program runs -- the one thing the x86-64 backend
cannot do. It collapses runs of whitespace in the *text* instead, so the
split leaves no empty pieces and no list is built, and the answer is the same
list for every input (checked against the old implementation case by case).
Text with nothing in it has no words, which is why `splitWords` splits on the
empty delimiter there: both branches of the `if` then produce lines, which is
what a backend needs to join them.

Four string builtins had to stop insisting on a text known while compiling:
`split`, `replace`/`replaceAll`, `trim` and its neighbours all take a heap
string now, copying it into a scratch buffer the way the environment-key path
already did. A binding that holds a heap string also takes any other shape of
string, by lifting it onto the heap first -- which is what
`t = replaceAll(t, ...)` in a loop produces.

`foreach (e in m.toPairs())` over a lowered map becomes a walk over the
chain, with the entry's halves bound directly and `e.key` / `e.value`
rewritten to those bindings. A body that does anything else with the entry
leaves the program alone, like every other case the pass does not cover.

With those, every recipe in the cookbook builds on all three targets.

#### `distinct`, and a builtin as a value

`distinct` was a recursive filter, which no backend that compiles a function
once can take -- a `List<'a>` parameter has no single shape to compile it
for. A set keeps the first occurrence of each element in order, which is
exactly what `distinct` answers, so it is `Set#toList(Set#fromList(xs))` now:
two builtins every backend already has, and no list is built while the
program runs.

A builtin mentioned rather than called -- `Process#exit != null` -- is a
value on aarch64 now, and comparing a heap reference with `null` is allowed
there: the two sides are different types by construction, which is why the
comparison was refused.

With those, no probe in the corpora and no recipe in the cookbook builds on
one target and not another.

What is still not lowered: a map that is *only* created and never put into
keeps every payload type unknown, so asking it about a key is refused --
there is nothing in it to say what its keys are. A general runtime list is
still not built on x86-64, which is why the lowering above rewrites
`words()` rather than the filter it used to call: `stdlibFilter` is a *recursive* generic function
taking `List<'a>`, and a recursive function is compiled once, so its
parameter kinds have to be fixed. That one wants monomorphisation of
recursive generic definitions.

### The shadow stack, written once

The 24 GC runtime routines have been emitted through `PortableAsm` since
#600, but the *mutator* side -- the sequences a compiled program runs to push
a root, drop one, load through the barrier, colour a store -- was written
twice, once per hand-emitted backend. The shadow stack's push and pop are the
first of those to move: `emit_gc_shadow_push_runtime` and
`emit_gc_shadow_pop_runtime` in `portable_asm.rs` are now the single source
of the protocol -- a root is the *address* of a slot so the collector can
rewrite it when it moves an object, the table has a fixed length, and
overflowing or underflowing it is fatal rather than silent. The aarch64
backend calls them, and so does the x86-64 one -- which used to inline the
whole sequence, about twenty instructions, at every rooted temporary. A call
site is four instructions now (park rax, form the slot address, call, restore),
and the overflow check exists once in the image instead of once per push.

The load barrier's fast path followed, on both: test the colour, take the
slow path when it is bad, strip either way. All three are policy rather than
machinery, and `emit_gc_load_barrier` is where they live now.

What kept aarch64 out at first is worth recording, because it is the shape of
the remaining work. Its call site saves eleven registers around the slow
path, and three of them (x10-x12) have no name in the portable register set --
which cannot simply grow, since the portable names *are* the x86-64 register
file and it is full. Expressing the list in portable names silently saved the
wrong physical registers. So the list stays on the backend's side of the
trait, behind `save_barrier_registers` / `restore_barrier_registers`: what to
keep live is genuinely platform-specific, while everything around it is
shared. That division -- policy in the shared routine, register allocation in
the backend -- is the one to reach for whenever the next piece looks
unportable.

Asking the collector for an object folded next, on the same pattern. The
argument registers were already agreed -- the shared `gc_alloc` reads the size
from `V7` and the tag from `V6` -- so `emit_gc_alloc_object` is the sequence
around them: put the two arguments in place, keep what this backend needs,
call. The aarch64 list differs from the barrier's, which is the point of
asking the backend rather than hard-coding one: x4/x5 carry the arguments
here and x8 is live where it was not.

Boxing finished the inventory. A scalar in a `POINTER_RECORD` slot is a
one-slot `RAW_BYTES` object, because the mark phase has to be able to walk a
record without knowing what its fields mean -- that layout is the
collector's, not one backend's, so `emit_gc_box_scalar` and
`emit_gc_unbox_scalar` are where it is written. (The x86-64 backend boxes
through the shared enum lowering's AST rather than a machine-level helper, so
it does not emit these today; they are here because the *representation* is
shared, and a backend that needs the sequence should not invent its own.)

So the mutator's side of the collector reads the same on both backends now:
root push and pop, colour on store, the load barrier's three stages, the
allocation call, and boxing. What stays per backend is the register
allocation around them -- which registers are live across a call -- asked for
through two pairs of trait methods, and the instruction encodings themselves.
That is the line the goal was after: the collector's rules in one place, the
machine's conventions in the backend.

Colour-on-store also folded: a heap slot holds a coloured pointer on both
backends and null stays raw on both, so `emit_gc_colour_pointer` is that rule
written once. It is emitted inline rather than called -- three instructions,
and every store of a reference needs it.

The underflow check is worth keeping in the shared version: pushes and pops
have to balance on every path through every function, an imbalance is
otherwise invisible, and it is what caught `Set#add` rooting its slots on one
side of a branch.

## Design Notes

- The direct evaluator is the current execution engine.
- The native compiler is an additional batch build engine. Unsupported language
  constructs fail at compile time with span-aware diagnostics rather than falling
  back to the evaluator.
- The ELF writer computes the data segment offset from the actual text length and
  page-aligns it, so larger generated programs do not overwrite or truncate text.
- Diagnostics are source-span aware across parse, type, and runtime errors.
- Every `.kl` module the evaluator loads (the prelude, each imported `std.*`
  module, each locally imported user file) is evaluated as its own
  `SourceFile`, and every `FunctionValue`/`ThreadFunctionSnapshot` built while
  one is active is tagged with an `Arc` clone (`CURRENT_SOURCE` in
  `klassic-eval`). A runtime error that crosses a function-call boundary is
  stamped with the innermost def's own source the first time it does, so
  `Diagnostic::render_with_fallback` renders it against the module it
  actually came from rather than whatever file the top-level caller happens
  to be evaluating (issue #450).
- A `Diagnostic` also carries an optional `call_name`: the literal name the
  user wrote to reach the call currently in flight (e.g. `last` for
  `last([])`), tracked via a `CURRENT_CALL_NAME` thread-local pushed/restored
  by a drop guard around each of `eval_call`'s four `apply_callable` call
  sites in `klassic-eval`. `invoke_user_function` stamps a still-untagged
  diagnostic with it the same way it stamps `source`, so a runtime error
  raised deep inside a def's body (e.g. `head` failing inside `std.list`'s
  `last`) renders as `last: head expects a non-empty list` instead of naming
  only the innermost builtin — a bare builtin call with no wrapping user
  `def` gets no prefix at all, and a chain of wrapper calls attributes to
  the innermost def, not every frame it unwound through (issue #450, second
  half). Known gap: the five `apply_callable` call sites reached from
  *inside* a builtin's own implementation (a user callback passed to
  `map`/`foldLeft`/`filter`/`thread`/`stopwatch`) have no textual name
  available at that specific call point, so an error inside such a callback
  inherits the enclosing builtin's own name (e.g. `map: ...`) rather than
  naming the callback itself — an improvement over no name at all, but not
  fully precise; left as a documented limitation rather than chased further.
- The lexer no longer decides whether a decimal integer literal is in range:
  `-9223372036854775808` reaches it as digits one past `i64::MAX`, and only
  the parser knows whether a unary minus is about to absorb them. Digits that
  do not fit become `TokenKind::IntOutOfRange(magnitude, kind)`, which the
  unary-minus arms in both the expression and the pattern parser turn into
  `i64::MIN` when the magnitude is exactly `1 << 63` and reject otherwise;
  anywhere else the token is the same "integer literal is out of range" it
  always was (issue #628).
- An assignment's right-hand side goes through `parse_assignment_rhs`, which
  admits the expression keywords `if` / `while` / `foreach` before falling
  back to `parse_assignment`. `x = if (c) a else b` used to need parentheses
  because those keywords are handled above `parse_assignment`, so the
  descent reported "expected an expression" at the `if` (issue #609).
- The pattern parser now treats a name as a constructor when it was declared
  as an enum variant, in addition to the existing leading-capital rule, so a
  variant named with the `__` convention used for synthesized names matches.
  An undeclared `_`-prefixed name stays a binding (issue #611).
- `tests/book_examples.rs` extracts every ```klassic block under
  `docs/book/src` and runs it through the evaluator; an info string of
  ```klassic,norun documents a program that needs arguments or stdin and is
  extracted but not run. Four blocks were missing the `import` line they
  needed when the harness first ran (issue #629).
- The seven system stdlib modules (`std.env`, `std.cli`, `std.dir`,
  `std.process`, `std.file`, `std.path`, `std.time`) carry type annotations
  now. They had none, which each backend then failed on for its own reason:
  aarch64 could not give a binding a type it never learned ("a call to
  `__mod_std_env_exists`, whose result type cannot be determined") and x86-64
  could not tell the string `lastIndexOf` from the list one. Annotating also
  uncovers what the missing annotations were hiding, which is the rest of this
  entry (issue #622).
- An annotated `String` parameter arrives as a heap string, so annotating a
  definition used to be what stopped a program compiling. Three places on the
  x86-64 side now take a heap string where they took only a static or runtime
  one: the file and directory builtins' path and content arguments (through
  `expr_yields_runtime_or_heap_string` plus `native_string_ref_or_copy`),
  `indexOf`/`lastIndexOf`, and the `if` merge, which recognises a string
  helper applied to a heap string as string-yielding and so joins
  `if (c) heapString else substring(...)`. The general
  `expr_may_yield_runtime_string` predicate is deliberately *not* widened --
  that was measured to break programs whose other string paths cannot copy.
- aarch64 canonicalises the v0.1 prelude spellings (`getEnv` ->
  `Environment#get`, `args` -> `CommandLine#args`, and five more) in both
  `builtin_call` and `static_type_under`, so the stdlib modules written
  against the short names compile there (issue #623). It also gained
  `Dir#current` (Darwin `__getcwd`, which fills a buffer and answers 0, so the
  length comes from scanning to the terminator), `Dir#home`, `Dir#temp` and
  `Dir#isFile`.
- aarch64's `annotation_type` resolves a structural record written as its
  fields, `{ year: Int; month: Int }`, interning it the way a record literal
  interns; `std.time` returns one. `assignable` also accepts a `Nullable(T)`
  body under a `T` return annotation, which is what `std.cli`'s `option`
  is -- a String or nothing.
- `tests/cross-exec/36-stdlib-system-modules.kl` covers all seven modules on
  all three targets, imported under aliases (three of them declare `exists`,
  two declare `join`).
- aarch64 can print a value of an enum the program declared itself. The
  shared lowering erases a monomorphic enum into `__gc_record` calls, so such
  a value arrives as a bare pointer; x86-64 recovered its identity from the
  `__enum_shape_named(value, "Variant")` marker the lowering leaves behind,
  and aarch64 dropped the marker. It reads it now, giving the value
  `ValueType::LoweredEnum(index)` into `LoweredEnumTable` -- built from the
  lowering's own variant table plus each field's annotation text, which is
  the only place a payload that is itself an enum still says *which* enum.
  `emit_print_lowered_enum` / `emit_lowered_enum_to_str` switch on the boxed
  tag in slot 0 and render the payloads from slots 1.. , descending into a
  nested enum and refusing (like the generic path) an enum that holds itself
  (issue #619).
- `LoweredEnum` and `Ptr` are assignable to each other in both directions and
  join as `Ptr`, because naming which enum a pointer is must only add what
  printing needs and never narrow where the value can go. It is also
  normalised to `Ptr` wherever a type is *stored* -- an enum shape's payload
  -- so `Ok(step)` built from an argument and `Ok(step)` built from an
  annotation stay one shape.
- The enum lowering now descends into string interpolation. It did not, so
  `"#{Some(1)}"` kept a constructor call no backend had declared -- a shared
  middle-end gap that showed up as an unknown function on aarch64.
- aarch64 steps over an `axiom` / `theorem` declaration instead of refusing
  it. Proofs are checked before any backend runs, so a declaration produces no
  code -- exactly like the other declaration forms already listed beside it.
  `test-programs/proof-surface.kl` is the first `.kl` file in the repo using
  either keyword, which is why a whole target refusing them went unnoticed for
  a release (issue #625).
- An assignment is typed `Unit` and evaluates to unit, on every path: the
  checker, the evaluator, and both native backends. It used to take the
  assigned value's type, so two `match` arms that both ended in an assignment
  disagreed unless the values happened to share a type -- which is why every
  loop-shaped helper in `map_chain.rs` ended its arms with a throwaway `0`.
  Those eight are gone. aarch64 also gained an expression-position assignment
  and printing of unit as `()` (issue #610).
- Floating-point division by zero follows IEEE 754 -- `1.0 / 0.0` is infinity
  and `0.0 / 0.0` is NaN -- in the evaluator and in the static fold both
  native backends share. It was an error, so a program could reach infinity by
  multiplying (`1e300 * 1e300` folded to `inf`) and not by dividing. Integer
  division by zero stays an error: there is no integer infinity (issue #627).
- aarch64 gained `Map#remove` and `Map#containsValue` (the same chain walk
  `Map#put` does, and the mirror of `Map#containsKey`'s scan), and the rest of
  `std.map` / `std.set` came with them by fixing what they had in common: a
  collection rebuilt by folding from an empty one. `Set#add` on the empty set
  now takes its element type from the element being added, and a map value is
  allowed to be `Nullable` -- `Map#put(acc, k, Map#get(m, k))` is how
  `filterKeys` and `merge` are written, and `Map#get` answers a value *or
  nothing*. A nullable operand in arithmetic is unboxed to the value it holds,
  which is what `mapValues`, `filterValues` and `foldMap` do (issue #615).
  Still unsupported everywhere: `mapKeys`, which goes through
  `Map#fromPairs`.
- x86-64 compares a string with `null`. A static or runtime string is a
  (data, length) pair in fixed storage, so it is never null and the answer is
  settled while compiling; a heap string is a pointer, so the answer is
  whether that pointer is zero. It reported "equality for values with
  different types", which is the first thing a caller writes after a lookup
  that may not have found anything (issue #624).
- aarch64 holds a lowered enum in a list (`ListElem::LoweredEnum`), so
  `[Sm(1), Nn]` builds and prints there. x86-64 still refuses it: its list
  literals are static storage and a list of heap values needs the runtime
  representation issue #433 tracks, which is a separate piece of work
  (issue #620, half).
- aarch64 folds an `if` whose condition is settled while compiling, taking
  only that branch. `static_condition` answers narrowly -- the emptiness of a
  collection whose type says it has no elements -- which is the shape a
  generic helper's base case is written in, and compiling the other branch
  anyway is what refused `if (isEmpty(xs)) xs else <something about head(xs)>`
  when it was called with `[]`. x86-64 already did this (issue #616).
- The GC's two call sites no longer carry register-save lists. aarch64 emits
  one wrapper per routine -- save `BARRIER_SAVED` / `ALLOC_SAVED`, call the
  routine, restore, return -- and every barriered read and every allocation
  `bl`s the wrapper. The four `save_*_registers` / `restore_*_registers` trait
  hooks are gone from `PortableAsm`, and with them the class of bug where one
  site's list and the routine's actual clobbers drift apart (which is how the
  V-register-named list mapped X10-X12 to the wrong physical registers when it
  was first tried). x86-64 saved nothing at these sites and is unchanged; the
  fast path -- the colour test and the strip, which is what almost every load
  executes -- does not change on either (issue #618).
- A map created by `Map#empty()` and never put into can be asked about a key,
  its size and its emptiness. Creating one is what triggers the chain
  lowering, so the chain's helpers have to typecheck for a chain that stays
  empty -- they did not once an assignment started yielding unit, because the
  arms of a `match` written for effect no longer agreed with a sibling arm
  ending in a bare `0`. Covered by
  `tests/cross-exec/39-empty-map-questions.kl`, kept separate from the
  grown-map fixtures because the lowering is all-or-nothing per program
  (issue #614).
- aarch64 binds a lambda that a *call* produced: `val add3 = adder(3)`. A
  lambda has no runtime representation there -- its body is compiled where it
  is called -- so what is bound is the lambda plus the arguments it closed
  over, each materialised into a slot of the caller's frame and carried in
  `CapturedEnv::values`. The slots outlive the binding, so the body reads them
  when the lambda is finally called, and a heap-reference capture is rooted.
  Calling the result on the spot always worked; the binding is what ruled out
  currying and partial application (issue #621). A list *of* such lambdas is
  still refused -- a lambda has no value to put in a list.
- A recursive generic definition compiles on aarch64 (it specialises per
  argument-type tuple) and, on x86-64, wherever the call can be inlined with a
  concrete list. `stdlibFilter` in the prelude carries an annotation now,
  which moves its x86-64 diagnostic from "its result type is neither
  annotated nor inferable" -- a fixable-sounding complaint that was not the
  real one -- to "this backend cannot pass `xs` (`List<'a>`) by itself", which
  is the actual blocker and the one issue #433 tracks (issue #613, half).
- A `val` annotated with a generic enum applied to concrete types gives its
  binding that shape. `val e: Chain<String, Int> = Nil` builds the empty case,
  which fixes nothing on its own, so a helper walking it had no idea what its
  fields hold. Reading the shape off the annotation is exact -- every type
  argument is named -- so it is not the partial resolution issue #612 is
  about, which stays refused. Covered by
  `tests/cross-exec/41-annotated-generic-enum.kl` (issue #612, the safe part).
- An enum the program declared, carried inside a generic one, prints as
  itself. `Ok(Red)` used to compile, run and print `Ok(<enum>)` on x86-64 --
  a wrong answer rather than a diagnostic, which is the one outcome this
  backend must not produce. `mono_enum_shapes` is keyed by the enum's own name
  as well as by each variant's, so an *annotation* (`Result<Colour, String>`)
  can find the payload's shape; the placeholder is replaced by a marker that
  refuses the program where a payload genuinely cannot be named. aarch64
  gained the same nested case in both its enum renderers (issue #647).
- aarch64's diagnostics no longer print the emitter's internal type names.
  `Record(0)` and `Nested { depth: 1, base: Int }` -- the `Debug` spelling of
  a table index and a nesting depth -- are now `a record` and `List<Int>`,
  through `type_display_name` / `elem_display_name` at the five sites that
  formatted a type (issue #633).
- aarch64 prints a nullable whose value half is a list, a record or an enum,
  by routing it through `emit_print_elem` -- `Map#get` answers one, so a map
  of lists could not be read. Only a nullable Double is still refused, for
  want of a run-time Double formatter (issue #634).
- Five more stdlib modules carry type annotations: `std.test`, `std.set`,
  `std.math`, `std.option`, `std.result` (issue #643, first half). As with
  #622, annotating uncovered the real gaps rather than only fixing the
  diagnostic:
  - `static_type_under`'s `match` arm vetoed the whole expression when any one
    arm could not be typed, where an `if` in the same position lets the known
    branch stand. `case None => None` says nothing about the payload, so every
    `Option`-returning helper was untypeable on aarch64. An untypeable arm is
    skipped now; two arms that genuinely disagree still answer `None`.
  - `Expr::Unit` had no aarch64 codegen, so a helper written for its effect --
    `ifPresent` is `{ f(v); () }` -- could not be compiled there.
  - A unit-typed binding is allowed. `val t = thread(...)` is how a thread is
    written even when the handle is unused, and since #631 an assignment is
    unit-typed too (issue #637).
- A runtime error raised inside an inlined stdlib function no longer names a
  line the user's file does not have. Such a module is parsed against its own
  source, so its spans are offsets into *that* file; subtracting the prelude
  offset from one landed past the end of the user's text and was still
  reported as a position in it -- `program.kl:9:1` for an eight-line program.
  A position outside the text is not a position in it, so the report falls
  back to the bundle. A failure in the user's own code keeps its exact
  position, which two tests pin (issue #636).
- An `if` whose branches disagree reports at the else branch rather than at
  the whole expression, which pointed at the `if` keyword -- often several
  lines above, since `else` may start a continuation line. A list and a
  `match` already named the offending element (issue #654).
- aarch64 gained `Environment#vars`: the same `envp` walk `Environment#get`
  does, without a key, building its list the way `CommandLine#args` does
  (issue #646).
- Three stdlib members that no native backend could take are written in terms
  of ones every backend has: `mapKeys` folds over `Map#put` instead of going
  through `Map#fromPairs` (issue #640), `at` gets its error branch an element
  type by dropping the whole list rather than asking for the head of a bare
  `[]` (issue #649), and `parseIntOr` is `isInt` plus `parseInt` rather than a
  delegation to the unimplemented `String#parseIntOr` (issue #639). The last
  one also needed `String#isInt` to accept a heap string, which is what an
  annotated `String` parameter holds, and to trim before `parseInt` -- `isInt`
  trims and `parseInt` does not, so `" 9 "` was called a number and then
  failed to parse.
- The remaining four stdlib modules carry annotations on their free
  functions: `std.map`, `std.string`, `std.list` and the rest (issue #643 is
  complete). Six numeric helpers stay generic on purpose -- `sort`, `sum`,
  `product`, `sumBy`, `maxBy`, `minBy` -- because `std.list`'s own
  `List<Double>` extension calls them, and pinning them to `Int` broke every
  Book example that sorts Doubles. The extension-method spellings are still
  unannotated and compile on every target, which is the evidence that the
  annotations were needed for *free* functions specifically: a method's
  receiver fixes its type at the call site, a free function's parameter does
  not.
- `split` takes a delimiter that is a heap string, and `String#isInt` takes a
  heap string input, which is what a module function's own parameter is. That
  is what `std.string`'s `count` and `parseIntOr` needed (issue #642).
- A lambda passed as an *argument* carries the frame slots in scope where it
  was written, the way a lambda a function returns already did since #621.
  `intern_lambda` captures them, so `(y) => y == x` keeps the `x` it was
  written against -- the shape of every caller-supplied bound, and what
  `std.list`'s `contains` is (issue #645).
- A lambda whose body is a lambda can be bound and applied on aarch64, both
  through a name (`val inner = outer(2)`) and directly (`outer(2)(3)`). The
  producer being a lambda rather than a definition is a second path into
  `returned_lambda_binding`: there is no function-table entry to look the
  callee up in, so the lambda's own parameters become the captures. Three
  levels deep is still refused -- the middle lambda's capture is not carried
  when it is itself produced by a call (issue #632).
- CI runs every `tests/cross-exec/` fixture a second time under
  `--gc-stress --gc-poison` on Linux, against the same evaluator output, and
  the Windows target has a GC test at all. Neither existed: the flags did not
  appear in `ci.yml`, and of the 39 GC tests 30 were gated to Linux and 7 to
  macOS with none on Windows -- which shares x86-64's collector. The fixtures
  are where the newest work lands, so they are the most likely to carry a
  fresh rooting mistake, and a mis-rooted pointer only shows up when a
  collection fires at the wrong moment (issue #653).
- A generic definition's type variables are solved from a variable *inside* a
  parameter's annotation, not only from one that is the whole annotation:
  `xs: List<'a>` against a `List<Int>` argument says `'a` is `Int`. The
  solutions are then substituted into the *return* annotation too, so a return
  like `List<{ item: 'a; index: Int }>` -- `std.list`'s `zipWithIndex` --
  resolves instead of being given up on, which the body then disagreed with
  (issue #649).
- aarch64 holds a map in a list (`ListElem::Map`, over scalar key and value
  types, since `ListElem` is `Copy`). Printing such a list is still refused:
  it would need the map renderer without its trailing newline, which
  `emit_println_map` does not separate out (issue #635, holding but not
  printing).
- aarch64 prints a map that is an element of something else. `emit_print_map`
  is the renderer without the trailing newline and `emit_println_map` is it
  plus the newline, so a list of maps -- what grouping produces -- renders at
  both levels. A list of *sets* is still refused there for the same reason
  maps were: `ListElem` has no entry for one (issue #635).
- aarch64 renders a Double whose value is only known at run time. It follows
  the shape x86-64 already had: a whole number is its digits plus `.0`, and a
  fraction is recovered exactly from the bit pattern as `M1 * 5^k` scaled by
  `10^-k`, bounded so the numerator fits an i64 and so the exact expansion is
  short enough (fifteen significant digits) to be the same text Rust's
  shortest-round-trip formatter produces. Anything outside that -- NaN, an
  infinity, or a longer expansion -- is refused at run time with the same
  message x86-64 uses, rather than approximated: two builds of one program
  disagreeing quietly is worse than either answer. The renderer reaches
  `println`, list/set/map elements, interpolation holes, `toString`, record
  fields and both kinds of enum payload (issue #644).
- That renderer is emitted only when declining would fail the build. On the
  aarch64 host default the driver retries through the portable C backend, which
  renders *every* Double, so a partial renderer there would trade a working
  program for a run-time trap; `NativeCompilerConfig::fallback_backend_available`
  says which situation the build is in, and the backend declines when a
  fallback exists. A Double the folder can answer never reaches the renderer at
  all, so the host default keeps compiling those directly.
- x86-64 makes a Double at run time: `double` of a run-time Int, and `sqrt` /
  `abs` of a run-time Double. Before this the backend could only fold a Double
  it already knew, so its own decimal formatter was unreachable.
- x86-64 gives a run-time Double in a collection literal a spill slot.
  `compiled_literal_value_from_native` spilled `Int` and `Bool` -- the values
  that live in Rax -- but not a `RuntimeDouble`, which lives in Rax the same
  way. A list of them therefore rendered from a register the next element had
  already overwritten, and printed `[null, null]` while compiling clean and
  exiting zero. This was unreachable until run-time Doubles existed.
- x86-64 admits a user-declared enum value into a list, set or map literal
  (issues #620, #648). A collection element there is a compile-time cell, and a
  cell is invisible to the collector, which is why a GC pointer was refused
  outright: the renderer would have read an address a collection had already
  moved or freed. The cells are shadow-stack roots now -- `emit_literal_root_seed`
  pushes one entry per cell once at startup, which is also why the push cannot
  sit beside the literal (a literal in a loop would push per iteration). Both
  root walks skip a null slot, so seeding a cell before it is written is safe.
  Rendering needs the enum's identity, which the pointer does not carry, so the
  shape published by the `__enum_shape_named` marker is recorded beside the
  cell and read back by the element renderer.
- aarch64's `toString` renders everything a `#{...}` hole does. The two had
  drifted -- a hole took a collection or an enum, `toString` took only the
  scalars -- and they share `emit_value_to_str` now.
- x86-64 pads an *empty* list branch of an `if` up to the other branch's
  length. The padding copies a template from the branch's own elements, and an
  empty branch has none, so `[] else [1 2]` was refused while `[1] else []`
  built -- a difference in which side the empty literal sat on rather than in
  what the program meant. The placeholders are never read (the branch's
  run-time length is zero); they exist so both branches agree on the output's
  capacity, which is what the null-list branch beside it already fabricated for
  the same reason. Scalar Int, map and set branches build now; a branch whose
  other side holds strings, bools or nested lists still refuses, because the
  placeholder is typed `Int` and the copy into the shared output checks that
  the two agree (issue #641, partially).
- x86-64 binds a list of enum values to a `val`, and reads an element back out
  of one (issue #663). Three things were in the way, and each would have been a
  wrong answer on its own. The literal took the *static* path, because
  `expr_may_yield_runtime_list_element` did not know an expression can build a
  GC object. Printing a bound list took the element-by-element fd printer,
  which reads a heap pointer as an integer, so the list printed as addresses --
  a bound list is rendered through the buffer path instead, which knows to name
  the enum. And taking an element out did not republish which enum it is, so
  `head(xs)` produced a value nothing downstream could print or match on;
  `emit_compiled_literal_value` republishes the shape recorded beside the cell.
  Printing a heap pointer with no shape is now a refusal rather than an
  address.
- A call carries where it came from (`CallOrigin`). The language has no
  free-standing `get` / `containsKey` / `containsValue` -- only `Map#get(m, k)`
  and `m.get(k)` -- but codegen reached them by the bare name, so
  `klassic build` compiled programs `klassic` refuses to run: the one place
  measured where a backend was *more* permissive than the evaluator. Refusing
  the bare name is not enough on its own, because the dot form is lowered to a
  call on that same name; the two are distinguished by whether the call is what
  the program wrote or one this backend synthesized while lowering something
  else (issue #667). aarch64 had the same divergence and tells the two apart
  the same way, at its own call site -- the two backends resolve the name
  independently, so fixing one says nothing about the other.
- A branch that never returns contributes no list length rather than an
  unknown one. The enum lowering ends every `match` in `__match_fail()`, so the
  innermost `if` of a lowered match had no length hint at all; the join above
  it then fixed a static length from one side and refused the other for
  disagreeing with it, which is why `std.option`'s `toList` did not build while
  the same shape written as an `if` did. Skipping the diverging branch gives
  the join the *maximum over the arms that can return*, which is also the
  capacity -- forcing a dynamic length without that (tried, reverted) made the
  widest arm print truncated (issue #641).
- A set removes a duplicate heap value by comparing contents, not addresses.
  Letting an enum into a collection made two separately built `Sm(1)`s reach
  the dedup as two different pointers, and the comparison answered "different"
  for anything that was not an Int or a Bool, so `%(Sm(1) Sm(1) Nn)` kept all
  three. Both backends compare with `gc_deep_equal` now -- the routine `==` and
  `assertResult` already used on a heap value -- x86-64 in its slot comparison
  and aarch64 through a third membership scan beside the scalar and string
  ones. A `RuntimeDouble` had the same hole and compares by bit pattern plus
  the `0.0 == -0.0` case the evaluator dedups (issue #670).
- aarch64's `==` compares a heap value's contents. It compared the pointers,
  so two separately built `Sm(1)`s were unequal -- and so were two `Nn`s, which
  carry nothing that could differ. x86-64 had always used `gc_deep_equal` here;
  aarch64 now does too, in the operator itself, in `emit_list_eq`'s element
  comparison, and in the map builtins' scans (which shared one shape and are a
  single helper now). A map joins the same path: its chain of two-slot entries
  compares structurally, and its equality is insertion-ordered, which is what
  the walk gives (issue #672).
- The workspace keeps crate boundaries explicit so future optimizer or runtime
  work can stay isolated.

## Engineering Work

Generational GC migration adds shared C/PortableAsm components for nonmoving
root cells, lifetime leases, bounded inventory discovery and detach progress.
The helpers retain owner contexts until their native resources are released;
detach reports work that the caller must perform outside the registry lock.
Native barrier buffers now publish and transfer complete entries to bounded
worker batches. Generation-tagged metadata leases retain pages across buffer
consumption and reject stale tokens after slot reuse. Page reservation excludes
held metadata. Canonical references select run-head leases using published
object starts, including starts in tail pages; graph jobs release by token.
Mark stamps now commit with queue insertion, worker claims retain
in-flight work, and bounded atomic heap scans feed child jobs. Prepared per-object
overflow cells allow child admission even when all ordinary task slots are
claimed; deferred jobs remain counted and refill one slot at a time. A stationary
heap fixture connects roots and delayed SATB entries to two-worker graph marking.
Native metadata charges now share the page-pool budget. The graph fixture admits
task/mark-record/lease storage before object allocation and returns its charge
after worker/job retirement. The generational TLAB leaf now consumes a prepared
stable mark record and publishes its pointer in the object header; full arenas
leave the heap unchanged. Production OS admission/refill still needs integration.
Forwarding ownership now uses a shared C/emitted atomic tagged word; a
source guard closes admission and drains existing actors before copy. The
fixture checks delayed source users, competing copies and retained-only reopen.
Production guard coverage and phase adoption remain unfinished.
Published-page retirement, production phase/barrier integration and remembered-set
consumers remain separate work.
C sanitizers, emitted x86 execution and ARM instruction replay validate these
components. Normal programs still use the legacy collector. Production integration and
remaining acceptance gates are tracked in [GC capabilities](gc/capabilities.md).

1. Keep Rust tests aligned with newly promoted `.kl` examples.
2. Move shared runtime code from `klassic-eval` into `klassic-runtime` when it
   reduces coupling.
3. Keep CLI and REPL behavior covered by integration tests.

Generational TLAB allocation now installs stable source forwarding cells before
object-start publication. C and PortableAsm share bounded metadata-only lookup,
allowing the actual mark-graph fixture to acquire source guards before header
reads and bounded scans. Forward-table backing is admitted with graph metadata;
production refill, retirement, moving barrier integration and default
Generational collector selection remain open.

A shared C/PortableAsm resolver now composes source-table lookup, forwarding
READ and source guard admission in one bounded step. Protected-source chain
fixtures preserve a strong root across each forwarding handoff, including root
journal exhaustion; ordinary graph scans and copy-race source users call the
same resolver. Full public barriers, phase adoption and default generational
integration remain open.

Physical relocation copying and complete-copy forwarding publication now have
shared C/PortableAsm leaves. Each slice copies at most 256 payload bytes after
checking claim ownership, drained source admission and disjoint committed
ranges; the destination shares its source MarkRecord. Competing-copy and
protected two-hop fixtures use these leaves. Production candidate preparation,
promotion/remsets, retirement and default Generational integration remain open.


The shared generational handshake now maintains a lock-protected intrusive
thread inventory in C and both emitted ISAs. Graph integration traverses all
registered owners for root certificates and pending buffers; production cycle
orchestration and the default generational migration remain incomplete.

The generational mark-end check now has matching C and PortableAsm implementations,
bound to an active completed handshake and reusing root-audit/queue checks. Real
graph integration calls the shared helper; production cycle transitions and the
default generational collector remain unfinished.

The shared generational marking boundary now performs real MarkEndCheck to
ConcurrentMark/Select transitions and a second adoption rendezvous before owner
resume. C and both emitted ISAs share the protocol; the real-worker graph caught
and now covers native entry racing phase publication after poll. Whole-cycle
requests, remaining phases and default generational migration are still open.

The shared cycle-ticket ledger now tracks fresh requests, starts and whole-cycle
completion independently for Young/Major. The current C collector uses its Major
lane for real full collections, with deterministic late-request tests; direct
helpers share the contract but production generational scheduling is unfinished.

The C cycle-ticket await now enters native blocking and sleeps on a dedicated
completion condition, with predicate rechecks and controlled managed reentry.
Real collector tests force wake-before-wait, spurious wakes and reentry races,
and wake 1/2/8 rooted owners. Mixed consecutive-ticket cohorts also prove that
current waiters return while next-cycle waiters remain blocked, with per-owner
wait accounting. Direct generational wait integration remains open.

Prepared MarkStart now uses the shared C/PortableAsm phase coordinator for two
adoption rendezvous before ConcurrentMark work. Both OS graph workers register
before activation; epoch/color preparation, whole cycles and default migration
remain unfinished.

Precise remembered slot banks now share C/PortableAsm RECORD/FLIP/TAKE/ACK/CHECK
operations. The guarded-store relocation fixture replays a captured buffered
owner into its moved destination slot after a flip. Global Young termination,
promotion, inventory retirement and default runtime activation remain open.

The shared Young mark-end predicate now includes aggregate remembered-page work:
unflipped sets, pending slots and active claims block completion without a page
scan. Registered C/PortableAsm operations maintain those counts, and moved-buffer
fixtures use the wrapper. Production Old-page registration and whole cycles
remain unfinished.

A shared remembered-load leaf now transfers a retained Old slot claim into a
reserved output root. OS-backed conformance connects it through owner/referent
moves to a Young mark queue: journal retry retains the claim, and only a
successful mark handoff permits ACK. This is a controlled integration fixture;
production consumer scheduling, page retirement and default activation remain
unfinished.

Canonical mark routing now shares guarded preparation across C/PortableAsm.
Young work skips null and canonical Old targets while preserving cleanup
ownership; Old work includes Young intermediaries. Remembered fixtures route
null, Young and promoted Old results without clearing interposed current-bank
records. Production dispatch and generational cycle scheduling remain open.

Moved remembered claims now transfer their slot banks and pending obligation
between registered Old pages in the shared C/PortableAsm path. Actual-page
fixtures retain aggregate work across that transfer and revisit canonical slots
after another flip. Staged old-location records remain work requiring another
remap; source inventory emptiness does not authorize metadata retirement.
Production dispatch, retirement and default generational activation remain open.

Remembered slot claims now have a metadata-only owner-candidate lookup shared
by C/PortableAsm. It respects forwarding-table/allocation publication ordering,
validates source starts and preserves nonzero field offsets across protected
source moves. The actual slot read still requires canonical descriptor access;
production live-owner binding, dispatch and retirement remain unfinished.

The shared C/emitted mark-graph fixture now dispatches remembered slots through
registered OS workers: an otherwise unreachable Young child is marked from an
Old slot, with real mark-end retries while the slot is pending or claimed.
Worker output roots, journals and segment retirement participate in the same
registry. The production collector and default migration remain unfinished.

Registered remembered-worker tests now cover journal-full load/release retries
and a phase rendezvous between guarded load and mark handoff. Bounded journal
consumption completes its claim before polling; the remembered claim and output
root remain live until mark handoff. Production integration remains open.

Remembered-page dispatch now has a shared bounded C/PortableAsm cursor that
retains native registry membership across polls. Active walks prevent page-set
unlink and next-epoch BEGIN, and participate in Young mark-end checks. The
registered-worker integration walks/locally flips an empty Old page before
claiming another page's slot, then transfers lifetime to that claim. Production
live-owner binding, retirement and default activation remain unfinished.

The registered remembered consumer now continues dispatch after its first ACK.
A late previous-epoch record injected during a live claim survives that ACK
and is consumed by a second worker pass; progress counters do not substitute
for inventory/queue/producer termination. Default generational integration
and production owner lifetime management remain open.

Remembered workers can now acquire an Old run's metadata from the retained
slot claim and captured incarnation, without a preknown owner GcRef. The
shared C/PortableAsm helper preserves state on failure and works with protected
source mappings; owner lookup, liveness and canonical descriptor validation
remain separate. Production integration/default activation are still open.

Registered remembered-worker integration now retries claim-derived metadata
acquisition after a genuinely full lease pool. The claimant retains its job
while native-blocked, adopts the updated phase on reentry, and resumes after
token release. Production stall scheduling, reservation and OOM policy remain
open alongside the default generational migration.

The generational remembered-worker pressure fixture uses OS condition-variable
wait/wake while BlockedNative, with the predicate and token release protected by
the registry mutex. Shared C and emitted leaves still run in the same harness;
production collector scheduling and default migration remain incomplete.

The remembered consumer now publishes its owner into a registered root and
uses the shared RootAccess operation to journal each forwarding hop before
polling. A real-worker fixture moves an Old owner twice, performs a phase
rendezvous between hops, and decommits both source mappings before the final
guarded field load. Owner/output journal pressure and root retirement are
checked together with delayed remembered records. Metadata exhaustion between
hops uses a registered native condition wait while retaining the owner root;
resumption adopts the phase and retries after a second move and token release. Journal offers and mark
scans still rely on a fixture-only no-poll resolver; production retry
scheduling, source retirement and default activation remain incomplete.

Default direct GC slow-load self-healing and mark-trace recoloring now use CAS
against the originally observed colored value, matching the C/LLVM runtime.
Concurrent logical stores cannot be overwritten by a stale repair; failed
repair still returns/marks the original resolved observation. C forced-store
races and a test executing the production x86 emitters cover this migration
fix. Full generational store/publication and moving-source contracts remain open.

The production C/LLVM legacy collector retries MarkEnd when its quiescent root
rescan/worklist check finds work. It resumes mutators and traces concurrently
without resetting the mark epoch; only an empty end check permits ghost
retirement and sweep. A late-frontier regression checks 16 actual cycles with
mutator progress outside the pause. Root/sweep/selection pauses and the direct
legacy synchronous termination paths remain open migration work.

C/LLVM legacy mark quanta now charge object openings and individual fields,
retaining an unfinished payload cursor across calls. Completion includes that
cursor even when the shared queue is empty. Tests cover large record/list scans,
null fields and actual collection after bounded scans. This relies on the
legacy single-marker, mark-before-relocate lifecycle; direct trace and the full
generational pipeline remain separate migration work.

Shared direct GC tracing now budgets object openings and pointer fields with
persistent cursor/end cells on ELF, PE and Mach-O. Allocation completion and
synchronous drain include unfinished scans; fresh/restarted marking clears
scan state. Emitted x86 tests exercise actual trace/drain/allocation routines,
and a 2048-reference Klassic list survives repeated collections with and
without poison. This bounds each trace call, not legacy synchronous drain,
root/sweep pauses or the unfinished generational collector as a whole.

C/LLVM legacy pointer stores now pre-mark overwritten/current targets during
Mark and publish by CAS, rechecking a competing value on failure. Pointer
payloads are zeroed before black allocation returns; forwarded new values are
canonicalized before coloring. A new C store suite covers real last-edge
removal and controlled black-initialization/competing-store schedules. This
remains legacy immediate assistance, with generation-aware buffers, direct
store parity and concurrent relocation source guards still to integrate.

Pointer-valued `__gc_write` now calls a shared mark-aware store routine on
ELF/PE/Mach-O: canonical new target and observed old target are marked before
CAS publication, with competing values rechecked on failure. The emitted x86
harness uses the real mark visitor, including a deterministic failed-CAS
schedule; existing native GC regressions cover the compiler connection. This
is one typed write funnel, not full list/closure/container barrier coverage or
concurrent relocation protection.

AArch64 record and cons-cell construction, including list reversal, also use
that shared pointer-store routine. A preserving trampoline retains live
constructor registers across its no-poll call. These paths now protect old/new
referents under legacy marking; generation-specific buffering and source-access
exclusion are still required before concurrent generational default migration.

Runtime-map key/value projections use the typed element-cell representation,
with independent snapshot storage and a projected dynamic length. They no longer
route `RuntimeList` metadata into the obsolete heap-pointer-array copy helper.
The access inventory distinguishes these typed storage/root copies from actual
heap-field barrier sites.


The registered mark-worker fixture now retargets moved in-flight array claims
between bounded scans. Queue-owned metadata leases survive until authenticated
claim replacement; separate access leases cover forwarding and guarded reads.
Cursor and logical record identity persist, stale receipts reject, and protected
source-page tests ensure later slices use the destination. Initial scan lease
exhaustion retains the complete claim through a registered native wait and
phase adoption. If forwarding-destination acquisition fills the pool, temporary
access ownership is released and retry starts at the unchanged queue claim
after native wait. Busy scan resolution releases temporary ownership and
polls the registered phase protocol before retry; delayed publication tests
require a rendezvous while forwarding is still claimed. Offer pressure,
multihop budgeting, source retirement and generational default activation
are still incomplete.


Graph workers now register bounded pending-child root segments before marking.
Nonnull scan results move into those roots before polling and are reread after
metadata-pressure waits; copied worker journal claims remain unacknowledged
through offer retries. Parent cursors advance after all handoffs and root/journal
cleanup. Shared lifecycle retirement clears the segments before worker detach.
This closes the fixture's private-child-reference gap. Worker offers also poll
on Busy while retaining their root or journal producer, and delayed child
publication tests require a rendezvous before marking starts. Target admission
and installation share the heap lock with readers of already-installed objects.
Production coordinator scheduling, retirement and default migration remain open.

The shared generational worker fixture injects scan metadata exhaustion under
the acquisition mutex immediately before the partial-array claimant asks for
its lease. A TSan/debugger reproduction showed that rendezvous-time exhaustion
could be undone by a concurrent token return, leaving the test coordinator
waiting for a FULL notification that never occurred. The corrected schedule
retains native-wait, phase-adoption and claim-preservation checks.

The shared generational remembered-worker fixture now retries queue handoff
through its registered output root instead of requiring immediate metadata
capacity. Its Young-cycle pressure schedule verifies that the child and slot
claim survive native waiting and phase adoption before queue publication.

Rooted offers in the shared generational worker fixture use one RootAccess
step per forwarding edge and poll only after publishing the edge in the root.
Canonical guards feed the existing queue route directly. The C/emitted
regression performs two child moves with real phase rendezvous between root
adoptions before allowing queue publication; immutable journal offers and
scan claims retain their separate chain-resolution limitations.

The C runtime's optional GC log now distinguishes action time, request-to-safe
latency, the stopped interval through release, and each mutator's park-to-resume
interval. An early parker's wait for later owners is included; native-blocked
owners and calls without a request create no park sample. The actual handshake
paths have deterministic-clock sanitizer coverage, and LLVM logging checks
use the OS monotonic clock. These aggregate legacy metrics do not establish
generational latency or replace the remaining performance matrix.

The C timing regression now also forces two real rendezvous before either
mutator can resume. The shared locked operation is reused by the production
wrapper and the controlled schedule; park accounting must retain the whole
continuous interval while recording the two actions separately.

Shared generational worker journal offers now advance their private COPY
cursor one forwarding edge at a time while retaining the producer claim and
matching metadata token across polls. Full destination capacity leaves that
cursor intact during native waiting. The C/emitted schedule checks both hops,
unchanged producer entries and mark-end rejection before queue handoff. This
remains integration-fixture work; source retirement and default activation
are not inferred from it.

The shared generational scan worker now retains its original queue receipt
while a separate metadata-protected cursor follows one forwarding edge per
poll. Canonical guarded preparation alone permits retargeting. Tests cover
64 pre-retarget rendezvous, 48 second array moves, destination pressure with
both tokens retained, and the existing 16 protected source pages. This does
not activate the generational collector or prove metadata retirement.

The shared generational ABI now includes guarded physical slot repair in C
and PortableAsm. It validates the reference slot/phase and uses exact-observed
CAS, preserving logical stores without adding mutator barrier records. Caller
identity/liveness obligations remain explicit. The candidate is used in moving
graph and stale-heal/store/copy interleavings; full-memory cases also replay on
ARM emulation. Default collector migration and source retirement remain open.

Concurrent root inventory scans now have a C/shared-emitter exact-CAS repair
operation authenticated by the scanner's native lease. The moving-graph fixture
uses it to remap registered array roots while preserving observed colors,
logical revisions and publication journals. Delayed repairs preserve owner
stores/releases. This does not yet establish a complete root remap certificate
or enable source/address reuse in the default collector.

The root walker now retains one counted snapshot through forwarding-edge polls
and acknowledges it by lease serial plus captured index. Pending snapshots
block iterator advance and alternate scans. The moving graph uses this durable
record for mark handoff and root repair instead of requiring a no-poll offer;
production retirement and independent generation coordination remain open.

The moving graph now runs a root audit on its own registered OS worker, using
that worker's context for guards and phase adoption. Forced source/destination
metadata waits cross real phase retries; owner null stores during the wait
survive delayed repair. The scanner detaches and joins before native storage
is released. This remains conformance integration rather than default activation.

The generational conformance pipeline now enrolls moves in a relocation admission
gate until publication or private-copy cleanup plus source retention. Its OS-backed
failure schedules retain usable source objects at four pre-installation stages,
while successful moves reuse the private target space. Empty admission alone does
not authorize uncommit: a retained forwarding entry still prevents source sealing.
These C/shared-emitter integration tests do not switch the default collector or
supply production cancellation and final metadata retirement.

Installed relocation targets now have an explicit conformance recovery path:
interrupted jobs retain ownership and their admission permits, finish or verify
forwarding, then release once. Installed metadata cannot use private-copy cleanup.
Successful fixture source runs are sealed with closed/empty admission before OS
decommit; retained sources remain mapped. Production durable-job rescheduling
and generation-specific recovery remain to be connected.

Installed relocation jobs now use a shared C/PortableAsm native receipt that binds
the original claim and exact destination to a live admission permit serial/epoch.
Recovery distinguishes pending publication from authenticated completion and
rejects copied controls or completion after permit release. The conformance
pipeline uses this helper for all installed objects; production durable storage,
exclusive scheduling and generation handoff remain caller responsibilities.

A relocation permit now binds one installed job until explicit FINISH verifies
its checked forwarding publication. Gate RELEASE rejects bound jobs, including
a job whose CHECK succeeded. Both the OS-backed pipeline and concurrent moving
graph use the C/shared-emitter binding; private-copy cleanup and one permit per
source claim still require scheduler ownership.

Installed relocation completion now has one resumable C/shared-PortableAsm
runtime funnel: bind, publish/check, FINISH, release. The OS-backed pipeline and
concurrent graph call this funnel, including resumption after publication.
Ordinary direct/LLVM program lowering still uses the legacy header/reference
contract and must migrate allocation, roots and barriers together before this
runtime can become the default collector.

The common relocation entry funnel now acquires admission before claiming a
source and derives the forwarding ticket from its permit serial. Losing attempts
return their permits. Installed-job validation requires the same serial, linking
entry through completion within the canonical heap gate. Pipeline and concurrent
graph moves use this shared C/emitted path; source liveness/metadata leasing and
production heap-gate/scheduler wiring remain separate responsibilities.

Private relocation cleanup now has a bounded C/shared-emitter cursor: at most
256 bytes are cleared per call after validating the frozen claim and unchanged
target top. The OS-backed pipeline retains its permit through cleanup, then
retains the source or prepares a fresh copy request. Installed target ranges
cannot use this cleanup path. Production cancellation scheduling remains open.

The generational conformance runtime now shares a bounded relocation cancellation
funnel across C/x86/ARM: private cleanup, source retention, guarded access reopening
and permit release. The OS-backed target pipeline uses it for 32 cancellation
rounds; ordinary compiler output still uses the legacy GC ABI.

The generational C/shared emitter now provides finite TLAB allocation into an
already reserved empty output root. Journal/refill failures precede allocation;
success journals and roots the initializing object before returning. The real
page-mapping fixture uses this path, while ordinary native lowering remains legacy.

Moving-graph construction now uses shared rooted allocation while a registered
OS observer holds root leases and scans publications. A one-entry journal forces
pre-allocation flush retries; all construction roots and journal claims retire
before the existing moving/marking workload starts. Active-mark allocation and
ordinary compiler integration remain separate unfinished work.

Generational mark routing now distinguishes a validated initializing header
(WAIT, ownership preserved) from malformed input. Root/journal offer adapters
exit guards before retrying; ordinary field barriers and direct mark preparation
continue to reject unpublished payloads. Active-mark allocation integration is
not yet complete.

Native x86 scope exit now removes shadow roots before releasing their stack
storage, so the retirement call's return address cannot overwrite a registered
slot. A generated-code observer regression covers 1/2/8 roots; generational
RootHandle lowering remains tracked in `docs/gc/compiler-migration.md`.

The generational conformance runtime now shares Select-to-RelocateStart-to-
ConcurrentRelocate adoption in C and direct x86-64/AArch64 emission. Two worker
rendezvous keep relocation admission closed until the new remap snapshot is
adopted, including counted private-producer and address-guard gates. The graph
owner uses this boundary before selected-survivor placement; ordinary native
programs still use the legacy collector, and Retire/Idle cycle completion remains
open (see `docs/gc/compiler-migration.md`).

The shared generational phase coordinator also admits ConcurrentRelocate-to-
Retire only after move admission is closed and drained. Actor adoption completes
without reopening the gate; the graph's cooperative audits and root cleanup now
run in that phase. Source/metadata retirement proofs and Idle/cycle completion
remain separate unfinished work.

A separate shared Retire root-audit entry now rejects any changed phase snapshot
or owner revision. The conformance owner keeps registered roots across promotion,
repairs them through leased pending snapshots and exact CAS, rejects a later
logical root update, and re-audits under a final handshake. This does not switch
ordinary programs to the new ABI or authorize source reuse/cycle completion.

Retire owner certification now also waits for context buffers, registered
consumers and private producers, including owners without root segments. A
conservative old-reference transport fixture verifies publication, COPY retention
and ACK/metadata cleanup before certification; full source retirement remains open.

A shared read-only Retire inventory predicate now combines completed root audits,
all registered managed/native owner certificates, selected queue drainage and
remembered work under one active rendezvous. It is connected to the conformance
graph's stale-root and retained-job cases; heap/forwarding/source reuse and full
cycle completion remain separate obligations.

The generational shared emitter now includes a bounded uncommitted-source
metadata retirement transaction. It binds cleanup ownership to one request,
blocks on leases/unfinished cleanup, releases one tail per slice and credits
bitmap bytes once. An exclusive OS-backed fixture verifies same-range recommit
with a new ObjectId while the moved object keeps its identity and payload; the
ordinary collector and full concurrent-cycle retirement remain unconverted.


The joined-worker generational graph now owns retiring source forwarding tables
separately from live graph storage. Full-range forwarding/heap/root audits and
rendezvous-bound inventory checks feed SourceRetire, with actual native table
and bitmap frees outside the heap lock, exact metadata credits and surviving
canonical identity checks. This remains an exclusive post-worker conformance
owner; ordinary runtime activation and complete concurrent retirement are open.


A shared rooted scalar owner now canonicalizes a retained receiver root, performs
one descriptor-checked scalar load/store and releases its guard and lease through
explicit lock-domain steps. C and direct generated code preserve exactly-once
access across abort and cleanup retries, including decommitted forwarding
sources in OS-backed tests. Standard compiler lowering remains on the legacy
collector and still needs the full generational runtime connection.


Existing-root value preparation now shares the rooted-load mark, root-color
publication and cancellation controller in C and direct generated code. It skips
field observation/healing, preserves the logical root and supports snapshot
restart and rearm. This supplies a preparation stage for reference operations;
complete store/CAS ownership and ordinary compiler integration remain open.


Prepared-root store commit now rereads a retained marked root under the receiver
guard and feeds current store colors into the existing pre-barrier/CAS. C and
direct emitters preserve transferred lease ownership even when CAS loses, while
leaving desired scratch empty. The OS-backed preparation pipeline exercises real
SATB lease handoff; full public store retry/cancellation and default integration
remain open.


A rooted store attempt now owns receiver access and buffer-entry leases across
one commit, abort and sliced cleanup in both C and direct code. Failed partial
admission exits its guard before releasing metadata; transferred leases stay
with consumers, including on a losing CAS. The prepared-value OS pipeline uses
this owner. The outer public store retry/admission controller and default
compiler integration remain unfinished.


The composed `RootedStore` now retains its own private-producer obligation across
existing-root preparation, rooted field observation, CAS and cleanup. C and
shared direct code retry only after dropping guards and untransferred leases;
cancellation preserves a successful commit. The OS-backed pipeline invokes
this controller for its 128 stores. Runtime lock/assist and poll/rearm dispatch, plus ordinary compiler lowering,
remain to be connected.


Cancelled rooted stores can now rearm after resuming Running. Rearm rejects
remaining local access/lease obligations and clears obsolete observation and
snapshot state, requiring new registry admission before work resumes. Successful
stores stay complete. C/direct OS-backed schedules and emitted ARM worker flows
exercise changed fields across the handshake; ordinary call lowering is pending.


`RootedStoreRuntime` now supplies native heap/registry/queue lock bindings to a
shared C/direct slow-store dispatcher. It automatically admits fresh requests
and recaptures preparation snapshots, while guarded ACCESS remains free of
native lock calls. A shared native-callback bridge handles SysV, Win64 and ARM
calling conventions. Ordinary startup still needs the coherent heap/root ABI
migration and runtime bindings; this dispatcher does not activate generational
collection in ordinary programs.

The slow-store dispatch conformance now also runs 1/2/8 OS mutators against a
shared field with independent registered contexts, roots and common native locks. Forced
stale CAS attempts must retry after cleanup; post-join consumers verify complete
buffer entries and metadata lease conservation. This fixed-epoch fixture does
not activate ordinary generational collection or prove concurrent cycle closure.

The shared-store OS fixture also now coordinates a snapshot handshake while
stores remain admitted. Owners cancel with live guards/leases, clean up before
ACK, and rearm/readmit after resuming. Previously queued mark work survives the
rendezvous. This exercises runtime scheduling contracts with generated store
code, but does not retire epochs or connect the ordinary compiler ABI.

Shared-store conformance now includes one-entry barrier rings drained by a
concurrent native worker. Actual ring pressure forces guarded store cleanup
before waiting; SATB offers and exact remembered-slot registration complete
before buffer ACK. The fixed Old-object graph validates retry progress and
lease ownership across the worker handoff. Generic moving-graph consumption
and ordinary-program integration remain open.

The concurrent buffer-consumer fixture now acquires independent SATB referent
leases while retaining the entry's owner lease through all generation handoffs.
An Old-owner/Young-target schedule checks distinct pages and incarnations, both
mark queues, and source-slot remembered recording under buffer pressure. This
is conformance integration of existing primitives; ordinary collection and
moving-source consumption are still unfinished.

A load-side native-lock dispatcher now complements the store entry in C and
shared direct emission. It performs fresh or restarted snapshot admission,
selects heap/queue mutexes, and leaves guarded access free of lock callbacks.
Cancelled captured loads rearm without rereading their field. Concurrent
load/store and captured-result tests exercise this entry; ordinary compiler
startup/allocation/root ABI integration is still required.

The C/shared-direct `gc_barrier_poll` entry now connects a rooted load/store's
bounded cancellation cleanup to registry polling and post-resume rearm. It
returns explicit park/assistance statuses and performs no OS wait loop. Only
clean terminal controls can poll; completed operations cannot replay. Ordinary
compiler ABI migration and the outer assistance/scheduling loop remain open.

`gc_barrier_assist` supplies finite TLAB close and buffer-publication actions
for the barrier poll loop in C/shared direct code. Close finds the owned run
head under the heap mutex; publication exposes complete entries without
consuming them or releasing their leases. Success requests another poll.
General scheduling/pressure assistance and ordinary ABI integration remain open.


Committed native root mappings can now be published into the owner scope and
registry through C/shared direct code. Package validation precedes registration;
the backing charge survives retirement and every reader lease. OS-backed tests
connect publication to complete disposal, and ARM checks exact state changes.
This does not activate the new ABI in ordinary compiler output.


The OS-backed allocation owner now publishes startup, growth and caller-return
root packages through the committed native publisher. It retains the generated
entry until all scopes retire and verifies the caller return after callee
storage unmapping. This connects conformance startup to allocation and cleanup;
ordinary compiler startup still needs the complete new runtime ownership.


The 1/2/8-mutator shared-slot owner now uses registered root scopes and API root
publication. Joined-owner teardown routes leased root/journal values through
both retained mark queues before cleanup and detach, including independent
Old-owner/Young-child metadata leases. This improves barrier-owner integration;
ordinary runtime ownership and complete collection cycles remain unfinished.


The concurrent barrier owner now drains registered root journals while its
1/2/8 mutators run. Eight-entry rings force clean FLUSH retries; counted batches
retain both old/new references through Young/Old queue handoff before ACK.
Per-record spill/refill handles bounded mark queue saturation. Ordinary compiler
integration and complete moving collection cycles remain open.


Counted pending references now have a C/shared-direct one-edge forwarding entry.
It retains source metadata on pressure and acquires the destination lease before
releasing the source. The live journal owner uses it before marking. This is a
bounded runtime primitive; counted producer lifetime, guarded canonical access
and full cycle/ordinary compiler integration remain separate obligations.


The protected two-hop relocation owner now consumes registered copied journal
items through pending follow after clearing their source root. Forced metadata
pressure retains the journal and source token; retry reaches a guarded canonical
payload without reading either inaccessible source page. This idle-phase
conformance path does not establish a complete concurrent moving collector.


C/shared direct pending access now retries movement between forwarding checks
and canonical guard acquisition. It discards a newly observed private destination
while retaining the counted original reference and token; READY retains the
actual guard until EXIT. The live-journal consumer uses this path. Full moving
collector and ordinary compiler integration remain unfinished.


The pending journal owner now exercises a distinct OS mover between follow DONE
and guard acquisition. It waits in native context state while retaining the
journal/source leases; after physical source protection it discards the observed
destination and retries to the guarded canonical object. This deterministic
interleaving is conformance evidence, not complete cycle/compiler integration.


The generational conformance ABI now shares weak-table scan ownership and the
complete per-entry capture/access/commit/cancel lifecycle between C and direct
x86/ARM emission. Bounded scan steps retain admission closure through incomplete
coverage or cleanup, and cancelled extant slots are retried. These helpers run
in joined mark/weak/relocation and two-OS-actor fixtures. The shared relocation
handoff starts phase adoption before releasing weak claims; ordinary compiler
and runtime migration remain incomplete.

The joined weak conformance sequence also invokes the emitted mark-admission
owner directly, including load-before-close RETRY and close-before-load SELECT.
The ordinary collector has not been switched by this test integration.


Page pin admission now has a C runtime-owner registry indexed by authenticated
run-head metadata leases. Each bound record owns an independent lease and a
page gate; outstanding pins prevent selection and unbind, while selection
prevents new pins. A marked-relocation bridge checks the selected page,
incarnation, source bounds and generation before registering the mover. Serial
history survives unbind/rebind. This remains conformance infrastructure:
normal runtime inventory allocation, rooted canonical pin acquisition/native
cleanup and all ordinary selection/retirement paths are not yet connected.


The C RootPin owner transfers a reserved private root through the root journal,
uses RootAccess for bounded canonical forwarding, and acquires the page permit
before dropping its ordinary source guard. Only then does it expose the payload
address. Cancellation retains cleanup state across metadata or root-journal
failure. Native root-storage ownership, public safepoint/assist and FFI cleanup
loops, and normal runtime selection/retirement integration remain outstanding.


NativePin now owns the C pin's registered private root package independently
of the caller scope. Its retirement gate rejects live pins and incomplete root
release, then delegates deletion, reader, journal and cleaner retirement to the
existing root lifecycle. Disposal requires BlockedNative without a source guard;
failed unmapping preserves its mapping and metadata budget charge. Joined
conformance tests use actual mappings and worker transitions in an idle mark
phase. Public acquisition/unwind loops, active-cycle handoff and ordinary
runtime startup/selection integration are still outstanding.


The NativePin lifecycle fixture now uses registered journal claims rather than
raw drains for both caller and private roots. It keeps ring entries and the
counted journal lease through both generations' PendingMark routing and actual
guarded descriptor scans, ACKs before root CLEAN, and covers 40 stable-phase
Young/Old/overlapping mark combinations. This validates pin publication and
cleanup handoff within a captured phase; epoch transitions, termination and
normal runtime integration remain separate obligations.


Pin ownership now has a C native-mutex dispatcher. It acquires the heap mutex
only without a source guard, performs EXIT without a new lock, and preserves
cancellation until pin/metadata/root cleanup finishes. Blocked root operations
request worker resumption, while guarded EXIT retries cannot poll. The joined
native package fixture uses this dispatcher, but public package allocation,
OS wait/assist and error-unwind loops and default runtime integration are not
yet implemented.


The generational pin inventory has native mapped backing with rounded metadata
budget reservation/commit and quiescent unmap/release. Its fixed-prefix lookup
binds the record count to the heap page table, while disposal requires all page
bindings and pin/selection obligations to be gone. The 40 joined NativePin
lifecycles now use this backing instead of stack records. The default C heap
still uses the legacy header/reference representation; migration and sole
runtime publication of this inventory remain explicit integration work.


Pin-aware C source drain and uncommit now authenticate the same exclusive page
selection as the marked-relocation bridge. Draining captures the registry,
page/incarnation and epoch so selection reopening cannot reuse a partial
cursor. Uncommit retains its captured selection through unlocked OS work and
credits payload only after successful decommit. Conformance covers real source
decommit and surviving destination bytes; ordinary scheduler callers, metadata/
virtual-range retirement and shared emitted integration remain outstanding.

The generational NativePin owner now shares disposal-gated budget release across C and PortableAsm. Its terminal state follows successful unmap and heap-locked credit return; failed accounting preserves the retry obligation. This remains part of the generational integration work, not the default legacy collector.

The shared generational NativePin close driver now sequences cancellation, root retirement, OS disposal and budget release with separate mutex callbacks. It requests the existing worker boundary protocol explicitly; normal runtime scheduling and compiler integration remain open.

A C owner-progress adapter now joins generational pin shutdown to worker polling and native transitions, retaining packages across handshake and service requests. Native conformance invokes the generated close and worker leaves through this adapter; the adapter emitter and default runtime wiring remain unfinished.

The generational pin worker-progress adapter now has a shared PortableAsm entry. Native lifecycle fixtures execute the complete generated adapter, including worker polling, boundary transitions and callback-safe result handling; production wait/notification services remain open.

Generational root-storage disposal now acquires FINISH completion before reading cleaner-owned metadata. A real collector/owner race fixture reproduces the previous read-order race under TSan and verifies safe completion-gated unmap; concurrent reattachment remains excluded by ownership.

A shared native-pin wait arm now rechecks cleanup under the registry lock before clearing a private u32 event. Real Linux fixtures connect it to generated sticky notification and futex park; production event registration and non-Linux wait routing remain open.

The shared root FINISH notifier now retains failed native wakes separately from completed cleanup. Notification retries can run after root backing is unmapped and never replay FINISH; event and notification control lifetime remain explicit scheduler obligations.

The C generational native heap adapter now owns private virtual reservation and
page-table bootstrap, including the unused zero-offset page and rounded table
metadata accounting. Partial OS release retains ownership for retry and hides
the partially disposed pool. Final disposal requires externally established
quiescence and returned page/metadata obligations. It does not yet initialize
contexts, descriptors or workers, provide emitted bootstrap, or replace the
legacy default heap.

The C native bitmap adapter composes the existing pool bitmap reservation with
an additional charge for OS rounding padding. A unique owner retains the mapping
through private preparation, page publication and never-installed PageRelease
detachment. Failed publication or unmap preserves the corresponding obligations;
metadata budget return follows actual unmap. This is not yet the retired-source
bitmap lifetime owner or the default runtime allocator.

The native PageRelease payload adapter validates detached never-installed runs
before OS decommit. Partial protection/discard failures retain the mapping
receipt and all budget; only successful decommit permits the existing locked
FINISH to return credit. Private reserved-page cleanup shares its OS leaf.
Installed-source cleanup and generated/default runtime wiring remain separate.

The C native source-uncommit adapter now joins evacuation/SourceUncommit BEGIN
with OS payload discard. Exact request ownership and immutable run geometry are
checked before the OS call. Metadata leases remain valid for weak/forwarding
users, and budget credit occurs only in locked FINISH after successful discard.
The existing actual-copy source-retirement fixture exercises this path, including
partial protection failure and retry. Default runtime and emitted adapter wiring
remain incomplete.

Native bitmap ownership now binds the stable HeapPool and original PageLease,
allowing mapped backing to survive into SourceRetire. Disposal checks the exact
retirement request bound in the retained head before unmapping; failures retain
both the receipt and accounting. Padding credit follows successful unmap, while
logical bitmap credit remains the bounded retirement STEP's responsibility.
The actual-copy source lifecycle now tests this path with OS-mapped bitmaps.
Ordinary runtime backing inventories and emitted adapters remain unfinished.

Source payload cleanup now also has a shared PortableAsm entry receiving an
explicit native decommit callback. It matches the C request/geometry checks,
normalizes narrow bool results, and leaves accounting to the existing locked
FINISH transaction. The native actual-copy retirement fixture uses this generated
controller. This does not yet activate it in ordinary runtime scheduling.

Payload decommit callbacks are now emitted directly for Linux, Windows and Darwin.
Linux source retirement composes the shared controller with the syscall leaf;
Win64 normalizes the full BOOL and retains the reservation with MEM_DECOMMIT.
Darwin preserves callback arguments across libSystem calls and uses MADV_FREE,
matching the corrected C Darwin branch. Actual target OS and RSS verification
remain required; model execution is not that evidence.

`--gc=generational` (M-G1, Linux x86-64 ELF only) is the first production
path through the generational components. Heap strings are allocated by the
emitted `alloc_into` TLAB leaf into Young pages prepared at startup, published
through source-access ENTER, guarded initialization publish and EXIT, and
answered as payload addresses decoded from offset references. Every GC-managed
frame slot holds a RootCell pointer (LIFO-reused over RESERVE/STORE), so loads
and stores go through root READ_RAW/STORE, and printing copies heap bytes to a
native buffer before `write`. M-G1 never collects: exhausting the 64 MiB of
Young pages is an honest OOM, objects larger than one 128 KiB page are a
run-time error, and enums are declined at build time. The default collector is
unchanged and byte-identical; see `docs/gc/production-integration-plan.md`.

M-G2: `--gc=generational` now collects. The Young pages are two semispaces;
exhausting one triggers a stop-the-world evacuation of every RootCell referent
through the normal allocate/publish path (shared referents forwarded once),
after which from-space pages and metadata are zeroed and made READY again.
`--gc-stress` evacuates before every allocation under the flag.

M-G3: enums build under `--gc=generational`. Allocation maps the legacy shape
tag to builtin descriptors 1/2/4, heap fields keep payload addresses, and
evacuation forwards roots, collection-literal cells and then scans to-space
Cheney-style over reference-bearing records with the legacy range rule.

M-G4/5: `--gc=generational` has an Old generation. Twice-surviving objects
are promoted into a bump-allocated Old half; a write barrier in `field_store`
and the promotion scan feed a remembered set that roots Young collections; a
full collection copies everything live into the other Old half.

M-G6 (steps 1-3): `--gc=generational` relocates lazily. The pause only flips
and forwards roots; to-space scanning continues in 64-object quanta per
allocation, and the heap-field load barrier relocates and heals any word
still addressing from-space.

M-G6 step 6 (Mach-O): `--gc=generational` now builds for
`aarch64-apple-darwin`. The generational routines emit through the AArch64
adapter with x86 flag semantics restored (`FlagAsm`), frame roots stay on the
shadow stack and are forwarded in place through the `literals` hook, and the
legacy allocation/store/equality labels wrap the generational routines. Checked
under the unicorn emulator only; the default AArch64 output is byte-identical.

M-G6 step 5 (Linux x86-64): `--gc=generational` relocates on a GC worker
thread. Startup `clone`s a thread (shared address space, own mapped stack)
that, after each pause, runs the resumable Cheney scan in 64-object quanta
while the mutator runs its own code, parking on a futex when idle. Collector
state is shared, so collector operations run under one fair ticket lock (the
mutator takes it in allocation, the barrier slow path, and its root, write
barrier and equality routines only while a phase is open); worker heals are a
CAS against the word read. The mutator, not the worker, finishes the phase at
its next allocation. Exits become `exit_group`. Windows and Mach-O keep the
single-threaded allocation quanta; the default output is byte-identical.

G06/G07 (Linux x86-64 and Windows x86-64 `--gc=generational`): the
remembered set is double buffered (`production/remset.rs`). Two arrays of
`REMSET_ENTRIES` words exist and `remset_base` names the current one; a Young
collection flips (previous := current) before its pause consumes the previous
set as roots, re-registering an entry in the new current set only while its
slot still holds a Young address. A slot bitmap makes each Old slot appear at
most once, and a full collection discards both sets. `--gc-log` adds
`remset_len= remset_flips= remset_flipped= remset_kept=`. Because no Klassic
program overwrites a heap reference, the write barriers are tested by a
`#[cfg(test)]` machine-code harness (`gc_barrier_harness_tests*`) that
assembles the real runtime around a hand-written program; the SATB test has a
negative control that bypasses `field_store`. The runtime field offsets moved
to `production/offsets.rs` to keep `production.rs` under 800 lines. Default,
Windows and AArch64 non-generational output is byte-identical (177 of 177
release builds of `test-programs/` and `examples/` compared).

AArch64 fixed-size object allocation and scalar boxing now call the same
register-preserving allocation trampoline as dynamic allocation. Incremental
tracing's CAS adapter uses x12 as scratch; a direct call corrupted the split
builder's x12 element count under `--gc-stress`, eventually overwriting live
shadow roots with stack frame records. The focused macOS regression
`build_target_aarch64_apple_darwin_gc_split_preserves_allocation_registers`
executes split with retained list roots under stress and stress+poison; the
existing GC corpus also exercises this path. This correctness repair changes
AArch64 default code bytes intentionally. Linux/Windows emission is unchanged.
The Linux ELF barrier harness is compiled only on Linux x86-64; fixed-width
byte decoding uses array chunks for compatibility with current stable Clippy.

The AArch64 legacy `--gc-log` report now includes `max_pause_ns` and
`total_pause_ns`, connected to the existing monotonic-clock pause counters.
The host-independent Mach-O clock wiring test checks that the report labels
are present only with logging; real macOS stress execution checks positive
and consistent timings. The C/Rust reference ABI comparison normalizes C
stdout's Windows CRLF encoding before comparing exact numeric output.

GC conformance fixtures now use test-only native thread/mutex adapters for the
previously POSIX-only pin, retirement and buffer races. The pin-wait fixture
keeps emitted futex leaves on Linux and uses native condition-variable parks
on Windows/macOS; each target's dedicated worker tests retain OS-emitter
coverage. Windows fixture payloads use matched aligned allocation/free calls.
The C ABI cursor is named `GcHeapWalk` to avoid Win32's `HeapWalk` API, with
unchanged layout and Rust type name verified by the ABI test. Atomic fixture
callback emission now selects the Win64 ABI as well as adapting entry arguments.
The Win64 wrapper calls the portable body as a separate subroutine, so emitters
with internal RETs cannot bypass nonvolatile-register restoration. The executable
regression `gc_atomic_windows_nested_returns_restore_entry_registers` also runs
the Win64 wrapper on SysV x86-64 hosts.
`KLASSIC_GC_WINDOWS_ATOMIC_HEADER` can export that fixture for independent
cross-build execution. Scope-retirement fixtures execute only on x86-64,
preserve Win64 nonvolatile registers and use the host's executable-memory API.

`--gc=generational` pauses (2026-12-06, `docs/gc/pause-latency-2026-12-06.md`):
`--gc-log` times every pause; reclaiming the evacuated space is a background
job (`production/reclaim.rs`), the previous remembered set and the frame
roots are relocated by the concurrent scan (with a root load barrier and a
root SATB barrier), and the mutator issues no wake-up system call. A heal
that loses to the load barrier now re-registers the remembered field, and
worker copies age. The legacy collector reuses contiguous free regions for
objects larger than a region (`emit_gc_reuse_free_run`) and sizes its mark
worklist to the reservation, so legacy output bytes change on every target.
Heap-string concatenation scopes its operand slots, and a statically
evaluated lambda call keeps its scope when the returned closure captures it.

`--gc=generational` allocation (2026-12-07): `alloc_raw` is a TLAB bump that
writes a complete header and shares one age-0 mark record; a Young copy that
finds the semispace full is promoted; a raw-bytes object larger than a page
is allocated in Old (`alloc::emit_large`, one forced full collection if it
does not fit); the root entry points save only what their common path uses;
and the Windows build starts the GC worker with `CreateThread`.
RootCells hold raw payload addresses, and `load_value_slot`/`store_value_slot`
emit the root barriers' fast paths inline (the phase and snapshot flags are
tested with `jrcxz`, which leaves the flags alone); `root_load`/`root_store`
are only the slow paths.

`--gc=generational` threads and weak handles (2026-12-07, Linux x86-64):
`thread(...)` clones an OS thread with its own mapped stack and RootCell
array (`production/threads.rs`, `emit_generational_thread_leaves`); one
mutator runs at a time under a ticket lock released at `sleep`, thread exit
and the main program's join. A thread body is emitted out of line after the
main program and starts on a copy of the spawning frame; captured variables
are written back to that frame and re-read at every lock handoff, along the
chain of spawners. The stack-overflow probe's floor is per thread. Other
collectors and targets keep queued threads. `weakRef` / `weakGet` /
`weakAlive` (type `Weak<a>`) use a weak table the collector clears from the
mark bitmap and at phase finish (`production/weak.rs`); they are rejected
without `--gc=generational`. The evaluator now rebinds a recursive `def`
inside a thread's snapshot, so recursive functions can be called from
threads.

Real threads (`--gc=generational`, Linux x86-64) now give every thread a
private image of the static data: the backend's per-site buffers
(interpolated strings, records, lists) were shared by all threads, so two
threads running the same function read each other's values across a `sleep`.
The image is forked at spawn and swapped with the live data whenever the
mutator lock changes hands; the random state and the buffers of string
variables that exist once stay shared, assigning any other statically stored
variable once a thread shares it is a build error, and the collector visits
the collection-literal cells inside the images of parked threads.

The generational collector no longer completes an unfinished relocation
phase inside the next pause in the ordinary case: while a phase is open and
less than half of to-space is free, an allocation that leaves the TLAB runs
one bounded relocation quantum on the mutator (`worker::quantum_handoff`,
plus a paced reclamation step below a quarter, `worker::reclaim_handoff`),
Young copies made in that state are promoted, and a mark cycle that a
relocation pause overtakes is abandoned rather than drained
(`mark::drain`). `docs/gc/repro/latency-live-burst.kl` went from a 44-71 ms
pause to sub-millisecond assists. The mutator assists an unfinished mark
cycle the same way (`worker::mark_handoff`, 256 objects per allocation in
the last eighth of the semispace), so that workload abandons no mark. The
relocation assist is paced by the backlog (`worker::unless_behind`: free
pages below twice the unscanned pages plus a margin), not by a fixed share
of to-space, so programs whose worker keeps up are not assisted at all.

A call that can re-enter the function being compiled (both in
`recursive_function_names`) now preserves the static storage of that
function's locals: interpolated strings, line lists, and the cells of
record and list literals have one buffer per binding site, so an inner
activation overwrote them and a local read after a recursive call held the
innermost call's value. `compile_call_preserving_frame_statics` copies the
bytes into a heap string and the cells into frame slots (rooted when they
hold a reference) before evaluating the arguments, and copies them back
after the call. The Linux and Windows x86-64 paths share it; the Mach-O
backend did not have the defect.

Under `--gc=generational` a collection that finds the previous cycle unfinished (an open relocation phase, its reclamation job, or an unfinished mark) completes that work in an allocation stall before its relocation pause (`gc_codegen/production/stall.rs`): bounded steps of 1024 objects, each one hold of the collector lock, timed as `stalls`/`total_stall_ns`/`max_stall_ns` in `--gc-log` instead of as pause time. The in-pause completion remains only as a fallback.

On direct ELF Linux x86-64, `--gc=generational` runs managed mutators in
parallel. FS addresses the RootCell stack, TLAB, and per-site data for each
mutator. Mutable qword and string captures use shared managed boxes, so their
lifetime follows the live captures. The collector rendezvouses at compiler
polls, allocations and native blocking boundaries. Allocation on an owned
Young page bypasses the registry gate, and relocation tracks the published
frontier of each page.

The direct collector assigns a stable identity from a mutator-local batch
and carries it through Young copying, promotion, and full collections.
Linux bounds the final scan at the retirement rendezvous and resumes
concurrent scanning when the closing pass exhausts its object budget.

On Apple Silicon, the direct generational collector can launch a worker
through libSystem's pthread API. The Mach-O emulator returns a pthread
creation error and exercises the synchronous fallback. Native CI measures
worker activity while the program sleeps.

The production collector's oversized modules were split without behavior changes: `production/mark.rs` keeps the mark start, trigger, finish and drain and re-exports `mark_trace.rs` (marking, the mark loop and the work stacks) and `mark_satb.rs` (the SATB pre-barrier and buffer flush); `reclaim_old.rs` holds the Old page selection of background reclamation; and the `Runtime` block moved to `production/runtime.rs`.

A machine-code harness test now pins that the primary mark loop does not report completion while the mark helper holds a claimed field batch outside the collector lock, and validates normally once the helper releases it (completion plan step 1.1).

The collector lock and the Linux registry gate no longer convoy when threads outnumber CPUs. A collector-lock waiter polls `serving` 128 times, then registers in `lock_waiters` and sleeps through the new `lock_wait` hook (a futex bounded by 1 ms on Linux). `unlock` fences after publishing `serving` and calls `lock_wake` only when a waiter is registered. The gate waiter holding ticket `t` sleeps on slot `t % GATE_SLOTS` of `gate_slots`, and a release bumps and wakes only the next ticket's slot instead of every waiter. On two CPUs shared with six busy processes, the seven-mutator `collections_see_the_roots_of_every_thread` workload went from over 60 s to about 1 s, and its `--gc-stress` variant from over 90 s to 14 s. Windows and Mach-O lock waiters still yield (`lock_wait` aliases `relax`) until those targets get an address wait.

`weakRef`, `weakGet`, `weakAlive` and the `Weak<a>` type were removed from the language (types, evaluator, builtin registry, and the ELF/PE/Mach-O backends). The production weak table in `production/weak.rs` stays as a runtime-internal API covered by machine-code harness tests. GC source tests that used a weak handle to observe reclamation now assert on collector statistics instead.

The production mark routines (`mark.rs`, `mark_trace.rs`, `mark_help.rs`) now address their trace through a `Lane` descriptor in `production/lane.rs` (flags, work stacks, primary and helper cursors, root snapshot); `lane::OLD` is today's combined trace, the change is a refactor only and the emitted binaries are byte-identical.

The Old mark lane no longer marks or traces Young objects (`lane::OLD.ignores_young`). At mark start, `production/old_boundary.rs` arms a resumable, budgeted walk over the snapshot's Young TLAB and worker-copy pages. The walk offers every Old referent of every physically present Young object to `mark_ref`. The primary worker runs it before tracing. A Young flip does not wait for it, and no pause runs it. The walk keeps reading the snapshot pages as from-space, taking descriptors through forwarding words. `collect::finish` keeps the relocation phase open until the walk is complete. Every site that advances the phase also advances the walk, in bounded steps. Mark termination waits for it, and promotions during an Old trace are born black. Remembered-set dead-holder drops are suspended until the Young lane (step 1.4), and so is Young weak clearing by the Old cut.

An independent Young mark lane (`lane::YOUNG`, `production/young_lane.rs`) now runs between two Young flips. The Young watermark starts it in a short stop that gives the Young semispaces fresh bitmap epochs (the Old lane's start and retirement now advance only the Old epochs), records `TH_YSNAP` per thread, marks the literal cells and records the current remembered set's length; it then traces Young objects only, from the snapshot cells, the Old slots of those remembered entries and its own `L.ystack`, while Young allocations are born black. The primary worker alternates quanta between the lanes, an allocation stall drains it before a flip, and the flip's stop validates a drained lane or abandons it. The relocation consumes the cut: `remset::scan_entry` drops entries whose from-space referent is unmarked, `copy.rs` counts unmarked Young copies as `unmarked_copied`, and weak lookups treat unmarked Young referents as dead. Evacuation stays a Cheney scan, because the lane's roots include every remembered slot and the cut can never prove less live than the scan copies. The SATB buffer is routed by address to the active lane of each referent's generation, and the inline root-store flag is `mroots_any_pending`, set while either lane scans its snapshot. `--gc-log` reports `young_marks_started`, `young_marks_completed`, `young_marks_abandoned` and `young_marked`.

An Old mark's completion is now bounded in Young cycles (completion-plan step 1.6, `production/old_assist.rs`). From the fourth Young flip inside one Old mark, each Young-exhausted allocation stall gives the Old lane a quantum proportional to its backlog (the previous validated mark's size minus this mark's progress, plus its work stacks and pending root or boundary work), paced to finish by the seventh flip, capped at 262,144 units and spent in 1,024-unit chunks between collector-lock holds. `--gc-log` reports `old_marks_completed`, `old_mark_young_cycles_max` (the most Young flips one Old mark crossed, the same counter as `mark_max_young_overlaps`), `old_mark_overdue_assists` and `max_young_stall_ns`; `docs/gc/repro/mark-young-overlap.kl` gained a writer thread that keeps storing Young trees into a promoted shared box and is the fixture of `old_lane::an_old_mark_finishes_under_continuing_cross_generation_writes`.

Mark colors are dynamic (completion-plan step 2.1, `production/fields.rs`). The published `field_color` keeps the gc_abi layout (remembered `0x30`, Young mark `0x100`/`0x200`, Old mark `0x400`/`0x800`, remap `0x1000..0x8000`): each lane's start flips its own one-hot parity by XOR in the start rendezvous (`fields::flip_mark_color`), and `publish_field_color` keeps both parities when it installs a new remap color. `field_offset` accepts either parity of each mark field, and the load barrier's heal decision ignores the mark fields, so nothing consults the parity yet. The fixed low bits of the copier, `encode`/`decode` and `LAST_REF` are now named `ref_tag()`: an internal tag that is never stored in a heap field. Harness test `colors::mark_colors_alternate_per_lane_cycle`.

Every thread record carries a load and a store bad mask (completion-plan step 2.2, `production/masks.rs`, `TH_LOAD_BAD` / `TH_STORE_BAD`). The load mask is the stale remap bits plus bit 0, which sends external tagged words to the slow path while null passes; the store mask adds the stale parity of each marking lane and the remembered bit of the other epoch parity. `masks::publish` recomputes both from `field_color`, the lanes' `active` flags and `remset_epoch` and writes the runtime block and every record `[0, high)` in each rendezvous that changes an input: both lane starts, the Old mark finish, the Young flip and the Old-only relocation open, plus startup. A spawner copies the runtime block's masks into the child record under the registry gate (x86-64 ELF and PE in `lib.rs`, Mach-O in `macos_mutators.rs`). `masks::load_bad_mask` reads the current thread's mask through FS, the Windows TLS record or X28, and `--gc-verify` checks the runtime block, every live record and the caller's own record at each rendezvous release. No barrier tests the masks yet. Harness test `masks::bad_masks_follow_each_color_change`; the Old-only case is checked in `satb::evacuates_an_old_page_and_reuses_it_after_healing_references`.

Heap-field loads have an inline fast path (completion-plan step 2.3). Each site loads the word, tests it against the thread's `TH_LOAD_BAD` and on a zero result decodes it inline as `(word >> 16) + TH_HEAP_BASE` (a zero shift keeps null), calling `field_load` only on a miss: `test rax, fs:[TH_LOAD_BAD]` / `add rax, fs:[TH_HEAP_BASE]` on Linux (`Assembler::emit_field_load_fast`, `lib.rs`), the same through R11 on Windows, where the record comes straight from the TEB (`gs:[0x1480 + index * 8]`, the TlsSlots entry `TlsGetValue` would return; startup rejects a TLS index of 64 or more) or from record 0 in the runtime block for single-mutator builds, and `ldr x16, [x28, #TH_LOAD_BAD]` / `tst` / `b.ne` / `lsr` / `cbz` / `ldr` / `add` on AArch64 (`aarch64.rs`). `TH_HEAP_BASE` is a new per-record copy of the constant heap base, written for record 0 at startup and by every spawner. The fast path's soundness argument is in `production/fields.rs`; the one case it cannot cover, a sparse Old page that evacuates without a new remap color, is handled by `masks::publish` widening the load mask to every remap color while `sparse_old::LIMIT` is set (published at the relocation open and again at the close in `finish`). With no phase open, `field_load` now recolors a word whose only stale field is the remap color by a CAS (`load_recolored` in `--gc-log`; `slow_loads` counts misses in `--gc-log` builds), so Old->Old slots that survive flips untouched leave the slow path after one load. Under `--gc-verify` every hit also calls `field_load_check`, which runs `field_load` on the same word and fails unless the results agree. Tests: `gc_load_fast_tests::load_fast_path_has_no_call_or_lock_on_hit` decodes each target's hit path, and harness `masks::settled_slow_load_recolors_a_stale_remap_word`.

Heap-field stores have an inline fast path (completion-plan step 2.4, `production/store_fast.rs`). Each store site (`Assembler::emit_field_store_fast` in `lib.rs` for ELF and PE, and in `aarch64.rs` for Mach-O; the x86 sites go through `emit_gc_store_pointer_call`, the AArch64 ones through `emit_gc_store_call`) loads the slot's old word and tests it against the thread's `TH_STORE_BAD`; a non-null word that tests zero, with a null or Young value, is stored inline as `(value - TH_HEAP_BASE) << 16 | (old & 0xffff)`, keeping the old word's certified remembered parity, and anything else calls `field_store`. A zero test now means no lane is marking (the store mask now holds the whole mark field of each marking lane, where step 2.2 put only its stale parity, so SATB sees every overwrite during marking), no sparse Old page is moving, and the word is remap-good and certified for the current remembered-set epoch, which `store_fast.rs` argues means the slot is already remembered this epoch. Old and external values always miss (an Old holder must record the Old edge). Under `--gc-verify` every hit calls `field_store_check`, which fails unless the slow path would only have encoded and stored, and, with no relocation phase open, unless the slot's bit is set or a mutator buffer holds it. `field_load`'s heal no longer rewrites a word whose only difference is its certified remembered bit. `slow_stores` counts misses in `--gc-log` and `--gc-verify` builds. Tests: `gc_store_fast_tests::store_fast_path_has_no_call_or_lock_on_hit`, harness `store_fast::*`.

A mutator's remembered batch held past the flip that ends its epoch is re-recorded instead of failing (completion-plan step 2.5, `production/remset_lease.rs`). `flush_remembered` publishes a batch whose stamp is still the current epoch as before; for a stale one it re-reads each slot, drops it unless it still holds a Young word, heals it through `field_load` (forwarding a from-space referent during a relocation phase, recoloring a stale remap color otherwise), reads it again, registers it with `remember` at the current epoch and then certifies the word for the current remembered parity by a CAS, as `field_store` does. Slots whose holder may have moved since the stamp are dropped unread: a full collection stamps `remset_full_moved_epoch` and a sparse Old move stamps its source page in `remset_page_moved` (both in the pause, after the epoch advances), and those moves re-register the moved holders' Young fields themselves. The work runs on the owning mutator with the same atomics as normal registration (slot-bit OR, length CAS, certification CAS, atomic counters `remset_rerecorded` / `remset_stale_dropped` in `--gc-log`). Production pauses still publish every batch first, so the stale path is reached only by the harness (`gc_barrier_harness_tests::remset_lease`, which holds a batch across a collection); the old failure test became `remset::a_corrupted_published_entry_fails_before_use`, since a published entry with the wrong epoch is still corruption.

While a sparse Old page moves, a previous-set remembered entry whose slot lies in that page is rewritten to the holder's copy instead of being dropped (completion-plan step 2.6, `production/remset_remap.rs`): the relocation scan finds the holder as the highest live start at or below the slot in the page's saved mark bitmap (a bounded backward walk), drops the entry if the slot is outside that object's payload (the holder was not live at the selecting mark), forwards the holder with the scanner's own copier, and continues with the copy's slot through the ordinary heal-and-re-register path; `remset_remapped` counts it. Every 32-bit collector epoch now survives its wrap instead of failing (`production/epoch_wrap.rs`, counted in `epoch_wraps`): the Young flip that would take the remembered stamps' low 32 bits to zero is forced to be a full collection (and no Old-only relocation opens at that epoch), a per-space mark epoch zeroes its bitmap words and restarts at 1, a new 32-bit `mark_tag` replaces `mark_cycles` as the per-Old-page and weak liveness tag and clears those tables at its wrap, the relocation scan clears its page frontiers, and an Old page's inbound incarnation wrap saturates every inbound row. `--gc-epoch-stress` (direct generational builds) starts all of them just below their wrap points. Tests: harness `epochs::a_remembered_slot_in_a_moving_old_page_is_remapped_to_the_forwarded_holder` and `epochs::colors_and_epochs_survive_wrap_harness`, source `epochs::colors_and_epochs_survive_wrap_under_stress` (the 1/2/8 mutator acceptance fixture with `--gc-epoch-stress --gc-verify`) and `old_lane::an_old_holder_on_a_moving_page_keeps_its_only_young_referent`.

The direct generational heap is sized at build time from `--gc-hard-max` (completion-plan step 3.1, `production/geometry.rs`): `HeapGeometry::new` turns the value into two power-of-two Young semispaces (the largest up to a sixth of it, at most 128 MiB) and two Old halves in 2 MiB steps, computes the metadata layout (page tables, start/remembered/mark bitmaps, forward cells, mark records, remembered sets, work stacks, per-Old-page tables) and rejects values outside 32 MiB to 2 GiB with a build error; `Labels::geo` carries it to every emitter, which now take geometry values instead of the former `PAGES`/`OLD_HALF`/`HEAP_BYTES` constants. The default 192 MiB geometry emits byte-identical ELF, PE and Mach-O images. The per-page relocation scan tops and remembered-move epochs stay in the runtime block up to the default page counts and move into the metadata mapping beyond them, an Old half that is not a power of two selects its mark-epoch space and bitmap range by comparison instead of a shift, and the heap stays below 2^31 bytes so heap offsets remain positive imm32/disp32 values and fit the 32-bit offset of a remembered entry. The driver now accepts `--gc-hard-max` on direct generational builds (soft max, minimum heap and positive uncommit delays remain C/LLVM options). Tests: `heap_geometry::direct_build_honors_hard_max_32m_and_256m` (one fixture with about 110 MB live: out of memory at 32 MiB and at the default, success at 256 MiB), `heap_geometry::direct_build_runs_at_the_2g_hard_max` (Linux, `--gc-verify`), `heap_geometry::every_direct_target_builds_at_the_2g_hard_max`, `heap_geometry::hard_max_outside_the_supported_range_is_a_build_error`, `aarch64_macho::aarch64_generational_honors_the_hard_max`, and the `geometry` unit tests.

Step 3.2 of the completion plan adds the remaining heap bounds to direct generational builds on ELF, PE and Mach-O (`production/bounds.rs`, `production/uncommit.rs`). `HeapGeometry::for_config` validates soft max <= hard max and min heap <= soft max (or hard max) with build diagnostics, and a soft max scales the first Young mark trigger, its adaptive cap and the Old trigger and headroom by soft max / hard max. With `--gc-uncommit-delay-ms`, the idle Young semispace and the idle Old half are tracked as two regions in `Runtime::uncommit` (busy at the flip, armed when their relocation phase finishes, idle with a deadline once the reclamation job has zeroed them); the reclamation worker, before parking, releases up to eight pages per collector-lock hold through a backend leaf (Linux `madvise(MADV_DONTNEED)`, Windows `VirtualFree(MEM_DECOMMIT)`, Darwin `MADV_FREE_REUSABLE` by raw syscall), never below `--gc-min-heap`, and a lock-free `due` word keeps it from taking the lock before a deadline. The flip that reuses a region recommits it in its pause (Windows `VirtualAlloc(MEM_COMMIT)` with an out-of-memory exit on failure, Darwin `MADV_FREE_REUSE`). `--gc-log` adds `committed_bytes`, `uncommitted_pages`, `recommitted_pages`, `uncommit_failures`, `young_trigger_mark_starts` and `mark_start_young_pages`; builds without the new flags and without `--gc-log` emit the same images as before. Tests: `heap_bounds::uncommit_returns_idle_pages_after_delay`, `heap_bounds::uncommit_recommits_released_pages_before_reuse`, `heap_bounds::soft_max_starts_marks_earlier`, `heap_bounds::pre_touch_works_with_and_without_uncommit`, `heap_bounds::heap_bound_combinations_are_build_errors` (host-native on all three targets) and the `bounds` unit tests.

Step 3.3 of the completion plan lets one sparse Old relocation phase move up to 16 pages. The Old page walk keeps a candidate table (`old_candidate_pages`/`_live`, ordered by live bytes, lowest first, ties in address order) of integral pages whose inbound slot row is not saturated, cuts it to a live-byte budget of max(Old half / 32, 32 KiB) and saves each entry's mark starts into its own slice of one concatenated bitmap. The opening rendezvous (`reloc_set::open`) drops pages whose row saturated since the walk and then the highest-live pages until the copies fit the Old half, and writes `(index << 17) | 1` for each selected page into a per-Old-page table; that table replaces the single `RT_RO_LO/HI` window for sparse moves in `require_moving`, the field-load and store slow paths, root and weak loads, `remset_remap`, `remset_lease` and the inbound row scan, and is written only in the opening and closing rendezvous. A set offset `index * PAGE + offset` addresses the saved starts, so `remset_remap` walks back within one page slice and maps the holder through the set. Retirement writes one filler per page and appends it to a retired list; reclamation clears the pages one by one and offers them to RawBytes oldest first. A saturated row now keeps its page out of the set instead of rewinding the Old Cheney scan over the whole half. `--gc-log` adds `old_sparse_pages_moved` and `old_pages_moved_max`. Tests: `reloc_set::three_old_pages_move_in_one_phase_and_are_reused` and `native_moves_several_sparse_old_pages_while_two_mutators_churn`.

Step 3.4 of the completion plan places every object kind into free Old runs. `emit_large` now also accepts pointer lists, and `old_reuse::take` serves any large direct allocation: the run's payload is already zero, the allocation waits for any open phase, and later stores register Young children through the store barrier; taking an exact extent retires the header's directory entry, so only dead RawBytes ever become extents (a dead pointer object's slots may still be remembered). The worker's promotion copier can place a pointer record or list into a cleared tail or freed sparse page; because that copy lies below the Old Cheney cursor, it appends the copy's header offset to a bounded per-phase list (`production/old_holes.rs`, 128 entries, emptied by `emit_cheney_init`, release-published length) once the header is complete, and takes a run for a pointer object only while the list has room. The Cheney pass scans the listed objects after the promoted range with the field loop it shares with that range (`scan_old_object`, resume kind `RESUME_HOLE`), waiting for each copy's forwarding claim like any promotion. `--gc-log` adds `old_reuse_pointer_objects`. Tests: harness `free_runs::*` (record and list promoted into a run, large record and list in exact extents, a dead large record not offered again, all under the exit verifier) and `free_runs::large_object_churn_reuses_runs_below_max` (32 MiB hard max, output equal to the evaluator).

A recyclable sparse Old page whose inbound row is saturated is now treated like any unrecyclable page in the candidate walk (`reloc_set::consider`): it can still be the walk's unopenable exit-log entry, instead of being skipped after it had already displaced that entry, so `old_candidate_page` and `old_page_candidates` report the sparse page even when Step 3.3's saturation rule keeps it from moving. Tests: `native_marks_a_sparse_old_page_after_old_tree_becomes_unreachable` (previously intermittent when promotion left the survivor's page recyclable but saturated by dead tree edges) and harness `satb::evacuates_an_old_page_and_reuses_it_after_healing_references` mode 2.

Completion plan step 3.5 (G11) adds a relocation reserve to the direct generational collector (`production/reserve.rs`). `HeapGeometry` sets aside the last max(Old half / 32, two pages) of each Old half, rounded up to whole 128 KiB pages, so it always holds the largest relocation set (`reloc_set::budget`): 384 KiB at a 32 MiB hard max, 2 MiB at the default 192 MiB, 28 MiB at 2 GiB. Large allocations in Old, the Young flip's promotion reservation (`collect.rs`), the stall's prediction of that decision (`stall::unless_full`) and the promotion-age policy now compare against `old_capacity`, while every relocation copy (`copy::promote_copy`, shared by the worker, helper and mutator copiers, and the full collection) keeps bumping up to the end of the half through the existing CAS on `old_top`, so the reserve needs no allocator of its own. The closing rendezvous records phases that ended inside the reserve (`reserve_phases`, `reserve_used_max`; `reserve_bytes` is the size). Exhaustion stays allocation stall, full collection, honest OOM: a Young refill that finds no page after its flip now forces one full collection before the Young out-of-memory message, and a full remembered set exits with its own metadata message (`REMSET_FULL_TEXT`) instead of the Old one. Tests: harness `reserve::a_relocation_past_old_capacity_finishes_in_the_reserve`, `reserve::a_full_remembered_set_is_an_honest_metadata_oom`, `tests/gc_generational/reserve.rs`, and the allocation and relocation OOM tests extended to a 32 MiB heap.

Completion plan step 3.6 (G11) budgets the mutator's collector work by time (`production/pace.rs`). Startup chooses the pacing clock: AArch64 reads `cntvct_el0` at the rate `cntfrq_el0` states; x86-64 checks for an invariant TSC (`cpuid` 0x80000007 EDX bit 8) and counts `rdtsc` ticks over 200 us of the monotonic clock the build already uses (`clock_gettime` on Linux, QPC on Windows), and paces with that monotonic clock when there is no invariant TSC. Each mutator quantum (the allocation relocation quantum and its worker hand-off, the mark and reclamation hand-offs, and every lock hold of an allocation stall, including the backlog-proportional Old assist) arms a 50 us deadline once it holds the collector lock and gives its work routine 32 units (2,048 qwords for reclamation) at a time through `pace::run`, reading the clock only between chunks. The object counts stay as caps (64 / 256 units or the paced qwords for allocation quanta, 32K units or 2 MiB for a stall step), and the units an Old assist hold does not spend go back to its quantum. A pause that finishes a relocation phase is now counted only as `max_finish_ns` (the allocation quantum and the worker hand-off used to file it under `max_quantum_ns`), and a stall excludes the finish pause inside it, so every pause has exactly one kind; `stopped_*` stays the per-stop view. `--gc-log` adds `pace_counter`, `pace_budget_ns`, `pace_budget_ticks`, `assists`, `assist_total_ns` and `assist_max_ns` (lock-hold time of each mutator quantum, without lock wait or a finish), and `retired_phases`, `retire_latency_total_ns` and `retire_latency_ns` (from a relocation phase's close to the end of its reclamation job). Tests: harness `pace::a_quantum_ends_at_its_time_budget_its_work_or_a_wait` and `pauses::assist_quanta_stay_within_four_time_budgets_under_the_latency_workloads`.

Step 4.1 of the Generational ZGC completion plan moves every remaining Mach-O temporary root into RootCells, so no pause on Apple Silicon does work proportional to stack depth (G08). Under `--gc=generational` the AArch64 rooting primitives keep their call sites but change representation: `emit_root_frame_slot` adopts the frame slot into a RootCell (tracked in `temp_cells` and popped by the existing `scope_root_counts` bookkeeping), and every frame access goes through `load_slot` / `store_slot`, which use the root load and store barriers for a listed slot and a plain `ldr` / `str` otherwise; `push_rooted` adopts its machine-stack slot and `pop_rooted` reads the value through the cell before popping it; `emit_root_address` scratch slots (`replaceAll`, `split`) and the peeked operands of map lookup and `matches` are read with `load_rooted_field`; inlined-lambda arguments and the generational nested-list printer use cell-backed frame slots; and the blocked `heap_write` of a spawned mutator keeps its owner in a cell. A spawned child copies the parent's temporary cells as well as its bindings. With no raw slot left, the Mach-O `literals` hook returns at once, the per-mutator shadow stack is no longer mapped, and building a generational image that would still emit a shadow-stack helper is an internal error. The legacy collector path is unchanged. Tests: `aarch64_deep_recursion_temporaries_are_root_cells` (emulated, `--gc-stress --gc-verify`, `shadow_roots_visited == 0`) and `aarch64_deep_recursion_pause_is_independent_of_depth` (arm64 macOS only: max pause at depth 5000 within twice that at depth 100).

Step 4.2 of the Generational ZGC completion plan removes the remaining raw program-output writes when a build can spawn mutators (G13). In `lib.rs`, `emit_write_data` and `emit_write_data_dynamic_len` now write in the blocked state through `emit_blocking_syscall` / `emit_blocking_win_call` whenever `can_spawn_mutators` holds, and so do the runtime-Double printer, the `FileInput#lines` segment printer (which keeps its r8/r9 cursors on the stack across the write) and every program fragment `print_i64` emits (its rdx mode is now 0 = raw, 1 = line, 2 = program fragment). `emit_write_data_raw` keeps the runtime-internal diagnostics raw: startup and collector failures, the stack-overflow handler, thread-registry failures, the Windows monotonic-clock shim (a worker can reach it) and the exit-time `--gc-log` report, none of which runs as an ordinary mutator. Every byte a blocked write hands the kernel lives outside the managed heap (rodata, a fixed runtime buffer or a native stack buffer); heap strings still go through the RootCell-backed chunked writer, and a failing `assertResult` on heap strings now keeps both strings in rooted slots instead of raw stack words while its message is written. On Mach-O, `emit_print_double`, `emit_print_elem` and every list, set, map, record, enum and scalar `println` fragment write through `emit_native_output` / `emit_gen_native_syscall`, and program-level fatal diagnostics (`division by zero`, `no match`, failed `assertResult`, ...) use `emit_fatal_output`; `plat_write_data` stays raw because only collector-internal fatal paths use it. Builds that cannot spawn mutators are byte-identical to before. Tests: `blocked_double_output_does_not_hold_up_a_collection`, `blocked_boolean_and_unit_output_does_not_hold_up_a_collection`, `blocked_heap_string_output_does_not_hold_up_a_collection`, `blocked_interpolated_output_does_not_hold_up_a_collection`, `blocked_collection_output_does_not_hold_up_a_collection`, and `blocked_stderr_does_not_hold_up_a_collection` now on every direct target.

Barriers no longer take the collector lock on mutators with a private SATB buffer (`--gc=generational`, 2026-12-09). `roots::satb_root` and the non-null branch of `fields::emit_field_store` used to acquire the worker's ticket lock around `record_previous`, although the record only appends to the mutator's own buffer; on `latency-churn` the main thread slept 300,000 times in `futex` behind the worker (13.6 s of a 30 s run, waits up to 7 ms) and none of it reached the pause histogram. `mark_satb::record_previous_unlocked` appends without the lock (a full buffer is published through `flush_satb`, which is now timed as `barrier_waits` / `max_barrier_wait_ns`), the field store replaces the recorded word by CAS and retries on interference, and a per-thread watermark (`threads::TH_ROOT_WMARK`, set by the root snapshot, lowered by pops) skips root SATB for cells already popped since the snapshot (20 million root records per run fell to about 2,000). Lock waiters now poll 16,384 times before sleeping, and collector threads take the lock through `gc_lock`, which claims a ticket only when none is outstanding, so a pause never queues behind a sleeping or descheduled collector thread.

The generational collector's single-mutator allocation entry now takes the same TLAB fast path as the multi-mutator one, so an allocation that fits its page runs no collector quantum (the worker paces itself; slow-path refills still assist when it falls behind), and the `Runtime` block pads the budget, lock, mark-flag, young-flag and Cheney-cursor words onto their own cache lines to stop worker/mutator false sharing.
The generational store fast path (x86-64 and AArch64) now installs a null or Young value into a null slot of a Young holder by CAS with the thread record's copy of the field color (`TH_FIELD_COLOR`, published with the bad masks), so initializing stores into fresh enum records never reach `field_store`, even while a lane marks (`slow_stores` in `latency-churn` fell from 44.6M to 0).
The x86-64 generational root load no longer calls `root_load` for every frame-root read while a relocation phase is open: the runtime keeps a bad-granule table (`root_window.rs`, one word per 64 KiB address granule modulo 2^16), set in the pause that opens a phase for the Young and Old from-space ranges and any sparse relocation set and cleared when the phase closes, and the inline fast path indexes it with bits 16..31 of the loaded address (read back through the stack, so the flags stay intact) and calls only on a non-zero entry. Healed cells now load without a call (an allocation-heavy tree workload went from about 3.4 s to 2.9 s; the root barrier's share of mutator time fell from about 24% to 11%). The AArch64 backend still calls `root_load`, which keeps its own precise checks.
The second generational worker now scans to-space pages in parallel with the Cheney scan during plain Young flips (`page_help.rs`): under the collector lock it claims a page of either chain that the primary scan has not reached (never the page a chain cursor stands on), moves that page's scanned frontier to its published top, and then scans the claimed range without the lock, forwarding through its own Young copier and healing by CAS. The primary pass pauses while a claim is in flight and rescans after one, and the finish keeps the phase open until the claim is released. On a 4-core host the tree workload went from about 2.9 s to 2.5 s, and `latency-stall-burst` from about 3.4 s to 3.0 s (total stall time about 1.18 s to 1.05 s); the promoted Old range, which dominates that workload's scan, is still scanned serially.

The to-space claims now have two claimers, each with its own in-flight slot (`page_help.rs`): the second worker and the primary worker, which tries a claim before each locked scan step. Besides to-space pages, a claimer can now take up to 64 KiB of initialized objects from the promoted Old range by moving the Old scan frontier past them under the lock; it scans them without the lock, remembers fields that end up pointing at Young objects, and records Old referents as Old edges. Stalled mutators do not claim, because a claim runs without safepoint polls and lengthened pauses when they did. On a 4-core host the tree workload went from about 2.5 s to about 2.1 s; total stall time in `latency-stall-burst` stayed at about 1.1 s, which is still bounded by the collector-lock hand-off.

A to-space claim (`page_help.rs`) may now take the page a chain's Cheney cursor stands on, as long as the primary scan is not paused inside an object there (`RT_CS_RESUME`); between objects the primary reloads the page frontier, so it continues after the claimed range. When the scan chases the copy frontier closely, that page holds nearly all the unscanned objects, and excluding it left the claimers idle. On a 4-core host total stall time in `latency-stall-burst` dropped from about 1.1 s to about 0.8 s per run and the tree workload from about 2.1 s to 1.9 s.

A stalled mutator now claims too (`page_help.rs`, its own slot): before each locked stall step it takes at most 8 KiB of one to-space page, cut at an object boundary, and scans it without the lock through its own copier. It never claims the promoted Old range, because a claim runs without safepoint polls. On a 4-core host `latency-old-pressure` went from about 13,000 to about 500 pauses per run (worst 44 us) and from 3.8 s to 3.4 s, the tree workload from about 1.9 s to 1.7 s, and `latency-stall-burst` from about 2.9 s to 2.7 s; its total stall time stayed at about 0.8 s.

The collector's shared `zero` routine (`collect.rs`), which reclamation uses to clear evacuated payload, forward cells and mark records before the space is reused, now stores eight qwords per iteration while at least eight remain. Reclamation steps were about 15% of the stall time in `latency-stall-burst`; with the wider loop that workload's total stall went from about 0.82 s to 0.75 s and its run from about 2.7 s to 2.5 s on a 4-core host, and the tree workload from about 1.7 s to 1.5 s. The loop is now the `PortableAsm::zero_qwords` primitive: x86-64 emits `rep stosq` (V7/V1/V0 are rdi/rcx/rax), and other backends keep the portable unrolled default; on the same host this took the stall-burst stall to about 0.73-0.81 s under a noisier load.

A monomorphic `match` whose scrutinee is already a plain identifier no longer copies it into a fresh `scrut` binding (`en_scrutinee` in `lib.rs`), so a heap scrutinee costs no extra frame slot or RootCell push, store and pop. The identifier is read in place only when no arm has a guard and no pattern binds the same name, the two ways the identifier could denote something else between the arms' reads. The tree workload executes about 5% fewer instructions.

In a full collection the generational collector's two GC workers now promote into private 8 KiB Old buffers (`production/old_lab.rs`) instead of reserving every copy by a CAS on the shared Old frontier; mutator promotions, and every promotion of a plain Young flip (whose placement the next Old mark's sparse page moves are chosen from), still reserve each copy. Any thread may close a buffer by a CAS of its `top` to its `end`, turning the free tail into one RawBytes filler with an object start (at least a header and 16 payload bytes, the smallest footprint the scan steps over); the owner bumps `top` with the same CAS, so a Cheney scan that waits at a buffer's tail closes it instead of waiting for the owner, which may be waiting for the lock the scan holds. A chunk ends at the next heap page boundary when the copy fits before it. A collection closes both buffers before it sets the Old scan frontier, and a finish closes them and keeps the phase open one more pass. With the buffers, the `page_help` claimers also work during full collections (`page_help.rs`), forwarding Old referents of the Old from-half through their copiers; without the buffers that had lengthened the stall. On a 4-core host `latency-stall-burst` went from about 0.97 s to 0.80 s of total stall in interleaved A/B runs; the other latency workloads were unchanged within noise.

The reclamation job no longer zeroes the payload of the Young pages it retires (unless the build discards retired payload). `defer_payload` in `reclaim.rs` records each page's used extent in a per-page table (`Runtime::young_dirty`, spilled into the metadata mapping like `young_scan_top`), and the thread that next binds the page zeroes it right after its claim (`reclaim::emit_clean_young_page`): the mutator TLAB refill in `alloc.rs` and the worker or helper copy page in `copy.rs`. A flip and an allocation stall therefore wait only for page metadata, forward cells and mark records. The second worker's own payload clearing is unchanged, and `--gc-log` reports `young_bind_zeroed_bytes`. On a 4-core host `latency-stall-burst`'s total stall went from about 0.89-0.99 s to 0.73-0.85 s per run (six runs each), its retire latency from about 0.5 s to 0.27 s, and its run from about 2.7 s to 2.4 s.

`--gc-log` reports `old_page_walks` (completed Old page walks after a validated mark, `reclaim_old.rs`) and `old_dead_pages` (pages those walks found without a marked object), the space a reuse of dead Old page runs could offer.

A worker's claim of the promoted Old range (`page_help.rs`) now covers up to 256 KiB instead of 64 KiB. In a full collection that range is the whole live tree; in interleaved A/B runs on a 4-core host `latency-stall-burst`'s total stall went from about 0.62 s to 0.55-0.58 s, and 16 KiB or 1 MiB claims were no better.

The promotion stripe lock array (`Runtime::promote_locks`) has 1,024 stripes instead of 64. On Linux with at least four CPUs (`sched_getaffinity`, `emit_generational_linux_cpu_gate` in `lib.rs`) the generational runtime also starts a third collector thread (`gc_codegen/production/scanner.rs`) that claims to-space pages and promoted Old chunks through its own `page_help` slot, with its own copier, Young copy page and Old promotion buffer; `--gc-log` reports `scanner_started`, `scanner_copies` and `scanner_survivors`. `latency-stall-burst`'s stall went from about 0.6 s to about 0.45 s per run on a 4-core host.

The generational page walk turns runs of Old pages without a marked header into reusable extents (`gc_codegen/production/old_runs.rs`): dead pointer objects become RawBytes, the run is cut at object starts into fillers and a page-aligned core, and the core is offered through the extent pool once no remembered slot lies in it. A plain Young relocation promotes into one such extent as a bump window (`old_window.rs`), scanned by the Cheney pass. A full flip now also empties a sparse page list that names the half it leaves. `--gc-log` reports `old_runs_formed`, `old_run_bytes`, `old_runs_rejected`, `old_neutralized`, `old_windows_opened`, `old_window_promoted_bytes` and `old_windows_returned`.

The reclamation job after a standalone Old mark finish now also rebuilds the extent pool, so it forms dead Old runs. A Young flip whose promotions do not fit above the Old frontier stays a Young flip when a run-derived extent covers the shortfall: the window opens in the collection decision and every copier promotes into it first (`old_window_full_averted` in `--gc-log`).

The Old pressure mark trigger counts the bytes promoted into dead-run windows since the last full collection as Old usage, and the Old page walk charges its reclamation budget per header it neutralizes and per run page it retires.

A dead Old object that crosses out of its header page, a large pointer object included, can now start a dead run (`old_runs.rs`): the page walk records it, and a run that opens inside it begins at its header, so the head filler cuts it at the run's page-aligned core. A large RawBytes allocation that the extent pool already offers by itself is not recorded. `--gc-log` reports `old_run_dead_heads`.

A Young flip no longer opens a promotion window while a completed Old mark's page walk is still to select a sparse plan (`MARK_VALID`), as `sparse_old::open` already keeps that plan: a window drops the plan, and a free dead run would otherwise open a window at every flip and starve the sparse moves.

Young tenuring is survival-driven (G12 step 5.1): copies carry shared age records 1 to 4, every won claim of a Young source adds its footprint to the survivors of the age its copy reaches, and each Young-only flip promotes from the largest age whose expected Young survivors fit half a semispace (`collect::choose_promotion_age`), replacing the 50%/75% Old occupancy rule. `--gc-log` reports `promotion_age` and `promotion_age_max`; the barrier harness caps the age at 1, so its fixtures still promote at the second flip.

A relocation director (`director.rs`, G12 step 5.2) averages the time from each Young phase's opening to the next collection request and the phase's duration; a phase whose average duration outlasts that time opens predicted late, and its allocation assists start at once (`worker::unless_behind`). `--gc-log` reports `director_interval_ns`, `director_phase_ns` and `director_late_phases`.

The scanner thread became an array of up to two (`scanner::MAX`, G12 step 5.3), each with its own copier, Young copy page, Old buffer and `page_help` slot; the Linux backend starts both behind the four-CPU gate. A scanner past the first claims only while the director is engaged, which two phases in a row predicted late set and a phase predicted on time clears, and parks on the work sequence otherwise; `--gc-log` reports `director_engaged_phases`, `scanner2_copies` and `scanner2_survivors`.

Admission control (`production/admission.rs`, G12 step 5.4) takes the live-set bound `--gc-live-bound` and the allocation-rate bound `--gc-alloc-rate-bound` of a direct generational build. A completed Old page walk sums the marked bytes the validated mark charged to Old pages and compares the sum with the live bound, and a full collection, which runs no page walk, compares the occupied size of the Old half it copied into; the director's time to exhaustion is compared with the Young bytes the mutators closed since the flip at the rate bound (bytes * 10^9 > R * interval). Violations are counted in `assumption_violations` (with the largest live set and the shortest interval) and, in the JSON log, reported as an `assumption_violation` event after the summary.

The generational weak table (`production/weak.rs`, G14 step 6.1) became a list of 4096-entry chunks: chunk 0 is the runtime block's own table, and `weak_new` maps the next chunk through the backend's mapping leaf, under the table's write lock, when every entry is in use, up to 64 chunks. An entry's address is the chunk directory's word for its index's upper bits plus 16 bytes per lower index; `--gc-log` reports `weak_capacity`.

The object-identity harness test (step 6.2) adds a three-page record allocated in Old, which the full collection moves to the other Old half; its identity is kept and differs from every other object's.

Generational `--gc-log-format=json` builds now print one versioned `cycle` event per completed cycle after the summary (`production/events.rs`, G15 step 7.1): each relocation phase close (Young or full) and each validated Old mark finish leaves a 64-byte record in the runtime block, with its id, generation, monotonic timestamp, duration and the cumulative pause, stall and collection totals, and the ELF/PE and Mach-O exit reports print the records. The summary, assumption, pause and park lines carry `"version":1` after their event name. The canonical C runtime's JSON startup, cycle and verify events carry the same version, and its cycle event the same leading keys (`cycle_id`, lower-case `generation`, `phase`, `timestamp_ns`).

The canonical C emitter (`cbackend_generational.rs`, G15 step 7.2) lowers monomorphic enums: a value is a reference-only object whose slot 0 holds a scalar tag leaf and whose later slots hold the fields (references directly, scalars as leaves), constructors are calls or bare names, and `match` loads the tag and branches over flat constructor, variable and wildcard patterns, with the last arm as the checked default. The lexical, module and nested-function pre-passes now rename pattern variables and walk match arms. Generic enums, nested patterns and guards are rejected with source-located diagnostics. On the C runtime a deep enum tree is slow (about 90k instructions per object, and the cost grows faster than the object count), and `--gc-stress` stops with a metadata limit once the live tree reaches about a thousand nodes.

The canonical C emitter also lowers `thread(() => ...)` (step 7.2): a binding that a thread body mentions lives in a heap cell (a scalar leaf or a one-slot reference object) read and written through the barriered accessors, the lambda becomes a `KgManagedCallback` whose environment object holds the captured cells, and `main` joins every launch before `kg_shutdown`. `sleep`, `assert` and `size(CommandLine#args())` lower to small helpers, and a Unit-valued `if` lowers as a statement. The unchanged allocation acceptance fixture builds; a scaled copy matches the evaluator with one, two and eight mutators under `--gc-verify`. At full size the C runtime stops after about 100 s with a metadata-limit relocation failure, because it cannot hold the 2^17-leaf tree in its default heap.

The canonical LLVM emitter (`llvm_generational.rs`) now lowers the same subset as the canonical C emitter: monomorphic enums (a tag `switch` whose default edge goes to the irrefutable or last arm; results go through an outer root or a stack slot), thread lambdas lifted to `i64 (ptr, ptr)` callbacks over heap cells, and the builtins. Thread launch and join, `sleep`, `assert` and the argument count now live in a shared runtime unit, `runtime/gc/klassic_gen_lang.c`, which both emitters call and the CLI links. `canonical_cli_runs_the_scaled_acceptance_fixture_with_one_two_and_eight_mutators` builds the scaled fixture through `--backend c` and `--backend llvm` and runs it with one, two and eight mutators under `--gc-verify`, which completes step 7.2.

The section 10.2 matrix now runs in CI (step 7.3). A `gc-matrix` job builds the C runtime under ASan+UBSan and, separately, TSan with no suppressions (`runtime/gc/run_tests.sh`), reruns the five generational C runtime suites under `KLASSIC_GEN_SANITIZE=address` and `=thread`, runs the deterministic model schedules (`gc_model_`), and runs `docs/gc/repro/gc-flag-matrix.sh`, which builds every fixture in `tests/gc-matrix/` with the generational direct, C and LLVM backends and every `tests/cross-exec/` fixture with the direct backend under `--gc-stress`, `--gc-verify` and both, plus the legacy collector under `--gc-stress --gc-poison`, and diffs each run against the evaluator. Each step fails unless it reports a non-zero pass count. The cross-build job also builds all of those fixtures for Windows and Apple Silicon with `--gc=generational --gc-stress --gc-verify`, and the Windows and macOS runners execute them against the evaluator's output. The Mach-O backend gained `__gc_read_double`, which an enum's Double payload needs under the generational lowering.

CI on this branch had been red since the dead-run commit, and four causes are fixed here. The dead-run walk's `neutralize_page` visited every header of an Old page in one go; on a dense page of cold objects that took up to a millisecond inside one reclamation quantum, which is what broke `aarch64_deep_recursion_pause_is_independent_of_depth` on the Apple Silicon runner. It now stops between headers once the quantum's budget is spent and resumes at the saved header (`old_neutralize_at`), so on three CPUs the depth-5000/depth-100 pause check passes 6 of 6 trials instead of 3 of 6. Delayed uncommit no longer waits for every phase and job to end before releasing a region that already has a deadline: only stamping an armed region needs them idle, so a program that sleeps with its last phase still open (its finish waits for the next allocation) still returns its idle space, which was the intermittent Windows `uncommit_returns_idle_pages_after_delay` failure. `uncommit_recommits_released_pages_before_reuse` now forces its full collection with `--gc-epoch-stress` after Young churn instead of relying on Old pressure, which the concurrent Old marks absorb on the macOS and Windows runners. The CI and `global-pause-samples.py` read only the summary line of a JSON log, now that per-cycle events follow it, and a newer clippy lint in `copy.rs` is fixed.

On Mach-O the collector's lock waiters no longer call `sched_yield`, which on Darwin depresses the caller's priority for a whole scheduling quantum: a mutator that waited once for the worker's lock lost about 10 ms, the remaining cause of the Apple Silicon deep-recursion pause failure. They now spin through 256 `yield` hints and then `usleep(1)`.

Step 8b closes two gaps in the closing Cheney pass that `finish` runs inside a stop: fully scanned to-space pages it steps over now cost one budget unit per 32 (`scan.rs` `charge_skip`), so a pass that copies something and restarts from the first page can no longer walk every page once per copied object; and a build with one mutator and a worker uses the same 1024-unit budget and 128-handle weak slices as multi-mutator builds instead of an unlimited pass. The stop-by-stop argument is in `docs/gc/pause-bound-argument.md`.

Every `--gc-pause-samples` pause and park record now also carries `end_ns`, the monotonic time at which it ended (records grew from 16 to 32 bytes on ELF, PE and Mach-O), so `docs/gc/repro/mmu.py` can form windows and compute minimum mutator utilization curves for step 8c.

With `--gc-pause-samples` the generational collector also records `stall` samples (`pause::emit_stall_sample`): the mutator slot, duration and end time of each allocation stall and each pacing assist, in a third sample buffer printed after the park samples (`stall_samples`, `stall_samples_dropped`). `docs/gc/repro/mmu.py` counts them against the slot, so its MMU figures include collector work done on the mutator.

Admission control rejects a `--gc-live-bound` above half of an Old semispace's usable bytes (`HeapGeometry::max_live_bound`): the Step 8c measurements in `docs/gc/pause-bound-argument.md` section 8 show full collections stalling the mutators for seconds once the live set passes that headroom, so such an L states assumptions the heap cannot meet. `docs/gc/repro/step8c.py` reproduces those measurements.

With a worker, the root window table (`root_window.rs`) is written outside the stops: the thread that requests a Young flip, holding the collector lock with no phase open, clears the granules the last phase left and marks the Young semispace being allocated and, when a full flip is possible, the Old half in use (`prepare`). The opening marks only ranges `prepare` did not cover and the closing clears nothing; `--gc-log` reports `root_bad_prepared` and `root_bad_marked_in_stop`.

Epoch-tagged collector tables are no longer cleared at their 32-bit wrap (Step 8b hole 4.2): each advance sweeps a few stale words of its table (`epoch_wrap.rs`: the space's mark bitmap, the Young scan frontiers, the per-Old-page mark tables, and, on each holder incarnation advance in `old_inbound::retire`, four inbound row entries whose holder has moved on), so the wrap only restarts the counter and no advance does work proportional to the heap. `--gc-log` reports `old_inbound_swept`.

With a worker, the recommit of the idle Young semispace (and, when a full flip is predicted, the idle Old half) moved out of the flip's stop into `root_window::prepare` (`uncommit::prepare`, Step 8b hole 4.3): the region stays at its base but is no longer idle, so the flip finds nothing released and makes no `VirtualAlloc`/`madvise` call; `--gc-log` reports `recommit_prepared_pages`.

`--gc-survival-rate-bound=<bytes/s>` (direct generational builds) states the survival-rate bound S: at each Young-only flip `admission::survived` divides the bytes the completed phase copied out of Young by the time the mutators took to fill that semispace (kept by `admission::exhausted`), and a rate above S is an assumption violation reported as `assumption_survival_rate`.

Strong handles (completion plan step 4.3, runtime-internal): `production/handles.rs` keeps up to 1024 RootCells in a pseudo thread record placed right after the mutator records (`Runtime::handle_record`, index `MAX_THREADS`), so `threads::snapshot` and `threads::peek` visit them in every mark lane and relocation scan without a stop; `handle_get` heals through `root_load`, `handle_free` records the lost reference while roots are pending and links the cell into a free list, and the harness test `a_handle_keeps_its_referent_across_relocation` keeps a record alive only through a handle across a promotion, an Old mark and a full collection.

Scoped pins (completion plan step 4.3, runtime-internal): `production/pins.rs` adds `pin_begin` (a RootCell and the bytes to read; it pins only an object of the current Old half that fits one page and is not in an open relocation set, else returns null) and `pin_end`, counted per Old page (`Layout::old_pins`) and per Old half; `reloc_set::open` leaves a pinned page out of the sparse set, and after a full flip a half that still holds pins is neither zeroed nor released until a later reclamation job finds its pins gone. The parallel heap-string writer in `lib.rs` (ELF and PE) writes a pinned Old string in place and unpins on every exit of its loop, falling back to the chunked copy for anything else; `a_pinned_page_is_not_selected_and_is_released_on_every_exit` and `a_pinned_heap_string_write_does_not_hold_up_a_collection` cover both.

The generational direct runtime now attaches foreign OS threads as mutators on Linux x86-64 (step 4.4): `attach` takes a free thread record under the registry gate, maps its RootCells and a private copy of the thread-data region, saves the caller's FS base in the record and points FS at the record; `detach` closes the TLAB, pops roots, flushes SATB, leaves the registry and restores the saved FS base. The harness test `a_foreign_thread_attaches_allocates_and_detaches` runs a raw `clone` thread with its own FS base through attach, allocation, three collections and detach.

Step 9's memory-ordering review (`docs/gc/memory-ordering-review.md`) tightened publication on every path: the AArch64 store fast path and `field_store` now publish references with release stores (`stlr`), generational x86-64 builds always lock shared counter updates because collector threads share them, `request_work` bumps its sequence atomically, and the C runtime and LLVM barrier pair release publication and heals with an acquire slot load.

Pause-bound hole 4.4 is closed: when the coming flip is full and an Old half is still dirty from scoped pins, the allocation stall zeroes it in 64 KiB steps under the collector lock (or waits for its pins), so the full flip no longer zeroes it inside the stop; `gc_stop_table_tests` checks that the stop-kind table lists every `threads::stop` call.

The strong-handle table now grows: each further 1024 handles get their own pseudo thread record with a mapped chunk of RootCells (up to 64 records), published through `handle_high` after setup, so the concurrent root snapshot and relocation scans visit every chunk as they visit mutator cells; `the_handle_table_grows_into_mapped_chunks` relocates a referent held only by handles in a mapped chunk.

Old and Young mark starts now check the collector lock word before stopping the world: when the lock is held or queued for, `try_lock` inside the stop would fail anyway, so the allocation retries later without a stop. On Apple Silicon a deep recursion kept the worker's lock busy and the futile stop-and-release ran some 18,000 times per run, which made the maximum pause grow with stack depth.

The Apple Silicon heap-string writer pins an Old string and writes it straight from the heap, as the x86-64 writer does, releasing the pin on every exit of its loop; Young strings still go through the native stack buffer. The pinned-write test now runs on Linux, Windows and macOS.

The GC machine-code harness now also builds a PE and runs on the Windows x86-64 host: the identity test (Young relocation, promotion, full collection) and the weak-table growth test execute there, while the remaining harness tests are compiled on Windows and marked ignored until they are brought over.

Windows x86-64 now has generational attach/detach: `attach` saves the thread's own value of the mutator TLS slot in the record and binds the slot to the record, and `detach` binds the saved value back once the thread has left the registry. The harness's attach test runs on Windows with a `CreateThread` thread that sets its own slot value first.

An Apple Silicon child thread now pops its captured RootCells through `root_pop` and flushes its SATB buffer before its record is freed, as the x86-64 `exit` leaf does, so a captured value that a pending root snapshot has not yet visited is recorded instead of being dropped when a later spawn reuses the record.

The mark starts no longer put themselves off when the collector lock is busy: the mutator first waits for a turn of the lock and releases it, without stopping anyone, and then stops and takes it with `try_lock`. Skipping the start had let a short program cross its Young trigger while the worker held the lock and end without the mark it was due (`soft_max_starts_marks_earlier` on the Windows runner), and the wait still keeps a stop from only finding the lock taken.

The Cheney scan no longer yields the CPU while it holds the collector lock: at a promotion another thread has not yet published it ends its quantum, so the lock is released for the copier, and the worker loop and the allocation stall relax only after their unlock when the step spent nothing. A yield under the lock could keep every other lock user waiting for a full scheduler slice.

Young page claims (`page_help.rs`) no longer take the collector lock: a claimer marks its slot in flight, checks the finish's flag, and moves the page's scanned frontier to the published top by CAS, and with claimers the primary Cheney scan claims each Young object the same way before it scans it. A claim marks the pass dirty after its scan, and the finish raises its flag before it reads the slots, so a phase never closes under a claim. Only the promoted Old range is still claimed under the lock.

With page claimers the primary Cheney scan checks its budget, claims the object by CAS, and only then charges the budget: a claim another scanner won costs no budget and records no progress, so a lost race no longer forces another pass.

Old-range page_help claims take no lock either: a claimer walks the ready objects at the shared Old scan frontier and moves it past them by CAS, and with claimers the primary scans a promoted Old object through its own cursor (`old_scan_cursor`) after moving the shared frontier past it by CAS. No claim takes the collector lock now.

The Old mark bound test (`old_mark_bound.rs`, `docs/gc/repro/mark-young-overlap.kl`) now runs on every direct target, not only Linux x86-64.

The machine-code GC harness now runs every test on Windows x86-64 (PE) as on Linux, except `frame_roots_use_the_main_mutators_tls_record`, which reads the FS base with `arch_prctl`.

A page claim now reads the finish's flag (acquire) before the open phase and its flags, so a claimer that sees the flag lowered also sees the phase closed; it marks the pass dirty with a release store, and `join` consumes the mark with an acquire load and a CAS, so the rescan sees the claim's copies on AArch64 too. A resumed Cheney pass counts as progress, because it does not rewind chain A and a full pass must follow it.

Delayed uncommit keeps the worker's due time while a region is armed but could not be stamped (the reclamation job or a phase was still open); it used to drop it, so a program that went idle right after a phase kept every page committed.

The Windows worker spawn honors the harness setting that keeps the worker from starting, as the Linux spawn does; without it the real worker and reclamation worker ran beside the harness steps on PE and raced them.

Harness tests of a mutator's private SATB or remembered buffer run through `run_buffered`, which on Windows builds the TLS variant (a program that can spawn mutators): a single-mutator PE has no private buffers and records each store under the collector's lock. `old_reuse_discards_a_newly_prepared_extent_again` stays Linux-only because immediate discard is.

The harness `report` writes raw, like the runtime's diagnostics: in a build that can spawn mutators an ordinary output write publishes a blocked state, which flushed the private buffers the buffer tests observe. With that, every harness test also passes on Linux in the mutator build.

AArch64 Mach-O mutators can attach and detach a pthread the runtime did not start (`macos_mutators::emit_attach`): under the registry gate the thread takes a free record and fresh RootCells, its own x28 is kept in the record and x28 points at the record until `detach` pops its cells, flushes its buffers, frees the record and gives x28 back. A test-only Mach-O harness (`emit_macho_gc_harness`) emits a hand-written body in place of the program; `a_foreign_pthread_attaches_allocates_and_detaches` runs on Apple Silicon and in the unicorn emulator.

Mach-O collector-lock waiters now have an address wait, as Linux has a futex: after the ticket lock's polls a waiter that registered in `lock_waiters` sleeps in `__ulock_wait` on the low half of `serving`, bounded by 1 ms, and `unlock` calls `__ulock_wake` with `ULF_WAKE_ALL` only when a waiter is registered. Before, `lock_wait` aliased `relax`, so a waiter woke from `usleep(1)` over and over and stayed runnable beside the holder; on the three-CPU Apple Silicon runner that competed with the assisting mutator holding the lock and stretched its quantum (one assist of 568 us in a failed `aarch64_deep_recursion_pause_is_independent_of_depth` run). `relax` keeps its spin and `usleep(1)`. The unicorn emulator treats `__ulock_wait` as a yield. Windows lock waiters still yield until that target gets an address wait.

Windows collector-lock waiters get the same address wait: `lock_wait` calls `WaitOnAddress` on `serving` against the observed value for at most 1 ms and `lock_wake` calls `WakeByAddressAll`, so no target's lock waiter yields in a loop any more. Those two functions are exported by the synchronization API set, not by `kernel32.dll`, so the PE writer now emits one import descriptor per DLL: `ImportSymbol::dll` names each symbol's DLL, the symbols of a DLL stay contiguous in `ALL`, every DLL's ILT and IAT runs end in their own zero entry, and `iat_index` skips those terminators. `build_target_windows_x86_64_emits_pe` checks both descriptors. `aarch64_deep_recursion_pause_is_independent_of_depth` now compares `stopped_max_ns`, the pause sample maximum completion-plan step 4.1 names (every global stop timed once), instead of `max_pause_ns`, which also holds each allocation quantum: a quantum stops nobody, and the depth-5000 run assists seven to ten times as often as the depth-100 run, so its rare preempted quantum (`assist_overruns`, two or three per ten thousand on the runner) made the maximum depend on depth without any stop doing depth-proportional work.

The dead Old run walk now drops a dead holder's remembered slots instead of rejecting the run (`old_runs::purge_entries`): with the previous set consumed and at most 4,096 current entries, each current-epoch entry whose slot lies in the run becomes a tombstone (offset 0) by a CAS and its slot bit is cleared; `remset::checked_entry` skips tombstones, and `--gc-log` reports `old_run_entries_purged`.

A harness test now covers a scoped pin requested after a sparse Old relocation set has selected its page (`a_pin_after_selection_holds_the_canonical_destination`): `pin_begin` reads the RootCell through the root load barrier, which copies the object, so the pin holds the destination copy and the selected source is never returned. With it the G13 row is met.

The identity workload now also runs on the Mach-O path (`gc_codegen/macos_identity_harness.rs`), through the runner the attach harness shares (`run_image`): natively on Apple Silicon, under `tools/run-macho-aarch64.py` elsewhere. Writing it found that `test_support::emit_is_old` branched on the flags of a `sub`, which the plain AArch64 assembler does not set; it now compares first. With it the G01 row is met.

A Mach-O weak harness (`gc_codegen/macos_weak_harness.rs`) grows the weak table past its first chunk on the AArch64 runtime and checks live and dead referents across relocation; the Mach-O harnesses now emit the shared test helpers through `FlagAsm`, the adapter the runtime is emitted through. With it the G14 row is met.

`--gc-log` splits assist holds by kind (`assist_max_ns_<kind>`, `assist_overruns_<kind>`, `pace.rs`). The split showed the high-occupancy overruns in the scan of promoted Old objects, waiting under the collector lock for a promotion stripe held by a descheduled copier; a lock-holding scan now ends its quantum at a held stripe and resumes at the same field (`copy::if_promotion_busy`), cutting overruns by three to four times.

A second code-only memory-ordering review of the collector changes since `3cb8e30` found no correctness bug; following it, the stripe pre-check runs only before a field that can move and not in the finish's closing pass, a page claim also requires the page to be bound in this phase, and `peek` reads the handle count with acquire (`docs/gc/memory-ordering-review.md`, second round).

Direct generational builds take `--gc-workers=<n>` (2 to 4, default 4): the collector starts its primary and reclamation workers and at most n - 2 scanner threads, so `--gc-workers=2` runs with no scanner; values outside the range fail the build with a diagnostic from `production/bounds.rs`, and C/LLVM or evaluator runs reject the flag.

`--gc-log` reports `old_boundary_holds`, the relocation-phase closes that `collect::finish` deferred because the Old lane's Young boundary walk was still pending; it is 0 in the five latency and Old-mark workloads measured on Linux.

`old_mark_bound` checks the eight-flip bound in every run but requires an Old mark that crosses a Young flip in only one of up to five runs: a fast macOS runner finished all 57 marks of one run between flips.

A full collection's Old buffer that is closed with a free tail ending at `old_top` hands the tail back by CAS on `old_top` instead of writing a RawBytes filler (`old_lab::close`); a Cheney scan waiting at a cursor that has reached `old_top` rereads the frontier instead of waiting for a copy that will never be written there (`scan::scan_old_object`). `--gc-log` reports `old_lab_retracted` and `old_lab_filler_bytes`.

The generational `--gc-log` report on ELF, PE and Mach-O copies `global_stops`, the pause, park and stall sample counts and the dropped counts into report words before it writes its first byte (`production::report_snapshot`), and prints the summary and the sample lists from those copies: a stop that runs while one of the report's writes blocks can no longer make the summary's `global_stops` disagree with the pause samples it lists.

With the generational collector, `sleep` on ELF, PE and Mach-O first calls `idle_assist` (`production/alloc.rs`), which helps an active Old mark for up to a millisecond in time-budgeted collector-lock holds; while the mark stays active the x86-64 backends sleep in one-millisecond slices (Mach-O already waits in a polling loop) and call it again in check-only mode, so a mark the workers drained is validated during the sleep rather than at the next allocation.

The Old-mark pacing in `production/old_assist.rs` now has a forced step: from the seventh Young flip inside one Old mark, the exhaustion stall's Old quantum is the rest of the mark instead of a capped share, still spent in time-budgeted collector-lock holds, so the mark completes before the eighth flip. `--gc-log` counts these stalls as `old_mark_forced_completions`; the harness test `an_old_mark_completes_by_the_eighth_young_flip` holds a mark whose paced quanta cannot finish it and checks it is active through seven flips and done after the eighth.

Scanner threads now also start on Windows: the PE backend gates each scanner spawn on `GetProcessAffinityMask` (four or more CPUs, as `sched_getaffinity` does on Linux), starts it with `CreateThread`, and gives each scanner its own park (`WorkerHooks::park_scanners`) that waits on the work sequence with `WaitOnAddress` for a millisecond instead of the primary worker's spinning park, so idle scanners leave their CPUs to the mutators.

Mach-O starts the scanner threads too: each spawn is gated on `sysconf(_SC_NPROCESSORS_ONLN)` (four or more online CPUs) and uses `pthread_create`, and the scanners share the `usleep` park, which keeps no per-thread state.

The Young flip's stop now runs a mark-end check before deciding the Young lane's cut (`young_lane::mark_end_check`, `collect.rs`): if the SATB buffers the parked mutators published gave the lane new work, the stop releases the mutators and the collect path returns to the allocation stall, which drains the lane in time-bounded steps while the mutators run, and then stops again; after two such returns in one flip the cut is abandoned as before. `--gc-log` counts the returns as `young_mark_returns`.

A `--gc-stress` flip (`stall::Cause::StressFlip`) now takes the same Old quantum and forced completion as an exhaustion flip, so the eight-flip bound on an Old mark holds under stress too; before, an Old mark there spanned about 100,000 Young flips (`old_mark_bound::an_old_mark_finishes_within_eight_stress_flips`).

The to-space page claimers (`page_help.rs`) now also work during a Young flip that moves sparse Old pages: they forward Old referents through their copiers, which copy only the saved sources of the selected pages under the promotion stripes, and an Old-only phase stays with the primary because it repairs inbound edges row by row. `--gc-log` counts such claims as `sparse_page_helps` (`reloc_set::a_page_claimer_moves_sparse_sources_during_a_young_flip`).

An allocation stall step now times its wait for the collector lock (`stall.rs` `lock_timed`), reported as `stall_lock_waits`, `total_stall_lock_wait_ns` and `max_stall_lock_wait_ns`: on `latency-stall-burst` (4-core host) the wait is 4-6% of the stall time, at most 0.27 ms at a time, so the stall is the mutator's own copying rather than turns behind the primary's locked scan steps.

The allocation slow path counts the TLAB pages a mutator binds for its own allocation (not for a copy) while a relocation phase is open and while an Old mark is active (`alloc_pages_phase_open`, `alloc_pages_mark_active`); `native_mutator_acceptance_runs_one_two_and_eight` requires both to be positive with 1, 2 and 8 mutators, the G02 criterion of mutator progress during background phases.

With `--gc-soft-max` below the hard max the Young capacity adapts (`young_cap.rs`, G12): each Young flip lets the mutators claim, for their own allocation, the pages the soft max leaves beside the Old half in use (split over both semispaces, a quarter of the semispace to all of it, grown at once and shrunk by at most an eighth a flip past a sixteenth), and the whole semispace again when Old alone leaves less than the quarter; the Young mark trigger stays at or below half of the capacity. At a 40 MiB soft max the peak resident size of `latency-churn` and `latency-old-pressure` falls from about 99 MB to 76-79 MB (`heap_bounds::young_capacity_follows_the_soft_max`).

The delayed uncommit stamps the idle Old half's deadline whenever no reclamation job runs, even while a Young or Old-only phase is open (only a full flip, under the collector lock, touches that half), so a program whose last phase is still open when it sleeps still returns the half; the idle Young semispace still waits for the phase to close.
