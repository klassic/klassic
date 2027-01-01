# Published modules

A project can distribute a library without a Klassic installation tree,
a build cache, an entry point or the original module sources. The command
`klassic build --emit-module path/to/lib.kl` publishes a target-specific
`.klo` file for a source declaring a module. The module name is its import
identity. Modules name their dependencies, so distribute the transitive
closure of project libraries. Compile a dependency before its client.
The [Book](../book/src/native/building.md) includes an example.

## Concurrent publication

Pass several source paths to `klassic build --emit-module --jobs 4
left.kl right.kl` to compile independent roots in one invocation.
Each worker discovers its imports, checks and specializes definitions,
and emits library objects for the selected target. A worker uses one
job internally. Shared dependencies can be published in an earlier
invocation and loaded from binary files by all workers.

Each result uses the adjacent `.klo` path. A batch has no shared
`-o` option. The compiler reports diagnostics in argument order,
rejects duplicate destinations and checks all outputs against the
combined input set. It stages all files before replacing any. A
compilation or staging failure preserves previous libraries. Renames
are atomic per file. A filesystem error during publication can leave
a mix of old and new libraries.

## Resolution

The build command looks for source in its project and packages and can
use adjacent compiled files when the corresponding source is absent.
Additional module directories use dotted paths translated to directories.
Passing two roots with distinct files for the same requested path is an
error. Compiled standard modules are opt-in via these roots. Packages
and files still share the same cycle and duplicate checks. The named form
`klassic build --emit-module std.image` selects the complete target
implementation, including any component files. A search directory accepts
both nested and dotted names. Selective
imports resolve the containing module. The caller needs no special
import syntax. Other commands still use source discovery.

## On disk

The versioned envelope contains a checksum, compiler and runtime
fingerprint, build options, name, import locations, line and column
coordinates, helper requirements and implementation records. The
fingerprint covers the compiler crates, locked dependencies, runtime,
bundled library and driver. Rebuild libraries when upgrading. A
checksum detects accidental damage. It does not authenticate code.

The version 8 file starts with a length-delimited metadata section and
its own checksum. ModuleMetadata::read in the Rust library consumes this
prefix alone and leaves the reader at the implementation. Its interface
is available without decoding a tree or reading machine code. A second
checksum covers the entire file, so a prefix alone cannot be linked.
Rebuild older .klo files from source. Version 5 lacks the complete generic
declarations. Version 6 lacked associated type equalities. Version 7 predates
operator derivation and the array revision counter. The version 4
interface records each class's ordered binders,
constructor arities, prerequisites, associated types and generic methods.
Each instance includes the whole head, its requirements and associated
definitions in one variable namespace. A derived instance carries its dot
method and the implementation symbol. A separate flag identifies primitive
operations supplied by the prelude. The instance head, origin and requirements
participate in candidate comparisons and in checked call dependencies. Associated type equalities travel
with the requirements. Their right sides use the same variable numbers
as the arguments and result. Generic relays retain the class contracts
used to prove equalities, even when the concrete instance is still open. The checker repeats concrete lookups
in the current visible candidates before accepting a compiled dependency.
Adding a specialization can change a choice even if the former instance
is still present. Rebuild the affected relay in that case. A change to an
unrelated class does not change that lookup.

The public prefix now includes the type checker's resolved schemes,
schemas, class evidence, extension signatures and resource contracts.
The checker computes a fixed point over calls. Each contract records which
arguments may be retained, returned (including inside closures), consumed,
stored into another argument or supplied to callbacks. Extension receivers
occupy the first argument slot. The prefix also records the contracts used
by the module. Changing a helper body can change a public contract without
changing the signature. In that case rebuild affected binary relays before
linking a client. Version 4 lacks these facts and cannot be loaded. A consumer can read
`ModuleMetadata::types` and call `ModuleTypes::check_client` on a
resolved local expression using only these public contracts. This operation
does not load provider bodies. The [module boundary](module-boundary.md)
describes the separation of checking, lowering and linking.

The metadata includes the versioned export interface. It describes functions,
arguments, bounds, values, records, enums, aliases, classes, instances,
extensions and proofs independently of function bodies. The declaration
section retains the order of declarations and imports. Functions, initializers,
instance methods and extension methods have bodyless headers. They supply
argument names, defaults, source map entries and facts for derived methods.
Each refers to one definition in the checked section. Publication and import
both validate this correspondence.

The ordinary compiler checks client code with these headers. Only after
successful checking does it decode the resolved operations and attach
node types, dispatch decisions and use sites for lowering. References to
other modules carry the signatures and layouts read during checking.
Changing a required signature in a binary dependency requires rebuilding
its client. An unrelated public signature can change independently.
Specialization symbols identify the generic with its parameter and result
types. Class methods use the qualified class and instance head.
Overloaded extensions use the complete receiver type. Discovery order
is local to the compiler.

Each checked unit records the concrete instance rules selected by its
uses, recursively including their prerequisites. A change to a selected
rule or extension signature invalidates a binary reader. A change to
the method body or the addition of an unrelated instance can link with
the original reader. The declaration order graph records lexical reads
separately from field names. A forward call and a value that shadows
the callee later in the file retain their original meanings.

Lowering keeps the validated imports through rewrites. When it introduces
a new specialized function, it substitutes headers for unchanged imports
and rebinds their variables as a single graph. An extension group can
therefore contain both new code and unchanged declarations. The original
checked definitions supply the node types after each pass.
Resources are embedded at publication. Source locations
are relative to the module. Whitespace placeholders retain byte positions
and line breaks without keeping the original text or comments.

A cache lookup uses the exact bytes read from each dependency. Only
a miss needs the record index. The index borrows object sections from
the file buffer, and decoding the tree also checks that the declarations
agree with the header. The object directory groups records by definition, then
by representation and candidate key. Its index keeps the provider and
the concrete variants within each symbol family. The reader borrows the
checked section and object payloads directly from bounded file ranges. The interface still has its own
checksum and can be read without traversing the directory.

Each native materialization starts with an import manifest. Frame planning
follows the same inline edges that determine code dependencies until
every selected body has contributed its local schemas and boxing decisions.
Calls to runtime services carry symbolic references to the routines
requested by the emitter, including services first needed by an earlier
function in the consuming program. The compiler
uses the frame and known signatures for candidate lookup. During lowering,
it records additional method selections, their calling conventions and
the layouts of arguments and results. The linker resolves those names
in the current program and compares the required signatures before
installing any code. Negative lookups are checked as well. Inlined code
and callbacks can introduce locations in definitions outside the initial
survey. These carry the originating declaration, a fingerprint of its
relative tree, and the range within that declaration. They move with
the provider. The linker rejects a missing, ambiguous or changed origin.

The object stores supplied callbacks as a graph. A local callback can
capture another local callback, and two uses share a node. Imported
callbacks refer to a parameter or a matching definition and capture ABI.
Thread entry points, the slot offsets and roots copied from the parent,
and stop-handler storage are relocated in the consuming process.

A library carries checked templates for generic functions. Each emitted
specialization has its own code and relocation data. A client can request
a new set of type arguments from the checked template. A call that was
fully inlined does not also need a standalone callee at that site.

A type class constraint on a Wasm template can still refer to a method
with no selected implementation. For example, a list instance can pass
the element's method to `map`. The publisher retains the checked
template and emits the concrete instances requested by the module.
The client supplies evidence for new instances during specialization.
The linker still follows every call from a reachable definition.

Top-level destructuring introduces a temporary whose identity uses the
pattern's offset within the file. Local patterns use offsets within the
enclosing definition. In both cases moving the file within the program
preserves the Wasm names and the order of global bindings. Generated
record copy methods and their default arguments have no source file.
Their symbols use the shared object directory with the same key and
ABI checks as other generated functions.

Checked function records include numeric and dispatch decisions, normalized
type variables, use sites and layout requirements. Native fragments carry
text, symbols, branches, GC control flow, frame size, debug notes, return
addresses, tail exits and error sites. Wasm objects use symbolic calls,
constructor and field relocations. Source positions on Wasm are supplied
by the linker. Library emission stops before executable encoding. A Wasm
function that calls an unavailable host service records a symbolic import
and its required signature. Linking that function into an executable
diagnoses the missing service at the current source location. Unreachable
functions impose no host requirements. The output contains the module's
own records, including validated cache hits, and leaves dependency
records in their original libraries.

A type dependency records the resolved signature visible to the reader.
Forward declarations can acquire a closed type after insertion. A reader
can then use that closed type even if the original binding had free
variables. When another declaration shadows a name, each reader gets a
separate edge. The declaration itself still takes the normal shadowing
checks.

## Linking and invalidation

A library build roots its exports. An application roots its entry point.
Resolution loads binary trees without parsing dependency sources, orders
initializers and prunes unused functions. Explicit records take precedence
over the disposable cache. The linker checks body, type and ABI dependencies
before reuse. It resolves native labels and Wasm symbols in the current
program and supplies the runtime once. Changing the contents of any binary
input invalidates final-image reuse even if its timestamp and size match.
Published modules use the same staged output and input protection as
executables.

There is still shared work in resolution, inference and lowering. Current
native fragment coverage includes scalar code, direct calls, recursion,
scalar globals, record construction and field reads, string constants,
enum matches, lists, loops and captured higher-order specializations.
A specialization records the supplied lambda body and capture types
in argument order. Calls inside a lambda contribute dependencies to the
same worklist as calls inside the specialized body. Array size and
emptiness expressions use the array intrinsic after checking the
receiver. The emitter rejects reuse for an unresolved extension dispatch
or text operation requiring unrecorded runtime state. Its key distinguishes the generic declaration from
each specialization by the supplied types, body and dependencies. The
ordinal assigned to a specialization during traversal can change when
another caller is added. The emitter records the range of generic definitions supplied
by the collection runtime. It identifies implicit calls from that range,
including map operations whose names have no common prefix. A direct
call to a generic declaration with a
known result imports the concrete argument and return types. The link
reuses an existing instance or schedules a new one with those types.
A generic result can refer to an argument's type parameter. The key
also distinguishes a terminal failure from a returning implementation
when there is no return annotation. The linker restores the fact that
the call diverges. The caller's
key also checks the parameter and result annotations. Generic and direct
calls use the same sorted global arguments. The caller records their
layouts and sharing modes, plus whether the upper bound on argument
count allows the register convention. Importing a specialization
restores the actual hidden slots and their boxing requirements.
When a caller passes a lambda into a generic, the request identifies a
forwarded parameter or carries a literal with its source locations. Each
hidden capture belongs to a specific parameter and uses that parameter's
slots in the linked specialization. A nested escaping closure refers to
previously recorded lambdas in creation order. Their dispatch ordinals
are assigned during linking. Callback templates can contribute source
locations during type prediction, so the caller checks their bodies
before restoring this information.

Type prediction can discover a closure before the first instruction of
the enclosing body. A native object lists these prerequisites in
creation order. Before the linker allocates any new symbol it matches
each prior definition by source site, parameters, code and relocated
captures. Structural record expressions follow the dependencies of each
field value. A List formed from an imported element uses that layout
only when converting back gives exactly the same element type.

Nested callbacks record the edges from each captured name to its
position in the caller's graph. A forwarding literal can therefore
use slots from an outer callback even when a client has introduced
other lambdas first. Native object keys also include the layouts of
record values passed to, or returned from, C. Generated record copy
methods can derive their result schema from a unique constructor.

Argument evaluation order does not depend on the position of a module
in the application. The temporary holding a method receiver and the
ones used to reorder named arguments have names relative to their
enclosing declaration. Diagnostics and debug information retain the
actual argument spans.

An x86-64 fragment that reads command-line arguments or environment
variables imports the corresponding data cells by purpose. The entry
point of the consuming executable supplies all three cells. On AArch64
the same inputs are already in registers. Only addresses are linked.
The values come from the process that runs the executable.

Text indexing and floating-point conversion use shared routines. The
linker places a single power table for the live Double and Float32
formatters, independently of which module first used either formatter.
Names used by the optimizer can have dependencies outside the
function. For example, deferring an operand load needs to know whether
that name can be assigned. Only the queries made by the body, including
negative results, are checked when it is read. A local slot without a
corresponding capture in the receiving frame has no debug location there.

The generational collector uses different call sequences with and
without threads. The publisher follows reverse calls from the thread
primitive and can emit the independent functions for single-threaded
clients. It preserves initializers. When publishing a module without
threads it also records the threaded calling convention for clients that
add their own thread users. Both passes share the lowered module. The
executable link selects the appropriate fragments for the retained code.

Inlining can bring in a lambda from an earlier definition. The source
ranges of substituted expressions become additional sections of the
caller in traversal order. This keeps the caller's debug locations
relocatable even when it acquires code from outside its own source range.
A built-in method can depend on the absence of an extension. A saved
lookup records the receiver, method and arity. Adding an applicable
extension invalidates that choice before loading the instructions.

An archive stores each native key and body in separate lossless LZ4
blocks. Lookup compares the encoded key directly and decompresses only
the selected body after checking its size against the archive limit.
This encoding is local to published libraries.
The linker restores register locations for loop
variables and relocates delayed reports alongside debug spans. Each
report carries its message, including bounds and conversion failures.
Publishing keeps default arguments and public instance and extension
methods even without a local caller. On Wasm, each module value has
a relocatable initializer with its own local names. Open rows and
overloaded method calls can depend on a type supplied by the client.
The final link validates live fields and diagnoses unresolved methods
after specialization and reachability analysis.
String data travels in an aligned section. Each literal has an x86-64
PC-relative operand or an AArch64 page and offset relocation. The
type checker also records module value bindings and annotated instance
and extension method bodies. The checker stores the inferred signatures
of extension methods, including their quantified variables and class
bounds. On import those variables are freshened together with the types
of expressions in the body. A second extension of the same type
constructor can have a different receiver annotation. The stored
signature is taken from the exact declaration. An unbound variable
owned by a different scope prevents independent generalization.
Restoring an instance still checks the enclosing declaration against
the visible class and registers its methods. Changing
the mutability of a referenced binding invalidates the saved check. A call records
its resolved symbol and signature. Eligible inline expansions also
record the imported body and address source locations by section.
Root numbers move with the function. The linker resolves collector
routines and runtime addresses and checks root-cell decisions before
inserting a saved fragment. The presence of a tree in a library
alone does not establish that every function was checked and generated
independently. The [acceptance ledger](separate-compilation-checklist.md)
tracks outstanding verification and implementation.

### Callbacks and runtime data

A named function passed as a value contributes a forwarding call.
Its arity and captures matter even when a caller never invokes it
directly. A closure can unpack module variables from its environment
before calling another function. Importing the closure reconstructs
the type and boxing of those hidden arguments from the capture list.

On Windows a threaded executable supplies both a TLS index and an
accessor for the current mutator. Native GC barriers can reference
either one. The linker resolves both against the consuming executable
when a library compiled with the threaded convention is loaded.

### Local storage and callback dependencies

The frame survey can discover that another function needs access to
a mutable local. A second pass then places that local in a shared box.
Both variants have their own object keys. Only variables declared in
the body, a supplied lambda or an inline expansion contribute to this
part of the key. Replaying a call also replays its requests for shared
storage. An array and a function can have the same name. The dependency
graph records the hidden array slot and the function's ABI separately.

A closed callback with a single target stores its normalized body and
capture layouts. The linker finds the current target by the slot that
holds the callback. For a C callback retained after a foreign call, the
object also requests an adapter with its C parameter types, result,
source site and root slot. The executable owns both the root table and
the region used to save thread registers around foreign calls.

When validating an extension, the compiler looks up sibling methods
with the saved declarations in scope. A pending declaration participates
in exact receiver matching without being registered until validation
succeeds. Other extensions with the same name still participate in
selection.

## Dependency tracking

The checker records an operator selected on a nominal receiver by
the position of the expression in the checked tree. Loading the tree
validates the method signature and rebuilds the operator map using the
client's nodes. Open operand types can depend on the presence of a method
with the same name. An operation on two known integers does not depend
on an unrelated record's addition method.

List concatenation and indexing introduce generic calls in the native
backend. Their specialization requests use the same operand and return
layout checks as explicit calls. The source for these helpers is in the
compiler fingerprint. A reader resolves the helper in its own prelude
before applying a request.

A project archive contains the reverse edges observed during its last
successful build. The checker compares normalized types and mutability,
tracks class visibility, and revalidates stored layouts and member lookups.
Code objects distinguish calling conventions from inline bodies. Wasm
objects track binding kinds, arity and constructors. Rebuilding the graph
from the current readers drops deleted edges. A failed build never replaces
the previous graph. The rebuild report also lists context-dependent
checks and native bodies compiled without saving an object. The API
audit counts these as compilation work.

The reverse index can reject a stale record early. The complete record key
and ambient checks still decide reuse, even if the index is absent.
Explicit libraries get their own exact lookup before project cache misses.
Several independent native changes can share a linked layout if every
replacement has the same shape, source offsets, code size, metadata and
relocations as its original. The linker validates the complete patch set
in memory before publishing the new image. The disposable cache stores
a single batch of replacements and a reference to a complete image.
A missing base, incompatible target or damaged batch forces a miss.
A linked image never depends on the cache at run time.

Native objects record whether generation actually queried the program's
null handling mode. Pruning an unrelated nullable function from a library
does not invalidate arithmetic and list operations that never consult
that mode. Boxed arguments and captured values have distinct ABI keys.
A call also depends on its hidden global arguments and whether they fit
in registers. Records, enum payloads, collections and nested fields share
a traversal in declaration order. Its local numbers describe links and
cycles within a type, independent of the order of modules. An object
stores each root layout once. A dependency stamp expands only the
provider's own layouts, so another argument in a different caller
cannot change that stamp by renumbering the layout table. The linker
restores local variable types using the current traversal. This preserves
debug information when an earlier module introduces another type.

Array access and table operations can request a specialized library
function during emission. Its entry is an import even if the first
request occurred inside the saved body. The linker uses the routine name
and current argument layouts to share the specialization between callers.
When a bounds check fails, the source prefix is a length-prefixed
literal. Linking replaces this literal and adjusts subsequent aligned
data offsets. Inline dependencies are followed transitively to the first
out-of-line call.

A checked body has two sets of positional type variables. Its signature
binds the public parameters. Any fresh variables introduced inside the
definition, including the result of an early exit, are remapped to fresh
local variables when read. A monomorphic input can contain an unsolved
type variable shared by several declarations, for example the element
type of an initially empty array. The key records which inputs share
that variable. The checked body also saves the resulting equations.
After validating the key, layouts and selected members, the reader
applies these equations to the current inputs. This lets a later write
constrain an earlier array without turning it into a polymorphic value.
Default argument helpers use the earliest parameter annotation
or definition span as their source origin.

String operations refer to the shared character count, skip, find
and length routines by role. The first surviving caller can differ
from the first caller in a library. The executable allocates its own
remembered string position when the thread and GC modes permit it.
Tail exits also use the body's complete specialization import list.

File operations import the buffer mapping, collector and output routines
from the linking executable. Windows also resolves each system call to
the local shim. Error handlers and cleanup share an entry routine and
a raise routine. Both labels are restored even if pruning removes the
first caller. Native bodies begin their constant sections on an eight-byte
boundary, including when the first entry is raw diagnostic text.

External calls with numeric and text arguments persist the loader's library and symbol names.
The linker selects the destination image's import slots and relocates
the x86-64 displacement or the AArch64 address pair. It also resolves
the main-thread cell and the thread block and unblock routines. The
main-thread diagnostic uses the current source site. Each object records
its first uses of shared runtime storage in emission order. Text arguments
refer to a shared buffer and a cursor. The linker resolves each reference
to storage in the client and allocates a missing region once. Table
lookups and string hashing use the same scheme for the hash seed, which
the executable initializes at run time. Callbacks and C struct layouts
require additional dependency checks.

Open callback arrays import a dispatcher by the ordered parameter and
result layouts in their type graph. Each client supplies its own set
of functions, and the linker's current dispatcher number can differ
from the one used to publish the caller. Generic member lookups resolve
again using normalized receiver arguments.

A captured function reads fields by position. Its key records their
layouts and whether each field contains a shared box. The function
number in those generated reads belongs to the compilation that
assigned it, so it is normalized when looking up the body. The body
also stores the type actually returned by its last expression. For
example an empty list can have a more general representation than the
declared return type. Local annotations and their reachable schemas
provide relocation targets for debug locals. The compiler follows
potential inline calls and supplied lambdas to collect these annotations,
including nested arrays whose schema does not appear in the caller's
own source. The object that constructs a callback saves the lambda
body, field types, boxing decisions and each use of its ordinal. The linker
assigns ordinals in discovery order and patches the immediate operands on
x86-64 and AArch64. A dispatch entry is imported by signature and the
current lambda, so adding another callback first need not recompile
the code that constructs or calls it.

Array bounds failures
refer to the linked source site through the same report table as
arithmetic failures.

The native linker numbers fieldless enum cases by tag. A call to a
constructor depends on the ordered variants, their payload declarations,
the chosen tag and whether startup supplies a shared case. A relocation
refers to that shared cell by tag, so adding a different enum before it
cannot leave the old cell address in the executable.

A failing call inside an inline expansion can have several source
locations. The object retains a branch to a report with those locations,
including the argument register that holds a dynamic message. The linker
emits the report with the current chain of callers and their debug scopes.

An inferred recursive definition can use its own provisional type. Only
a reference from a different definition before checking it can constrain
that type from outside. In the independent case the saved signature
contains the generalized result and constraints. Loading it creates new
variables for each compilation. A changed declaration or a forward use
still requires checking the signature in context.

The object writer validates the targets of actual machine branches, GC
lifetime events, return sites and tail calls. A reserved label without
an incoming reference can stay unbound. Its position remains reserved
so later label numbers relocate consistently.

### Specializations and callbacks

The native directory keeps the module of each concrete instantiation.
Compiler-generated helpers and prelude code use a separate shared namespace.
A matching declaration name alone cannot select an object. The concrete
argument and result layouts, captured values, call dependencies and runtime
convention must agree. For an inferred result the linker also checks the
templates and signatures used to infer it. A cycle contributes its members
once.

A closed set of callbacks has an ordered layout graph with one edge for
each member. Dispatch comparisons use the same fixed-width identity
relocations as closure constructors. The set of members already registered
in each reachable open dispatcher determines whether an adapter has to be
created. Rendering records and enums depends on their field layouts and
on whether a user-defined conversion exists. Debug ranges from supplied
lambdas and default arguments relocate with their contributing trees.

## Verification

Run `python3 tools/test_module_programs.py target/release/klassic` to compare
every native fixture as a source module and as a binary import after deleting
its source and embedded files. The script starts a fresh compiler for each
phase and disables the cache.

Run the unrelated-edit test with an installed release compiler.

```sh
python3 tools/test_gui_incremental.py target/release/klassic linux-x86_64 aarch64-unknown-linux-gnu aarch64-apple-darwin x86_64-pc-windows-msvc wasm32-unknown-unknown web
python3 tools/test_gui_incremental.py target/release/klassic linux-x86_64 wasm32-wasip1 wasm32-unknown-unknown --kpaint ../kpaint/src
```

The first command changes a separate module used by Notes. The second
uses KPaint's image, path and compositing modules with explicit exports.
Both check that the unrelated modules supply code without new checks
or emissions after a private edit and a public signature change. Each
incremental image must equal a fresh build with the cache disabled.

Run `cargo test --test build_cache`. The suite removes dependencies between
compiler processes, bypasses the cache, compares final bytes, checks actual
record hits, and covers standard modules, relocation, resources, target
mismatch, corruption, conflicting directories and incremental re-emission.

Run `python3 tools/test_stdlib_modules.py target/release/klassic linux-x86_64 wasm32-wasip1 web`
to publish each bundled module independently. Each target checks the
platform-specific import diagnostics, links a client from binary inputs
and compares the result with the same build from bundled sources. Browser
targets also compare the widgets application.

### How the compiler chooses work

For each provider and dependency kind the build graph keeps the readers
of each distinct contract. A caller can depend on more than one
specialization. Comparing the current contract with that caller's set
prevents a traversal-order change from invalidating every user of the
template. After a successful build only the new edges are published.

With --explain-rebuild, a plan native compile line precedes generation.
It identifies the input (binary module, source module, or runtime), the
function and the reason. An ABI or inline change names the affected
provider in the invalidation message. A missing matching fragment and a
failed relocation check are different decisions. Wasm reports the
decision before compiling a function or initializer. The module graph
benchmark checks these decisions independently of output comparison.

A native object in a published module and an object built for a client
can have the same signature and different requirements. For example,
the client may use null values and need additional checks for string
comparisons. If the published object fails validation, the linker checks
the client's cached object against the same requirements before asking
for compilation. With --no-cache, only the published object is available.

On Linux x86-64, a client linking C libraries reserves FS for the dynamic
loader and puts the mutator record in GS. Native objects retain the
offsets of the segment prefixes on mutator instructions. The linker
chooses the segment for each recorded operand, including when an array
helper is shared between a standalone library and a GUI program.

### Local layouts and shared data

Temporary enum instances refer to the declaration by name, tag order,
type parameters and payload annotations. Their fields refer to previously
resolved layouts. A named record must match the imported layout graph. For a structural
record the object carries field names and references to the local or
imported layouts. This includes references to closures constructed in
the same fragment. Dictionary arguments refer to fields in the callback
graph, including dictionaries captured by another callback. The source
call and the linker construct the same specialization key from those
arguments after resolving their slots.
This allows a tuple created by map iteration to move to another program
even when neither the argument nor the result mentions that tuple.

Code that updates tables, remembers a string position or recovers an
exception imports the corresponding runtime cell. The linker allocates
it on first use and shares the symbol across objects. The x64 Linux
monotonic clock diagnostic uses a literal relocation. Directory failures
are emitted with the linked program's source locations.
