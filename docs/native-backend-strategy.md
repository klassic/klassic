# Native Backend Strategy

Klassic builds every executable with its own backends. There is no C or LLVM
backend, and no external compiler, assembler, linker, or code signer is ever
invoked. A complete, self-made native backend is the product's main selling
point.

## Decision

- Write machine code and executable containers (ELF64, PE64, Mach-O)
  directly in Rust, for every supported target.
- Emit the garbage collector into every binary: the generational collector by
  default, with the older single-generation ZGC-style collector behind
  `--gc=legacy`.
- Do not add a backend that depends on an external toolchain (the earlier
  portable C and LLVM backends and their C garbage collector were removed).
- Treat target selection, data layout, executable format, and platform
  constants as explicit metadata.

## Why

The direct backend gives Klassic a small trusted path: parse, rewrite,
typecheck, lower, emit machine code, and write the executable without invoking
external tools. Builds are fast and reproducible, cross-building works from any
host, and the compiler keeps running in constrained environments. Keeping a
second, toolchain-based path meant two runtimes, two collectors, and two sets of
semantics to keep in step.

## Current Boundary

The native target registry records:

- compact target name and standard triple
- architecture
- selected backend
- data layout
- operating system and ABI
- executable format

The compiler resolves a per-compile target context before code generation. That
context pairs the target spec with platform constants, so backend selection and
syscall/ABI constants come from the same target metadata.

## Next Backend Steps

1. Close the coverage gap between the AArch64 Mach-O backend and the x86_64
   backend (for example the run-time Double formatter).
2. Add new targets (Linux AArch64, Intel macOS) by extending the target
   registry first, then a direct backend.
3. Extract a stable low-level native IR only when repeated emitter logic makes
   the split pay for itself.
4. An in-house linker (reading relocatable objects) is the path to separate
   compilation, a precompiled stdlib, and FFI.
