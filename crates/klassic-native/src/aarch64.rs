//! Direct AArch64 backend for `aarch64-apple-darwin` (Apple Silicon
//! macOS). Like the x86_64 ELF backend it emits machine code and the
//! executable container directly — no `cc` / `as` / `ld` / `codesign`
//! — and like that backend's early history it starts from a small
//! vertical slice and grows. The current subset covers top-level
//! `Int` / `Bool` expressions (arithmetic, comparisons, short-circuit
//! logic), `val` / `mutable` locals with assignment, `if` / `while`,
//! and `println` of runtime `Int` / `Bool` values plus string and
//! double literals. Everything else fails with a source-located
//! diagnostic, never wrong code. Generated code is
//! position-independent (`adrp`+`add` for data, relative branches)
//! because the kernel slides `MH_PIE` images.
//!
//! Darwin arm64 syscall convention: number in `x16`, arguments in
//! `x0..`, trap via `svc #0x80`. BSD numbers: `exit` = 1, `write` = 4.

use std::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{ArithOp, BinaryOp, Expr, MatchArm, NarrowKind, Pattern, StringPart, UnaryOp};
use klassic_types::numeric::UNSUPPORTED_PREFIX;

use crate::double_format::Precision;
use crate::macho::{self, DataFixup, FixupSection};
use crate::portable_asm;
#[path = "gc_codegen/macos_generational.rs"]
mod gc_generational;
#[path = "gc_codegen/macos.rs"]
mod gc_macos;

const SYS_EXIT: u16 = 1;
const SYS_WRITE: u16 = 4;
/// Darwin `read`.
const SYS_READ: u16 = 3;
/// Darwin `open`.
const SYS_OPEN: u16 = 5;
/// Darwin `close`.
const SYS_CLOSE: u16 = 6;
/// Darwin `unlink`.
const SYS_UNLINK: u16 = 10;
/// Darwin `access(path, mode)`. `mode = 0` (`F_OK`) checks existence.
const SYS_ACCESS: u16 = 33;
/// Darwin `rmdir`.
const SYS_RMDIR: u16 = 137;
/// Darwin `mkdir`.
const SYS_MKDIR: u16 = 136;
/// Darwin `fstatat64` -- used with `AT_FDCWD` for a plain `stat`.
const SYS_FSTATAT64: u16 = 470;
/// Darwin `rename`.
const SYS_RENAME: u16 = 128;
/// Darwin `gettimeofday`. `syscalls.master` (apple-oss-distributions/xnu)
/// defines this as a **3-argument** syscall marked `NO_SYSCALL_STUB`:
/// `int gettimeofday(struct timeval *tp, struct timezone *tzp,
/// uint64_t *mach_absolute_time)`. An earlier attempt at this builtin
/// called it with only 2 arguments (leaving x2 whatever it happened
/// to hold), which produced inconsistent real-hardware behavior
/// across two CI runs of the same binary depending on call order --
/// a clean syscall-failure abort in one ordering, a SIGSEGV in
/// another, a hallmark of the kernel misinterpreting a garbage x2 as
/// a pointer to write `mach_absolute_time` through. This time x2 is
/// explicitly zeroed (NULL) before the trap, matching the real ABI.
const SYS_GETTIMEOFDAY: u16 = 116;
/// Darwin's `AT_FDCWD` is `-2`, not Linux's `-100` (bsd/sys/fcntl.h).
const AT_FDCWD: i64 = -2;
/// Darwin's `O_*` open flags (bsd/sys/fcntl.h) -- numerically
/// different from Linux's; reusing Linux values would silently
/// corrupt file-open semantics.
const O_RDONLY: u64 = 0;
const O_WRONLY: u64 = 1;
const O_APPEND: u64 = 0x8;
const O_CREAT: u64 = 0x200;
const O_TRUNC: u64 = 0x400;
/// `0o644`: rw-r--r--, the default mode for a newly created file.
const DEFAULT_FILE_MODE: u64 = 0o644;
/// `0o755`: rwxr-xr-x, the default mode for a newly created directory.
const DEFAULT_DIR_MODE: u64 = 0o755;
/// Darwin `mmap`. Heap segments come straight from the kernel.
/// M9: whether the collector stays non-moving. `false` turns on
/// evacuation -- `relocate_start` advances into the Relocate phase instead
/// of returning to Idle, sparse regions become from-space, the load
/// barrier's slow path evacuates on demand and self-heals, and the
/// forwarding-word paths in `mark_visit` / `gc_load_barrier_slow` (whose
/// bit test is the first real user of the AArch64 `bt` lowering) go live.
/// The mutator is ready for it: every routine re-derives interior pointers
/// from a rooted slot after an allocation rather than carrying them across,
/// and the shadow stack holds slot *addresses*, so `relocate_fix_roots`
/// rewrites a moved reference where the mutator will next read it.
const GC_EVAC_OFF: bool = false;

const SYS_MMAP: u16 = 197;

/// Bytes reserved on the machine stack for one rendered Double: the shared
/// formatter's scratch, whose front receives the text.
const DOUBLE_BUFFER_BYTES: u32 = crate::double_format::SCRATCH_BYTES as u32;

/// `S_IFDIR` (0o040000) >> 12, the value `st_mode`'s type field takes for a
/// directory; `S_IFREG` (0o100000) >> 12 for a regular file.
const S_IFDIR_SHIFTED: u32 = 0o4;
const S_IFREG_SHIFTED: u32 = 0o10;
const STDOUT_FD: u64 = 1;
const STDERR_FD: u64 = 2;
/// One bump-allocator segment. Exhaustion mmaps a fresh segment (the
/// old one leaks until the backend grows a collector — same place the
/// x86_64 backend started).
/// Darwin MAP_ANON | MAP_PRIVATE.
const MMAP_ANON_PRIVATE: u64 = 0x1002;
const PROT_READ_WRITE: u64 = 3;

/// AArch64 general-purpose registers used by the subset. The numeric
/// value is the register number in instruction encodings; 31 encodes
/// `xzr` or `sp` depending on position and is handled inside the
/// emission helpers rather than exposed here.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Reg {
    X0 = 0,
    X1 = 1,
    X2 = 2,
    X3 = 3,
    X4 = 4,
    X5 = 5,
    X6 = 6,
    X7 = 7,
    X8 = 8,
    X9 = 9,
    X10 = 10,
    X11 = 11,
    X12 = 12,
    /// Darwin syscall number register.
    X16 = 16,
    /// Intra-procedure scratch: the `--gc-verify` load fast path keeps the
    /// loaded word here (`emit_field_load_fast`), and the store fast path
    /// builds the new word here (`emit_field_store_fast`). Never live
    /// elsewhere.
    X17 = 17,
    /// Reserved (formerly the bump allocator's next/end pointers, which
    /// the garbage collector's `gc_alloc` and its `__DATA` cells replaced).
    #[allow(dead_code)]
    X19 = 19,
    /// Reserved; see `X19`.
    #[allow(dead_code)]
    X20 = 20,
    /// Callee-saved: `argc`, captured from dyld's `LC_MAIN` entry.
    X21 = 21,
    /// Callee-saved: `argv`, captured from dyld's `LC_MAIN` entry.
    X22 = 22,
    /// Callee-saved: `envp`, captured from dyld's `LC_MAIN` entry.
    X23 = 23,
    /// Callee-saved: GC load-barrier colour-strip mask (`ColorStrip`).
    /// Seeded once at startup; the portable collector keeps it live.
    #[allow(dead_code)]
    X24 = 24,
    /// Callee-saved: GC current good colour (`GoodColor`).
    #[allow(dead_code)]
    X25 = 25,
    /// Callee-saved: GC bad-colour test mask (`BadMask`).
    #[allow(dead_code)]
    X26 = 26,
    /// Callee-saved: current mutator record in generational code.
    X28 = 28,
    /// The frame pointer, as a base register for the GC's rbp-relative
    /// frame slots (`[x29, #-offset]`). The rest of the backend addresses
    /// the frame through the local-slot helpers and `mov_fp_sp`.
    #[allow(dead_code)]
    X29 = 29,
}

/// AAPCS64 integer argument registers, in order.
const ARG_REGS: [Reg; 8] = [
    Reg::X0,
    Reg::X1,
    Reg::X2,
    Reg::X3,
    Reg::X4,
    Reg::X5,
    Reg::X6,
    Reg::X7,
];

/// AArch64 condition codes (B.cond / CSINC encodings).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Cond {
    Eq = 0,
    Ne = 1,
    /// Unsigned "higher or same" (carry set). Also the GC port's
    /// `AboveOrEqual`. Same encoding as ARM `CS`. Inert until the
    /// PortableAsm condition mapping (M4) constructs it.
    #[allow(dead_code)]
    Hs = 2,
    /// Carry clear. Darwin's `svc #0x80` convention signals a
    /// *successful* syscall this way (carry set = failure, x0 holds
    /// the positive errno) — the mirror image of Linux's
    /// negative-rax convention. Also the GC port's unsigned `Below`.
    Cc = 3,
    /// After `fcmp`: strictly less, unordered fails — the float `<`.
    Mi = 4,
    /// No signed overflow.
    Vc = 7,
    /// Unsigned "higher" (strictly greater). The GC port's `Above`.
    /// Inert until the PortableAsm condition mapping (M4).
    #[allow(dead_code)]
    Hi = 8,
    /// After `fcmp`: less-or-equal, unordered fails — the float `<=`.
    Ls = 9,
    Ge = 10,
    Lt = 11,
    Gt = 12,
    Le = 13,
}

impl Cond {
    /// The AArch64 condition encoding flips the polarity in the low
    /// bit, which `cset` (alias of `csinc` with the inverted
    /// condition) relies on.
    fn inverted_bits(self) -> u32 {
        (self as u32) ^ 1
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct Label(usize);

/// Handle to a zero-initialized cell in the writable `__DATA,__bss`
/// section; the value is the byte offset from the segment base. The
/// AArch64 analog of the x86-64 backend's data label.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct DataLabel(usize);

enum BranchKind {
    /// `adr xd, label` for a nearby runtime entry (checked +/- 1 MiB).
    Address(Reg),
    /// Position-independent address using a signed 32-bit displacement.
    FarAddress(Reg),
    /// `b label` — 26-bit signed word offset.
    Unconditional,
    /// `bl label` — 26-bit signed word offset, link register.
    Link,
    /// `b.cond label` — 19-bit signed word offset.
    Conditional(Cond),
    /// `cbz xreg, label`.
    CompareZero(Reg),
    /// `cbnz xreg, label`.
    CompareNonZero(Reg),
}

struct BranchFixup {
    code_offset: usize,
    label: Label,
    kind: BranchKind,
}

#[derive(Default)]
struct Assembler {
    code: Vec<u8>,
    rodata: Vec<u8>,
    fixups: Vec<DataFixup>,
    imports: Vec<macho::ImportSymbol>,
    labels: Vec<Option<usize>>,
    branches: Vec<BranchFixup>,
    /// Total bytes reserved in `__DATA,__bss` (the GC's zero-init cells).
    /// Zero for pre-GC programs, so no writable segment is emitted.
    bss_len: usize,
    /// Set by the PortableAsm `bt_reg_imm8` lowering (which becomes a
    /// flag-setting `tst reg, #(1<<bit)` → Z = (bit == 0)); the next
    /// `jcc_label` consumes it to remap the x86 carry-based condition to
    /// the AArch64 zero-based one. The GC always emits the branch
    /// immediately after the bit test.
    bt_pending: bool,
}

/// The registers a barrier's slow path has to leave as it found them here.
/// x10-x12 have no name in the portable register set, which is why this list
/// lives on this side of the trait rather than in the shared routine.
/// The same, around an allocation: x4/x5 carry the arguments, so they are not
/// in this list, and x8 is (the barrier's field address is not live here).
/// What the allocation wrapper saves around the routine: the registers this
/// backend has live across an allocation. Read in one place -- the wrapper --
/// so no call site can hold a list that drifts from what the routine
/// actually clobbers.
const ALLOC_SAVED: [Reg; 10] = [
    Reg::X1,
    Reg::X2,
    Reg::X3,
    Reg::X6,
    Reg::X7,
    Reg::X8,
    Reg::X9,
    Reg::X10,
    Reg::X11,
    Reg::X12,
];

/// The same for the load barrier's slow path. Its list differs from the
/// allocation's: the allocation's own arguments are live where the barrier's
/// are not.
const BARRIER_SAVED: [Reg; 11] = [
    Reg::X1,
    Reg::X2,
    Reg::X3,
    Reg::X4,
    Reg::X5,
    Reg::X6,
    Reg::X7,
    Reg::X9,
    Reg::X10,
    Reg::X11,
    Reg::X12,
];

impl Assembler {
    /// Preserve every live volatile register around a foreign clock call.
    /// Stack layout: 9 GPR pairs (144), all 32 Q registers (512), timespec (16).
    /// FP/LR have a separate frame record. Only x0 and flags change on return.
    fn emit_gc_monotonic_ns(&mut self) {
        let failed = self.new_label();
        let done = self.new_label();
        self.push_frame_record();
        self.sub_sp_imm(672);
        for pair in 0..9_u32 {
            let first = 1 + pair * 2;
            let second = if pair == 8 { 31 } else { first + 1 };
            self.word(0xa900_0000 | ((pair * 2) << 15) | (second << 10) | (31 << 5) | first);
        }
        for pair in 0..16_u32 {
            self.word(
                0xad00_0000
                    | ((9 + pair * 2) << 15)
                    | ((pair * 2 + 1) << 10)
                    | (31 << 5)
                    | (pair * 2),
            );
        }
        self.mov_imm64(Reg::X0, 4); // Darwin CLOCK_MONOTONIC_RAW
        self.add_reg_sp_imm(Reg::X1, 656);
        self.call_import(macho::ImportSymbol::ClockGettime);
        self.word(0x2a00_03e0); // mov w0, w0: C int result's upper half is unspecified
        self.branch(failed, BranchKind::CompareNonZero(Reg::X0));
        self.add_reg_sp_imm(Reg::X1, 656);
        self.ldr_imm(Reg::X0, Reg::X1, 0);
        self.ldr_imm(Reg::X2, Reg::X1, 8);
        self.mov_imm64(Reg::X1, u64::MAX / 1_000_000_000);
        self.cmp_reg(Reg::X0, Reg::X1); // also rejects negative time_t values
        self.branch(failed, BranchKind::Conditional(Cond::Hi));
        self.mov_imm64(Reg::X1, 1_000_000_000);
        self.cmp_reg(Reg::X2, Reg::X1);
        self.branch(failed, BranchKind::Conditional(Cond::Hs));
        self.mul_reg(Reg::X0, Reg::X0, Reg::X1);
        self.word(0xab02_0000); // adds x0, x0, x2
        self.branch(failed, BranchKind::Conditional(Cond::Hs)); // unsigned sum overflow
        for pair in 0..16_u32 {
            self.word(
                0xad40_0000
                    | ((9 + pair * 2) << 15)
                    | ((pair * 2 + 1) << 10)
                    | (31 << 5)
                    | (pair * 2),
            );
        }
        for pair in 0..9_u32 {
            let first = 1 + pair * 2;
            let second = if pair == 8 { 31 } else { first + 1 };
            self.word(0xa940_0000 | ((pair * 2) << 15) | (second << 10) | (31 << 5) | first);
        }
        self.add_sp_imm(672);
        self.pop_frame_record();
        self.branch(done, BranchKind::Unconditional);
        self.bind(failed);
        let message = b"GC monotonic clock failed\n";
        let offset = self.rodata.len();
        self.rodata.extend_from_slice(message);
        self.mov_imm64(Reg::X0, 2);
        self.load_rodata_address(Reg::X1, offset);
        self.mov_imm64(Reg::X2, message.len() as u64);
        self.mov_imm64(Reg::X16, SYS_WRITE as u64);
        self.svc_0x80();
        self.mov_imm64(Reg::X0, 1);
        self.mov_imm64(Reg::X16, SYS_EXIT as u64);
        self.svc_0x80();
        self.word(0xd420_0000); // brk: exit cannot return
        self.bind(done);
        self.bt_pending = false;
    }
    /// Eager libSystem import through a GOT slot. IP0/x16 is caller-saved;
    /// callers preserve LR and any live volatile registers before this call.
    fn call_import(&mut self, symbol: macho::ImportSymbol) {
        let slot = self
            .imports
            .iter()
            .position(|&s| s == symbol)
            .unwrap_or_else(|| {
                self.imports.push(symbol);
                self.imports.len() - 1
            });
        let adrp_offset = self.code.len();
        self.word(0x9000_0010); // adrp x16, GOT page
        let add_offset = self.code.len();
        self.word(0x9100_0210); // add x16, x16, page offset
        self.fixups.push(DataFixup {
            adrp_offset,
            add_offset,
            data_offset: slot * 8,
            section: FixupSection::Imports,
        });
        self.ldr_imm(Reg::X16, Reg::X16, 0);
        self.word(0xd63f_0200); // blr x16
        self.bt_pending = false;
    }
    fn word(&mut self, instruction: u32) {
        self.code.extend_from_slice(&instruction.to_le_bytes());
    }

    fn new_label(&mut self) -> Label {
        self.labels.push(None);
        Label(self.labels.len() - 1)
    }

    fn bind(&mut self, label: Label) {
        debug_assert!(self.labels[label.0].is_none(), "label bound twice");
        self.labels[label.0] = Some(self.code.len());
    }

    fn branch(&mut self, label: Label, kind: BranchKind) {
        self.branches.push(BranchFixup {
            code_offset: self.code.len(),
            label,
            kind,
        });
        // Placeholder opcodes; offsets are patched in `finish`.
        match self.branches.last().expect("just pushed").kind {
            BranchKind::Address(reg) => self.word(0x1000_0000 | reg as u32),
            BranchKind::FarAddress(reg) => {
                self.word(0x1000_0000 | reg as u32); // adr reg, .
                self.movz(Reg::X10, 0, 0);
                self.movk(Reg::X10, 0, 1);
                self.word(0x8b2a_c000 | ((reg as u32) << 5) | reg as u32); // add reg, reg, w10, sxtw
            }
            BranchKind::Unconditional => self.word(0x1400_0000),
            BranchKind::Link => self.word(0x9400_0000),
            BranchKind::Conditional(cond) => self.word(0x5400_0000 | cond as u32),
            BranchKind::CompareZero(reg) => self.word(0xb400_0000 | reg as u32),
            BranchKind::CompareNonZero(reg) => self.word(0xb500_0000 | reg as u32),
        }
    }

    fn patch_jump(&mut self, at: usize, label: Label) {
        self.code[at..at + 4].copy_from_slice(&0x1400_0000_u32.to_le_bytes());
        self.branches.push(BranchFixup {
            code_offset: at,
            label,
            kind: BranchKind::Unconditional,
        });
    }

    /// Resolve every recorded branch against its bound label.
    fn finish(&mut self) {
        for fixup in &self.branches {
            let target = self.labels[fixup.label.0].expect("branch target label never bound");
            let delta_words = (target as i64 - fixup.code_offset as i64) / 4;
            let mut word_bytes = [0u8; 4];
            word_bytes.copy_from_slice(&self.code[fixup.code_offset..fixup.code_offset + 4]);
            let word = u32::from_le_bytes(word_bytes);
            let patched = match fixup.kind {
                BranchKind::FarAddress(_) => {
                    let delta = i32::try_from(target as i64 - fixup.code_offset as i64)
                        .expect("thread body offset fits in 32 bits")
                        as u32;
                    for (index, bits) in [(4, delta & 0xffff), (8, delta >> 16)] {
                        let offset = fixup.code_offset + index;
                        let bytes = &mut self.code[offset..offset + 4];
                        let instruction = u32::from_le_bytes(bytes.try_into().unwrap());
                        bytes.copy_from_slice(&(instruction | (bits << 5)).to_le_bytes());
                    }
                    word
                }
                BranchKind::Address(_) => {
                    let delta = target as i64 - fixup.code_offset as i64;
                    assert!(
                        (-(1 << 20)..(1 << 20)).contains(&delta),
                        "ADR runtime target out of range"
                    );
                    word | (((delta as u32) & 3) << 29) | ((((delta as u32) >> 2) & 0x7ffff) << 5)
                }
                BranchKind::Unconditional | BranchKind::Link => {
                    word | ((delta_words as u32) & 0x03ff_ffff)
                }
                BranchKind::Conditional(_)
                | BranchKind::CompareZero(_)
                | BranchKind::CompareNonZero(_) => word | (((delta_words as u32) & 0x7_ffff) << 5),
            };
            self.code[fixup.code_offset..fixup.code_offset + 4]
                .copy_from_slice(&patched.to_le_bytes());
        }
        self.branches.clear();
    }

    /// `movz xd, #imm16, lsl #(16 * shift)`
    fn movz(&mut self, reg: Reg, imm16: u16, shift: u32) {
        self.word(0xd280_0000 | (shift << 21) | (u32::from(imm16) << 5) | reg as u32);
    }

    /// `movk xd, #imm16, lsl #(16 * shift)`
    fn movk(&mut self, reg: Reg, imm16: u16, shift: u32) {
        self.word(0xf280_0000 | (shift << 21) | (u32::from(imm16) << 5) | reg as u32);
    }

    /// Materialize an arbitrary 64-bit constant. Negative values get
    /// the movn-free simple form: movz/movk all four halfwords.
    fn mov_imm64(&mut self, reg: Reg, value: u64) {
        self.movz(reg, value as u16, 0);
        for shift in 1..4u32 {
            let part = (value >> (16 * shift)) as u16;
            if part != 0 {
                self.movk(reg, part, shift);
            }
        }
    }

    /// `mov xd, xm` (orr xd, xzr, xm)
    fn mov_reg(&mut self, dst: Reg, src: Reg) {
        self.word(0xaa00_03e0 | ((src as u32) << 16) | dst as u32);
    }

    fn add_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x8b00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    fn sub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xcb00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `mul xd, xn, xm` (madd with xzr accumulator)
    fn mul_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9b00_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    fn sdiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9ac0_0c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `udiv xd, xn, xm`
    fn udiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9ac0_0800 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `msub xd, xn, xm, xa` — xd = xa - xn * xm (remainder helper).
    fn msub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg, acc: Reg) {
        self.word(
            0x9b00_8000
                | ((rhs as u32) << 16)
                | ((acc as u32) << 10)
                | ((lhs as u32) << 5)
                | dst as u32,
        );
    }

    /// `adds xd, xn, xm`
    fn adds_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xab00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `subs xd, xn, xm`
    fn subs_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xeb00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `smulh xd, xn, xm` — the high half of the signed 128-bit product.
    fn smulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9b40_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `umulh xd, xn, xm` — the high half of the unsigned 128-bit product.
    fn umulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9bc0_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `sxtw xd, wn` — sign-extend the low 32 bits.
    fn sxtw_reg(&mut self, dst: Reg, src: Reg) {
        self.word(0x9340_7c00 | ((src as u32) << 5) | dst as u32);
    }

    /// `cmp xn, xm, asr #63`
    fn cmp_reg_sign_of(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xeb80_fc1f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    /// `cmp xn, xm` (subs xzr, xn, xm)
    fn cmp_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xeb00_001f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    // The logical-register and unscaled load/store primitives below are
    // added for the AArch64 GC port and stay inert (dead code) until the
    // PortableAsm impl (M4) lowers `and/or/xor/test_reg_reg`,
    // `load/store_ptr_disp32`, and `bt_reg_imm8` onto them.

    /// `and xd, xn, xm` (logical AND, shifted register, shift 0).
    #[allow(dead_code)]
    fn and_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x8a00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `orr xd, xn, xm` (logical OR). `mov xd, xm` is the `xn = xzr` case.
    #[allow(dead_code)]
    fn orr_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xaa00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `eor xd, xn, xm` (logical XOR).
    #[allow(dead_code)]
    fn eor_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xca00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `tst xn, xm` (ands xzr, xn, xm) — flag-setting AND that discards
    /// its result, setting Z = ((xn & xm) == 0). The GC port lowers
    /// `test_reg_reg` here, and its bit-test to `tst xn, scratch` with a
    /// materialized `1 << bit` mask (avoiding the logical-immediate
    /// encoder), then remaps the following conditional branch.
    #[allow(dead_code)]
    fn tst_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xea00_001f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    /// `cset xd, cond`
    fn cset(&mut self, dst: Reg, cond: Cond) {
        self.word(0x9a9f_07e0 | (cond.inverted_bits() << 12) | dst as u32);
    }

    /// `sub sp, sp, #imm12`
    fn sub_sp_imm(&mut self, imm: u32) {
        debug_assert!(imm < 4096);
        self.word(0xd100_03ff | (imm << 10));
    }

    /// Reserve the frame now and fill in its size later. How many slots a body
    /// needs is only known once it has been compiled -- temporaries for a fold,
    /// a map, a collection literal and an inlined lambda are all taken as the
    /// emission goes -- and predicting it from the syntax got the answer wrong
    /// in a way that overwrote the saved frame record. So the instruction is
    /// emitted with a zero immediate and patched from the high-water mark.
    fn sub_sp_placeholder(&mut self) -> usize {
        let at = self.code.len();
        self.sub_sp_imm(0);
        at
    }

    fn patch_sub_sp(&mut self, at: usize, imm: u32) {
        debug_assert!(imm < 4096);
        let instruction: u32 = 0xd100_03ff | (imm << 10);
        self.code[at..at + 4].copy_from_slice(&instruction.to_le_bytes());
    }

    /// `add sp, sp, #imm12`
    fn add_sp_imm(&mut self, imm: u32) {
        debug_assert!(imm < 4096);
        self.word(0x9100_03ff | (imm << 10));
    }

    /// `add xd, sp, #imm12`
    fn add_reg_sp_imm(&mut self, dst: Reg, imm: u32) {
        debug_assert!(imm < 4096);
        self.word(0x9100_0000 | (imm << 10) | (31 << 5) | dst as u32);
    }

    /// `add xd, xn, #imm12`
    fn add_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
        // The shifted form adds a multiple of 4096 without a scratch
        // register. Frame addresses can exceed the unshifted immediate.
        let mut pages = imm >> 12;
        let mut src = src;
        while pages != 0 {
            let chunk = pages.min(4095);
            self.word(0x9140_0000 | (chunk << 10) | ((src as u32) << 5) | dst as u32);
            src = dst;
            pages -= chunk;
        }
        let imm = imm & 4095;
        self.word(0x9100_0000 | (imm << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `mov x29, sp`
    fn mov_fp_sp(&mut self) {
        self.word(0x9100_03fd);
    }

    /// `str xt, [sp, #-16]!` — 16-byte stride keeps sp aligned, which
    /// Darwin arm64 enforces in hardware on sp-based accesses.
    fn push(&mut self, reg: Reg) {
        self.word(0xf81f_0fe0 | reg as u32);
    }

    /// `ldr xt, [sp], #16`
    fn pop(&mut self, reg: Reg) {
        self.word(0xf841_07e0 | reg as u32);
    }

    /// `str xt, [x29, #offset]` (unsigned, 8-byte scaled)
    fn store_local(&mut self, reg: Reg, offset: u32) {
        debug_assert!(offset.is_multiple_of(8));
        if offset / 8 < 4096 {
            self.str_imm(reg, Reg::X29, offset);
        } else {
            let index = if reg == Reg::X16 { Reg::X17 } else { Reg::X16 };
            self.push(index);
            self.mov_imm64(index, offset.into());
            self.str_reg_offset(reg, Reg::X29, index);
            self.pop(index);
        }
    }

    /// `ldr xt, [x29, #offset]`
    fn load_local(&mut self, reg: Reg, offset: u32) {
        debug_assert!(offset.is_multiple_of(8));
        if offset / 8 < 4096 {
            self.ldr_imm(reg, Reg::X29, offset);
        } else {
            debug_assert_ne!(reg, Reg::X29);
            self.mov_imm64(reg, offset.into());
            self.ldr_reg_offset(reg, Reg::X29, reg);
        }
    }

    /// `ldur xt, [xn, #simm9]` — unscaled load, signed 9-bit byte offset
    /// in `-256..=255`. The GC port needs this for the object header's
    /// `[base-16]` (word0) / `[base-8]` (type tag) accesses, which the
    /// scaled `ldr` immediate form cannot express (it is non-negative).
    #[allow(dead_code)]
    fn ldur(&mut self, reg: Reg, base: Reg, offset: i32) {
        debug_assert!((-256..=255).contains(&offset));
        let imm9 = (offset as u32) & 0x1ff;
        self.word(0xf840_0000 | (imm9 << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `stur xt, [xn, #simm9]` — unscaled store, signed 9-bit byte offset.
    #[allow(dead_code)]
    fn stur(&mut self, reg: Reg, base: Reg, offset: i32) {
        debug_assert!((-256..=255).contains(&offset));
        let imm9 = (offset as u32) & 0x1ff;
        self.word(0xf800_0000 | (imm9 << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `strb wt, [xn, #-1]!`
    fn store_byte_pre_decrement(&mut self, reg: Reg, base: Reg) {
        self.word(0x3800_0c00 | (0x1ff << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `adrp xd, <page>` + `add xd, xd, #<pageoff>` addressing a byte
    /// in rodata; both immediates are zero placeholders patched by the
    /// Mach-O writer once the image layout is final.
    fn load_rodata_address(&mut self, reg: Reg, data_offset: usize) {
        let adrp_offset = self.code.len();
        self.word(0x9000_0000 | reg as u32);
        let add_offset = self.code.len();
        let rn = reg as u32;
        self.word(0x9100_0000 | (rn << 5) | rn);
        self.fixups.push(DataFixup {
            adrp_offset,
            add_offset,
            data_offset,
            section: FixupSection::Rodata,
        });
    }

    /// Reserve `count` zero-initialized 8-byte cells in the writable
    /// `__DATA,__bss` section and return a handle to the first. The GC's
    /// mutable globals (heap pointers, phase, mark worklist, region
    /// tables, counters, ...) live here — the AArch64 analog of the
    /// x86-64 backend's `data_label_with_i64s(&[0; count])`. Inert until
    /// the GC runtime wiring (M5) reserves and addresses cells.
    #[allow(dead_code)]
    fn reserve_data_cells(&mut self, count: usize) -> DataLabel {
        let label = DataLabel(self.bss_len);
        self.bss_len += count * 8;
        label
    }

    /// `adrp xd, <page>` + `add xd, xd, #<pageoff>` addressing a cell in
    /// `__DATA,__bss`; the immediates are zero placeholders patched by the
    /// Mach-O writer against the segment vmaddr once the layout is final.
    /// The GC port lowers `mov_data_addr` here.
    #[allow(dead_code)]
    fn load_data_address(&mut self, reg: Reg, label: DataLabel) {
        let adrp_offset = self.code.len();
        self.word(0x9000_0000 | reg as u32);
        let add_offset = self.code.len();
        let rn = reg as u32;
        self.word(0x9100_0000 | (rn << 5) | rn);
        self.fixups.push(DataFixup {
            adrp_offset,
            add_offset,
            data_offset: label.0,
            section: FixupSection::Data,
        });
    }

    /// `svc #0x80` — Darwin syscall trap.
    fn svc_0x80(&mut self) {
        self.word(0xd400_1001);
    }

    fn intern_rodata(&mut self, bytes: &[u8]) -> usize {
        let offset = self.rodata.len();
        self.rodata.extend_from_slice(bytes);
        offset
    }

    /// Intern a string literal as a `[len: u64][bytes]` object —
    /// byte-identical to what the bump allocator produces, so every
    /// string value is one pointer regardless of where it lives.
    fn intern_string_object(&mut self, text: &str) -> usize {
        while !self.rodata.len().is_multiple_of(8) {
            self.rodata.push(0);
        }
        let offset = self.rodata.len();
        self.rodata
            .extend_from_slice(&(text.len() as u64).to_le_bytes());
        self.rodata.extend_from_slice(text.as_bytes());
        offset
    }

    /// Intern a NUL-terminated C string — the shape every Darwin
    /// path-taking syscall (`access`, and later `open`/`unlink`/...)
    /// requires, distinct from `intern_string_object`'s length-prefixed
    /// Klassic string layout.
    fn intern_nul_terminated(&mut self, text: &str) -> usize {
        let offset = self.rodata.len();
        self.rodata.extend_from_slice(text.as_bytes());
        self.rodata.push(0);
        offset
    }

    /// write(fd, <rodata bytes>, len) — clobbers x0/x1/x2/x16.
    fn emit_write_rodata(&mut self, fd: u64, bytes: &[u8]) {
        let data_offset = self.intern_rodata(bytes);
        self.mov_imm64(Reg::X0, fd);
        self.load_rodata_address(Reg::X1, data_offset);
        self.mov_imm64(Reg::X2, bytes.len() as u64);
        self.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
        self.svc_0x80();
    }

    /// `x0 = 1` if the preceding Darwin syscall succeeded (carry
    /// clear), `0` otherwise — the qword-per-value sentinel `Dir#exists`
    /// and friends return instead of aborting. Darwin's `svc #0x80`
    /// carry-flag convention is the mirror image of Linux's
    /// negative-rax convention (see issue #538, M11).
    fn cset_syscall_succeeded(&mut self) {
        self.cset(Reg::X0, Cond::Cc);
    }

    /// Abort with `message` to stderr and `exit(1)` if the preceding
    /// Darwin syscall's carry flag signals failure (carry set). The
    /// abort-on-failure counterpart to `cset_syscall_succeeded`,
    /// deferred from M11 until a caller (M14 file I/O) actually
    /// needed it.
    fn emit_abort_if_syscall_failed(&mut self, message: &[u8]) {
        let ok = self.new_label();
        self.branch(ok, BranchKind::Conditional(Cond::Cc));
        self.emit_write_rodata(STDERR_FD, message);
        self.emit_exit(1);
        self.bind(ok);
    }

    fn emit_exit(&mut self, status: u64) {
        self.mov_imm64(Reg::X0, status);
        self.mov_imm64(Reg::X16, u64::from(SYS_EXIT));
        self.svc_0x80();
    }

    /// Decompose the signed integer in x0 into decimal digits at the
    /// tail of a 32-byte stack buffer the caller has reserved
    /// (`sub sp, #32`). Leaves x1 = first byte, sp+32 = one past the
    /// end. Clobbers x0/x2-x5.
    fn emit_int_digits(&mut self, include_newline: bool) {
        self.add_reg_sp_imm(Reg::X1, 32); // one past the buffer end
        if include_newline {
            self.mov_imm64(Reg::X3, b'\n' as u64);
            self.store_byte_pre_decrement(Reg::X3, Reg::X1);
        }
        // x5 = 1 when negative, then continue with |value|.
        self.cmp_x0_zero();
        self.cset(Reg::X5, Cond::Lt);
        let non_negative = self.new_label();
        self.branch(non_negative, BranchKind::Conditional(Cond::Ge));
        self.neg_x0();
        self.bind(non_negative);
        // Digit loop: do { x4 = x0 / 10; digit = x0 - x4*10; } while x0.
        let digit_loop = self.new_label();
        self.bind(digit_loop);
        // Unsigned: |i64::MIN| only fits as an unsigned magnitude.
        self.mov_imm64(Reg::X3, 10);
        self.udiv_reg(Reg::X4, Reg::X0, Reg::X3);
        self.msub_reg(Reg::X2, Reg::X4, Reg::X3, Reg::X0);
        self.add_reg_imm(Reg::X2, Reg::X2, u32::from(b'0'));
        self.store_byte_pre_decrement(Reg::X2, Reg::X1);
        self.mov_reg(Reg::X0, Reg::X4);
        self.branch(digit_loop, BranchKind::CompareNonZero(Reg::X0));
        let no_sign = self.new_label();
        self.branch(no_sign, BranchKind::CompareZero(Reg::X5));
        self.mov_imm64(Reg::X3, b'-' as u64);
        self.store_byte_pre_decrement(Reg::X3, Reg::X1);
        self.bind(no_sign);
    }

    /// Format a signed integer and newline in a native stack buffer
    /// and prepare the write arguments.
    fn prepare_int_line_write(&mut self) {
        self.sub_sp_imm(32);
        self.emit_int_digits(true);
        // write(1, x1, (sp+32) - x1)
        self.add_reg_sp_imm(Reg::X2, 32);
        self.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.mov_imm64(Reg::X0, STDOUT_FD);
        self.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
    }

    /// `cmp x0, #0`
    fn cmp_x0_zero(&mut self) {
        self.word(0xf100_001f);
    }

    /// `neg x0, x0` (sub x0, xzr, x0)
    fn neg_x0(&mut self) {
        self.word(0xcb00_03e0);
    }

    // --- scalar double FP (the value lives in a GP register as raw
    // bits; these move it through d0/d1 for the actual operation) ---

    /// `fmov dd, xn` — reinterpret the GP bits as a double in dN.
    fn fmov_d_from_x(&mut self, d: u32, x: Reg) {
        self.word(0x9e67_0000 | ((x as u32) << 5) | d);
    }

    /// `fmov xd, dn` — reinterpret the double bits back into a GP reg.
    fn fmov_x_from_d(&mut self, x: Reg, d: u32) {
        self.word(0x9e66_0000 | (d << 5) | x as u32);
    }

    fn fadd_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_2800 | (dm << 16) | (dn << 5) | dd);
    }

    fn fsub_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_3800 | (dm << 16) | (dn << 5) | dd);
    }

    fn fmul_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_0800 | (dm << 16) | (dn << 5) | dd);
    }

    fn fdiv_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_1800 | (dm << 16) | (dn << 5) | dd);
    }

    /// `fsqrt dd, dn`
    fn fsqrt_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e61_c000 | (dn << 5) | dd);
    }

    /// `fneg dd, dn`
    fn fneg_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e61_4000 | (dn << 5) | dd);
    }

    /// `fabs dd, dn`
    fn fabs_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e60_c000 | (dn << 5) | dd);
    }

    /// `scvtf dd, xn` — signed 64-bit integer to double.
    fn scvtf_d_from_x(&mut self, dd: u32, x: Reg) {
        self.word(0x9e62_0000 | ((x as u32) << 5) | dd);
    }

    /// `fcvtzs xd, dn` — double to signed 64-bit integer, truncating.
    fn fcvtzs_x_from_d(&mut self, x: Reg, dn: u32) {
        self.word(0x9e78_0000 | (dn << 5) | x as u32);
    }

    /// `frintm dd, dn` — round toward minus infinity. Unused: this language's
    /// `floor` truncates toward zero (see the `floor` builtin), so `fcvtzs`
    /// alone is the whole operation. Kept because it is the natural companion
    /// to `frintp` and the next rounding builtin will want it.
    #[allow(dead_code)]
    fn frintm_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e65_4000 | (dn << 5) | dd);
    }

    /// `frintp dd, dn` — round toward plus infinity (ceil).
    fn frintp_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e64_c000 | (dn << 5) | dd);
    }

    /// `frinta dd, dn` — round to nearest, ties away from zero (Rust's
    /// `f64::round`).
    fn frinta_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e66_4000 | (dn << 5) | dd);
    }

    /// `frintz dd, dn` — round toward zero.
    fn frintz_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e65_c000 | (dn << 5) | dd);
    }

    /// `fcvt sd, dn` — round to a 32-bit float.
    fn fcvt_s_from_d(&mut self, sd: u32, dn: u32) {
        self.word(0x1e62_4000 | (dn << 5) | sd);
    }

    /// `fcvt dd, sn`
    fn fcvt_d_from_s(&mut self, dd: u32, sn: u32) {
        self.word(0x1e22_c000 | (sn << 5) | dd);
    }

    /// `fcmp dn, dm` — sets NZCV for a conditional-set.
    fn fcmp_d(&mut self, dn: u32, dm: u32) {
        self.word(0x1e60_2000 | (dm << 16) | (dn << 5));
    }

    /// `sub xd, xn, #imm12`
    fn sub_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
        debug_assert!(imm < 4096);
        self.word(0xd100_0000 | (imm << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `cmp xn, #imm12` (subs xzr, xn, #imm)
    fn cmp_imm(&mut self, reg: Reg, imm: u32) {
        debug_assert!(imm < 4096);
        self.word(0xf100_001f | (imm << 10) | ((reg as u32) << 5));
    }

    /// `dst = 1` if the byte in `byte_reg` is ASCII whitespace
    /// (space/tab/LF/CR/VT/FF, matching the x86_64 backend's
    /// `emit_jump_if_ascii_whitespace` set), `0` otherwise.
    fn is_ascii_whitespace_into(&mut self, byte_reg: Reg, dst: Reg) {
        let is_ws = self.new_label();
        let done = self.new_label();
        for byte in [b' ', b'\t', b'\n', b'\r', 0x0b, 0x0c] {
            self.cmp_imm(byte_reg, u32::from(byte));
            self.branch(is_ws, BranchKind::Conditional(Cond::Eq));
        }
        self.mov_imm64(dst, 0);
        self.branch(done, BranchKind::Unconditional);
        self.bind(is_ws);
        self.mov_imm64(dst, 1);
        self.bind(done);
    }

    /// `dst = 1` if the `len` bytes at `a_ptr` equal the `len` bytes
    /// at `b_ptr`, `0` otherwise. Consumes `len`/`a_ptr`/`b_ptr`
    /// (post-increments through them) -- callers that need the
    /// originals intact afterward should pass working copies.
    /// `scratch1`/`scratch2` hold one byte from each side per
    /// iteration.
    fn bytes_equal(
        &mut self,
        len: Reg,
        a_ptr: Reg,
        b_ptr: Reg,
        dst: Reg,
        scratch1: Reg,
        scratch2: Reg,
    ) {
        let differ = self.new_label();
        let same = self.new_label();
        let done = self.new_label();
        let loop_start = self.new_label();
        self.bind(loop_start);
        self.branch(same, BranchKind::CompareZero(len));
        self.ldrb_post_increment(scratch1, a_ptr);
        self.ldrb_post_increment(scratch2, b_ptr);
        self.cmp_reg(scratch1, scratch2);
        self.branch(differ, BranchKind::Conditional(Cond::Ne));
        self.sub_reg_imm(len, len, 1);
        self.branch(loop_start, BranchKind::Unconditional);
        self.bind(same);
        self.mov_imm64(dst, 1);
        self.branch(done, BranchKind::Unconditional);
        self.bind(differ);
        self.mov_imm64(dst, 0);
        self.bind(done);
    }

    /// `lsr xd, xn, #shift`
    fn lsr_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        debug_assert!(shift < 64);
        self.word(0xd340_0000 | (shift << 16) | (63 << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `lsl xd, xn, #shift`
    fn lsl_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        debug_assert!(0 < shift && shift < 64);
        let immr = 64 - shift;
        let imms = 63 - shift;
        self.word(0xd340_0000 | (immr << 16) | (imms << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `ldr xt, [xn, #imm]` (unsigned, 8-byte scaled)
    fn ldr_imm(&mut self, dst: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(8) && imm / 8 < 4096);
        self.word(0xf940_0000 | ((imm / 8) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `ldr wt, [xn, #imm]` (unsigned, 4-byte scaled, 32-bit --
    /// zero-extends into the full 64-bit register per AAPCS64
    /// W-register write semantics). Used where a field is genuinely
    /// 4 bytes and a 64-bit load would pull in unrelated trailing
    /// bytes (e.g. Darwin's `struct timeval.tv_usec`, a
    /// `__int32_t` immediately followed by 4 bytes of padding).
    fn ldr_imm32(&mut self, dst: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(4) && imm / 4 < 4096);
        self.word(0xb940_0000 | ((imm / 4) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn, #imm]` (unsigned, 8-byte scaled)
    fn str_imm(&mut self, src: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(8) && imm / 8 < 4096);
        self.word(0xf900_0000 | ((imm / 8) << 10) | ((base as u32) << 5) | src as u32);
    }

    /// `ldrb wt, [xn]` — peek without advancing.
    fn ldrb(&mut self, dst: Reg, base: Reg) {
        self.word(0x3940_0000 | ((base as u32) << 5) | dst as u32);
    }

    /// `ldrh wt, [xn, #imm]` (unsigned, 2-byte scaled) -- used to read
    /// Darwin's `stat64.st_mode`, a halfword field.
    fn ldrh_imm(&mut self, dst: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(2) && imm / 2 < 4096);
        self.word(0x7940_0000 | ((imm / 2) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `ldr xt, [xn, xm]` — register-offset load.
    fn ldr_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg) {
        self.word(0xf860_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn, xm]` — register-offset store.
    fn str_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg) {
        self.word(0xf820_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | src as u32);
    }

    /// `ldrb wt, [xn, xm]` — register-offset byte load, no advance.
    /// Same size-field flip (`11` -> `00`) from `ldr_reg_offset` that
    /// `ldrb_post_increment` applies to `ldr_post_increment`.
    fn ldrb_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg) {
        self.word(0x3860_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | dst as u32);
    }

    /// `strb wt, [xn, xm]` — register-offset byte store, no advance.
    fn strb_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg) {
        self.word(0x3820_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | src as u32);
    }

    /// `ldrb wt, [xn], #1`
    fn ldrb_post_increment(&mut self, dst: Reg, base: Reg) {
        self.word(0x3840_1400 | ((base as u32) << 5) | dst as u32);
    }

    /// `strb wt, [xn], #1`
    fn strb_post_increment(&mut self, src: Reg, base: Reg) {
        self.word(0x3800_1400 | ((base as u32) << 5) | src as u32);
    }

    /// `ldr xt, [xn], #8`
    fn ldr_post_increment(&mut self, dst: Reg, base: Reg) {
        self.word(0xf840_8400 | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn], #8`
    fn str_post_increment(&mut self, src: Reg, base: Reg) {
        self.word(0xf800_8400 | ((base as u32) << 5) | src as u32);
    }

    /// `stp x29, x30, [sp, #-16]!` — function prologue link save.
    fn push_frame_record(&mut self) {
        self.word(0xa9bf_7bfd);
    }

    /// `ldp x29, x30, [sp], #16` — function epilogue link restore.
    fn pop_frame_record(&mut self) {
        self.word(0xa8c1_7bfd);
    }

    /// `ret`
    fn ret(&mut self) {
        self.word(0xd65f_03c0);
    }

    /// The generational heap-field load (completion plan step 2.3): x8 =
    /// field address -> x0 = payload address or null. x28 is the current
    /// mutator's thread record; `load_bad` and `heap_base` are its
    /// `TH_LOAD_BAD` and `TH_HEAP_BASE` offsets. Clobbers x16 (and x17
    /// under `--gc-verify`). A word that tests zero against the mask is
    /// decoded inline; any other calls `slow`, the barrier wrapper around
    /// `field_load` (`production/fields.rs` documents why a hit needs no
    /// slow path):
    ///
    /// ```text
    ///   ldr  x0, [x8]
    ///   dmb  ish
    ///   ldr  x16, [x28, #TH_LOAD_BAD]
    ///   tst  x0, x16
    ///   b.ne slow
    ///   lsr  x0, x0, #16
    ///   cbz  x0, decoded           ; null
    ///   ldr  x16, [x28, #TH_HEAP_BASE]
    ///   add  x0, x0, x16
    /// decoded:
    ///   b    done
    /// slow:
    ///   stp x29, x30, [sp, #-16]! ; bl slow ; ldp x29, x30, [sp], #16
    /// done:
    /// ```
    ///
    /// `check` (`--gc-verify`) is the wrapper around `field_load_check`,
    /// called on every hit with x0 = the word and x1 = the inline result.
    /// Returns the byte range of the hit path, `[start, slow)`.
    fn emit_field_load_fast(
        &mut self,
        load_bad: u32,
        heap_base: u32,
        slow: Label,
        check: Option<Label>,
    ) -> std::ops::Range<usize> {
        let start = self.code.len();
        let miss = self.new_label();
        let decoded = self.new_label();
        let done = self.new_label();
        self.ldr_imm(Reg::X0, Reg::X8, 0);
        // Kept from the call-only barrier: orders the referent's reads
        // after the reference's.
        self.word(0xd503_3bbf); // dmb ish
        self.ldr_imm(Reg::X16, Reg::X28, load_bad);
        self.tst_reg(Reg::X0, Reg::X16);
        self.branch(miss, BranchKind::Conditional(Cond::Ne));
        if check.is_some() {
            self.mov_reg(Reg::X17, Reg::X0);
        }
        // A managed payload offset is at least one page: zero is null.
        self.lsr_imm(Reg::X0, Reg::X0, 16);
        self.branch(decoded, BranchKind::CompareZero(Reg::X0));
        self.ldr_imm(Reg::X16, Reg::X28, heap_base);
        self.add_reg(Reg::X0, Reg::X0, Reg::X16);
        self.bind(decoded);
        if let Some(check) = check {
            self.push(Reg::X1);
            self.mov_reg(Reg::X1, Reg::X0);
            self.mov_reg(Reg::X0, Reg::X17);
            self.push_frame_record();
            self.branch(check, BranchKind::Link);
            self.pop_frame_record();
            self.pop(Reg::X1);
        }
        self.branch(done, BranchKind::Unconditional);
        let hit = start..self.code.len();
        self.bind(miss);
        self.push_frame_record();
        self.branch(slow, BranchKind::Link);
        self.pop_frame_record();
        self.bind(done);
        hit
    }

    /// The generational heap-field store (completion plan step 2.4): x5 =
    /// field address, x4 = payload address or null (the `field_store`
    /// ABI). x28 is the current mutator's thread record; `store_bad` and
    /// `heap_base` are its `TH_STORE_BAD` and `TH_HEAP_BASE` offsets and
    /// `young_pages` the heap pages of Young payloads. Clobbers x16 and
    /// x17; x4 is the stored value on a hit and `field_store`'s result on
    /// a miss. A non-null old word that tests zero against the mask, with
    /// a null or Young value, is stored inline; anything else calls `slow`
    /// (`production/store_fast.rs` documents why a hit needs no slow path):
    ///
    /// ```text
    ///   ldr  x16, [x5]
    ///   ldr  x17, [x28, #TH_STORE_BAD]
    ///   tst  x16, x17
    ///   b.ne miss
    ///   cbz  x16, miss            ; null carries no certification
    ///   mov  x17, x4
    ///   cbz  x17, hit             ; null value
    ///   ldr  x17, [x28, #TH_HEAP_BASE]
    ///   sub  x17, x4, x17
    ///   lsr  x17, x17, #PAGE_SHIFT
    ///   sub  x17, x17, #first
    ///   cmp  x17, #pages
    ///   b.hs miss                 ; not a Young payload
    ///   ldr  x17, [x28, #TH_HEAP_BASE]
    ///   sub  x17, x4, x17
    /// hit:
    ///   cbz  x17, store
    ///   lsl  x17, x17, #16
    ///   lsl  x16, x16, #48
    ///   lsr  x16, x16, #48        ; the old word's (certified) color
    ///   orr  x17, x17, x16
    /// store:
    ///   str  x17, [x5]
    ///   b    done
    /// miss:
    ///   stp x29, x30, [sp, #-16]! ; bl slow ; ldp x29, x30, [sp], #16
    /// done:
    /// ```
    ///
    /// The Young test reads the page metadata after bounding the index.
    /// It also admits the first
    /// `HEADER` bytes of the first Young page, which hold an object
    /// header and are never a payload address (`field_store` would treat
    /// such a word as external; `--gc-verify` checks every hit exactly).
    /// `check` (`--gc-verify`) is the wrapper around `field_store_check`,
    /// called on every hit with x0 = the old word.
    /// Returns the byte range of the hit path, `[start, miss)`.
    #[allow(clippy::too_many_arguments)]
    fn emit_field_store_fast(
        &mut self,
        store_bad: u32,
        heap_base: u32,
        field_color: u32,
        page_metadata: u32,
        heap_pages: u32,
        slow: Label,
        check: Option<Label>,
    ) -> std::ops::Range<usize> {
        let start = self.code.len();
        let miss = self.new_label();
        let hit = self.new_label();
        let store = self.new_label();
        let done = self.new_label();
        let null_old = self.new_label();
        let restore_miss = self.new_label();
        let page_shift = u32::from(crate::gc_abi::HEAP_PAGE_SHIFT);
        let young = |asm: &mut Self, value: Reg, outside: Label| {
            asm.ldr_imm(Reg::X17, Reg::X28, heap_base);
            asm.sub_reg(Reg::X17, value, Reg::X17);
            asm.lsr_imm(Reg::X17, Reg::X17, page_shift);
            asm.sub_reg_imm(Reg::X17, Reg::X17, 1);
            asm.mov_imm64(Reg::X16, u64::from(heap_pages));
            asm.cmp_reg(Reg::X17, Reg::X16);
            asm.branch(outside, BranchKind::Conditional(Cond::Hs));
            asm.ldr_imm(Reg::X16, Reg::X28, page_metadata);
            asm.lsl_imm(Reg::X17, Reg::X17, 3);
            asm.ldr_reg_offset(Reg::X17, Reg::X16, Reg::X17);
            asm.lsl_imm(Reg::X17, Reg::X17, 63);
            asm.branch(outside, BranchKind::CompareNonZero(Reg::X17));
        };
        self.ldr_imm(Reg::X16, Reg::X5, 0);
        self.ldr_imm(Reg::X17, Reg::X28, store_bad);
        self.tst_reg(Reg::X16, Reg::X17);
        self.branch(miss, BranchKind::Conditional(Cond::Ne));
        self.branch(null_old, BranchKind::CompareZero(Reg::X16));
        self.mov_reg(Reg::X17, Reg::X4);
        self.branch(hit, BranchKind::CompareZero(Reg::X17));
        self.push(Reg::X16);
        young(self, Reg::X4, restore_miss);
        self.pop(Reg::X16);
        self.ldr_imm(Reg::X17, Reg::X28, heap_base);
        self.sub_reg(Reg::X17, Reg::X4, Reg::X17);
        self.bind(hit);
        if let Some(check) = check {
            // field_store_check: x0 = the old word, x4 = the value, x5 =
            // the slot.
            self.push(Reg::X16);
            self.push(Reg::X17);
            self.push(Reg::X0);
            self.mov_reg(Reg::X0, Reg::X16);
            self.push_frame_record();
            self.branch(check, BranchKind::Link);
            self.pop_frame_record();
            self.pop(Reg::X0);
            self.pop(Reg::X17);
            self.pop(Reg::X16);
        }
        self.branch(store, BranchKind::CompareZero(Reg::X17));
        self.lsl_imm(Reg::X17, Reg::X17, 16);
        self.lsl_imm(Reg::X16, Reg::X16, 48);
        self.lsr_imm(Reg::X16, Reg::X16, 48);
        self.orr_reg(Reg::X17, Reg::X17, Reg::X16);
        self.bind(store);
        // A plain store, as `field_store` outside marking.
        self.str_imm(Reg::X17, Reg::X5, 0);
        self.branch(done, BranchKind::Unconditional);
        let hit_range = start..self.code.len();
        self.bind(restore_miss);
        self.pop(Reg::X16);
        self.bind(miss);
        self.push_frame_record();
        self.branch(slow, BranchKind::Link);
        self.pop_frame_record();
        self.branch(done, BranchKind::Unconditional);
        // A null slot of a Young holder: a null or Young value is encoded
        // with the record's field color and installed by an exclusive
        // store against null (`production/store_fast.rs`); a lost race
        // takes the slow path. Outside the hit range.
        let cas = self.new_label();
        let lost = self.new_label();
        self.bind(null_old);
        young(self, Reg::X5, miss);
        self.mov_reg(Reg::X17, Reg::X4);
        self.branch(cas, BranchKind::CompareZero(Reg::X17));
        young(self, Reg::X4, miss);
        self.ldr_imm(Reg::X17, Reg::X28, heap_base);
        self.sub_reg(Reg::X17, Reg::X4, Reg::X17);
        self.lsl_imm(Reg::X17, Reg::X17, 16);
        self.ldr_imm(Reg::X16, Reg::X28, field_color);
        self.orr_reg(Reg::X17, Reg::X17, Reg::X16);
        self.bind(cas);
        self.word(0xc85f_fc00 | (5 << 5) | 16); // ldaxr x16, [x5]
        self.branch(lost, BranchKind::CompareNonZero(Reg::X16));
        self.word(0xc800_fc00 | (16 << 16) | (5 << 5) | 17); // stlxr w16, x17, [x5]
        self.branch(cas, BranchKind::CompareNonZero(Reg::X16));
        self.branch(done, BranchKind::Unconditional);
        self.bind(lost);
        self.word(0xd503_3f5f); // clrex
        self.branch(miss, BranchKind::Unconditional);
        self.bind(done);
        hit_range
    }
}

/// Address of a datum the portable GC codegen references through
/// `mov_data_addr`: a byte in read-only `__TEXT,__const` (constants,
/// diagnostic strings) or a cell in writable `__DATA,__bss` (the
/// collector's mutable globals). The AArch64 `PortableAsm::DataLabel`.
#[derive(Clone, Copy)]
#[allow(dead_code)]
enum PortDataAddr {
    Rodata(usize),
    Bss(DataLabel),
    Mutator(u32),
}

/// Scratch register for immediate materialization and large-displacement
/// forms. It sits outside the `V0..V11` mapping, so the portable
/// collector never holds a live value in it.
const PORT_SCRATCH: Reg = Reg::X10;

/// Map a portable register to its AArch64 home. `V4`/`V5` (the x86 rsp/
/// rbp roles) are the stack and frame pointers; the frame-shaped methods
/// handle them inline and never route them through here.
fn port_reg(r: portable_asm::Reg) -> Reg {
    use portable_asm::Reg as P;
    match r {
        P::V0 => Reg::X0,
        P::V1 => Reg::X1,
        P::V2 => Reg::X2,
        P::V3 => Reg::X3,
        P::V6 => Reg::X4,
        P::V7 => Reg::X5,
        P::V8 => Reg::X6,
        P::V9 => Reg::X7,
        P::V10 => Reg::X8,
        P::V11 => Reg::X9,
        P::OwnerContext => Reg::X19,
        P::ColorStrip => Reg::X24,
        P::GoodColor => Reg::X25,
        P::BadMask => Reg::X26,
        P::V4 | P::V5 => {
            unreachable!("V4/V5 (sp/fp) are handled by the frame-shaped methods")
        }
    }
}

fn port_cond(c: portable_asm::Condition) -> Cond {
    use portable_asm::Condition as P;
    match c {
        P::Equal => Cond::Eq,
        P::NotEqual => Cond::Ne,
        P::Below => Cond::Cc,
        P::Above => Cond::Hi,
        P::AboveOrEqual => Cond::Hs,
        P::Less => Cond::Lt,
        P::LessEqual => Cond::Le,
        P::Greater => Cond::Gt,
        P::GreaterEqual => Cond::Ge,
        P::NoOverflow | P::Parity => {
            unreachable!("condition not emitted by any GC runtime routine")
        }
    }
}

/// AArch64 realization of the portable ZGC emitter. Every method lowers
/// one x86-flavored `PortableAsm` operation to AArch64, so the ~24
/// architecture-independent `portable_asm::emit_gc_*` routines emit into
/// this `Assembler` unchanged. Two conventions differ from x86 and are
/// absorbed here: the frame (x86 `push rbp` leaves the return address on
/// the stack, but AArch64 `bl` leaves it in x30, so the prologue saves a
/// full frame record x29/x30), and rbp-relative slots (x29 sits at the
/// frame top, so a slot is `[x29, #-offset]`).
impl portable_asm::PortableAsm for Assembler {
    type TextLabel = Label;
    type DataLabel = PortDataAddr;

    fn create_text_label(&mut self) -> Label {
        self.new_label()
    }
    fn bind_text_label(&mut self, label: Label) {
        self.bind(label);
    }
    fn jmp_label(&mut self, label: Label) {
        self.branch(label, BranchKind::Unconditional);
    }
    fn jcc_label(&mut self, cond: portable_asm::Condition, label: Label) {
        use portable_asm::Condition as P;
        let cond = if self.bt_pending {
            self.bt_pending = false;
            // The bit test lowered to `tst reg, #(1<<bit)`, setting
            // Z = (bit == 0). x86 `Below` (bit set) becomes `Ne`;
            // `AboveOrEqual` (bit clear) becomes `Eq`.
            match cond {
                P::Below => Cond::Ne,
                P::AboveOrEqual => Cond::Eq,
                other => port_cond(other),
            }
        } else {
            port_cond(cond)
        };
        self.branch(label, BranchKind::Conditional(cond));
    }
    /// A call that cannot destroy the caller's return address.
    ///
    /// The portable routines were written against x86-64, where `call`
    /// pushes the return address onto the stack, so a nested call is
    /// invisible to the caller's own return. AArch64's `bl` instead
    /// overwrites x30, so a routine that calls another without having saved
    /// the link register can never return -- `gc_load_barrier_slow` (which
    /// calls `mark_visit` and `evacuate`) is exactly that shape, and it
    /// jumped to a clobbered x30 the first time a mark cycle made the
    /// barrier take its slow path.
    ///
    /// Bracketing every portable call with a frame-record save/restore
    /// gives back the x86 property globally, instead of auditing each
    /// routine's frame discipline: two extra instructions per call, and
    /// x29 is restored too, so a callee that repoints the frame pointer
    /// cannot leak it either.
    fn call_label(&mut self, label: Label) {
        self.push_frame_record(); // stp x29, x30, [sp, #-16]!
        self.branch(label, BranchKind::Link);
        self.pop_frame_record(); // ldp x29, x30, [sp], #16
    }
    fn call_native_unary(&mut self, target: portable_asm::Reg) {
        self.mov_reg(Reg::X16, port_reg(target));
        self.mov_reg(Reg::X0, Reg::X5);
        self.push_frame_record();
        self.word(0xd63f_0000 | (16 << 5)); // blr x16
        self.pop_frame_record();
    }
    fn call_native_binary(&mut self, target: portable_asm::Reg) {
        self.mov_reg(Reg::X16, port_reg(target));
        self.mov_reg(Reg::X0, Reg::X5);
        self.mov_reg(Reg::X1, Reg::X4);
        self.push_frame_record();
        self.word(0xd63f_0000 | (16 << 5)); // blr x16
        self.pop_frame_record();
    }
    fn native_entry_begin(&mut self, locals: u32) {
        assert!(locals.is_multiple_of(16) && locals <= 4080);
        self.push_frame_record();
        self.sub_sp_imm(208); // x19..x28 (80) and q8..q15 (128)
        for pair in 0..5_u32 {
            self.word(
                0xa900_0000
                    | ((pair * 2) << 15)
                    | ((20 + pair * 2) << 10)
                    | (31 << 5)
                    | (19 + pair * 2),
            );
        }
        for pair in 0..4_u32 {
            self.word(
                0xad00_0000
                    | ((5 + pair * 2) << 15)
                    | ((9 + pair * 2) << 10)
                    | (31 << 5)
                    | (8 + pair * 2),
            );
        }
        self.word(0x9100_03fd); // mov x29, sp: portable local anchor
        self.sub_sp_imm(locals);
        self.mov_reg(Reg::X5, Reg::X0);
    }
    fn native_entry_end(&mut self) {
        self.word(0x9100_03bf); // mov sp, x29
        for pair in 0..4_u32 {
            self.word(
                0xad40_0000
                    | ((5 + pair * 2) << 15)
                    | ((9 + pair * 2) << 10)
                    | (31 << 5)
                    | (8 + pair * 2),
            );
        }
        for pair in 0..5_u32 {
            self.word(
                0xa940_0000
                    | ((pair * 2) << 15)
                    | ((20 + pair * 2) << 10)
                    | (31 << 5)
                    | (19 + pair * 2),
            );
        }
        self.add_sp_imm(208);
        self.pop_frame_record();
    }
    fn mov_text_addr(&mut self, dst: portable_asm::Reg, label: Label) {
        self.branch(label, BranchKind::Address(port_reg(dst)));
    }
    fn ret(&mut self) {
        Assembler::ret(self);
    }
    fn leave(&mut self) {
        self.word(0x9100_03bf); // mov sp, x29 (add sp, x29, #0)
        self.pop_frame_record(); // ldp x29, x30, [sp], #16
    }

    fn push_reg(&mut self, r: portable_asm::Reg) {
        match r {
            portable_asm::Reg::V5 => self.push_frame_record(), // save fp+lr
            other => self.push(port_reg(other)),
        }
    }
    fn pop_reg(&mut self, r: portable_asm::Reg) {
        match r {
            portable_asm::Reg::V5 => self.pop_frame_record(),
            other => self.pop(port_reg(other)),
        }
    }
    fn mov_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        use portable_asm::Reg as P;
        match (dst, src) {
            (P::V5, P::V4) => self.mov_fp_sp(), // mov x29, sp
            (_, P::V5) => self.mov_reg(port_reg(dst), Reg::X29), // local control-record address
            _ => self.mov_reg(port_reg(dst), port_reg(src)),
        }
    }
    fn mov_imm64(&mut self, dst: portable_asm::Reg, imm: u64) {
        Assembler::mov_imm64(self, port_reg(dst), imm);
    }
    fn mov_data_addr(&mut self, dst: portable_asm::Reg, label: PortDataAddr) {
        let reg = port_reg(dst);
        match label {
            PortDataAddr::Rodata(off) => self.load_rodata_address(reg, off),
            PortDataAddr::Bss(dl) => self.load_data_address(reg, dl),
            PortDataAddr::Mutator(off) => self.add_reg_imm(reg, Reg::X28, off),
        }
    }

    fn load_ptr_disp32(&mut self, dst: portable_asm::Reg, base: portable_asm::Reg, disp: i32) {
        let (d, b) = (port_reg(dst), port_reg(base));
        if disp >= 0 && disp % 8 == 0 && disp / 8 < 4096 {
            self.ldr_imm(d, b, disp as u32);
        } else if (-256..=255).contains(&disp) {
            self.ldur(d, b, disp);
        } else {
            Assembler::mov_imm64(self, PORT_SCRATCH, disp as i64 as u64);
            self.ldr_reg_offset(d, b, PORT_SCRATCH);
        }
    }
    fn store_ptr_disp32(&mut self, base: portable_asm::Reg, disp: i32, src: portable_asm::Reg) {
        let (s, b) = (port_reg(src), port_reg(base));
        if disp >= 0 && disp % 8 == 0 && disp / 8 < 4096 {
            self.str_imm(s, b, disp as u32);
        } else if (-256..=255).contains(&disp) {
            self.stur(s, b, disp);
        } else {
            Assembler::mov_imm64(self, PORT_SCRATCH, disp as i64 as u64);
            self.str_reg_offset(s, b, PORT_SCRATCH);
        }
    }
    fn store_byte(&mut self, base: portable_asm::Reg, disp: i32, src: portable_asm::Reg) {
        assert!((0..4096).contains(&disp));
        let (s, b) = (port_reg(src) as u32, port_reg(base) as u32);
        self.word(0x3900_0000 | ((disp as u32) << 10) | (b << 5) | s); // STRB
    }
    fn atomic_load_acquire(&mut self, dst: portable_asm::Reg, address: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[dst, address]);
        self.word(0xc8df_fc00 | ((port_reg(address) as u32) << 5) | port_reg(dst) as u32); // ldar
    }
    fn atomic_store_release(&mut self, address: portable_asm::Reg, value: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[address, value]);
        self.word(0xc89f_fc00 | ((port_reg(address) as u32) << 5) | port_reg(value) as u32); // stlr
    }
    fn atomic_compare_exchange(&mut self, address: portable_asm::Reg, desired: portable_asm::Reg) {
        use portable_asm::Reg as P;
        portable_asm::check_atomic_registers(&[address, desired]);
        assert!(address != P::V0 && desired != P::V0);
        let (base, value) = (port_reg(address), port_reg(desired));
        let retry = self.new_label();
        let mismatch = self.new_label();
        let done = self.new_label();
        self.mov_reg(Reg::X12, Reg::X0); // preserve expected across exclusive retries
        self.bind(retry);
        self.word(0xc85f_fc00 | ((base as u32) << 5)); // ldaxr x0, [base]
        self.cmp_reg(Reg::X0, Reg::X12);
        self.branch(mismatch, BranchKind::Conditional(Cond::Ne));
        self.word(0xc800_fc00 | (11 << 16) | ((base as u32) << 5) | value as u32); // stlxr w11
        self.branch(retry, BranchKind::CompareNonZero(Reg::X11));
        self.branch(done, BranchKind::Unconditional);
        self.bind(mismatch);
        self.word(0xd503_3f5f); // clrex: abandon the monitor on comparison failure
        self.bind(done);
        self.bt_pending = false;
    }
    fn atomic_fence(&mut self) {
        self.word(0xd503_3bbf); // dmb ish
    }
    fn atomic_load_acquire_u32(&mut self, dst: portable_asm::Reg, address: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[dst, address]);
        self.word(0x88df_fc00 | ((port_reg(address) as u32) << 5) | port_reg(dst) as u32);
    }
    fn atomic_store_release_u32(&mut self, address: portable_asm::Reg, value: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[address, value]);
        self.word(0x889f_fc00 | ((port_reg(address) as u32) << 5) | port_reg(value) as u32);
    }
    fn atomic_compare_exchange_u32(
        &mut self,
        address: portable_asm::Reg,
        desired: portable_asm::Reg,
    ) {
        use portable_asm::Reg as P;
        portable_asm::check_atomic_registers(&[address, desired]);
        assert!(address != P::V0 && desired != P::V0);
        let (base, value) = (port_reg(address), port_reg(desired));
        let retry = self.new_label();
        let mismatch = self.new_label();
        let done = self.new_label();
        self.word(0x2a00_03ec); // mov w12, w0: discard expected's high half
        self.bind(retry);
        self.word(0x885f_fc00 | ((base as u32) << 5)); // ldaxr w0, [base]
        self.word(0x6b0c_001f); // cmp w0, w12
        self.branch(mismatch, BranchKind::Conditional(Cond::Ne));
        self.word(0x8800_fc00 | (11 << 16) | ((base as u32) << 5) | value as u32);
        self.branch(retry, BranchKind::CompareNonZero(Reg::X11));
        self.branch(done, BranchKind::Unconditional);
        self.bind(mismatch);
        self.word(0xd503_3f5f); // clrex
        self.bind(done);
        self.bt_pending = false;
    }
    fn load_rbp_slot(&mut self, dst: portable_asm::Reg, offset: i32) {
        // x86 `[rbp - offset]`; x29 sits at the frame top, so `[x29, -off]`.
        self.ldur(port_reg(dst), Reg::X29, -offset);
    }
    fn store_rbp_slot(&mut self, offset: i32, src: portable_asm::Reg) {
        self.stur(port_reg(src), Reg::X29, -offset);
    }

    fn add_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        let (d, s) = (port_reg(dst), port_reg(src));
        self.add_reg(d, d, s);
    }
    fn sub_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        let (d, s) = (port_reg(dst), port_reg(src));
        self.sub_reg(d, d, s);
    }
    fn and_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        let (d, s) = (port_reg(dst), port_reg(src));
        self.and_reg(d, d, s);
    }
    fn or_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        let (d, s) = (port_reg(dst), port_reg(src));
        self.orr_reg(d, d, s);
    }
    fn xor_reg_reg(&mut self, dst: portable_asm::Reg, src: portable_asm::Reg) {
        let (d, s) = (port_reg(dst), port_reg(src));
        self.eor_reg(d, d, s);
    }
    fn cmp_reg_reg(&mut self, a: portable_asm::Reg, b: portable_asm::Reg) {
        self.cmp_reg(port_reg(a), port_reg(b));
    }
    fn test_reg_reg(&mut self, a: portable_asm::Reg, b: portable_asm::Reg) {
        self.tst_reg(port_reg(a), port_reg(b));
    }

    fn add_reg_imm32(&mut self, dst: portable_asm::Reg, imm: i32) {
        if dst == portable_asm::Reg::V4 {
            debug_assert!((0..4096).contains(&imm));
            self.add_sp_imm(imm as u32);
        } else {
            let d = port_reg(dst);
            if (0..4096).contains(&imm) {
                self.add_reg_imm(d, d, imm as u32);
            } else if (-4095..0).contains(&imm) {
                self.sub_reg_imm(d, d, (-imm) as u32);
            } else {
                Assembler::mov_imm64(self, PORT_SCRATCH, imm as i64 as u64);
                self.add_reg(d, d, PORT_SCRATCH);
            }
        }
    }
    fn sub_reg_imm8(&mut self, r: portable_asm::Reg, imm: i8) {
        if r == portable_asm::Reg::V4 {
            self.sub_sp_imm(imm as u32);
        } else {
            let d = port_reg(r);
            self.sub_reg_imm(d, d, imm as u32);
        }
    }
    fn sub_reg_imm32(&mut self, r: portable_asm::Reg, imm: i32) {
        let d = port_reg(r);
        if (0..4096).contains(&imm) {
            self.sub_reg_imm(d, d, imm as u32);
        } else {
            Assembler::mov_imm64(self, PORT_SCRATCH, imm as i64 as u64);
            self.sub_reg(d, d, PORT_SCRATCH);
        }
    }
    fn and_reg_imm32(&mut self, r: portable_asm::Reg, imm: i32) {
        // Materialize the mask and AND register-register, sidestepping the
        // AArch64 logical-immediate (N:immr:imms) encoder.
        let d = port_reg(r);
        Assembler::mov_imm64(self, PORT_SCRATCH, imm as i64 as u64);
        self.and_reg(d, d, PORT_SCRATCH);
    }
    fn cmp_reg_imm8(&mut self, r: portable_asm::Reg, imm: i8) {
        let d = port_reg(r);
        if imm >= 0 {
            self.cmp_imm(d, imm as u32);
        } else {
            Assembler::mov_imm64(self, PORT_SCRATCH, imm as i64 as u64);
            self.cmp_reg(d, PORT_SCRATCH);
        }
    }
    fn cmp_reg_imm32(&mut self, r: portable_asm::Reg, imm: i32) {
        let d = port_reg(r);
        if (0..4096).contains(&imm) {
            self.cmp_imm(d, imm as u32);
        } else {
            Assembler::mov_imm64(self, PORT_SCRATCH, imm as i64 as u64);
            self.cmp_reg(d, PORT_SCRATCH);
        }
    }
    fn shl_reg_imm8(&mut self, r: portable_asm::Reg, imm: u8) {
        let d = port_reg(r);
        self.lsl_imm(d, d, u32::from(imm));
    }
    fn shr_reg_imm8(&mut self, r: portable_asm::Reg, imm: u8) {
        let d = port_reg(r);
        self.lsr_imm(d, d, u32::from(imm));
    }
    fn shl_reg_count(&mut self, r: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[r]);
        let d = port_reg(r) as u32;
        self.word(0x9ac0_2000 | ((Reg::X1 as u32) << 16) | (d << 5) | d); // LSLV
    }
    fn mul_unsigned_wide(&mut self, rhs: portable_asm::Reg) {
        use portable_asm::Reg as P;
        portable_asm::check_atomic_registers(&[rhs]);
        assert!(![P::V0, P::V2].contains(&rhs));
        let rhs = port_reg(rhs);
        self.word(0x9bc0_7c00 | ((rhs as u32) << 16) | Reg::X2 as u32); // UMULH x2,x0,rhs
        self.mul_reg(Reg::X0, Reg::X0, rhs);
    }
    fn shr_reg_count(&mut self, r: portable_asm::Reg) {
        portable_asm::check_atomic_registers(&[r]);
        let d = port_reg(r) as u32;
        self.word(0x9ac0_2400 | ((Reg::X1 as u32) << 16) | (d << 5) | d); // LSRV
    }
    fn div_unsigned(&mut self, rhs: portable_asm::Reg) {
        use portable_asm::Reg as P;
        portable_asm::check_atomic_registers(&[rhs]);
        assert!(![P::V0, P::V2].contains(&rhs));
        let rhs = port_reg(rhs);
        self.mov_reg(Reg::X2, Reg::X0);
        self.word(0x9ac0_0800 | ((rhs as u32) << 16)); // UDIV x0,x0,rhs
        self.msub_reg(Reg::X2, Reg::X0, rhs, Reg::X2);
    }
    fn bt_reg_imm8(&mut self, r: portable_asm::Reg, bit: u8) {
        // Flag-setting `tst reg, #(1<<bit)` via a materialized mask;
        // `jcc_label` remaps the following branch (see `bt_pending`).
        Assembler::mov_imm64(self, PORT_SCRATCH, 1u64 << bit);
        self.tst_reg(port_reg(r), PORT_SCRATCH);
        self.bt_pending = true;
    }
    fn rep_movsb(&mut self) {
        // Copy V1 (rcx=x1) bytes from [V6 (rsi=x4)] to [V7 (rdi=x5)].
        let (count, src, dst) = (Reg::X1, Reg::X4, Reg::X5);
        let copy_loop = self.new_label();
        let done = self.new_label();
        self.bind(copy_loop);
        self.branch(done, BranchKind::CompareZero(count));
        self.ldrb_post_increment(PORT_SCRATCH, src);
        self.strb_post_increment(PORT_SCRATCH, dst);
        self.sub_reg_imm(count, count, 1);
        self.branch(copy_loop, BranchKind::Unconditional);
        self.bind(done);
    }

    fn plat_write_data(&mut self, fd: u64, data: PortDataAddr, len: usize) {
        Assembler::mov_imm64(self, Reg::X0, fd);
        match data {
            PortDataAddr::Rodata(off) => self.load_rodata_address(Reg::X1, off),
            PortDataAddr::Bss(dl) => self.load_data_address(Reg::X1, dl),
            PortDataAddr::Mutator(off) => self.add_reg_imm(Reg::X1, Reg::X28, off),
        }
        Assembler::mov_imm64(self, Reg::X2, len as u64);
        Assembler::mov_imm64(self, Reg::X16, u64::from(SYS_WRITE));
        self.svc_0x80();
    }
    fn plat_exit(&mut self, code: u64) {
        Assembler::mov_imm64(self, Reg::X0, code);
        Assembler::mov_imm64(self, Reg::X16, u64::from(SYS_EXIT));
        self.svc_0x80();
    }
    fn plat_read_monotonic_ns(&mut self) {
        self.emit_gc_monotonic_ns();
    }
    fn read_cycle_counter(&mut self) {
        self.word(0xd53b_e040); // mrs x0, cntvct_el0
    }
    fn cycle_counter_rate(&mut self) {
        self.word(0xd53b_e000); // mrs x0, cntfrq_el0
    }
}

fn unsupported(span: Span, feature: &str) -> Diagnostic {
    Diagnostic::compile(
        span,
        format!("{feature} is not supported by the aarch64-apple-darwin backend yet"),
    )
}

/// Element types a list can carry in the current subset.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ListElem {
    /// A `Double`, carried as its raw bits like every other Double here.
    /// Printing one is still unsupported (that needs the shortest-round-trip
    /// formatter the x86-64 backend has), but folding and comparing work.
    Double,
    Int,
    Bool,
    Str,
    /// An element that is one of this backend's own enums, which is a pointer
    /// like a string is -- `JArr(items: List<Json>)` is a list of them.
    Enum(u32),
    /// An element that is a record, which is a pointer too. A list of them is
    /// what `toPairs()` hands back.
    Record(u32),
    /// An element that is a *lowered* enum -- one the shared pass erased into
    /// `__gc_record` calls -- carrying its entry in the lowered-enum table so
    /// a list of them can be printed. A pointer, like the two above.
    LoweredEnum(u32),
    /// An element that is a map: a cons chain of two-slot entries, which is
    /// the same pointer a set or a list element already is. A list of them is
    /// what grouping produces.
    Map(ScalarElem, ScalarElem),
    /// An element that is itself a list: `depth` levels of list over `base`.
    /// `List<List<Int>>`'s element is `Nested { depth: 1, base: Int }` and
    /// `List<List<List<Int>>>`'s is `depth: 2`.
    ///
    /// Encoding the nesting as a depth rather than a boxed inner element keeps
    /// `ListElem` `Copy` -- which everything from the specialisation keys to
    /// the codegen relies on -- while still describing any depth.
    Nested {
        depth: u8,
        base: ScalarElem,
    },
}

/// The scalar element types, i.e. `ListElem` minus the nested case. Only used
/// as `Nested`'s base so the nesting can be a plain depth.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ScalarElem {
    Double,
    Int,
    Bool,
    Str,
}

impl ScalarElem {
    fn as_elem(self) -> ListElem {
        match self {
            ScalarElem::Double => ListElem::Double,
            ScalarElem::Int => ListElem::Int,
            ScalarElem::Bool => ListElem::Bool,
            ScalarElem::Str => ListElem::Str,
        }
    }
}

impl ListElem {
    fn as_scalar(self) -> Option<ScalarElem> {
        match self {
            ListElem::Double => Some(ScalarElem::Double),
            ListElem::Int => Some(ScalarElem::Int),
            ListElem::Bool => Some(ScalarElem::Bool),
            ListElem::Str => Some(ScalarElem::Str),
            ListElem::Enum(_)
            | ListElem::Record(_)
            | ListElem::LoweredEnum(_)
            | ListElem::Map(..)
            | ListElem::Nested { .. } => None,
        }
    }

    /// For a nested element, the element type of the list it *is*.
    fn nested_inner(self) -> Option<ListElem> {
        match self {
            ListElem::Nested { depth: 1, base } => Some(base.as_elem()),
            ListElem::Nested { depth, base } => Some(ListElem::Nested {
                depth: depth - 1,
                base,
            }),
            _ => None,
        }
    }
}

/// The value types the current subset can hold in a register / local.
/// `Str` is a pointer to a `[len: u64][bytes]` object in rodata or on
/// the bump heap; `List` is a pointer to a `[value: u64][next: ptr]`
/// cons cell (nil is the null pointer).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ValueType {
    Int,
    /// An IEEE 754 double held as raw bits in a GP register / frame
    /// slot, exactly like an Int; arithmetic and comparison bounce
    /// through the FP registers, everything else (storage, calls,
    /// locals) treats it as an opaque qword.
    Double,
    Bool,
    Str,
    List(ListElem),
    /// The type of `[]` before any element pins it down; assignable
    /// to every list type (it is the null pointer).
    EmptyList,
    /// An insertion-ordered, de-duplicated set, stored as the same
    /// cons-cell list as `List` (membership and dedup are linear
    /// scans).
    Set(ListElem),
    /// An insertion-ordered map, stored as a cons-cell chain of two-slot
    /// entries `[key][value]` -- the same shape as a cons cell, so the
    /// collector traces an entry with no new case. Lookup is a linear scan,
    /// like `Set`'s membership.
    Map(ListElem, ListElem),
    /// The type of `%[]` before any entry pins it down.
    EmptyMap,
    /// The type of `%()` before any element pins it down.
    EmptySet,
    /// A record value: index into the emitter's record table (nominal
    /// declarations and interned structural shapes).
    Record(u32),
    /// An untyped heap pointer: the box cells the enum desugaring builds
    /// around scalars, and any lowered enum value whose enum could not be
    /// named at the point it was built.
    Ptr,
    /// A *lowered* monomorphic enum value: an index into
    /// `lowered_enum_table`. The shared lowering erased the declaration and
    /// left `__gc_record` calls, so the value is a pointer -- this says which
    /// enum's pointer it is, which is what printing one needs.
    LoweredEnum(u32),
    Unit,
    /// A generic enum's value: an index into the emitter's shape table, which
    /// records what each variant carries. The shared lowering only erases
    /// *monomorphic* enums, so a generic one arrives here as constructor calls
    /// and `match` expressions, and what a variant's payload is has to be
    /// tracked per value -- `Some(42)` and `Some("x")` are the same enum and
    /// not the same shape.
    Enum(u32),
    /// `null` itself, before anything pins down what it stands in for. It is
    /// the null pointer, so it goes into any reference slot; joined with a
    /// value in an `if` it becomes a `Nullable`.
    Null,
    /// `null` *or* a value: a `find` written over `null` returns the element it
    /// found or nothing, and one machine word has to carry both. Null is 0 and
    /// the value is boxed exactly the way a list element is, so a null test
    /// tells them apart -- which is also why the collector can trace this
    /// like any other reference.
    Nullable(ListElem),
    /// The "type" of diverging expressions (`__match_fail()`): merges
    /// with anything in an if join.
    Never,
}

/// Merge the types of two branches of an `if` expression: a diverging
/// branch adopts the other branch's type, and an empty-list branch
/// adopts the other branch's list type.
fn merge_branch_types(then_ty: ValueType, else_ty: ValueType) -> Option<ValueType> {
    match (then_ty, else_ty) {
        (ValueType::Never, other) | (other, ValueType::Never) => Some(other),
        // `null` joined with a value. The value's branch boxes it on the way
        // out (see the `if` codegen), so the join is one word either way.
        (ValueType::Null, other) | (other, ValueType::Null) if nullable_elem(other).is_some() => {
            nullable_elem(other).map(ValueType::Nullable)
        }
        (ValueType::Nullable(elem), other) | (other, ValueType::Nullable(elem))
            if nullable_elem(other) == Some(elem) =>
        {
            Some(ValueType::Nullable(elem))
        }
        (ValueType::EmptyList, other @ ValueType::List(_))
        | (other @ ValueType::List(_), ValueType::EmptyList) => Some(other),
        (ValueType::EmptySet, other @ ValueType::Set(_))
        | (other @ ValueType::Set(_), ValueType::EmptySet) => Some(other),
        (ValueType::EmptyMap, other @ ValueType::Map(..))
        | (other @ ValueType::Map(..), ValueType::EmptyMap) => Some(other),
        // Two lowered enums of different enums, or one against a bare
        // pointer, join as the pointer they both are: the join carries no
        // single variant table, so it can no longer be printed, which is
        // exactly what was true before any of them carried one.
        (ValueType::LoweredEnum(left), ValueType::LoweredEnum(right)) if left != right => {
            Some(ValueType::Ptr)
        }
        (ValueType::LoweredEnum(_), ValueType::Ptr)
        | (ValueType::Ptr, ValueType::LoweredEnum(_)) => Some(ValueType::Ptr),
        (left, right) if left == right => Some(left),
        _ => None,
    }
}

/// Whether a value of type `actual` can flow into a slot of type
/// `expected` (locals, arguments, returns): exact match, or the
/// polymorphic empty list into any list slot.
fn assignable(actual: ValueType, expected: ValueType) -> bool {
    actual == expected
        // A lowered enum *is* a heap pointer -- naming which enum it is only
        // adds what printing needs, and must not narrow where the value can
        // go. Both directions, because the lowering's own helpers are typed
        // in terms of the bare pointer.
        || matches!(
            (actual, expected),
            (ValueType::LoweredEnum(_), ValueType::Ptr) | (ValueType::Ptr, ValueType::LoweredEnum(_))
        )
        // `null` into any reference slot, including one that may hold nothing.
        || (actual == ValueType::Null && is_heap_pointer(expected))
        // A value that is *sometimes* null fits a slot of what it otherwise
        // is, for the same reason `null` itself does: `std.cli`'s `option`
        // answers a String or nothing, and its annotation says String.
        || matches!(actual, ValueType::Nullable(elem) if elem_value_type(elem) == expected)
        || (actual == ValueType::EmptyList
            && matches!(expected, ValueType::List(_) | ValueType::EmptyList))
        || (actual == ValueType::EmptySet
            && matches!(expected, ValueType::Set(_) | ValueType::EmptySet))
        || (actual == ValueType::EmptyMap
            && matches!(expected, ValueType::Map(..) | ValueType::EmptyMap))
}

/// What a lowered monomorphic enum looks like, carried over from the shared
/// `desugar_enums` pass so this backend can render one.
///
/// The lowering erases the declaration and leaves `__gc_record` calls behind,
/// which is why a value of such an enum arrives here as a bare pointer. The
/// pass does wrap every construction in `__enum_shape_named(value, "Variant")`
/// for the x86-64 display path; this backend reads the same marker, which is
/// what lets it name the enum a pointer belongs to and print it.
#[derive(Default)]
pub(crate) struct LoweredEnumTable {
    /// One entry per lowered enum: its name and its variants in tag order.
    enums: Vec<LoweredEnumInfo>,
    /// Variant name -> the enum it belongs to.
    owner: HashMap<String, usize>,
}

pub(crate) struct LoweredEnumInfo {
    /// The enum's own name, so an annotation naming it resolves here.
    name: String,
    variants: Vec<LoweredVariant>,
}

#[derive(Clone)]
pub(crate) struct LoweredVariant {
    name: String,
    /// One entry per payload, in declaration order: how to render it.
    fields: Vec<LoweredFieldRepr>,
}

/// How to render one payload of a lowered enum. Deliberately narrower than
/// the shared `EnumFieldRepr`: everything this backend needs to know is which
/// of the four printable shapes the eight bytes are.
#[derive(Clone, PartialEq, Eq)]
pub(crate) enum LoweredFieldRepr {
    Int,
    Bool,
    Str,
    /// Another lowered enum, named by the annotation it was declared with so
    /// the renderer can descend into it. The name is resolved to a table
    /// index lazily, because a payload can name an enum whose own entry is
    /// still being built.
    Enum(String),
    /// An IEEE double, boxed like any other scalar.
    Double,
}

impl LoweredFieldRepr {
    fn from_repr(repr: crate::EnumFieldRepr, annotation: String) -> Self {
        match repr {
            crate::EnumFieldRepr::Scalar => Self::Int,
            crate::EnumFieldRepr::BoolField => Self::Bool,
            crate::EnumFieldRepr::StringField => Self::Str,
            crate::EnumFieldRepr::EnumField => Self::Enum(annotation),
            crate::EnumFieldRepr::DoubleField => Self::Double,
            crate::EnumFieldRepr::HeapField(_) | crate::EnumFieldRepr::DeclaredField(_) => {
                unreachable!("the enum lowering makes these for the x86-64 backend only")
            }
        }
    }
}

impl LoweredEnumTable {
    /// Build from the shared lowering's own tables: `variants` gives every
    /// variant its tag index and its payload reprs, and `variant_owner` says
    /// which enum each belongs to. Those two are complete and authoritative,
    /// so the table is exactly what the lowering erased.
    pub(crate) fn from_shapes(
        variants: &HashMap<String, crate::EnumVariantInfo>,
        field_annotations: &HashMap<String, Vec<String>>,
        variant_owner: &HashMap<String, String>,
    ) -> Self {
        let mut table = Self::default();
        let mut by_name: HashMap<String, usize> = HashMap::new();
        // Sorted so the table is built the same way on every run; the tag
        // index below is what actually orders the variants.
        let mut names: Vec<&String> = variants.keys().collect();
        names.sort();
        for variant in names {
            let Some(owner) = variant_owner.get(variant) else {
                continue;
            };
            let info = &variants[variant];
            let index = *by_name.entry(owner.clone()).or_insert_with(|| {
                table.enums.push(LoweredEnumInfo {
                    name: owner.clone(),
                    variants: Vec::new(),
                });
                table.enums.len() - 1
            });
            let entry = &mut table.enums[index];
            let tag = info.index as usize;
            if entry.variants.len() <= tag {
                entry.variants.resize(
                    tag + 1,
                    LoweredVariant {
                        name: String::new(),
                        fields: Vec::new(),
                    },
                );
            }
            let annotations = field_annotations.get(variant);
            entry.variants[tag] = LoweredVariant {
                name: variant.clone(),
                fields: info
                    .fields
                    .iter()
                    .enumerate()
                    .map(|(position, repr)| {
                        let annotation = annotations
                            .and_then(|texts| texts.get(position))
                            .cloned()
                            .unwrap_or_default();
                        LoweredFieldRepr::from_repr(*repr, annotation)
                    })
                    .collect(),
            };
            table.owner.insert(variant.clone(), index);
        }
        // An enum with a gap in its tags never existed -- the lowering numbers
        // variants consecutively -- but a defensive drop keeps a nameless
        // entry from being printed as one.
        table
            .enums
            .retain(|info| info.variants.iter().all(|variant| !variant.name.is_empty()));
        table.owner.clear();
        for (index, info) in table.enums.iter().enumerate() {
            for variant in &info.variants {
                table.owner.insert(variant.name.clone(), index);
            }
        }
        table
    }

    fn info(&self, index: u32) -> &LoweredEnumInfo {
        &self.enums[index as usize]
    }

    fn owner_of(&self, variant: &str) -> Option<u32> {
        self.owner.get(variant).map(|index| *index as u32)
    }

    fn index_by_name(&self, name: &str) -> Option<u32> {
        self.enums
            .iter()
            .position(|info| info.name == name)
            .map(|index| index as u32)
    }
}

/// One nominal record declaration or interned structural shape:
/// values are heap objects with one qword per field in declaration
/// order. A structural shape has an empty name.
struct RecordInfo {
    name: String,
    fields: Vec<(String, ValueType)>,
    /// Fields whose type is a function, as (name, position among *all* the
    /// declared fields). A function has no runtime representation here, so such
    /// a field is not part of the object -- it is resolved at compile time from
    /// the binding that constructed it, exactly like a dictionary's.
    lambda_fields: Vec<(String, usize)>,
    /// False when the declaration could not be typed (generics,
    /// function-typed fields): the entry stays so `Record` indices
    /// remain stable, but every lookup skips it.
    usable: bool,
}

/// The value type of one list element of element type `elem`.
/// A scalar value held directly in a GP register (not a heap pointer).
/// The GC's uniform pointer representation requires these to be boxed
/// into a single-slot RAW_BYTES object when stored in a POINTER_RECORD
/// slot (a record field or a cons-cell value), and unboxed on read.
fn is_boxed_scalar(ty: ValueType) -> bool {
    matches!(ty, ValueType::Int | ValueType::Double | ValueType::Bool)
}

/// Does a value of this type occupy its slot as a heap reference the
/// collector must trace? `EmptyList`/`EmptySet` are the nil pointer (0),
/// which the root scan and the barriers both pass through untouched, so
/// rooting them is harmless and keeps the classification purely by type.
/// Whether the enum lowering's `__gc_read`/`__gc_write` primitives accept a
/// value of this type: a bare heap pointer, or one that also remembers which
/// lowered enum it is.
/// A lowered enum seen as the pointer it is. Used where a type is *stored*
/// (an enum shape's payload, a record's field) rather than used, so that the
/// added precision never splits one type into two.
fn as_pointer_repr(ty: ValueType) -> ValueType {
    match ty {
        ValueType::LoweredEnum(_) => ValueType::Ptr,
        other => other,
    }
}

/// The element type a value can be stored in a map as. Wider than
/// `list_elem_of` by the nullable case: `Map#get` answers a value or nothing,
/// and every fold that rebuilds a map feeds that straight back into
/// `Map#put`. Both are one boxed word.
fn map_value_elem(ty: ValueType) -> Option<ListElem> {
    match ty {
        ValueType::Nullable(elem) => Some(elem),
        other => list_elem_of(other),
    }
}

fn is_lowering_pointer(ty: ValueType) -> bool {
    matches!(ty, ValueType::Ptr | ValueType::LoweredEnum(_))
}

fn is_heap_pointer(ty: ValueType) -> bool {
    matches!(
        ty,
        ValueType::Str
            | ValueType::List(_)
            | ValueType::EmptyList
            | ValueType::Set(_)
            | ValueType::EmptySet
            | ValueType::Map(..)
            | ValueType::EmptyMap
            | ValueType::Record(_)
            | ValueType::Ptr
            | ValueType::Null
            | ValueType::Nullable(_)
            | ValueType::Enum(_)
            | ValueType::LoweredEnum(_)
    )
}

/// A type named the way the language names it, for a diagnostic. The `Debug`
/// spelling of these is an emitter table index and a nesting depth --
/// `Record(0)`, `Nested { depth: 1, base: Int }` -- which says nothing to
/// someone reading their own program.
fn type_display_name(ty: ValueType) -> String {
    match ty {
        ValueType::Int => "Int".to_string(),
        ValueType::Double => "Double".to_string(),
        ValueType::Bool => "Boolean".to_string(),
        ValueType::Str => "String".to_string(),
        ValueType::Unit => "Unit".to_string(),
        ValueType::Null => "null".to_string(),
        ValueType::Never => "a diverging expression".to_string(),
        ValueType::Ptr => "a heap value".to_string(),
        ValueType::Record(_) => "a record".to_string(),
        ValueType::Enum(_) | ValueType::LoweredEnum(_) => "an enum".to_string(),
        ValueType::EmptyList => "List".to_string(),
        ValueType::EmptySet => "Set".to_string(),
        ValueType::EmptyMap => "Map".to_string(),
        ValueType::List(elem) => format!("List<{}>", elem_display_name(elem)),
        ValueType::Set(elem) => format!("Set<{}>", elem_display_name(elem)),
        ValueType::Map(key, value) => format!(
            "Map<{}, {}>",
            elem_display_name(key),
            elem_display_name(value)
        ),
        ValueType::Nullable(elem) => format!("a nullable {}", elem_display_name(elem)),
    }
}

/// The same for an element type.
fn elem_display_name(elem: ListElem) -> String {
    match elem {
        ListElem::Nested { .. } => elem
            .nested_inner()
            .map(|inner| format!("List<{}>", elem_display_name(inner)))
            .unwrap_or_else(|| "List".to_string()),
        other => type_display_name(elem_value_type(other)),
    }
}

fn elem_value_type(elem: ListElem) -> ValueType {
    match elem {
        ListElem::Int => ValueType::Int,
        ListElem::Double => ValueType::Double,
        ListElem::Bool => ValueType::Bool,
        ListElem::Str => ValueType::Str,
        ListElem::Enum(shape) => ValueType::Enum(shape),
        ListElem::Record(index) => ValueType::Record(index),
        ListElem::LoweredEnum(index) => ValueType::LoweredEnum(index),
        ListElem::Map(key, value) => ValueType::Map(key.as_elem(), value.as_elem()),
        ListElem::Nested { .. } => ValueType::List(
            elem.nested_inner()
                .expect("a nested element is a list of its inner element"),
        ),
    }
}

/// The element type a value of type `ty` can be a list element of.
/// Replace whole-identifier occurrences of each type parameter in an
/// annotation with its argument: `Chain<a>` with `a = Int` becomes
/// `Chain<Int>`, while `Char` is left alone.
/// The annotation a type would be written as, for the types a type variable
/// can be solved to from an argument. Anything else answers `None`, which
/// leaves the variable unsolved rather than guessing.
/// The fields of a structural record annotation, `{ a: Int; b: String }`, in
/// the order written. `None` when the text is not one. Splitting is done at
/// the top nesting level so a field whose own type is a record or a generic
/// application survives.
fn split_structural_record_fields(text: &str) -> Option<Vec<(String, String)>> {
    let trimmed = text.trim();
    let inner = trimmed.strip_prefix('{')?.strip_suffix('}')?;
    let mut fields = Vec::new();
    let mut depth = 0usize;
    let mut current = String::new();
    for ch in inner.chars() {
        match ch {
            '{' | '<' | '(' | '[' => {
                depth += 1;
                current.push(ch);
            }
            '}' | '>' | ')' | ']' => {
                depth = depth.saturating_sub(1);
                current.push(ch);
            }
            ';' | ',' if depth == 0 => {
                fields.push(std::mem::take(&mut current));
            }
            _ => current.push(ch),
        }
    }
    fields.push(current);
    let mut typed = Vec::new();
    for field in fields {
        let field = field.trim();
        if field.is_empty() {
            continue;
        }
        let (name, annotation) = field.split_once(':')?;
        let name = name.trim();
        if name.is_empty() {
            return None;
        }
        typed.push((name.to_string(), annotation.trim().to_string()));
    }
    if typed.is_empty() { None } else { Some(typed) }
}

fn type_annotation_name(ty: ValueType) -> Option<String> {
    Some(
        match ty {
            ValueType::Int => "Int",
            ValueType::Str => "String",
            ValueType::Bool => "Boolean",
            ValueType::Double => "Double",
            _ => return None,
        }
        .to_string(),
    )
}

fn substitute_type_params(text: &str, params: &[String], arguments: &[String]) -> String {
    let mut out = String::with_capacity(text.len());
    let mut token = String::new();
    let flush = |token: &mut String, out: &mut String| {
        if token.is_empty() {
            return;
        }
        match params.iter().position(|param| param == token) {
            Some(at) => out.push_str(&arguments[at]),
            None => out.push_str(token),
        }
        token.clear();
    };
    for ch in text.chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '\'' {
            token.push(ch);
        } else {
            flush(&mut token, &mut out);
            out.push(ch);
        }
    }
    flush(&mut token, &mut out);
    out
}

/// Every value assigned to `name` inside this expression. A partial walk of
/// the shapes assignments actually appear in; anything it does not look inside
/// simply leaves the binding typed by its initial value, which is the old
/// behaviour.
fn collect_assignments(expr: &Expr, name: &str, out: &mut Vec<Expr>) {
    match expr {
        Expr::Assign {
            name: target,
            value,
            ..
        } => {
            if target == name {
                out.push((**value).clone());
            }
            collect_assignments(value, name, out);
        }
        Expr::Block { expressions, .. } => {
            for expression in expressions {
                collect_assignments(expression, name, out);
            }
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            collect_assignments(condition, name, out);
            collect_assignments(then_branch, name, out);
            if let Some(branch) = else_branch {
                collect_assignments(branch, name, out);
            }
        }
        Expr::While {
            condition, body, ..
        } => {
            collect_assignments(condition, name, out);
            collect_assignments(body, name, out);
        }
        Expr::Foreach { iterable, body, .. } => {
            collect_assignments(iterable, name, out);
            collect_assignments(body, name, out);
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            collect_assignments(scrutinee, name, out);
            for arm in arms {
                collect_assignments(&arm.body, name, out);
            }
        }
        Expr::VarDecl { value, .. } => collect_assignments(value, name, out),
        _ => {}
    }
}

/// A lambda written as the only thing in a block is that lambda.
fn peel_block(expr: &Expr) -> &Expr {
    match expr {
        Expr::Block { expressions, .. } if expressions.len() == 1 => peel_block(&expressions[0]),
        other => other,
    }
}

/// `Name<A, B>` split into its head and its arguments, if it is written that
/// way. Nesting is respected, so `Pair<List<Int>, Int>` gives two arguments.
fn split_type_arguments(text: &str) -> Option<(&str, Vec<String>)> {
    let open = text.find('<')?;
    let inner = text.strip_suffix('>')?.get(open + 1..)?;
    let mut arguments = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (at, ch) in inner.char_indices() {
        match ch {
            '<' => depth += 1,
            '>' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                arguments.push(inner[start..at].trim().to_string());
                start = at + 1;
            }
            _ => {}
        }
    }
    arguments.push(inner[start..].trim().to_string());
    if arguments.iter().any(|argument| argument.is_empty()) {
        return None;
    }
    Some((&text[..open], arguments))
}

/// The compile-time identity of a literal map key, if the expression is one.
/// Only used to resolve duplicate keys in a map literal, so it just has to
/// tell two different keys apart.
fn literal_key(expr: &Expr) -> Option<String> {
    match expr {
        Expr::Int { value, .. } => Some(format!("i{value}")),
        Expr::String { value, .. } => Some(format!("s{value}")),
        Expr::Bool { value, .. } => Some(format!("b{value}")),
        _ => None,
    }
}

/// The value a nullable join carries, if this type can be one half of one.
/// A nullable is already that join; anything a list can hold can become one.
fn nullable_elem(ty: ValueType) -> Option<ListElem> {
    match ty {
        ValueType::Nullable(elem) => Some(elem),
        other => list_elem_of(other),
    }
}

/// A `Double` the way the evaluator displays it: a whole number keeps one
/// decimal (`3.0`), anything else takes Rust's shortest round-trip form. The
/// x86-64 backend formats static doubles by the same rule.
fn format_double(value: f64) -> String {
    if value.fract() == 0.0 {
        format!("{value:.1}")
    } else {
        value.to_string()
    }
}

fn list_elem_of(ty: ValueType) -> Option<ListElem> {
    match ty {
        ValueType::Int => Some(ListElem::Int),
        ValueType::Double => Some(ListElem::Double),
        ValueType::Bool => Some(ListElem::Bool),
        ValueType::Str => Some(ListElem::Str),
        ValueType::Enum(shape) => Some(ListElem::Enum(shape)),
        ValueType::Record(index) => Some(ListElem::Record(index)),
        ValueType::LoweredEnum(index) => Some(ListElem::LoweredEnum(index)),
        // Only a map over scalars: `ListElem` is `Copy`, so a nested key or
        // value type has nowhere to live -- the same reason `Nested` carries a
        // depth rather than a boxed element.
        ValueType::Map(key, value) => Some(ListElem::Map(key.as_scalar()?, value.as_scalar()?)),
        // A list of lists: one more level over whatever the inner list holds.
        ValueType::List(inner) => Some(match inner.as_scalar() {
            Some(base) => ListElem::Nested { depth: 1, base },
            None => match inner {
                ListElem::Nested { depth, base } => ListElem::Nested {
                    depth: depth + 1,
                    base,
                },
                _ => unreachable!("as_scalar covers every non-nested element"),
            },
        }),
        _ => None,
    }
}

/// A top-level annotated `def` compiled as a real AAPCS64 function:
/// arguments in x0..x7, result in x0, frame record saved by the
/// callee prologue (which is what makes recursion per-frame safe).
/// A def whose signature is not fully concrete, kept whole so each call site
/// can specialise it.
#[derive(Clone)]
struct GenericFunction {
    name: String,
    params: Vec<String>,
    body: Expr,
    /// The return type when the annotation names one this backend models.
    declared_return: Option<ValueType>,
    /// The annotations as written. A return type this backend cannot model on
    /// its own -- a type variable, or one applied to something like `'m<Int>`
    /// -- is still pinned down when it is *the same annotation* as a
    /// parameter's: the result is then that argument's type, which is exactly
    /// what `def pairWithNext<'m>(xs: 'm<Int>): 'm<Int>` says.
    param_annotations: Vec<Option<String>>,
    return_annotation: Option<String>,
}

#[derive(Clone)]
struct FunctionInfo {
    label: Label,
    params: Vec<(String, ValueType)>,
    /// Parameters bound to a lambda rather than to a runtime slot. A lambda
    /// has no representation at run time in this backend -- it is compiled
    /// where it is called -- so a higher-order def is specialised for the
    /// particular lambda it was handed, and inside the body the parameter
    /// name simply resolves to that lambda.
    lambda_params: Vec<(String, usize)>,
    /// Parameters bound to a dictionary of lambdas, for the same reason.
    dict_params: Vec<(String, Vec<(String, usize)>)>,
    /// Values a lambda parameter closed over in its caller's frame, passed
    /// as hidden trailing arguments: (lambda, captured name, type).
    capture_params: Vec<(usize, String, ValueType)>,
    ret: ValueType,
    body: Expr,
}

/// A record declaration with no layout of its own: either generic, or with a
/// field whose type cannot be written down (`name: *`). Its constructor is what
/// pins the fields down, so the declaration is kept as text and instantiated
/// per set of argument types.
#[derive(Clone)]
struct GenericRecord {
    name: String,
    params: Vec<String>,
    /// Field names with their annotations, as written.
    fields: Vec<(String, String)>,
}

/// The compile-time bindings a lambda was written under.
///
/// A lambda has no runtime representation in this backend -- its body is
/// compiled afresh at each call -- so anything it closes over that exists only
/// at compile time has to travel with it. Value bindings are frame slots and
/// stay where they are; another lambda, or a dictionary of them, is a name
/// resolved at compile time, and without carrying those the body would resolve
/// them at the *call* site instead. That is what makes a dictionary-returning
/// function work: the record it answers with holds lambdas that close over the
/// dictionary it was given.
#[derive(Clone, Default)]
struct CapturedEnv {
    lambdas: Vec<(String, usize)>,
    dicts: Vec<(String, Vec<(String, usize)>)>,
    /// Frame slots the lambda closed over, as (name, slot, type). A lambda
    /// has no runtime representation here -- its body is compiled where it is
    /// called -- so a value it captured has to be reachable from there. It is,
    /// because the slot outlives the binding: `val add3 = adder(3)` puts the
    /// 3 in a slot of the *caller's* frame and the lambda reads it.
    values: Vec<(String, u32, ValueType)>,
    /// The function activation whose frame `values` index: the slots mean
    /// nothing in another frame (see `Emitter::frame_id`).
    frame: usize,
}

#[derive(Default)]
struct Emitter {
    asm: Assembler,
    functions: Vec<(String, FunctionInfo)>,
    /// Indices of functions reached from compiled code; only these
    /// are emitted (the stdlib prelude declares many functions the
    /// subset cannot compile — they only fail if actually called).
    pending: Vec<usize>,
    /// Nominal record declarations plus interned structural shapes;
    /// `ValueType::Record` carries an index into this table.
    records: Vec<RecordInfo>,
    /// The records whose rendering is currently being emitted, so a record
    /// that holds itself is rejected instead of printed forever.
    printing_records: Vec<u32>,
    /// The same, for enums: a cons-style one holds its own shape.
    printing_enums: Vec<u32>,
    /// The pseudo-random generator's state, reserved the first time a program
    /// asks for a random number. Zero until seeded, which is where the
    /// evaluator's own generator starts.
    random_state_cell: Option<DataLabel>,
    /// Lazily emitted set helpers (called via `bl`): scalar / string
    /// membership scans and a cons-list reverse.
    member_scalar_label: Option<Label>,
    /// The shared run-time Double formatter's entry and the rodata offset
    /// of its table, created on first use and emitted once at the end.
    double_format: Option<(Label, usize)>,
    /// The same routine for a `Float32`, sharing the table.
    float32_format: Option<Label>,
    /// Where checked arithmetic reports an overflow, emitted once when used.
    integer_overflow_label: Option<Label>,
    member_string_label: Option<Label>,
    /// Membership for elements that are heap values (a lowered enum, a
    /// record). Those compare by *contents*: two separately built `Sm(1)`s
    /// are one value, so the scalar scan -- which compares the boxed word,
    /// i.e. the address -- let a set keep both.
    member_deep_label: Option<Label>,
    list_reverse_label: Option<Label>,
    /// Label of the GC load barrier's slow path (`gc_load_barrier_slow`).
    /// Created lazily so the first user -- a barriered read or
    /// `reserve_gc_state`, whichever comes first -- owns it; the routine
    /// body itself is always emitted with the rest of the GC runtime.
    gc_load_barrier_label: Option<Label>,
    /// Wrappers around the two GC routines that save what this backend has
    /// live across them. Emitted once each; the call sites just `bl` here, so
    /// no site carries a register list of its own and none can drift from
    /// what the routine actually clobbers.
    gc_barrier_trampoline_label: Option<Label>,
    gc_alloc_trampoline_label: Option<Label>,
    gc_store_trampoline_label: Option<Label>,
    /// `--gc-verify`: the same wrapper around `field_load_check`, called
    /// on every load fast-path hit.
    gc_check_trampoline_label: Option<Label>,
    /// `--gc-verify`: the same wrapper around `field_store_check`, called
    /// on every store fast-path hit.
    gc_store_check_trampoline_label: Option<Label>,
    /// `__bss` cells for the GC shadow stack (base pointer, top index),
    /// shared by `reserve_gc_state` and the mutator's root pushes.
    shadow_stack_cells: Option<(DataLabel, DataLabel)>,
    /// Labels of the two tiny shadow-stack helpers, emitted on demand.
    shadow_push_label: Option<Label>,
    shadow_pop_label: Option<Label>,
    /// Label of `gc_alloc`, shared between the mutator's allocation sites
    /// and the GC runtime that defines it.
    gc_alloc_label: Option<Label>,
    gc_store_pointer_label: Option<Label>,
    /// `gc_deep_equal`, shared between the set literal's membership scan and
    /// the GC runtime that defines it -- the same lazy hand-off `gc_alloc`
    /// uses, because the scan is emitted before the runtime is.
    gc_deep_equal_label: Option<Label>,
    /// `--gc-log` / `--gc-stress` / `--gc-poison`, threaded in from the CLI.
    gc_log: bool,
    gc_log_json: bool,
    gc_verify: bool,
    gc_pause_samples: bool,
    gc_stress: bool,
    gc_pre_touch: bool,
    gc_epoch_stress: bool,
    /// The direct generational heap layout (`--gc-hard-max`).
    pub(crate) gc_geometry: crate::gc_codegen::production::HeapGeometry,
    gc_poison: bool,
    /// `--gc=generational`: the generational runtime replaces the legacy
    /// collector (see `gc_generational`).
    gc_gen: Option<gc_generational::GenRuntime>,
    /// Number of shadow-stack roots pushed in each open scope, so leaving
    /// a scope pops exactly its own.
    scope_root_counts: Vec<usize>,
    /// Names of enums `desugar_enums` lowered to `__gc_record` shape.
    lowered_enums: std::collections::HashSet<String>,
    /// What each of those enums looks like, so a value of one can be printed
    /// rather than refused as an untyped pointer.
    lowered_enum_table: LoweredEnumTable,
    /// Lowered enums currently being rendered, so one that holds itself is
    /// refused rather than expanded forever.
    printing_lowered_enums: Vec<u32>,
    scopes: Vec<HashMap<String, (u32, ValueType)>>,
    /// Frame offsets that hold a RootCell pointer, in adoption order.
    cell_slots: Vec<u32>,
    /// RootCell stack depth on entry to each lexical binding scope.
    cell_scope_bases: Vec<usize>,
    /// `--gc=generational`: frame offsets rooted as temporaries (loop
    /// cursors, accumulators, scrutinees, helper-bound names), in the order
    /// they were rooted. Each holds a RootCell pointer while listed, so every
    /// frame access to it goes through `load_slot` / `store_slot`. They are
    /// popped by the `scope_root_counts` bookkeeping, not by binding scopes.
    temp_cells: Vec<u32>,
    deferred_cells: Option<DeferredCells>,
    /// Lambda bodies interned by `val f = (x) => ...`, and the names bound to
    /// them, scoped like ordinary locals. A lambda has no runtime
    /// representation here: it is compiled where it is *called*, with the
    /// parameter types taken from the arguments at that site, so no closure
    /// object or indirect call is needed for the cases the language's own
    /// programs use.
    /// Defs whose signature is not fully concrete -- `def fact(n) = ...`, or
    /// a generic one like `def display<'a>(x: 'a): Unit where Show<'a>`.
    /// They are compiled once per distinct tuple of argument types, keyed in
    /// `specializations`, because the parameter types only exist at the call
    /// site.
    generic_functions: Vec<GenericFunction>,
    specializations: HashMap<(usize, Vec<ValueType>), usize>,
    lambdas: Vec<(Vec<String>, Expr)>,
    /// The environment each lambda was interned under, indexed as `lambdas`.
    lambda_envs: Vec<CapturedEnv>,
    /// The function activation being compiled (0: the program's own frame).
    /// A lambda's captured slots are offsets into the frame it was interned
    /// in; compiled in another function's body, they would read whatever
    /// that frame holds at the same offset.
    frame_id: usize,
    next_frame_id: usize,
    /// In a function that received lambdas, where each captured value of
    /// theirs arrived: (lambda, name) -> this frame's slot and type.
    capture_slots: HashMap<(usize, String), (u32, ValueType)>,
    lambda_bindings: Vec<HashMap<String, usize>>,
    /// Names bound to another name -- `val sub = substring` binds a builtin
    /// (or any function) as a value. There is no function value at run time
    /// here, so the binding is compile-time and `sub(...)` compiles as a call
    /// to what it names.
    alias_bindings: Vec<HashMap<String, String>>,
    /// Names bound to a *record of lambdas* -- the dictionary-passing shape
    /// `val Show_Int_dict = record { show: (x: Int) => ... }`. Like a lambda,
    /// such a record has no runtime representation here: `dict.show(x)`
    /// resolves the field to its lambda and compiles the body at the call.
    dict_bindings: Vec<HashMap<String, Vec<(String, usize)>>>,
    /// Generic record declarations, kept as text: `record GPoint<'x, 'y>` has
    /// no single layout, so an instantiation is interned when one is named --
    /// `#GPoint<Int, Int>` in a field's type, or a constructor whose arguments
    /// pin the parameters down.
    generic_records: Vec<GenericRecord>,
    /// Generic enum declarations: the enum's name and its variants in
    /// declaration order, each with how many fields it carries. The order is
    /// the tag, so it has to be the declaration's.
    generic_enums: Vec<(String, Vec<(String, usize)>)>,
    /// Whether each enum has type parameters, i.e. whether its payloads vary
    /// per value rather than being fixed by the declaration.
    enum_is_generic: Vec<bool>,
    /// Each enum's type parameters, for instantiating an applied one.
    enum_type_params: Vec<Vec<String>>,
    /// Interned shapes for applied generic enums, keyed by the enum and its
    /// type arguments, so `Chain<Int>` is one shape however often it is named.
    applied_enum_shapes: HashMap<(usize, Vec<String>), u32>,
    /// Frame slots that a `match` has already been compiled against. Widening
    /// one of those in place would be wrong -- the match decided which arms
    /// were reachable from the shape it saw -- so those assignments are still
    /// reported instead.
    matched_enum_slots: std::collections::HashSet<u32>,
    /// Payload annotations per enum, per variant, as written -- what a
    /// canonical shape is built from.
    enum_annotations: Vec<Vec<Vec<String>>>,
    /// The canonical shape of each enum that has one (no type parameters).
    canonical_enum_shapes: Vec<Option<u32>>,
    /// Interned shapes: the enum's index in `generic_enums`, and what each
    /// variant carries here. `Never` means "not known from this value", which
    /// is what a nullary constructor says about the other variants' payloads.
    enum_shapes: Vec<(usize, Vec<Vec<ValueType>>)>,
    /// Deferred thread bodies on the legacy backend.
    queued_threads: Vec<(usize, Span)>,
    spawned_threads: Vec<SpawnedThread>,
    /// Values assigned to a `mutable` binding later in the block it is
    /// declared in, collected before the block is compiled so the binding's
    /// slot can be typed for all of them.
    pending_widenings: HashMap<String, Vec<Expr>>,
    /// Names bound to a string literal. Some builtins need the *text* of an
    /// argument at compile time -- `Dir#mkdirs` creates each parent directory,
    /// so it splits the path here -- and a literal put in a `val` first is the
    /// ordinary way to write one.
    literal_strings: Vec<HashMap<String, String>>,
    /// `val`-bound doubles whose value is known while compiling, which is the
    /// only kind this backend can print -- the same limit the x86-64 backend
    /// has, reached a different way. A `mutable` is never recorded: what it
    /// holds at a given point depends on the paths taken to get there.
    literal_doubles: Vec<HashMap<String, f64>>,
    next_local_offset: u32,
    /// The deepest `next_local_offset` reached in the function being emitted.
    /// Slots are handed back when an inlined lambda's parameters die, so the
    /// current offset is not the frame's size -- this is.
    max_local_offset: u32,
    box_mutable_captures: bool,
    boxed_mutable_slots: HashSet<u32>,
}

struct SpawnedThread {
    entry: Label,
    lambda: usize,
    frame_bytes: u32,
    boxed_slots: HashSet<u32>,
    cell_slots: Vec<u32>,
    span: Span,
}

impl Emitter {
    fn lookup(&self, name: &str) -> Option<(u32, ValueType)> {
        self.scopes
            .iter()
            .rev()
            .find_map(|scope| scope.get(name).copied())
    }

    /// Whether this condition is decided while compiling, and how. Narrow on
    /// purpose: it answers only for the emptiness of a collection whose type
    /// says it has no elements, which is the shape a generic helper's base
    /// case is written in.
    fn static_condition(&mut self, condition: &Expr) -> Option<bool> {
        let Expr::Call {
            callee, arguments, ..
        } = condition
        else {
            return None;
        };
        let name = match callee.as_ref() {
            Expr::Identifier { name, .. } => name.as_str(),
            _ => return None,
        };
        let name = Self::canonical_builtin_name(name);
        if !matches!(
            name,
            "isEmpty" | "Set#isEmpty" | "Map#isEmpty" | "isEmptyString"
        ) {
            return None;
        }
        let argument = arguments.first()?;
        match self.static_type_under(argument, &mut Vec::new(), 0)? {
            ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => Some(true),
            _ => None,
        }
    }

    /// Resolve a type annotation against scalars, list types, lowered
    /// enums, and declared records (`#Point` or `Point`).
    fn annotation_type(&mut self, text: &str, span: Span) -> Result<ValueType, Diagnostic> {
        let trimmed = text.trim();
        let bare = trimmed.trim_start_matches('#');
        // A lowered monomorphic enum: a heap pointer that remembers which
        // enum it is, so a parameter or return annotated with one can be
        // printed rather than refused.
        if self.lowered_enums.contains(bare) {
            if let Some(index) = self.lowered_enum_table.index_by_name(bare) {
                return Ok(ValueType::LoweredEnum(index));
            }
            return Ok(ValueType::Ptr);
        }
        if let Some(index) = self
            .records
            .iter()
            .position(|record| record.usable && !record.name.is_empty() && record.name == bare)
        {
            return Ok(ValueType::Record(index as u32));
        }
        // An enum this backend compiles itself, named by its declaration.
        if let Some(enum_index) = self
            .generic_enums
            .iter()
            .rposition(|(declared, _)| declared == bare)
            && !self.enum_is_generic[enum_index]
            && let Some(shape) = self.canonical_enum_shape(enum_index, span)
        {
            return Ok(ValueType::Enum(shape));
        }
        // `Result<JsonStep, String>`: a generic enum applied to concrete types.
        if let Some((head, arguments)) = split_type_arguments(bare)
            && let Some(shape) = self.instantiate_generic_enum(head, &arguments, span)
        {
            return Ok(ValueType::Enum(shape));
        }
        // `List<X>` / `Set<X>` over anything nameable, not just the three
        // spellings written out below.
        if let Some((head, arguments)) = split_type_arguments(trimmed)
            && arguments.len() == 1
            && (head == "List" || head == "Set")
            && let Ok(inner) = self.annotation_type(&arguments[0], span)
            && let Some(elem) = list_elem_of(inner)
        {
            return Ok(if head == "List" {
                ValueType::List(elem)
            } else {
                ValueType::Set(elem)
            });
        }
        if bare == "Point" {
            let point = self.instantiate_builtin_point();
            return Ok(ValueType::Record(point));
        }
        // A structural record written as its fields: `{ year: Int; month: Int }`.
        // `std.time` returns one of these, and without this the whole module
        // is refused for a reason that reads as if the backend could not model
        // an `Int`.
        if let Some(fields) = split_structural_record_fields(trimmed) {
            let mut typed = Vec::with_capacity(fields.len());
            for (field, annotation) in fields {
                let resolved = self.annotation_type(&annotation, span)?;
                typed.push((field, resolved));
            }
            if let Some(index) = self.records.iter().position(|record| {
                record.usable && record.name.is_empty() && record.fields == typed
            }) {
                return Ok(ValueType::Record(index as u32));
            }
            self.records.push(RecordInfo {
                name: String::new(),
                fields: typed,
                lambda_fields: Vec::new(),
                usable: true,
            });
            return Ok(ValueType::Record((self.records.len() - 1) as u32));
        }
        // `#GPoint<Int, Int>`: a generic record named with its arguments. The
        // parameters are substituted into the field types and the result is
        // interned under the same name, so two mentions of the same
        // instantiation are the same type.
        if let Some((head, arguments)) = split_type_arguments(bare) {
            return self.instantiate_generic_record(head, &arguments, span);
        }
        match trimmed {
            "Int" => Ok(ValueType::Int),
            "Double" => Ok(ValueType::Double),
            "Bool" | "Boolean" => Ok(ValueType::Bool),
            "String" => Ok(ValueType::Str),
            "List<Int>" => Ok(ValueType::List(ListElem::Int)),
            "List<Bool>" => Ok(ValueType::List(ListElem::Bool)),
            "List<String>" => Ok(ValueType::List(ListElem::Str)),
            "Set<Int>" => Ok(ValueType::Set(ListElem::Int)),
            "Set<Bool>" => Ok(ValueType::Set(ListElem::Bool)),
            "Set<String>" => Ok(ValueType::Set(ListElem::Str)),
            "Unit" => Ok(ValueType::Unit),
            other => Err(unsupported(span, &format!("type annotation `{other}`"))),
        }
    }

    /// Intern a structural record shape, reusing an existing entry so
    /// equal shapes share one `ValueType::Record` index.
    /// Intern the instantiation of a generic record for these type arguments,
    /// answering with its type. Interned by name *and* field types, so the
    /// same instantiation named twice is one record.
    fn instantiate_generic_record(
        &mut self,
        name: &str,
        arguments: &[String],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let Some(GenericRecord { params, fields, .. }) = self
            .generic_records
            .iter()
            .find(|record| record.name == name && record.params.len() == arguments.len())
            .cloned()
        else {
            return Err(unsupported(span, &format!("record `{name}`")));
        };
        let mut typed = Vec::with_capacity(fields.len());
        for (field, annotation) in &fields {
            // A field named by a parameter takes that argument's type; any
            // other annotation resolves as it stands (including a nested
            // instantiation, which recurses through here).
            let text = match params.iter().position(|param| param == annotation.trim()) {
                Some(at) => arguments[at].clone(),
                None => annotation.clone(),
            };
            typed.push((field.clone(), self.annotation_type(&text, span)?));
        }
        if let Some(index) = self
            .records
            .iter()
            .position(|record| record.usable && record.name == name && record.fields == typed)
        {
            return Ok(ValueType::Record(index as u32));
        }
        self.records.push(RecordInfo {
            name: name.to_string(),
            fields: typed,
            lambda_fields: Vec::new(),
            usable: true,
        });
        Ok(ValueType::Record((self.records.len() - 1) as u32))
    }

    /// The canonical shape of an enum with no type parameters, whose payloads
    /// come from its declaration rather than from each value.
    ///
    /// A recursive enum needs this: `JArr(items: List<Json>)` describes itself,
    /// so shapes taken per value would grow one level deeper on every merge and
    /// never settle. With no type parameters there is nothing to vary anyway --
    /// the declaration says everything -- so the shape is allocated first,
    /// empty, and then filled in, which lets a payload name the enum it is
    /// part of.
    fn canonical_enum_shape(&mut self, enum_index: usize, span: Span) -> Option<u32> {
        if let Some(shape) = self.canonical_enum_shapes[enum_index] {
            return Some(shape);
        }
        let variants = self.generic_enums[enum_index].1.clone();
        let empty: Vec<Vec<ValueType>> = variants.iter().map(|_| Vec::new()).collect();
        self.enum_shapes.push((enum_index, empty));
        let shape = (self.enum_shapes.len() - 1) as u32;
        self.canonical_enum_shapes[enum_index] = Some(shape);
        let annotations = self.enum_annotations[enum_index].clone();
        let mut payloads = Vec::with_capacity(variants.len());
        for fields in &annotations {
            let mut typed = Vec::with_capacity(fields.len());
            for annotation in fields {
                match self.annotation_type(annotation, span) {
                    Ok(ty) => typed.push(ty),
                    Err(_) => {
                        // A payload this backend cannot name: leave the shape
                        // unfilled and let the constructor report it.
                        self.canonical_enum_shapes[enum_index] = None;
                        return None;
                    }
                }
            }
            payloads.push(typed);
        }
        self.enum_shapes[shape as usize].1 = payloads;
        Some(shape)
    }

    /// The shape of a generic enum named with its arguments -- `Result<JsonStep,
    /// String>`. Applied to concrete types the declaration says everything, so
    /// the shape is built once from it rather than accumulated per value, which
    /// is what lets an annotated function's return type be complete instead of
    /// as much as the first constructor happened to reveal.
    fn instantiate_generic_enum(
        &mut self,
        name: &str,
        arguments: &[String],
        span: Span,
    ) -> Option<u32> {
        let enum_index = self
            .generic_enums
            .iter()
            .rposition(|(declared, _)| declared == name)?;
        if !self.enum_is_generic[enum_index] {
            return None;
        }
        let params = self.enum_type_params[enum_index].clone();
        if params.len() != arguments.len() {
            return None;
        }
        let key = (enum_index, arguments.to_vec());
        if let Some(shape) = self.applied_enum_shapes.get(&key) {
            return Some(*shape);
        }
        // Allocated empty and recorded first, so a payload that names this
        // very instantiation -- `Cons(head: 'a, tail: Chain<'a>)` -- finds it
        // instead of recursing forever.
        let variants = self.generic_enums[enum_index].1.len();
        self.enum_shapes
            .push((enum_index, vec![Vec::new(); variants]));
        let shape = (self.enum_shapes.len() - 1) as u32;
        self.applied_enum_shapes.insert(key, shape);
        let annotations = self.enum_annotations[enum_index].clone();
        let mut payloads = Vec::with_capacity(annotations.len());
        for fields in &annotations {
            let mut typed = Vec::with_capacity(fields.len());
            for annotation in fields {
                // Substitute the arguments into the annotation, so both `a`
                // and `Chain<a>` resolve. Whole identifiers only: a plain
                // `replace` would rewrite the `a` inside `Char`.
                let text = substitute_type_params(annotation.trim(), &params, arguments);
                match self.annotation_type(&text, span) {
                    // A payload that is a lowered enum is stored as the bare
                    // pointer it is. Which enum it is only matters where the
                    // value is printed, and letting the distinction into a
                    // shape would make `Ok(step)` built from an argument and
                    // `Ok(step)` built from an annotation two different
                    // shapes of the same instantiation.
                    Ok(ty) => typed.push(as_pointer_repr(ty)),
                    Err(_) => {
                        self.applied_enum_shapes
                            .remove(&(enum_index, arguments.to_vec()));
                        return None;
                    }
                }
            }
            payloads.push(typed);
        }
        self.enum_shapes[shape as usize].1 = payloads;
        Some(shape)
    }

    /// The enum and variant a constructor name belongs to, with the variant's
    /// tag and how many fields it carries.
    /// A later declaration shadows an earlier one with the same variant name
    /// (the user's `enum Maybe { case Some(..) }` over the prelude's
    /// `Option`), so the search runs from the last declaration back.
    fn enum_variant(&self, name: &str) -> Option<(usize, usize, usize)> {
        self.generic_enums
            .iter()
            .enumerate()
            .rev()
            .find_map(|(enum_index, (_, variants))| {
                variants
                    .iter()
                    .position(|(variant, _)| variant == name)
                    .map(|tag| (enum_index, tag, variants[tag].1))
            })
    }

    /// The annotation text for a type, for the cases that have a name. Used to
    /// turn a constructor's argument types back into the enum's type arguments.
    fn annotation_of(&self, ty: ValueType) -> Option<String> {
        Some(match ty {
            ValueType::Int => "Int".to_string(),
            ValueType::Double => "Double".to_string(),
            ValueType::Bool => "Boolean".to_string(),
            ValueType::Str => "String".to_string(),
            ValueType::List(elem) => {
                format!("List<{}>", self.annotation_of(elem_value_type(elem))?)
            }
            ValueType::Set(elem) => {
                format!("Set<{}>", self.annotation_of(elem_value_type(elem))?)
            }
            ValueType::Record(index) => {
                let record = self.records.get(index as usize)?;
                if record.name.is_empty() {
                    return None;
                }
                record.name.clone()
            }
            ValueType::Enum(shape) => {
                let (enum_index, _) = self.enum_shapes.get(shape as usize)?;
                self.generic_enums.get(*enum_index)?.0.clone()
            }
            _ => return None,
        })
    }

    /// The canonical shape for a *generic* enum whose type arguments this
    /// constructor pins down: `Cons(1, rest)` on `Chain<'a>` says `'a` is Int,
    /// so the value has the shape of `Chain<Int>`.
    ///
    /// Without this, a self-referential constructor's shape describes one more
    /// level on every use -- `Cons(Int, <shape of the tail>)` -- and a loop
    /// that rebuilds the value never settles on a type.
    fn canonical_applied_enum_shape(
        &mut self,
        enum_index: usize,
        tag: usize,
        payload: &[ValueType],
        span: Span,
    ) -> Option<u32> {
        let params = self.enum_type_params.get(enum_index)?.clone();
        if params.is_empty() {
            return None;
        }
        let annotations = self.enum_annotations.get(enum_index)?.get(tag)?.clone();
        if annotations.len() != payload.len() {
            return None;
        }
        let mut arguments: Vec<Option<String>> = vec![None; params.len()];
        for (annotation, ty) in annotations.iter().zip(payload.iter()) {
            // Only a payload that *is* a parameter says what that parameter is.
            if let Some(at) = params.iter().position(|param| param == annotation.trim()) {
                let named = self.annotation_of(*ty)?;
                match &arguments[at] {
                    Some(existing) if *existing != named => return None,
                    _ => arguments[at] = Some(named),
                }
            }
        }
        let arguments: Vec<String> = arguments.into_iter().collect::<Option<Vec<_>>>()?;
        self.instantiate_generic_enum(&self.generic_enums[enum_index].0.clone(), &arguments, span)
    }

    /// Intern the shape of an enum whose `tag` variant carries `payload` and
    /// whose other variants are not described by this value.
    fn intern_enum_shape(&mut self, enum_index: usize, tag: usize, payload: Vec<ValueType>) -> u32 {
        let variants = self.generic_enums[enum_index].1.len();
        let mut shape: Vec<Vec<ValueType>> = (0..variants)
            .map(|which| {
                if which == tag {
                    payload.clone()
                } else {
                    vec![ValueType::Never; self.generic_enums[enum_index].1[which].1]
                }
            })
            .collect();
        shape.shrink_to_fit();
        if let Some(index) = self
            .enum_shapes
            .iter()
            .position(|(which, known)| *which == enum_index && *known == shape)
        {
            return index as u32;
        }
        self.enum_shapes.push((enum_index, shape));
        (self.enum_shapes.len() - 1) as u32
    }

    /// Build a generic enum's value: `[tag][field...]`, every slot a pointer so
    /// the collector traces it like any other record.
    fn emit_enum_value(
        &mut self,
        enum_index: usize,
        tag: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        self.asm.mov_imm64(Reg::X0, tag as u64);
        self.emit_box_scalar();
        self.push_rooted(Reg::X0);
        let mut payload = Vec::with_capacity(arguments.len());
        for argument in arguments {
            let ty = self.expression(argument)?;
            if ty == ValueType::Unit || ty == ValueType::Never {
                return Err(unsupported(argument.span(), "an enum field of this type"));
            }
            if is_boxed_scalar(ty) {
                self.emit_box_scalar();
            }
            self.push_rooted(Reg::X0);
            payload.push(ty);
        }
        self.emit_record_object(arguments.len() + 1);
        // An enum with no type parameters has one shape for every value, taken
        // from its declaration; only a generic one varies per value.
        if !self.enum_is_generic[enum_index]
            && let Some(shape) = self.canonical_enum_shape(enum_index, span)
        {
            return Ok(ValueType::Enum(shape));
        }
        // A generic enum whose arguments this constructor pins down has a
        // canonical shape too, which is what keeps a self-referential one from
        // describing one more level on every use.
        if let Some(shape) = self.canonical_applied_enum_shape(enum_index, tag, &payload, span) {
            return Ok(ValueType::Enum(shape));
        }
        let shape = self.intern_enum_shape(enum_index, tag, payload);
        Ok(ValueType::Enum(shape))
    }

    /// `f(a)(b)(c)` where `f` is a def whose body is `(b) => (c) => ...`.
    ///
    /// The curried levels are parameters like any other, so the whole chain is
    /// compiled as one call taking all of them. That is what lets such a def
    /// *recurse*: inlining the lambdas one level at a time would have to unroll
    /// the recursion, and how many times is a run-time answer.
    ///
    /// Answers `None` when the shape does not fit, so the ordinary paths run.
    fn curried_generic_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        span: Span,
    ) -> Option<Result<ValueType, Diagnostic>> {
        let mut spine: Vec<&[Expr]> = vec![arguments];
        let mut head = callee;
        while let Expr::Call {
            callee, arguments, ..
        } = head
        {
            spine.push(arguments);
            head = callee;
        }
        if spine.len() < 2 {
            return None;
        }
        spine.reverse();
        let Expr::Identifier { name, .. } = head else {
            return None;
        };
        let generic = self
            .generic_functions
            .iter()
            .rposition(|generic| generic.name == *name && generic.params.len() == spine[0].len())?;
        // Peel one lambda per applied level, collecting their parameters.
        let mut params = self.generic_functions[generic].params.clone();
        let mut body = self.generic_functions[generic].body.clone();
        for group in &spine[1..] {
            let Expr::Lambda {
                params: level,
                body: inner,
                ..
            } = peel_block(&body)
            else {
                return None;
            };
            if level.len() != group.len() {
                return None;
            }
            params.extend(level.iter().cloned());
            body = (**inner).clone();
        }
        let flattened: Vec<Expr> = spine
            .iter()
            .flat_map(|group| group.iter().cloned())
            .collect();
        let curried = format!("{name}#curried{}", params.len());
        let index = match self
            .generic_functions
            .iter()
            .position(|generic| generic.name == curried && generic.params.len() == params.len())
        {
            Some(index) => index,
            None => {
                let annotations = vec![None; params.len()];
                self.generic_functions.push(GenericFunction {
                    name: curried,
                    params,
                    body,
                    declared_return: None,
                    param_annotations: annotations,
                    return_annotation: None,
                });
                self.generic_functions.len() - 1
            }
        };
        Some(self.emit_generic_function_call(index, &flattened, span))
    }

    /// Note, for every `mutable` declared in this block, what is assigned to
    /// it later on, so its slot can be typed for all of them.
    fn collect_block_widenings(&mut self, expressions: &[Expr]) {
        for (position, expression) in expressions.iter().enumerate() {
            let Expr::VarDecl {
                name,
                mutable: true,
                ..
            } = expression
            else {
                continue;
            };
            let mut assigned = Vec::new();
            for later in &expressions[position + 1..] {
                collect_assignments(later, name, &mut assigned);
            }
            self.pending_widenings.insert(name.clone(), assigned);
        }
    }

    /// The type a `mutable` binding's slot needs: its initial type merged with
    /// every type assigned to it later in the statement being compiled.
    ///
    /// Only widening merges apply -- two shapes of one enum, an empty list and
    /// a list -- so a genuine type change is still reported at the assignment.
    fn widened_mutable_type(&mut self, name: &str, initial: ValueType) -> ValueType {
        let assigned = self
            .pending_widenings
            .get(name)
            .cloned()
            .unwrap_or_default();
        if assigned.is_empty() {
            return initial;
        }
        // The binding is not in scope yet, and what is assigned to it usually
        // mentions it -- `c = Cons(v, c)` -- so the name is bound to what the
        // slot holds so far and the whole thing settles by repetition.
        let mut widened = initial;
        for _ in 0..4 {
            let mut grew = false;
            for value in &assigned {
                let mut locals = vec![(name.to_string(), widened)];
                let Some(ty) = self.static_type_under(value, &mut locals, 0) else {
                    continue;
                };
                let Some(merged) = self.merge_types(widened, ty) else {
                    return initial;
                };
                if merged != widened {
                    widened = merged;
                    grew = true;
                }
            }
            if !grew {
                break;
            }
        }
        widened
    }

    /// Whether two types are the same, comparing enum shapes by what they say
    /// rather than by which entry they are.
    ///
    /// One shape can be interned more than once -- an annotation names an
    /// instantiation, a constructor builds one, a merge produces one -- and
    /// two entries with identical contents describe the same values, so an
    /// index comparison would reject a value that fits perfectly.
    fn same_shape(&self, left: ValueType, right: ValueType) -> bool {
        match (left, right) {
            (ValueType::Enum(left), ValueType::Enum(right)) => {
                left == right || self.enum_shapes[left as usize] == self.enum_shapes[right as usize]
            }
            (left, right) => left == right,
        }
    }

    /// Merge two branch types, including two shapes of the same enum -- which
    /// the free function cannot do, since what a shape knows lives in a table
    /// here. `Never` in a payload means "not known from that value", so the two
    /// merge field by field and a nullary constructor learns the other's
    /// payload.
    fn merge_types(&mut self, left: ValueType, right: ValueType) -> Option<ValueType> {
        if let (ValueType::Enum(left), ValueType::Enum(right)) = (left, right)
            && left != right
        {
            let (left_enum, left_shape) = self.enum_shapes[left as usize].clone();
            let (right_enum, right_shape) = self.enum_shapes[right as usize].clone();
            if left_enum != right_enum {
                return None;
            }
            let mut merged = Vec::with_capacity(left_shape.len());
            for (left_payload, right_payload) in left_shape.iter().zip(right_shape.iter()) {
                let mut fields = Vec::with_capacity(left_payload.len());
                for (left_field, right_field) in left_payload.iter().zip(right_payload.iter()) {
                    // Payloads can be enums themselves -- `Ok(Step(...))` --
                    // so this recurses. It terminates because a payload's
                    // shape is always interned before the shape holding it.
                    fields.push(self.merge_types(*left_field, *right_field)?);
                }
                merged.push(fields);
            }
            if let Some(index) = self
                .enum_shapes
                .iter()
                .position(|(which, known)| *which == left_enum && *known == merged)
            {
                return Some(ValueType::Enum(index as u32));
            }
            self.enum_shapes.push((left_enum, merged));
            return Some(ValueType::Enum((self.enum_shapes.len() - 1) as u32));
        }
        merge_branch_types(left, right)
    }

    /// The bindings a pattern makes, as types: the inference's half of
    /// `emit_pattern`. Answers false when the pattern cannot match this shape,
    /// which is how an unreachable arm is skipped rather than typed.
    fn bind_pattern_types(
        &mut self,
        ty: ValueType,
        pattern: &Pattern,
        locals: &mut Vec<(String, ValueType)>,
    ) -> bool {
        match pattern {
            Pattern::Wildcard { .. } => true,
            Pattern::Variable { name, .. } => {
                locals.push((name.clone(), ty));
                true
            }
            Pattern::Constructor { name, args, .. } => {
                let ValueType::Enum(shape) = ty else {
                    return false;
                };
                let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
                let Some((which, tag, arity)) = self.enum_variant(name) else {
                    return false;
                };
                if which != enum_index || arity != args.len() {
                    return false;
                }
                if payloads[tag].contains(&ValueType::Never) && !args.is_empty() {
                    return false;
                }
                for (position, argument) in args.iter().enumerate() {
                    if !self.bind_pattern_types(payloads[tag][position], argument, locals) {
                        return false;
                    }
                }
                true
            }
            _ => false,
        }
    }

    /// Test one pattern against the value in `slot`, jumping to `next` when it
    /// does not match, and answer with the slots it bound.
    ///
    /// Recursive, because patterns are: `case Ok(Step(value, next))` tests two
    /// tags and binds from the inner value. Nothing is rooted here -- a test
    /// that fails jumps out, and a root pushed on the way would never be
    /// dropped -- so the caller roots the slots once the whole pattern held.
    /// Between the tests only loads happen, so nothing can move in between.
    fn emit_pattern(
        &mut self,
        slot: u32,
        ty: ValueType,
        pattern: &Pattern,
        next: Label,
        bound: &mut Vec<(String, u32, ValueType)>,
        span: Span,
    ) -> Result<bool, Diagnostic> {
        match pattern {
            Pattern::Wildcard { .. } => Ok(true),
            Pattern::Variable { name, .. } => {
                bound.push((name.clone(), slot, ty));
                Ok(true)
            }
            Pattern::Constructor { name, args, .. } => {
                let ValueType::Enum(shape) = ty else {
                    return Err(unsupported(span, "a constructor pattern on this value"));
                };
                let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
                let Some((which, tag, arity)) = self.enum_variant(name) else {
                    return Err(unsupported(span, "a pattern of this kind"));
                };
                if which != enum_index || arity != args.len() {
                    return Err(unsupported(span, "a pattern from another enum"));
                }
                // A payload this shape never carries means the arm is dead.
                if payloads[tag].contains(&ValueType::Never) && !args.is_empty() {
                    return Ok(false);
                }
                self.load_slot(Reg::X0, slot);
                self.emit_gc_load_ptr(Reg::X0, 0); // the boxed tag
                self.emit_unbox_scalar();
                self.asm.cmp_imm(Reg::X0, tag as u32);
                self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
                for (position, argument) in args.iter().enumerate() {
                    let field_ty = payloads[tag][position];
                    if matches!(argument, Pattern::Wildcard { .. }) {
                        continue;
                    }
                    self.load_slot(Reg::X0, slot);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    if is_boxed_scalar(field_ty) {
                        self.emit_unbox_scalar();
                    }
                    let field_slot = self.reserve_locals(8);
                    self.store_slot(Reg::X0, field_slot);
                    if !self.emit_pattern(field_slot, field_ty, argument, next, bound, span)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            _ => Err(unsupported(span, "a pattern of this kind")),
        }
    }

    /// `foreach (x in xs) { ... }`: walk a cons chain, binding each element and
    /// running the body for its effect.
    ///
    /// The cursor lives in a rooted slot and is re-read each turn, because the
    /// body allocates -- the collector may move the chain while the loop is
    /// halfway along it.
    fn emit_foreach(
        &mut self,
        binding: &str,
        iterable: &Expr,
        body: &Expr,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let elem = match self.expression(iterable)? {
            ValueType::List(elem) | ValueType::Set(elem) => elem,
            // Nothing to walk, but the iterable still had to be evaluated.
            ValueType::EmptyList | ValueType::EmptySet => {
                self.close_temp_roots(mark);
                return Ok(());
            }
            _ => return Err(unsupported(iterable.span(), "iterating over this value")),
        };
        let cursor = self.reserve_locals(16);
        let element = cursor + 8;
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let elem_ty = elem_value_type(elem);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        self.store_slot(Reg::X0, element);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.scopes
            .last_mut()
            .expect("emitter scope")
            .insert(binding.to_string(), (element, elem_ty));
        if is_heap_pointer(elem_ty) {
            self.emit_root_frame_slot(element);
        }
        // The body's reads have to see what the body's writes will make of a
        // binding, because every turn after the first reads what the previous
        // one wrote.
        self.widen_loop_mutables(body);
        self.statement(body)?;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.close_temp_roots(mark);
        let _ = span;
        Ok(())
    }

    /// `o match { case Some(v) => ...; case None => ... }` on an enum this
    /// backend compiles itself.
    ///
    /// The value carries its tag in its first slot, so an arm is a comparison
    /// against that and, when it matches, its fields bound to locals. The
    /// scrutinee lives in a rooted slot because the arms allocate.
    fn emit_enum_match(
        &mut self,
        scrutinee: &Expr,
        arms: &[MatchArm],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        if let Expr::Identifier { name, .. } = scrutinee
            && let Some((offset, _)) = self.lookup(name)
        {
            self.matched_enum_slots.insert(offset);
        }
        let scrutinee_ty = self.expression(scrutinee)?;
        if !matches!(scrutinee_ty, ValueType::Enum(_)) {
            return Err(unsupported(scrutinee.span(), "matching on this value"));
        }
        let value = self.reserve_locals(8);
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);

        let end = self.asm.new_label();
        let mut result: Option<ValueType> = None;
        let mut exhaustive = false;
        for arm in arms {
            if arm.guard.is_some() {
                return Err(unsupported(arm.span, "a match arm with a guard"));
            }
            if matches!(
                arm.pattern,
                Pattern::Wildcard { .. } | Pattern::Variable { .. }
            ) {
                exhaustive = true;
            }
            let next = self.asm.new_label();
            let mut bound = Vec::new();
            let reachable = self.emit_pattern(
                value,
                scrutinee_ty,
                &arm.pattern,
                next,
                &mut bound,
                arm.span,
            )?;
            if !reachable {
                // An arm the shape says cannot be taken: its comparison stands
                // (it always falls through) and its body is left uncompiled.
                self.asm.bind(next);
                continue;
            }
            self.push_binding_scopes();
            self.scope_root_counts.push(0);
            for (name, slot, ty) in &bound {
                self.scopes
                    .last_mut()
                    .expect("emitter scope")
                    .insert(name.clone(), (*slot, *ty));
                if is_heap_pointer(*ty) {
                    self.emit_root_frame_slot(*slot);
                }
            }
            let arm_ty = self.expression(&arm.body)?;
            self.pop_binding_scopes();
            let roots = self.scope_root_counts.pop().expect("emitter root scope");
            self.drop_frame_roots(roots);
            result = Some(match result {
                None => arm_ty,
                Some(previous) => self
                    .merge_types(previous, arm_ty)
                    .ok_or_else(|| unsupported(arm.span, "match arms with different types"))?,
            });
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        // Falling past every arm is the evaluator's match error.
        if !exhaustive {
            self.emit_fatal_output(b"klassic: no match\n");
        }
        self.asm.bind(end);
        self.close_temp_roots(mark);
        result.ok_or_else(|| unsupported(span, "a match with no arms"))
    }

    /// The built-in `Point`: two Int fields, known without a declaration.
    fn instantiate_builtin_point(&mut self) -> u32 {
        let fields = vec![
            ("x".to_string(), ValueType::Int),
            ("y".to_string(), ValueType::Int),
        ];
        if let Some(index) = self
            .records
            .iter()
            .position(|record| record.usable && record.name == "Point" && record.fields == fields)
        {
            return index as u32;
        }
        self.records.push(RecordInfo {
            name: "Point".to_string(),
            fields,
            lambda_fields: Vec::new(),
            usable: true,
        });
        (self.records.len() - 1) as u32
    }

    fn intern_structural_record(&mut self, fields: Vec<(String, ValueType)>) -> u32 {
        if let Some(index) = self
            .records
            .iter()
            .position(|record| record.usable && record.name.is_empty() && record.fields == fields)
        {
            return index as u32;
        }
        self.records.push(RecordInfo {
            name: String::new(),
            fields,
            lambda_fields: Vec::new(),
            usable: true,
        });
        (self.records.len() - 1) as u32
    }

    /// Hand out `bytes` of frame space, remembering the high-water mark so the
    /// prologue's reservation can be patched to the real size.
    fn reserve_locals(&mut self, bytes: u32) -> u32 {
        let offset = self.next_local_offset;
        self.next_local_offset += bytes;
        self.max_local_offset = self.max_local_offset.max(self.next_local_offset);
        offset
    }

    /// Hand slots back: the offset shrinks, the high-water mark does not.
    fn release_locals_to(&mut self, offset: u32) {
        // An argument's cleanup can declare a root in the caller's scope.
        let offset = self
            .cell_slots
            .iter()
            .chain(&self.temp_cells)
            .map(|slot| slot + 8)
            .fold(offset, u32::max);
        self.next_local_offset = offset;
        self.boxed_mutable_slots.retain(|slot| *slot < offset);
    }

    fn declare_local(&mut self, name: &str, ty: ValueType) -> u32 {
        let offset = self.reserve_locals(8);
        self.bind_local(name, ty, offset);
        offset
    }

    fn bind_local(&mut self, name: &str, ty: ValueType, offset: u32) {
        self.scopes
            .last_mut()
            .expect("emitter scope")
            .insert(name.to_string(), (offset, ty));
    }

    /// Keep the value in x0 in a frame slot until the current scope ends.
    fn store_scoped_value(&mut self, rooted: bool) -> u32 {
        let deferred_root = rooted
            && self
                .deferred_cells
                .as_ref()
                .is_some_and(|cells| cells.depth == self.cell_scope_bases.len());
        if deferred_root {
            // The entry code fills this slot before any branch or temporary
            // runs. Use a slot no previous code can touch.
            self.next_local_offset = self.max_local_offset;
        }
        let slot = self.reserve_locals(8);
        if deferred_root {
            self.deferred_cells
                .as_mut()
                .expect("deferred root cells")
                .roots
                .push(slot);
            self.cell_slots.push(slot);
            self.emit_store_cell(slot);
        } else {
            self.store_slot(Reg::X0, slot);
            if rooted {
                self.adopt_binding_root(slot);
            }
        }
        slot
    }

    fn load_binding(&mut self, offset: u32) {
        self.load_slot(Reg::X0, offset);
        if self.cell_slots.contains(&offset) {
            self.emit_root_cell_call(self.gen_labels().root_load);
        }
    }

    /// The portable root barrier preserves the other portable registers.
    /// AArch64's atomic sequences also use these three assembler temporaries.
    fn emit_root_cell_call(&mut self, label: Label) {
        for reg in [Reg::X10, Reg::X11, Reg::X12] {
            self.asm.push(reg);
        }
        portable_asm::PortableAsm::call_label(&mut self.asm, label);
        for reg in [Reg::X12, Reg::X11, Reg::X10] {
            self.asm.pop(reg);
        }
    }

    fn adopt_binding_root(&mut self, offset: u32) {
        if self.gc_gen.is_some() {
            debug_assert!(!self.cell_slots.contains(&offset));
            self.cell_slots.push(offset);
            self.emit_adopt_cell(offset);
        } else {
            self.emit_root_frame_slot(offset);
        }
    }

    fn emit_adopt_cell(&mut self, offset: u32) {
        self.asm.push(Reg::X0);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, offset);
        self.emit_root_cell_call(self.gen_labels().root_adopt);
        self.asm.pop(Reg::X0);
    }

    fn emit_store_cell(&mut self, offset: u32) {
        self.asm.push(Reg::X1);
        self.asm.add_reg_imm(Reg::X1, Reg::X29, offset);
        self.emit_root_cell_call(self.gen_labels().root_store);
        self.asm.pop(Reg::X1);
    }

    fn emit_pop_cells(&mut self, count: usize) {
        if count != 0 {
            let pop = self.gen_labels().root_pop;
            for reg in [Reg::X10, Reg::X11, Reg::X12] {
                self.asm.push(reg);
            }
            for _ in 0..count {
                portable_asm::PortableAsm::call_label(&mut self.asm, pop);
            }
            for reg in [Reg::X12, Reg::X11, Reg::X10] {
                self.asm.pop(reg);
            }
        }
    }

    /// Compile `expr`, leaving its value in x0. Binary operands use
    /// the machine stack (16-byte strides keep sp aligned).
    fn expression(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        if matches!(
            expr,
            Expr::If { .. }
                | Expr::Binary {
                    op: BinaryOp::LogicalAnd | BinaryOp::LogicalOr,
                    ..
                }
        ) {
            self.with_deferred_cells(|emitter| emitter.expression_inner(expr))
        } else {
            self.expression_inner(expr)
        }
    }

    fn expression_inner(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        match expr {
            Expr::Int { value, .. } => {
                self.asm.mov_imm64(Reg::X0, *value as u64);
                Ok(ValueType::Int)
            }
            // The unit literal. `()` is what a function written for its
            // effect ends with -- `std.option`'s `ifPresent` is
            // `{ f(v); () }` -- so without it every such helper was refused.
            Expr::Unit { .. } => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Unit)
            }
            // An assignment in expression position: done for its effect, so
            // it yields unit. Two `match` arms that both end in one therefore
            // agree, which is what lets a `match` be written for effect.
            Expr::Assign { .. } => {
                self.statement(expr)?;
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Unit)
            }
            // `expr cleanup { ... }`: the clause runs after the expression it
            // is attached to, and the expression's value is still the value.
            // A heap result is parked as a root, because the clause can
            // allocate.
            Expr::Cleanup { body, cleanup, .. } => {
                let body_ty = self.expression(body)?;
                let rooted = is_heap_pointer(body_ty);
                if rooted {
                    self.push_rooted(Reg::X0);
                } else {
                    self.asm.push(Reg::X0);
                }
                self.statement(cleanup)?;
                if rooted {
                    self.pop_rooted(Reg::X0);
                } else {
                    self.asm.pop(Reg::X0);
                }
                Ok(body_ty)
            }
            Expr::Double { value, .. } => {
                // The double travels as its raw IEEE 754 bits in x0.
                self.asm.mov_imm64(Reg::X0, value.to_bits());
                Ok(ValueType::Double)
            }
            Expr::Bool { value, .. } => {
                self.asm.mov_imm64(Reg::X0, u64::from(*value));
                Ok(ValueType::Bool)
            }
            Expr::String { value, span } => {
                if value.contains("#{") {
                    return Err(unsupported(*span, "string interpolation"));
                }
                let offset = self.asm.intern_string_object(value);
                self.asm.load_rodata_address(Reg::X0, offset);
                // Materialise the literal as a real heap object (see
                // emit_heap_string_copy) so `Str` is always traceable.
                self.emit_heap_string_copy();
                Ok(ValueType::Str)
            }
            // `#{...}` holes: fold parts left to right through the
            // existing `emit_str_concat`, converting each hole's value
            // to `Str` first (M12, issue #538). Aarch64 strings are
            // already exact-size heap objects, so unlike the x86_64
            // backend's fixed-buffer path there's no capacity to
            // track -- every intermediate concat result is a fresh,
            // correctly-sized allocation.
            Expr::StringInterpolation { parts, .. } => {
                let mut iter = parts.iter();
                match iter.next() {
                    None => {
                        let offset = self.asm.intern_string_object("");
                        self.asm.load_rodata_address(Reg::X0, offset);
                        self.emit_heap_string_copy();
                    }
                    Some(first) => self.emit_string_part(first)?,
                }
                for part in iter {
                    // The accumulated prefix waits while the next part is
                    // built (which allocates), so root its stack slot.
                    self.push_rooted(Reg::X0);
                    self.emit_string_part(part)?;
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.pop_rooted(Reg::X0);
                    self.emit_str_concat();
                }
                Ok(ValueType::Str)
            }
            Expr::Identifier { name, span } => {
                if let Some(what) = name.strip_prefix(UNSUPPORTED_PREFIX) {
                    return Err(unsupported(*span, what));
                }
                // A nullary constructor is a value, not a call: `None`.
                if self.lookup(name).is_none()
                    && let Some((enum_index, tag, 0)) = self.enum_variant(name)
                {
                    return self.emit_enum_value(enum_index, tag, &[], *span);
                }
                let Some((offset, ty)) = self.lookup(name) else {
                    // A builtin mentioned as a value rather than called:
                    // `Process#exit != null` asks whether it is there, and it
                    // is. Calling one through a name is a different path (an
                    // alias), so the only thing this has to be is not null.
                    if name.contains('#') {
                        self.asm.mov_imm64(Reg::X0, 1);
                        return Ok(ValueType::Ptr);
                    }
                    return Err(unsupported(*span, &format!("identifier `{name}`")));
                };
                self.load_binding(offset);
                if self.boxed_mutable_slots.contains(&offset) {
                    if is_heap_pointer(ty) {
                        self.emit_gc_load_ptr(Reg::X0, 0);
                    } else {
                        portable_asm::PortableAsm::atomic_load_acquire(
                            &mut self.asm,
                            portable_asm::Reg::V0,
                            portable_asm::Reg::V0,
                        );
                    }
                }
                Ok(ty)
            }
            Expr::Binary { lhs, op, rhs, span } => self.binary(lhs, *op, rhs, *span),
            // `null` is the null pointer. Typed as a heap reference so a
            // binding holding it is rooted like any other -- the root scan and
            // both barriers already treat 0 as "nothing here", so a null slot
            // costs nothing and needs no special case.
            Expr::Null { .. } => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Null)
            }
            Expr::Unary { op, expr, span } => {
                let ty = self.expression(expr)?;
                match (op, ty) {
                    (UnaryOp::Plus, ValueType::Int | ValueType::Double) => Ok(ty),
                    (UnaryOp::Minus, ValueType::Double) => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fneg_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(ValueType::Double)
                    }
                    (UnaryOp::Minus, ValueType::Int) => {
                        // 0 - value, which is also how the evaluator negates.
                        self.asm.mov_reg(Reg::X1, Reg::X0);
                        self.asm.mov_imm64(Reg::X0, 0);
                        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                        self.emit_int_range_check();
                        Ok(ValueType::Int)
                    }
                    (UnaryOp::Narrow(NarrowKind::Range { min, max }), ValueType::Int) => {
                        self.asm.mov_imm64(Reg::X1, *min as u64);
                        self.asm.cmp_reg(Reg::X0, Reg::X1);
                        self.emit_overflow_unless(Cond::Ge);
                        self.asm.mov_imm64(Reg::X1, *max as u64);
                        self.asm.cmp_reg(Reg::X0, Reg::X1);
                        self.emit_overflow_unless(Cond::Le);
                        Ok(ValueType::Int)
                    }
                    (UnaryOp::Narrow(NarrowKind::Float32), ValueType::Double) => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fcvt_s_from_d(0, 0);
                        self.asm.fcvt_d_from_s(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(ValueType::Double)
                    }
                    (UnaryOp::Not, ValueType::Bool) => {
                        // Bools are 0/1, so flipping the low bit negates.
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm.cset(Reg::X0, Cond::Eq);
                        Ok(ValueType::Bool)
                    }
                    _ => Err(unsupported(*span, "this unary operator")),
                }
            }
            Expr::ListLiteral { elements, span } => {
                // Build the cons chain back to front: all elements go
                // onto the machine stack first, then each pop becomes
                // the head of a fresh cell whose tail is in x0.
                let mut elem = None;
                for element in elements {
                    let ty = self.expression(element)?;
                    let Some(this_elem) = list_elem_of(ty) else {
                        return Err(unsupported(element.span(), "a list element of this type"));
                    };
                    if *elem.get_or_insert(this_elem) != this_elem {
                        return Err(unsupported(*span, "mixed list element types"));
                    }
                    // Box a scalar element so the cons cell's head slot is
                    // a pointer (string/list/record heads already are).
                    if is_boxed_scalar(ty) {
                        self.emit_box_scalar();
                    }
                    self.push_rooted(Reg::X0);
                }
                self.asm.mov_imm64(Reg::X0, 0); // nil
                for _ in elements {
                    self.emit_cons_cell();
                }
                Ok(match elem {
                    Some(elem) => ValueType::List(elem),
                    None => ValueType::EmptyList,
                })
            }
            Expr::SetLiteral { elements, span } => self.set_literal(elements, *span),
            Expr::Match {
                scrutinee,
                arms,
                span,
            } => self.emit_enum_match(scrutinee, arms, *span),
            Expr::MapLiteral { entries, span } => self.map_literal(entries, *span),
            // Nominal construction `#Point(3, 4)`.
            Expr::RecordConstructor {
                name,
                arguments,
                span,
            } => {
                // A declaration whose layout depends on its arguments always
                // goes through the inference below, even after one
                // instantiation has been interned under the same name --
                // otherwise `#Pair(true, 1)` would be checked against whatever
                // `#Pair(1.5, 2.5)` made of it.
                let inferred = self
                    .generic_records
                    .iter()
                    .any(|record| record.name == *name && record.fields.len() == arguments.len());
                let concrete = if inferred {
                    None
                } else {
                    self.records
                        .iter()
                        .position(|record| record.usable && record.name == *name)
                };
                let Some(index) = concrete else {
                    // A generic record's constructor pins its parameters down
                    // by what it is given: the arguments' own types become the
                    // instantiation's field types.
                    if let Some(GenericRecord {
                        fields: declared, ..
                    }) = self
                        .generic_records
                        .iter()
                        .find(|record| {
                            record.name == *name && record.fields.len() == arguments.len()
                        })
                        .cloned()
                    {
                        let mut typed = Vec::with_capacity(arguments.len());
                        for (argument, (field, _)) in arguments.iter().zip(declared.iter()) {
                            let ty = self.expression(argument)?;
                            if ty == ValueType::Unit || ty == ValueType::Never {
                                return Err(unsupported(
                                    argument.span(),
                                    "a record field of this type",
                                ));
                            }
                            typed.push((field.clone(), ty));
                            if is_boxed_scalar(ty) {
                                self.emit_box_scalar();
                            }
                            self.push_rooted(Reg::X0);
                        }
                        let count = arguments.len();
                        let index = match self.records.iter().position(|record| {
                            record.usable && record.name == *name && record.fields == typed
                        }) {
                            Some(index) => index,
                            None => {
                                self.records.push(RecordInfo {
                                    name: name.clone(),
                                    fields: typed,
                                    lambda_fields: Vec::new(),
                                    usable: true,
                                });
                                self.records.len() - 1
                            }
                        };
                        self.emit_record_object(count);
                        return Ok(ValueType::Record(index as u32));
                    }
                    // `#Point(x, y)` is built in: the evaluator and the type
                    // checker both know it without a declaration, so this
                    // backend has to as well.
                    if name == "Point" && arguments.len() == 2 {
                        let point = self.instantiate_builtin_point();
                        for argument in arguments {
                            if self.expression(argument)? != ValueType::Int {
                                return Err(unsupported(
                                    argument.span(),
                                    "a Point field that is not an Int",
                                ));
                            }
                            self.emit_box_scalar();
                            self.push_rooted(Reg::X0);
                        }
                        self.emit_record_object(2);
                        return Ok(ValueType::Record(point));
                    }
                    return Err(unsupported(*span, &format!("record `{name}`")));
                };
                let fields = self.records[index].fields.clone();
                let lambda_fields = self.records[index].lambda_fields.clone();
                let declared = fields.len() + lambda_fields.len();
                if declared != arguments.len() {
                    return Err(Diagnostic::compile(
                        *span,
                        format!(
                            "{name} expects {declared} fields but got {}",
                            arguments.len()
                        ),
                    ));
                }
                // The function-typed fields are not part of the object; they
                // are resolved from the binding that constructed it, so only
                // the stored fields are evaluated here -- in declaration order,
                // with the compile-time ones skipped.
                let stored = arguments
                    .iter()
                    .enumerate()
                    .filter(|(position, _)| !lambda_fields.iter().any(|(_, at)| at == position))
                    .map(|(_, argument)| argument);
                for (argument, (_, expected)) in stored.zip(fields.iter()) {
                    let ty = self.expression(argument)?;
                    let ty = self.unbox_nullable_for(ty, *expected);
                    if !assignable(ty, *expected) {
                        return Err(unsupported(argument.span(), "a record field of this type"));
                    }
                    if is_boxed_scalar(ty) {
                        self.emit_box_scalar();
                    }
                    self.push_rooted(Reg::X0);
                }
                self.emit_record_object(fields.len());
                Ok(ValueType::Record(index as u32))
            }
            // Structural literal `record { x: 1; y: 2 }`: the shape
            // is interned so equal shapes share one type.
            Expr::RecordLiteral { fields, .. } => {
                let mut typed = Vec::with_capacity(fields.len());
                for (field_name, value) in fields {
                    let ty = self.expression(value)?;
                    if ty == ValueType::Unit || ty == ValueType::Never {
                        return Err(unsupported(value.span(), "a record field of this type"));
                    }
                    typed.push((field_name.clone(), ty));
                    if is_boxed_scalar(ty) {
                        self.emit_box_scalar();
                    }
                    self.push_rooted(Reg::X0);
                }
                let count = fields.len();
                let index = self.intern_structural_record(typed);
                self.emit_record_object(count);
                Ok(ValueType::Record(index))
            }
            Expr::FieldAccess {
                target,
                field,
                span,
            } => {
                let target_ty = self.expression(target)?;
                let ValueType::Record(index) = target_ty else {
                    return Err(unsupported(*span, "field access on this value"));
                };
                let info = &self.records[index as usize];
                let Some(position) = info
                    .fields
                    .iter()
                    .position(|(field_name, _)| field_name == field)
                else {
                    return Err(unsupported(*span, &format!("field `{field}`")));
                };
                let ty = info.fields[position].1;
                // Every record slot is a heap pointer (M6), so the read goes
                // through the load barrier; the scalar inside its box is
                // then a plain unbarriered load.
                self.emit_gc_load_ptr(Reg::X0, (position * 8) as u32);
                if is_boxed_scalar(ty) {
                    self.emit_unbox_scalar();
                }
                Ok(ty)
            }
            Expr::Call {
                callee,
                arguments,
                span,
            } => {
                if let Expr::Identifier { name, span } = callee.as_ref()
                    && let Some(what) = name.strip_prefix(UNSUPPORTED_PREFIX)
                {
                    return Err(unsupported(*span, what));
                }
                // Curried builtins: the callee is itself a call, so the
                // whole thing reads `f(a)(b)`. The language has no general
                // first-class application in this backend yet, but several
                // builtins are *defined* in curried form, and the x86-64
                // backend recognises them the same way -- by matching the
                // shape rather than by building closures.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: first_args,
                        ..
                    } = callee.as_ref()
                    && first_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && name == "assertResult"
                {
                    return self.emit_assert_result(&first_args[0], &arguments[0], *span);
                }
                // `map(list, f)` -- the same operation as the curried form,
                // spelled the way the evaluator's own builtin takes it.
                if arguments.len() == 2
                    && let Expr::Identifier { name, .. } = callee.as_ref()
                    && name == "map"
                    // The builtin's shape is `map(list, f)`. A *function* first
                    // means this is something else called `map` -- a `Functor`
                    // instance's own `map(f, xs)`, say -- so leave it to the
                    // function resolution below.
                    && self.lambda_argument(&arguments[0]).is_none()
                    && let Some((params, body)) = self.lambda_argument(&arguments[1])
                    && params.len() == 1
                {
                    return self.emit_list_map(&arguments[0], &params[0], &body, *span);
                }
                // Curried `foldLeft(list)(init)(f)` -- which is also what
                // `xs reduce init => r + e` desugars to -- with a lambda
                // literal for f.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: with_initial,
                        arguments: initial_args,
                        ..
                    } = callee.as_ref()
                    && initial_args.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = with_initial.as_ref()
                    && list_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && name == "foldLeft"
                    && let Some((params, body)) = self.lambda_argument(&arguments[0])
                    && params.len() == 2
                {
                    return self.emit_list_fold_left(
                        &list_args[0],
                        &initial_args[0],
                        &params[0],
                        &params[1],
                        &body,
                        *span,
                    );
                }
                // Curried `map(list)(f)`: the list's element type gives the
                // lambda's parameter type, so the body can be compiled straight
                // into the loop. The lambda is either written here or passed in
                // under a name, which is how a higher-order def hands its own
                // function parameter on.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = callee.as_ref()
                    && list_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && name == "map"
                    && let Some((params, body)) = self.lambda_argument(&arguments[0])
                    && params.len() == 1
                {
                    return self.emit_list_map(&list_args[0], &params[0], &body, *span);
                }
                // Curried `cons(head)(tail)` — the evaluator's list
                // prepend builtin.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: head_args,
                        ..
                    } = callee.as_ref()
                    && head_args.len() == 1
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "cons")
                {
                    let head_ty = self.expression(&head_args[0])?;
                    let Some(elem) = list_elem_of(head_ty) else {
                        return Err(unsupported(
                            head_args[0].span(),
                            "a list element of this type",
                        ));
                    };
                    // Box a scalar head so the cons cell holds a pointer.
                    if is_boxed_scalar(head_ty) {
                        self.emit_box_scalar();
                    }
                    self.push_rooted(Reg::X0);
                    let tail_ty = self.expression(&arguments[0])?;
                    if !assignable(tail_ty, ValueType::List(elem)) {
                        return Err(unsupported(arguments[0].span(), "consing onto this value"));
                    }
                    self.emit_cons_cell();
                    return Ok(ValueType::List(elem));
                }
                // A generic enum's constructor: `Some(v)`.
                if let Expr::Identifier { name, .. } = callee.as_ref()
                    && let Some((enum_index, tag, arity)) = self.enum_variant(name)
                {
                    if arity != arguments.len() {
                        return Err(Diagnostic::compile(
                            *span,
                            format!(
                                "{name} carries {arity} field(s) but got {}",
                                arguments.len()
                            ),
                        ));
                    }
                    return self.emit_enum_value(enum_index, tag, arguments, *span);
                }
                // Method-style builtin call `target.method(args)`:
                // dispatch as `method(target, args)`, the same way the
                // evaluator and the x86_64 backend resolve value methods.
                // `dict.show(x)` on a dictionary-bound name: the field names a
                // lambda, so the call is that lambda inlined here.
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref()
                    && let Expr::Identifier { name, .. } = target.as_ref()
                    && let Some(mapping) = self.lookup_dict(name)
                {
                    let Some((_, index)) = mapping.iter().find(|(f, _)| f == field) else {
                        return Err(unsupported(
                            *span,
                            &format!("field `{field}` on this dictionary"),
                        ));
                    };
                    let index = *index;
                    // A function-typed *record* field is called as a method:
                    // `s.to_string()` passes the record itself as the `this`
                    // the lambda declares. A dictionary's field takes only
                    // what the call site writes, so the receiver is prepended
                    // exactly when the arities say it is expected.
                    if self.lambdas[index].0.len() == arguments.len() + 1 {
                        let mut with_receiver = Vec::with_capacity(arguments.len() + 1);
                        with_receiver.push((**target).clone());
                        with_receiver.extend(arguments.iter().cloned());
                        return self.emit_inline_lambda_call(index, &with_receiver, *span);
                    }
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref() {
                    let mut all = Vec::with_capacity(arguments.len() + 1);
                    all.push((**target).clone());
                    all.extend(arguments.iter().cloned());
                    // `xs.foldLeft(init, (acc, x) => ...)`: the builtin's
                    // two-argument method form, compiled as the curried one.
                    if field == "foldLeft"
                        && arguments.len() == 2
                        && let Some((params, body)) = self.lambda_argument(&arguments[1])
                        && params.len() == 2
                    {
                        return self.emit_list_fold_left(
                            target,
                            &arguments[0],
                            &params[0],
                            &params[1],
                            &body,
                            *span,
                        );
                    }
                    // An extension on the receiver's own type wins over a
                    // builtin of the same name: `std.list`'s `.reverse()`
                    // on a list, and `std.result`'s `.contains(x)` on a
                    // `Result`, while a string keeps the builtin.
                    if let Some(key) = self.extension_type_key_of(target)
                        && key != "String"
                    {
                        let mangled = format!("__ext_{key}_{field}");
                        if self.function_exists(&mangled, all.len()) {
                            return self.function_call(&mangled, &all, *span);
                        }
                    }
                    // `s.add(x)` on a set is `Set#add(s, x)`: the bare name
                    // means something else on a list or a map.
                    if field == "add"
                        && all.len() == 2
                        && self.extension_type_key_of(target).as_deref() == Some("Set")
                        && let Some(ty) = self.builtin_call("Set#add", &all, *span)?
                    {
                        return Ok(ty);
                    }
                    if let Some(ty) = self.builtin_call(field, &all, *span)? {
                        return Ok(ty);
                    }
                    // A method that is not a builtin is a function taking the
                    // receiver first -- which is what an extension method on
                    // an enum is left as when its name is also a builtin's
                    // (`Result`'s `getOrElse` and a map's are both spelled
                    // that way, with different arities).
                    if self.function_exists(field, all.len()) {
                        return self.function_call(field, &all, *span);
                    }
                    // An extension method declared on more than one type is
                    // left as a method call by the shared desugar, because a
                    // name alone does not say which extension is meant. The
                    // receiver's type does: `Result`'s `getOrElse` and
                    // `Option`'s are two functions, and this picks between
                    // them the way the checker does.
                    if let Some(key) = self.extension_type_key_of(target) {
                        let mangled = format!("__ext_{key}_{field}");
                        if self.function_exists(&mangled, all.len()) {
                            return self.function_call(&mangled, &all, *span);
                        }
                    }
                    return Err(unsupported(*span, &format!("method `{field}`")));
                }
                // `myFoldLeft(list)(z)(f)`: a def whose body is a chain of
                // lambdas, applied all the way down.
                if let Some(result) = self.curried_generic_call(callee, arguments, *span) {
                    return result;
                }
                // An immediately applied lambda literal, `((x) => x + 1)(3)`.
                if let Expr::Lambda { params, body, .. } = callee.as_ref() {
                    let index = self.intern_lambda(params.clone(), body.as_ref().clone());
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                // `outer(2)(3)` where `outer` is a lambda returning a
                // lambda: bind the inner one the way a `val` would, then
                // apply it. The binding path already knows how to carry the
                // captures (`returned_lambda_binding`); this is the same
                // thing without a name in between.
                if let Expr::Call { .. } = callee.as_ref()
                    && let Some(index) = self.returned_lambda_binding(callee)?
                {
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return Err(unsupported(*span, "calling a non-identifier"));
                };
                // A name bound to a lambda shadows the function table, the
                // same way a local shadows a top-level definition.
                if let Some(index) = self.lookup_lambda(name) {
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                // An alias stands for whatever name it was bound to.
                if let Some(target) = self.lookup_alias(name) {
                    let callee = Expr::Identifier {
                        name: target,
                        span: *span,
                    };
                    return self.expression(&Expr::Call {
                        callee: Box::new(callee),
                        arguments: arguments.clone(),
                        span: *span,
                    });
                }
                // `__enum_shape_named(value, "Variant")` and
                // `__enum_shape_hint(value, id)` are shape aids the shared
                // enum-lowering pass wraps around every construction of a
                // lowered enum. The value itself is a bare `__gc_record`
                // pointer; the marker is the only place its enum is named, so
                // this is where the pointer picks up a type that can be
                // printed. `__enum_shape_hint` carries an id rather than a
                // name and stays transparent.
                if name == "__enum_shape_named"
                    && let [value, Expr::String { value: variant, .. }] = arguments.as_slice()
                {
                    let compiled = self.expression(value)?;
                    if compiled == ValueType::Ptr
                        && let Some(index) = self.lowered_enum_table.owner_of(variant)
                    {
                        return Ok(ValueType::LoweredEnum(index));
                    }
                    return Ok(compiled);
                }
                if (name == "__enum_shape_named" || name == "__enum_shape_hint")
                    && let Some(value) = arguments.first()
                {
                    return self.expression(value);
                }
                // Three map builtins have no free-standing form in the
                // language: the evaluator rejects `get(m, k)` as an undefined
                // variable, and only `Map#get(m, k)` and `m.get(k)` exist.
                // The method form reaches `builtin_call` with the same bare
                // name, so the two are told apart here -- by the callee being
                // a plain identifier -- rather than inside the dispatch.
                if matches!(name.as_str(), "get" | "containsKey" | "containsValue")
                    && !self.function_exists(name, arguments.len())
                {
                    return Err(Diagnostic::compile(
                        *span,
                        format!("undefined variable `{name}`"),
                    ));
                }
                // Builtins first, mirroring the x86_64 backend's dispatch.
                if let Some(ty) = self.builtin_call(name, arguments, *span)? {
                    return Ok(ty);
                }
                self.function_call(name, arguments, *span)
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                span,
            } => {
                let Some(else_branch) = else_branch else {
                    return Err(unsupported(*span, "if without else as an expression"));
                };
                // A condition settled while compiling takes only its own
                // branch. The other one is unreachable for *this*
                // specialisation, and compiling it anyway is what refuses a
                // generic helper written as `if (isEmpty(xs)) xs else
                // <something about head(xs)>` when it is called with `[]`.
                if let Some(taken) = self.static_condition(condition) {
                    return self.expression(if taken { then_branch } else { else_branch });
                }
                let condition_ty = self.expression(condition)?;
                if condition_ty != ValueType::Bool {
                    return Err(unsupported(condition.span(), "a non-Bool condition"));
                }
                let else_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(else_label, BranchKind::CompareZero(Reg::X0));
                // Whether this join is a nullable has to be decided *before*
                // either branch is compiled: a branch yielding a bare scalar
                // boxes on its way out so the join is one word either way, and
                // once its code is emitted there is no going back. So both
                // branches are predicted here, and the decision is checked
                // against what they actually turn out to be below.
                let predicted = match (
                    self.static_type_under(then_branch, &mut Vec::new(), 0),
                    self.static_type_under(else_branch, &mut Vec::new(), 0),
                ) {
                    (Some(then_ty), Some(else_ty)) => self.merge_types(then_ty, else_ty),
                    _ => None,
                };
                let nullable_join = matches!(predicted, Some(ValueType::Nullable(_)));
                let then_ty = self.expression(then_branch)?;
                let boxed_then = nullable_join && is_boxed_scalar(then_ty);
                if boxed_then {
                    self.emit_box_scalar();
                }
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(else_label);
                let else_ty = self.expression(else_branch)?;
                let boxed_else = nullable_join && is_boxed_scalar(else_ty);
                if boxed_else {
                    self.emit_box_scalar();
                }
                self.asm.bind(end_label);
                let merged = self
                    .merge_types(then_ty, else_ty)
                    .ok_or_else(|| unsupported(*span, "if branches with different types"))?;
                // The prediction has to have been right about the boxing, or
                // the value and its type disagree: a nullable holding an
                // unboxed scalar gets dereferenced as a pointer at the far end,
                // and an unboxed type holding a box reads the box's address as
                // the value. Neither is something to compile, so where the
                // inference could not see the join coming, say so.
                let boxing_matches = if matches!(merged, ValueType::Nullable(_)) {
                    (!is_boxed_scalar(then_ty) || boxed_then)
                        && (!is_boxed_scalar(else_ty) || boxed_else)
                } else {
                    !boxed_then && !boxed_else
                };
                if !boxing_matches {
                    return Err(unsupported(
                        *span,
                        "an if whose branches join as a nullable the inference could not predict",
                    ));
                }
                Ok(merged)
            }
            // A block in expression position: statements, then the
            // value of the final expression (the enum lowering leans
            // on this shape heavily).
            Expr::Block { expressions, .. } => {
                let Some((last, init)) = expressions.split_last() else {
                    self.asm.mov_imm64(Reg::X0, 0);
                    return Ok(ValueType::Unit);
                };
                self.push_binding_scopes();
                self.scope_root_counts.push(0);
                for expression in init {
                    self.statement(expression)?;
                }
                let ty = self.expression(last)?;
                self.pop_binding_scopes();
                // The block's value is already in x0 and nothing allocates
                // between here and its use, so dropping the block's roots
                // now is safe (and the slots themselves are dead).
                let roots = self.scope_root_counts.pop().expect("emitter root scope");
                self.drop_frame_roots(roots);
                Ok(ty)
            }
            other => Err(unsupported(other.span(), "this expression")),
        }
    }

    /// One `#{...}` interpolation part, leaving a `Str` value in x0.
    /// A literal segment interns directly; a hole is evaluated and
    /// converted to `Str` (`Int`/`Bool` supported for now — a nested
    /// interpolation or enum/record hole is deferred, matching the
    /// x86_64 backend's own incremental history).
    fn emit_string_part(&mut self, part: &StringPart) -> Result<(), Diagnostic> {
        match part {
            StringPart::Literal(text) => {
                let offset = self.asm.intern_string_object(text);
                self.asm.load_rodata_address(Reg::X0, offset);
                self.emit_heap_string_copy();
                Ok(())
            }
            StringPart::Interpolation(hole) => {
                if let Some(number) = self.static_double_of(hole) {
                    let offset = self.asm.intern_string_object(&format_double(number));
                    self.asm.load_rodata_address(Reg::X0, offset);
                    self.emit_heap_string_copy();
                    return Ok(());
                }
                let ty = self.expression(hole)?;
                self.emit_value_to_str(ty, "string interpolation of", hole.span())?;
                Ok(())
            }
        }
    }

    /// `FileOutput#write`/`FileOutput#append`(path, content): x0 is
    /// the NUL-terminated path and the content object is rooted
    /// on the stack. Opens with
    /// `O_WRONLY|O_CREAT|` (`O_TRUNC` or `O_APPEND`), writes the
    /// content bytes, then closes -- aborting with a source-located
    /// message on any syscall failure (M14, issue #538).
    fn emit_file_write(&mut self, append: bool) {
        let flags = if append {
            O_WRONLY | O_CREAT | O_APPEND
        } else {
            O_WRONLY | O_CREAT | O_TRUNC
        };
        self.asm.mov_imm64(Reg::X1, flags);
        self.asm.mov_imm64(Reg::X2, DEFAULT_FILE_MODE);
        self.emit_path_syscall(SYS_OPEN, &[Reg::X0]);
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileOutput#write failed to open file\n");
        self.asm.mov_reg(Reg::X3, Reg::X0); // fd
        self.pop_rooted(Reg::X4); // content object

        self.asm.mov_reg(Reg::X0, Reg::X4);
        if !self.emit_gen_string_write(Reg::X3) {
            self.asm.ldr_imm(Reg::X2, Reg::X4, 0); // content len
            self.asm.add_reg_imm(Reg::X1, Reg::X4, 8); // content bytes
            self.asm.mov_reg(Reg::X0, Reg::X3); // fd
            self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
            self.asm.svc_0x80();
        }
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileOutput#write failed to write file\n");

        self.asm.mov_reg(Reg::X0, Reg::X3); // fd
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_CLOSE));
        self.emit_gen_native_syscall();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileOutput#write failed to close file\n");

        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `FileInput#all`(path): opens the NUL-terminated path in x0 with
    /// `O_RDONLY` and reads up to `READ_CAP` bytes
    /// into a scratch heap buffer, closes, then copies exactly the
    /// bytes actually read into a fresh, exact-size string object
    /// (M14, issue #538). Every value that must survive an
    /// `emit_alloc` call is pushed/popped explicitly rather than kept
    /// resident in a register, since `emit_alloc` unconditionally
    /// clobbers x6 and only preserves x0-x5 across its heap-grow
    /// path -- the same lesson #563's bug taught for `trim`.
    fn emit_file_read_all(&mut self) {
        self.asm.mov_imm64(Reg::X1, O_RDONLY);
        self.asm.mov_imm64(Reg::X2, 0);
        self.emit_path_syscall(SYS_OPEN, &[Reg::X0]);
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileInput#all failed to open file\n");
        self.emit_read_fd_to_string(true);
    }

    /// Read the descriptor in x0 into a fresh string, returned in x0.
    /// Close owned file descriptors and leave standard input open.
    fn emit_read_fd_to_string(&mut self, close_fd: bool) {
        const READ_CAP: u64 = 1_048_576;
        if self.gc_gen.is_some() {
            self.emit_generational_read_fd_to_string(READ_CAP, close_fd);
            return;
        }

        self.asm.push(Reg::X0); // fd

        // A megabyte is too big for the machine stack, so the read buffer is
        // a real GC object (a header + RAW_BYTES payload the sweep can walk)
        // shaped like a string: length slot at [x5], bytes from [x5 + 8].
        self.asm.mov_imm64(Reg::X2, READ_CAP);
        self.emit_alloc_raw_string(Reg::X2); // x5 = buffer
        self.asm.pop(Reg::X3); // fd

        self.asm.mov_reg(Reg::X0, Reg::X3);
        self.asm.add_reg_imm(Reg::X1, Reg::X5, 8);
        self.asm.mov_imm64(Reg::X2, READ_CAP);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_READ));
        self.asm.svc_0x80();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileInput#all failed to read file\n");
        // x0 = bytes actually read
        self.asm.push(Reg::X0); // bytes_read
        self.asm.push(Reg::X5); // scratch buffer ptr
        if close_fd {
            self.asm.mov_reg(Reg::X0, Reg::X3);
            self.asm.mov_imm64(Reg::X16, u64::from(SYS_CLOSE));
            self.asm.svc_0x80();
            self.asm
                .emit_abort_if_syscall_failed(b"klassic: FileInput#all failed to close file\n");
        }
        self.asm.pop(Reg::X5); // scratch buffer ptr
        self.asm.pop(Reg::X2); // bytes_read (content length)

        // The buffer is a heap object waiting across the result's
        // allocation, so its stack slot is a root for that window.
        self.push_rooted(Reg::X5); // read buffer
        self.asm.push(Reg::X2); // bytes_read
        self.emit_alloc_raw_string(Reg::X2); // x5 = result object
        self.asm.pop(Reg::X2); // bytes_read
        self.pop_rooted(Reg::X6); // read buffer

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `FileOutput#delete`(path): unlinks the NUL-terminated path
    /// (rodata, `path_offset`). Tolerates a missing file (`ENOENT`,
    /// errno 2) as success, matching the evaluator's
    /// `std::io::ErrorKind::NotFound` leniency; any other failure
    /// aborts with a source-located message (M14, issue #538).
    fn emit_file_delete(&mut self) {
        const ENOENT: u32 = 2;
        self.emit_path_syscall(SYS_UNLINK, &[Reg::X0]);
        let ok = self.asm.new_label();
        self.asm.branch(ok, BranchKind::Conditional(Cond::Cc));
        self.asm.cmp_imm(Reg::X0, ENOENT);
        self.asm.branch(ok, BranchKind::Conditional(Cond::Eq));
        self.emit_fatal_output(b"klassic: FileOutput#delete failed\n");
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#mkdir`(path): mkdir syscall on the NUL-terminated path
    /// (rodata, `path_offset`) with mode `0o755`. Aborts with a
    /// source-located message on any failure, matching the
    /// evaluator's `fs::create_dir` (which errors on an
    /// already-existing path) (M15, issue #538).
    fn emit_dir_mkdir(&mut self) {
        self.asm.mov_imm64(Reg::X1, DEFAULT_DIR_MODE);
        self.emit_path_syscall(SYS_MKDIR, &[Reg::X0]);
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: Dir#mkdir failed\n");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#mkdirs` per-prefix step: mkdir syscall on the
    /// NUL-terminated path (rodata, `path_offset`), tolerating
    /// `EEXIST` (errno 17) as success -- an intermediate or final
    /// directory may already exist, matching the evaluator's
    /// `fs::create_dir_all` leniency. Aborts with a source-located
    /// message on any other failure. Does not set a return value;
    /// callers run this once per `/`-separated prefix and set the
    /// `Unit` result after the last one (M15, issue #538).
    fn emit_dir_mkdir_tolerating_eexist(&mut self) {
        const EEXIST: u32 = 17;
        self.asm.mov_imm64(Reg::X1, DEFAULT_DIR_MODE);
        self.emit_path_syscall(SYS_MKDIR, &[Reg::X0]);
        let ok = self.asm.new_label();
        self.asm.branch(ok, BranchKind::Conditional(Cond::Cc));
        self.asm.cmp_imm(Reg::X0, EEXIST);
        self.asm.branch(ok, BranchKind::Conditional(Cond::Eq));
        self.emit_fatal_output(b"klassic: Dir#mkdirs failed\n");
        self.asm.bind(ok);
    }

    /// `Dir#delete`(path): rmdir syscall on the NUL-terminated path
    /// (rodata, `path_offset`). Aborts with a source-located message
    /// on any failure, matching the evaluator's `fs::remove_dir`
    /// (errors on a non-empty or missing directory) (M15, issue
    /// #538).
    fn emit_dir_delete(&mut self) {
        self.emit_path_syscall(SYS_RMDIR, &[Reg::X0]);
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: Dir#delete failed\n");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#isDirectory`(path): `fstatat64(AT_FDCWD, path, &buf, 0)`
    /// then tests whether `buf.st_mode`'s file-type bits equal
    /// `S_IFDIR`. Darwin's `stat64` places `st_mode` as a 2-byte
    /// halfword at offset 4 (not 8 bytes at offset 24 like Linux); the
    /// 144-byte buffer is a fresh bump-heap allocation per call (no
    /// GC exists yet on this backend to worry about tracing raw stat
    /// bytes as pointers -- directory checks are not hot-path enough
    /// to justify a reusable scratch slot). Shifts `st_mode` right by
    /// 12 bits to compare only the file-type nibble against `S_IFDIR
    /// >> 12` rather than emitting an `AND`-immediate (Darwin's
    /// `S_IFMT` bitmask encoding is annoying to construct; a value
    /// with a clean high nibble and zero low bits is bit-identical to
    /// its own top bits after this shift). A failed stat (e.g. a
    /// missing path) reports `false` rather than aborting, matching
    /// the evaluator's `Path::is_dir()` (M15, issue #538).
    /// Whether the path in x0 stats to a file of the given type, where the
    /// type is `st_mode >> 12` -- `S_IFDIR_SHIFTED` for a directory,
    /// `S_IFREG_SHIFTED` for a regular file. A path that does not stat at all
    /// answers false, which is what the evaluator's `is_dir`/`is_file` do.
    fn emit_dir_stat_mode_is(&mut self, kind: u32) {
        const STAT_BUF_SIZE: u64 = 144;

        self.asm.mov_reg(Reg::X7, Reg::X0); // the path, past the buffer setup

        // A transient syscall buffer, so it lives on the machine stack, not
        // in the GC heap: the collector's sweep walks a region block by
        // block through object headers, and a raw header-less block would
        // desynchronise that walk.
        self.asm.sub_sp_imm(STAT_BUF_SIZE as u32);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        self.asm.mov_imm64(Reg::X0, AT_FDCWD as u64);
        self.asm.mov_reg(Reg::X1, Reg::X7);
        self.asm.mov_reg(Reg::X2, Reg::X6);
        self.asm.mov_imm64(Reg::X3, 0);
        self.emit_path_syscall(SYS_FSTATAT64, &[Reg::X1]);

        let success = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.branch(success, BranchKind::Conditional(Cond::Cc));
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(success);
        self.asm.ldrh_imm(Reg::X0, Reg::X6, 4);
        self.asm.lsr_imm(Reg::X0, Reg::X0, 12);
        self.asm.cmp_imm(Reg::X0, kind);
        self.asm.cset(Reg::X0, Cond::Eq);
        self.asm.bind(done);
        self.asm.add_sp_imm(STAT_BUF_SIZE as u32);
    }

    /// `Dir#move`(source, target): rename syscall on the two
    /// NUL-terminated paths (rodata, `source_offset`/`target_offset`).
    /// Aborts with a source-located message on any failure, matching
    /// the evaluator's `fs::rename` (M15, issue #538).
    fn emit_dir_move(&mut self) {
        self.emit_path_syscall(SYS_RENAME, &[Reg::X0, Reg::X1]);
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: Dir#move failed\n");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Environment#exists`(key): walks the NUL-terminated `envp`
    /// array (x23, captured from dyld's `LC_MAIN` entry) looking for
    /// an entry whose `"KEY="` prefix matches `key`. Each `envp`
    /// entry is a NUL-terminated C string `"KEY=VALUE"`; a match
    /// means the first `key.len()` bytes equal `key` and the very
    /// next byte is `'='` (so `"FOO"` doesn't spuriously match an
    /// entry for `"FOOBAR"`), matching the evaluator's
    /// `env::var_os(key).is_some()` (M16, issue #538).
    /// Find the environment entry whose name is the `x10` bytes at `x9`,
    /// leaving a pointer to the byte after its `=` in x0, or 0 when there is
    /// no such variable.
    ///
    /// The key comes in as a pointer and a length rather than as text, so a
    /// name computed at run time -- `env_or(name)` reading its own parameter --
    /// searches the same way a literal one does.
    fn emit_environment_lookup(&mut self) {
        self.asm.mov_reg(Reg::X6, Reg::X23); // envp cursor
        self.asm.mov_reg(Reg::X4, Reg::X9); // key bytes, kept for each entry
        self.asm.mov_reg(Reg::X5, Reg::X10); // key length
        let loop_start = self.asm.new_label();
        let try_match = self.asm.new_label();
        let check_equals = self.asm.new_label();
        let advance_entry = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        let done = self.asm.new_label();

        self.asm.bind(loop_start);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 0); // entry ptr
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X7));
        self.asm.mov_reg(Reg::X8, Reg::X7); // entry byte cursor
        self.asm.mov_reg(Reg::X9, Reg::X4); // key byte cursor
        self.asm.mov_reg(Reg::X10, Reg::X5); // remaining length

        self.asm.bind(try_match);
        self.asm
            .branch(check_equals, BranchKind::CompareZero(Reg::X10));
        self.asm.ldrb_post_increment(Reg::X11, Reg::X8);
        self.asm.ldrb_post_increment(Reg::X12, Reg::X9);
        self.asm.cmp_reg(Reg::X11, Reg::X12);
        self.asm
            .branch(advance_entry, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(try_match, BranchKind::Unconditional);

        self.asm.bind(check_equals);
        self.asm.ldrb(Reg::X11, Reg::X8); // peek, no advance
        self.asm.cmp_imm(Reg::X11, u32::from(b'='));
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));

        self.asm.bind(advance_entry);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // next envp slot
        self.asm.branch(loop_start, BranchKind::Unconditional);

        self.asm.bind(found);
        // x8 points at the `=`; the value starts after it.
        self.asm.add_reg_imm(Reg::X0, Reg::X8, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// Leave the key of an `Environment#*` call in x9 (bytes) and x10 (length),
    /// whether it is written at the call site or computed.
    fn emit_environment_key(&mut self, key: &Expr) -> Result<(), Diagnostic> {
        if let Expr::String { value, span } = key {
            if value.contains("#{") {
                return Err(unsupported(*span, "string interpolation"));
            }
            let offset = self.asm.intern_rodata(value.as_bytes());
            self.asm.load_rodata_address(Reg::X9, offset);
            self.asm.mov_imm64(Reg::X10, value.len() as u64);
            return Ok(());
        }
        if self.expression(key)? != ValueType::Str {
            return Err(unsupported(
                key.span(),
                "an environment variable name that is not a string",
            ));
        }
        self.asm.ldr_imm(Reg::X10, Reg::X0, 0); // length
        self.asm.add_reg_imm(Reg::X9, Reg::X0, 8); // bytes
        Ok(())
    }

    /// `Time#nowMillis`(): `gettimeofday(&buf, NULL, NULL)` (all
    /// three arguments -- see the `SYS_GETTIMEOFDAY` doc comment for
    /// why the third one, previously omitted, is believed to be the
    /// actual cause of this builtin's prior real-hardware crash) into
    /// a fresh 16-byte bump-heap buffer laid out as Darwin's actual
    /// `struct timeval` (`tv_sec: i64` at offset 0, `tv_usec: i32` at
    /// offset 8 followed by 4 bytes of padding -- read with a 32-bit
    /// load so the result never depends on those padding bytes being
    /// zero), then computes `tv_sec*1000 + tv_usec/1000` (M16, issue
    /// #538 / #570).
    fn emit_time_now_millis(&mut self) {
        // Transient syscall scratch: the machine stack, not the GC heap
        // (see emit_dir_is_directory).
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        self.asm.mov_reg(Reg::X0, Reg::X6);
        self.asm.mov_imm64(Reg::X1, 0); // tzp = NULL
        self.asm.mov_imm64(Reg::X2, 0); // mach_absolute_time = NULL
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_GETTIMEOFDAY));
        self.asm.svc_0x80();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: Time#nowMillis failed\n");

        self.asm.ldr_imm(Reg::X0, Reg::X6, 0); // tv_sec
        self.asm.ldr_imm32(Reg::X1, Reg::X6, 8); // tv_usec (32-bit field)
        self.asm.mov_imm64(Reg::X2, 1000);
        self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X2); // tv_sec * 1000
        self.asm.sdiv_reg(Reg::X1, Reg::X1, Reg::X2); // tv_usec / 1000
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.add_sp_imm(16);
    }

    fn binary(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        // Short-circuit logic first: rhs must not evaluate eagerly.
        if matches!(op, BinaryOp::LogicalAnd | BinaryOp::LogicalOr) {
            let lhs_ty = self.expression(lhs)?;
            let end_label = self.asm.new_label();
            match op {
                BinaryOp::LogicalAnd => {
                    self.asm.branch(end_label, BranchKind::CompareZero(Reg::X0))
                }
                _ => self
                    .asm
                    .branch(end_label, BranchKind::CompareNonZero(Reg::X0)),
            }
            let rhs_ty = self.expression(rhs)?;
            self.asm.bind(end_label);
            if lhs_ty != ValueType::Bool || rhs_ty != ValueType::Bool {
                return Err(unsupported(span, "logical operator on non-Bool operands"));
            }
            return Ok(ValueType::Bool);
        }

        let mut lhs_ty = self.expression(lhs)?;
        // A heap-reference left operand (a string being concatenated, a
        // collection being compared) waits while the right operand is
        // evaluated, which can allocate -- root its slot for that window.
        let root_lhs = is_heap_pointer(lhs_ty);
        if root_lhs {
            self.push_rooted(Reg::X0);
        } else {
            self.asm.push(Reg::X0);
        }
        let mut rhs_ty = self.expression(rhs)?;
        // `"n=" + 42` and `"ok=" + true`: appending to a string converts the
        // right operand, the way the evaluator and the x86-64 backend do. The
        // conversion allocates, so it happens while the left operand is still
        // parked as a root, before it is taken back.
        if lhs_ty == ValueType::Str && op == BinaryOp::Add && rhs_ty != ValueType::Str {
            match rhs_ty {
                ValueType::Int => {
                    self.emit_int_to_str();
                    rhs_ty = ValueType::Str;
                }
                ValueType::Bool => {
                    self.emit_bool_to_str();
                    rhs_ty = ValueType::Str;
                }
                ValueType::List(elem) => {
                    self.emit_list_to_str(elem, "[", "]", rhs.span())?;
                    rhs_ty = ValueType::Str;
                }
                ValueType::Set(elem) => {
                    self.emit_list_to_str(elem, "%(", ")", rhs.span())?;
                    rhs_ty = ValueType::Str;
                }
                ValueType::EmptyList => {
                    let offset = self.asm.intern_string_object("[]");
                    self.asm.load_rodata_address(Reg::X0, offset);
                    self.emit_heap_string_copy();
                    rhs_ty = ValueType::Str;
                }
                ValueType::EmptySet => {
                    let offset = self.asm.intern_string_object("%()");
                    self.asm.load_rodata_address(Reg::X0, offset);
                    self.emit_heap_string_copy();
                    rhs_ty = ValueType::Str;
                }
                // A value that may not be there appends as the word `null`
                // when it is not, and as itself when it is -- which is what
                // reading a map entry's value into a message does.
                ValueType::Nullable(elem) => {
                    let null_label = self.asm.new_label();
                    let end_label = self.asm.new_label();
                    self.asm
                        .branch(null_label, BranchKind::CompareZero(Reg::X0));
                    if is_boxed_scalar(elem_value_type(elem)) {
                        self.emit_unbox_scalar();
                    }
                    match elem {
                        ListElem::Int => self.emit_int_to_str(),
                        ListElem::Bool => self.emit_bool_to_str(),
                        ListElem::Str => self.emit_heap_string_copy(),
                        _ => {
                            return Err(unsupported(rhs.span(), "appending a value of this type"));
                        }
                    }
                    self.asm.branch(end_label, BranchKind::Unconditional);
                    self.asm.bind(null_label);
                    let offset = self.asm.intern_string_object("null");
                    self.asm.load_rodata_address(Reg::X0, offset);
                    self.emit_heap_string_copy();
                    self.asm.bind(end_label);
                    rhs_ty = ValueType::Str;
                }
                _ => return Err(unsupported(rhs.span(), "appending a value of this type")),
            }
        }
        self.asm.mov_reg(Reg::X1, Reg::X0);
        if root_lhs {
            self.pop_rooted(Reg::X0);
        } else {
            self.asm.pop(Reg::X0);
        }
        // A value that may be null, used as the value it is: `Map#get` answers
        // one, and `std.map`'s `mapValues` and `filterValues` do arithmetic on
        // the result. It arrives boxed, so unboxing it is what makes the two
        // sides the same type. A genuinely null operand would fault here
        // rather than being read as zero, which is the same bargain the other
        // backend already makes.
        if !matches!(op, BinaryOp::Equal | BinaryOp::NotEqual) {
            if let ValueType::Nullable(elem) = lhs_ty
                && is_boxed_scalar(elem_value_type(elem))
                && rhs_ty == elem_value_type(elem)
            {
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                lhs_ty = elem_value_type(elem);
            }
            if let ValueType::Nullable(elem) = rhs_ty
                && is_boxed_scalar(elem_value_type(elem))
                && lhs_ty == elem_value_type(elem)
            {
                self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
                rhs_ty = elem_value_type(elem);
            }
        }
        // Asking whether a heap reference is `null` compares a pointer with
        // nothing, so the two sides are different types by construction.
        let comparing_with_null = matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && ((lhs_ty == ValueType::Null && is_heap_pointer(rhs_ty))
                || (rhs_ty == ValueType::Null && is_heap_pointer(lhs_ty)));
        if lhs_ty != rhs_ty && !comparing_with_null {
            return Err(unsupported(span, "mixed operand types"));
        }
        if comparing_with_null {
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.cset(
                Reg::X0,
                if op == BinaryOp::Equal {
                    Cond::Eq
                } else {
                    Cond::Ne
                },
            );
            return Ok(ValueType::Bool);
        }
        if lhs_ty == ValueType::Str {
            return match op {
                BinaryOp::Add => {
                    self.emit_str_concat();
                    Ok(ValueType::Str)
                }
                BinaryOp::Equal => {
                    self.emit_str_eq();
                    Ok(ValueType::Bool)
                }
                BinaryOp::NotEqual => {
                    self.emit_str_eq();
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Eq);
                    Ok(ValueType::Bool)
                }
                BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual => {
                    // 0 / 1 / 2 for less / equal / greater, then one
                    // unsigned compare against 1 answers the operator.
                    self.emit_str_order();
                    self.asm.cmp_imm(Reg::X0, 1);
                    self.asm.cset(
                        Reg::X0,
                        match op {
                            BinaryOp::Less => Cond::Cc,
                            BinaryOp::LessEqual => Cond::Ls,
                            BinaryOp::Greater => Cond::Hi,
                            _ => Cond::Hs,
                        },
                    );
                    Ok(ValueType::Bool)
                }
                _ => Err(unsupported(span, "this string operator")),
            };
        }
        if lhs_ty == ValueType::Double {
            // Both operands are raw double bits in x0 / x1; move them
            // into d0 / d1 for the FP unit. IEEE division by zero is
            // defined (it yields an infinity), so no zero guard.
            self.asm.fmov_d_from_x(0, Reg::X0);
            self.asm.fmov_d_from_x(1, Reg::X1);
            return match op {
                BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide => {
                    match op {
                        BinaryOp::Add => self.asm.fadd_d(0, 0, 1),
                        BinaryOp::Subtract => self.asm.fsub_d(0, 0, 1),
                        BinaryOp::Multiply => self.asm.fmul_d(0, 0, 1),
                        _ => self.asm.fdiv_d(0, 0, 1),
                    }
                    self.asm.fmov_x_from_d(Reg::X0, 0);
                    Ok(ValueType::Double)
                }
                BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
                | BinaryOp::Equal
                | BinaryOp::NotEqual => {
                    let cond = match op {
                        BinaryOp::Less => Cond::Mi,
                        BinaryOp::LessEqual => Cond::Ls,
                        BinaryOp::Greater => Cond::Gt,
                        BinaryOp::GreaterEqual => Cond::Ge,
                        BinaryOp::Equal => Cond::Eq,
                        _ => Cond::Ne,
                    };
                    self.asm.fcmp_d(0, 1);
                    self.asm.cset(Reg::X0, cond);
                    Ok(ValueType::Bool)
                }
                _ => Err(unsupported(span, "this double operator")),
            };
        }
        match op {
            BinaryOp::Add
            | BinaryOp::Subtract
            | BinaryOp::Multiply
            | BinaryOp::Divide
            | BinaryOp::Long(_)
            | BinaryOp::ULong(_) => {
                if lhs_ty != ValueType::Int {
                    return Err(unsupported(span, "arithmetic on non-Int operands"));
                }
                self.emit_int_arithmetic(op);
                Ok(ValueType::Int)
            }
            BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor if lhs_ty == ValueType::Int => {
                match op {
                    BinaryOp::BitAnd => self.asm.and_reg(Reg::X0, Reg::X0, Reg::X1),
                    BinaryOp::BitOr => self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X1),
                    _ => self.asm.eor_reg(Reg::X0, Reg::X0, Reg::X1),
                }
                Ok(ValueType::Int)
            }
            BinaryOp::Less | BinaryOp::LessEqual | BinaryOp::Greater | BinaryOp::GreaterEqual => {
                if lhs_ty != ValueType::Int {
                    return Err(unsupported(span, "comparison on non-Int operands"));
                }
                let cond = match op {
                    BinaryOp::Less => Cond::Lt,
                    BinaryOp::LessEqual => Cond::Le,
                    BinaryOp::Greater => Cond::Gt,
                    _ => Cond::Ge,
                };
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.cset(Reg::X0, cond);
                Ok(ValueType::Bool)
            }
            BinaryOp::Equal | BinaryOp::NotEqual => {
                // Two collections are equal when their *contents* are, which
                // is what the evaluator says and what `assertResult([1 2 3])(xs)`
                // in the sample programs relies on. Comparing the pointers
                // would call two separately built lists different.
                if let ValueType::List(elem) | ValueType::Set(elem) = lhs_ty {
                    self.emit_list_eq(elem, span)?;
                    if op == BinaryOp::NotEqual {
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm.cset(Reg::X0, Cond::Eq);
                    }
                    return Ok(ValueType::Bool);
                }
                // The same holds for any other heap value: two separately
                // built `Sm(1)`s are one value, and a nullary variant has
                // nothing that *could* differ, so comparing the pointers
                // called both of them unequal. `gc_deep_equal` is what x86-64
                // has always used here.
                // A map is a chain of two-slot entries, and its equality is
                // insertion-ordered (`%[1: 2 3: 4] == %[3: 4 1: 2]` is false
                // in the evaluator), so the structural walk is exactly right
                // for one.
                if matches!(
                    lhs_ty,
                    ValueType::LoweredEnum(_)
                        | ValueType::Enum(_)
                        | ValueType::Record(_)
                        | ValueType::Map(..)
                        | ValueType::Ptr
                ) {
                    let deep_equal = self.gc_deep_equal_label();
                    self.asm.mov_reg(Reg::X5, Reg::X0);
                    self.asm.mov_reg(Reg::X4, Reg::X1);
                    self.asm.branch(deep_equal, BranchKind::Link);
                    if op == BinaryOp::NotEqual {
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm.cset(Reg::X0, Cond::Eq);
                    }
                    return Ok(ValueType::Bool);
                }
                let cond = if op == BinaryOp::Equal {
                    Cond::Eq
                } else {
                    Cond::Ne
                };
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.cset(Reg::X0, cond);
                Ok(ValueType::Bool)
            }
            _ => Err(unsupported(span, "this binary operator")),
        }
    }

    /// `x0 op x1` into x0, reporting a result outside the range the operator
    /// names instead of wrapping. An `Int` lives in the full register, so its
    /// operations are done in 64 bits, where they cannot overflow, and only
    /// the result is checked. Clobbers x2.
    fn emit_int_arithmetic(&mut self, op: BinaryOp) {
        let (x0, x1, x2) = (Reg::X0, Reg::X1, Reg::X2);
        if matches!(
            op,
            BinaryOp::Divide | BinaryOp::Long(ArithOp::Divide) | BinaryOp::ULong(ArithOp::Divide)
        ) {
            // The instruction answers 0 for a division by zero.
            let ok_label = self.asm.new_label();
            self.asm.branch(ok_label, BranchKind::CompareNonZero(x1));
            self.emit_fatal_output(b"klassic: division by zero\n");
            self.asm.bind(ok_label);
        }
        match op {
            BinaryOp::Add => self.asm.add_reg(x0, x0, x1),
            BinaryOp::Subtract => self.asm.sub_reg(x0, x0, x1),
            BinaryOp::Multiply => self.asm.mul_reg(x0, x0, x1),
            BinaryOp::Long(op) => {
                match op {
                    ArithOp::Add => {
                        self.asm.adds_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Vc);
                    }
                    ArithOp::Subtract => {
                        self.asm.subs_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Vc);
                    }
                    ArithOp::Multiply => {
                        // In range when the high half is the low one's sign.
                        self.asm.smulh_reg(x2, x0, x1);
                        self.asm.mul_reg(x0, x0, x1);
                        self.asm.cmp_reg_sign_of(x2, x0);
                        self.emit_overflow_unless(Cond::Eq);
                    }
                    ArithOp::Divide => {
                        // Only i64::MIN / -1 leaves the range, where the
                        // instruction answers i64::MIN.
                        let ok = self.asm.new_label();
                        self.asm.mov_imm64(x2, u64::MAX);
                        self.asm.cmp_reg(x1, x2);
                        self.asm.branch(ok, BranchKind::Conditional(Cond::Ne));
                        self.asm.mov_imm64(x2, i64::MIN as u64);
                        self.asm.cmp_reg(x0, x2);
                        self.emit_overflow_unless(Cond::Ne);
                        self.asm.bind(ok);
                        self.asm.sdiv_reg(x0, x0, x1);
                    }
                }
                return;
            }
            BinaryOp::ULong(op) => {
                match op {
                    ArithOp::Add => {
                        self.asm.adds_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Cc);
                    }
                    ArithOp::Subtract => {
                        self.asm.subs_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Hs);
                    }
                    ArithOp::Multiply => {
                        self.asm.umulh_reg(x2, x0, x1);
                        self.asm.mul_reg(x0, x0, x1);
                        self.asm.cmp_imm(x2, 0);
                        self.emit_overflow_unless(Cond::Eq);
                    }
                    ArithOp::Divide => self.asm.udiv_reg(x0, x0, x1),
                }
                return;
            }
            _ => self.asm.sdiv_reg(x0, x0, x1),
        }
        self.emit_int_range_check();
    }

    /// Report an x0 outside the range of `Int`. Clobbers x2.
    fn emit_int_range_check(&mut self) {
        self.asm.sxtw_reg(Reg::X2, Reg::X0);
        self.asm.cmp_reg(Reg::X2, Reg::X0);
        self.emit_overflow_unless(Cond::Eq);
    }

    /// Stop the program with `integer overflow` unless `cond` holds. The
    /// report itself is emitted once, out of line.
    fn emit_overflow_unless(&mut self, cond: Cond) {
        let overflow = match self.integer_overflow_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.integer_overflow_label = Some(label);
                label
            }
        };
        let ok = self.asm.new_label();
        self.asm.branch(ok, BranchKind::Conditional(cond));
        self.asm.branch(overflow, BranchKind::Unconditional);
        self.asm.bind(ok);
    }

    /// The Double whose bits are in x0 as an integer in x0, rounded the way
    /// `name` says. NaN and values outside the result type report an
    /// overflow. Clobbers x2, d0 and d1.
    fn emit_double_to_int(&mut self, name: &str) {
        self.asm.fmov_d_from_x(0, Reg::X0);
        match name {
            "ceil" => self.asm.frintp_d(0, 0),
            "round" => self.asm.frinta_d(0, 0),
            _ => self.asm.frintz_d(0, 0),
        }
        // The conversion saturates, and gives 0 for NaN; converting back
        // shows either, except that 2^63 looks right after saturating to
        // i64::MAX, which no Double is.
        self.asm.fcvtzs_x_from_d(Reg::X0, 0);
        self.asm.scvtf_d_from_x(1, Reg::X0);
        self.asm.fcmp_d(0, 1);
        self.emit_overflow_unless(Cond::Eq);
        if name == "__float64ToInt64" {
            self.asm.mov_imm64(Reg::X2, i64::MAX as u64);
            self.asm.cmp_reg(Reg::X0, Reg::X2);
            self.emit_overflow_unless(Cond::Ne);
        } else {
            self.emit_int_range_check();
        }
    }

    /// `assertResult(expected)(actual)`: the test-program assertion. Equal
    /// values yield Unit; unequal ones abort with the evaluator's message
    /// prefix on stderr, which is what the sample programs rely on to fail
    /// loudly rather than print a wrong answer.
    ///
    /// The comparison reuses the ordinary `==` path, so it inherits its type
    /// checking and its per-type semantics (byte-wise for strings, value for
    /// scalars) instead of duplicating them.
    fn emit_assert_result(
        &mut self,
        expected: &Expr,
        actual: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let ty = self.binary(expected, BinaryOp::Equal, actual, span)?;
        if ty != ValueType::Bool {
            return Err(unsupported(span, "assertResult on values of this type"));
        }
        let ok = self.asm.new_label();
        self.asm.branch(ok, BranchKind::CompareNonZero(Reg::X0));
        self.emit_fatal_output(b"klassic: assertResult failed\n");
        self.asm.bind(ok);
        Ok(ValueType::Unit)
    }

    fn gc_deep_equal_label(&mut self) -> Label {
        match self.gc_deep_equal_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_deep_equal_label = Some(label);
                label
            }
        }
    }

    fn gc_alloc_entry_label(&mut self) -> Label {
        match self.gc_alloc_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_alloc_label = Some(label);
                label
            }
        }
    }

    /// M7 (go-live): call the collector's `gc_alloc` -- payload size in x5,
    /// logical shape supplied here, user pointer (block + 16) back in x0.
    ///
    /// This replaces the old bump allocator, so an allocation is now a
    /// *collection point*: it can mark, sweep and (from M9) relocate. Two
    /// consequences shape every caller. The portable routine works in
    /// x0-x9 plus the x10 immediate scratch, so this saves x1-x3 and x6-x12
    /// around it (x4/x5 are the arguments, x0 the result) -- callers keep
    /// their scalars and interior pointers. And a heap *reference* the
    /// caller still needs must be rooted across the call, because being in
    /// a register (or on the invisible machine stack) is not reachability:
    /// callers park those with `push_rooted` and take them back afterwards,
    /// which also picks up the new address once the collector moves objects.
    fn emit_gc_alloc_call(&mut self, shape: crate::gc_shape::BuiltinShape) {
        let entry = self.alloc_trampoline_label();
        self.asm.push_frame_record(); // the bl clobbers x30
        crate::portable_asm::emit_gc_alloc_dynamic(&mut self.asm, entry, shape);
        self.asm.pop_frame_record();
    }

    /// Validate the source count before scaling/alignment can wrap it.
    /// The accepted x0 is preserved for the allocation argument conversion.
    fn emit_gc_allocation_size_check(&mut self, name: &str, maximum: u64) {
        let non_negative = self.asm.new_label();
        self.asm.cmp_x0_zero();
        self.asm
            .branch(non_negative, BranchKind::Conditional(Cond::Ge));
        self.emit_fatal_output(
            format!("klassic: {name} expects a non-negative integer index\n").as_bytes(),
        );
        self.asm.bind(non_negative);
        let valid = self.asm.new_label();
        self.asm.mov_imm64(Reg::X4, maximum);
        self.asm.cmp_reg(Reg::X0, Reg::X4);
        self.asm.branch(valid, BranchKind::Conditional(Cond::Ls));
        self.emit_fatal_output(format!("klassic: {name} allocation size overflow\n").as_bytes());
        self.asm.bind(valid);
    }

    /// Allocate a GC-shaped heap object: a 16-byte header
    /// `[size|mark][type_tag]` followed by `words` 8-byte payload slots.
    /// `gc_alloc` writes the header and hands back the *user* pointer
    /// (block + 16) in x0, so every `[x0 + off]` payload access is
    /// unchanged. The tag distinguishes RAW_BYTES (no inner pointers) from
    /// POINTER_RECORD (every payload slot a heap pointer), so the collector
    /// traces only the latter.
    fn emit_gc_alloc_object(&mut self, words: usize, shape: crate::gc_shape::BuiltinShape) {
        // Collection can use adapter scratch registers (including x12 in
        // CAS). Preserve live caller state just as dynamic allocations do.
        let entry = self.alloc_trampoline_label();
        crate::portable_asm::emit_gc_alloc_object(&mut self.asm, entry, (words * 8) as u64, shape);
    }

    /// Box a scalar (in x0) into its own single-slot `RAW_BYTES` object,
    /// leaving the box's user pointer in x0. Every heap slot of a
    /// `POINTER_RECORD` must be a pointer, so scalar record fields and
    /// list elements are boxed on write and unboxed on read (the uniform
    /// representation the shared enum lowering already uses).
    fn emit_box_scalar(&mut self) {
        let entry = self.alloc_trampoline_label();
        crate::portable_asm::emit_gc_box_scalar(&mut self.asm, entry);
    }

    /// Unbox a scalar: load it from the single-slot box whose user
    /// pointer is in x0.
    /// The value in x0, of type `ty`, about to fill a slot of type `expected`.
    /// A scalar that may be null (what `Map#get` answers) is a pointer to its
    /// box, so a slot for the scalar itself takes what is in the box. As with
    /// an operand, one that *is* null faults rather than reading as zero.
    fn unbox_nullable_for(&mut self, ty: ValueType, expected: ValueType) -> ValueType {
        match ty {
            ValueType::Nullable(elem)
                if is_boxed_scalar(expected) && elem_value_type(elem) == expected =>
            {
                self.emit_unbox_scalar();
                expected
            }
            _ => ty,
        }
    }

    fn emit_unbox_scalar(&mut self) {
        crate::portable_asm::emit_gc_unbox_scalar(&mut self.asm);
    }

    /// Shared pointer-store barrier: marks old/new references during Mark.
    fn gc_store_pointer_entry(&mut self) -> Label {
        if let Some(label) = self.gc_store_pointer_label {
            return label;
        }
        let label = self.asm.new_label();
        self.gc_store_pointer_label = Some(label);
        label
    }

    /// Store a raw reference while preserving every live caller register.
    /// The legacy store routine never polls or allocates, so temporary raw
    /// addresses remain valid across this call.
    fn emit_gc_store_field(&mut self, base: Reg, offset: u32, value: Reg) {
        assert!(base != Reg::X5 && value != Reg::X5);
        let entry = self.store_trampoline_label();
        self.asm.push_frame_record();
        self.asm.push(Reg::X4);
        self.asm.push(Reg::X5);
        self.asm.mov_imm64(Reg::X5, offset as u64);
        self.asm.add_reg(Reg::X5, base, Reg::X5);
        self.asm.mov_reg(Reg::X4, value);
        self.emit_gc_store_call(entry);
        self.asm.pop(Reg::X5);
        self.asm.pop(Reg::X4);
        self.asm.pop_frame_record();
    }

    /// The field store at a site (x5 = field address, x4 = value): under
    /// `--gc=generational` the inline fast path, whose miss calls `slow`
    /// (`Assembler::emit_field_store_fast`); otherwise a plain call.
    fn emit_gc_store_call(&mut self, slow: Label) {
        if self.gc_gen.is_none() {
            self.asm.branch(slow, BranchKind::Link);
            return;
        }
        let o = crate::gc_codegen::production::thread_offsets();
        let heap_pages = (self.gc_geometry.heap_bytes / crate::gc_abi::HEAP_PAGE_BYTES - 1) as u32;
        let check = self
            .gen_labels()
            .verify_heap
            .then(|| self.store_check_trampoline_label());
        self.asm.emit_field_store_fast(
            o.store_bad as u32,
            o.heap_base as u32,
            o.field_color as u32,
            o.page_metadata as u32,
            heap_pages,
            slow,
            check,
        );
    }

    /// The two shadow-stack cells, reserved on first use.
    fn shadow_cells(&mut self) -> (DataLabel, DataLabel) {
        match self.shadow_stack_cells {
            Some(cells) => cells,
            None => {
                let cells = (
                    self.asm.reserve_data_cells(1),
                    self.asm.reserve_data_cells(1),
                );
                self.shadow_stack_cells = Some(cells);
                cells
            }
        }
    }

    fn shadow_push_routine_label(&mut self) -> Label {
        match self.shadow_push_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.shadow_push_label = Some(label);
                label
            }
        }
    }

    fn shadow_pop_routine_label(&mut self) -> Label {
        match self.shadow_pop_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.shadow_pop_label = Some(label);
                label
            }
        }
    }

    /// M7: root the stack slot whose address is `[x29 + offset]`'s home --
    /// i.e. make the collector treat that frame slot as a live reference.
    /// The shadow stack holds slot *addresses*, so a moving collector can
    /// rewrite the slot in place and the mutator observes the new address.
    ///
    /// Only x0 and x30 are touched at the call site (x0 is restored), so
    /// this is safe to emit anywhere regardless of what is live.
    /// Note where the current scope's roots stand, so temporaries rooted from
    /// here can be dropped again by `close_temp_roots`.
    ///
    /// A helper called *inside* an expression has to leave the shadow stack
    /// exactly as it found it. The stack is strictly last-in-first-out and its
    /// entries are slot *addresses*, so a frame-slot root left behind is popped
    /// by whatever `pop_rooted` comes next -- which then leaves that machine
    /// stack slot rooted after its value is gone, and the next collection reads
    /// whatever has since been pushed there as a heap reference.
    fn open_temp_roots(&self) -> usize {
        *self.scope_root_counts.last().expect("emitter root scope")
    }

    /// Drop every root taken since `mark`. Preserves x0, so a result being
    /// returned survives.
    fn close_temp_roots(&mut self, mark: usize) {
        let count = self.open_temp_roots();
        debug_assert!(count >= mark);
        self.drop_frame_roots(count - mark);
        *self
            .scope_root_counts
            .last_mut()
            .expect("emitter root scope") = mark;
    }

    fn emit_root_frame_slot(&mut self, offset: u32) {
        if self.gc_gen.is_some() {
            // The slot moves into a RootCell and keeps the cell pointer
            // until `drop_frame_roots` pops it; `load_slot` / `store_slot`
            // reach the value through the cell meanwhile. Nothing here is
            // left for a pause to walk.
            self.adopt_temp_cell(offset);
            *self
                .scope_root_counts
                .last_mut()
                .expect("emitter root scope") += 1;
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(Reg::X0); // x0 is the argument register below
        self.asm.push_frame_record(); // the bl clobbers x30
        self.asm.add_reg_imm(Reg::X0, Reg::X29, offset);
        self.asm.branch(push, BranchKind::Link);
        self.asm.pop_frame_record();
        self.asm.pop(Reg::X0);
        *self
            .scope_root_counts
            .last_mut()
            .expect("emitter root scope") += 1;
    }

    /// M9: root the stack slot at `base + offset`, which must hold a heap
    /// reference (or null).
    ///
    /// This is what makes a scratch struct relocation-proof. A routine that
    /// caches an interior pointer (a string's payload base) across an
    /// allocation would be left holding a dangling address once the
    /// collector starts moving objects. Storing the *object* in a rooted
    /// slot instead lets the collector rewrite it in place, so every
    /// interior pointer can be re-derived from the slot and is always
    /// current.
    ///
    /// Under `--gc=generational` the slot is adopted into a RootCell and
    /// holds the cell pointer from here on: readers take the value with
    /// `emit_cell_value`.
    fn emit_root_address(&mut self, base: Reg, offset: u32) {
        if self.gc_gen.is_some() {
            let adopt = self.gen_labels().root_adopt;
            self.asm.push(Reg::X0);
            self.asm.add_reg_imm(Reg::X0, base, offset);
            self.emit_root_cell_call(adopt);
            self.asm.pop(Reg::X0);
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(Reg::X0); // the argument register below
        self.asm.push_frame_record(); // the bl clobbers x30
        self.asm.add_reg_imm(Reg::X0, base, offset);
        self.asm.branch(push, BranchKind::Link);
        self.asm.pop_frame_record();
        self.asm.pop(Reg::X0);
    }

    /// Push `reg` onto the machine stack *and* root that stack slot, for a
    /// heap pointer that must stay live while a later subexpression
    /// allocates. The machine stack is invisible to the collector, so a
    /// plain `push` would leave the value unreachable at a collection --
    /// this makes the temporary a precise root for exactly its lifetime.
    /// Pair with `pop_rooted`. Preserves every register.
    ///
    /// Under `--gc=generational` the machine-stack slot holds a RootCell
    /// pointer instead of the value, so a pause has no slot to visit.
    fn push_rooted(&mut self, reg: Reg) {
        if self.gc_gen.is_some() {
            let adopt = self.gen_labels().root_adopt;
            self.asm.push(reg); // [sp] = the value, then its cell
            self.asm.push(Reg::X0); // x0 is the argument register below
            self.asm.add_reg_sp_imm(Reg::X0, 16); // &value slot
            self.emit_root_cell_call(adopt);
            self.asm.pop(Reg::X0);
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(reg); // [sp] = the value, and the slot to root
        self.asm.push_frame_record(); // the bl clobbers x30
        self.asm.push(Reg::X0); // x0 is the argument register below
        self.asm.add_reg_sp_imm(Reg::X0, 32); // &value slot
        self.asm.branch(push, BranchKind::Link);
        self.asm.pop(Reg::X0);
        self.asm.pop_frame_record();
    }

    /// Pop a `push_rooted` temporary into `reg`, dropping its root.
    fn pop_rooted(&mut self, reg: Reg) {
        if self.gc_gen.is_some() {
            // Read the value through the cell before the cell is popped.
            self.asm.pop(reg);
            self.emit_cell_value(reg);
            self.emit_pop_cells(1);
            return;
        }
        self.emit_shadow_pop(1);
        self.asm.pop(reg);
    }

    /// `reg` holds a RootCell pointer: replace it with the cell's value,
    /// through the root load barrier. Preserves every other register.
    fn emit_cell_value(&mut self, reg: Reg) {
        let load = self.gen_labels().root_load;
        if reg == Reg::X0 {
            self.emit_root_cell_call(load);
        } else {
            self.asm.push(Reg::X0);
            self.asm.mov_reg(Reg::X0, reg);
            self.emit_root_cell_call(load);
            self.asm.mov_reg(reg, Reg::X0);
            self.asm.pop(Reg::X0);
        }
    }

    /// `ldr dst, [base, #offset]` of a slot rooted by `emit_root_address`
    /// or `push_rooted`: under `--gc=generational` the slot holds a RootCell
    /// pointer, so the value is read through the cell.
    fn load_rooted_field(&mut self, dst: Reg, base: Reg, offset: u32) {
        self.asm.ldr_imm(dst, base, offset);
        if self.gc_gen.is_some() {
            self.emit_cell_value(dst);
        }
    }

    /// Generational: move the frame slot at `offset` (which holds a heap
    /// reference or null) into a fresh RootCell, as a temporary.
    fn adopt_temp_cell(&mut self, offset: u32) {
        debug_assert!(!self.temp_cells.contains(&offset));
        debug_assert!(!self.cell_slots.contains(&offset));
        self.emit_adopt_cell(offset);
        self.temp_cells.push(offset);
    }

    /// Drop `count` roots counted in `scope_root_counts`: the frame-slot
    /// temporaries taken last. Preserves every register.
    fn drop_frame_roots(&mut self, count: usize) {
        self.emit_shadow_pop(count);
        if self.gc_gen.is_some() {
            let keep = self
                .temp_cells
                .len()
                .checked_sub(count)
                .expect("generational temporary roots balanced");
            self.temp_cells.truncate(keep);
        }
    }

    /// `ldr reg, [x29, #offset]`, through the RootCell when the slot is a
    /// rooted generational temporary. Preserves every other register.
    fn load_slot(&mut self, reg: Reg, offset: u32) {
        self.asm.load_local(reg, offset);
        if self.temp_cells.contains(&offset) {
            self.emit_cell_value(reg);
        }
    }

    /// `str reg, [x29, #offset]`, through the RootCell when the slot is a
    /// rooted generational temporary. Preserves every register.
    fn store_slot(&mut self, reg: Reg, offset: u32) {
        if !self.temp_cells.contains(&offset) {
            self.asm.store_local(reg, offset);
            return;
        }
        if reg == Reg::X0 {
            self.emit_store_cell(offset);
            return;
        }
        self.asm.push(Reg::X0);
        self.asm.mov_reg(Reg::X0, reg);
        self.emit_store_cell(offset);
        self.asm.pop(Reg::X0);
    }

    /// Drop `count` shadow-stack roots. Preserves every register.
    fn emit_shadow_pop(&mut self, count: usize) {
        if count == 0 {
            return;
        }
        if self.gc_gen.is_some() {
            self.emit_pop_cells(count);
            return;
        }
        let pop = self.shadow_pop_routine_label();
        self.asm.push_frame_record(); // the bl clobbers x30
        for _ in 0..count {
            self.asm.branch(pop, BranchKind::Link);
        }
        self.asm.pop_frame_record();
    }

    /// `bl`-called: root the slot whose address is in x0. Preserves every
    /// register (x1-x3 are saved). Overflowing the shadow stack is fatal --
    /// the same diagnostic the portable routines use for their tables.
    fn emit_shadow_push_routine(&mut self, label: Label) {
        // Legacy collector only: generational roots are RootCells.
        let (base, top) = self.shadow_cells();
        let (base, top) = (PortDataAddr::Bss(base), PortDataAddr::Bss(top));
        let text = self
            .asm
            .intern_rodata(b"klassic gc: shadow stack overflow\n");
        crate::portable_asm::emit_gc_shadow_push_runtime(
            &mut self.asm,
            label,
            base,
            top,
            PortDataAddr::Rodata(text),
            b"klassic gc: shadow stack overflow\n".len(),
        );
    }

    /// `bl`-called: drop one shadow-stack root. Preserves every register.
    fn emit_shadow_pop_routine(&mut self, label: Label) {
        let (_, top) = self.shadow_cells();
        let top = PortDataAddr::Bss(top);
        let text = self
            .asm
            .intern_rodata(b"klassic gc: shadow stack underflow\n");
        crate::portable_asm::emit_gc_shadow_pop_runtime(
            &mut self.asm,
            label,
            top,
            PortDataAddr::Rodata(text),
            b"klassic gc: shadow stack underflow\n".len(),
        );
    }

    /// M7: copy the string object in x0 onto the GC heap, leaving the copy
    /// in x0.
    ///
    /// String *literals* live in the read-only `__TEXT,__const` image, so
    /// they have no object header: the collector cannot size them, and
    /// marking one would try to write a mark bit into read-only memory.
    /// Every literal is therefore materialised as a heap copy, which makes
    /// `Str` mean "heap string" everywhere and keeps every reference the
    /// mutator can store or root a real, traceable object. (The x86-64
    /// backend gets the same guarantee by distinguishing StaticString from
    /// HeapString in its value model and copying at the boundary.)
    ///
    /// The source is in the immovable image, so it is parked on the machine
    /// stack *without* a root -- rooting a non-heap pointer would send the
    /// collector into `__const` looking for a header.
    /// A heap string holding the NUL-terminated bytes at the pointer in x0.
    /// The length is measured first, since a C string does not carry one.
    /// A heap string from the `x2` bytes at `x9`, which must lie outside the
    /// heap (rodata or the machine stack) so the allocation cannot move them.
    fn emit_heap_string_from_bytes(&mut self) {
        self.asm.push(Reg::X9);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = object, x2 preserved
        self.asm.pop(Reg::X2);
        self.asm.pop(Reg::X6);
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // destination bytes
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// An environment-variable name known while compiling, left in the
    /// (x9 bytes, x10 length) pair `emit_environment_lookup` reads.
    fn emit_environment_static_key(&mut self, key: &[u8]) {
        let offset = self.asm.intern_rodata(key);
        self.asm.load_rodata_address(Reg::X9, offset);
        self.asm.mov_imm64(Reg::X10, key.len() as u64);
    }

    /// `Dir#current()`: libSystem getcwd returns the supplied native
    /// buffer on success or a null pointer on failure.
    fn emit_dir_current(&mut self) {
        const PATH_BUF_SIZE: u32 = 4096;
        // Allocate the buffer with the immediate form of sub, whose operand
        // is limited to 12 bits.
        self.asm.sub_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.sub_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.add_reg_sp_imm(Reg::X0, 0);
        self.asm.mov_imm64(Reg::X1, u64::from(PATH_BUF_SIZE));
        self.emit_gen_native_import(macho::ImportSymbol::Getcwd);
        let ready = self.asm.new_label();
        self.asm.branch(ready, BranchKind::CompareNonZero(Reg::X0));
        self.emit_fatal_output(b"klassic: Dir#current failed\n");
        self.asm.bind(ready);
        self.emit_heap_string_from_cstring();
        self.asm.add_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.add_sp_imm(PATH_BUF_SIZE / 2);
    }

    fn emit_print_int_line(&mut self) {
        self.asm.prepare_int_line_write();
        self.emit_gen_native_syscall();
        self.asm.add_sp_imm(32);
    }

    fn emit_heap_string_from_cstring(&mut self) {
        // x9 = the bytes; x2 = length, counted to the terminator.
        self.asm.mov_reg(Reg::X9, Reg::X0);
        self.asm.mov_imm64(Reg::X2, 0);
        let measure = self.asm.new_label();
        let measured = self.asm.new_label();
        self.asm.bind(measure);
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X9, Reg::X2);
        self.asm.branch(measured, BranchKind::CompareZero(Reg::X11));
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(measure, BranchKind::Unconditional);
        self.asm.bind(measured);
        // The source is outside the heap (it is argv), so it cannot move
        // during the allocation and needs no root.
        self.asm.push(Reg::X9);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = object, x2 preserved
        self.asm.pop(Reg::X2);
        self.asm.pop(Reg::X6);
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // destination bytes
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// A NUL-terminated copy of the string object in x0, left as a byte pointer
    /// in x0: the syscalls take C strings, and a Klassic string is
    /// length-prefixed without a terminator. Used for a path that is only known
    /// at run time -- a literal one interns into rodata already terminated.
    fn emit_cstring_copy(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.push_rooted(Reg::X0); // the source survives the allocation
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1); // room for the terminator
        self.emit_alloc_raw_string(Reg::X2); // x5 = buffer, x2 preserved
        self.pop_rooted(Reg::X6); // source
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // the buffer's own length
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1); // bytes to copy
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst payload
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // src payload
        // The copy advances x7 past the last byte, which is where the
        // terminator goes.
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_imm64(Reg::X3, 0);
        self.asm.strb_post_increment(Reg::X3, Reg::X7);
        self.asm.add_reg_imm(Reg::X0, Reg::X5, 8);
    }

    /// Leave a C string for `path` in x0, whether it is a literal or computed.
    fn emit_path_cstring(&mut self, path: &Expr) -> Result<(), Diagnostic> {
        if let Expr::String { value, span } = path {
            if value.contains("#{") {
                return Err(unsupported(*span, "string interpolation"));
            }
            let offset = self.asm.intern_nul_terminated(value);
            self.asm.load_rodata_address(Reg::X0, offset);
            return Ok(());
        }
        if self.expression(path)? != ValueType::Str {
            return Err(unsupported(path.span(), "a path that is not a string"));
        }
        self.emit_cstring_copy();
        Ok(())
    }

    fn emit_heap_string_copy(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.push(Reg::X0); // source: rodata never moves
        self.emit_alloc_raw_string(Reg::X2); // x5 = copy, x2 preserved
        self.asm.pop(Reg::X6); // source
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // copy's length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst payload
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // src payload
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// The routine itself, which the GC emission binds.
    fn load_barrier_label(&mut self) -> Label {
        match self.gc_load_barrier_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_load_barrier_label = Some(label);
                label
            }
        }
    }

    /// What a barriered read calls: the wrapper that saves this backend's
    /// live registers around the routine.
    fn barrier_trampoline_label(&mut self) -> Label {
        match self.gc_barrier_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_barrier_trampoline_label = Some(label);
                label
            }
        }
    }

    /// The same around `field_load_check` (`--gc-verify` only).
    fn store_check_trampoline_label(&mut self) -> Label {
        match self.gc_store_check_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_store_check_trampoline_label = Some(label);
                label
            }
        }
    }

    fn check_trampoline_label(&mut self) -> Label {
        match self.gc_check_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_check_trampoline_label = Some(label);
                label
            }
        }
    }

    /// The same for an allocation.
    fn alloc_trampoline_label(&mut self) -> Label {
        match self.gc_alloc_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_alloc_trampoline_label = Some(label);
                label
            }
        }
    }

    fn store_trampoline_label(&mut self) -> Label {
        if let Some(label) = self.gc_store_trampoline_label {
            return label;
        }
        let label = self.asm.new_label();
        self.gc_store_trampoline_label = Some(label);
        label
    }

    /// Emit the call wrappers. Each saves the registers this backend has live
    /// across its routine, calls it, restores, and returns -- so the policy
    /// lives in one place instead of at every call site, and a register the
    /// routine clobbers cannot be forgotten at one site and remembered at
    /// another.
    fn emit_gc_call_trampolines(&mut self) {
        let store_wrapper = self.store_trampoline_label();
        let store = self.gc_store_pointer_entry();
        self.asm.bind(store_wrapper);
        self.asm.push_frame_record();
        self.asm.push(Reg::X0);
        for reg in ALLOC_SAVED {
            self.asm.push(reg);
        }
        self.asm.branch(store, BranchKind::Link);
        for reg in ALLOC_SAVED.into_iter().rev() {
            self.asm.pop(reg);
        }
        self.asm.pop(Reg::X0);
        self.asm.pop_frame_record();
        self.asm.ret();

        let barrier = self.barrier_trampoline_label();
        let slow = match &self.gc_gen {
            Some(_) => self.gen_labels().field_load,
            None => self.load_barrier_label(),
        };
        self.asm.bind(barrier);
        self.asm.push_frame_record(); // the bl clobbers x30
        for reg in BARRIER_SAVED {
            self.asm.push(reg);
        }
        self.asm.branch(slow, BranchKind::Link);
        for reg in BARRIER_SAVED.into_iter().rev() {
            self.asm.pop(reg);
        }
        self.asm.pop_frame_record();
        self.asm.ret();

        if self.gc_gen.is_some() && self.gen_labels().verify_heap {
            let check = self.gen_labels().field_load_check;
            // x0 = the word, x1 = the inline result (saved and restored
            // unchanged by the list).
            let wrapper = self.check_trampoline_label();
            self.asm.bind(wrapper);
            self.asm.push_frame_record();
            for reg in BARRIER_SAVED {
                self.asm.push(reg);
            }
            self.asm.branch(check, BranchKind::Link);
            for reg in BARRIER_SAVED.into_iter().rev() {
                self.asm.pop(reg);
            }
            self.asm.pop_frame_record();
            self.asm.ret();

            // x0 = the old word, x4 = the value, x5 = the slot; the check
            // preserves every register.
            let check = self.gen_labels().field_store_check;
            let wrapper = self.store_check_trampoline_label();
            self.asm.bind(wrapper);
            self.asm.push_frame_record();
            for reg in BARRIER_SAVED {
                self.asm.push(reg);
            }
            self.asm.branch(check, BranchKind::Link);
            for reg in BARRIER_SAVED.into_iter().rev() {
                self.asm.pop(reg);
            }
            self.asm.pop_frame_record();
            self.asm.ret();
        }

        let alloc_wrapper = self.alloc_trampoline_label();
        let alloc = self.gc_alloc_entry_label();
        self.asm.bind(alloc_wrapper);
        self.asm.push_frame_record();
        for reg in ALLOC_SAVED {
            self.asm.push(reg);
        }
        self.asm.branch(alloc, BranchKind::Link);
        for reg in ALLOC_SAVED.into_iter().rev() {
            self.asm.pop(reg);
        }
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// M7: load a heap *pointer* out of `[base + offset]` through the GC
    /// load barrier, leaving the raw (colour-stripped) pointer in x0.
    ///
    /// This is the read half of the collector's mutator contract, and it is
    /// what makes incremental marking sound: a load of a
    /// not-currently-good-coloured reference takes the slow path, which
    /// follows forwarding, self-heals the field, and -- during Mark -- marks
    /// the loaded object. Without it a mutator could move the last reference
    /// to an object from an untraced slot into an already-traced one and
    /// hide it from the marker.
    ///
    /// Fast path (4 instructions):
    /// ```text
    ///   add x8, base, #offset   ; field address, also the slow-path arg
    ///   ldr x0, [x8]            ; the colour-tagged value
    ///   tst x0, x26             ; bad colour? (BadMask)
    ///   b.eq fast               ; good / raw / null -> no slow path
    ///   ...slow...
    /// fast:
    ///   and x0, x0, x24         ; strip the colour (ColorStrip)
    /// ```
    /// Until go-live nothing colours a stored pointer, so `tst` always sees
    /// zero and `and` changes nothing: the barrier is a semantic no-op that
    /// can land and be CI-validated ahead of the flip.
    ///
    /// Contract: result in x0; clobbers x0 and x8 only. The rare slow path
    /// saves x29/x30 (it makes a `bl`) plus every caller-saved register the
    /// portable routine may touch, so leaf helpers can barrier without
    /// building a frame.
    fn emit_gc_load_ptr(&mut self, base: Reg, offset: u32) {
        self.asm.add_reg_imm(Reg::X8, base, offset);
        self.emit_gc_load_barriered();
    }

    /// `emit_gc_load_ptr` for a *dynamic* offset: the field address is
    /// `base + offset` with both in registers.
    fn emit_gc_load_ptr_reg_offset(&mut self, base: Reg, offset: Reg) {
        self.asm.add_reg(Reg::X8, base, offset);
        self.emit_gc_load_barriered();
    }

    /// The barrier proper: x8 = field address on entry, x0 = the raw
    /// pointer on exit. The test, the call and the strip are the shared
    /// ones; what this backend adds is a wrapper around the slow routine
    /// that saves the registers it has live there -- once, rather than at
    /// each of these sites.
    fn emit_gc_load_barriered(&mut self) {
        if self.gc_gen.is_some() {
            self.emit_generational_field_load();
            return;
        }
        self.asm.ldr_imm(Reg::X0, Reg::X8, 0);
        let slow = self.barrier_trampoline_label();
        crate::portable_asm::emit_gc_load_barrier(&mut self.asm, slow);
    }

    /// Allocate a GC heap string whose payload is `[len][bytes...]`, with
    /// the character count in `len` (any register other than x4/x5). The
    /// object gets the usual 16-byte header from `gc_alloc` and the *user*
    /// pointer lands in x5, so callers keep writing the length at
    /// `[x5 + 0]` and the bytes from `[x5 + 8]`. A string has no inner
    /// pointers, hence RAW_BYTES.
    ///
    /// `len` survives the call unless it is x0 (the result register the
    /// allocator returns in). Callers holding a heap reference across this
    /// must root it -- allocating can now collect.
    fn emit_alloc_raw_string(&mut self, len: Reg) {
        // payload = align8(len + 8): the 8-byte length field plus the bytes.
        self.asm.add_reg_imm(Reg::X5, len, 15);
        self.asm.lsr_imm(Reg::X5, Reg::X5, 3);
        self.asm.lsl_imm(Reg::X5, Reg::X5, 3);
        self.emit_gc_alloc_call(crate::gc_shape::BuiltinShape::RawBytes); // x0 = user pointer
        self.asm.mov_reg(Reg::X5, Reg::X0); // the documented result register
    }

    /// Copy `count` bytes into a separate destination in normal memory.
    /// `count` reaches zero, `src`/`dst` advance, `scratch` is clobbered.
    fn emit_copy_bytes(&mut self, count: Reg, src: Reg, dst: Reg, scratch: Reg) {
        let words = self.asm.new_label();
        let copy_loop = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(words);
        self.asm.cmp_imm(count, 8);
        self.asm
            .branch(copy_loop, BranchKind::Conditional(Cond::Cc));
        self.asm.ldr_post_increment(scratch, src);
        self.asm.str_post_increment(scratch, dst);
        self.asm.sub_reg_imm(count, count, 8);
        self.asm.branch(words, BranchKind::Unconditional);
        self.asm.bind(copy_loop);
        self.asm.branch(done, BranchKind::CompareZero(count));
        self.asm.ldrb_post_increment(scratch, src);
        self.asm.strb_post_increment(scratch, dst);
        self.asm.sub_reg_imm(count, count, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(done);
    }

    /// String concatenation: a in x0, b in x1 → fresh heap object in
    /// x0. Layout is `[len][a bytes][b bytes]`.
    fn emit_str_concat(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X3);
        // Allocating can collect, so both operands are parked as roots and
        // taken back (with their post-collection addresses) afterwards.
        self.push_rooted(Reg::X0);
        self.push_rooted(Reg::X1);
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X1);
        self.pop_rooted(Reg::X0);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X1, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `startsWith(s, prefix)`: s in x0, prefix in x1 -> Bool in x0.
    fn emit_str_starts_with(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        let fail = self.asm.new_label();
        let ok = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(ok, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(fail);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// `indexOf(s, needle)` / `lastIndexOf(s, needle)`: s in x0, needle in x1
    /// -> the *byte* offset in x0, or -1. Byte rather than character, because
    /// the evaluator answers with what Rust's `find`/`rfind` answer with.
    /// Scanning forward and keeping the last match is `rfind`.
    fn emit_str_index_of(&mut self, last: bool) {
        let not_found = self.asm.new_label();
        let done = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X3, Reg::X0, 0); // haystack length
        self.asm.ldr_imm(Reg::X5, Reg::X1, 0); // needle length
        self.asm.add_reg_imm(Reg::X2, Reg::X0, 8); // haystack bytes
        self.asm.add_reg_imm(Reg::X4, Reg::X1, 8); // needle bytes
        self.asm.cmp_reg(Reg::X5, Reg::X3);
        self.asm
            .branch(not_found, BranchKind::Conditional(Cond::Gt));
        self.asm.mov_imm64(Reg::X6, 0); // start offset
        self.asm.mov_imm64(Reg::X7, u64::MAX); // best so far = -1
        let outer = self.asm.new_label();
        let inner = self.asm.new_label();
        let matched = self.asm.new_label();
        let advance = self.asm.new_label();
        self.asm.bind(outer);
        // Stop once fewer bytes are left than the needle needs.
        self.asm.sub_reg(Reg::X11, Reg::X3, Reg::X6);
        self.asm.cmp_reg(Reg::X11, Reg::X5);
        self.asm.branch(done, BranchKind::Conditional(Cond::Lt));
        self.asm.add_reg(Reg::X10, Reg::X2, Reg::X6); // haystack cursor
        self.asm.mov_reg(Reg::X11, Reg::X4); // needle cursor
        self.asm.mov_reg(Reg::X8, Reg::X5); // bytes left to compare
        self.asm.bind(inner);
        self.asm.branch(matched, BranchKind::CompareZero(Reg::X8));
        self.asm.ldrb_post_increment(Reg::X9, Reg::X10);
        self.asm.ldrb_post_increment(Reg::X12, Reg::X11);
        self.asm.cmp_reg(Reg::X9, Reg::X12);
        self.asm.branch(advance, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X8, Reg::X8, 1);
        self.asm.branch(inner, BranchKind::Unconditional);
        self.asm.bind(matched);
        if last {
            self.asm.mov_reg(Reg::X7, Reg::X6);
        } else {
            self.asm.mov_reg(Reg::X0, Reg::X6);
            self.asm.branch(end, BranchKind::Unconditional);
        }
        self.asm.bind(advance);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 1);
        self.asm.branch(outer, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X7);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, u64::MAX);
        self.asm.bind(end);
    }

    /// `endsWith(s, suffix)`: s in x0, suffix in x1 -> Bool in x0.
    fn emit_str_ends_with(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        let fail = self.asm.new_label();
        let ok = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
        self.asm.sub_reg(Reg::X8, Reg::X2, Reg::X3);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg(Reg::X6, Reg::X6, Reg::X8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(ok, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(fail);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// String equality: a in x0, b in x1 → Bool in x0.
    /// Order two strings by code point, which is UTF-8 byte order: lhs in
    /// x0, rhs in x1 -> x0 = 0 (less), 1 (equal) or 2 (greater). A proper
    /// prefix orders first.
    fn emit_str_order(&mut self) {
        let less = self.asm.new_label();
        let greater = self.asm.new_label();
        let lhs_end = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(lhs_end, BranchKind::CompareZero(Reg::X2));
        self.asm.branch(greater, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(less, BranchKind::Conditional(Cond::Cc));
        self.asm.branch(greater, BranchKind::Conditional(Cond::Hi));
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(lhs_end);
        self.asm.branch(less, BranchKind::CompareNonZero(Reg::X3));
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(less);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(greater);
        self.asm.mov_imm64(Reg::X0, 2);
        self.asm.bind(end);
    }

    fn emit_str_eq(&mut self) {
        let differ = self.asm.new_label();
        let same = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        self.asm.branch(differ, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(same, BranchKind::CompareZero(Reg::X2));
        self.asm.ldrb_post_increment(Reg::X3, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X4, Reg::X7);
        self.asm.cmp_reg(Reg::X3, Reg::X4);
        self.asm.branch(differ, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(same);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(differ);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// `length(s)`: UTF-8 character count, matching the evaluator —
    /// bytes whose top two bits are not `10` start a character.
    /// `toUpperCase`/`toLowerCase`: s in x0 -> fresh string object in
    /// x0, ASCII bytes shifted, everything else copied unchanged
    /// (matching the evaluator's and x86_64 backend's ASCII-only
    /// convention -- no full Unicode case tables).
    fn emit_str_ascii_case(&mut self, to_upper: bool) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        // The source is a heap object that must survive the allocation, and
        // its payload pointer is re-derived afterwards rather than carried
        // across (so a relocating collector cannot leave it dangling).
        self.push_rooted(Reg::X0);
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X7, Reg::X2);
        let loop_start = self.asm.new_label();
        let store = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X7));
        self.asm.ldrb_post_increment(Reg::X1, Reg::X3);
        let (lo, hi) = if to_upper { (b'a', b'z') } else { (b'A', b'Z') };
        self.asm.cmp_imm(Reg::X1, u32::from(lo));
        self.asm.branch(store, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X1, u32::from(hi));
        self.asm.branch(store, BranchKind::Conditional(Cond::Gt));
        if to_upper {
            self.asm.sub_reg_imm(Reg::X1, Reg::X1, 32);
        } else {
            self.asm.add_reg_imm(Reg::X1, Reg::X1, 32);
        }
        self.asm.bind(store);
        self.asm.strb_post_increment(Reg::X1, Reg::X6);
        self.asm.sub_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// UTF-8 aware `reverse`: s in x0 -> fresh string object in x0
    /// with characters in reverse order (bytes within each character
    /// preserved). Scans backward from the end to find each
    /// character's start byte (top bits != `10`), then copies that
    /// character's bytes forward into the output at the current write
    /// cursor -- characters are discovered in reverse order, so
    /// writing them in discovery order reverses the string.
    fn emit_str_reverse(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.push_rooted(Reg::X0); // survives the allocation
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8); // re-derived payload
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X8, Reg::X2);
        self.asm.mov_imm64(Reg::X9, 0);

        let outer_loop = self.asm.new_label();
        let find_start = self.asm.new_label();
        let copy_start = self.asm.new_label();
        let copy_loop = self.asm.new_label();
        let copy_done = self.asm.new_label();
        let done = self.asm.new_label();

        self.asm.bind(outer_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X8));
        self.asm.mov_reg(Reg::X10, Reg::X8);

        self.asm.bind(find_start);
        self.asm.sub_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X3, Reg::X10);
        self.asm.lsr_imm(Reg::X11, Reg::X11, 6);
        self.asm.cmp_imm(Reg::X11, 2);
        self.asm
            .branch(copy_start, BranchKind::Conditional(Cond::Ne));
        self.asm
            .branch(find_start, BranchKind::CompareNonZero(Reg::X10));

        self.asm.bind(copy_start);
        self.asm.mov_reg(Reg::X12, Reg::X10);
        self.asm.bind(copy_loop);
        self.asm.cmp_reg(Reg::X12, Reg::X8);
        self.asm
            .branch(copy_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X3, Reg::X12);
        self.asm.strb_reg_offset(Reg::X11, Reg::X6, Reg::X9);
        self.asm.add_reg_imm(Reg::X12, Reg::X12, 1);
        self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);

        self.asm.bind(copy_done);
        self.asm.mov_reg(Reg::X8, Reg::X10);
        self.asm.branch(outer_loop, BranchKind::Unconditional);

        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `trim`/`trimLeft`/`trimRight`: s in x0 -> fresh string object
    /// in x0 with leading/trailing ASCII whitespace stripped (ASCII
    /// only, matching the x86_64 backend's accepted precedent -- not
    /// Rust's Unicode-aware `str::trim`).
    fn emit_str_trim(&mut self, trim_left: bool, trim_right: bool) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_imm64(Reg::X9, 0);

        if trim_left {
            let left_loop = self.asm.new_label();
            let left_done = self.asm.new_label();
            self.asm.bind(left_loop);
            self.asm.cmp_reg(Reg::X9, Reg::X2);
            self.asm
                .branch(left_done, BranchKind::Conditional(Cond::Ge));
            self.asm.ldrb_reg_offset(Reg::X4, Reg::X3, Reg::X9);
            self.asm.is_ascii_whitespace_into(Reg::X4, Reg::X5);
            self.asm.branch(left_done, BranchKind::CompareZero(Reg::X5));
            self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
            self.asm.branch(left_loop, BranchKind::Unconditional);
            self.asm.bind(left_done);
        }

        self.asm.mov_reg(Reg::X8, Reg::X2);
        if trim_right {
            let right_loop = self.asm.new_label();
            let right_done = self.asm.new_label();
            self.asm.bind(right_loop);
            self.asm.cmp_reg(Reg::X8, Reg::X9);
            self.asm
                .branch(right_done, BranchKind::Conditional(Cond::Le));
            self.asm.sub_reg_imm(Reg::X8, Reg::X8, 1);
            self.asm.ldrb_reg_offset(Reg::X4, Reg::X3, Reg::X8);
            self.asm.is_ascii_whitespace_into(Reg::X4, Reg::X5);
            self.asm
                .branch(right_loop, BranchKind::CompareNonZero(Reg::X5));
            self.asm.add_reg_imm(Reg::X8, Reg::X8, 1);
            self.asm.bind(right_done);
        }

        self.asm.sub_reg(Reg::X2, Reg::X8, Reg::X9);
        // X9 (trim start index) is outside the X0-X5 range
        // `emit_alloc`'s heap-grow path preserves, so it must be saved
        // across the call explicitly rather than folded into X6
        // beforehand (a prior version computed the slice pointer here
        // and lost it to a heap-grow mmap when the bump allocator's
        // segment was full).
        self.asm.push(Reg::X9); // a scalar index
        self.push_rooted(Reg::X0); // the source object
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.pop(Reg::X9);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8); // re-derived payload
        self.asm.add_reg(Reg::X6, Reg::X3, Reg::X9);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X8);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `join(list, separator)`: cons-list head in x0, separator
    /// string in x1 -> fresh string object in x0. Two passes: the
    /// first walks the list to total the element byte lengths and
    /// count them (so the separator's contribution, `sep_len` times
    /// `count minus one`, is known before allocating); the second
    /// walks it again, copying each element into a single exact-size
    /// allocation with the separator interspersed between elements
    /// (never before the first or after the last).
    fn emit_str_join(&mut self) {
        self.asm.mov_reg(Reg::X10, Reg::X0);
        // The barriered cell reads below clobber x0, so the list head is
        // parked for the second pass -- as a root, since a collection can
        // now happen while it waits.
        self.push_rooted(Reg::X0);
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.mov_imm64(Reg::X9, 0);
        let count_loop = self.asm.new_label();
        let count_done = self.asm.new_label();
        self.asm.bind(count_loop);
        self.asm
            .branch(count_done, BranchKind::CompareZero(Reg::X10));
        self.emit_gc_load_ptr(Reg::X10, 0); // x0 = element (barriered)
        self.asm.mov_reg(Reg::X11, Reg::X0);
        self.asm.ldr_imm(Reg::X12, Reg::X11, 0); // its length (a scalar)
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X12);
        self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
        self.emit_gc_load_ptr(Reg::X10, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_done);
        self.pop_rooted(Reg::X0); // the list head again

        let no_sep = self.asm.new_label();
        self.asm.cmp_imm(Reg::X9, 0);
        self.asm.branch(no_sep, BranchKind::Conditional(Cond::Eq));
        self.asm.ldr_imm(Reg::X11, Reg::X1, 0);
        self.asm.sub_reg_imm(Reg::X12, Reg::X9, 1);
        self.asm.mul_reg(Reg::X11, Reg::X11, Reg::X12);
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X11);
        self.asm.bind(no_sep);

        // X9 (count) is outside emit_alloc's x0-x5 preserved range, so
        // it must be saved across the call explicitly (see the
        // emit_str_trim fix for why this matters once a heap-grow
        // mmap actually fires).
        self.asm.push(Reg::X9); // the element count, a scalar
        self.push_rooted(Reg::X0); // the list
        self.push_rooted(Reg::X1); // the separator
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X1);
        self.pop_rooted(Reg::X0);
        self.asm.pop(Reg::X9);

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.mov_imm64(Reg::X12, 0);

        let copy_loop = self.asm.new_label();
        let copy_done = self.asm.new_label();
        let skip_sep = self.asm.new_label();
        self.asm.bind(copy_loop);
        self.asm
            .branch(copy_done, BranchKind::CompareZero(Reg::X10));
        self.asm.cmp_imm(Reg::X12, 0);
        self.asm.branch(skip_sep, BranchKind::Conditional(Cond::Eq));
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X1, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X6, Reg::X4);
        self.asm.bind(skip_sep);
        self.emit_gc_load_ptr(Reg::X10, 0); // x0 = element (barriered)
        self.asm.mov_reg(Reg::X11, Reg::X0);
        self.asm.ldr_imm(Reg::X2, Reg::X11, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X11, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X6, Reg::X4);
        self.asm.add_reg_imm(Reg::X12, Reg::X12, 1);
        self.emit_gc_load_ptr(Reg::X10, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(copy_done);

        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `replaceAll`(input, pattern, replacement): literal-substring
    /// replacement (not the evaluator's `"[0-9]"` pseudo-regex special
    /// case, and an empty pattern aborts rather than replicating
    /// Rust's between-every-character `str::replace("")` semantics --
    /// both explicit, documented scope reductions from x86_64
    /// parity). Non-overlapping matches, scanning left to right.
    ///
    /// This needs six fixed values alive across the whole two-pass
    /// operation (each of input/pattern/replacement's byte-base
    /// pointer and length) plus a running match count and total
    /// result length -- more than fits resident in registers across
    /// two `emit_alloc` calls without a deliberate spill scheme (this
    /// is exactly the register-pressure wall an earlier attempt at
    /// this routine hit and abandoned). Instead of spilling to
    /// individual stack slots, the six fixed values are written once
    /// into a single 48-byte scratch heap object right after they're
    /// computed, and re-loaded from it by offset wherever needed --
    /// so the only value that must stay resident in a register across
    /// every subsequent `emit_alloc` call is the one pointer to that
    /// object (`x6`), the same one-value-survives-the-call discipline
    /// every other M13 routine already uses (M13 slice 1's `trim` bug
    /// was exactly a missed instance of it).
    fn emit_str_replace_all(&mut self) {
        // x0=input, x1=pattern, x2=replacement. The scratch struct below
        // holds all three as rooted slots, which is both what keeps them
        // alive across the result allocation and what keeps the payload
        // pointers derived from them current if the collector moves them.
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0); // pattern_len
        let pattern_ok = self.asm.new_label();
        self.asm
            .branch(pattern_ok, BranchKind::CompareNonZero(Reg::X3));
        self.emit_fatal_output(b"klassic: replaceAll pattern must not be empty\n");
        self.asm.bind(pattern_ok);

        // The scratch struct lives on the machine stack rather than the GC
        // heap: the collector's sweep walks each region block by block
        // through object headers, so a raw header-less block inside the heap
        // would desynchronise that walk.
        //
        // Slots 0/16/32 hold the three *objects* and are GC roots, so the
        // collector keeps them alive and rewrites them if it moves them;
        // every payload pointer below is re-derived as `object + 8` at the
        // point of use and can therefore never go stale.
        self.asm.sub_sp_imm(48);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        // Scratch layout: [0]=input_bytes_base [8]=input_len
        // [16]=pattern_bytes_base [24]=pattern_len
        // [32]=replacement_bytes_base [40]=replacement_len
        self.asm.ldr_imm(Reg::X7, Reg::X0, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 8); // input_len
        self.asm.str_imm(Reg::X0, Reg::X6, 0); // input object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X1, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.str_imm(Reg::X1, Reg::X6, 16); // pattern object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X2, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 40); // replacement_len
        self.asm.str_imm(Reg::X2, Reg::X6, 32); // replacement object (rooted)
        self.emit_root_address(Reg::X6, 0);
        self.emit_root_address(Reg::X6, 16);
        self.emit_root_address(Reg::X6, 32);

        // Pass 1: count non-overlapping matches.
        self.load_rooted_field(Reg::X8, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8); // payload of the rooted object
        self.asm.ldr_imm(Reg::X9, Reg::X6, 8); // input_len
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.mov_imm64(Reg::X11, 0); // match_count

        let count_loop = self.asm.new_label();
        let count_done = self.asm.new_label();
        let count_is_match = self.asm.new_label();
        self.asm.bind(count_loop);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X0, Reg::X10, Reg::X7);
        self.asm.cmp_reg(Reg::X0, Reg::X9);
        self.asm
            .branch(count_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10); // a_ptr
        self.load_rooted_field(Reg::X1, Reg::X6, 16); // b_ptr = pattern_bytes_base
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8); // payload of the rooted object
        self.asm.mov_reg(Reg::X2, Reg::X7); // len = pattern_len
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X12);
        self.asm
            .branch(count_is_match, BranchKind::CompareNonZero(Reg::X3));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_is_match);
        self.asm.add_reg_imm(Reg::X11, Reg::X11, 1);
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_done);

        // total_content_len = input_len + match_count*(replacement_len - pattern_len)
        self.asm.ldr_imm(Reg::X0, Reg::X6, 40); // replacement_len
        self.asm.ldr_imm(Reg::X1, Reg::X6, 24); // pattern_len
        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X11);
        self.asm.add_reg(Reg::X0, Reg::X9, Reg::X0);

        self.asm.push(Reg::X6);
        self.asm.push(Reg::X0); // total_content_len
        self.emit_alloc_raw_string(Reg::X0); // x5 = result object user pointer
        self.asm.pop(Reg::X12); // total_content_len
        self.asm.pop(Reg::X6); // scratch struct ptr

        self.asm.str_imm(Reg::X12, Reg::X5, 0);

        // Pass 2: copy, substituting at each match.
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.add_reg_imm(Reg::X11, Reg::X5, 8); // dst cursor

        let copy_loop = self.asm.new_label();
        let copy_no_match = self.asm.new_label();
        let copy_is_match = self.asm.new_label();
        let copy_done = self.asm.new_label();
        self.asm.bind(copy_loop);
        self.asm.ldr_imm(Reg::X0, Reg::X6, 8); // input_len
        self.asm.cmp_reg(Reg::X10, Reg::X0);
        self.asm
            .branch(copy_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X0, Reg::X10, Reg::X7);
        self.asm.ldr_imm(Reg::X1, Reg::X6, 8); // input_len
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm
            .branch(copy_no_match, BranchKind::Conditional(Cond::Gt));
        self.load_rooted_field(Reg::X0, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X10);
        self.load_rooted_field(Reg::X1, Reg::X6, 16); // pattern_bytes_base
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8); // payload of the rooted object
        self.asm.mov_reg(Reg::X2, Reg::X7);
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X12);
        self.asm
            .branch(copy_is_match, BranchKind::CompareNonZero(Reg::X3));

        self.asm.bind(copy_no_match);
        self.load_rooted_field(Reg::X0, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X10);
        self.asm.ldrb_post_increment(Reg::X1, Reg::X0);
        self.asm.strb_post_increment(Reg::X1, Reg::X11);
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);

        self.asm.bind(copy_is_match);
        self.load_rooted_field(Reg::X0, Reg::X6, 32); // replacement_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.ldr_imm(Reg::X1, Reg::X6, 40); // replacement_len
        self.emit_copy_bytes(Reg::X1, Reg::X0, Reg::X11, Reg::X2);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(copy_done);

        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.emit_shadow_pop(3); // the three rooted scratch slots
        self.asm.add_sp_imm(48); // then the scratch itself
    }

    /// Build a fresh string object holding `input_bytes_base[start..end]`
    /// (byte offsets, in x0/x1) and push it onto the machine stack.
    /// Expects the split scratch struct in x6, `input_bytes_base` in
    /// x8, `input_len` in x9, scan position in x10, segment-start
    /// offset in x11, and running segment count in x12 -- all six
    /// survive the `emit_alloc` call this needs, via an explicit
    /// push/pop bracket (the one-value-survives-the-call discipline
    /// `emit_str_replace_all` uses, just for six values at once
    /// instead of one).
    fn emit_split_build_segment_and_push(&mut self, start: Reg, end: Reg) {
        self.asm.sub_reg(Reg::X2, end, start); // len = end - start
        self.asm.push(Reg::X6);
        self.asm.push(Reg::X8);
        self.asm.push(Reg::X9);
        self.asm.push(Reg::X10);
        self.asm.push(Reg::X11);
        self.asm.push(Reg::X12);
        self.asm.push(Reg::X2); // len
        self.asm.push(start);
        self.emit_alloc_raw_string(Reg::X2); // x5 = new segment string object
        self.asm.pop(Reg::X0); // start offset
        self.asm.pop(Reg::X2); // len
        self.asm.pop(Reg::X12);
        self.asm.pop(Reg::X11);
        self.asm.pop(Reg::X10);
        self.asm.pop(Reg::X9);
        self.asm.pop(Reg::X8);
        self.asm.pop(Reg::X6);

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        // Re-derive the input's payload from the rooted scratch slot: the
        // allocation above can collect, and once the collector moves objects
        // the x8 saved across it would be a stale interior pointer.
        self.load_rooted_field(Reg::X8, Reg::X6, 0);
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8);
        self.asm.add_reg(Reg::X3, Reg::X8, Reg::X0); // src = payload + start
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst = new object's payload
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X7, Reg::X1);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        // The finished segments queue on the machine stack while the
        // remaining ones are built (each allocates) and are consumed by
        // emit_cons_cell, which pops them as roots -- so they are pushed as
        // roots here.
        self.push_rooted(Reg::X0);
        self.asm.add_reg_imm(Reg::X12, Reg::X12, 1);
    }

    /// `split`(input, delimiter): non-empty-delimiter path, `Rust
    /// str::split`-equivalent semantics (non-overlapping matches
    /// scanned left to right, an empty segment between adjacent
    /// delimiters or at a leading/trailing delimiter). Two-pass-plus-
    /// build design: scan once, building each segment string and
    /// pushing it onto the machine stack in left-to-right order, then
    /// pop them back off (right-to-left, i.e. last segment first) and
    /// `cons` each onto a growing list -- since `cons` prepends, this
    /// naturally reassembles the original left-to-right order.
    ///
    /// Uses the same scratch-heap-struct approach as `replaceAll` for
    /// the two fixed values needed throughout (input/delimiter's
    /// byte-base pointer and length), since that's what actually
    /// solved the register-pressure wall that stalled the earlier
    /// `replaceAll` attempt, generalized here to a 32-byte struct.
    fn emit_str_split_nonempty_delimiter(&mut self) {
        // x0 = input, x1 = delimiter. Machine-stack scratch, not a GC-heap
        // block, and slots 0/16 hold the two *objects* as GC roots: that is
        // what keeps them alive across the segment allocations and what lets
        // every payload pointer be re-derived as `object + 8`, so none can
        // dangle once the collector moves objects (see
        // emit_str_replace_all).
        self.asm.sub_sp_imm(32);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        // Scratch layout: [0]=input_bytes_base [8]=input_len
        // [16]=delimiter_bytes_base [24]=delimiter_len
        self.asm.ldr_imm(Reg::X7, Reg::X0, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 8); // input_len
        self.asm.str_imm(Reg::X0, Reg::X6, 0); // input object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X1, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 24); // delimiter_len
        self.asm.str_imm(Reg::X1, Reg::X6, 16); // delimiter object (rooted)
        self.emit_root_address(Reg::X6, 0);
        self.emit_root_address(Reg::X6, 16);

        self.load_rooted_field(Reg::X8, Reg::X6, 0); // the rooted input object
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8); // its payload
        self.asm.ldr_imm(Reg::X9, Reg::X6, 8); // input_len
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.mov_imm64(Reg::X11, 0); // segment_start
        self.asm.mov_imm64(Reg::X12, 0); // segment_count

        let scan_loop = self.asm.new_label();
        let scan_is_match = self.asm.new_label();
        let scan_done = self.asm.new_label();
        self.asm.bind(scan_loop);
        self.asm.ldr_imm(Reg::X0, Reg::X6, 24); // delimiter_len
        self.asm.add_reg(Reg::X1, Reg::X10, Reg::X0);
        self.asm.cmp_reg(Reg::X1, Reg::X9);
        self.asm
            .branch(scan_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10); // a_ptr
        self.load_rooted_field(Reg::X1, Reg::X6, 16); // the rooted delimiter object
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8); // b_ptr = its payload
        self.asm.ldr_imm(Reg::X2, Reg::X6, 24); // len = delimiter_len
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X7);
        self.asm
            .branch(scan_is_match, BranchKind::CompareNonZero(Reg::X3));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(scan_loop, BranchKind::Unconditional);

        self.asm.bind(scan_is_match);
        self.emit_split_build_segment_and_push(Reg::X11, Reg::X10);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // delimiter_len
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.mov_reg(Reg::X11, Reg::X10);
        self.asm.branch(scan_loop, BranchKind::Unconditional);

        self.asm.bind(scan_done);
        self.emit_split_build_segment_and_push(Reg::X11, Reg::X9);

        // Pop segments back off (last-pushed first) and cons each
        // onto a growing list -- this reassembles left-to-right order.
        self.asm.mov_imm64(Reg::X0, 0); // list = nil
        let cons_loop = self.asm.new_label();
        let cons_done = self.asm.new_label();
        self.asm.bind(cons_loop);
        self.asm
            .branch(cons_done, BranchKind::CompareZero(Reg::X12));
        self.emit_cons_cell();
        self.asm.sub_reg_imm(Reg::X12, Reg::X12, 1);
        self.asm.branch(cons_loop, BranchKind::Unconditional);
        self.asm.bind(cons_done);
        self.emit_shadow_pop(2); // the two rooted scratch slots
        self.asm.add_sp_imm(32); // then the scratch itself
    }

    /// `split`(input, ""): each UTF-8 character becomes its own
    /// one-character list element. Scans left to right, treating any
    /// byte whose top two bits aren't `10` (a UTF-8 continuation
    /// byte) as the start of a new character -- the same detection
    /// `emit_str_char_count`/`emit_str_reverse` already use. Shares
    /// `emit_split_build_segment_and_push`'s scratch-object
    /// registers (x6/x8/x9/x10/x11/x12) even though there's no
    /// delimiter scratch struct here; x6 is simply an unused
    /// push/pop round-trip in this path (harmless, since nothing
    /// reads it back).
    fn emit_str_split_chars(&mut self) {
        // x0 = input. A one-slot machine-stack scratch holds the object as a
        // GC root, so the segment builder can re-derive the payload pointer
        // after each allocation instead of carrying a stale one (see
        // emit_str_split_nonempty_delimiter).
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        self.asm.str_imm(Reg::X0, Reg::X6, 0);
        self.emit_root_address(Reg::X6, 0);
        self.asm.ldr_imm(Reg::X9, Reg::X0, 0); // input_len
        self.asm.add_reg_imm(Reg::X8, Reg::X0, 8); // input_bytes_base
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.mov_imm64(Reg::X12, 0); // char_count

        let scan_loop = self.asm.new_label();
        let scan_done = self.asm.new_label();
        let continuation_loop = self.asm.new_label();
        let char_end_found = self.asm.new_label();
        self.asm.bind(scan_loop);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm
            .branch(scan_done, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_reg(Reg::X11, Reg::X10); // char_start = pos
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1); // consume the lead byte

        self.asm.bind(continuation_loop);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm
            .branch(char_end_found, BranchKind::Conditional(Cond::Ge));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10);
        self.asm.ldrb(Reg::X1, Reg::X0);
        self.asm.lsr_imm(Reg::X1, Reg::X1, 6);
        self.asm.cmp_imm(Reg::X1, 2);
        self.asm
            .branch(char_end_found, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1); // consume continuation byte
        self.asm
            .branch(continuation_loop, BranchKind::Unconditional);

        self.asm.bind(char_end_found);
        self.emit_split_build_segment_and_push(Reg::X11, Reg::X10);
        self.asm.branch(scan_loop, BranchKind::Unconditional);
        self.asm.bind(scan_done);

        self.asm.mov_imm64(Reg::X0, 0); // list = nil
        let cons_loop = self.asm.new_label();
        let cons_done = self.asm.new_label();
        self.asm.bind(cons_loop);
        self.asm
            .branch(cons_done, BranchKind::CompareZero(Reg::X12));
        self.emit_cons_cell();
        self.asm.sub_reg_imm(Reg::X12, Reg::X12, 1);
        self.asm.branch(cons_loop, BranchKind::Unconditional);
        self.asm.bind(cons_done);
        self.emit_shadow_pop(1); // the rooted scratch slot
        self.asm.add_sp_imm(16); // then the scratch itself
    }

    /// `split`(input, delimiter): dispatches to the empty-delimiter
    /// (per-character) or non-empty-delimiter path.
    fn emit_str_split(&mut self) {
        // x0 = input, x1 = delimiter
        self.asm.push(Reg::X0);
        self.asm.push(Reg::X1);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0); // delimiter_len
        let non_empty = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm
            .branch(non_empty, BranchKind::CompareNonZero(Reg::X2));
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.emit_str_split_chars();
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(non_empty);
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.emit_str_split_nonempty_delimiter();
        self.asm.bind(done);
    }

    fn emit_str_char_count(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_imm64(Reg::X4, 0);
        let count_loop = self.asm.new_label();
        let done = self.asm.new_label();
        let continuation = self.asm.new_label();
        self.asm.bind(count_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X2));
        self.asm.ldrb_post_increment(Reg::X5, Reg::X3);
        self.asm.lsr_imm(Reg::X5, Reg::X5, 6);
        self.asm.cmp_imm(Reg::X5, 2);
        self.asm
            .branch(continuation, BranchKind::Conditional(Cond::Eq));
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm.bind(continuation);
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X4);
    }

    /// Advance over up to x5 UTF-8 characters: x3 = byte pointer
    /// (advanced), x4 = remaining bytes (decremented), x5 destroyed,
    /// x6 clobbered. Stops early when the bytes run out, which is
    /// what clamps out-of-range indices.
    fn emit_skip_chars(&mut self) {
        let scan_loop = self.asm.new_label();
        let done = self.asm.new_label();
        let char_done = self.asm.new_label();
        let continuation_loop = self.asm.new_label();
        self.asm.bind(scan_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X5));
        self.asm.branch(done, BranchKind::CompareZero(Reg::X4));
        // Consume the lead byte, then any continuation bytes (top
        // bits `10`).
        self.asm.ldrb_post_increment(Reg::X6, Reg::X3);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm.bind(continuation_loop);
        self.asm.branch(char_done, BranchKind::CompareZero(Reg::X4));
        self.asm.ldrb(Reg::X6, Reg::X3);
        self.asm.lsr_imm(Reg::X6, Reg::X6, 6);
        self.asm.cmp_imm(Reg::X6, 2);
        self.asm
            .branch(char_done, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm
            .branch(continuation_loop, BranchKind::Unconditional);
        self.asm.bind(char_done);
        self.asm.sub_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(scan_loop, BranchKind::Unconditional);
        self.asm.bind(done);
    }

    /// `substring(s, start, end)` with the evaluator's semantics:
    /// char-indexed, negatives clamp to 0, everything clamps to the
    /// string, `end < start` yields the empty string. In: s = x0,
    /// start = x1, end = x2; out: fresh object pointer in x0.
    fn emit_substring(&mut self) {
        // Clamp negative indices to zero.
        for reg in [Reg::X1, Reg::X2] {
            let non_negative = self.asm.new_label();
            self.asm.cmp_imm(reg, 0);
            self.asm
                .branch(non_negative, BranchKind::Conditional(Cond::Ge));
            self.asm.mov_imm64(reg, 0);
            self.asm.bind(non_negative);
        }
        // First scan: skip `start` characters from the payload. x9 keeps
        // the source object itself (emit_skip_chars only touches x3-x6) so
        // that it stays reachable across the allocation below, from which
        // the slice pointer is re-derived.
        self.asm.mov_reg(Reg::X9, Reg::X0);
        self.asm.ldr_imm(Reg::X4, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_reg(Reg::X5, Reg::X1);
        // chars to take = max(end - start, 0); computed before the
        // scans clobber x1/x2.
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.emit_skip_chars();
        // x0 is free now: keep the slice's first byte there.
        self.asm.mov_reg(Reg::X0, Reg::X3);
        let non_negative_take = self.asm.new_label();
        self.asm.cmp_imm(Reg::X2, 0);
        self.asm
            .branch(non_negative_take, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.bind(non_negative_take);
        // Second scan: advance over the characters being taken.
        self.asm.mov_reg(Reg::X5, Reg::X2);
        self.emit_skip_chars();
        // Slice byte length and its offset within the source object, then
        // allocate (which can collect) and copy from the re-derived slice.
        self.asm.sub_reg(Reg::X2, Reg::X3, Reg::X0);
        self.asm.sub_reg(Reg::X1, Reg::X0, Reg::X9); // slice offset
        self.asm.push(Reg::X1); // a scalar
        self.push_rooted(Reg::X9); // the source object
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X9);
        self.asm.pop(Reg::X1);
        self.asm.add_reg(Reg::X0, Reg::X9, Reg::X1); // re-derived slice
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X0, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `toString` of the integer in x0 → fresh string object in x0.
    fn emit_int_to_str(&mut self) {
        self.asm.sub_sp_imm(32);
        self.asm.emit_int_digits(false);
        self.asm.add_reg_sp_imm(Reg::X2, 32);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.emit_alloc_raw_string(Reg::X2);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X1, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.add_sp_imm(32);
    }

    /// Write the Double whose bits are in x0 to stdout, no newline.
    /// The scratch buffer lives on the machine stack, so nothing about it
    /// needs the collector's attention.
    fn emit_print_double(&mut self) {
        self.asm.sub_sp_imm(DOUBLE_BUFFER_BYTES);
        self.asm.add_reg_sp_imm(Reg::X12, 0);
        self.emit_runtime_double_ascii(Reg::X12, Precision::Double);
        self.asm.mov_imm64(Reg::X0, STDOUT_FD);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
        self.emit_gen_native_syscall();
        self.asm.add_sp_imm(DOUBLE_BUFFER_BYTES);
    }

    /// `toString` of the Double in x0 -> fresh string object in x0. The
    /// Double sibling of `emit_int_to_str`, and copied out of the stack
    /// buffer the same way, so the allocation that follows cannot disturb
    /// the bytes it is about to copy.
    fn emit_double_to_str(&mut self) {
        self.emit_number_to_str(Precision::Double);
    }

    fn emit_number_to_str(&mut self, precision: Precision) {
        self.asm.sub_sp_imm(DOUBLE_BUFFER_BYTES);
        self.asm.add_reg_sp_imm(Reg::X12, 0);
        self.emit_runtime_double_ascii(Reg::X12, precision);
        self.emit_alloc_raw_string(Reg::X2);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X1, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.add_sp_imm(DOUBLE_BUFFER_BYTES);
    }

    /// Render the Double whose raw bits are in x0 into the
    /// `DOUBLE_BUFFER_BYTES` buffer at `buffer`, leaving the first byte's
    /// address in x1 and the length in x2. The text is Rust's `Display`
    /// for `f64` -- shortest round-trip digits, fixed notation, `NaN` /
    /// `inf` -- from the formatter shared with x86-64
    /// (`double_format.rs`). Clobbers x0-x11; the caller reserves and
    /// releases the stack space.
    fn emit_runtime_double_ascii(&mut self, buffer: Reg, precision: Precision) {
        use portable_asm::{PortableAsm, Reg as P};
        let (entry, table) = match self.double_format {
            Some(routine) => routine,
            None => {
                while !self.asm.rodata.len().is_multiple_of(16) {
                    self.asm.rodata.push(0);
                }
                let table = self.asm.intern_rodata(&crate::double_format::pow5_table());
                let entry = self.asm.new_label();
                self.double_format = Some((entry, table));
                (entry, table)
            }
        };
        let entry = match precision {
            Precision::Double => entry,
            Precision::Single => match self.float32_format {
                Some(entry) => entry,
                None => {
                    let entry = self.asm.new_label();
                    self.float32_format = Some(entry);
                    entry
                }
            },
        };
        self.asm.mov_reg(Reg::X5, Reg::X0); // V7 = bits
        self.asm.mov_reg(Reg::X4, buffer); // V6 = scratch
        PortableAsm::mov_data_addr(&mut self.asm, P::V2, PortDataAddr::Rodata(table));
        PortableAsm::call_label(&mut self.asm, entry);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.mov_reg(Reg::X1, Reg::X4);
    }

    /// Convert the value in x0, of type `ty`, into a string object in x0.
    ///
    /// Shared by the two places that need a value's text without printing it:
    /// a `#{...}` hole and `toString`. They rendered different sets before --
    /// a hole took a collection or an enum, `toString` took only the scalars --
    /// which is not a difference anyone writing the program would expect.
    /// `context` names the caller for the refusal a type neither can render.
    fn emit_value_to_str(
        &mut self,
        ty: ValueType,
        context: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        match ty {
            ValueType::Str => {}
            ValueType::Int => self.emit_int_to_str(),
            ValueType::Double => self.emit_double_to_str(),
            ValueType::Bool => self.emit_bool_to_str(),
            // A collection renders the way `println` renders it, through the
            // same builder.
            ValueType::List(elem) => self.emit_list_to_str(elem, "[", "]", span)?,
            ValueType::Set(elem) => self.emit_list_to_str(elem, "%(", ")", span)?,
            ValueType::EmptyList => self.emit_interned_string("[]"),
            ValueType::EmptySet => self.emit_interned_string("%()"),
            ValueType::EmptyMap => self.emit_interned_string("%[]"),
            ValueType::Enum(shape) => self.emit_enum_to_str(shape, span)?,
            ValueType::LoweredEnum(index) => self.emit_lowered_enum_to_str(index, span)?,
            other => {
                return Err(unsupported(
                    span,
                    &format!("{context} {}", type_display_name(other)),
                ));
            }
        }
        Ok(())
    }

    /// A fixed string as a fresh heap object in x0.
    fn emit_interned_string(&mut self, text: &str) {
        let offset = self.asm.intern_string_object(text);
        self.asm.load_rodata_address(Reg::X0, offset);
        self.emit_heap_string_copy();
    }

    /// `toString` of the Bool in x0 → interned "true"/"false" object.
    fn emit_bool_to_str(&mut self) {
        let false_label = self.asm.new_label();
        let end_label = self.asm.new_label();
        let true_offset = self.asm.intern_string_object("true");
        let false_offset = self.asm.intern_string_object("false");
        self.asm
            .branch(false_label, BranchKind::CompareZero(Reg::X0));
        self.asm.load_rodata_address(Reg::X0, true_offset);
        self.asm.branch(end_label, BranchKind::Unconditional);
        self.asm.bind(false_label);
        self.asm.load_rodata_address(Reg::X0, false_offset);
        self.asm.bind(end_label);
        // Like any other literal, hand back a heap copy so the result is a
        // traceable object rather than an image address.
        self.emit_heap_string_copy();
    }

    /// Build a record object from `count` field values pushed onto
    /// the machine stack in declaration order → object pointer in x0.
    fn emit_record_object(&mut self, count: usize) {
        // M6: a GC-shaped POINTER_RECORD -- every field is a heap pointer
        // (scalar fields were boxed by the caller as they were evaluated),
        // so the collector can trace the payload uniformly. The 16-byte
        // header shifts the user pointer to block + 16, but fields still
        // live at [user_ptr + position*8], so field access is unchanged.
        self.emit_gc_alloc_object(count, crate::gc_shape::BuiltinShape::PointerRecord); // x0 = user ptr
        for position in (0..count).rev() {
            // The caller parked each field as a rooted machine-stack slot.
            self.pop_rooted(Reg::X1);
            self.emit_gc_store_field(Reg::X0, (position * 8) as u32, Reg::X1);
        }
    }

    /// Prepend a cons cell: head value on top of the machine stack,
    /// tail pointer in x0 → fresh cell pointer in x0.
    ///
    /// M6: a GC-shaped `POINTER_RECORD` with two pointer slots
    /// `[head][next]`. The head on the stack is already a pointer -- a
    /// scalar head was boxed by the caller, a string/list/record head is
    /// a pointer already -- and `next` in x0 is a cell pointer or 0
    /// (nil), so the collector can trace both slots uniformly. The
    /// 16-byte header shifts the user pointer to block + 16, but the head
    /// and next still live at `[cell + 0]`/`[cell + 8]`, so every list
    /// read keeps the same offsets.
    fn emit_cons_cell(&mut self) {
        // Both `next` (parked here) and `head` (parked by the caller) are
        // heap references waiting across an allocation, so both machine-
        // stack slots are GC roots for that window.
        self.push_rooted(Reg::X0); // `next`
        self.emit_gc_alloc_object(2, crate::gc_shape::BuiltinShape::PointerRecord); // x0 = user ptr
        self.pop_rooted(Reg::X1);
        self.emit_gc_store_field(Reg::X0, 8, Reg::X1); // next
        self.pop_rooted(Reg::X1);
        self.emit_gc_store_field(Reg::X0, 0, Reg::X1); // head
    }

    /// Compare the element in x0 against the one in x1 -> x0 = Bool, where
    /// the right side is still boxed. Shared by the map builtins' scans, which
    /// all had the same shape and all compared a heap element by address:
    /// `Map#containsValue(%[1: Sm(1)], Sm(1))` answered false because the two
    /// `Sm(1)`s were two allocations.
    fn emit_elem_eq_boxed_rhs(&mut self, elem: ListElem) {
        if elem == ListElem::Str {
            self.emit_str_eq();
            return;
        }
        let elem_ty = elem_value_type(elem);
        if is_boxed_scalar(elem_ty) {
            self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
        }
        if matches!(
            elem_ty,
            ValueType::LoweredEnum(_) | ValueType::Enum(_) | ValueType::Record(_) | ValueType::Ptr
        ) {
            let deep_equal = self.gc_deep_equal_label();
            self.asm.mov_reg(Reg::X5, Reg::X0);
            self.asm.mov_reg(Reg::X4, Reg::X1);
            self.asm.branch(deep_equal, BranchKind::Link);
            return;
        }
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.cset(Reg::X0, Cond::Eq);
    }

    /// Get/create the lazily-emitted membership-scan routine label for
    /// an element type. Both the routines take `x0` = list head and
    /// `x1` = candidate and return a Bool in `x0`.
    fn member_label(&mut self, elem: ListElem) -> Label {
        let slot = match elem {
            ListElem::Str => &mut self.member_string_label,
            ListElem::LoweredEnum(_)
            | ListElem::Enum(_)
            | ListElem::Record(_)
            | ListElem::Nested { .. } => &mut self.member_deep_label,
            _ => &mut self.member_scalar_label,
        };
        match slot {
            Some(label) => *label,
            None => {
                let label = self.asm.new_label();
                *slot = Some(label);
                label
            }
        }
    }

    fn reverse_label(&mut self) -> Label {
        match self.list_reverse_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.list_reverse_label = Some(label);
                label
            }
        }
    }

    /// Compile a `%(...)` set literal: each element is added to a
    /// cons-list accumulator only if a membership scan does not find
    /// it, so duplicates collapse to their first occurrence. The
    /// accumulator ends up in reverse-insertion order, so a final
    /// reverse restores insertion order for printing.
    fn set_literal(&mut self, elements: &[Expr], span: Span) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        // Frame slot for the partial set; survives the bl calls below.
        // It holds a heap reference across the cons allocations, so it is
        // rooted like a named binding (its root is dropped with the
        // enclosing scope; the slot is never reused).
        let acc = self.reserve_locals(8);
        self.asm.mov_imm64(Reg::X0, 0); // nil
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);

        let mut elem_ty = None;
        for element in elements {
            let ty = self.expression(element)?;
            let Some(this) = list_elem_of(ty) else {
                return Err(unsupported(element.span(), "a set element of this type"));
            };
            if *elem_ty.get_or_insert(this) != this {
                return Err(unsupported(span, "mixed set element types"));
            }
            // Is the candidate (x0) already in the partial set?
            self.asm.mov_reg(Reg::X1, Reg::X0);
            self.push_rooted(Reg::X1); // candidate survives the bl
            self.load_slot(Reg::X0, acc);
            let member = self.member_label(this);
            self.asm.branch(member, BranchKind::Link);
            let skip = self.asm.new_label();
            self.asm.branch(skip, BranchKind::CompareNonZero(Reg::X0));
            // Absent: prepend the candidate to the accumulator. Box a
            // scalar candidate so the cons cell's head slot is a pointer.
            self.pop_rooted(Reg::X1);
            self.asm.mov_reg(Reg::X0, Reg::X1);
            if is_boxed_scalar(elem_value_type(this)) {
                self.emit_box_scalar();
            }
            self.push_rooted(Reg::X0); // head for emit_cons_cell
            self.load_slot(Reg::X0, acc);
            self.emit_cons_cell();
            self.store_slot(Reg::X0, acc);
            let after = self.asm.new_label();
            self.asm.branch(after, BranchKind::Unconditional);
            self.asm.bind(skip);
            self.pop_rooted(Reg::X1); // discard the candidate
            self.asm.bind(after);
        }

        self.load_slot(Reg::X0, acc);
        let reverse = self.reverse_label();
        self.asm.branch(reverse, BranchKind::Link);
        self.close_temp_roots(mark);
        Ok(match elem_ty {
            Some(elem) => ValueType::Set(elem),
            None => ValueType::EmptySet,
        })
    }

    /// `%["a": 1 "b": 2]`: an insertion-ordered chain of entries, each entry a
    /// two-slot cell `[key][value]`.
    ///
    /// Keys have to be literals. That is a semantic limit rather than a
    /// representational one: the evaluator lets a later entry overwrite an
    /// earlier one's value while keeping the earlier one's *position*, and with
    /// literal keys that resolution happens here at compile time instead of
    /// needing to mutate an entry. A computed key is reported as unsupported
    /// rather than quietly dropping the overwrite.
    fn map_literal(
        &mut self,
        entries: &[(Expr, Expr)],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let mut ordered: Vec<(&Expr, &Expr)> = Vec::new();
        let mut seen: Vec<String> = Vec::new();
        for (key, value) in entries {
            let Some(literal) = literal_key(key) else {
                return Err(unsupported(key.span(), "a map key that is not a literal"));
            };
            match seen.iter().position(|previous| *previous == literal) {
                Some(at) => ordered[at].1 = value,
                None => {
                    seen.push(literal);
                    ordered.push((key, value));
                }
            }
        }

        // Frame slot for the partial map, rooted like the set literal's: it
        // holds a heap reference across every allocation below.
        let acc = self.reserve_locals(8);
        self.asm.mov_imm64(Reg::X0, 0); // nil
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);

        let mut key_elem = None;
        let mut value_elem = None;
        for (key, value) in ordered {
            let key_ty = self.expression(key)?;
            let Some(this_key) = list_elem_of(key_ty) else {
                return Err(unsupported(key.span(), "a map key of this type"));
            };
            if *key_elem.get_or_insert(this_key) != this_key {
                return Err(unsupported(span, "mixed map key types"));
            }
            if is_boxed_scalar(key_ty) {
                self.emit_box_scalar();
            }
            // The key waits on the machine stack as a root while the value is
            // evaluated, then becomes the entry's head.
            self.push_rooted(Reg::X0);
            let value_ty = self.expression(value)?;
            let Some(this_value) = list_elem_of(value_ty) else {
                return Err(unsupported(value.span(), "a map value of this type"));
            };
            if *value_elem.get_or_insert(this_value) != this_value {
                return Err(unsupported(span, "mixed map value types"));
            }
            if is_boxed_scalar(value_ty) {
                self.emit_box_scalar();
            }
            self.emit_cons_cell(); // entry = [key][value]
            self.push_rooted(Reg::X0);
            self.load_slot(Reg::X0, acc);
            self.emit_cons_cell(); // chain cell = [entry][rest]
            self.store_slot(Reg::X0, acc);
        }

        self.load_slot(Reg::X0, acc);
        let reverse = self.reverse_label();
        self.asm.branch(reverse, BranchKind::Link);
        self.close_temp_roots(mark);
        Ok(match (key_elem, value_elem) {
            (Some(key), Some(value)) => ValueType::Map(key, value),
            _ => ValueType::EmptyMap,
        })
    }

    /// The length of the cons-cell chain in x0 -> x0. Lists, sets and maps are
    /// all the same chain, so they all count the same way.
    fn emit_chain_length(&mut self) {
        let count_loop = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        // The barriered next-reads clobber x0, so the running count lives in
        // x2 (which the barrier preserves) until the end.
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.bind(count_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
        self.emit_gc_load_ptr(Reg::X1, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X2);
    }

    /// Prepend a fresh `[key][value]` entry, taken from those two slots, to
    /// the chain in `acc`.
    fn emit_put_entry(&mut self, key_slot: u32, value_slot: u32, acc: u32) {
        self.load_slot(Reg::X0, key_slot);
        self.push_rooted(Reg::X0);
        self.load_slot(Reg::X0, value_slot);
        self.emit_cons_cell(); // entry = [key][value]
        self.push_rooted(Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_cons_cell(); // chain cell = [entry][rest]
        self.store_slot(Reg::X0, acc);
    }

    /// The entry whose key equals the one in x1, or 0 when there is none:
    /// x0 = map chain, x1 = key (a boxed scalar or a string pointer)
    /// -> x0 = entry pointer or 0.
    ///
    /// The wanted key, the cursor and the candidate entry all live in a
    /// machine-stack scratch frame because the string comparison clobbers the
    /// low registers; they are rooted, since a comparison of string keys can
    /// be reached across a load barrier that relocates.
    fn emit_map_lookup(&mut self, key: ListElem) {
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let done = self.asm.new_label();
        self.push_rooted(Reg::X1); // wanted key
        self.push_rooted(Reg::X0); // cursor
        self.asm.bind(loop_start);
        self.pop_rooted(Reg::X2);
        self.push_rooted(Reg::X2); // peek the cursor
        self.asm.branch(done, BranchKind::CompareZero(Reg::X2));
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = entry (barriered)
        self.push_rooted(Reg::X0); // the entry is the answer if the key matches
        self.emit_gc_load_ptr(Reg::X0, 0); // x0 = this entry's key
        if is_boxed_scalar(elem_value_type(key)) {
            self.emit_unbox_scalar();
        }
        // The wanted key sits two rooted slots below the entry, and each
        // pushed slot is 16 bytes wide here.
        self.asm.add_reg_sp_imm(Reg::X1, 32);
        self.load_rooted_field(Reg::X1, Reg::X1, 0);
        match key {
            ListElem::Str => self.emit_str_eq(),
            _ => {
                if is_boxed_scalar(elem_value_type(key)) {
                    self.asm.ldr_imm(Reg::X1, Reg::X1, 0); // unbox the wanted key
                }
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.cset(Reg::X0, Cond::Eq);
            }
        }
        self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
        self.pop_rooted(Reg::X2); // discard this entry
        self.pop_rooted(Reg::X2); // the cursor
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next (barriered)
        self.push_rooted(Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.pop_rooted(Reg::X0); // the matching entry
        self.pop_rooted(Reg::X2); // the cursor
        self.pop_rooted(Reg::X2); // the wanted key
        let end = self.asm.new_label();
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(done);
        self.pop_rooted(Reg::X2); // the cursor
        self.pop_rooted(Reg::X2); // the wanted key
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// println of the map in x0 in the evaluator's format: `%[k: v, k2: v2]`.
    fn emit_println_map(
        &mut self,
        key: ListElem,
        value: ListElem,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.emit_print_map(key, value, span)?;
        self.emit_native_output(STDOUT_FD, b"\n");
        Ok(())
    }

    /// The same rendering without the trailing newline, so a map can be an
    /// element of something else -- a list of maps is what grouping produces.
    fn emit_print_map(
        &mut self,
        key: ListElem,
        value: ListElem,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let loop_start = self.asm.new_label();
        let close = self.asm.new_label();
        self.push_rooted(Reg::X0); // cursor
        self.emit_native_output(STDOUT_FD, b"%[");
        self.pop_rooted(Reg::X3);
        self.push_rooted(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.asm.bind(loop_start);
        self.pop_rooted(Reg::X3);
        self.push_rooted(Reg::X3);
        self.emit_gc_load_ptr(Reg::X3, 0); // x0 = entry (barriered)
        self.push_rooted(Reg::X0); // the entry survives printing the key
        self.emit_gc_load_ptr(Reg::X0, 0); // x0 = key
        if is_boxed_scalar(elem_value_type(key)) {
            self.emit_unbox_scalar();
        }
        self.emit_print_elem(key, span)?;
        self.emit_native_output(STDOUT_FD, b": ");
        self.pop_rooted(Reg::X3); // the entry
        self.emit_gc_load_ptr(Reg::X3, 8); // x0 = value
        if is_boxed_scalar(elem_value_type(value)) {
            self.emit_unbox_scalar();
        }
        self.emit_print_elem(value, span)?;
        self.pop_rooted(Reg::X3); // the cursor
        self.emit_gc_load_ptr(Reg::X3, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.push_rooted(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.emit_native_output(STDOUT_FD, b", ");
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(close);
        self.pop_rooted(Reg::X3); // discard the cursor
        self.emit_native_output(STDOUT_FD, b"]");
        Ok(())
    }

    /// println of the set in x0 in the evaluator's format: `%(e1, e2)`.
    fn emit_println_set(&mut self, elem: ListElem, span: Span) -> Result<(), Diagnostic> {
        let loop_start = self.asm.new_label();
        let close = self.asm.new_label();
        self.push_rooted(Reg::X0);
        self.emit_native_output(STDOUT_FD, b"%(");
        self.pop_rooted(Reg::X3);
        self.push_rooted(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.asm.bind(loop_start);
        self.pop_rooted(Reg::X3);
        self.push_rooted(Reg::X3);
        self.emit_gc_load_ptr(Reg::X3, 0); // x0 = element (barriered)
        // Scalar elements are boxed in the cell; unbox before printing
        // (string elements are already the pointer).
        if is_boxed_scalar(elem_value_type(elem)) {
            self.emit_unbox_scalar();
        }
        self.emit_print_elem(elem, span)?;
        self.pop_rooted(Reg::X3);
        self.emit_gc_load_ptr(Reg::X3, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.push_rooted(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.emit_native_output(STDOUT_FD, b", ");
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(close);
        self.pop_rooted(Reg::X3);
        self.emit_native_output(STDOUT_FD, b")\n");
        Ok(())
    }

    /// `bl`-called scalar membership scan: x0 = list, x1 = candidate
    /// (a raw Int/Bool qword) → x0 = Bool. No frame: it calls nothing.
    fn emit_member_scalar_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.mov_reg(Reg::X2, Reg::X0); // cursor
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X2));
        // Both cell slots are heap pointers, so both reads are barriered
        // (x0/x8 clobbered, the cursor x2 and candidate x1 preserved). The
        // scalar inside the box is a plain load.
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = boxed element pointer
        self.asm.ldr_imm(Reg::X3, Reg::X0, 0); // unbox to the raw scalar
        self.asm.cmp_reg(Reg::X3, Reg::X1);
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.ret();
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ret();
    }

    /// `bl`-called deep membership scan: x0 = list, x1 = candidate (a heap
    /// pointer) -> x0 = Bool. Compares with `gc_deep_equal`, the routine `==`
    /// already uses on a heap value, so a set removes a duplicate enum the way
    /// the evaluator does.
    ///
    /// `gc_deep_equal` takes its operands in x5 and x4 (`V7`/`V6` in the
    /// portable register naming) and is free to clobber x0-x9, so the cursor
    /// and candidate are kept in a stack scratch addressed off x10 -- above
    /// everything the callee can see.
    fn emit_member_deep_routine(&mut self, label: Label) {
        let deep_equal = self.gc_deep_equal_label();
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X10, 0);
        self.asm.str_imm(Reg::X1, Reg::X10, 0); // candidate
        self.asm.str_imm(Reg::X0, Reg::X10, 8); // cursor
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.add_reg_sp_imm(Reg::X10, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X10, 8);
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X2));
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = this element
        self.asm.add_reg_sp_imm(Reg::X10, 0);
        self.asm.mov_reg(Reg::X5, Reg::X0);
        self.asm.ldr_imm(Reg::X4, Reg::X10, 0); // the candidate
        self.asm.branch(deep_equal, BranchKind::Link);
        // The callee restores sp but not x10, so the scratch base is
        // re-derived rather than kept live across the call.
        self.asm.add_reg_sp_imm(Reg::X10, 0);
        self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
        self.asm.ldr_imm(Reg::X2, Reg::X10, 8);
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next
        self.asm.add_reg_sp_imm(Reg::X10, 0);
        self.asm.str_imm(Reg::X0, Reg::X10, 8);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        self.asm.add_sp_imm(16);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// `bl`-called string membership scan: x0 = list, x1 = candidate
    /// (a string pointer) → x0 = Bool. The candidate and cursor live
    /// in a 16-byte stack scratch addressed off x5, which the inlined
    /// `str_eq` (using x0-x4/x6/x7) never touches.
    fn emit_member_string_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X5, 0); // scratch base
        self.asm.str_imm(Reg::X1, Reg::X5, 0); // candidate
        self.asm.mov_reg(Reg::X2, Reg::X0); // cursor
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X2));
        self.asm.str_imm(Reg::X2, Reg::X5, 8); // save cursor
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = element (barriered)
        self.asm.ldr_imm(Reg::X1, Reg::X5, 0); // candidate
        self.emit_str_eq();
        self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
        self.asm.ldr_imm(Reg::X2, Reg::X5, 8); // restore cursor
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.add_sp_imm(16);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.ret();
        self.asm.bind(not_found);
        self.asm.add_sp_imm(16);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ret();
    }

    /// `bl`-called cons-list reverse: x0 = list → x0 = fresh reversed
    /// list. Needs a frame record because it allocates (which can
    /// `bl` the heap-grow routine).
    fn emit_list_reverse_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.asm.mov_imm64(Reg::X1, 0); // acc = nil
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        // Both cell slots are heap pointers: read them through the barrier,
        // holding the cursor in x9 (which the barrier preserves).
        self.asm.mov_reg(Reg::X9, Reg::X0); // cursor
        self.emit_gc_load_ptr(Reg::X9, 0); // x0 = head
        self.asm.mov_reg(Reg::X2, Reg::X0); // head
        self.emit_gc_load_ptr(Reg::X9, 8); // x0 = next -- advance input
        // Build the reversed cell. All three live values -- the input cursor
        // (x0), the accumulator (x1) and the head being moved (x2) -- are
        // heap references that have to survive an allocation that can
        // collect, so each is parked as a root and taken back afterwards
        // (which also picks up their post-relocation addresses).
        self.push_rooted(Reg::X0);
        self.push_rooted(Reg::X1);
        self.push_rooted(Reg::X2);
        self.emit_gc_alloc_object(2, crate::gc_shape::BuiltinShape::PointerRecord);
        self.asm.mov_reg(Reg::X3, Reg::X0); // the fresh cell
        self.pop_rooted(Reg::X2); // head
        self.pop_rooted(Reg::X1); // acc
        self.pop_rooted(Reg::X0); // cursor
        self.emit_gc_store_field(Reg::X3, 0, Reg::X2); // head
        self.emit_gc_store_field(Reg::X3, 8, Reg::X1); // next = acc
        self.asm.mov_reg(Reg::X1, Reg::X3); // acc = the new cell (raw)
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X1);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// Print one element value in x0 without a newline; clobbers
    /// x0-x5/x16.
    fn emit_print_elem(&mut self, elem: ListElem, span: Span) -> Result<(), Diagnostic> {
        match elem {
            ListElem::Double => {
                self.emit_print_double();
            }
            ListElem::Enum(shape) => {
                self.emit_print_enum_inline(shape, span)?;
            }
            ListElem::LoweredEnum(index) => {
                self.emit_print_lowered_enum(index, span)?;
            }
            ListElem::Map(key, value) => {
                self.emit_print_map(key.as_elem(), value.as_elem(), span)?;
            }
            ListElem::Record(index) => {
                self.emit_print_record_inline(index, span)?;
            }
            // A nested element is a list: build its text with the same
            // renderer and write that. The recursion is at codegen time and
            // terminates because the depth decreases.
            ListElem::Nested { .. } => {
                let inner = elem
                    .nested_inner()
                    .expect("a nested element is a list of its inner element");
                self.emit_list_to_str(inner, "[", "]", span)?;
                self.emit_print_str_fragment();
            }
            ListElem::Int => {
                self.asm.sub_sp_imm(32);
                self.asm.emit_int_digits(false);
                self.asm.add_reg_sp_imm(Reg::X2, 32);
                self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
                self.asm.mov_imm64(Reg::X0, STDOUT_FD);
                self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
                self.emit_gen_native_syscall();
                self.asm.add_sp_imm(32);
            }
            ListElem::Str => {
                self.emit_print_str_fragment();
            }
            ListElem::Bool => {
                let false_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(false_label, BranchKind::CompareZero(Reg::X0));
                self.emit_native_output(STDOUT_FD, b"true");
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(false_label);
                self.emit_native_output(STDOUT_FD, b"false");
                self.asm.bind(end_label);
            }
        }
        Ok(())
    }

    /// println of the record object in x0 in the evaluator's format:
    /// `#Name(v1, v2)` for nominal records, `#(v1, v2)` for
    /// structural shapes. Scalar and string fields only for now.
    fn emit_println_record(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        self.emit_print_record_inline(index, span)?;
        self.emit_native_output(STDOUT_FD, b"\n");
        Ok(())
    }

    /// The same rendering without the newline, which is what a record nested
    /// inside a list or another record needs. A record that (transitively)
    /// holds itself would print forever, so the stack of records being
    /// rendered is checked rather than recursed into.
    fn emit_print_record_inline(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        if self.printing_records.contains(&index) {
            return Err(unsupported(span, "printing a record that holds itself"));
        }
        self.printing_records.push(index);
        let result = self.emit_print_record_fields(index, span);
        self.printing_records.pop();
        result
    }

    fn emit_print_record_fields(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        let info = &self.records[index as usize];
        let opener = format!("#{}(", info.name);
        let fields = info.fields.clone();
        for (_, ty) in &fields {
            if list_elem_of(*ty).is_none() && !matches!(ty, ValueType::Nullable(_)) {
                return Err(unsupported(span, "printing a record with this field type"));
            }
        }
        self.push_rooted(Reg::X0); // the object survives the writes
        self.emit_native_output(STDOUT_FD, opener.as_bytes());
        for (position, (_, ty)) in fields.iter().enumerate() {
            if position > 0 {
                self.emit_native_output(STDOUT_FD, b", ");
            }
            self.pop_rooted(Reg::X0);
            self.push_rooted(Reg::X0);
            self.emit_gc_load_ptr(Reg::X0, (position * 8) as u32); // barriered
            // A field that may not be there -- `Map#get`'s answer is the one
            // every map entry carries -- prints the word `null` when it is
            // not, which is what the evaluator prints.
            if let ValueType::Nullable(elem) = *ty {
                let null_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(null_label, BranchKind::CompareZero(Reg::X0));
                if is_boxed_scalar(elem_value_type(elem)) {
                    self.emit_unbox_scalar();
                }
                self.emit_print_elem(elem, span)?;
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(null_label);
                self.emit_native_output(STDOUT_FD, b"null");
                self.asm.bind(end_label);
                continue;
            }
            // Scalar fields are boxed in the POINTER_RECORD; unbox before
            // printing (string fields are already the pointer).
            if is_boxed_scalar(*ty) {
                self.emit_unbox_scalar();
            }
            self.emit_print_elem(list_elem_of(*ty).expect("checked above"), span)?;
        }
        self.pop_rooted(Reg::X0); // discard the saved object
        self.emit_native_output(STDOUT_FD, b")");
        Ok(())
    }

    /// The evaluator's rendering of an enum value in x0 -- `Some(3)`, `None`,
    /// `Ok(1)` -- without a newline, so it reads the same alone, inside a list,
    /// or inside a record. The value is `[boxed tag][payload...]`, so this is a
    /// comparison per variant against the tag the constructor stored.
    fn emit_print_enum_inline(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        if self.printing_enums.contains(&shape) {
            return Err(unsupported(span, "printing an enum that holds itself"));
        }
        self.printing_enums.push(shape);
        let result = self.emit_print_enum_variants(shape, span);
        self.printing_enums.pop();
        result
    }

    fn emit_print_enum_variants(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
        let variants = self.generic_enums[enum_index].1.clone();
        let end = self.asm.new_label();
        self.push_rooted(Reg::X0); // the value survives the writes below
        for (tag, (variant, arity)) in variants.iter().enumerate() {
            // A payload this shape never carries means no value of it is this
            // variant, which is the same reading `match` takes of `Never`.
            if payloads[tag].contains(&ValueType::Never) {
                continue;
            }
            let next = self.asm.new_label();
            self.pop_rooted(Reg::X0);
            self.push_rooted(Reg::X0);
            self.emit_gc_load_ptr(Reg::X0, 0); // the boxed tag
            self.emit_unbox_scalar();
            self.asm.cmp_imm(Reg::X0, tag as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_native_output(STDOUT_FD, variant.as_bytes());
            if *arity > 0 {
                self.emit_native_output(STDOUT_FD, b"(");
                let fields = payloads[tag].clone();
                for (position, field_ty) in fields.iter().copied().take(*arity).enumerate() {
                    if position > 0 {
                        self.emit_native_output(STDOUT_FD, b", ");
                    }
                    self.pop_rooted(Reg::X0);
                    self.push_rooted(Reg::X0);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    if is_boxed_scalar(field_ty) {
                        self.emit_unbox_scalar();
                    }
                    match field_ty {
                        ValueType::Enum(inner) => self.emit_print_enum_inline(inner, span)?,
                        // A payload that is an enum the shared pass lowered:
                        // `Ok(Red)` where `Red` is the program's own enum.
                        ValueType::LoweredEnum(inner) => {
                            self.emit_print_lowered_enum(inner, span)?
                        }
                        ValueType::Record(inner) => self.emit_print_record_inline(inner, span)?,
                        other => {
                            let Some(elem) = list_elem_of(other) else {
                                return Err(unsupported(
                                    span,
                                    "printing an enum payload of this type",
                                ));
                            };
                            self.emit_print_elem(elem, span)?;
                        }
                    }
                }
                self.emit_native_output(STDOUT_FD, b")");
            }
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
        self.pop_rooted(Reg::X0); // discard the saved value
        Ok(())
    }

    /// Write the *lowered* enum value in x0 as `Variant(field, ...)`, no
    /// trailing newline. The shared lowering laid it out as a `__gc_record`
    /// whose slot 0 boxes the variant tag and whose remaining slots box the
    /// payloads in declaration order, so this is a switch on that tag.
    ///
    /// A payload that is itself a pointer -- another enum, a Double -- prints
    /// as `<value>`: this backend has no shortest-round-trip Double
    /// formatter, and rendering a nested enum would need the nested enum's
    /// identity, which the tag alone does not carry.
    fn emit_print_lowered_enum(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        if self.printing_lowered_enums.contains(&index) {
            return Err(unsupported(span, "printing an enum that holds itself"));
        }
        self.printing_lowered_enums.push(index);
        let result = self.emit_print_lowered_enum_variants(index, span);
        self.printing_lowered_enums.pop();
        result
    }

    fn emit_print_lowered_enum_variants(
        &mut self,
        index: u32,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let variants: Vec<(String, Vec<LoweredFieldRepr>)> = self
            .lowered_enum_table
            .info(index)
            .variants
            .iter()
            .map(|variant| (variant.name.clone(), variant.fields.clone()))
            .collect();
        if variants.is_empty() {
            return Err(unsupported(span, "printing an enum with no variants"));
        }
        let end = self.asm.new_label();
        self.push_rooted(Reg::X0); // the value survives the writes below
        for (tag, (name, fields)) in variants.iter().enumerate() {
            let next = self.asm.new_label();
            self.pop_rooted(Reg::X0);
            self.push_rooted(Reg::X0);
            self.emit_gc_load_ptr(Reg::X0, 0); // the boxed tag
            self.emit_unbox_scalar();
            self.asm.cmp_imm(Reg::X0, tag as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_native_output(STDOUT_FD, name.as_bytes());
            if !fields.is_empty() {
                self.emit_native_output(STDOUT_FD, b"(");
                for (position, repr) in fields.iter().enumerate() {
                    if position > 0 {
                        self.emit_native_output(STDOUT_FD, b", ");
                    }
                    self.pop_rooted(Reg::X0);
                    self.push_rooted(Reg::X0);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    match repr {
                        LoweredFieldRepr::Int => {
                            self.emit_unbox_scalar();
                            self.emit_print_elem(ListElem::Int, span)?;
                        }
                        LoweredFieldRepr::Bool => {
                            self.emit_unbox_scalar();
                            self.emit_print_elem(ListElem::Bool, span)?;
                        }
                        LoweredFieldRepr::Str => self.emit_print_elem(ListElem::Str, span)?,
                        LoweredFieldRepr::Enum(name) => {
                            let Some(inner) = self.lowered_enum_table.index_by_name(name) else {
                                return Err(unsupported(
                                    span,
                                    "printing an enum payload of this type",
                                ));
                            };
                            self.emit_print_lowered_enum(inner, span)?;
                        }
                        LoweredFieldRepr::Double => {
                            self.emit_unbox_scalar();
                            self.emit_print_elem(ListElem::Double, span)?;
                        }
                    }
                }
                self.emit_native_output(STDOUT_FD, b")");
            }
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
        self.pop_rooted(Reg::X0); // discard the saved value
        Ok(())
    }

    /// println of the list in x0 in the evaluator's format:
    /// `[e1, e2, ...]` (strings unquoted).
    fn emit_println_list(&mut self, elem: ListElem, span: Span) -> Result<(), Diagnostic> {
        let loop_start = self.asm.new_label();
        let close = self.asm.new_label();
        // Under --gc=generational every collection moves every object, so
        // the cursor slot is a root: printing a nested element allocates.
        // It is a frame slot in a RootCell, read and advanced through it.
        if self.gc_gen.is_some() {
            let mark = self.open_temp_roots();
            let cursor = self.reserve_locals(8);
            self.store_slot(Reg::X0, cursor);
            self.emit_root_frame_slot(cursor);
            self.emit_native_output(STDOUT_FD, b"[");
            self.load_slot(Reg::X3, cursor);
            self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
            self.asm.bind(loop_start);
            self.load_slot(Reg::X3, cursor);
            self.emit_gc_load_ptr(Reg::X3, 0); // x0 = element (barriered)
            if is_boxed_scalar(elem_value_type(elem)) {
                self.emit_unbox_scalar();
            }
            self.emit_print_elem(elem, span)?;
            self.load_slot(Reg::X3, cursor);
            self.emit_gc_load_ptr(Reg::X3, 8); // x0 = next (barriered)
            self.store_slot(Reg::X0, cursor);
            self.asm.branch(close, BranchKind::CompareZero(Reg::X0));
            self.emit_native_output(STDOUT_FD, b", ");
            self.asm.branch(loop_start, BranchKind::Unconditional);
            self.asm.bind(close);
            self.close_temp_roots(mark);
            self.emit_native_output(STDOUT_FD, b"]\n");
            return Ok(());
        }
        self.asm.push(Reg::X0); // cursor survives the writes below
        self.emit_native_output(STDOUT_FD, b"[");
        self.asm.pop(Reg::X3);
        self.asm.push(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.asm.bind(loop_start);
        self.asm.pop(Reg::X3);
        self.asm.push(Reg::X3);
        self.emit_gc_load_ptr(Reg::X3, 0); // x0 = element (barriered)
        // Scalar elements are boxed in the cell; unbox before printing
        // (string elements are already the pointer).
        if is_boxed_scalar(elem_value_type(elem)) {
            self.emit_unbox_scalar();
        }
        self.emit_print_elem(elem, span)?;
        self.asm.pop(Reg::X3);
        self.emit_gc_load_ptr(Reg::X3, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.asm.push(Reg::X3);
        self.asm.branch(close, BranchKind::CompareZero(Reg::X3));
        self.emit_native_output(STDOUT_FD, b", ");
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(close);
        self.asm.pop(Reg::X3); // discard the cursor slot
        self.emit_native_output(STDOUT_FD, b"]\n");
        Ok(())
    }

    /// println of the string object in x0: one write for the payload,
    /// one for the newline.
    fn emit_println_str(&mut self) {
        self.emit_print_str_to(STDOUT_FD);
        self.emit_native_output(STDOUT_FD, b"\n");
    }

    fn emit_native_output(&mut self, fd: u64, bytes: &[u8]) {
        let data = self.asm.intern_rodata(bytes);
        self.asm.mov_imm64(Reg::X0, fd);
        self.asm.load_rodata_address(Reg::X1, data);
        self.asm.mov_imm64(Reg::X2, bytes.len() as u64);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
        self.emit_gen_native_syscall();
    }

    /// A program-level fatal diagnostic: written like any other program
    /// output (blocked when mutators can spawn), then the process exits.
    fn emit_fatal_output(&mut self, message: &[u8]) {
        self.emit_native_output(STDERR_FD, message);
        self.asm.emit_exit(1);
    }

    fn emit_print_str_fragment(&mut self) {
        self.emit_print_str_to(STDOUT_FD);
    }

    fn emit_print_str_to(&mut self, fd: u64) {
        self.asm.mov_imm64(Reg::X1, fd);
        if !self.emit_gen_string_write(Reg::X1) {
            self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
            self.asm.add_reg_imm(Reg::X1, Reg::X0, 8);
            self.asm.mov_imm64(Reg::X0, fd);
            self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
            self.asm.svc_0x80();
        }
    }

    /// The shared heap-grow routine: mmap a fresh segment into
    /// x19/x20. Preserves x0-x5 because allocation sites have live
    /// String / display builtins, mirroring the x86_64 backend's surface.
    /// Returns Ok(None) when `name` is not a builtin.
    /// The v0.1 prelude spells several builtins without their namespace:
    /// `getEnv` is `Environment#get`, `args` is `CommandLine#args`, and so
    /// on. The stdlib modules are written against those short names, so a
    /// backend that only knows the namespaced spelling refuses `std.env`
    /// and `std.process` for a reason that has nothing to do with what it
    /// can emit.
    fn canonical_builtin_name(name: &str) -> &str {
        match name {
            "args" => "CommandLine#args",
            "exit" => "Process#exit",
            "stdin" => "StandardInput#all",
            "stdinLines" => "StandardInput#lines",
            "env" => "Environment#vars",
            "getEnv" => "Environment#get",
            "hasEnv" => "Environment#exists",
            other => other,
        }
    }

    /// The set and map combinators this backend has no routine of its own
    /// for, written as folds over the builtins it does have: each operand is
    /// bound once to a fresh `val`, then `foldLeft` rebuilds the result with
    /// `Set#add` / `Map#put`, keeping insertion order the way x86-64 does.
    fn desugar_collection_op(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Option<Expr> {
        let base = format!("__collop{}_{}", span.start, arguments.len());
        let ident = |suffix: &str| crate::en_ident(&format!("{base}_{suffix}"), span);
        let bind = |suffix: &str, value: &Expr| {
            crate::en_vardecl(&format!("{base}_{suffix}"), value.clone(), span)
        };
        let fold = |list: Expr, init: Expr, acc: &str, elem: &str, body: Expr| Expr::Call {
            callee: Box::new(Expr::Call {
                callee: Box::new(crate::en_call("foldLeft", vec![list], span)),
                arguments: vec![init],
                span,
            }),
            arguments: vec![Expr::Lambda {
                params: vec![format!("{base}_{acc}"), format!("{base}_{elem}")],
                param_annotations: vec![None, None],
                body: Box::new(body),
                span,
            }],
            span,
        };
        let is_map = |emitter: &mut Self| {
            arguments
                .first()
                .and_then(|receiver| emitter.extension_type_key_of(receiver))
                .is_some_and(|key| key == "Map")
        };
        // `Map#fromPairs([[k, v], ...])`: each pair is a two-element list,
        // put into the map in order, so a later duplicate key wins.
        if matches!(name, "Map#fromPairs" | "fromPairs") && arguments.len() == 1 {
            let pair = ident("p");
            let entry = |index: i64| {
                let rest = (0..index).fold(pair.clone(), |list, _| {
                    crate::en_call("tail", vec![list], span)
                });
                crate::en_call("head", vec![rest], span)
            };
            let body = fold(
                ident("a"),
                crate::en_call("Map#empty", vec![], span),
                "acc",
                "p",
                crate::en_call("Map#put", vec![ident("acc"), entry(0), entry(1)], span),
            );
            return Some(crate::en_block(vec![bind("a", &arguments[0]), body], span));
        }
        let op = match (name, arguments.len()) {
            ("Set#union" | "union", 2) => "union",
            ("Set#intersect" | "intersect", 2) => "intersect",
            ("Set#subtract" | "subtract", 2) => "subtract",
            ("Set#remove", 2) => "set_remove",
            // `Map#remove` has its own walk in `builtin_call`.
            ("remove", 2) if is_map(self) => return None,
            ("remove", 2) => "set_remove",
            _ => return None,
        };
        let filtered = |keep_when_member: bool| {
            let member = crate::en_call("Set#contains", vec![ident("b"), ident("x")], span);
            let add = crate::en_call("Set#add", vec![ident("acc"), ident("x")], span);
            let (then_branch, else_branch) = if keep_when_member {
                (add, ident("acc"))
            } else {
                (ident("acc"), add)
            };
            fold(
                crate::en_call("Set#toList", vec![ident("a")], span),
                crate::en_call("Set#empty", vec![], span),
                "acc",
                "x",
                crate::en_if(member, then_branch, else_branch, span),
            )
        };
        let body = match op {
            "union" => fold(
                crate::en_call("Set#toList", vec![ident("b")], span),
                ident("a"),
                "acc",
                "x",
                crate::en_call("Set#add", vec![ident("acc"), ident("x")], span),
            ),
            "intersect" => filtered(true),
            "subtract" => filtered(false),
            "set_remove" => fold(
                crate::en_call("Set#toList", vec![ident("a")], span),
                crate::en_call("Set#empty", vec![], span),
                "acc",
                "x",
                crate::en_if(
                    crate::en_binary(ident("x"), BinaryOp::Equal, ident("b"), span),
                    ident("acc"),
                    crate::en_call("Set#add", vec![ident("acc"), ident("x")], span),
                    span,
                ),
            ),
            _ => unreachable!("collection op {op}"),
        };
        Some(crate::en_block(
            vec![bind("a", &arguments[0]), bind("b", &arguments[1]), body],
            span,
        ))
    }

    fn builtin_call(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let name = Self::canonical_builtin_name(name);
        if let Some(desugared) = self.desugar_collection_op(name, arguments, span) {
            return self.expression(&desugared).map(Some);
        }
        match (name, arguments.len()) {
            ("length", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "length of a non-string"));
                }
                self.emit_str_char_count();
                Ok(Some(ValueType::Int))
            }
            ("isEmptyString", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "isEmptyString of a non-string"));
                }
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.asm.cmp_imm(Reg::X1, 0);
                // Reuse the comparison: x0 = (byte length == 0).
                self.asm.cset(Reg::X0, Cond::Eq);
                Ok(Some(ValueType::Bool))
            }
            ("toString", 1) => {
                let ty = self.expression(&arguments[0])?;
                self.emit_value_to_str(ty, "toString of", span)?;
                Ok(Some(ValueType::Str))
            }
            ("__float32ToString", 1) => {
                match self.expression(&arguments[0])? {
                    ValueType::Double => {}
                    // What `Map#get` answers; the key was just read off the
                    // map, so the value is there.
                    ValueType::Nullable(ListElem::Double) => self.emit_unbox_scalar(),
                    _ => return Err(unsupported(span, "Float text of this type")),
                }
                self.emit_number_to_str(Precision::Single);
                Ok(Some(ValueType::Str))
            }
            ("toUpperCase", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "toUpperCase of a non-string"));
                }
                self.emit_str_ascii_case(true);
                Ok(Some(ValueType::Str))
            }
            ("toLowerCase", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "toLowerCase of a non-string"));
                }
                self.emit_str_ascii_case(false);
                Ok(Some(ValueType::Str))
            }
            ("reverse", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "reverse of a non-string"));
                }
                self.emit_str_reverse();
                Ok(Some(ValueType::Str))
            }
            ("trim", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trim of a non-string"));
                }
                self.emit_str_trim(true, true);
                Ok(Some(ValueType::Str))
            }
            ("trimLeft", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trimLeft of a non-string"));
                }
                self.emit_str_trim(true, false);
                Ok(Some(ValueType::Str))
            }
            ("trimRight", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trimRight of a non-string"));
                }
                self.emit_str_trim(false, true);
                Ok(Some(ValueType::Str))
            }
            ("substring", 3) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "substring of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "substring with a non-Int start"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[2])? != ValueType::Int {
                    return Err(unsupported(span, "substring with a non-Int end"));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X1);
                self.pop_rooted(Reg::X0);
                self.emit_substring();
                Ok(Some(ValueType::Str))
            }
            ("at", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "at of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "at with a non-Int index"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                // at(s, i) = substring(s, i, i + 1), with a negative index
                // clamped to 0 first (so `at("abc", -1)` is "a", as on x86-64).
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.asm.mov_imm64(Reg::X1, 0);
                self.asm.bind(non_negative);
                self.asm.add_reg_imm(Reg::X2, Reg::X1, 1);
                self.emit_substring();
                Ok(Some(ValueType::Str))
            }
            // `println` in expression position, which is where it lands when it
            // is the last thing in a block -- the body of a timed or mapped
            // block, say. It answers with unit, like every other statement.
            ("println", 1) => {
                self.println_call(arguments, span)?;
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Unit))
            }
            // The same line on standard error.
            ("printlnError", 1) => {
                if let Some(line) = Self::literal_line(&arguments[0])? {
                    self.emit_native_output(STDERR_FD, line.as_bytes());
                    self.asm.mov_imm64(Reg::X0, 0);
                    return Ok(Some(ValueType::Unit));
                }
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(
                        arguments[0].span(),
                        "printing this to standard error",
                    ));
                }
                self.emit_print_str_to(STDERR_FD);
                self.emit_native_output(STDERR_FD, b"\n");
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Unit))
            }
            ("assert", 1) => {
                if self.expression(&arguments[0])? != ValueType::Bool {
                    return Err(unsupported(span, "assert of a non-Bool"));
                }
                let ok = self.asm.new_label();
                self.asm.branch(ok, BranchKind::CompareNonZero(Reg::X0));
                self.emit_fatal_output(b"klassic: assertion failed\n");
                self.asm.bind(ok);
                Ok(Some(ValueType::Unit))
            }
            ("matches", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "matches on a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "matches with a non-string pattern"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_matches();
                Ok(Some(ValueType::Bool))
            }
            // `String#isInt` / `String#isDouble`: folded when the text is known
            // while compiling (Rust's own parse decides, so the answer is the
            // evaluator's by construction), scanned when it is not.
            ("String#isInt" | "__isInt64" | "String#isDouble", 1) => {
                if let Some(text) = self.literal_string(&arguments[0]) {
                    let answer = if name == "String#isDouble" {
                        text.trim().parse::<f64>().is_ok()
                    } else {
                        crate::numeric_fold::parse_int(name, text.trim()).is_some()
                    };
                    self.asm.mov_imm64(Reg::X0, u64::from(answer));
                    return Ok(Some(ValueType::Bool));
                }
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "a string test of a non-string"));
                }
                match name {
                    "String#isInt" => self.emit_str_is_int(b"2147483647", b"2147483648"),
                    "__isInt64" => {
                        self.emit_str_is_int(b"9223372036854775807", b"9223372036854775808")
                    }
                    _ => self.emit_str_is_double(),
                }
                Ok(Some(ValueType::Bool))
            }
            ("indexOf", 2) | ("lastIndexOf", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "indexOf of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "indexOf with a non-string needle"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_index_of(name == "lastIndexOf");
                Ok(Some(ValueType::Int))
            }
            // `repeat(s, n)`: n copies of s, built by appending. A count that
            // is not positive answers with the empty string, which is what
            // `substring`'s clamping already does with an out-of-range index.
            ("repeat", 2) => {
                let mark = self.open_temp_roots();
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "repeat of a non-string"));
                }
                let source = self.reserve_locals(24);
                let acc = source + 8;
                let count = acc + 8;
                self.store_slot(Reg::X0, source);
                self.emit_root_frame_slot(source);
                let empty = self.asm.intern_string_object("");
                self.asm.load_rodata_address(Reg::X0, empty);
                self.emit_heap_string_copy();
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "repeat with a non-Int count"));
                }
                self.store_slot(Reg::X0, count);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, count);
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Le));
                self.load_slot(Reg::X1, source);
                self.load_slot(Reg::X0, acc);
                self.emit_str_concat();
                self.store_slot(Reg::X0, acc);
                self.load_slot(Reg::X0, count);
                self.asm.sub_reg_imm(Reg::X0, Reg::X0, 1);
                self.store_slot(Reg::X0, count);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Str))
            }
            // `replace(s, from, to)`: the *first* occurrence, which is what the
            // evaluator's `replacen(from, to, 1)` does. `replaceAll` is the
            // pattern-matching one and lives elsewhere.
            ("replace", 3) => {
                let mark = self.open_temp_roots();
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "replace of a non-string"));
                }
                let source = self.reserve_locals(40);
                let from = source + 8;
                let to = from + 8;
                let head = to + 8;
                let at = head + 8;
                self.store_slot(Reg::X0, source);
                self.emit_root_frame_slot(source);
                // Every slot that will hold a string is rooted before the
                // branch below, so both paths have pushed the same roots.
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, from);
                self.emit_root_frame_slot(from);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, to);
                self.emit_root_frame_slot(to);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, head);
                self.emit_root_frame_slot(head);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "replace with a non-string pattern"));
                }
                self.store_slot(Reg::X0, from);
                if self.expression(&arguments[2])? != ValueType::Str {
                    return Err(unsupported(span, "replace with a non-string replacement"));
                }
                self.store_slot(Reg::X0, to);
                self.load_slot(Reg::X1, from);
                self.load_slot(Reg::X0, source);
                self.emit_str_index_of(false);
                self.store_slot(Reg::X0, at);
                let absent = self.asm.new_label();
                let end = self.asm.new_label();
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(absent, BranchKind::Conditional(Cond::Lt));
                // head = substring(source, 0, at)
                self.load_slot(Reg::X2, at);
                self.asm.mov_imm64(Reg::X1, 0);
                self.load_slot(Reg::X0, source);
                self.emit_substring();
                self.store_slot(Reg::X0, head);
                // head = head + to
                self.load_slot(Reg::X1, to);
                self.load_slot(Reg::X0, head);
                self.emit_str_concat();
                self.store_slot(Reg::X0, head);
                // tail = substring(source, at + len(from), len(source))
                self.load_slot(Reg::X0, from);
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.load_slot(Reg::X0, at);
                self.asm.add_reg(Reg::X1, Reg::X0, Reg::X1);
                self.load_slot(Reg::X0, source);
                self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
                self.emit_substring();
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.load_slot(Reg::X0, head);
                self.emit_str_concat();
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(absent);
                self.load_slot(Reg::X0, source);
                self.asm.bind(end);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Str))
            }
            // `Random#seed(n)` / `Random#nextInt(bound)`: the evaluator's
            // generator, which is a 64-bit LCG whose high half is the answer.
            // The same constants and the same shift, so a seeded program
            // prints the same numbers here as it does there.
            ("Random#seed", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Random#seed of a non-Int"));
                }
                self.emit_random_state_address();
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                Ok(Some(ValueType::Unit))
            }
            ("Random#nextInt", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Random#nextInt of a non-Int"));
                }
                self.asm.mov_reg(Reg::X4, Reg::X0); // bound
                let positive = self.asm.new_label();
                self.asm.cmp_imm(Reg::X4, 0);
                self.asm.branch(positive, BranchKind::Conditional(Cond::Gt));
                self.emit_fatal_output(b"klassic: Random#nextInt expects a positive bound\n");
                self.asm.bind(positive);
                self.emit_random_state_address();
                self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
                self.asm.mov_imm64(Reg::X2, 6_364_136_223_846_793_005);
                self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X2);
                self.asm.mov_imm64(Reg::X2, 1_442_695_040_888_963_407);
                self.asm.add_reg(Reg::X0, Reg::X0, Reg::X2);
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                self.asm.lsr_imm(Reg::X0, Reg::X0, 32);
                self.asm.sdiv_reg(Reg::X2, Reg::X0, Reg::X4);
                self.asm.msub_reg(Reg::X0, Reg::X2, Reg::X4, Reg::X0);
                Ok(Some(ValueType::Int))
            }
            // The `Math#*` integer helpers, by the evaluator's own algorithms:
            // Euclid on the absolute values, square-and-multiply, and Newton's
            // iteration. A negative exponent or radicand is a runtime error, as
            // on x86-64.
            ("Math#gcd", 2) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#gcd of a non-Int"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "Math#gcd of a non-Int"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.asm.pop(Reg::X0);
                for reg in [Reg::X0, Reg::X1] {
                    let non_negative = self.asm.new_label();
                    self.asm.cmp_imm(reg, 0);
                    self.asm
                        .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                    self.asm.mov_imm64(Reg::X2, 0);
                    self.asm.sub_reg(reg, Reg::X2, reg);
                    self.asm.bind(non_negative);
                }
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
                self.asm.sdiv_reg(Reg::X2, Reg::X0, Reg::X1);
                self.asm.msub_reg(Reg::X2, Reg::X2, Reg::X1, Reg::X0); // a % b
                self.asm.mov_reg(Reg::X0, Reg::X1);
                self.asm.mov_reg(Reg::X1, Reg::X2);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                // gcd(-2^31, 0) is 2^31.
                self.emit_int_range_check();
                Ok(Some(ValueType::Int))
            }
            ("Math#powInt", 2) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#powInt of a non-Int"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "Math#powInt of a non-Int"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0); // exponent
                self.asm.pop(Reg::X4); // base
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_fatal_output(b"klassic: Math#powInt expects a non-negative exponent\n");
                self.asm.bind(non_negative);
                self.asm.mov_imm64(Reg::X0, 1); // result
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                let skip = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Le));
                self.asm.mov_imm64(Reg::X3, 1);
                self.asm.tst_reg(Reg::X1, Reg::X3);
                self.asm.branch(skip, BranchKind::Conditional(Cond::Eq));
                self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X4);
                self.emit_int_range_check();
                self.asm.bind(skip);
                self.asm.lsr_imm(Reg::X1, Reg::X1, 1);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
                // A set bit is left, so a base past Int takes the result
                // with it.
                self.asm.mul_reg(Reg::X4, Reg::X4, Reg::X4);
                self.asm.sxtw_reg(Reg::X2, Reg::X4);
                self.asm.cmp_reg(Reg::X2, Reg::X4);
                self.emit_overflow_unless(Cond::Eq);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            ("Math#sqrtInt", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#sqrtInt of a non-Int"));
                }
                let done = self.asm.new_label();
                let positive = self.asm.new_label();
                self.asm.mov_reg(Reg::X1, Reg::X0); // n
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_fatal_output(b"klassic: Math#sqrtInt expects a non-negative argument\n");
                self.asm.bind(non_negative);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(positive, BranchKind::Conditional(Cond::Gt));
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(positive);
                // x = n; y = (x + 1) / 2; while y < x { x = y; y = (x + n/x)/2 }
                self.asm.mov_reg(Reg::X0, Reg::X1); // x
                self.asm.add_reg_imm(Reg::X2, Reg::X0, 1);
                self.asm.mov_imm64(Reg::X3, 2);
                self.asm.sdiv_reg(Reg::X2, Reg::X2, Reg::X3); // y
                let loop_start = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_reg(Reg::X2, Reg::X0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                self.asm.mov_reg(Reg::X0, Reg::X2); // x = y
                self.asm.sdiv_reg(Reg::X4, Reg::X1, Reg::X0); // n / x
                self.asm.add_reg(Reg::X2, Reg::X0, Reg::X4);
                self.asm.mov_imm64(Reg::X3, 2);
                self.asm.sdiv_reg(Reg::X2, Reg::X2, Reg::X3);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            ("startsWith", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "startsWith of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "startsWith with a non-string prefix"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_starts_with();
                Ok(Some(ValueType::Bool))
            }
            ("endsWith", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "endsWith of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "endsWith with a non-string suffix"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_ends_with();
                Ok(Some(ValueType::Bool))
            }
            ("join", 2) => {
                let list_ty = self.expression(&arguments[0])?;
                if !matches!(
                    list_ty,
                    ValueType::List(ListElem::Str) | ValueType::EmptyList
                ) {
                    return Err(unsupported(span, "join of a non-string list"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "join with a non-string separator"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_join();
                Ok(Some(ValueType::Str))
            }
            ("replaceAll", 3) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "replaceAll of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "replaceAll with a non-string pattern"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[2])? != ValueType::Str {
                    return Err(unsupported(
                        span,
                        "replaceAll with a non-string replacement",
                    ));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.pop_rooted(Reg::X1);
                self.pop_rooted(Reg::X0);
                self.emit_str_replace_all();
                Ok(Some(ValueType::Str))
            }
            ("split", 2) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "split of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "split with a non-string delimiter"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_split();
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            ("head", 1) => {
                let ty = self.expression(&arguments[0])?;
                let ValueType::List(elem) = ty else {
                    return Err(unsupported(span, "head of a non-list"));
                };
                let non_empty = self.asm.new_label();
                self.asm
                    .branch(non_empty, BranchKind::CompareNonZero(Reg::X0));
                self.emit_fatal_output(b"klassic: head expects a non-empty list\n");
                self.asm.bind(non_empty);
                self.emit_gc_load_ptr(Reg::X0, 0); // barriered: head is a pointer
                // Scalar heads are boxed in the cell; unbox before use
                // (string/list/record heads are already the pointer).
                if is_boxed_scalar(elem_value_type(elem)) {
                    self.emit_unbox_scalar();
                }
                Ok(Some(elem_value_type(elem)))
            }
            ("tail", 1) => {
                let ty = self.expression(&arguments[0])?;
                if !matches!(ty, ValueType::List(_) | ValueType::EmptyList) {
                    return Err(unsupported(span, "tail of a non-list"));
                }
                // The evaluator's tail([]) is [] — nil stays nil.
                let end = self.asm.new_label();
                self.asm.branch(end, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 8); // barriered: next is a pointer
                self.asm.bind(end);
                Ok(Some(ty))
            }
            // `Map#empty()`: the empty chain, which is the null pointer.
            ("Map#empty", 0) => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::EmptyMap))
            }
            // `Map#put(m, key, value)`: a fresh map with that binding. An
            // existing key keeps its position and takes the new value; a new
            // one goes on the end, which is the evaluator's own order.
            ("Map#put", 3) | ("put", 3) => {
                let mark = self.open_temp_roots();
                let map_ty = self.expression(&arguments[0])?;
                let existing = match map_ty {
                    ValueType::Map(key, value) => Some((key, value)),
                    ValueType::EmptyMap => None,
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                let cursor = self.reserve_locals(24);
                let acc = cursor + 8;
                let replaced = cursor + 16;
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                self.store_slot(Reg::X0, replaced);

                // The key and value are rooted for the whole walk: every entry
                // copied along the way allocates.
                let key_ty = self.expression(&arguments[1])?;
                let Some(key_elem) = list_elem_of(key_ty) else {
                    return Err(unsupported(arguments[1].span(), "a map key of this type"));
                };
                if let Some((existing_key, _)) = existing
                    && existing_key != key_elem
                {
                    return Err(unsupported(arguments[1].span(), "mixed map key types"));
                }
                if is_boxed_scalar(key_ty) {
                    self.emit_box_scalar();
                }
                let key_slot = self.reserve_locals(16);
                let value_slot = key_slot + 8;
                self.store_slot(Reg::X0, key_slot);
                self.emit_root_frame_slot(key_slot);
                let value_ty = self.expression(&arguments[2])?;
                // `Map#get` answers the value *or nothing*, and rebuilding a
                // map is written as `Map#put(acc, k, Map#get(m, k))` -- so a
                // value that may be null is a value of its own element type.
                // It is already one boxed word either way.
                let Some(value_elem) = map_value_elem(value_ty) else {
                    return Err(unsupported(arguments[2].span(), "a map value of this type"));
                };
                if let Some((_, existing_value)) = existing
                    && existing_value != value_elem
                {
                    return Err(unsupported(arguments[2].span(), "mixed map value types"));
                }
                if is_boxed_scalar(value_ty) {
                    self.emit_box_scalar();
                }
                self.store_slot(Reg::X0, value_slot);
                self.emit_root_frame_slot(value_slot);

                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                let keep = self.asm.new_label();
                let next = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // this entry
                self.push_rooted(Reg::X0);
                self.emit_gc_load_ptr(Reg::X0, 0); // its key
                if is_boxed_scalar(elem_value_type(key_elem)) {
                    self.emit_unbox_scalar();
                }
                self.load_slot(Reg::X1, key_slot);
                self.emit_elem_eq_boxed_rhs(key_elem);
                self.asm.branch(keep, BranchKind::CompareZero(Reg::X0));
                self.pop_rooted(Reg::X1); // the old entry, replaced
                self.asm.mov_imm64(Reg::X0, 1);
                self.store_slot(Reg::X0, replaced);
                self.emit_put_entry(key_slot, value_slot, acc);
                self.asm.branch(next, BranchKind::Unconditional);
                self.asm.bind(keep);
                self.pop_rooted(Reg::X0); // the entry, kept as it is
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.asm.bind(next);
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                // A key that was not there goes on the end, which is the front
                // of the accumulator before it is reversed.
                let appended = self.asm.new_label();
                self.load_slot(Reg::X0, replaced);
                self.asm
                    .branch(appended, BranchKind::CompareNonZero(Reg::X0));
                self.emit_put_entry(key_slot, value_slot, acc);
                self.asm.bind(appended);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Map(key_elem, value_elem)))
            }
            // `Map#containsValue(m, value)`: a scan of the second half of every
            // entry, the mirror of `Map#containsKey`'s scan of the first.
            ("Map#containsValue", 2) | ("containsValue", 2) => {
                let mark = self.open_temp_roots();
                let map_ty = self.expression(&arguments[0])?;
                let value_elem = match map_ty {
                    ValueType::Map(_, value) => Some(value),
                    // An empty map holds nothing, so it contains no value.
                    ValueType::EmptyMap => None,
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                let cursor = self.reserve_locals(16);
                let wanted = cursor + 8;
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                let candidate_ty = self.expression(&arguments[1])?;
                let Some(candidate) = list_elem_of(candidate_ty) else {
                    return Err(unsupported(arguments[1].span(), "a map value of this type"));
                };
                if is_boxed_scalar(candidate_ty) {
                    self.emit_box_scalar();
                }
                self.store_slot(Reg::X0, wanted);
                self.emit_root_frame_slot(wanted);
                let Some(value_elem) = value_elem else {
                    self.asm.mov_imm64(Reg::X0, 0);
                    self.close_temp_roots(mark);
                    return Ok(Some(ValueType::Bool));
                };
                if value_elem != candidate {
                    return Err(unsupported(arguments[1].span(), "mixed map value types"));
                }
                let loop_start = self.asm.new_label();
                let found = self.asm.new_label();
                let missing = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(missing, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // this entry
                self.emit_gc_load_ptr(Reg::X0, 8); // its value
                if is_boxed_scalar(elem_value_type(value_elem)) {
                    self.emit_unbox_scalar();
                }
                self.load_slot(Reg::X1, wanted);
                self.emit_elem_eq_boxed_rhs(value_elem);
                self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(found);
                self.asm.mov_imm64(Reg::X0, 1);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(missing);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(done);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Bool))
            }
            // `Map#remove(m, key)`: the same walk `Map#put` does, keeping every
            // entry whose key differs and dropping the one that matches. The
            // accumulator is built front-to-back and reversed, so insertion
            // order survives.
            ("Map#remove", 2) | ("remove", 2) => {
                let mark = self.open_temp_roots();
                let map_ty = self.expression(&arguments[0])?;
                let existing = match map_ty {
                    ValueType::Map(key, value) => Some((key, value)),
                    ValueType::EmptyMap => None,
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                let cursor = self.reserve_locals(16);
                let acc = cursor + 8;
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                let key_ty = self.expression(&arguments[1])?;
                let Some(key_elem) = list_elem_of(key_ty) else {
                    return Err(unsupported(arguments[1].span(), "a map key of this type"));
                };
                if is_boxed_scalar(key_ty) {
                    self.emit_box_scalar();
                }
                let key_slot = self.reserve_locals(8);
                self.store_slot(Reg::X0, key_slot);
                self.emit_root_frame_slot(key_slot);
                let Some((existing_key, existing_value)) = existing else {
                    // Removing from the empty map is the empty map.
                    self.asm.mov_imm64(Reg::X0, 0);
                    self.close_temp_roots(mark);
                    return Ok(Some(ValueType::EmptyMap));
                };
                if existing_key != key_elem {
                    return Err(unsupported(arguments[1].span(), "mixed map key types"));
                }
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                let keep = self.asm.new_label();
                let next = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // this entry
                self.push_rooted(Reg::X0);
                self.emit_gc_load_ptr(Reg::X0, 0); // its key
                if is_boxed_scalar(elem_value_type(key_elem)) {
                    self.emit_unbox_scalar();
                }
                self.load_slot(Reg::X1, key_slot);
                self.emit_elem_eq_boxed_rhs(key_elem);
                self.asm.branch(keep, BranchKind::CompareZero(Reg::X0));
                self.pop_rooted(Reg::X1); // the matching entry, dropped
                self.asm.branch(next, BranchKind::Unconditional);
                self.asm.bind(keep);
                self.pop_rooted(Reg::X0);
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.asm.bind(next);
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Map(existing_key, existing_value)))
            }
            // `Map#keys(m)` / `Map#values(m)`: one half of every entry, in
            // insertion order.
            ("Map#keys", 1) | ("Map#values", 1) | ("keys", 1) | ("values", 1) => {
                let mark = self.open_temp_roots();
                let map_ty = self.expression(&arguments[0])?;
                let (key_elem, value_elem) = match map_ty {
                    ValueType::Map(key, value) => (key, value),
                    ValueType::EmptyMap => {
                        self.close_temp_roots(mark);
                        self.asm.mov_imm64(Reg::X0, 0);
                        return Ok(Some(ValueType::EmptyList));
                    }
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                let wants_keys = name.ends_with("keys");
                let field = if wants_keys { 0 } else { 8 };
                let elem = if wants_keys { key_elem } else { value_elem };
                let cursor = self.reserve_locals(16);
                let acc = cursor + 8;
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // entry
                self.emit_gc_load_ptr(Reg::X0, field); // its key or value
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(elem)))
            }
            ("isEmpty", 1) | ("Map#isEmpty", 1) | ("Set#isEmpty", 1) => {
                let ty = self.expression(&arguments[0])?;
                if !matches!(
                    ty,
                    ValueType::List(_)
                        | ValueType::EmptyList
                        | ValueType::Set(_)
                        | ValueType::EmptySet
                        | ValueType::Map(..)
                        | ValueType::EmptyMap
                ) {
                    return Err(unsupported(span, "isEmpty of a non-collection"));
                }
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Eq);
                Ok(Some(ValueType::Bool))
            }
            // `xs.map(f)`: the method spelling is dispatched as a builtin
            // call, so it lands here rather than in the two-argument and
            // curried forms the function spelling matches.
            ("map", 2) => {
                // Declining rather than failing here matters: a `Functor`
                // instance declares its own `map(f, xs)`, and that call has to
                // reach the function resolution instead of stopping at the
                // builtin table.
                if self.lambda_argument(&arguments[0]).is_some() {
                    return Ok(None);
                }
                let Some((params, body)) = self.lambda_argument(&arguments[1]) else {
                    return Ok(None);
                };
                if params.len() != 1 {
                    return Err(unsupported(span, "mapping with a function of this arity"));
                }
                Ok(Some(self.emit_list_map(
                    &arguments[0],
                    &params[0],
                    &body,
                    span,
                )?))
            }
            ("size", 1) | ("Map#size", 1) | ("Set#size", 1) => {
                let ty = self.expression(&arguments[0])?;
                if !matches!(
                    ty,
                    ValueType::List(_)
                        | ValueType::EmptyList
                        | ValueType::Set(_)
                        | ValueType::EmptySet
                        | ValueType::Map(..)
                        | ValueType::EmptyMap
                ) {
                    return Err(unsupported(span, "size of a non-collection"));
                }
                // Lists, sets and maps are all cons-cell chains, so the
                // length walk is the same one.
                self.emit_chain_length();
                Ok(Some(ValueType::Int))
            }
            // The `Map#*` builtins the stdlib's `std.map` extension methods
            // delegate to. A map is a chain of `[key][value]` entries, so
            // looking one up is a linear scan and its size is the same walk a
            // list's is.
            // `m.getOrElse(key, fallback)`: the value if the key is there, the
            // fallback otherwise -- so unlike `get` this answers with the
            // value's own type. The fallback is only evaluated when it is
            // needed, which is what the stdlib's own definition does.
            ("getOrElse", 3) | ("Map#getOrElse", 3) => self.with_deferred_cells(|emitter| {
                let map_ty = emitter.expression(&arguments[0])?;
                let (key_elem, value_elem) = match map_ty {
                    ValueType::Map(key, value) => (key, value),
                    ValueType::EmptyMap => {
                        emitter.expression(&arguments[1])?;
                        return Ok(Some(emitter.expression(&arguments[2])?));
                    }
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                emitter.push_rooted(Reg::X0);
                let key_ty = emitter.expression(&arguments[1])?;
                if list_elem_of(key_ty) != Some(key_elem) {
                    return Err(unsupported(
                        arguments[1].span(),
                        "a key of a different type than the map's keys",
                    ));
                }
                if is_boxed_scalar(key_ty) {
                    emitter.emit_box_scalar();
                }
                emitter.asm.mov_reg(Reg::X1, Reg::X0);
                emitter.pop_rooted(Reg::X0);
                emitter.emit_map_lookup(key_elem);
                let absent = emitter.asm.new_label();
                let end = emitter.asm.new_label();
                let value_ty = elem_value_type(value_elem);
                emitter.asm.branch(absent, BranchKind::CompareZero(Reg::X0));
                emitter.emit_gc_load_ptr(Reg::X0, 8);
                if is_boxed_scalar(value_ty) {
                    emitter.emit_unbox_scalar();
                }
                emitter.asm.branch(end, BranchKind::Unconditional);
                emitter.asm.bind(absent);
                let fallback_ty = emitter.expression(&arguments[2])?;
                if !assignable(fallback_ty, value_ty) {
                    return Err(unsupported(
                        arguments[2].span(),
                        "a fallback of a different type than the map's values",
                    ));
                }
                emitter.asm.bind(end);
                Ok(Some(value_ty))
            }),
            // `CommandLine#args()`: the arguments this binary was run with,
            // as a list of strings, taken from the `argv` the entry point
            // stashed. Skips element 0, the program name, like the
            // evaluator's script arguments do.
            // `Environment#vars()`: every `KEY=VALUE` entry of the `envp`
            // array captured at entry, as a list of heap strings. The same
            // walk `Environment#get` does, without a key to match, and built
            // the way `CommandLine#args` builds its list -- prepend, then
            // reverse, so the order is the environment's own.
            ("Environment#vars", 0) => {
                let acc = self.reserve_locals(16);
                let cursor = acc + 8;
                let mark = self.open_temp_roots();
                self.asm.mov_imm64(Reg::X0, 0); // nil
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                self.asm.mov_reg(Reg::X0, Reg::X23); // envp
                self.store_slot(Reg::X0, cursor);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0); // this entry
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_heap_string_from_cstring();
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.load_slot(Reg::X0, cursor);
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            ("CommandLine#args", 0) => {
                let acc = self.reserve_locals(8);
                let mark = self.open_temp_roots();
                self.asm.mov_imm64(Reg::X0, 0); // nil
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                let index = self.reserve_locals(8);
                self.asm.mov_imm64(Reg::X0, 1);
                self.store_slot(Reg::X0, index);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, index);
                self.asm.cmp_reg(Reg::X0, Reg::X21); // argc
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                // argv[index]
                self.asm.lsl_imm(Reg::X0, Reg::X0, 3);
                self.asm.add_reg(Reg::X0, Reg::X22, Reg::X0);
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.emit_heap_string_from_cstring();
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.load_slot(Reg::X0, index);
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 1);
                self.store_slot(Reg::X0, index);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            // `String#parseInt(text)`: a decimal integer in the range of its
            // type, with an optional sign. Anything else stops the program with the same
            // message the evaluator gives, since there is no value to answer
            // with that would not be a lie.
            ("String#parseInt" | "__parseInt64", 1) => {
                // The magnitude of the least value.
                let limit: u64 = if name == "String#parseInt" {
                    1 << 31
                } else {
                    1 << 63
                };
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(arguments[0].span(), "parsing a non-string"));
                }
                let fail = self.asm.new_label();
                let done = self.asm.new_label();
                let digits = self.asm.new_label();
                let negative = self.asm.new_label();
                let sign = self.asm.new_label();
                let signed = self.asm.new_label();
                self.asm.ldr_imm(Reg::X10, Reg::X0, 0); // length
                self.asm.add_reg_imm(Reg::X9, Reg::X0, 8); // bytes
                self.asm.mov_imm64(Reg::X11, 0); // index
                self.asm.mov_imm64(Reg::X12, 0); // accumulated value
                self.asm.mov_imm64(Reg::X1, 0); // negative?
                self.asm.cmp_imm(Reg::X10, 0);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Eq));
                // A leading `-` shifts the first digit along.
                self.asm.ldrb_reg_offset(Reg::X2, Reg::X9, Reg::X11);
                self.asm.cmp_imm(Reg::X2, u32::from(b'-'));
                self.asm.branch(negative, BranchKind::Conditional(Cond::Eq));
                self.asm.cmp_imm(Reg::X2, u32::from(b'+'));
                self.asm.branch(sign, BranchKind::Conditional(Cond::Eq));
                self.asm.branch(digits, BranchKind::Unconditional);
                self.asm.bind(negative);
                self.asm.mov_imm64(Reg::X1, 1);
                self.asm.bind(sign);
                self.asm.mov_imm64(Reg::X11, 1);
                // A sign on its own is not a number.
                self.asm.cmp_reg(Reg::X11, Reg::X10);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Ge));
                self.asm.bind(digits);
                let loop_start = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_reg(Reg::X11, Reg::X10);
                self.asm.branch(signed, BranchKind::Conditional(Cond::Ge));
                self.asm.ldrb_reg_offset(Reg::X2, Reg::X9, Reg::X11);
                self.asm.cmp_imm(Reg::X2, u32::from(b'0'));
                self.asm.branch(fail, BranchKind::Conditional(Cond::Lt));
                self.asm.cmp_imm(Reg::X2, u32::from(b'9'));
                self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
                // Past a tenth of the limit, one more digit is too many. This
                // also keeps the product inside 64 bits.
                self.asm.mov_imm64(Reg::X3, limit / 10);
                self.asm.cmp_reg(Reg::X12, Reg::X3);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Hi));
                self.asm.mov_imm64(Reg::X3, 10);
                self.asm.mul_reg(Reg::X12, Reg::X12, Reg::X3);
                self.asm.sub_reg_imm(Reg::X2, Reg::X2, u32::from(b'0'));
                self.asm.add_reg(Reg::X12, Reg::X12, Reg::X2);
                self.asm.add_reg_imm(Reg::X11, Reg::X11, 1);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(signed);
                // The magnitude may be the limit itself only for a negative.
                self.asm.mov_imm64(Reg::X3, limit - 1);
                self.asm.add_reg(Reg::X3, Reg::X3, Reg::X1);
                self.asm.cmp_reg(Reg::X12, Reg::X3);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Hi));
                self.asm.mov_reg(Reg::X0, Reg::X12);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Eq));
                self.asm.mov_imm64(Reg::X3, 0);
                self.asm.sub_reg(Reg::X0, Reg::X3, Reg::X0);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(fail);
                self.emit_fatal_output(if name == "String#parseInt" {
                    b"klassic: String#parseInt failed to parse a decimal integer\n".as_slice()
                } else {
                    b"klassic: String#parseLong failed to parse a decimal integer\n"
                });
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            // `Process#exit(code)`: stop here with that status.
            ("Process#exit", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(arguments[0].span(), "exiting with a non-Int"));
                }
                self.asm.mov_reg(Reg::X0, Reg::X0);
                self.asm.mov_imm64(Reg::X16, u64::from(SYS_EXIT));
                self.asm.svc_0x80();
                // Never returns, so the value left behind is unreachable.
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Never))
            }
            ("StandardInput#all", 0) => {
                self.asm.mov_imm64(Reg::X0, 0); // stdin
                self.emit_read_fd_to_string(false);
                Ok(Some(ValueType::Str))
            }
            // `StandardInput#lines()`: everything on standard input, split the
            // way `FileInput#lines` splits a file -- no trailing empty line.
            ("StandardInput#lines", 0) => {
                let mark = self.open_temp_roots();
                self.asm.mov_imm64(Reg::X0, 0); // fd 0
                self.emit_read_fd_to_string(false);
                let text = self.declare_local("__stdin_text", ValueType::Str);
                self.store_slot(Reg::X0, text);
                self.emit_root_frame_slot(text);
                let name_expr = |name: &str| Expr::Identifier {
                    name: name.to_string(),
                    span,
                };
                let call = |name: &str, args: Vec<Expr>| Expr::Call {
                    callee: Box::new(Expr::Identifier {
                        name: name.to_string(),
                        span,
                    }),
                    arguments: args,
                    span,
                };
                let split = call(
                    "split",
                    vec![
                        name_expr("__stdin_text"),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                );
                let parts_ty = self.expression(&split)?;
                let parts = self.declare_local("__stdin_parts", parts_ty);
                self.store_slot(Reg::X0, parts);
                self.emit_root_frame_slot(parts);
                let trimmed = Expr::If {
                    condition: Box::new(call(
                        "isEmptyString",
                        vec![call("klassicBuiltinLast", vec![name_expr("__stdin_parts")])],
                    )),
                    then_branch: Box::new(call(
                        "klassicBuiltinTake",
                        vec![
                            name_expr("__stdin_parts"),
                            Expr::Binary {
                                op: BinaryOp::Subtract,
                                lhs: Box::new(call("size", vec![name_expr("__stdin_parts")])),
                                rhs: Box::new(Expr::Int {
                                    value: 1,
                                    kind: klassic_syntax::IntLiteralKind::Int,
                                    span,
                                }),
                                span,
                            },
                        ],
                    )),
                    else_branch: Some(Box::new(name_expr("__stdin_parts"))),
                    span,
                };
                let lines = self.expression(&trimmed)?;
                self.close_temp_roots(mark);
                Ok(Some(lines))
            }
            // `sleep(millis)` without a sleep syscall: this backend only issues
            // syscalls whose numbers it can verify, and Darwin does not publish
            // them in headers, so the wait is spun on the clock that is already
            // verified here. That costs the CPU it holds for the duration --
            // worth being explicit about -- but it is exact and it is honest,
            // where a guessed syscall number would break only on the machine
            // that runs the program.
            ("sleep", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(arguments[0].span(), "sleeping for a non-Int"));
                }
                self.asm.push(Reg::X0); // millis
                self.emit_time_now_millis(); // x0 = now
                self.asm.pop(Reg::X1); // millis
                // The evaluator rejects a negative duration at run time.
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_fatal_output(b"klassic: sleep expects a non-negative Int\n");
                self.asm.bind(non_negative);
                self.asm.add_reg(Reg::X1, Reg::X0, Reg::X1); // deadline
                self.asm.push(Reg::X1);
                let wait = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(wait);
                self.emit_gen_mutator_poll();
                self.emit_time_now_millis(); // x0 = now
                self.asm.add_reg_sp_imm(Reg::X1, 0);
                self.asm.ldr_imm(Reg::X1, Reg::X1, 0); // deadline
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                self.emit_gen_sleep_step();
                self.asm.branch(wait, BranchKind::Unconditional);
                self.asm.bind(done);
                self.asm.pop(Reg::X1); // deadline, discarded
                self.emit_gen_finish_ready();
                self.asm.mov_imm64(Reg::X0, 0); // Unit
                Ok(Some(ValueType::Unit))
            }
            ("thread", 1) => {
                let Some((params, body)) = self.lambda_argument(&arguments[0]) else {
                    return Err(unsupported(arguments[0].span(), "threading this argument"));
                };
                if !params.is_empty() {
                    return Err(unsupported(
                        arguments[0].span(),
                        "a thread body that takes arguments",
                    ));
                }
                let index = self.intern_lambda(params, body);
                if let Some(spawn) = self.gen_thread_spawn() {
                    let entry = self.asm.new_label();
                    let frame_bytes = self.next_local_offset;
                    self.asm.mov_reg(Reg::X0, Reg::X29);
                    self.asm.mov_imm64(Reg::X1, u64::from(frame_bytes));
                    self.asm.branch(entry, BranchKind::FarAddress(Reg::X2));
                    // A rooted temporary can be a name the body reads (a
                    // `foreach` element, a match binding, an inlined lambda's
                    // parameter), so the child copies those cells as well.
                    let copied: Vec<u32> = self
                        .cell_slots
                        .iter()
                        .chain(&self.temp_cells)
                        .copied()
                        .collect();
                    if copied.is_empty() {
                        self.asm.mov_imm64(Reg::X3, 0);
                    } else {
                        self.asm
                            .rodata
                            .resize(self.asm.rodata.len().next_multiple_of(8), 0);
                        let offsets = self.asm.rodata.len();
                        for offset in &copied {
                            self.asm
                                .rodata
                                .extend_from_slice(&u64::from(*offset).to_le_bytes());
                        }
                        self.asm.rodata.extend_from_slice(&u64::MAX.to_le_bytes());
                        self.asm.load_rodata_address(Reg::X3, offsets);
                    }
                    self.asm.push_frame_record();
                    self.asm.branch(spawn, BranchKind::Link);
                    self.asm.pop_frame_record();
                    self.spawned_threads.push(SpawnedThread {
                        entry,
                        lambda: index,
                        frame_bytes,
                        boxed_slots: self.boxed_mutable_slots.clone(),
                        cell_slots: copied,
                        span,
                    });
                } else {
                    self.queued_threads.push((index, span));
                }
                self.asm.mov_imm64(Reg::X0, 0); // Unit
                Ok(Some(ValueType::Unit))
            }
            // `stopwatch(block)`: how many milliseconds the block took. Its
            // value is discarded, like the evaluator's.
            ("stopwatch", 1) => {
                let Some((params, body)) = self.lambda_argument(&arguments[0]) else {
                    return Err(unsupported(arguments[0].span(), "timing this argument"));
                };
                if !params.is_empty() {
                    return Err(unsupported(
                        arguments[0].span(),
                        "timing a block that takes arguments",
                    ));
                }
                self.emit_time_now_millis(); // x0 = start
                self.asm.push(Reg::X0);
                let index = self.intern_lambda(params, body);
                self.emit_inline_lambda_call(index, &[], span)?;
                self.emit_time_now_millis(); // x0 = end
                self.asm.pop(Reg::X1); // start
                self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                Ok(Some(ValueType::Int))
            }
            ("Map#containsKey", 2) | ("containsKey", 2) | ("Map#get", 2) | ("get", 2) => {
                let map_ty = self.expression(&arguments[0])?;
                let (key_elem, value_elem) = match map_ty {
                    ValueType::Map(key, value) => (key, value),
                    // Nothing is in an empty map, whatever is asked of it --
                    // but the key still has to be evaluated for its effects.
                    ValueType::EmptyMap => {
                        self.expression(&arguments[1])?;
                        self.asm.mov_imm64(Reg::X0, 0);
                        return Ok(Some(if name.ends_with("containsKey") {
                            ValueType::Bool
                        } else {
                            ValueType::Null
                        }));
                    }
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                self.push_rooted(Reg::X0); // the map survives the key
                let key_ty = self.expression(&arguments[1])?;
                if list_elem_of(key_ty) != Some(key_elem) {
                    return Err(unsupported(
                        arguments[1].span(),
                        "a key of a different type than the map's keys",
                    ));
                }
                if is_boxed_scalar(key_ty) {
                    self.emit_box_scalar();
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_map_lookup(key_elem);
                if name.ends_with("containsKey") {
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Ne);
                    return Ok(Some(ValueType::Bool));
                }
                // `get` answers with the value or nothing, which is exactly a
                // nullable: the entry's value slot already holds it the way a
                // nullable wants it (boxed scalar or pointer).
                let absent = self.asm.new_label();
                let end = self.asm.new_label();
                self.asm.branch(absent, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(absent);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(end);
                Ok(Some(ValueType::Nullable(value_elem)))
            }
            ("contains", 2) | ("Set#contains", 2) => {
                let set_ty = self.expression(&arguments[0])?;
                // `contains` reads as membership on a set and as substring
                // containment on a string -- the evaluator dispatches on the
                // receiver, and `std.string`'s `containsText` is the second.
                if set_ty == ValueType::Str {
                    self.push_rooted(Reg::X0);
                    if self.expression(&arguments[1])? != ValueType::Str {
                        return Err(unsupported(span, "contains with a non-string needle"));
                    }
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.pop_rooted(Reg::X0);
                    self.emit_str_index_of(false);
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Ge);
                    return Ok(Some(ValueType::Bool));
                }
                // A list is the same insertion-ordered chain a set is, so
                // `xs.contains(x)` walks it with the same membership routine.
                let elem = match set_ty {
                    ValueType::Set(elem) | ValueType::List(elem) => Some(elem),
                    ValueType::EmptySet | ValueType::EmptyList => None,
                    _ => return Err(unsupported(span, "contains on a non-set")),
                };
                self.push_rooted(Reg::X0); // the set survives the candidate eval
                let candidate_ty = self.expression(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0); // candidate
                self.pop_rooted(Reg::X0); // set head
                match elem {
                    Some(elem) => {
                        if list_elem_of(candidate_ty) != Some(elem) {
                            return Err(unsupported(span, "contains with a mismatched element"));
                        }
                        let member = self.member_label(elem);
                        self.asm.branch(member, BranchKind::Link);
                    }
                    // Nothing is a member of the empty set.
                    None => self.asm.mov_imm64(Reg::X0, 0),
                }
                Ok(Some(ValueType::Bool))
            }
            // The rest of the `Set#*` family `std.set`'s extension methods
            // delegate to. A set is an insertion-ordered chain with no
            // duplicates, which is the same chain a list is -- so reading one
            // as a list is a type change, and the two builders below are the
            // set literal's own loop over a chain that is only known while
            // running.
            ("Set#empty", 0) => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::EmptySet))
            }
            ("Set#toList", 1) | ("toList", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Set(elem) => Ok(Some(ValueType::List(elem))),
                    ValueType::EmptySet => Ok(Some(ValueType::EmptyList)),
                    ValueType::List(_) | ValueType::EmptyList => Ok(Some(ty)),
                    _ => Err(unsupported(span, "a set builtin on a non-set")),
                }
            }
            // `Set#add(s, x)`: the same set when `x` is already in it, and
            // otherwise a fresh chain holding `x` last -- built by copying the
            // old one backwards, prepending `x`, and reversing, so insertion
            // order comes out the way the evaluator prints it.
            ("Set#add", 2) => {
                let mark = self.open_temp_roots();
                let set_ty = self.expression(&arguments[0])?;
                let declared = match set_ty {
                    ValueType::Set(elem) => Some(elem),
                    ValueType::EmptySet => None,
                    _ => return Err(unsupported(span, "a set builtin on a non-set")),
                };
                let source = self.reserve_locals(8);
                self.store_slot(Reg::X0, source);
                self.emit_root_frame_slot(source);
                let value_ty = self.expression(&arguments[1])?;
                let Some(elem) = list_elem_of(value_ty) else {
                    return Err(unsupported(
                        arguments[1].span(),
                        "a set element of this type",
                    ));
                };
                if declared.is_some_and(|declared| declared != elem) {
                    return Err(unsupported(span, "adding an element of another type"));
                }
                let raw = self.reserve_locals(8);
                self.store_slot(Reg::X0, raw);
                if is_heap_pointer(value_ty) {
                    self.emit_root_frame_slot(raw);
                }
                let boxed = self.reserve_locals(8);
                if is_boxed_scalar(value_ty) {
                    self.emit_box_scalar();
                }
                self.store_slot(Reg::X0, boxed);
                self.emit_root_frame_slot(boxed);
                // Already a member? Then the set is its own answer.
                let present = self.asm.new_label();
                let end = self.asm.new_label();
                // The copy's two slots are rooted before the branch below, not
                // inside it. The shadow stack is popped by a count worked out
                // while compiling, so a root pushed on one path only leaves the
                // other path popping one that was never pushed -- which is what
                // `Set#add(s, x)` did when `x` was already there.
                let acc = self.reserve_locals(8);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                let cursor = self.reserve_locals(8);
                self.load_slot(Reg::X0, source);
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                self.load_slot(Reg::X1, raw);
                self.load_slot(Reg::X0, source);
                let member = self.member_label(elem);
                self.asm.branch(member, BranchKind::Link);
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                let loop_start = self.asm.new_label();
                let copied = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(copied, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // the element, already boxed
                self.push_rooted(Reg::X0); // head for the cons below
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                self.store_slot(Reg::X0, acc);
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(copied);
                self.load_slot(Reg::X0, boxed);
                self.push_rooted(Reg::X0);
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell();
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(present);
                self.load_slot(Reg::X0, source);
                self.asm.bind(end);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Set(elem)))
            }
            // `Set#fromList(xs)`: the set literal's loop, over a chain that is
            // only known while running -- keep the first occurrence of each
            // element, in the order they arrive.
            ("Set#fromList", 1) => {
                let mark = self.open_temp_roots();
                let ty = self.expression(&arguments[0])?;
                let elem = match ty {
                    ValueType::List(elem) | ValueType::Set(elem) => elem,
                    ValueType::EmptyList | ValueType::EmptySet => {
                        self.close_temp_roots(mark);
                        return Ok(Some(ValueType::EmptySet));
                    }
                    _ => return Err(unsupported(span, "a set builtin on a non-collection")),
                };
                let cursor = self.reserve_locals(8);
                self.store_slot(Reg::X0, cursor);
                self.emit_root_frame_slot(cursor);
                let acc = self.reserve_locals(8);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 0); // the element, already boxed
                self.push_rooted(Reg::X0); // survives the scan, and is the head
                if is_boxed_scalar(elem_value_type(elem)) {
                    self.emit_unbox_scalar();
                }
                self.asm.mov_reg(Reg::X1, Reg::X0); // candidate
                self.load_slot(Reg::X0, acc);
                let member = self.member_label(elem);
                self.asm.branch(member, BranchKind::Link);
                let skip = self.asm.new_label();
                let after = self.asm.new_label();
                self.asm.branch(skip, BranchKind::CompareNonZero(Reg::X0));
                self.load_slot(Reg::X0, acc);
                self.emit_cons_cell(); // takes the parked head
                self.store_slot(Reg::X0, acc);
                self.asm.branch(after, BranchKind::Unconditional);
                self.asm.bind(skip);
                self.pop_rooted(Reg::X0); // a duplicate: drop the parked head
                self.asm.bind(after);
                self.load_slot(Reg::X0, cursor);
                self.emit_gc_load_ptr(Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                let reverse = self.reverse_label();
                self.asm.branch(reverse, BranchKind::Link);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Set(elem)))
            }
            // ---- enum-lowering primitives (`desugar_enums`) ----
            // `__gc_record(n)` / `__gc_alloc(bytes)`: zeroed heap
            // memory from the bump allocator (segments are fresh mmap
            // pages, so zeroing is free by construction).
            ("__gc_record", 1) | ("__gc_alloc", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, &format!("{name} with a non-Int size")));
                }
                self.emit_gc_allocation_size_check(
                    name,
                    if name == "__gc_record" {
                        crate::gc_layout::GC_MAX_POINTER_SLOT_COUNT
                    } else {
                        crate::gc_layout::GC_MAX_PAYLOAD_SIZE
                    },
                );
                // M6: a GC-shaped object with a 16-byte header. The enum
                // lowering boxes every scalar/bool/double field and the
                // discriminant, so a `__gc_record`'s n slots are all heap
                // pointers (POINTER_RECORD, size = 1 + field_count >= 1); a
                // `__gc_alloc` cell is raw bytes (RAW_BYTES). Both return the
                // user pointer (block + 16), so the `__gc_write`/`__gc_read`
                // payload offsets are unchanged.
                let shape = if name == "__gc_record" {
                    // n pointer slots -> n * 8 bytes of payload.
                    self.asm.lsl_imm(Reg::X5, Reg::X0, 3);
                    crate::gc_shape::BuiltinShape::PointerRecord
                } else {
                    // Preserve the logical byte count. The allocator owns
                    // block alignment; descriptor sizing must not see padding.
                    self.asm.mov_reg(Reg::X5, Reg::X0);
                    crate::gc_shape::BuiltinShape::RawBytes
                };
                self.emit_gc_alloc_call(shape); // x0 = user pointer
                Ok(Some(ValueType::Ptr))
            }
            ("__gc_write", 3) => {
                // A lowered enum value is one of these pointers wearing the
                // name of its enum, so the lowering's own reads and writes
                // take it exactly as they take a bare pointer.
                if !is_lowering_pointer(self.expression(&arguments[0])?) {
                    return Err(unsupported(span, "__gc_write to a non-pointer"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "__gc_write with a non-Int offset"));
                }
                self.asm.push(Reg::X0);
                let value_ty = self.expression(&arguments[2])?;
                if value_ty == ValueType::Unit {
                    return Err(unsupported(span, "__gc_write of unit"));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X1);
                self.pop_rooted(Reg::X0);
                if is_heap_pointer(value_ty) {
                    self.asm.add_reg(Reg::X5, Reg::X0, Reg::X1);
                    self.asm.mov_reg(Reg::X4, Reg::X2);
                    let store = self.gc_store_pointer_entry();
                    self.emit_gc_store_call(store);
                } else {
                    self.asm.str_reg_offset(Reg::X2, Reg::X0, Reg::X1);
                }
                Ok(Some(ValueType::Unit))
            }
            ("__gc_read", 2)
            | ("__gc_read_double", 2)
            | ("__gc_read_ptr", 2)
            | ("__gc_read_string", 2) => {
                if !is_lowering_pointer(self.expression(&arguments[0])?) {
                    return Err(unsupported(span, &format!("{name} of a non-pointer")));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, &format!("{name} with a non-Int offset")));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                if matches!(name, "__gc_read" | "__gc_read_double") {
                    // A scalar out of a RAW_BYTES box: no barrier (the box
                    // pointer itself was read through one). A Double's
                    // cell holds its raw bits, which is how Doubles travel.
                    self.asm.ldr_reg_offset(Reg::X0, Reg::X0, Reg::X1);
                } else {
                    self.emit_gc_load_ptr_reg_offset(Reg::X0, Reg::X1);
                }
                Ok(Some(match name {
                    "__gc_read" => ValueType::Int,
                    "__gc_read_double" => ValueType::Double,
                    "__gc_read_string" => ValueType::Str,
                    _ => ValueType::Ptr,
                }))
            }
            // On this backend rodata literals and heap strings are
            // already the same one-pointer layout; normalization is
            // the identity until a tracing collector exists.
            ("__gc_string", 1) => {
                if self.expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "__gc_string of a non-string"));
                }
                Ok(Some(ValueType::Str))
            }
            // The lowering wraps a Double enum payload in this so the x86-64
            // partial evaluator turns a *literal* argument into real bits
            // before storing it. Nothing here is folded -- a Double is always
            // already bits in a register -- so the coercion is the identity,
            // and only the type is worth checking.
            ("__runtime_double", 1) => {
                let ty = self.expression(&arguments[0])?;
                if ty != ValueType::Double {
                    return Err(unsupported(span, "__runtime_double of a non-Double"));
                }
                Ok(Some(ValueType::Double))
            }
            // ---- numeric builtins ----
            // Doubles travel as their raw bits in a general register, so each
            // of these moves through d0 and back. `abs` is the only one that
            // also has an integer form.
            ("double", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Int => {
                        self.asm.scvtf_d_from_x(0, Reg::X0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    ValueType::Double => Ok(Some(ValueType::Double)),
                    _ => Err(unsupported(span, "double of this type")),
                }
            }
            ("round", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {}
                    ValueType::Int => return Ok(Some(ValueType::Int)),
                    _ => return Err(unsupported(span, "round of this type")),
                }
                self.emit_double_to_int(name);
                Ok(Some(ValueType::Int))
            }
            // The transcendental functions, `pow`, `atan2` and
            // `String#parseDouble` are folded when their operands are known
            // while compiling.
            (
                "sin" | "cos" | "tan" | "asin" | "acos" | "atan" | "exp" | "log" | "log10" | "log2"
                | "String#parseDouble",
                1,
            )
            | ("pow" | "atan2", 2) => {
                let Some(value) = self.static_math_call(name, arguments) else {
                    return Err(unsupported(span, &format!("{name} of a run-time value")));
                };
                self.asm.mov_imm64(Reg::X0, value.to_bits());
                Ok(Some(ValueType::Double))
            }
            ("sqrt", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fsqrt_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    // The evaluator's sqrt is Double-valued for an Int too.
                    ValueType::Int => {
                        self.asm.scvtf_d_from_x(0, Reg::X0);
                        self.asm.fsqrt_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    _ => Err(unsupported(span, "sqrt of this type")),
                }
            }
            // `int` and `floor` are the same builtin in this language and
            // both *truncate toward zero* -- `floor(-4.7)` is -4, not -5.
            // `ceil` is a true ceiling. All are Int-valued.
            ("floor" | "int" | "ceil" | "__float64ToInt64", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {}
                    // An integer is already the answer.
                    ValueType::Int => return Ok(Some(ValueType::Int)),
                    _ => return Err(unsupported(span, &format!("{name} of this type"))),
                }
                self.emit_double_to_int(name);
                Ok(Some(ValueType::Int))
            }
            ("abs", 1) => {
                let ty = self.expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fabs_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    ValueType::Int => {
                        // negative ? 0 - value : value
                        let non_negative = self.asm.new_label();
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm
                            .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                        self.asm.mov_reg(Reg::X1, Reg::X0);
                        self.asm.mov_imm64(Reg::X0, 0);
                        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                        self.emit_int_range_check();
                        self.asm.bind(non_negative);
                        Ok(Some(ValueType::Int))
                    }
                    _ => Err(unsupported(span, "abs of this type")),
                }
            }
            ("__match_fail", 0) => {
                self.emit_fatal_output(b"klassic: match: no pattern matched\n");
                Ok(Some(ValueType::Never))
            }
            // `access(path, F_OK)`: the carry flag (Cond::Cc = success)
            // becomes the Bool result directly — the first user of the
            // M11 syscall-failure convention (issue #538).
            ("Dir#exists", 1) | ("FileOutput#exists", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.asm.mov_imm64(Reg::X1, 0); // F_OK
                self.emit_path_syscall(SYS_ACCESS, &[Reg::X0]);
                self.asm.cset_syscall_succeeded();
                Ok(Some(ValueType::Bool))
            }
            ("FileOutput#write", 2) | ("FileOutput#append", 2) => {
                if self.expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(
                        span,
                        &format!("{name} with non-string content"),
                    ));
                }
                // The content waits as a root while the path is built, since
                // building one from a run-time string allocates.
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_write(name == "FileOutput#append");
                Ok(Some(ValueType::Unit))
            }
            // `writeLines(path, lines)` is the lines joined with newlines and
            // written -- no trailing one, which is what the evaluator's own
            // `join` does. Building that call rather than a second string
            // walker keeps the two spellings the same code.
            ("FileOutput#writeLines", 2) => {
                let joined = Expr::Call {
                    callee: Box::new(Expr::Identifier {
                        name: "join".to_string(),
                        span,
                    }),
                    arguments: vec![
                        arguments[1].clone(),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                    span,
                };
                if self.expression(&joined)? != ValueType::Str {
                    return Err(unsupported(span, "writeLines of a non-string list"));
                }
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_write(false);
                Ok(Some(ValueType::Unit))
            }
            // `lines(path)` splits the file on newlines *without* a trailing
            // empty line, which is what the evaluator gets from Rust's
            // `str::lines`. Built here as the same expression `std.string`'s
            // own `lines` is written as, over two hidden locals so the text and
            // the split are each computed once.
            ("FileInput#lines", 1) | ("FileInput#readLines", 1) => {
                let mark = self.open_temp_roots();
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_read_all();
                let text = self.declare_local("__file_lines_text", ValueType::Str);
                self.store_slot(Reg::X0, text);
                self.emit_root_frame_slot(text);
                let name_expr = |name: &str| Expr::Identifier {
                    name: name.to_string(),
                    span,
                };
                let call = |name: &str, args: Vec<Expr>| Expr::Call {
                    callee: Box::new(Expr::Identifier {
                        name: name.to_string(),
                        span,
                    }),
                    arguments: args,
                    span,
                };
                let split = call(
                    "split",
                    vec![
                        name_expr("__file_lines_text"),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                );
                let parts_ty = self.expression(&split)?;
                let parts = self.declare_local("__file_lines_parts", parts_ty);
                self.store_slot(Reg::X0, parts);
                self.emit_root_frame_slot(parts);
                let trimmed = Expr::If {
                    condition: Box::new(call(
                        "isEmptyString",
                        vec![call(
                            "klassicBuiltinLast",
                            vec![name_expr("__file_lines_parts")],
                        )],
                    )),
                    then_branch: Box::new(call(
                        "klassicBuiltinTake",
                        vec![
                            name_expr("__file_lines_parts"),
                            Expr::Binary {
                                op: BinaryOp::Subtract,
                                lhs: Box::new(call("size", vec![name_expr("__file_lines_parts")])),
                                rhs: Box::new(Expr::Int {
                                    value: 1,
                                    kind: klassic_syntax::IntLiteralKind::Int,
                                    span,
                                }),
                                span,
                            },
                        ],
                    )),
                    else_branch: Some(Box::new(name_expr("__file_lines_parts"))),
                    span,
                };
                let lines = self.expression(&trimmed)?;
                self.close_temp_roots(mark);
                Ok(Some(lines))
            }
            // `path FileInput#open { stream => ... }`: the evaluator hands the
            // block the path itself and answers with the block's value, so this
            // is the block inlined with its parameter bound to the path. There
            // is no descriptor to keep or close -- reading happens inside.
            ("FileInput#open", 2) => {
                let Some((params, body)) = self.lambda_argument(&arguments[1]) else {
                    return Err(unsupported(arguments[1].span(), "opening with this block"));
                };
                if params.len() != 1 {
                    return Err(unsupported(
                        arguments[1].span(),
                        "an open block taking other than one stream",
                    ));
                }
                let index = self.intern_lambda(params, body);
                let opened = self.emit_inline_lambda_call(index, &arguments[0..1], span)?;
                Ok(Some(opened))
            }
            ("FileInput#all", 1) | ("FileInput#readAll", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_read_all();
                Ok(Some(ValueType::Str))
            }
            ("FileOutput#delete", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_delete();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#mkdir", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_mkdir();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#delete", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_delete();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#mkdirs", 1) => {
                // Each parent directory is created in turn, so this one needs
                // the path's text here rather than at run time -- a `val`
                // holding a literal counts.
                let Some(path) = self.literal_string(&arguments[0]) else {
                    return Err(unsupported(
                        arguments[0].span(),
                        "mkdirs of a path that is not a literal",
                    ));
                };
                // An empty path is a no-op, matching the evaluator's
                // `fs::create_dir_all("")` (which succeeds); `mkdir("")`
                // itself would fail with ENOENT, not EEXIST, and abort.
                let mut prefixes = Vec::new();
                if !path.is_empty() {
                    for (index, ch) in path.char_indices() {
                        if ch == '/' && index > 0 {
                            prefixes.push(path[..index].to_string());
                        }
                    }
                    prefixes.push(path.clone());
                }
                for prefix in prefixes {
                    let prefix_offset = self.asm.intern_nul_terminated(&prefix);
                    self.asm.load_rodata_address(Reg::X0, prefix_offset);
                    self.emit_dir_mkdir_tolerating_eexist();
                }
                self.asm.mov_imm64(Reg::X0, 0); // Unit
                Ok(Some(ValueType::Unit))
            }
            ("Dir#isDirectory", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_stat_mode_is(S_IFDIR_SHIFTED);
                Ok(Some(ValueType::Bool))
            }
            ("Dir#isFile", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_stat_mode_is(S_IFREG_SHIFTED);
                Ok(Some(ValueType::Bool))
            }
            ("Dir#move", 2) => {
                self.emit_path_cstring(&arguments[0])?;
                // The source waits as a root: a run-time target path allocates,
                // and a collection would move the buffer it is parked in.
                // Under --gc=generational a root must address an object's
                // payload, not an interior byte, so the buffer's own address
                // (payload - 8) is what waits; a rodata path stays external.
                let generational = self.gc_gen.is_some();
                if generational {
                    self.asm.sub_reg_imm(Reg::X0, Reg::X0, 8);
                }
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                if generational {
                    self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                }
                self.emit_dir_move();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#current", 0) => {
                self.emit_dir_current();
                Ok(Some(ValueType::Str))
            }
            // `HOME` and `TMPDIR` are where the evaluator reads these from,
            // and `Dir#temp` falls back to `/tmp` the way it does there.
            ("Dir#home", 0) => {
                self.emit_environment_static_key(b"HOME");
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                self.emit_fatal_output(
                    b"klassic: failed to get home dir: environment variable HOME is not set\n",
                );
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                Ok(Some(ValueType::Str))
            }
            ("Dir#temp", 0) => {
                self.emit_environment_static_key(b"TMPDIR");
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                let fallback = self.asm.intern_rodata(b"/tmp");
                self.asm.load_rodata_address(Reg::X9, fallback);
                self.asm.mov_imm64(Reg::X2, 4);
                self.emit_heap_string_from_bytes();
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                self.asm.bind(done);
                Ok(Some(ValueType::Str))
            }
            ("Environment#exists", 1) => {
                self.emit_environment_key(&arguments[0])?;
                self.emit_environment_lookup();
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Ne);
                Ok(Some(ValueType::Bool))
            }
            // `Environment#get(name)`: the variable's value, or the
            // evaluator's error when there is no such variable.
            ("Environment#get", 1) => {
                self.emit_environment_key(&arguments[0])?;
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                self.emit_fatal_output(b"klassic: failed to read environment variable\n");
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                Ok(Some(ValueType::Str))
            }
            ("Time#nowMillis", 0) => {
                self.emit_time_now_millis();
                Ok(Some(ValueType::Int))
            }
            _ => Ok(None),
        }
    }

    /// Call a top-level annotated function: arguments are evaluated
    /// left to right onto the machine stack, then popped into the
    /// AAPCS64 argument registers right to left.
    /// The type of an expression, worked out *without* emitting code, for
    /// decisions that must happen before compiling anything -- currently
    /// choosing between same-named typeclass instance methods. Deliberately
    /// partial: `None` means "cannot tell cheaply", and every caller has a
    /// defined behaviour for that.
    fn static_type_of(&self, expr: &Expr) -> Option<ValueType> {
        match expr {
            Expr::Int { .. } => Some(ValueType::Int),
            Expr::Double { .. } => Some(ValueType::Double),
            Expr::Bool { .. } => Some(ValueType::Bool),
            Expr::String { .. } | Expr::StringInterpolation { .. } => Some(ValueType::Str),
            Expr::Identifier { name, .. } => self.lookup(name).map(|(_, ty)| ty),
            Expr::ListLiteral { elements, .. } => match elements.first() {
                None => Some(ValueType::EmptyList),
                Some(first) => list_elem_of(self.static_type_of(first)?).map(ValueType::List),
            },
            Expr::SetLiteral { elements, .. } => match elements.first() {
                None => Some(ValueType::EmptySet),
                Some(first) => list_elem_of(self.static_type_of(first)?).map(ValueType::Set),
            },
            Expr::RecordConstructor { name, .. } => self
                .records
                .iter()
                .position(|record| record.usable && &record.name == name)
                .map(|index| ValueType::Record(index as u32)),
            // `p.x` on a record: the field's declared type, which is what
            // picks `show(p.x)`'s instance inside `instance Show<Point>`.
            Expr::FieldAccess { target, field, .. } => {
                let ValueType::Record(index) = self.static_type_of(target)? else {
                    return None;
                };
                self.records
                    .get(index as usize)?
                    .fields
                    .iter()
                    .find(|(name, _)| name == field)
                    .map(|(_, ty)| *ty)
            }
            Expr::Call { callee, .. } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                let mut matching = self.functions.iter().filter(|(n, _)| n == name);
                let first = matching.next()?;
                // Only unambiguous when the name has exactly one definition.
                matching.next().is_none().then_some(first.1.ret)
            }
            _ => None,
        }
    }

    /// Build the evaluator's textual form of a cons list as a heap string:
    /// `[1, 2, 3]` for a list, `%(1, 2)` for a set, `[]` when empty.
    ///
    /// Every step allocates -- each element's text, each concatenation -- so
    /// the input cursor and the string being built live in rooted slots and
    /// the loop re-reads them rather than holding them in registers.
    fn emit_list_to_str(
        &mut self,
        elem: ListElem,
        open: &str,
        close: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let cursor = self.reserve_locals(24);
        let acc = cursor + 8;
        let sep = acc + 8;
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let open_offset = self.asm.intern_string_object(open);
        self.asm.load_rodata_address(Reg::X0, open_offset);
        self.emit_heap_string_copy();
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, sep);

        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        let no_sep = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        // Separator before every element but the first.
        self.load_slot(Reg::X0, sep);
        self.asm.branch(no_sep, BranchKind::CompareZero(Reg::X0));
        let comma_offset = self.asm.intern_string_object(", ");
        self.asm.load_rodata_address(Reg::X0, comma_offset);
        self.emit_heap_string_copy();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.store_slot(Reg::X0, acc);
        self.asm.bind(no_sep);
        self.asm.mov_imm64(Reg::X0, 1);
        self.store_slot(Reg::X0, sep);
        // The element's own text.
        let elem_ty = elem_value_type(elem);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        match elem {
            ListElem::Int => self.emit_int_to_str(),
            ListElem::Bool => self.emit_bool_to_str(),
            ListElem::Str => {}
            ListElem::Enum(shape) => self.emit_enum_to_str(shape, span)?,
            ListElem::LoweredEnum(index) => self.emit_lowered_enum_to_str(index, span)?,
            ListElem::Map(..) => {
                return Err(unsupported(span, "rendering a map element"));
            }
            ListElem::Record(_) => {
                return Err(unsupported(span, "rendering a record element"));
            }
            // Same renderer one level down; the element pointer is already in
            // x0, and the result replaces it.
            ListElem::Nested { .. } => {
                let inner = elem
                    .nested_inner()
                    .expect("a nested element is a list of its inner element");
                self.emit_list_to_str(inner, "[", "]", span)?;
            }
            ListElem::Double => self.emit_double_to_str(),
        }
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.store_slot(Reg::X0, acc);
        // Advance.
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);

        let close_offset = self.asm.intern_string_object(close);
        self.asm.load_rodata_address(Reg::X0, close_offset);
        self.emit_heap_string_copy();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.close_temp_roots(mark);
        Ok(())
    }

    /// Append the text of a literal to the string builder in `acc`.
    fn emit_append_literal(&mut self, acc: u32, text: &str) {
        let offset = self.asm.intern_string_object(text);
        self.asm.load_rodata_address(Reg::X0, offset);
        self.emit_heap_string_copy();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.store_slot(Reg::X0, acc);
    }

    /// The rendering `emit_print_enum_inline` writes to stdout, built as a heap
    /// string instead -- which is what `"#{result}"` and a list of enums need.
    /// The value is in x0 and the string replaces it.
    fn emit_enum_to_str(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        if self.printing_enums.contains(&shape) {
            return Err(unsupported(span, "rendering an enum that holds itself"));
        }
        self.printing_enums.push(shape);
        let result = self.emit_enum_to_str_variants(shape, span);
        self.printing_enums.pop();
        result
    }

    fn emit_enum_to_str_variants(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
        let variants = self.generic_enums[enum_index].1.clone();
        let mark = self.open_temp_roots();
        let value = self.reserve_locals(16);
        let acc = value + 8;
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);
        // The builder starts empty, and is rooted before any branch so every
        // path through the switch below has pushed the same roots.
        let empty = self.asm.intern_string_object("");
        self.asm.load_rodata_address(Reg::X0, empty);
        self.emit_heap_string_copy();
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);
        let end = self.asm.new_label();
        for (tag, (variant, arity)) in variants.iter().enumerate() {
            if payloads[tag].contains(&ValueType::Never) {
                continue;
            }
            let next = self.asm.new_label();
            self.load_slot(Reg::X0, value);
            self.emit_gc_load_ptr(Reg::X0, 0); // the boxed tag
            self.emit_unbox_scalar();
            self.asm.cmp_imm(Reg::X0, tag as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_append_literal(acc, variant);
            if *arity > 0 {
                self.emit_append_literal(acc, "(");
                let fields = payloads[tag].clone();
                for (position, field_ty) in fields.iter().copied().take(*arity).enumerate() {
                    if position > 0 {
                        self.emit_append_literal(acc, ", ");
                    }
                    self.load_slot(Reg::X0, value);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    if is_boxed_scalar(field_ty) {
                        self.emit_unbox_scalar();
                    }
                    match field_ty {
                        ValueType::Int => self.emit_int_to_str(),
                        ValueType::Double => self.emit_double_to_str(),
                        ValueType::Bool => self.emit_bool_to_str(),
                        ValueType::Str => {}
                        ValueType::Enum(inner) => self.emit_enum_to_str(inner, span)?,
                        ValueType::LoweredEnum(inner) => {
                            self.emit_lowered_enum_to_str(inner, span)?
                        }
                        ValueType::List(elem) => self.emit_list_to_str(elem, "[", "]", span)?,
                        ValueType::Set(elem) => self.emit_list_to_str(elem, "%(", ")", span)?,
                        other => {
                            return Err(unsupported(
                                span,
                                &format!(
                                    "rendering an enum payload of type {}",
                                    type_display_name(other)
                                ),
                            ));
                        }
                    }
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.load_slot(Reg::X0, acc);
                    self.emit_str_concat();
                    self.store_slot(Reg::X0, acc);
                }
                self.emit_append_literal(acc, ")");
            }
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// The lowered enum value in x0 as a heap string, `Variant(field, ...)`.
    /// The same switch `emit_print_lowered_enum` writes, building into a
    /// rooted accumulator instead of writing to stdout, so it can go in a
    /// string interpolation hole.
    fn emit_lowered_enum_to_str(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        if self.printing_lowered_enums.contains(&index) {
            return Err(unsupported(span, "rendering an enum that holds itself"));
        }
        self.printing_lowered_enums.push(index);
        let result = self.emit_lowered_enum_to_str_variants(index, span);
        self.printing_lowered_enums.pop();
        result
    }

    fn emit_lowered_enum_to_str_variants(
        &mut self,
        index: u32,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let variants: Vec<(String, Vec<LoweredFieldRepr>)> = self
            .lowered_enum_table
            .info(index)
            .variants
            .iter()
            .map(|variant| (variant.name.clone(), variant.fields.clone()))
            .collect();
        if variants.is_empty() {
            return Err(unsupported(span, "rendering an enum with no variants"));
        }
        let mark = self.open_temp_roots();
        let value = self.reserve_locals(16);
        let acc = value + 8;
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);
        let empty = self.asm.intern_string_object("");
        self.asm.load_rodata_address(Reg::X0, empty);
        self.emit_heap_string_copy();
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);
        let end = self.asm.new_label();
        for (tag, (name, fields)) in variants.iter().enumerate() {
            let next = self.asm.new_label();
            self.load_slot(Reg::X0, value);
            self.emit_gc_load_ptr(Reg::X0, 0); // the boxed tag
            self.emit_unbox_scalar();
            self.asm.cmp_imm(Reg::X0, tag as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_append_literal(acc, name);
            if !fields.is_empty() {
                self.emit_append_literal(acc, "(");
                for (position, repr) in fields.iter().enumerate() {
                    if position > 0 {
                        self.emit_append_literal(acc, ", ");
                    }
                    self.load_slot(Reg::X0, value);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    match repr {
                        LoweredFieldRepr::Int => {
                            self.emit_unbox_scalar();
                            self.emit_int_to_str();
                        }
                        LoweredFieldRepr::Bool => {
                            self.emit_unbox_scalar();
                            self.emit_bool_to_str();
                        }
                        LoweredFieldRepr::Str => {}
                        LoweredFieldRepr::Enum(name) => {
                            let Some(inner) = self.lowered_enum_table.index_by_name(name) else {
                                return Err(unsupported(
                                    span,
                                    "rendering an enum payload of this type",
                                ));
                            };
                            self.emit_lowered_enum_to_str(inner, span)?;
                        }
                        LoweredFieldRepr::Double => {
                            self.emit_unbox_scalar();
                            self.emit_double_to_str();
                        }
                    }
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.load_slot(Reg::X0, acc);
                    self.emit_str_concat();
                    self.store_slot(Reg::X0, acc);
                }
                self.emit_append_literal(acc, ")");
            }
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// Leave the trimmed window of the string in x0 as `[x3, x2)` over the
    /// bytes at x1: the evaluator's `is_int`/`is_double` both start with
    /// `trim()`, and everything after reads that window.
    fn emit_trim_window(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.add_reg_imm(Reg::X1, Reg::X0, 8); // bytes
        self.asm.mov_imm64(Reg::X3, 0);
        let left_loop = self.asm.new_label();
        let left_done = self.asm.new_label();
        self.asm.bind(left_loop);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(left_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.emit_branch_unless_ascii_space(Reg::X4, left_done);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(left_loop, BranchKind::Unconditional);
        self.asm.bind(left_done);
        let right_loop = self.asm.new_label();
        let right_done = self.asm.new_label();
        self.asm.bind(right_loop);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        self.asm
            .branch(right_done, BranchKind::Conditional(Cond::Le));
        self.asm.sub_reg_imm(Reg::X5, Reg::X2, 1);
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X5);
        self.emit_branch_unless_ascii_space(Reg::X4, right_done);
        self.asm.mov_reg(Reg::X2, Reg::X5);
        self.asm.branch(right_loop, BranchKind::Unconditional);
        self.asm.bind(right_done);
    }

    /// Branch to `label` unless the byte in `reg` is ASCII whitespace.
    fn emit_branch_unless_ascii_space(&mut self, reg: Reg, label: Label) {
        let is_space = self.asm.new_label();
        for byte in [b' ', b'\t', b'\n', b'\r', 0x0b, 0x0c] {
            self.asm.cmp_imm(reg, u32::from(byte));
            self.asm.branch(is_space, BranchKind::Conditional(Cond::Eq));
        }
        self.asm.branch(label, BranchKind::Unconditional);
        self.asm.bind(is_space);
    }

    /// `String#isInt(s)` for a string only known at run time: what
    /// Rust's `s.trim().parse()` accepts, range included. Only a number as
    /// long as the limits needs comparing, and it compares digits, so no
    /// 128-bit arithmetic is involved.
    fn emit_str_is_int(&mut self, positive_limit: &[u8], negative_limit: &[u8]) {
        let limit_digits = positive_limit.len() as u32;
        let positive = self.asm.intern_rodata(positive_limit);
        let negative = self.asm.intern_rodata(negative_limit);
        let no = self.asm.new_label();
        let yes = self.asm.new_label();
        let done = self.asm.new_label();
        self.emit_trim_window();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        // An optional sign, remembered in x7.
        let signed = self.asm.new_label();
        let after_sign = self.asm.new_label();
        self.asm.mov_imm64(Reg::X7, 0);
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'+'));
        self.asm.branch(signed, BranchKind::Conditional(Cond::Eq));
        self.asm.cmp_imm(Reg::X4, u32::from(b'-'));
        self.asm
            .branch(after_sign, BranchKind::Conditional(Cond::Ne));
        self.asm.mov_imm64(Reg::X7, 1);
        self.asm.bind(signed);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.bind(after_sign);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        // Leading zeros do not count towards the range; keep the last digit.
        let zero_loop = self.asm.new_label();
        let zeros_done = self.asm.new_label();
        self.asm.bind(zero_loop);
        self.asm.sub_reg(Reg::X5, Reg::X2, Reg::X3);
        self.asm.cmp_imm(Reg::X5, 1);
        self.asm
            .branch(zeros_done, BranchKind::Conditional(Cond::Le));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm
            .branch(zeros_done, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(zero_loop, BranchKind::Unconditional);
        self.asm.bind(zeros_done);
        // Every remaining byte has to be a digit.
        let digit_loop = self.asm.new_label();
        let digits_done = self.asm.new_label();
        self.asm.mov_reg(Reg::X5, Reg::X3);
        self.asm.bind(digit_loop);
        self.asm.cmp_reg(Reg::X5, Reg::X2);
        self.asm
            .branch(digits_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X5);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(digit_loop, BranchKind::Unconditional);
        self.asm.bind(digits_done);
        self.asm.sub_reg(Reg::X5, Reg::X2, Reg::X3);
        self.asm.cmp_imm(Reg::X5, limit_digits);
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.branch(yes, BranchKind::Conditional(Cond::Lt));
        let use_negative = self.asm.new_label();
        let limit_ready = self.asm.new_label();
        self.asm.cmp_imm(Reg::X7, 0);
        self.asm
            .branch(use_negative, BranchKind::Conditional(Cond::Ne));
        self.asm.load_rodata_address(Reg::X6, positive);
        self.asm.branch(limit_ready, BranchKind::Unconditional);
        self.asm.bind(use_negative);
        self.asm.load_rodata_address(Reg::X6, negative);
        self.asm.bind(limit_ready);
        let compare_loop = self.asm.new_label();
        self.asm.mov_imm64(Reg::X5, 0);
        self.asm.bind(compare_loop);
        self.asm.cmp_imm(Reg::X5, limit_digits);
        self.asm.branch(yes, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.ldrb_reg_offset(Reg::X8, Reg::X6, Reg::X5);
        self.asm.cmp_reg(Reg::X4, Reg::X8);
        self.asm.branch(yes, BranchKind::Conditional(Cond::Lt));
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(compare_loop, BranchKind::Unconditional);
        self.asm.bind(yes);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(no);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// `String#isDouble(s)` for a string only known at run time: what
    /// `s.trim().parse::<f64>()` accepts -- an optional sign, then `inf`,
    /// `infinity` or `nan` in either case, or digits with an optional point
    /// and an optional exponent. Too large to represent parses as infinity
    /// rather than failing, so there is no range check.
    fn emit_str_is_double(&mut self) {
        let no = self.asm.new_label();
        let yes = self.asm.new_label();
        let done = self.asm.new_label();
        self.emit_trim_window();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        let signed = self.asm.new_label();
        let after_sign = self.asm.new_label();
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'+'));
        self.asm.branch(signed, BranchKind::Conditional(Cond::Eq));
        self.asm.cmp_imm(Reg::X4, u32::from(b'-'));
        self.asm
            .branch(after_sign, BranchKind::Conditional(Cond::Ne));
        self.asm.bind(signed);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.bind(after_sign);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        // `inf`, `infinity` and `nan`, in any case.
        for word in [b"infinity".as_slice(), b"inf".as_slice(), b"nan".as_slice()] {
            let offset = self.asm.intern_rodata(word);
            let mismatch = self.asm.new_label();
            let compare = self.asm.new_label();
            self.asm.sub_reg(Reg::X5, Reg::X2, Reg::X3);
            self.asm.cmp_imm(Reg::X5, word.len() as u32);
            self.asm.branch(mismatch, BranchKind::Conditional(Cond::Ne));
            self.asm.load_rodata_address(Reg::X6, offset);
            self.asm.mov_imm64(Reg::X5, 0);
            self.asm.bind(compare);
            self.asm.cmp_imm(Reg::X5, word.len() as u32);
            self.asm.branch(yes, BranchKind::Conditional(Cond::Ge));
            self.asm.add_reg(Reg::X9, Reg::X3, Reg::X5);
            self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X9);
            // Lower-case the input byte; the words above are lower-case.
            self.asm.mov_imm64(Reg::X10, 0x20);
            self.asm.orr_reg(Reg::X4, Reg::X4, Reg::X10);
            self.asm.ldrb_reg_offset(Reg::X8, Reg::X6, Reg::X5);
            self.asm.cmp_reg(Reg::X4, Reg::X8);
            self.asm.branch(mismatch, BranchKind::Conditional(Cond::Ne));
            self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
            self.asm.branch(compare, BranchKind::Unconditional);
            self.asm.bind(mismatch);
        }
        // Digits, an optional point with more digits, at least one of the two.
        self.asm.mov_imm64(Reg::X7, 0);
        let int_digits = self.asm.new_label();
        let int_done = self.asm.new_label();
        self.asm.bind(int_digits);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(int_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm.branch(int_done, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm.branch(int_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(int_digits, BranchKind::Unconditional);
        self.asm.bind(int_done);
        let after_point = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(after_point, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'.'));
        self.asm
            .branch(after_point, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        let frac_digits = self.asm.new_label();
        self.asm.bind(frac_digits);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(after_point, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm
            .branch(after_point, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm
            .branch(after_point, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(frac_digits, BranchKind::Unconditional);
        self.asm.bind(after_point);
        self.asm.cmp_imm(Reg::X7, 0);
        self.asm.branch(no, BranchKind::Conditional(Cond::Eq));
        // An optional exponent, which needs at least one digit of its own.
        let after_exponent = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(after_exponent, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.mov_imm64(Reg::X10, 0x20);
        self.asm.orr_reg(Reg::X4, Reg::X4, Reg::X10);
        self.asm.cmp_imm(Reg::X4, u32::from(b'e'));
        self.asm
            .branch(after_exponent, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        let exponent_signed = self.asm.new_label();
        let exponent_digits = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'+'));
        self.asm
            .branch(exponent_signed, BranchKind::Conditional(Cond::Eq));
        self.asm.cmp_imm(Reg::X4, u32::from(b'-'));
        self.asm
            .branch(exponent_digits, BranchKind::Conditional(Cond::Ne));
        self.asm.bind(exponent_signed);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.bind(exponent_digits);
        self.asm.mov_imm64(Reg::X7, 0);
        let exponent_loop = self.asm.new_label();
        let exponent_done = self.asm.new_label();
        self.asm.bind(exponent_loop);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(exponent_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm
            .branch(exponent_done, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm
            .branch(exponent_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(exponent_loop, BranchKind::Unconditional);
        self.asm.bind(exponent_done);
        self.asm.cmp_imm(Reg::X7, 0);
        self.asm.branch(no, BranchKind::Conditional(Cond::Eq));
        self.asm.bind(after_exponent);
        // Anything left over means it was not a number.
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ne));
        self.asm.bind(yes);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(no);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// Is every byte of the string in x0 an ASCII digit? x0 becomes the Bool.
    /// An empty string answers false, which is what both digit patterns want.
    fn emit_str_all_digits(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8); // bytes
        let loop_start = self.asm.new_label();
        let no = self.asm.new_label();
        let yes = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.branch(no, BranchKind::CompareZero(Reg::X2));
        self.asm.bind(loop_start);
        self.asm.branch(yes, BranchKind::CompareZero(Reg::X2));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(yes);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(no);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// `matches(input, pattern)`: the language's deliberately tiny regex --
    /// `.*` matches anything, `[0-9]+` a non-empty run of digits, `[0-9]` a
    /// single digit, and any other pattern is a literal to compare against.
    ///
    /// Decided at run time by comparing the pattern string, where the x86-64
    /// backend folds it at compile time from a static string; doing it this way
    /// costs three string comparisons and works for a pattern that is not a
    /// literal.
    fn emit_str_matches(&mut self) {
        // x0 = input, x1 = pattern. Both are parked as roots: building each
        // literal below allocates.
        self.push_rooted(Reg::X0); // input, at [sp + 16] after the next push
        self.push_rooted(Reg::X1); // pattern, at [sp]
        let matched = self.asm.new_label();
        let unmatched = self.asm.new_label();
        let done = self.asm.new_label();
        let literal = self.asm.new_label();
        let digits_plus = self.asm.new_label();
        let single_digit = self.asm.new_label();

        // Each test compares the pattern against one of the three forms.
        for (text, target) in [
            (".*", matched),
            ("[0-9]+", digits_plus),
            ("[0-9]", single_digit),
        ] {
            let offset = self.asm.intern_string_object(text);
            self.asm.load_rodata_address(Reg::X0, offset);
            self.emit_heap_string_copy(); // the literal, as a heap string
            self.asm.mov_reg(Reg::X1, Reg::X0);
            // The pattern is read after the copy allocates, from its root.
            self.asm.add_reg_sp_imm(Reg::X3, 0);
            self.load_rooted_field(Reg::X0, Reg::X3, 0); // the pattern
            self.emit_str_eq();
            self.asm.branch(target, BranchKind::CompareNonZero(Reg::X0));
        }
        self.asm.branch(literal, BranchKind::Unconditional);

        // `[0-9]+`: a non-empty run of digits.
        self.asm.bind(digits_plus);
        self.asm.add_reg_sp_imm(Reg::X3, 16);
        self.load_rooted_field(Reg::X0, Reg::X3, 0); // the input
        self.emit_str_all_digits();
        self.asm
            .branch(matched, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(unmatched, BranchKind::Unconditional);

        // `[0-9]`: exactly one digit.
        self.asm.bind(single_digit);
        self.asm.add_reg_sp_imm(Reg::X3, 16);
        self.load_rooted_field(Reg::X0, Reg::X3, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.cmp_imm(Reg::X2, 1);
        self.asm
            .branch(unmatched, BranchKind::Conditional(Cond::Ne));
        self.emit_str_all_digits();
        self.asm
            .branch(matched, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(unmatched, BranchKind::Unconditional);

        // Anything else is a literal to equal.
        self.asm.bind(literal);
        self.asm.add_reg_sp_imm(Reg::X3, 16);
        self.load_rooted_field(Reg::X0, Reg::X3, 0); // the input
        self.asm.add_reg_sp_imm(Reg::X3, 0);
        self.load_rooted_field(Reg::X1, Reg::X3, 0); // the pattern
        self.emit_str_eq();
        self.asm
            .branch(matched, BranchKind::CompareNonZero(Reg::X0));

        self.asm.bind(unmatched);
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(matched);
        self.asm.mov_imm64(Reg::X2, 1);
        self.asm.bind(done);
        self.pop_rooted(Reg::X1);
        self.pop_rooted(Reg::X0);
        self.asm.mov_reg(Reg::X0, Reg::X2);
    }

    /// Content equality for two cons chains: x0 and x1 are the heads, x0
    /// becomes the Bool.
    ///
    /// Walks both at once -- equal length, equal elements, in order. The
    /// element comparison is by type: a boxed scalar is unboxed and compared
    /// by value, a string by its bytes. Nothing here allocates, so no rooting
    /// is needed, but the string comparison clobbers x0-x7, so both cursors
    /// live on the machine stack across it.
    fn emit_list_eq(&mut self, elem: ListElem, span: Span) -> Result<(), Diagnostic> {
        let elem_ty = elem_value_type(elem);
        if matches!(elem, ListElem::Double) {
            // Comparing the raw bits is not IEEE equality, and no sample
            // program asks for it, so it is refused rather than quietly wrong.
            return Err(unsupported(span, "comparing lists of Double"));
        }
        let loop_start = self.asm.new_label();
        let equal = self.asm.new_label();
        let different = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        // Either chain ending decides it: both nil is equal, one nil is not.
        let lhs_more = self.asm.new_label();
        self.asm
            .branch(lhs_more, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(equal, BranchKind::CompareZero(Reg::X1));
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(lhs_more);
        self.asm.branch(different, BranchKind::CompareZero(Reg::X1));

        // Park both cursors: the element reads and the string comparison
        // below clobber the registers holding them.
        self.asm.push(Reg::X0); // lhs cursor, at [sp + 16] after the next push
        self.asm.push(Reg::X1); // rhs cursor, at [sp]
        self.asm.add_reg_sp_imm(Reg::X3, 16);
        self.asm.ldr_imm(Reg::X0, Reg::X3, 0);
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        self.asm.mov_reg(Reg::X2, Reg::X0); // the left element
        self.asm.add_reg_sp_imm(Reg::X3, 0);
        self.asm.ldr_imm(Reg::X0, Reg::X3, 0);
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        self.asm.mov_reg(Reg::X1, Reg::X0); // the right element
        self.asm.mov_reg(Reg::X0, Reg::X2);
        if elem_ty == ValueType::Str {
            self.emit_str_eq(); // x0 = Bool
        } else if let Some(inner) = elem.nested_inner() {
            // The elements are themselves lists, so they compare by content
            // too -- a pointer comparison here would call two separately built
            // inner lists different, which is what it did before the nested
            // element type existed. The recursion is at codegen time and
            // terminates because the depth decreases.
            self.emit_list_eq(inner, span)?;
        } else if matches!(
            elem_ty,
            ValueType::LoweredEnum(_) | ValueType::Enum(_) | ValueType::Record(_) | ValueType::Ptr
        ) {
            // A heap element compares by contents, for the same reason a
            // nested list does: two separately built `Sm(1)`s are one value.
            let deep_equal = self.gc_deep_equal_label();
            self.asm.mov_reg(Reg::X5, Reg::X0);
            self.asm.mov_reg(Reg::X4, Reg::X1);
            self.asm.branch(deep_equal, BranchKind::Link);
        } else {
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.cset(Reg::X0, Cond::Eq);
        }
        // Take the cursors back on both paths, so the stack stays balanced.
        let same = self.asm.new_label();
        self.asm.branch(same, BranchKind::CompareNonZero(Reg::X0));
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(same);
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);

        // Advance both cursors. The barrier preserves x1-x7, so the right
        // cursor survives the left read.
        self.asm.push(Reg::X1);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.asm.mov_reg(Reg::X2, Reg::X0); // the left next
        self.asm.pop(Reg::X1);
        self.asm.push(Reg::X2);
        self.emit_gc_load_ptr(Reg::X1, 8);
        self.asm.mov_reg(Reg::X1, Reg::X0); // the right next
        self.asm.pop(Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);

        self.asm.bind(equal);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(different);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        Ok(())
    }

    /// `map(list)(f)`: a fresh list of `f` applied to each element.
    ///
    /// The lambda's body is compiled *once*, inside the loop, with its
    /// parameter bound to the current element -- so this is a real runtime
    /// map rather than an unrolling, and it works for a list of any length
    /// including one whose length is not known until run time. The result is
    /// built by prepending and then reversed, reusing the cons-list machinery
    /// the set literal already shares.
    fn emit_list_map(
        &mut self,
        list: &Expr,
        param: &str,
        body: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let list_ty = self.expression(list)?;
        let elem = match list_ty {
            ValueType::List(elem) => elem,
            // Mapping over an empty list is an empty list, whatever f is.
            ValueType::EmptyList => return Ok(ValueType::EmptyList),
            _ => return Err(unsupported(list.span(), "mapping over this value")),
        };
        // Three frame slots: the input cursor, the accumulated output and the
        // element the lambda parameter names. The first two hold heap
        // references across the allocations the body and the cons perform, so
        // both are rooted; the parameter slot is rooted only when its type is
        // a reference.
        let cursor = self.reserve_locals(24);
        let acc = cursor + 8;
        let param_slot = acc + 8;
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        self.asm.mov_imm64(Reg::X0, 0); // acc = nil
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);

        let elem_ty = elem_value_type(elem);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        // element = [cursor + 0], unboxed when it is a scalar
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        self.store_slot(Reg::X0, param_slot);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.scopes
            .last_mut()
            .expect("emitter scope")
            .insert(param.to_string(), (param_slot, elem_ty));
        if is_heap_pointer(elem_ty) {
            self.emit_root_frame_slot(param_slot);
        }
        let mapped = self.expression(body)?;
        let Some(mapped_elem) = list_elem_of(mapped) else {
            return Err(unsupported(body.span(), "a mapped element of this type"));
        };
        if is_boxed_scalar(mapped) {
            self.emit_box_scalar();
        }
        // acc = cons(mapped, acc)
        self.push_rooted(Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_cons_cell();
        self.store_slot(Reg::X0, acc);
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // cursor = [cursor + 8]
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);

        // Prepending reversed the order; put it back.
        self.load_slot(Reg::X0, acc);
        let reverse = self.reverse_label();
        self.asm.push_frame_record(); // the bl clobbers x30
        self.asm.branch(reverse, BranchKind::Link);
        self.asm.pop_frame_record();
        self.close_temp_roots(mark);
        let _ = span;
        Ok(ValueType::List(mapped_elem))
    }

    /// The type of an expression under an overlay of extra bindings, worked
    /// out without emitting code. This is how a generic def's *return* type
    /// is found: bind its parameters to the argument types from the call
    /// site, then read the body's type. `None` means "cannot tell cheaply",
    /// and callers treat that as unsupported rather than guessing.
    ///
    /// The overlay grows as a block's `val`s are walked, so a body that
    /// computes through locals -- the usual shape -- is covered. A recursive
    /// call reads as `None`, which an `if` merges away as long as the other
    /// branch is concrete; that is exactly what makes `def fact(n) = if (n <
    /// 2) 1 else n * fact(n - 1)` work.
    fn static_type_under(
        &mut self,
        expr: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        // Inferring through a call means inferring that callee's body too, so
        // a bound keeps a recursive or mutually recursive chain finite. The
        // `if` merge below is what still gets a useful answer out of a
        // recursive function: the branch that bottoms out types, and the one
        // that recurses contributes nothing.
        if depth > 40 {
            return None;
        }
        match expr {
            Expr::Identifier { name, .. } => locals
                .iter()
                .rev()
                .find(|(n, _)| n == name)
                .map(|(_, ty)| *ty)
                .or_else(|| self.lookup(name).map(|(_, ty)| ty)),
            // Typed the way the emitter types it, so an `if` with a `null`
            // branch predicts the nullable join rather than the other branch.
            Expr::Null { .. } => Some(ValueType::Null),
            // `#Name(a, b)`. A generic record's fields take their types from
            // the arguments, which is the same rule compiling one uses -- so
            // predicting one interns the shape compilation would intern, and
            // both agree on the index.
            Expr::RecordConstructor {
                name, arguments, ..
            } => {
                if let Some(index) = self
                    .records
                    .iter()
                    .position(|record| record.usable && record.name == *name)
                    .filter(|_| {
                        !self.generic_records.iter().any(|record| {
                            record.name == *name && record.fields.len() == arguments.len()
                        })
                    })
                {
                    return Some(ValueType::Record(index as u32));
                }
                let declared = self
                    .generic_records
                    .iter()
                    .find(|record| record.name == *name && record.fields.len() == arguments.len())
                    .cloned()?;
                let mut typed = Vec::with_capacity(arguments.len());
                for (argument, (field, _)) in arguments.iter().zip(declared.fields.iter()) {
                    let ty = self.static_type_under(argument, locals, depth + 1)?;
                    if ty == ValueType::Unit || ty == ValueType::Never {
                        return None;
                    }
                    typed.push((field.clone(), ty));
                }
                let index = match self.records.iter().position(|record| {
                    record.usable && record.name == *name && record.fields == typed
                }) {
                    Some(index) => index,
                    None => {
                        self.records.push(RecordInfo {
                            name: name.clone(),
                            fields: typed,
                            lambda_fields: Vec::new(),
                            usable: true,
                        });
                        self.records.len() - 1
                    }
                };
                Some(ValueType::Record(index as u32))
            }
            // Collection literals over locals: the whole-program inference
            // cannot see these bindings, so the element type is inferred here.
            // `unit(x) = [x]` in a Monad instance is exactly this shape.
            Expr::ListLiteral { elements, .. } => match elements.first() {
                None => Some(ValueType::EmptyList),
                Some(first) => list_elem_of(self.static_type_under(first, locals, depth + 1)?)
                    .map(ValueType::List),
            },
            Expr::SetLiteral { elements, .. } => match elements.first() {
                None => Some(ValueType::EmptySet),
                Some(first) => list_elem_of(self.static_type_under(first, locals, depth + 1)?)
                    .map(ValueType::Set),
            },
            Expr::MapLiteral { entries, .. } => match entries.first() {
                None => Some(ValueType::EmptyMap),
                Some((key, value)) => {
                    let key = list_elem_of(self.static_type_under(key, locals, depth + 1)?)?;
                    let value = list_elem_of(self.static_type_under(value, locals, depth + 1)?)?;
                    Some(ValueType::Map(key, value))
                }
            },
            Expr::Block { expressions, .. } => {
                let mark = locals.len();
                let (last, init) = expressions.split_last()?;
                for expression in init {
                    if let Expr::VarDecl { name, value, .. } = expression
                        && let Some(ty) = self.static_type_under(value, locals, depth + 1)
                    {
                        locals.push((name.clone(), ty));
                    }
                }
                let ty = self.static_type_under(last, locals, depth + 1);
                locals.truncate(mark);
                ty
            }
            // A match answers with its arms merged, with each arm's bindings
            // taken from the scrutinee's shape. This is what types the option
            // helpers, whose bodies are nothing but a match.
            Expr::Match {
                scrutinee, arms, ..
            } => {
                let ValueType::Enum(shape) =
                    self.static_type_under(scrutinee, locals, depth + 1)?
                else {
                    return None;
                };
                let mut result: Option<ValueType> = None;
                for arm in arms {
                    if arm.guard.is_some() {
                        return None;
                    }
                    let mark = locals.len();
                    // Patterns nest, so the bindings are collected the way the
                    // emitter collects them; an arm the shape says cannot be
                    // taken contributes nothing, exactly as there.
                    if !self.bind_pattern_types(ValueType::Enum(shape), &arm.pattern, locals) {
                        locals.truncate(mark);
                        continue;
                    }
                    let arm_ty = self.static_type_under(&arm.body, locals, depth + 1);
                    locals.truncate(mark);
                    // An arm whose type is unknown does not veto the arms that
                    // are known, the same way an `if`'s unknown branch does
                    // not. `case None => None` says nothing about the payload
                    // -- the empty case carries none -- so vetoing on it left
                    // every `Option`-returning helper untypeable.
                    let Some(arm_ty) = arm_ty else {
                        continue;
                    };
                    result = Some(match result {
                        None => arm_ty,
                        // Two arms this backend cannot reconcile is a real
                        // disagreement, not a missing answer, so the `?`
                        // abandons the whole match rather than skipping one.
                        Some(previous) => self.merge_types(previous, arm_ty)?,
                    });
                }
                result
            }
            Expr::If {
                then_branch,
                else_branch,
                ..
            } => {
                let then_ty = self.static_type_under(then_branch, locals, depth + 1);
                let else_ty = else_branch
                    .as_ref()
                    .and_then(|branch| self.static_type_under(branch, locals, depth + 1));
                match (then_ty, else_ty) {
                    // Merged, so `if (done) [] else cons(x)(rest)` is a list
                    // of x rather than the empty list the first branch shows.
                    (Some(then_ty), Some(else_ty)) => self.merge_types(then_ty, else_ty),
                    // A branch whose type is unknown -- the recursive one --
                    // does not veto the branch that is known.
                    (known, None) | (None, known) => known,
                }
            }
            Expr::Unary { op, expr, .. } => match op {
                UnaryOp::Not => Some(ValueType::Bool),
                _ => self.static_type_under(expr, locals, depth + 1),
            },
            Expr::Binary { lhs, op, rhs, .. } => match op {
                BinaryOp::Equal
                | BinaryOp::NotEqual
                | BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
                | BinaryOp::LogicalAnd
                | BinaryOp::LogicalOr => Some(ValueType::Bool),
                // Arithmetic keeps the operand type; appending to a string
                // yields a string whatever the right side was.
                _ => {
                    let lhs_ty = self.static_type_under(lhs, locals, depth + 1);
                    match lhs_ty {
                        Some(ValueType::Str) => Some(ValueType::Str),
                        Some(ty) => Some(ty),
                        None => self.static_type_under(rhs, locals, depth + 1),
                    }
                }
            },
            // A structural record literal: its fields' types, interned the
            // way compiling it would, so a def that returns
            // `[record { key: k; items: [x] }]` has a result type.
            Expr::RecordLiteral { fields, .. } => {
                let mut typed = Vec::with_capacity(fields.len());
                for (field_name, value) in fields {
                    let ty = self.static_type_under(value, locals, depth + 1)?;
                    if matches!(ty, ValueType::Unit | ValueType::Never) {
                        return None;
                    }
                    typed.push((field_name.clone(), ty));
                }
                Some(ValueType::Record(self.intern_structural_record(typed)))
            }
            Expr::FieldAccess { target, field, .. } => {
                let ValueType::Record(index) = self.static_type_under(target, locals, depth + 1)?
                else {
                    return None;
                };
                let info = self.records.get(index as usize)?;
                info.fields
                    .iter()
                    .find(|(name, _)| name == field)
                    .map(|(_, ty)| *ty)
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                // Curried `foldLeft(list)(init)(f)` has the accumulator's type,
                // which is the initial value's -- this is what types the
                // prelude's fold-based helpers.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: with_initial,
                        arguments: initial_args,
                        ..
                    } = callee.as_ref()
                    && initial_args.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = with_initial.as_ref()
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "foldLeft")
                {
                    let initial_ty = self.static_type_under(&initial_args[0], locals, depth + 1)?;
                    // ...but the body can widen it, exactly as the emitter's
                    // own fold does: starting from `[]` and appending lists
                    // ends up a list. Take the same fixpoint here so a
                    // fold-based function's return type is the settled one.
                    if let Some((params, body)) = self.lambda_argument(&arguments[0])
                        && params.len() == 2
                        && list_args.len() == 1
                        && let Some(ValueType::List(elem)) =
                            self.static_type_under(&list_args[0], locals, depth + 1)
                    {
                        let elem_ty = elem_value_type(elem);
                        let mut acc_ty = initial_ty;
                        for _ in 0..3 {
                            locals.push((params[0].clone(), acc_ty));
                            locals.push((params[1].clone(), elem_ty));
                            let folded = self.static_type_under(&body, locals, depth + 1);
                            locals.pop();
                            locals.pop();
                            let Some(merged) = folded.and_then(|f| self.merge_types(acc_ty, f))
                            else {
                                break;
                            };
                            if merged == acc_ty {
                                break;
                            }
                            acc_ty = merged;
                        }
                        return Some(acc_ty);
                    }
                    return Some(initial_ty);
                }
                // Curried `cons(head)(tail)` builds a list of the head's type.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: head_args,
                        ..
                    } = callee.as_ref()
                    && head_args.len() == 1
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "cons")
                {
                    let head_ty = self.static_type_under(&head_args[0], locals, depth + 1)?;
                    return list_elem_of(head_ty).map(ValueType::List);
                }
                // Curried `map(list)(f)`, the spelling `xs.map(f)` also
                // becomes: a list of whatever the lambda produces.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = callee.as_ref()
                    && list_args.len() == 1
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "map")
                {
                    return self.mapped_list_type(&list_args[0], &arguments[0], locals, depth);
                }
                // A curried call `f(a)(b)(c)`: the emitter compiles it as one
                // call to a flattened function, so predict that -- which is
                // what types such a function's *recursion*, and so what its
                // result widens to.
                if let Expr::Call { .. } = callee.as_ref() {
                    let mut spine: Vec<&[Expr]> = vec![arguments];
                    let mut head = callee.as_ref();
                    while let Expr::Call {
                        callee, arguments, ..
                    } = head
                    {
                        spine.push(arguments);
                        head = callee;
                    }
                    spine.reverse();
                    if let Expr::Identifier { name, .. } = head {
                        let flattened: Vec<Expr> = spine
                            .iter()
                            .flat_map(|group| group.iter().cloned())
                            .collect();
                        let curried = format!("{name}#curried{}", flattened.len());
                        if let Some(generic) = self.generic_functions.iter().rposition(|generic| {
                            generic.name == curried && generic.params.len() == flattened.len()
                        }) {
                            let (params, body) = {
                                let generic = &self.generic_functions[generic];
                                (generic.params.clone(), generic.body.clone())
                            };
                            let mark = locals.len();
                            self.lambda_bindings.push(HashMap::new());
                            for (param, argument) in params.iter().zip(flattened.iter()) {
                                // A function argument is bound as one; anything
                                // else contributes its type.
                                if let Some((lambda_params, lambda_body)) =
                                    self.lambda_argument(argument)
                                {
                                    let lambda = self.intern_lambda(lambda_params, lambda_body);
                                    self.lambda_bindings
                                        .last_mut()
                                        .expect("emitter lambda scope")
                                        .insert(param.clone(), lambda);
                                    continue;
                                }
                                if let Some(ty) =
                                    self.static_type_under(argument, locals, depth + 1)
                                {
                                    locals.push((param.clone(), ty));
                                }
                            }
                            let predicted = self.static_type_under(&body, locals, depth + 1);
                            self.lambda_bindings.pop();
                            locals.truncate(mark);
                            return predicted;
                        }
                    }
                }
                // Method-style `target.m(args)`: the emitter dispatches it as
                // `m(target, args)`, so predict that call instead. This is what
                // types an instance method whose body is `xs.map(f)`.
                if let Expr::FieldAccess {
                    target,
                    field,
                    span: access,
                } = callee.as_ref()
                {
                    let mut all = Vec::with_capacity(arguments.len() + 1);
                    all.push((**target).clone());
                    all.extend(arguments.iter().cloned());
                    let dispatched = Expr::Call {
                        callee: Box::new(Expr::Identifier {
                            name: field.clone(),
                            span: *access,
                        }),
                        arguments: all,
                        span: *access,
                    };
                    return self.static_type_under(&dispatched, locals, depth + 1);
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                // A name bound to a lambda: its result is the lambda body's,
                // with the lambda's parameters bound to these arguments. This
                // is what types a higher-order def like
                // `def applyTwice(f, x) = f(f(x))`.
                if let Some(lambda) = self.lookup_lambda(name) {
                    let (lambda_params, lambda_body) = self.lambdas[lambda].clone();
                    if lambda_params.len() != arguments.len() {
                        return None;
                    }
                    let mut lambda_locals = Vec::with_capacity(lambda_params.len());
                    for (param, argument) in lambda_params.iter().zip(arguments.iter()) {
                        let ty = self.static_type_under(argument, locals, depth + 1)?;
                        lambda_locals.push((param.clone(), ty));
                    }
                    return self.static_type_under(&lambda_body, &mut lambda_locals, depth + 1);
                }
                // A builtin's result, for the handful whose type the inference
                // path actually meets. Anything else falls through to the
                // function table.
                let first_type = arguments
                    .first()
                    .and_then(|argument| self.static_type_under(argument, locals, depth + 1));
                // The prelude's short spellings resolve the same way here as
                // they do when the call is emitted; predicting a type for
                // `Environment#get` and not for `getEnv` would refuse a body
                // the emitter can compile.
                let name = Self::canonical_builtin_name(name);
                match name {
                    // head/tail matter more than they look: they are how the
                    // prelude's recursive list functions are written, so
                    // without them a body like `cons(head(xs))(rest)` cannot
                    // be typed and the whole inference collapses to the empty
                    // list its base case shows.
                    "head" => {
                        return arguments
                            .first()
                            .and_then(|argument| {
                                self.static_type_under(argument, locals, depth + 1)
                            })
                            .and_then(|ty| match ty {
                                ValueType::List(elem) | ValueType::Set(elem) => {
                                    Some(elem_value_type(elem))
                                }
                                _ => None,
                            });
                    }
                    "tail" => {
                        return arguments
                            .first()
                            .and_then(|argument| {
                                self.static_type_under(argument, locals, depth + 1)
                            })
                            .filter(|ty| matches!(ty, ValueType::List(_) | ValueType::EmptyList));
                    }
                    "println" | "print" | "assert" => return Some(ValueType::Unit),
                    "double" | "sqrt" | "sin" | "cos" | "tan" | "asin" | "acos" | "atan"
                    | "exp" | "log" | "log10" | "log2" | "pow" | "atan2" | "String#parseDouble" => {
                        return Some(ValueType::Double);
                    }
                    "round" => return Some(ValueType::Int),
                    "abs" => return first_type,
                    // `floor`/`int`/`ceil` are Int-valued here, like the
                    // evaluator's -- keeping this in step with the emitter
                    // matters, since a wrong guess is a rejected build.
                    "size" | "length" | "toInt" | "floor" | "int" | "ceil" | "Map#size"
                    | "Set#size" | "indexOf" | "lastIndexOf" | "Math#gcd" | "Math#powInt"
                    | "Math#sqrtInt" => {
                        return Some(ValueType::Int);
                    }
                    "isEmpty" | "contains" | "isEmptyString" | "matches" | "containsKey"
                    | "containsValue" | "Map#containsKey" | "Map#isEmpty" | "Map#containsValue"
                    | "Set#isEmpty" | "Set#contains" | "startsWith" | "endsWith"
                    | "String#isInt" | "__isInt64" | "String#isDouble" => {
                        return Some(ValueType::Bool);
                    }
                    "String#parseInt" | "__parseInt64" | "__float64ToInt64" => {
                        return Some(ValueType::Int);
                    }
                    "__float32ToString" => return Some(ValueType::Str),
                    // The set builders, so `std.set`'s extension methods can
                    // be typed: two of them answer with a set, and reading one
                    // as a list keeps the element type.
                    "Set#empty" => return Some(ValueType::EmptySet),
                    // The combinators answer a collection of the receiver's
                    // own type; `union` takes the other side's when the
                    // receiver is the empty set.
                    "Set#union" | "union" => {
                        return match first_type {
                            Some(ValueType::EmptySet) => arguments
                                .get(1)
                                .and_then(|argument| {
                                    self.static_type_under(argument, locals, depth + 1)
                                })
                                .or(Some(ValueType::EmptySet)),
                            other => other,
                        };
                    }
                    "Set#intersect" | "intersect" | "Set#subtract" | "subtract" | "Set#remove"
                    | "remove" => return first_type,
                    "Set#toList" => {
                        return match first_type {
                            Some(ValueType::Set(elem)) => Some(ValueType::List(elem)),
                            Some(ValueType::EmptySet) => Some(ValueType::EmptyList),
                            other @ (Some(ValueType::List(_)) | Some(ValueType::EmptyList)) => {
                                other
                            }
                            _ => None,
                        };
                    }
                    "Set#add" | "Set#fromList" => {
                        return match first_type {
                            Some(ValueType::Set(elem)) | Some(ValueType::List(elem)) => {
                                Some(ValueType::Set(elem))
                            }
                            // Adding to the empty set is what fixes its
                            // element type, and it is how every fold that
                            // builds a set starts -- `std.set`'s `setFilter`
                            // folds from `Set#empty()`. The element being
                            // added is the only thing that says what the set
                            // holds, so read it from there.
                            Some(ValueType::EmptySet) if name == "Set#add" => arguments
                                .get(1)
                                .and_then(|argument| {
                                    self.static_type_under(argument, locals, depth + 1)
                                })
                                .and_then(list_elem_of)
                                .map(ValueType::Set),
                            Some(ValueType::EmptySet) | Some(ValueType::EmptyList)
                                if name == "Set#fromList" =>
                            {
                                Some(ValueType::EmptySet)
                            }
                            _ => None,
                        };
                    }
                    // Splitting a string is how `std.string`'s `lines` and
                    // `words` start, so the inference has to get through it to
                    // type them at all.
                    "split" => return Some(ValueType::List(ListElem::Str)),
                    // `map(list, f)`, the spelling the evaluator's own builtin
                    // takes.
                    "map" if arguments.len() == 2 => {
                        return self.mapped_list_type(&arguments[0], &arguments[1], locals, depth);
                    }
                    // Looking a key up answers with the value or nothing, so
                    // the inference needs the map's own value type -- which is
                    // what types `std.map`'s `getOrElse`, whose body merges a
                    // lookup with its fallback.
                    "get" | "Map#get" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(ValueType::Nullable(value)),
                            _ => None,
                        };
                    }
                    // A map's keys and values are lists of its two halves,
                    // which is what types every fold that walks a map --
                    // `std.map`'s `toPairs` among them.
                    "Map#keys" | "keys" => {
                        return match first_type {
                            Some(ValueType::Map(key, _)) => Some(ValueType::List(key)),
                            _ => None,
                        };
                    }
                    "Map#values" | "values" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(ValueType::List(value)),
                            _ => None,
                        };
                    }
                    "getOrElse" | "Map#getOrElse" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(elem_value_type(value)),
                            // On a map with nothing in it the answer is the
                            // fallback, which is what the emitter does -- and
                            // typing it is what lets a `mutable` map that is
                            // grown in a loop settle on a type at all.
                            Some(ValueType::EmptyMap) if arguments.len() == 3 => {
                                self.static_type_under(&arguments[2], locals, depth + 1)
                            }
                            _ => None,
                        };
                    }
                    // `Map#put(m, k, v)`: a map of what the key and value are.
                    // Without this a map grown in a loop stays typed as the
                    // empty map it started as, and every lookup inside the loop
                    // compiles to its fallback.
                    "Map#put" | "put" if arguments.len() == 3 => {
                        let key = list_elem_of(self.static_type_under(
                            &arguments[1],
                            locals,
                            depth + 1,
                        )?)?;
                        // The value may be a lookup, which answers a value or
                        // nothing: `Map#put(acc, k, Map#get(m, k))` is how
                        // `filterKeys` and `merge` rebuild a map.
                        let value = map_value_elem(self.static_type_under(
                            &arguments[2],
                            locals,
                            depth + 1,
                        )?)?;
                        return Some(ValueType::Map(key, value));
                    }
                    // Dropping an entry keeps the map's type; an empty map
                    // stays empty.
                    "Map#remove" if arguments.len() == 2 => {
                        return match first_type {
                            Some(ty @ (ValueType::Map(..) | ValueType::EmptyMap)) => Some(ty),
                            _ => None,
                        };
                    }
                    "Map#empty" => return Some(ValueType::EmptyMap),
                    // The enum lowering's allocators. A constructor call like
                    // `Some(x)` becomes one of these, so without them a
                    // function that just wraps a constructor cannot be typed.
                    // The enum lowering's payload reads, typed the way
                    // `builtin_call` types them, so a def whose result is a
                    // payload field (`case P(0, y) => y`) has a result type.
                    "__gc_read" if arguments.len() == 2 => return Some(ValueType::Int),
                    "__gc_read_double" if arguments.len() == 2 => {
                        return Some(ValueType::Double);
                    }
                    "__gc_read_string" if arguments.len() == 2 => return Some(ValueType::Str),
                    "__gc_read_ptr" if arguments.len() == 2 => return Some(ValueType::Ptr),
                    "__gc_record" | "__gc_alloc" | "__gc_string" => {
                        return Some(ValueType::Ptr);
                    }
                    "__runtime_double" => return Some(ValueType::Double),
                    "__match_fail" => return Some(ValueType::Never),
                    "toString" | "substring" | "trim" | "toUpperCase" | "toLowerCase"
                    | "reverse" | "join" | "replaceAll" | "replace" | "repeat" | "at"
                    | "capitalize" | "stripPrefix" | "stripSuffix" | "trimLeft" | "trimRight" => {
                        return Some(ValueType::Str);
                    }
                    _ => {}
                }
                // A generic enum's constructor: the payload types the call
                // site gives are the shape the value carries.
                if let Some((enum_index, tag, arity)) = self.enum_variant(name)
                    && arity == arguments.len()
                {
                    let mut payload = Vec::with_capacity(arity);
                    for argument in arguments {
                        payload.push(self.static_type_under(argument, locals, depth + 1)?);
                    }
                    if !self.enum_is_generic[enum_index]
                        && let Some(shape) = self.canonical_enum_shape(enum_index, expr.span())
                    {
                        return Some(ValueType::Enum(shape));
                    }
                    if let Some(shape) =
                        self.canonical_applied_enum_shape(enum_index, tag, &payload, expr.span())
                    {
                        return Some(ValueType::Enum(shape));
                    }
                    let shape = self.intern_enum_shape(enum_index, tag, payload);
                    return Some(ValueType::Enum(shape));
                }
                // A generic def's result is its body's, inferred with the
                // parameters bound to these argument types -- the same thing
                // the specialisation itself will do.
                if let Some(generic) = self.generic_functions.iter().rposition(|generic| {
                    generic.name == *name && generic.params.len() == arguments.len()
                }) {
                    let specialised = self.generic_functions[generic].clone();
                    if let Some(declared) = specialised.declared_return {
                        return Some(declared);
                    }
                    // A specialisation already registered for these arguments
                    // answers with its own return type. This is what types a
                    // *recursive* call: the specialisation goes into the table
                    // before its body is compiled, so a call inside that body
                    // gets the real answer here instead of descending into the
                    // body again and running into the depth limit -- and the
                    // depth limit would answer with the base case alone, which
                    // for a function returning `null` or a value is exactly the
                    // half that leaves the other half unboxed.
                    let values: Vec<ValueType> = arguments
                        .iter()
                        .filter_map(|argument| self.static_type_under(argument, locals, depth + 1))
                        .collect();
                    let mut registered = self
                        .specializations
                        .iter()
                        .filter(|((which, _), _)| *which == generic)
                        .map(|(_, index)| &self.functions[*index].1)
                        .filter(|info| {
                            info.params
                                .iter()
                                .map(|(_, ty)| *ty)
                                .eq(values.iter().copied())
                        })
                        .map(|info| info.ret);
                    if let Some(first) = registered.next()
                        && registered.all(|ret| ret == first)
                    {
                        return Some(first);
                    }
                    let generic = specialised;
                    let params = &generic.params;
                    let body = &generic.body;
                    let mut callee_locals = Vec::with_capacity(params.len());
                    // A function argument is not a value, so it cannot be
                    // typed as one: it is bound as a lambda for the callee,
                    // the way compiling the specialisation binds it. Without
                    // this a def that hands a lambda on -- `words()` calling
                    // `std.list.filter` -- could not be typed at all.
                    let mut callee_lambdas: Vec<(String, usize)> = Vec::new();
                    for (param, argument) in params.iter().zip(arguments.iter()) {
                        if let Expr::Lambda {
                            params: lambda_params,
                            body: lambda_body,
                            ..
                        } = argument
                        {
                            let index = self
                                .intern_lambda(lambda_params.clone(), lambda_body.as_ref().clone());
                            callee_lambdas.push((param.clone(), index));
                            continue;
                        }
                        if let Expr::Identifier { name, .. } = argument
                            && let Some(index) = self.lookup_lambda(name)
                        {
                            callee_lambdas.push((param.clone(), index));
                            continue;
                        }
                        let ty = self.static_type_under(argument, locals, depth + 1)?;
                        callee_locals.push((param.clone(), ty));
                    }
                    if callee_lambdas.is_empty() {
                        return self.static_type_under(body, &mut callee_locals, depth + 1);
                    }
                    self.push_binding_scopes();
                    for (param, lambda) in &callee_lambdas {
                        self.lambda_bindings
                            .last_mut()
                            .expect("emitter lambda scope")
                            .insert(param.clone(), *lambda);
                    }
                    let predicted = self.static_type_under(body, &mut callee_locals, depth + 1);
                    self.pop_binding_scopes();
                    return predicted;
                }
                self.static_type_of(expr)
            }
            _ => self.static_type_of(expr),
        }
    }

    /// Compile a call to a def whose signature was not concrete, by
    /// specialising it for the argument types at this site.
    fn emit_generic_function_call(
        &mut self,
        generic: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let GenericFunction {
            name,
            params,
            body,
            mut declared_return,
            param_annotations,
            return_annotation,
        } = self.generic_functions[generic].clone();
        if params.len() != arguments.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "{name} expects {} argument(s) but got {}",
                    params.len(),
                    arguments.len()
                ),
            ));
        }
        if arguments.len() > ARG_REGS.len() {
            return Err(unsupported(span, "calls with more than 8 arguments"));
        }
        // Arguments first: their types are what selects the specialisation,
        // and a heap-reference one is rooted while the rest are evaluated.
        let mut argument_types = Vec::with_capacity(arguments.len());
        let mut rooted = Vec::with_capacity(arguments.len());
        let mut value_params: Vec<(String, ValueType)> = Vec::new();
        let mut lambda_params: Vec<(String, usize)> = Vec::new();
        let mut dict_params: Vec<(String, Vec<(String, usize)>)> = Vec::new();
        let mut value_annotations: Vec<Option<String>> = Vec::new();
        for (position, (param, argument)) in params.iter().zip(arguments.iter()).enumerate() {
            // A lambda argument is not a value: it is interned and the
            // parameter name is bound to it inside the specialisation, so a
            // higher-order def is specialised per lambda as well as per type.
            if let Expr::Lambda {
                params: lambda_args,
                body: lambda_body,
                ..
            } = argument
            {
                let index = self.intern_lambda(lambda_args.clone(), lambda_body.as_ref().clone());
                lambda_params.push((param.clone(), index));
                continue;
            }
            // A name that is itself bound to a lambda passes the binding
            // along rather than a value -- which is how the prelude's
            // recursive higher-order functions thread their function
            // argument (`filter(tail(xs), p)`).
            if let Expr::Identifier { name, .. } = argument
                && let Some(index) = self.lookup_lambda(name)
            {
                lambda_params.push((param.clone(), index));
                continue;
            }
            // A top-level def passed by name, `apply(g, 5)`: it is wrapped in
            // a lambda that forwards its arguments, and that lambda is what
            // the specialisation binds.
            if let Expr::Identifier { name, .. } = argument
                && self.lookup(name).is_none()
                && let Some((lambda_args, lambda_body)) = self.lambda_argument(argument)
            {
                let index = self.intern_lambda(lambda_args, lambda_body);
                lambda_params.push((param.clone(), index));
                continue;
            }
            // Likewise a dictionary of lambdas: `showValue(Show_Int_dict, 42)`
            // hands over the record's field-to-lambda mapping, not a value.
            if let Some(dict) = self.dict_value_of(argument) {
                dict_params.push((param.clone(), dict));
                continue;
            }
            let ty = self.expression(argument)?;
            if ty == ValueType::Unit {
                return Err(unsupported(argument.span(), "a unit-typed argument"));
            }
            if is_heap_pointer(ty) {
                self.push_rooted(Reg::X0);
                rooted.push(true);
            } else {
                self.asm.push(Reg::X0);
                rooted.push(false);
            }
            argument_types.push(ty);
            value_params.push((param.clone(), ty));
            value_annotations.push(param_annotations.get(position).cloned().flatten());
        }
        // A lambda argument is compiled inside the callee's frame, so what it
        // closed over here travels as hidden trailing arguments; the callee
        // binds them to its own slots (`capture_slots`).
        let mut capture_params: Vec<(usize, String, ValueType)> = Vec::new();
        for (_, index) in &lambda_params {
            let frame = self.lambda_envs[*index].frame;
            for (name, _) in self.lambda_captures_used(*index) {
                let Some((slot, ty)) = self.captured_slot(*index, &name, frame) else {
                    return Err(unsupported(
                        span,
                        &format!("a lambda argument reading `{name}` from another frame"),
                    ));
                };
                if capture_params
                    .iter()
                    .any(|(known, captured, _)| known == index && *captured == name)
                {
                    continue;
                }
                if argument_types.len() + capture_params.len() >= ARG_REGS.len() {
                    return Err(unsupported(
                        span,
                        "calls with more than 8 arguments, counting a lambda's captured values",
                    ));
                }
                self.load_slot(Reg::X0, slot);
                if is_heap_pointer(ty) {
                    self.push_rooted(Reg::X0);
                    rooted.push(true);
                } else {
                    self.asm.push(Reg::X0);
                    rooted.push(false);
                }
                capture_params.push((*index, name, ty));
            }
        }
        // Solve the definition's type variables from *all* the arguments, and
        // give an enum-typed parameter whose own argument left them open the
        // shape those solutions imply. `put(KMNil, "a", 1)` says nothing
        // through its first argument -- the empty case carries no payloads --
        // while `key: 'k` and `value: 'v` say everything, and without this the
        // body destructures the other variant against payloads it does not
        // know.
        let mut bindings: Vec<(String, String)> = Vec::new();
        for ((_, ty), annotation) in value_params.iter().zip(value_annotations.iter()) {
            let Some(annotation) = annotation else {
                continue;
            };
            let text = annotation.trim();
            if text.starts_with('\'') {
                let Some(name) = type_annotation_name(*ty) else {
                    continue;
                };
                if !bindings.iter().any(|(known, _)| known == text) {
                    bindings.push((text.to_string(), name));
                }
                continue;
            }
            // A variable *inside* a larger annotation: `xs: List<'a>` against
            // a `List<Int>` argument says `'a` is `Int`. Only the one-level
            // application is read, which is what the stdlib's own signatures
            // are written in, and it is what lets a return type mentioning
            // the same variable be resolved below.
            if let Some((head, args)) = split_type_arguments(text)
                && args.len() == 1
                && args[0].trim().starts_with('\'')
            {
                let solved = match (head, *ty) {
                    ("List", ValueType::List(elem)) | ("Set", ValueType::Set(elem)) => {
                        type_annotation_name(elem_value_type(elem))
                    }
                    _ => None,
                };
                let variable = args[0].trim().to_string();
                if let Some(name) = solved
                    && !bindings.iter().any(|(known, _)| *known == variable)
                {
                    bindings.push((variable, name));
                }
            }
        }
        if !bindings.is_empty() {
            let variables: Vec<String> = bindings.iter().map(|(name, _)| name.clone()).collect();
            let solutions: Vec<String> = bindings.iter().map(|(_, name)| name.clone()).collect();
            for position in 0..value_params.len() {
                let ValueType::Enum(shape) = value_params[position].1 else {
                    continue;
                };
                let open = self.enum_shapes[shape as usize]
                    .1
                    .iter()
                    .any(|payload| payload.contains(&ValueType::Never));
                if !open {
                    continue;
                }
                let Some(annotation) = value_annotations[position].clone() else {
                    continue;
                };
                let applied = substitute_type_params(&annotation, &variables, &solutions);
                if applied == annotation {
                    continue;
                }
                if let Ok(resolved @ ValueType::Enum(_)) = self.annotation_type(&applied, span) {
                    value_params[position].1 = resolved;
                    argument_types[position] = resolved;
                }
            }
            // The *return* annotation gets the same substitution. A return
            // that mentions a type variable inside a larger type --
            // `List<{ item: 'a; index: Int }>`, which is what
            // `std.list`'s `zipWithIndex` answers -- cannot be resolved as
            // written, and the body then disagreed with a return type the
            // backend had given up on.
            if declared_return.is_none()
                && let Some(annotation) = return_annotation.as_ref()
            {
                let applied = substitute_type_params(annotation, &variables, &solutions);
                if applied != *annotation
                    && let Ok(resolved) = self.annotation_type(&applied, span)
                {
                    declared_return = Some(resolved);
                }
            }
        }
        // The lambda identities are part of what makes a specialisation
        // distinct, so they join the argument types in the key.
        let mut key_types = argument_types.clone();
        for (_, index) in &lambda_params {
            key_types.push(ValueType::Record(*index as u32));
        }
        for (_, fields) in &dict_params {
            for (_, index) in fields {
                key_types.push(ValueType::Set(ListElem::Nested {
                    depth: 1,
                    base: ScalarElem::Int,
                }));
                key_types.push(ValueType::Record(*index as u32));
            }
        }
        let key = (generic, key_types);
        let fresh = !self.specializations.contains_key(&key);
        let index = match self.specializations.get(&key) {
            Some(&index) => index,
            None => {
                let signature = value_params.clone();
                // A declared return type is the answer when there is one --
                // only the *parameters* were generic in that case.
                //
                // Failing that, a return annotation this backend cannot model
                // on its own is still decided when it is *the same
                // annotation* as one of the parameters: the result is that
                // argument's type. `def id(x: 'a): 'a` and
                // `def pairWithNext<'m>(xs: 'm<Int>): 'm<Int>` both say so
                // without naming a type this backend knows.
                let matched_return = return_annotation.as_ref().and_then(|wanted| {
                    param_annotations
                        .iter()
                        .zip(arguments.iter())
                        .position(|(annotation, _)| annotation.as_deref() == Some(wanted.as_str()))
                        .and_then(|position| argument_types.get(position).copied())
                });
                let mut locals = signature.clone();
                // The lambda parameters must be visible while the body's type
                // is worked out, or a higher-order def's result could not be
                // typed at all.
                // Both kinds of compile-time parameter have to be visible
                // while the body's type is worked out, and both scopes are
                // pushed so the pops below stay symmetric -- an unmatched pop
                // here silently discarded the *enclosing* scope, which is how
                // a second dictionary at top level stopped being found.
                self.lambda_bindings
                    .push(lambda_params.iter().cloned().collect());
                self.dict_bindings
                    .push(dict_params.iter().cloned().collect());
                self.alias_bindings.push(HashMap::new());
                let inferred = declared_return
                    .or(matched_return)
                    .or_else(|| self.static_type_under(&body, &mut locals, 0));
                self.lambda_bindings.pop();
                self.dict_bindings.pop();
                self.alias_bindings.pop();
                // No answer yet is not the same as no answer: a body that calls
                // *another* function which calls back into this one cannot be
                // typed until this specialisation exists to be found. So it is
                // registered with a provisional `Never` -- which merges with
                // anything, so a recursive call contributes nothing rather than
                // poisoning the merge -- and the fixpoint below settles it. If
                // it is still `Never` afterwards, the call really cannot be
                // typed and that is reported there.
                let ret = inferred.unwrap_or(ValueType::Never);
                let label = self.asm.new_label();
                // Registered *before* its body is emitted, so a recursive
                // call inside the body finds this specialisation instead of
                // specialising again forever.
                self.functions.push((
                    format!("{name}#{}", self.specializations.len()),
                    FunctionInfo {
                        label,
                        params: signature,
                        lambda_params: lambda_params.clone(),
                        dict_params: dict_params.clone(),
                        capture_params: capture_params.clone(),
                        ret,
                        body,
                    },
                ));
                let index = self.functions.len() - 1;
                self.specializations.insert(key, index);
                index
            }
        };
        if fresh {
            // The first guess at the return type came from a body in which the
            // recursive call had nothing to resolve to yet, so it is the base
            // case's answer alone: `myFoldLeft` starting from `[]` looked like
            // it returned the empty list. Now that the specialisation is
            // registered the recursion resolves, so take the fixpoint and
            // correct the registration -- before the body is compiled, since
            // the body is checked against it.
            for _ in 0..8 {
                let (params, body, current) = {
                    let info = &self.functions[index].1;
                    (info.params.clone(), info.body.clone(), info.ret)
                };
                let mut locals: Vec<(String, ValueType)> = params
                    .iter()
                    .map(|(name, ty)| (name.clone(), *ty))
                    .collect();
                self.push_binding_scopes();
                for (param, lambda) in &lambda_params {
                    self.lambda_bindings
                        .last_mut()
                        .expect("emitter lambda scope")
                        .insert(param.clone(), *lambda);
                }
                for (param, fields) in &dict_params {
                    self.dict_bindings
                        .last_mut()
                        .expect("emitter dict scope")
                        .insert(param.clone(), fields.clone());
                }
                let predicted = self.static_type_under(&body, &mut locals, 0);
                self.pop_binding_scopes();
                let Some(predicted) = predicted else {
                    break;
                };
                let Some(merged) = self.merge_types(current, predicted) else {
                    break;
                };
                if merged == current {
                    break;
                }
                self.functions[index].1.ret = merged;
            }
        }
        let (label, ret) = {
            let info = &self.functions[index].1;
            (info.label, info.ret)
        };
        if ret == ValueType::Never {
            return Err(unsupported(
                span,
                &format!("a call to `{name}`, whose result type cannot be determined"),
            ));
        }
        let passed = argument_types.len() + capture_params.len();
        for (position, register) in ARG_REGS.iter().take(passed).enumerate().rev() {
            if rooted[position] {
                self.pop_rooted(*register);
            } else {
                self.asm.pop(*register);
            }
        }
        self.asm.branch(label, BranchKind::Link);
        self.pending.push(index);
        Ok(ret)
    }

    /// `foldLeft(list)(initial)(f)`: thread an accumulator through the list,
    /// `acc = f(acc, element)` per element.
    ///
    /// Like the map above, the lambda's body is compiled once inside the loop,
    /// so the fold runs at run time over a list of any length. The
    /// accumulator's type has to be stable across iterations -- it is the
    /// initial value's type, and a body that produced something else would be
    /// a different function on the second iteration -- so that is checked
    /// rather than assumed.
    fn emit_list_fold_left(
        &mut self,
        list: &Expr,
        initial: &Expr,
        acc_param: &str,
        elem_param: &str,
        body: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let initial_ty = self.expression(initial)?;
        if initial_ty == ValueType::Unit {
            return Err(unsupported(initial.span(), "a unit-typed accumulator"));
        }
        let acc = self.reserve_locals(32);
        let cursor = acc + 8;
        let acc_slot = cursor + 8;
        let elem_slot = acc_slot + 8;
        self.store_slot(Reg::X0, acc);
        if is_heap_pointer(initial_ty) {
            self.emit_root_frame_slot(acc);
        }
        let list_ty = self.expression(list)?;
        let elem = match list_ty {
            ValueType::List(elem) => elem,
            // Folding an empty list is the initial value.
            ValueType::EmptyList => return Ok(initial_ty),
            _ => return Err(unsupported(list.span(), "folding over this value")),
        };
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);

        let elem_ty = elem_value_type(elem);
        // The accumulator's type can be *widened* by the body:
        // `foldLeft(xss)([])((acc, xs) => concat(acc, xs))` starts from the
        // polymorphic empty list and ends up holding a real list, so typing the
        // body against the initial value alone would reject the fold. Settle
        // the type first by inference -- this emits nothing -- and compile the
        // body once against the settled type. Widening only ever turns the
        // empty list/set into a list/set, both of which are heap pointers
        // already, so the accumulator's rooting above is unaffected.
        let mut acc_ty = initial_ty;
        for _ in 0..3 {
            let mut locals = vec![
                (acc_param.to_string(), acc_ty),
                (elem_param.to_string(), elem_ty),
            ];
            let Some(folded) = self.static_type_under(body, &mut locals, 0) else {
                break;
            };
            let Some(merged) = self.merge_types(acc_ty, folded) else {
                break;
            };
            if merged == acc_ty {
                break;
            }
            acc_ty = merged;
        }
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_gc_load_ptr(Reg::X0, 0);
        if is_boxed_scalar(elem_ty) {
            self.emit_unbox_scalar();
        }
        self.store_slot(Reg::X0, elem_slot);
        self.load_slot(Reg::X0, acc);
        self.store_slot(Reg::X0, acc_slot);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        {
            let scope = self.scopes.last_mut().expect("emitter scope");
            scope.insert(acc_param.to_string(), (acc_slot, acc_ty));
            scope.insert(elem_param.to_string(), (elem_slot, elem_ty));
        }
        if is_heap_pointer(acc_ty) {
            self.emit_root_frame_slot(acc_slot);
        }
        if is_heap_pointer(elem_ty) {
            self.emit_root_frame_slot(elem_slot);
        }
        let folded = self.expression(body)?;
        let folded = self.unbox_nullable_for(folded, acc_ty);
        if !assignable(folded, acc_ty) {
            return Err(unsupported(
                body.span(),
                "a fold whose accumulator changes type",
            ));
        }
        self.store_slot(Reg::X0, acc);
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        let _ = span;
        Ok(acc_ty)
    }

    /// Open a scope for all four kinds of compile-time binding at once.
    ///
    /// These stacks have to move in lockstep: an unmatched pop discards the
    /// *enclosing* scope, and the symptom is a binding that silently stops
    /// existing (or a panic on an empty stack). Two bugs of exactly that shape
    /// happened while these were pushed one by one, so opening and closing
    /// them is a single operation now.
    fn push_binding_scopes(&mut self) {
        self.cell_scope_bases.push(self.cell_slots.len());
        self.scopes.push(HashMap::new());
        self.lambda_bindings.push(HashMap::new());
        self.dict_bindings.push(HashMap::new());
        self.alias_bindings.push(HashMap::new());
        self.literal_strings.push(HashMap::new());
        self.literal_doubles.push(HashMap::new());
    }

    /// Close the scopes `push_binding_scopes` opened.
    fn pop_binding_scopes(&mut self) {
        let base = self
            .cell_scope_bases
            .pop()
            .expect("emitter binding root scope");
        self.emit_pop_cells(self.cell_slots.len() - base);
        self.cell_slots.truncate(base);
        self.scopes.pop();
        self.lambda_bindings.pop();
        self.dict_bindings.pop();
        self.alias_bindings.pop();
        self.literal_strings.pop();
        self.literal_doubles.pop();
    }

    /// The value of a `Double` expression, when it is one this backend can work
    /// out while compiling. Only pure shapes are folded -- literals, arithmetic
    /// on them, and names bound to one by a `val` -- so folding an expression
    /// away can never skip an effect.
    /// The value of a math builtin whose operands are known while compiling,
    /// computed with Rust's `f64` like the evaluator was.
    fn static_math_call(&self, name: &str, arguments: &[Expr]) -> Option<f64> {
        match (name, arguments) {
            ("String#parseDouble", [text]) => self.literal_string(text)?.trim().parse().ok(),
            ("pow", [base, exponent]) => Some(
                self.static_double_of(base)?
                    .powf(self.static_double_of(exponent)?),
            ),
            ("atan2", [y, x]) => Some(self.static_double_of(y)?.atan2(self.static_double_of(x)?)),
            (_, [argument]) => {
                let x = self.static_double_of(argument)?;
                Some(match name {
                    "sin" => x.sin(),
                    "cos" => x.cos(),
                    "tan" => x.tan(),
                    "asin" => x.asin(),
                    "acos" => x.acos(),
                    "atan" => x.atan(),
                    "exp" => x.exp(),
                    "log" => x.ln(),
                    "log10" => x.log10(),
                    "log2" => x.log2(),
                    _ => return None,
                })
            }
            _ => None,
        }
    }

    fn static_double_of(&self, expr: &Expr) -> Option<f64> {
        match expr {
            Expr::Double { value, .. } => Some(*value),
            Expr::Identifier { name, .. } => self
                .literal_doubles
                .iter()
                .rev()
                .find_map(|scope| scope.get(name))
                .copied(),
            Expr::Unary { op, expr, .. } => match op {
                UnaryOp::Minus => Some(-self.static_double_of(expr)?),
                UnaryOp::Plus => self.static_double_of(expr),
                UnaryOp::Narrow(kind) => {
                    crate::numeric_fold::narrow_double(*kind, self.static_double_of(expr)?)
                }
                _ => None,
            },
            Expr::Binary { lhs, op, rhs, .. } => {
                let left = self.static_double_of(lhs)?;
                let right = self.static_double_of(rhs)?;
                match op {
                    BinaryOp::Add => Some(left + right),
                    BinaryOp::Subtract => Some(left - right),
                    BinaryOp::Multiply => Some(left * right),
                    BinaryOp::Divide => Some(left / right),
                    _ => None,
                }
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                if let Some(value) = self.static_math_call(name, arguments) {
                    return Some(value);
                }
                if arguments.len() != 1 {
                    return None;
                }
                match name.as_str() {
                    "sqrt" => Some(self.static_double_of(&arguments[0])?.sqrt()),
                    "abs" => Some(self.static_double_of(&arguments[0])?.abs()),
                    // `double(n)` widens an Int, so its argument is one.
                    "double" => match &arguments[0] {
                        Expr::Int { value, .. } => Some(*value as f64),
                        other => self.static_double_of(other),
                    },
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// A name aliasing another name, innermost scope first.
    fn lookup_alias(&self, name: &str) -> Option<String> {
        self.alias_bindings
            .iter()
            .rev()
            .find_map(|scope| scope.get(name).cloned())
    }

    /// A name bound to a dictionary of lambdas, innermost scope first.
    /// Intern a lambda together with the compile-time environment it was
    /// written under, and answer with its index.
    fn intern_lambda(&mut self, params: Vec<String>, body: Expr) -> usize {
        // Outer scopes first, so an inner binding of the same name wins when
        // the environment is installed in order.
        let env = CapturedEnv {
            lambdas: self
                .lambda_bindings
                .iter()
                .flatten()
                .map(|(name, index)| (name.clone(), *index))
                .collect(),
            dicts: self
                .dict_bindings
                .iter()
                .flatten()
                .map(|(name, fields)| (name.clone(), fields.clone()))
                .collect(),
            // The frame slots in scope, so a lambda that closes over one can
            // read it where it is finally compiled. A lambda has no runtime
            // representation here -- its body is compiled at the call site --
            // so without this a predicate like `(y) => y == x` lost the `x` it
            // was written against, which is the shape of every caller-supplied
            // bound (`std.list`'s `contains` is one).
            //
            // Outer scopes first so an inner binding of the same name wins
            // when the environment is installed in order, matching the two
            // above.
            values: self
                .scopes
                .iter()
                .flatten()
                .map(|(name, (offset, ty))| (name.clone(), *offset, *ty))
                .collect(),
            frame: self.frame_id,
        };
        self.lambdas.push((params, body));
        self.lambda_envs.push(env);
        self.lambdas.len() - 1
    }

    /// A call whose callee's body *is* a lambda: compile each argument into a
    /// slot of this frame and intern the lambda with those slots as its
    /// captured environment, so calling it later reads them. Answers `None`
    /// when the call is not that shape, which is every other call.
    fn returned_lambda_binding(&mut self, value: &Expr) -> Result<Option<usize>, Diagnostic> {
        let Expr::Call {
            callee, arguments, ..
        } = value
        else {
            return Ok(None);
        };
        let Expr::Identifier { name, .. } = callee.as_ref() else {
            return Ok(None);
        };
        // `val outer = (x) => (y) => x + y; val inner = outer(2)`: the
        // producer is itself a lambda, so there is no definition to look up.
        // Its parameters become the captures, exactly as for a def below.
        if let Some(index) = self.lookup_lambda(name) {
            let (lambda_params, lambda_body) = self.lambdas[index].clone();
            if lambda_params.len() != arguments.len() {
                return Ok(None);
            }
            let Expr::Lambda {
                params: inner_params,
                body: inner_body,
                ..
            } = &lambda_body
            else {
                return Ok(None);
            };
            let inner_params = inner_params.clone();
            let inner_body = inner_body.as_ref().clone();
            let mut captured = Vec::with_capacity(arguments.len());
            for (param, argument) in lambda_params.iter().zip(arguments) {
                let ty = self.expression(argument)?;
                let slot = self.store_scoped_value(is_heap_pointer(ty));
                captured.push((param.clone(), slot, ty));
            }
            return Ok(Some(self.intern_lambda_capturing(
                inner_params,
                inner_body,
                captured,
            )));
        }
        // A def whose return type this backend cannot model -- `(Int) => Int`
        // is one -- is kept whole as a generic function and specialised per
        // call, so that is where a lambda-returning def lives.
        let Some(generic) = self
            .generic_functions
            .iter()
            .position(|function| function.name == *name)
        else {
            return Ok(None);
        };
        let function = self.generic_functions[generic].clone();
        if function.params.len() != arguments.len() {
            return Ok(None);
        }
        // The body, past any wrapping block that only produces it.
        let mut body = &function.body;
        while let Expr::Block { expressions, .. } = body {
            if expressions.len() != 1 {
                break;
            }
            body = &expressions[0];
        }
        let Expr::Lambda {
            params: lambda_params,
            body: lambda_body,
            ..
        } = body
        else {
            return Ok(None);
        };
        let lambda_params = lambda_params.clone();
        let lambda_body = lambda_body.as_ref().clone();
        let mut captured = Vec::with_capacity(arguments.len());
        for (param, argument) in function.params.iter().zip(arguments) {
            let ty = self.expression(argument)?;
            let slot = self.store_scoped_value(is_heap_pointer(ty));
            captured.push((param.clone(), slot, ty));
        }
        Ok(Some(self.intern_lambda_capturing(
            lambda_params,
            lambda_body,
            captured,
        )))
    }

    /// Intern a lambda that also closed over frame slots -- what a function
    /// returning a lambda leaves behind once its arguments are materialised
    /// into the caller's frame.
    fn intern_lambda_capturing(
        &mut self,
        params: Vec<String>,
        body: Expr,
        values: Vec<(String, u32, ValueType)>,
    ) -> usize {
        let index = self.intern_lambda(params, body);
        self.lambda_envs[index].values = values;
        index
    }

    /// The field-to-lambda mapping of an expression that denotes a dictionary
    /// at compile time.
    ///
    /// Three shapes, and the third is the point: a name bound to one, a record
    /// literal whose fields are all lambdas, and a *call* whose result is one
    /// -- `Show_List_dict(Show_Int_dict)`, a dictionary parameterised by
    /// another. That call is evaluated here rather than at run time, with the
    /// argument bound as a dictionary inside, so the lambdas in the record it
    /// answers with capture it.
    ///
    /// Interning lambdas is all this does; it emits no code, so asking whether
    /// an arbitrary argument happens to be a dictionary costs nothing but a few
    /// unused table entries.
    fn dict_value_of(&mut self, expr: &Expr) -> Option<Vec<(String, usize)>> {
        match expr {
            Expr::Identifier { name, .. } => self.lookup_dict(name),
            Expr::RecordLiteral { fields, .. }
                if !fields.is_empty()
                    && fields
                        .iter()
                        .all(|(_, value)| matches!(value, Expr::Lambda { .. })) =>
            {
                let mut mapping = Vec::with_capacity(fields.len());
                for (field, value) in fields {
                    let Expr::Lambda { params, body, .. } = value else {
                        unreachable!("checked in the guard");
                    };
                    let index = self.intern_lambda(params.clone(), body.as_ref().clone());
                    mapping.push((field.clone(), index));
                }
                Some(mapping)
            }
            Expr::Block { expressions, .. } if expressions.len() == 1 => {
                self.dict_value_of(&expressions[0])
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                let index = self.lookup_lambda(name)?;
                let (params, body) = self.lambdas[index].clone();
                if params.len() != arguments.len() {
                    return None;
                }
                self.push_binding_scopes();
                self.install_captured_env(index);
                let mut bound = true;
                for (param, argument) in params.iter().zip(arguments.iter()) {
                    if let Some(dict) = self.dict_value_of(argument) {
                        self.dict_bindings
                            .last_mut()
                            .expect("emitter dict scope")
                            .insert(param.clone(), dict);
                        continue;
                    }
                    if let Expr::Identifier { name, .. } = argument
                        && let Some(lambda) = self.lookup_lambda(name)
                    {
                        self.lambda_bindings
                            .last_mut()
                            .expect("emitter lambda scope")
                            .insert(param.clone(), lambda);
                        continue;
                    }
                    // A value argument cannot be bound without emitting code,
                    // so this is not a compile-time dictionary after all.
                    bound = false;
                    break;
                }
                let mapping = if bound {
                    self.dict_value_of(&body)
                } else {
                    None
                };
                self.pop_binding_scopes();
                mapping
            }
            _ => None,
        }
    }

    /// Install a lambda's captured environment in the innermost scope. Adds to
    /// what is already visible rather than replacing it: the names a lambda
    /// closed over resolve to what they meant then, and nothing else moves.
    fn install_captured_env(&mut self, index: usize) {
        let env = self.lambda_envs[index].clone();
        for (name, lambda) in env.lambdas {
            self.lambda_bindings
                .last_mut()
                .expect("emitter lambda scope")
                .insert(name, lambda);
        }
        for (name, fields) in env.dicts {
            self.dict_bindings
                .last_mut()
                .expect("emitter dict scope")
                .insert(name, fields);
        }
        for (name, slot, ty) in env.values {
            let (slot, ty) = self
                .captured_slot(index, &name, env.frame)
                .unwrap_or((slot, ty));
            self.scopes
                .last_mut()
                .expect("emitter scope")
                .insert(name, (slot, ty));
        }
    }

    /// Where lambda `index`'s captured `name` lives in the frame being
    /// compiled: its own slot in the frame it was interned in, or the hidden
    /// parameter a callee received it through. `None` when neither holds.
    fn captured_slot(&self, index: usize, name: &str, frame: usize) -> Option<(u32, ValueType)> {
        if frame == self.frame_id {
            return self.lambda_envs[index]
                .values
                .iter()
                .rev()
                .find(|(captured, _, _)| captured == name)
                .map(|(_, slot, ty)| (*slot, *ty));
        }
        self.capture_slots.get(&(index, name.to_string())).copied()
    }

    /// The captured values lambda `index`'s body actually reads, innermost
    /// binding of each name only, as (name, type).
    fn lambda_captures_used(&self, index: usize) -> Vec<(String, ValueType)> {
        let (params, body) = &self.lambdas[index];
        let mut seen = HashSet::new();
        let mut used = Vec::new();
        for (name, _, ty) in self.lambda_envs[index].values.iter().rev() {
            if params.contains(name) || !seen.insert(name.clone()) {
                continue;
            }
            let names = HashSet::from([name.clone()]);
            if crate::expr_references_any_name(body, &names) {
                used.push((name.clone(), *ty));
            }
        }
        used.reverse();
        used
    }

    fn lookup_dict(&self, name: &str) -> Option<Vec<(String, usize)>> {
        self.dict_bindings
            .iter()
            .rev()
            .find_map(|scope| scope.get(name).cloned())
    }

    /// A name bound to a lambda, innermost scope first.
    /// The text of an argument that is a string literal, directly or through a
    /// `val` bound to one. Interpolation is deliberately excluded: its value is
    /// not known until it runs.
    fn literal_string(&self, expr: &Expr) -> Option<String> {
        match expr {
            Expr::String { value, .. } if !value.contains("#{") => Some(value.clone()),
            Expr::Identifier { name, .. } => self
                .literal_strings
                .iter()
                .rev()
                .find_map(|scope| scope.get(name))
                .cloned(),
            _ => None,
        }
    }

    fn lookup_lambda(&self, name: &str) -> Option<usize> {
        self.lambda_bindings
            .iter()
            .rev()
            .find_map(|scope| scope.get(name).copied())
    }

    /// The parameters and body of a lambda argument, whether it was written
    /// out at the call site or passed in under a name -- a higher-order def
    /// hands its own lambda parameter on, so both spellings turn up.
    fn lambda_argument(&self, expr: &Expr) -> Option<(Vec<String>, Expr)> {
        match expr {
            Expr::Lambda { params, body, .. } => Some((params.clone(), (**body).clone())),
            Expr::Identifier { name, span } => {
                if let Some(index) = self.lookup_lambda(name) {
                    let (params, body) = &self.lambdas[index];
                    return Some((params.clone(), body.clone()));
                }
                // A *definition* passed where a function is expected --
                // `foldLeft(xs)([])(insertSorted)`, which is how `std.list`'s
                // sort is written. Wrapping it in a lambda that forwards its
                // arguments is what makes it a value here, since this backend
                // has no way to pass one.
                let arity = self
                    .functions
                    .iter()
                    .find(|(n, _)| n == name)
                    .map(|(_, info)| info.params.len())
                    .or_else(|| {
                        self.generic_functions
                            .iter()
                            .rev()
                            .find(|generic| generic.name == *name)
                            .map(|generic| generic.params.len())
                    })?;
                let params: Vec<String> = (0..arity).map(|i| format!("__arg{i}")).collect();
                let arguments = params
                    .iter()
                    .map(|param| Expr::Identifier {
                        name: param.clone(),
                        span: *span,
                    })
                    .collect();
                Some((
                    params,
                    Expr::Call {
                        callee: Box::new(Expr::Identifier {
                            name: name.clone(),
                            span: *span,
                        }),
                        arguments,
                        span: *span,
                    },
                ))
            }
            // `{ (x) => ... }` and `{x, y => ...}`: a braced block whose only
            // expression is the lambda, which is how a trailing block argument
            // is written.
            Expr::Block { expressions, .. } if expressions.len() == 1 => {
                self.lambda_argument(&expressions[0])
            }
            _ => None,
        }
    }

    /// The type of mapping `list` through `f`: a list of whatever the lambda's
    /// body produces with its parameter bound to the element type. Inference
    /// only -- nothing is emitted.
    fn mapped_list_type(
        &mut self,
        list: &Expr,
        f: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        let elem = match self.static_type_under(list, locals, depth + 1)? {
            ValueType::List(elem) => elem,
            _ => return None,
        };
        let (params, body) = self.lambda_argument(f)?;
        if params.len() != 1 {
            return None;
        }
        locals.push((params[0].clone(), elem_value_type(elem)));
        let result = self.static_type_under(&body, locals, depth + 1);
        locals.pop();
        list_elem_of(result?).map(ValueType::List)
    }

    /// Compile a call to a lambda-bound name by compiling the lambda's body
    /// here, with its parameters bound to the arguments' slots and types.
    ///
    /// This is why no closure object is needed: the body is compiled in the
    /// caller's frame, so a captured local is simply still in scope. The
    /// parameter slots are released afterwards, so N call sites reuse them
    /// rather than each growing the frame.
    fn emit_inline_lambda_call(
        &mut self,
        index: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let (params, body) = self.lambdas[index].clone();
        if params.len() != arguments.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "this lambda expects {} argument(s) but got {}",
                    params.len(),
                    arguments.len()
                ),
            ));
        }
        // Evaluate the arguments in the caller's scope, before the parameters
        // shadow anything, and park each one in its own slot.
        let mut bound = Vec::with_capacity(params.len());
        let mut argument_roots = 0;
        let generational = self.gc_gen.is_some();
        let saved_offset = self.next_local_offset;
        for argument in arguments {
            let ty = self.expression(argument)?;
            if ty == ValueType::Unit {
                return Err(unsupported(argument.span(), "a unit-typed argument"));
            }
            let offset = self.reserve_locals(8);
            self.store_slot(Reg::X0, offset);
            if generational && is_heap_pointer(ty) {
                // A later argument can collect before the lambda body's
                // scope exists. The scope will still own the eventual pop.
                // The slot holds a RootCell from here, read by `load_slot`.
                self.adopt_temp_cell(offset);
                argument_roots += 1;
            }
            bound.push((offset, ty));
        }
        let frame = self.lambda_envs[index].frame;
        if let Some((name, _)) = self
            .lambda_captures_used(index)
            .into_iter()
            .find(|(name, _)| self.captured_slot(index, name, frame).is_none())
        {
            return Err(unsupported(
                span,
                &format!("a lambda reading `{name}` from a frame it is not compiled in"),
            ));
        }
        self.push_binding_scopes();
        // What the lambda closed over, before its parameters shadow anything.
        self.install_captured_env(index);
        self.scope_root_counts.push(argument_roots);
        for (param, (offset, ty)) in params.iter().zip(bound.iter()) {
            self.scopes
                .last_mut()
                .expect("emitter scope")
                .insert(param.clone(), (*offset, *ty));
            // A heap-reference parameter is a root for the body's duration,
            // exactly like a binding of the same type would be.
            if !generational && is_heap_pointer(*ty) {
                self.emit_root_frame_slot(*offset);
            }
        }
        let result = self.expression(&body)?;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // The parameter slots are dead now; let the next call reuse them.
        self.release_locals_to(saved_offset);
        Ok(result)
    }

    /// Widen the slots of any bindings a loop body assigns to, before that
    /// body is compiled.
    ///
    /// A `mutable` takes its type from what is assigned to it, and the
    /// declaration site can settle that for straight-line code. A loop cannot
    /// be settled there: `m = Map#put(m, k, ...)` mentions the loop's own
    /// variable, which does not exist yet at the declaration. So the same
    /// fixpoint is taken again here, with the loop variable bound -- otherwise
    /// the body's *reads* compile against the type the binding started with
    /// (`Map#empty()` is the empty map, and a lookup on one is its fallback),
    /// which is correct on the first turn and wrong on every turn after it.
    fn widen_loop_mutables(&mut self, body: &Expr) {
        let names: Vec<String> = self
            .scopes
            .iter()
            .flatten()
            .map(|(name, _)| name.clone())
            .collect();
        for name in names {
            let mut assigned = Vec::new();
            collect_assignments(body, &name, &mut assigned);
            if assigned.is_empty() {
                continue;
            }
            let Some((slot, current)) = self.lookup(&name) else {
                continue;
            };
            let mut widened = current;
            for _ in 0..4 {
                let mut grew = false;
                for value in &assigned {
                    let mut locals = Vec::new();
                    let Some(ty) = self.static_type_under(value, &mut locals, 0) else {
                        continue;
                    };
                    let Some(merged) = self.merge_types(widened, ty) else {
                        continue;
                    };
                    if merged != widened {
                        widened = merged;
                        grew = true;
                    }
                }
                if !grew {
                    break;
                }
            }
            if widened == current {
                continue;
            }
            // Both the old type and the new one are heap references, so the
            // root the slot already has still covers it.
            for scope in self.scopes.iter_mut().rev() {
                if let Some(entry) = scope.get_mut(&name) {
                    *entry = (slot, widened);
                    break;
                }
            }
        }
    }

    /// The generator's state cell, reserved on first use so a program that
    /// never asks for a random number carries no data section for one.
    fn emit_random_state_address(&mut self) {
        if self.gc_gen.is_some() {
            let offset = crate::gc_codegen::production::thread_offsets().random as u32;
            self.asm.add_reg_imm(Reg::X1, Reg::X28, offset);
        } else {
            let state = self.random_state_cell();
            self.asm.load_data_address(Reg::X1, state);
        }
    }

    fn random_state_cell(&mut self) -> DataLabel {
        match self.random_state_cell {
            Some(cell) => cell,
            None => {
                let cell = self.asm.reserve_data_cells(1);
                self.random_state_cell = Some(cell);
                cell
            }
        }
    }

    /// The name an `extension (this: T) { ... }` block is keyed by, worked out
    /// from what the receiver's type turns out to be. Typing it emits nothing,
    /// so asking costs only the inference.
    fn extension_type_key_of(&mut self, receiver: &Expr) -> Option<String> {
        let mut locals = Vec::new();
        let ty = self.static_type_under(receiver, &mut locals, 0)?;
        Some(match ty {
            ValueType::Str => "String".to_string(),
            ValueType::Int => "Int".to_string(),
            ValueType::Bool => "Boolean".to_string(),
            ValueType::Double => "Double".to_string(),
            ValueType::List(_) | ValueType::EmptyList => "List".to_string(),
            ValueType::Set(_) | ValueType::EmptySet => "Set".to_string(),
            ValueType::Map(..) | ValueType::EmptyMap => "Map".to_string(),
            ValueType::Enum(shape) => {
                let (enum_index, _) = self.enum_shapes.get(shape as usize)?;
                self.generic_enums.get(*enum_index)?.0.clone()
            }
            ValueType::Record(index) => self.records.get(index as usize)?.name.clone(),
            _ => return None,
        })
    }

    /// Is there a definition of this name that takes this many arguments,
    /// concrete or generic? Asked before turning a method call into one.
    fn function_exists(&self, name: &str, arity: usize) -> bool {
        self.functions
            .iter()
            .any(|(n, info)| n == name && info.params.len() == arity)
            || self
                .generic_functions
                .iter()
                .any(|generic| generic.name == name && generic.params.len() == arity)
    }

    fn function_call(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        // rposition: a later (user) definition shadows an earlier
        // (prelude) one, matching evaluator scoping.
        //
        // Typeclass instances break the one-name-one-function assumption:
        // `instance Show<Int>` and `instance Show<String>` both declare
        // `show`, and which one a call means is decided by the argument's
        // type. So when a name has several definitions, prefer the one whose
        // parameters accept the arguments -- typed without emitting code, so
        // the choice happens before any argument is compiled. A single
        // definition keeps the old path exactly, and an unresolvable
        // overload falls back to the innermost one, whose parameter check
        // then produces the diagnostic.
        let candidates: Vec<usize> = self
            .functions
            .iter()
            .enumerate()
            .filter(|(_, (n, _))| n == name)
            .map(|(index, _)| index)
            .collect();
        let Some(&fallback) = candidates.last() else {
            // No concrete definition: a def whose signature was not fully
            // annotated is compiled per call site instead.
            if let Some(generic) = self.generic_functions.iter().rposition(|generic| {
                generic.name == name && generic.params.len() == arguments.len()
            }) {
                return self.emit_generic_function_call(generic, arguments, span);
            }
            return Err(unsupported(span, &format!("function `{name}`")));
        };
        let index = if candidates.len() == 1 {
            fallback
        } else {
            let argument_types: Vec<Option<ValueType>> =
                arguments.iter().map(|a| self.static_type_of(a)).collect();
            let accepted = candidates.iter().rev().copied().find(|&candidate| {
                let params = &self.functions[candidate].1.params;
                params.len() == arguments.len()
                    && params
                        .iter()
                        .zip(argument_types.iter())
                        .all(|((_, expected), actual)| {
                            actual.is_some_and(|actual| assignable(actual, *expected))
                        })
            });
            match accepted {
                Some(index) => index,
                // No concrete overload accepts these arguments. One of the
                // instances may still be the answer without being concrete:
                // `instance Show<List<'a>>` declares its `show` over a type
                // variable, so it is compiled per call site like any other
                // signature that is not fully annotated.
                None => {
                    if let Some(generic) = self.generic_functions.iter().rposition(|generic| {
                        generic.name == name && generic.params.len() == arguments.len()
                    }) {
                        return self.emit_generic_function_call(generic, arguments, span);
                    }
                    fallback
                }
            }
        };
        let (label, params, ret) = {
            let info = &self.functions[index].1;
            (info.label, info.params.clone(), info.ret)
        };
        if arguments.len() != params.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "{name} expects {} {} but got {}",
                    params.len(),
                    if params.len() == 1 {
                        "argument"
                    } else {
                        "arguments"
                    },
                    arguments.len()
                ),
            ));
        }
        if arguments.len() > ARG_REGS.len() {
            return Err(unsupported(span, "calls with more than 8 arguments"));
        }
        // Each evaluated argument waits on the machine stack while the
        // remaining ones are evaluated, and those can allocate -- so a
        // heap-reference argument is parked as a root for that window, the
        // same discipline every other multi-operand site follows.
        let mut rooted = Vec::with_capacity(arguments.len());
        for (argument, (_, expected)) in arguments.iter().zip(params.iter()) {
            let ty = self.expression(argument)?;
            let ty = self.unbox_nullable_for(ty, *expected);
            if !assignable(ty, *expected) {
                return Err(unsupported(argument.span(), "an argument of this type"));
            }
            if is_heap_pointer(ty) {
                self.push_rooted(Reg::X0);
                rooted.push(true);
            } else {
                self.asm.push(Reg::X0);
                rooted.push(false);
            }
        }
        for (position, register) in ARG_REGS.iter().take(arguments.len()).enumerate().rev() {
            if rooted[position] {
                self.pop_rooted(*register);
            } else {
                self.asm.pop(*register);
            }
        }
        self.asm.branch(label, BranchKind::Link);
        self.pending.push(index);
        Ok(ret)
    }

    /// Emit one collected function: prologue saves the frame record
    /// and binds parameters to frame-pointer slots, the body is a
    /// single expression whose value stays in x0.
    fn emit_function(&mut self, index: usize) -> Result<(), Diagnostic> {
        let (label, params, lambda_params, dict_params, capture_params, ret, body) = {
            let info = &self.functions[index].1;
            (
                info.label,
                info.params.clone(),
                info.lambda_params.clone(),
                info.dict_params.clone(),
                info.capture_params.clone(),
                info.ret,
                info.body.clone(),
            )
        };
        self.next_frame_id += 1;
        let saved_frame = std::mem::replace(&mut self.frame_id, self.next_frame_id);
        let saved_captures = std::mem::take(&mut self.capture_slots);
        self.asm.bind(label);
        self.asm.push_frame_record();
        let frame_patch = self.asm.sub_sp_placeholder();
        self.asm.mov_fp_sp();

        let saved_cells = std::mem::take(&mut self.cell_slots);
        let saved_temps = std::mem::take(&mut self.temp_cells);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        for (param, lambda) in &lambda_params {
            self.lambda_bindings
                .last_mut()
                .expect("emitter lambda scope")
                .insert(param.clone(), *lambda);
        }
        for (param, fields) in &dict_params {
            self.dict_bindings
                .last_mut()
                .expect("emitter dict scope")
                .insert(param.clone(), fields.clone());
        }
        let saved_offset = self.next_local_offset;
        let saved_max = self.max_local_offset;
        // Slots are frame offsets, and every function starts its frame at the
        // same place -- so a slot matched in one function has the same offset
        // as an unrelated slot in the next, and the widening guard read it as
        // "already matched". The set belongs to one activation of one body.
        let saved_matched = std::mem::take(&mut self.matched_enum_slots);
        let saved_boxed = std::mem::take(&mut self.boxed_mutable_slots);
        self.next_local_offset = 0;
        self.max_local_offset = 0;
        let mut param_slots = Vec::new();
        for (position, (param, ty)) in params.iter().enumerate() {
            let offset = self.declare_local(param, *ty);
            self.store_slot(ARG_REGS[position], offset);
            if is_heap_pointer(*ty) {
                param_slots.push(offset);
            }
        }
        // The hidden arguments after them: values the lambda parameters
        // closed over in the caller. The names cannot clash with a binding
        // (`$` is not an identifier character).
        for (position, (lambda, name, ty)) in capture_params.iter().enumerate() {
            let offset = self.declare_local(&format!("$capture{lambda}${name}"), *ty);
            self.store_slot(ARG_REGS[params.len() + position], offset);
            if is_heap_pointer(*ty) {
                param_slots.push(offset);
            }
            self.capture_slots
                .insert((*lambda, name.clone()), (offset, *ty));
        }
        // Root the heap-reference parameters only after every argument
        // register has been spilled -- the root push itself uses x0.
        for offset in param_slots {
            self.adopt_binding_root(offset);
        }
        self.emit_gen_mutator_poll();
        let body_ty = self.expression(&body)?;
        self.pop_binding_scopes();
        // Drop this activation's roots before returning; the result is in
        // x0, which the pop helper preserves.
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // The body is compiled, so the frame's real size is known: fill in the
        // reservation and take it back down the same amount.
        let frame_size = self.max_local_offset.div_ceil(16) * 16;
        if frame_size >= 4096 {
            return Err(unsupported(body.span(), "this many local variables"));
        }
        self.asm.patch_sub_sp(frame_patch, frame_size);
        self.next_local_offset = saved_offset;
        self.max_local_offset = saved_max;
        self.matched_enum_slots = saved_matched;
        self.boxed_mutable_slots = saved_boxed;
        self.cell_slots = saved_cells;
        debug_assert!(self.temp_cells.is_empty());
        self.temp_cells = saved_temps;
        self.frame_id = saved_frame;
        self.capture_slots = saved_captures;
        // A body narrower than the registered return type is fine: two shapes
        // of one enum have the same representation, and the wider one is what
        // callers were told. Merging is how "narrower" is decided, since what a
        // shape knows lives in a table here.
        let body_ty = self.unbox_nullable_for(body_ty, ret);
        let fits = assignable(body_ty, ret)
            || self
                .merge_types(body_ty, ret)
                .is_some_and(|merged| self.same_shape(merged, ret));
        if !fits {
            return Err(unsupported(
                body.span(),
                "a function body of a different type than its return annotation",
            ));
        }

        if frame_size > 0 {
            self.asm.add_sp_imm(frame_size);
        }
        self.asm.pop_frame_record();
        self.asm.ret();
        Ok(())
    }

    /// Render a `println` argument that is a compile-time literal to
    /// its evaluator-identical line. Doubles go through Rust's `f64`
    /// Display, the same formatter the evaluator uses.
    fn literal_line(argument: &Expr) -> Result<Option<String>, Diagnostic> {
        match argument {
            Expr::String { value, span } => {
                if value.contains("#{") {
                    return Err(unsupported(*span, "string interpolation"));
                }
                Ok(Some(format!("{value}\n")))
            }
            Expr::Double { value, .. } => Ok(Some(format!("{}\n", format_double(*value)))),
            _ => Ok(None),
        }
    }

    fn println_call(&mut self, arguments: &[Expr], span: Span) -> Result<(), Diagnostic> {
        if arguments.len() != 1 {
            return Err(Diagnostic::compile(
                span,
                format!("println expects 1 argument but got {}", arguments.len()),
            ));
        }
        let argument = &arguments[0];
        if let Some(line) = Self::literal_line(argument)? {
            self.emit_native_output(STDOUT_FD, line.as_bytes());
            return Ok(());
        }
        if let Some(number) = self.static_double_of(argument) {
            let line = format!("{}\n", format_double(number));
            self.emit_native_output(STDOUT_FD, line.as_bytes());
            return Ok(());
        }
        match self.expression(argument)? {
            ValueType::Int => {
                self.emit_print_int_line();
                Ok(())
            }
            ValueType::Double => {
                self.emit_print_double();
                self.emit_native_output(STDOUT_FD, b"\n");
                Ok(())
            }
            ValueType::Str => {
                self.emit_println_str();
                Ok(())
            }
            ValueType::List(elem) => {
                self.emit_println_list(elem, span)?;
                Ok(())
            }
            ValueType::EmptyList => {
                self.emit_native_output(STDOUT_FD, b"[]\n");
                Ok(())
            }
            ValueType::Set(elem) => {
                self.emit_println_set(elem, span)?;
                Ok(())
            }
            ValueType::EmptySet => {
                self.emit_native_output(STDOUT_FD, b"%()\n");
                Ok(())
            }
            ValueType::Map(key, value) => {
                self.emit_println_map(key, value, span)?;
                Ok(())
            }
            ValueType::EmptyMap => {
                self.emit_native_output(STDOUT_FD, b"%[]\n");
                Ok(())
            }
            ValueType::Record(index) => {
                self.emit_println_record(index, argument.span())?;
                Ok(())
            }
            ValueType::Bool => {
                let false_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(false_label, BranchKind::CompareZero(Reg::X0));
                self.emit_native_output(STDOUT_FD, b"true\n");
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(false_label);
                self.emit_native_output(STDOUT_FD, b"false\n");
                self.asm.bind(end_label);
                Ok(())
            }
            ValueType::Null => {
                self.emit_native_output(STDOUT_FD, b"null\n");
                Ok(())
            }
            // The evaluator prints unit as `()`, and an assignment is a unit
            // now, so a program can reach here by printing one.
            ValueType::Unit => {
                self.emit_native_output(STDOUT_FD, b"()\n");
                Ok(())
            }
            // `null` or a value: the evaluator prints the word `null` for the
            // empty case, and the value itself otherwise.
            ValueType::Nullable(elem) => {
                let null_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(null_label, BranchKind::CompareZero(Reg::X0));
                let inner = elem_value_type(elem);
                if is_boxed_scalar(inner) {
                    self.emit_unbox_scalar();
                }
                match elem {
                    ListElem::Map(..) => {
                        return Err(unsupported(argument.span(), "printing a nullable map"));
                    }
                    ListElem::Int => self.emit_print_int_line(),
                    ListElem::Str => self.emit_println_str(),
                    ListElem::Bool => {
                        let false_label = self.asm.new_label();
                        let bool_end = self.asm.new_label();
                        self.asm
                            .branch(false_label, BranchKind::CompareZero(Reg::X0));
                        self.emit_native_output(STDOUT_FD, b"true\n");
                        self.asm.branch(bool_end, BranchKind::Unconditional);
                        self.asm.bind(false_label);
                        self.emit_native_output(STDOUT_FD, b"false\n");
                        self.asm.bind(bool_end);
                    }
                    // Everything `emit_print_elem` can already render: a
                    // lookup answers a value or nothing, and the value half is
                    // an ordinary element.
                    ListElem::Double
                    | ListElem::Enum(_)
                    | ListElem::Record(_)
                    | ListElem::LoweredEnum(_)
                    | ListElem::Nested { .. } => {
                        self.emit_print_elem(elem, argument.span())?;
                        self.emit_native_output(STDOUT_FD, b"\n");
                        self.asm.branch(end_label, BranchKind::Unconditional);
                        self.asm.bind(null_label);
                        self.emit_native_output(STDOUT_FD, b"null\n");
                        self.asm.bind(end_label);
                        return Ok(());
                    }
                }
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(null_label);
                self.emit_native_output(STDOUT_FD, b"null\n");
                self.asm.bind(end_label);
                Ok(())
            }
            ValueType::LoweredEnum(index) => {
                self.emit_print_lowered_enum(index, argument.span())?;
                self.emit_native_output(STDOUT_FD, b"\n");
                Ok(())
            }
            ValueType::Enum(shape) => {
                self.emit_print_enum_inline(shape, argument.span())?;
                self.emit_native_output(STDOUT_FD, b"\n");
                Ok(())
            }
            other => Err(unsupported(
                argument.span(),
                &format!("printing {}", type_display_name(other)),
            )),
        }
    }

    fn statement(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        if matches!(expr, Expr::If { .. } | Expr::While { .. }) {
            self.with_deferred_cells(|emitter| emitter.statement_inner(expr))
        } else {
            self.statement_inner(expr)
        }
    }

    fn with_deferred_cells<T>(
        &mut self,
        emit: impl FnOnce(&mut Self) -> Result<T, Diagnostic>,
    ) -> Result<T, Diagnostic> {
        let depth = self.cell_scope_bases.len();
        if self.gc_gen.is_none()
            || self
                .deferred_cells
                .as_ref()
                .is_some_and(|cells| cells.depth == depth)
        {
            return emit(self);
        }
        // A declaration in the enclosing scope gets one cell even if its
        // initializer is conditional or runs on every iteration. Discover
        // these roots while emitting the body, then wire up the entry jump.
        let entry = self.asm.code.len();
        self.asm.word(0xd503_201f); // nop
        let body = self.asm.new_label();
        self.asm.bind(body);
        let outer = self.deferred_cells.replace(DeferredCells {
            depth,
            roots: Vec::new(),
        });
        let result = emit(self);
        let cells =
            std::mem::replace(&mut self.deferred_cells, outer).expect("deferred root cells");
        let result = result?;
        if !cells.roots.is_empty() {
            let init = self.asm.new_label();
            let done = self.asm.new_label();
            self.asm.patch_jump(entry, init);
            self.asm.branch(done, BranchKind::Unconditional);
            self.asm.bind(init);
            self.asm.push(Reg::X0);
            self.asm.mov_imm64(Reg::X0, 0);
            for offset in cells.roots {
                self.store_slot(Reg::X0, offset);
                self.emit_adopt_cell(offset);
            }
            self.asm.pop(Reg::X0);
            self.asm.branch(body, BranchKind::Unconditional);
            self.asm.bind(done);
        }
        Ok(result)
    }

    fn statement_inner(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        match expr {
            Expr::Block { expressions, .. } => {
                self.push_binding_scopes();
                self.scope_root_counts.push(0);
                self.collect_block_widenings(expressions);
                for expression in expressions {
                    self.statement(expression)?;
                }
                self.pop_binding_scopes();
                let roots = self.scope_root_counts.pop().expect("emitter root scope");
                self.drop_frame_roots(roots);
                Ok(())
            }
            // Declarations have no runtime effect in the current
            // subset; calling a declared function is rejected at the
            // call site.
            // A typeclass declaration is type-level only, and an instance's
            // methods were already collected as functions, so neither emits
            // code here.
            // An enum declaration is likewise type-level by the time it gets
            // here: the lowering has already turned its constructors and
            // matches into records and calls.
            Expr::ModuleHeader { .. }
            | Expr::Import { .. }
            | Expr::DefDecl { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            // A proof is checked before any backend runs (`analyze_proofs`,
            // and the --warn-trust / --deny-trust flags act there), so by the
            // time it reaches codegen it produces no code -- exactly like the
            // declarations above it.
            | Expr::AxiomDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::InstanceDeclaration { .. } => Ok(()),
            Expr::VarDecl {
                name,
                value,
                mutable,
                ..
            } => {
                // Remember a string literal's text for the builtins that need
                // it at compile time, and forget any older binding of this name
                // so a shadowing one does not inherit the wrong text.
                {
                    let literal = match value.as_ref() {
                        Expr::String { value, .. } if !value.contains("#{") => Some(value.clone()),
                        _ => None,
                    };
                    let scope = self
                        .literal_strings
                        .last_mut()
                        .expect("emitter literal scope");
                    match literal {
                        Some(text) => scope.insert(name.clone(), text),
                        None => scope.remove(name),
                    };
                }
                {
                    let folded = if *mutable {
                        None
                    } else {
                        self.static_double_of(value)
                    };
                    let scope = self
                        .literal_doubles
                        .last_mut()
                        .expect("emitter literal scope");
                    match folded {
                        Some(number) => scope.insert(name.clone(), number),
                        None => scope.remove(name),
                    };
                }
                // `val f = (x) => ...`: bind the name to the lambda body
                // instead of to a slot. There is nothing to store -- the body
                // is compiled at each call site, where the parameter types
                // are known from the arguments.
                if let Expr::Lambda { params, body, .. } = value.as_ref() {
                    let index = self.intern_lambda(params.clone(), body.as_ref().clone());
                    self.lambda_bindings
                        .last_mut()
                        .expect("emitter lambda scope")
                        .insert(name.clone(), index);
                    return Ok(());
                }
                // `val add3 = adder(3)` where `adder` returns a lambda. The
                // lambda has no runtime representation, so what is bound here
                // is the lambda *plus* the arguments it closed over, each
                // materialised into a slot of this frame. Currying and
                // partial application are ordinary in this language, and
                // without this a returned lambda could only be called on the
                // spot.
                if let Some(index) = self.returned_lambda_binding(value)? {
                    self.lambda_bindings
                        .last_mut()
                        .expect("emitter lambda scope")
                        .insert(name.clone(), index);
                    return Ok(());
                }
                // `val Show_Int_dict = record { show: (x: Int) => ... }`: a
                // record whose fields are all lambdas is the dictionary-passing
                // shape, and like a lambda it lives only at compile time --
                // the name is bound to its field-to-lambda mapping and
                // `dict.show(x)` compiles the body at the call.
                // `val sub = substring`: a bare name on the right that is not
                // a value in this backend -- a builtin or a function -- becomes
                // an alias resolved at each call.
                if let Expr::Identifier { name: target, .. } = value.as_ref()
                    && self.lookup(target).is_none()
                    && self.lookup_lambda(target).is_none()
                    && self.lookup_dict(target).is_none()
                    // A nullary constructor is a value, not another name.
                    && self.enum_variant(target).is_none()
                {
                    let target = self.lookup_alias(target).unwrap_or_else(|| target.clone());
                    self.alias_bindings
                        .last_mut()
                        .expect("emitter alias scope")
                        .insert(name.clone(), target);
                    return Ok(());
                }
                if let Expr::RecordLiteral { fields, .. } = value.as_ref()
                    && !fields.is_empty()
                    && fields
                        .iter()
                        .all(|(_, value)| matches!(value, Expr::Lambda { .. }))
                {
                    let mapping = self
                        .dict_value_of(value)
                        .expect("a record of lambdas is a dictionary");
                    self.dict_bindings
                        .last_mut()
                        .expect("emitter dict scope")
                        .insert(name.clone(), mapping);
                    return Ok(());
                }
                // A nominal record with function-typed fields: the stored
                // fields become the object, and the functions are remembered
                // against this name so `s.to_string()` can find one.
                if let Expr::RecordConstructor {
                    name: record,
                    arguments,
                    ..
                } = value.as_ref()
                    && let Some(index) = self
                        .records
                        .iter()
                        .position(|info| info.usable && info.name == *record)
                    && !self.records[index].lambda_fields.is_empty()
                {
                    let lambda_fields = self.records[index].lambda_fields.clone();
                    let mut mapping = Vec::with_capacity(lambda_fields.len());
                    for (field, position) in lambda_fields {
                        let Some((params, body)) = arguments
                            .get(position)
                            .and_then(|argument| self.lambda_argument(argument))
                        else {
                            return Err(unsupported(
                                value.span(),
                                "a function-typed field that is not a function",
                            ));
                        };
                        mapping.push((field, self.intern_lambda(params, body)));
                    }
                    self.dict_bindings
                        .last_mut()
                        .expect("emitter dict scope")
                        .insert(name.clone(), mapping);
                    // The object itself is still a value binding.
                }
                // ...and so is a call that answers with one, which is how a
                // dictionary parameterised by another is bound to a name.
                if matches!(value.as_ref(), Expr::Call { .. })
                    && let Some(mapping) = self.dict_value_of(value)
                {
                    self.dict_bindings
                        .last_mut()
                        .expect("emitter dict scope")
                        .insert(name.clone(), mapping);
                    return Ok(());
                }
                // A unit-typed binding holds nothing worth storing, but the
                // name still has to exist: `val t = thread(...)` is how a
                // thread is written even when the handle is unused, and since
                // an assignment became unit-typed there is a second way to
                // reach one. The slot is written like any other -- the value
                // in x0 is zero -- so nothing downstream needs a special case.
                let ty = self.expression(value)?;
                // A `mutable` slot has to hold everything that will be
                // assigned to it, not just what it starts as: `mutable c =
                // Nil` followed by `c = Cons(v, c)` starts as an enum shape
                // that carries nothing and ends as one that does. The
                // assignments are already in the tree, so the slot's type is
                // the merge of them all.
                let ty = self.widened_mutable_type(name, ty);
                let boxed = *mutable && self.box_mutable_captures;
                if boxed {
                    if is_heap_pointer(ty) {
                        self.push_rooted(Reg::X0);
                        self.emit_gc_alloc_object(1, crate::gc_shape::BuiltinShape::PointerRecord);
                        self.pop_rooted(Reg::X1);
                        self.asm.mov_reg(Reg::X2, Reg::X0);
                        self.emit_gc_store_field(Reg::X2, 0, Reg::X1);
                        self.asm.mov_reg(Reg::X0, Reg::X2);
                    } else {
                        self.emit_box_scalar();
                    }
                }
                let offset = self.store_scoped_value(is_heap_pointer(ty) || boxed);
                self.bind_local(name, ty, offset);
                if boxed {
                    self.boxed_mutable_slots.insert(offset);
                }
                Ok(())
            }
            Expr::Assign { name, value, span } => {
                let Some((offset, expected)) = self.lookup(name) else {
                    return Err(unsupported(*span, &format!("assignment to `{name}`")));
                };
                let ty = self.expression(value)?;
                let ty = self.unbox_nullable_for(ty, expected);
                // A slot typed for everything assigned to it accepts a value
                // that is narrower than it: two shapes of one enum have the
                // same representation, and the slot was widened to hold both.
                let mut fits = assignable(ty, expected)
                    || self
                        .merge_types(ty, expected)
                        .is_some_and(|merged| self.same_shape(merged, expected));
                // A slot the declaration could not type for everything -- the
                // value assigned to it mentions a name that was not in scope
                // yet, a `foreach` binding say -- can still widen here, as long
                // as nothing has matched on it. A match settles which arms are
                // reachable from the shape it saw, so widening after one would
                // leave that decision behind.
                if !fits
                    && !self.matched_enum_slots.contains(&offset)
                    && let Some(merged) = self.merge_types(ty, expected)
                {
                    for scope in self.scopes.iter_mut().rev() {
                        if let Some(entry) = scope.get_mut(name) {
                            entry.1 = merged;
                            break;
                        }
                    }
                    fits = true;
                }
                if !fits {
                    return Err(unsupported(*span, "assignment changing a type"));
                }
                if self.boxed_mutable_slots.contains(&offset) {
                    self.asm.push(Reg::X0);
                    self.load_binding(offset);
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.asm.pop(Reg::X0);
                    if is_heap_pointer(expected) {
                        self.emit_gc_store_field(Reg::X1, 0, Reg::X0);
                    } else {
                        portable_asm::PortableAsm::atomic_store_release(
                            &mut self.asm,
                            portable_asm::Reg::V1,
                            portable_asm::Reg::V0,
                        );
                    }
                } else if self.cell_slots.contains(&offset) {
                    self.emit_store_cell(offset);
                } else {
                    self.store_slot(Reg::X0, offset);
                }
                Ok(())
            }
            Expr::While {
                condition, body, ..
            } => {
                let loop_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm.bind(loop_label);
                self.emit_gen_mutator_poll();
                let condition_ty = self.expression(condition)?;
                if condition_ty != ValueType::Bool {
                    return Err(unsupported(condition.span(), "a non-Bool condition"));
                }
                self.asm.branch(end_label, BranchKind::CompareZero(Reg::X0));
                self.widen_loop_mutables(body);
                self.statement(body)?;
                self.asm.branch(loop_label, BranchKind::Unconditional);
                self.asm.bind(end_label);
                Ok(())
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                let condition_ty = self.expression(condition)?;
                if condition_ty != ValueType::Bool {
                    return Err(unsupported(condition.span(), "a non-Bool condition"));
                }
                let else_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.asm
                    .branch(else_label, BranchKind::CompareZero(Reg::X0));
                self.statement(then_branch)?;
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(else_label);
                if let Some(else_branch) = else_branch {
                    self.statement(else_branch)?;
                }
                self.asm.bind(end_label);
                Ok(())
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                span,
            } => self.emit_foreach(binding, iterable, body, *span),
            Expr::Call {
                callee, arguments, ..
            } if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "println") => {
                self.println_call(arguments, expr.span())
            }
            other => {
                // An expression in statement position: evaluate for
                // effect (the subset's expressions are pure, but a
                // discarded value is harmless and keeps parity with
                // the x86_64 backend).
                self.expression(other)?;
                Ok(())
            }
        }
    }
}

struct DeferredCells {
    depth: usize,
    roots: Vec<u32>,
}

/// Register every monomorphic, fully annotated top-level record
/// declaration. Two passes so records can reference each other in any
/// order; declarations the subset cannot type (generics, function
/// fields) are skipped and produce a use-site diagnostic instead.
fn collect_records(expr: &Expr, emitter: &mut Emitter) {
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    // Pass 1: names, so field annotations can reference any record.
    for expression in expressions {
        if let Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            ..
        } = expression
            && !type_params.is_empty()
        {
            // No single layout, so nothing is registered yet: an instantiation
            // is interned when one is named.
            emitter.generic_records.push(GenericRecord {
                name: name.clone(),
                params: type_params.clone(),
                fields: fields
                    .iter()
                    .map(|field| {
                        (
                            field.name.clone(),
                            field
                                .annotation
                                .as_ref()
                                .map(|annotation| annotation.text.clone())
                                .unwrap_or_default(),
                        )
                    })
                    .collect(),
            });
        }
        if let Expr::RecordDeclaration {
            name, type_params, ..
        } = expression
            && type_params.is_empty()
        {
            // Provisionally usable so pass 2 can resolve mutual
            // references; refined below.
            emitter.records.push(RecordInfo {
                name: name.clone(),
                fields: Vec::new(),
                lambda_fields: Vec::new(),
                usable: true,
            });
        }
    }
    // Generic enums are not lowered by the shared pass, so their declarations
    // are still here: remember the variants in order, since that order is the
    // tag every value carries.
    for expression in expressions {
        // Every declaration that is still here is one the shared pass did not
        // lower -- a generic enum, or one whose payload names an applied type
        // like `List<Json>`. Either way this backend compiles it itself.
        if let Expr::EnumDeclaration {
            name,
            type_params,
            variants,
            ..
        } = expression
        {
            emitter.generic_enums.push((
                name.clone(),
                variants
                    .iter()
                    .map(|variant| (variant.name.clone(), variant.params.len()))
                    .collect(),
            ));
            emitter.enum_annotations.push(
                variants
                    .iter()
                    .map(|variant| {
                        variant
                            .params
                            .iter()
                            .map(|(_, annotation)| annotation.text.clone())
                            .collect()
                    })
                    .collect(),
            );
            // Only an enum with no parameters has one shape for every value.
            emitter.canonical_enum_shapes.push(None);
            emitter.enum_is_generic.push(!type_params.is_empty());
            emitter.enum_type_params.push(type_params.clone());
        }
    }
    // Pass 2: field types; undecodable declarations are marked
    // unusable (indices must stay stable).
    for expression in expressions {
        let Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            span,
        } = expression
        else {
            continue;
        };
        if !type_params.is_empty() {
            continue;
        }
        let mut typed = Vec::with_capacity(fields.len());
        let mut lambda_fields = Vec::new();
        let mut usable = true;
        for (position, field) in fields.iter().enumerate() {
            let Some(annotation) = &field.annotation else {
                usable = false;
                break;
            };
            // A function-typed field is compile-time only, so the record is
            // still perfectly usable -- that field simply is not stored.
            if annotation.text.contains("=>") {
                lambda_fields.push((field.name.clone(), position));
                continue;
            }
            let Ok(ty) = emitter.annotation_type(&annotation.text, *span) else {
                usable = false;
                break;
            };
            typed.push((field.name.clone(), ty));
        }
        let index = emitter
            .records
            .iter()
            .position(|record| record.name == *name)
            .expect("registered in pass 1");
        emitter.records[index].fields = typed;
        emitter.records[index].lambda_fields = lambda_fields;
        emitter.records[index].usable = usable;
        // A declaration whose field types cannot be written down -- `name: *`,
        // say -- has no layout of its own, but its *constructor* pins every
        // field down. So it is remembered the way a generic declaration is, and
        // instantiated from the arguments when one is built.
        if !usable {
            emitter.generic_records.push(GenericRecord {
                name: name.clone(),
                params: Vec::new(),
                fields: fields
                    .iter()
                    .map(|field| {
                        (
                            field.name.clone(),
                            field
                                .annotation
                                .as_ref()
                                .map(|annotation| annotation.text.clone())
                                .unwrap_or_default(),
                        )
                    })
                    .collect(),
            });
        }
    }
}

/// Register every fully annotated top-level `def` as a callable
/// function. Defs with missing or unsupported annotations are skipped
/// silently — the stdlib prelude is full of them — and calling one
/// produces the call-site diagnostic instead.
fn collect_functions(expr: &Expr, emitter: &mut Emitter) {
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    // A typeclass instance is a bundle of ordinary, fully annotated defs:
    // `instance Show<Int> where { def show(x: Int): String = ... }`. Treated
    // as plain functions they need no new machinery -- what makes them a
    // typeclass is that several instances declare the *same* method name for
    // different parameter types, which `function_call` resolves by argument
    // type. The `typeclass` declaration itself is type-level only and emits
    // nothing.
    let mut flattened: Vec<&Expr> = Vec::new();
    for expression in expressions {
        match expression {
            Expr::InstanceDeclaration { methods, .. } => flattened.extend(methods.iter()),
            other => flattened.push(other),
        }
    }
    for expression in flattened {
        let Expr::DefDecl {
            name,
            params,
            param_annotations,
            return_annotation,
            body,
            span,
            ..
        } = expression
        else {
            continue;
        };
        let mut signature = Vec::with_capacity(params.len());
        for (param, annotation) in params.iter().zip(param_annotations.iter()) {
            let Some(annotation) = annotation else {
                signature.clear();
                break;
            };
            let Ok(ty) = emitter.annotation_type(&annotation.text, *span) else {
                signature.clear();
                break;
            };
            signature.push((param.clone(), ty));
        }
        // A signature the backend cannot spell out concretely -- an
        // unannotated parameter, a type variable, a return type it does not
        // model -- becomes a *generic* def instead of being dropped. Its
        // parameter types exist only at the call site, so it is compiled
        // once per distinct tuple of argument types (see
        // emit_generic_function_call).
        let concrete_return = return_annotation
            .as_ref()
            .and_then(|annotation| emitter.annotation_type(&annotation.text, *span).ok());
        if signature.len() != params.len() || concrete_return.is_none() {
            emitter.generic_functions.push(GenericFunction {
                name: name.clone(),
                params: params.clone(),
                body: body.as_ref().clone(),
                declared_return: concrete_return,
                param_annotations: param_annotations
                    .iter()
                    .map(|annotation| {
                        annotation
                            .as_ref()
                            .map(|annotation| annotation.text.clone())
                    })
                    .collect(),
                return_annotation: return_annotation
                    .as_ref()
                    .map(|annotation| annotation.text.clone()),
            });
            continue;
        }
        let ret = concrete_return.expect("checked above");
        let label = emitter.asm.new_label();
        emitter.functions.push((
            name.clone(),
            FunctionInfo {
                label,
                params: signature,
                lambda_params: Vec::new(),
                dict_params: Vec::new(),
                capture_params: Vec::new(),
                ret,
                body: body.as_ref().clone(),
            },
        ));
    }
}

/// Compile the whole program to a signed Mach-O arm64 executable.
/// `lowered_enums` names the enums `desugar_enums` already lowered to
/// `__gc_record` shape.
/// Every data cell, diagnostic string, and subroutine label the portable
/// ZGC needs, reserved in one pass and threaded into the `emit_gc_*`
/// calls. Mirrors the x86-64 backend's GC field set (lib.rs) one-to-one.
/// The single-qword cells and the three 512-entry region arrays live in
/// `__DATA,__bss`; the diagnostic strings live in read-only `__const`.
struct GcState {
    heap_base: PortDataAddr,
    heap_top: PortDataAddr,
    heap_end: PortDataAddr,
    free_region_head: PortDataAddr,
    mark_worklist: PortDataAddr,
    mark_worklist_top: PortDataAddr,
    trace_cursor: PortDataAddr,
    trace_end: PortDataAddr,
    shadow_stack: PortDataAddr,
    shadow_stack_top: PortDataAddr,
    region_base: PortDataAddr,
    committed_count: PortDataAddr,
    budget_regions: PortDataAddr,
    phase: PortDataAddr,
    good_color: PortDataAddr,
    bad_mask: PortDataAddr,
    bytes_since_cycle: PortDataAddr,
    bytes_since_quantum: PortDataAddr,
    stw_fallback_pending: PortDataAddr,
    stw_fallbacks: PortDataAddr,
    header_mark: PortDataAddr,
    mark_color: PortDataAddr,
    evac_region_base: PortDataAddr,
    evac_top: PortDataAddr,
    evac_end: PortDataAddr,
    reloc_scan_idx: PortDataAddr,
    reloc_block: PortDataAddr,
    relocated_count: PortDataAddr,
    collect_counter: PortDataAddr,
    alloc_count: PortDataAddr,
    bytes_allocated: PortDataAddr,
    pause_max_ns: PortDataAddr,
    pause_total_ns: PortDataAddr,
    pause_start_ns: PortDataAddr,
    region_top: PortDataAddr,
    region_live: PortDataAddr,
    region_fromspace: PortDataAddr,
    oom: (PortDataAddr, usize),
    worklist_overflow: (PortDataAddr, usize),
    bounds_error_text: (PortDataAddr, usize),
    evac_exhausted: (PortDataAddr, usize),
    evac_oversized: (PortDataAddr, usize),
    l_alloc: Label,
    l_collect: Label,
    l_mark_roots: Label,
    l_trace: Label,
    l_sweep: Label,
    l_clear_all_marks: Label,
    l_stw_mark_complete: Label,
    l_drain: Label,
    l_evacuate: Label,
    l_acquire_evac_region: Label,
    l_relocate_start: Label,
    l_relocate_quantum: Label,
    l_relocate_finish: Label,
    l_free_ghost_regions: Label,
    l_relocate_fix_roots: Label,
    l_mark_start: Label,
    l_mark_end: Label,
    l_mark_visit: Label,
    l_store_pointer: Label,
    l_deep_equal: Label,
    l_load_barrier_slow: Label,
    l_acquire_region: Label,
    l_alloc_large: Label,
    l_grow_budget: Label,
    l_bounds_error: Label,
}

impl Emitter {
    /// Store a register's value into a single-qword GC `__bss` cell,
    /// using X10 as the address scratch.
    fn emit_store_gc_cell_reg(&mut self, cell: PortDataAddr, value: Reg) {
        let PortDataAddr::Bss(label) = cell else {
            unreachable!("GC cells live in __bss");
        };
        self.asm.load_data_address(Reg::X10, label);
        self.asm.str_imm(value, Reg::X10, 0);
    }

    /// Store a 64-bit immediate into a single-qword GC `__bss` cell
    /// (X11 holds the value, X10 the address).
    fn emit_store_gc_cell_imm(&mut self, cell: PortDataAddr, value: u64) {
        self.asm.mov_imm64(Reg::X11, value);
        self.emit_store_gc_cell_reg(cell, Reg::X11);
    }

    /// M7 (infra): bring the GC region heap online at startup -- the
    /// AArch64 mirror of the x86-64 `emit_initialize_gc_heap`. mmaps the
    /// whole region reservation (demand-paged) and the runtime tables
    /// (shadow stack + mark worklist, zero-filled by mmap), then installs
    /// region-0 metadata. Runs before the bump heap is armed; while
    /// allocations still bump (pre go-live) these cells are written but
    /// unread, so this only exercises the startup path.
    fn emit_gc_init_heap(&mut self, gc: &GcState) {
        // mmap(NULL, GC_RESERVE_BYTES, RW, MAP_ANON|PRIVATE, -1, 0).
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm
            .mov_imm64(Reg::X1, crate::gc_layout::GC_RESERVE_BYTES);
        self.asm.mov_imm64(Reg::X2, PROT_READ_WRITE);
        self.asm.mov_imm64(Reg::X3, MMAP_ANON_PRIVATE);
        self.asm.mov_imm64(Reg::X4, u64::MAX); // fd = -1
        self.asm.mov_imm64(Reg::X5, 0);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_MMAP));
        self.asm.svc_0x80();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic gc: mmap failed\n");
        // region_base = heap_base = heap_top = region_top[0] = base (x0).
        self.emit_store_gc_cell_reg(gc.region_base, Reg::X0);
        self.emit_store_gc_cell_reg(gc.heap_base, Reg::X0);
        self.emit_store_gc_cell_reg(gc.heap_top, Reg::X0);
        self.emit_store_gc_cell_reg(gc.region_top, Reg::X0); // element 0
        // heap_end = base + GC_REGION_SIZE.
        self.asm
            .mov_imm64(Reg::X1, crate::gc_layout::GC_REGION_SIZE);
        self.asm.add_reg(Reg::X2, Reg::X0, Reg::X1);
        self.emit_store_gc_cell_reg(gc.heap_end, Reg::X2);
        // free_region_head = 0; committed_count = 1; budget = initial.
        self.emit_store_gc_cell_imm(gc.free_region_head, 0);
        self.emit_store_gc_cell_imm(gc.committed_count, 1);
        self.emit_store_gc_cell_imm(
            gc.budget_regions,
            crate::gc_layout::GC_INITIAL_BUDGET_REGIONS,
        );
        // mmap(NULL, GC_TABLES_BYTES, ...) for the shadow stack + worklist.
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm
            .mov_imm64(Reg::X1, crate::gc_layout::GC_TABLES_BYTES);
        self.asm.mov_imm64(Reg::X2, PROT_READ_WRITE);
        self.asm.mov_imm64(Reg::X3, MMAP_ANON_PRIVATE);
        self.asm.mov_imm64(Reg::X4, u64::MAX);
        self.asm.mov_imm64(Reg::X5, 0);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_MMAP));
        self.asm.svc_0x80();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic gc: mmap failed\n");
        // shadow_stack = tables base; mark_worklist = base + SHADOW_LEN*8.
        self.emit_store_gc_cell_reg(gc.shadow_stack, Reg::X0);
        self.asm
            .mov_imm64(Reg::X1, (crate::gc_layout::GC_SHADOW_STACK_LEN * 8) as u64);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.emit_store_gc_cell_reg(gc.mark_worklist, Reg::X0);
    }

    /// M7 (infra): seed the callee-saved colour registers (X24 strip mask,
    /// X25 good colour, X26 bad-colour test mask) and the colour/mark
    /// cells -- the AArch64 mirror of `emit_initialize_color_registers`.
    /// X25/X26 cache the cells; MarkStart reloads them each cycle.
    ///
    /// With the moving collector (M9) Idle and Relocate use good = R and
    /// bad = M0|M1: a reference still carrying a mark colour may point at a
    /// ghost, so it is "bad" and its next load slow-paths and follows the
    /// forwarding word. The non-moving scheme keeps the last mark colour
    /// good instead, so Idle loads stay on the fast path.
    fn emit_gc_init_colors(&mut self, gc: &GcState, evac_off: bool) {
        self.asm
            .mov_imm64(Reg::X24, crate::gc_layout::GC_COLOR_STRIP);
        // --gc-poison makes every colour except the current good one bad, so
        // any reference read without the barrier -- or stored without being
        // coloured -- faults or slow-paths immediately. It is the coverage
        // canary for the two barriers.
        let good = match (self.gc_poison, evac_off) {
            (true, true) => crate::gc_layout::GC_COLOR_M1,
            (true, false) => crate::gc_layout::GC_COLOR_R,
            (false, true) => crate::gc_layout::GC_COLOR_M0,
            (false, false) => crate::gc_layout::GC_COLOR_R,
        };
        let bad = if self.gc_poison {
            crate::gc_layout::GC_COLOR_MASK
        } else if evac_off {
            crate::gc_layout::GC_COLOR_BAD_MASK
        } else {
            crate::gc_layout::GC_COLOR_M0 | crate::gc_layout::GC_COLOR_M1
        };
        self.emit_store_gc_cell_imm(gc.good_color, good);
        self.emit_store_gc_cell_imm(gc.bad_mask, bad);
        let PortDataAddr::Bss(good) = gc.good_color else {
            unreachable!("GC cells live in __bss");
        };
        self.asm.load_data_address(Reg::X10, good);
        self.asm.ldr_imm(Reg::X25, Reg::X10, 0);
        let PortDataAddr::Bss(bad) = gc.bad_mask else {
            unreachable!("GC cells live in __bss");
        };
        self.asm.load_data_address(Reg::X10, bad);
        self.asm.ldr_imm(Reg::X26, Reg::X10, 0);
        // Header-mark parity (nonzero so the first mark isn't a no-op) and
        // the initial mark colour.
        self.emit_store_gc_cell_imm(gc.header_mark, crate::gc_layout::GC_HMARK1);
        self.emit_store_gc_cell_imm(gc.mark_color, crate::gc_layout::GC_COLOR_M1);
    }

    /// `--gc-log`: write one `label=<value>` field of GC statistics to
    /// stderr, reading the counter out of its `__bss` cell.
    fn emit_gc_log_field(&mut self, label: &[u8], cell: PortDataAddr) {
        self.asm.emit_write_rodata(STDERR_FD, label);
        let PortDataAddr::Bss(dl) = cell else {
            unreachable!("GC cells live in __bss");
        };
        self.asm.load_data_address(Reg::X0, dl);
        self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
        // Render the value with the shared decimal formatter (which writes
        // into a 32-byte stack buffer and leaves the first digit in x1 and
        // the buffer end in x2).
        self.asm.sub_sp_imm(32);
        self.asm.emit_int_digits(false);
        self.asm.add_reg_sp_imm(Reg::X2, 32);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.asm.mov_imm64(Reg::X0, STDERR_FD);
        self.asm.mov_imm64(Reg::X16, u64::from(SYS_WRITE));
        self.asm.svc_0x80();
        self.asm.add_sp_imm(32);
    }

    /// `--gc-log`: the one-line statistics report, written to stderr just
    /// before a normal exit. `collections` proving non-zero is what shows
    /// the collector actually ran, which is how the stress corpus asserts
    /// it is doing work rather than silently never collecting.
    fn emit_gc_log_report(&mut self, gc: &GcState) {
        self.emit_gc_log_field(b"gc: collections=", gc.collect_counter);
        self.emit_gc_log_field(b" allocs=", gc.alloc_count);
        self.emit_gc_log_field(b" bytes=", gc.bytes_allocated);
        self.emit_gc_log_field(b" committed=", gc.committed_count);
        self.emit_gc_log_field(b" relocated=", gc.relocated_count);
        self.emit_gc_log_field(b" stw_fallbacks=", gc.stw_fallbacks);
        self.emit_gc_log_field(b" max_pause_ns=", gc.pause_max_ns);
        self.emit_gc_log_field(b" total_pause_ns=", gc.pause_total_ns);
        self.asm.emit_write_rodata(STDERR_FD, b"\n");
    }

    /// Reserve all GC cells (single qwords + the three region arrays) in
    /// `__DATA,__bss`, intern the diagnostic strings, and create the
    /// subroutine labels.
    fn reserve_gc_state(&mut self) -> GcState {
        const REGIONS: usize = crate::gc_layout::GC_RESERVE_REGIONS as usize;
        // Shared with the mutator's root pushes (whichever side runs first
        // reserves them), so both address the same two cells.
        let (shadow_stack_cell, shadow_stack_top_cell) = self.shadow_cells();
        let mut cell = || PortDataAddr::Bss(self.asm.reserve_data_cells(1));
        let heap_base = cell();
        let heap_top = cell();
        let heap_end = cell();
        let free_region_head = cell();
        let mark_worklist = cell();
        let mark_worklist_top = cell();
        let trace_cursor = cell();
        let trace_end = cell();
        let shadow_stack = PortDataAddr::Bss(shadow_stack_cell);
        let shadow_stack_top = PortDataAddr::Bss(shadow_stack_top_cell);
        let region_base = cell();
        let committed_count = cell();
        let budget_regions = cell();
        let phase = cell();
        let good_color = cell();
        let bad_mask = cell();
        let bytes_since_cycle = cell();
        let bytes_since_quantum = cell();
        let stw_fallback_pending = cell();
        let stw_fallbacks = cell();
        let header_mark = cell();
        let mark_color = cell();
        let evac_region_base = cell();
        let evac_top = cell();
        let evac_end = cell();
        let reloc_scan_idx = cell();
        let reloc_block = cell();
        let relocated_count = cell();
        let collect_counter = cell();
        let alloc_count = cell();
        let bytes_allocated = cell();
        let pause_max_ns = cell();
        let pause_total_ns = cell();
        let pause_start_ns = cell();
        let region_top = PortDataAddr::Bss(self.asm.reserve_data_cells(REGIONS));
        let region_live = PortDataAddr::Bss(self.asm.reserve_data_cells(REGIONS));
        let region_fromspace = PortDataAddr::Bss(self.asm.reserve_data_cells(REGIONS));

        let mut string = |bytes: &[u8]| {
            (
                PortDataAddr::Rodata(self.asm.intern_rodata(bytes)),
                bytes.len(),
            )
        };
        let oom = string(b"klassic gc: out of memory\n");
        let worklist_overflow = string(b"klassic gc: mark worklist overflow\n");
        let bounds_error_text = string(b"klassic gc: index out of bounds\n");
        let evac_exhausted = string(b"klassic gc: evacuation exhausted the heap reservation\n");
        let evac_oversized = string(b"klassic gc: evacuation object exceeds a region\n");
        // Share one label with the mutator's barriered reads (whichever
        // side runs first creates it) so their `bl` lands on this body.
        let l_load_barrier_slow = self.load_barrier_label();
        // Likewise shared with every mutator allocation site.
        let l_alloc = self.gc_alloc_entry_label();
        let l_deep_equal = self.gc_deep_equal_label();

        GcState {
            heap_base,
            heap_top,
            heap_end,
            free_region_head,
            mark_worklist,
            mark_worklist_top,
            trace_cursor,
            trace_end,
            shadow_stack,
            shadow_stack_top,
            region_base,
            committed_count,
            budget_regions,
            phase,
            good_color,
            bad_mask,
            bytes_since_cycle,
            bytes_since_quantum,
            stw_fallback_pending,
            stw_fallbacks,
            header_mark,
            mark_color,
            evac_region_base,
            evac_top,
            evac_end,
            reloc_scan_idx,
            reloc_block,
            relocated_count,
            collect_counter,
            alloc_count,
            bytes_allocated,
            pause_max_ns,
            pause_total_ns,
            pause_start_ns,
            region_top,
            region_live,
            region_fromspace,
            oom,
            worklist_overflow,
            bounds_error_text,
            evac_exhausted,
            evac_oversized,
            l_alloc,
            l_collect: self.asm.new_label(),
            l_mark_roots: self.asm.new_label(),
            l_trace: self.asm.new_label(),
            l_sweep: self.asm.new_label(),
            l_clear_all_marks: self.asm.new_label(),
            l_stw_mark_complete: self.asm.new_label(),
            l_drain: self.asm.new_label(),
            l_evacuate: self.asm.new_label(),
            l_acquire_evac_region: self.asm.new_label(),
            l_relocate_start: self.asm.new_label(),
            l_relocate_quantum: self.asm.new_label(),
            l_relocate_finish: self.asm.new_label(),
            l_free_ghost_regions: self.asm.new_label(),
            l_relocate_fix_roots: self.asm.new_label(),
            l_mark_start: self.asm.new_label(),
            l_mark_end: self.asm.new_label(),
            l_mark_visit: self.asm.new_label(),
            l_store_pointer: self.gc_store_pointer_entry(),
            l_deep_equal,
            l_load_barrier_slow,
            l_acquire_region: self.asm.new_label(),
            l_alloc_large: self.asm.new_label(),
            l_grow_budget: self.asm.new_label(),
            l_bounds_error: self.asm.new_label(),
        }
    }

    /// Emit the shared GC runtime routines into the code buffer.
    /// Pause timestamps use libSystem's monotonic clock when logging is enabled.
    /// The routines are emitted after the program body and reached by GC calls.
    fn emit_gc_runtime(&mut self, gc: &GcState) {
        use portable_asm as pa;
        let asm = &mut self.asm;
        let evac_off = GC_EVAC_OFF;
        let poison = self.gc_poison;
        let timing = self.gc_log;
        let scan = pa::MarkScanCells {
            top: gc.mark_worklist_top,
            cursor: gc.trace_cursor,
            end: gc.trace_end,
        };
        let stderr_fd = 2u64;
        let tables = pa::RegionTables {
            heap_base: gc.heap_base,
            heap_top: gc.heap_top,
            region_base: gc.region_base,
            region_top: gc.region_top,
            committed_count: gc.committed_count,
            region_fromspace: gc.region_fromspace,
        };
        let pause = pa::PauseCells {
            start_ns: gc.pause_start_ns,
            total_ns: gc.pause_total_ns,
            max_ns: gc.pause_max_ns,
        };

        pa::emit_gc_mark_visit(
            asm,
            gc.l_mark_visit,
            pa::MarkWorklist {
                header_mark: gc.header_mark,
                worklist: gc.mark_worklist,
                worklist_top: gc.mark_worklist_top,
                stw_fallback_pending: gc.stw_fallback_pending,
            },
        );
        pa::emit_gc_store_pointer(asm, gc.l_store_pointer, gc.phase, gc.l_mark_visit);
        pa::emit_gc_deep_equal(asm, gc.l_deep_equal);
        pa::emit_gc_load_barrier_slow(
            asm,
            gc.l_load_barrier_slow,
            gc.phase,
            gc.region_base,
            gc.region_fromspace,
            gc.l_evacuate,
            gc.l_mark_visit,
        );
        pa::emit_gc_alloc(
            asm,
            gc.l_alloc,
            pa::AllocCells {
                phase: gc.phase,
                bytes_since_cycle: gc.bytes_since_cycle,
                budget_regions: gc.budget_regions,
                bytes_since_quantum: gc.bytes_since_quantum,
                mark_scan: scan,
                header_mark: gc.header_mark,
                alloc_count: gc.alloc_count,
                bytes_allocated: gc.bytes_allocated,
                heap_top: gc.heap_top,
                heap_end: gc.heap_end,
                oom_text: gc.oom.0,
            },
            pa::AllocTargets {
                mark_start: gc.l_mark_start,
                trace: gc.l_trace,
                mark_end: gc.l_mark_end,
                relocate_quantum: gc.l_relocate_quantum,
                collect: gc.l_collect,
                grow_budget: gc.l_grow_budget,
                acquire_region: gc.l_acquire_region,
                alloc_large: gc.l_alloc_large,
            },
            pa::AllocFlags {
                stress: self.gc_stress,
                // Counting allocations and bytes is what makes the exit
                // report's `allocs=` / `bytes=` fields meaningful.
                log: self.gc_log,
            },
            gc.oom.1,
            stderr_fd,
        );
        pa::emit_gc_collect(
            asm,
            gc.l_collect,
            timing,
            pause,
            gc.phase,
            pa::CollectTargets {
                stw_mark_complete: gc.l_stw_mark_complete,
                free_ghost_regions: gc.l_free_ghost_regions,
                sweep: gc.l_sweep,
                relocate_quantum: gc.l_relocate_quantum,
                mark_end: gc.l_mark_end,
            },
        );
        pa::emit_gc_mark_roots(
            asm,
            gc.l_mark_roots,
            gc.shadow_stack,
            gc.shadow_stack_top,
            gc.l_mark_visit,
        );
        pa::emit_gc_trace(asm, gc.l_trace, scan, gc.mark_worklist, gc.l_mark_visit);
        pa::emit_gc_sweep(
            asm,
            gc.l_sweep,
            tables,
            gc.collect_counter,
            gc.free_region_head,
            gc.header_mark,
            gc.region_live,
        );
        pa::emit_gc_clear_all_marks(asm, gc.l_clear_all_marks, tables);
        pa::emit_gc_stw_mark_complete(
            asm,
            gc.l_stw_mark_complete,
            pa::StwMarkTargets {
                clear_all_marks: gc.l_clear_all_marks,
                mark_roots: gc.l_mark_roots,
                drain: gc.l_drain,
            },
            gc.stw_fallback_pending,
            scan,
            gc.worklist_overflow.0,
            gc.worklist_overflow.1,
        );
        pa::emit_gc_drain(asm, gc.l_drain, gc.l_trace, scan);
        pa::emit_gc_evacuate(
            asm,
            gc.l_evacuate,
            pa::EvacBumpCells {
                evac_top: gc.evac_top,
                evac_end: gc.evac_end,
                relocated_count: gc.relocated_count,
            },
            gc.l_acquire_evac_region,
            gc.evac_oversized.0,
            gc.evac_oversized.1,
            stderr_fd,
        );
        pa::emit_gc_acquire_evac_region(
            asm,
            gc.l_acquire_evac_region,
            pa::EvacRegionCells {
                evac_region_base: gc.evac_region_base,
                evac_top: gc.evac_top,
                evac_end: gc.evac_end,
                region_base: gc.region_base,
                region_top: gc.region_top,
                committed_count: gc.committed_count,
                free_region_head: gc.free_region_head,
            },
            gc.evac_exhausted.0,
            gc.evac_exhausted.1,
            stderr_fd,
        );
        pa::emit_gc_relocate_start(
            asm,
            gc.l_relocate_start,
            pa::RelocateStartCells {
                good_color: gc.good_color,
                bad_mask: gc.bad_mask,
                free_region_head: gc.free_region_head,
                budget_regions: gc.budget_regions,
                committed_count: gc.committed_count,
                heap_base: gc.heap_base,
                region_base: gc.region_base,
                region_top: gc.region_top,
                region_live: gc.region_live,
                region_fromspace: gc.region_fromspace,
                evac_region_base: gc.evac_region_base,
                evac_top: gc.evac_top,
                evac_end: gc.evac_end,
                reloc_scan_idx: gc.reloc_scan_idx,
                reloc_block: gc.reloc_block,
                bytes_since_quantum: gc.bytes_since_quantum,
                phase: gc.phase,
                bytes_since_cycle: gc.bytes_since_cycle,
            },
            gc.l_relocate_fix_roots,
            evac_off,
            poison,
        );
        pa::emit_gc_relocate_quantum(
            asm,
            gc.l_relocate_quantum,
            tables,
            pa::RelocQuantumCells {
                reloc_scan_idx: gc.reloc_scan_idx,
                reloc_block: gc.reloc_block,
                header_mark: gc.header_mark,
            },
            gc.l_evacuate,
            gc.l_relocate_finish,
        );
        pa::emit_gc_relocate_finish(
            asm,
            gc.l_relocate_finish,
            tables,
            gc.evac_region_base,
            gc.evac_top,
            gc.phase,
            gc.bytes_since_cycle,
        );
        pa::emit_gc_free_ghost_regions(
            asm,
            gc.l_free_ghost_regions,
            tables,
            gc.free_region_head,
            gc.region_live,
        );
        pa::emit_gc_relocate_fix_roots(
            asm,
            gc.l_relocate_fix_roots,
            gc.shadow_stack,
            gc.shadow_stack_top,
            gc.region_base,
            gc.region_fromspace,
            gc.l_evacuate,
        );
        pa::emit_gc_mark_start(
            asm,
            gc.l_mark_start,
            timing,
            pause,
            pa::MarkStartCells {
                header_mark: gc.header_mark,
                good_color: gc.good_color,
                bad_mask: gc.bad_mask,
                mark_color: gc.mark_color,
                scan,
                phase: gc.phase,
            },
            gc.l_mark_roots,
            pa::MarkColorMode { evac_off, poison },
        );
        pa::emit_gc_mark_end(
            asm,
            gc.l_mark_end,
            timing,
            pause,
            pa::MarkEndTargets {
                drain: gc.l_drain,
                stw_mark_complete: gc.l_stw_mark_complete,
                free_ghost_regions: gc.l_free_ghost_regions,
                sweep: gc.l_sweep,
                relocate_start: gc.l_relocate_start,
            },
            gc.stw_fallback_pending,
            gc.stw_fallbacks,
        );
        pa::emit_gc_acquire_region(
            asm,
            gc.l_acquire_region,
            tables,
            gc.free_region_head,
            gc.budget_regions,
            gc.heap_end,
        );
        pa::emit_gc_alloc_large(
            asm,
            gc.l_alloc_large,
            tables,
            gc.budget_regions,
            gc.free_region_head,
        );
        pa::emit_gc_grow_budget(asm, gc.l_grow_budget, gc.committed_count, gc.budget_regions);
        pa::emit_gc_bounds_error(
            asm,
            gc.l_bounds_error,
            gc.bounds_error_text.0,
            gc.bounds_error_text.1,
        );
    }
}

#[allow(clippy::too_many_arguments)]
pub(crate) fn emit_macho_program(
    expr: &Expr,
    lowered_enums: std::collections::HashSet<String>,
    lowered_enum_table: LoweredEnumTable,
    config: crate::NativeCompilerConfig,
) -> Result<Vec<u8>, Diagnostic> {
    let mut emitter = Emitter {
        lowered_enums,
        lowered_enum_table,
        gc_log: config.gc_log || config.gc_log_json || config.gc_pause_samples,
        gc_log_json: config.gc_log_json,
        gc_verify: config.gc_verify,
        gc_pause_samples: config.gc_pause_samples,
        gc_stress: config.gc_stress,
        gc_pre_touch: config.gc_pre_touch,
        gc_epoch_stress: config.gc_epoch_stress,
        gc_geometry: crate::gc_codegen::production::HeapGeometry::for_config(&config)
            .map_err(|message| Diagnostic::compile(Span::new(0, 0), message))?,
        gc_poison: config.gc_poison,
        box_mutable_captures: config.gc_generational
            && crate::expr_references_any_name(expr, &HashSet::from(["thread".to_owned()])),
        ..Emitter::default()
    };
    emitter.scopes.push(HashMap::new());
    emitter.lambda_bindings.push(HashMap::new());
    emitter.dict_bindings.push(HashMap::new());
    emitter.alias_bindings.push(HashMap::new());
    emitter.cell_scope_bases.push(0);
    emitter.scope_root_counts.push(0);
    collect_records(expr, &mut emitter);
    collect_functions(expr, &mut emitter);

    // dyld calls the LC_MAIN entry as a plain AAPCS64 call:
    // x0=argc, x1=argv, x2=envp, x3=apple. Capture into callee-saved
    // registers before anything else can clobber x0-x2 (M16, issue
    // #538).
    emitter.asm.mov_reg(Reg::X21, Reg::X0);
    emitter.asm.mov_reg(Reg::X22, Reg::X1);
    emitter.asm.mov_reg(Reg::X23, Reg::X2);

    // M7 (infra): reserve the GC cells/labels and bring the region heap +
    // colour registers online at startup, before the bump heap is armed.
    // Allocations still bump below, so the collector stays inert -- this
    // only exercises the startup mmap/seeding path (validated live on
    // arm64 CI) ahead of the go-live flip. reserve_gc_state emits no code
    // (it only reserves __bss cells / rodata / labels), so calling it here
    // and emitting the routine bodies after main is unchanged.
    let gc = emitter.reserve_gc_state();
    if config.gc_generational {
        emitter.prepare_generational();
        emitter.emit_generational_startup();
    } else {
        emitter.emit_gc_init_heap(&gc);
        emitter.emit_gc_init_colors(&gc, GC_EVAC_OFF);
    }

    // Reserved now, sized once the program has been compiled -- see
    // `sub_sp_placeholder`.
    let frame_patch = emitter.asm.sub_sp_placeholder();
    emitter.asm.mov_fp_sp();

    emitter.statement(expr)?;
    // The queued `thread` bodies, in the order they were handed over. They run
    // inside the program's own frame, so anything they closed over is still
    // where they left it.
    for (index, span) in std::mem::take(&mut emitter.queued_threads) {
        emitter.emit_inline_lambda_call(index, &[], span)?;
    }
    emitter.emit_gen_thread_join();
    let frame_size = emitter.max_local_offset.div_ceil(16) * 16;
    if frame_size >= 4096 {
        return Err(unsupported(expr.span(), "this many local variables"));
    }
    emitter.asm.patch_sub_sp(frame_patch, frame_size);
    if emitter.gc_log && config.gc_generational {
        emitter.emit_generational_log_report();
    } else if config.gc_log {
        emitter.emit_gc_log_report(&gc);
    } else if config.gc_verify && config.gc_generational {
        emitter.emit_generational_verify();
    }
    emitter.asm.emit_exit(0);

    // Emit reached functions; their bodies may reach more.
    let mut emitted = vec![false; emitter.functions.len()];
    loop {
        if let Some(thread) = emitter.spawned_threads.pop() {
            let saved_offset = emitter.next_local_offset;
            let saved_max = emitter.max_local_offset;
            let saved_boxes =
                std::mem::replace(&mut emitter.boxed_mutable_slots, thread.boxed_slots);
            let saved_matched = std::mem::take(&mut emitter.matched_enum_slots);
            let saved_cells = std::mem::replace(&mut emitter.cell_slots, thread.cell_slots);
            let saved_temps = std::mem::take(&mut emitter.temp_cells);
            emitter.next_local_offset = thread.frame_bytes;
            emitter.max_local_offset = thread.frame_bytes;
            emitter.asm.bind(thread.entry);
            emitter.asm.push_frame_record();
            // A thread frame mirrors the frame its lambda was written in.
            let saved_frame = std::mem::replace(
                &mut emitter.frame_id,
                emitter.lambda_envs[thread.lambda].frame,
            );
            emitter.emit_inline_lambda_call(thread.lambda, &[], thread.span)?;
            emitter.frame_id = saved_frame;
            emitter.emit_pop_cells(emitter.cell_slots.len());
            emitter.asm.pop_frame_record();
            emitter.asm.ret();
            if emitter.max_local_offset >= 4096 {
                return Err(unsupported(thread.span, "this many thread-frame locals"));
            }
            emitter.next_local_offset = saved_offset;
            emitter.max_local_offset = saved_max;
            emitter.boxed_mutable_slots = saved_boxes;
            emitter.matched_enum_slots = saved_matched;
            emitter.cell_slots = saved_cells;
            emitter.temp_cells = saved_temps;
            continue;
        }
        let Some(index) = emitter.pending.pop() else {
            break;
        };
        // Emitting a body can *add* functions: a generic def reached from
        // here gets a fresh specialisation per argument-type tuple, appended
        // to `functions` and queued. So the seen-set has to grow with the
        // list rather than being sized once up front.
        if emitted.len() < emitter.functions.len() {
            emitted.resize(emitter.functions.len(), false);
        }
        if !emitted[index] {
            emitted[index] = true;
            emitter.emit_function(index)?;
        }
    }
    // Set helpers before heap-grow: the reverse routine allocates, so
    // it can be what first references the heap-grow routine.
    if let Some(label) = emitter.member_scalar_label {
        emitter.emit_member_scalar_routine(label);
    }
    if let Some((entry, _)) = emitter.double_format {
        crate::double_format::emit(&mut emitter.asm, entry, Precision::Double);
    }
    if let Some(entry) = emitter.float32_format {
        crate::double_format::emit(&mut emitter.asm, entry, Precision::Single);
    }
    if let Some(label) = emitter.integer_overflow_label {
        emitter.asm.bind(label);
        emitter.emit_fatal_output(b"klassic: integer overflow\n");
    }
    if let Some(label) = emitter.member_string_label {
        emitter.emit_member_string_routine(label);
    }
    if let Some(label) = emitter.member_deep_label {
        emitter.emit_member_deep_routine(label);
    }
    if let Some(label) = emitter.list_reverse_label {
        emitter.emit_list_reverse_routine(label);
    }
    // The shadow-stack helpers the mutator's root pushes call. Under
    // `--gc=generational` every root is a RootCell and nothing walks a
    // shadow stack, so a push there would silently unroot its slot.
    if emitter.gc_gen.is_some()
        && (emitter.shadow_push_label.is_some() || emitter.shadow_pop_label.is_some())
    {
        return Err(Diagnostic::compile(
            Span::new(0, 0),
            "internal error: a generational root was emitted as a shadow-stack slot",
        ));
    }
    if let Some(label) = emitter.shadow_push_label {
        emitter.emit_shadow_push_routine(label);
    }
    if let Some(label) = emitter.shadow_pop_label {
        emitter.emit_shadow_pop_routine(label);
    }

    // Emit the shared runtime and this backend's allocation/barrier wrappers.
    if config.gc_generational {
        emitter.emit_generational_runtime();
    } else {
        emitter.emit_gc_runtime(&gc);
    }
    // The two wrappers that save this backend's live registers around the
    // routines above, so no call site carries a list of its own.
    emitter.emit_gc_call_trampolines();

    emitter.asm.finish();
    // Writable GC cells and any libSystem imports share the signed image's
    // __DATA mapping, with BSS kept separate from file-backed binding slots.
    let bss_len = emitter.asm.bss_len as u64;
    Ok(macho::write_executable(
        emitter.asm.code,
        emitter.asm.rodata,
        &emitter.asm.fixups,
        "klassic",
        bss_len,
        &emitter.asm.imports,
    ))
}

#[cfg(test)]
pub(super) fn gc_clock_test_image() -> Vec<u8> {
    let mut asm = Assembler::default();
    let sample = asm.new_label();
    let not_first = asm.new_label();
    let failed = asm.new_label();
    asm.mov_imm64(Reg::X19, 10000);
    asm.mov_imm64(Reg::X20, 0);
    asm.mov_imm64(Reg::X21, 0);
    asm.bind(sample);
    asm.emit_gc_monotonic_ns();
    asm.cmp_reg(Reg::X0, Reg::X20);
    asm.branch(failed, BranchKind::Conditional(Cond::Cc));
    asm.mov_imm64(Reg::X1, 10000);
    asm.cmp_reg(Reg::X19, Reg::X1);
    asm.branch(not_first, BranchKind::Conditional(Cond::Ne));
    asm.mov_reg(Reg::X21, Reg::X0);
    asm.bind(not_first);
    asm.mov_reg(Reg::X20, Reg::X0);
    asm.mov_imm64(Reg::X1, 1);
    asm.sub_reg(Reg::X19, Reg::X19, Reg::X1);
    asm.branch(sample, BranchKind::CompareNonZero(Reg::X19));
    asm.cmp_reg(Reg::X20, Reg::X21);
    asm.branch(failed, BranchKind::Conditional(Cond::Ls));
    asm.mov_imm64(Reg::X0, 0);
    asm.mov_imm64(Reg::X16, SYS_EXIT as u64);
    asm.svc_0x80();
    asm.bind(failed);
    asm.mov_imm64(Reg::X0, 1);
    asm.mov_imm64(Reg::X16, SYS_EXIT as u64);
    asm.svc_0x80();
    asm.finish();
    macho::write_executable(
        asm.code,
        asm.rodata,
        &asm.fixups,
        "klassic-clock-test",
        0,
        &asm.imports,
    )
}

/// Relocatable metadata helpers for the native conformance owner. ADR replaces
/// each page-relative GOT address pair, so the payload works at any load base.
#[cfg(test)]
pub(super) fn gc_metadata_test_payload() -> (Vec<u8>, [usize; 8]) {
    let mut asm = Assembler::default();
    gc_macos::emit_metadata_map(&mut asm);
    let unmap = asm.code.len();
    gc_macos::emit_metadata_unmap(&mut asm);
    let roots_prepare = asm.code.len();
    gc_macos::emit_roots_prepare(&mut asm);
    let roots_dispose = asm.code.len();
    gc_macos::emit_roots_dispose(&mut asm);
    let builtin_registry_prepare = asm.code.len();
    gc_macos::emit_builtin_registry_prepare(&mut asm);
    let startup_prepare = asm.code.len();
    gc_macos::emit_startup_prepare(&mut asm);
    asm.finish();
    assert_eq!(
        asm.imports,
        [macho::ImportSymbol::Mmap, macho::ImportSymbol::Munmap]
    );
    let got = asm.code.len().next_multiple_of(8);
    asm.code.resize(got + 16, 0);
    for fixup in &asm.fixups {
        assert_eq!(fixup.section, FixupSection::Imports);
        assert_eq!(fixup.add_offset, fixup.adrp_offset + 4);
        let delta = i32::try_from(got + fixup.data_offset).unwrap()
            - i32::try_from(fixup.adrp_offset).unwrap();
        assert!((-0x100000..0x100000).contains(&delta));
        let imm = delta as u32 & 0x1f_ffff;
        let adr = 0x1000_0010 | ((imm & 3) << 29) | ((imm >> 2) << 5);
        asm.code[fixup.adrp_offset..fixup.adrp_offset + 4].copy_from_slice(&adr.to_le_bytes());
        asm.code[fixup.add_offset..fixup.add_offset + 4]
            .copy_from_slice(&0xd503_201f_u32.to_le_bytes());
    }
    (
        asm.code,
        [
            0,
            unmap,
            got,
            got + 8,
            roots_prepare,
            roots_dispose,
            builtin_registry_prepare,
            startup_prepare,
        ],
    )
}

#[cfg(test)]
pub(super) fn gc_atomic_test_code(operation: crate::gc_atomic_tests::Operation) -> Vec<u8> {
    let mut asm = Assembler::default();
    // Normalize the AAPCS64 parameters into the portable operation registers.
    asm.mov_reg(Reg::X5, Reg::X0); // address: V7
    asm.mov_reg(Reg::X4, Reg::X1); // argument: V6
    crate::gc_atomic_tests::emit_body(&mut asm, operation);
    asm.ret();
    asm.finish();
    asm.code
}

/// The load fast path alone (`Assembler::emit_field_load_fast`), followed
/// by the bodies of its two call targets: the code, the hit range, and the
/// offsets of the slow and check targets.
#[cfg(test)]
pub(super) fn gc_load_fast_test_code(
    load_bad: u32,
    heap_base: u32,
    verify: bool,
) -> (Vec<u8>, std::ops::Range<usize>, usize, usize) {
    let mut asm = Assembler::default();
    let slow = asm.new_label();
    let check = asm.new_label();
    let hit = asm.emit_field_load_fast(load_bad, heap_base, slow, verify.then_some(check));
    asm.ret();
    let slow_at = asm.code.len();
    asm.bind(slow);
    asm.ret();
    let check_at = asm.code.len();
    asm.bind(check);
    asm.ret();
    asm.finish();
    (asm.code, hit, slow_at, check_at)
}

/// The store fast path alone (`Assembler::emit_field_store_fast`),
/// followed by the bodies of its two call targets: the code, the hit
/// range, and the offsets of the slow and check targets.
#[cfg(test)]
pub(super) fn gc_store_fast_test_code(
    store_bad: u32,
    heap_base: u32,
    field_color: u32,
    page_metadata: u32,
    heap_pages: u32,
    verify: bool,
) -> (Vec<u8>, std::ops::Range<usize>, usize, usize) {
    let mut asm = Assembler::default();
    let slow = asm.new_label();
    let check = asm.new_label();
    let hit = asm.emit_field_store_fast(
        store_bad,
        heap_base,
        field_color,
        page_metadata,
        heap_pages,
        slow,
        verify.then_some(check),
    );
    asm.ret();
    let slow_at = asm.code.len();
    asm.bind(slow);
    asm.ret();
    let check_at = asm.code.len();
    asm.bind(check);
    asm.ret();
    asm.finish();
    (asm.code, hit, slow_at, check_at)
}

#[cfg(test)]
#[path = "gc_native_frame_arm_fixture.rs"]
pub(crate) mod native_frame_fixture;

#[cfg(test)]
mod tests {
    use super::*;

    fn words(asm: &Assembler) -> Vec<u32> {
        asm.code
            .as_chunks::<4>()
            .0
            .iter()
            .map(|chunk| u32::from_le_bytes(*chunk))
            .collect()
    }

    #[test]
    fn gc_allocation_size_lowering_fixtures() {
        // These are compiler-internal intrinsics, introduced after typecheck.
        // Exercise the actual lowering with ASTs, not user-visible builtins.
        let export =
            std::env::var_os("KLASSIC_ARM_ALLOCATION_FIXTURES").map(std::path::PathBuf::from);
        let directory = export.clone().unwrap_or_else(|| {
            std::env::temp_dir().join(format!(
                "klassic-arm-allocation-{}-{}",
                std::process::id(),
                std::time::SystemTime::now()
                    .duration_since(std::time::UNIX_EPOCH)
                    .unwrap()
                    .as_nanos()
            ))
        });
        std::fs::create_dir_all(&directory).unwrap();
        let mut manifest = String::new();
        for (name, maximum) in [
            ("__gc_alloc", crate::gc_layout::GC_MAX_PAYLOAD_SIZE),
            ("__gc_record", crate::gc_layout::GC_MAX_POINTER_SLOT_COUNT),
        ] {
            for count in [
                -1,
                i64::MIN,
                0,
                1,
                7,
                8,
                9,
                17,
                maximum as i64 + 1,
                i64::MAX,
            ] {
                let span = Span::new(0, 0);
                let expr = crate::en_call(name, vec![crate::en_int(count, span)], span);
                let image = emit_macho_program(
                    &expr,
                    Default::default(),
                    Default::default(),
                    crate::NativeCompilerConfig::default(),
                )
                .unwrap();
                let filename = format!("{name}_{count}.macho");
                let path = directory.join(&filename);
                std::fs::write(&path, image).unwrap();
                let (status, message) = if count < 0 {
                    (1, "expects a non-negative integer index")
                } else if count as u64 > maximum {
                    (1, "allocation size overflow")
                } else {
                    (0, "")
                };
                manifest.push_str(&format!("{filename}\t{status}\t{message}\n"));
                #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
                {
                    use std::os::unix::fs::PermissionsExt;
                    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o700))
                        .unwrap();
                    let output = std::process::Command::new(&path).output().unwrap();
                    assert_eq!(output.status.code(), Some(status), "{filename}");
                    assert!(
                        String::from_utf8_lossy(&output.stderr).contains(message),
                        "{filename}"
                    );
                }
            }
        }
        std::fs::write(directory.join("cases.tsv"), manifest).unwrap();
        if export.is_none() {
            std::fs::remove_dir_all(directory).unwrap();
        }
    }

    #[test]
    fn gc_atomic_arm_acquire_release_and_fence_encodings() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_load_acquire(P::V0, P::V7);
        asm.atomic_store_release(P::V7, P::V2);
        asm.atomic_fence();
        assert_eq!(words(&asm), [0xc8df_fca0, 0xc89f_fca2, 0xd503_3bbf]);
    }

    #[test]
    fn gc_atomic_arm_strong_cas_exclusive_retry_and_mismatch() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_compare_exchange(P::V7, P::V2);
        asm.finish();
        // LLVM MC 15 independently assembled the fixed instruction sequence.
        assert_eq!(
            words(&asm),
            [
                0xaa00_03ec,
                0xc85f_fca0,
                0xeb0c_001f,
                0x5400_0081,
                0xc80b_fca2,
                0xb5ff_ff8b,
                0x1400_0002,
                0xd503_3f5f,
            ]
        );
    }

    #[test]
    fn gc_atomic_u32_arm_encodings_preserve_width() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_load_acquire_u32(P::V0, P::V7);
        asm.atomic_store_release_u32(P::V7, P::V2);
        asm.atomic_compare_exchange_u32(P::V7, P::V2);
        asm.finish();
        assert_eq!(
            words(&asm),
            [
                0x88df_fca0,
                0x889f_fca2,
                0x2a00_03ec,
                0x885f_fca0,
                0x6b0c_001f,
                0x5400_0081,
                0x880b_fca2,
                0xb5ff_ff8b,
                0x1400_0002,
                0xd503_3f5f,
            ]
        );
    }

    #[test]
    fn encodes_reference_instructions() {
        let mut asm = Assembler::default();
        asm.movz(Reg::X0, 1, 0);
        asm.movz(Reg::X16, 4, 0);
        asm.movk(Reg::X2, 0xbeef, 1);
        asm.svc_0x80();
        asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.sub_reg(Reg::X2, Reg::X3, Reg::X4);
        asm.mul_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.sdiv_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.udiv_reg(Reg::X4, Reg::X0, Reg::X3);
        asm.cmp_reg(Reg::X0, Reg::X1);
        asm.cset(Reg::X0, Cond::Lt);
        asm.mov_reg(Reg::X1, Reg::X0);
        asm.push(Reg::X0);
        asm.pop(Reg::X1);
        asm.store_local(Reg::X0, 16);
        asm.load_local(Reg::X2, 8);
        assert_eq!(
            words(&asm),
            vec![
                0xd280_0020, // movz x0, #1
                0xd280_0090, // movz x16, #4
                0xf2b7_dde2, // movk x2, #0xbeef, lsl #16
                0xd400_1001, // svc #0x80
                0x8b01_0000, // add x0, x0, x1
                0xcb04_0062, // sub x2, x3, x4
                0x9b01_7c00, // mul x0, x0, x1
                0x9ac1_0c00, // sdiv x0, x0, x1
                0x9ac3_0804, // udiv x4, x0, x3
                0xeb01_001f, // cmp x0, x1
                0x9a9f_a7e0, // cset x0, lt
                0xaa00_03e1, // mov x1, x0
                0xf81f_0fe0, // str x0, [sp, #-16]!
                0xf841_07e1, // ldr x1, [sp], #16
                0xf900_0ba0, // str x0, [x29, #16]
                0xf940_07a2, // ldr x2, [x29, #8]
            ]
        );
    }

    #[test]
    fn encodes_rounding_instructions() {
        let mut asm = Assembler::default();
        asm.frinta_d(0, 1);
        asm.frintp_d(2, 3);
        assert_eq!(
            words(&asm),
            vec![
                0x1e66_4020, // frinta d0, d1
                0x1e64_c062, // frintp d2, d3
            ]
        );
    }

    #[test]
    fn encodes_gc_port_instructions() {
        // Golden words generated with keystone-engine (ARM64) and
        // round-tripped through capstone; see the aarch64 GC port plan.
        // These primitives are inert until the PortableAsm impl (M4)
        // references them.
        let mut asm = Assembler::default();
        asm.and_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.orr_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.eor_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.tst_reg(Reg::X0, Reg::X1);
        asm.ldur(Reg::X0, Reg::X7, -16);
        asm.ldur(Reg::X0, Reg::X7, -8);
        asm.stur(Reg::X11, Reg::X10, -16);
        asm.ldur(Reg::X0, Reg::X7, 255);
        assert_eq!(
            words(&asm),
            vec![
                0x8a02_0020, // and x0, x1, x2
                0xaa02_0020, // orr x0, x1, x2
                0xca02_0020, // eor x0, x1, x2
                0xea01_001f, // tst x0, x1  (ands xzr, x0, x1)
                0xf85f_00e0, // ldur x0, [x7, #-16]
                0xf85f_80e0, // ldur x0, [x7, #-8]
                0xf81f_014b, // stur x11, [x10, #-16]
                0xf84f_f0e0, // ldur x0, [x7, #255]
            ]
        );
    }

    #[test]
    fn encodes_unsigned_conditional_branches() {
        // b.hi (Above) = cond 8, b.hs/b.cs (AboveOrEqual) = cond 2.
        let mut asm = Assembler::default();
        let target = asm.new_label();
        asm.branch(target, BranchKind::Conditional(Cond::Hi));
        asm.branch(target, BranchKind::Conditional(Cond::Hs));
        asm.bind(target);
        asm.finish();
        let w = words(&asm);
        // b.cond encodes cond in the low 4 bits; offset patched to +N words.
        assert_eq!(w[0] & 0xff00_001f, 0x5400_0008); // b.hi
        assert_eq!(w[1] & 0xff00_001f, 0x5400_0002); // b.hs
    }

    #[test]
    fn portable_gc_routines_emit_valid_aarch64() {
        // Emit whole architecture-independent GC routines through the
        // AArch64 PortableAsm impl and sanity-check the byte stream. Set
        // KLASSIC_AA_DUMP to a path to dump the code for capstone disasm.
        let mut asm = Assembler::default();

        let cc = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let br = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let grow = asm.new_label();
        crate::portable_asm::emit_gc_grow_budget(&mut asm, grow, cc, br);

        let bounds = asm.new_label();
        crate::portable_asm::emit_gc_bounds_error(&mut asm, bounds, PortDataAddr::Rodata(0), 32);

        let worklist_top = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let drain = asm.new_label();
        let trace = asm.new_label();
        asm.bind(trace); // a stand-in body so `finish` can resolve the call
        asm.ret();
        let scan = crate::portable_asm::MarkScanCells {
            top: worklist_top,
            cursor: PortDataAddr::Bss(asm.reserve_data_cells(1)),
            end: PortDataAddr::Bss(asm.reserve_data_cells(1)),
        };
        crate::portable_asm::emit_gc_drain(&mut asm, drain, trace, scan);

        // mark_roots exercises the rbp-relative frame slots ([x29,#-N]).
        let shadow = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let shadow_top = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let mark_visit = asm.new_label();
        asm.bind(mark_visit);
        asm.ret();
        let mark_roots = asm.new_label();
        crate::portable_asm::emit_gc_mark_roots(
            &mut asm, mark_roots, shadow, shadow_top, mark_visit,
        );

        // load_barrier_slow exercises the bit-test remap and the reserved
        // colour registers (x24/x25/x26) and the [base-16] header access.
        let phase = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let region_base = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let region_fromspace = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let evacuate = asm.new_label();
        asm.bind(evacuate);
        asm.ret();
        let lbs = asm.new_label();
        crate::portable_asm::emit_gc_load_barrier_slow(
            &mut asm,
            lbs,
            phase,
            region_base,
            region_fromspace,
            evacuate,
            mark_visit,
        );

        asm.finish();
        assert!(!asm.code.is_empty());
        assert_eq!(asm.code.len() % 4, 0, "every instruction is a 32-bit word");
        if let Ok(path) = std::env::var("KLASSIC_AA_DUMP") {
            std::fs::write(path, &asm.code).unwrap();
        }
    }

    #[test]
    fn branches_resolve_forward_and_backward() {
        let mut asm = Assembler::default();
        let back = asm.new_label();
        let forward = asm.new_label();
        asm.bind(back);
        asm.movz(Reg::X0, 0, 0);
        asm.branch(forward, BranchKind::CompareZero(Reg::X0));
        asm.branch(back, BranchKind::Unconditional);
        asm.bind(forward);
        asm.movz(Reg::X0, 1, 0);
        asm.finish();
        let words = words(&asm);
        // cbz x0, +2 words
        assert_eq!(words[1], 0xb400_0000 | (2 << 5));
        // b -2 words (back to offset 0 from offset 8)
        assert_eq!(words[2], 0x1400_0000 | (0x03ff_ffff & (-2i32 as u32)));
    }

    #[test]
    fn mov_imm64_skips_zero_halfwords() {
        let mut asm = Assembler::default();
        asm.mov_imm64(Reg::X2, 13);
        assert_eq!(words(&asm), vec![0xd280_01a2]); // movz x2, #13 only

        let mut asm = Assembler::default();
        asm.mov_imm64(Reg::X0, 0x1_0000);
        assert_eq!(
            words(&asm),
            vec![0xd280_0000, 0xf2a0_0020] // movz x0, #0 ; movk x0, #1, lsl #16
        );
    }

    #[test]
    fn write_sequence_records_one_fixup_per_string() {
        let mut asm = Assembler::default();
        asm.emit_write_rodata(STDOUT_FD, b"hello\n");
        asm.emit_write_rodata(STDOUT_FD, b"bye\n");
        assert_eq!(asm.fixups.len(), 2);
        assert_eq!(asm.fixups[0].data_offset, 0);
        assert_eq!(asm.fixups[1].data_offset, 6);
        assert_eq!(asm.rodata, b"hello\nbye\n");
        // Each fixup names an adrp immediately followed by its add.
        for fixup in &asm.fixups {
            assert_eq!(fixup.add_offset, fixup.adrp_offset + 4);
            let adrp = u32::from_le_bytes(
                asm.code[fixup.adrp_offset..fixup.adrp_offset + 4]
                    .try_into()
                    .unwrap(),
            );
            assert_eq!(adrp & 0x9f00_001f, 0x9000_0001); // adrp x1, 0
        }
    }
}
