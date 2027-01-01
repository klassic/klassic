//! The machine a code generator writes for: a register file, an instruction
//! set and an operating system, without saying which.
//!
//! The generator in `generator.rs` is generic over `Machine`. Registers,
//! conditions and branches have AArch64 names and AArch64 semantics, because
//! that is the machine they were first written for; an implementation maps
//! them onto its own. What an implementation has to keep:
//!
//! - Only `cmp_*`, `tst_reg`, `adds_reg`, `subs_reg`, `fcmp_d` and a system
//!   call set the condition flags for the generator to read. Other operations
//!   may destroy them, so the test follows the comparison directly; `cset`,
//!   branches, moves and loads in between must leave them alone.
//! - Each push uses PUSH_STRIDE bytes. The link save uses LINK_BYTES and a
//!   complete frame record (including the return address) always uses 16.
//! - No operation changes a register it was not given, except as documented.

use crate::NativeTarget;
use crate::cipher_instructions::CipherInstructions;
use crate::debug_info::DebugInfo;
use crate::foreign_abi::{Convention, ForeignArg, StructResult};
use crate::gc_codegen::production::{Data, Labels, MutatorHooks};
use crate::gc_options::GcOptions;
use crate::portable_asm::PortableAsm;
use crate::root_lifetimes::FlowLog;

/// The most a function's frame holds. All of it can be reached with one
/// instruction, and it stays well within the room that `check_stack` leaves.
pub(crate) const FRAME_LIMIT: u32 = 32 * 1024;

pub(crate) const STDOUT_FD: u64 = 1;
pub(crate) const STDERR_FD: u64 = 2;
/// AArch64 general-purpose registers used by the subset. The numeric
/// value is the register number in instruction encodings; 31 encodes
/// `xzr` or `sp` depending on position and is handled inside the
/// emission helpers rather than exposed here.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum Reg {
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
pub(crate) const ARG_REGS: [Reg; 8] = [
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
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum Cond {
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
    /// After `fcmp`: not strictly less, or unordered.
    Pl = 5,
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
    pub(crate) fn inverted_bits(self) -> u32 {
        (self as u32) ^ 1
    }

    /// What holds exactly when `self` does not.
    pub(crate) fn negated(self) -> Self {
        match self {
            Self::Eq => Self::Ne,
            Self::Ne => Self::Eq,
            Self::Hs => Self::Cc,
            Self::Cc => Self::Hs,
            Self::Mi => Self::Pl,
            Self::Pl => Self::Mi,
            Self::Hi => Self::Ls,
            Self::Ls => Self::Hi,
            Self::Ge => Self::Lt,
            Self::Lt => Self::Ge,
            Self::Gt => Self::Le,
            Self::Le => Self::Gt,
            Self::Vc => unreachable!("nothing asks for an overflow"),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct Label(pub(crate) u32);

impl Label {
    /// Where it is in a list of all labels.
    pub(crate) fn place(self) -> usize {
        self.0 as usize
    }
}

#[derive(Clone, Copy, serde::Serialize, serde::Deserialize)]
pub(crate) enum BranchKind {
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

impl BranchKind {
    /// Whether arm64 has only 19 bits for how far it goes.
    pub(crate) fn is_short(&self) -> bool {
        matches!(
            self,
            Self::Conditional(_) | Self::CompareZero(_) | Self::CompareNonZero(_)
        )
    }
}

/// An operating-system call. Arguments go in `x0..` in the order given.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum OsCall {
    /// (status)
    Exit,
    /// (fd, buffer, length) -> bytes read
    Read,
    /// (fd, bytes, length) -> bytes written
    Write,
    /// (path, flags, mode) -> fd; see `os_open_arguments`
    Open,
    /// (fd)
    Close,
    /// (path)
    Unlink,
    /// (path, 0), succeeding when the path exists
    Access,
    /// (path)
    Rmdir,
    /// (path, mode); see `os_mkdir_arguments`
    Mkdir,
    /// (path, flags, mode) -> directory; `os_open_arguments` for a listing
    OpenDirectory,
    /// (directory, buffer, length, position cell) -> bytes of records
    DirectoryEntries,
    /// (directory)
    CloseDirectory,
    /// (fd, new fd)
    Duplicate,
    /// (path, argument vector, environment)
    Execute,
    /// (path)
    ChangeDirectory,
    /// (poll records, their number, milliseconds) -> records with an event.
    /// Where there is a limit, a `struct timespec` of it stands before them.
    Poll,
    /// (resource, `struct rlimit` to fill in)
    Limit,
    /// (resource, `struct rlimit`)
    SetLimit,
    /// `ioctl`: (fd, request, structure)
    Control,
    /// Linux only: (address, operation, value, `struct timespec` or null)
    Futex,
    /// Darwin only, `ulock_wait`: (operation, address, value, microseconds)
    UserLockWait,
    /// Darwin only, `ulock_wake`: (operation, address, 0)
    UserLockWake,
    /// (process, status cell, options, resource usage)
    WaitProcess,
    /// (process, signal, 1 where the system wants to know that it is POSIX's)
    Kill,
    /// (signal, `struct sigaction`, null, bytes of a signal set); see
    /// `os_set_signal`
    SignalAction,
    /// See `os_stat_arguments`
    Stat,
    /// (fd, buffer)
    StatDescriptor,
    /// (from, to)
    Rename,
    /// See `os_wall_clock_millis`
    TimeOfDay,
    /// (address, length, protection, flags, fd, offset) -> address
    Map,
    /// (address, length)
    Unmap,
    /// (address, length, advice)
    Advise,
    // Sockets, on the systems whose kernel has them; see `Machine::net_call`.
    /// (family, type, protocol) -> socket
    Socket,
    /// (socket, address, length)
    Connect,
    /// (socket, address, length)
    Bind,
    /// (socket, waiting connections)
    Listen,
    /// (socket, address, length cell, flags where the system has them) -> socket
    Accept,
    /// (socket, bytes, length, flags, address, length) -> bytes sent
    SendTo,
    /// (socket, buffer, length, flags, address, length cell) -> bytes received
    ReceiveFrom,
    /// (socket, address, length cell)
    SocketName,
    /// (socket, level, name, value, length)
    SocketOption,
    /// (socket, direction)
    Shutdown,
    /// (buffer, bytes, flags)
    Random,
    // What `std.file` needs besides; see `NetCall::File`.
    /// (fd, offset, from where) -> the new place
    Seek,
    /// Linux only, `statx`: (directory, path, flags, mask, buffer)
    StatExtended,
    /// (fd, length)
    Truncate,
    /// (fd)
    Sync,
    /// (fd, operation), `flock`
    LockFile,
    /// (path, mode)
    ChangeMode,
    /// Linux only, `utimensat`: (directory, path, two `struct timespec`, flags)
    SetTimesAt,
    /// Darwin only, `utimes`: (path, two `struct timeval`)
    SetTimes,
}

/// What `std.net` asks of the system. The arguments are the C functions'.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NetCall {
    /// (bytes) -> zeroed memory outside the managed heap
    Allocate,
    /// (address, bytes)
    Release,
    /// (version, 512 bytes to fill in): `WSAStartup`; nothing elsewhere
    Start,
    Socket,
    Connect,
    Bind,
    Listen,
    Accept,
    Send,
    Receive,
    /// The same with the address of the other side.
    SendTo,
    ReceiveFrom,
    /// (list of `struct pollfd`, its length, milliseconds): `poll`. The same
    /// time is a `struct timespec` in the 16 bytes before the list.
    Wait,
    Name,
    Option,
    Shutdown,
    Close,
    /// `getaddrinfo`, answering its own error number. Not on Linux, where
    /// `std.net` asks the name servers itself.
    Lookup,
    /// `freeaddrinfo`
    Forget,
    /// (address, value) -> the word that was there, exchanged in one step.
    /// What other threads wrote before their exchange can be read after it.
    Swap,
    /// (address, expected, seconds, nanoseconds, milliseconds, microseconds):
    /// sleep while the 32 bits at the address are the expected ones, until
    /// `Wake` or the end of the time, which is given in every unit that some
    /// system wants. No limit is -1, 0, -1, 0. May return for no reason.
    Park,
    /// (address, how many): wake one thread, or all if it is more than one.
    Wake,
    /// Whether the processor has the instructions of `cipher_instructions.rs`, which
    /// says what the two others do.
    HasCiphers,
    CounterBlocks,
    HashBlocks,
    /// (buffer, bytes): fill it with numbers nobody can guess, 256 at most
    Random,
    // How `std.tls` has Windows judge a server's certificate: functions of
    // `crypt32.dll`, whose answers are as they are.
    OpenStore,
    AddCertificate,
    BuildChain,
    CheckChain,
    FreeChain,
    FreeCertificate,
    CloseStore,
    /// A call of a Unix system for `std.file`.
    File(OsCall),
    /// A function of `kernel32.dll` for `std.file`. A failure is a negated
    /// error number, anything else is the function's answer.
    Kernel(&'static str),
}

/// `PROT_READ | PROT_WRITE`.
const MAP_READ_WRITE: u64 = 3;

/// What a file is opened for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum OpenFor {
    Reading,
    /// Read the names in a directory.
    Listing,
    /// Create the file, or empty an existing one.
    Writing,
    /// Create the file, or write after what it already holds.
    Appending,
}

/// A failure the generator treats differently from the rest.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum OsError {
    NotFound,
    AlreadyExists,
    Interrupted,
    BrokenPipe,
}

/// The type a path stats to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum FileKind {
    Directory,
    Regular,
}

/// Work the operating system does through a library rather than a call the
/// kernel numbers. Arguments go in `x0..`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum NativeCall {
    /// (buffer, length) -> the buffer, or null
    CurrentDirectory,
    /// (buffer, length) -> the buffer, or null; only where
    /// `TEMPORARY_VARIABLE` is missing
    TemporaryDirectory,
    /// (microseconds)
    Sleep,
}

/// The managed-thread routines call sites use.
#[derive(Clone, Copy)]
pub(crate) struct ThreadRoutines {
    /// Start a thread: x0 = parent frame, x1 = its size, x2 = body, x3 =
    /// `u64::MAX`-terminated offsets of the root cells it takes, or null.
    pub spawn: Label,
    /// Wait for every thread.
    pub join: Label,
    /// Leave and re-enter managed execution around a call that may sleep.
    pub block: Label,
    pub unblock: Label,
    /// x0 = string, x1 = fd; fails like a system call.
    pub heap_write: Label,
    pub hooks: MutatorHooks<Label>,
}

/// How a machine's shared routines address data.
pub(crate) type Address<M> = <<M as Machine>::Shared as PortableAsm>::DataLabel;

/// The labels generated code calls for the collector's main entry points.
pub(crate) struct CollectorEntries {
    pub alloc: Label,
    pub field_store: Label,
}

/// One program's collector.
pub(crate) struct Collector<M: Machine> {
    pub labels: Labels<Label>,
    pub data: Data<Address<M>>,
    /// The thread routines, when the program can start threads.
    pub threads: Option<ThreadRoutines>,
}

/// A call of a function of a C library.
pub(crate) struct ForeignFunction<'a> {
    pub library: &'a str,
    pub symbol: &'a str,
    pub arguments: &'a [ForeignArg],
    /// How many arguments come before the `...` of a variadic function.
    pub named: Option<usize>,
    /// Where a structure comes back, and the frame offset of the buffer for
    /// it. On x86-64 one that comes back in memory has its address among the
    /// arguments.
    pub returns: Option<(StructResult, u32)>,
    /// The frame offset of the function's address, for one that is not named
    /// but found at run time.
    pub address: Option<u32>,
}

impl<'a> ForeignFunction<'a> {
    /// A function of integers and pointers.
    pub(crate) fn of_words(library: &'a str, symbol: &'a str, count: usize) -> Self {
        const WORDS: [ForeignArg; 8] = [const { ForeignArg::Word(8) }; 8];
        Self {
            library,
            symbol,
            arguments: &WORDS[..count],
            named: None,
            returns: None,
            address: None,
        }
    }
}

pub(crate) const THREAD_REGISTER_CELLS: usize = 7;

/// How much memory an item of an array takes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Width {
    /// It takes `1 << shift` bytes, at most 8.
    pub(crate) shift: u32,
    /// Whether loading one repeats its sign.
    pub(crate) signed: bool,
}

impl Width {
    pub(crate) const WORD: Self = Self {
        shift: 3,
        signed: false,
    };
}

pub(crate) trait Machine: Sized + CipherInstructions {
    /// The interface run-time routines shared between the backends are
    /// written for.
    type Shared: PortableAsm<TextLabel = Label>;

    /// Whether three registers are set aside for the legacy collector's
    /// colours. Otherwise `PortableAsm`'s owner register is free as a scratch.
    const HAS_COLOR_REGISTERS: bool;

    /// Spacing of expression operands and internal stack arguments.
    const PUSH_STRIDE: u32;
    /// Extra space for the return address across a nested call.
    const LINK_BYTES: u32;

    /// Generator registers the shared interface's atomic operations use as
    /// temporaries. A call to a collector routine keeps every other one.
    const ATOMIC_TEMPORARIES: &'static [Reg];
    /// Bytes `OsCall::Stat` fills in.
    const STAT_BUFFER_BYTES: u32;
    /// Longest path the operating system accepts, final NUL included.
    const PATH_BYTES: u32;
    /// Whether `os_fork` starts processes. Otherwise `os_start_program` does.
    const COPIES_PROCESSES: bool = true;
    /// Whether `\` separates the parts of a path, as `/` does.
    const BACKSLASH_SEPARATES: bool = false;
    /// Whether `Path` and `PATH` name the same environment variable.
    const ENVIRONMENT_IGNORES_CASE: bool = false;
    /// The environment variable that names the user's directory.
    const HOME_VARIABLE: &'static str = "HOME";
    /// The one that names the directory for temporary files, `/tmp` if unset.
    /// `None` when the system has a call for it.
    const TEMPORARY_VARIABLE: Option<&'static str> = Some("TMPDIR");
    /// Where a record of `OsCall::DirectoryEntries` keeps the name.
    fn directory_name_offset(&self) -> u32;

    /// The target the program is for, before anything is emitted. Matters to
    /// a machine that serves more than one.
    fn prepare_for(&mut self, _target: NativeTarget) {}
    fn shared(&mut self) -> &mut Self::Shared;

    // ---- labels and control flow

    fn new_label(&mut self) -> Label;
    fn bind(&mut self, label: Label);
    /// Put what follows at a multiple of `bytes`, where the processor fetches
    /// that much at once: otherwise the speed of a loop changes with the
    /// length of unrelated code in front of it.
    fn align(&mut self, _bytes: usize) {}
    /// Where a bound label is, in bytes from the start of the code.
    fn label_offset(&self, label: Label) -> usize;
    fn branch(&mut self, label: Label, kind: BranchKind);
    /// `dst = lhs * rhs`, signed. The condition answered holds when the
    /// product fits. May change `scratch`.
    fn mul_checked(&mut self, dst: Reg, lhs: Reg, rhs: Reg, scratch: Reg) -> Cond {
        // In range when the high half is the low one's sign.
        self.smulh_reg(scratch, lhs, rhs);
        self.mul_reg(dst, lhs, rhs);
        self.cmp_reg_sign_of(scratch, dst);
        Cond::Eq
    }
    /// Go to `label` when `cond` does not hold, also for unordered doubles.
    fn branch_unless(&mut self, label: Label, cond: Cond);
    /// The same for a place that may be far away and is hardly ever reached.
    fn leave_unless(&mut self, label: Label, cond: Cond) {
        let stay = self.new_label();
        self.branch(stay, BranchKind::Conditional(cond));
        self.branch(label, BranchKind::Unconditional);
        self.bind(stay);
    }
    /// Go to `label` when the cell at `address` holds 0. It holds that or all
    /// ones. Changes no register that the generator uses, only the flags.
    fn branch_if_clear(&mut self, address: Address<Self>, label: Label);
    /// Leave room for a jump that `patch_jump` may write later; until then
    /// execution falls through.
    fn jump_placeholder(&mut self) -> usize;
    fn patch_jump(&mut self, at: usize, label: Label);
    fn ret(&mut self);
    /// Called between instructions that do not depend on their distance, often
    /// enough for a machine whose branches have a short reach to extend them.
    fn extend_branches(&mut self) {}

    // ---- integers

    fn mov_imm64(&mut self, reg: Reg, value: u64);
    /// A dispatcher uses a link-local ordinal. Keep its encoding at
    /// constant width, even when the final ordinal is larger.
    fn mov_closure_id(&mut self, id: u32);
    fn patch_closure_id(code: &mut [u8], id: u32) -> Option<()>;
    fn mov_reg(&mut self, dst: Reg, src: Reg);
    fn add_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn add_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32);
    fn sub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn sub_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32);
    fn mul_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// Truncating division. The generator has already excluded a zero
    /// divisor; `i64::MIN / -1` wraps.
    fn sdiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn udiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// `dst = acc - lhs * rhs`
    fn msub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg, acc: Reg);
    /// Addition that sets the overflow and carry conditions.
    fn adds_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// Subtraction that sets the conditions `cmp_reg(lhs, rhs)` would.
    fn subs_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// High half of the signed 128-bit product.
    fn smulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// High half of the unsigned 128-bit product.
    fn umulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    /// Sign-extend the low 32 bits.
    fn sxtw_reg(&mut self, dst: Reg, src: Reg);
    /// `x0 = -x0`
    fn neg_x0(&mut self);
    fn and_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn orr_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn eor_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg);
    fn lsl_imm(&mut self, dst: Reg, src: Reg, shift: u32);
    /// Logical shift right.
    fn lsr_imm(&mut self, dst: Reg, src: Reg, shift: u32);
    /// Turn `reg` left by `bits`.
    fn rotate_left(&mut self, reg: Reg, bits: u32);
    /// Arithmetic shift right.
    fn asr_imm(&mut self, dst: Reg, src: Reg, shift: u32);
    fn cmp_reg(&mut self, lhs: Reg, rhs: Reg);
    fn cmp_imm(&mut self, reg: Reg, imm: u32);
    fn cmp_x0_zero(&mut self);
    /// Compare `lhs` with the sign of `rhs`: 0, or -1 when it is negative.
    fn cmp_reg_sign_of(&mut self, lhs: Reg, rhs: Reg);
    /// Compare `lhs & rhs` with zero.
    fn tst_reg(&mut self, lhs: Reg, rhs: Reg);
    /// `dst = 1` when `cond` holds, else 0.
    fn cset(&mut self, dst: Reg, cond: Cond);

    // ---- floating point; registers are numbered from 0

    fn fmov_d_from_x(&mut self, d: u32, x: Reg);
    fn fmov_x_from_d(&mut self, x: Reg, d: u32);
    fn fmov_d(&mut self, dd: u32, dn: u32);
    fn fadd_d(&mut self, dd: u32, dn: u32, dm: u32);
    fn fsub_d(&mut self, dd: u32, dn: u32, dm: u32);
    fn fmul_d(&mut self, dd: u32, dn: u32, dm: u32);
    fn fdiv_d(&mut self, dd: u32, dn: u32, dm: u32);
    fn fsqrt_d(&mut self, dd: u32, dn: u32);
    fn fneg_d(&mut self, dd: u32, dn: u32);
    fn fabs_d(&mut self, dd: u32, dn: u32);
    fn scvtf_d_from_x(&mut self, dd: u32, x: Reg);
    /// Truncate to an integer: saturating, and 0 for a NaN.
    fn fcvtzs_x_from_d(&mut self, x: Reg, dn: u32);
    /// Round towards negative infinity.
    fn frintm_d(&mut self, dd: u32, dn: u32);
    /// Round towards positive infinity.
    fn frintp_d(&mut self, dd: u32, dn: u32);
    /// Round to nearest, ties away from zero.
    fn frinta_d(&mut self, dd: u32, dn: u32);
    /// Round towards zero.
    fn frintz_d(&mut self, dd: u32, dn: u32);
    fn fcvt_s_from_d(&mut self, sd: u32, dn: u32);
    fn fcvt_d_from_s(&mut self, dd: u32, sn: u32);
    /// Compare. Unordered operands satisfy only `Ne`, `Ge` and `Hs`-like
    /// conditions as on AArch64: `Eq`, `Mi`, `Ls`, `Gt` are false for a NaN.
    fn fcmp_d(&mut self, dn: u32, dm: u32);

    // ---- memory

    fn ldr_imm(&mut self, dst: Reg, base: Reg, imm: u32);
    fn str_imm(&mut self, src: Reg, base: Reg, imm: u32);
    /// What was stored before is seen by other threads before what is stored
    /// from here on.
    fn publish_stores(&mut self) {}
    /// Item `index` of those that begin at `base + offset`, extended to a word.
    /// The offset is below 128 and a multiple of 8, and `dst` may be the index
    /// or the base. May change no other register.
    fn load_item(&mut self, dst: Reg, base: Reg, index: Reg, offset: u32, width: Width);
    /// The same for a double, into a register for them.
    fn load_double_item(&mut self, d: u32, base: Reg, index: Reg, offset: u32);
    /// Write the lowest bytes of `src` there, and nothing beside them.
    fn store_item(&mut self, src: Reg, base: Reg, index: Reg, offset: u32, width: Width);
    fn ldr_post_increment(&mut self, dst: Reg, base: Reg);
    fn str_post_increment(&mut self, src: Reg, base: Reg);
    /// Byte loads zero-extend.
    fn ldrb(&mut self, dst: Reg, base: Reg);
    fn ldrb_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg);
    fn strb_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg);
    fn ldrb_post_increment(&mut self, dst: Reg, base: Reg);
    fn strb_post_increment(&mut self, src: Reg, base: Reg);
    fn store_byte_pre_decrement(&mut self, src: Reg, base: Reg);

    // ---- stack and frame

    fn push(&mut self, reg: Reg);
    fn pop(&mut self, reg: Reg);
    /// What the code does that matters to roots; see `root_lifetimes.rs`.
    fn flow(&mut self) -> &mut FlowLog;
    /// The end of the code so far, for `undo_to`.
    fn code_end(&mut self) -> usize;

    /// Capture and relocate a self-contained function body, including its
    /// outgoing edges to the per-source-location diagnostic blocks.
    fn cell_symbol(cell: Address<Self>) -> usize;
    /// Record only the external routines referenced by this fragment.
    /// Replay resolves each symbol against the target runtime and reports
    /// whether a new executable label was allocated.
    fn runtime_edges(&self, first_branch: usize) -> Vec<(RuntimeRoutine, Label)>;
    fn provides_routine(&self, routine: &RuntimeRoutine) -> bool;
    fn resolve_routine(&mut self, routine: &RuntimeRoutine) -> (Label, bool);
    fn object_position(
        &mut self,
        runtime: Option<crate::machine::Address<Self>>,
        main_cell: Option<crate::machine::Address<Self>>,
    ) -> ObjectPosition<'static>;
    fn object_code(&mut self, start: ObjectPosition<'_>) -> Option<ObjectCode>;
    fn append_object(&mut self, code: &ObjectCode, at: ObjectPosition<'_>);
    /// Drop the code after `end`, unless a label points into it or to its
    /// end. Answers whether it did.
    fn undo_to(&mut self, end: usize) -> bool;
    /// Save several registers around a call. Only `pop_group` with the same
    /// list reads them back, so a machine lays them out as it likes.
    fn push_group(&mut self, regs: &[Reg]);
    fn pop_group(&mut self, regs: &[Reg]);
    fn sub_sp_imm(&mut self, imm: u32);
    fn add_sp_imm(&mut self, imm: u32);
    /// `dst = sp + imm`
    fn add_reg_sp_imm(&mut self, dst: Reg, imm: u32);
    /// A `sub_sp_imm` whose size `patch_sub_sp` fills in: one that
    /// `frame_bytes` has answered.
    fn sub_sp_placeholder(&mut self) -> usize;
    fn patch_sub_sp(&mut self, at: usize, imm: u32);
    /// Point the frame register (`Reg::X29`) at the stack top.
    fn mov_fp_sp(&mut self);
    /// Move the stack top to an address that was the stack top before.
    fn mov_sp_reg(&mut self, src: Reg);
    /// Function prologue: save the caller's frame and the return address.
    fn push_frame_record(&mut self);
    /// Behind that, where debuggers look for more before they take it for the
    /// start of a function, and stop at a breakpoint only after it.
    fn mark_function(&mut self) {}
    fn pop_frame_record(&mut self);
    /// Keep the current return address across a call made from the middle of
    /// a function. The frame register is unchanged.
    fn save_link(&mut self);
    fn restore_link(&mut self);
    /// Call a routine that begins with `push_frame_record`.
    fn call_routine(&mut self, label: Label) {
        self.save_link();
        self.branch(label, BranchKind::Link);
        self.restore_link();
    }
    /// Call a routine that uses atomic operations.
    fn call_atomic_routine(&mut self, label: Label) {
        self.push_group(Self::ATOMIC_TEMPORARIES);
        self.shared().call_label(label);
        self.pop_group(Self::ATOMIC_TEMPORARIES);
    }
    fn load_local(&mut self, reg: Reg, offset: u32);
    fn store_local(&mut self, reg: Reg, offset: u32);
    /// Push the condition flags. May use x10, whose value is kept.
    fn push_flags(&mut self);
    fn pop_flags(&mut self);

    // ---- data

    fn load_rodata_address(&mut self, reg: Reg, data_offset: usize);
    /// The address of `data_offset` in the constant data, for a shared routine.
    fn rodata_address(&mut self, data_offset: usize) -> Address<Self>;
    /// Reserve zeroed, writable 8-byte cells.
    fn reserve_cells(&mut self, count: usize) -> Address<Self>;

    // ---- operating system

    /// Name the call the next `os_trap` makes.
    fn os_select(&mut self, call: OsCall);
    /// Enter the kernel.
    fn os_trap(&mut self);
    /// Branch when the preceding call succeeded.
    fn os_branch_if_ok(&mut self, ok: Label);
    /// Branch when the preceding call, known to have failed, did so with
    /// `error`.
    fn os_branch_if_error(&mut self, error: OsError, target: Label);
    /// `x0` = the number of the error the preceding call failed with.
    fn os_error_number(&mut self);
    /// Copy this process: x0 = the copy's number, or 0 in the copy. Fails
    /// like a system call. Registers other than x0 and x1 are kept.
    fn os_fork(&mut self);
    /// Start the program that the command line x0, ended by a zero byte,
    /// names, with the writing ends of the pipes x1 and x2 as its output and
    /// error streams and the reading end of x3 as its input, and close them.
    /// 0 in the place of x2 or x3 leaves it the stream of this program, and x2
    /// may be x1. The pipes have the form of `__openPipe`. It begins in the
    /// directory x4 with the environment block x5; 0 stands for those of this
    /// program. x0 = the process, or fails like a system call.
    fn os_start_program(&mut self) {
        unreachable!("a copy of the process becomes the program")
    }
    /// x0 = 1 if the process x0 has ended, otherwise 0, where `os_fork` does
    /// not start processes.
    fn os_process_ended(&mut self) {
        unreachable!("a call for a copy of the process tells")
    }
    /// End the process x0 by the signal x1, or at once where there are none.
    /// Fails like a system call.
    fn os_end_process(&mut self) {
        self.mov_imm64(Reg::X2, 1);
        self.os_call(OsCall::Kill);
    }
    /// Have the signal ignored or do what it does by default. Changes x0 to x3.
    fn os_set_signal(&mut self, signal: u64, ignored: bool) {
        // `struct sigaction` begins with the handler on every system: 0 is the
        // default, 1 ignores the signal.
        self.sub_sp_imm(32);
        self.add_reg_sp_imm(Reg::X1, 0);
        self.mov_imm64(Reg::X0, 0);
        for at in [8, 16, 24] {
            self.str_imm(Reg::X0, Reg::X1, at);
        }
        self.mov_imm64(Reg::X0, u64::from(ignored));
        self.str_imm(Reg::X0, Reg::X1, 0);
        self.mov_imm64(Reg::X0, signal);
        self.mov_imm64(Reg::X2, 0);
        self.mov_imm64(Reg::X3, 8);
        self.os_call(OsCall::SignalAction);
        self.add_sp_imm(32);
    }
    /// Have the system call `handler` when it asks the program to end: for
    /// SIGINT and SIGTERM, or for what the console of Windows reports. The
    /// second time the program ends. The handler of a signal returns to `back`,
    /// if the system does not say where.
    fn os_catch_stop(&mut self, handler: Label, back: Label);
    /// Stay in the handler while the program ends, where it would be ended as
    /// soon as the handler returns. What the handler was called for is on top
    /// of the stack.
    fn stop_callback_waits(&mut self) {}
    /// Leave the handler of a signal, where the system leaves that to it.
    fn return_from_signal(&mut self) {}
    /// Create a pipe: x0 = its reading end and x1 = its writing end, neither
    /// of them open in a program this one starts. Fails like a system call.
    fn os_pipe(&mut self);
    /// `x0 = 1` if the preceding call succeeded, `0` otherwise.
    fn cset_syscall_succeeded(&mut self);
    /// Leave the state a call given an overlong path would have left.
    fn os_fail_path_too_long(&mut self);
    /// The arguments of `OsCall::Open` after the path in x0.
    fn os_open_arguments(&mut self, purpose: OpenFor);
    /// The arguments of `OsCall::Mkdir` after the path in x0.
    fn os_mkdir_arguments(&mut self);
    /// The arguments of `OsCall::Stat`: fill the `STAT_BUFFER_BYTES` at
    /// `buffer` in for `path`. Returns the register the path ends up in.
    fn os_stat_arguments(&mut self, path: Reg, buffer: Reg) -> Reg;
    /// Compare the type in the stat result at `buffer` with `kind`;
    /// `Cond::Eq` holds when they match. Clobbers x0.
    fn os_compare_stat_kind(&mut self, buffer: Reg, kind: FileKind);
    /// x0 = milliseconds since the epoch; aborts with `message` on failure.
    fn os_wall_clock_millis(&mut self, message: &[u8]);
    fn os_monotonic_ns(&mut self) {
        self.shared().plat_read_monotonic_ns();
    }
    /// x0 = milliseconds since the epoch -> how many milliseconds local time
    /// is ahead of UTC then, or -1 where the system has no function for it
    /// and `std.zone` reads the time zone files.
    fn os_zone_offset(&mut self);

    /// `MAP_PRIVATE | MAP_ANONYMOUS`.
    const MAP_PRIVATE_ANONYMOUS: u64;
    /// Flags for `OsCall::Accept`.
    const ACCEPT_FLAGS: u64;

    /// Make `call` with the `count` arguments on top of the stack, the last
    /// one uppermost, and leave them there. x0 = the answer, or a negated
    /// error number.
    fn net_call(&mut self, call: NetCall, count: usize) {
        self.unix_net_call(call, count);
    }
    /// `net_call` by system calls.
    fn unix_net_call(&mut self, call: NetCall, count: usize) {
        const ARGUMENTS: [Reg; 6] = [Reg::X0, Reg::X1, Reg::X2, Reg::X3, Reg::X4, Reg::X5];
        let system = match call {
            NetCall::HasCiphers | NetCall::CounterBlocks | NetCall::HashBlocks => {
                unreachable!("no system is asked for {call:?}")
            }
            NetCall::Swap | NetCall::Park | NetCall::Wake => OsCall::Futex,
            NetCall::Start => return self.mov_imm64(Reg::X0, 0),
            NetCall::Lookup
            | NetCall::Forget
            | NetCall::OpenStore
            | NetCall::AddCertificate
            | NetCall::BuildChain
            | NetCall::CheckChain
            | NetCall::FreeChain
            | NetCall::FreeCertificate
            | NetCall::CloseStore => return self.library_net_call(call),
            NetCall::Random => OsCall::Random,
            NetCall::Allocate => OsCall::Map,
            NetCall::Release => OsCall::Unmap,
            NetCall::Socket => OsCall::Socket,
            NetCall::Connect => OsCall::Connect,
            NetCall::Bind => OsCall::Bind,
            NetCall::Listen => OsCall::Listen,
            NetCall::Accept => OsCall::Accept,
            NetCall::Send | NetCall::SendTo => OsCall::SendTo,
            NetCall::Receive | NetCall::ReceiveFrom => OsCall::ReceiveFrom,
            NetCall::Wait => OsCall::Poll,
            NetCall::Name => OsCall::SocketName,
            NetCall::Option => OsCall::SocketOption,
            NetCall::Shutdown => OsCall::Shutdown,
            NetCall::Close => OsCall::Close,
            NetCall::File(call) => call,
            NetCall::Kernel(name) => unreachable!("Windows has `{name}`"),
        };
        self.add_reg_sp_imm(Reg::X9, 0);
        for (at, &reg) in ARGUMENTS.iter().enumerate().take(count) {
            self.ldr_imm(reg, Reg::X9, Self::PUSH_STRIDE * (count - 1 - at) as u32);
        }
        match call {
            NetCall::Swap => return self.swap(),
            NetCall::Park => return self.park(),
            NetCall::Wake => return self.wake(),
            NetCall::Allocate => {
                self.mov_reg(Reg::X1, Reg::X0);
                self.mov_imm64(Reg::X0, 0);
                self.mov_imm64(Reg::X2, MAP_READ_WRITE);
                self.mov_imm64(Reg::X3, Self::MAP_PRIVATE_ANONYMOUS);
                self.mov_imm64(Reg::X4, u64::MAX);
                self.mov_imm64(Reg::X5, 0);
            }
            NetCall::Accept => self.mov_imm64(Reg::X3, Self::ACCEPT_FLAGS),
            NetCall::Random => self.mov_imm64(Reg::X2, 0),
            NetCall::Send | NetCall::Receive => {
                self.mov_imm64(Reg::X4, 0);
                self.mov_imm64(Reg::X5, 0);
            }
            _ => {}
        }
        self.os_call(system);
        let ok = self.new_label();
        self.os_branch_if_ok(ok);
        self.os_error_number();
        self.mov_imm64(Reg::X1, 0);
        self.sub_reg(Reg::X0, Reg::X1, Reg::X0);
        self.bind(ok);
    }

    /// `NetCall::Swap` with its arguments in x0 and x1.
    fn swap(&mut self);

    /// `NetCall::Park` with its arguments in x0 to x5. What the call answers
    /// says nothing that the caller does not look at anyway.
    fn park(&mut self) {
        self.linux_park();
    }

    /// `NetCall::Wake` with its arguments in x0 and x1.
    fn wake(&mut self) {
        self.linux_wake();
    }

    fn linux_park(&mut self) {
        const FUTEX_WAIT_PRIVATE: u64 = 128;
        // struct timespec
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X9, 0);
        self.str_imm(Reg::X2, Reg::X9, 0);
        self.str_imm(Reg::X3, Reg::X9, 8);
        let limited = self.new_label();
        self.cmp_imm(Reg::X2, 0);
        self.mov_reg(Reg::X3, Reg::X9);
        self.branch(limited, BranchKind::Conditional(Cond::Ge));
        self.mov_imm64(Reg::X3, 0);
        self.bind(limited);
        self.mov_reg(Reg::X2, Reg::X1);
        self.mov_imm64(Reg::X1, FUTEX_WAIT_PRIVATE);
        self.os_call(OsCall::Futex);
        self.add_sp_imm(16);
    }

    fn linux_wake(&mut self) {
        const FUTEX_WAKE_PRIVATE: u64 = 129;
        self.mov_reg(Reg::X2, Reg::X1);
        self.mov_imm64(Reg::X1, FUTEX_WAKE_PRIVATE);
        self.mov_imm64(Reg::X3, 0);
        self.os_call(OsCall::Futex);
    }

    /// The part of `net_call` that no kernel does.
    fn library_net_call(&mut self, call: NetCall);

    /// Make a library call. Keeps no register but the frame's.
    fn native_call(&mut self, call: NativeCall);

    // ---- C libraries

    /// Called first of all for a program with `extern` declarations.
    fn use_foreign_libraries(&mut self) {}

    fn convention(&self) -> Convention;

    /// Call a C function. Argument `i` of `n` is the word `PUSH_STRIDE * (n - 1 - i)`
    /// bytes above the stack top, as `push` leaves them. The answer is in x0,
    /// in the first floating point register, or in the buffer for it; keeps
    /// no register but the frame's.
    fn foreign_call(&mut self, function: &ForeignFunction);

    /// Keep what this thread always has in registers in the cells at `cell`,
    /// `THREAD_REGISTER_CELLS` of them, for a function that C calls.
    fn keep_thread_registers(&mut self, _cell: Address<Self>) {}
    fn reload_thread_registers(&mut self, _cell: Address<Self>) {}

    /// The start of a function that C calls: save the registers it must keep
    /// and push its arguments, as `foreign_call` finds them.
    fn enter_from_library(&mut self, parameters: &[ForeignArg]);
    /// Drop those `count` arguments, and return to C what is in x0, as a
    /// floating point number if `float`.
    fn return_to_library(&mut self, count: usize, float: bool);

    // ---- the program's surroundings

    /// At the entry point: put the argument count, the arguments and the
    /// environment where the three methods below find them.
    fn capture_entry_arguments(&mut self);
    /// The register holding the argument count: one that always does, or
    /// `scratch` after loading it.
    fn argument_count(&mut self, scratch: Reg) -> Reg;
    fn arguments(&mut self, scratch: Reg) -> Reg;
    fn environment(&mut self, scratch: Reg) -> Reg;

    /// Constant data emitted so far.
    fn rodata(&mut self) -> &mut Vec<u8>;
    /// Where in the writable data a cell of the collector is.
    fn cell_offset(&self, cell: Address<Self>) -> usize;
    /// DWARF's number of a general register.
    fn dwarf_register(register: Reg) -> u8;
    /// The same for a floating-point register.
    fn dwarf_double_register(register: u32) -> u8;
    /// Resolve every branch and wrap the program in an executable file, with
    /// `debug` where the format has a place for it.
    fn into_executable(self, debug: DebugInfo) -> Result<Vec<u8>, &'static str>;

    // ---- the collectors

    /// Under `--gc=legacy`: what the machine sets up besides the collector.
    fn start_legacy(&mut self) {}

    /// Create the collector's labels and diagnostics around the entry points
    /// in `host`, and the thread routines when `can_spawn`.
    fn prepare_collector(
        &mut self,
        host: CollectorEntries,
        can_spawn: bool,
        options: &GcOptions,
    ) -> Collector<Self>;
    /// Start the collector and make the main thread's record the current one.
    fn start_collector(&mut self, collector: &Collector<Self>);
    /// Start a thread at `entry` on a copy of the first `frame_bytes` of the
    /// current frame. The slots at `cells` hold RootCell pointers; the new
    /// thread gets cells of its own holding the same values. Return 1 in
    /// x0 on success, or 0 if all thread records are in use.
    fn spawn_thread(&mut self, spawn: Label, entry: Label, frame_bytes: u32, cells: &[u32]);
    /// First thing at a thread's entry point: make the copied frame the
    /// current one, so that what follows is an ordinary function body whose
    /// return ends the thread.
    fn begin_thread(&mut self, frame_bytes: u32);
    /// At a function's entry: abort when the stack is nearly used up. A
    /// machine without a known stack limit does nothing.
    fn check_stack(&mut self) {}
    /// Where a program goes that has used up its stack.
    fn stack_overflow_label(&mut self) -> Label;
    /// Go to `label` once the message about the stack is written, with the
    /// stack and the frame register as they were at the check.
    fn set_overflow_trace(&mut self, label: Label);
    /// Go to `receiver` first when the stack is nearly used up, with the same
    /// state. It goes to the label answered here if the error is to be reported.
    fn set_overflow_receiver(&mut self, receiver: Label) -> Label;
    /// `dst` = the address `offset` bytes into the current thread's record.
    fn mutator_field_address(&mut self, dst: Reg, offset: u32);
    /// x0 = the value of the RootCell at the address x0. The other registers
    /// are kept. Only when no relocation phase is open is the cell sure to be
    /// current, otherwise `slow` reads it. A phase opens only while the
    /// threads are stopped, so the cell may be read before or after the test.
    fn load_root_cell(&mut self, slow: Label);
    /// The generational heap-field load: x8 = field address, x0 = payload
    /// address or null on return. `slow` is the wrapper around `field_load`.
    fn emit_heap_field_load(&mut self, slow: Label, check: Option<Label>);
    /// The routine for a store to a heap field, which returns: x5 = field address, x4 = payload
    /// address or null. `heap_pages` is the heap size less one page; `slow`
    /// is the wrapper around `field_store`. `fresh` says that the field is an
    /// empty one of an object no other thread has seen; the object must still
    /// be complete to a thread that sees a later store of its address.
    fn emit_heap_field_store(
        &mut self,
        heap_pages: u32,
        slow: Label,
        check: Option<Label>,
        fresh: bool,
    );
    /// The collector, the thread routines and the leaves they stand on.
    fn emit_collector(&mut self, collector: &Collector<Self>, options: &GcOptions);

    // ---- built from the operations above

    fn intern_rodata(&mut self, bytes: &[u8]) -> usize {
        let offset = self.rodata().len();
        self.rodata().extend_from_slice(bytes);
        offset
    }

    fn rodata_len(&mut self) -> usize {
        self.rodata().len()
    }

    /// Intern a string literal as a `[len: u64][bytes]` object —
    /// byte-identical to what the bump allocator produces, so every
    /// string value is one pointer regardless of where it lives.
    fn intern_string_object(&mut self, text: &str) -> usize {
        self.intern_bytes_object(text.as_bytes())
    }

    /// The same for bytes that need not be text.
    fn intern_bytes_object(&mut self, bytes: &[u8]) -> usize {
        while !self.rodata().len().is_multiple_of(8) {
            self.rodata().push(0);
        }
        let offset = self.rodata().len();
        self.rodata()
            .extend_from_slice(&(bytes.len() as u64).to_le_bytes());
        self.rodata().extend_from_slice(bytes);
        offset
    }

    /// Intern a NUL-terminated C string — the shape every Darwin
    /// path-taking syscall (`access`, and later `open`/`unlink`/...)
    /// requires, distinct from `intern_string_object`'s length-prefixed
    /// Klassic string layout.
    fn intern_nul_terminated(&mut self, text: &str) -> usize {
        let offset = self.rodata().len();
        self.rodata().extend_from_slice(text.as_bytes());
        self.rodata().push(0);
        offset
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
        // Unsigned: |i64::MIN| only fits as an unsigned magnitude. The factor is
        // 2^67 / 10, rounded up, which is exact enough for all 64 bits.
        self.mov_imm64(Reg::X3, 0xcccc_cccc_cccc_cccd);
        self.umulh_reg(Reg::X4, Reg::X0, Reg::X3);
        self.lsr_imm(Reg::X4, Reg::X4, 3);
        self.mov_imm64(Reg::X3, 10);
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

    /// write(fd, <rodata bytes>, len) — clobbers x0/x1/x2/x16.
    fn emit_write_rodata(&mut self, fd: u64, bytes: &[u8]) {
        let data_offset = self.intern_rodata(bytes);
        self.mov_imm64(Reg::X0, fd);
        self.load_rodata_address(Reg::X1, data_offset);
        self.mov_imm64(Reg::X2, bytes.len() as u64);
        self.os_call(OsCall::Write);
    }

    fn emit_exit(&mut self, status: u64) {
        self.mov_imm64(Reg::X0, status);
        self.os_call(OsCall::Exit);
    }

    fn os_call(&mut self, call: OsCall) {
        self.os_select(call);
        self.os_trap();
    }

    /// Print `message` to stderr and exit with status 1 if the preceding
    /// call failed: for the collector and the machine's own calls, which
    /// have no place in the program to name.
    fn emit_abort_if_syscall_failed(&mut self, message: &[u8]) {
        let ok = self.new_label();
        self.os_branch_if_ok(ok);
        self.emit_write_rodata(STDERR_FD, message);
        self.emit_exit(1);
        self.bind(ok);
    }
}

// Shared writable storage is allocated lazily. An object refers to the
// purpose of the allocation, never the address in the publishing image.
#[derive(Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum SharedCell {
    ForeignUsed,
    ForeignBuffer,
    TableSeed,
    ForeignRegisters,
    TableOwner,
    Recovery,
    RandomState,
    TextPosition,
    ClosureTable,
}

pub(crate) const SHARED_CASES: usize = 8;

impl SharedCell {
    // Static enum cells follow the lazily allocated runtime imports.
    pub const CASE_START: usize = Self::ClosureTable as usize + 1;
    // Process state is installed by the executable entry point. On x64
    // these imports denote data symbols. On arm64 it lives in registers.
    pub const ENVIRONMENT: usize = Self::CASE_START + SHARED_CASES;
    pub const ARGC: usize = Self::ENVIRONMENT + 1;
    pub const ARGV: usize = Self::ARGC + 1;
    pub const MUTATOR_TLS: usize = Self::ARGV + 1;
    pub const LASTING: usize = Self::MUTATOR_TLS + 1;
    pub const COUNT: usize = Self::LASTING + 1;

    pub const TEXT_WORDS: usize = 16 * 1024;

    pub fn words(self) -> usize {
        match self {
            Self::ForeignUsed | Self::RandomState => 1,
            Self::ForeignBuffer => Self::TEXT_WORDS,
            Self::TableSeed => 3,
            Self::TableOwner | Self::Recovery | Self::ClosureTable => 1,
            Self::TextPosition => 4,
            Self::ForeignRegisters => THREAD_REGISTER_CELLS,
        }
    }
}

pub(crate) const OBJECT_HELPERS: usize = 26;

/// Runtime services are imports even when their first user causes the
/// assembler to allocate a label inside this fragment's local range.
#[derive(serde::Serialize, serde::Deserialize)]
pub(crate) enum RuntimeRoutine {
    Windows(String),
    Linux(LinuxRoutine),
}

#[derive(Clone, Copy, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum LinuxRoutine {
    ClockGettime,
    SchedYield,
    Getcwd,
    Usleep,
    SysctlByName,
    PthreadCreate,
    PthreadMutexLock,
    PthreadMutexUnlock,
    PthreadCondWait,
    PthreadCondBroadcast,
    PthreadDetach,
    PthreadAttrInit,
    PthreadAttrSetStackSize,
    PthreadMutexInit,
    PthreadMutexDestroy,
    PthreadCondInit,
    PthreadCondDestroy,
}

#[derive(Clone, Copy)]
pub(crate) struct ObjectPosition<'a> {
    pub imports: &'a [Label],
    pub helpers: [Option<Label>; OBJECT_HELPERS],
    pub constants: usize,
    pub constant_labels: usize,
    pub roots: u32,
    pub runtime: Option<usize>,
    pub main_cell: Option<usize>,
    pub shared: [Option<usize>; SharedCell::COUNT],
    // Each handler or transient callback owns a writable word. Address
    // these after the fixed runtime imports in allocation order.
    pub local_cells: &'a [usize],
    pub allocated: usize,
    pub code: usize,
    pub symbols: usize,
    pub branches: usize,
    pub data: usize,
    pub events: usize,
}

#[derive(Clone, Copy, serde::Serialize, serde::Deserialize)]
pub(crate) enum ObjectSymbol {
    Local(usize),
    Function(usize),
    Helper(usize),
}

impl ObjectPosition<'_> {
    pub fn shared_slot(&self, address: usize) -> Option<usize> {
        self.shared
            .iter()
            .position(|slot| *slot == Some(address))
            .or_else(|| {
                self.local_cells
                    .iter()
                    .position(|&v| v == address)
                    .map(|i| SharedCell::COUNT + i)
            })
    }

    pub fn shared_address(&self, slot: usize) -> usize {
        if slot < SharedCell::COUNT {
            self.shared[slot].expect("shared runtime storage")
        } else {
            self.local_cells[slot - SharedCell::COUNT]
        }
    }

    pub fn symbol(self, label: Label) -> Option<ObjectSymbol> {
        if let Some(index) = self
            .helpers
            .iter()
            .position(|target| *target == Some(label))
        {
            return Some(ObjectSymbol::Helper(index));
        }
        // A specialization can be requested for the first time while
        // emitting this body. Its entry point still belongs to the callee.
        if let Some(i) = self.imports.iter().position(|&target| target == label) {
            return Some(ObjectSymbol::Function(i));
        }
        label
            .place()
            .checked_sub(self.symbols)
            .map(ObjectSymbol::Local)
    }

    pub fn resolve(self, symbol: ObjectSymbol) -> Label {
        match symbol {
            ObjectSymbol::Function(index) => self.imports[index],
            ObjectSymbol::Local(index) => Label((self.symbols + index) as u32),
            ObjectSymbol::Helper(index) => self.helpers[index].expect("matching runtime import"),
        }
    }
}

#[derive(serde::Serialize, serde::Deserialize)]
enum ObjectEvent {
    Jump(ObjectSymbol, bool),
    Bind(ObjectSymbol),
    Call(ObjectSymbol),
    Gap,
    Stop,
    End,
    Fail,
    KeepAll,
    Open(i64),
    Read(i64),
    Write(i64),
    Push(i64),
    Pop(i64),
    Keep(i64),
}

// Postcard writes a length followed by the bytes for both sequences
// and byte strings. A byte string lets it copy the payload in one pass.
pub(crate) fn serialize_bytes<S: serde::Serializer>(
    bytes: &impl AsRef<[u8]>,
    serializer: S,
) -> Result<S::Ok, S::Error> {
    serializer.serialize_bytes(bytes.as_ref())
}

#[derive(serde::Serialize, serde::Deserialize)]
pub(crate) struct ObjectCode {
    #[serde(serialize_with = "serialize_bytes")]
    pub bytes: Vec<u8>,
    pub labels: Vec<Option<usize>>,
    pub relocations: Vec<(usize, ObjectSymbol, Option<BranchKind>)>,
    pub runtime: Vec<(usize, usize)>,
    pub main_cell: Vec<(usize, usize)>,
    pub shared: Vec<(usize, usize, usize)>,
    // Offsets within this fragment and the dynamic loader's symbol pair.
    // An import ordinal from the publishing image has no meaning here.
    pub foreign: Vec<(usize, usize, String, String)>,
    // Linux x86-64 chooses FS or GS when linking the whole process.
    pub mutator_segments: Vec<usize>,
    // The aligned read-only section and each instruction pair that addresses
    // it. x86 uses a single PC-relative operand, AArch64 uses ADRP + ADD.
    #[serde(serialize_with = "serialize_bytes")]
    pub constants: Vec<u8>,
    pub literals: Vec<(usize, usize, usize)>,
    events: Vec<(usize, ObjectEvent)>,
}

impl ObjectCode {
    /// Reserved labels need not be bound when a lowering discarded the
    /// branch that would use them. Validate actual branches and GC edges,
    /// including references that live only in the lifetime log.
    pub fn references_resolve(&self, resolved: impl Fn(ObjectSymbol) -> bool) -> bool {
        self.relocations
            .iter()
            .all(|&(_, target, _)| resolved(target))
            && self.events.iter().all(|(_, event)| match *event {
                ObjectEvent::Jump(label, _)
                | ObjectEvent::Call(label)
                | ObjectEvent::Bind(label) => resolved(label),
                _ => true,
            })
    }

    pub fn capture_constants(&mut self, start: ObjectPosition<'_>, data: &[u8]) -> Option<()> {
        if data.len() != start.constants {
            self.constants
                .extend_from_slice(data.get(start.constants.next_multiple_of(8)..)?);
        }
        Some(())
    }
    pub fn append_constants(&self, data: &mut Vec<u8>) -> usize {
        if !self.constants.is_empty() {
            data.resize(data.len().next_multiple_of(8), 0);
        }
        let offset = data.len();
        data.extend_from_slice(&self.constants);
        offset
    }
    pub fn capture(
        start: ObjectPosition<'_>,
        code: &[u8],
        labels: &[Option<usize>],
        flow: &FlowLog,
    ) -> Option<Self> {
        use crate::root_lifetimes::Event;
        let mut events = vec![];
        for &(offset, event) in flow.events.get(start.events..)? {
            let relative = match event {
                Event::Jump { to, always } => ObjectEvent::Jump(start.symbol(to)?, always),
                Event::Bind(label) => ObjectEvent::Bind(start.symbol(label)?),
                Event::Call(label) => ObjectEvent::Call(start.symbol(label)?),
                Event::Gap => ObjectEvent::Gap,
                Event::Stop => ObjectEvent::Stop,
                Event::End => ObjectEvent::End,
                Event::Fail => ObjectEvent::Fail,
                Event::KeepAll => ObjectEvent::KeepAll,
                Event::Open(root) => ObjectEvent::Open(i64::from(root) - i64::from(start.roots)),
                Event::Read(root) => ObjectEvent::Read(i64::from(root) - i64::from(start.roots)),
                Event::Write(root) => ObjectEvent::Write(i64::from(root) - i64::from(start.roots)),
                Event::Push(root) => ObjectEvent::Push(i64::from(root) - i64::from(start.roots)),
                Event::Pop(root) => ObjectEvent::Pop(i64::from(root) - i64::from(start.roots)),
                Event::Keep(root) => ObjectEvent::Keep(i64::from(root) - i64::from(start.roots)),
                Event::Begin(_) => return None,
            };
            events.push(((offset as usize).checked_sub(start.code)?, relative));
        }
        let mut local = vec![];
        for offset in labels.get(start.symbols..)? {
            local.push(match offset {
                Some(pos) => Some(pos.checked_sub(start.code)?),
                None => None,
            });
        }
        Some(Self {
            bytes: code.get(start.code..)?.to_vec(),
            labels: local,
            relocations: vec![],
            runtime: vec![],
            main_cell: vec![],
            shared: vec![],
            foreign: vec![],
            mutator_segments: vec![],
            constants: vec![],
            literals: vec![],
            events,
        })
    }

    pub fn relocate(
        &self,
        at: ObjectPosition<'_>,
        labels: &mut Vec<Option<usize>>,
        last: &mut usize,
        flow: &mut FlowLog,
    ) {
        use crate::root_lifetimes::Event;
        for offset in &self.labels {
            labels.push(offset.map(|n| {
                *last = (*last).max(at.code + n);
                at.code + n
            }));
        }
        if !flow.on {
            flow.labels += self.labels.iter().flatten().count();
        }
        for &(pos, ref relative) in &self.events {
            let event = match *relative {
                ObjectEvent::Jump(label, always) => Event::Jump {
                    to: at.resolve(label),
                    always,
                },
                ObjectEvent::Bind(label) => Event::Bind(at.resolve(label)),
                ObjectEvent::Call(label) => Event::Call(at.resolve(label)),
                ObjectEvent::Gap => Event::Gap,
                ObjectEvent::Stop => Event::Stop,
                ObjectEvent::End => Event::End,
                ObjectEvent::Fail => Event::Fail,
                ObjectEvent::KeepAll => Event::KeepAll,
                ObjectEvent::Open(root) => Event::Open((i64::from(at.roots) + root) as u32),
                ObjectEvent::Read(root) => Event::Read((i64::from(at.roots) + root) as u32),
                ObjectEvent::Write(root) => Event::Write((i64::from(at.roots) + root) as u32),
                ObjectEvent::Push(root) => Event::Push((i64::from(at.roots) + root) as u32),
                ObjectEvent::Pop(root) => Event::Pop((i64::from(at.roots) + root) as u32),
                ObjectEvent::Keep(root) => Event::Keep((i64::from(at.roots) + root) as u32),
            };
            flow.note(at.code + pos, event);
        }
    }
}
