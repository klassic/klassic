//! What the AArch64 code generator asks of the operating system, and how
//! Darwin on arm64 answers.
//!
//! The generator names an operation (`OsCall`), a purpose (`OpenFor`) or a
//! condition (`OsError`); the numbers behind them, the register that selects a
//! call and the way a failure is reported stay in this file. Another target
//! supplies its own version of these methods.
//!
//! Darwin's convention: number in `x16`, arguments in `x0..`, trap via
//! `svc #0x80`. A failed call sets the carry flag and leaves the error number
//! in `x0`.

use super::{Assembler, BranchKind, Cond, Label, Reg, STDERR_FD};

/// An operating-system call. Arguments go in `x0..` in the order given.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum OsCall {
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
    /// see `os_stat_arguments`
    Stat,
    /// (fd, buffer)
    StatDescriptor,
    /// (from, to)
    Rename,
    /// see `os_wall_clock_millis`
    TimeOfDay,
    /// (address, length, protection, flags, fd, offset) -> address
    Map,
    /// (address, length)
    Unmap,
    /// (address, length, advice)
    Advise,
}

impl OsCall {
    /// BSD system call number (bsd/kern/syscalls.master).
    fn number(self) -> u64 {
        match self {
            OsCall::Exit => 1,
            OsCall::Read => 3,
            OsCall::Write => 4,
            OsCall::Open => 5,
            OsCall::Close => 6,
            OsCall::Unlink => 10,
            OsCall::Access => 33,
            OsCall::Unmap => 73,
            OsCall::Advise => 75,
            OsCall::TimeOfDay => 116,
            OsCall::Rename => 128,
            OsCall::Mkdir => 136,
            OsCall::Rmdir => 137,
            OsCall::Map => 197,
            OsCall::StatDescriptor => 339, // `fstat64`
            // `fstatat64`, given `AT_FDCWD` for a plain `stat`.
            OsCall::Stat => 470,
        }
    }
}

/// What a file is opened for.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum OpenFor {
    Reading,
    /// Create the file, or empty an existing one.
    Writing,
    /// Create the file, or write after what it already holds.
    Appending,
}

/// A failure the generator treats differently from the rest.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum OsError {
    NotFound,
    AlreadyExists,
}

/// The type a path stats to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum FileKind {
    Directory,
    Regular,
}

/// Bytes `OsCall::Stat` fills in.
pub(super) const STAT_BUFFER_BYTES: u32 = 144;

/// Longest path the kernel accepts, final NUL included (XNU's
/// `MAXLONGPATHLEN`).
pub(super) const PATH_BYTES: u32 = 8192;

impl Assembler {
    /// Name the call the next `os_trap` makes.
    pub(super) fn os_select(&mut self, call: OsCall) {
        self.mov_imm64(Reg::X16, call.number());
    }

    /// Enter the kernel.
    pub(super) fn os_trap(&mut self) {
        self.svc_0x80();
    }

    pub(super) fn os_call(&mut self, call: OsCall) {
        self.os_select(call);
        self.os_trap();
    }

    /// Branch when the preceding call succeeded.
    pub(super) fn os_branch_if_ok(&mut self, ok: Label) {
        self.branch(ok, BranchKind::Conditional(Cond::Cc));
    }

    /// Branch when the preceding call, known to have failed, did so with
    /// `error`.
    pub(super) fn os_branch_if_error(&mut self, error: OsError, target: Label) {
        let number = match error {
            OsError::NotFound => 2,       // ENOENT
            OsError::AlreadyExists => 17, // EEXIST
        };
        self.cmp_imm(Reg::X0, number);
        self.branch(target, BranchKind::Conditional(Cond::Eq));
    }

    /// `x0 = 1` if the preceding call succeeded, `0` otherwise.
    pub(super) fn cset_syscall_succeeded(&mut self) {
        self.cset(Reg::X0, Cond::Cc);
    }

    /// Print `message` to stderr and exit with status 1 if the preceding
    /// call failed.
    pub(super) fn emit_abort_if_syscall_failed(&mut self, message: &[u8]) {
        let ok = self.new_label();
        self.os_branch_if_ok(ok);
        self.emit_write_rodata(STDERR_FD, message);
        self.emit_exit(1);
        self.bind(ok);
    }

    /// Leave the state a call given an overlong path would have left.
    pub(super) fn os_fail_path_too_long(&mut self) {
        const ENAMETOOLONG: u64 = 63;
        self.mov_imm64(Reg::X0, ENAMETOOLONG);
        self.cmp_x0_zero(); // sets the carry flag
    }

    /// The arguments of `OsCall::Open` after the path in x0. A new file is
    /// `rw-r--r--`.
    pub(super) fn os_open_arguments(&mut self, purpose: OpenFor) {
        // Darwin's values (bsd/sys/fcntl.h), which are not Linux's.
        const O_RDONLY: u64 = 0;
        const O_WRONLY: u64 = 1;
        const O_APPEND: u64 = 0x8;
        const O_CREAT: u64 = 0x200;
        const O_TRUNC: u64 = 0x400;
        let (flags, mode) = match purpose {
            OpenFor::Reading => (O_RDONLY, 0),
            OpenFor::Writing => (O_WRONLY | O_CREAT | O_TRUNC, 0o644),
            OpenFor::Appending => (O_WRONLY | O_CREAT | O_APPEND, 0o644),
        };
        self.mov_imm64(Reg::X1, flags);
        self.mov_imm64(Reg::X2, mode);
    }

    /// The arguments of `OsCall::Mkdir` after the path in x0: `rwxr-xr-x`.
    pub(super) fn os_mkdir_arguments(&mut self) {
        self.mov_imm64(Reg::X1, 0o755);
    }

    /// The arguments of `OsCall::Stat`: fill the `STAT_BUFFER_BYTES` at
    /// `buffer` in for `path`. Returns the register the path ends up in.
    pub(super) fn os_stat_arguments(&mut self, path: Reg, buffer: Reg) -> Reg {
        const AT_FDCWD: i64 = -2; // Linux's is -100
        self.mov_imm64(Reg::X0, AT_FDCWD as u64);
        self.mov_reg(Reg::X1, path);
        self.mov_reg(Reg::X2, buffer);
        self.mov_imm64(Reg::X3, 0);
        Reg::X1
    }

    /// Compare the type in the stat result at `buffer` with `kind`; `Cond::Eq`
    /// holds when they match. Clobbers x0.
    ///
    /// `stat64` keeps `st_mode` as a halfword at offset 4. Its top four bits
    /// are the file type, so a shift isolates them without a mask.
    pub(super) fn os_compare_stat_kind(&mut self, buffer: Reg, kind: FileKind) {
        let bits = match kind {
            FileKind::Directory => 0o4, // S_IFDIR >> 12
            FileKind::Regular => 0o10,  // S_IFREG >> 12
        };
        self.ldrh_imm(Reg::X0, buffer, 4);
        self.lsr_imm(Reg::X0, Reg::X0, 12);
        self.cmp_imm(Reg::X0, bits);
    }

    /// x0 = milliseconds since the epoch; aborts with `message` on failure.
    ///
    /// The kernel's `gettimeofday` takes a third argument, a
    /// `mach_absolute_time` out-pointer, which must be null rather than
    /// whatever x2 held. `struct timeval` is a 64-bit `tv_sec` and a 32-bit
    /// `tv_usec` followed by padding. It lives on the machine stack, because
    /// the collector could not walk a header-less block in its heap.
    pub(super) fn os_wall_clock_millis(&mut self, message: &[u8]) {
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X6, 0);

        self.mov_reg(Reg::X0, Reg::X6);
        self.mov_imm64(Reg::X1, 0); // time zone
        self.mov_imm64(Reg::X2, 0); // mach_absolute_time
        self.os_call(OsCall::TimeOfDay);
        self.emit_abort_if_syscall_failed(message);

        self.ldr_imm(Reg::X0, Reg::X6, 0); // tv_sec
        self.ldr_imm32(Reg::X1, Reg::X6, 8); // tv_usec
        self.mov_imm64(Reg::X2, 1000);
        self.mul_reg(Reg::X0, Reg::X0, Reg::X2);
        self.sdiv_reg(Reg::X1, Reg::X1, Reg::X2);
        self.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.add_sp_imm(16);
    }
}
