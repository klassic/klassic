//! What the AArch64 code generator asks of the operating system, and how
//! Darwin on arm64 answers.
//!
//! The generator names an operation (`OsCall`), a purpose (`OpenFor`) or a
//! condition (`OsError`); the numbers behind them, the register that selects a
//! call and the way a failure is reported stay in this file. For Linux the
//! methods that differ hand over to `os_linux.rs`.
//!
//! Darwin's convention: number in `x16`, arguments in `x0..`, trap via
//! `svc #0x80`. A failed call sets the carry flag and leaves the error number
//! in `x0`.

use super::Assembler;
use crate::machine::*;
use crate::macho::ImportSymbol;

impl OsCall {
    /// BSD system call number (bsd/kern/syscalls.master).
    fn number(self) -> u64 {
        match self {
            OsCall::Exit => 1,
            OsCall::Read => 3,
            OsCall::Write => 4,
            OsCall::Open | OsCall::OpenDirectory => 5,
            OsCall::Close | OsCall::CloseDirectory => 6,
            OsCall::Unlink => 10,
            OsCall::Access => 33,
            OsCall::WaitProcess => 7, // `wait4`
            OsCall::Execute => 59,
            OsCall::ChangeDirectory => 12,
            OsCall::Duplicate => 90,
            OsCall::Poll => 230,
            OsCall::Limit => 194,
            OsCall::SetLimit => 195,
            OsCall::Control => 54,
            OsCall::Kill => 37,
            OsCall::SignalAction => 46,
            OsCall::DirectoryEntries => 344, // `getdirentries64`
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
            OsCall::ReceiveFrom => 29,
            OsCall::Accept => 30,
            OsCall::SocketName => 32,
            OsCall::Socket => 97,
            OsCall::Connect => 98,
            OsCall::Bind => 104,
            OsCall::SocketOption => 105,
            OsCall::Listen => 106,
            OsCall::SendTo => 133,
            OsCall::Shutdown => 134,
            OsCall::UserLockWait => 515,
            OsCall::UserLockWake => 516,
            OsCall::Futex => unreachable!("Linux has futexes"),
            OsCall::Random => 500, // `getentropy`
            OsCall::ChangeMode => 15,
            OsCall::Sync => 95,
            OsCall::LockFile => 131,
            OsCall::SetTimes => 138,
            OsCall::Seek => 199,
            OsCall::Truncate => 201,
            OsCall::StatExtended | OsCall::SetTimesAt => unreachable!("made on Linux"),
        }
    }
}

/// Bytes `OsCall::Stat` fills in.
pub(super) const STAT_BUFFER_BYTES: u32 = 144;

/// `struct dirent`'s `d_name`, after a file number and a position of 8 bytes
/// each, two lengths of 2 (Linux has only the record's) and a type of 1.
pub(super) fn directory_name_offset(linux: bool) -> u32 {
    if linux { 19 } else { 21 }
}

/// Longest path the kernel accepts, final NUL included (XNU's
/// `MAXLONGPATHLEN`).
pub(super) const PATH_BYTES: u32 = 8192;

impl Assembler {
    /// Name the call the next `os_trap` makes.
    pub(super) fn os_select(&mut self, call: OsCall) {
        if self.linux {
            return self.linux_select(call);
        }
        self.mov_imm64(Reg::X16, call.number());
    }

    /// Enter the kernel.
    pub(super) fn os_trap(&mut self) {
        if self.linux {
            return self.linux_trap();
        }
        self.svc_0x80();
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
            OsError::Interrupted => 4,    // EINTR
            OsError::BrokenPipe => 32,    // EPIPE
        };
        self.cmp_imm(Reg::X0, number);
        self.branch(target, BranchKind::Conditional(Cond::Eq));
    }

    /// A failed call leaves the number in x0 already.
    pub(super) fn os_error_number(&mut self) {}

    /// Darwin tells the two processes apart in x1, which is 1 in the copy;
    /// x0 is the other one's number in both.
    pub(super) fn os_fork(&mut self) {
        if self.linux {
            return self.linux_fork();
        }
        const FORK: u64 = 2;
        let done = self.new_label();
        self.mov_imm64(Reg::X16, FORK);
        self.svc_0x80();
        let ok = self.new_label();
        self.os_branch_if_ok(ok);
        self.branch(done, BranchKind::Unconditional);
        self.bind(ok);
        self.branch(done, BranchKind::CompareZero(Reg::X1));
        self.mov_imm64(Reg::X0, 0);
        self.bind(done);
    }

    /// SIGINT and SIGTERM, each caught once: afterwards it does what it does
    /// by default. Calls that it interrupts go on.
    pub(super) fn os_catch_stop(&mut self, handler: Label) {
        const SIGINT: u64 = 2;
        const SIGTERM: u64 = 15;
        // Darwin: handler, then a mask and flags of 4 bytes each. Linux: handler,
        // flags, a way back that arm64 does not need, and the mask.
        const DARWIN_FLAGS: u64 = (0x2 | 0x4) << 32; // SA_RESTART | SA_RESETHAND
        const LINUX_FLAGS: u64 = 0x1000_0000 | 0x8000_0000;
        for signal in [SIGINT, SIGTERM] {
            self.sub_sp_imm(32);
            self.branch(handler, BranchKind::FarAddress(Reg::X0));
            self.add_reg_sp_imm(Reg::X1, 0);
            self.str_imm(Reg::X0, Reg::X1, 0);
            let flags = if self.linux {
                LINUX_FLAGS
            } else {
                DARWIN_FLAGS
            };
            self.mov_imm64(Reg::X0, flags);
            self.str_imm(Reg::X0, Reg::X1, 8);
            self.mov_imm64(Reg::X0, 0);
            self.str_imm(Reg::X0, Reg::X1, 16);
            self.str_imm(Reg::X0, Reg::X1, 24);
            self.mov_imm64(Reg::X0, signal);
            self.mov_imm64(Reg::X2, 0);
            self.mov_imm64(Reg::X3, 8);
            if self.linux {
                self.os_call(OsCall::SignalAction);
            } else {
                // The library knows how a handler returns.
                self.call_import(ImportSymbol::Sigaction);
            }
            self.add_sp_imm(32);
        }
    }

    /// The call returns both ends in registers. There is no flag to close
    /// them in a new program, so each is marked after the fact; a process
    /// another thread starts in between keeps them open until it ends.
    pub(super) fn os_pipe(&mut self) {
        if self.linux {
            return self.linux_pipe();
        }
        const PIPE: u64 = 42;
        const FCNTL: u64 = 92;
        const F_SETFD: u64 = 2;
        const FD_CLOEXEC: u64 = 1;
        let done = self.new_label();
        self.mov_imm64(Reg::X16, PIPE);
        self.svc_0x80();
        let ok = self.new_label();
        self.os_branch_if_ok(ok);
        self.branch(done, BranchKind::Unconditional);
        self.bind(ok);
        self.mov_reg(Reg::X6, Reg::X0);
        self.mov_reg(Reg::X7, Reg::X1);
        for end in [Reg::X6, Reg::X7] {
            self.mov_reg(Reg::X0, end);
            self.mov_imm64(Reg::X1, F_SETFD);
            self.mov_imm64(Reg::X2, FD_CLOEXEC);
            self.mov_imm64(Reg::X16, FCNTL);
            self.svc_0x80();
            let ok = self.new_label();
            self.os_branch_if_ok(ok);
            self.branch(done, BranchKind::Unconditional);
            self.bind(ok);
        }
        self.mov_reg(Reg::X0, Reg::X6);
        self.mov_reg(Reg::X1, Reg::X7);
        self.bind(done);
    }

    /// Write how large the main thread's stack may become to the 16 bytes at
    /// the stack pointer.
    pub(super) fn os_stack_limit(&mut self) {
        const RLIMIT_STACK: u64 = 3;
        const GETRLIMIT: u64 = 194;
        const LINUX_GETRLIMIT: u64 = 163;
        self.mov_imm64(Reg::X0, RLIMIT_STACK);
        self.add_reg_sp_imm(Reg::X1, 0);
        let number = if self.linux {
            LINUX_GETRLIMIT
        } else {
            GETRLIMIT
        };
        self.mov_imm64(Reg::X16, number);
        self.os_trap();
    }

    /// `x0 = 1` if the preceding call succeeded, `0` otherwise.
    pub(super) fn cset_syscall_succeeded(&mut self) {
        self.cset(Reg::X0, Cond::Cc);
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
        if self.linux {
            return self.linux_open_arguments(purpose);
        }
        // Darwin's values (bsd/sys/fcntl.h), which are not Linux's.
        const O_RDONLY: u64 = 0;
        const O_WRONLY: u64 = 1;
        const O_APPEND: u64 = 0x8;
        const O_CREAT: u64 = 0x200;
        const O_TRUNC: u64 = 0x400;
        const O_DIRECTORY: u64 = 0x10_0000;
        const O_CLOEXEC: u64 = 0x100_0000;
        let (flags, mode) = match purpose {
            OpenFor::Reading => (O_RDONLY, 0),
            OpenFor::Listing => (O_RDONLY | O_DIRECTORY, 0),
            OpenFor::Writing => (O_WRONLY | O_CREAT | O_TRUNC, 0o644),
            OpenFor::Appending => (O_WRONLY | O_CREAT | O_APPEND, 0o644),
        };
        self.mov_imm64(Reg::X1, flags | O_CLOEXEC);
        self.mov_imm64(Reg::X2, mode);
    }

    /// The arguments of `OsCall::Mkdir` after the path in x0: `rwxr-xr-x`.
    pub(super) fn os_mkdir_arguments(&mut self) {
        self.mov_imm64(Reg::X1, 0o755);
    }

    /// The arguments of `OsCall::Stat`: fill the `STAT_BUFFER_BYTES` at
    /// `buffer` in for `path`. Returns the register the path ends up in.
    pub(super) fn os_stat_arguments(&mut self, path: Reg, buffer: Reg) -> Reg {
        if self.linux {
            return self.linux_stat_arguments(path, buffer);
        }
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
    /// Darwin's `stat64` keeps `st_mode` as a halfword at offset 4, Linux's
    /// `stat` as a word at 16. Its top four bits
    /// are the file type, so a shift isolates them without a mask.
    pub(super) fn os_compare_stat_kind(&mut self, buffer: Reg, kind: FileKind) {
        let bits = match kind {
            FileKind::Directory => 0o4, // S_IFDIR >> 12
            FileKind::Regular => 0o10,  // S_IFREG >> 12
        };
        let mode = if self.linux { 16 } else { 4 };
        self.ldrh_imm(Reg::X0, buffer, mode);
        self.lsr_imm(Reg::X0, Reg::X0, 12);
        self.cmp_imm(Reg::X0, bits);
    }

    /// x0 = milliseconds since the epoch; aborts with `message` on failure.
    ///
    /// The kernel's `gettimeofday` takes a third argument, a
    /// `mach_absolute_time` out-pointer, which must be null rather than
    /// whatever x2 held. `struct timeval` is a 64-bit `tv_sec` and a 32-bit
    /// `tv_usec` followed by padding, or by its upper half on Linux. It lives on the machine stack, because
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

    pub(super) fn os_zone_offset(&mut self) {
        self.mov_imm64(Reg::X0, u64::MAX);
    }
}
