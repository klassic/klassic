//! How Linux on arm64 answers what `os_darwin.rs` describes.
//!
//! The code generator and the collector are written against Darwin's
//! conventions, and this file turns them into Linux's:
//!
//! - A system call has its number in `x8` and enters through `svc #0`. A failed
//!   one returns the negated error number. `linux_trap` turns that into the
//!   carry flag and the plain number.
//! - Calls that only exist in their `*at` form get their arguments moved when
//!   the call is named.
//! - There is no library to import from. `call_import` branches to a routine
//!   written here instead, and `linux_emit_library` adds those a program uses.
//!   Threads, mutexes and condition variables are made of `clone` and `futex`.

use super::Assembler;
use crate::machine::LinuxRoutine;
use crate::machine::*;
use crate::macho::ImportSymbol;

const AT_FDCWD: i64 = -100;

/// `MAP_PRIVATE | MAP_ANONYMOUS`.
const MAP_ANONYMOUS: u64 = 0x22;
const MAP_NORESERVE: u64 = 0x4000;
const SOCK_CLOEXEC: u64 = 0x8_0000;

mod number {
    pub(super) const GETCWD: u64 = 17;
    pub(super) const PIPE2: u64 = 59;
    pub(super) const EXIT_THREAD: u64 = 93;
    pub(super) const FUTEX: u64 = 98;
    pub(super) const NANOSLEEP: u64 = 101;
    pub(super) const CLOCK_GETTIME: u64 = 113;
    pub(super) const SCHED_GETAFFINITY: u64 = 123;
    pub(super) const SCHED_YIELD: u64 = 124;
    pub(super) const MUNMAP: u64 = 215;
    pub(super) const CLONE: u64 = 220;
    pub(super) const MMAP: u64 = 222;
    pub(super) const MPROTECT: u64 = 226;
}

/// System call number (include/uapi/asm-generic/unistd.h).
fn number_of(call: OsCall) -> u64 {
    match call {
        OsCall::Duplicate => 24,                    // `dup3`
        OsCall::Mkdir => 34,                        // `mkdirat`
        OsCall::Unlink | OsCall::Rmdir => 35,       // `unlinkat`
        OsCall::Rename => 38,                       // `renameat`
        OsCall::Access => 48,                       // `faccessat`
        OsCall::Open | OsCall::OpenDirectory => 56, // `openat`
        OsCall::Close | OsCall::CloseDirectory => 57,
        OsCall::DirectoryEntries => 61, // `getdents64`
        OsCall::Read => 63,
        OsCall::Write => 64,
        OsCall::Poll => 73, // `ppoll`
        OsCall::Limit => 163,
        OsCall::SetLimit => 164,
        OsCall::Control => 29,
        OsCall::Stat => 79, // `newfstatat`
        OsCall::StatDescriptor => 80,
        OsCall::Exit => 94, // `exit_group`
        OsCall::TimeOfDay => 169,
        OsCall::Unmap => number::MUNMAP,
        OsCall::Execute => 221,
        OsCall::ChangeDirectory => 49,
        OsCall::Kill => 129,
        OsCall::SignalAction => 134,
        OsCall::Map => number::MMAP,
        OsCall::Advise => 233,
        OsCall::WaitProcess => 260, // `wait4`
        OsCall::Socket => 198,
        OsCall::Bind => 200,
        OsCall::Listen => 201,
        OsCall::Connect => 203,
        OsCall::SocketName => 204,
        OsCall::SendTo => 206,
        OsCall::ReceiveFrom => 207,
        OsCall::SocketOption => 208,
        OsCall::Shutdown => 210,
        OsCall::Futex => number::FUTEX,
        OsCall::UserLockWait | OsCall::UserLockWake => unreachable!("{call:?} is made on Darwin"),
        OsCall::Random => 278, // `getrandom`
        OsCall::LockFile => 32,
        OsCall::Truncate => 46,
        OsCall::ChangeMode => 53, // `fchmodat`
        OsCall::Seek => 62,
        OsCall::Sync => 82,
        OsCall::SetTimesAt => 88,
        OsCall::StatExtended => 291,
        OsCall::SetTimes => unreachable!("{call:?} is made on Darwin"),
        OsCall::Accept => 242, // `accept4`
    }
}

/// The routines standing for library functions, in the order they were first
/// called.
#[derive(Default)]
pub(super) struct Library {
    pub(super) routines: Vec<(LinuxRoutine, Label)>,
}

impl Assembler {
    pub(super) fn linux_select(&mut self, call: OsCall) {
        match call {
            OsCall::Open | OsCall::OpenDirectory => {
                self.mov_reg(Reg::X3, Reg::X2);
                self.linux_path_at();
            }
            OsCall::Mkdir | OsCall::Access | OsCall::ChangeMode => self.linux_path_at(),
            OsCall::Unlink | OsCall::Rmdir => {
                const AT_REMOVEDIR: u64 = 0x200;
                let flags = if call == OsCall::Rmdir {
                    AT_REMOVEDIR
                } else {
                    0
                };
                self.mov_imm64(Reg::X1, flags);
                self.linux_path_at();
            }
            OsCall::Rename => {
                self.mov_reg(Reg::X3, Reg::X1);
                self.mov_imm64(Reg::X2, AT_FDCWD as u64);
                self.mov_reg(Reg::X1, Reg::X0);
                self.mov_imm64(Reg::X0, AT_FDCWD as u64);
            }
            OsCall::Duplicate => self.mov_imm64(Reg::X2, 0),
            OsCall::Poll => {
                // `ppoll` takes a `struct timespec`, or none for no limit. Who
                // sets one has put it before the list. No signal mask.
                let limited = self.new_label();
                self.sub_reg_imm(Reg::X3, Reg::X0, 16);
                self.cmp_imm(Reg::X2, 0);
                self.mov_reg(Reg::X2, Reg::X3);
                self.branch(limited, BranchKind::Conditional(Cond::Ge));
                self.mov_imm64(Reg::X2, 0);
                self.bind(limited);
                self.mov_imm64(Reg::X3, 0);
                self.mov_imm64(Reg::X4, 0);
            }
            // Most of the heap and its metadata is never touched.
            OsCall::Map => self.mov_imm64(Reg::X3, MAP_ANONYMOUS | MAP_NORESERVE),
            OsCall::Accept => self.mov_imm64(Reg::X3, SOCK_CLOEXEC),
            _ => {}
        }
        self.mov_imm64(Reg::X16, number_of(call));
    }

    /// (path, x) -> (the working directory, path, x)
    fn linux_path_at(&mut self) {
        self.mov_reg(Reg::X2, Reg::X1);
        self.mov_reg(Reg::X1, Reg::X0);
        self.mov_imm64(Reg::X0, AT_FDCWD as u64);
    }

    /// Enter the kernel for the call numbered in x16. As on Darwin, only x0
    /// (x1 there too), x16, x17 and the flags change.
    pub(super) fn linux_trap(&mut self) {
        self.mov_reg(Reg::X17, Reg::X8);
        self.mov_reg(Reg::X8, Reg::X16);
        self.word(0xd400_0001); // svc #0
        self.mov_reg(Reg::X8, Reg::X17);
        self.word(0xb13f_fc1f); // cmn x0, #4095: carry for -4095..=-1
        self.word(0xda80_3400); // cneg x0, x0, cs
    }

    fn linux_call(&mut self, number: u64) {
        self.mov_imm64(Reg::X16, number);
        self.linux_trap();
    }

    /// `clone` with nothing shared is a `fork`; the copy sees 0.
    pub(super) fn linux_fork(&mut self) {
        const SIGCHLD: u64 = 17;
        self.push_group(&[Reg::X2, Reg::X3]);
        self.push(Reg::X4);
        self.mov_imm64(Reg::X0, SIGCHLD);
        for reg in [Reg::X1, Reg::X2, Reg::X3, Reg::X4] {
            self.mov_imm64(reg, 0);
        }
        self.linux_call(number::CLONE);
        self.pop(Reg::X4);
        self.pop_group(&[Reg::X2, Reg::X3]);
    }

    pub(super) fn linux_pipe(&mut self) {
        const O_CLOEXEC: u64 = 0x8_0000;
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X6, 0);
        self.mov_reg(Reg::X0, Reg::X6);
        self.mov_imm64(Reg::X1, O_CLOEXEC);
        self.linux_call(number::PIPE2);
        let done = self.new_label();
        self.branch(done, BranchKind::Conditional(Cond::Hs));
        self.ldr_imm32(Reg::X0, Reg::X6, 0);
        self.ldr_imm32(Reg::X1, Reg::X6, 4);
        self.bind(done);
        self.add_sp_imm(16);
    }

    pub(super) fn linux_open_arguments(&mut self, purpose: OpenFor) {
        // arm64's values, of which `O_DIRECTORY` is not x86-64's.
        const O_RDONLY: u64 = 0;
        const O_WRONLY: u64 = 1;
        const O_CREAT: u64 = 0x40;
        const O_TRUNC: u64 = 0x200;
        const O_APPEND: u64 = 0x400;
        const O_DIRECTORY: u64 = 0x4000;
        const O_CLOEXEC: u64 = 0x8_0000;
        let (flags, mode) = match purpose {
            OpenFor::Reading => (O_RDONLY, 0),
            OpenFor::Listing => (O_RDONLY | O_DIRECTORY, 0),
            OpenFor::Writing => (O_WRONLY | O_CREAT | O_TRUNC, 0o644),
            OpenFor::Appending => (O_WRONLY | O_CREAT | O_APPEND, 0o644),
        };
        self.mov_imm64(Reg::X1, flags | O_CLOEXEC);
        self.mov_imm64(Reg::X2, mode);
    }

    pub(super) fn linux_stat_arguments(&mut self, path: Reg, buffer: Reg) -> Reg {
        self.mov_imm64(Reg::X0, AT_FDCWD as u64);
        self.mov_reg(Reg::X1, path);
        self.mov_reg(Reg::X2, buffer);
        self.mov_imm64(Reg::X3, 0);
        Reg::X1
    }

    /// The kernel starts a program with the argument count at the stack
    /// pointer, then the arguments, a null, the environment and a null.
    pub(super) fn linux_capture_entry_arguments(&mut self) {
        self.add_reg_sp_imm(Reg::X9, 0);
        self.ldr_imm(Reg::X21, Reg::X9, 0);
        self.add_reg_imm(Reg::X22, Reg::X9, 8);
        self.lsl_imm(Reg::X10, Reg::X21, 3);
        self.add_reg(Reg::X23, Reg::X22, Reg::X10);
        self.add_reg_imm(Reg::X23, Reg::X23, 8);
    }

    /// Call the routine that stands for a library function.
    pub(super) fn linux_call_library(&mut self, symbol: ImportSymbol) {
        let routine = self.linux_library_routine(match symbol {
            ImportSymbol::ClockGettime => LinuxRoutine::ClockGettime,
            ImportSymbol::SchedYield => LinuxRoutine::SchedYield,
            ImportSymbol::Getcwd => LinuxRoutine::Getcwd,
            ImportSymbol::Usleep => LinuxRoutine::Usleep,
            ImportSymbol::SysctlByName => LinuxRoutine::SysctlByName,
            ImportSymbol::PthreadCreate => LinuxRoutine::PthreadCreate,
            ImportSymbol::PthreadMutexLock => LinuxRoutine::PthreadMutexLock,
            ImportSymbol::PthreadMutexUnlock => LinuxRoutine::PthreadMutexUnlock,
            ImportSymbol::PthreadCondWait => LinuxRoutine::PthreadCondWait,
            ImportSymbol::PthreadCondBroadcast => LinuxRoutine::PthreadCondBroadcast,
            ImportSymbol::PthreadDetach => LinuxRoutine::PthreadDetach,
            ImportSymbol::PthreadAttrInit => LinuxRoutine::PthreadAttrInit,
            ImportSymbol::PthreadAttrSetStackSize => LinuxRoutine::PthreadAttrSetStackSize,
            ImportSymbol::PthreadMutexInit => LinuxRoutine::PthreadMutexInit,
            ImportSymbol::PthreadMutexDestroy => LinuxRoutine::PthreadMutexDestroy,
            ImportSymbol::PthreadCondInit => LinuxRoutine::PthreadCondInit,
            ImportSymbol::PthreadCondDestroy => LinuxRoutine::PthreadCondDestroy,
            other => unreachable!("no program calls {} on Linux", other.name()),
        });
        self.branch(routine, BranchKind::Link);
        self.bt_pending = false;
    }

    pub(super) fn linux_library_routine(&mut self, symbol: LinuxRoutine) -> Label {
        let routines = &self.linux_library.routines;
        if let Some(&(_, label)) = routines.iter().find(|(known, _)| *known == symbol) {
            return label;
        }
        let label = self.new_label();
        self.linux_library.routines.push((symbol, label));
        label
    }

    /// Emit the routines called so far, and those they call themselves.
    pub(super) fn linux_emit_library(&mut self) {
        let mut emitted = 0;
        while let Some(&(symbol, label)) = self.linux_library.routines.get(emitted) {
            self.bind(label);
            self.linux_emit_routine(symbol);
            emitted += 1;
        }
    }

    /// One routine with the C library's signature: arguments in x0.., result
    /// in x0, and only x0-x17 and the flags changed.
    fn linux_emit_routine(&mut self, symbol: LinuxRoutine) {
        match symbol {
            LinuxRoutine::ClockGettime => {
                self.linux_call(number::CLOCK_GETTIME);
                self.ret();
            }
            LinuxRoutine::SchedYield => {
                self.linux_call(number::SCHED_YIELD);
                self.ret();
            }
            LinuxRoutine::Getcwd => self.linux_emit_getcwd(),
            LinuxRoutine::Usleep => self.linux_emit_usleep(),
            LinuxRoutine::SysctlByName => self.linux_emit_processor_count(),
            LinuxRoutine::PthreadCreate => self.linux_emit_thread_create(),
            LinuxRoutine::PthreadMutexLock => self.linux_emit_lock(),
            LinuxRoutine::PthreadMutexUnlock => self.linux_emit_unlock(),
            LinuxRoutine::PthreadCondWait => self.linux_emit_wait(),
            LinuxRoutine::PthreadCondBroadcast => self.linux_emit_broadcast(),
            // A thread gives its own memory back, its stack always has the
            // size asked for, and a mutex or condition of zeros is ready to
            // use.
            LinuxRoutine::PthreadDetach
            | LinuxRoutine::PthreadAttrInit
            | LinuxRoutine::PthreadAttrSetStackSize
            | LinuxRoutine::PthreadMutexInit
            | LinuxRoutine::PthreadMutexDestroy
            | LinuxRoutine::PthreadCondInit
            | LinuxRoutine::PthreadCondDestroy => {
                self.mov_imm64(Reg::X0, 0);
                self.ret();
            }
        }
    }

    /// (buffer, size) -> buffer, or null
    fn linux_emit_getcwd(&mut self) {
        let failed = self.new_label();
        self.mov_reg(Reg::X9, Reg::X0);
        self.linux_call(number::GETCWD);
        self.branch(failed, BranchKind::Conditional(Cond::Hs));
        self.mov_reg(Reg::X0, Reg::X9);
        self.ret();
        self.bind(failed);
        self.mov_imm64(Reg::X0, 0);
        self.ret();
    }

    /// (microseconds, less than a second)
    fn linux_emit_usleep(&mut self) {
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X9, 0);
        self.mov_imm64(Reg::X1, 0);
        self.str_imm(Reg::X1, Reg::X9, 0);
        self.mov_imm64(Reg::X2, 1000);
        self.mul_reg(Reg::X0, Reg::X0, Reg::X2);
        self.str_imm(Reg::X0, Reg::X9, 8);
        self.mov_reg(Reg::X0, Reg::X9);
        self.linux_call(number::NANOSLEEP);
        self.add_sp_imm(16);
        self.ret();
    }

    /// `sysctlbyname("hw.logicalcpu", int *, ...)`: how many processors this
    /// process may run on.
    fn linux_emit_processor_count(&mut self) {
        const MASK_BYTES: u32 = 1024;
        let failed = self.new_label();
        let word = self.new_label();
        let bit = self.new_label();
        let next = self.new_label();
        let done = self.new_label();
        self.mov_reg(Reg::X9, Reg::X1);
        self.sub_sp_imm(MASK_BYTES);
        self.mov_imm64(Reg::X0, 0);
        self.mov_imm64(Reg::X1, u64::from(MASK_BYTES));
        self.add_reg_sp_imm(Reg::X2, 0);
        self.linux_call(number::SCHED_GETAFFINITY); // -> bytes of the mask
        self.branch(failed, BranchKind::Conditional(Cond::Hs));
        self.add_reg_sp_imm(Reg::X2, 0);
        self.add_reg(Reg::X3, Reg::X2, Reg::X0);
        self.mov_imm64(Reg::X4, 0);
        self.bind(word);
        self.cmp_reg(Reg::X2, Reg::X3);
        self.branch(done, BranchKind::Conditional(Cond::Hs));
        self.ldr_post_increment(Reg::X5, Reg::X2);
        self.bind(bit);
        self.branch(next, BranchKind::CompareZero(Reg::X5));
        self.sub_reg_imm(Reg::X6, Reg::X5, 1); // clear the lowest set bit
        self.and_reg(Reg::X5, Reg::X5, Reg::X6);
        self.add_reg_imm(Reg::X4, Reg::X4, 1);
        self.branch(bit, BranchKind::Unconditional);
        self.bind(next);
        self.branch(word, BranchKind::Unconditional);
        self.bind(done);
        self.word(0xb900_0000 | ((Reg::X9 as u32) << 5) | Reg::X4 as u32); // str w4, [x9]
        self.mov_imm64(Reg::X0, 0);
        self.bind(failed);
        self.add_sp_imm(MASK_BYTES);
        self.ret();
    }

    /// (where to put the thread's number, attributes, function, argument) ->
    /// 0, or an error number. The stack is mapped here and unmapped by the
    /// thread itself when its function has returned.
    fn linux_emit_thread_create(&mut self) {
        const STACK_BYTES: u64 = super::asm::THREAD_STACK_BYTES;
        /// A whole page of any size arm64 kernels use.
        const GUARD_BYTES: u64 = 64 << 10;
        const MAP_STACK: u64 = 0x2_0000;
        // CLONE_VM | FS | FILES | SIGHAND | THREAD | SYSVSEM
        const THREAD: u64 = 0x100 | 0x200 | 0x400 | 0x800 | 0x1_0000 | 0x4_0000;
        let failed = self.new_label();
        let unmap = self.new_label();
        let child = self.new_label();
        self.mov_reg(Reg::X9, Reg::X0);
        self.mov_reg(Reg::X10, Reg::X2);
        self.mov_reg(Reg::X11, Reg::X3);

        self.mov_imm64(Reg::X0, 0);
        self.mov_imm64(Reg::X1, STACK_BYTES);
        self.mov_imm64(Reg::X2, super::PROT_READ_WRITE);
        self.mov_imm64(Reg::X3, MAP_ANONYMOUS | MAP_NORESERVE | MAP_STACK);
        self.mov_imm64(Reg::X4, u64::MAX);
        self.mov_imm64(Reg::X5, 0);
        self.linux_call(number::MMAP);
        self.branch(failed, BranchKind::Conditional(Cond::Hs));
        self.mov_reg(Reg::X12, Reg::X0);
        self.mov_imm64(Reg::X1, GUARD_BYTES);
        self.mov_imm64(Reg::X2, 0);
        self.linux_call(number::MPROTECT);
        self.branch(unmap, BranchKind::Conditional(Cond::Hs));

        self.mov_imm64(Reg::X1, STACK_BYTES - 32);
        self.add_reg(Reg::X1, Reg::X12, Reg::X1);
        self.str_imm(Reg::X10, Reg::X1, 0);
        self.str_imm(Reg::X11, Reg::X1, 8);
        self.str_imm(Reg::X12, Reg::X1, 16);
        self.mov_imm64(Reg::X0, THREAD);
        for reg in [Reg::X2, Reg::X3, Reg::X4] {
            self.mov_imm64(reg, 0);
        }
        self.linux_call(number::CLONE);
        self.branch(unmap, BranchKind::Conditional(Cond::Hs));
        self.branch(child, BranchKind::CompareZero(Reg::X0));
        self.str_imm(Reg::X0, Reg::X9, 0);
        self.mov_imm64(Reg::X0, 0);
        self.ret();

        self.bind(unmap);
        self.push(Reg::X0);
        self.mov_reg(Reg::X0, Reg::X12);
        self.mov_imm64(Reg::X1, STACK_BYTES);
        self.linux_call(number::MUNMAP);
        self.pop(Reg::X0);
        self.bind(failed);
        self.ret();

        self.bind(child);
        self.mov_imm64(Reg::X29, 0); // the outermost frame
        self.add_reg_sp_imm(Reg::X9, 0);
        self.ldr_imm(Reg::X16, Reg::X9, 0);
        self.ldr_imm(Reg::X0, Reg::X9, 8);
        self.word(0xd63f_0200); // blr x16
        // From here on there is no stack.
        self.add_reg_sp_imm(Reg::X9, 0);
        self.ldr_imm(Reg::X0, Reg::X9, 16);
        self.mov_imm64(Reg::X1, STACK_BYTES);
        self.linux_call(number::MUNMAP);
        self.mov_imm64(Reg::X0, 0);
        self.linux_call(number::EXIT_THREAD);
    }

    // A mutex is a word: 0 when free, 1 when held, 2 when held and somebody
    // may be waiting.

    fn linux_emit_lock(&mut self) {
        let try_free = self.new_label();
        let contended = self.new_label();
        let held = self.new_label();
        self.mov_reg(Reg::X9, Reg::X0);
        self.bind(try_free);
        self.linux_load_exclusive(Reg::X1, Reg::X9);
        self.branch(contended, BranchKind::CompareNonZero(Reg::X1));
        self.mov_imm64(Reg::X2, 1);
        self.linux_store_exclusive(Reg::X2, Reg::X9, try_free);
        self.branch(held, BranchKind::Unconditional);

        self.bind(contended);
        self.linux_load_exclusive(Reg::X1, Reg::X9);
        self.mov_imm64(Reg::X2, 2);
        self.linux_store_exclusive(Reg::X2, Reg::X9, contended);
        self.branch(held, BranchKind::CompareZero(Reg::X1));
        self.linux_futex_wait(Reg::X9, Reg::X2);
        self.branch(contended, BranchKind::Unconditional);
        self.bind(held);
        self.mov_imm64(Reg::X0, 0);
        self.ret();
    }

    fn linux_emit_unlock(&mut self) {
        let release = self.new_label();
        let done = self.new_label();
        self.mov_reg(Reg::X9, Reg::X0);
        self.mov_imm64(Reg::X2, 0);
        self.bind(release);
        self.linux_load_exclusive(Reg::X1, Reg::X9);
        self.linux_store_exclusive(Reg::X2, Reg::X9, release);
        self.cmp_imm(Reg::X1, 2);
        self.branch(done, BranchKind::Conditional(Cond::Ne));
        self.linux_futex_wake(Reg::X9, 1);
        self.bind(done);
        self.mov_imm64(Reg::X0, 0);
        self.ret();
    }

    // A condition is a word that every broadcast changes, so a waiter that
    // read it before giving up the mutex cannot miss one.

    /// (condition, mutex). May return without a broadcast, like any
    /// condition variable.
    fn linux_emit_wait(&mut self) {
        let lock = self.linux_library_routine(LinuxRoutine::PthreadMutexLock);
        let unlock = self.linux_library_routine(LinuxRoutine::PthreadMutexUnlock);
        self.push_frame_record();
        self.ldr_imm32(Reg::X2, Reg::X0, 0);
        for reg in [Reg::X1, Reg::X0, Reg::X2] {
            self.push(reg);
        }
        self.mov_reg(Reg::X0, Reg::X1);
        self.branch(unlock, BranchKind::Link);
        self.pop(Reg::X2);
        self.pop(Reg::X9);
        self.linux_futex_wait(Reg::X9, Reg::X2);
        self.pop(Reg::X0);
        self.branch(lock, BranchKind::Link);
        self.pop_frame_record();
        self.ret();
    }

    fn linux_emit_broadcast(&mut self) {
        let change = self.new_label();
        self.mov_reg(Reg::X9, Reg::X0);
        self.bind(change);
        self.linux_load_exclusive(Reg::X1, Reg::X9);
        self.add_reg_imm(Reg::X1, Reg::X1, 1);
        self.linux_store_exclusive(Reg::X1, Reg::X9, change);
        self.linux_futex_wake(Reg::X9, i32::MAX as u64);
        self.mov_imm64(Reg::X0, 0);
        self.ret();
    }

    /// `ldaxr wt, [xn]`
    fn linux_load_exclusive(&mut self, value: Reg, address: Reg) {
        self.word(0x885f_fc00 | ((address as u32) << 5) | value as u32);
    }

    /// `stlxr w3, wt, [xn]`, going back to `again` when it did not store.
    fn linux_store_exclusive(&mut self, value: Reg, address: Reg, again: Label) {
        let status = Reg::X3;
        self.word(0x8800_fc00 | ((status as u32) << 16) | ((address as u32) << 5) | value as u32);
        self.branch(again, BranchKind::CompareNonZero(status));
    }

    /// Sleep while the word at `address` is `expected`. Changes x0, x1, x3.
    fn linux_futex_wait(&mut self, address: Reg, expected: Reg) {
        const FUTEX_WAIT_PRIVATE: u64 = 128;
        self.mov_reg(Reg::X0, address);
        self.mov_imm64(Reg::X1, FUTEX_WAIT_PRIVATE);
        self.mov_reg(Reg::X2, expected);
        self.mov_imm64(Reg::X3, 0); // no time limit
        self.linux_call(number::FUTEX);
    }

    fn linux_futex_wake(&mut self, address: Reg, waiters: u64) {
        const FUTEX_WAKE_PRIVATE: u64 = 129;
        self.mov_reg(Reg::X0, address);
        self.mov_imm64(Reg::X1, FUTEX_WAKE_PRIVATE);
        self.mov_imm64(Reg::X2, waiters);
        self.linux_call(number::FUTEX);
    }
}
