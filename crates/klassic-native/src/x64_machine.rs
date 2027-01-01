//! `Machine` for x86-64 Linux and Windows: the shared code generator's
//! operations written over the x86-64 assembler, system-call helpers and
//! collector leaves in `lib.rs`.
//!
//! Registers map as `x0-x3` = rax rcx rdx rbx, `x4 x5` = rsi rdi, `x6-x9` =
//! r8-r11, `x10-x12` = r13-r15 and `x29` = rbp, which is what the portable
//! collector routines expect of `V0`-`V11`. r12 is this file's scratch: no
//! generator register maps to it and nothing keeps a value in it between two
//! operations. The current thread's record is reached through FS on Linux and
//! through a TLS slot, or at its fixed place, on Windows.
//!
//! On Windows a system call is a call to one of the `win_*` routines in
//! `lib.rs`. They take their arguments where Linux takes a system call's, keep
//! every register but rax and answer a failure with a negated Linux error
//! number, so what follows a call is the same on both systems.
//!
//! The legacy collector wants r13-r15 for its colours. Here they are ordinary
//! registers, loaded with the colours around each of its routines.

use crate::debug_info::DebugInfo;
use crate::foreign_abi::{Convention, ForeignArg, Move, Place, StructResult};
use crate::gc_codegen::production::thread_offsets;
use crate::gc_options::GcOptions;
use crate::machine::{
    Address, BranchKind, Collector, CollectorEntries, Cond, FRAME_LIMIT, FileKind, ForeignFunction,
    Label, Machine, NativeCall, NetCall, OpenFor, OsCall, OsError, Reg, ThreadRoutines, Width,
};
use crate::root_lifetimes::{Event, FlowLog};
use crate::{
    Condition, DataLabel, GenerationalRuntime, NativeArchitecture, NativeTarget,
    NativeTargetContext, Reg as R, Reloc, RelocTarget, X64Runtime,
};

const SCRATCH: R = R::R12;
/// Scratch SSE register; the generator numbers its own from 0.
const SCRATCH_D: u32 = 15;

/// The generator's registers, for routines that keep them all.
const ALL: [R; 13] = [
    R::Rax,
    R::Rcx,
    R::Rdx,
    R::Rbx,
    R::Rsi,
    R::Rdi,
    R::R8,
    R::R9,
    R::R10,
    R::R11,
    R::R13,
    R::R14,
    R::R15,
];

/// What set the condition flags last, where that changes how a condition
/// reads.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Flags {
    Compared,
    /// AArch64 sets the carry when an addition overflows and x86 does too,
    /// but AArch64's "carry clear" is x86's "above or equal" only here:
    /// after a subtraction the two carries are opposite.
    Added,
    /// A comparison of two doubles not yet emitted. The operand order that
    /// makes a NaN fail depends on the condition.
    Doubles(u32, u32),
}

pub(crate) type X64Linux = X64<false>;
pub(crate) type X64Windows = X64<true>;

pub(crate) struct X64<const WINDOWS: bool> {
    generator: X64Runtime,
    flags: Flags,
    call: Option<OsCall>,
    /// Constant data, laid out by `into_executable`, and the labels into it.
    rodata: Vec<u8>,
    rodata_labels: Vec<(DataLabel, usize)>,
    /// Whether the program calls C libraries, which may start threads.
    foreign: bool,
    /// Register-keeping wrappers: (block, unblock, heap write).
    wrappers: Option<[Label; 3]>,
    /// Routines that take a frame of so many bytes on Windows.
    large_frames: Vec<(u32, Label)>,
}

impl<const WINDOWS: bool> X64<WINDOWS> {
    fn target() -> NativeTargetContext {
        NativeTargetContext::for_target(if WINDOWS {
            NativeTarget::WindowsX86_64
        } else {
            NativeTarget::LinuxX86_64
        })
    }
}

impl<const WINDOWS: bool> Default for X64<WINDOWS> {
    fn default() -> Self {
        let platform = Self::target().platform;
        let mut generator = X64Runtime::new(platform);
        generator.gc_generational = false;
        Self {
            generator,
            flags: Flags::Compared,
            call: None,
            rodata: Vec::new(),
            rodata_labels: Vec::new(),
            foreign: false,
            wrappers: None,
            large_frames: Vec::new(),
        }
    }
}

fn r(reg: Reg) -> R {
    match reg {
        Reg::X0 => R::Rax,
        Reg::X1 => R::Rcx,
        Reg::X2 => R::Rdx,
        Reg::X3 => R::Rbx,
        Reg::X4 => R::Rsi,
        Reg::X5 => R::Rdi,
        Reg::X6 => R::R8,
        Reg::X7 => R::R9,
        Reg::X8 => R::R10,
        Reg::X9 => R::R11,
        Reg::X10 => R::R13,
        Reg::X11 => R::R14,
        Reg::X12 => R::R15,
        Reg::X29 => R::Rbp,
        other => unreachable!("{other:?} has no x86-64 counterpart"),
    }
}

impl<const WINDOWS: bool> X64<WINDOWS> {
    /// The routine that moves the stack pointer down by `bytes`.
    fn large_frame(&mut self, bytes: u32) -> Label {
        if let Some((_, routine)) = self.large_frames.iter().find(|(size, _)| *size == bytes) {
            return *routine;
        }
        let routine = self.new_label();
        self.large_frames.push((bytes, routine));
        routine
    }

    fn emit_large_frames(&mut self) {
        for (bytes, routine) in std::mem::take(&mut self.large_frames) {
            self.bind(routine);
            self.asm().pop_reg(SCRATCH);
            for step in std::iter::repeat_n(4096, bytes as usize / 4096) {
                self.sub_sp_imm(step);
            }
            self.asm().push_reg(SCRATCH);
            self.asm().ret();
        }
    }

    /// What `enter_from_library` saves, and what makes the stack pointer a
    /// multiple of 16 again after a return address.
    const LIBRARY_FRAME: i32 = if WINDOWS {
        8 * 8 + 10 * 16 + 8
    } else {
        6 * 8 + 8
    };

    /// General register `number` of those that carry arguments.
    fn library_register(number: u32) -> R {
        const SYSTEM_V: [R; 6] = [R::Rdi, R::Rsi, R::Rdx, R::Rcx, R::R8, R::R9];
        const WINDOWS_X64: [R; 4] = [R::Rcx, R::Rdx, R::R8, R::R9];
        match WINDOWS {
            true => WINDOWS_X64[number as usize],
            false => SYSTEM_V[number as usize],
        }
    }

    /// Store at the stack top the registers a function must keep, or load
    /// them.
    fn library_frame(&mut self, load: bool) {
        const KEPT: [R; 8] = [
            R::Rbx,
            R::Rbp,
            R::R12,
            R::R13,
            R::R14,
            R::R15,
            R::Rdi,
            R::Rsi,
        ];
        for (at, reg) in KEPT[..if WINDOWS { 8 } else { 6 }].iter().enumerate() {
            let at = 8 * at as i32;
            if load {
                self.asm().load_ptr(*reg, R::Rsp, at);
            } else {
                self.asm().store_ptr(R::Rsp, at, *reg);
            }
        }
        if WINDOWS {
            for number in 6..16_u8 {
                // movups between xmm`number` and [rsp + offset]
                if number >= 8 {
                    self.asm().byte(0x44);
                }
                self.asm().bytes(&[0x0f, if load { 0x10 } else { 0x11 }]);
                self.asm().bytes(&[0x84 | ((number & 7) << 3), 0x24]);
                let at = 8 * 8 + 16 * (i32::from(number) - 6);
                self.asm().bytes(&at.to_le_bytes());
            }
        }
    }

    pub(crate) fn asm(&mut self) -> &mut crate::Assembler {
        &mut self.generator.asm
    }

    /// `[base + (index << shift) + offset]` operand of a one-byte or
    /// `0f`-prefixed opcode.
    fn indexed(&mut self, rex: u8, opcode: &[u8], reg: u8, place: (R, R, u32, u32)) {
        let (base, index, shift, offset) = place;
        let (b, x) = (base as u8, index as u8);
        assert!(index != R::Rsp && offset < 128 && shift < 4);
        let asm = self.asm();
        asm.byte(rex | ((reg >> 3) << 2) | ((x >> 3) << 1) | (b >> 3));
        asm.bytes(opcode);
        asm.byte(0x44 | ((reg & 7) << 3)); // disp8, SIB
        asm.byte(((shift as u8) << 6) | ((x & 7) << 3) | (b & 7));
        asm.byte(offset as u8);
    }

    fn lea(&mut self, dst: R, base: R, disp: i32) {
        if disp == 0 {
            if dst != base {
                self.asm().mov_reg_reg(dst, base);
            }
        } else {
            self.asm().lea(dst, base, disp);
        }
    }

    fn mov(&mut self, dst: R, src: R) {
        if dst != src {
            self.asm().mov_reg_reg(dst, src);
        }
    }

    /// `dst = lhs op rhs` for a commutative two-operand instruction.
    fn commutative(&mut self, dst: Reg, lhs: Reg, rhs: Reg, op: fn(&mut crate::Assembler, R, R)) {
        let (dst, lhs, rhs) = (r(dst), r(lhs), r(rhs));
        if dst == rhs {
            op(self.asm(), dst, lhs);
        } else {
            self.mov(dst, lhs);
            op(self.asm(), dst, rhs);
        }
    }

    fn subtract(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        let (dst, lhs, mut rhs) = (r(dst), r(lhs), r(rhs));
        if dst == rhs && dst != lhs {
            self.mov(SCRATCH, rhs);
            rhs = SCRATCH;
        }
        self.mov(dst, lhs);
        self.asm().sub_reg_reg(dst, rhs);
    }

    /// Run a one-operand multiply or divide, which works on rdx:rax. The
    /// operand is in the scratch register, `lhs` in rax. The answer comes
    /// from `result`.
    fn wide(&mut self, dst: Reg, lhs: Reg, rhs: Reg, result: R, op: impl FnOnce(&mut Self)) {
        let (dst, lhs, rhs) = (r(dst), r(lhs), r(rhs));
        self.mov(SCRATCH, rhs);
        let kept: Vec<R> = [R::Rax, R::Rdx].into_iter().filter(|&x| x != dst).collect();
        for &reg in &kept {
            self.asm().push_reg(reg);
        }
        self.mov(R::Rax, lhs);
        op(self);
        self.mov(dst, result);
        for &reg in kept.iter().rev() {
            self.asm().pop_reg(reg);
        }
    }

    /// `prefix [REX] 0f opcode` between two SSE registers, or an SSE and a
    /// general one when `wide` asks for a 64-bit operand.
    fn sse(&mut self, prefix: u8, wide: bool, opcode: u8, reg: u32, rm: u32) {
        let rex = (u8::from(wide) << 3) | (((reg >> 3) << 2) as u8) | ((rm >> 3) as u8);
        let asm = self.asm();
        asm.byte(prefix);
        if rex != 0 {
            asm.byte(0x40 | rex);
        }
        asm.bytes(&[0x0f, opcode]);
        asm.modrm((reg & 7) as u8, (rm & 7) as u8);
    }

    fn move_double(&mut self, dst: u32, src: u32) {
        if dst != src {
            // movaps, which does not wait for what `dst` held
            let rex = (((dst >> 3) << 2) | (src >> 3)) as u8;
            if rex != 0 {
                self.asm().byte(0x40 | rex);
            }
            self.asm().bytes(&[0x0f, 0x28]);
            self.asm().modrm((dst & 7) as u8, (src & 7) as u8);
        }
    }

    fn double_op(&mut self, opcode: u8, dst: u32, lhs: u32, rhs: u32) {
        if dst == rhs && dst != lhs {
            self.move_double(SCRATCH_D, rhs);
            self.move_double(dst, lhs);
            self.sse(0xf2, false, opcode, dst, SCRATCH_D);
        } else {
            self.move_double(dst, lhs);
            self.sse(0xf2, false, opcode, dst, rhs);
        }
    }

    /// `op r12, 63` on the bits of a double: `btr` clears the sign (6),
    /// `btc` flips it (7).
    fn sign_op(&mut self, extension: u8, dst: u32, src: u32) {
        self.sse(0x66, true, 0x7e, src, SCRATCH as u32); // movq r12, src
        self.asm()
            .bytes(&[0x49, 0x0f, 0xba, 0xc0 | (extension << 3) | 4, 63]);
        self.sse(0x66, true, 0x6e, dst, SCRATCH as u32); // movq dst, r12
    }

    /// `roundsd dst, src, mode` (SSE4.1).
    fn round_double(&mut self, dst: u32, src: u32, mode: u8) {
        let rex = 0x40 | (((dst >> 3) << 2) as u8) | ((src >> 3) as u8);
        let asm = self.asm();
        asm.byte(0x66);
        if rex != 0x40 {
            asm.byte(rex);
        }
        asm.bytes(&[0x0f, 0x3a, 0x0b]);
        asm.modrm((dst & 7) as u8, (src & 7) as u8);
        asm.byte(mode);
    }

    /// The x86 condition for `cond` and, for an equality of doubles, whether
    /// the parity flag has to agree. Emits a pending comparison of doubles.
    fn condition(&mut self, cond: Cond) -> (Condition, bool) {
        match self.flags {
            Flags::Doubles(n, m) => {
                let (lhs, rhs, condition) = match cond {
                    // An unordered comparison sets ZF, PF and CF, so "above"
                    // fails for it and "below" does not: swap to use the first.
                    Cond::Mi => (m, n, Condition::Above),
                    Cond::Ls => (m, n, Condition::AboveOrEqual),
                    Cond::Gt => (n, m, Condition::Above),
                    Cond::Ge => (n, m, Condition::AboveOrEqual),
                    Cond::Eq => (n, m, Condition::Equal),
                    Cond::Ne => (n, m, Condition::NotEqual),
                    other => unreachable!("{other:?} after a comparison of doubles"),
                };
                self.sse(0x66, false, 0x2e, lhs, rhs); // ucomisd
                (condition, matches!(cond, Cond::Eq | Cond::Ne))
            }
            flags => {
                let condition = match cond {
                    Cond::Eq => Condition::Equal,
                    Cond::Ne => Condition::NotEqual,
                    Cond::Hs if flags == Flags::Added => Condition::Below,
                    Cond::Hs => Condition::AboveOrEqual,
                    Cond::Cc if flags == Flags::Added => Condition::AboveOrEqual,
                    Cond::Cc => Condition::Below,
                    Cond::Vc => Condition::NoOverflow,
                    Cond::Hi => Condition::Above,
                    Cond::Ls => Condition::BelowOrEqual,
                    Cond::Ge => Condition::GreaterEqual,
                    Cond::Lt => Condition::Less,
                    Cond::Gt => Condition::Greater,
                    Cond::Le => Condition::LessEqual,
                    Cond::Mi | Cond::Pl => unreachable!("a sign test after an integer operation"),
                };
                (condition, false)
            }
        }
    }

    fn set_byte(&mut self, dst: R, opcode: u8) {
        let d = dst as u8;
        self.asm()
            .bytes(&[0x40 | (d >> 3), 0x0f, opcode, 0xc0 | (d & 7)]);
        // movzx dst32, dst8
        self.asm().bytes(&[
            0x40 | ((d >> 3) << 2) | (d >> 3),
            0x0f,
            0xb6,
            0xc0 | ((d & 7) << 3) | (d & 7),
        ]);
    }

    fn compare(&mut self, lhs: R, rhs: R) {
        self.asm().cmp_reg_reg(lhs, rhs);
        self.flags = Flags::Compared;
    }

    /// Set the flags `os_branch_if_ok` reads from the answer in rax: a
    /// failure is a negated error number, `-4095..=-1`.
    fn compare_os_result(&mut self) {
        self.asm().cmp_reg_imm32(R::Rax, -4095);
        self.flags = Flags::Compared;
    }

    /// Number of the call and how many arguments it takes.
    fn os_number(&self, call: OsCall) -> (u64, usize) {
        match call {
            // exit_group, when there are other threads to take along.
            OsCall::Exit if self.generator.gc_worker_thread || self.foreign => (231, 1),
            OsCall::Exit => (60, 1),
            OsCall::Read => (0, 3),
            OsCall::Write => (1, 3),
            OsCall::Open | OsCall::OpenDirectory => (2, 3),
            OsCall::Close | OsCall::CloseDirectory => (3, 1),
            OsCall::StatDescriptor => (5, 2),
            OsCall::Poll => (7, 3),
            OsCall::Limit => (97, 2),
            OsCall::SetLimit => (160, 2),
            OsCall::Control => (16, 3),
            OsCall::Duplicate => (33, 2),
            OsCall::Execute => (59, 3),
            OsCall::ChangeDirectory => (80, 1),
            OsCall::WaitProcess => (61, 4),
            OsCall::Kill => (62, 2),
            OsCall::SignalAction => (13, 4),
            OsCall::DirectoryEntries => (217, 3), // getdents64
            OsCall::Map => (9, 6),
            OsCall::Unmap => (11, 2),
            OsCall::Access => (21, 2),
            OsCall::Advise => (28, 3),
            OsCall::Rename => (82, 2),
            OsCall::Mkdir => (83, 2),
            OsCall::Rmdir => (84, 1),
            OsCall::Unlink => (87, 1),
            OsCall::TimeOfDay => (96, 2),
            OsCall::Stat => (262, 4), // newfstatat
            OsCall::Socket => (41, 3),
            OsCall::Connect => (42, 3),
            OsCall::SendTo => (44, 6),
            OsCall::ReceiveFrom => (45, 6),
            OsCall::Shutdown => (48, 2),
            OsCall::Bind => (49, 3),
            OsCall::Listen => (50, 2),
            OsCall::SocketName => (51, 3),
            OsCall::SocketOption => (54, 5),
            OsCall::Accept => (288, 4), // accept4
            OsCall::Futex => (202, 4),
            OsCall::UserLockWait | OsCall::UserLockWake => {
                unreachable!("{call:?} is made on Darwin")
            }
            OsCall::Random => (318, 3), // getrandom
            OsCall::Seek => (8, 3),
            OsCall::LockFile => (73, 2),
            OsCall::Sync => (74, 1),
            OsCall::Truncate => (77, 2),
            OsCall::ChangeMode => (90, 2),
            OsCall::SetTimesAt => (280, 4),
            OsCall::StatExtended => (332, 5),
            OsCall::SetTimes => unreachable!("{call:?} is made on Darwin"),
        }
    }

    /// The routine that stands for a system call on Windows, and how many
    /// arguments it takes.
    fn windows_routine(&self, call: OsCall) -> (Label, usize) {
        let windows = self.generator.windows_runtime();
        match call {
            OsCall::Exit => (windows.win_exit, 1),
            OsCall::Read => (windows.win_read, 3),
            OsCall::Write => (windows.win_write, 3),
            OsCall::Open => (windows.win_create_file, 3),
            OsCall::Close => (windows.win_close_handle, 1),
            // Both ask for the attributes; a missing path has none.
            OsCall::Access | OsCall::Stat => (windows.win_get_file_attributes, 1),
            OsCall::Unmap => (windows.win_unmap, 1),
            OsCall::Rename => (windows.win_move, 2),
            OsCall::Mkdir => (windows.win_mkdir, 1),
            OsCall::Rmdir => (windows.win_rmdir, 1),
            OsCall::Unlink => (windows.win_delete_file, 1),
            OsCall::OpenDirectory => (windows.system.open_directory, 1),
            OsCall::DirectoryEntries => (windows.system.directory_entries, 3),
            OsCall::CloseDirectory => (windows.system.close_directory, 1),
            OsCall::Poll => (windows.system.poll, 1),
            OsCall::WaitProcess => (windows.system.wait_process, 2),
            OsCall::StatDescriptor
            | OsCall::Map
            | OsCall::Advise
            | OsCall::Limit
            | OsCall::SetLimit
            | OsCall::Control
            | OsCall::TimeOfDay
            | OsCall::Duplicate
            | OsCall::Execute
            | OsCall::ChangeDirectory
            | OsCall::Kill
            | OsCall::SignalAction
            | OsCall::Socket
            | OsCall::Connect
            | OsCall::Bind
            | OsCall::Listen
            | OsCall::Accept
            | OsCall::SendTo
            | OsCall::ReceiveFrom
            | OsCall::SocketName
            | OsCall::SocketOption
            | OsCall::Shutdown
            | OsCall::Futex
            | OsCall::UserLockWait
            | OsCall::UserLockWake
            | OsCall::Random
            | OsCall::Seek
            | OsCall::StatExtended
            | OsCall::Truncate
            | OsCall::Sync
            | OsCall::LockFile
            | OsCall::ChangeMode
            | OsCall::SetTimesAt
            | OsCall::SetTimes => {
                unreachable!("{call:?} is not made on Windows")
            }
        }
    }

    /// Enter the kernel with arguments from x0.., keeping every register but
    /// x0.
    fn system_call(&mut self, number: u64, arguments: usize) {
        self.with_system_arguments(arguments, |machine| {
            machine.asm().mov_imm64(R::Rax, number);
            machine.asm().syscall();
        });
    }

    /// Run `call` with the arguments in x0.. moved to where a Linux system
    /// call takes them, keeping every register but x0.
    fn with_system_arguments(&mut self, arguments: usize, call: impl FnOnce(&mut Self)) {
        const FROM: [R; 6] = [R::Rax, R::Rcx, R::Rdx, R::Rbx, R::Rsi, R::Rdi];
        const TO: [R; 6] = [R::Rdi, R::Rsi, R::Rdx, R::R10, R::R8, R::R9];
        // The `syscall` instruction itself overwrites rcx and r11.
        let mut kept = vec![R::Rcx, R::R11];
        kept.extend(TO.iter().take(arguments));
        let asm = self.asm();
        for &reg in &kept {
            asm.push_reg(reg);
        }
        for &reg in FROM.iter().take(arguments) {
            asm.push_reg(reg);
        }
        for &reg in TO.iter().take(arguments).rev() {
            asm.pop_reg(reg);
        }
        call(self);
        for &reg in kept.iter().rev() {
            self.asm().pop_reg(reg);
        }
    }

    /// `entry`: call `target`, keeping every generator register. `before`
    /// moves the arguments into place.
    fn emit_keeping_call(&mut self, entry: Label, target: Label) {
        self.emit_keeping_calls(entry, |machine| machine.asm().call_label(target));
    }

    fn emit_keeping_calls(&mut self, entry: Label, calls: impl FnOnce(&mut Self)) {
        self.asm().bind_text_label(entry);
        for reg in ALL {
            self.asm().push_reg(reg);
        }
        calls(self);
        for reg in ALL.into_iter().rev() {
            self.asm().pop_reg(reg);
        }
    }
}

impl<const WINDOWS: bool> X64<WINDOWS> {
    /// `Machine::net_call` by the functions of Windows, which take their
    /// arguments as the sockets of Unix do.
    fn windows_net_call(&mut self, call: NetCall, count: usize) {
        const SOCKETS: &str = "ws2_32.dll";
        let symbol = match call {
            NetCall::Allocate | NetCall::Release => return self.windows_memory(call),
            NetCall::Random => return self.windows_random(),
            NetCall::Swap | NetCall::Park | NetCall::Wake => return self.windows_words(call),
            NetCall::HasCiphers | NetCall::CounterBlocks | NetCall::HashBlocks => {
                unreachable!("no system is asked for {call:?}")
            }
            NetCall::OpenStore => "CertOpenStore",
            NetCall::AddCertificate => "CertAddEncodedCertificateToStore",
            NetCall::BuildChain => "CertGetCertificateChain",
            NetCall::CheckChain => "CertVerifyCertificateChainPolicy",
            NetCall::FreeChain => "CertFreeCertificateChain",
            NetCall::FreeCertificate => "CertFreeCertificateContext",
            NetCall::CloseStore => "CertCloseStore",
            NetCall::Start => "WSAStartup",
            NetCall::Socket => "socket",
            NetCall::Connect => "connect",
            NetCall::Bind => "bind",
            NetCall::Listen => "listen",
            NetCall::Accept => "accept",
            NetCall::Send => "send",
            NetCall::Receive => "recv",
            NetCall::SendTo => "sendto",
            NetCall::ReceiveFrom => "recvfrom",
            NetCall::Wait => "WSAPoll",
            NetCall::Name => "getsockname",
            NetCall::Option => "setsockopt",
            NetCall::Shutdown => "shutdown",
            NetCall::Close => "closesocket",
            NetCall::Lookup => "getaddrinfo",
            NetCall::Forget => "freeaddrinfo",
            NetCall::Kernel(symbol) => return self.windows_kernel_call(symbol, count),
            NetCall::File(call) => unreachable!("{call:?} is made on Unix systems"),
        };
        let certificates = symbol.starts_with("Cert");
        self.foreign_call(&ForeignFunction::of_words(
            if certificates { "crypt32.dll" } else { SOCKETS },
            symbol,
            count,
        ));
        if certificates {
            return;
        }
        // An `int`, or a socket, whose number fits one.
        self.sxtw_reg(Reg::X0, Reg::X0);
        if matches!(call, NetCall::Start | NetCall::Lookup | NetCall::Forget) {
            return; // the answer is the error
        }
        let ok = self.new_label();
        self.cmp_imm(Reg::X0, 0);
        self.branch(ok, BranchKind::Conditional(Cond::Ge));
        self.foreign_call(&ForeignFunction::of_words(SOCKETS, "WSAGetLastError", 0));
        self.sxtw_reg(Reg::X0, Reg::X0);
        self.neg_x0();
        self.bind(ok);
    }

    /// `NetCall::Kernel`.
    fn windows_kernel_call(&mut self, symbol: &str, count: usize) {
        const KERNEL: &str = "kernel32.dll";
        self.foreign_call(&ForeignFunction::of_words(KERNEL, symbol, count));
        // A `HANDLE`, which is -1 for none, or a `BOOL`, which is 0.
        let ok = self.new_label();
        if symbol == "CreateFileA" {
            self.cmp_imm(Reg::X0, 0);
            self.branch(ok, BranchKind::Conditional(Cond::Ge));
        } else {
            self.sxtw_reg(Reg::X0, Reg::X0);
            self.branch(ok, BranchKind::CompareNonZero(Reg::X0));
        }
        self.foreign_call(&ForeignFunction::of_words(KERNEL, "GetLastError", 0));
        self.sxtw_reg(Reg::X0, Reg::X0);
        self.neg_x0();
        self.bind(ok);
    }

    /// `NetCall::Swap`, `NetCall::Park` and `NetCall::Wake`.
    fn windows_words(&mut self, call: NetCall) {
        const WAITING: &str = "api-ms-win-core-synch-l1-2-0.dll";
        self.add_reg_sp_imm(Reg::X9, 0);
        match call {
            NetCall::Swap => {
                self.ldr_imm(Reg::X0, Reg::X9, Self::PUSH_STRIDE);
                self.ldr_imm(Reg::X1, Reg::X9, 0);
                self.swap();
            }
            NetCall::Park => {
                // The address, where the expected value is (its argument on
                // the stack), its size and the milliseconds.
                self.ldr_imm(Reg::X0, Reg::X9, Self::PUSH_STRIDE * 5);
                self.add_reg_imm(Reg::X1, Reg::X9, Self::PUSH_STRIDE * 4);
                self.mov_imm64(Reg::X2, 4);
                self.ldr_imm(Reg::X3, Reg::X9, Self::PUSH_STRIDE);
                for argument in [Reg::X0, Reg::X1, Reg::X2, Reg::X3] {
                    self.push(argument);
                }
                self.foreign_call(&ForeignFunction::of_words(WAITING, "WaitOnAddress", 4));
                self.add_sp_imm(4 * Self::PUSH_STRIDE);
            }
            _ => {
                let one = self.new_label();
                let done = self.new_label();
                self.ldr_imm(Reg::X1, Reg::X9, 0);
                self.ldr_imm(Reg::X0, Reg::X9, Self::PUSH_STRIDE);
                self.push(Reg::X0);
                self.cmp_imm(Reg::X1, 1);
                self.branch(one, BranchKind::Conditional(Cond::Eq));
                for (symbol, next) in [
                    ("WakeByAddressAll", None),
                    ("WakeByAddressSingle", Some(one)),
                ] {
                    if let Some(label) = next {
                        self.branch(done, BranchKind::Unconditional);
                        self.bind(label);
                    }
                    self.foreign_call(&ForeignFunction::of_words(WAITING, symbol, 1));
                }
                self.bind(done);
                self.add_sp_imm(Self::PUSH_STRIDE);
            }
        }
    }

    /// `NetCall::Random`.
    fn windows_random(&mut self) {
        const SYSTEM_PREFERRED: u64 = 2;
        self.add_reg_sp_imm(Reg::X9, 0);
        self.ldr_imm(Reg::X1, Reg::X9, 0);
        self.ldr_imm(Reg::X0, Reg::X9, Self::PUSH_STRIDE);
        // No algorithm of one's own.
        self.mov_imm64(Reg::X2, 0);
        self.push(Reg::X2);
        self.push(Reg::X0);
        self.push(Reg::X1);
        self.mov_imm64(Reg::X2, SYSTEM_PREFERRED);
        self.push(Reg::X2);
        self.foreign_call(&ForeignFunction::of_words(
            "bcrypt.dll",
            "BCryptGenRandom",
            4,
        ));
        self.add_sp_imm(4 * Self::PUSH_STRIDE);
        // Zero, or an `NTSTATUS` that is negative.
        self.sxtw_reg(Reg::X0, Reg::X0);
    }

    /// `NetCall::Allocate` and `NetCall::Release`.
    fn windows_memory(&mut self, call: NetCall) {
        const COMMIT_AND_RESERVE: u64 = 0x3000;
        const READ_WRITE: u64 = 4;
        const RELEASE: u64 = 0x8000;
        const NO_MEMORY: u64 = 8; // ERROR_NOT_ENOUGH_MEMORY
        self.add_reg_sp_imm(Reg::X9, 0);
        // The address, or none; the size, which a release leaves out.
        let (symbol, rest): (_, &[u64]) = if call == NetCall::Allocate {
            self.ldr_imm(Reg::X1, Reg::X9, 0);
            self.mov_imm64(Reg::X0, 0);
            self.push(Reg::X0);
            self.push(Reg::X1);
            ("VirtualAlloc", &[COMMIT_AND_RESERVE, READ_WRITE])
        } else {
            self.ldr_imm(Reg::X0, Reg::X9, Self::PUSH_STRIDE);
            self.push(Reg::X0);
            ("VirtualFree", &[0, RELEASE])
        };
        for &argument in rest {
            self.mov_imm64(Reg::X0, argument);
            self.push(Reg::X0);
        }
        let count = if call == NetCall::Allocate { 4 } else { 3 };
        self.foreign_call(&ForeignFunction::of_words("kernel32.dll", symbol, count));
        self.add_sp_imm(Self::PUSH_STRIDE * count as u32);
        let ok = self.new_label();
        self.branch(ok, BranchKind::CompareNonZero(Reg::X0));
        self.mov_imm64(Reg::X0, NO_MEMORY);
        self.neg_x0();
        self.bind(ok);
    }
}

impl<const WINDOWS: bool> Machine for X64<WINDOWS> {
    type Shared = X64Runtime;

    const HAS_COLOR_REGISTERS: bool = false;
    const PUSH_STRIDE: u32 = 8;
    const LINK_BYTES: u32 = 0;
    const ATOMIC_TEMPORARIES: &'static [Reg] = &[];
    /// `struct stat` is 144 bytes.
    const STAT_BUFFER_BYTES: u32 = 144;
    const PATH_BYTES: u32 = 4096;
    const COPIES_PROCESSES: bool = !WINDOWS;
    const BACKSLASH_SEPARATES: bool = WINDOWS;
    const ENVIRONMENT_IGNORES_CASE: bool = WINDOWS;
    const HOME_VARIABLE: &'static str = if WINDOWS { "USERPROFILE" } else { "HOME" };
    const TEMPORARY_VARIABLE: Option<&'static str> = if WINDOWS { None } else { Some("TMPDIR") };

    /// `struct linux_dirent64`'s `d_name`.
    fn directory_name_offset(&self) -> u32 {
        19
    }
    fn shared(&mut self) -> &mut X64Runtime {
        &mut self.generator
    }

    fn new_label(&mut self) -> Label {
        self.asm().create_text_label()
    }
    fn bind(&mut self, label: Label) {
        self.asm().bind_text_label(label);
    }
    fn align(&mut self, bytes: usize) {
        self.asm().align(bytes);
    }
    fn mul_checked(&mut self, dst: Reg, lhs: Reg, rhs: Reg, _scratch: Reg) -> Cond {
        self.mul_reg(dst, lhs, rhs);
        self.flags = Flags::Compared; // OF says that it does not fit
        Cond::Vc
    }
    fn branch_unless(&mut self, label: Label, cond: Cond) {
        // An unordered comparison sets CF, so what is left of "above" and
        // "above or equal" takes the branch for it.
        let (condition, ordered) = self.condition(cond);
        if ordered && cond == Cond::Ne {
            let unordered = self.asm().create_text_label();
            self.asm().jcc_label(Condition::Parity, unordered);
            self.asm().jcc_label(Condition::Equal, label);
            self.asm().bind_text_label(unordered);
            return;
        }
        if ordered {
            self.asm().jcc_label(Condition::Parity, label);
        }
        self.asm().jcc_label(condition.negated(), label);
    }
    fn leave_unless(&mut self, label: Label, cond: Cond) {
        self.branch_unless(label, cond);
    }
    fn branch(&mut self, label: Label, kind: BranchKind) {
        match kind {
            BranchKind::Address(reg) | BranchKind::FarAddress(reg) => {
                self.asm().lea_text_addr(r(reg), label);
            }
            BranchKind::Unconditional => self.asm().jmp_label(label),
            BranchKind::Link => self.asm().call_label(label),
            BranchKind::Conditional(cond) => {
                let (condition, ordered) = self.condition(cond);
                if ordered && cond == Cond::Eq {
                    let unequal = self.asm().create_text_label();
                    self.asm().jcc_label(Condition::Parity, unequal);
                    self.asm().jcc_label(condition, label);
                    self.asm().bind_text_label(unequal);
                } else {
                    if ordered {
                        self.asm().jcc_label(Condition::Parity, label);
                    }
                    self.asm().jcc_label(condition, label);
                }
            }
            BranchKind::CompareZero(reg) => {
                self.asm().test_reg_reg(r(reg), r(reg));
                self.asm().jcc_label(Condition::Equal, label);
            }
            BranchKind::CompareNonZero(reg) => {
                self.asm().test_reg_reg(r(reg), r(reg));
                self.asm().jcc_label(Condition::NotEqual, label);
            }
        }
    }
    fn branch_if_clear(&mut self, address: DataLabel, label: Label) {
        // No bit of the stack pointer is needed in particular, and it has some.
        self.asm().test_data_rsp(address);
        self.asm().jcc_label(Condition::Equal, label);
    }
    fn jump_placeholder(&mut self) -> usize {
        let at = self.asm().text.len();
        self.asm().flow.note(at, Event::Gap);
        self.asm().bytes(&[0x0f, 0x1f, 0x44, 0x00, 0x00]); // 5-byte nop
        at
    }
    fn patch_jump(&mut self, at: usize, label: Label) {
        let asm = self.asm();
        asm.flow.fill_gap(at, label);
        asm.text[at..at + 5].copy_from_slice(&[0xe9, 0, 0, 0, 0]);
        asm.relocs.push(Reloc {
            pos: at + 1,
            target: RelocTarget::Text(label),
        });
    }
    fn ret(&mut self) {
        self.asm().ret();
    }

    fn mov_imm64(&mut self, reg: Reg, value: u64) {
        self.asm().mov_imm64(r(reg), value);
    }
    fn mov_reg(&mut self, dst: Reg, src: Reg) {
        self.mov(r(dst), r(src));
    }
    fn add_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.indexed(0x48, &[0x8d], r(dst) as u8, (r(lhs), r(rhs), 0, 0)); // lea
    }
    fn add_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
        self.lea(r(dst), r(src), imm as i32);
    }
    fn sub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.subtract(dst, lhs, rhs);
    }
    fn sub_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
        self.lea(r(dst), r(src), -(imm as i32));
    }
    fn mul_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.commutative(dst, lhs, rhs, crate::Assembler::imul_reg_reg);
    }
    fn sdiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.wide(dst, lhs, rhs, R::Rax, |machine| {
            // `idiv` traps on `i64::MIN / -1`, so negate instead.
            let asm = machine.asm();
            let negate = asm.create_text_label();
            let done = asm.create_text_label();
            asm.cmp_reg_imm8(SCRATCH, -1);
            asm.jcc_label(Condition::Equal, negate);
            asm.cqo();
            asm.idiv_reg(SCRATCH);
            asm.jmp_label(done);
            asm.bind_text_label(negate);
            asm.neg_reg(R::Rax);
            asm.bind_text_label(done);
        });
    }
    fn udiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.wide(dst, lhs, rhs, R::Rax, |machine| {
            machine.asm().mov_imm64(R::Rdx, 0);
            machine.asm().div_reg(SCRATCH);
        });
    }
    fn msub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg, acc: Reg) {
        self.mov(SCRATCH, r(lhs));
        self.asm().imul_reg_reg(SCRATCH, r(rhs));
        self.asm().neg_reg(SCRATCH);
        self.indexed(0x48, &[0x8d], r(dst) as u8, (r(acc), SCRATCH, 0, 0));
    }
    fn adds_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.commutative(dst, lhs, rhs, crate::Assembler::add_reg_reg);
        self.flags = Flags::Added;
    }
    fn subs_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.subtract(dst, lhs, rhs);
        self.flags = Flags::Compared;
    }
    fn smulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.wide(dst, lhs, rhs, R::Rdx, |machine| {
            machine.asm().bytes(&[0x49, 0xf7, 0xec]); // imul r12
        });
    }
    fn umulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.wide(dst, lhs, rhs, R::Rdx, |machine| {
            machine.asm().mul_reg(SCRATCH);
        });
    }
    fn sxtw_reg(&mut self, dst: Reg, src: Reg) {
        self.asm().movsxd_reg_reg(r(dst), r(src));
    }
    fn neg_x0(&mut self) {
        self.asm().neg_reg(R::Rax);
    }
    fn and_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.commutative(dst, lhs, rhs, crate::Assembler::and_reg_reg);
    }
    fn orr_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.commutative(dst, lhs, rhs, crate::Assembler::or_reg_reg);
    }
    fn eor_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.commutative(dst, lhs, rhs, crate::Assembler::xor_reg_reg);
    }
    fn lsl_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        self.mov(r(dst), r(src));
        self.asm().shl_reg_imm8(r(dst), shift as u8);
    }
    fn rotate_left(&mut self, reg: Reg, bits: u32) {
        self.asm().rol_reg_imm8(r(reg), bits as u8);
    }
    fn lsr_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        self.mov(r(dst), r(src));
        self.asm().shr_reg_imm8(r(dst), shift as u8);
    }
    fn asr_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        self.mov(r(dst), r(src));
        self.asm().sar_reg_imm8(r(dst), shift as u8);
    }
    fn cmp_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.compare(r(lhs), r(rhs));
    }
    fn cmp_imm(&mut self, reg: Reg, imm: u32) {
        self.asm().cmp_reg_imm32(r(reg), imm as i32);
        self.flags = Flags::Compared;
    }
    fn cmp_x0_zero(&mut self) {
        self.cmp_imm(Reg::X0, 0);
    }
    fn cmp_reg_sign_of(&mut self, lhs: Reg, rhs: Reg) {
        self.mov(SCRATCH, r(rhs));
        self.asm().bytes(&[0x49, 0xc1, 0xfc, 63]); // sar r12, 63
        self.compare(r(lhs), SCRATCH);
    }
    fn tst_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.asm().test_reg_reg(r(lhs), r(rhs));
        self.flags = Flags::Compared;
    }
    fn cset(&mut self, dst: Reg, cond: Cond) {
        let (condition, ordered) = self.condition(cond);
        self.set_byte(r(dst), condition.setcc_opcode());
        if ordered {
            // Equal only if ordered as well; unequal also if unordered.
            let (parity, combine) = if cond == Cond::Eq {
                (0x9b, 0x21) // setnp, and
            } else {
                (0x9a, 0x09) // setp, or
            };
            self.set_byte(SCRATCH, parity);
            let d = r(dst) as u8;
            self.asm()
                .bytes(&[0x4c | (d >> 3), combine, 0xe0 | (d & 7)]);
        }
    }

    fn fmov_d_from_x(&mut self, d: u32, x: Reg) {
        self.sse(0x66, true, 0x6e, d, r(x) as u32);
    }
    fn fmov_x_from_d(&mut self, x: Reg, d: u32) {
        self.sse(0x66, true, 0x7e, d, r(x) as u32);
    }
    fn fmov_d(&mut self, dd: u32, dn: u32) {
        self.move_double(dd, dn);
    }
    fn fadd_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.double_op(0x58, dd, dn, dm);
    }
    fn fsub_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.double_op(0x5c, dd, dn, dm);
    }
    fn fmul_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.double_op(0x59, dd, dn, dm);
    }
    fn fdiv_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.double_op(0x5e, dd, dn, dm);
    }
    fn fsqrt_d(&mut self, dd: u32, dn: u32) {
        self.sse(0xf2, false, 0x51, dd, dn);
    }
    fn fneg_d(&mut self, dd: u32, dn: u32) {
        self.sign_op(7, dd, dn);
    }
    fn fabs_d(&mut self, dd: u32, dn: u32) {
        self.sign_op(6, dd, dn);
    }
    fn scvtf_d_from_x(&mut self, dd: u32, x: Reg) {
        self.sse(0xf2, true, 0x2a, dd, r(x) as u32);
    }
    fn fcvtzs_x_from_d(&mut self, x: Reg, dn: u32) {
        let dst = r(x);
        self.sse(0xf2, true, 0x2c, dst as u32, dn); // cvttsd2si
        // An answer of `i64::MIN` stands for every value out of range.
        let done = self.asm().create_text_label();
        let positive = self.asm().create_text_label();
        self.asm().mov_imm64(SCRATCH, i64::MIN as u64);
        self.asm().cmp_reg_reg(dst, SCRATCH);
        self.asm().jcc_label(Condition::NotEqual, done);
        self.sse(0x66, false, 0x2e, dn, dn); // ucomisd: unordered for a NaN
        let number = self.asm().create_text_label();
        let nan = self.asm().create_text_label();
        self.asm().jcc_label(Condition::Parity, nan);
        self.asm().jmp_label(number);
        self.asm().bind_text_label(nan);
        self.asm().mov_imm64(dst, 0);
        self.asm().jmp_label(done);
        self.asm().bind_text_label(number);
        self.sse(0x66, true, 0x7e, dn, SCRATCH as u32); // movq r12, dn
        self.asm().test_reg_reg(SCRATCH, SCRATCH);
        self.asm().jcc_label(Condition::GreaterEqual, positive);
        self.asm().jmp_label(done);
        self.asm().bind_text_label(positive);
        self.asm().mov_imm64(dst, i64::MAX as u64);
        self.asm().bind_text_label(done);
    }
    fn frintm_d(&mut self, dd: u32, dn: u32) {
        self.round_double(dd, dn, 0x09);
    }
    fn frintp_d(&mut self, dd: u32, dn: u32) {
        self.round_double(dd, dn, 0x0a);
    }
    fn frinta_d(&mut self, dd: u32, dn: u32) {
        // Truncate after moving away from zero by the largest double below a
        // half: adding a half itself would round 0.49999999999999994 up.
        self.sse(0x66, true, 0x7e, dn, SCRATCH as u32); // movq r12, dn
        self.asm().bytes(&[0x49, 0xc1, 0xec, 63]); // shr r12, 63
        self.asm().bytes(&[0x49, 0xc1, 0xe4, 63]); // shl r12, 63
        self.asm().push_reg(R::Rax);
        self.asm()
            .mov_imm64(R::Rax, 0.499_999_999_999_999_94_f64.to_bits());
        self.asm().or_reg_reg(SCRATCH, R::Rax);
        self.asm().pop_reg(R::Rax);
        self.sse(0x66, true, 0x6e, SCRATCH_D, SCRATCH as u32);
        self.sse(0xf2, false, 0x58, SCRATCH_D, dn);
        self.round_double(dd, SCRATCH_D, 0x0b);
    }
    fn frintz_d(&mut self, dd: u32, dn: u32) {
        self.round_double(dd, dn, 0x0b);
    }
    fn fcvt_s_from_d(&mut self, sd: u32, dn: u32) {
        self.sse(0xf2, false, 0x5a, sd, dn);
    }
    fn fcvt_d_from_s(&mut self, dd: u32, sn: u32) {
        self.sse(0xf3, false, 0x5a, dd, sn);
    }
    fn fcmp_d(&mut self, dn: u32, dm: u32) {
        self.flags = Flags::Doubles(dn, dm);
    }

    fn ldr_imm(&mut self, dst: Reg, base: Reg, imm: u32) {
        self.asm().load_ptr(r(dst), r(base), imm as i32);
    }
    fn str_imm(&mut self, src: Reg, base: Reg, imm: u32) {
        self.asm().store_ptr(r(base), imm as i32, r(src));
    }
    fn load_item(&mut self, dst: Reg, base: Reg, index: Reg, offset: u32, width: Width) {
        // Writing the lower half of a register clears the upper one.
        let (rex, opcode): (u8, &[u8]) = match (width.shift, width.signed) {
            (0, false) => (0x48, &[0x0f, 0xb6]),
            (0, true) => (0x48, &[0x0f, 0xbe]),
            (1, false) => (0x48, &[0x0f, 0xb7]),
            (1, true) => (0x48, &[0x0f, 0xbf]),
            (2, false) => (0x40, &[0x8b]),
            (2, true) => (0x48, &[0x63]),
            _ => (0x48, &[0x8b]),
        };
        let place = (r(base), r(index), width.shift, offset);
        self.indexed(rex, opcode, r(dst) as u8, place);
    }
    fn load_double_item(&mut self, d: u32, base: Reg, index: Reg, offset: u32) {
        self.asm().byte(0xf2); // movsd
        self.indexed(0x40, &[0x0f, 0x10], d as u8, (r(base), r(index), 3, offset));
    }
    fn store_item(&mut self, src: Reg, base: Reg, index: Reg, offset: u32, width: Width) {
        if width.shift == 1 {
            self.asm().byte(0x66);
        }
        let rex = if width.shift == 3 { 0x48 } else { 0x40 };
        let opcode = if width.shift == 0 { 0x88 } else { 0x89 };
        let place = (r(base), r(index), width.shift, offset);
        self.indexed(rex, &[opcode], r(src) as u8, place);
    }
    fn ldr_post_increment(&mut self, dst: Reg, base: Reg) {
        self.ldr_imm(dst, base, 0);
        self.add_reg_imm(base, base, 8);
    }
    fn str_post_increment(&mut self, src: Reg, base: Reg) {
        self.str_imm(src, base, 0);
        self.add_reg_imm(base, base, 8);
    }
    fn ldrb(&mut self, dst: Reg, base: Reg) {
        self.asm().movzx_byte(r(dst), r(base), 0);
    }
    fn ldrb_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg) {
        self.indexed(
            0x48,
            &[0x0f, 0xb6],
            r(dst) as u8,
            (r(base), r(offset), 0, 0),
        );
    }
    fn strb_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg) {
        self.indexed(0x40, &[0x88], r(src) as u8, (r(base), r(offset), 0, 0));
    }
    fn ldrb_post_increment(&mut self, dst: Reg, base: Reg) {
        self.ldrb(dst, base);
        self.add_reg_imm(base, base, 1);
    }
    fn strb_post_increment(&mut self, src: Reg, base: Reg) {
        let (s, b) = (r(src) as u8, r(base) as u8);
        self.asm().byte(0x40 | ((s >> 3) << 2) | (b >> 3));
        self.asm().bytes(&[0x88, 0x40 | ((s & 7) << 3) | (b & 7)]);
        self.asm().byte(0);
        self.add_reg_imm(base, base, 1);
    }
    fn store_byte_pre_decrement(&mut self, src: Reg, base: Reg) {
        self.sub_reg_imm(base, base, 1);
        self.strb_post_increment(src, base);
        self.sub_reg_imm(base, base, 1);
    }

    fn push(&mut self, reg: Reg) {
        self.asm().push_reg(r(reg));
    }
    fn pop(&mut self, reg: Reg) {
        self.asm().pop_reg(r(reg));
    }
    fn flow(&mut self) -> &mut FlowLog {
        &mut self.asm().flow
    }
    fn mov_closure_id(&mut self, id: u32) {
        self.mov_imm64(Reg::X0, u64::from(id));
    }
    fn patch_closure_id(code: &mut [u8], id: u32) -> Option<()> {
        // MOV EAX, imm32.
        let instruction = code.get_mut(..5)?;
        if instruction[0] != 0xb8 {
            return None;
        }
        instruction[1..].copy_from_slice(&id.to_le_bytes());
        Some(())
    }
    fn cell_symbol(cell: crate::machine::Address<Self>) -> usize {
        cell.0
    }
    fn runtime_edges(&self, first: usize) -> Vec<(crate::machine::RuntimeRoutine, Label)> {
        let mut used = Vec::new();
        if WINDOWS {
            let asm = &self.generator.asm;
            for reloc in &asm.relocs[first..] {
                if let crate::x64_asm::RelocTarget::Text(label) = reloc.target
                    && let Some(&(symbol, _)) = asm.runtime_labels.iter().find(|(_, l)| *l == label)
                    && !used.iter().any(|(_, found)| *found == label)
                {
                    used.push((
                        crate::machine::RuntimeRoutine::Windows(symbol.to_owned()),
                        label,
                    ));
                }
            }
        }
        used
    }
    fn provides_routine(&self, routine: &crate::machine::RuntimeRoutine) -> bool {
        matches!(routine,crate::machine::RuntimeRoutine::Windows(name)
            if WINDOWS && self.generator.asm.runtime_labels.iter().any(|(n,_)|*n==name))
    }
    fn resolve_routine(&mut self, routine: &crate::machine::RuntimeRoutine) -> (Label, bool) {
        let crate::machine::RuntimeRoutine::Windows(name) = routine else {
            unreachable!()
        };
        let &(_, label) = self
            .generator
            .asm
            .runtime_labels
            .iter()
            .find(|(n, _)| *n == name)
            .expect("validated runtime symbol");
        (label, false)
    }
    fn object_position(
        &mut self,
        runtime: Option<crate::machine::Address<Self>>,
        main_cell: Option<crate::machine::Address<Self>>,
    ) -> crate::machine::ObjectPosition<'static> {
        use crate::machine::SharedCell;
        let constants = self.rodata.len();
        let constant_labels = self.rodata_labels.len();
        let mut shared = [None; SharedCell::COUNT];
        shared[SharedCell::ENVIRONMENT] = Some(self.generator.environment_base.0);
        shared[SharedCell::ARGC] = Some(self.generator.command_line_argc.0);
        shared[SharedCell::ARGV] = Some(self.generator.command_line_argv1_base.0);
        // In a threaded PE, fast GC barriers address the mutator via
        // the executable's TLS index. The slow path can call its accessor.
        if let Some(tls) = self.generator.gc_gen.as_ref().and_then(|g| g.windows_tls) {
            shared[SharedCell::MUTATOR_TLS] = Some(tls.index.0);
        }
        let a = self.asm();
        crate::machine::ObjectPosition {
            imports: &[],
            constants,
            constant_labels,
            helpers: [None; crate::machine::OBJECT_HELPERS],
            roots: 0,
            runtime: runtime.map(|label| label.0),
            main_cell: main_cell.map(|l| l.0),
            shared,
            local_cells: &[],
            allocated: 0,
            code: a.text.len(),
            symbols: a.text_labels.len(),
            branches: a.relocs.len(),
            data: a.data.len(),
            events: a.flow.events.len(),
        }
    }
    fn object_code(
        &mut self,
        start: crate::machine::ObjectPosition<'_>,
    ) -> Option<crate::machine::ObjectCode> {
        let start_label = start.constant_labels;
        let labels = self.rodata_labels[start_label..].to_vec();
        let a = self.asm();
        let initial = if start.allocated == 0 {
            start.data
        } else {
            start.data.next_multiple_of(8)
        };
        if initial + start.allocated != a.data.len() {
            return None;
        }
        let mut code =
            crate::machine::ObjectCode::capture(start, &a.text, &a.text_labels, &a.flow)?;
        let first = a.mutator_segments.partition_point(|pos| *pos < start.code);
        code.mutator_segments.extend(
            a.mutator_segments[first..]
                .iter()
                .map(|pos| pos - start.code),
        );
        for b in a.relocs.get(start.branches..)? {
            if let crate::x64_asm::RelocTarget::Foreign(index) = b.target {
                let (library, symbol) = a.foreign.get(index as usize)?;
                code.foreign.push((
                    b.pos.checked_sub(start.code)?,
                    0,
                    library.clone(),
                    symbol.clone(),
                ));
                continue;
            }
            if let crate::x64_asm::RelocTarget::Data(label) = b.target
                && Some(label.0) == start.main_cell
            {
                code.main_cell.push((b.pos.checked_sub(start.code)?, 0));
                continue;
            }
            if let crate::x64_asm::RelocTarget::Data(label) = b.target
                && Some(label.0) == start.runtime
            {
                code.runtime.push((b.pos.checked_sub(start.code)?, 0));
                continue;
            }
            if let crate::x64_asm::RelocTarget::Data(label) = b.target {
                if let Some(slot) = start.shared_slot(label.0) {
                    code.shared.push((b.pos.checked_sub(start.code)?, 0, slot));
                    continue;
                }
                let (_, offset) = labels.iter().find(|(l, _)| *l == label)?;
                code.literals.push((
                    b.pos.checked_sub(start.code)?,
                    0,
                    offset.checked_sub(start.constants.next_multiple_of(8))?,
                ));
                continue;
            }
            let crate::x64_asm::RelocTarget::Text(label) = b.target else {
                return None;
            };
            code.relocations
                .push((b.pos.checked_sub(start.code)?, start.symbol(label)?, None));
        }
        code.capture_constants(start, &self.rodata)?;
        Some(code)
    }
    fn append_object(
        &mut self,
        code: &crate::machine::ObjectCode,
        at: crate::machine::ObjectPosition<'_>,
    ) {
        let base = code.append_constants(&mut self.rodata);
        for &(pos, _, offset) in &code.literals {
            let label = self.rodata_address(base + offset);
            self.asm().relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Data(label),
            });
        }
        let a = self.asm();
        code.relocate(at, &mut a.text_labels, &mut a.last_bound, &mut a.flow);
        a.text.extend_from_slice(&code.bytes);
        for &offset in &code.mutator_segments {
            a.text[at.code + offset] = if a.record_in_gs { 0x65 } else { 0x64 };
            a.mutator_segments.push(at.code + offset);
        }
        for (pos, _, library, symbol) in &code.foreign {
            let i = a.foreign_index(library, symbol);
            a.relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Foreign(i as u32),
            });
        }
        for &(pos, _, slot) in &code.shared {
            a.relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Data(crate::x64_asm::DataLabel(
                    at.shared_address(slot),
                )),
            });
        }
        for &(pos, _) in &code.main_cell {
            a.relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Data(crate::x64_asm::DataLabel(
                    at.main_cell.expect("main thread cell"),
                )),
            });
        }
        for &(pos, _) in &code.runtime {
            a.relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Data(crate::x64_asm::DataLabel(
                    at.runtime.expect("runtime symbol"),
                )),
            });
        }
        for &(pos, index, kind) in &code.relocations {
            let label = at.resolve(index);
            debug_assert!(kind.is_none());
            a.relocs.push(crate::x64_asm::Reloc {
                pos: at.code + pos,
                target: crate::x64_asm::RelocTarget::Text(label),
            });
        }
    }
    fn code_end(&mut self) -> usize {
        self.asm().text.len()
    }
    fn undo_to(&mut self, end: usize) -> bool {
        let asm = self.asm();
        if asm.last_bound > end {
            return false;
        }
        asm.text.truncate(end);
        asm.mutator_segments
            .truncate(asm.mutator_segments.partition_point(|pos| *pos < end));
        asm.flow.undo_to(end);
        while asm.relocs.last().is_some_and(|reloc| reloc.pos >= end) {
            asm.relocs.pop();
        }
        true
    }
    fn push_group(&mut self, regs: &[Reg]) {
        // Preserve alignment across nested save groups. Put the unused
        // word below the saves so the last register stays on top.
        if !regs.len().is_multiple_of(2) {
            self.sub_sp_imm(8);
        }
        for &reg in regs {
            self.asm().push_reg(r(reg));
        }
    }
    fn pop_group(&mut self, regs: &[Reg]) {
        for &reg in regs.iter().rev() {
            self.asm().pop_reg(r(reg));
        }
        if !regs.len().is_multiple_of(2) {
            self.add_sp_imm(8);
        }
    }
    fn sub_sp_imm(&mut self, imm: u32) {
        self.lea(R::Rsp, R::Rsp, -(imm as i32));
        if WINDOWS && imm >= 1024 {
            // The stack only grows when the page below the lowest one in use
            // is touched, so no step may skip one.
            self.asm().store_ptr(R::Rsp, 0, SCRATCH);
        }
    }
    fn add_sp_imm(&mut self, imm: u32) {
        self.lea(R::Rsp, R::Rsp, imm as i32);
    }
    fn add_reg_sp_imm(&mut self, dst: Reg, imm: u32) {
        self.lea(r(dst), R::Rsp, imm as i32);
    }
    fn sub_sp_placeholder(&mut self) -> usize {
        self.asm().lea_rsp_placeholder();
        self.asm().text.len() - 4
    }
    fn patch_sub_sp(&mut self, at: usize, imm: u32) {
        if WINDOWS && imm >= 4096 {
            // No step may skip a page, as in `sub_sp_imm`: a call takes the
            // place of the instruction, whose first four bytes are at `at - 4`.
            let routine = self.large_frame(imm);
            self.asm().text[at - 4] = 0xe8;
            self.asm().text[at + 1..at + 4].copy_from_slice(&[0x0f, 0x1f, 0x00]); // nop
            self.asm().relocate_call(at - 3, routine);
            return;
        }
        let bytes = (-(imm as i32)).to_le_bytes();
        self.asm().text[at..at + 4].copy_from_slice(&bytes);
    }
    fn mov_fp_sp(&mut self) {
        self.asm().mov_reg_reg(R::Rbp, R::Rsp);
    }
    fn mov_sp_reg(&mut self, src: Reg) {
        self.asm().mov_reg_reg(R::Rsp, r(src));
    }
    fn push_frame_record(&mut self) {
        // The call already pushed the return address.
        self.asm().push_reg(R::Rbp);
    }
    fn mark_function(&mut self) {
        // `mov rbp, rsp`, but not in the usual form: behind that lldb expects
        // the caller's frame at rbp for the rest of the function, and does not
        // step over calls when it is elsewhere.
        for byte in [0x48, 0x8b, 0xec] {
            self.asm().byte(byte);
        }
    }
    fn pop_frame_record(&mut self) {
        self.asm().pop_reg(R::Rbp);
    }
    // CALL saves the return address on the stack.
    fn save_link(&mut self) {}
    fn restore_link(&mut self) {}
    fn load_local(&mut self, reg: Reg, offset: u32) {
        self.ldr_imm(reg, Reg::X29, offset);
    }
    fn store_local(&mut self, reg: Reg, offset: u32) {
        self.str_imm(reg, Reg::X29, offset);
    }
    fn push_flags(&mut self) {
        self.lea(R::Rsp, R::Rsp, -8);
        self.asm().byte(0x9c); // pushfq
    }
    fn pop_flags(&mut self) {
        self.asm().byte(0x9d); // popfq
        self.lea(R::Rsp, R::Rsp, 8);
    }

    fn load_rodata_address(&mut self, reg: Reg, data_offset: usize) {
        let label = self.rodata_address(data_offset);
        self.asm().mov_data_addr(r(reg), label);
    }
    fn rodata_address(&mut self, data_offset: usize) -> DataLabel {
        let label = self.asm().data_label_with_bytes(&[]);
        self.rodata_labels.push((label, data_offset));
        label
    }
    fn reserve_cells(&mut self, count: usize) -> DataLabel {
        self.asm().data_label_with_i64s(&vec![0; count])
    }

    fn os_select(&mut self, call: OsCall) {
        self.call = Some(call);
    }
    fn os_trap(&mut self) {
        let call = self.call.take().expect("a selected system call");
        if WINDOWS {
            let (routine, arguments) = self.windows_routine(call);
            self.with_system_arguments(arguments, |machine| machine.asm().call_label(routine));
            if matches!(call, OsCall::Stat) {
                // The "stat buffer" holds the attributes.
                self.asm().store_ptr(R::Rcx, 0, R::Rax);
            }
        } else {
            let (number, arguments) = self.os_number(call);
            self.system_call(number, arguments);
        }
        self.compare_os_result();
    }
    fn os_branch_if_ok(&mut self, ok: Label) {
        self.asm().jcc_label(Condition::Below, ok);
    }
    fn os_branch_if_error(&mut self, error: OsError, target: Label) {
        let number = match error {
            OsError::NotFound => 2,       // ENOENT
            OsError::AlreadyExists => 17, // EEXIST
            OsError::Interrupted => 4,    // EINTR
            OsError::BrokenPipe => 32,    // EPIPE
        };
        self.asm().cmp_reg_imm8(R::Rax, -number);
        self.asm().jcc_label(Condition::Equal, target);
    }
    fn os_error_number(&mut self) {
        self.neg_x0();
    }
    fn os_fork(&mut self) {
        assert!(!WINDOWS, "Windows cannot copy a process");
        self.system_call(57, 0);
        self.compare_os_result();
    }
    fn os_start_program(&mut self) {
        assert!(
            WINDOWS,
            "elsewhere a copy of the process becomes the program"
        );
        let routine = self.generator.windows_runtime().system.start_program;
        self.with_system_arguments(6, |machine| machine.asm().call_label(routine));
        self.compare_os_result();
    }
    fn os_process_ended(&mut self) {
        self.push(Reg::X0);
        self.mov_imm64(Reg::X0, 0);
        self.push(Reg::X0);
        self.foreign_call(&ForeignFunction::of_words(
            "kernel32.dll",
            "WaitForSingleObject",
            2,
        ));
        self.add_sp_imm(2 * Self::PUSH_STRIDE);
        self.cmp_imm(Reg::X0, 0);
        self.cset(Reg::X0, Cond::Eq);
    }
    fn os_end_process(&mut self) {
        if !WINDOWS {
            return self.os_call(OsCall::Kill);
        }
        self.push(Reg::X0);
        self.mov_imm64(Reg::X0, 1); // its exit code
        self.push(Reg::X0);
        self.foreign_call(&ForeignFunction::of_words(
            "kernel32.dll",
            "TerminateProcess",
            2,
        ));
        self.add_sp_imm(2 * Self::PUSH_STRIDE);
        // One that has ended by itself meanwhile is no failure.
        self.mov_imm64(Reg::X0, 0);
        self.compare_os_result();
    }
    fn os_catch_stop(&mut self, handler: Label, back: Label) {
        if WINDOWS {
            self.branch(handler, BranchKind::FarAddress(Reg::X0));
            self.push(Reg::X0);
            self.mov_imm64(Reg::X0, 1); // add it
            self.push(Reg::X0);
            self.foreign_call(&ForeignFunction::of_words(
                "kernel32.dll",
                "SetConsoleCtrlHandler",
                2,
            ));
            return self.add_sp_imm(2 * Self::PUSH_STRIDE);
        }
        const SIGINT: u64 = 2;
        const SIGTERM: u64 = 15;
        // SA_RESTORER | SA_RESTART | SA_RESETHAND: calls that the signal
        // interrupts go on, and the next one does what it does by default.
        const FLAGS: u64 = 0x0400_0000 | 0x1000_0000 | 0x8000_0000;
        for signal in [SIGINT, SIGTERM] {
            self.sub_sp_imm(32);
            self.add_reg_sp_imm(Reg::X1, 0);
            for (label, at) in [(handler, 0), (back, 16)] {
                self.branch(label, BranchKind::FarAddress(Reg::X0));
                self.str_imm(Reg::X0, Reg::X1, at);
            }
            self.mov_imm64(Reg::X0, FLAGS);
            self.str_imm(Reg::X0, Reg::X1, 8);
            self.mov_imm64(Reg::X0, 0);
            self.str_imm(Reg::X0, Reg::X1, 24);
            self.mov_imm64(Reg::X0, signal);
            self.mov_imm64(Reg::X2, 0);
            self.mov_imm64(Reg::X3, 8);
            self.os_call(OsCall::SignalAction);
            self.add_sp_imm(32);
        }
    }
    fn stop_callback_waits(&mut self) {
        // Closing the console, signing out and shutting down.
        const CTRL_CLOSE_EVENT: u32 = 2;
        const MILLISECONDS: u64 = 60_000;
        if !WINDOWS {
            return;
        }
        let done = self.new_label();
        self.add_reg_sp_imm(Reg::X0, 0);
        self.ldr_imm(Reg::X0, Reg::X0, 0);
        self.asm().mov_u32_reg_reg(R::Rax, R::Rax);
        self.cmp_imm(Reg::X0, CTRL_CLOSE_EVENT);
        self.branch(done, BranchKind::Conditional(Cond::Lt));
        self.mov_imm64(Reg::X0, MILLISECONDS);
        self.push(Reg::X0);
        self.foreign_call(&ForeignFunction::of_words("kernel32.dll", "Sleep", 1));
        self.add_sp_imm(Self::PUSH_STRIDE);
        self.bind(done);
    }
    fn return_from_signal(&mut self) {
        if !WINDOWS {
            const RT_SIGRETURN: u64 = 15;
            self.asm().mov_imm64(R::Rax, RT_SIGRETURN);
            self.asm().syscall();
        }
    }
    fn os_pipe(&mut self) {
        if WINDOWS {
            let routine = self.generator.windows_runtime().system.pipe;
            self.with_system_arguments(0, |machine| machine.asm().call_label(routine));
            // Without a pipe both halves are ones, which is a failure still.
            self.asm().mov_reg_reg(R::Rcx, R::Rax);
            self.asm().shr_reg_imm8(R::Rcx, 32);
            self.compare_os_result();
            let failed = self.new_label();
            self.asm().jcc_label(Condition::AboveOrEqual, failed);
            self.asm().mov_u32_reg_reg(R::Rax, R::Rax);
            self.compare_os_result();
            self.bind(failed);
            return;
        }
        const O_CLOEXEC: u64 = 0o2_000_000;
        let done = self.new_label();
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X0, 0);
        self.mov_imm64(Reg::X1, O_CLOEXEC);
        self.system_call(293, 2); // pipe2
        self.asm().load_u32_ptr(R::Rcx, R::Rsp, 4);
        self.asm().load_u32_ptr(SCRATCH, R::Rsp, 0);
        self.add_sp_imm(16);
        self.compare_os_result();
        self.asm().jcc_label(Condition::AboveOrEqual, done);
        self.mov(R::Rax, SCRATCH);
        self.bind(done);
    }
    fn cset_syscall_succeeded(&mut self) {
        self.set_byte(R::Rax, Condition::Below.setcc_opcode());
    }
    fn os_fail_path_too_long(&mut self) {
        const ENAMETOOLONG: i64 = 36;
        self.asm().mov_imm64(R::Rax, -ENAMETOOLONG as u64);
        self.compare_os_result();
    }
    fn os_open_arguments(&mut self, purpose: OpenFor) {
        let platform = self.generator.platform;
        let (flags, mode) = match purpose {
            OpenFor::Reading => (platform.open_read_flags(), 0),
            OpenFor::Listing => (platform.open_directory_flags(), 0),
            OpenFor::Writing => (platform.open_write_flags(false), 0o644),
            OpenFor::Appending => (platform.open_write_flags(true), 0o644),
        };
        // A program started later does not keep the file open.
        let close_on_execute = if WINDOWS { 0 } else { 0o2_000_000 };
        self.mov_imm64(Reg::X1, flags | close_on_execute);
        self.mov_imm64(Reg::X2, mode);
    }
    fn os_mkdir_arguments(&mut self) {
        self.mov_imm64(Reg::X1, 0o755);
    }
    fn os_stat_arguments(&mut self, path: Reg, buffer: Reg) -> Reg {
        if WINDOWS {
            self.mov_reg(Reg::X0, path);
            self.mov_reg(Reg::X1, buffer);
            return Reg::X0;
        }
        const AT_FDCWD: i64 = -100;
        self.mov_imm64(Reg::X0, AT_FDCWD as u64);
        self.mov_reg(Reg::X1, path);
        self.mov_reg(Reg::X2, buffer);
        self.mov_imm64(Reg::X3, 0);
        Reg::X1
    }
    fn os_compare_stat_kind(&mut self, buffer: Reg, kind: FileKind) {
        if WINDOWS {
            const DIRECTORY_SHIFT: u8 = 4; // FILE_ATTRIBUTE_DIRECTORY
            self.ldr_imm(Reg::X0, buffer, 0);
            self.asm().shr_reg_imm8(R::Rax, DIRECTORY_SHIFT);
            self.asm().and_reg_imm32(R::Rax, 1);
            self.cmp_imm(Reg::X0, u32::from(matches!(kind, FileKind::Directory)));
            return;
        }
        const ST_MODE: i32 = 24;
        let bits = match kind {
            FileKind::Directory => 0o4, // S_IFDIR >> 12
            FileKind::Regular => 0o10,  // S_IFREG >> 12
        };
        self.asm().load_u32_ptr(R::Rax, r(buffer), ST_MODE);
        self.asm().shr_reg_imm8(R::Rax, 12);
        self.cmp_imm(Reg::X0, bits);
    }
    fn os_monotonic_ns(&mut self) {
        // The Linux syscall's failure branch needs a relocatable literal.
        // A Windows object imports the runtime clock shim directly.
        let diagnostic = (!WINDOWS).then(|| {
            let aligned = self.rodata.len().next_multiple_of(8);
            self.rodata.resize(aligned, 0);
            let at = self.intern_rodata(X64Runtime::CLOCK_FAILURE);
            self.rodata_address(at)
        });
        self.generator.emit_monotonic_read(diagnostic);
    }

    fn os_wall_clock_millis(&mut self, message: &[u8]) {
        if WINDOWS {
            let clock = self.generator.windows_runtime().win_time_now_millis;
            self.with_system_arguments(0, |machine| machine.asm().call_label(clock));
            return;
        }
        self.sub_sp_imm(16);
        self.add_reg_sp_imm(Reg::X0, 0);
        self.mov_imm64(Reg::X1, 0); // time zone
        self.os_call(OsCall::TimeOfDay);
        self.emit_abort_if_syscall_failed(message);
        self.asm().load_ptr(R::Rax, R::Rsp, 0); // tv_sec
        self.asm().load_ptr(R::Rcx, R::Rsp, 8); // tv_usec
        self.mov_imm64(Reg::X2, 1000);
        self.mul_reg(Reg::X0, Reg::X0, Reg::X2);
        self.udiv_reg(Reg::X1, Reg::X1, Reg::X2);
        self.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.add_sp_imm(16);
    }

    fn os_zone_offset(&mut self) {
        if WINDOWS {
            let zone = self.generator.windows_runtime().win_zone_offset;
            self.with_system_arguments(1, |machine| machine.asm().call_label(zone));
        } else {
            self.mov_imm64(Reg::X0, u64::MAX);
        }
    }

    fn native_call(&mut self, call: NativeCall) {
        match call {
            NativeCall::CurrentDirectory => {
                // The answer is a length; the caller wants the buffer, or
                // null.
                self.mov(SCRATCH, R::Rax);
                if WINDOWS {
                    let routine = self.generator.windows_runtime().win_getcwd;
                    self.with_system_arguments(2, |machine| machine.asm().call_label(routine));
                } else {
                    self.system_call(79, 2); // getcwd
                }
                let failed = self.asm().create_text_label();
                let done = self.asm().create_text_label();
                self.asm().test_reg_reg(R::Rax, R::Rax);
                self.asm().jcc_label(Condition::LessEqual, failed);
                self.mov(R::Rax, SCRATCH);
                self.asm().jmp_label(done);
                self.asm().bind_text_label(failed);
                self.asm().mov_imm64(R::Rax, 0);
                self.asm().bind_text_label(done);
            }
            NativeCall::TemporaryDirectory => {
                assert!(WINDOWS, "TMPDIR names it elsewhere");
                let routine = self.generator.windows_runtime().win_get_temp_path;
                self.mov(SCRATCH, R::Rax);
                self.with_system_arguments(2, |machine| machine.asm().call_label(routine));
                let done = self.asm().create_text_label();
                self.asm().test_reg_reg(R::Rax, R::Rax);
                self.asm().jcc_label(Condition::Less, done);
                // The length leaves out a final separator; the text ends there.
                self.asm().add_reg_reg(R::Rax, SCRATCH);
                self.asm().mov_imm64(R::Rcx, 0);
                self.strb_reg_offset(Reg::X1, Reg::X0, Reg::X1);
                self.mov(R::Rax, SCRATCH);
                self.asm().bind_text_label(done);
            }
            NativeCall::Sleep if WINDOWS => {
                let sleep = self.generator.windows_runtime().win_sleep;
                self.add_reg_imm(Reg::X0, Reg::X0, 999);
                self.mov_imm64(Reg::X1, 1000);
                self.udiv_reg(Reg::X0, Reg::X0, Reg::X1); // milliseconds
                self.with_system_arguments(1, |machine| machine.asm().call_label(sleep));
            }
            NativeCall::Sleep => {
                // nanosleep(&{0, microseconds * 1000}, NULL)
                self.asm().mov_imm64(SCRATCH, 1000);
                self.asm().imul_reg_reg(R::Rax, SCRATCH);
                self.asm().push_reg(R::Rax);
                self.asm().mov_imm64(R::Rax, 0);
                self.asm().push_reg(R::Rax);
                self.lea(R::Rax, R::Rsp, 0);
                self.asm().mov_imm64(R::Rcx, 0);
                self.system_call(35, 2);
                self.lea(R::Rsp, R::Rsp, 16);
            }
        }
    }

    fn capture_entry_arguments(&mut self) {
        // The kernel leaves argc at the stack top; `emit_store_command_line_
        // state` reads it above a frame pointer.
        self.asm().push_reg(R::Rbp);
        self.asm().mov_reg_reg(R::Rbp, R::Rsp);
        if WINDOWS {
            // Everything that prints needs the standard handles.
            let init = self.generator.windows_runtime().win_init;
            self.asm().call_label(init);
        }
        self.generator.emit_store_command_line_state();
        if !WINDOWS {
            self.lea(R::Rsp, R::Rsp, -8); // back to a multiple of 16
        }
    }
    fn use_foreign_libraries(&mut self) {
        if !WINDOWS {
            // The dynamic loader and the C library keep their thread block
            // in FS; threads they start must not be left behind on exit.
            self.asm().record_in_gs = true;
            self.foreign = true;
        }
    }

    const MAP_PRIVATE_ANONYMOUS: u64 = 0x22;
    const ACCEPT_FLAGS: u64 = 0x8_0000; // SOCK_CLOEXEC

    fn net_call(&mut self, call: NetCall, count: usize) {
        if WINDOWS {
            self.windows_net_call(call, count);
        } else {
            self.unix_net_call(call, count);
        }
    }
    fn swap(&mut self) {
        self.asm().xchg_mem_reg(r(Reg::X0), r(Reg::X1));
        self.mov_reg(Reg::X0, Reg::X1);
    }
    fn library_net_call(&mut self, _call: NetCall) {
        unreachable!("`std.net` has its own resolver on Linux")
    }

    fn convention(&self) -> Convention {
        match WINDOWS {
            true => Convention::Windows,
            false => Convention::SystemV,
        }
    }

    fn foreign_call(&mut self, function: &ForeignFunction) {
        let count = function.arguments.len();
        let plan = self.convention().plan(function.arguments, function.named);
        // Either parity of expression stack can reach this boundary.
        // Both ABIs keep r12, so it remembers the exact unaligned top.
        debug_assert!(plan.stack.is_multiple_of(16));
        self.mov(SCRATCH, R::Rsp);
        self.asm().and_reg_imm32(R::Rsp, -16);
        if plan.stack > 0 {
            self.asm().sub_reg_imm32(R::Rsp, plan.stack as i32);
        }
        let load = |machine: &mut Self, to: R, step: &Move| {
            let from = Self::PUSH_STRIDE as i32 * (count - 1 - step.argument) as i32;
            machine.asm().load_ptr(to, SCRATCH, from);
            if let Some(at) = step.within {
                machine.asm().load_ptr(to, to, at as i32);
            }
        };
        for step in &plan.moves {
            match step.place {
                Place::Stack(to) => {
                    load(self, R::Rax, step);
                    self.asm().store_ptr(R::Rsp, to as i32, R::Rax);
                }
                Place::Float(number) => {
                    load(self, R::Rax, step);
                    self.sse(0x66, true, 0x6e, number, R::Rax as u32); // movq
                }
                Place::General(number) => load(self, Self::library_register(number), step),
            }
        }
        // A variadic function reads here how many SSE registers it got.
        self.asm().mov_imm64(R::Rax, u64::from(plan.floats));
        match function.address {
            Some(slot) => {
                // No ABI passes anything in r11.
                self.asm().load_ptr(R::R11, R::Rbp, slot as i32);
                self.asm().call_reg(R::R11);
            }
            None => self.asm().call_foreign(function.library, function.symbol),
        }
        self.mov(R::Rsp, SCRATCH);
        if let Some((StructResult::Registers(registers), buffer)) = &function.returns {
            for &(at, place) in registers {
                let from = match place {
                    Place::General(0) => R::Rax,
                    Place::General(_) => R::Rdx,
                    Place::Float(number) => {
                        self.sse(0x66, true, 0x7e, number, R::Rcx as u32); // movq
                        R::Rcx
                    }
                    Place::Stack(_) => unreachable!("a result in registers"),
                };
                let to = (buffer + at) as i32;
                self.asm().store_ptr(R::Rbp, to, from);
            }
        }
    }

    fn enter_from_library(&mut self, parameters: &[ForeignArg]) {
        self.lea(R::Rsp, R::Rsp, -Self::LIBRARY_FRAME);
        self.library_frame(false);
        let plan = self.convention().plan(parameters, None);
        for (pushed, step) in plan.moves.iter().enumerate() {
            let reg = match step.place {
                Place::General(number) => Self::library_register(number),
                Place::Float(number) => {
                    self.sse(0x66, true, 0x7e, number, R::Rax as u32); // movq
                    R::Rax
                }
                Place::Stack(at) => {
                    // The return address is between.
                    let above = Self::LIBRARY_FRAME
                        + 8
                        + Self::PUSH_STRIDE as i32 * pushed as i32
                        + at as i32;
                    self.asm().load_ptr(R::Rax, R::Rsp, above);
                    R::Rax
                }
            };
            self.asm().push_reg(reg);
        }
    }

    fn return_to_library(&mut self, count: usize, float: bool) {
        self.lea(R::Rsp, R::Rsp, Self::PUSH_STRIDE as i32 * count as i32);
        if float {
            self.sse(0x66, true, 0x6e, 0, R::Rax as u32); // movq
        }
        self.library_frame(true);
        self.lea(R::Rsp, R::Rsp, Self::LIBRARY_FRAME);
        self.ret();
    }

    fn argument_count(&mut self, scratch: Reg) -> Reg {
        let cell = self.generator.command_line_argc;
        self.asm().mov_data_addr(r(scratch), cell);
        self.ldr_imm(scratch, scratch, 0);
        scratch
    }
    fn arguments(&mut self, scratch: Reg) -> Reg {
        // The cell points at the argument after the program's name.
        let cell = self.generator.command_line_argv1_base;
        self.asm().mov_data_addr(r(scratch), cell);
        self.ldr_imm(scratch, scratch, 0);
        self.sub_reg_imm(scratch, scratch, 8);
        scratch
    }
    fn environment(&mut self, scratch: Reg) -> Reg {
        let cell = self.generator.environment_base;
        self.asm().mov_data_addr(r(scratch), cell);
        self.ldr_imm(scratch, scratch, 0);
        scratch
    }

    fn rodata(&mut self) -> &mut Vec<u8> {
        &mut self.rodata
    }
    fn cell_offset(&self, cell: Address<Self>) -> usize {
        self.generator.asm.data_labels[cell.0]
    }
    fn dwarf_register(register: Reg) -> u8 {
        match r(register) {
            R::Rax => 0,
            R::Rdx => 1,
            R::Rcx => 2,
            R::Rbx => 3,
            R::Rsi => 4,
            R::Rdi => 5,
            R::Rbp => 6,
            R::Rsp => 7,
            // The others have the numbers of the processor.
            other => other as u8,
        }
    }
    fn dwarf_double_register(register: u32) -> u8 {
        17 + register as u8
    }
    fn into_executable(mut self, mut debug: DebugInfo) -> Result<Vec<u8>, &'static str> {
        self.emit_large_frames();
        self.generator.emit_stack_overflow_abort_runtime();
        self.generator.emit_print_i64_runtime();
        self.generator.emit_windows_runtime();
        let asm = &mut self.generator.asm;
        let base = asm.data.len().next_multiple_of(16);
        asm.data.resize(base, 0);
        asm.data.extend_from_slice(&self.rodata);
        for (label, offset) in self.rodata_labels {
            asm.data_labels[label.0] = base + offset;
        }
        let object = self.generator.asm.finish();
        let code_len = object.text.len();
        if WINDOWS {
            debug.end_at(code_len);
            return Ok(crate::pe::write_executable(object, &debug));
        }
        let mut image = crate::write_executable_for_target(Self::target(), object);
        crate::elf::add_debug_info(
            &mut image,
            debug,
            NativeArchitecture::X86_64,
            code_len,
            None,
        );
        Ok(image)
    }

    fn prepare_collector(
        &mut self,
        host: CollectorEntries,
        can_spawn: bool,
        options: &GcOptions,
    ) -> Collector<Self> {
        let generator = &mut self.generator;
        generator.gc_generational = true;
        generator.gc_options = *options;
        generator.can_spawn_mutators = can_spawn;
        generator.gc_alloc = host.alloc;
        generator.gc_store_pointer = host.field_store;
        generator.prepare_generational_runtime();
        let wrappers = can_spawn.then(|| [(); 3].map(|()| generator.asm.create_text_label()));
        self.wrappers = wrappers;
        let runtime = self.generator.gc_gen.as_ref().expect("just prepared");
        Collector {
            labels: runtime.labels.clone(),
            data: runtime.data.clone(),
            threads: wrappers.map(|[block, unblock, heap_write]| {
                let native = runtime.threads.expect("thread leaves");
                ThreadRoutines {
                    spawn: native.spawn,
                    join: native.join,
                    block,
                    unblock,
                    heap_write,
                    hooks: runtime.labels.mutators.expect("mutator hooks"),
                }
            }),
        }
    }
    fn start_legacy(&mut self) {
        self.generator.emit_initialize_stack_floor();
    }
    fn start_collector(&mut self, _collector: &Collector<Self>) {
        self.generator.emit_start_generational_runtime();
        self.generator.emit_initialize_stack_floor();
    }
    /// The thread leaves take a frame that lies *below* rbp and slot offsets
    /// counted down from there, so rbp points at the end of the copied part
    /// for the length of the call.
    fn spawn_thread(&mut self, spawn: Label, entry: Label, frame_bytes: u32, cells: &[u32]) {
        let copied = frame_bytes.next_multiple_of(16);
        let mut table = vec![cells.len() as i64];
        table.extend(cells.iter().map(|&offset| i64::from(copied - offset)));
        // The child reads this immutable table through a data reference.
        // Keep it with the other relocated, word-aligned object literals.
        let offset = self.rodata.len().next_multiple_of(8);
        self.rodata.resize(offset, 0);
        for value in table {
            self.rodata.extend_from_slice(&value.to_le_bytes());
        }
        let table = self.rodata_address(offset);
        self.asm().push_reg(R::Rbp);
        self.lea(R::Rbp, R::Rbp, copied as i32);
        self.asm().lea_text_addr(R::Rdi, entry);
        self.asm().mov_imm64(R::Rsi, u64::from(copied));
        self.asm().mov_data_addr(R::Rdx, table);
        self.asm().call_label(spawn);
        self.asm().pop_reg(R::Rbp);
    }
    /// The leaf leaves the copy at the very top of the new stack. Frames grow
    /// upwards here, so move it down to make room for the body's own slots.
    fn begin_thread(&mut self, frame_bytes: u32) {
        let copied = frame_bytes.next_multiple_of(16);
        let exit = self.generator.gc_gen.as_ref().expect("prepared").threads;
        let exit = exit.expect("thread leaves").exit;
        let body = self.new_label();
        self.lea(R::Rsi, R::Rbp, -(copied as i32));
        let room = FRAME_LIMIT as i32;
        if WINDOWS {
            // The stack only grows from one page to the next.
            for below in (4096..=room).step_by(4096) {
                self.asm().store_ptr(R::Rsi, -below, R::Rsi);
            }
        }
        self.lea(R::Rbp, R::Rsi, -room);
        self.mov(R::Rsp, R::Rbp);
        self.mov(R::Rdi, R::Rbp);
        self.asm().mov_imm64(R::Rcx, u64::from(copied));
        self.asm().rep_movsb();
        self.asm().call_label(body);
        self.asm().jmp_label(exit);
        self.bind(body);
    }
    fn label_offset(&self, label: Label) -> usize {
        self.generator.asm.text_labels[label.place()].expect("the label is bound")
    }
    fn set_overflow_trace(&mut self, label: Label) {
        self.generator.stack_overflow_trace = Some(label);
    }
    fn set_overflow_receiver(&mut self, receiver: Label) -> Label {
        let report = self.new_label();
        self.generator.stack_overflow_receiver = Some((receiver, report));
        report
    }
    fn stack_overflow_label(&mut self) -> Label {
        self.generator.stack_overflow_abort
    }
    fn check_stack(&mut self) {
        let abort = self.generator.stack_overflow_abort;
        if WINDOWS {
            /// Room for the message, the collector and a routine's frame.
            const MARGIN: i32 = 256 * 1024;
            self.asm().load_windows_stack_bottom(SCRATCH);
            self.lea(SCRATCH, SCRATCH, MARGIN);
        } else if self.generator.gc_generational {
            self.asm()
                .load_local_mutator_word(SCRATCH, thread_offsets().floor);
        } else {
            let floor = self.generator.stack_floor;
            self.asm().mov_data_addr(SCRATCH, floor);
            self.asm().load_ptr(SCRATCH, SCRATCH, 0);
        }
        self.compare(R::Rsp, SCRATCH);
        self.asm().jcc_label(Condition::Below, abort);
    }
    fn mutator_field_address(&mut self, dst: Reg, offset: u32) {
        let runtime = self.generator.gc_gen.as_ref().expect("prepared");
        if WINDOWS && runtime.windows_tls.is_none() {
            // The only thread's record is part of the collector's data.
            let cell = runtime.data.runtime;
            self.asm().mov_data_addr(r(dst), cell);
            self.ldr_imm(dst, dst, 0);
            let offsets = thread_offsets();
            // There the top of the roots is a word outside the record.
            let at = if offset == offsets.top as u32 {
                offsets.runtime_top as u32
            } else {
                offsets.threads as u32 + offset
            };
            self.add_reg_imm(dst, dst, at);
            return;
        }
        self.asm()
            .load_local_mutator_word(r(dst), thread_offsets().self_ptr);
        self.add_reg_imm(dst, dst, offset);
    }
    fn load_root_cell(&mut self, slow: Label) {
        use crate::x64_asm::LoadRecord;
        let o = thread_offsets();
        match self.generator.load_fast().record {
            LoadRecord::Fs => {
                self.asm().load_fs_u64(SCRATCH, o.phase_open);
                self.asm().test_reg_reg(SCRATCH, SCRATCH);
            }
            LoadRecord::WindowsTeb(index) => {
                self.asm().mov_data_addr(SCRATCH, index);
                self.asm().load_u32_ptr(SCRATCH, SCRATCH, 0);
                self.asm().load_windows_tls_slot(SCRATCH);
                self.asm().cmp_mem_imm8(SCRATCH, o.phase_open, 0);
            }
            LoadRecord::Runtime(runtime) => {
                // A single mutator has no TLS. Its record is at index zero.
                self.asm().mov_data_addr(SCRATCH, runtime);
                self.asm().load_ptr(SCRATCH, SCRATCH, 0);
                self.asm()
                    .cmp_mem_imm8(SCRATCH, o.threads + o.phase_open, 0);
            }
        }
        let closed = self.asm().short_jump(0x74); // je
        self.call_atomic_routine(slow);
        let done = self.asm().short_jump(0xeb); // jmp
        self.asm().land_short_jump(closed);
        self.asm().load_ptr(R::Rax, R::Rax, 0);
        self.asm().land_short_jump(done);
    }
    fn emit_heap_field_load(&mut self, slow: Label, check: Option<Label>) {
        let mut fast = self.generator.load_fast();
        fast.field_load = slow;
        fast.check = check;
        self.ldr_imm(Reg::X0, Reg::X8, 0);
        self.asm().emit_field_load_fast(&fast);
    }
    fn emit_heap_field_store(
        &mut self,
        _heap_pages: u32,
        slow: Label,
        check: Option<Label>,
        fresh: bool,
    ) {
        let mut fast = self.generator.store_fast();
        fast.field_store = slow;
        fast.fresh = fresh;
        fast.check = check;
        self.asm().emit_field_store_fast(&fast);
    }
    fn emit_collector(&mut self, _collector: &Collector<Self>, _options: &GcOptions) {
        if let Some([block, unblock, heap_write]) = self.wrappers {
            let GenerationalRuntime {
                threads,
                write_heap_string,
                ..
            } = self.generator.gc_gen.as_ref().expect("prepared");
            let threads = threads.expect("thread leaves");
            let write_heap_string = *write_heap_string;
            for (entry, target) in [(block, threads.block), (unblock, threads.unblock)] {
                self.emit_keeping_call(entry, target);
                self.ret();
            }
            self.emit_keeping_calls(heap_write, |machine| {
                machine.mov(R::Rdi, R::Rcx);
                machine.asm().call_label(write_heap_string);
                // The outcome takes the place of the first of `ALL`.
                let first = 8 * (ALL.len() as i32 - 1);
                machine.asm().store_ptr(R::Rsp, first, R::Rax);
            });
            self.compare_os_result();
            self.ret();
        }
        self.generator.emit_generational_runtime();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_expression_push_and_pop_take_one_instruction_each() {
        fn check<const WINDOWS: bool>() {
            let mut machine = X64::<WINDOWS>::default();
            assert_eq!(X64::<WINDOWS>::PUSH_STRIDE, 8);
            assert_eq!(X64::<WINDOWS>::LINK_BYTES, 0);
            let start = machine.code_end();
            machine.push(Reg::X0);
            machine.save_link();
            machine.restore_link();
            machine.pop(Reg::X1);
            assert_eq!(&machine.asm().text[start..], &[0x50, 0x59]);
        }
        check::<false>();
        check::<true>();
    }

    #[test]
    fn foreign_calls_align_both_stack_parities_and_restore_the_argument_base() {
        fn check<const WINDOWS: bool>() {
            for count in [0, 1, 7, 8] {
                let mut machine = X64::<WINDOWS>::default();
                for _ in 0..count {
                    machine.push(Reg::X0);
                }
                let start = machine.code_end();
                let function = ForeignFunction::of_words("fixture", "test", count);
                machine.foreign_call(&function);
                let code = &machine.asm().text[start..];
                let mut prefix = vec![
                    0x49, 0x89, 0xe4, // mov r12, rsp
                    0x48, 0x81, 0xe4, 0xf0, 0xff, 0xff, 0xff, // and rsp, -16
                ];
                // Win64 needs 32 bytes of shadow space even without arguments.
                let stack = if WINDOWS {
                    32 + 8 * count.saturating_sub(4)
                } else {
                    8 * count.saturating_sub(6)
                };
                if stack > 0 {
                    prefix.extend([0x48, 0x81, 0xec]); // sub rsp, imm32
                    prefix.extend((stack.next_multiple_of(16) as u32).to_le_bytes());
                }
                assert!(code.starts_with(&prefix), "{code:x?}");
                assert!(code.ends_with(&[0x4c, 0x89, 0xe4])); // mov rsp, r12
            }
        }
        check::<false>();
        check::<true>();
    }

    #[test]
    fn register_groups_preserve_stack_alignment() {
        fn check<const WINDOWS: bool>() {
            let regs = [Reg::X0, Reg::X1, Reg::X2];
            for n in 0..=regs.len() {
                let mut machine = X64::<WINDOWS>::default();
                let start = machine.code_end();
                machine.push_group(&regs[..n]);
                let mut expected = Vec::new();
                if n % 2 == 1 {
                    // lea rsp, [rsp - 8]
                    expected.extend([0x48, 0x8d, 0x64, 0x24, 0xf8]);
                }
                expected.extend_from_slice(&[0x50, 0x51, 0x52][..n]);
                assert_eq!(&machine.asm().text[start..], &expected);
                machine.pop_group(&regs[..n]);
                expected.extend([0x58, 0x59, 0x5a][..n].iter().rev());
                if n % 2 == 1 {
                    // lea rsp, [rsp + 8]
                    expected.extend([0x48, 0x8d, 0x64, 0x24, 0x08]);
                }
                assert_eq!(&machine.asm().text[start..], &expected);
            }
        }
        check::<false>();
        check::<true>();
    }
}
