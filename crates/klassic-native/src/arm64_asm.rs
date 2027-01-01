//! AArch64 machine code: registers, conditions, labels and the instruction
//! encoder the Apple Silicon code generator writes through, together with the
//! `PortableAsm` implementation the shared collector routines use.

use klassic_span::collections::HashMap;

use super::{gc_generational, os, os_linux};
use crate::debug_info::DebugInfo;
use crate::elf;
use crate::foreign_abi::{Convention, ForeignArg, Move, Place, StructResult};
use crate::gc_codegen::production::{PHASE_OPEN, thread_offsets};
use crate::gc_options::GcOptions;
use crate::machine::*;
use crate::macho::{self, DataFixup, FixupSection};
use crate::portable_asm;
use crate::root_lifetimes::{Event, FlowLog};
use crate::{NativeArchitecture, NativeTarget};

/// One bump-allocator segment. Exhaustion mmaps a fresh segment (the
/// old one leaks until the backend grows a collector — same place the
/// x86_64 backend started).
/// Darwin MAP_ANON | MAP_PRIVATE.
pub(super) const MMAP_ANON_PRIVATE: u64 = 0x1002;
pub(super) const PROT_READ_WRITE: u64 = 3;

pub(super) struct BranchFixup {
    pub(super) code_offset: usize,
    pub(super) label: Label,
    pub(super) kind: BranchKind,
}

/// What `enter_from_library` saves: x19 to x30 and d8 to d15.
const LIBRARY_FRAME: u32 = 160;

/// The registers that hold something for as long as a thread runs.
const THREAD_REGISTERS: [Reg; THREAD_REGISTER_CELLS] = [
    Reg::X21,
    Reg::X22,
    Reg::X23,
    Reg::X24,
    Reg::X25,
    Reg::X26,
    Reg::X28,
];

// B and BL have signed 26-bit displacements in words. A wrapped BL at the
// process entry can jump below __TEXT before the first line of user code.
const BRANCH_REACH: usize = 1 << 27;
const ISLAND_BYTES: usize = 64 * 1024;
const ISLAND_SPACING: usize = 16 * 1024 * 1024;

/// A pool of unconditional jumps in unreachable space. A call keeps its BL
/// at the original site, so every relay preserves LR, flags and all registers.
/// Unlike inserting instructions after assembly, reserving this space keeps
/// source locations, trace tables and the incremental link layout unchanged.
struct BranchIsland {
    start: usize,
    jumps: HashMap<usize, usize>,
}

fn in_branch_reach(from: usize, to: usize) -> bool {
    if to >= from {
        to - from < BRANCH_REACH
    } else {
        from - to <= BRANCH_REACH
    }
}

fn branch_word(opcode: u32, from: usize, to: usize) -> u32 {
    assert!(in_branch_reach(from, to));
    opcode | ((to.wrapping_sub(from) >> 2) as u32 & 0x03ff_ffff)
}

/// Build the path from the destination back toward the source. A previously
/// linked path to the same destination can be reused at any intermediate hop.
fn link_branch(
    code: &mut [u8],
    islands: &mut [BranchIsland],
    from: usize,
    target: usize,
    opcode: u32,
) -> Result<u32, &'static str> {
    let mut to = target;
    while !in_branch_reach(from, to) {
        let forward = from < to;
        let mut candidates = islands.iter_mut().filter(|island| {
            let at = island.start + island.jumps.len() * 4;
            let spot = island.jumps.get(&target).copied().unwrap_or(at);
            (island.jumps.contains_key(&target) || at < island.start + ISLAND_BYTES)
                && from.min(to) < spot
                && spot < from.max(to)
                && in_branch_reach(spot, to)
        });
        let island = if forward {
            candidates.next()
        } else {
            candidates.next_back()
        }
        .ok_or("ARM64 branch exceeds 128 MiB and no intermediate jump slot is reachable")?;
        let at = island.start + island.jumps.len() * 4;
        to = *island.jumps.entry(target).or_insert_with(|| {
            let jump = branch_word(0x1400_0000, at, to);
            code[at..at + 4].copy_from_slice(&jump.to_le_bytes());
            at
        });
    }
    Ok(branch_word(opcode, from, to))
}

/// How far a conditional branch reaches, in bytes, in either direction.
const SHORT_REACH: usize = 1 << 20;

fn in_short_reach(from: usize, to: usize) -> bool {
    if to >= from {
        to - from < SHORT_REACH
    } else {
        from - to <= SHORT_REACH
    }
}

#[derive(Default)]
pub(crate) struct Assembler {
    pub(super) code: Vec<u8>,
    pub(super) rodata: Vec<u8>,
    pub(super) fixups: Vec<DataFixup>,
    pub(super) imports: Vec<macho::Import>,
    pub(super) labels: Vec<Option<usize>>,
    /// Where the label bound last points.
    pub(super) last_bound: usize,
    pub(super) flow: FlowLog,
    pub(super) branches: Vec<BranchFixup>,
    /// How many of `branches` reach their target for certain; see
    /// `bridge_far_branches`.
    bridged: usize,
    islands: Vec<BranchIsland>,
    /// Total bytes reserved in `__DATA,__bss` (the GC's zero-init cells).
    /// Zero for pre-GC programs, so no writable segment is emitted.
    pub(super) bss_len: usize,
    /// Set by the PortableAsm `bt_reg_imm8` lowering (which becomes a
    /// flag-setting `tst reg, #(1<<bit)` → Z = (bit == 0)); the next
    /// `jcc_label` consumes it to remap the x86 carry-based condition to
    /// the AArch64 zero-based one. The GC always emits the branch
    /// immediately after the bit test.
    pub(super) bt_pending: bool,
    /// The labels behind the thread routines of a program that can start
    /// threads.
    pub(super) mutators: Option<gc_generational::Mutators>,
    /// Where `check_stack` goes when the stack is nearly used up.
    pub(super) stack_overflow: Option<Label>,
    overflow_trace: Option<Label>,
    /// What to try before the report, and the label of the report.
    overflow_receiver: Option<(Label, Label)>,
    /// The lowest address the stack may reach. With the generational collector
    /// each thread's record has its own.
    pub(super) stack_floor: Option<DataLabel>,
    /// Whether the program is for Linux rather than macOS.
    pub(crate) linux: bool,
    /// What a Linux program has instead of libSystem.
    pub(super) linux_library: os_linux::Library,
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
pub(super) const ALLOC_SAVED: [Reg; 10] = [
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
pub(super) const BARRIER_SAVED: [Reg; 11] = [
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

/// What a function may use below the stack's lowest allowed address: room for
/// the message, the collector and a routine's frame.
pub(super) const STACK_MARGIN: u64 = 256 << 10;

/// The stack of a thread the program starts.
pub(super) const THREAD_STACK_BYTES: u64 = 8 << 20;

impl Assembler {
    /// Work out how far the main thread's stack may grow. Without a limit the
    /// lowest address stays 0, which no check finds passed.
    fn emit_initialize_stack_floor(&mut self) {
        let done = self.new_label();
        self.sub_sp_imm(16);
        self.os_stack_limit();
        self.branch(done, BranchKind::Conditional(Cond::Hs));
        self.add_reg_sp_imm(Reg::X1, 0);
        self.ldr_imm(Reg::X0, Reg::X1, 0);
        // Linux says "no limit" with -1 and Darwin with the largest positive
        // number, which leaves a negative address.
        self.tst_reg(Reg::X0, Reg::X0);
        self.branch(done, BranchKind::Conditional(Cond::Mi));
        self.sub_reg(Reg::X0, Reg::X1, Reg::X0);
        self.mov_imm64(Reg::X1, STACK_MARGIN);
        self.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.tst_reg(Reg::X0, Reg::X0);
        self.branch(done, BranchKind::Conditional(Cond::Mi));
        if let Some(floor) = self.stack_floor {
            self.load_data_address(Reg::X1, floor);
            self.str_imm(Reg::X0, Reg::X1, 0);
        } else {
            self.str_imm(Reg::X0, Reg::X28, thread_offsets().floor as u32);
        }
        self.bind(done);
        self.add_sp_imm(16);
    }

    fn emit_stack_overflow_abort(&mut self) {
        if self.stack_overflow.is_some() || self.overflow_receiver.is_some() {
            if let Some(entry) = self.stack_overflow {
                self.bind(entry);
            }
            if let Some((receiver, report)) = self.overflow_receiver {
                self.branch(receiver, BranchKind::Unconditional);
                self.bind(report);
            }
            self.emit_write_rodata(STDERR_FD, b"klassic: stack overflow\n");
            match self.overflow_trace {
                Some(trace) => self.branch(trace, BranchKind::Unconditional),
                None => self.emit_exit(1),
            }
        }
    }

    /// Preserve every live volatile register around a foreign clock call.
    /// Stack layout: 9 GPR pairs (144), all 32 Q registers (512), timespec (16).
    /// FP/LR have a separate frame record. Only x0 and flags change on return.
    pub(super) fn emit_gc_monotonic_ns(&mut self) {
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
        self.os_call(OsCall::Write);
        self.mov_imm64(Reg::X0, 1);
        self.os_call(OsCall::Exit);
        self.word(0xd420_0000); // brk: exit cannot return
        self.bind(done);
        self.bt_pending = false;
    }
    pub(super) fn call_import(&mut self, symbol: macho::ImportSymbol) {
        if self.linux {
            return self.linux_call_library(symbol);
        }
        self.call_slot(symbol.into());
    }

    /// Store at the stack top the registers a function must keep, or load
    /// them with `load` set in the instructions.
    fn library_frame(&mut self, load: u32) {
        let pair =
            |first: u32, at: u32| load | (at / 8) << 15 | (first + 1) << 10 | (31 << 5) | first;
        for (at, first) in (19..=29).step_by(2).enumerate() {
            self.word(0xa900_0000 | pair(first, 16 * at as u32)); // x19..x30
        }
        for (at, first) in (8..=14).step_by(2).enumerate() {
            self.word(0x6d00_0000 | pair(first, 96 + 16 * at as u32)); // d8..d15
        }
    }

    fn import_slot(&mut self, symbol: macho::Import) -> usize {
        self.imports
            .iter()
            .position(|s| *s == symbol)
            .unwrap_or_else(|| {
                self.imports.push(symbol);
                self.imports.len() - 1
            })
    }

    fn call_slot(&mut self, symbol: macho::Import) {
        let slot = self.import_slot(symbol);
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
    pub(crate) fn word(&mut self, instruction: u32) {
        self.code.extend_from_slice(&instruction.to_le_bytes());
    }

    pub(super) fn new_label(&mut self) -> Label {
        self.labels.push(None);
        Label(self.labels.len() as u32 - 1)
    }

    pub(super) fn bind(&mut self, label: Label) {
        debug_assert!(self.labels[label.place()].is_none(), "label bound twice");
        self.labels[label.place()] = Some(self.code.len());
        self.last_bound = self.code.len();
        self.flow.note(self.code.len(), Event::Bind(label));
    }

    pub(super) fn branch(&mut self, label: Label, kind: BranchKind) {
        let event = match kind {
            BranchKind::Address(_) | BranchKind::FarAddress(_) => None,
            BranchKind::Link => Some(Event::Call(label)),
            BranchKind::Unconditional => Some(Event::Jump {
                to: label,
                always: true,
            }),
            BranchKind::Conditional(_)
            | BranchKind::CompareZero(_)
            | BranchKind::CompareNonZero(_) => Some(Event::Jump {
                to: label,
                always: false,
            }),
        };
        if let Some(event) = event {
            self.flow.note(self.code.len(), event);
        }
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

    pub(super) fn patch_jump(&mut self, at: usize, label: Label) {
        self.flow.fill_gap(at, label);
        self.code[at..at + 4].copy_from_slice(&0x1400_0000_u32.to_le_bytes());
        self.branches.push(BranchFixup {
            code_offset: at,
            label,
            kind: BranchKind::Unconditional,
        });
    }

    /// Conditional branches reach 1 MiB, others 128 MiB. So give those whose
    /// target is far away, or not known yet, an unconditional branch to go by.
    /// Those are put here, where execution must not arrive by itself.
    fn bridge_far_branches(&mut self) {
        let mut bridges: HashMap<usize, Label> = HashMap::default();
        for index in self.bridged..self.branches.len() {
            let BranchFixup {
                code_offset, label, ..
            } = self.branches[index];
            if !self.branches[index].kind.is_short() {
                continue;
            }
            if self.labels[label.place()].is_some_and(|target| in_short_reach(code_offset, target))
            {
                continue;
            }
            let bridge = match bridges.get(&label.place()) {
                Some(&bridge) => bridge,
                None => {
                    let bridge = self.new_label();
                    self.bind(bridge);
                    self.branch(label, BranchKind::Unconditional);
                    bridges.insert(label.place(), bridge);
                    bridge
                }
            };
            self.branches[index].label = bridge;
        }
        self.bridged = self.branches.len();
        // This is after a return or a jump over the bridges. Reserve the first
        // pool only past 64 MiB, then about 0.4% of additional code. Adjacent
        // pools also provide spare slots if one fills up.
        let next = self.islands.last().map_or(BRANCH_REACH / 2, |pool| {
            pool.start + ISLAND_BYTES + ISLAND_SPACING
        });
        if self.code.len() >= next {
            let start = self.code.len();
            self.islands.push(BranchIsland {
                start,
                jumps: HashMap::default(),
            });
            self.code.resize(start + ISLAND_BYTES, 0);
            self.last_bound = self.code.len();
        }
    }

    /// The same inside of a function that is large itself.
    pub(super) fn extend_branches(&mut self) {
        let Some(oldest) = self.branches.get(self.bridged) else {
            return;
        };
        if self.code.len().saturating_sub(oldest.code_offset) < SHORT_REACH / 4 * 3 {
            return;
        }
        let over = self.new_label();
        self.branch(over, BranchKind::Unconditional);
        self.bridge_far_branches();
        self.bind(over);
    }

    #[cfg(test)]
    pub(super) fn finish(&mut self) {
        self.finish_checked().unwrap();
    }

    /// Resolve every recorded branch against its bound label.
    fn finish_checked(&mut self) -> Result<(), &'static str> {
        // Everything is bound now, so this only adds what is too far.
        self.bridge_far_branches();
        for fixup in &self.branches {
            let target = self.labels[fixup.label.place()].expect("branch target label never bound");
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
                BranchKind::Unconditional | BranchKind::Link => link_branch(
                    &mut self.code,
                    &mut self.islands,
                    fixup.code_offset,
                    target,
                    word,
                )?,
                BranchKind::Conditional(_)
                | BranchKind::CompareZero(_)
                | BranchKind::CompareNonZero(_) => {
                    assert!(
                        in_short_reach(fixup.code_offset, target),
                        "a function is too large for its conditional branches"
                    );
                    word | (((delta_words as u32) & 0x7_ffff) << 5)
                }
            };
            self.code[fixup.code_offset..fixup.code_offset + 4]
                .copy_from_slice(&patched.to_le_bytes());
        }
        self.branches.clear();
        self.bridged = 0;
        Ok(())
    }

    /// `movz xd, #imm16, lsl #(16 * shift)`
    pub(super) fn movz(&mut self, reg: Reg, imm16: u16, shift: u32) {
        self.word(0xd280_0000 | (shift << 21) | (u32::from(imm16) << 5) | reg as u32);
    }

    /// `movk xd, #imm16, lsl #(16 * shift)`
    pub(super) fn movk(&mut self, reg: Reg, imm16: u16, shift: u32) {
        self.word(0xf280_0000 | (shift << 21) | (u32::from(imm16) << 5) | reg as u32);
    }

    /// Materialize an arbitrary 64-bit constant. Negative values get
    /// the movn-free simple form: movz/movk all four halfwords.
    pub(super) fn mov_imm64(&mut self, reg: Reg, value: u64) {
        self.movz(reg, value as u16, 0);
        for shift in 1..4u32 {
            let part = (value >> (16 * shift)) as u16;
            if part != 0 {
                self.movk(reg, part, shift);
            }
        }
    }

    /// `mov xd, xm` (orr xd, xzr, xm)
    pub(super) fn mov_reg(&mut self, dst: Reg, src: Reg) {
        self.word(0xaa00_03e0 | ((src as u32) << 16) | dst as u32);
    }

    pub(super) fn add_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x8b00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    pub(super) fn sub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xcb00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `mul xd, xn, xm` (madd with xzr accumulator)
    pub(super) fn mul_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9b00_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    pub(super) fn sdiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9ac0_0c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `udiv xd, xn, xm`
    pub(super) fn udiv_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9ac0_0800 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `msub xd, xn, xm, xa` — xd = xa - xn * xm (remainder helper).
    pub(super) fn msub_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg, acc: Reg) {
        self.word(
            0x9b00_8000
                | ((rhs as u32) << 16)
                | ((acc as u32) << 10)
                | ((lhs as u32) << 5)
                | dst as u32,
        );
    }

    /// `adds xd, xn, xm`
    pub(super) fn adds_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xab00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `subs xd, xn, xm`
    pub(super) fn subs_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xeb00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `smulh xd, xn, xm` — the high half of the signed 128-bit product.
    pub(super) fn smulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9b40_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `umulh xd, xn, xm` — the high half of the unsigned 128-bit product.
    pub(super) fn umulh_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x9bc0_7c00 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `sxtw xd, wn` — sign-extend the low 32 bits.
    pub(super) fn sxtw_reg(&mut self, dst: Reg, src: Reg) {
        self.word(0x9340_7c00 | ((src as u32) << 5) | dst as u32);
    }

    /// `cmp xn, xm, asr #63`
    pub(super) fn cmp_reg_sign_of(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xeb80_fc1f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    /// `cmp xn, xm` (subs xzr, xn, xm)
    pub(super) fn cmp_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xeb00_001f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    // The logical-register and unscaled load/store primitives below are
    // added for the AArch64 GC port and stay inert (dead code) until the
    // PortableAsm impl (M4) lowers `and/or/xor/test_reg_reg`,
    // `load/store_ptr`, and `bt_reg_imm8` onto them.

    /// `and xd, xn, xm` (logical AND, shifted register, shift 0).
    #[allow(dead_code)]
    pub(super) fn and_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0x8a00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `orr xd, xn, xm` (logical OR). `mov xd, xm` is the `xn = xzr` case.
    #[allow(dead_code)]
    pub(super) fn orr_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xaa00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `eor xd, xn, xm` (logical XOR).
    #[allow(dead_code)]
    pub(super) fn eor_reg(&mut self, dst: Reg, lhs: Reg, rhs: Reg) {
        self.word(0xca00_0000 | ((rhs as u32) << 16) | ((lhs as u32) << 5) | dst as u32);
    }

    /// `tst xn, xm` (ands xzr, xn, xm) — flag-setting AND that discards
    /// its result, setting Z = ((xn & xm) == 0). The GC port lowers
    /// `test_reg_reg` here, and its bit-test to `tst xn, scratch` with a
    /// materialized `1 << bit` mask (avoiding the logical-immediate
    /// encoder), then remaps the following conditional branch.
    #[allow(dead_code)]
    pub(super) fn tst_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.word(0xea00_001f | ((rhs as u32) << 16) | ((lhs as u32) << 5));
    }

    /// `cset xd, cond`
    pub(super) fn cset(&mut self, dst: Reg, cond: Cond) {
        self.word(0x9a9f_07e0 | (cond.inverted_bits() << 12) | dst as u32);
    }

    /// `sub sp, sp, #imm12`
    pub(super) fn sub_sp_imm(&mut self, imm: u32) {
        assert!(imm < 4096);
        self.word(0xd100_03ff | (imm << 10));
    }

    /// Reserve the frame now and fill in its size later. How many slots a body
    /// needs is only known once it has been compiled -- temporaries for a fold,
    /// a map, a collection literal and an inlined lambda are all taken as the
    /// emission goes -- and predicting it from the syntax got the answer wrong
    /// in a way that overwrote the saved frame record. So the instruction is
    /// emitted with a zero immediate and patched from the high-water mark.
    pub(super) fn sub_sp_placeholder(&mut self) -> usize {
        let at = self.code.len();
        self.sub_sp_imm(0);
        at
    }

    pub(super) fn patch_sub_sp(&mut self, at: usize, imm: u32) {
        // From 4096 on it is a multiple of that, and the shifted form fits.
        let instruction: u32 = if imm < 4096 {
            0xd100_03ff | (imm << 10)
        } else {
            assert!(imm.is_multiple_of(4096) && imm / 4096 < 4096);
            0xd140_03ff | ((imm / 4096) << 10)
        };
        self.code[at..at + 4].copy_from_slice(&instruction.to_le_bytes());
    }

    /// `add sp, sp, #imm`
    pub(super) fn add_sp_imm(&mut self, imm: u32) {
        assert!(imm / 4096 < 4096);
        if imm >= 4096 {
            self.word(0x9140_03ff | ((imm / 4096) << 10));
        }
        if imm < 4096 || !imm.is_multiple_of(4096) {
            self.word(0x9100_03ff | ((imm % 4096) << 10));
        }
    }

    /// `add xd, sp, #imm12`
    pub(super) fn add_reg_sp_imm(&mut self, dst: Reg, imm: u32) {
        assert!(imm < 4096);
        self.word(0x9100_0000 | (imm << 10) | (31 << 5) | dst as u32);
    }

    /// `add xd, xn, #imm12`
    pub(super) fn add_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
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
    pub(super) fn mov_fp_sp(&mut self) {
        self.word(0x9100_03fd);
    }

    /// `add sp, xn, #0`
    pub(super) fn mov_sp_reg(&mut self, src: Reg) {
        self.word(0x9100_001f | ((src as u32) << 5));
    }

    /// `str xt, [sp, #-16]!` — 16-byte stride keeps sp aligned, which
    /// Darwin arm64 enforces in hardware on sp-based accesses.
    pub(super) fn push(&mut self, reg: Reg) {
        self.word(0xf81f_0fe0 | reg as u32);
    }

    /// `ldr xt, [sp], #16`
    pub(super) fn pop(&mut self, reg: Reg) {
        self.word(0xf841_07e0 | reg as u32);
    }

    /// `str xt, [x29, #offset]` (unsigned, 8-byte scaled)
    pub(super) fn store_local(&mut self, reg: Reg, offset: u32) {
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
    pub(super) fn load_local(&mut self, reg: Reg, offset: u32) {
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
    pub(super) fn ldur(&mut self, reg: Reg, base: Reg, offset: i32) {
        debug_assert!((-256..=255).contains(&offset));
        let imm9 = (offset as u32) & 0x1ff;
        self.word(0xf840_0000 | (imm9 << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `stur xt, [xn, #simm9]` — unscaled store, signed 9-bit byte offset.
    #[allow(dead_code)]
    pub(super) fn stur(&mut self, reg: Reg, base: Reg, offset: i32) {
        debug_assert!((-256..=255).contains(&offset));
        let imm9 = (offset as u32) & 0x1ff;
        self.word(0xf800_0000 | (imm9 << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `strb wt, [xn, #-1]!`
    pub(super) fn store_byte_pre_decrement(&mut self, reg: Reg, base: Reg) {
        self.word(0x3800_0c00 | (0x1ff << 12) | ((base as u32) << 5) | reg as u32);
    }

    /// `adrp xd, <page>` + `add xd, xd, #<pageoff>` addressing a byte
    /// in rodata; both immediates are zero placeholders patched by the
    /// Mach-O writer once the image layout is final.
    pub(super) fn load_rodata_address(&mut self, reg: Reg, data_offset: usize) {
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
    pub(super) fn reserve_data_cells(&mut self, count: usize) -> DataLabel {
        let label = DataLabel(self.bss_len);
        self.bss_len += count * 8;
        label
    }

    pub(super) fn load_port_address(&mut self, reg: Reg, address: PortDataAddr) {
        match address {
            PortDataAddr::Rodata(offset) => self.load_rodata_address(reg, offset),
            PortDataAddr::Bss(label) => self.load_data_address(reg, label),
            PortDataAddr::Mutator(offset) => self.add_reg_imm(reg, Reg::X28, offset),
        }
    }

    /// `adrp xd, <page>` + `add xd, xd, #<pageoff>` addressing a cell in
    /// `__DATA,__bss`; the immediates are zero placeholders patched by the
    /// file writers once the layout is final.
    pub(super) fn load_data_address(&mut self, reg: Reg, label: DataLabel) {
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
    pub(super) fn svc_0x80(&mut self) {
        self.word(0xd400_1001);
    }

    /// `cmp x0, #0`
    pub(super) fn cmp_x0_zero(&mut self) {
        self.word(0xf100_001f);
    }

    /// `neg x0, x0` (sub x0, xzr, x0)
    pub(super) fn neg_x0(&mut self) {
        self.word(0xcb00_03e0);
    }

    // --- scalar double FP (the value lives in a GP register as raw
    // bits; these move it through d0/d1 for the actual operation) ---

    /// `fmov dd, xn` — reinterpret the GP bits as a double in dN.
    pub(super) fn fmov_d_from_x(&mut self, d: u32, x: Reg) {
        self.word(0x9e67_0000 | ((x as u32) << 5) | d);
    }

    /// `fmov dd, dn`
    pub(super) fn fmov_d(&mut self, dd: u32, dn: u32) {
        if dd != dn {
            self.word(0x1e60_4000 | (dn << 5) | dd);
        }
    }

    /// `fmov xd, dn` — reinterpret the double bits back into a GP reg.
    pub(super) fn fmov_x_from_d(&mut self, x: Reg, d: u32) {
        self.word(0x9e66_0000 | (d << 5) | x as u32);
    }

    pub(super) fn fadd_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_2800 | (dm << 16) | (dn << 5) | dd);
    }

    pub(super) fn fsub_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_3800 | (dm << 16) | (dn << 5) | dd);
    }

    pub(super) fn fmul_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_0800 | (dm << 16) | (dn << 5) | dd);
    }

    pub(super) fn fdiv_d(&mut self, dd: u32, dn: u32, dm: u32) {
        self.word(0x1e60_1800 | (dm << 16) | (dn << 5) | dd);
    }

    /// `fsqrt dd, dn`
    pub(super) fn fsqrt_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e61_c000 | (dn << 5) | dd);
    }

    /// `fneg dd, dn`
    pub(super) fn fneg_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e61_4000 | (dn << 5) | dd);
    }

    /// `fabs dd, dn`
    pub(super) fn fabs_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e60_c000 | (dn << 5) | dd);
    }

    /// `scvtf dd, xn` — signed 64-bit integer to double.
    pub(super) fn scvtf_d_from_x(&mut self, dd: u32, x: Reg) {
        self.word(0x9e62_0000 | ((x as u32) << 5) | dd);
    }

    /// `fcvtzs xd, dn` — double to signed 64-bit integer, truncating.
    pub(super) fn fcvtzs_x_from_d(&mut self, x: Reg, dn: u32) {
        self.word(0x9e78_0000 | (dn << 5) | x as u32);
    }

    /// `frintm dd, dn` — round toward minus infinity (floor).
    pub(super) fn frintm_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e65_4000 | (dn << 5) | dd);
    }

    /// `frintp dd, dn` — round toward plus infinity (ceil).
    pub(super) fn frintp_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e64_c000 | (dn << 5) | dd);
    }

    /// `frinta dd, dn` — round to nearest, ties away from zero (Rust's
    /// `f64::round`).
    pub(super) fn frinta_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e66_4000 | (dn << 5) | dd);
    }

    /// `frintz dd, dn` — round toward zero.
    pub(super) fn frintz_d(&mut self, dd: u32, dn: u32) {
        self.word(0x1e65_c000 | (dn << 5) | dd);
    }

    /// `fcvt sd, dn` — round to a 32-bit float.
    pub(super) fn fcvt_s_from_d(&mut self, sd: u32, dn: u32) {
        self.word(0x1e62_4000 | (dn << 5) | sd);
    }

    /// `fcvt dd, sn`
    pub(super) fn fcvt_d_from_s(&mut self, dd: u32, sn: u32) {
        self.word(0x1e22_c000 | (sn << 5) | dd);
    }

    /// `fcmp dn, dm` — sets NZCV for a conditional-set.
    pub(super) fn fcmp_d(&mut self, dn: u32, dm: u32) {
        self.word(0x1e60_2000 | (dm << 16) | (dn << 5));
    }

    /// `sub xd, xn, #imm12`
    pub(super) fn sub_reg_imm(&mut self, dst: Reg, src: Reg, imm: u32) {
        assert!(imm < 4096);
        self.word(0xd100_0000 | (imm << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `cmp xn, #imm12` (subs xzr, xn, #imm)
    pub(super) fn cmp_imm(&mut self, reg: Reg, imm: u32) {
        assert!(imm < 4096);
        self.word(0xf100_001f | (imm << 10) | ((reg as u32) << 5));
    }

    /// `lsr xd, xn, #shift`
    pub(super) fn lsr_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        debug_assert!(shift < 64);
        self.word(0xd340_0000 | (shift << 16) | (63 << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `asr xd, xn, #shift`
    pub(super) fn asr_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        debug_assert!(shift < 64);
        self.word(0x9340_0000 | (shift << 16) | (63 << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `lsl xd, xn, #shift`
    pub(super) fn lsl_imm(&mut self, dst: Reg, src: Reg, shift: u32) {
        debug_assert!(0 < shift && shift < 64);
        let immr = 64 - shift;
        let imms = 63 - shift;
        self.word(0xd340_0000 | (immr << 16) | (imms << 10) | ((src as u32) << 5) | dst as u32);
    }

    /// `ldr xt, [xn, #imm]` (unsigned, 8-byte scaled)
    pub(super) fn ldr_imm(&mut self, dst: Reg, base: Reg, imm: u32) {
        assert!(imm.is_multiple_of(8));
        if imm / 8 >= 4096 {
            self.add_reg_imm(dst, base, imm & !4095);
            return self.ldr_imm(dst, dst, imm & 4095);
        }
        self.word(0xf940_0000 | ((imm / 8) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `ldr wt, [xn, #imm]` (unsigned, 4-byte scaled, 32-bit --
    /// zero-extends into the full 64-bit register per AAPCS64
    /// W-register write semantics). Used where a field is genuinely
    /// 4 bytes and a 64-bit load would pull in unrelated trailing
    /// bytes (e.g. Darwin's `struct timeval.tv_usec`, a
    /// `__int32_t` immediately followed by 4 bytes of padding).
    pub(super) fn ldr_imm32(&mut self, dst: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(4) && imm / 4 < 4096);
        self.word(0xb940_0000 | ((imm / 4) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn, #imm]` (unsigned, 8-byte scaled)
    pub(super) fn str_imm(&mut self, src: Reg, base: Reg, imm: u32) {
        assert!(imm.is_multiple_of(8) && imm / 8 < 4096);
        self.word(0xf900_0000 | ((imm / 8) << 10) | ((base as u32) << 5) | src as u32);
    }

    pub(super) fn load_item(&mut self, dst: Reg, base: Reg, index: Reg, offset: u32, width: Width) {
        // The word loads need no sign.
        let kind = if width.signed && width.shift < 3 {
            2
        } else {
            1
        };
        self.item(kind, dst, base, index, offset, width.shift);
    }

    pub(super) fn load_double_item(&mut self, d: u32, base: Reg, index: Reg, offset: u32) {
        assert!(offset.is_multiple_of(8) && offset < 4096);
        let (m, n, scratch) = (index as u32, base as u32, Reg::X16 as u32);
        self.word(0x8b00_0c00 | (m << 16) | (n << 5) | scratch); // add, lsl #3
        self.word(0xfd40_0000 | ((offset / 8) << 10) | (scratch << 5) | d);
    }

    pub(super) fn store_item(
        &mut self,
        src: Reg,
        base: Reg,
        index: Reg,
        offset: u32,
        width: Width,
    ) {
        self.item(0, src, base, index, offset, width.shift);
    }

    /// Kind 0 stores, 1 loads and 2 loads with the sign. Changes x16, which
    /// nothing else uses between two system calls.
    fn item(&mut self, kind: u32, reg: Reg, base: Reg, index: Reg, offset: u32, shift: u32) {
        assert!(offset.is_multiple_of(8) && offset < 4096);
        let (m, n, scratch) = (index as u32, base as u32, Reg::X16 as u32);
        self.word(0x8b00_0000 | (m << 16) | (shift << 10) | (n << 5) | scratch);
        let place = ((offset >> shift) << 10) | (scratch << 5) | reg as u32;
        self.word(0x3900_0000 | (shift << 30) | (kind << 22) | place);
    }

    /// `ldrb wt, [xn]` — peek without advancing.
    pub(super) fn ldrb(&mut self, dst: Reg, base: Reg) {
        self.word(0x3940_0000 | ((base as u32) << 5) | dst as u32);
    }

    /// `ldrh wt, [xn, #imm]` (unsigned, 2-byte scaled) -- used to read
    /// Darwin's `stat64.st_mode`, a halfword field.
    pub(super) fn ldrh_imm(&mut self, dst: Reg, base: Reg, imm: u32) {
        debug_assert!(imm.is_multiple_of(2) && imm / 2 < 4096);
        self.word(0x7940_0000 | ((imm / 2) << 10) | ((base as u32) << 5) | dst as u32);
    }

    /// `ldr xt, [xn, xm]` — register-offset load.
    pub(super) fn ldr_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg) {
        self.word(0xf860_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn, xm]` — register-offset store.
    pub(super) fn str_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg) {
        self.word(0xf820_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | src as u32);
    }

    /// `ldrb wt, [xn, xm]` — register-offset byte load, no advance.
    /// Same size-field flip (`11` -> `00`) from `ldr_reg_offset` that
    /// `ldrb_post_increment` applies to `ldr_post_increment`.
    pub(super) fn ldrb_reg_offset(&mut self, dst: Reg, base: Reg, offset: Reg) {
        self.word(0x3860_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | dst as u32);
    }

    /// `strb wt, [xn, xm]` — register-offset byte store, no advance.
    pub(super) fn strb_reg_offset(&mut self, src: Reg, base: Reg, offset: Reg) {
        self.word(0x3820_6800 | ((offset as u32) << 16) | ((base as u32) << 5) | src as u32);
    }

    /// `ldrb wt, [xn], #1`
    pub(super) fn ldrb_post_increment(&mut self, dst: Reg, base: Reg) {
        self.word(0x3840_1400 | ((base as u32) << 5) | dst as u32);
    }

    /// `strb wt, [xn], #1`
    pub(super) fn strb_post_increment(&mut self, src: Reg, base: Reg) {
        self.word(0x3800_1400 | ((base as u32) << 5) | src as u32);
    }

    /// `ldr xt, [xn], #8`
    pub(super) fn ldr_post_increment(&mut self, dst: Reg, base: Reg) {
        self.word(0xf840_8400 | ((base as u32) << 5) | dst as u32);
    }

    /// `str xt, [xn], #8`
    pub(super) fn str_post_increment(&mut self, src: Reg, base: Reg) {
        self.word(0xf800_8400 | ((base as u32) << 5) | src as u32);
    }

    /// `stp x29, x30, [sp, #-16]!` — function prologue link save.
    pub(super) fn push_frame_record(&mut self) {
        self.word(0xa9bf_7bfd);
    }

    /// `ldp x29, x30, [sp], #16` — function epilogue link restore.
    pub(super) fn pop_frame_record(&mut self) {
        self.word(0xa8c1_7bfd);
    }

    /// `ret`
    pub(super) fn ret(&mut self) {
        self.flow.note(self.code.len(), Event::End);
        self.word(0xd65f_03c0);
        // Early enough that the function after this one can be large too.
        if let Some(oldest) = self.branches.get(self.bridged)
            && self.code.len() - oldest.code_offset > SHORT_REACH / 2
        {
            self.bridge_far_branches();
        }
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
    pub(super) fn emit_field_load_fast(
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
        // A word for something else than an address in the heap has bit 0 set
        // and the rest above it (`production/fields.rs`).
        let call = self.new_label();
        self.lsl_imm(Reg::X16, Reg::X0, 63);
        self.branch(call, BranchKind::CompareZero(Reg::X16));
        self.lsr_imm(Reg::X0, Reg::X0, 1);
        self.branch(done, BranchKind::Unconditional);
        self.bind(call);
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
    pub(super) fn emit_field_store_fast(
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
        self.ret();
        let hit_range = start..self.code.len();
        self.bind(restore_miss);
        self.pop(Reg::X16);
        self.bind(miss);
        // It returns to where this routine was called.
        self.branch(slow, BranchKind::Unconditional);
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
        // A scalar in place of an address has bit 62 set (`emit_box_scalar`).
        let reference = self.new_label();
        self.lsr_imm(Reg::X16, Reg::X4, 62);
        self.branch(reference, BranchKind::CompareZero(Reg::X16));
        self.lsl_imm(Reg::X17, Reg::X4, 1);
        self.add_reg_imm(Reg::X17, Reg::X17, 1);
        self.branch(cas, BranchKind::Unconditional);
        self.bind(reference);
        young(self, Reg::X4, miss);
        self.ldr_imm(Reg::X17, Reg::X28, heap_base);
        self.sub_reg(Reg::X17, Reg::X4, Reg::X17);
        self.lsl_imm(Reg::X17, Reg::X17, 16);
        self.ldr_imm(Reg::X16, Reg::X28, field_color);
        self.orr_reg(Reg::X17, Reg::X17, Reg::X16);
        self.bind(cas);
        if !self.linux {
            // Every Mac has this instruction. lldb takes single steps through
            // code of the program, and with one in between, `stlxr` never
            // stores.
            self.mov_imm64(Reg::X16, 0);
            self.word(0xc8e0_fc00 | (16 << 16) | (5 << 5) | 17); // casal x16, x17, [x5]
            self.branch(done, BranchKind::CompareZero(Reg::X16));
            self.branch(miss, BranchKind::Unconditional);
            self.bind(lost);
            self.bind(done);
            self.ret();
            return hit_range;
        }
        self.word(0xc85f_fc00 | (5 << 5) | 16); // ldaxr x16, [x5]
        self.branch(lost, BranchKind::CompareNonZero(Reg::X16));
        self.word(0xc800_fc00 | (16 << 16) | (5 << 5) | 17); // stlxr w16, x17, [x5]
        self.branch(cas, BranchKind::CompareNonZero(Reg::X16));
        self.branch(done, BranchKind::Unconditional);
        self.bind(lost);
        self.word(0xd503_3f5f); // clrex
        self.branch(miss, BranchKind::Unconditional);
        self.bind(done);
        self.ret();
        hit_range
    }
}

/// Handle to a zero-initialized cell in the writable `__DATA,__bss`
/// section; the value is the byte offset from the segment base. The
/// AArch64 analog of the x86-64 backend's data label.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct DataLabel(pub(super) usize);

/// Address of a datum the portable GC codegen references through
/// `mov_data_addr`: a byte in read-only `__TEXT,__const` (constants,
/// diagnostic strings) or a cell in writable `__DATA,__bss` (the
/// collector's mutable globals). The AArch64 `PortableAsm::DataLabel`.
#[derive(Clone, Copy)]
#[allow(dead_code)]
pub(crate) enum PortDataAddr {
    Rodata(usize),
    Bss(DataLabel),
    Mutator(u32),
}

/// Scratch register for immediate materialization and large-displacement
/// forms. It sits outside the `V0..V11` mapping, so the portable
/// collector never holds a live value in it.
pub(super) const PORT_SCRATCH: Reg = Reg::X10;

/// Map a portable register to its AArch64 home. `V4`/`V5` (the x86 rsp/
/// rbp roles) are the stack and frame pointers; the frame-shaped methods
/// handle them inline and never route them through here.
pub(super) fn port_reg(r: portable_asm::Reg) -> Reg {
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

pub(super) fn port_cond(c: portable_asm::Condition) -> Cond {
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
        self.load_port_address(port_reg(dst), label);
    }

    fn load_ptr(&mut self, dst: portable_asm::Reg, base: portable_asm::Reg, disp: i32) {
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
    fn store_ptr(&mut self, base: portable_asm::Reg, disp: i32, src: portable_asm::Reg) {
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
        self.os_call(OsCall::Write);
    }
    fn plat_exit(&mut self, code: u64) {
        Assembler::mov_imm64(self, Reg::X0, code);
        self.os_call(OsCall::Exit);
    }
    fn const_bytes(&mut self, bytes: &[u8]) -> PortDataAddr {
        PortDataAddr::Rodata(self.intern_rodata(bytes))
    }
    fn plat_map_zeroed(&mut self, bytes: u64) {
        Assembler::mov_imm64(self, Reg::X0, 0);
        Assembler::mov_imm64(self, Reg::X1, bytes);
        Assembler::mov_imm64(self, Reg::X2, PROT_READ_WRITE);
        Assembler::mov_imm64(self, Reg::X3, MMAP_ANON_PRIVATE);
        Assembler::mov_imm64(self, Reg::X4, u64::MAX); // fd = -1
        Assembler::mov_imm64(self, Reg::X5, 0);
        self.os_call(OsCall::Map);
        self.emit_abort_if_syscall_failed(b"klassic gc: mmap failed\n");
    }
    fn plat_report_text(&mut self, text: &[u8]) {
        self.emit_write_rodata(STDERR_FD, text);
    }
    fn plat_report_number(&mut self) {
        // The formatter leaves the first digit in x1 and works downwards
        // from the end of a 32-byte stack buffer.
        self.sub_sp_imm(32);
        self.emit_int_digits(false);
        self.add_reg_sp_imm(Reg::X2, 32);
        self.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        Assembler::mov_imm64(self, Reg::X0, STDERR_FD);
        self.os_call(OsCall::Write);
        self.add_sp_imm(32);
    }
    fn plat_read_monotonic_ns(&mut self) {
        self.emit_gc_monotonic_ns();
    }
    fn plat_read_thread_cpu_ns(&mut self) {
        let failed = self.new_label();
        let done = self.new_label();
        self.push_frame_record();
        self.sub_sp_imm(16);
        let clock_thread_cputime_id = if self.linux { 3 } else { 16 };
        Assembler::mov_imm64(self, Reg::X0, clock_thread_cputime_id);
        self.add_reg_sp_imm(Reg::X1, 0);
        self.call_import(macho::ImportSymbol::ClockGettime);
        self.word(0x2a00_03e0); // mov w0, w0: the C result is a 32-bit int
        self.branch(failed, BranchKind::CompareNonZero(Reg::X0));
        self.add_reg_sp_imm(Reg::X1, 0);
        self.ldr_imm(Reg::X0, Reg::X1, 0);
        self.ldr_imm(Reg::X2, Reg::X1, 8);
        Assembler::mov_imm64(self, Reg::X1, 1_000_000_000);
        self.mul_reg(Reg::X0, Reg::X0, Reg::X1);
        self.add_reg(Reg::X0, Reg::X0, Reg::X2);
        self.branch(done, BranchKind::Unconditional);
        self.bind(failed);
        Assembler::mov_imm64(self, Reg::X0, u64::MAX);
        self.bind(done);
        self.add_sp_imm(16);
        self.pop_frame_record();
        self.bt_pending = false;
    }
    fn read_cycle_counter(&mut self) {
        self.word(0xd53b_e040); // mrs x0, cntvct_el0
    }
    fn cycle_counter_rate(&mut self) {
        self.word(0xd53b_e000); // mrs x0, cntfrq_el0
    }
}

macro_rules! forward {
    ($(fn $name:ident($($arg:ident: $ty:ty),*) $(-> $ret:ty)?;)*) => {
        $(fn $name(&mut self $(, $arg: $ty)*) $(-> $ret)? {
            Assembler::$name(self $(, $arg)*)
        })*
    };
}

impl Machine for Assembler {
    type Shared = Self;

    forward! {
        fn new_label() -> Label;
        fn bind(label: Label);
        fn branch(label: Label, kind: BranchKind);
        fn patch_jump(at: usize, label: Label);
        fn extend_branches();
        fn ret();
        fn mov_imm64(reg: Reg, value: u64);
        fn mov_reg(dst: Reg, src: Reg);
        fn add_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn add_reg_imm(dst: Reg, src: Reg, imm: u32);
        fn sub_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn sub_reg_imm(dst: Reg, src: Reg, imm: u32);
        fn mul_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn sdiv_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn udiv_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn msub_reg(dst: Reg, lhs: Reg, rhs: Reg, acc: Reg);
        fn adds_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn subs_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn smulh_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn umulh_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn sxtw_reg(dst: Reg, src: Reg);
        fn neg_x0();
        fn and_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn orr_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn eor_reg(dst: Reg, lhs: Reg, rhs: Reg);
        fn lsl_imm(dst: Reg, src: Reg, shift: u32);
        fn lsr_imm(dst: Reg, src: Reg, shift: u32);
        fn asr_imm(dst: Reg, src: Reg, shift: u32);
        fn cmp_reg(lhs: Reg, rhs: Reg);
        fn cmp_imm(reg: Reg, imm: u32);
        fn cmp_x0_zero();
        fn cmp_reg_sign_of(lhs: Reg, rhs: Reg);
        fn tst_reg(lhs: Reg, rhs: Reg);
        fn cset(dst: Reg, cond: Cond);
        fn fmov_d_from_x(d: u32, x: Reg);
        fn fmov_x_from_d(x: Reg, d: u32);
        fn fmov_d(dd: u32, dn: u32);
        fn fadd_d(dd: u32, dn: u32, dm: u32);
        fn fsub_d(dd: u32, dn: u32, dm: u32);
        fn fmul_d(dd: u32, dn: u32, dm: u32);
        fn fdiv_d(dd: u32, dn: u32, dm: u32);
        fn fsqrt_d(dd: u32, dn: u32);
        fn fneg_d(dd: u32, dn: u32);
        fn fabs_d(dd: u32, dn: u32);
        fn scvtf_d_from_x(dd: u32, x: Reg);
        fn fcvtzs_x_from_d(x: Reg, dn: u32);
        fn frintm_d(dd: u32, dn: u32);
        fn frintp_d(dd: u32, dn: u32);
        fn frinta_d(dd: u32, dn: u32);
        fn frintz_d(dd: u32, dn: u32);
        fn fcvt_s_from_d(sd: u32, dn: u32);
        fn fcvt_d_from_s(dd: u32, sn: u32);
        fn fcmp_d(dn: u32, dm: u32);
        fn ldr_imm(dst: Reg, base: Reg, imm: u32);
        fn str_imm(src: Reg, base: Reg, imm: u32);
        fn load_item(dst: Reg, base: Reg, index: Reg, offset: u32, width: Width);
        fn load_double_item(d: u32, base: Reg, index: Reg, offset: u32);
        fn store_item(src: Reg, base: Reg, index: Reg, offset: u32, width: Width);
        fn ldr_post_increment(dst: Reg, base: Reg);
        fn str_post_increment(src: Reg, base: Reg);
        fn ldrb(dst: Reg, base: Reg);
        fn ldrb_reg_offset(dst: Reg, base: Reg, offset: Reg);
        fn strb_reg_offset(src: Reg, base: Reg, offset: Reg);
        fn ldrb_post_increment(dst: Reg, base: Reg);
        fn strb_post_increment(src: Reg, base: Reg);
        fn store_byte_pre_decrement(src: Reg, base: Reg);
        fn push(reg: Reg);
        fn pop(reg: Reg);
        fn sub_sp_imm(imm: u32);
        fn add_sp_imm(imm: u32);
        fn add_reg_sp_imm(dst: Reg, imm: u32);
        fn sub_sp_placeholder() -> usize;
        fn patch_sub_sp(at: usize, imm: u32);
        fn mov_fp_sp();
        fn mov_sp_reg(src: Reg);
        fn push_frame_record();
        fn pop_frame_record();
        fn load_local(reg: Reg, offset: u32);
        fn store_local(reg: Reg, offset: u32);
        fn load_rodata_address(reg: Reg, data_offset: usize);
        fn os_select(call: OsCall);
        fn os_trap();
        fn os_branch_if_ok(ok: Label);
        fn os_branch_if_error(error: OsError, target: Label);
        fn os_error_number();
        fn os_fork();
        fn os_pipe();
        fn cset_syscall_succeeded();
        fn os_fail_path_too_long();
        fn os_open_arguments(purpose: OpenFor);
        fn os_mkdir_arguments();
        fn os_stat_arguments(path: Reg, buffer: Reg) -> Reg;
        fn os_compare_stat_kind(buffer: Reg, kind: FileKind);
        fn os_wall_clock_millis(message: &[u8]);
        fn os_zone_offset();
    }

    const HAS_COLOR_REGISTERS: bool = true;
    const ATOMIC_TEMPORARIES: &'static [Reg] = &[Reg::X10, Reg::X11, Reg::X12];
    const STAT_BUFFER_BYTES: u32 = os::STAT_BUFFER_BYTES;
    const PATH_BYTES: u32 = os::PATH_BYTES;
    fn prepare_for(&mut self, target: NativeTarget) {
        self.linux = target == NativeTarget::LinuxAarch64;
    }
    fn directory_name_offset(&self) -> u32 {
        os::directory_name_offset(self.linux)
    }
    fn shared(&mut self) -> &mut Self {
        self
    }

    fn branch_if_clear(&mut self, address: PortDataAddr, label: Label) {
        self.load_port_address(Reg::X16, address);
        self.ldr_imm(Reg::X16, Reg::X16, 0);
        Machine::branch(self, label, BranchKind::CompareZero(Reg::X16));
    }
    fn publish_stores(&mut self) {
        self.word(0xd503_3abf); // dmb ishst
    }
    fn jump_placeholder(&mut self) -> usize {
        let at = self.code.len();
        self.flow.note(at, Event::Gap);
        self.word(0xd503_201f); // nop
        at
    }

    fn flow(&mut self) -> &mut FlowLog {
        &mut self.flow
    }
    fn mov_closure_id(&mut self, id: u32) {
        self.movz(Reg::X0, id as u16, 0);
        self.movk(Reg::X0, (id >> 16) as u16, 1);
    }
    fn patch_closure_id(code: &mut [u8], id: u32) -> Option<()> {
        // MOVZ X0, low, followed by MOVK X0, high, LSL #16.
        let pair = code.get_mut(..8)?;
        let opcode = |bytes: &[u8]| u32::from_le_bytes(bytes.try_into().unwrap()) & !(0xffff << 5);
        if opcode(&pair[..4]) != 0xd280_0000 || opcode(&pair[4..]) != 0xf2a0_0000 {
            return None;
        }
        pair[..4].copy_from_slice(&(0xd280_0000 | ((id & 0xffff) << 5)).to_le_bytes());
        pair[4..].copy_from_slice(&(0xf2a0_0000 | ((id >> 16) << 5)).to_le_bytes());
        Some(())
    }
    fn cell_symbol(cell: crate::machine::Address<Self>) -> usize {
        let PortDataAddr::Bss(label) = cell else {
            unreachable!("reserve_cells returns writable storage")
        };
        label.0
    }
    fn runtime_edges(&self, first: usize) -> Vec<(crate::machine::RuntimeRoutine, Label)> {
        let mut used = Vec::new();
        if !self.linux_library.routines.is_empty() {
            for b in &self.branches[first..] {
                if let Some(&(symbol, label)) = self
                    .linux_library
                    .routines
                    .iter()
                    .find(|(_, label)| *label == b.label)
                    && !used.iter().any(|(_, found)| *found == label)
                {
                    used.push((crate::machine::RuntimeRoutine::Linux(symbol), label));
                }
            }
        }
        used
    }
    fn provides_routine(&self, routine: &crate::machine::RuntimeRoutine) -> bool {
        self.linux && matches!(routine, crate::machine::RuntimeRoutine::Linux(_))
    }
    fn resolve_routine(&mut self, routine: &crate::machine::RuntimeRoutine) -> (Label, bool) {
        let crate::machine::RuntimeRoutine::Linux(symbol) = routine else {
            unreachable!()
        };
        let count = self.labels.len();
        let label = self.linux_library_routine(*symbol);
        (label, self.labels.len() != count)
    }
    fn object_position(
        &mut self,
        runtime: Option<crate::machine::Address<Self>>,
        main_cell: Option<crate::machine::Address<Self>>,
    ) -> crate::machine::ObjectPosition<'static> {
        let a = self;
        crate::machine::ObjectPosition {
            imports: &[],
            helpers: [None; crate::machine::OBJECT_HELPERS],
            constants: a.rodata.len(),
            constant_labels: 0,
            roots: 0,
            shared: [None; crate::machine::SharedCell::COUNT],
            local_cells: &[],
            allocated: 0,
            main_cell: main_cell.and_then(|a| match a {
                PortDataAddr::Bss(l) => Some(l.0),
                _ => None,
            }),
            runtime: runtime.and_then(|addr| match addr {
                PortDataAddr::Bss(label) => Some(label.0),
                _ => None,
            }),
            code: a.code.len(),
            symbols: a.labels.len(),
            branches: a.branches.len(),
            data: a.fixups.len(),
            events: a.flow.events.len(),
        }
    }
    fn object_code(
        &mut self,
        start: crate::machine::ObjectPosition<'_>,
    ) -> Option<crate::machine::ObjectCode> {
        let a = self;
        let mut code = crate::machine::ObjectCode::capture(start, &a.code, &a.labels, &a.flow)?;
        code.capture_constants(start, &a.rodata)?;
        for f in a.fixups.get(start.data..)? {
            if f.section == FixupSection::Imports {
                let entry = a.imports.get(f.data_offset / 8)?;
                code.foreign.push((
                    f.adrp_offset.checked_sub(start.code)?,
                    f.add_offset.checked_sub(start.code)?,
                    entry.library.clone(),
                    entry.symbol.clone(),
                ));
                continue;
            }
            if f.section == FixupSection::Data
                && let Some(slot) = start.shared_slot(f.data_offset)
            {
                code.shared.push((
                    f.adrp_offset.checked_sub(start.code)?,
                    f.add_offset.checked_sub(start.code)?,
                    slot,
                ));
                continue;
            }
            if f.section == FixupSection::Data && Some(f.data_offset) == start.main_cell {
                code.main_cell.push((
                    f.adrp_offset.checked_sub(start.code)?,
                    f.add_offset.checked_sub(start.code)?,
                ));
                continue;
            }
            if f.section == FixupSection::Rodata {
                code.literals.push((
                    f.adrp_offset.checked_sub(start.code)?,
                    f.add_offset.checked_sub(start.code)?,
                    f.data_offset
                        .checked_sub(start.constants.next_multiple_of(8))?,
                ));
                continue;
            }
            if f.section != FixupSection::Data || Some(f.data_offset) != start.runtime {
                return None;
            }
            code.runtime.push((
                f.adrp_offset.checked_sub(start.code)?,
                f.add_offset.checked_sub(start.code)?,
            ));
        }
        for b in a.branches.get(start.branches..)? {
            code.relocations.push((
                b.code_offset.checked_sub(start.code)?,
                start.symbol(b.label)?,
                Some(b.kind),
            ));
        }
        Some(code)
    }
    fn append_object(
        &mut self,
        code: &crate::machine::ObjectCode,
        at: crate::machine::ObjectPosition<'_>,
    ) {
        let a = self;
        code.relocate(at, &mut a.labels, &mut a.last_bound, &mut a.flow);
        a.code.extend_from_slice(&code.bytes);
        let base = code.append_constants(&mut a.rodata);
        for &(adrp, add, offset) in &code.literals {
            a.fixups.push(DataFixup {
                adrp_offset: at.code + adrp,
                add_offset: at.code + add,
                data_offset: base + offset,
                section: FixupSection::Rodata,
            });
        }
        for (adrp, add, library, symbol) in &code.foreign {
            let slot = a.import_slot(macho::Import {
                library: library.clone(),
                symbol: symbol.clone(),
            });
            a.fixups.push(DataFixup {
                adrp_offset: at.code + adrp,
                add_offset: at.code + add,
                data_offset: slot * 8,
                section: FixupSection::Imports,
            });
        }
        for &(adrp, add, slot) in &code.shared {
            a.fixups.push(DataFixup {
                adrp_offset: at.code + adrp,
                add_offset: at.code + add,
                data_offset: at.shared_address(slot),
                section: FixupSection::Data,
            });
        }
        for &(adrp, add) in &code.main_cell {
            a.fixups.push(DataFixup {
                adrp_offset: at.code + adrp,
                add_offset: at.code + add,
                data_offset: at.main_cell.expect("main thread cell"),
                section: FixupSection::Data,
            });
        }
        for &(adrp, add) in &code.runtime {
            a.fixups.push(DataFixup {
                adrp_offset: at.code + adrp,
                add_offset: at.code + add,
                data_offset: at.runtime.expect("runtime symbol"),
                section: FixupSection::Data,
            });
        }
        for &(pos, index, kind) in &code.relocations {
            let label = at.resolve(index);
            a.branches.push(BranchFixup {
                code_offset: at.code + pos,
                label,
                kind: kind.expect("ARM branch"),
            });
        }
    }
    fn code_end(&mut self) -> usize {
        self.code.len()
    }
    fn undo_to(&mut self, end: usize) -> bool {
        if self.last_bound > end {
            return false;
        }
        self.code.truncate(end);
        self.flow.undo_to(end);
        while self.branches.last().is_some_and(|it| it.code_offset >= end) {
            self.branches.pop();
        }
        while self.fixups.last().is_some_and(|it| it.adrp_offset >= end) {
            self.fixups.pop();
        }
        true
    }
    fn push_group(&mut self, regs: &[Reg]) {
        for pair in regs.chunks(2) {
            match *pair {
                // stp first, second, [sp, #-16]!
                [first, second] => {
                    self.word(0xa9bf_03e0 | (second as u32) << 10 | first as u32);
                }
                _ => self.push(pair[0]),
            }
        }
    }
    fn pop_group(&mut self, regs: &[Reg]) {
        for pair in regs.chunks(2).rev() {
            match *pair {
                // ldp first, second, [sp], #16
                [first, second] => {
                    self.word(0xa8c1_03e0 | (second as u32) << 10 | first as u32);
                }
                _ => self.pop(pair[0]),
            }
        }
    }

    fn rotate_left(&mut self, reg: Reg, bits: u32) {
        debug_assert!(0 < bits && bits < 64);
        // `extr reg, reg, reg, #(64 - bits)`, a turn to the right
        let reg = reg as u32;
        self.word(0x93c0_0000 | (reg << 16) | ((64 - bits) << 10) | (reg << 5) | reg);
    }
    fn save_link(&mut self) {
        self.push_frame_record(); // the bl clobbers x30
    }
    fn restore_link(&mut self) {
        self.pop_frame_record();
    }

    fn push_flags(&mut self) {
        self.push(Reg::X10);
        self.word(0xd53b_420a); // mrs x10, nzcv
        self.push(Reg::X10);
    }
    fn pop_flags(&mut self) {
        self.pop(Reg::X10);
        self.word(0xd51b_420a); // msr nzcv, x10
        self.pop(Reg::X10);
    }

    fn native_call(&mut self, call: NativeCall) {
        self.call_import(match call {
            NativeCall::TemporaryDirectory => unreachable!("TMPDIR names it"),
            NativeCall::CurrentDirectory => macho::ImportSymbol::Getcwd,
            NativeCall::Sleep => macho::ImportSymbol::Usleep,
        });
    }

    const MAP_PRIVATE_ANONYMOUS: u64 = 0x1002;
    const ACCEPT_FLAGS: u64 = 0; // Linux has some: see `linux_select`

    fn swap(&mut self) {
        let again = Machine::new_label(self);
        Machine::bind(self, again);
        self.word(0xc85f_fc02); // ldaxr x2, [x0]
        self.word(0xc803_fc01); // stlxr w3, x1, [x0]
        Machine::branch(self, again, BranchKind::CompareNonZero(Reg::X3));
        Machine::mov_reg(self, Reg::X0, Reg::X2);
    }

    fn park(&mut self) {
        const COMPARE_AND_WAIT: u64 = 1;
        if self.linux {
            return self.linux_park();
        }
        self.mov_reg(Reg::X3, Reg::X5);
        self.mov_reg(Reg::X2, Reg::X1);
        self.mov_reg(Reg::X1, Reg::X0);
        self.mov_imm64(Reg::X0, COMPARE_AND_WAIT);
        self.os_call(OsCall::UserLockWait);
    }

    fn wake(&mut self) {
        const COMPARE_AND_WAIT: u64 = 1;
        const WAKE_ALL: u64 = 0x100;
        if self.linux {
            return self.linux_wake();
        }
        let one = Machine::new_label(self);
        self.mov_reg(Reg::X9, Reg::X1);
        self.mov_reg(Reg::X1, Reg::X0);
        self.mov_imm64(Reg::X0, COMPARE_AND_WAIT);
        self.mov_imm64(Reg::X2, 0);
        self.cmp_imm(Reg::X9, 1);
        Machine::branch(self, one, BranchKind::Conditional(Cond::Eq));
        self.mov_imm64(Reg::X0, COMPARE_AND_WAIT | WAKE_ALL);
        Machine::bind(self, one);
        self.os_call(OsCall::UserLockWake);
    }

    fn os_catch_stop(&mut self, handler: Label, _back: Label) {
        Assembler::os_catch_stop(self, handler);
    }

    fn library_net_call(&mut self, call: NetCall) {
        assert!(!self.linux, "`std.net` has its own resolver on Linux");
        let (symbol, count) = match call {
            NetCall::Lookup => ("getaddrinfo", 4),
            NetCall::Forget => ("freeaddrinfo", 1),
            other => unreachable!("{other:?} is a system call"),
        };
        self.foreign_call(&ForeignFunction::of_words(
            "/usr/lib/libSystem.B.dylib",
            symbol,
            count,
        ));
        self.sxtw_reg(Reg::X0, Reg::X0);
    }

    fn convention(&self) -> Convention {
        match self.linux {
            true => Convention::Arm,
            false => Convention::Darwin,
        }
    }

    fn foreign_call(&mut self, function: &ForeignFunction) {
        let count = function.arguments.len();
        let plan = Machine::convention(self).plan(function.arguments, function.named);
        if plan.stack > 0 {
            self.sub_sp_imm(plan.stack);
        }
        // x9 = the stack pointer, which `ldr` and `str` cannot index from
        // everywhere; x10 and x11 carry what goes elsewhere.
        self.add_reg_sp_imm(Reg::X9, 0);
        let load = |asm: &mut Self, to: Reg, step: &Move| {
            let from = plan.stack + 16 * (count - 1 - step.argument) as u32;
            asm.ldr_imm(to, Reg::X9, from);
            if let Some(at) = step.within {
                asm.add_reg_imm(to, to, at);
                asm.ldr_imm(to, to, 0);
            }
        };
        for step in &plan.moves {
            load(self, Reg::X10, step);
            match step.place {
                Place::Stack(to) => {
                    self.add_reg_imm(Reg::X11, Reg::X9, to);
                    self.str_imm(Reg::X10, Reg::X11, 0);
                }
                Place::Float(number) => self.fmov_d_from_x(number, Reg::X10),
                Place::General(_) => {}
            }
        }
        for step in &plan.moves {
            if let Place::General(number) = step.place {
                load(self, ARG_REGS[number as usize], step);
            }
        }
        if let Some((StructResult::Memory, buffer)) = &function.returns {
            self.add_reg_imm(Reg::X8, Reg::X29, *buffer);
        }
        if let Some(slot) = function.address {
            self.add_reg_imm(Reg::X16, Reg::X29, slot);
            self.ldr_imm(Reg::X16, Reg::X16, 0);
            self.word(0xd63f_0200); // blr x16
        } else {
            self.call_slot(macho::Import {
                // Darwin's C compiler puts an underscore before every name.
                symbol: match self.linux {
                    true => function.symbol.to_owned(),
                    false => format!("_{}", function.symbol),
                },
                library: function.library.to_owned(),
            });
        }
        if plan.stack > 0 {
            self.add_sp_imm(plan.stack);
        }
        if let Some((StructResult::Registers(registers), buffer)) = &function.returns {
            for &(at, place) in registers {
                let from = match place {
                    Place::Float(number) => {
                        self.fmov_x_from_d(Reg::X10, number);
                        Reg::X10
                    }
                    Place::General(number) => ARG_REGS[number as usize],
                    Place::Stack(_) => unreachable!("a result in registers"),
                };
                self.add_reg_imm(Reg::X11, Reg::X29, buffer + at);
                self.str_imm(from, Reg::X11, 0);
            }
        }
    }

    fn keep_thread_registers(&mut self, cell: Address<Self>) {
        portable_asm::PortableAsm::mov_data_addr(self, portable_asm::Reg::V11, cell); // x9
        for (at, reg) in THREAD_REGISTERS.into_iter().enumerate() {
            self.str_imm(reg, Reg::X9, 8 * at as u32);
        }
    }

    fn reload_thread_registers(&mut self, cell: Address<Self>) {
        portable_asm::PortableAsm::mov_data_addr(self, portable_asm::Reg::V11, cell); // x9
        for (at, reg) in THREAD_REGISTERS.into_iter().enumerate() {
            self.ldr_imm(reg, Reg::X9, 8 * at as u32);
        }
    }

    fn enter_from_library(&mut self, parameters: &[ForeignArg]) {
        self.sub_sp_imm(LIBRARY_FRAME);
        self.library_frame(0);
        let plan = Machine::convention(self).plan(parameters, None);
        for (pushed, step) in plan.moves.iter().enumerate() {
            let reg = match step.place {
                Place::General(number) => ARG_REGS[number as usize],
                Place::Float(number) => {
                    self.fmov_x_from_d(Reg::X10, number);
                    Reg::X10
                }
                Place::Stack(at) => {
                    let above = LIBRARY_FRAME + 16 * pushed as u32 + at;
                    self.add_reg_sp_imm(Reg::X9, 0);
                    self.add_reg_imm(Reg::X9, Reg::X9, above);
                    self.ldr_imm(Reg::X10, Reg::X9, 0);
                    Reg::X10
                }
            };
            self.push(reg);
        }
    }

    fn return_to_library(&mut self, count: usize, float: bool) {
        if count > 0 {
            self.add_sp_imm(16 * count as u32);
        }
        if float {
            self.fmov_d_from_x(0, Reg::X0);
        }
        self.library_frame(0x0040_0000); // `ldp` instead of `stp`
        self.add_sp_imm(LIBRARY_FRAME);
        self.ret();
    }

    /// dyld calls the `LC_MAIN` entry as a plain AAPCS64 call: x0 = argc,
    /// x1 = argv, x2 = envp, x3 = apple. They stay in callee-saved registers.
    fn capture_entry_arguments(&mut self) {
        if self.linux {
            return self.linux_capture_entry_arguments();
        }
        self.mov_reg(Reg::X21, Reg::X0);
        self.mov_reg(Reg::X22, Reg::X1);
        self.mov_reg(Reg::X23, Reg::X2);
    }
    fn argument_count(&mut self, _scratch: Reg) -> Reg {
        Reg::X21
    }
    fn arguments(&mut self, _scratch: Reg) -> Reg {
        Reg::X22
    }
    fn environment(&mut self, _scratch: Reg) -> Reg {
        Reg::X23
    }

    fn rodata_address(&mut self, data_offset: usize) -> PortDataAddr {
        PortDataAddr::Rodata(data_offset)
    }
    fn reserve_cells(&mut self, count: usize) -> PortDataAddr {
        PortDataAddr::Bss(self.reserve_data_cells(count))
    }

    fn rodata(&mut self) -> &mut Vec<u8> {
        &mut self.rodata
    }

    /// Writable cells and any libSystem imports share the signed image's
    /// `__DATA` mapping, with BSS kept separate from file-backed binding
    /// slots.
    fn branch_unless(&mut self, label: Label, cond: Cond) {
        self.branch(label, BranchKind::Conditional(cond.negated()));
    }
    fn cell_offset(&self, cell: PortDataAddr) -> usize {
        match cell {
            PortDataAddr::Bss(label) => label.0,
            _ => unreachable!("not a cell"),
        }
    }
    fn dwarf_register(register: Reg) -> u8 {
        register as u8
    }
    fn dwarf_double_register(register: u32) -> u8 {
        64 + register as u8
    }
    fn into_executable(mut self, mut debug: DebugInfo) -> Result<Vec<u8>, &'static str> {
        self.emit_stack_overflow_abort();
        if self.linux {
            self.linux_emit_library();
            self.finish_checked()?;
            let foreign: Vec<(String, String)> = self
                .imports
                .into_iter()
                .map(|import| (import.library, import.symbol))
                .collect();
            let code_len = self.code.len();
            let mut image = elf::write_arm64_executable(
                self.code,
                self.rodata,
                &self.fixups,
                self.bss_len as u64,
                &foreign,
            );
            elf::add_debug_info(
                &mut image,
                debug,
                NativeArchitecture::Aarch64,
                code_len,
                Some(self.bss_len as u64),
            );
            return Ok(image);
        }
        self.finish_checked()?;
        debug.end_at(self.code.len());
        Ok(macho::write_executable(
            self.code,
            self.rodata,
            &self.fixups,
            "klassic",
            self.bss_len as u64,
            &self.imports,
            &debug,
        ))
    }

    fn prepare_collector(
        &mut self,
        host: CollectorEntries,
        can_spawn: bool,
        options: &GcOptions,
    ) -> Collector<Self> {
        gc_generational::prepare(self, host, can_spawn, options)
    }
    fn start_legacy(&mut self) {
        self.stack_floor = Some(self.reserve_data_cells(1));
        self.emit_initialize_stack_floor();
    }
    fn start_collector(&mut self, collector: &Collector<Self>) {
        gc_generational::start(self, collector);
        self.emit_initialize_stack_floor();
    }
    fn label_offset(&self, label: Label) -> usize {
        self.labels[label.place()].expect("the label is bound")
    }
    fn set_overflow_trace(&mut self, label: Label) {
        self.overflow_trace = Some(label);
    }
    fn set_overflow_receiver(&mut self, receiver: Label) -> Label {
        let report = self.new_label();
        self.overflow_receiver = Some((receiver, report));
        report
    }
    fn stack_overflow_label(&mut self) -> Label {
        match self.stack_overflow {
            Some(label) => label,
            None => {
                let label = self.new_label();
                self.stack_overflow = Some(label);
                label
            }
        }
    }
    fn check_stack(&mut self) {
        let overflow = self.stack_overflow_label();
        if let Some(floor) = self.stack_floor {
            self.load_data_address(Reg::X16, floor);
            self.ldr_imm(Reg::X16, Reg::X16, 0);
        } else {
            self.ldr_imm(Reg::X16, Reg::X28, thread_offsets().floor as u32);
        }
        self.word(0xeb30_63ff); // cmp sp, x16
        let room = self.new_label();
        self.branch(room, BranchKind::Conditional(Cond::Hs));
        self.branch(overflow, BranchKind::Unconditional);
        self.bind(room);
    }
    fn spawn_thread(&mut self, spawn: Label, entry: Label, frame_bytes: u32, cells: &[u32]) {
        self.mov_reg(Reg::X0, Reg::X29);
        Assembler::mov_imm64(self, Reg::X1, u64::from(frame_bytes));
        self.branch(entry, BranchKind::FarAddress(Reg::X2));
        if cells.is_empty() {
            Assembler::mov_imm64(self, Reg::X3, 0);
        } else {
            let rodata = &mut self.rodata;
            rodata.resize(rodata.len().next_multiple_of(8), 0);
            let offsets = rodata.len();
            for &offset in cells {
                rodata.extend_from_slice(&u64::from(offset).to_le_bytes());
            }
            rodata.extend_from_slice(&u64::MAX.to_le_bytes());
            self.load_rodata_address(Reg::X3, offsets);
        }
        self.save_link();
        self.branch(spawn, BranchKind::Link);
        self.restore_link();
    }
    /// `spawn` enters the body with x29 on the copy already.
    fn begin_thread(&mut self, _frame_bytes: u32) {}
    fn mutator_field_address(&mut self, dst: Reg, offset: u32) {
        self.add_reg_imm(dst, Reg::X28, offset);
    }
    fn load_root_cell(&mut self, runtime: PortDataAddr, slow: Label) {
        let closed = self.new_label();
        let done = self.new_label();
        self.word(0xc8df_fc00 | Reg::X16 as u32); // ldar x16, [x0]
        self.load_port_address(Reg::X17, runtime);
        self.ldr_imm(Reg::X17, Reg::X17, 0);
        self.ldr_imm(Reg::X17, Reg::X17, PHASE_OPEN as u32);
        self.branch(closed, BranchKind::CompareZero(Reg::X17));
        self.call_atomic_routine(slow, 1);
        self.branch(done, BranchKind::Unconditional);
        self.bind(closed);
        self.mov_reg(Reg::X0, Reg::X16);
        self.bind(done);
    }
    fn emit_heap_field_load(&mut self, slow: Label, check: Option<Label>) {
        let o = thread_offsets();
        self.emit_field_load_fast(o.load_bad as u32, o.heap_base as u32, slow, check);
    }
    fn emit_heap_field_store(
        &mut self,
        heap_pages: u32,
        slow: Label,
        check: Option<Label>,
        _fresh: bool,
    ) {
        let o = thread_offsets();
        self.emit_field_store_fast(
            o.store_bad as u32,
            o.heap_base as u32,
            o.field_color as u32,
            o.page_metadata as u32,
            heap_pages,
            slow,
            check,
        );
    }
    fn emit_collector(&mut self, collector: &Collector<Self>, options: &GcOptions) {
        gc_generational::emit(self, collector, options);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn follow(code: &[u8], at: usize, link: bool) -> usize {
        let word = u32::from_le_bytes(code[at..at + 4].try_into().unwrap());
        assert_eq!(word >> 26, if link { 0b100101 } else { 0b000101 });
        let delta = ((word << 6) as i32) >> 4;
        at.checked_add_signed(delta as isize).unwrap()
    }

    #[test]
    fn branch_displacements_use_the_signed_word_boundaries() {
        assert!(in_branch_reach(0, BRANCH_REACH - 4));
        assert!(!in_branch_reach(0, BRANCH_REACH));
        assert!(in_branch_reach(BRANCH_REACH, 0));
        assert!(!in_branch_reach(BRANCH_REACH + 4, 0));
        assert_eq!(branch_word(0x9400_0000, 0, BRANCH_REACH - 4), 0x95ff_ffff);
        assert_eq!(branch_word(0x1400_0000, BRANCH_REACH, 0), 0x1600_0000);
        assert!(link_branch(&mut [], &mut [], 0, BRANCH_REACH, 0x9400_0000).is_err());
    }

    #[test]
    fn long_calls_and_jumps_reach_both_ends_of_a_large_program() {
        // The first BL in #1049 used to wrap below the executable. Exercise
        // the actual 128 MiB limit with padding instead of a huge source file.
        let mut asm = Assembler {
            code: Vec::with_capacity(BRANCH_REACH + ISLAND_BYTES * 4),
            ..Default::default()
        };
        let main = asm.new_label();
        let startup = asm.new_label();
        asm.bind(main);
        asm.branch(startup, BranchKind::Link);
        asm.branch(startup, BranchKind::Unconditional);
        asm.branch(startup, BranchKind::CompareZero(Reg::X0));
        asm.code.resize(SHORT_REACH - 4096, 0);
        asm.extend_branches();
        let short_bridge = asm.labels[asm.branches[2].label.place()].unwrap();

        // A fallthrough path must skip the whole jump pool.
        asm.branch(main, BranchKind::Link);
        asm.code.resize(BRANCH_REACH / 2, 0);
        let skip = asm.code.len();
        asm.extend_branches();
        let after = asm.code.len();
        assert!(after >= skip + ISLAND_BYTES);
        asm.branch(main, BranchKind::Link);
        asm.code.resize(BRANCH_REACH + ISLAND_BYTES, 0);
        asm.bind(startup);
        let last = asm.code.len();
        asm.branch(main, BranchKind::Link);
        asm.branch(main, BranchKind::Unconditional);
        asm.ret();
        asm.finish_checked().unwrap();

        assert_eq!(follow(&asm.code, skip, false), after);
        let forward = follow(&asm.code, 0, true);
        assert_eq!(follow(&asm.code, 4, false), forward);
        assert_eq!(follow(&asm.code, forward, false), last);
        assert_eq!(follow(&asm.code, short_bridge, false), last);
        let backward = follow(&asm.code, last, true);
        assert_eq!(follow(&asm.code, last + 4, false), backward);
        assert_eq!(follow(&asm.code, backward, false), 0);
        assert_ne!(forward, backward);
    }

    #[test]
    fn conditional_branches_reach_targets_that_are_far_away() {
        let mut asm = Assembler::default();
        let (before, behind) = (asm.new_label(), asm.new_label());
        asm.bind(before);
        let mut branches = Vec::new();
        for _ in 0..5 {
            for label in [before, behind] {
                branches.push((asm.code.len(), label));
                asm.branch(label, BranchKind::Conditional(Cond::Eq));
                branches.push((asm.code.len(), label));
                asm.branch(label, BranchKind::CompareZero(Reg::X3));
            }
            for _ in 0..100_000 {
                asm.mov_reg(Reg::X0, Reg::X1);
            }
            asm.ret();
        }
        asm.bind(behind);
        let end = asm.code.len();
        asm.ret();
        asm.finish();
        for (at, label) in branches {
            let expected = if label == before { 0 } else { end };
            // The first instruction is a branch to itself.
            if at != expected {
                let word = u32::from_le_bytes(asm.code[at..at + 4].try_into().unwrap());
                let step = ((word << 8) as i32) >> 13;
                let next = at.checked_add_signed(step as isize * 4).unwrap();
                let reached = if next == expected {
                    next
                } else {
                    let bridge = u32::from_le_bytes(asm.code[next..next + 4].try_into().unwrap());
                    assert_eq!(bridge >> 26, 0b000101, "a bridge at {next}");
                    next.checked_add_signed((((bridge << 6) as i32) >> 6) as isize * 4)
                        .unwrap()
                };
                assert_eq!(reached, expected, "the branch at {at}");
            }
        }
    }
}
