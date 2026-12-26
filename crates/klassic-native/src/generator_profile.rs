//! `klassic profile`: where a program is, noted while it runs.
//!
//! A thread of its own sets a flag every millisecond. The program looks at it
//! at the end of each statement, where a function begins and where it ends.
//! If it is set, a routine goes from frame to frame, as after a run-time
//! error, and writes the return addresses to a file. No signal is needed,
//! which would cut short what the program waits for.
//!
//! - The time since the last note belongs to where the program is found.
//!   It passes also while the program waits. Of several threads, whichever
//!   is found first gets it.
//! - Allocations are counted in the allocator. When `BYTES` are full, the note
//!   is due at once, and they belong to the statement that is found.
//! - A note is written when it is made. So nothing is left to do at the end
//!   of the program, however it ends.
//!
//! A note is a row of words: the number of addresses, the nanoseconds, the
//! bytes, and the addresses from the innermost, relative to the routine.

use super::generator_trace::CallKind;
use super::{Emitter, ValueType};
use crate::gc_codegen::production::Clock;
use crate::machine::{BranchKind, Cond, Label, Machine, OpenFor, OsCall, Reg, Width};
use crate::portable_asm::{Condition, PortableAsm, Reg as P};
use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

/// The environment variable that names the file for the notes.
pub const PROFILE_VARIABLE: &str = "KLASSIC_PROFILE";

/// The bytes after which an allocation is noted.
const BYTES: u64 = 256 * 1024;
/// The most calls in one note.
pub const PROFILED_CALLS: usize = 512;
/// The turns of the processor's clock between two notes where a thread cannot
/// sleep for only a millisecond (Windows) and waits for them.
const TURNS: u64 = 1 << 21;

// The cells.
/// All ones when a note is due, or else 0.
const DUE: u32 = 0;
const ALLOCATED: u32 = 8;
const FILE: u32 = 16;
/// When the last note was made, in nanoseconds.
const LAST: u32 = 24;
/// Always 0.
const NOTHING: u32 = 32;
/// Not 0 while a thread makes a note. Another one then goes on without.
const BUSY: u32 = 40;
const NOTE: u32 = 48;
const HEAD: u32 = 24;
const CELLS: usize = (NOTE + HEAD) as usize / 8 + PROFILED_CALLS;

// The slots of the routine.
const RECORD: u32 = 0;
const FRAME: u32 = 8;
const COUNT: u32 = 16;
const SLOT_BYTES: u32 = 32;

const KEPT: [Reg; 13] = [
    Reg::X0,
    Reg::X1,
    Reg::X2,
    Reg::X3,
    Reg::X4,
    Reg::X5,
    Reg::X6,
    Reg::X7,
    Reg::X8,
    Reg::X9,
    Reg::X10,
    Reg::X11,
    Reg::X12,
];
const DOUBLES: std::ops::Range<u32> = 0..16;

/// A place that notes can name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ProfiledPlace {
    /// The address, as in the notes.
    pub address: u32,
    /// The function, `main` for what is outside of all.
    pub function: String,
    /// The file and the line. A module of the user's program has its name for
    /// a file.
    pub place: Option<(String, usize)>,
    /// The function has only begun: the time before was its caller's.
    pub begins: bool,
}

/// What the generator knows of a program that is measured.
pub(super) struct Profile<M: Machine> {
    cells: crate::machine::Address<M>,
    routine: Label,
    pub(super) places: Vec<ProfiledPlace>,
}

impl<M: Machine> Emitter<M> {
    pub(super) fn prepare_profile(&mut self) {
        self.profile = Some(Profile {
            cells: self.asm.reserve_cells(CELLS),
            routine: self.asm.new_label(),
            places: Vec::new(),
        });
    }

    /// Look whether a note is due. Keeps every register.
    pub(super) fn emit_look(&mut self, kind: CallKind) {
        let Some(profile) = &self.profile else {
            return;
        };
        let (cells, routine) = (profile.cells, profile.routine);
        let early = self.asm.new_label();
        self.asm.branch_if_clear(cells, early);
        self.asm.save_link();
        self.asm.branch(routine, BranchKind::Link);
        self.note_site(kind);
        self.asm.restore_link();
        self.asm.bind(early);
    }

    /// The same at the end of what is written at `span`.
    pub(super) fn emit_look_after(&mut self, span: Span) {
        if self.profile.is_some() {
            let site = self.error_site_at(span);
            let outer = std::mem::replace(&mut self.error_site, site);
            self.emit_look(CallKind::Look);
            self.error_site = outer;
        }
    }

    /// `__profileTo(path)`: from now on, write notes to a new file there.
    pub(super) fn emit_profile_to(&mut self, path: &Expr) -> Result<ValueType, Diagnostic> {
        self.emit_path_cstring(path)?;
        self.asm.os_open_arguments(OpenFor::Writing);
        self.emit_path_call(OsCall::Open, &[Reg::X0]);
        self.emit_abort_if_os_failed("failed to open file");
        let Some(profile) = &self.profile else {
            return Ok(ValueType::Unit);
        };
        let cells = profile.cells;
        self.load_cell_address(Reg::X1, cells);
        self.asm.str_imm(Reg::X0, Reg::X1, FILE);
        let clock = self.clock();
        self.asm.save_link();
        self.asm.branch(clock.spawn, BranchKind::Link);
        self.asm.restore_link();
        self.asm.save_link();
        self.asm.shared().plat_read_monotonic_ns();
        self.asm.restore_link();
        self.load_cell_address(Reg::X1, cells);
        self.asm.str_imm(Reg::X0, Reg::X1, LAST);
        self.asm.mov_imm64(Reg::X0, 0);
        Ok(ValueType::Unit)
    }

    /// Before an allocation of x5 bytes behind the header: count it. Changes
    /// x1 to x3.
    pub(super) fn emit_count_allocation(asm: &mut M, profile: &Profile<M>) {
        let few = asm.new_label();
        let address = P::V1;
        asm.shared().mov_data_addr(address, profile.cells);
        asm.ldr_imm(Reg::X2, Reg::X1, ALLOCATED);
        asm.add_reg(Reg::X2, Reg::X2, Reg::X5);
        asm.add_reg_imm(Reg::X2, Reg::X2, 16);
        asm.str_imm(Reg::X2, Reg::X1, ALLOCATED);
        asm.mov_imm64(Reg::X3, BYTES);
        asm.cmp_reg(Reg::X2, Reg::X3);
        asm.branch(few, BranchKind::Conditional(Cond::Cc));
        asm.mov_imm64(Reg::X2, u64::MAX);
        asm.str_imm(Reg::X2, Reg::X1, DUE);
        asm.bind(few);
    }

    /// The routine that makes a note. Everything that can be noted has been
    /// emitted.
    pub(super) fn emit_profile_routine(&mut self) {
        let Some(profile) = &self.profile else {
            return;
        };
        let (cells, routine) = (profile.cells, profile.routine);
        let [next, search, lower, found, write, begun, free, done] =
            std::array::from_fn(|_| self.asm.new_label());
        self.debug_routine("profile");
        self.asm.bind(routine);
        self.asm.push_frame_record();
        self.asm.mov_fp_sp();
        self.asm.push_group(&KEPT);
        for double in DOUBLES {
            self.asm.fmov_x_from_d(Reg::X0, double);
            self.asm.push(Reg::X0);
        }
        self.asm.mov_reg(Reg::X1, Reg::X29);
        self.asm.sub_sp_imm(SLOT_BYTES);
        self.asm.mov_fp_sp();
        self.asm.store_local(Reg::X1, RECORD);

        self.load_cell_address(Reg::X0, cells);
        self.asm.add_reg_imm(Reg::X0, Reg::X0, BUSY);
        self.asm.mov_imm64(Reg::X1, 1);
        self.asm.swap();
        self.asm.branch(done, BranchKind::CompareNonZero(Reg::X0));
        self.load_cell_address(Reg::X1, cells);
        self.asm.ldr_imm(Reg::X0, Reg::X1, FILE);
        self.asm.branch(begun, BranchKind::CompareNonZero(Reg::X0));
        // The program has not come to `__profileTo`.
        self.asm.branch(free, BranchKind::Unconditional);
        self.asm.bind(begun);

        self.asm.shared().plat_read_monotonic_ns();
        self.load_cell_address(Reg::X1, cells);
        self.asm.ldr_imm(Reg::X2, Reg::X1, LAST);
        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X2);
        self.asm.str_imm(Reg::X0, Reg::X1, NOTE + 8);
        // Fewer bytes than count wait for the statement that fills them up.
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X1, ALLOCATED);
        self.asm.mov_imm64(Reg::X3, BYTES);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        let few = self.asm.new_label();
        self.asm.branch(few, BranchKind::Conditional(Cond::Cc));
        self.asm.str_imm(Reg::X0, Reg::X1, ALLOCATED);
        self.asm.mov_reg(Reg::X0, Reg::X2);
        self.asm.bind(few);
        self.asm.str_imm(Reg::X0, Reg::X1, NOTE + 16);

        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.store_local(Reg::X0, COUNT);
        self.asm.load_local(Reg::X0, RECORD);
        // x0 = a frame record.
        self.asm.bind(next);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
        self.asm.store_local(Reg::X1, FRAME);
        self.asm.ldr_imm(Reg::X3, Reg::X0, 8);
        self.asm.branch(routine, BranchKind::FarAddress(Reg::X2));
        self.asm.sub_reg(Reg::X3, Reg::X3, Reg::X2);
        self.asm.mov_imm64(Reg::X6, u64::from(u32::MAX));
        self.asm.and_reg(Reg::X3, Reg::X3, Reg::X6);
        self.load_cell_address(Reg::X1, cells);
        self.asm.add_reg_imm(Reg::X1, Reg::X1, NOTE + HEAD);
        self.asm.load_local(Reg::X0, COUNT);
        self.asm
            .store_item(Reg::X3, Reg::X1, Reg::X0, 0, Width::WORD);
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 1);
        self.asm.store_local(Reg::X0, COUNT);
        self.asm.cmp_imm(Reg::X0, PROFILED_CALLS as u32);
        self.asm.branch(write, BranchKind::Conditional(Cond::Eq));

        // The first entry in x1 up to x2 whose address is not below x3.
        let table = self.profile_table(routine);
        let entries = self.asm.intern_rodata(&table);
        self.asm.load_rodata_address(Reg::X5, entries);
        self.asm.mov_imm64(Reg::X1, 0);
        self.asm.mov_imm64(Reg::X2, table.len() as u64 / 8);
        self.asm.bind(search);
        self.asm.cmp_reg(Reg::X1, Reg::X2);
        self.asm.branch(write, BranchKind::Conditional(Cond::Eq));
        self.asm.add_reg(Reg::X7, Reg::X1, Reg::X2);
        self.asm.lsr_imm(Reg::X7, Reg::X7, 1);
        self.asm
            .load_item(Reg::X8, Reg::X5, Reg::X7, 0, Width::WORD);
        self.asm.and_reg(Reg::X9, Reg::X8, Reg::X6);
        self.asm.cmp_reg(Reg::X9, Reg::X3);
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));
        self.asm.branch(lower, BranchKind::Conditional(Cond::Cc));
        self.asm.mov_reg(Reg::X2, Reg::X7);
        self.asm.branch(search, BranchKind::Unconditional);
        self.asm.bind(lower);
        self.asm.add_reg_imm(Reg::X1, Reg::X7, 1);
        self.asm.branch(search, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.lsr_imm(Reg::X8, Reg::X8, 32);
        self.asm.cmp_reg(Reg::X8, Reg::X6); // OUTERMOST
        self.asm.branch(write, BranchKind::Conditional(Cond::Eq));
        self.asm.load_local(Reg::X0, FRAME);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X8);
        self.asm.branch(next, BranchKind::Unconditional);

        // Registers may hold references here, so the thread stays one that
        // the collector waits for, which it does not around other calls.
        self.asm.bind(write);
        self.load_cell_address(Reg::X1, cells);
        self.asm.ldr_imm(Reg::X0, Reg::X1, FILE);
        self.asm.load_local(Reg::X2, COUNT);
        self.asm.str_imm(Reg::X2, Reg::X1, NOTE);
        self.asm.lsl_imm(Reg::X2, Reg::X2, 3);
        self.asm.add_reg_imm(Reg::X2, Reg::X2, HEAD);
        self.asm.add_reg_imm(Reg::X1, Reg::X1, NOTE);
        self.asm.os_call(OsCall::Write);

        // Making the note took time that is nobody's.
        self.asm.shared().plat_read_monotonic_ns();
        self.load_cell_address(Reg::X1, cells);
        self.asm.str_imm(Reg::X0, Reg::X1, LAST);
        self.asm.bind(free);
        self.load_cell_address(Reg::X0, cells);
        self.asm.mov_imm64(Reg::X1, 0);
        self.asm.str_imm(Reg::X1, Reg::X0, DUE);
        self.asm.add_reg_imm(Reg::X0, Reg::X0, BUSY);
        self.asm.mov_imm64(Reg::X1, 0);
        self.asm.swap();

        self.asm.bind(done);
        self.asm.add_sp_imm(SLOT_BYTES);
        for double in DOUBLES.rev() {
            self.asm.pop(Reg::X0);
            self.asm.fmov_d_from_x(double, Reg::X0);
        }
        self.asm.pop_group(&KEPT);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    fn clock(&self) -> Clock<Label> {
        let hooks = self.gen_labels().worker_hooks();
        let clock = hooks.and_then(|hooks| hooks.clock);
        clock.expect("the thread was asked for")
    }

    /// The thread that says when a note is due.
    pub(super) fn emit_profile_clock(&mut self) {
        let Some(profile) = &self.profile else {
            return;
        };
        let cells = profile.cells;
        let clock = self.clock();
        let hooks = self.gen_labels().worker_hooks().expect("it has a clock");
        let (park, relax) = (hooks.park, hooks.relax);
        let wait = self.asm.new_label();
        self.debug_routine("profile");
        self.asm.bind(clock.entry);
        let asm = self.asm.shared();
        if clock.sleeps {
            asm.mov_data_addr(P::V7, cells);
            asm.add_reg_imm32(P::V7, NOTHING as i32);
            asm.mov_imm64(P::V6, 0);
            asm.call_label(park);
        } else {
            asm.read_cycle_counter();
            asm.mov_imm64(P::V3, TURNS);
            asm.add_reg_reg(P::V3, P::V0);
            asm.bind_text_label(wait);
            asm.call_label(relax);
            asm.read_cycle_counter();
            asm.cmp_reg_reg(P::V0, P::V3);
            asm.jcc_label(Condition::Below, wait);
        }
        asm.mov_data_addr(P::V1, cells);
        asm.mov_imm64(P::V0, u64::MAX);
        asm.store_ptr_disp32(P::V1, DUE as i32, P::V0);
        asm.jmp_label(clock.entry);
    }
}
