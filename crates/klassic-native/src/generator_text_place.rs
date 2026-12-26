//! Finding characters in long strings.
//!
//! Strings are UTF-8 and their operations count characters, so `text[i]` has to
//! count from somewhere. For strings of `LONG` bytes and more, routines count
//! eight bytes at a time, and the program remembers the character it found last
//! in one string: a loop over `text[i]`, or over `substring` with rising
//! places, goes on from there instead of from the start. `length` is
//! remembered with it.
//!
//! The string is kept in a RootCell that lasts as long as the program, so the
//! collector may move it; the same string is the same address, read through the
//! cell. With `--gc=legacy`, which has no such cells, and in programs with
//! threads, which would have to share it, nothing is remembered.

use super::Emitter;
use crate::machine::{Address, BranchKind, Cond, Label, Machine, Reg};
use crate::portable_asm::{self, PortableAsm};

/// From how many bytes on a string is worth a call.
const LONG: u32 = 64;

/// The cells of a program that remembers a place: the RootCell of the string,
/// then the place.
const CELLS: usize = 4;
/// How many characters are in front of the place, and how many bytes.
const CHARACTERS: u32 = 8;
const BYTES: u32 = 16;
/// The length of the string in characters, or -1.
const LENGTH: u32 = 24;

const HIGH_BITS: u64 = 0x8080_8080_8080_8080;
const LOW_BITS: u64 = 0x0101_0101_0101_0101;

pub(super) struct TextPlace<M: Machine> {
    cells: Option<Address<M>>,
    skip: Option<Label>,
    count: Option<Label>,
    find: Option<Label>,
    length: Option<Label>,
}

impl<M: Machine> Default for TextPlace<M> {
    fn default() -> Self {
        Self {
            cells: None,
            skip: None,
            count: None,
            find: None,
            length: None,
        }
    }
}

impl<M: Machine> Emitter<M> {
    fn remembers_places(&self) -> bool {
        self.gc_gen.is_some() && self.thread_routines().is_none()
    }

    /// Whether some call in the program turned out to use one.
    pub(super) fn remembers_a_place(&self) -> bool {
        self.text_place.cells.is_some()
    }

    fn call_text_routine(&mut self, of: fn(&mut TextPlace<M>) -> &mut Option<Label>) {
        let label = match *of(&mut self.text_place) {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                *of(&mut self.text_place) = Some(label);
                label
            }
        };
        self.asm.branch(label, BranchKind::Link);
    }

    /// Advance over up to x5 characters: x3 = the address of the first
    /// (advanced), x4 = the bytes from there on (lowered), x5 = how many the
    /// string lacks. Clobbers x6.
    pub(super) fn emit_skip_chars(&mut self) {
        let few = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.cmp_imm(Reg::X5, LONG);
        self.asm.branch(few, BranchKind::Conditional(Cond::Cc));
        self.asm.save_link();
        self.call_text_routine(|place| &mut place.skip);
        self.asm.restore_link();
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(few);
        self.emit_skip_few_chars();
        self.asm.bind(done);
    }

    /// `emit_skip_chars` from the start of the string in x0, for x5 = x1.
    pub(super) fn emit_find_char(&mut self) {
        let done = self.asm.new_label();
        if self.remembers_places() {
            let short = self.asm.new_label();
            self.asm.cmp_imm(Reg::X4, LONG);
            self.asm.branch(short, BranchKind::Conditional(Cond::Cc));
            self.asm.save_link();
            self.call_text_routine(|place| &mut place.find);
            self.asm.restore_link();
            self.asm.branch(done, BranchKind::Unconditional);
            self.asm.bind(short);
        }
        self.emit_skip_chars();
        self.asm.bind(done);
    }

    fn emit_skip_few_chars(&mut self) {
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

    /// x0 = the characters of the string in x0. Clobbers x2-x5.
    pub(super) fn emit_str_char_count(&mut self) {
        let done = self.asm.new_label();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        if self.remembers_places() {
            let short = self.asm.new_label();
            self.asm.cmp_imm(Reg::X2, LONG);
            self.asm.branch(short, BranchKind::Conditional(Cond::Cc));
            self.asm.save_link();
            self.call_text_routine(|place| &mut place.length);
            self.asm.restore_link();
            self.asm.branch(done, BranchKind::Unconditional);
            self.asm.bind(short);
        }
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.emit_count_chars();
        self.asm.bind(done);
    }

    /// x0 = how many characters start in the x2 bytes at x3: every byte whose
    /// top two bits are not `10` starts one. x2-x5 are clobbered.
    pub(super) fn emit_count_chars(&mut self) {
        let few = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.cmp_imm(Reg::X2, LONG);
        self.asm.branch(few, BranchKind::Conditional(Cond::Cc));
        self.asm.save_link();
        self.call_text_routine(|place| &mut place.count);
        self.asm.restore_link();
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(few);
        self.asm.mov_imm64(Reg::X4, 0);
        self.emit_count_few_chars();
        self.asm.bind(done);
    }

    /// The same with the count beginning at x4.
    fn emit_count_few_chars(&mut self) {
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

    pub(super) fn emit_text_routines(&mut self) {
        // The later ones call the earlier ones.
        if let Some(label) = self.text_place.length {
            self.emit_length_routine(label);
        }
        if let Some(label) = self.text_place.find {
            self.emit_find_routine(label);
        }
        if let Some(label) = self.text_place.count {
            self.emit_count_routine(label);
        }
        if let Some(label) = self.text_place.skip {
            self.emit_skip_routine(label);
        }
    }

    /// Go to `other` unless the 32 bytes at x3 are all ASCII. x7 holds
    /// `HIGH_BITS`; clobbers x6 and x8.
    fn emit_unless_ascii(&mut self, other: Label) {
        self.asm.ldr_imm(Reg::X6, Reg::X3, 0);
        for offset in [8, 16, 24] {
            self.asm.ldr_imm(Reg::X8, Reg::X3, offset);
            self.asm.orr_reg(Reg::X6, Reg::X6, Reg::X8);
        }
        self.asm.tst_reg(Reg::X6, Reg::X7);
        self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
    }

    /// x6 = how many of the 8 bytes at x3 start no character. x7 holds
    /// `HIGH_BITS`, x10 `LOW_BITS`; clobbers x8.
    fn emit_continuations(&mut self) {
        self.asm.ldr_imm(Reg::X6, Reg::X3, 0);
        self.asm.lsl_imm(Reg::X8, Reg::X6, 1);
        self.asm.eor_reg(Reg::X8, Reg::X8, Reg::X7);
        self.asm.and_reg(Reg::X6, Reg::X6, Reg::X8);
        self.asm.and_reg(Reg::X6, Reg::X6, Reg::X7);
        self.asm.lsr_imm(Reg::X6, Reg::X6, 7);
        self.asm.mul_reg(Reg::X6, Reg::X6, Reg::X10);
        self.asm.lsr_imm(Reg::X6, Reg::X6, 56);
    }

    /// `emit_skip_chars`, called.
    fn emit_skip_routine(&mut self, label: Label) {
        let blocks = self.asm.new_label();
        let words = self.asm.new_label();
        let settled = self.asm.new_label();
        let settle = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(label);
        for reg in [Reg::X7, Reg::X8, Reg::X10] {
            self.asm.push(reg);
        }
        self.asm.branch(done, BranchKind::CompareZero(Reg::X5));
        self.asm.branch(done, BranchKind::CompareZero(Reg::X4));
        self.asm.mov_imm64(Reg::X7, HIGH_BITS);
        self.asm.mov_imm64(Reg::X10, LOW_BITS);
        // The first byte counts as a start, whatever it is.
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm.sub_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.bind(blocks);
        for reg in [Reg::X4, Reg::X5] {
            self.asm.cmp_imm(reg, 32);
            self.asm.branch(words, BranchKind::Conditional(Cond::Cc));
        }
        self.emit_unless_ascii(words);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 32);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 32);
        self.asm.sub_reg_imm(Reg::X5, Reg::X5, 32);
        self.asm.branch(blocks, BranchKind::Unconditional);
        self.asm.bind(words);
        for reg in [Reg::X4, Reg::X5] {
            self.asm.cmp_imm(reg, 8);
            self.asm.branch(settle, BranchKind::Conditional(Cond::Cc));
        }
        self.emit_continuations();
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 8);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 8);
        self.asm.sub_reg_imm(Reg::X5, Reg::X5, 8);
        self.asm.add_reg(Reg::X5, Reg::X5, Reg::X6);
        self.asm.branch(words, BranchKind::CompareNonZero(Reg::X6));
        self.asm.branch(blocks, BranchKind::Unconditional);
        // Go to the end of the character that x3 may be in.
        self.asm.bind(settle);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X4));
        self.asm.ldrb(Reg::X6, Reg::X3);
        self.asm.lsr_imm(Reg::X6, Reg::X6, 6);
        self.asm.cmp_imm(Reg::X6, 2);
        self.asm.branch(settled, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.sub_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm.branch(settle, BranchKind::Unconditional);
        self.asm.bind(settled);
        self.emit_skip_few_chars();
        self.asm.bind(done);
        for reg in [Reg::X10, Reg::X8, Reg::X7] {
            self.asm.pop(reg);
        }
        self.asm.ret();
    }

    /// `emit_count_chars`, called.
    fn emit_count_routine(&mut self, label: Label) {
        let blocks = self.asm.new_label();
        let words = self.asm.new_label();
        let rest = self.asm.new_label();
        self.asm.bind(label);
        for reg in [Reg::X6, Reg::X7, Reg::X8, Reg::X10] {
            self.asm.push(reg);
        }
        self.asm.mov_imm64(Reg::X7, HIGH_BITS);
        self.asm.mov_imm64(Reg::X10, LOW_BITS);
        self.asm.mov_imm64(Reg::X4, 0);
        self.asm.bind(blocks);
        self.asm.cmp_imm(Reg::X2, 32);
        self.asm.branch(words, BranchKind::Conditional(Cond::Cc));
        self.emit_unless_ascii(words);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 32);
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 32);
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 32);
        self.asm.branch(blocks, BranchKind::Unconditional);
        self.asm.bind(words);
        self.asm.cmp_imm(Reg::X2, 8);
        self.asm.branch(rest, BranchKind::Conditional(Cond::Cc));
        self.emit_continuations();
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 8);
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 8);
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 8);
        self.asm.sub_reg(Reg::X4, Reg::X4, Reg::X6);
        self.asm.branch(words, BranchKind::CompareNonZero(Reg::X6));
        self.asm.branch(blocks, BranchKind::Unconditional);
        self.asm.bind(rest);
        self.emit_count_few_chars();
        for reg in [Reg::X10, Reg::X8, Reg::X7, Reg::X6] {
            self.asm.pop(reg);
        }
        self.asm.ret();
    }

    fn text_cells(&mut self) -> Address<M> {
        match self.text_place.cells {
            Some(cells) => cells,
            None => *self.text_place.cells.insert(self.asm.reserve_cells(CELLS)),
        }
    }

    /// x7 = the string in x0, x10 = the cells; go to `other` if that is not the
    /// string remembered.
    fn emit_unless_remembered(&mut self, other: Label) {
        let cells = self.text_cells();
        self.asm.mov_reg(Reg::X7, Reg::X0);
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V0, cells);
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.ldr_imm(Reg::X0, Reg::X10, 0);
        self.emit_cell_value(Reg::X0);
        self.asm.cmp_reg(Reg::X0, Reg::X7);
        self.asm.mov_reg(Reg::X0, Reg::X7);
        self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
    }

    /// x0 = a long string, x1 = a place in it, not negative: what
    /// `emit_skip_chars` makes of x3-x5 from the start of the string for as
    /// many characters. Keeps all but these and x6.
    fn emit_find_routine(&mut self, label: Label) {
        let other = self.asm.new_label();
        let before = self.asm.new_label();
        let back = self.asm.new_label();
        let from_start = self.asm.new_label();
        let skip = self.asm.new_label();
        let found = self.asm.new_label();
        self.asm.bind(label);
        self.asm.save_link();
        for reg in [Reg::X7, Reg::X8, Reg::X10] {
            self.asm.push(reg);
        }
        self.emit_unless_remembered(other);
        self.asm.ldr_imm(Reg::X6, Reg::X10, CHARACTERS);
        self.asm.ldr_imm(Reg::X8, Reg::X10, BYTES);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.add_reg(Reg::X3, Reg::X3, Reg::X8);
        self.asm.ldr_imm(Reg::X4, Reg::X0, 0);
        self.asm.sub_reg(Reg::X4, Reg::X4, Reg::X8);
        self.asm.sub_reg(Reg::X5, Reg::X1, Reg::X6);
        self.asm.cmp_reg(Reg::X1, Reg::X6);
        self.asm.branch(before, BranchKind::Conditional(Cond::Cc));
        self.asm.branch(skip, BranchKind::Unconditional);
        // Backwards goes byte by byte, so only where that is a short way.
        self.asm.bind(before);
        self.asm.sub_reg(Reg::X5, Reg::X6, Reg::X1);
        self.asm.lsl_imm(Reg::X6, Reg::X5, 3);
        self.asm.cmp_reg(Reg::X6, Reg::X1);
        self.asm
            .branch(from_start, BranchKind::Conditional(Cond::Hi));
        self.asm.bind(back);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X4, Reg::X4, 1);
        self.asm.ldrb(Reg::X6, Reg::X3);
        self.asm.lsr_imm(Reg::X6, Reg::X6, 6);
        self.asm.cmp_imm(Reg::X6, 2);
        self.asm.branch(back, BranchKind::Conditional(Cond::Eq));
        self.asm.sub_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(back, BranchKind::CompareNonZero(Reg::X5));
        self.asm.branch(found, BranchKind::Unconditional);
        self.asm.bind(other);
        self.asm.push(Reg::X1);
        self.asm.mov_reg(Reg::X1, Reg::X10);
        self.emit_root_cell_call(self.gen_labels().root_store);
        self.asm.pop(Reg::X1);
        self.asm.mov_imm64(Reg::X6, u64::MAX);
        self.asm.str_imm(Reg::X6, Reg::X10, LENGTH);
        self.asm.bind(from_start);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.ldr_imm(Reg::X4, Reg::X0, 0);
        self.asm.mov_reg(Reg::X5, Reg::X1);
        self.asm.bind(skip);
        self.emit_skip_chars();
        self.asm.bind(found);
        self.asm.sub_reg(Reg::X6, Reg::X1, Reg::X5);
        self.asm.str_imm(Reg::X6, Reg::X10, CHARACTERS);
        self.asm.sub_reg(Reg::X6, Reg::X3, Reg::X0);
        self.asm.sub_reg_imm(Reg::X6, Reg::X6, 8);
        self.asm.str_imm(Reg::X6, Reg::X10, BYTES);
        for reg in [Reg::X10, Reg::X8, Reg::X7] {
            self.asm.pop(reg);
        }
        self.asm.restore_link();
        self.asm.ret();
    }

    /// x0 = the characters of the long string in x0. Clobbers x2-x5.
    fn emit_length_routine(&mut self, label: Label) {
        let other = self.asm.new_label();
        let unknown = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(label);
        self.asm.save_link();
        self.asm.push(Reg::X7);
        self.asm.push(Reg::X10);
        self.emit_unless_remembered(other);
        self.asm.ldr_imm(Reg::X4, Reg::X10, LENGTH);
        self.asm.cmp_imm(Reg::X4, 0);
        self.asm.branch(unknown, BranchKind::Conditional(Cond::Lt));
        self.asm.mov_reg(Reg::X0, Reg::X4);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(unknown);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.emit_count_chars();
        self.asm.str_imm(Reg::X0, Reg::X10, LENGTH);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(other);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.emit_count_chars();
        self.asm.bind(done);
        self.asm.pop(Reg::X10);
        self.asm.pop(Reg::X7);
        self.asm.restore_link();
        self.asm.ret();
    }

    /// At the start of a program that remembers a place: give its string a
    /// RootCell, behind which all others come and go.
    pub(super) fn emit_prepare_text_place(&mut self) {
        let Some(cells) = self.text_place.cells else {
            return;
        };
        self.asm
            .shared()
            .mov_data_addr(portable_asm::Reg::V0, cells);
        self.emit_root_cell_call(self.gen_labels().root_adopt);
    }
}
