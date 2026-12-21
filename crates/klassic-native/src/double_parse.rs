//! Run-time text to `Double`, emitted once per program through `PortableAsm`
//! so the x86-64 and AArch64 backends share one routine.
//!
//! It accepts what the compile-time fold, Rust's `text.trim().parse::<f64>()`,
//! accepts -- ASCII white space around it, an optional sign, then `inf`,
//! `infinity` or `nan` in either case, or digits with an optional point and an
//! optional exponent -- and returns the nearest `Double`, ties to even, for
//! any number of digits. Too large is infinity and too small is zero, as
//! there.
//!
//! The conversion is the "simple decimal conversion" that Go's `strconv`
//! falls back to: the digits are kept as a decimal `0.d0d1d2... * 10^DP`,
//! which is halved or doubled in place, up to 60 bits at a time, until it is
//! in [1/2, 1); 53 more doublings put the mantissa in front of the point. 800
//! digits are enough to round any `Double` correctly as long as a dropped
//! non-zero digit is remembered (`TRUNCATED`), which can only matter to an
//! apparent tie.
//!
//! Contract: V7 = the address of the text, V2 = its length in bytes, V6 = a
//! writable scratch buffer of `SCRATCH_BYTES` bytes (8-aligned). Returns the
//! bits in V0 and, in V1, 1 if the text was a number and 0 if not. Clobbers
//! V0, V1, V2, V7-V11 and flags; preserves V3, V6 and the frame and stack
//! registers.
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Digits kept.
const MAX_DIGITS: i32 = 800;
/// Digits a shift can add in front: `2^60 < 10^19`.
const HEADROOM: i32 = 20;
const MAX_SHIFT: i32 = 60;

/// Bytes the caller provides at V6.
pub(crate) const SCRATCH_BYTES: usize = DIGITS as usize + 8 * (MAX_DIGITS + HEADROOM) as usize;

// Scratch layout (offsets from V6).
/// The next byte to read, and the end of the text.
const NEXT: i32 = 0;
const END: i32 = 8;
const NEGATIVE: i32 = 16;
const COUNT: i32 = 24;
const DP: i32 = 32;
const TRUNCATED: i32 = 40;
/// The binary exponent taken out of the decimal so far.
const EXP: i32 = 48;
const SEEN_DIGIT: i32 = 56;
const SEEN_POINT: i32 = 64;
const EXP_NEGATIVE: i32 = 72;
/// How far a shift has left to go.
const LEFT: i32 = 80;
/// One digit per qword, most significant first.
const DIGITS: i32 = 88;

/// What `peek` answers at the end of the text.
const NO_BYTE: i32 = 256;

const INFINITY: u64 = 0x7ff0_0000_0000_0000;
const NAN: u64 = 0x7ff8_0000_0000_0000;

struct P<'a, E: PortableAsm> {
    a: &'a mut E,
    byte_at: E::TextLabel,
    peek: E::TextLabel,
    trim_zeros: E::TextLabel,
    shift_left: E::TextLabel,
    shift_right: E::TextLabel,
}

impl<E: PortableAsm> P<'_, E> {
    fn ld(&mut self, r: R, var: i32) {
        self.a.load_ptr_disp32(r, R::V6, var);
    }
    fn st(&mut self, var: i32, r: R) {
        self.a.store_ptr_disp32(R::V6, var, r);
    }
    /// Clobbers V0.
    fn set(&mut self, var: i32, value: u64) {
        self.a.mov_imm64(R::V0, value);
        self.st(var, R::V0);
    }
    /// Clobbers V0.
    fn add(&mut self, var: i32, amount: i32) {
        self.ld(R::V0, var);
        self.a.add_reg_imm32(R::V0, amount);
        self.st(var, R::V0);
    }
    fn label(&mut self) -> E::TextLabel {
        self.a.create_text_label()
    }
    fn bind(&mut self, l: E::TextLabel) {
        self.a.bind_text_label(l);
    }
    fn jump(&mut self, l: E::TextLabel) {
        self.a.jmp_label(l);
    }
    fn call(&mut self, l: E::TextLabel) {
        self.a.call_label(l);
    }
    /// Compare `r` with `value` (signed) and jump.
    fn jump_if(&mut self, r: R, cond: C, value: i32, target: E::TextLabel) {
        self.a.cmp_reg_imm32(r, value);
        self.a.jcc_label(cond, target);
    }
    /// `dst` = the address of digit number `index`; `dst` may be `index`.
    fn digit_address(&mut self, dst: R, index: R) {
        self.a.mov_reg_reg(dst, index);
        self.a.shl_reg_imm8(dst, 3);
        self.a.add_reg_reg(dst, R::V6);
        self.a.add_reg_imm32(dst, DIGITS);
    }
    /// V9 = V9 * 10. Clobbers V0.
    fn times_ten(&mut self) {
        self.a.mov_reg_reg(R::V0, R::V9);
        self.a.shl_reg_imm8(R::V0, 1);
        self.a.shl_reg_imm8(R::V9, 3);
        self.a.add_reg_reg(R::V9, R::V0);
    }
    /// Jump unless V0 is an ASCII digit.
    fn unless_digit(&mut self, target: E::TextLabel) {
        self.jump_if(R::V0, C::Less, b'0' as i32, target);
        self.jump_if(R::V0, C::Greater, b'9' as i32, target);
    }
    /// Jump unless V0 is ASCII white space.
    fn unless_space(&mut self, target: E::TextLabel) {
        let space = self.label();
        self.jump_if(R::V0, C::Equal, b' ' as i32, space);
        self.jump_if(R::V0, C::Less, 9, target);
        self.jump_if(R::V0, C::Greater, 13, target);
        self.bind(space);
    }
    /// Read a sign, if there is one, into `var` (1 for a minus).
    fn sign(&mut self, var: i32) {
        let minus = self.label();
        let consume = self.label();
        let done = self.label();
        self.set(var, 0);
        self.call(self.peek);
        self.jump_if(R::V0, C::Equal, b'-' as i32, minus);
        self.jump_if(R::V0, C::Equal, b'+' as i32, consume);
        self.jump(done);
        self.bind(minus);
        self.set(var, 1);
        self.bind(consume);
        self.add(NEXT, 1);
        self.bind(done);
    }

    /// Move NEXT and END past the white space at either end.
    fn trim(&mut self) {
        let left = self.label();
        let right = self.label();
        let done = self.label();
        self.bind(left);
        self.call(self.peek);
        self.unless_space(right);
        self.add(NEXT, 1);
        self.jump(left);
        self.bind(right);
        self.ld(R::V8, END);
        self.ld(R::V0, NEXT);
        self.a.cmp_reg_reg(R::V0, R::V8);
        self.a.jcc_label(C::AboveOrEqual, done);
        self.a.sub_reg_imm32(R::V8, 1);
        self.call(self.byte_at);
        self.unless_space(done);
        self.add(END, -1);
        self.jump(right);
        self.bind(done);
    }

    /// Jump to `infinite` or `nan` when the rest of the text is that word.
    fn words(&mut self, infinite: E::TextLabel, nan: E::TextLabel) {
        let word = self.label();
        let more = self.label();
        let read = self.label();
        let done = self.label();
        self.ld(R::V7, NEXT);
        self.ld(R::V11, END);
        self.a.mov_reg_reg(R::V0, R::V11);
        self.a.sub_reg_reg(R::V0, R::V7);
        self.jump_if(R::V0, C::Equal, 3, word);
        self.jump_if(R::V0, C::NotEqual, 8, done);
        self.bind(word);
        self.a.mov_imm64(R::V9, 0);
        self.bind(more);
        self.a.cmp_reg_reg(R::V7, R::V11);
        self.a.jcc_label(C::Equal, read);
        self.a.mov_reg_reg(R::V8, R::V7);
        self.call(self.byte_at);
        // Setting this bit makes a letter lower-case, and nothing else into a
        // letter.
        self.a.mov_imm64(R::V1, 0x20);
        self.a.or_reg_reg(R::V0, R::V1);
        self.a.shl_reg_imm8(R::V9, 8);
        self.a.or_reg_reg(R::V9, R::V0);
        self.a.add_reg_imm32(R::V7, 1);
        self.jump(more);
        self.bind(read);
        for (text, target) in [
            (b"inf".as_slice(), infinite),
            (b"infinity".as_slice(), infinite),
            (b"nan".as_slice(), nan),
        ] {
            let packed = text.iter().fold(0, |word, &c| word << 8 | u64::from(c));
            self.a.mov_imm64(R::V0, packed);
            self.a.cmp_reg_reg(R::V9, R::V0);
            self.a.jcc_label(C::Equal, target);
        }
        self.bind(done);
    }

    /// Read the digits, the point and the exponent into the decimal, or jump
    /// to `fail`. Everything up to END has to belong to the number.
    fn decimal(&mut self, fail: E::TextLabel) {
        for var in [COUNT, DP, TRUNCATED, SEEN_DIGIT, SEEN_POINT] {
            self.set(var, 0);
        }
        let digits = self.label();
        let not_digit = self.label();
        let significant = self.label();
        let in_fraction = self.label();
        let store = self.label();
        let consume = self.label();
        let mantissa_done = self.label();
        self.bind(digits);
        self.call(self.peek);
        self.unless_digit(not_digit);
        self.a.mov_reg_reg(R::V9, R::V0);
        self.a.sub_reg_imm32(R::V9, b'0' as i32);
        self.set(SEEN_DIGIT, 1);
        self.ld(R::V2, SEEN_POINT);
        self.ld(R::V8, COUNT);
        self.a.or_reg_reg(R::V8, R::V9);
        self.jump_if(R::V8, C::NotEqual, 0, significant);
        // A leading zero only moves the point, and only after it.
        self.jump_if(R::V2, C::Equal, 0, consume);
        self.add(DP, -1);
        self.jump(consume);
        self.bind(significant);
        self.jump_if(R::V2, C::NotEqual, 0, in_fraction);
        self.add(DP, 1);
        self.bind(in_fraction);
        self.ld(R::V8, COUNT);
        self.jump_if(R::V8, C::Less, MAX_DIGITS, store);
        self.jump_if(R::V9, C::Equal, 0, consume);
        self.set(TRUNCATED, 1);
        self.jump(consume);
        self.bind(store);
        self.digit_address(R::V8, R::V8);
        self.a.store_ptr_disp32(R::V8, 0, R::V9);
        self.add(COUNT, 1);
        self.bind(consume);
        self.add(NEXT, 1);
        self.jump(digits);
        self.bind(not_digit);
        self.jump_if(R::V0, C::NotEqual, b'.' as i32, mantissa_done);
        self.ld(R::V2, SEEN_POINT);
        self.jump_if(R::V2, C::NotEqual, 0, fail);
        self.set(SEEN_POINT, 1);
        self.jump(consume);

        self.bind(mantissa_done);
        self.ld(R::V2, SEEN_DIGIT);
        self.jump_if(R::V2, C::Equal, 0, fail);
        let exponent = self.label();
        let exponent_digits = self.label();
        let exponent_done = self.label();
        let skip = self.label();
        let positive = self.label();
        let done = self.label();
        self.jump_if(R::V0, C::Equal, b'e' as i32, exponent);
        self.jump_if(R::V0, C::Equal, b'E' as i32, exponent);
        self.jump_if(R::V0, C::Equal, NO_BYTE, done);
        self.jump(fail);
        self.bind(exponent);
        self.add(NEXT, 1);
        self.sign(EXP_NEGATIVE);
        self.call(self.peek);
        self.unless_digit(fail);
        self.a.mov_imm64(R::V9, 0);
        self.bind(exponent_digits);
        self.call(self.peek);
        self.unless_digit(exponent_done);
        // Past this no digit count can bring the value back into range.
        self.a.mov_imm64(R::V1, 1 << 50);
        self.a.cmp_reg_reg(R::V9, R::V1);
        self.a.jcc_label(C::Above, skip);
        self.a.mov_reg_reg(R::V2, R::V0);
        self.times_ten();
        self.a.add_reg_reg(R::V9, R::V2);
        self.a.sub_reg_imm32(R::V9, b'0' as i32);
        self.bind(skip);
        self.add(NEXT, 1);
        self.jump(exponent_digits);
        self.bind(exponent_done);
        self.jump_if(R::V0, C::NotEqual, NO_BYTE, fail);
        self.ld(R::V0, DP);
        self.ld(R::V2, EXP_NEGATIVE);
        self.jump_if(R::V2, C::Equal, 0, positive);
        self.a.sub_reg_reg(R::V0, R::V9);
        self.a.sub_reg_reg(R::V0, R::V9);
        self.bind(positive);
        self.a.add_reg_reg(R::V0, R::V9);
        self.st(DP, R::V0);
        self.bind(done);
        self.call(self.trim_zeros);
    }

    /// V0 = the magnitude's bits, from the decimal.
    fn convert(&mut self) {
        let zero = self.label();
        let infinite = self.label();
        let done = self.label();
        let halve = self.label();
        let halve_by = self.label();
        let small = self.label();
        let double = self.label();
        let double_by = self.label();
        let one = self.label();
        let scaled = self.label();
        self.ld(R::V0, COUNT);
        self.jump_if(R::V0, C::Equal, 0, zero);
        self.ld(R::V0, DP);
        self.jump_if(R::V0, C::Greater, 310, infinite);
        self.jump_if(R::V0, C::Less, -330, zero);
        self.set(EXP, 0);

        // Halve until the value is below one, by 2^3 < 10 per digit in front
        // of the point.
        self.bind(halve);
        self.ld(R::V1, DP);
        self.jump_if(R::V1, C::LessEqual, 0, small);
        self.a.mov_reg_reg(R::V0, R::V1);
        self.a.shl_reg_imm8(R::V1, 1);
        self.a.add_reg_reg(R::V1, R::V0);
        self.jump_if(R::V1, C::LessEqual, MAX_SHIFT, halve_by);
        self.a.mov_imm64(R::V1, MAX_SHIFT as u64);
        self.bind(halve_by);
        self.ld(R::V0, EXP);
        self.a.add_reg_reg(R::V0, R::V1);
        self.st(EXP, R::V0);
        self.call(self.shift_right);
        self.jump(halve);

        // Double until it is at least a half, in the same way.
        self.bind(small);
        self.bind(double);
        self.ld(R::V0, DP);
        self.jump_if(R::V0, C::Equal, 0, one);
        self.a.mov_imm64(R::V1, 0);
        for _ in 0..3 {
            self.a.sub_reg_reg(R::V1, R::V0);
        }
        self.jump_if(R::V1, C::LessEqual, MAX_SHIFT, double_by);
        self.a.mov_imm64(R::V1, MAX_SHIFT as u64);
        self.jump(double_by);
        self.bind(one);
        self.ld(R::V0, DIGITS);
        self.jump_if(R::V0, C::GreaterEqual, 5, scaled);
        self.a.mov_imm64(R::V1, 1);
        self.bind(double_by);
        self.ld(R::V0, EXP);
        self.a.sub_reg_reg(R::V0, R::V1);
        self.st(EXP, R::V0);
        self.call(self.shift_left);
        self.jump(double);

        // [1/2, 1) * 2^EXP is [1, 2) * 2^(EXP - 1). Below the least normal
        // exponent the mantissa gives up bits instead.
        self.bind(scaled);
        self.add(EXP, -1);
        self.jump_if(R::V0, C::Greater, 1023, infinite);
        let normal = self.label();
        let denormal = self.label();
        let denormal_by = self.label();
        self.a.mov_imm64(R::V1, (-1022i64) as u64);
        self.a.sub_reg_reg(R::V1, R::V0);
        self.jump_if(R::V1, C::LessEqual, 0, normal);
        self.st(LEFT, R::V1);
        self.set(EXP, (-1022i64) as u64);
        self.bind(denormal);
        self.ld(R::V1, LEFT);
        self.jump_if(R::V1, C::Equal, 0, normal);
        self.jump_if(R::V1, C::LessEqual, MAX_SHIFT, denormal_by);
        self.a.mov_imm64(R::V1, MAX_SHIFT as u64);
        self.bind(denormal_by);
        self.ld(R::V0, LEFT);
        self.a.sub_reg_reg(R::V0, R::V1);
        self.st(LEFT, R::V0);
        self.call(self.shift_right);
        self.jump(denormal);
        self.bind(normal);
        self.a.mov_imm64(R::V1, 53);
        self.call(self.shift_left);

        // V9 = the integer in front of the point.
        let integer = self.label();
        let padding = self.label();
        let integer_done = self.label();
        self.a.mov_imm64(R::V9, 0);
        self.a.mov_imm64(R::V8, 0);
        self.ld(R::V10, DP);
        self.ld(R::V11, COUNT);
        self.bind(integer);
        self.a.cmp_reg_reg(R::V8, R::V10);
        self.a.jcc_label(C::GreaterEqual, integer_done);
        self.times_ten();
        self.a.cmp_reg_reg(R::V8, R::V11);
        self.a.jcc_label(C::GreaterEqual, padding);
        self.digit_address(R::V7, R::V8);
        self.a.load_ptr_disp32(R::V0, R::V7, 0);
        self.a.add_reg_reg(R::V9, R::V0);
        self.bind(padding);
        self.a.add_reg_imm32(R::V8, 1);
        self.jump(integer);
        self.bind(integer_done);

        // Round on what is behind it: V10 = DP, V11 = COUNT.
        let round_up = self.label();
        let rounded = self.label();
        self.jump_if(R::V10, C::Less, 0, rounded);
        self.a.cmp_reg_reg(R::V10, R::V11);
        self.a.jcc_label(C::GreaterEqual, rounded);
        self.digit_address(R::V7, R::V10);
        self.a.load_ptr_disp32(R::V0, R::V7, 0);
        self.jump_if(R::V0, C::Less, 5, rounded);
        self.jump_if(R::V0, C::Greater, 5, round_up);
        self.a.add_reg_imm32(R::V10, 1);
        self.a.cmp_reg_reg(R::V10, R::V11);
        self.a.jcc_label(C::NotEqual, round_up);
        self.ld(R::V0, TRUNCATED);
        self.jump_if(R::V0, C::NotEqual, 0, round_up);
        // A tie goes to the even mantissa.
        self.a.mov_reg_reg(R::V0, R::V9);
        self.a.and_reg_imm32(R::V0, 1);
        self.jump_if(R::V0, C::Equal, 0, rounded);
        self.bind(round_up);
        self.a.add_reg_imm32(R::V9, 1);
        self.bind(rounded);

        // With the hidden bit added rather than masked, a mantissa that
        // rounded up to 2^53 carries into the exponent, a denormal that
        // rounded up to 2^52 becomes the least normal, and the greatest
        // finite value rounds up to infinity.
        self.ld(R::V0, EXP);
        self.a.add_reg_imm32(R::V0, 1022);
        self.a.shl_reg_imm8(R::V0, 52);
        self.a.add_reg_reg(R::V0, R::V9);
        self.jump(done);
        self.bind(zero);
        self.a.mov_imm64(R::V0, 0);
        self.jump(done);
        self.bind(infinite);
        self.a.mov_imm64(R::V0, INFINITY);
        self.bind(done);
    }

    /// byte_at: V0 = the byte at V8. Reads the aligned word around it, so it
    /// never touches a page the text is not on. Clobbers V1 and V8.
    fn emit_byte_at(&mut self) {
        self.bind(self.byte_at);
        self.a.mov_reg_reg(R::V1, R::V8);
        self.a.and_reg_imm32(R::V1, 7);
        self.a.sub_reg_reg(R::V8, R::V1);
        self.a.load_ptr_disp32(R::V0, R::V8, 0);
        self.a.shl_reg_imm8(R::V1, 3);
        self.a.shr_reg_count(R::V0);
        self.a.and_reg_imm32(R::V0, 0xff);
        self.a.ret();
    }

    /// peek: V0 = the byte at NEXT, or NO_BYTE. Clobbers V1 and V8.
    fn emit_peek(&mut self) {
        let at_end = self.label();
        self.bind(self.peek);
        self.ld(R::V8, NEXT);
        self.ld(R::V0, END);
        self.a.cmp_reg_reg(R::V8, R::V0);
        self.a.jcc_label(C::AboveOrEqual, at_end);
        self.call(self.byte_at);
        self.a.ret();
        self.bind(at_end);
        self.a.mov_imm64(R::V0, NO_BYTE as u64);
        self.a.ret();
    }

    /// trim_zeros: drop the zeros at the end of the decimal. Clobbers V0, V7
    /// and V8.
    fn emit_trim_zeros(&mut self) {
        let more = self.label();
        let empty = self.label();
        let done = self.label();
        self.bind(self.trim_zeros);
        self.ld(R::V8, COUNT);
        self.bind(more);
        self.jump_if(R::V8, C::Equal, 0, empty);
        self.digit_address(R::V7, R::V8);
        self.a.load_ptr_disp32(R::V0, R::V7, -8);
        self.jump_if(R::V0, C::NotEqual, 0, done);
        self.a.sub_reg_imm32(R::V8, 1);
        self.jump(more);
        self.bind(empty);
        self.set(DP, 0);
        self.bind(done);
        self.st(COUNT, R::V8);
        self.a.ret();
    }

    /// V0 = V9 >> V1, taken out of V9.
    fn split_high(&mut self) {
        self.a.mov_reg_reg(R::V0, R::V9);
        self.a.shr_reg_count(R::V0);
        self.a.mov_reg_reg(R::V10, R::V0);
        self.a.shl_reg_count(R::V10);
        self.a.sub_reg_reg(R::V9, R::V10);
    }

    /// shift_right: the decimal divided by 2^V1, 1 <= V1 <= 60. Long division
    /// from the front, where V9 is the remainder with the next digit brought
    /// down. Clobbers V0, V2, V7-V11.
    fn emit_shift_right(&mut self) {
        let lead = self.label();
        let past_end = self.label();
        let started = self.label();
        let digits = self.label();
        let tail = self.label();
        let drop = self.label();
        let next = self.label();
        let done = self.label();
        self.bind(self.shift_right);
        self.a.mov_imm64(R::V7, 0);
        self.digit_address(R::V7, R::V7);
        self.ld(R::V11, COUNT);
        self.digit_address(R::V11, R::V11);
        self.a.mov_imm64(R::V9, 0);
        // Bring digits down until the first quotient digit is not zero.
        self.bind(lead);
        self.a.mov_reg_reg(R::V0, R::V9);
        self.a.shr_reg_count(R::V0);
        self.jump_if(R::V0, C::NotEqual, 0, started);
        self.times_ten();
        self.a.cmp_reg_reg(R::V7, R::V11);
        self.a.jcc_label(C::AboveOrEqual, past_end);
        self.a.load_ptr_disp32(R::V0, R::V7, 0);
        self.a.add_reg_reg(R::V9, R::V0);
        self.bind(past_end);
        self.a.add_reg_imm32(R::V7, 8);
        self.jump(lead);
        self.bind(started);
        // DP -= digits brought down - 1.
        self.a.mov_imm64(R::V8, 0);
        self.digit_address(R::V8, R::V8);
        self.a.mov_reg_reg(R::V0, R::V7);
        self.a.sub_reg_reg(R::V0, R::V8);
        self.a.shr_reg_imm8(R::V0, 3);
        self.ld(R::V2, DP);
        self.a.sub_reg_reg(R::V2, R::V0);
        self.a.add_reg_imm32(R::V2, 1);
        self.st(DP, R::V2);
        // The quotient overwrites digits already brought down.
        self.bind(digits);
        self.a.cmp_reg_reg(R::V7, R::V11);
        self.a.jcc_label(C::AboveOrEqual, tail);
        self.split_high();
        self.a.store_ptr_disp32(R::V8, 0, R::V0);
        self.a.add_reg_imm32(R::V8, 8);
        self.times_ten();
        self.a.load_ptr_disp32(R::V0, R::V7, 0);
        self.a.add_reg_reg(R::V9, R::V0);
        self.a.add_reg_imm32(R::V7, 8);
        self.jump(digits);
        // Past the last digit the remainder still has some to give.
        self.bind(tail);
        self.a.mov_imm64(R::V2, MAX_DIGITS as u64);
        self.digit_address(R::V2, R::V2);
        let tail_digits = self.label();
        self.bind(tail_digits);
        self.jump_if(R::V9, C::Equal, 0, done);
        self.split_high();
        self.a.cmp_reg_reg(R::V8, R::V2);
        self.a.jcc_label(C::AboveOrEqual, drop);
        self.a.store_ptr_disp32(R::V8, 0, R::V0);
        self.a.add_reg_imm32(R::V8, 8);
        self.jump(next);
        self.bind(drop);
        self.jump_if(R::V0, C::Equal, 0, next);
        self.set(TRUNCATED, 1);
        self.bind(next);
        self.times_ten();
        self.jump(tail_digits);
        self.bind(done);
        self.store_count(R::V8);
        self.call(self.trim_zeros);
        self.a.ret();
    }

    /// COUNT = the number of digits before the address `end`, which is
    /// clobbered, as is V0.
    fn store_count(&mut self, end: R) {
        self.a.mov_imm64(R::V0, 0);
        self.digit_address(R::V0, R::V0);
        self.a.sub_reg_reg(end, R::V0);
        self.a.shr_reg_imm8(end, 3);
        self.st(COUNT, end);
    }

    /// shift_left: the decimal multiplied by 2^V1, 1 <= V1 <= 60. Works from
    /// the back, writing the product HEADROOM digits further on so that it
    /// can grow at the front, and then moves it back. Clobbers V0, V2,
    /// V7-V11.
    fn emit_shift_left(&mut self) {
        let digits = self.label();
        let carry = self.label();
        let carried = self.label();
        let copy = self.label();
        let drop = self.label();
        let next = self.label();
        let done = self.label();
        self.bind(self.shift_left);
        self.a.mov_imm64(R::V7, 0);
        self.digit_address(R::V7, R::V7);
        self.ld(R::V11, COUNT);
        self.digit_address(R::V11, R::V11);
        self.a.mov_reg_reg(R::V8, R::V11);
        self.a.add_reg_imm32(R::V8, 8 * HEADROOM);
        self.a.mov_imm64(R::V9, 0);
        self.a.mov_imm64(R::V10, 10);
        self.bind(digits);
        self.a.cmp_reg_reg(R::V11, R::V7);
        self.a.jcc_label(C::Equal, carry);
        self.a.sub_reg_imm32(R::V11, 8);
        self.a.load_ptr_disp32(R::V0, R::V11, 0);
        self.a.shl_reg_count(R::V0);
        self.a.add_reg_reg(R::V0, R::V9);
        self.a.div_unsigned(R::V10);
        self.a.mov_reg_reg(R::V9, R::V0);
        self.a.sub_reg_imm32(R::V8, 8);
        self.a.store_ptr_disp32(R::V8, 0, R::V2);
        self.jump(digits);
        self.bind(carry);
        self.jump_if(R::V9, C::Equal, 0, carried);
        self.a.mov_reg_reg(R::V0, R::V9);
        self.a.div_unsigned(R::V10);
        self.a.mov_reg_reg(R::V9, R::V0);
        self.a.sub_reg_imm32(R::V8, 8);
        self.a.store_ptr_disp32(R::V8, 0, R::V2);
        self.jump(carry);
        self.bind(carried);
        // The product is at V8..V11.
        self.ld(R::V11, COUNT);
        self.digit_address(R::V11, R::V11);
        self.a.add_reg_imm32(R::V11, 8 * HEADROOM);
        // DP += HEADROOM - the unused part of the headroom.
        self.a.mov_reg_reg(R::V0, R::V8);
        self.a.sub_reg_reg(R::V0, R::V7);
        self.a.shr_reg_imm8(R::V0, 3);
        self.ld(R::V2, DP);
        self.a.add_reg_imm32(R::V2, HEADROOM);
        self.a.sub_reg_reg(R::V2, R::V0);
        self.st(DP, R::V2);
        self.a.mov_imm64(R::V2, MAX_DIGITS as u64);
        self.digit_address(R::V2, R::V2);
        self.bind(copy);
        self.a.cmp_reg_reg(R::V8, R::V11);
        self.a.jcc_label(C::AboveOrEqual, done);
        self.a.load_ptr_disp32(R::V0, R::V8, 0);
        self.a.add_reg_imm32(R::V8, 8);
        self.a.cmp_reg_reg(R::V7, R::V2);
        self.a.jcc_label(C::AboveOrEqual, drop);
        self.a.store_ptr_disp32(R::V7, 0, R::V0);
        self.a.add_reg_imm32(R::V7, 8);
        self.jump(next);
        self.bind(drop);
        self.jump_if(R::V0, C::Equal, 0, next);
        self.set(TRUNCATED, 1);
        self.bind(next);
        self.jump(copy);
        self.bind(done);
        self.store_count(R::V7);
        self.call(self.trim_zeros);
        self.a.ret();
    }
}

/// Emit the routine at `entry`.
pub(crate) fn emit<E: PortableAsm>(a: &mut E, entry: E::TextLabel) {
    let [byte_at, peek, trim_zeros, shift_left, shift_right] =
        std::array::from_fn(|_| a.create_text_label());
    let mut p = P {
        a,
        byte_at,
        peek,
        trim_zeros,
        shift_left,
        shift_right,
    };
    let fail = p.label();
    let infinite = p.label();
    let nan = p.label();
    let signed = p.label();
    let positive = p.label();
    p.bind(entry);
    p.st(NEXT, R::V7);
    p.a.add_reg_reg(R::V2, R::V7);
    p.st(END, R::V2);
    p.trim();
    p.sign(NEGATIVE);
    p.words(infinite, nan);
    p.decimal(fail);
    p.convert();
    p.jump(signed);
    p.bind(infinite);
    p.a.mov_imm64(R::V0, INFINITY);
    p.jump(signed);
    p.bind(nan);
    p.a.mov_imm64(R::V0, NAN);
    p.bind(signed);
    p.ld(R::V2, NEGATIVE);
    p.jump_if(R::V2, C::Equal, 0, positive);
    p.a.mov_imm64(R::V1, 1 << 63);
    p.a.or_reg_reg(R::V0, R::V1);
    p.bind(positive);
    p.a.mov_imm64(R::V1, 1);
    p.a.ret();
    p.bind(fail);
    p.a.mov_imm64(R::V0, 0);
    p.a.mov_imm64(R::V1, 0);
    p.a.ret();

    p.emit_byte_at();
    p.emit_peek();
    p.emit_trim_zeros();
    p.emit_shift_right();
    p.emit_shift_left();
}
