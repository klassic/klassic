//! Run-time `Double` to text, emitted once per program through
//! `PortableAsm` so the x86-64 and AArch64 backends share one routine.
//!
//! The output is what the compile-time folds print (`format_double` in
//! `generator.rs`): the shortest decimal that round-trips (`0.1`,
//! `0.30000000000000004`) with a digit on both sides of the point, and
//! `NaN` / `inf` / `-inf`. From 10^16 up and below 10^-4 it has an exponent:
//! `1.0e16`, `2.5e-7`. Whole numbers below 10^16 are printed exactly.
//!
//! The digits come from Ryu (Ulf Adams, "Ryu: fast float-to-string
//! conversion", PLDI 2018). Exact ties round up, as Rust's formatter does;
//! with that rule the trailing-zero bookkeeping for the middle value is
//! not needed, only the one for the lower bound.
//!
//! A `Float32` travels as the `Double` holding the same value, so its
//! routine ([`Precision::Single`]) differs only in the interval the digits
//! have to stay inside: half a `Float32` step either way instead of half a
//! `Double` step, which makes `0.1F` print `0.1` and not the seventeen digits
//! of the nearest double.
//!
//! Contract: V7 = the double's bits, V6 = a writable scratch buffer of
//! `SCRATCH_BYTES` bytes (8-aligned) whose first bytes receive the text,
//! The routine loads the power table address and returns the length in V0.
//! Clobbers V0, V1, V2, V7-V11 and flags; preserves V3, V6 and the frame
//! and stack registers.
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

/// Which type's round trip decides how many digits are enough.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Precision {
    Double,
    Single,
}

/// Bytes the caller provides at V6.
pub(crate) const SCRATCH_BYTES: usize = 800;

// Scratch layout (offsets from V6). The text comes first.
const OUT: i32 = 0;
const TBL: i32 = 448;
const LEN: i32 = 456;
const BITS: i32 = 464;
const M2: i32 = 472;
const E2: i32 = 480;
const MAN: i32 = 488;
const EXP: i32 = 496;
const VR: i32 = 504;
const VP: i32 = 512;
const VM: i32 = 520;
const VM_TZ: i32 = 528;
const LAST: i32 = 536;
const E10: i32 = 544;
const ACCEPT: i32 = 552;
/// Whether the text has an exponent.
const SCIENTIFIC: i32 = 560;
const Q: i32 = 568;
const SHIFT: i32 = 576;
const NDIG: i32 = 584;
const POINT: i32 = 592;
const EXPONENT: i32 = 600;
const COUNT: i32 = 608;
const MUL_LO: i32 = 616;
/// Once EXP / MAN have been read: the ends of the interval, scaled.
const UPPER: i32 = EXP;
const LOWER: i32 = MAN;
/// Once the interval has been scaled: the value itself, in the same units, and
/// what digits were dropped before LAST, or-ed together.
const VALUE: i32 = UPPER;
const DROPPED: i32 = MUL_LO;
const MUL_HI: i32 = 624;
const IDX: i32 = 632;
/// Digits, least significant first, one per qword (at most 20).
const DIG: i32 = 640;

const POW5_BITCOUNT: u32 = 125;
/// Entries of the forward table: `5^i` for i < 326 covers every
/// double's `e2 < 0` case.
const POW5_ENTRIES: u32 = 326;
/// Entries of the inverse table: `2^k / 5^q` for q < 291 covers `e2 >= 0`.
const INVERSE_ENTRIES: u32 = 291;

/// The forward table `5^i` normalised to 125 bits, then the inverse table
/// `2^(bits(5^q) + 124) / 5^q + 1`, as (low, high) qwords little-endian: 16
/// bytes per entry.
pub(crate) fn pow5_table() -> Vec<u8> {
    let mut bytes = Vec::with_capacity(POW5_ENTRIES as usize * 16);
    let mut inverse = Vec::with_capacity(INVERSE_ENTRIES as usize * 16);
    let mut power: Vec<u32> = vec![1];
    for index in 0..POW5_ENTRIES {
        let bits = big_bits(&power);
        let value = if bits > POW5_BITCOUNT {
            big_shr(&power, bits - POW5_BITCOUNT)
        } else {
            big_shr(&power, 0) << (POW5_BITCOUNT - bits)
        };
        bytes.extend_from_slice(&value.to_le_bytes());
        if index < INVERSE_ENTRIES {
            inverse.extend_from_slice(&(big_inverse(&power) + 1).to_le_bytes());
        }
        let mut carry = 0u64;
        for limb in power.iter_mut() {
            let x = *limb as u64 * 5 + carry;
            *limb = x as u32;
            carry = x >> 32;
        }
        if carry > 0 {
            power.push(carry as u32);
        }
    }
    bytes.extend(inverse);
    bytes
}

/// floor(2^(bits(v) + 124) / v).
fn big_inverse(v: &[u32]) -> u128 {
    // Long division: the remainder starts as 2^(bits(v) - 1), which is at
    // most `v` and equal to it only for 1.
    let bits = big_bits(v);
    let mut rest = vec![0u32; v.len() + 1];
    rest[((bits - 1) / 32) as usize] = 1 << ((bits - 1) % 32);
    let mut quotient = 0u128;
    for step in 0..=POW5_BITCOUNT {
        if step > 0 {
            let mut carry = 0;
            for limb in rest.iter_mut() {
                let next = *limb >> 31;
                *limb = (*limb << 1) | carry;
                carry = next;
            }
        }
        quotient <<= 1;
        let limb = |at: usize| v.get(at).copied().unwrap_or(0);
        let fits = (0..rest.len())
            .rev()
            .map(|at| rest[at].cmp(&limb(at)))
            .find(|order| order.is_ne())
            .is_none_or(|order| order.is_gt());
        if fits {
            quotient |= 1;
            let mut borrow = false;
            for (at, digit) in rest.iter_mut().enumerate() {
                let (value, first) = digit.overflowing_sub(limb(at));
                let (value, second) = value.overflowing_sub(u32::from(borrow));
                *digit = value;
                borrow = first || second;
            }
        }
    }
    quotient
}

fn big_bits(v: &[u32]) -> u32 {
    let top = *v.last().expect("non-empty");
    (v.len() as u32 - 1) * 32 + (32 - top.leading_zeros())
}

/// floor(v / 2^shift), which must fit in 128 bits.
fn big_shr(v: &[u32], shift: u32) -> u128 {
    let mut r: u128 = 0;
    for bit in (shift..big_bits(v)).rev() {
        let limb = v[(bit / 32) as usize];
        r = (r << 1) | ((limb >> (bit % 32)) & 1) as u128;
    }
    r
}

struct F<'a, E: PortableAsm> {
    a: &'a mut E,
    put_byte: E::TextLabel,
    to_digits: E::TextLabel,
    put_digits: E::TextLabel,
}

impl<E: PortableAsm> F<'_, E> {
    fn ld(&mut self, r: R, var: i32) {
        self.a.load_ptr(r, R::V6, var);
    }
    fn st(&mut self, var: i32, r: R) {
        self.a.store_ptr(R::V6, var, r);
    }
    fn set(&mut self, var: i32, value: u64) {
        self.a.mov_imm64(R::V0, value);
        self.st(var, R::V0);
    }
    fn label(&mut self) -> E::TextLabel {
        self.a.create_text_label()
    }
    fn bind(&mut self, l: E::TextLabel) {
        self.a.bind_text_label(l);
    }
    /// Append the byte `c`. Clobbers V0, V1, V8.
    fn put(&mut self, c: u8) {
        self.a.mov_imm64(R::V1, c as u64);
        self.a.call_label(self.put_byte);
    }
    fn put_str(&mut self, text: &[u8]) {
        for &c in text {
            self.put(c);
        }
    }
    /// V0 = V0 / divisor, V2 = remainder; V10 is clobbered.
    fn div(&mut self, divisor: u64) {
        self.a.mov_imm64(R::V10, divisor);
        self.a.div_unsigned(R::V10);
    }
    /// V0 = V0 * constant (low 64 bits); V2 and V10 are clobbered.
    fn mul(&mut self, constant: u64) {
        self.a.mov_imm64(R::V10, constant);
        self.a.mul_unsigned_wide(R::V10);
    }
    /// vr / vp / vm all divided by 10; `last` = the digit vr dropped.
    /// Clobbers V0, V2, V10.
    fn drop_digit(&mut self) {
        self.ld(R::V0, LAST);
        self.ld(R::V2, DROPPED);
        self.a.or_reg_reg(R::V2, R::V0);
        self.st(DROPPED, R::V2);
        self.ld(R::V0, VR);
        self.div(10);
        self.st(VR, R::V0);
        self.st(LAST, R::V2);
        for var in [VP, VM] {
            self.ld(R::V0, var);
            self.div(10);
            self.st(var, R::V0);
        }
        self.ld(R::V0, E10);
        self.a.add_reg_imm32(R::V0, 1);
        self.st(E10, R::V0);
    }
    /// V0 = mulShift64(V0, table[IDX], SHIFT + 64): the high part of the
    /// 192-bit product shifted right by SHIFT (54..=58). Clobbers V1, V2,
    /// V8-V10.
    fn mul_shift(&mut self) {
        self.a.mov_reg_reg(R::V9, R::V0); // m
        self.ld(R::V8, MUL_LO);
        self.a.mul_unsigned_wide(R::V8); // V2 = high(m * lo)
        self.a.mov_reg_reg(R::V11, R::V2);
        self.a.mov_reg_reg(R::V0, R::V9);
        self.ld(R::V8, MUL_HI);
        self.a.mul_unsigned_wide(R::V8); // V2:V0 = m * hi
        self.a.add_reg_reg(R::V0, R::V11);
        let no_carry = self.label();
        self.a.cmp_reg_reg(R::V0, R::V11);
        self.a.jcc_label(C::AboveOrEqual, no_carry);
        self.a.add_reg_imm32(R::V2, 1);
        self.bind(no_carry);
        // (V2:V0) >> SHIFT = (V0 >> SHIFT) | (V2 << (64 - SHIFT))
        self.ld(R::V1, SHIFT);
        self.a.shr_reg_count(R::V0);
        self.a.mov_imm64(R::V1, 64);
        self.ld(R::V8, SHIFT);
        self.a.sub_reg_reg(R::V1, R::V8);
        self.a.shl_reg_count(R::V2);
        self.a.or_reg_reg(R::V0, R::V2);
    }

    /// The interval a `Double` rounds from, like `single_interval`. Half a
    /// step is 2 units up, and 1 down where the steps get smaller.
    fn double_interval(&mut self) {
        // accept = m2 even
        self.ld(R::V0, M2);
        self.a.and_reg_imm32(R::V0, 1);
        self.a.mov_imm64(R::V1, 1);
        self.a.xor_reg_reg(R::V0, R::V1);
        self.st(ACCEPT, R::V0);
        self.ld(R::V9, M2);
        self.a.shl_reg_imm8(R::V9, 2);
        self.a.mov_reg_reg(R::V8, R::V9);
        self.a.sub_reg_imm32(R::V8, 2);
        let same_step = self.label();
        self.ld(R::V0, MAN);
        self.a.test_reg_reg(R::V0, R::V0);
        self.a.jcc_label(C::NotEqual, same_step);
        self.ld(R::V0, EXP);
        self.a.cmp_reg_imm32(R::V0, 1);
        self.a.jcc_label(C::LessEqual, same_step);
        self.a.add_reg_imm32(R::V8, 1);
        self.bind(same_step);
        self.a.add_reg_imm32(R::V9, 2);
        self.st(UPPER, R::V9);
        self.st(LOWER, R::V8);
    }

    /// The interval a `Float32` rounds from, in units of 2^E2 (four per step
    /// of the double's own mantissa): UPPER, LOWER, and whether the ends
    /// themselves round to the value (ACCEPT). Half a step is `2^k` units,
    /// `k = 30` for a normal `Float32` and more once the value is below
    /// 2^-126, where the steps stop shrinking; below a power of two the step
    /// is half as wide.
    fn single_interval(&mut self) {
        let k_ready = self.label();
        self.a.mov_imm64(R::V1, (-150i64) as u64);
        self.ld(R::V0, E2);
        self.a.sub_reg_reg(R::V1, R::V0);
        self.a.cmp_reg_imm32(R::V1, 30);
        self.a.jcc_label(C::GreaterEqual, k_ready);
        self.a.mov_imm64(R::V1, 30);
        self.bind(k_ready);
        self.a.mov_imm64(R::V9, 1);
        self.a.shl_reg_count(R::V9); // half a step up
        self.a.mov_reg_reg(R::V11, R::V9); // half a step down
        let same_step = self.label();
        self.ld(R::V0, MAN);
        self.a.test_reg_reg(R::V0, R::V0);
        self.a.jcc_label(C::NotEqual, same_step);
        self.ld(R::V0, E2);
        self.a.cmp_reg_imm32(R::V0, -180);
        self.a.jcc_label(C::LessEqual, same_step);
        self.a.shr_reg_imm8(R::V11, 1);
        self.bind(same_step);
        self.ld(R::V0, M2);
        self.a.shl_reg_imm8(R::V0, 2);
        self.a.mov_reg_reg(R::V8, R::V0);
        self.a.add_reg_reg(R::V8, R::V9);
        self.st(UPPER, R::V8);
        self.a.mov_reg_reg(R::V8, R::V0);
        self.a.sub_reg_reg(R::V8, R::V11);
        self.st(LOWER, R::V8);
        // The ends belong to the value when its own last bit, worth 2^(k+1)
        // units, is clear.
        self.a.shr_reg_count(R::V0);
        self.a.shr_reg_imm8(R::V0, 1);
        self.a.and_reg_imm32(R::V0, 1);
        self.a.mov_imm64(R::V1, 1);
        self.a.xor_reg_reg(R::V0, R::V1);
        self.st(ACCEPT, R::V0);
    }

    /// Jump to `inexact` unless the value or interval end in `var` is a whole number
    /// of 10^Q. That is so when 2^Q divides it, or 5^Q for a large value,
    /// which has the powers of two in its exponent.
    fn unless_exact(&mut self, var: i32, inexact: E::TextLabel) {
        let small = self.label();
        let exact = self.label();
        self.ld(R::V0, E2);
        self.a.cmp_reg_imm32(R::V0, 0);
        self.a.jcc_label(C::Less, small);
        self.ld(R::V0, var);
        self.ld(R::V9, Q);
        let fives = self.label();
        self.bind(fives);
        self.a.test_reg_reg(R::V9, R::V9);
        self.a.jcc_label(C::Equal, exact);
        self.div(5);
        self.a.test_reg_reg(R::V2, R::V2);
        self.a.jcc_label(C::NotEqual, inexact);
        self.a.sub_reg_imm32(R::V9, 1);
        self.a.jmp_label(fives);
        self.bind(small);
        self.ld(R::V1, Q);
        self.a.cmp_reg_imm32(R::V1, 63);
        self.a.jcc_label(C::GreaterEqual, inexact);
        self.ld(R::V0, var);
        self.a.mov_reg_reg(R::V8, R::V0);
        self.a.shr_reg_count(R::V0);
        self.a.shl_reg_count(R::V0);
        self.a.cmp_reg_reg(R::V0, R::V8);
        self.a.jcc_label(C::NotEqual, inexact);
        self.bind(exact);
    }

    /// VP and VM from UPPER and LOWER, with an end that is exact but does not
    /// belong to the value stepped inside, and VM_TZ.
    fn bounds(&mut self) {
        for (end, scaled) in [(UPPER, VP), (LOWER, VM)] {
            self.ld(R::V0, end);
            self.mul_shift();
            self.st(scaled, R::V0);
        }
        self.set(VM_TZ, 0);
        let reject = self.label();
        let done = self.label();
        self.ld(R::V0, ACCEPT);
        self.a.test_reg_reg(R::V0, R::V0);
        self.a.jcc_label(C::Equal, reject);
        self.unless_exact(LOWER, done);
        self.set(VM_TZ, 1);
        self.a.jmp_label(done);
        self.bind(reject);
        self.unless_exact(UPPER, done);
        self.ld(R::V0, VP);
        self.a.sub_reg_imm32(R::V0, 1);
        self.st(VP, R::V0);
        self.bind(done);
    }
}

/// Emit the routine at `entry`.
pub(crate) fn emit<E: PortableAsm>(
    a: &mut E,
    entry: E::TextLabel,
    precision: Precision,
    table: E::DataLabel,
) {
    let put_byte = a.create_text_label();
    let to_digits = a.create_text_label();
    let put_digits = a.create_text_label();
    let mut f = F {
        a,
        put_byte,
        to_digits,
        put_digits,
    };
    let done = f.label();
    f.bind(entry);
    f.a.mov_data_addr(R::V2, table);
    f.st(TBL, R::V2);
    f.st(BITS, R::V7);
    f.set(LEN, 0);
    // exp, mantissa
    f.a.mov_reg_reg(R::V0, R::V7);
    f.a.shr_reg_imm8(R::V0, 52);
    f.a.and_reg_imm32(R::V0, 0x7ff);
    f.st(EXP, R::V0);
    f.a.mov_reg_reg(R::V0, R::V7);
    f.a.shl_reg_imm8(R::V0, 12);
    f.a.shr_reg_imm8(R::V0, 12);
    f.st(MAN, R::V0);

    // NaN and the infinities.
    let finite = f.label();
    f.ld(R::V0, EXP);
    f.a.cmp_reg_imm32(R::V0, 0x7ff);
    f.a.jcc_label(C::NotEqual, finite);
    let infinite = f.label();
    f.ld(R::V0, MAN);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, infinite);
    f.put_str(b"NaN");
    f.a.jmp_label(done);
    f.bind(infinite);
    let positive_inf = f.label();
    f.ld(R::V0, BITS);
    f.a.shr_reg_imm8(R::V0, 63);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, positive_inf);
    f.put(b'-');
    f.bind(positive_inf);
    f.put_str(b"inf");
    f.a.jmp_label(done);

    f.bind(finite);
    let positive = f.label();
    f.ld(R::V0, BITS);
    f.a.shr_reg_imm8(R::V0, 63);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, positive);
    f.put(b'-');
    f.bind(positive);
    let nonzero = f.label();
    f.ld(R::V0, BITS);
    f.a.shl_reg_imm8(R::V0, 1);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, nonzero);
    f.put_str(b"0.0");
    f.a.jmp_label(done);

    // m2 and e2 (value = m2 * 2^e2), e2 stored as a two's-complement i64.
    f.bind(nonzero);
    let normal = f.label();
    let scaled = f.label();
    f.ld(R::V0, EXP);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, normal);
    f.ld(R::V0, MAN);
    f.st(M2, R::V0);
    f.set(E2, (-1074i64) as u64);
    f.a.jmp_label(scaled);
    f.bind(normal);
    f.ld(R::V0, MAN);
    f.a.mov_imm64(R::V1, 1 << 52);
    f.a.or_reg_reg(R::V0, R::V1);
    f.st(M2, R::V0);
    f.ld(R::V0, EXP);
    f.a.mov_imm64(R::V1, 1075);
    f.a.sub_reg_reg(R::V0, R::V1);
    f.st(E2, R::V0);
    f.bind(scaled);

    // Integral values.
    let shortest = f.label();
    let negative_e2 = f.label();
    let suffix = f.label();
    f.ld(R::V0, E2);
    f.a.cmp_reg_imm32(R::V0, 0);
    f.a.jcc_label(C::Less, negative_e2);
    f.a.cmp_reg_imm32(R::V0, 11);
    f.a.jcc_label(C::GreaterEqual, shortest);
    // 0 <= e2 <= 10: m2 << e2 < 2^63.
    f.a.mov_reg_reg(R::V1, R::V0);
    f.ld(R::V0, M2);
    f.a.shl_reg_count(R::V0);
    f.a.mov_imm64(R::V1, 10_000_000_000_000_000);
    f.a.cmp_reg_reg(R::V0, R::V1);
    f.a.jcc_label(C::AboveOrEqual, shortest);
    f.a.mov_imm64(R::V11, 1);
    f.a.call_label(f.put_digits);
    f.a.jmp_label(suffix);
    // e2 < 0: integral when the low -e2 bits are zero (needs e2 > -53).
    f.bind(negative_e2);
    f.a.cmp_reg_imm32(R::V0, -53);
    f.a.jcc_label(C::LessEqual, shortest);
    f.a.mov_imm64(R::V1, 0);
    f.a.sub_reg_reg(R::V1, R::V0); // V1 = -e2
    f.ld(R::V0, M2);
    f.a.shr_reg_count(R::V0);
    f.a.mov_reg_reg(R::V9, R::V0);
    f.a.shl_reg_count(R::V0);
    f.ld(R::V8, M2);
    f.a.cmp_reg_reg(R::V0, R::V8);
    f.a.jcc_label(C::NotEqual, shortest);
    f.a.mov_reg_reg(R::V0, R::V9);
    f.a.mov_imm64(R::V11, 1);
    f.a.call_label(f.put_digits);
    f.a.jmp_label(suffix);

    f.bind(suffix);
    f.put_str(b".0");
    f.a.jmp_label(done);

    // Ryu, with Ryu's e2 = our e2 - 2.
    f.bind(shortest);
    f.ld(R::V0, E2);
    f.a.sub_reg_imm32(R::V0, 2);
    f.st(E2, R::V0);
    match precision {
        Precision::Double => f.double_interval(),
        Precision::Single => f.single_interval(),
    }
    let ready = f.label();
    let small = f.label();
    f.ld(R::V0, E2);
    f.a.cmp_reg_imm32(R::V0, 0);
    f.a.jcc_label(C::Less, small);
    // e2 >= 0: q = e10 = log10Pow2(e2) - (e2 > 3)
    f.a.mov_reg_reg(R::V9, R::V0);
    f.mul(78_913);
    f.a.shr_reg_imm8(R::V0, 18);
    let large_q_ready = f.label();
    f.a.cmp_reg_imm32(R::V9, 3);
    f.a.jcc_label(C::LessEqual, large_q_ready);
    f.a.sub_reg_imm32(R::V0, 1);
    f.bind(large_q_ready);
    f.st(Q, R::V0);
    f.st(E10, R::V0);
    f.a.mov_reg_reg(R::V8, R::V0);
    f.a.add_reg_imm32(R::V0, POW5_ENTRIES as i32);
    f.st(IDX, R::V0);
    // k = 125 + pow5bits(q) - 1; shift = q + k - e2 - 64
    f.a.mov_reg_reg(R::V0, R::V8);
    f.mul(1_217_359);
    f.a.shr_reg_imm8(R::V0, 19);
    f.a.add_reg_imm32(R::V0, POW5_BITCOUNT as i32 - 64);
    f.a.add_reg_reg(R::V0, R::V8);
    f.a.sub_reg_reg(R::V0, R::V9);
    f.st(SHIFT, R::V0);
    f.a.jmp_label(ready);
    f.bind(small);
    // ne = -e2; q = log10Pow5(ne) - (ne > 1)
    f.a.mov_imm64(R::V0, 0);
    f.ld(R::V1, E2);
    f.a.sub_reg_reg(R::V0, R::V1);
    f.a.mov_reg_reg(R::V9, R::V0); // ne
    f.mul(732_923);
    f.a.shr_reg_imm8(R::V0, 20);
    let q_ready = f.label();
    f.a.cmp_reg_imm32(R::V9, 1);
    f.a.jcc_label(C::LessEqual, q_ready);
    f.a.sub_reg_imm32(R::V0, 1);
    f.bind(q_ready);
    f.st(Q, R::V0);
    // e10 = q + e2; i = ne - q
    f.ld(R::V1, E2);
    f.a.add_reg_reg(R::V1, R::V0);
    f.st(E10, R::V1);
    f.a.sub_reg_reg(R::V9, R::V0); // i
    f.st(IDX, R::V9);
    // k = pow5bits(i) - 125 = ((i * 1217359) >> 19) + 1 - 125;
    // shift = j - 64 = q - k - 64
    f.a.mov_reg_reg(R::V0, R::V9);
    f.mul(1_217_359);
    f.a.shr_reg_imm8(R::V0, 19);
    f.a.add_reg_imm32(R::V0, 1 - POW5_BITCOUNT as i32);
    f.ld(R::V1, Q);
    f.a.sub_reg_reg(R::V1, R::V0);
    f.a.sub_reg_imm32(R::V1, 64);
    f.st(SHIFT, R::V1);
    f.bind(ready);
    // mul = table[i]
    f.ld(R::V0, IDX);
    f.a.shl_reg_imm8(R::V0, 4);
    f.ld(R::V1, TBL);
    f.a.add_reg_reg(R::V0, R::V1);
    f.a.load_ptr(R::V1, R::V0, 0);
    f.st(MUL_LO, R::V1);
    f.a.load_ptr(R::V1, R::V0, 8);
    f.st(MUL_HI, R::V1);
    // vr, vp, vm
    f.ld(R::V0, M2);
    f.a.shl_reg_imm8(R::V0, 2);
    f.mul_shift();
    f.st(VR, R::V0);
    f.bounds();

    // Drop digits while vp / 10 > vm / 10, tracking whether vm stays a
    // multiple of ten.
    f.set(LAST, 0);
    f.set(DROPPED, 0);
    let strip = f.label();
    let stripped = f.label();
    f.bind(strip);
    f.ld(R::V0, VP);
    f.div(10);
    f.a.mov_reg_reg(R::V9, R::V0);
    f.ld(R::V0, VM);
    f.div(10);
    f.a.cmp_reg_reg(R::V9, R::V0);
    f.a.jcc_label(C::Below, stripped);
    f.a.jcc_label(C::Equal, stripped);
    // V2 = vm % 10: vm_tz &= (V2 == 0)
    let vm_digit_zero = f.label();
    f.a.test_reg_reg(R::V2, R::V2);
    f.a.jcc_label(C::Equal, vm_digit_zero);
    f.set(VM_TZ, 0);
    f.bind(vm_digit_zero);
    f.drop_digit();
    f.a.jmp_label(strip);
    f.bind(stripped);
    // If vm ends in zeros that are all exact, drop those too.
    let exact_done = f.label();
    let exact_loop = f.label();
    f.ld(R::V0, VM_TZ);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, exact_done);
    f.bind(exact_loop);
    f.ld(R::V0, VM);
    f.div(10);
    f.a.test_reg_reg(R::V2, R::V2);
    f.a.jcc_label(C::NotEqual, exact_done);
    f.drop_digit();
    f.a.jmp_label(exact_loop);
    f.bind(exact_done);
    // output = vr + ((vr == vm && (!accept || !vm_tz)) || last >= 5), but of
    // two results that are equally near it is the even one.
    let round_up = f.label();
    let rounded = f.label();
    let not_up = f.label();
    f.ld(R::V0, LAST);
    f.a.cmp_reg_imm32(R::V0, 5);
    f.a.jcc_label(C::Below, not_up);
    f.a.jcc_label(C::NotEqual, round_up);
    f.ld(R::V0, DROPPED);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, round_up);
    f.ld(R::V0, VR);
    f.a.and_reg_imm32(R::V0, 1);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, round_up);
    f.ld(R::V0, M2);
    f.a.shl_reg_imm8(R::V0, 2);
    f.st(VALUE, R::V0);
    f.unless_exact(VALUE, round_up);
    f.bind(not_up);
    f.ld(R::V0, VR);
    f.ld(R::V1, VM);
    f.a.cmp_reg_reg(R::V0, R::V1);
    f.a.jcc_label(C::NotEqual, rounded);
    f.ld(R::V0, ACCEPT);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, round_up);
    f.ld(R::V0, VM_TZ);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, rounded);
    f.bind(round_up);
    f.ld(R::V0, VR);
    f.a.add_reg_imm32(R::V0, 1);
    f.st(VR, R::V0);
    f.bind(rounded);

    // The value is 0.d1d2... * 10^point, with point = digit count + e10.
    f.ld(R::V0, VR);
    f.a.mov_imm64(R::V11, 1);
    f.a.call_label(f.to_digits);
    f.ld(R::V0, NDIG);
    f.ld(R::V1, E10);
    f.a.add_reg_reg(R::V0, R::V1);
    f.st(POINT, R::V0);
    let scientific = f.label();
    let with_int_part = f.label();
    f.a.sub_reg_imm32(R::V0, 1);
    f.st(EXPONENT, R::V0);
    f.set(SCIENTIFIC, 1);
    f.ld(R::V0, EXPONENT);
    f.a.cmp_reg_imm32(R::V0, 16);
    f.a.jcc_label(C::GreaterEqual, scientific);
    f.a.cmp_reg_imm32(R::V0, -4);
    f.a.jcc_label(C::Less, scientific);
    f.set(SCIENTIFIC, 0);
    f.ld(R::V0, POINT);
    f.a.cmp_reg_imm32(R::V0, 0);
    f.a.jcc_label(C::Greater, with_int_part);
    f.put_str(b"0.");
    let zeros = f.label();
    let zeros_done = f.label();
    f.bind(zeros);
    f.ld(R::V0, POINT);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, zeros_done);
    f.a.add_reg_imm32(R::V0, 1);
    f.st(POINT, R::V0);
    f.put(b'0');
    f.a.jmp_label(zeros);
    f.bind(zeros_done);
    f.set(POINT, u64::MAX); // no point among the digits
    f.a.jmp_label(with_int_part);
    f.bind(scientific);
    f.set(POINT, 1);
    f.bind(with_int_part);
    // Digits from most significant (index NDIG - 1) down; '.' after
    // POINT of them.
    let digit_loop = f.label();
    let digits_done = f.label();
    f.set(COUNT, 0);
    f.bind(digit_loop);
    f.ld(R::V0, NDIG);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, digits_done);
    let no_point = f.label();
    f.ld(R::V0, COUNT);
    f.ld(R::V1, POINT);
    f.a.cmp_reg_reg(R::V0, R::V1);
    f.a.jcc_label(C::NotEqual, no_point);
    f.put(b'.');
    f.bind(no_point);
    f.ld(R::V0, COUNT);
    f.a.add_reg_imm32(R::V0, 1);
    f.st(COUNT, R::V0);
    f.ld(R::V0, NDIG);
    f.a.sub_reg_imm32(R::V0, 1);
    f.st(NDIG, R::V0);
    f.a.shl_reg_imm8(R::V0, 3);
    f.a.add_reg_reg(R::V0, R::V6);
    f.a.load_ptr(R::V1, R::V0, DIG);
    f.a.add_reg_imm32(R::V1, b'0' as i32);
    f.a.call_label(f.put_byte);
    f.a.jmp_label(digit_loop);
    f.bind(digits_done);
    f.ld(R::V0, SCIENTIFIC);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::Equal, done);
    let has_fraction = f.label();
    f.ld(R::V0, COUNT);
    f.a.cmp_reg_imm32(R::V0, 1);
    f.a.jcc_label(C::NotEqual, has_fraction);
    f.put_str(b".0");
    f.bind(has_fraction);
    f.put(b'e');
    let magnitude = f.label();
    f.ld(R::V0, EXPONENT);
    f.a.cmp_reg_imm32(R::V0, 0);
    f.a.jcc_label(C::GreaterEqual, magnitude);
    f.put(b'-');
    f.a.mov_imm64(R::V0, 0);
    f.ld(R::V1, EXPONENT);
    f.a.sub_reg_reg(R::V0, R::V1);
    f.bind(magnitude);
    f.a.mov_imm64(R::V11, 1);
    f.a.call_label(f.put_digits);

    f.bind(done);
    f.ld(R::V0, LEN);
    f.a.ret();

    // put_byte: append V1's low byte. Clobbers V0, V8.
    f.bind(put_byte);
    f.ld(R::V0, LEN);
    f.a.mov_reg_reg(R::V8, R::V6);
    f.a.add_reg_reg(R::V8, R::V0);
    f.a.store_byte(R::V8, OUT, R::V1);
    f.a.add_reg_imm32(R::V0, 1);
    f.st(LEN, R::V0);
    f.a.ret();

    // to_digits: V0's decimal digits into DIG, least significant first,
    // at least V11 of them (zero-padded); the count in NDIG. Clobbers V0,
    // V2, V7, V9, V10.
    f.bind(to_digits);
    f.a.mov_imm64(R::V9, 0);
    let more = f.label();
    f.bind(more);
    f.div(10);
    f.a.mov_reg_reg(R::V7, R::V9);
    f.a.shl_reg_imm8(R::V7, 3);
    f.a.add_reg_reg(R::V7, R::V6);
    f.a.store_ptr(R::V7, DIG, R::V2);
    f.a.add_reg_imm32(R::V9, 1);
    f.a.test_reg_reg(R::V0, R::V0);
    f.a.jcc_label(C::NotEqual, more);
    f.a.cmp_reg_reg(R::V9, R::V11);
    f.a.jcc_label(C::Below, more);
    f.st(NDIG, R::V9);
    f.a.ret();

    // put_digits: append V0 in decimal, at least V11 digits. Preserves
    // V11. Clobbers V0-V2, V7-V10.
    f.bind(put_digits);
    f.a.call_label(f.to_digits);
    let emit_digit = f.label();
    let emitted = f.label();
    f.bind(emit_digit);
    f.ld(R::V9, NDIG);
    f.a.test_reg_reg(R::V9, R::V9);
    f.a.jcc_label(C::Equal, emitted);
    f.a.sub_reg_imm32(R::V9, 1);
    f.st(NDIG, R::V9);
    f.a.shl_reg_imm8(R::V9, 3);
    f.a.add_reg_reg(R::V9, R::V6);
    f.a.load_ptr(R::V1, R::V9, DIG);
    f.a.add_reg_imm32(R::V1, b'0' as i32);
    f.a.call_label(f.put_byte);
    f.a.jmp_label(emit_digit);
    f.bind(emitted);
    f.a.ret();
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(table: &[u8], i: usize) -> (u64, u64) {
        let lo = u64::from_le_bytes(table[16 * i..16 * i + 8].try_into().unwrap());
        let hi = u64::from_le_bytes(table[16 * i + 8..16 * i + 16].try_into().unwrap());
        (lo, hi)
    }

    /// Spot checks against the entries Ryu's published `DOUBLE_POW5_SPLIT`
    /// table lists.
    #[test]
    fn pow5_table_matches_ryu() {
        let table = pow5_table();
        assert_eq!(table.len(), (POW5_ENTRIES + INVERSE_ENTRIES) as usize * 16);
        assert_eq!(entry(&table, 0), (0, 1152921504606846976));
        assert_eq!(entry(&table, 1), (0, 1441151880758558720));
        assert_eq!(entry(&table, 2), (0, 1801439850948198400));
        // 5^26 has 61 bits, so it sits in the high qword shifted by 64.
        assert_eq!(entry(&table, 26), (0, 5u64.pow(26)));
        // `DOUBLE_POW5_INV_SPLIT`.
        let inverse = POW5_ENTRIES as usize;
        assert_eq!(entry(&table, inverse), (1, 2305843009213693952));
        assert_eq!(
            entry(&table, inverse + 1),
            (11068046444225730970, 1844674407370955161)
        );
    }
}
