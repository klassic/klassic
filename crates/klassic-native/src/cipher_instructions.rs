//! AES-GCM by the instructions that processors have for it, for `std.crypto`.
//!
//! `__net("counterBlocks", state, data, blocks)` encrypts blocks of 16 bytes where they
//! are, and `__net("hashBlocks", state, data, blocks)` takes them into the sum that
//! proves that nobody changed them. `state` is a multiple of 16:
//!
//! | at | bytes | |
//! |---|---|---|
//! | 0 | 176 | the eleven round keys |
//! | 176 | 16 | the next counter, as AES takes it |
//! | 192 | 16 | the hash key, its bytes turned around and multiplied by x |
//! | 208 | 16 | the sum, its bytes turned around |
//! | 224 | 16 | the polynomial, 1 and 0xc200000000000000 |
//! | 240 | 16 | 15 down to 0: how to turn 16 bytes around |
//!
//! The sum is calculated as POLYVAL (RFC 8452, appendix A), which needs no bits
//! turned around and is reduced by two multiplications. None of the instructions
//! takes a time that depends on the data.

use crate::generator::Arm64;
use crate::machine::{BranchKind, Cond, Machine, NetCall, Reg};
use crate::x64_machine::X64;

const STATE: Reg = Reg::X0;
const DATA: Reg = Reg::X1;
const BLOCKS: Reg = Reg::X2;
const COUNTER: Reg = Reg::X3;

const COUNTER_AT: u32 = 176;
const HASH_KEY_AT: u32 = 192;
const SUM_AT: u32 = 208;
const POLYNOMIAL_AT: u32 = 224;
const TURN_AT: u32 = 240;

/// How many blocks are encrypted at once: the processor begins with the next one
/// long before it is done with the last.
const AT_ONCE: u32 = 4;

/// What the calls below are put together from.
pub(crate) trait CipherInstructions {
    /// x0 = 1 if this processor has the instructions, else 0.
    fn has_ciphers(&mut self);
    fn load_counter(&mut self);
    fn store_counter(&mut self);
    /// Encrypt the next `count` blocks, at most `AT_ONCE`.
    fn encrypt(&mut self, count: u32);
    fn begin_hash(&mut self);
    fn hash_block(&mut self);
    fn end_hash(&mut self);
}

/// Do what `call` stands for, with its arguments on top of the stack, the last one
/// uppermost. They stay there.
pub(crate) fn emit_cipher_call<M: Machine>(asm: &mut M, call: NetCall) {
    if call == NetCall::HasCiphers {
        return asm.has_ciphers();
    }
    asm.add_reg_sp_imm(Reg::X9, 0);
    asm.ldr_imm(STATE, Reg::X9, 2 * M::PUSH_STRIDE);
    asm.ldr_imm(DATA, Reg::X9, M::PUSH_STRIDE);
    asm.ldr_imm(BLOCKS, Reg::X9, 0);
    if call == NetCall::CounterBlocks {
        asm.load_counter();
        for count in [AT_ONCE, 1] {
            emit_for_blocks(asm, count, |asm| asm.encrypt(count));
        }
        asm.store_counter();
    } else {
        asm.begin_hash();
        emit_for_blocks(asm, 1, M::hash_block);
        asm.end_hash();
    }
    asm.mov_imm64(Reg::X0, 0);
}

/// `step` as long as there are `count` more blocks.
fn emit_for_blocks<M: Machine>(asm: &mut M, count: u32, step: impl Fn(&mut M)) {
    let next = asm.new_label();
    let done = asm.new_label();
    asm.bind(next);
    asm.cmp_imm(BLOCKS, count);
    asm.branch(done, BranchKind::Conditional(Cond::Lt));
    step(asm);
    asm.add_reg_imm(DATA, DATA, 16 * count);
    asm.sub_reg_imm(BLOCKS, BLOCKS, count);
    asm.branch(next, BranchKind::Unconditional);
    asm.bind(done);
}

// Only registers without a prefix occur: rax, rcx, rdx, rbx and rsi, which stand for x0
// to x4, and xmm0 to xmm5, which Windows does not expect to be kept.
const RAX: u8 = 0;
const RCX: u8 = 1;
const RBX: u8 = 3;

const PXOR: &[u8] = &[0x66, 0x0f, 0xef];
const MOVDQA: &[u8] = &[0x66, 0x0f, 0x6f];
const MOVDQU: &[u8] = &[0xf3, 0x0f, 0x6f];
const MOVDQU_STORE: &[u8] = &[0xf3, 0x0f, 0x7f];
const PSHUFB: &[u8] = &[0x66, 0x0f, 0x38, 0x00];
const PSHUFD: &[u8] = &[0x66, 0x0f, 0x70];
const PCLMULQDQ: &[u8] = &[0x66, 0x0f, 0x3a, 0x44];
const AESENC: &[u8] = &[0x66, 0x0f, 0x38, 0xdc];
const AESENCLAST: &[u8] = &[0x66, 0x0f, 0x38, 0xdd];

impl<const WINDOWS: bool> X64<WINDOWS> {
    fn vector(&mut self, operation: &[u8], to: u8, from: u8) {
        self.asm().bytes(operation);
        self.asm().modrm(to, from);
    }

    /// The same with the 16 bytes at `base + at`.
    fn vector_memory(&mut self, operation: &[u8], vector: u8, base: u8, at: u32) {
        self.asm().bytes(operation);
        self.asm().byte(0x80 | vector << 3 | base);
        self.asm().imm32(at as i32);
    }

    /// One of the four products of halves of `to` and `from`, into `to`.
    fn multiply(&mut self, to: u8, from: u8, halves: u8) {
        self.vector(PCLMULQDQ, to, from);
        self.asm().byte(halves);
    }

    /// `bswap` of a register of 32 bits
    fn turn_word(&mut self, register: u8) {
        self.asm().bytes(&[0x0f, 0xc8 + register]);
    }
}

impl<const WINDOWS: bool> CipherInstructions for X64<WINDOWS> {
    fn has_ciphers(&mut self) {
        // PCLMULQDQ, SSSE3, SSE4.1 and AES
        const NEEDED: i32 = 1 << 1 | 1 << 9 | 1 << 19 | 1 << 25;
        self.asm().bytes(&[0xb8, 1, 0, 0, 0]); // mov eax, 1
        self.asm().bytes(&[0x31, 0xc9]); // xor ecx, ecx
        self.asm().bytes(&[0x0f, 0xa2]); // cpuid
        self.asm().bytes(&[0x81, 0xe1]); // and ecx, NEEDED
        self.asm().imm32(NEEDED);
        self.asm().bytes(&[0x31, 0xc0]); // xor eax, eax
        self.asm().bytes(&[0x81, 0xf9]); // cmp ecx, NEEDED
        self.asm().imm32(NEEDED);
        self.asm().bytes(&[0x0f, 0x94, 0xc0]); // sete al
    }

    fn load_counter(&mut self) {
        self.vector_memory(MOVDQA, 4, RAX, COUNTER_AT);
        self.asm().bytes(&[0x8b, 0x98]); // mov ebx, [rax + ...]
        self.asm().imm32(COUNTER_AT as i32 + 12);
        self.turn_word(RBX);
    }

    fn store_counter(&mut self) {
        self.turn_word(RBX);
        self.asm().bytes(&[0x89, 0x98]); // mov [rax + ...], ebx
        self.asm().imm32(COUNTER_AT as i32 + 12);
    }

    fn encrypt(&mut self, count: u32) {
        for i in 0..count as u8 {
            self.vector(MOVDQA, i, 4);
            self.asm().bytes(&[0x8d, 0x73, i]); // lea esi, [rbx + i]
            self.turn_word(6);
            self.asm().bytes(&[0x66, 0x0f, 0x3a, 0x22]); // pinsrd xmm, esi, 3
            self.asm().modrm(i, 6);
            self.asm().byte(3);
            self.vector_memory(PXOR, i, RAX, 0);
        }
        self.asm().bytes(&[0x83, 0xc3, count as u8]); // add ebx, count
        for round in 1..=10 {
            let operation = if round < 10 { AESENC } else { AESENCLAST };
            for i in 0..count as u8 {
                self.vector_memory(operation, i, RAX, 16 * round);
            }
        }
        for i in 0..count {
            self.vector_memory(MOVDQU, 5, RCX, 16 * i);
            self.vector(PXOR, i as u8, 5);
            self.vector_memory(MOVDQU_STORE, i as u8, RCX, 16 * i);
        }
    }

    fn begin_hash(&mut self) {
        self.vector_memory(MOVDQA, 0, RAX, SUM_AT);
        self.vector_memory(MOVDQA, 1, RAX, HASH_KEY_AT);
        self.vector_memory(MOVDQA, 2, RAX, POLYNOMIAL_AT);
    }

    fn hash_block(&mut self) {
        self.vector_memory(MOVDQU, 5, RCX, 0);
        self.vector_memory(PSHUFB, 5, RAX, TURN_AT);
        self.vector(PXOR, 0, 5);
        // The product: xmm3 is its lower half, xmm0 its higher one, and xmm4 what
        // lies across both.
        self.vector(MOVDQA, 3, 0);
        self.multiply(3, 1, 0x00);
        self.vector(MOVDQA, 4, 0);
        self.multiply(4, 1, 0x01);
        self.vector(MOVDQA, 5, 0);
        self.multiply(5, 1, 0x10);
        self.vector(PXOR, 4, 5);
        self.multiply(0, 1, 0x11);
        self.vector(MOVDQA, 5, 4);
        self.asm().bytes(&[0x66, 0x0f, 0x73, 0xfd, 8]); // pslldq xmm5, 8
        self.asm().bytes(&[0x66, 0x0f, 0x73, 0xdc, 8]); // psrldq xmm4, 8
        self.vector(PXOR, 3, 5);
        self.vector(PXOR, 0, 4);
        for _ in 0..2 {
            self.vector(MOVDQA, 5, 2);
            self.multiply(5, 3, 0x01);
            self.vector(PSHUFD, 3, 3);
            self.asm().byte(0x4e);
            self.vector(PXOR, 3, 5);
        }
        self.vector(PXOR, 0, 3);
    }

    fn end_hash(&mut self) {
        // movdqa [rax + SUM_AT], xmm0
        self.vector_memory(&[0x66, 0x0f, 0x7f], 0, RAX, SUM_AT);
    }
}

/// Of the registers for vectors, v8 to v15 belong to the caller.
const KEYS: u32 = 16;
const COUNTER_BLOCK: u32 = 27;
const ZERO: u32 = 28;

impl Arm64 {
    fn three(&mut self, operation: u32, to: u32, left: u32, right: u32) {
        self.word(operation | right << 16 | left << 5 | to);
    }

    fn load_vector(&mut self, to: u32, base: Reg, at: u32) {
        self.word(0x3dc0_0000 | (at / 16) << 10 | (base as u32) << 5 | to);
    }

    fn store_vector(&mut self, from: u32, base: Reg, at: u32) {
        self.word(0x3d80_0000 | (at / 16) << 10 | (base as u32) << 5 | from);
    }

    fn exclusive_or(&mut self, to: u32, left: u32, right: u32) {
        self.three(0x6e20_1c00, to, left, right);
    }

    /// The upper half of `left` and the lower one of `right`: `ext` by 8 bytes.
    fn middle(&mut self, to: u32, left: u32, right: u32) {
        self.three(0x6e00_4000, to, left, right);
    }

    /// The product of the lower halves, and that of the upper ones.
    fn multiply_low(&mut self, to: u32, left: u32, right: u32) {
        self.three(0x0ee0_e000, to, left, right);
    }

    fn multiply_high(&mut self, to: u32, left: u32, right: u32) {
        self.three(0x4ee0_e000, to, left, right);
    }
}

impl CipherInstructions for Arm64 {
    fn has_ciphers(&mut self) {
        if !self.linux {
            // Every Mac with such a processor has them.
            return Machine::mov_imm64(self, Reg::X0, 1);
        }
        // Linux answers this instruction for programs since version 4.11.
        self.word(0xd538_0600); // mrs x0, id_aa64isar0_el1
        self.word(0xd344_1c00); // ubfx x0, x0, 4, 4
        self.word(0xf100_081f); // cmp x0, 2
        self.word(0x9a9f_37e0); // cset x0, hs
    }

    fn load_counter(&mut self) {
        for round in 0..=10 {
            self.load_vector(KEYS + round, STATE, 16 * round);
        }
        self.load_vector(COUNTER_BLOCK, STATE, COUNTER_AT);
        self.word(0xb940_0003 | ((COUNTER_AT + 12) / 4) << 10); // ldr w3, [x0, ...]
        self.word(0x5ac0_0863); // rev w3, w3
    }

    fn store_counter(&mut self) {
        self.word(0x5ac0_0863); // rev w3, w3
        self.word(0xb900_0003 | ((COUNTER_AT + 12) / 4) << 10); // str w3, [x0, ...]
    }

    fn encrypt(&mut self, count: u32) {
        for i in 0..count {
            self.three(0x4ea0_1c00, i, COUNTER_BLOCK, COUNTER_BLOCK); // mov
            self.word(0x1100_0064 | i << 10); // add w4, w3, i
            self.word(0x5ac0_0884); // rev w4, w4
            self.word(0x4e1c_1c80 | i); // mov v.s[3], w4
        }
        Machine::add_reg_imm(self, COUNTER, COUNTER, count);
        for round in 0..10 {
            for i in 0..count {
                self.word(0x4e28_4800 | (KEYS + round) << 5 | i); // aese
                if round < 9 {
                    self.word(0x4e28_6800 | i << 5 | i); // aesmc
                }
            }
        }
        for i in 0..count {
            self.exclusive_or(i, i, KEYS + 10);
            self.load_vector(5, DATA, 16 * i);
            self.exclusive_or(i, i, 5);
            self.store_vector(i, DATA, 16 * i);
        }
    }

    fn begin_hash(&mut self) {
        self.load_vector(0, STATE, SUM_AT);
        self.load_vector(1, STATE, HASH_KEY_AT);
        self.load_vector(2, STATE, POLYNOMIAL_AT);
        self.word(0x4e18_0442); // dup v2.2d, v2.d[1]
        self.middle(6, 1, 1);
        self.word(0x4f00_e400 | ZERO); // movi v.16b, 0
    }

    fn hash_block(&mut self) {
        self.load_vector(5, DATA, 0);
        self.word(0x4e20_08a5); // rev64 v5.16b, v5.16b
        self.middle(5, 5, 5);
        self.exclusive_or(0, 0, 5);
        // The product: v3 is its lower half, v5 its higher one, and v4 what lies
        // across both.
        self.multiply_low(3, 0, 1);
        self.multiply_low(4, 0, 6);
        self.multiply_high(7, 0, 6);
        self.multiply_high(5, 0, 1);
        self.exclusive_or(4, 4, 7);
        self.middle(7, ZERO, 4);
        self.exclusive_or(3, 3, 7);
        self.middle(7, 4, ZERO);
        self.exclusive_or(5, 5, 7);
        for _ in 0..2 {
            self.multiply_low(7, 3, 2);
            self.middle(3, 3, 3);
            self.exclusive_or(3, 3, 7);
        }
        self.exclusive_or(0, 5, 3);
    }

    fn end_hash(&mut self) {
        self.store_vector(0, STATE, SUM_AT);
    }
}
