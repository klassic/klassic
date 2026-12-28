//! Completion-plan step 2.3: the inline load fast path. The hit path of
//! each target's sequence is decoded instruction by instruction (a decoder
//! for exactly the instruction forms the emitters use: anything else fails
//! the test) and must contain no call, no locked or exclusive access and
//! no branch out of the sequence. A miss is the only way to `field_load`.
//! The store fast path (step 2.4, `gc_store_fast_tests.rs`) is checked by
//! the same decoders.
use crate::gc_codegen::production::thread_offsets;
use crate::{Assembler, DataLabel, LoadFast, LoadRecord, TextLabel};
use std::ops::Range;

/// One decoded x86 instruction of the hit path.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum X86 {
    Plain,
    /// A rel32 branch at this end offset (its displacement is a reloc).
    Branch,
    Call,
}

/// Decode the x86 instruction at `at`: its length and kind. Panics on any
/// form the fast paths do not emit, and on a lock prefix.
pub(crate) fn decode_x86(text: &[u8], at: usize) -> (usize, X86) {
    decode_x86_in(text, at, false)
}

/// `decode_x86`, also accepting `lock cmpxchg` when `locked` (the store
/// fast path's null-slot CAS, outside its hit path).
fn decode_x86_in(text: &[u8], at: usize, locked: bool) -> (usize, X86) {
    let mut i = at;
    if matches!(text[i], 0x64 | 0x65) {
        i += 1; // FS / GS segment
    }
    if locked && text[i] == 0xf0 {
        i += 1;
    }
    assert_ne!(text[i], 0xf0, "lock prefix at {at:#x}");
    let mut rex_w = false;
    if (0x40..=0x4f).contains(&text[i]) {
        rex_w = text[i] & 8 != 0;
        i += 1;
    }
    let opcode = text[i];
    i += 1;
    // ModRM operand length (32/64-bit addressing).
    let modrm = |i: usize| -> usize {
        let m = text[i];
        let (mode, rm) = (m >> 6, m & 7);
        let mut len = 1;
        let mut base = rm;
        if mode != 3 && rm == 4 {
            base = text[i + 1] & 7;
            len += 1;
        }
        len + match mode {
            0 if base == 5 => 4,
            0 => 0,
            1 => 1,
            2 => 4,
            _ => 0,
        }
    };
    let kind = match opcode {
        // test, add, sub, mov load, mov store, or (both directions), lea
        0x85 | 0x03 | 0x2b | 0x8b | 0x89 | 0x09 | 0x0b | 0x8d => {
            i += modrm(i);
            X86::Plain
        }
        0x01 => {
            assert_eq!(text[i] >> 6, 3, "only register add at {at:#x}");
            i += modrm(i);
            X86::Plain
        }
        0xc1 => {
            assert!(
                matches!((text[i] >> 3) & 7, 4 | 5),
                "only shl/shr imm8 at {at:#x}"
            );
            i += modrm(i) + 1;
            X86::Plain
        }
        0x81 => {
            assert!(
                matches!((text[i] >> 3) & 7, 0 | 4 | 7),
                "only add/and/cmp imm32 at {at:#x}"
            );
            i += modrm(i) + 4;
            X86::Plain
        }
        0x83 => {
            assert_eq!((text[i] >> 3) & 7, 5, "only sub imm8 at {at:#x}");
            i += modrm(i) + 1;
            X86::Plain
        }
        0x50..=0x5f | 0xc3 => X86::Plain,
        0xb8..=0xbf => {
            i += if rex_w { 8 } else { 4 };
            X86::Plain
        }
        0x0f if locked && text[i] == 0xb1 => {
            i += 1 + modrm(i + 1);
            X86::Plain
        }
        0x0f if text[i] == 0xba => {
            assert_eq!((text[i + 1] >> 3) & 7, 4, "only bt imm8 at {at:#x}");
            i += 1 + modrm(i + 1) + 1;
            X86::Plain
        }
        0x0f if (0x80..=0x8f).contains(&text[i]) => {
            i += 5;
            X86::Branch
        }
        0xe9 => {
            i += 4;
            X86::Branch
        }
        0xe8 => {
            i += 4;
            X86::Call
        }
        other => panic!("unexpected opcode {other:#x} at {at:#x}"),
    };
    (i - at, kind)
}

/// Emit the x86 sequence for `record` and check its hit path.
fn check_x86(record: LoadRecord, verify: bool) {
    let o = thread_offsets();
    let mut asm = Assembler::new();
    let field_load = asm.create_text_label();
    let check = asm.create_text_label();
    let fast = LoadFast {
        record,
        load_bad: o.load_bad,
        heap_base: o.heap_base,
        threads: o.threads,
        field_load,
        check: verify.then_some(check),
    };
    let hit = asm.emit_field_load_fast(&fast);
    check_x86_hit(
        &asm,
        hit,
        field_load,
        verify.then_some(check),
        &format!("{record:?}"),
    );
}

/// Check the hit path `start..end` of the x86 sequence that ends the text:
/// every branch stays in the sequence, the only call is `check`, and the
/// miss path (the rest) calls `slow`. Returns the decoded hit path.
pub(crate) fn check_x86_hit(
    asm: &Assembler,
    Range { start, end }: Range<usize>,
    slow_label: TextLabel,
    check: Option<TextLabel>,
    record: &str,
) -> Vec<(usize, usize, X86)> {
    let sequence_end = asm.text.len();
    let bound = |label: TextLabel| asm.text_labels[label.place()];
    let target = |pos: usize| {
        let reloc = asm
            .relocs
            .iter()
            .find(|reloc| reloc.pos == pos)
            .unwrap_or_else(|| panic!("no relocation at {pos:#x}"));
        match reloc.target {
            crate::RelocTarget::Text(label) => label,
            _ => panic!("branch at {pos:#x} leaves the text"),
        }
    };
    let mut at = start;
    let mut calls = Vec::new();
    let mut decoded = Vec::new();
    while at < end {
        let (len, kind) = decode_x86(&asm.text, at);
        match kind {
            X86::Plain => {}
            X86::Branch => {
                // Every branch stays inside the emitted sequence.
                let label = target(at + len - 4);
                let to = bound(label).expect("branch target bound");
                assert!(
                    (start..=sequence_end).contains(&to),
                    "{record}: branch at {at:#x} to {to:#x}"
                );
            }
            X86::Call => calls.push(target(at + len - 4)),
        }
        decoded.push((at, len, kind));
        at += len;
    }
    assert_eq!(at, end, "{record}: decoding ends at the hit path's end");
    match check {
        Some(check) => assert_eq!(calls, [check], "{record}: only the verify hook"),
        None => assert!(calls.is_empty(), "{record}: a call on the hit path"),
    }
    // The miss path goes to the slow path.
    let mut at = end;
    let mut slow = false;
    while at < sequence_end {
        let (len, kind) = decode_x86_in(&asm.text, at, true);
        if kind == X86::Call {
            assert_eq!(target(at + len - 4), slow_label);
        }
        slow |= kind != X86::Plain && target(at + len - 4) == slow_label;
        at += len;
    }
    assert!(slow, "{record}: the miss path calls the slow path");
    decoded
}

#[test]
fn load_fast_path_has_no_call_or_lock_on_hit() {
    for verify in [false, true] {
        check_x86(LoadRecord::Fs, verify);
        check_x86(LoadRecord::WindowsTeb(DataLabel(0)), verify);
        check_x86(LoadRecord::Runtime(DataLabel(0)), verify);
    }
    // Linux: the mask test and the decode are FS-relative, no register.
    let o = thread_offsets();
    let mut asm = Assembler::new();
    let field_load = asm.create_text_label();
    asm.emit_field_load_fast(&LoadFast {
        record: LoadRecord::Fs,
        load_bad: o.load_bad,
        heap_base: o.heap_base,
        threads: o.threads,
        field_load,
        check: None,
    });
    let mut expected = vec![0x64, 0x48, 0x85, 0x04, 0x25];
    expected.extend_from_slice(&o.load_bad.to_le_bytes());
    assert_eq!(
        asm.text[..expected.len()],
        expected[..],
        "test rax, fs:[..]"
    );

    for verify in [false, true] {
        check_arm(o.load_bad as u32, o.heap_base as u32, verify);
    }
}

/// Check the AArch64 sequence's hit path.
fn check_arm(load_bad: u32, heap_base: u32, verify: bool) {
    let (code, hit, slow_at, check_at) =
        crate::generator::gc_load_fast_test_code(load_bad, heap_base, verify);
    let (loads, stores) = check_arm_hit(&code, hit, slow_at, check_at, verify);
    // The field, the mask and the heap base.
    assert_eq!(loads, 3, "{verify}");
    assert_eq!(stores, 0, "{verify}");
}

/// Check an AArch64 fast-path fixture (the sequence, a `ret`, then the
/// slow and check targets): no exclusive or LSE access, no `svc`/`blr`,
/// branches stay in the sequence, the only call on the hit path is the
/// check, and the miss calls the slow target once. Returns the hit path's
/// `ldr`/`str` (unsigned offset) counts, frame and spill pushes excluded.
pub(crate) fn check_arm_hit(
    code: &[u8],
    hit: Range<usize>,
    slow_at: usize,
    check_at: usize,
    verify: bool,
) -> (usize, usize) {
    let word = |at: usize| u32::from_le_bytes(code[at..at + 4].try_into().unwrap());
    let sequence_end = slow_at - 4; // the trailing `ret` of the fixture
    let mut calls = Vec::new();
    let mut loads = 0;
    let mut stores = 0;
    for at in hit.clone().step_by(4) {
        let w = word(at);
        let target = |imm_bits: u32, shift: u32| {
            let raw = (w >> shift) & ((1 << imm_bits) - 1);
            let signed = ((raw << (32 - imm_bits)) as i32) >> (32 - imm_bits);
            (at as i64 + i64::from(signed) * 4) as usize
        };
        // Load/store exclusive, LSE atomics and system calls never appear.
        assert_ne!(w & 0x3f00_0000, 0x0800_0000, "exclusive at {at:#x}");
        assert_ne!(w & 0x3b20_0c00, 0x3820_0000, "LSE atomic at {at:#x}");
        assert_ne!(w & 0xffe0_001f, 0xd400_0001, "svc at {at:#x}");
        assert_ne!(w & 0xffff_fc1f, 0xd63f_0000, "blr at {at:#x}");
        if w & 0xfc00_0000 == 0x9400_0000 {
            calls.push(target(26, 0));
        } else if w & 0xfc00_0000 == 0x1400_0000 {
            let to = target(26, 0);
            assert!((hit.start..=sequence_end).contains(&to), "b at {at:#x}");
        } else if w & 0xff00_0010 == 0x5400_0000 || w & 0x7e00_0000 == 0x3400_0000 {
            let to = target(19, 5);
            assert!(
                (hit.start..=sequence_end).contains(&to),
                "branch at {at:#x}"
            );
        }
        if w & 0xffc0_0000 == 0xf940_0000 {
            loads += 1;
        }
        if w & 0xffc0_0000 == 0xf900_0000 {
            stores += 1;
        }
    }
    if verify {
        assert_eq!(calls, [check_at]);
    } else {
        assert!(calls.is_empty(), "a call on the hit path");
    }
    // Only the miss goes to the slow path, by a call or a jump.
    let misses = (hit.end..sequence_end).step_by(4).filter(|&at| {
        let signed = ((word(at) << 6) as i32) >> 6;
        word(at) & 0x7c00_0000 == 0x1400_0000 && at as i64 + i64::from(signed) * 4 == slow_at as i64
    });
    assert_eq!(misses.count(), 1);
    (loads, stores)
}
