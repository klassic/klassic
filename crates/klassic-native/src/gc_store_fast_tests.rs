//! Completion-plan step 2.4: the inline store fast path. As for the load
//! fast path (`gc_load_fast_tests.rs`, whose decoders this reuses), each
//! target's hit path is decoded instruction by instruction and must hold
//! no call (except the `--gc-verify` check), no locked or exclusive
//! access and no branch out of the sequence; a miss is the only way to
//! `field_store`. The hit path writes memory exactly once: the slot.
use crate::gc_codegen::production::{HeapGeometry, thread_offsets};
use crate::gc_load_fast_tests::{X86, check_arm_hit, check_x86_hit};
use crate::{Assembler, DataLabel, LoadRecord, StoreFast};

/// Emit the x86 sequence for `record` and check its hit path.
fn check_x86(record: LoadRecord, verify: bool) {
    let o = thread_offsets();
    let mut asm = Assembler::new();
    let field_store = asm.create_text_label();
    let check = asm.create_text_label();
    let fast = StoreFast {
        record,
        store_bad: o.store_bad,
        heap_base: o.heap_base,
        page_metadata: o.page_metadata,
        field_color: o.field_color,
        threads: o.threads,
        heap_end: HeapGeometry::default().heap_bytes as i32,
        field_store,
        check: verify.then_some(check),
        fresh: false,
    };
    let hit = asm.emit_field_store_fast(&fast);
    let decoded = check_x86_hit(
        &asm,
        hit,
        field_store,
        verify.then_some(check),
        &format!("store {record:?}"),
    );
    // `mov [base + disp32], reg` (0x89 with a memory operand) is the only
    // memory write besides the register saves, and it writes the slot
    // (base rdi).
    let writes: Vec<_> = decoded
        .iter()
        .filter(|(_, _, kind)| *kind == X86::Plain)
        .filter_map(|&(at, _, _)| {
            let (opcode, modrm) = opcode(&asm.text, at)?;
            (opcode == 0x89 && modrm >> 6 != 3).then_some(modrm)
        })
        .collect();
    assert_eq!(writes.len(), 1, "store {record:?}: {writes:x?}");
    assert_eq!(writes[0] & 7, 7, "store {record:?}: the slot [rdi]");
}

/// The opcode and ModRM bytes of the instruction at `at` (after FS/GS and
/// REX prefixes), or None for a one-byte push/pop.
fn opcode(text: &[u8], at: usize) -> Option<(u8, u8)> {
    let mut i = at;
    if matches!(text[i], 0x64 | 0x65) {
        i += 1;
    }
    if (0x40..=0x4f).contains(&text[i]) {
        i += 1;
    }
    (!(0x50..=0x5f).contains(&text[i])).then(|| (text[i], text[i + 1]))
}

#[test]
fn store_fast_path_has_no_call_or_lock_on_hit() {
    for verify in [false, true] {
        check_x86(LoadRecord::Fs, verify);
        check_x86(LoadRecord::WindowsTeb(DataLabel(0)), verify);
        check_x86(LoadRecord::Runtime(DataLabel(0)), verify);
    }
    // Linux: the mask test is FS-relative, right after the old word's load.
    let o = thread_offsets();
    let mut asm = Assembler::new();
    let field_store = asm.create_text_label();
    asm.emit_field_store_fast(&StoreFast {
        record: LoadRecord::Fs,
        store_bad: o.store_bad,
        heap_base: o.heap_base,
        page_metadata: o.page_metadata,
        field_color: o.field_color,
        threads: o.threads,
        heap_end: HeapGeometry::default().heap_bytes as i32,
        field_store,
        check: None,
        fresh: false,
    });
    // Save scratch registers, read the old word, then test its mask.
    let mut expected = vec![0x50, 0x51, 0x52, 0x48, 0x8b, 0x87, 0, 0, 0, 0];
    expected.extend_from_slice(&[0x64, 0x48, 0x85, 0x04, 0x25]);
    expected.extend_from_slice(&o.store_bad.to_le_bytes());
    assert_eq!(asm.text[..expected.len()], expected[..]);

    let geometry = HeapGeometry::default();
    let pages = (geometry.heap_bytes / crate::gc_abi::HEAP_PAGE_BYTES - 1) as u32;
    for verify in [false, true] {
        let (code, hit, slow_at, check_at) = crate::generator::gc_store_fast_test_code(
            o.store_bad as u32,
            o.heap_base as u32,
            o.field_color as u32,
            o.page_metadata as u32,
            pages,
            verify,
        );
        let (loads, stores) = check_arm_hit(&code, hit, slow_at, check_at, verify);
        // The old word, the mask, the page table base, and the heap base
        // twice. The indexed generation load is a separate encoding.
        assert_eq!((loads, stores), (5, 1), "{verify}");
    }
}
