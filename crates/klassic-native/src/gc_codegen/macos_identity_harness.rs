//! G01 / completion plan step 6.2 on the Mach-O path: the identity workload
//! of `object_identity_survives_young_relocation_promotion_and_full_collection`
//! (`gc_barrier_harness_tests/roots.rs`), on the real emitted generational
//! runtime of an AArch64 Mach-O image. A record keeps its identity across a
//! Young relocation, a promotion and a full collection that moves it; a
//! three-page Old record keeps its identity across the full collection
//! that moves it as a multi-page object. Apple Silicon runs the image
//! itself; elsewhere `tools/run-macho-aarch64.py` runs it when a Python
//! with unicorn is available. The shared test helpers are emitted through
//! `FlagAsm`, the adapter the runtime itself is emitted through.
use super::super::{Cond, Emitter, Reg};
use super::FlagAsm;
use super::attach_harness::{call, report, run_image, runtime};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::gc_codegen::production::test_support::{
    Counter, HarnessLabels, counter_offset, emit_collection, emit_full_collection, emit_is_old,
    emit_object_identity, emit_promotion_age_cap, harness_labels,
};

pub(super) const MAGIC: u64 = 0x5eed_0101;
/// Root cells on the stack, relative to sp: two small records and a
/// three-page one.
const CELL_A: u32 = 0;
const CELL_B: u32 = 8;
const CELL_C: u32 = 16;
/// Observed words.
const ORIGINAL: u32 = 0;
const SAME_BYTES: u32 = 8;
const LARGE: u32 = 16;
const LARGE_ADDRESS: u32 = 24;
const YOUNG_COPY: u32 = 32;
const PROMOTED_COPY: u32 = 40;
const PROMOTED: u32 = 48;
const PROMOTED_ADDRESS: u32 = 56;
const FULL_ADDRESS: u32 = 64;
const FULL_COPY: u32 = 72;
const LARGE_FULL_ADDRESS: u32 = 80;
const LARGE_FULL_COPY: u32 = 88;
const LARGE_PAYLOAD: u32 = 96;
const FULL_COLLECTIONS: u32 = 104;
const WORDS: usize = 14;

pub(super) type Labels = HarnessLabels<super::super::Label>;

/// Allocate a record of `bytes` payload bytes, store `MAGIC` in its second
/// word and root it in the cell at `sp + cell`.
pub(super) fn rooted_record(e: &mut Emitter, l: &Labels, bytes: u64, cell: u32) {
    runtime(e, Reg::X3);
    e.asm.mov_imm64(Reg::X5, bytes); // V7: payload bytes
    e.asm.mov_imm64(Reg::X4, 2); // V6: record
    call(e, l.alloc);
    e.asm.mov_imm64(Reg::X1, MAGIC);
    e.asm.str_imm(Reg::X1, Reg::X0, 8);
    e.asm.add_reg_sp_imm(Reg::X1, cell);
    e.asm.str_imm(Reg::X0, Reg::X1, 0);
    e.asm.add_reg_sp_imm(Reg::X0, cell);
    runtime(e, Reg::X3);
    call(e, l.root_adopt);
}

/// X0 = the current address of the object rooted at `sp + cell`.
pub(super) fn load(e: &mut Emitter, l: &Labels, cell: u32) {
    runtime(e, Reg::X3);
    e.asm.add_reg_sp_imm(Reg::X0, cell);
    e.asm.ldr_imm(Reg::X0, Reg::X0, 0);
    call(e, l.root_load);
}

pub(super) fn save(e: &mut Emitter, words: super::super::DataLabel, at: u32) {
    e.asm.load_data_address(Reg::X1, words);
    e.asm.str_imm(Reg::X0, Reg::X1, at);
}

fn save_identity(e: &mut Emitter, l: &Labels, words: super::super::DataLabel, cell: u32, at: u32) {
    load(e, l, cell);
    emit_object_identity(&mut FlagAsm(&mut e.asm));
    save(e, words, at);
}

/// Small allocations until the relocation phase has finished.
pub(super) fn settle(e: &mut Emitter, l: &Labels) {
    let top = e.asm.new_label();
    e.asm.bind(top);
    runtime(e, Reg::X3);
    e.asm.mov_imm64(Reg::X5, 16);
    e.asm.mov_imm64(Reg::X4, 1);
    call(e, l.alloc);
    runtime(e, Reg::X3);
    e.asm
        .ldr_imm(Reg::X0, Reg::X3, counter_offset(Counter::PhaseOpen) as u32);
    e.asm
        .branch(top, super::super::BranchKind::CompareNonZero(Reg::X0));
}

/// Report `name=1` when the words at `a` and `b` compare by `cond`.
pub(super) fn compare(
    e: &mut Emitter,
    words: super::super::DataLabel,
    name: &str,
    a: u32,
    b: u32,
    cond: Cond,
) {
    e.asm.load_data_address(Reg::X2, words);
    e.asm.ldr_imm(Reg::X0, Reg::X2, a);
    e.asm.ldr_imm(Reg::X1, Reg::X2, b);
    e.asm.cmp_reg(Reg::X0, Reg::X1);
    e.asm.cset(Reg::X0, cond);
    report(e, name, Reg::X0);
}

/// Report `name=1` when the word at `a` equals `value`.
pub(super) fn equals(
    e: &mut Emitter,
    words: super::super::DataLabel,
    name: &str,
    a: u32,
    value: u64,
) {
    e.asm.load_data_address(Reg::X2, words);
    e.asm.ldr_imm(Reg::X0, Reg::X2, a);
    e.asm.mov_imm64(Reg::X1, value);
    e.asm.cmp_reg(Reg::X0, Reg::X1);
    e.asm.cset(Reg::X0, Cond::Eq);
    report(e, name, Reg::X0);
}

fn probe(e: &mut Emitter) {
    let rt = e.gc_gen.as_ref().expect("generational runtime");
    let l = harness_labels(&rt.labels);
    let words = e.asm.reserve_data_cells(WORDS);
    // Promote at the second flip, as the ELF/PE identity test does.
    runtime(e, Reg::X3);
    emit_promotion_age_cap(&mut FlagAsm(&mut e.asm), 1);
    e.asm.sub_sp_imm(32);
    rooted_record(e, &l, 16, CELL_A);
    rooted_record(e, &l, 16, CELL_B);
    // Allocated in Old: the full collection moves it as a multi-page object.
    rooted_record(e, &l, 3 * HEAP_PAGE_BYTES, CELL_C);
    save_identity(e, &l, words, CELL_A, ORIGINAL);
    save_identity(e, &l, words, CELL_B, SAME_BYTES);
    save_identity(e, &l, words, CELL_C, LARGE);
    load(e, &l, CELL_C);
    save(e, words, LARGE_ADDRESS);

    runtime(e, Reg::X3);
    emit_collection(&mut FlagAsm(&mut e.asm), &l);
    save_identity(e, &l, words, CELL_A, YOUNG_COPY);
    settle(e, &l);
    runtime(e, Reg::X3);
    emit_collection(&mut FlagAsm(&mut e.asm), &l);
    settle(e, &l);
    save_identity(e, &l, words, CELL_A, PROMOTED_COPY);
    load(e, &l, CELL_A);
    runtime(e, Reg::X3);
    emit_is_old(&mut FlagAsm(&mut e.asm));
    save(e, words, PROMOTED);
    load(e, &l, CELL_A);
    save(e, words, PROMOTED_ADDRESS);

    runtime(e, Reg::X3);
    emit_full_collection(&mut FlagAsm(&mut e.asm), &l);
    settle(e, &l);
    runtime(e, Reg::X3);
    e.asm.ldr_imm(
        Reg::X0,
        Reg::X3,
        counter_offset(Counter::FullCollections) as u32,
    );
    save(e, words, FULL_COLLECTIONS);
    load(e, &l, CELL_A);
    save(e, words, FULL_ADDRESS);
    save_identity(e, &l, words, CELL_A, FULL_COPY);
    load(e, &l, CELL_C);
    save(e, words, LARGE_FULL_ADDRESS);
    save_identity(e, &l, words, CELL_C, LARGE_FULL_COPY);
    load(e, &l, CELL_C);
    e.asm.ldr_imm(Reg::X0, Reg::X0, 8);
    save(e, words, LARGE_PAYLOAD);
    for _ in 0..3 {
        runtime(e, Reg::X3);
        call(e, l.root_pop);
    }
    e.asm.add_sp_imm(32);

    e.asm.load_data_address(Reg::X2, words);
    e.asm.ldr_imm(Reg::X0, Reg::X2, ORIGINAL);
    report(e, "original_nonzero", Reg::X0);
    compare(e, words, "distinct", SAME_BYTES, ORIGINAL, Cond::Ne);
    compare(e, words, "young_copy", YOUNG_COPY, ORIGINAL, Cond::Eq);
    compare(e, words, "promoted_copy", PROMOTED_COPY, ORIGINAL, Cond::Eq);
    equals(e, words, "promoted", PROMOTED, 1);
    equals(e, words, "one_full", FULL_COLLECTIONS, 1);
    compare(
        e,
        words,
        "full_moved",
        FULL_ADDRESS,
        PROMOTED_ADDRESS,
        Cond::Ne,
    );
    compare(e, words, "full_copy", FULL_COPY, ORIGINAL, Cond::Eq);
    e.asm.load_data_address(Reg::X2, words);
    e.asm.ldr_imm(Reg::X0, Reg::X2, LARGE);
    report(e, "large_nonzero", Reg::X0);
    compare(e, words, "large_distinct", LARGE, ORIGINAL, Cond::Ne);
    compare(e, words, "large_distinct_same", LARGE, SAME_BYTES, Cond::Ne);
    compare(
        e,
        words,
        "large_moved",
        LARGE_FULL_ADDRESS,
        LARGE_ADDRESS,
        Cond::Ne,
    );
    compare(
        e,
        words,
        "large_full_copy",
        LARGE_FULL_COPY,
        LARGE,
        Cond::Eq,
    );
    equals(e, words, "large_payload", LARGE_PAYLOAD, MAGIC);
}

#[test]
fn aarch64_object_identity_survives_young_relocation_promotion_and_full_collection() {
    let image = super::super::emit_macho_gc_harness(probe);
    let Some(output) = run_image(image, "identity") else {
        return;
    };
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stdout}\n{stderr}");
    let expected: String = [
        "original_nonzero",
        "distinct",
        "young_copy",
        "promoted_copy",
        "promoted",
        "one_full",
        "full_moved",
        "full_copy",
        "large_nonzero",
        "large_distinct",
        "large_distinct_same",
        "large_moved",
        "large_full_copy",
        "large_payload",
    ]
    .iter()
    .map(|name| format!("{name}=1\n"))
    .collect();
    assert_eq!(stdout, expected, "{stderr}");
}
