//! G14 / completion plan step 6.1 on the Mach-O path: the weak table grows
//! past its first 4096-entry chunk through the Mach-O mapping leaf, and
//! handles in both chunks keep a live referent or lose a dead one across
//! relocation, as `the_weak_table_grows_by_chunks_and_reports_full_at_its_bound`
//! checks on ELF and PE. Apple Silicon runs the image itself; elsewhere
//! `tools/run-macho-aarch64.py` runs it when a Python with unicorn is
//! available.
use super::super::{BranchKind, Cond, Emitter, Reg};
use super::FlagAsm;
use super::attach_harness::{call, run_image, runtime};
use super::identity_harness::{Labels, MAGIC, compare, equals, load, rooted_record, save, settle};
use crate::gc_codegen::production::test_support::{
    Counter, counter_offset, emit_collection, harness_labels,
};

const CHUNK: u64 = 4096;
const CELL_A: u32 = 0;
/// Observed words.
const DEAD_FIRST: u32 = 0;
const DEAD_LATE: u32 = 8;
const LATE: u32 = 16;
const LEFT: u32 = 24;
const CAPACITY: u32 = 32;
const LATE_INDEX: u32 = 40;
const LATE_ALIVE: u32 = 48;
const DEAD_FIRST_ALIVE: u32 = 56;
const DEAD_LATE_ALIVE: u32 = 64;
const LATE_GET: u32 = 72;
const A_NOW: u32 = 80;
const PAYLOAD: u32 = 88;
const WORDS: usize = 12;

/// A handle to an unrooted record, kept at `at`.
fn dead_handle(e: &mut Emitter, l: &Labels, words: super::super::DataLabel, at: u32) {
    runtime(e, Reg::X3);
    e.asm.mov_imm64(Reg::X5, 16);
    e.asm.mov_imm64(Reg::X4, 2);
    call(e, l.alloc);
    runtime(e, Reg::X3);
    call(e, l.weak_new);
    save(e, words, at);
}

/// X0 = `weak_alive` of the handle at `at`.
fn alive(e: &mut Emitter, l: &Labels, words: super::super::DataLabel, at: u32) {
    e.asm.load_data_address(Reg::X1, words);
    e.asm.ldr_imm(Reg::X0, Reg::X1, at);
    runtime(e, Reg::X3);
    call(e, l.weak_alive);
}

fn probe(e: &mut Emitter) {
    let rt = e.gc_gen.as_ref().expect("generational runtime");
    let l = harness_labels(&rt.labels);
    let words = e.asm.reserve_data_cells(WORDS);
    e.asm.sub_sp_imm(16);
    rooted_record(e, &l, 16, CELL_A);
    dead_handle(e, &l, words, DEAD_FIRST);
    // CHUNK + 10 handles to the rooted record: the last lies in the
    // second chunk.
    e.asm.mov_imm64(Reg::X0, CHUNK + 10);
    save(e, words, LEFT);
    let top = e.asm.new_label();
    e.asm.bind(top);
    load(e, &l, CELL_A);
    runtime(e, Reg::X3);
    call(e, l.weak_new);
    save(e, words, LATE);
    e.asm.load_data_address(Reg::X1, words);
    e.asm.ldr_imm(Reg::X0, Reg::X1, LEFT);
    e.asm.sub_reg_imm(Reg::X0, Reg::X0, 1);
    e.asm.str_imm(Reg::X0, Reg::X1, LEFT);
    e.asm.branch(top, BranchKind::CompareNonZero(Reg::X0));
    runtime(e, Reg::X3);
    e.asm.ldr_imm(
        Reg::X0,
        Reg::X3,
        counter_offset(Counter::WeakCapacity) as u32,
    );
    save(e, words, CAPACITY);
    // The handle's low 32 bits are its index.
    e.asm.load_data_address(Reg::X1, words);
    e.asm.ldr_imm32(Reg::X0, Reg::X1, LATE);
    save(e, words, LATE_INDEX);
    dead_handle(e, &l, words, DEAD_LATE);
    for _ in 0..2 {
        runtime(e, Reg::X3);
        emit_collection(&mut FlagAsm(&mut e.asm), &l);
        settle(e, &l);
    }
    alive(e, &l, words, LATE);
    save(e, words, LATE_ALIVE);
    alive(e, &l, words, DEAD_FIRST);
    save(e, words, DEAD_FIRST_ALIVE);
    alive(e, &l, words, DEAD_LATE);
    save(e, words, DEAD_LATE_ALIVE);
    e.asm.load_data_address(Reg::X1, words);
    e.asm.ldr_imm(Reg::X0, Reg::X1, LATE);
    runtime(e, Reg::X3);
    call(e, l.weak_get);
    save(e, words, LATE_GET);
    load(e, &l, CELL_A);
    save(e, words, A_NOW);
    load(e, &l, CELL_A);
    e.asm.ldr_imm(Reg::X0, Reg::X0, 8);
    save(e, words, PAYLOAD);
    runtime(e, Reg::X3);
    call(e, l.root_pop);
    e.asm.add_sp_imm(16);

    equals(e, words, "two_chunks", CAPACITY, 2 * CHUNK);
    equals(e, words, "late_index", LATE_INDEX, CHUNK + 10);
    equals(e, words, "late_alive", LATE_ALIVE, 1);
    equals(e, words, "dead_first_cleared", DEAD_FIRST_ALIVE, 0);
    equals(e, words, "dead_late_cleared", DEAD_LATE_ALIVE, 0);
    compare(e, words, "late_get_is_root", LATE_GET, A_NOW, Cond::Eq);
    equals(e, words, "payload", PAYLOAD, MAGIC);
}

#[test]
fn aarch64_weak_table_grows_by_chunks_and_clears_dead_referents() {
    let image = super::super::emit_macho_gc_harness(probe);
    let Some(output) = run_image(image, "weak") else {
        return;
    };
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stdout}\n{stderr}");
    let expected: String = [
        "two_chunks",
        "late_index",
        "late_alive",
        "dead_first_cleared",
        "dead_late_cleared",
        "late_get_is_root",
        "payload",
    ]
    .iter()
    .map(|name| format!("{name}=1\n"))
    .collect();
    assert_eq!(stdout, expected, "{stderr}");
}
