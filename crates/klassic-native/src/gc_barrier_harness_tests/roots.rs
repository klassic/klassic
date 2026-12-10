//! G08 on the real emitted runtime: frame roots are processed outside the
//! pauses. The relocation pause leaves the RootCells alone (the relocation
//! scan and the root load barrier move their referents), and the mark-start
//! pause only records which cells are live (the marker visits them, and a
//! cell that loses a reference before that marks it first).
use super::{H, Src, run, run_with_geometry};
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_director_averages, emit_full_collection, emit_is_old,
    emit_object_identity, emit_promotion_age_cap, emit_scan_budget,
    emit_unpublished_promotion_probe, emit_young_survived_age_one,
};
use crate::portable_asm::PortableAsm;
use crate::{NativeCodeGenerator, Reg};

const A: u32 = 0;
const B: u32 = 1;
const C: u32 = 2;
const A_RAW: u32 = 3;
const B_RAW: u32 = 4;
const C_RAW: u32 = 5;
const MAGIC_A: u64 = 0x1a1a;

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn relocation_resumes_inside_a_large_object() {
    fn probe(g: &mut NativeCodeGenerator, mode: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 8192, A);
        h.alloc(2, 16, B);
        h.set_scalar(Src::Raw(B), 1, MAGIC_A);
        h.store(Src::Raw(A), 1000, Src::Raw(B), true);
        h.root(A);
        if mode == 2 {
            h.gc_until(1);
            h.settle();
            h.load_address(Src::Root(A), 1000);
            h.keep(B);
        }
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, 2); // one frame root and the start of its object
        h.g.call_label(if mode == 1 {
            h.l.worker_cheney
        } else {
            h.l.cheney
        });
        h.g.call_label(h.l.unlock);
        h.report("source", |h| h.value(Src::Raw(B)));
        h.report("field_after_quantum", |h| {
            h.load_address(Src::Root(A), 1000)
        });
        h.settle();
        h.report("field_after_finish", |h| h.load_address(Src::Root(A), 1000));
        h.report("holder_is_old", |h| h.is_old(Src::Root(A)));
        h.report("payload", |h| h.deref_field(Src::Root(A), 1000, 1));
    }
    for mode in 0..3 {
        let output = run(probe, mode, false);
        assert_eq!(output.get("field_after_quantum"), output.get("source"));
        assert_ne!(output.get("field_after_finish"), output.get("source"));
        assert_eq!(output.get("holder_is_old"), i64::from(mode == 2));
        assert_eq!(output.get("payload"), MAGIC_A as i64);
    }
}

/// Step 5.1: the promotion age follows the survivors of the phase before
/// each Young flip. With few survivors a record stays Young up to age 4;
/// once the survivors of age one alone (a phase shift, set directly)
/// would fill the to-space reserve, the next flip promotes from age one.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn tenuring_age_follows_survival_rate() {
    fn probe(g: &mut NativeCodeGenerator, shift: u64) {
        let mut h = H::begin(g);
        emit_promotion_age_cap(h.g, 4);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.gc_until(1);
        h.settle();
        h.report_counter("survived_one", Counter::YoungSurvivedAgeOne);
        h.gc_until(2);
        h.settle();
        h.report_counter("age_two", Counter::PromotionAge);
        h.report("old_after_two", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        if shift != 0 {
            emit_young_survived_age_one(h.g);
        }
        h.gc_until(3);
        h.settle();
        h.report_counter("age_three", Counter::PromotionAge);
        h.report("old_after_three", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.gc_until(5);
        h.settle();
        h.report("old_after_five", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    let steady = run(probe, 0, false);
    let text = steady.text();
    assert!(steady.get("survived_one") > 0, "{text}");
    assert_eq!(steady.get("age_two"), 4, "{text}");
    assert_eq!(steady.get("old_after_two"), 0, "{text}");
    assert_eq!(steady.get("age_three"), 4, "{text}");
    assert_eq!(steady.get("old_after_three"), 0, "{text}");
    assert_eq!(steady.get("old_after_five"), 1, "{text}");
    assert_eq!(steady.get("payload"), MAGIC_A as i64, "{text}");
    let shifted = run(probe, 1, false);
    let text = shifted.text();
    assert_eq!(shifted.get("age_three"), 1, "{text}");
    assert_eq!(shifted.get("old_after_three"), 1, "{text}");
    assert_eq!(shifted.get("payload"), MAGIC_A as i64, "{text}");
}

/// Step 5.2: a phase opens predicted late when the average phase outlasts
/// the average time to exhaustion, and the prediction ends with the phase.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn the_director_predicts_a_phase_late_when_phases_outlast_exhaustion() {
    fn probe(g: &mut NativeCodeGenerator, late: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        // A first opening, so the next request measures an interval.
        h.gc_until(1);
        h.settle();
        if late != 0 {
            // Phases of a minute: no measured interval is that long.
            emit_director_averages(h.g, 0, 60_000_000_000);
        }
        h.gc_until(2);
        h.report_counter("late_open", Counter::DirectorLate);
        h.report_counter("late_phases", Counter::DirectorLatePhases);
        h.settle();
        h.report_counter("late_closed", Counter::DirectorLate);
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    for late in [0, 1] {
        let output = run(probe, late, false);
        let text = output.text();
        assert_eq!(output.get("late_open"), late as i64, "{text}");
        assert_eq!(output.get("late_phases"), late as i64, "{text}");
        assert_eq!(output.get("late_closed"), 0, "{text}");
        assert_eq!(output.get("payload"), MAGIC_A as i64, "{text}");
    }
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn helpers_scale_with_backlog_and_park_when_idle() {
    // The scanners past the first claim only while the director is
    // engaged: two phases in a row predicted late engage it, and a phase
    // predicted on time parks them again.
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.gc_until(1);
        h.settle();
        emit_director_averages(h.g, 0, 60_000_000_000);
        h.gc_until(2);
        h.report_counter("first_late", Counter::DirectorEngaged);
        h.settle();
        emit_director_averages(h.g, 0, 60_000_000_000);
        h.gc_until(3);
        h.report_counter("second_late", Counter::DirectorEngaged);
        h.settle();
        emit_director_averages(h.g, 60_000_000_000, 1);
        h.gc_until(4);
        h.report_counter("on_time", Counter::DirectorEngaged);
        h.settle();
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    let output = run(probe, 0, false);
    let text = output.text();
    assert_eq!(output.get("first_late"), 0, "{text}");
    assert_eq!(output.get("second_late"), 1, "{text}");
    assert_eq!(output.get("on_time"), 0, "{text}");
    assert_eq!(output.get("payload"), MAGIC_A as i64, "{text}");
}

#[test]
fn the_weak_table_grows_by_chunks_and_reports_full_at_its_bound() {
    use crate::portable_asm::Reg as R;
    const CHUNK: u64 = 4096;
    const CHUNKS: u64 = 64;
    const DEAD_FIRST: u32 = 10;
    const DEAD_LATE: u32 = 11;
    const LATE: u32 = 12;

    fn dead_handle(h: &mut H<'_>, slot: u32) {
        h.alloc(2, 16, C);
        h.value(Src::Raw(C));
        h.g.call_label(h.l.weak_new);
        h.keep(slot);
    }

    fn report_alive(h: &mut H<'_>, name: &str, slot: u32) {
        h.report(name, |h| {
            h.value(Src::Raw(slot));
            h.g.call_label(h.l.weak_alive);
        });
    }

    // Mode 0: past the first chunk, handles in both chunks keep or lose
    // their referents across relocation. Mode 1: the table fills every
    // chunk and then reports itself full.
    fn probe(g: &mut NativeCodeGenerator, mode: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        dead_handle(&mut h, DEAD_FIRST);
        let handles = if mode == 0 {
            CHUNK + 10
        } else {
            CHUNK * CHUNKS - 1
        };
        h.repeat(handles, |h| {
            h.value(Src::Root(A));
            h.g.call_label(h.l.weak_new);
            h.keep(LATE);
        });
        h.report_counter("capacity", Counter::WeakCapacity);
        h.report("late_index", |h| {
            h.value(Src::Raw(LATE));
            h.g.shl_reg_imm8(R::V0, 32);
            h.g.shr_reg_imm8(R::V0, 32);
        });
        if mode == 1 {
            h.report("over_bound", |h| {
                h.value(Src::Root(A));
                h.g.call_label(h.l.weak_new);
            });
            h.report_counter("capacity_at_bound", Counter::WeakCapacity);
            report_alive(&mut h, "last_alive", LATE);
            return;
        }
        dead_handle(&mut h, DEAD_LATE);
        h.gc_until(1);
        h.settle();
        h.gc_until(2);
        h.settle();
        report_alive(&mut h, "late_alive", LATE);
        report_alive(&mut h, "dead_first_alive", DEAD_FIRST);
        report_alive(&mut h, "dead_late_alive", DEAD_LATE);
        h.report("late_get_is_root", |h| {
            h.value(Src::Raw(LATE));
            h.g.call_label(h.l.weak_get);
            h.keep(B_RAW);
            h.value(Src::Root(A));
            h.g.mov_reg_reg(R::V1, R::V0);
            h.value(Src::Raw(B_RAW));
            h.g.cmp_reg_reg(R::V0, R::V1);
            h.g.mov_imm64(R::V0, 0);
            let differ = h.g.create_text_label();
            h.g.jcc_label(crate::portable_asm::Condition::NotEqual, differ);
            h.g.mov_imm64(R::V0, 1);
            h.g.bind_text_label(differ);
        });
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    let output = run(probe, 0, false);
    let text = output.text();
    assert_eq!(output.get("capacity"), 2 * CHUNK as i64, "{text}");
    assert_eq!(output.get("late_index"), CHUNK as i64 + 10, "{text}");
    assert_eq!(output.get("late_alive"), 1, "{text}");
    assert_eq!(output.get("dead_first_alive"), 0, "{text}");
    assert_eq!(output.get("dead_late_alive"), 0, "{text}");
    assert_eq!(output.get("late_get_is_root"), 1, "{text}");
    assert_eq!(output.get("payload"), MAGIC_A as i64, "{text}");

    let output = run(probe, 1, false);
    let text = output.text();
    assert_eq!(output.get("capacity"), (CHUNK * CHUNKS) as i64, "{text}");
    assert_eq!(
        output.get("late_index"),
        (CHUNK * CHUNKS - 1) as i64,
        "{text}"
    );
    assert_eq!(output.get("over_bound"), -1, "{text}");
    assert_eq!(
        output.get("capacity_at_bound"),
        (CHUNK * CHUNKS) as i64,
        "{text}"
    );
    assert_eq!(output.get("last_alive"), 1, "{text}");
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn admission_control_reports_live_set_beyond_the_bound() {
    use crate::gc_codegen::production::HeapGeometry;

    // A page-sized record, allocated in Old and marked: its bytes are the live set the
    // completed Old page walk measures.
    // `rate` 1: two collection requests instead, the second measuring
    // the time to exhaustion since the first phase opened.
    fn probe(g: &mut NativeCodeGenerator, rate: u64) {
        let mut h = H::begin(g);
        rooted_record_of(&mut h, crate::gc_abi::HEAP_PAGE_BYTES, A, A_RAW, MAGIC_A);
        if rate == 0 {
            h.mark_start();
            h.drain_marks();
            emit_collection(h.g, &h.l);
            h.settle();
            h.g.call_label(h.l.reclaim_all);
        } else {
            h.gc_until(1);
            h.settle();
            h.gc_until(2);
            h.settle();
        }
        h.report_counter("violations", Counter::AssumptionViolations);
        h.report_counter("live_bytes", Counter::AssumptionLiveBytes);
        h.report_counter("exhaustion_ns", Counter::AssumptionExhaustionNs);
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    let geometry = |live, rate| {
        HeapGeometry::default()
            .with_assumptions(live, rate)
            .expect("valid assumptions")
    };
    // A one-byte live bound: the walk reports the record's bytes.
    let output = run_with_geometry(probe, 0, geometry(1, 0));
    let text = output.text();
    assert!(output.get("violations") >= 1, "{text}");
    assert!(output.get("live_bytes") > 1, "{text}");
    assert_eq!(output.get("exhaustion_ns"), 0, "{text}");
    assert_eq!(output.get("payload"), MAGIC_A as i64, "{text}");
    // The largest bound the heap admits is not exceeded.
    let output = run_with_geometry(
        probe,
        0,
        geometry(HeapGeometry::default().max_live_bound(), 0),
    );
    let text = output.text();
    assert_eq!(output.get("violations"), 0, "{text}");
    assert_eq!(output.get("live_bytes"), 0, "{text}");
    // One byte per second: every measured time to exhaustion is too short.
    let output = run_with_geometry(probe, 1, geometry(0, 1));
    let text = output.text();
    assert!(output.get("violations") >= 1, "{text}");
    assert!(output.get("exhaustion_ns") > 0, "{text}");
    assert_eq!(output.get("live_bytes"), 0, "{text}");
}

#[test]
fn object_identity_survives_young_relocation_promotion_and_full_collection() {
    fn report_id(h: &mut H<'_>, name: &str, slot: u32) {
        h.report(name, |h| {
            h.value(Src::Root(slot));
            emit_object_identity(h.g);
        });
    }

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        rooted_record(&mut h, B, B_RAW, MAGIC_A);
        // A record of three pages, allocated in Old: the full collection
        // moves it as a multi-page object.
        rooted_record_of(
            &mut h,
            3 * crate::gc_abi::HEAP_PAGE_BYTES,
            C,
            C_RAW,
            MAGIC_A,
        );
        report_id(&mut h, "original", A);
        report_id(&mut h, "same_bytes", B);
        report_id(&mut h, "large_original", C);
        h.report("large_address", |h| h.value(Src::Root(C)));
        h.gc_until(1);
        report_id(&mut h, "young_copy", A);
        h.gc_until(2);
        h.settle();
        report_id(&mut h, "promoted_copy", A);
        h.report("promoted", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.report("promoted_address", |h| h.value(Src::Root(A)));
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report_counter("full_collections", Counter::FullCollections);
        h.report("full_address", |h| h.value(Src::Root(A)));
        report_id(&mut h, "full_copy", A);
        h.report("large_full_address", |h| h.value(Src::Root(C)));
        report_id(&mut h, "large_full_copy", C);
        h.report("large_payload", |h| h.load(Src::Root(C), 1));
    }

    let output = run(probe, 0, false);
    let original = output.get("original");
    assert!(original > 0);
    assert_ne!(output.get("same_bytes"), original);
    assert_eq!(output.get("young_copy"), original);
    assert_eq!(output.get("promoted_copy"), original);
    assert_eq!(output.get("promoted"), 1);
    assert_eq!(output.get("full_collections"), 1);
    assert_ne!(output.get("promoted_address"), output.get("full_address"));
    assert_eq!(output.get("full_copy"), original);
    let large = output.get("large_original");
    assert!(large > 0);
    assert_ne!(large, original);
    assert_ne!(large, output.get("same_bytes"));
    assert_ne!(
        output.get("large_address"),
        output.get("large_full_address")
    );
    assert_eq!(output.get("large_full_copy"), large);
    assert_eq!(output.get("large_payload"), MAGIC_A as i64);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn mutator_scan_waits_for_a_resolved_promotion() {
    fn probe(g: &mut NativeCodeGenerator, descriptor_written: u64) {
        let mut h = H::begin(g);
        h.gc_until(1);
        h.report("scan_done", |h| {
            emit_unpublished_promotion_probe(h.g, &h.l, descriptor_written != 0)
        });
    }
    assert_eq!(run(probe, 0, false).get("scan_done"), 0);
    assert_eq!(run(probe, 1, false).get("scan_done"), 0);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn frame_roots_use_the_main_mutators_tls_record() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.report("tls_owns_root", |h| {
            let o = crate::gc_codegen::production::thread_offsets();
            let done = h.g.asm.create_text_label();
            h.g.asm.mov_imm64(Reg::Rdi, 0x1003); // ARCH_GET_FS
            h.g.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
            h.g.asm.mov_imm64(Reg::Rax, 158); // arch_prctl
            h.g.asm.syscall();
            h.g.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            h.g.asm.jcc_label(crate::Condition::NotEqual, done);
            h.g.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, 0);
            h.g.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
            h.g.asm.jcc_label(crate::Condition::Equal, done);
            h.g.asm.load_ptr_disp32(Reg::Rcx, Reg::Rcx, o.top);
            h.g.asm.load_rbp_slot(Reg::Rdx, 8);
            h.g.asm.cmp_reg_reg(Reg::Rcx, Reg::Rdx);
            h.g.asm.jcc_label(crate::Condition::NotEqual, done);
            h.g.asm.mov_imm64(Reg::Rax, 1);
            h.g.asm.bind_text_label(done);
        });
    }
    assert_eq!(run(probe, 0, false).get("tls_owns_root"), 1);
}

/// A rooted record with a scalar in field 1; its raw address is kept too.
fn rooted_record(h: &mut H<'_>, slot: u32, raw: u32, magic: u64) {
    rooted_record_of(h, 16, slot, raw, magic);
}

/// As `rooted_record`, with `bytes` of payload (a page or more is Old).
fn rooted_record_of(h: &mut H<'_>, bytes: u64, slot: u32, raw: u32, magic: u64) {
    h.alloc(2, bytes, slot);
    h.set_scalar(Src::Raw(slot), 1, magic);
    h.value(Src::Raw(slot));
    h.keep(raw);
    h.root(slot);
}

/// One collection with a single rooted object; `arg` 0 reads the root right
/// after the pause, 1 lets the relocation scan finish first.
fn relocate_a_root(g: &mut NativeCodeGenerator, arg: u64) {
    let mut h = H::begin(g);
    rooted_record(&mut h, A, A_RAW, MAGIC_A);
    h.gc_until(1);
    h.report_counter("phase_open_after_pause", Counter::PhaseOpen);
    h.report("cell_is_stale_after_pause", |h| {
        h.cell_names(A, Src::Raw(A_RAW))
    });
    h.report_counter("healed_after_pause", Counter::Healed);
    if arg == 1 {
        h.settle();
        h.report("cell_is_stale_after_scan", |h| {
            h.cell_names(A, Src::Raw(A_RAW))
        });
        h.report_counter("healed_after_scan", Counter::Healed);
    }
    h.report("magic", |h| h.load(Src::Root(A), 1));
    h.report("cell_is_stale_after_load", |h| {
        h.cell_names(A, Src::Raw(A_RAW))
    });
    h.report_counter("healed_after_load", Counter::Healed);
    h.report("moved", |h| h.field_differs(A, Src::Raw(A_RAW)));
    h.settle();
    h.report("magic_after_phase", |h| h.load(Src::Root(A), 1));
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn the_relocation_pause_leaves_frame_roots_to_the_load_barrier() {
    let o = run(relocate_a_root, 0, false);
    assert_eq!(o.get("phase_open_after_pause"), 1, "{}", o.text());
    // The pause did not copy the root's referent: the cell still names the
    // from-space object.
    assert_eq!(o.get("cell_is_stale_after_pause"), 1, "{}", o.text());
    assert_eq!(o.get("healed_after_pause"), 0, "{}", o.text());
    // Reading the root relocates the object and heals the cell.
    assert_eq!(o.get("magic"), MAGIC_A as i64, "{}", o.text());
    assert_eq!(o.get("cell_is_stale_after_load"), 0, "{}", o.text());
    assert_eq!(o.get("healed_after_load"), 1, "{}", o.text());
    assert_eq!(o.get("moved"), 1, "{}", o.text());
    assert_eq!(o.get("magic_after_phase"), MAGIC_A as i64);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn the_relocation_scan_moves_a_root_the_mutator_never_reads() {
    let o = run(relocate_a_root, 1, false);
    assert_eq!(o.get("cell_is_stale_after_pause"), 1, "{}", o.text());
    // The scan (allocation quanta here: no worker thread) healed the cell
    // without any load, so the later read finds nothing to do.
    assert_eq!(o.get("cell_is_stale_after_scan"), 0, "{}", o.text());
    assert_eq!(o.get("healed_after_scan"), 0, "{}", o.text());
    assert_eq!(o.get("magic"), MAGIC_A as i64, "{}", o.text());
    assert_eq!(o.get("healed_after_load"), 0, "{}", o.text());
    assert_eq!(o.get("magic_after_phase"), MAGIC_A as i64);
}

/// A mark cycle starts with A and B rooted. Before the marker has visited
/// the cells, B's cell is popped and A's cell is overwritten with C. The
/// three records are Old, which is what the Old lane marks.
fn lose_roots_while_marking(g: &mut NativeCodeGenerator, _arg: u64) {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    let mut h = H::begin(g);
    rooted_record_of(&mut h, HEAP_PAGE_BYTES, A, A_RAW, 1);
    rooted_record_of(&mut h, HEAP_PAGE_BYTES, B, B_RAW, 2);
    h.alloc(2, HEAP_PAGE_BYTES, C);
    h.value(Src::Raw(C));
    h.keep(C_RAW);
    h.mark_start();
    h.report_counter("marked_at_start", Counter::Marked);
    h.report("a_marked_at_start", |h| h.marked(Src::Raw(A_RAW)));
    // Pop B's cell: the reference it loses is marked first.
    h.pop_root();
    h.g.call_label(h.l.flush_satb);
    h.report("b_marked_after_pop", |h| h.marked(Src::Raw(B_RAW)));
    // Overwrite A's cell with C: A is marked first; C is not (a new value
    // is marked when the marker visits the cell).
    h.value(Src::Raw(C_RAW));
    h.set_root(A);
    h.g.call_label(h.l.flush_satb);
    h.report("a_marked_after_store", |h| h.marked(Src::Raw(A_RAW)));
    h.report("c_marked_after_store", |h| h.marked(Src::Raw(C_RAW)));
    h.report_counter("marked_after_store", Counter::Marked);
    h.drain_marks();
    h.report("c_marked_after_drain", |h| h.marked(Src::Raw(C_RAW)));
    h.report_counter("marked_after_drain", Counter::Marked);
    // The snapshot is complete: a cell that loses a reference now marks
    // nothing (C is marked already, and nothing else is).
    h.value(Src::Null);
    h.set_root(A);
    h.report_counter("marked_after_late_store", Counter::Marked);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_root_cell_that_loses_a_reference_before_the_marker_visits_it_marks_it() {
    let o = run(lose_roots_while_marking, 0, false);
    // Mark start is constant work: no root is marked in the pause.
    assert_eq!(o.get("marked_at_start"), 0, "{}", o.text());
    assert_eq!(o.get("a_marked_at_start"), 0, "{}", o.text());
    assert_eq!(o.get("b_marked_after_pop"), 1, "{}", o.text());
    assert_eq!(o.get("a_marked_after_store"), 1, "{}", o.text());
    assert_eq!(o.get("c_marked_after_store"), 0, "{}", o.text());
    assert_eq!(o.get("marked_after_store"), 2, "{}", o.text());
    // The marker visits A's cell, which now holds C.
    assert_eq!(o.get("c_marked_after_drain"), 1, "{}", o.text());
    assert_eq!(o.get("marked_after_drain"), 3, "{}", o.text());
    assert_eq!(o.get("marked_after_late_store"), 3, "{}", o.text());
}
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn barriers_reject_interiors_and_retired_payloads() {
    use crate::gc_codegen::production::test_support::emit_collection;
    use crate::portable_asm::{PortableAsm, Reg as R};

    fn invalid(g: &mut NativeCodeGenerator, scenario: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 32, 0);
        if scenario == 0 {
            // Raw RootCells must not let an unaligned interior alias an
            // object's start bit when the concurrent marker reads them.
            h.value(Src::Raw(0));
            h.g.add_reg_imm32(R::V0, 8);
            h.keep(0);
            h.root(0);
            h.mark_start();
            h.drain_marks();
        } else {
            h.alloc(2, 16, 1);
            h.root(1);
            if scenario == 1 {
                h.value(Src::Raw(0));
                h.g.add_reg_imm32(R::V0, 16);
                h.keep(0);
            } else {
                emit_collection(h.g, &h.l);
                h.settle();
            }
            h.store(Src::Root(1), 0, Src::Raw(0), true);
            h.load_barriered(Src::Root(1), 0);
        }
    }

    for scenario in 0..3 {
        let output = super::run_output(invalid, scenario, false, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(stderr.contains("runtime invariant violated"), "{stderr}");
    }
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_large_allocation_retries_after_the_full_relocation_closes() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 24 << 20, 0);
        h.set_scalar(Src::Raw(0), 0, MAGIC_A);
        h.root(0);
        h.report("before", |h| h.value(Src::Root(0)));
        h.alloc(1, 28 << 20, 1);
        h.alloc(1, 24 << 20, 2);
        h.report_counter("full", Counter::FullCollections);
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.report("after", |h| h.value(Src::Root(0)));
        h.report("kept_payload", |h| h.load(Src::Root(0), 0));
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("full"), 1);
    assert_eq!(output.get("phase_open"), 0);
    assert_ne!(output.get("before"), output.get("after"));
    assert_eq!(output.get("kept_payload"), MAGIC_A as i64);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn young_promotion_reserve_excludes_unused_page_tails() {
    use crate::gc_abi::ObjectHeader;
    use crate::gc_codegen::production::test_support::emit_collection;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, 40 * 1024 * 1024, 0);
        h.root(0);
        h.report("old_before", |h| h.value(Src::Root(0)));
        for _ in 0..3 {
            h.alloc(1, 65_536, 1); // only one of these fits in each Young page
        }
        h.alloc(2, 16, 2);
        h.root(2);
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("first_source_bytes", Counter::YoungFromBytes);
        emit_collection(h.g, &h.l);
        h.settle();
        h.report_counter("second_source_bytes", Counter::YoungFromBytes);
        h.report_counter("full", Counter::FullCollections);
        h.report("old_after", |h| h.value(Src::Root(0)));
    }

    let observed = run(probe, 0, false);
    let header = size_of::<ObjectHeader>() as i64;
    assert_eq!(
        observed.get("first_source_bytes"),
        3 * (65_536 + header) + 16 + header
    );
    // The copied survivor plus the allocation used to settle the phase.
    assert_eq!(observed.get("second_source_bytes"), 2 * (16 + header));
    assert_eq!(observed.get("full"), 0, "{}", observed.text());
    assert_eq!(observed.get("old_before"), observed.get("old_after"));
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn canceled_old_copy_protects_both_pages_of_a_split_header() {
    use crate::gc_codegen::production::test_support::{
        emit_canceled_old_header, emit_old_header_tag,
    };

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        emit_canceled_old_header(h.g);
        for (page, label) in ["first", "second", "third"].into_iter().enumerate() {
            h.report(label, |h| emit_old_header_tag(h.g, page));
        }
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("first"), 1);
    assert_eq!(output.get("second"), 1);
    assert_eq!(output.get("third"), 0);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn remembered_field_colors_follow_the_young_epoch() {
    use crate::gc_abi::REMEMBERED_MASK;
    use crate::gc_codegen::production::test_support::emit_collection;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, 0);
        h.root(0);
        h.gc_until(2);
        h.settle();
        h.report("holder_is_old", |h| h.is_old(Src::Root(0)));
        h.alloc(1, 16, 1);
        h.store(Src::Root(0), 0, Src::Raw(1), true);
        h.report("even_epoch", |h| h.load(Src::Root(0), 0));
        emit_collection(h.g, &h.l);
        h.load_barriered(Src::Root(0), 0);
        h.report("healed_without_certificate", |h| h.load(Src::Root(0), 0));
        h.settle();
        h.alloc(1, 16, 2);
        h.store(Src::Root(0), 0, Src::Raw(2), true);
        h.report("odd_epoch", |h| h.load(Src::Root(0), 0));
    }
    let result = run(probe, 0, false);
    let color = |key| result.get(key) as u64 & u64::from(REMEMBERED_MASK);
    assert_eq!(result.get("holder_is_old"), 1);
    assert_eq!(color("even_epoch"), 0x10);
    assert_eq!(
        color("healed_without_certificate"),
        u64::from(REMEMBERED_MASK)
    );
    assert_eq!(color("odd_epoch"), 0x20);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn pointer_fields_store_encoded_offsets_and_heal_them_during_relocation() {
    use crate::gc_abi::{HEAP_PAGE_BYTES, Phase, PhaseSnapshot};
    use crate::gc_codegen::production::test_support::{emit_collection, emit_full_collection};

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        const ODD: u64 = 0x1235;
        let mut h = H::begin(g);
        h.alloc(2, 32, 0);
        h.root(0);
        h.alloc(1, 16, 1);
        h.store(Src::Root(0), 0, Src::Raw(1), true);
        h.store(Src::Root(0), 1, Src::Null, true);
        h.store(Src::Root(0), 2, Src::Imm(ODD), true);
        h.report("before", |h| h.load(Src::Root(0), 0));
        h.report("null", |h| h.load_barriered(Src::Root(0), 1));
        h.report("external_bits", |h| h.load(Src::Root(0), 2));
        emit_collection(h.g, &h.l);
        h.report("external_address", |h| h.load_barriered(Src::Root(0), 2));
        h.report("stale_bits", |h| h.load(Src::Root(0), 0));
        h.report("forwarded_address", |h| h.load_barriered(Src::Root(0), 0));
        h.report("healed_bits", |h| h.load(Src::Root(0), 0));
        h.report("healed_address", |h| h.load_address(Src::Root(0), 0));
        for (label, full) in [
            ("old_flipped", true),
            ("both_second", false),
            ("wrapped", true),
        ] {
            h.settle();
            if full {
                emit_full_collection(h.g, &h.l);
            } else {
                emit_collection(h.g, &h.l);
            }
            h.load_barriered(Src::Root(0), 0);
            h.report(label, |h| h.load(Src::Root(0), 0));
        }
    }

    let output = run(probe, 0, false);
    let before = output.get("before") as u64;
    let after = output.get("healed_bits") as u64;
    let color = |parity: u8| {
        u64::from(
            PhaseSnapshot::new(Phase::Idle, Phase::Idle, parity << 2, 0)
                .unwrap()
                .color_unremembered(),
        )
    };
    assert!(before >> 16 >= HEAP_PAGE_BYTES);
    assert_eq!(before & 0xffff, color(0));
    assert_eq!(output.get("stale_bits") as u64, before);
    assert_ne!(before >> 16, after >> 16);
    assert_eq!(after & 0xffff, color(1));
    assert_eq!(output.get("old_flipped") as u64 & 0xffff, color(2));
    assert_eq!(output.get("both_second") as u64 & 0xffff, color(3));
    assert_eq!(output.get("wrapped") as u64 & 0xffff, color(0));
    assert_eq!(
        output.get("forwarded_address"),
        output.get("healed_address")
    );
    assert_eq!(output.get("null"), 0);
    assert_eq!(output.get("external_bits"), 0x246b);
    assert_eq!(output.get("external_address"), 0x1235);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn boxed_scalar_reads_preserve_bits_that_match_a_moving_address() {
    use crate::gc_codegen::production::test_support::emit_collection;
    use crate::portable_asm::{PortableAsm, Reg as R};
    use crate::{NativeValue, Reg, Span, en_ident, en_int};

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        const REFERENT: u32 = 20;
        const BOX: u32 = 21;
        let mut h = H::begin(g);
        h.alloc(1, 16, REFERENT);
        h.alloc(1, 16, BOX);
        h.value(Src::Raw(REFERENT));
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Raw(BOX));
        h.g.store_ptr_disp32(R::V0, 0, R::V1);
        h.g.push_scope();
        let slot = h.g.allocate_slot("boxed".into(), NativeValue::HeapPointer);
        h.value(Src::Raw(BOX));
        h.g.store_var_slot(slot, Reg::Rax);
        emit_collection(h.g, &h.l);
        h.report("bits", |h| h.value(Src::Raw(REFERENT)));
        let span = Span::new(0, 0);
        let arguments = [en_ident("boxed", span), en_int(0, span)];
        h.report("integer", |h| {
            h.g.compile_gc_read(&arguments, span).expect("read Int");
        });
        h.report("double", |h| {
            h.g.compile_gc_read_double(&arguments, span)
                .expect("read Double");
        });
        h.g.pop_scope();
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("integer"), output.get("bits"));
    assert_eq!(output.get("double"), output.get("bits"));
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn heap_verification_rejects_a_reference_to_an_aligned_object_interior() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::portable_asm::{PortableAsm, Reg as R};

    fn corrupt(g: &mut NativeCodeGenerator, ptr_bytes: u64) {
        let mut h = H::begin(g);
        h.alloc(1, ptr_bytes, 0);
        h.alloc(2, ptr_bytes, 1);
        h.value(Src::Raw(0));
        h.g.add_reg_imm32(R::V0, 16); // aligned, but not an object start
        h.keep(2);
        h.store(Src::Raw(1), 0, Src::Raw(2), true);
    }

    for size in [32, HEAP_PAGE_BYTES] {
        let output = super::run_output(corrupt, size, false, true);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(stderr.contains("runtime invariant violated"), "{stderr}");
    }
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn heap_verification_rejects_corrupt_young_and_old_headers() {
    use crate::gc_abi::{HEAP_PAGE_BYTES, ObjectHeader};
    use crate::portable_asm::{PortableAsm, Reg as R};
    use std::mem::{offset_of, size_of};

    fn corrupt(g: &mut NativeCodeGenerator, scenario: u64) {
        let mut h = H::begin(g);
        let size = if scenario == 0 { 16 } else { HEAP_PAGE_BYTES };
        h.alloc(1, size, 0);
        h.value(Src::Raw(0));
        let (field, bad_value) = if scenario == 2 {
            (offset_of!(ObjectHeader, payload_bytes), u64::MAX)
        } else {
            (offset_of!(ObjectHeader, descriptor_id), 99)
        };
        h.g.mov_imm64(R::V1, bad_value);
        h.g.store_ptr_disp32(
            R::V0,
            field as i32 - size_of::<ObjectHeader>() as i32,
            R::V1,
        );
    }

    for scenario in 0..3 {
        let output = super::run_output(corrupt, scenario, false, true);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        assert!(stderr.contains("runtime invariant violated"), "{stderr}");
    }
}

/// Step 4.3: a strong handle is the only reference to a record while it
/// is relocated (mode 0: a Young flip and a promotion), while an Old mark
/// and a Young flip run (mode 1), and across a full collection (mode 2).
/// The handle table is a root source the collector visits concurrently,
/// like a mutator's cells: no stop walks it. A freed handle reads as null,
/// also after later collections, and its cell is reused first.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_handle_keeps_its_referent_across_relocation() {
    use crate::portable_asm::Reg as R;
    const HANDLE: u32 = 20;
    const SECOND: u32 = 21;

    fn probe(g: &mut NativeCodeGenerator, mode: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.value(Src::Root(A));
        h.g.call_label(h.l.handle_new);
        h.keep(HANDLE);
        h.report("handle", |h| h.value(Src::Raw(HANDLE)));
        // The handle is now the record's only reference.
        h.pop_root();
        match mode {
            0 => {
                h.gc_until(1);
                h.gc_until(2);
                h.settle();
            }
            1 => {
                h.gc_more(2);
                h.settle();
                h.mark_start();
                h.drain_marks();
                h.gc_more(1);
                h.settle();
            }
            _ => {
                emit_full_collection(h.g, &h.l);
                h.settle();
            }
        }
        h.report("payload", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.handle_get);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
        h.report("moved", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.handle_get);
            h.g.mov_reg_reg(R::V1, R::V0);
            h.value(Src::Raw(A_RAW));
            h.g.sub_reg_reg(R::V0, R::V1);
        });
        h.report("old", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.handle_get);
            emit_is_old(h.g);
        });
        h.report_counter("live", Counter::HandlesLive);
        h.value(Src::Raw(HANDLE));
        h.g.call_label(h.l.handle_free);
        h.report_counter("live_after_free", Counter::HandlesLive);
        h.report("freed", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.handle_get);
        });
        h.gc_more(2);
        h.settle();
        h.report("freed_later", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(h.l.handle_get);
        });
        // A fresh record takes the freed cell.
        rooted_record(&mut h, B, B_RAW, MAGIC_A + 1);
        h.value(Src::Root(B));
        h.g.call_label(h.l.handle_new);
        h.keep(SECOND);
        h.report("reused", |h| {
            h.value(Src::Raw(SECOND));
            h.g.mov_reg_reg(R::V1, R::V0);
            h.value(Src::Raw(HANDLE));
            h.g.sub_reg_reg(R::V0, R::V1);
        });
        h.report("second_payload", |h| {
            h.value(Src::Raw(SECOND));
            h.g.call_label(h.l.handle_get);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
        h.report("invalid", |h| {
            h.g.mov_imm64(R::V0, 4000);
            h.g.call_label(h.l.handle_get);
        });
    }

    for mode in 0..3 {
        let output = run(probe, mode, false);
        let text = output.text();
        assert_eq!(output.get("handle"), 1, "mode {mode}: {text}");
        assert_eq!(output.get("payload"), MAGIC_A as i64, "mode {mode}: {text}");
        assert_ne!(output.get("moved"), 0, "mode {mode}: {text}");
        if mode < 2 {
            assert_eq!(output.get("old"), 1, "mode {mode}: {text}");
        }
        assert_eq!(output.get("live"), 1, "mode {mode}: {text}");
        assert_eq!(output.get("live_after_free"), 0, "mode {mode}: {text}");
        assert_eq!(output.get("freed"), 0, "mode {mode}: {text}");
        assert_eq!(output.get("freed_later"), 0, "mode {mode}: {text}");
        assert_eq!(output.get("reused"), 0, "mode {mode}: {text}");
        assert_eq!(
            output.get("second_payload"),
            (MAGIC_A + 1) as i64,
            "mode {mode}: {text}"
        );
        assert_eq!(output.get("invalid"), 0, "mode {mode}: {text}");
    }
}

/// Step 4.3: the handle table grows. 2500 handles to one record fill
/// record 0 (1024 cells) and record 1 and map a third chunk; after a Young
/// flip and a full collection the last handle, in the mapped chunk, still
/// reads the relocated record, and a handle freed in the second chunk is
/// reused first.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn the_handle_table_grows_into_mapped_chunks() {
    use crate::portable_asm::{Condition as C, Reg as R};
    const LAST: u32 = 20;
    const COUNT: u64 = 2500;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.value(Src::Root(A));
        h.g.mov_reg_reg(R::V9, R::V0);
        h.g.mov_imm64(R::V8, COUNT);
        let again = h.g.create_text_label();
        h.g.bind_text_label(again);
        h.g.mov_reg_reg(R::V0, R::V9);
        h.g.call_label(h.l.handle_new);
        h.g.sub_reg_imm32(R::V8, 1);
        h.g.jcc_label(C::NotEqual, again);
        h.keep(LAST);
        h.report("last", |h| h.value(Src::Raw(LAST)));
        h.report_counter("chunks", Counter::HandleChunksMapped);
        h.report_counter("live", Counter::HandlesLive);
        // The handles are now the record's only references.
        h.pop_root();
        h.gc_until(1);
        h.gc_until(2);
        h.settle();
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report("payload", |h| {
            h.value(Src::Raw(LAST));
            h.g.call_label(h.l.handle_get);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
        h.report("moved", |h| {
            h.value(Src::Raw(LAST));
            h.g.call_label(h.l.handle_get);
            h.g.mov_reg_reg(R::V1, R::V0);
            h.value(Src::Raw(A_RAW));
            h.g.sub_reg_reg(R::V0, R::V1);
        });
        h.report("first_payload", |h| {
            h.g.mov_imm64(R::V0, 1);
            h.g.call_label(h.l.handle_get);
            h.g.load_ptr_disp32(R::V0, R::V0, 8);
        });
        h.report("beyond", |h| {
            h.value(Src::Raw(LAST));
            h.g.add_reg_imm32(R::V0, 1);
            h.g.call_label(h.l.handle_get);
        });
        h.g.mov_imm64(R::V0, 1500);
        h.g.call_label(h.l.handle_free);
        h.report("reused", |h| {
            h.value(Src::Raw(LAST));
            h.g.call_label(h.l.handle_get);
            h.g.call_label(h.l.handle_new);
        });
    }

    let output = run(probe, 0, false);
    let text = output.text();
    assert_eq!(output.get("last"), COUNT as i64, "{text}");
    assert_eq!(output.get("chunks"), 2, "{text}");
    assert_eq!(output.get("live"), COUNT as i64, "{text}");
    assert_eq!(output.get("payload"), MAGIC_A as i64, "{text}");
    assert_ne!(output.get("moved"), 0, "{text}");
    assert_eq!(output.get("first_payload"), MAGIC_A as i64, "{text}");
    assert_eq!(output.get("beyond"), 0, "{text}");
    assert_eq!(output.get("reused"), 1500, "{text}");
}
