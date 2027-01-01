//! G08 on the real emitted runtime: frame roots are processed outside the
//! pauses. The relocation pause leaves the RootCells alone (the relocation
//! scan and the root load barrier move their referents), and the mark-start
//! pause only records which cells are live (the marker visits them, and a
//! cell that loses a reference before that marks it first).
use super::{H, Src, run};
use crate::gc_codegen::production::test_support::{
    Counter, counter_offset, emit_collection, emit_full_collection, emit_is_old, emit_object_age,
    emit_object_size, emit_old_pressure, emit_promotion_headroom, emit_scan_budget,
    emit_unpublished_promotion_probe,
};
use crate::portable_asm::PortableAsm;
use crate::{Reg, X64Runtime};

const A: u32 = 0;
const B: u32 = 1;
const C: u32 = 2;
const A_RAW: u32 = 3;
const B_RAW: u32 = 4;
const C_RAW: u32 = 5;
const MAGIC_A: u64 = 0x1a1a;

#[test]
fn full_assumption_counts_young_and_old_survivors_once() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::gc_codegen::production::ObjectHeader;

    const OLD: u64 = 2 * HEAP_PAGE_BYTES;
    const YOUNG: u64 = 4096;
    const HEADER: u64 = size_of::<ObjectHeader>() as u64;
    fn probe(g: &mut X64Runtime, _: u64) {
        g.gc_gen.as_mut().unwrap().labels.geo =
            crate::gc_codegen::production::HeapGeometry::for_config(&crate::NativeCompilerConfig {
                gc_live_limit: OLD + HEADER + YOUNG / 2,
                ..Default::default()
            })
            .unwrap();
        let mut h = H::begin(g);
        h.alloc(1, OLD, A);
        h.root(A);
        h.alloc(1, YOUNG, B);
        h.root(B);
        h.value(Src::Root(B));
        h.keep(C);
        h.root(C);
        h.alloc(1, YOUNG, A_RAW);
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report_counter("first_bytes", Counter::FullSurvivorBytes);
        h.report_counter("first_violation", Counter::AssumptionLastFullLive);
        h.pop_root();
        h.pop_root();
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report_counter("second_bytes", Counter::FullSurvivorBytes);
        h.report_counter("violations", Counter::AssumptionViolations);
    }
    for worker in [false, true] {
        let output = run(probe, 0, worker);
        let combined = (OLD + YOUNG + 2 * HEADER) as i64;
        assert_eq!(output.get("first_bytes"), combined, "{}", output.text());
        assert_eq!(output.get("first_violation"), combined);
        assert_eq!(output.get("second_bytes"), (OLD + HEADER) as i64);
        assert_eq!(output.get("violations"), 1);
    }
}

#[test]
fn a_strong_handle_keeps_its_referent_across_relocation() {
    const HANDLE: u32 = 5;
    const REUSED: u32 = 6;
    const CURRENT: u32 = 7;

    fn get(h: &mut H<'_>, handle: u32) {
        h.value(Src::Raw(B));
        use crate::portable_asm::Reg as R;
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Raw(handle));
        h.g.call_label(h.g.gc_gen.as_ref().unwrap().labels.strong_load_into);
    }

    fn probe(g: &mut X64Runtime, _: u64) {
        let labels = &g.gc_gen.as_ref().unwrap().labels;
        let (new, release) = (labels.strong_new, labels.strong_release);
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.value(Src::Raw(A));
        h.g.call_label(new);
        h.keep(HANDLE);
        h.pop_root();

        h.young_mark_start();
        h.drain_young();
        h.report_counter("marked", Counter::YoungMarked);
        emit_collection(h.g, &h.l);
        h.settle();
        h.value(Src::Null);
        h.keep(B);
        h.root(B);
        h.report("loaded", |h| get(h, HANDLE));
        h.report("relocated", |h| h.value(Src::Root(B)));
        h.report("original", |h| h.value(Src::Raw(A_RAW)));
        h.report("payload", |h| h.load(Src::Root(B), 1));
        h.report("released", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(release);
        });
        h.value(Src::Raw(B));
        h.g.call_label(new);
        h.keep(REUSED);
        h.value(Src::Null);
        h.set_root(B);
        h.report("stale", |h| get(h, HANDLE));
        h.report("reused", |h| get(h, REUSED));
        h.value(Src::Root(B));
        h.keep(CURRENT);
        h.value(Src::Null);
        h.set_root(B);
        h.young_mark_start();
        h.report("released_during_mark", |h| {
            h.value(Src::Raw(REUSED));
            h.g.call_label(release);
        });
        h.drain_young();
        h.report("retained_by_satb", |h| h.marked(Src::Raw(CURRENT)));
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("marked"), 1);
    assert_eq!(output.get("loaded"), 1);
    assert_ne!(output.get("relocated"), output.get("original"));
    assert_eq!(output.get("payload"), MAGIC_A as i64);
    assert_eq!(output.get("released"), 1);
    assert_eq!(output.get("stale"), 0);
    assert_eq!(output.get("reused"), 1);
    assert_eq!(output.get("released_during_mark"), 1);
    assert_eq!(output.get("retained_by_satb"), 1);
}

#[test]
fn another_mutator_can_load_and_release_a_relocated_strong_handle() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    const HANDLE: u32 = 5;
    fn probe(g: &mut X64Runtime, _: u64) {
        let runtime = g.gc_gen.as_ref().unwrap();
        let threads = runtime.threads.unwrap();
        let (new, load, release) = (
            runtime.labels.strong_new,
            runtime.labels.strong_load_into,
            runtime.labels.strong_release,
        );
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        h.value(Src::Raw(A));
        h.g.call_label(new);
        h.keep(HANDLE);
        h.pop_root();

        let stage = h.g.asm.data_label_with_i64s(&[0]);
        let captures = h.g.asm.data_label_with_i64s(&[0]);
        let child = h.g.create_text_label();
        let parent_wait = h.g.create_text_label();
        let child_wait = h.g.create_text_label();
        let failed = h.g.create_text_label();
        let done = h.g.create_text_label();

        h.g.asm.lea_text_addr(Reg::Rdi, child);
        h.g.mov_imm64(R::V6, 2048);
        h.g.mov_data_addr(R::V2, captures);
        h.g.call_label(threads.spawn);
        h.g.bind_text_label(parent_wait);
        h.g.mov_data_addr(R::V1, stage);
        h.g.atomic_load_acquire(R::V0, R::V1);
        h.g.cmp_reg_imm8(R::V0, 1);
        h.g.jcc_label(Cc::NotEqual, parent_wait);
        emit_collection(h.g, &h.l);
        h.settle();
        h.g.mov_data_addr(R::V1, stage);
        h.g.mov_imm64(R::V0, 2);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.call_label(threads.join);
        h.report("child_stage", |h| {
            h.g.mov_data_addr(R::V1, stage);
            h.g.atomic_load_acquire(R::V0, R::V1);
        });
        h.report("stale_release", |h| {
            h.value(Src::Raw(HANDLE));
            h.g.call_label(release);
        });
        h.g.jmp_label(done);

        h.g.bind_text_label(child);
        h.g.mov_reg_reg(R::V4, R::V5);
        h.g.sub_reg_imm32(R::V4, 2048);
        h.g.mov_data_addr(R::V1, stage);
        h.g.mov_imm64(R::V0, 1);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.bind_text_label(child_wait);
        h.g.emit_mutator_poll();
        h.g.mov_data_addr(R::V1, stage);
        h.g.atomic_load_acquire(R::V0, R::V1);
        h.g.cmp_reg_imm8(R::V0, 2);
        h.g.jcc_label(Cc::NotEqual, child_wait);

        h.value(Src::Null);
        h.keep(B);
        h.root(B);
        h.value(Src::Raw(B));
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Raw(HANDLE));
        h.g.call_label(load);
        h.g.cmp_reg_imm8(R::V0, 1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.value(Src::Raw(A_RAW));
        h.g.mov_reg_reg(R::V1, R::V0);
        h.value(Src::Root(B));
        h.g.cmp_reg_reg(R::V0, R::V1);
        h.g.jcc_label(Cc::Equal, failed);
        h.load(Src::Root(B), 1);
        h.g.mov_imm64(R::V1, MAGIC_A);
        h.g.cmp_reg_reg(R::V0, R::V1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.value(Src::Raw(HANDLE));
        h.g.call_label(release);
        h.g.cmp_reg_imm8(R::V0, 1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.g.mov_data_addr(R::V1, stage);
        h.g.mov_imm64(R::V0, 3);
        h.g.atomic_store_release(R::V1, R::V0);
        h.g.jmp_label(threads.exit);
        h.g.bind_text_label(failed);
        h.g.plat_exit(1);
        h.g.bind_text_label(done);
    }
    let output = super::run_with_mutators(probe);
    assert_eq!(output.get("child_stage"), 3);
    assert_eq!(output.get("stale_release"), 0);
}

#[test]
fn a_foreign_linux_thread_attaches_allocates_and_restores_native_tls() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    fn probe(g: &mut X64Runtime, owners: u64) {
        const STACK_BYTES: i32 = 1 << 20;
        let runtime = g.gc_gen.as_ref().unwrap();
        let threads = runtime.threads.unwrap();
        let (attach, detach) = threads.foreign.unwrap();
        let offsets = crate::gc_codegen::production::thread_offsets();
        let hooks = runtime.labels.mutators.unwrap();
        let mut h = H::begin(g);
        let stage = h.g.asm.data_label_with_i64s(&[0]);
        let exited = h.g.asm.data_label_with_i64s(&[0]);
        let child = h.g.create_text_label();
        let wait_collection = h.g.create_text_label();
        let failed = h.g.create_text_label();
        let done = h.g.create_text_label();

        h.repeat(owners, |h| {
            h.g.mov_imm64(R::V6, STACK_BYTES as u64);
            h.g.mov_imm64(R::V7, 0);
            h.g.mov_imm64(R::V2, 3);
            h.g.mov_imm64(R::V10, 0x22);
            h.g.mov_imm64(R::V8, u64::MAX);
            h.g.mov_imm64(R::V9, 0);
            h.g.mov_imm64(R::V0, 9); // mmap
            h.g.asm.syscall();
            h.g.test_reg_reg(R::V0, R::V0);
            h.g.jcc_label(Cc::Less, failed);
            h.g.asm.mov_reg_reg(Reg::R12, Reg::Rax);
            h.g.mov_reg_reg(R::V6, R::V0);
            h.g.add_reg_imm32(R::V6, STACK_BYTES);
            h.g.asm.mov_reg_reg(Reg::R8, Reg::R12);
            h.g.mov_imm64(R::V7, 0x000d_0f00); // clone with its own FS base
            h.g.mov_imm64(R::V2, 0);
            h.g.mov_imm64(R::V10, 0);
            h.g.mov_imm64(R::V0, 56);
            h.g.asm.syscall();
            h.g.test_reg_reg(R::V0, R::V0);
            h.g.jcc_label(Cc::Equal, child);
            h.g.jcc_label(Cc::Less, failed);
        });

        h.wait_for(stage, owners);
        h.g.call_label(hooks.enter_gate);
        emit_collection(h.g, &h.l);
        h.g.call_label(hooks.leave_gate);
        h.settle();
        // Joining must wait for every registered owner, even though none of
        // these threads came from the managed spawn path.
        h.g.call_label(threads.join);
        h.report("live", |h| h.g.load_ptr(R::V0, R::V3, offsets.live));
        h.wait_for(exited, owners);
        h.report("high", |h| h.g.load_ptr(R::V0, R::V3, offsets.high));
        for index in 1..=owners as i32 {
            let slot = offsets.threads + index * offsets.record_bytes;
            for field in [
                offsets.state,
                offsets.running,
                offsets.floor,
                offsets.native_fs,
                offsets.recover,
                offsets.satb_top,
                offsets.remembered_top,
            ] {
                h.g.load_ptr(R::V0, R::V3, slot + field);
                h.g.test_reg_reg(R::V0, R::V0);
                h.g.jcc_label(Cc::NotEqual, failed);
            }
            h.g.load_ptr(R::V0, R::V3, slot + offsets.top);
            h.g.load_ptr(R::V1, R::V3, slot + offsets.cells);
            h.g.cmp_reg_reg(R::V0, R::V1);
            h.g.jcc_label(Cc::NotEqual, failed);
        }
        h.report_counter("collections", Counter::Collections);
        h.g.jmp_label(done);

        h.g.bind_text_label(child);
        h.g.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        h.g.call_label(attach);
        h.g.cmp_reg_imm8(R::V0, 1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.g.mov_imm64(R::V7, 16);
        h.g.mov_imm64(R::V6, 1);
        h.g.call_label(h.l.alloc);
        h.g.asm.mov_reg_reg(Reg::R14, Reg::Rax);
        h.g.mov_imm64(R::V1, MAGIC_A);
        h.g.store_ptr(R::V0, 0, R::V1);
        h.g.push_reg(R::V0);
        h.g.asm.mov_reg_reg(Reg::Rax, Reg::Rsp);
        h.g.call_label(h.l.root_adopt);
        h.arrive(stage);
        h.g.bind_text_label(wait_collection);
        h.g.emit_mutator_poll();
        h.g.load_ptr(R::V0, R::V3, offsets.foreign_closed);
        h.g.cmp_reg_imm8(R::V0, 1);
        h.g.jcc_label(Cc::NotEqual, wait_collection);
        h.g.asm.load_ptr(Reg::Rax, Reg::Rsp, 0);
        h.g.call_label(h.l.root_load);
        h.g.asm.cmp_reg_reg(Reg::Rax, Reg::R14);
        h.g.jcc_label(Cc::Equal, failed);
        h.g.load_ptr(R::V0, R::V0, 0);
        h.g.mov_imm64(R::V1, MAGIC_A);
        h.g.cmp_reg_reg(R::V0, R::V1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.g.call_label(detach);
        // Retry admission on this native thread while other owners may still
        // be detaching. Failure must leave the original FS base untouched.
        h.g.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        h.g.call_label(attach);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.g.mov_imm64(R::V7, 0x1003); // ARCH_GET_FS
        h.g.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
        h.g.mov_imm64(R::V0, 158);
        h.g.asm.syscall();
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.g.asm.load_ptr(Reg::Rax, Reg::Rsp, 0);
        h.g.asm.cmp_reg_reg(Reg::Rax, Reg::R12);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.arrive(exited);
        h.g.mov_imm64(R::V7, 0);
        h.g.mov_imm64(R::V0, 60); // exit just this thread
        h.g.asm.syscall();
        h.g.bind_text_label(failed);
        h.g.plat_exit(1);
        h.g.bind_text_label(done);
    }

    for owners in [1, 2, 8] {
        let output = super::run_with_mutators_arg(probe, owners);
        assert_eq!(output.get("collections"), 1);
        assert_eq!(output.get("live"), 0);
        assert_eq!(output.get("high"), owners as i64 + 1);
    }
}

#[test]
fn a_pinned_semispace_waits_before_stopping_mutators() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    fn probe(g: &mut X64Runtime, arg: u64) {
        let old = arg & 1;
        let owners = arg >> 1;
        let runtime = g.gc_gen.as_ref().unwrap();
        let threads = runtime.threads.unwrap();
        let hooks = runtime.labels.mutators.unwrap();
        let (begin, end) = (runtime.labels.pin_begin, runtime.labels.pin_end);
        let mut h = H::begin(g);
        let (bytes, waits) = if old != 0 {
            (crate::gc_abi::HEAP_PAGE_BYTES * 2, Counter::OldPinWaits)
        } else {
            (16, Counter::YoungPinWaits)
        };
        h.alloc(1, bytes, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_A);
        h.root(A);

        let ready = h.g.asm.data_label_with_i64s(&[0]);
        let child = h.g.create_text_label();
        let child_wait = h.g.create_text_label();
        let failed = h.g.create_text_label();
        let done = h.g.create_text_label();

        h.spawn_and_wait(owners, child, ready, failed);
        h.g.call_label(hooks.enter_gate);
        if old != 0 {
            emit_full_collection(h.g, &h.l);
        } else {
            emit_collection(h.g, &h.l);
        }
        h.g.call_label(hooks.leave_gate);
        h.g.call_label(threads.join);
        h.settle();
        h.report_counter("pin_waits", waits);
        h.report_counter(
            "pins",
            if old != 0 {
                Counter::OldPins
            } else {
                Counter::YoungPins
            },
        );
        h.report_counter("young_open", Counter::YoungPinScopes);
        h.report_counter("old_open", Counter::OldPinScopes);
        h.report_counter("collections", Counter::Collections);
        h.report_counter("full", Counter::FullCollections);
        h.report("payload", |h| h.load(Src::Root(A), 0));
        h.g.jmp_label(done);

        h.g.bind_text_label(child);
        h.g.mov_reg_reg(R::V4, R::V5);
        h.g.sub_reg_imm32(R::V4, 2048);
        h.value(Src::Raw(A));
        h.g.call_label(begin);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, failed);
        h.keep(B);
        h.arrive(ready);
        h.g.bind_text_label(child_wait);
        h.g.emit_mutator_poll();
        h.counter(waits);
        h.g.test_reg_reg(R::V0, R::V0);
        h.g.jcc_label(Cc::Equal, child_wait);
        // The single-owner case also exercises a nested Young flip.
        // Otherwise all owners release their pins in parallel.
        if old != 0 && owners == 1 {
            h.g.call_label(hooks.enter_gate);
            emit_collection(h.g, &h.l);
            h.g.call_label(hooks.leave_gate);
        }
        h.value(Src::Raw(B));
        h.g.load_ptr(R::V0, R::V0, 0);
        h.g.mov_imm64(R::V1, MAGIC_A);
        h.g.cmp_reg_reg(R::V0, R::V1);
        h.g.jcc_label(Cc::NotEqual, failed);
        h.value(Src::Raw(B));
        h.g.call_label(end);
        h.g.jmp_label(threads.exit);
        h.g.bind_text_label(failed);
        h.g.plat_exit(1);
        h.g.bind_text_label(done);
    }
    for owners in [1, 2, 8] {
        for old in [0, 1] {
            let output = super::run_with_mutators_arg(probe, (owners << 1) | old);
            assert!(output.get("pin_waits") > 0);
            assert_eq!(output.get("pins"), owners as i64);
            assert_eq!(output.get("young_open"), 0);
            assert_eq!(output.get("old_open"), 0);
            assert_eq!(
                output.get("collections"),
                1 + i64::from(old != 0 && owners == 1)
            );
            assert_eq!(output.get("full"), old as i64);
            assert_eq!(output.get("payload"), MAGIC_A as i64);
        }
    }
}

#[test]
fn native_wait_completion_can_close_relocation_without_allocating() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    fn probe(g: &mut X64Runtime, _: u64) {
        let finish = g.gc_gen.as_ref().unwrap().labels.finish_ready;
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_A);
        h.root(A);
        emit_collection(h.g, &h.l);
        let scanned = h.g.create_text_label();
        h.repeat(100_000, |h| {
            h.g.load_ptr(R::V0, R::V3, counter_offset(Counter::WorkerDone));
            h.g.test_reg_reg(R::V0, R::V0);
            h.g.jcc_label(Cc::NotEqual, scanned);
            h.g.asm.mov_imm64(Reg::Rax, 24); // sched_yield
            h.g.asm.syscall();
        });
        h.g.bind_text_label(scanned);
        h.g.call_label(finish);
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }
    let output = run(probe, 0, true);
    assert_eq!(output.get("phase_open"), 0);
    assert_eq!(output.get("payload"), MAGIC_A as i64);
}

#[test]
fn worker_finishes_relocation_while_the_mutator_is_blocked() {
    use crate::portable_asm::{Condition as Cc, Reg as R};

    fn probe(g: &mut X64Runtime, _: u64) {
        let threads = g.gc_gen.as_ref().unwrap().threads.unwrap();
        let mut h = H::begin(g);
        h.alloc(1, 16, A);
        h.set_scalar(Src::Raw(A), 0, MAGIC_A);
        h.root(A);
        emit_collection(h.g, &h.l);
        h.g.call_label(threads.block);
        let closed = h.g.create_text_label();
        h.repeat(100_000, |h| {
            h.g.load_ptr(R::V0, R::V3, counter_offset(Counter::PhaseOpen));
            h.g.test_reg_reg(R::V0, R::V0);
            h.g.jcc_label(Cc::Equal, closed);
            h.g.asm.mov_imm64(Reg::Rax, 24); // sched_yield
            h.g.asm.syscall();
        });
        h.g.bind_text_label(closed);
        h.g.load_ptr(R::V0, R::V3, counter_offset(Counter::PhaseOpen));
        h.g.push_reg(R::V0);
        h.g.call_label(threads.unblock);
        h.report("blocked_phase_open", |h| h.g.pop_reg(R::V0));
        h.report("payload", |h| h.load(Src::Root(A), 0));
    }
    let output = super::run_with_mutators(probe);
    assert_eq!(output.get("blocked_phase_open"), 0);
    assert_eq!(output.get("payload"), MAGIC_A as i64);
}

#[test]
fn promotion_headroom_excludes_retired_mutators() {
    fn probe(g: &mut X64Runtime, live_children: u64) {
        let mut h = H::begin(g);
        h.report("fits", |h| emit_promotion_headroom(h.g, live_children));
    }
    assert_eq!(run(probe, 0, false).get("fits"), 1);
    assert_eq!(run(probe, 8, false).get("fits"), 0);
}

#[test]
fn relocation_resumes_inside_a_large_object() {
    fn probe(g: &mut X64Runtime, mode: u64) {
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

#[test]
fn old_pressure_delays_promotion_across_young_cycles() {
    fn probe(g: &mut X64Runtime, pressure: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        emit_old_pressure(h.g, pressure);
        h.gc_until(1);
        h.settle();
        // At 62% the policy should retain the prior threshold.
        emit_old_pressure(h.g, 62);
        h.gc_until(2);
        h.settle();
        h.report("old_after_two", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.gc_until(3);
        h.settle();
        h.report("old_after_three", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.report("payload", |h| h.load(Src::Root(A), 1));
    }

    let normal = run(probe, 0, false);
    assert_eq!(normal.get("old_after_two"), 1);
    let pressure = run(probe, 80, false);
    assert_eq!(pressure.get("old_after_two"), 0);
    assert_eq!(pressure.get("old_after_three"), 1);
    assert_eq!(pressure.get("payload"), MAGIC_A as i64);
}

#[test]
fn size_and_age_survive_young_relocation_promotion_and_full_collection() {
    fn report_header(h: &mut H<'_>, name: &str) {
        h.report(&format!("{name}_size"), |h| {
            h.value(Src::Root(A));
            emit_object_size(h.g);
        });
        h.report(&format!("{name}_age"), |h| {
            h.value(Src::Root(A));
            emit_object_age(h.g);
        });
    }

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        rooted_record(&mut h, A, A_RAW, MAGIC_A);
        report_header(&mut h, "original");
        h.gc_until(1);
        report_header(&mut h, "young_copy");
        h.gc_until(2);
        h.settle();
        report_header(&mut h, "promoted_copy");
        h.report("promoted", |h| {
            h.value(Src::Root(A));
            emit_is_old(h.g);
        });
        h.report("promoted_address", |h| h.value(Src::Root(A)));
        emit_full_collection(h.g, &h.l);
        h.settle();
        h.report_counter("full_collections", Counter::FullCollections);
        h.report("full_address", |h| h.value(Src::Root(A)));
        report_header(&mut h, "full_copy");
    }

    let output = run(probe, 0, false);
    let size = output.get("original_size");
    assert!(size > 0);
    for copy in ["young_copy", "promoted_copy", "full_copy"] {
        assert_eq!(output.get(&format!("{copy}_size")), size, "{copy}");
    }
    assert_eq!(output.get("original_age"), 0);
    assert_eq!(output.get("young_copy_age"), 1);
    assert_eq!(output.get("promoted"), 1);
    assert_eq!(output.get("full_collections"), 1);
    assert_ne!(output.get("promoted_address"), output.get("full_address"));
}

#[test]
fn mutator_scan_waits_for_a_resolved_promotion() {
    fn probe(g: &mut X64Runtime, descriptor_written: u64) {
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
fn frame_roots_use_the_main_mutators_tls_record() {
    fn probe(g: &mut X64Runtime, _: u64) {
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
            h.g.asm.load_ptr(Reg::Rcx, Reg::Rsp, 0);
            h.g.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
            h.g.asm.jcc_label(crate::Condition::Equal, done);
            h.g.asm.load_ptr(Reg::Rcx, Reg::Rcx, o.top);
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
fn relocate_a_root(g: &mut X64Runtime, arg: u64) {
    let mut h = H::begin(g);
    rooted_record(&mut h, A, A_RAW, MAGIC_A);
    h.gc_until(1);
    let phase = crate::gc_codegen::production::thread_offsets().phase_open;
    h.report("thread_open", |h| h.g.asm.load_fs_u64(Reg::Rax, phase));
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
    h.report("thread_closed", |h| h.g.asm.load_fs_u64(Reg::Rax, phase));
    h.report("magic_after_phase", |h| h.load(Src::Root(A), 1));
}

#[test]
fn the_relocation_pause_leaves_frame_roots_to_the_load_barrier() {
    let o = run(relocate_a_root, 0, false);
    assert_eq!(o.get("thread_open"), 1);
    assert_eq!(o.get("thread_closed"), 0);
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

#[test]
fn batch_pop_marks_only_snapshotted_roots_and_clears_every_slot() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::portable_asm::Reg as R;
    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        rooted_record_of(&mut h, HEAP_PAGE_BYTES, A, A_RAW, 1);
        rooted_record_of(&mut h, HEAP_PAGE_BYTES, B, B_RAW, 2);
        h.alloc(2, HEAP_PAGE_BYTES, C);
        h.value(Src::Raw(C));
        h.keep(C_RAW);
        h.mark_start();
        h.root(C);
        h.g.mov_imm64(R::V0, 3);
        h.g.call_label(h.l.root_pop_n);
        h.g.call_label(h.l.flush_satb);
        for (slot, label) in [(A, "a"), (B, "b"), (C, "c")] {
            h.report(label, |h| h.value(Src::Root(slot)));
        }
        h.report("marked_a", |h| h.marked(Src::Raw(A_RAW)));
        h.report("marked_b", |h| h.marked(Src::Raw(B_RAW)));
        h.report("marked_c", |h| h.marked(Src::Raw(C_RAW)));
        h.value(Src::Raw(C_RAW));
        h.keep(C);
        h.root(C);
        h.report("reused", |h| {
            h.value(Src::Raw(C));
            h.g.load_rbp_slot(R::V1, super::slot_offset(A));
            h.g.sub_reg_reg(R::V0, R::V1);
        });
        h.drain_marks();
    }
    let o = run(probe, 0, false);
    for key in ["a", "b", "c", "marked_c", "reused"] {
        assert_eq!(o.get(key), 0, "{}", o.text());
    }
    for key in ["marked_a", "marked_b"] {
        assert_eq!(o.get(key), 1, "{}", o.text());
    }
}

/// A mark cycle starts with A and B rooted. Before the marker has visited
/// the cells, B's cell is popped and A's cell is overwritten with C. The
/// three records are Old, which is what the Old lane marks.
fn lose_roots_while_marking(g: &mut X64Runtime, _arg: u64) {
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
fn barriers_reject_interiors_and_retired_payloads() {
    use crate::gc_codegen::production::test_support::emit_collection;
    use crate::portable_asm::{PortableAsm, Reg as R};

    fn invalid(g: &mut X64Runtime, scenario: u64) {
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
        } else if scenario == 3 {
            // Valid mark and remembered colors with a reserved bit set.
            h.g.mov_imm64(R::V0, 0x1532);
            h.g.call_label(h.l.field_load);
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

    for scenario in 0..4 {
        let output = super::run_output(invalid, scenario, false, false);
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert_eq!(output.status.code(), Some(1), "{stderr}");
        let message = if scenario == 3 {
            "invalid managed reference in slow field load"
        } else {
            "runtime invariant violated"
        };
        assert!(stderr.contains(message), "{stderr}");
    }
}

#[test]
fn a_large_allocation_traces_old_before_falling_back_to_full_relocation() {
    fn probe(g: &mut X64Runtime, fragmented: u64) {
        let mut h = H::begin(g);
        let live = if fragmented != 0 { 12 } else { 24 };
        h.alloc(1, live << 20, 0);
        h.set_scalar(Src::Raw(0), 0, MAGIC_A);
        h.root(0);
        h.report("before", |h| h.value(Src::Root(0)));
        if fragmented != 0 {
            h.alloc(1, 14 << 20, 1);
            h.alloc(1, 14 << 20, 1);
            h.root(1);
            h.alloc(1, 14 << 20, 1);
            h.alloc(1, 1 << 20, 1);
            h.root(1);
        } else {
            h.alloc(1, 28 << 20, 1);
        }
        h.alloc(1, 24 << 20, 2);
        h.report_counter("full", Counter::FullCollections);
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.report("after", |h| h.value(Src::Root(0)));
        h.report("kept_payload", |h| h.load(Src::Root(0), 0));
    }

    for fragmented in 0..=1 {
        let output = run(probe, fragmented, false);
        assert_eq!(output.get("full"), fragmented as i64);
        assert_eq!(output.get("phase_open"), 0);
        assert_eq!(output.get("before") != output.get("after"), fragmented != 0);
        assert_eq!(output.get("kept_payload"), MAGIC_A as i64);
    }
}

#[test]
fn young_promotion_reserve_excludes_unused_page_tails() {
    use crate::gc_codegen::production::ObjectHeader;
    use crate::gc_codegen::production::test_support::emit_collection;

    fn probe(g: &mut X64Runtime, _: u64) {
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
fn canceled_old_copy_protects_the_page_of_its_header() {
    use crate::gc_codegen::production::test_support::{
        emit_canceled_old_header, emit_old_header_tag,
    };

    fn probe(g: &mut X64Runtime, _: u64) {
        let mut h = H::begin(g);
        emit_canceled_old_header(h.g);
        for (page, label) in ["first", "second", "third"].into_iter().enumerate() {
            h.report(label, |h| emit_old_header_tag(h.g, page));
        }
    }

    let output = run(probe, 0, false);
    assert_eq!(output.get("first"), 1);
    assert_eq!(output.get("second"), 0);
    assert_eq!(output.get("third"), 0);
}

#[test]
fn remembered_field_colors_follow_the_young_epoch() {
    use crate::gc_abi::REMEMBERED_MASK;
    use crate::gc_codegen::production::test_support::emit_collection;

    fn probe(g: &mut X64Runtime, _: u64) {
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
fn pointer_fields_store_encoded_offsets_and_heal_them_during_relocation() {
    use crate::gc_abi::{HEAP_PAGE_BYTES, Phase, PhaseSnapshot};
    use crate::gc_codegen::production::test_support::{emit_collection, emit_full_collection};

    fn probe(g: &mut X64Runtime, _: u64) {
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
fn heap_verification_rejects_a_reference_to_an_aligned_object_interior() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::portable_asm::{PortableAsm, Reg as R};

    fn corrupt(g: &mut X64Runtime, ptr_bytes: u64) {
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
        assert!(stderr.contains("missing reference target"), "{stderr}");
    }
}

#[test]
fn heap_verification_rejects_corrupt_young_and_old_headers() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::gc_codegen::production::ObjectHeader;
    use crate::portable_asm::{PortableAsm, Reg as R};
    use std::mem::{offset_of, size_of};

    fn corrupt(g: &mut X64Runtime, scenario: u64) {
        let mut h = H::begin(g);
        let size = if scenario == 0 { 16 } else { HEAP_PAGE_BYTES };
        h.alloc(1, size, 0);
        h.value(Src::Raw(0));
        let (field, bad_value) = if scenario == 2 {
            // A published object of the program with an absurd size.
            (offset_of!(ObjectHeader, about), (u64::MAX << 8) | 0b10_0010)
        } else {
            (offset_of!(ObjectHeader, descriptor_id), 99)
        };
        h.g.mov_imm64(R::V1, bad_value);
        h.g.store_ptr(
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
