//! Step 2.5: a mutator's remembered batch held past the end of its epoch
//! is re-recorded at the current epoch instead of failing
//! (`production/remset_lease.rs`). The harness holds its own batch back
//! from the flushes a collection runs, which production code never does,
//! so the flush after the collection finds a stale batch.
use super::{H, Src, observe, run, run_output};
use crate::NativeCodeGenerator;
use crate::gc_codegen::production::test_support::{
    Counter, emit_collection, emit_full_collection, emit_hold_remembered_batch,
    emit_resume_remembered_batch,
};
use crate::portable_asm::PortableAsm;

const X: u32 = 0;
const W: u32 = 1;
const Y: u32 = 2;
const HELD: u32 = 3;
const MAGIC_Y: u64 = 0x7a7a;
/// `--gc-verify` checks every record field as a reference: an odd word is
/// a tagged external pointer, which it accepts and no collector moves.
const MAGIC_ODD: u64 = 0x7a7b;

fn young(h: &mut H, slot: u32, magic: u64) {
    h.alloc(2, 16, slot);
    h.set_scalar(Src::Raw(slot), 1, magic);
}

/// An Old record X (`fields` words) and a Young record Y, rooted after X
/// so that `pop_root` drops it.
fn old_holder_and_rooted_young(h: &mut H, fields: u64) {
    h.alloc(2, fields * 8, X);
    h.root(X);
    h.gc_until(2);
    h.settle();
    young(h, Y, MAGIC_Y);
    h.root(Y);
}

/// Hold the batch, run `collect`, and give the batch back.
fn hold_across(h: &mut H, collect: fn(&mut H)) {
    emit_hold_remembered_batch(h.g);
    h.keep(HELD);
    collect(h);
    h.value(Src::Raw(HELD));
    emit_resume_remembered_batch(h.g);
}

fn young_flip(h: &mut H) {
    emit_collection(h.g, &h.l);
}

fn full_flip(h: &mut H) {
    emit_full_collection(h.g, &h.l);
}

/// Drop Y's root, then let two collections pass: Y lives on only through
/// the remembered slot `field` of X.
fn only_the_slot_keeps(h: &mut H, field: u32, name: &str) {
    h.settle();
    h.pop_root();
    h.gc_more(2);
    h.settle();
    h.report(name, |h| h.deref_field(Src::Root(X), field, 1));
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_stale_batch_is_rerecorded_at_the_current_epoch() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        old_holder_and_rooted_young(&mut h, 2);
        h.store(Src::Root(X), 0, Src::Root(Y), true);
        h.report_counter("epoch_stamped", Counter::RemsetEpoch);
        hold_across(&mut h, young_flip);
        // The flip never saw the slot: X.0 still names Y's from-space copy.
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.report_counter("len_before_flush", Counter::RemsetLen);
        h.g.call_label(h.l.flush_remembered);
        h.report_counter("epoch_now", Counter::RemsetEpoch);
        h.report_counter("rerecorded", Counter::RemsetRerecorded);
        h.report_counter("stale_dropped", Counter::RemsetStaleDropped);
        h.report_counter("len_after_flush", Counter::RemsetLen);
        h.report("entry0_is_x_f0", |h| h.entry_is_slot(0, Src::Root(X), 0));
        h.report("word", |h| h.load(Src::Root(X), 0));
        only_the_slot_keeps(&mut h, 0, "retained");
        h.report_counter("unmarked_copied", Counter::Unmarked);
    }
    let o = run(probe, 0, false);
    let stamped = o.get("epoch_stamped");
    let now = o.get("epoch_now");
    assert_eq!(now, stamped + 1, "{}", o.text());
    assert_eq!(o.get("phase_open"), 1, "{}", o.text());
    assert_eq!(o.get("len_before_flush"), 0, "{}", o.text());
    assert_eq!(o.get("rerecorded"), 1, "{}", o.text());
    assert_eq!(o.get("stale_dropped"), 0, "{}", o.text());
    assert_eq!(o.get("len_after_flush"), 1, "{}", o.text());
    assert_eq!(o.get("entry0_is_x_f0"), 1, "{}", o.text());
    // Healed to the current color and certified for the current parity
    // alone: the slot is remembered in this epoch.
    let remembered = o.get("word") & i64::from(crate::gc_abi::REMEMBERED_MASK);
    assert_eq!(remembered, 0x10 << (now & 1), "{}", o.text());
    assert_eq!(o.get("retained"), MAGIC_Y as i64, "{}", o.text());
    assert_eq!(o.get("unmarked_copied"), 0, "{}", o.text());
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_stale_batch_drops_slots_overwritten_with_old_or_null() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, 16, W);
        h.root(W);
        old_holder_and_rooted_young(&mut h, 4);
        h.report("w_old", |h| h.is_old(Src::Root(W)));
        for field in 0..3 {
            h.store(Src::Root(X), field, Src::Root(Y), true);
        }
        hold_across(&mut h, young_flip);
        h.store(Src::Root(X), 0, Src::Null, true);
        h.store(Src::Root(X), 1, Src::Root(W), true);
        h.g.call_label(h.l.flush_remembered);
        h.report_counter("rerecorded", Counter::RemsetRerecorded);
        h.report_counter("stale_dropped", Counter::RemsetStaleDropped);
        h.report_counter("len_after_flush", Counter::RemsetLen);
        h.report("entry0_is_x_f2", |h| h.entry_is_slot(0, Src::Root(X), 2));
        only_the_slot_keeps(&mut h, 2, "retained");
        h.report("nulled", |h| h.load(Src::Root(X), 0));
        h.report("old_kept", |h| h.field_is(Src::Root(X), 1, Src::Root(W)));
    }
    let o = run(probe, 0, false);
    assert_eq!(o.get("w_old"), 1, "{}", o.text());
    assert_eq!(o.get("rerecorded"), 1, "{}", o.text());
    assert_eq!(o.get("stale_dropped"), 2, "{}", o.text());
    assert_eq!(o.get("len_after_flush"), 1, "{}", o.text());
    assert_eq!(o.get("entry0_is_x_f2"), 1, "{}", o.text());
    assert_eq!(o.get("retained"), MAGIC_Y as i64, "{}", o.text());
    assert_eq!(o.get("nulled"), 0, "{}", o.text());
    assert_eq!(o.get("old_kept"), 1, "{}", o.text());
}

/// A full collection moves every Old holder: the held batch's addresses
/// are dropped unread, and the collection itself registered the moved
/// slot, which keeps Y alive.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_stale_batch_from_before_an_old_move_is_dropped_unread() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        old_holder_and_rooted_young(&mut h, 2);
        h.store(Src::Root(X), 0, Src::Root(Y), true);
        hold_across(&mut h, full_flip);
        h.report_counter("full_collections", Counter::FullCollections);
        h.g.call_label(h.l.flush_remembered);
        h.report_counter("rerecorded", Counter::RemsetRerecorded);
        h.report_counter("stale_dropped", Counter::RemsetStaleDropped);
        only_the_slot_keeps(&mut h, 0, "retained");
    }
    let o = run(probe, 0, false);
    assert!(o.get("full_collections") >= 1, "{}", o.text());
    assert_eq!(o.get("rerecorded"), 0, "{}", o.text());
    assert_eq!(o.get("stale_dropped"), 1, "{}", o.text());
    assert_eq!(o.get("retained"), MAGIC_Y as i64, "{}", o.text());
}

/// With the real worker thread relocating concurrently and `--gc-verify`
/// on, the mutator re-records a held batch of eight slots after every
/// collection while the worker's scan consumes the same slots' published
/// entries. Each slot is published before the batch is held, so the flip
/// sees it; the race is between the re-record and the scan's
/// forget/re-register of the same slot.
fn racing_rerecord(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    h.alloc(2, 64, X);
    h.root(X);
    h.gc_until(2);
    h.settle();
    h.repeat(200, |h| {
        young(h, Y, MAGIC_ODD);
        for field in 0..8 {
            h.store(Src::Root(X), field, Src::Raw(Y), true);
        }
        h.g.call_label(h.l.flush_remembered);
        for field in 0..8 {
            h.store(Src::Root(X), field, Src::Raw(Y), true);
        }
        hold_across(h, |h| h.gc_more(1));
        h.g.call_label(h.l.flush_remembered);
    });
    h.settle();
    h.gc_more(2);
    h.settle();
    for field in [0, 7] {
        h.report(&format!("magic{field}"), |h| {
            h.deref_field(Src::Root(X), field, 1)
        });
    }
    h.report_counter("rerecorded", Counter::RemsetRerecorded);
    h.report_counter("stale_dropped", Counter::RemsetStaleDropped);
    h.report_counter("len", Counter::RemsetLen);
    h.report_counter("worker_scanned", Counter::WorkerScanned);
}

#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_stale_batch_is_rerecorded_while_the_worker_scans_the_same_slots() {
    let o = observe(run_output(racing_rerecord, 0, true, true));
    for field in [0, 7] {
        assert_eq!(
            o.get(&format!("magic{field}")),
            MAGIC_ODD as i64,
            "{}",
            o.text()
        );
    }
    // A rendezvous that parks the mutator between its stores and the hold
    // publishes part of a batch at the then-current epoch.
    let stale = o.get("rerecorded") + o.get("stale_dropped");
    assert!(stale > 0 && stale <= 200 * 8, "{}", o.text());
    assert!(o.get("rerecorded") > 0, "{}", o.text());
    assert!(o.get("len") <= 8, "{}", o.text());
    assert!(o.get("worker_scanned") > 0, "the worker must have run");
}
