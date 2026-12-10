//! Completion-plan step 2.4: the inline store fast path, driven through the
//! x86 Linux store site (`H::store_fast`). Every run is a `--gc-verify`
//! build, so `field_store_check` checks each hit (lanes idle, a certified
//! remap-good old word in an Old holder, a null or Young value, the slot
//! remembered when no phase is open), and `slow_stores` counts the misses.
use super::{H, Observed, Src};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, REMEMBERED_MASK};
use crate::gc_codegen::production::test_support::{Counter, counter_offset, emit_collection};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};

const A: u32 = 0;
const Y1: u32 = 1;
const Y2: u32 = 2;
const X: u32 = 3;
const Y: u32 = 4;
const HOLD: u32 = 5;
/// Mismatches seen by the race loops (a raw counter, never a pointer).
const BAD: u32 = 6;
/// Odd scalars: `--gc-verify` reads a record's words as field words, and
/// an odd word is an external reference outside the heap.
const MAGIC_1: u64 = 0x1111;
const MAGIC_2: u64 = 0x2223;

fn young(h: &mut H, slot: u32, magic: u64) {
    h.alloc(2, 16, slot);
    h.set_scalar(Src::Raw(slot), 1, magic);
}

fn rooted_young(h: &mut H, slot: u32, magic: u64) {
    young(h, slot, magic);
    h.root(slot);
}

fn slow(h: &mut H, name: &str) {
    h.report_counter(name, Counter::SlowStores);
}

fn run_verified(probe: fn(&mut NativeCodeGenerator, u64), worker: bool) -> Observed {
    run_race(probe, worker, false)
}

/// `hold_marks`: the probe raises the mark trigger out of reach, so no
/// lane starts and stores can hit between flips.
fn run_race(probe: fn(&mut NativeCodeGenerator, u64), worker: bool, hold_marks: bool) -> Observed {
    super::observe(super::run_output(
        probe,
        u64::from(hold_marks),
        worker,
        true,
    ))
}

/// The remembered bits of a word: 0x10 or 0x20 certified, 0x30 not.
fn remembered(word: i64) -> u64 {
    word as u64 & u64::from(REMEMBERED_MASK)
}

/// An Old holder A (a page-sized record, allocated in Old) and two Young
/// referents. The first Young store into a slot misses (null old word) and
/// certifies it; every later Young or null store into that slot hits until
/// the next Young flip, which heals the slot to an uncertified word. An
/// Old value misses even in a certified slot (the Old edge must be
/// recorded) and leaves the slot uncertified. Values stored by hits stay
/// alive through the remembered set across the flips.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_certified_slot_skips_reregistration_until_the_next_flip() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.root(A);
        rooted_young(&mut h, Y1, MAGIC_1);
        rooted_young(&mut h, Y2, MAGIC_2);
        h.report("a_old", |h| h.is_old(Src::Root(A)));
        h.report("y_old", |h| h.is_old(Src::Root(Y1)));
        h.report_counter("len_0", Counter::RemsetLen);
        slow(&mut h, "slow_0");
        h.store_fast(Src::Root(A), 0, Src::Root(Y1));
        slow(&mut h, "slow_first");
        h.report("certified", |h| h.load(Src::Root(A), 0));
        h.report_counter("epoch", Counter::RemsetEpoch);
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        h.repeat(100, |h| {
            h.store_fast(Src::Root(A), 0, Src::Root(Y1));
            h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        });
        slow(&mut h, "slow_repeats");
        h.report("repeated", |h| h.load(Src::Root(A), 0));
        h.g.call_label(h.l.flush_remembered);
        h.report_counter("len_repeats", Counter::RemsetLen);
        h.report("entry0_is_a0", |h| h.entry_is_slot(0, Src::Root(A), 0));
        // Null hits and drops the certification; the next Young store
        // misses on the null old word and re-registers (a no-op: the slot
        // is still in the set).
        h.store_fast(Src::Root(A), 0, Src::Null);
        slow(&mut h, "slow_null");
        h.report("nulled", |h| h.load(Src::Root(A), 0));
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        slow(&mut h, "slow_after_null");
        // An Old value never hits.
        h.store_fast(Src::Root(A), 1, Src::Root(Y1));
        h.store_fast(Src::Root(A), 1, Src::Root(A));
        slow(&mut h, "slow_old_value");
        h.report("old_value", |h| h.load(Src::Root(A), 1));
        h.store_fast(Src::Root(A), 1, Src::Root(Y1));
        h.store_fast(Src::Root(A), 1, Src::Root(Y1));
        slow(&mut h, "slow_recertified");
        h.g.call_label(h.l.flush_remembered);
        h.report_counter("len_before_flip", Counter::RemsetLen);
        // The flip: within the relocation phase the old words carry a
        // stale remap color and every store misses.
        emit_collection(h.g, &h.l);
        h.report_counter("phase_open", Counter::PhaseOpen);
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        slow(&mut h, "slow_in_phase");
        h.settle();
        // A.0 was re-stored (and certified) in the new epoch: it hits.
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        slow(&mut h, "slow_a0_after_flip");
        // A.1 was healed by the scan (uncertified): one miss, then hits.
        h.report("healed", |h| h.load(Src::Root(A), 1));
        h.store_fast(Src::Root(A), 1, Src::Root(Y1));
        slow(&mut h, "slow_a1_after_flip");
        h.store_fast(Src::Root(A), 1, Src::Root(Y1));
        slow(&mut h, "slow_a1_again");
        // Only A's slots keep Y1 and Y2 alive from here on.
        h.pop_root();
        h.pop_root();
        h.gc_more(2);
        h.settle();
        h.report("a0_magic", |h| h.deref_field(Src::Root(A), 0, 1));
        h.report("a1_magic", |h| h.deref_field(Src::Root(A), 1, 1));
    }

    let o = run_verified(probe, false);
    let text = o.text();
    let get = |name: &str| o.get(name);
    assert_eq!((get("a_old"), get("y_old")), (1, 0), "{text}");
    assert_eq!(
        get("slow_first"),
        get("slow_0") + 1,
        "null old word: {text}"
    );
    let certified = 0x10u64 << (get("epoch") as u64 & 1);
    assert_eq!(remembered(get("certified")), certified, "{text}");
    assert_eq!(get("slow_repeats"), get("slow_first"), "201 hits: {text}");
    assert_eq!(
        remembered(get("repeated")),
        certified,
        "a hit keeps the certification: {text}"
    );
    assert_eq!(get("len_repeats"), get("len_0") + 1, "{text}");
    assert_eq!(get("entry0_is_a0"), 1, "{text}");
    assert_eq!(get("slow_null"), get("slow_repeats"), "a null hit: {text}");
    assert_eq!(get("nulled"), 0, "{text}");
    assert_eq!(
        get("slow_after_null"),
        get("slow_null") + 1,
        "one miss, then a hit: {text}"
    );
    assert_eq!(get("slow_old_value"), get("slow_after_null") + 2, "{text}");
    assert_eq!(remembered(get("old_value")), 0x30, "{text}");
    assert_eq!(get("slow_recertified"), get("slow_old_value") + 1, "{text}");
    assert_eq!(get("len_before_flip"), get("len_0") + 2, "{text}");
    assert_eq!(get("phase_open"), 1, "{text}");
    assert_eq!(get("slow_in_phase"), get("slow_recertified") + 1, "{text}");
    assert_eq!(get("slow_a0_after_flip"), get("slow_in_phase"), "{text}");
    assert_eq!(remembered(get("healed")), 0x30, "{text}");
    assert_eq!(
        get("slow_a1_after_flip"),
        get("slow_a0_after_flip") + 1,
        "{text}"
    );
    assert_eq!(get("slow_a1_again"), get("slow_a1_after_flip"), "{text}");
    assert_eq!(get("a0_magic"), MAGIC_2 as i64, "{text}");
    assert_eq!(get("a1_magic"), MAGIC_1 as i64, "{text}");
}

/// While either lane marks, the store mask holds that lane's whole mark
/// field, so even a slot certified in the current epoch misses and
/// `field_store` runs SATB. Once the Old lane finishes, the slot (certified
/// again by the marking-time store, same epoch) hits again.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn marking_sends_every_store_to_the_slow_path() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.root(A);
        rooted_young(&mut h, Y1, MAGIC_1);
        rooted_young(&mut h, Y2, MAGIC_2);
        h.store_fast(Src::Root(A), 0, Src::Root(Y1));
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        slow(&mut h, "slow_idle");
        h.mark_start();
        h.report_counter("old_marking", Counter::MarkActive);
        h.store_fast(Src::Root(A), 0, Src::Root(Y1));
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        slow(&mut h, "slow_old_mark");
        h.report("old_mark_word", |h| h.load(Src::Root(A), 0));
        h.drain_marks();
        h.g.call_label(h.l.mark_finish);
        h.report_counter("old_finished", Counter::MarkActive);
        h.store_fast(Src::Root(A), 0, Src::Root(Y1));
        slow(&mut h, "slow_old_finished");
        h.young_mark_start();
        h.report_counter("young_marking", Counter::YoungMarkActive);
        h.store_fast(Src::Root(A), 0, Src::Root(Y2));
        h.store_fast(Src::Root(A), 0, Src::Root(Y1));
        slow(&mut h, "slow_young_mark");
        h.report_counter("store_bad", Counter::StoreBad);
        h.report("young_mark_word", |h| h.load(Src::Root(A), 0));
        h.report("a0_magic", |h| h.deref_field(Src::Root(A), 0, 1));
    }

    let o = run_verified(probe, false);
    let text = o.text();
    let get = |name: &str| o.get(name);
    assert_eq!(get("old_marking"), 1, "{text}");
    assert_eq!(get("slow_old_mark"), get("slow_idle") + 2, "{text}");
    assert_eq!(get("old_finished"), 0, "{text}");
    assert_eq!(get("slow_old_finished"), get("slow_old_mark"), "{text}");
    assert_eq!(get("young_marking"), 1, "{text}");
    assert_eq!(
        get("slow_young_mark"),
        get("slow_old_finished") + 2,
        "{text}"
    );
    let young = u64::from(crate::gc_abi::YOUNG_MARK_MASK);
    assert_eq!(get("store_bad") as u64 & young, young, "{text}");
    // Words written while a lane marks are certified but never pass.
    for word in ["old_mark_word", "young_mark_word"] {
        assert_ne!(remembered(get(word)), 0x30, "{word}: {text}");
    }
    assert_ne!(get("young_mark_word") as u64 & get("store_bad") as u64, 0);
    assert_eq!(get("a0_magic"), MAGIC_1 as i64, "{text}");
}

/// Count a mismatch in `BAD` unless V0 == `magic`.
fn expect(h: &mut H, magic: u64) {
    let good = h.g.create_text_label();
    h.g.cmp_reg_imm32(R::V0, magic as i32);
    h.g.jcc_label(C::Equal, good);
    h.value(Src::Raw(BAD));
    h.g.add_reg_imm32(R::V0, 1);
    h.keep(BAD);
    h.g.bind_text_label(good);
}

/// An Old holder X made the honest way (two collections) for the race runs.
/// With the Young lane running from its watermark to each flip (the
/// harness allocates fast, so the adaptive trigger moves to the flip) every
/// store misses; `hold_marks` keeps both lanes from starting.
fn old_holder(h: &mut H, hold_marks: u64) {
    if hold_marks != 0 {
        h.g.mov_imm64(R::V0, u64::from(u32::MAX));
        h.g.store_ptr_disp32(R::V3, counter_offset(Counter::MarkTriggerPages), R::V0);
    }
    h.g.mov_imm64(R::V0, 0);
    h.keep(BAD);
    h.alloc(2, 16, X);
    h.root(X);
    h.gc_until(2);
    h.settle();
}

fn report_race(h: &mut H) {
    h.report("bad", |h| h.value(Src::Raw(BAD)));
    h.report("x_old", |h| h.is_old(Src::Root(X)));
    h.report_counter("len", Counter::RemsetLen);
    h.report_counter("collections", Counter::Collections);
    h.report_counter("flips", Counter::RemsetFlips);
    h.report_counter("worker_scanned", Counter::WorkerScanned);
    slow(h, "slow");
    h.report_counter("young_marks", Counter::YoungMarksStarted);
}

fn assert_race(o: &Observed, stores: i64, hold_marks: bool) {
    let text = o.text();
    if hold_marks {
        assert_eq!(o.get("young_marks"), 0, "{text}");
        assert!(o.get("slow") < stores / 2, "most stores hit: {text}");
    }
    assert_eq!(o.get("bad"), 0, "{text}");
    assert_eq!(o.get("x_old"), 1, "{text}");
    assert!(o.get("len") <= 1, "{text}");
    assert!(o.get("collections") >= 5, "{text}");
    assert!(o.get("flips") >= 5, "{text}");
    assert!(
        o.get("worker_scanned") > 0,
        "the worker must have run: {text}"
    );
    // Report how many stores hit; the count depends on the interleaving.
    eprintln!(
        "store fast path (marks held: {hold_marks}): {} of {stores} stores missed",
        o.get("slow")
    );
}

/// Race (a), review focus 1: the only reference to a Young object lives in
/// an Old slot, and the mutator keeps storing that same referent back
/// through the store fast path while the worker relocates it, promotes it
/// (after its second survival) and flips the remembered sets. A hit must
/// never leave the slot unremembered while it holds a Young referent (the
/// referent would be freed) and an Old referent must miss (verify checks
/// each hit).
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn an_only_old_to_young_reference_races_promotion_and_the_remset_flip() {
    const ROUNDS: u64 = 800;
    const RESTORES: u64 = 4;

    fn probe(g: &mut NativeCodeGenerator, hold_marks: u64) {
        let mut h = H::begin(g);
        old_holder(&mut h, hold_marks);
        h.repeat(ROUNDS, |h| {
            young(h, Y, MAGIC_1);
            h.store_fast(Src::Root(X), 0, Src::Raw(Y));
            for _ in 0..RESTORES {
                h.alloc(1, 60000, HOLD);
                h.restore_fast(Src::Root(X), 0);
                h.restore_fast(Src::Root(X), 0);
                h.deref_field(Src::Root(X), 0, 1);
                expect(h, MAGIC_1);
            }
        });
        h.settle();
        h.report("magic", |h| h.deref_field(Src::Root(X), 0, 1));
        report_race(&mut h);
    }

    for hold_marks in [false, true] {
        let o = run_race(probe, true, hold_marks);
        assert_eq!(o.get("magic"), MAGIC_1 as i64, "{}", o.text());
        assert_race(&o, (ROUNDS * (1 + 2 * RESTORES)) as i64, hold_marks);
    }
}

/// Race (b), review focus 2: the relocation scan and the load barrier heal
/// an Old slot (a CAS against the word they read) while the mutator
/// really updates the same slot through the store fast path. The update
/// must win or be re-decided, never be overwritten by a stale heal, and
/// the slot must stay remembered.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn self_heal_races_a_real_update_of_the_same_slot() {
    const ROUNDS: u64 = 1500;

    fn probe(g: &mut NativeCodeGenerator, hold_marks: u64) {
        let mut h = H::begin(g);
        old_holder(&mut h, hold_marks);
        h.repeat(ROUNDS, |h| {
            young(h, Y, MAGIC_1);
            h.store_fast(Src::Root(X), 0, Src::Raw(Y));
            h.alloc(1, 60000, HOLD);
            // A self-heal (a stale word after a flip) racing the worker's.
            h.deref_field(Src::Root(X), 0, 1);
            expect(h, MAGIC_1);
            young(h, Y, MAGIC_2);
            h.store_fast(Src::Root(X), 0, Src::Raw(Y));
            h.deref_field(Src::Root(X), 0, 1);
            expect(h, MAGIC_2);
            h.alloc(1, 60000, HOLD);
            h.deref_field(Src::Root(X), 0, 1);
            expect(h, MAGIC_2);
        });
        h.settle();
        h.report("magic", |h| h.deref_field(Src::Root(X), 0, 1));
        report_race(&mut h);
    }

    for hold_marks in [false, true] {
        let o = run_race(probe, true, hold_marks);
        assert_eq!(o.get("magic"), MAGIC_2 as i64, "{}", o.text());
        assert_race(&o, (ROUNDS * 2) as i64, hold_marks);
    }
}
