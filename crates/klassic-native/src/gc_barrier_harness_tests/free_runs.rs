//! Completion plan step 3.4: free Old runs take every object kind. A
//! pointer record and a pointer list placed into a cleared extent keep
//! their Young referents (through the remembered set) across an Old mark
//! and Young flips, under the exit verifier. Scalars are odd so the
//! verifier does not read them as references.
use super::{H, Src};
use crate::NativeCodeGenerator;
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::gc_codegen::production::test_support::{Counter, emit_collection, emit_scan_budget};
use crate::portable_asm::PortableAsm;

const DEAD: u32 = 0;
const RECORD: u32 = 1;
const LIST: u32 = 2;
const CHILD: u32 = 3;
const ELEMENT: u32 = 4;
const GUARD: u32 = 5;
const DEAD_TOO: u32 = 6;
const GUARD_TOO: u32 = 7;
const LATER: u32 = 8;
const RECORD_SCALAR: u64 = 113;
const LIST_LENGTH: u64 = 3;
const CHILD_MAGIC: u64 = 0x7a7b;
const ELEMENT_MAGIC: u64 = 0x5153;

/// A Young record whose word 1 is `magic`.
fn young(h: &mut H, slot: u32, magic: u64) {
    h.alloc(2, 16, slot);
    h.set_scalar(Src::Raw(slot), 1, magic);
}

/// An Old mark the next Young flip adopts, then the reclamation job that
/// prepares the dead extents.
fn mark_and_flip(h: &mut H) {
    h.mark_start();
    h.drain_marks();
    emit_collection(h.g, &h.l);
    h.settle();
    h.g.call_label(h.l.reclaim_all);
}

fn report_children(h: &mut H, stage: &str) {
    h.report(&format!("record_child_{stage}"), |h| {
        h.deref_field(Src::Root(RECORD), 1, 1)
    });
    h.report(&format!("list_child_{stage}"), |h| {
        h.deref_field(Src::Root(LIST), 1, 1)
    });
}

const STAGES: [&str; 3] = ["placed", "after_mark", "later"];

fn assert_children(output: &super::Observed) {
    for stage in STAGES {
        let text = output.text();
        let record = output.get(&format!("record_child_{stage}"));
        let list = output.get(&format!("list_child_{stage}"));
        assert_eq!(record, CHILD_MAGIC as i64, "{stage}: {text}");
        assert_eq!(list, ELEMENT_MAGIC as i64, "{stage}: {text}");
    }
    assert_eq!(output.get("record_scalar"), RECORD_SCALAR as i64);
    assert_eq!(output.get("list_length"), LIST_LENGTH as i64);
    assert_eq!(output.get("unmarked_copied"), 0, "{}", output.text());
    assert_eq!(output.get("full_collections"), 0, "{}", output.text());
}

/// The rest of both probes: an Old mark and Young flips with the holders
/// in reused runs. The holders' children are rooted only through them.
fn mark_and_age(h: &mut H) {
    report_children(h, "placed");
    mark_and_flip(h);
    report_children(h, "after_mark");
    h.gc_more(2);
    h.settle();
    report_children(h, "later");
    h.report("record_scalar", |h| h.load(Src::Root(RECORD), 0));
    h.report("list_length", |h| h.load(Src::Root(LIST), 0));
    h.report_counter("unmarked_copied", Counter::Unmarked);
    h.report_counter("full_collections", Counter::FullCollections);
}

/// The worker promotes a record and a list into a cleared extent, below
/// the Old Cheney cursor. Their children are copied in the same phase and
/// stay Young: the phase's hole list must forward and remember them.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_record_and_a_list_promoted_into_a_free_run_keep_their_young_referents() {
    const LARGE: u64 = HEAP_PAGE_BYTES * 4;
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, LARGE, DEAD);
        h.report("hole", |h| h.value(Src::Raw(DEAD)));
        h.alloc(2, 32, RECORD);
        h.set_scalar(Src::Raw(RECORD), 0, RECORD_SCALAR);
        h.root(RECORD);
        h.alloc(4, 32, LIST);
        h.set_scalar(Src::Raw(LIST), 0, LIST_LENGTH);
        h.root(LIST);
        mark_and_flip(&mut h);

        // Younger children: they are copied, not promoted, by the flip
        // that promotes their holders.
        young(&mut h, CHILD, CHILD_MAGIC);
        h.store(Src::Root(RECORD), 1, Src::Raw(CHILD), true);
        young(&mut h, ELEMENT, ELEMENT_MAGIC);
        h.store(Src::Root(LIST), 1, Src::Raw(ELEMENT), true);
        emit_collection(h.g, &h.l);
        h.g.call_label(h.l.lock);
        emit_scan_budget(h.g, u64::MAX);
        h.g.call_label(h.l.worker_cheney);
        h.g.call_label(h.l.unlock);
        h.settle();
        h.g.call_label(h.l.reclaim_all);
        h.report("record", |h| h.value(Src::Root(RECORD)));
        h.report("list", |h| h.value(Src::Root(LIST)));
        h.report("record_child_old", |h| h.field_is_old(Src::Root(RECORD), 1));
        h.report("list_child_old", |h| h.field_is_old(Src::Root(LIST), 1));
        h.report_counter("pointer_objects", Counter::OldReusePointerObjects);
        mark_and_age(&mut h);
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        let hole = output.get("hole")..output.get("hole") + LARGE as i64;
        assert!(hole.contains(&output.get("record")), "{text}");
        assert!(hole.contains(&output.get("list")), "{text}");
        assert_eq!(output.get("pointer_objects"), 2, "{text}");
        assert_eq!(output.get("record_child_old"), 0, "{text}");
        assert_eq!(output.get("list_child_old"), 0, "{text}");
        assert_children(&output);
    }
}

/// A large record and a large list allocate directly into two cleared
/// extents of exactly their size. Their fields start zeroed and stores
/// register Young children. A later mark must not offer either extent
/// again while the objects live.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_large_record_and_list_reuse_exact_extents_and_remember_their_fields() {
    const BYTES: u64 = HEAP_PAGE_BYTES * 2;
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, DEAD);
        h.report("first_hole", |h| h.value(Src::Raw(DEAD)));
        h.alloc(1, BYTES, GUARD);
        h.root(GUARD);
        h.alloc(1, BYTES, DEAD_TOO);
        h.report("second_hole", |h| h.value(Src::Raw(DEAD_TOO)));
        h.alloc(1, BYTES, GUARD_TOO);
        h.root(GUARD_TOO);
        mark_and_flip(&mut h);

        h.alloc(2, BYTES, RECORD);
        h.root(RECORD);
        h.alloc(4, BYTES, LIST);
        h.root(LIST);
        h.report("record", |h| h.value(Src::Root(RECORD)));
        h.report("list", |h| h.value(Src::Root(LIST)));
        h.report("zeroed", |h| {
            h.load(Src::Root(RECORD), (BYTES / 8 - 1) as u32)
        });
        h.report_counter("pointer_objects", Counter::OldReusePointerObjects);
        h.set_scalar(Src::Root(RECORD), 0, RECORD_SCALAR);
        h.set_scalar(Src::Root(LIST), 0, LIST_LENGTH);
        young(&mut h, CHILD, CHILD_MAGIC);
        h.store(Src::Root(RECORD), 1, Src::Raw(CHILD), true);
        young(&mut h, ELEMENT, ELEMENT_MAGIC);
        h.store(Src::Root(LIST), 1, Src::Raw(ELEMENT), true);
        mark_and_age(&mut h);

        // Both extents hold live objects: a same-size request bumps.
        h.report_counter("reused_before", Counter::OldReusedAllocations);
        h.alloc(1, BYTES, LATER);
        h.report_counter("reused_after", Counter::OldReusedAllocations);
        h.report("later", |h| h.value(Src::Raw(LATER)));
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        let holes = [output.get("first_hole"), output.get("second_hole")];
        let placed = [output.get("record"), output.get("list")];
        for object in placed {
            assert!(holes.contains(&object), "{text}");
        }
        assert_ne!(placed[0], placed[1], "{text}");
        assert_eq!(output.get("zeroed"), 0, "{text}");
        assert_eq!(output.get("pointer_objects"), 2, "{text}");
        assert_eq!(
            output.get("reused_before"),
            output.get("reused_after"),
            "{text}"
        );
        assert!(!placed.contains(&output.get("later")), "{text}");
        assert_children(&output);
    }
}

/// A dead large record found in an exact extent is not offered again:
/// its slots may still be remembered, so only RawBytes become extents.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_dead_large_record_in_a_reused_extent_is_not_offered_again() {
    const BYTES: u64 = HEAP_PAGE_BYTES * 2;
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, BYTES, DEAD);
        h.alloc(1, BYTES, GUARD);
        h.root(GUARD);
        mark_and_flip(&mut h);
        h.alloc(2, BYTES, RECORD);
        h.report("record", |h| h.value(Src::Raw(RECORD)));
        h.set_scalar(Src::Raw(RECORD), 1, RECORD_SCALAR);
        mark_and_flip(&mut h);
        h.alloc(1, BYTES, LATER);
        h.report("later", |h| h.value(Src::Raw(LATER)));
        h.report("later_word", |h| h.load(Src::Raw(LATER), 1));
        h.report_counter("reused", Counter::OldReusedAllocations);
    }

    for discard in [false, true] {
        let output = super::observe(super::run_configured(probe, 0, false, true, discard));
        let text = output.text();
        assert_eq!(output.get("reused"), 1, "{text}");
        assert_ne!(output.get("later"), output.get("record"), "{text}");
        assert_eq!(output.get("later_word"), 0, "{text}");
    }
}

/// A dead large record that is the only object of its pages becomes a
/// run (`old_runs.rs`): made RawBytes, it is cut into a head filler and a
/// page-aligned core the pool offers, so a later allocation reuses its
/// pages without a full collection.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn a_dead_large_record_alone_becomes_a_reusable_run() {
    const GUARD_BYTES: u64 = HEAP_PAGE_BYTES + HEAP_PAGE_BYTES / 2;
    const RECORD_BYTES: u64 = HEAP_PAGE_BYTES * 4;
    const LATER_BYTES: u64 = HEAP_PAGE_BYTES;
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(1, GUARD_BYTES, GUARD);
        h.root(GUARD);
        h.alloc(2, RECORD_BYTES, DEAD);
        h.set_scalar(Src::Raw(DEAD), 1, RECORD_SCALAR);
        h.report("record", |h| h.value(Src::Raw(DEAD)));
        h.alloc(1, GUARD_BYTES, GUARD_TOO);
        h.root(GUARD_TOO);
        mark_and_flip(&mut h);
        h.report_counter("reused_before", Counter::OldReusedAllocations);
        h.alloc(1, LATER_BYTES, LATER);
        h.report_counter("reused_after", Counter::OldReusedAllocations);
        h.report("later", |h| h.value(Src::Raw(LATER)));
        h.report("later_word", |h| h.load(Src::Raw(LATER), 1));
        h.report_counter("full_collections", Counter::FullCollections);
    }

    let output = super::observe(super::run_configured(probe, 0, false, true, false));
    let text = output.text();
    assert_eq!(
        output.get("reused_after"),
        output.get("reused_before") + 1,
        "{text}"
    );
    // References carry the payload offset in their upper bits.
    let record = output.get("record") >> 16;
    let later = output.get("later") >> 16;
    assert!(later > record, "{text}");
    assert!(later < record + RECORD_BYTES as i64, "{text}");
    assert_eq!(output.get("later_word"), 0, "{text}");
    assert_eq!(output.get("full_collections"), 0, "{text}");
}
