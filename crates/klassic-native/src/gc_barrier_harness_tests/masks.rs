//! Completion-plan step 2.2: every thread carries load and store bad masks
//! that follow each color change.
use super::{H, Observed, Src};
use crate::NativeCodeGenerator;
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::gc_codegen::production::test_support::{
    BadMask, Counter, emit_collection, expected_masks, load_bad_mask,
};
use crate::portable_asm::{PortableAsm, Reg as R};

const A: u32 = 0;
const Y: u32 = 1;

#[test]
fn poison_marks_every_remap_color_bad_after_a_flip() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        g.gc_gen.as_mut().unwrap().labels.poison = true;
        let mut h = H::begin(g);
        report_masks(&mut h, "startup");
        emit_collection(h.g, &h.l);
        h.settle();
        report_masks(&mut h, "settled");
    }
    let result = super::observe(super::run_configured(probe, 0, false, true, false));
    let all_remaps = i64::from(crate::gc_abi::REMAP_MASK) | 1;
    for stage in ["startup", "settled"] {
        assert_eq!(result.get(&format!("{stage}_load")), all_remaps);
        assert_eq!(result.get(&format!("{stage}_rt_load")), all_remaps);
        assert_eq!(
            result.get(&format!("{stage}_store")) & all_remaps,
            all_remaps
        );
    }
}

/// Report the inputs of the masks, the runtime block's masks and this
/// thread's own masks (read through its TLS path) under `name_*`.
pub(super) fn report_masks(h: &mut H<'_>, name: &str) {
    for (field, counter) in [
        ("color", Counter::FieldColor),
        ("epoch", Counter::RemsetEpoch),
        ("young", Counter::YoungMarkActive),
        ("old", Counter::MarkActive),
        ("sparse", Counter::SparseLimit),
        ("rt_load", Counter::LoadBad),
        ("rt_store", Counter::StoreBad),
    ] {
        h.report_counter(&format!("{name}_{field}"), counter);
    }
    for (field, mask) in [("load", BadMask::Load), ("store", BadMask::Store)] {
        h.report(&format!("{name}_{field}"), |h| {
            load_bad_mask(h.g, R::V0, mask)
        });
    }
}

/// The masks reported under `name`, after checking that the runtime block
/// and the thread agree with the values recomputed from the inputs.
pub(super) fn assert_masks(output: &Observed, name: &str) -> (u64, u64) {
    let get = |field: &str| output.get(&format!("{name}_{field}")) as u64;
    let expected = expected_masks(
        get("color"),
        get("young") != 0,
        get("old") != 0,
        get("epoch"),
        get("sparse") != 0,
    );
    let text = output.text();
    assert_eq!(
        (get("rt_load"), get("rt_store")),
        expected,
        "{name}\n{text}"
    );
    assert_eq!((get("load"), get("store")), expected, "{name}\n{text}");
    expected
}

/// An Old holder A stores a Young referent Y before and while both lanes
/// mark. The masks are checked at startup, at each lane start, at the Old
/// mark finish, at the flip that relocates Y, at the phase close and at the
/// next Young start. Under `--gc-verify` every rendezvous release also
/// checks them. A word stored with the current colors tests zero, the word
/// from before the flip has a stale remap color.
#[test]
fn bad_masks_follow_each_color_change() {
    const STAGES: [&str; 7] = [
        "initial", "young", "both", "finished", "flip", "closed", "young2",
    ];

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, 16, Y);
        h.root(A);
        h.root(Y);
        report_masks(&mut h, "initial");
        h.store(Src::Root(A), 0, Src::Root(Y), true);
        h.report("certified", |h| h.load(Src::Root(A), 0));
        h.report("null", |h| h.load(Src::Root(A), 2));
        h.young_mark_start();
        report_masks(&mut h, "young");
        h.mark_start();
        report_masks(&mut h, "both");
        h.store(Src::Root(A), 1, Src::Root(Y), true);
        h.report("marking", |h| h.load(Src::Root(A), 1));
        h.drain_young();
        h.drain_marks();
        h.g.call_label(h.l.mark_finish);
        report_masks(&mut h, "finished");
        emit_collection(h.g, &h.l);
        report_masks(&mut h, "flip");
        h.settle();
        report_masks(&mut h, "closed");
        h.report("healed", |h| h.load(Src::Root(A), 0));
        h.young_mark_start();
        report_masks(&mut h, "young2");
    }

    let output = super::observe(super::run_output(probe, 0, false, true));
    let text = output.text();
    let masks = STAGES.map(|stage| assert_masks(&output, stage));
    let lanes = |stage: &str| {
        (
            output.get(&format!("{stage}_young")),
            output.get(&format!("{stage}_old")),
        )
    };
    let expected_lanes = [(0, 0), (1, 0), (1, 1), (1, 0), (0, 0), (0, 0), (1, 0)];
    for (stage, lanes_now) in STAGES.into_iter().zip(expected_lanes) {
        assert_eq!(lanes(stage), lanes_now, "{stage}\n{text}");
    }
    // Lane starts and finishes change only the store mask, a flip the
    // remap color and the remembered epoch, a phase close nothing.
    let [initial, young, both, finished, flip, closed, young2] = masks;
    assert_eq!(initial.0, young.0, "{text}");
    assert_eq!(young.0, both.0, "{text}");
    assert_ne!(initial.1, young.1, "{text}");
    assert_ne!(young.1, both.1, "{text}");
    assert_ne!(both.1, finished.1, "{text}");
    assert_ne!(finished.0, flip.0, "{text}");
    assert_eq!(flip, closed, "{text}");
    assert_ne!(closed.1, young2.1, "{text}");
    assert_eq!(initial.0 & 1, 1, "external words take the slow path");

    let word = |name: &str| output.get(name) as u64;
    assert_eq!(word("null"), 0, "{text}");
    // The certified Old->Young word written with no lane marking passes
    // both masks; the word written while both lanes mark passes the load
    // mask of that time, never the store mask: while a lane marks, the
    // store mask holds its whole mark field (step 2.4, no store fast path
    // while SATB must record).
    assert_eq!(word("certified") & initial.0, 0, "{text}");
    assert_eq!(word("certified") & initial.1, 0, "{text}");
    assert_eq!(word("marking") & both.0, 0, "{text}");
    assert_ne!(word("marking") & both.1, 0, "{text}");
    let marks = u64::from(crate::gc_abi::YOUNG_MARK_MASK | crate::gc_abi::OLD_MARK_MASK);
    assert_eq!(both.1 & marks, marks, "{text}");
    assert_eq!(
        young.1 & marks,
        u64::from(crate::gc_abi::YOUNG_MARK_MASK),
        "{text}"
    );
    assert_eq!(
        finished.1 & marks,
        u64::from(crate::gc_abi::YOUNG_MARK_MASK),
        "{text}"
    );
    assert_eq!(initial.1 & marks, 0, "{text}");
    // A Young lane start sends the earlier word to the slow path too.
    assert_ne!(word("certified") & young.1, 0, "{text}");
    // After the flip the pre-flip word's remap color is stale for loads;
    // the healed word is remap-good.
    assert_ne!(word("certified") & flip.0, 0, "{text}");
    assert_eq!(word("healed") & closed.0, 0, "{text}");
    assert_ne!(word("healed"), word("certified"), "{text}");
}

/// Step 2.3: an Old->Old slot is never rewritten by a Young flip, so after
/// the flip it keeps a stale remap color and every load of it would miss
/// the inline fast path. The settled slow path installs the good remap
/// color with a CAS (offset, mark and remembered bits unchanged), so the
/// next load hits. A second load does not recolor again.
#[test]
fn settled_slow_load_recolors_a_stale_remap_word() {
    const B: u32 = 2;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, HEAP_PAGE_BYTES, B);
        h.root(A);
        h.root(B);
        h.report("a_old", |h| h.is_old(Src::Root(A)));
        h.report("b_old", |h| h.is_old(Src::Root(B)));
        h.store(Src::Root(A), 0, Src::Root(B), true);
        h.report("before", |h| h.load(Src::Root(A), 0));
        emit_collection(h.g, &h.l);
        h.settle();
        report_masks(&mut h, "closed");
        h.report("stale", |h| h.load(Src::Root(A), 0));
        h.report("loaded", |h| h.load_barriered(Src::Root(A), 0));
        h.report("b", |h| h.value(Src::Root(B)));
        h.report("recolored", |h| h.load(Src::Root(A), 0));
        h.report_counter("recolors", Counter::LoadRecolored);
        h.report("again", |h| h.load_barriered(Src::Root(A), 0));
        h.report_counter("recolors_again", Counter::LoadRecolored);
    }

    let output = super::observe(super::run_output(probe, 0, false, true));
    let text = output.text();
    let word = |name: &str| output.get(name) as u64;
    assert_eq!((word("a_old"), word("b_old")), (1, 1), "{text}");
    let (load, _) = assert_masks(&output, "closed");
    assert_eq!(word("before"), word("stale"), "not rewritten: {text}");
    assert_ne!(word("stale") & load, 0, "the remap color is stale: {text}");
    assert_eq!(
        word("recolored") & load,
        0,
        "healed to the good color: {text}"
    );
    let remap = u64::from(crate::gc_abi::REMAP_MASK);
    assert_eq!(
        word("stale") & !remap,
        word("recolored") & !remap,
        "only the remap color changes: {text}"
    );
    assert_eq!(word("loaded"), word("b"), "{text}");
    assert_eq!(word("again"), word("b"), "{text}");
    assert_eq!(word("recolors"), 1, "{text}");
    assert_eq!(word("recolors_again"), 1, "{text}");
}
