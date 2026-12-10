//! Completion-plan step 2.1: the published field color carries one mark
//! parity per generation, and each lane's start flips its own parity.
use super::{H, Src, run};
use crate::NativeCodeGenerator;
use crate::gc_abi::{HEAP_PAGE_BYTES, OLD_MARK_MASK, REMAP_MASK, REMEMBERED_MASK, YOUNG_MARK_MASK};
use crate::gc_codegen::production::test_support::{Counter, emit_collection};

const A: u32 = 0;
const Y: u32 = 1;
const MAGIC: u64 = 0xc0105;
const FIELDS: [&str; 3] = ["initial", "young_started", "old_started"];

/// A (Old, rooted) receives a Young referent Y in three fields: before any
/// mark start, after the Young lane starts, and after the Old lane starts.
/// Each store encodes the parities published at its time. Every reader
/// accepts all of them, before and after the relocation that follows, and
/// the relocation's new remap color keeps both mark parities. A second
/// Young start flips only the Young parity back.
#[test]
#[cfg_attr(
    windows,
    ignore = "the Windows harness covers identity and weak growth first"
)]
fn mark_colors_alternate_per_lane_cycle() {
    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        h.alloc(2, HEAP_PAGE_BYTES, A);
        h.alloc(2, 16, Y);
        h.set_scalar(Src::Raw(Y), 1, MAGIC);
        h.root(A);
        h.report("holder_old", |h| h.is_old(Src::Root(A)));
        for (index, name) in FIELDS.into_iter().enumerate() {
            match index {
                1 => h.young_mark_start(),
                2 => h.mark_start(),
                _ => {}
            }
            h.report_counter(&format!("color_{name}"), Counter::FieldColor);
            h.store(Src::Root(A), index as u32, Src::Raw(Y), true);
            h.report(&format!("word_{name}"), |h| {
                h.load(Src::Root(A), index as u32)
            });
        }
        h.report_counter("young_active", Counter::YoungMarkActive);
        h.report_counter("old_active", Counter::MarkActive);
        for (index, name) in FIELDS.into_iter().enumerate() {
            h.report(&format!("magic_{name}"), |h| {
                h.deref_field(Src::Root(A), index as u32, 1)
            });
        }
        h.drain_young();
        h.drain_marks();
        emit_collection(h.g, &h.l);
        h.report_counter("color_relocating", Counter::FieldColor);
        h.settle();
        for (index, name) in FIELDS.into_iter().enumerate() {
            h.report(&format!("moved_magic_{name}"), |h| {
                h.deref_field(Src::Root(A), index as u32, 1)
            });
        }
        h.young_mark_start();
        h.report_counter("color_second_young", Counter::FieldColor);
        h.report_counter("young_starts", Counter::YoungMarksStarted);
    }

    let output = run(probe, 0, false);
    let text = output.text();
    let bits = |name: &str| output.get(name) as u64 & 0xffff;
    let field = |name: &str, mask: u16| bits(name) & u64::from(mask);
    assert_eq!(output.get("holder_old"), 1, "{text}");
    assert_eq!(output.get("young_active"), 1, "{text}");
    assert_eq!(output.get("old_active"), 1, "{text}");
    assert_eq!(output.get("young_starts"), 2, "{text}");

    let colors = FIELDS.map(|name| format!("color_{name}"));
    let marks = |name: &str| field(name, YOUNG_MARK_MASK | OLD_MARK_MASK);
    assert_eq!(marks(&colors[0]), 0x100 | 0x400, "{text}");
    assert_eq!(marks(&colors[1]), 0x200 | 0x400, "{text}");
    assert_eq!(marks(&colors[2]), 0x200 | 0x800, "{text}");
    assert_eq!(marks("color_relocating"), 0x200 | 0x800, "{text}");
    assert_eq!(marks("color_second_young"), 0x100 | 0x800, "{text}");
    // A lane start changes no other part of the color; a relocation
    // changes only the remap color.
    for name in colors
        .iter()
        .map(String::as_str)
        .chain(["color_relocating"])
    {
        assert_eq!(
            field(name, REMEMBERED_MASK),
            u64::from(REMEMBERED_MASK),
            "{text}"
        );
    }
    for name in &colors[1..] {
        assert_eq!(field(name, REMAP_MASK), field(&colors[0], REMAP_MASK));
    }
    assert_ne!(
        field("color_relocating", REMAP_MASK),
        field(&colors[0], REMAP_MASK),
        "{text}"
    );
    assert_eq!(
        field("color_second_young", REMAP_MASK),
        field("color_relocating", REMAP_MASK),
        "{text}"
    );

    for name in FIELDS {
        // The store encoded the parities of its time.
        assert_eq!(
            marks(&format!("word_{name}")),
            marks(&format!("color_{name}")),
            "{text}"
        );
        assert_eq!(output.get(&format!("magic_{name}")), MAGIC as i64, "{text}");
        assert_eq!(
            output.get(&format!("moved_magic_{name}")),
            MAGIC as i64,
            "{text}"
        );
    }
}
