//! Heap geometry from configuration (completion plan step 3.1).
//!
//! Every size the direct generational collector derives from its heap --
//! the Young and Old semispaces, the page table, the per-page metadata, the
//! heap-wide bitmaps, the remembered sets and the metadata layout -- is
//! computed here once, at build time, from `--gc-hard-max`, and carried to
//! the emitters in `Labels::geo`. A hard max of 192 MiB keeps
//! the former Young and Old semispace sizes.
//!
//! Supported range and rounding (`HeapGeometry::new`):
//! - the hard max is between `MIN_HARD_MAX` (32 MiB) and `MAX_HARD_MAX`
//!   (16 GiB) inclusive; other values are a build error;
//! - a Young semispace is the largest power of two not above a sixth of the
//!   hard max, capped at 128 MiB, or 256 MiB from 4 GiB on: the per-page forward
//!   cells and mark records then keep the metadata mapping inside a
//!   positive disp32, and the semispace index stays a shift;
//! - an Old half takes the rest, rounded down to `OLD_GRANULE` (2 MiB), and
//!   is never smaller than two Young semispaces, so a Young collection can
//!   always promote one;
//! - the metadata up to `Layout::marks` stays below 2^31 bytes, so the
//!   emitted code reaches it with a disp32. A heap offset may
//!   need more bits than an immediate has (`PortableAsm::cmp_reg_u64`).
//!
//! The used heap (two Young semispaces plus two Old halves) is at most the
//! hard max, and equal to it whenever the hard max is 6 x 2^k MiB or a power
//! of two from 32 MiB on.
//!
//! The last `reserve_bytes` of each Old half are the relocation reserve
//! (step 3.5, `reserve.rs`): a thirty-second of the half rounded up to whole
//! heap pages, never less than two pages and never more than `MAX_RESERVE`,
//! so it holds the largest relocation set (`reloc_set::budget`). Mutator allocation in Old and the
//! Young flip's promotion reservation stop at `old_capacity`; only
//! relocation copies use the reserve. 32 MiB: 384 KiB of a 12 MiB half;
//! 192 MiB: 2 MiB of 64 MiB; 1 GiB: 12 MiB of 384 MiB.
use super::*;

/// The default for pre-touch and huge pages: two Young semispaces
/// of 128 MiB and two Old halves of
/// 384 MiB.
#[cfg(not(test))]
pub(crate) const DEFAULT_HARD_MAX: u64 = 1 << 30;
/// Ordinary pages, including delayed uncommit. With a fixed Young
/// semispace the Old halves have 1920 MiB each, otherwise 1792 MiB.
#[cfg(not(test))]
pub(super) const DEFAULT_ORDINARY_HARD_MAX: u64 = 4 << 30;
/// The unit tests count pages and cycles on a heap that fills quickly.
#[cfg(test)]
pub(crate) const DEFAULT_HARD_MAX: u64 = 192 << 20;
#[cfg(test)]
pub(super) const DEFAULT_ORDINARY_HARD_MAX: u64 = DEFAULT_HARD_MAX;
pub(crate) const MIN_HARD_MAX: u64 = 32 << 20;
pub(crate) const MAX_HARD_MAX: u64 = 16 << 30;
const MAX_YOUNG_SEMI: u64 = 256 << 20;
/// The most for a heap whose semispaces do not change their size.
const MAX_FIXED_YOUNG_SEMI: u64 = 128 << 20;
const OLD_GRANULE: u64 = 2 << 20;
pub(super) const MAX_RESERVE: u64 = 32 << 20;
/// The first trace of Old starts once this much of it is in use, however
/// large the heap: a program that needs little should not grow to its limit.
pub(super) const MAX_OLD_TRIGGER: u64 = 96 << 20;
/// Largest heap-page array kept in the runtime block. A larger heap
/// places those arrays in the metadata mapping instead (`Layout::spill`).
pub(super) const RUNTIME_HEAP_PAGES: u64 = 1536;

/// The heap layout of one build. Offsets are heap offsets (page 0 is never
/// a page) unless they say otherwise.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct HeapGeometry {
    /// Young pages, both semispaces.
    pub(crate) pages: u64,
    /// Pages per Young semispace.
    pub(super) half: u64,
    pub(super) young_semi_bytes: u64,
    /// End of the Young pages; the Old region follows.
    pub(crate) young_end: u64,
    /// Old generation: two halves of `old_half`. Promotion bump-allocates
    /// into the current half; a full collection copies every live object
    /// into the other half.
    pub(super) old_half: u64,
    pub(super) old_bytes: u64,
    /// The relocation reserve at the end of each Old half, and the part of
    /// the half before it that allocation and promotion reservations use.
    pub(super) reserve_bytes: u64,
    pub(super) old_capacity: u64,
    /// Old pages, both halves (one mark summary per page).
    pub(super) old_pages: u64,
    pub(crate) heap_bytes: u64,
    /// Capacity of each of the two remembered sets (current/previous): one
    /// entry per word of an Old half, as every slot can refer to Young.
    /// Only the part in use takes memory.
    pub(super) remset_entries: u64,
    /// Remembered-slot bitmap: one bit per 8-byte heap word.
    pub(super) rbits_words: u64,
    /// Object-start bitmap: one bit per 16-byte heap granule.
    pub(super) object_start_words: u64,
    /// Tracing bitmap words (`mark_bits.rs`).
    pub(super) mark_words: u64,
    /// The Young lane's work stack (`young_lane.rs`): a mark bit admits
    /// each Young object once per trace, and the smallest object (header
    /// plus the minimum payload) takes 32 bytes of a Young semispace.
    pub(super) ystack_entries: u64,
    /// The Old lane's work stack: the same bound for an Old half. Only the
    /// part in use takes memory.
    pub(super) mstack_entries: u64,
    /// Concurrent marking starts once this many Young pages are in use.
    pub(super) mark_trigger_pages: u64,
    /// The adaptive Young trigger rises no higher than this
    /// (`mark::tune_trigger`).
    pub(super) mark_trigger_cap: u64,
    /// Old bytes in use that first start a trace, and the headroom each
    /// mark start leaves before the next one (`mark::record_start_pressure`).
    pub(super) old_trigger: u64,
    pub(super) old_trigger_step: u64,
    /// The requested hard max (the default when none was given).
    pub(super) hard_max: u64,
    pub(super) soft_max: u64,
    pub(super) worker_limit: u8,
    pub(super) live_limit: u64,
    pub(super) young_rate_limit: u64,
    pub(super) allocation_rate_limit: u64,
    /// `--gc-min-heap` and `--gc-uncommit-delay-ms` (`bounds.rs`); None:
    /// idle pages stay committed.
    pub(crate) uncommit: Option<super::bounds::UncommitPolicy>,
    /// Largest payload of an object allocated in Old directly: it must fit
    /// the accounted capacity, before the relocation reserve.
    pub(crate) max_large_payload: u64,
    /// Byte offsets inside the metadata mapping.
    pub(super) layout: Layout,
}

/// Byte offsets inside the metadata mapping.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Layout {
    pub(super) pages: u64,
    /// Young allocation slots point to the physical page descriptors.
    pub(super) young_slots: u64,
    pub(super) page_generations: u64,
    /// Per heap page, the Young allocation epoch last bound to it.
    pub(super) young_page_epochs: u64,
    pub(super) roots: u64,
    pub(super) roots_bytes: u64,
    pub(super) remset: u64,
    pub(super) remset2: u64,
    pub(super) rbits: u64,
    pub(super) mbits: u64,
    pub(super) mstack: u64,
    pub(super) ystack: u64,
    /// Old accounting and reuse metadata, indexed by heap page.
    pub(super) old_mark_pages: u64,
    /// Tagged exclusive span ends measured from the end of the guard page.
    pub(super) old_mark_span_ends: u64,
    pub(super) old_discards: u64,
    pub(super) old_headers: u64,
    pub(super) old_large_extents: u64,
    /// Inbound Old edges and holder incarnations indexed by heap page.
    pub(super) old_inbound_rows: u64,
    pub(super) old_inbound_epochs: u64,
    /// Per heap page: nonzero while it belongs to the open relocation set.
    pub(super) reloc_members: u64,
    pub(super) pin_counts: u64,
    pub(super) object_starts: u64,
    /// Published live starts saved for Old relocation, indexed by heap offset.
    pub(super) reloc_starts: u64,
    pub(super) verify_starts: u64,
    /// Per heap page Young relocation scan tops (`Runtime::young_scan_top` or a
    /// spilled array), from the runtime block.
    pub(super) young_scan_top: usize,
    /// Per heap page the scan epoch of the last mutator copy into it
    /// (`Runtime::young_copies` or a spilled array), from the runtime block.
    pub(super) young_copies: usize,
    /// Per heap page unzeroed Young payload bytes (`Runtime::young_dirty` or a
    /// spilled array), from the runtime block.
    pub(super) young_dirty: usize,
    /// Per heap page remembered epochs (`Runtime::remset_page_moved` or a
    /// spilled array), from the runtime block.
    pub(super) remset_page_moved: usize,
    pub(super) pause_samples: u64,
    pub(super) park_samples: u64,
    pub(super) stall_samples: u64,
    pub(super) cycle_events: u64,
    /// End of the part of a fixed size; the arrays of `on_demand.rs` follow.
    pub(super) near: u64,
    pub(super) total: u64,
}

impl Default for HeapGeometry {
    fn default() -> Self {
        Self::new(DEFAULT_HARD_MAX).expect("the default heap geometry is valid")
    }
}

impl HeapGeometry {
    /// The geometry for `hard_max` bytes (0: the default), or a message
    /// naming the supported range.
    pub(crate) fn new(hard_max: u64) -> Result<Self, String> {
        let requested = if hard_max == 0 {
            DEFAULT_HARD_MAX
        } else {
            hard_max
        };
        if !(MIN_HARD_MAX..=MAX_HARD_MAX).contains(&requested) {
            return Err(format!(
                "--gc-hard-max={hard_max} is outside the range a direct generational heap supports: \
                 {MIN_HARD_MAX} (32 MiB) to {MAX_HARD_MAX} (16 GiB) bytes"
            ));
        }
        // Room to extend a semispace, where that takes little from Old.
        let most = (requested / 16).clamp(MAX_FIXED_YOUNG_SEMI, MAX_YOUNG_SEMI);
        Self::with_young(requested, most)
    }

    /// The geometry for semispaces of a fixed size (`young_size::varies`).
    pub(super) fn with_fixed_young(self) -> Result<Self, String> {
        Self::with_young(self.hard_max, MAX_FIXED_YOUNG_SEMI)
    }

    fn with_young(hard_max: u64, max_young_semi: u64) -> Result<Self, String> {
        let young_semi_bytes = prev_power_of_two((hard_max / 6).min(max_young_semi));
        let old_half = ((hard_max - 2 * young_semi_bytes) / 2) / OLD_GRANULE * OLD_GRANULE;
        let mut geometry = Self::from_halves(young_semi_bytes, old_half);
        geometry.hard_max = hard_max;
        geometry.check()?;
        Ok(geometry)
    }

    fn from_halves(young_semi_bytes: u64, old_half: u64) -> Self {
        let half = young_semi_bytes / HEAP_PAGE_BYTES;
        let pages = 2 * half;
        let young_end = (pages + 1) * HEAP_PAGE_BYTES;
        let old_bytes = 2 * old_half;
        let heap_bytes = young_end + old_bytes;
        let old_pages = old_bytes / HEAP_PAGE_BYTES;
        let reserve_bytes = round_up(
            (old_half / 32).clamp(2 * HEAP_PAGE_BYTES, MAX_RESERVE),
            HEAP_PAGE_BYTES,
        );
        let mut geometry = Self {
            pages,
            half,
            young_semi_bytes,
            young_end,
            old_half,
            old_bytes,
            reserve_bytes,
            old_capacity: old_half - reserve_bytes,
            old_pages,
            heap_bytes,
            remset_entries: old_half / 8,
            rbits_words: heap_bytes / 8 / 64,
            object_start_words: heap_bytes / 16 / 64,
            mark_words: heap_bytes >> mark_bits::WORD_SHIFT,
            ystack_entries: young_semi_bytes / 32,
            mstack_entries: old_half / 32,
            mark_trigger_pages: half / 4,
            mark_trigger_cap: half / 2,
            old_trigger: (old_half / 4).min(MAX_OLD_TRIGGER),
            old_trigger_step: (old_half / 8).min(MAX_OLD_TRIGGER / 2),
            hard_max: 0,
            soft_max: 0,
            worker_limit: 4,
            live_limit: 0,
            young_rate_limit: 0,
            allocation_rate_limit: 0,
            uncommit: None,
            // A larger object could never be allocated below the reserve.
            max_large_payload: old_half - reserve_bytes - 4096,
            layout: Layout::EMPTY,
        };
        geometry.layout = layout(&geometry, false, false);
        geometry
    }

    pub(super) fn with_diagnostics(mut self, sampling: bool, verify: bool) -> Result<Self, String> {
        self.layout = layout(&self, sampling, verify);
        self.check()?;
        Ok(self)
    }

    /// The invariants the emitted code relies on (formerly `const` asserts).
    fn check(&self) -> Result<(), String> {
        let l = &self.layout;
        let invariants = [
            (
                self.half.is_power_of_two(),
                "a Young semispace is a power of two",
            ),
            (self.half >= 16, "a Young semispace holds at least 16 pages"),
            (
                self.old_half >= 2 * self.young_semi_bytes,
                "an Old half holds two Young semispaces",
            ),
            (
                self.old_capacity > self.young_semi_bytes
                    && self.reserve_bytes >= reloc_set::budget(self) as u64,
                "the relocation reserve holds a relocation set and leaves room to promote",
            ),
            (
                self.old_half.is_multiple_of(OLD_GRANULE),
                "an Old half is a whole number of 2 MiB granules",
            ),
            (
                self.heap_bytes / 8 <= u32::MAX as u64,
                "a remembered entry holds a 32-bit slot number",
            ),
            (
                self.heap_bytes.is_multiple_of(4096),
                "the heap is page aligned",
            ),
            (l.near < i32::MAX as u64, "metadata offsets fit disp32"),
            (
                l.pages >= stats::SNAPSHOT_END as u64,
                "the runtime block and exit report fit",
            ),
            (
                l.pages < l.young_slots && l.young_slots < l.roots && l.roots < l.near,
                "metadata regions are ordered",
            ),
            (
                [l.young_slots, l.roots]
                    .iter()
                    .all(|offset| offset.is_multiple_of(8)),
                "metadata regions are word aligned",
            ),
            (l.total.is_multiple_of(4096), "metadata is page aligned"),
        ];
        match invariants.iter().find(|(holds, _)| !holds) {
            Some((_, invariant)) => Err(format!(
                "--gc-hard-max: unsupported heap geometry ({invariant})"
            )),
            None => Ok(()),
        }
    }

    /// Heap offsets of Young payloads: from the first page's first payload
    /// to the end of the Young pages. The backends' inline store fast path
    /// tests a value against this range.
    pub(crate) fn young_payloads(&self) -> std::ops::Range<i32> {
        fields::YOUNG_LOW..self.young_end as i32
    }

    /// Heap pages that hold payloads: all but the reserved first one.
    pub(crate) fn payload_pages(&self) -> u32 {
        (self.heap_bytes / HEAP_PAGE_BYTES - 1) as u32
    }

    /// The Old bytes allocation and promotion reservations may use.
    #[cfg(test)]
    pub(crate) fn old_capacity(&self) -> u64 {
        self.old_capacity
    }

    /// The relocation reserve at the end of each Old half.
    #[cfg(test)]
    pub(crate) fn reserve_bytes(&self) -> u64 {
        self.reserve_bytes
    }
}

const fn prev_power_of_two(value: u64) -> u64 {
    1 << (63 - value.leading_zeros())
}

impl Layout {
    const EMPTY: Self = Self {
        pages: 0,
        young_slots: 0,
        page_generations: 0,
        young_page_epochs: 0,
        roots: 0,
        roots_bytes: 0,
        remset: 0,
        remset2: 0,
        rbits: 0,
        mbits: 0,
        mstack: 0,
        ystack: 0,
        old_mark_pages: 0,
        old_mark_span_ends: 0,
        old_discards: 0,
        old_headers: 0,
        old_large_extents: 0,
        old_inbound_rows: 0,
        old_inbound_epochs: 0,
        reloc_members: 0,
        pin_counts: 0,
        object_starts: 0,
        reloc_starts: 0,
        verify_starts: 0,
        young_scan_top: 0,
        young_copies: 0,
        young_dirty: 0,
        remset_page_moved: 0,
        pause_samples: 0,
        park_samples: 0,
        stall_samples: 0,
        cycle_events: 0,
        near: 0,
        total: 0,
    };
}

fn layout(g: &HeapGeometry, sampling: bool, verify: bool) -> Layout {
    let heap_pages = g.pages + g.old_pages;
    let pages = round_up(stats::SNAPSHOT_END as u64, 4096);
    let young_slots = pages + heap_pages * size_of::<AllocationPage>() as u64;
    let roots = round_up(young_slots + g.pages * 8, 64);
    let roots_bytes = ROOT_CELLS * size_of::<FrameRoot>() as u64;
    let rbits = round_up(roots + roots_bytes, 64);
    let mbits = round_up(rbits + g.rbits_words * 8, 64);
    let ystack = round_up(mbits + g.mark_words * 8, 64);
    let old_mark_pages = round_up(ystack + g.ystack_entries * 8, 64);
    let old_mark_span_ends = old_mark_pages + heap_pages * 8;
    let old_discards = old_mark_span_ends + heap_pages * 8;
    let old_headers = old_discards + heap_pages * 8;
    let old_large_extents = old_headers + heap_pages * 8;
    let old_inbound_rows = round_up(old_large_extents + heap_pages * 16, 64);
    let old_inbound_epochs = old_inbound_rows + heap_pages * old_inbound::ROW_BYTES;
    let reloc_members = old_inbound_epochs + heap_pages * 8;
    let pin_counts = reloc_members + heap_pages * 8;
    let object_starts = round_up(pin_counts + heap_pages * 8, 64);
    let reloc_starts = object_starts + g.object_start_words * 8;
    // The per-page arrays a larger heap no longer fits in the runtime block
    // follow the bitmaps (zero bytes at the default geometry).
    let mut spill = reloc_starts + g.object_start_words * 8;
    let mut place = |count: u64, runtime: u64, field: usize| {
        if count <= runtime {
            field
        } else {
            let at = round_up(spill, 64);
            spill = at + count * 8;
            at as usize
        }
    };
    let young_scan_top = place(
        heap_pages,
        RUNTIME_HEAP_PAGES,
        offset_of!(Runtime, young_scan_top),
    );
    let young_copies = place(
        heap_pages,
        RUNTIME_HEAP_PAGES,
        offset_of!(Runtime, young_copies),
    );
    let young_dirty = place(
        heap_pages,
        RUNTIME_HEAP_PAGES,
        offset_of!(Runtime, young_dirty),
    );
    let remset_page_moved = place(
        heap_pages,
        RUNTIME_HEAP_PAGES,
        offset_of!(Runtime, remset_page_moved),
    );
    let page_generations = round_up(spill, 8);
    let young_page_epochs = page_generations + heap_pages * 8;
    let pause_samples = round_up(young_page_epochs + heap_pages * 8, 4096);
    let sample_bytes = if sampling { PAUSE_SAMPLE_BYTES } else { 0 };
    let park_samples = pause_samples + PAUSE_SAMPLE_CAPACITY * sample_bytes;
    let stall_samples = park_samples + PARK_SAMPLE_CAPACITY * sample_bytes;
    let cycle_events = round_up(stall_samples + STALL_SAMPLE_CAPACITY * sample_bytes, 4096);
    // Keep optional verification scratch after the fixed metadata, so
    // toggling it leaves all offsets used by ordinary allocation unchanged.
    let verify_starts = round_up(
        cycle_events + super::cycle_log::CAPACITY * super::cycle_log::BYTES,
        4096,
    );
    let near = verify_starts + if verify { g.object_start_words * 8 } else { 0 };
    let remset = round_up(near, 4096);
    let remset2 = round_up(remset + g.remset_entries * 8, 4096);
    let mstack = round_up(remset2 + g.remset_entries * 8, 4096);
    let total = round_up(mstack + g.mstack_entries * 8, 4096);
    Layout {
        pages,
        young_slots,
        page_generations,
        young_page_epochs,
        roots,
        roots_bytes,
        remset,
        remset2,
        rbits,
        mbits,
        mstack,
        ystack,
        old_mark_pages,
        old_mark_span_ends,
        old_discards,
        old_headers,
        old_large_extents,
        old_inbound_rows,
        old_inbound_epochs,
        reloc_members,
        pin_counts,
        object_starts,
        reloc_starts,
        verify_starts,
        young_scan_top,
        young_copies,
        young_dirty,
        remset_page_moved,
        pause_samples,
        park_samples,
        stall_samples,
        cycle_events,
        near,
        total,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const MIB: u64 = 1 << 20;

    #[test]
    fn the_heap_of_192_mib_has_its_former_layout() {
        let g = HeapGeometry::default();
        assert_eq!(g, HeapGeometry::new(DEFAULT_HARD_MAX).unwrap());
        assert_eq!((g.pages, g.half), (512, 256));
        assert_eq!(g.young_semi_bytes, 32 * MIB);
        assert_eq!(g.old_half, 64 * MIB);
        assert_eq!(g.reserve_bytes, 2 * MIB);
        assert_eq!(g.old_capacity, 62 * MIB);
        assert_eq!(g.heap_bytes, 192 * MIB + HEAP_PAGE_BYTES);
        assert_eq!(g.remset_entries, g.old_half / 8);
        assert_eq!(g.mark_trigger_pages, 64);
        // The per-page arrays stay in the runtime block.
        assert_eq!(g.layout.young_scan_top, offset_of!(Runtime, young_scan_top));
        assert_eq!(g.layout.young_dirty, offset_of!(Runtime, young_dirty));
        assert_eq!(
            g.layout.remset_page_moved,
            offset_of!(Runtime, remset_page_moved)
        );
        assert_eq!(
            g.layout.page_generations,
            round_up(g.layout.reloc_starts + g.object_start_words * 8, 8)
        );
        assert_eq!(
            g.layout.pause_samples,
            round_up(
                g.layout.young_page_epochs + (g.pages + g.old_pages) * 8,
                4096
            )
        );
    }

    #[test]
    fn frame_arrays_use_one_word_per_slot() {
        let layout = HeapGeometry::new(MIN_HARD_MAX).unwrap().layout;
        assert_eq!(layout.roots_bytes, 8 * MIB);
        assert_eq!(layout.rbits, layout.roots + layout.roots_bytes);
        let offsets = thread_offsets();
        assert_eq!(offsets.cell_bytes, 8);
        assert_eq!(offsets.cells_step, 512 * 1024);
        assert_eq!(size_of::<RootCell>(), 32);
    }

    #[test]
    fn only_verification_reserves_a_second_start_bitmap() {
        for limit in [MIN_HARD_MAX, 192 * MIB, 4096 * MIB, MAX_HARD_MAX] {
            for sampling in [false, true] {
                let g = HeapGeometry::new(limit)
                    .unwrap()
                    .with_diagnostics(sampling, false)
                    .unwrap();
                let normal = g.layout;
                let checked = g.with_diagnostics(sampling, true).unwrap().layout;
                assert_eq!(normal.near, normal.verify_starts);
                assert_eq!(checked.verify_starts, normal.verify_starts);
                assert_eq!(checked.near - normal.near, g.object_start_words * 8);
                assert_eq!(normal.roots, round_up(normal.young_slots + g.pages * 8, 64));
                assert_eq!(
                    normal.old_inbound_epochs - normal.old_inbound_rows,
                    (g.pages + g.old_pages) * old_inbound::ROW_BYTES
                );
                assert!(checked.remset >= checked.near);
                assert!(checked.remset.is_multiple_of(4096));
            }
        }
    }

    #[test]
    fn only_tracing_reserves_pause_park_and_stall_buffers() {
        let normal = HeapGeometry::new(MAX_HARD_MAX).unwrap();
        let sampled = normal.with_diagnostics(true, false).unwrap();
        assert_eq!(normal.layout.pause_samples, normal.layout.cycle_events);
        assert_eq!(
            sampled.layout.cycle_events - sampled.layout.pause_samples,
            16 * MIB
        );
        assert_eq!(sampled.layout.total - normal.layout.total, 16 * MIB);
    }

    #[test]
    fn sizes_round_down_within_the_hard_max() {
        for (hard_max, young_semi, old_half) in [
            (32 * MIB, 4 * MIB, 12 * MIB),
            (256 * MIB, 32 * MIB, 96 * MIB),
            (1 << 30, 128 * MIB, 384 * MIB),
            (100 * MIB, 16 * MIB, 34 * MIB),
            (2 << 30, 128 * MIB, 896 * MIB),
            (4 << 30, 256 * MIB, 1792 * MIB),
            (16 << 30, 256 * MIB, 7936 * MIB),
        ] {
            let g = HeapGeometry::new(hard_max).unwrap();
            assert_eq!((g.young_semi_bytes, g.old_half), (young_semi, old_half));
            assert!(g.heap_bytes - HEAP_PAGE_BYTES <= hard_max, "{hard_max}");
        }
    }

    #[test]
    fn the_relocation_reserve_follows_the_old_half() {
        for (hard_max, reserve) in [
            (32 * MIB, 384 * 1024),
            (DEFAULT_HARD_MAX, 2 * MIB),
            (256 * MIB, 3 * MIB),
            (2 << 30, 28 * MIB),
            (16 << 30, 32 * MIB),
        ] {
            let g = HeapGeometry::new(hard_max).unwrap();
            assert_eq!(g.reserve_bytes, reserve, "{hard_max}");
            assert_eq!(g.old_capacity + g.reserve_bytes, g.old_half);
            assert!(g.reserve_bytes >= reloc_set::budget(&g) as u64);
            assert!(g.reserve_bytes.is_multiple_of(HEAP_PAGE_BYTES));
        }
    }

    #[test]
    fn every_supported_size_satisfies_the_invariants() {
        let mut hard_max = MIN_HARD_MAX;
        while hard_max <= MAX_HARD_MAX {
            let g = HeapGeometry::new(hard_max).unwrap();
            assert!(g.layout.near < i32::MAX as u64, "{hard_max}");
            hard_max += 37 * MIB;
        }
        let g = HeapGeometry::new(MAX_HARD_MAX).unwrap();
        assert!(g.layout.young_scan_top as u64 > g.layout.reloc_starts);
        assert!(g.layout.young_dirty > g.layout.young_scan_top);
        assert!(g.layout.remset_page_moved > g.layout.young_dirty);
    }

    /// Windows charges a program for this part and two semispaces of the first
    /// size from the start (`on_demand.rs`).
    #[test]
    fn the_part_mapped_at_the_start_stays_small() {
        for (hard_max, most) in [(192 * MIB, 256 * MIB), (4 << 30, 480 * MIB)] {
            let g = HeapGeometry::new(hard_max).unwrap();
            let start = g.layout.near + super::super::young_size::first_end(&g);
            assert!(start <= most, "{hard_max}: {} MiB", start / MIB);
        }
    }

    #[test]
    fn sizes_outside_the_range_are_rejected() {
        for hard_max in [1, MIN_HARD_MAX - 1, MAX_HARD_MAX + 1, u64::MAX] {
            let error = HeapGeometry::new(hard_max).unwrap_err();
            assert!(error.contains("32 MiB"), "{error}");
        }
    }
}
