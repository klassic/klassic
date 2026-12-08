//! M-G1 production wiring for `--gc=generational` (see
//! `docs/gc/production-integration-plan.md`).
//!
//! Thin emitted routines that compose the existing generational components
//! (root steps, TLAB allocation, source access, initialization publish,
//! builtin descriptors, root storage) into the entry points the direct
//! backend calls. M-G1 is an integration scaffold: one mutator, Young pages
//! prepared at startup, no collection. Exhausting the heap is an honest OOM.
//!
//! All state lives in one anonymous mapping whose address is kept in a
//! single data cell: the `Runtime` block at offset 0, then the page table,
//! object-start bitmaps, forward tables and cells, the mark-record arena and
//! the root storage. The heap payload is a second mapping. Internal routines
//! expect the runtime pointer in `V3` (rbx), which no component touches.
use crate::gc_abi::{
    ABI_VERSION, AllocationInto, AllocationPage, AllocationRequest, AllocationResult, ForwardCell,
    ForwardTable, GuardedMarkPrepare, HEAP_PAGE_BYTES, MarkArena, MarkRecord, MetadataLeaseRequest,
    MutatorContext, ObjectHeader, PAGE_READY, PhaseSnapshot, ROOT_SEGMENT_ACTIVE, RootCell,
    RootChange, RootHandle, RootRequest, RootSegment, RootStorage, RootStorageSpec,
    SourceAccessRequest,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

mod alloc;
mod collect;
mod copy;
mod enums;
mod fields;
mod identity;
mod mark;
mod mark_bits;
mod mark_help;
mod offsets;
mod old_inbound;
mod old_reuse;
mod pause;
mod reclaim;
mod remset;
mod roots;
mod scan;
mod sparse_old;
mod stall;
mod starts;
mod startup;
mod stats;
#[cfg(test)]
pub(crate) mod test_support;
mod threads;
mod weak;
mod worker;

use offsets::*;
pub(crate) use stats::{log_delimiters, log_fields};
pub(crate) use threads::{MAX_THREADS, thread_offsets};
pub(crate) use worker::WorkerHooks;

/// Young pages prepared at startup (64 MiB of payload), split into two
/// semispaces of `HALF` pages: allocation fills one, a collection evacuates
/// the live objects into the other and recycles the first.
pub(crate) const PAGES: u64 = 512;
const HALF: u64 = PAGES / 2;
/// Forward cells per page: one per smallest object (32-byte header plus
/// 16-byte minimum payload), so a page can never exhaust its table first.
const CELLS_PER_PAGE: u64 = HEAP_PAGE_BYTES / 48;
/// Object-start bitmap words per page (one bit per 16-byte granule).
const STARTS_WORDS: u64 = HEAP_PAGE_BYTES / 16 / 64;
/// Distinct identity range per page (granules per page).
const IDENTITY_STRIDE: u64 = HEAP_PAGE_BYTES / 16;
/// Frame root cells (LIFO) plus the allocation scratch root.
const ROOT_CELLS: u64 = 1 << 20;
/// Root journal entries; M-G1 has no consumer and drains on FLUSH.
const JOURNAL_ENTRIES: u64 = 4096;
/// Largest payload one page can hold. Larger raw-bytes objects and pointer
/// records are allocated in Old directly.
pub(crate) const MAX_PAYLOAD: u64 = HEAP_PAGE_BYTES - size_of::<ObjectHeader>() as u64;
/// Largest payload of an object allocated in Old directly.
pub(crate) const MAX_LARGE_PAYLOAD: u64 = OLD_HALF - 4096;
/// Bytes the print path copies out of the heap per `write`.
pub(crate) const COPY_OUT_BYTES: u64 = 4096;
/// Synthetic owner metadata-lease token for readiness publication; it is
/// only format-checked and never transferred.
const PUBLISH_LEASE_TOKEN: u64 = (1 << 32) | 1;

const ROOT_RESERVE: u64 = 0;
const ROOT_STORE: u64 = 1;
const ROOT_FLUSH: i32 = 3;
const SOURCE_ENTER: u64 = 0;
const SOURCE_EXIT: u64 = 1;

/// Color bits of every reference while the adopted phase stays initial.
pub(super) fn color() -> u64 {
    u64::from(PhaseSnapshot::initial().color())
}

/// The M-G1 runtime block, at offset 0 of the metadata mapping.
#[repr(C)]
struct Runtime {
    ctx: MutatorContext,
    builtins: [u64; 25],
    heap_base: u64,
    pretouched_bytes: u64,
    hugetlb_bytes: u64,
    discarded_payload_bytes: u64,
    discarded_dead_old_bytes: u64,
    pages: u64,
    next_page: u64,
    segment: u64,
    journal: u64,
    /// Bootstrap and single-mutator frame roots: the top live cell (cell 0, the scratch root,
    /// when no frame root is live), the end of the reserved cells, and the
    /// cell array itself.
    cell_top: u64,
    cell_limit: u64,
    cells: u64,
    alloc_size: u64,
    adopt_slot: u64,
    bind_page: u64,
    pending_ref: u64,
    pending_page: u64,
    pending_cell: u64,
    published: u64,
    objects: u64,
    verified: u64,
    old_objects: u64,
    old_verified: u64,
    verify_fields: u64,
    pages_used: u64,
    space_base: u64,
    space_end: u64,
    collections: u64,
    scan_old: u64,
    from_base: u64,
    from_end: u64,
    from_marks: u64,
    alloc_tag: u64,
    cs_page: u64,
    cs_off: u64,
    cs_field: u64,
    cs_count: u64,
    cs_resume: u64,
    forward_cell: u64,
    scan_new: u64,
    old_top: u64,
    young_mutator_closed_bytes: u64,
    young_worker_closed_bytes: u64,
    young_from_bytes: u64,
    promote_locks: [u64; 64],
    old_base: u64,
    old_from: u64,
    old_from_end: u64,
    full: u64,
    full_collections: u64,
    phase_open: u64,
    field_color: u64,
    pause_depth: u64,
    safepoint_started_ns: u64,
    stopped_started_ns: u64,
    global_stops: u64,
    shadow_roots_visited: u64,
    safepoint_total_ns: u64,
    safepoint_max_ns: u64,
    stopped_total_ns: u64,
    stopped_max_ns: u64,
    safepoint_last_ns: u64,
    pause_sample_len: u64,
    pause_samples_dropped: u64,
    park_sample_len: u64,
    park_samples_dropped: u64,
    budget: u64,
    ry_lo: u64,
    ry_hi: u64,
    ro_lo: u64,
    ro_hi: u64,
    healed: u64,
    old_scan: u64,
    promoted: u64,
    remset_len: u64,
    rs_index: u64,
    /// The slot of the remembered entry the scan is processing.
    rs_slot: u64,
    /// Lazy frame roots (`roots.rs`): the relocation scan's cursor over
    /// the cells live at the pause and the cell it is healing; the mark
    /// cycle's cursor over the cells live at mark start, and whether that
    /// snapshot is still being taken.
    root_rec: u64,
    root_scan: u64,
    root_cell: u64,
    mroot_rec: u64,
    mroot_scan: u64,
    mroots_pending: u64,
    /// Mutator registry gate (ticket counter and serving futex), pause
    /// request depth, live-thread futex, and record high-water bound.
    gate_next: u64,
    gate_serving: u64,
    pause_requested: u64,
    live_threads: u64,
    thread_high: u64,
    /// Weak handle high-water mark, number cleared, and the one-based free
    /// list head (`weak.rs`). The table is at the end of the block.
    weak_len: u64,
    weak_cleared: u64,
    weak_free: u64,
    weak_sweep_cursor: u64,
    weak_mark_yields: u64,
    weak_relocation_yields: u64,
    weak_mark_epoch: u64,
    weak_write_lock: u64,
    /// Double-buffered remembered sets (G07): byte offset (from the
    /// runtime block) of the *current* set, entries still unconsumed in
    /// the *previous* set (non-zero only inside a pause), and counters.
    remset_base: u64,
    remset_prev_len: u64,
    remset_epoch: u64,
    old_mark_start_pages: u64,
    old_mark_covered_pages: u64,
    old_mark_footprint_bytes: u64,
    old_mark_limit: u64,
    old_candidate_page: u64,
    old_candidate_live_bytes: u64,
    old_page_candidates: u64,
    old_candidate_blocked: u64,
    old_candidate_ready: u64,
    old_candidate_starts: [u64; STARTS_WORDS as usize],
    old_candidate_report_page: u64,
    old_candidate_report_live_bytes: u64,
    old_sparse_limit: u64,
    old_only_phase: u64,
    old_only_collections: u64,
    old_sparse_retired: u64,
    old_sparse_free: u64,
    old_sparse_cycles: u64,
    old_sparse_moved_objects: u64,
    old_sparse_reuses: u64,
    old_sparse_indexed_cycles: u64,
    old_sparse_indexed_slots: u64,
    old_inbound_row: u64,
    old_inbound_cursor: u64,
    old_inbound_end: u64,
    old_inbound_slot: u64,
    old_helper_inflight: u64,
    copy_helper_source: u64,
    copy_helper_target: u64,
    copy_helper_descriptor: u64,
    copy_helper_promoted: u64,
    copy_helper_unmarked: u64,
    copy_helper_lost: u64,
    old_helper_copies: u64,
    young_helper_copies: u64,
    young_helper_survivors: u64,
    young_helper_page: u64,
    young_helper_top: u64,
    young_helper_limit: u64,
    young_helper_closed_bytes: u64,
    remset_scan_end: u64,
    remset_helper_slot: u64,
    remset_helper_word: u64,
    remset_helper_inflight: u64,
    remset_helper_dirty: u64,
    remset_helper_kept: u64,
    remset_helper_dropped: u64,
    remset_flips: u64,
    remset_flipped: u64,
    remset_kept: u64,
    /// M-G6 worker: ticket lock, wake sequence (futex word), liveness,
    /// phase-scanned flag, objects scanned by the worker, pending wake,
    /// and the field word a Cheney heal expects (CAS).
    lock_next: u64,
    lock_serving: u64,
    work_seq: u64,
    worker_alive: u64,
    worker_done: u64,
    worker_scanned: u64,
    cs_old: u64,
    /// M-G6 lock-free copying: packed to-space page bounds (next_page in
    /// the low half, the worker's copy_low in the high half), the worker
    /// copy-page chain (top-down), the scan cursor over it, per-copier
    /// scratch and counters.
    bounds: u64,
    from_copy_low: u64,
    /// Background reclamation of the evacuated space (`reclaim.rs`).
    /// Stage 0 means there is no pending job.
    rc_stage: u64,
    /// The helper owns the payload of each Young page at or above its
    /// range's descending cursor. The in-flight lease is page index + 1.
    rc_payload_cursors: [u64; 2],
    rc_payload_inflight: u64,
    reclaim_worker_alive: u64,
    reclaim_worker_pages: u64,
    /// Eleven (cursor, limit) pairs for the primary's reclamation work.
    rc: [u64; 22],
    /// Progress inside the page being recycled (which part, qwords done),
    /// the qwords a step may still zero, and the size of the allocation
    /// that paces a mutator-side step.
    rc_part: u64,
    rc_done: u64,
    rc_budget: u64,
    rc_pace: u64,
    /// Bounds and live-span cursor for the Old page walk.
    rc_old_cursor: u64,
    rc_old_end: u64,
    rc_old_live_end: u64,
    old_reuse_cursor: u64,
    old_reuse_end: u64,
    old_reuse_zeroed: u64,
    old_reuse_len: u64,
    old_reuse_extents: [u64; old_reuse::CAPACITY],
    old_reused_allocations: u64,
    old_split_allocations: u64,
    old_coalesced_extents: u64,
    old_hole_promotions: u64,
    old_trimmed_bytes: u64,
    /// Liveness epochs of the two Young and two Old semispaces.
    mark_epochs: [u64; 4],
    retired_mark_cycle: u64,
    cb_page: u64,
    cb_off: u64,
    progress: u64,
    w_page: u64,
    w_top: u64,
    w_limit: u64,
    w_src: u64,
    w_new: u64,
    w_desc: u64,
    w_promoted: u64,
    w_unmarked: u64,
    worker_copies: u64,
    worker_lost: u64,
    mutator_copies: u64,
    mutator_lost: u64,
    /// Delayed copy publication for single-mutator backends.
    copy_top: u64,
    /// M-G6 concurrent marking state and counters.
    mark_active: u64,
    mark_done: u64,
    mark_trigger_pages: u64,
    mark_finished_pages: u64,
    mark_reloc_cursor: u64,
    mark_valid: u64,
    /// A validated standalone snapshot surviving outside relocation.
    /// One while weak entries are pending, two once swept.
    mark_cut: u64,
    /// Young/Full collection count at the last mark start, plus one.
    mark_start_collection: u64,
    old_mark_trigger_bytes: u64,
    old_mark_start_pending: u64,
    mark_started_for_old_pressure: u64,
    /// Young and Old pending offsets grow from opposite ends of the mark arena.
    mstack_len: u64,
    old_mark_stack_len: u64,
    m_obj: u64,
    m_field: u64,
    m_count: u64,
    /// The second worker's tracing cursor and its out-of-lock field batch.
    mark_helper_obj: u64,
    mark_helper_field: u64,
    mark_helper_count: u64,
    mark_helper_paused: u64,
    mark_helper_inflight: u64,
    mark_helper_batch: [u64; mark_help::BATCH_FIELDS as usize],
    mark_helper_fields: u64,
    mark_helper_marked: u64,
    mark_helper_remaps: u64,
    old_fields_traced_during_young: u64,
    mark_cycles: u64,
    old_pressure_mark_starts: u64,
    old_marks_finished_independently: u64,
    mark_young_overlaps: u64,
    mark_max_young_overlaps: u64,
    mark_flip_assists: u64,
    marked: u64,
    mark_drains: u64,
    unmarked: u64,
    remset_dropped: u64,
    lit_mark: u64,
    /// `--gc-log` pause accounting (`pause.rs`): the open pause's start,
    /// totals, a decade histogram and the longest pause of each kind.
    pause_start: u64,
    pause_max_mark_finish: u64,
    pause_count: u64,
    pause_total: u64,
    pause_max: u64,
    /// Shortest pause, stored as `u64::MAX - ns` so that zero means none.
    pause_min_inverse: u64,
    pause_le_1us: u64,
    pause_le_10us: u64,
    pause_le_100us: u64,
    pause_le_1ms: u64,
    pause_over_1ms: u64,
    pause_max_mark_start: u64,
    pause_max_relocate: u64,
    pause_max_finish: u64,
    pause_max_quantum: u64,
    /// Allocation stalls (`stall.rs`): count, open start, total, longest.
    stall_count: u64,
    stall_start: u64,
    stall_total: u64,
    stall_max: u64,
    /// Shared, read-only age records for Young copies.
    survivor: MarkRecord,
    survivor_twice: MarkRecord,
    /// Minimum source age for normal promotion, fixed for each cycle.
    promotion_age: u64,
    /// Shared MarkRecord (age 0) of every freshly allocated object.
    nursery: MarkRecord,
    /// Reference bits of the object `alloc_raw` returned last.
    last_ref: u64,
    /// The next unreserved identity, and the single-mutator batch cursor.
    identity_high: u64,
    identity_next: u64,
    identity_end: u64,
    /// The next collection must be a full one (a large allocation did not
    /// fit Old), and whether that allocation already forced one.
    force_full: u64,
    large_retry: u64,
    /// The thread records, after every scalar a pause reads so that they
    /// keep the offsets (and pages) they had before threads existed.
    threads: [u64; threads::MAX_THREADS as usize * threads::RECORD_WORDS],
    /// Relocation scan frontier of each mutator allocation page.
    young_scan_top: [u64; PAGES as usize],
    young_scan_epoch: u64,
    marks: MarkArena,
    request: AllocationRequest,
    into: AllocationInto,
    result: AllocationResult,
    alloc_root: RootRequest,
    frame_root: RootRequest,
    spec: RootStorageSpec,
    access: SourceAccessRequest,
    publish: GuardedMarkPrepare,
    /// Native bounce buffer: heap-string bytes are copied here before a
    /// blocking `write`, so no managed address reaches the kernel.
    copy_out: [u8; COPY_OUT_BYTES as usize],
    /// The weak table, last: it is large and a program without weak
    /// handles never touches it.
    weak: [u64; weak::WEAK_ENTRIES * weak::WEAK_WORDS],
}

const _: () = assert!(size_of::<u64>() * 25 == 200); // BuiltinDescriptors
const _: () = assert!(offset_of!(MutatorContext, abi_version) == 0);
const _: () = assert!(offset_of!(MutatorContext, state) == 4);
const _: () = assert!(size_of::<RootCell>() == 32);
const _: () = assert!(size_of::<AllocationPage>() == 112);

const fn round_up(value: u64, align: u64) -> u64 {
    value.div_ceil(align) * align
}

/// Byte offsets inside the metadata mapping.
struct Layout {
    pages: u64,
    starts: u64,
    tables: u64,
    cells: u64,
    marks: u64,
    roots: u64,
    roots_bytes: u64,
    remset: u64,
    remset2: u64,
    rbits: u64,
    mbits: u64,
    mstack: u64,
    old_mark_pages: u64,
    old_mark_span_ends: u64,
    old_discards: u64,
    old_headers: u64,
    old_large_extents: u64,
    old_inbound_rows: u64,
    old_inbound_epochs: u64,
    object_starts: u64,
    verify_starts: u64,
    pause_samples: u64,
    park_samples: u64,
    total: u64,
}

const fn layout() -> Layout {
    let pages = round_up(size_of::<Runtime>() as u64, 4096);
    let starts = pages + PAGES * size_of::<AllocationPage>() as u64;
    let tables = starts + PAGES * STARTS_WORDS * 8;
    let cells = round_up(tables + PAGES * size_of::<ForwardTable>() as u64, 64);
    let marks = cells + PAGES * CELLS_PER_PAGE * size_of::<ForwardCell>() as u64;
    let roots = round_up(
        marks + PAGES * CELLS_PER_PAGE * size_of::<MarkRecord>() as u64,
        64,
    );
    let roots_bytes = size_of::<RootStorage>() as u64
        + ROOT_CELLS * size_of::<RootCell>() as u64
        + JOURNAL_ENTRIES * size_of::<RootChange>() as u64;
    let remset = round_up(roots + roots_bytes, 64);
    let remset2 = round_up(remset + REMSET_ENTRIES * 8, 64);
    let rbits = round_up(remset2 + REMSET_ENTRIES * 8, 64);
    let mbits = round_up(rbits + RBITS_WORDS * 8, 64);
    let mstack = round_up(mbits + mark_bits::WORDS * 8, 64);
    let old_mark_pages = round_up(mstack + MSTACK_ENTRIES * 8, 64);
    let old_mark_span_ends = old_mark_pages + OLD_MARK_PAGE_COUNT * 8;
    let old_discards = old_mark_span_ends + OLD_MARK_PAGE_COUNT * 8;
    let old_headers = old_discards + OLD_MARK_PAGE_COUNT * 8;
    let old_large_extents = old_headers + OLD_MARK_PAGE_COUNT * 8;
    let old_inbound_rows = round_up(old_large_extents + OLD_MARK_PAGE_COUNT * 16, 64);
    let old_inbound_epochs = old_inbound_rows + OLD_MARK_PAGE_COUNT * old_inbound::ROW_BYTES;
    let object_starts = round_up(old_inbound_epochs + OLD_MARK_PAGE_COUNT * 8, 64);
    let verify_starts = object_starts + OBJECT_START_WORDS * 8;
    let pause_samples = round_up(verify_starts + OBJECT_START_WORDS * 8, 64);
    let park_samples = pause_samples + PAUSE_SAMPLE_CAPACITY * PAUSE_SAMPLE_BYTES;
    let total = round_up(
        park_samples + PARK_SAMPLE_CAPACITY * PAUSE_SAMPLE_BYTES,
        4096,
    );
    Layout {
        pages,
        starts,
        tables,
        cells,
        marks,
        roots,
        roots_bytes,
        remset,
        remset2,
        rbits,
        mbits,
        mstack,
        old_mark_pages,
        old_mark_span_ends,
        old_discards,
        old_headers,
        old_large_extents,
        old_inbound_rows,
        old_inbound_epochs,
        object_starts,
        verify_starts,
        pause_samples,
        park_samples,
        total,
    }
}

const L: Layout = layout();
const PAUSE_SAMPLE_CAPACITY: u64 = 32_768;
const PARK_SAMPLE_CAPACITY: u64 = 262_144;
pub(crate) const PAUSE_SAMPLE_BYTES: u64 = 16;

pub(crate) fn shadow_roots_visited_offset() -> u32 {
    offset_of!(Runtime, shadow_roots_visited) as u32
}

pub(crate) fn pause_sample_offsets() -> (i32, i32) {
    (
        d(L.pause_samples as usize),
        d(offset_of!(Runtime, pause_sample_len)),
    )
}

pub(crate) fn park_sample_offsets() -> (i32, i32) {
    (
        d(L.park_samples as usize),
        d(offset_of!(Runtime, park_sample_len)),
    )
}

pub(crate) const PAUSE_SAMPLE_START: &[u8] =
    br#"{"collector":"generational","event":"pause","safepoint_ns":"#;
pub(crate) const PAUSE_SAMPLE_STOPPED: &[u8] = br#", "stopped_ns":"#;
pub(crate) const PARK_SAMPLE_START: &[u8] =
    br#"{"collector":"generational","event":"park","mutator_slot":"#;
pub(crate) const PARK_SAMPLE_DURATION: &[u8] = br#", "park_ns":"#;
pub(crate) const PAUSE_SAMPLE_END: &[u8] = b"}\n";
/// End of the Young pages (heap offset); the Old region follows.
pub(super) const YOUNG_END: u64 = (PAGES + 1) * HEAP_PAGE_BYTES;
/// Old generation: two semispaces of `OLD_HALF`. Promotion bump-allocates
/// into the current half; a full collection copies every live object into
/// the other half.
pub(super) const OLD_HALF: u64 = 64 << 20;
const OLD_MARK_PAGE_COUNT: u64 = OLD_BYTES / HEAP_PAGE_BYTES;
pub(super) const OLD_BYTES: u64 = 2 * OLD_HALF;
/// A Young collection may promote at most one Young semispace.
pub(super) const YOUNG_SEMI_BYTES: u64 = (PAGES / 2) * HEAP_PAGE_BYTES;
pub(crate) const HEAP_BYTES: u64 = YOUNG_END + OLD_BYTES;
/// Capacity of each of the two remembered sets (current/previous): Old
/// fields that hold Young payload addresses.
pub(super) const REMSET_ENTRIES: u64 = 1 << 20;
/// Remembered-slot bitmap: one bit per 8-byte heap word.
pub(super) const RBITS_WORDS: u64 = HEAP_BYTES / 8 / 64;
/// Object-start bitmap: one bit per 16-byte heap granule.
pub(super) const OBJECT_START_WORDS: u64 = HEAP_BYTES / 16 / 64;
/// Maximum pending mark work items.
pub(super) const MSTACK_ENTRIES: u64 = 1 << 22;
/// Concurrent marking starts once this many Young pages are in use.
pub(super) const MARK_TRIGGER_PAGES: u64 = HALF / 4;
const _: () = assert!(L.total < i32::MAX as u64);
const _: () = assert!(L.pages >= size_of::<Runtime>() as u64);
const _: () = assert!(L.pages < L.starts && L.starts < L.tables && L.tables < L.cells);
const _: () = assert!(L.cells < L.marks && L.marks < L.roots && L.roots < L.total);
const _: () =
    assert!(L.starts.is_multiple_of(8) && L.tables.is_multiple_of(8) && L.cells.is_multiple_of(8));
const _: () =
    assert!(L.marks.is_multiple_of(8) && L.roots.is_multiple_of(8) && L.total.is_multiple_of(4096));
const _: () = assert!(HEAP_BYTES.is_multiple_of(4096));
// One forward cell per smallest possible object on a page.
const _: () = assert!(CELLS_PER_PAGE * 48 <= HEAP_PAGE_BYTES);

fn d(offset: usize) -> i32 {
    i32::try_from(offset).expect("runtime offset fits disp32")
}
fn imm(value: u64) -> i32 {
    i32::try_from(value).expect("layout constant fits imm32")
}

/// Objects scanned per allocation while a relocation phase is open.
const QUANTUM_OBJECTS: u64 = 64;

const HANDLE_CELL: usize = offset_of!(RootRequest, handle) + offset_of!(RootHandle, cell);
const REQUEST_VALUE: usize = offset_of!(RootRequest, value);
/// Every M-G1 segment uses scope 1; it is never retired.
const SEGMENT_SCOPE: u64 = 1;

/// Offsets (in the runtime block) of the two flags the backend's inline
/// frame-root fast paths test: a relocation phase is open (a root load
/// must take the barrier), and a mark cycle is still taking its root
/// snapshot (a root store must take the SATB barrier).
pub(crate) fn root_flag_offsets() -> (i32, i32) {
    (d(RT_PHASE_OPEN), d(RT_MROOTS_PENDING))
}

/// Offset of the copy-out buffer inside the runtime block.
pub(crate) fn copy_out_offset() -> i32 {
    d(offset_of!(Runtime, copy_out))
}

pub(crate) fn hugetlb_bytes_offset() -> i32 {
    d(offset_of!(Runtime, hugetlb_bytes))
}

/// Entry points and leaf subroutines, all created by the backend.
pub(crate) struct Labels<T> {
    /// `() -> ()`: map and prepare the runtime; preserves rbx.
    pub startup: T,
    /// Legacy `gc_alloc` ABI: V7 = payload bytes, V6 = legacy tag ->
    /// V0 = payload address. Clobbers the caller-saved registers.
    pub alloc: T,
    /// V0 = frame slot address. Roots the raw address (or null) the slot
    /// holds in a fresh LIFO cell and leaves the cell pointer in the slot.
    /// Preserves every register.
    pub root_adopt: T,
    /// Clear and pop the top LIFO cell. Preserves every register.
    pub root_pop: T,
    /// V0 = payload address (or null), V1 = frame slot address. Stores
    /// through the slot's cell. Preserves every register.
    pub root_store: T,
    /// V0 = cell pointer -> V0 = payload address (or null), via READ_RAW.
    /// Preserves every other register.
    pub root_load: T,
    /// Publish the pending object, then walk every used page and count
    /// objects / published headers into the runtime stats. Clobbers the
    /// caller-saved registers.
    pub verify: T,
    /// `(V7 = bytes) -> V0 = zeroed mapping or 0` (backend supplied).
    pub map: T,
    /// Optional alternative for the payload heap only, with V3 = runtime.
    pub heap_map: Option<T>,
    /// V7 = address, V1 = qwords, V0 = bytes the OS discarded.
    /// The backend leaf preserves the arguments and the other registers.
    pub discard_payload: Option<T>,
    step: T,
    tlab_page: T,
    pub(crate) close_tlab: T,
    alloc_into: T,
    source_access: T,
    publish: T,
    builtin_prepare: T,
    root_storage_prepare: T,
    publish_pending: T,
    alloc_raw: T,
    alloc_copy: T,
    fresh_identity: T,
    trim_old_tail: T,
    record_old_edge: T,
    check_old_edge: T,
    collect: T,
    collect_old: T,
    forward: T,
    cheney: T,
    finish: T,
    quantum: T,
    /// Heap-field load: V0 = reference bits -> V0 = payload address.
    /// Preserves every other register.
    pub field_load: T,
    /// Heap-field store (legacy `gc_store_pointer` ABI): V7 = field
    /// address, V6 = payload address or null.
    pub field_store: T,
    pub flush_remembered: T,
    pub flush_satb: T,
    flush_satb_locked: T,
    /// Legacy `gc_deep_equal` ABI: V7, V6 = payload addresses -> V0 bool.
    pub deep_equal: T,
    /// Weak handles. `weak_new`: V0 = payload address -> V0 = handle (all
    /// ones: the table is full). `weak_get`: V0 = handle -> V0 = payload
    /// address or null. `weak_alive`: V0 = handle -> V0 = 0 or 1. Each
    /// preserves every other register.
    pub weak_new: T,
    pub weak_get: T,
    pub weak_alive: T,
    /// V0 = address of a native cell holding a payload address (or null):
    /// evacuate its referent and rewrite the cell. Called from `literals`.
    pub forward_cell_entry: T,
    /// Backend routine visiting every collection-literal cell through
    /// `forward_cell_entry` (just `ret` when there are none).
    pub literals: T,
    zero: T,
    drain: T,
    fail: T,
    oom: T,
    too_large: T,
    old_full: T,
    /// Recursive body of `deep_equal`.
    deep_equal_body: T,
    /// One bounded step of the open reclamation job: V0 = 1 when none is
    /// left. The caller holds the collector lock.
    reclaim_step: T,
    /// Run the reclamation job to completion (same contract).
    reclaim_all: T,
    /// M-G6 GC worker thread (None: the single-threaded incremental path).
    worker: Option<worker::WorkerLabels<T>>,
    /// `--gc-log`: time every pause (`pause.rs`).
    timing: bool,
    timed_stop: T,
    timed_start: T,
    pub(crate) park_clock: T,
    pub(crate) park_end: T,
    pub(crate) summarize_old_mark: T,
    pub(crate) verify_heap: bool,
    pub(crate) pause_samples: bool,
    pub(crate) mutators: Option<MutatorHooks<T>>,
}

/// The Linux backend supplies rendezvous and registry leaves.
#[derive(Clone, Copy)]
pub(crate) struct MutatorHooks<T> {
    pub(crate) enter_gate: T,
    pub(crate) leave_gate: T,
    pub(crate) stop: T,
    pub(crate) start: T,
    pub(crate) poll: T,
}

/// Labels the backend already calls, bound to M-G routines under the flag.
pub(crate) struct Backend<T> {
    pub field_store: T,
    pub deep_equal: T,
    pub literals: T,
}

impl<T: Copy> Labels<T> {
    /// `map` and `alloc` are backend labels: the mapping leaf and the
    /// existing allocation entry every site already calls.
    pub(crate) fn new(
        mut create: impl FnMut() -> T,
        map: T,
        alloc: T,
        backend: Backend<T>,
    ) -> Self {
        Self {
            startup: create(),
            alloc,
            root_adopt: create(),
            root_pop: create(),
            root_store: create(),
            root_load: create(),
            verify: create(),
            map,
            heap_map: None,
            discard_payload: None,
            step: create(),
            tlab_page: create(),
            close_tlab: create(),
            alloc_into: create(),
            source_access: create(),
            publish: create(),
            builtin_prepare: create(),
            root_storage_prepare: create(),
            publish_pending: create(),
            alloc_raw: create(),
            alloc_copy: create(),
            fresh_identity: create(),
            trim_old_tail: create(),
            record_old_edge: create(),
            check_old_edge: create(),
            collect: create(),
            collect_old: create(),
            forward: create(),
            cheney: create(),
            finish: create(),
            quantum: create(),
            field_load: create(),
            field_store: backend.field_store,
            flush_remembered: create(),
            flush_satb: create(),
            flush_satb_locked: create(),
            deep_equal: backend.deep_equal,
            weak_new: create(),
            weak_get: create(),
            weak_alive: create(),
            forward_cell_entry: create(),
            literals: backend.literals,
            zero: create(),
            drain: create(),
            fail: create(),
            oom: create(),
            too_large: create(),
            old_full: create(),
            deep_equal_body: create(),
            reclaim_step: create(),
            reclaim_all: create(),
            worker: None,
            timing: false,
            timed_stop: create(),
            timed_start: create(),
            park_clock: create(),
            park_end: create(),
            summarize_old_mark: create(),
            verify_heap: false,
            pause_samples: false,
            mutators: None,
        }
    }

    /// Time every pause for the `--gc-log` report.
    pub(crate) fn with_timing(mut self, timing: bool) -> Self {
        self.timing = timing;
        self
    }

    pub(crate) fn timing_enabled(&self) -> bool {
        self.timing
    }

    /// Run relocation on a GC worker thread spawned through `hooks`.
    pub(crate) fn with_worker(mut self, hooks: WorkerHooks<T>, create: impl FnMut() -> T) -> Self {
        self.worker = Some(worker::WorkerLabels::new(hooks, create));
        self
    }

    /// Whether a GC worker (and with it concurrent marking) is configured.
    pub(crate) fn has_worker(&self) -> bool {
        self.worker.is_some()
    }

    /// Entry of the worker thread (the backend's `spawn` jumps here).
    pub(crate) fn worker_entry(&self) -> Option<T> {
        self.worker.as_ref().map(|w| w.entry)
    }

    pub(crate) fn reclaim_worker_entry(&self) -> Option<T> {
        self.worker.as_ref().map(|w| w.reclaim_entry)
    }

    /// The backend hooks the worker was configured with.
    pub(crate) fn worker_hooks(&self) -> Option<&WorkerHooks<T>> {
        self.worker.as_ref().map(|w| &w.hooks)
    }
}

pub(crate) const FAIL_TEXT: &[u8] = b"klassic gc: --gc=generational runtime invariant violated\n";
pub(crate) const OOM_TEXT: &[u8] =
    b"klassic gc: out of memory (--gc=generational live data exceeds a young semispace)\n";
pub(crate) const OLD_FULL_TEXT: &[u8] =
    b"klassic gc: out of memory (--gc=generational live data exceeds an Old semispace)\n";
pub(crate) const TOO_LARGE_TEXT: &[u8] =
    b"klassic gc: object too large for --gc=generational (raw bytes and pointer records must fit in one Old half, other objects in one page)\n";

/// Data the routines read: the cell holding the runtime pointer and the
/// three diagnostics above.
pub(crate) struct Data<D> {
    pub runtime: D,
    pub fail_text: D,
    pub oom_text: D,
    pub too_large_text: D,
    pub old_full_text: D,
}

fn load_runtime<E: PortableAsm>(a: &mut E, runtime: E::DataLabel) {
    a.mov_data_addr(R::V3, runtime);
    a.load_ptr_disp32(R::V3, R::V3, 0);
}

fn lea_rt<E: PortableAsm>(a: &mut E, dst: R, offset: usize) {
    a.mov_reg_reg(dst, R::V3);
    a.add_reg_imm32(dst, d(offset));
}

fn store_rt_imm<E: PortableAsm>(a: &mut E, offset: usize, value: u64) {
    a.mov_imm64(R::V0, value);
    a.store_ptr_disp32(R::V3, d(offset), R::V0);
}

/// Store `V3 + field` into the runtime block at `offset`.
fn store_rt_addr<E: PortableAsm>(a: &mut E, offset: usize, field: usize) {
    lea_rt(a, R::V0, field);
    a.store_ptr_disp32(R::V3, d(offset), R::V0);
}

/// `status = step(ctx, request, op)`, draining the journal and retrying on
/// FLUSH; any other non-OK status is a fatal invariant failure.
fn root_step<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, request: usize, op: u64) {
    let retry = a.create_text_label();
    let done = a.create_text_label();
    a.bind_text_label(retry);
    lea_rt(a, R::V7, RT_CTX);
    lea_rt(a, R::V6, request);
    a.mov_imm64(R::V2, op);
    a.call_label(l.step);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    a.cmp_reg_imm8(R::V0, ROOT_FLUSH as i8);
    a.jcc_label(C::NotEqual, l.fail);
    a.call_label(l.drain);
    a.jmp_label(retry);
    a.bind_text_label(done);
}

/// Tag bit marking an immortal pointer outside the managed heap (static
/// enum constants in native data). Heap references always have bit 0
/// clear (their metadata is a phase color), so the tag is unambiguous; such
/// values are carried verbatim and never traced or moved.
pub(super) const EXTERNAL: i32 = 1;

/// `value` (a payload address or null) -> reference bits, in place.
fn encode<E: PortableAsm>(a: &mut E, value: R, scratch: R) {
    let null = a.create_text_label();
    let external = a.create_text_label();
    a.test_reg_reg(value, value);
    a.jcc_label(C::Equal, null);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(value, scratch);
    a.jcc_label(C::Below, external);
    a.mov_imm64(scratch, HEAP_BYTES);
    a.cmp_reg_reg(value, scratch);
    a.jcc_label(C::AboveOrEqual, external);
    a.shl_reg_imm8(value, 16);
    a.mov_imm64(scratch, color());
    a.or_reg_reg(value, scratch);
    a.jmp_label(null);
    a.bind_text_label(external);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(value, scratch);
    a.mov_imm64(scratch, EXTERNAL as u64);
    a.or_reg_reg(value, scratch);
    a.bind_text_label(null);
}

/// Reference bits (or null, or an external tagged pointer) -> address.
fn decode<E: PortableAsm>(a: &mut E, value: R, scratch: R) {
    let null = a.create_text_label();
    let external = a.create_text_label();
    a.test_reg_reg(value, value);
    a.jcc_label(C::Equal, null);
    a.bt_reg_imm8(value, 0);
    a.jcc_label(C::Below, external);
    a.shr_reg_imm8(value, 16);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(value, scratch);
    a.jmp_label(null);
    a.bind_text_label(external);
    a.mov_imm64(scratch, !1);
    a.and_reg_reg(value, scratch);
    a.bind_text_label(null);
}

/// Emit every M-G1 routine except `map`.
pub(crate) fn emit<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    data: &Data<E::DataLabel>,
    stderr_fd: u64,
    stress: bool,
    pre_touch: bool,
) {
    emit_leaves(a, l);
    worker::emit_worker(a, l, data.runtime);
    startup::emit_startup(a, l, data.runtime, pre_touch);
    alloc::emit_alloc(a, l, data.runtime, stress);
    old_reuse::emit_trim_tail(a, l);
    collect::emit_collect(a, l, stress);
    reclaim::emit_reclaim(a, l);
    old_inbound::emit_access(a, l);
    enums::emit_enums(a, l, data.runtime);
    remset::emit_flush_remembered(a, l, data.runtime);
    copy::emit_forwards(a, l);
    scan::emit_cheneys(a, l);
    mark::emit_mark(a, l);
    mark::emit_summary(a, l, data.runtime);
    mark::emit_satb_flush(a, l, data.runtime);
    alloc::emit_publish_pending(a, l);
    roots::emit_roots(a, l, data.runtime);
    weak::emit_weak(a, l, data.runtime);
    pause::emit_rendezvous(a, l);
    pause::emit_mutator_park(a, l, data.runtime);
    roots::emit_verify(a, l, data.runtime);
    // drain: consumed = published (the journal has no consumer in M-G1).
    a.bind_text_label(l.drain);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_JOURNAL));
    a.load_ptr_disp32(
        R::V1,
        R::V0,
        d(offset_of!(crate::gc_abi::BufferCursor, published)),
    );
    a.store_ptr_disp32(
        R::V0,
        d(offset_of!(crate::gc_abi::BufferCursor, consumed)),
        R::V1,
    );
    a.ret();
    for (label, text, len) in [
        (l.fail, data.fail_text, FAIL_TEXT.len()),
        (l.oom, data.oom_text, OOM_TEXT.len()),
        (l.too_large, data.too_large_text, TOO_LARGE_TEXT.len()),
        (l.old_full, data.old_full_text, OLD_FULL_TEXT.len()),
    ] {
        a.bind_text_label(label);
        a.plat_write_data(stderr_fd, text, len);
        a.plat_exit(1);
    }
}

fn emit_leaves<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    use crate::gc_codegen::{descriptors, heap, root_lifetime, root_storage, roots};
    a.bind_text_label(l.step);
    roots::emit_step(a);
    a.ret();
    a.bind_text_label(l.tlab_page);
    heap::emit_tlab_page_locked(a);
    a.ret();
    a.bind_text_label(l.alloc_into);
    root_lifetime::alloc_into::emit_alloc_into(a);
    a.ret();
    a.bind_text_label(l.source_access);
    root_lifetime::source_access::emit_source_access(a);
    a.ret();
    a.bind_text_label(l.publish);
    root_lifetime::initialization::emit_publish(a);
    a.ret();
    a.bind_text_label(l.builtin_prepare);
    descriptors::emit_builtin_prepare(a);
    a.ret();
    a.bind_text_label(l.root_storage_prepare);
    root_storage::emit_prepare(a);
    a.ret();
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn initial_color_encodes_valid_references() {
        let reference = crate::gc_abi::encode_ref(HEAP_PAGE_BYTES + 32, color() as u16)
            .expect("initial-phase color is valid reference metadata");
        assert_eq!(reference.bits(), ((HEAP_PAGE_BYTES + 32) << 16) | color());
    }
}
