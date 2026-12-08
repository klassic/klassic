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
    ABI_VERSION, AllocationInto, AllocationPage, AllocationRequest, ForwardCell, ForwardTable,
    GuardedMarkPrepare, HEAP_PAGE_BYTES, MarkArena, MarkRecord, MetadataLeaseRequest,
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
mod epoch_wrap;
mod fields;
mod identity;
mod lane;
mod mark;
mod mark_bits;
mod mark_help;
mod mark_satb;
mod mark_trace;
mod masks;
mod offsets;
mod old_assist;
mod old_boundary;
mod old_inbound;
mod old_reuse;
mod pause;
mod reclaim;
mod reclaim_old;
mod remset;
mod remset_lease;
mod remset_remap;
mod roots;
mod runtime;
mod scan;
mod sparse_old;
mod stall;
mod starts;
mod startup;
mod stats;
mod store_fast;
#[cfg(test)]
pub(crate) mod test_support;
mod threads;
mod weak;
mod worker;
mod young_lane;

use offsets::*;
use runtime::Runtime;
pub(crate) use stats::{log_delimiters, log_fields};
pub(crate) use store_fast::YOUNG_PAYLOADS;
pub(crate) use threads::{GATE_SLOTS, MAX_THREADS, ThreadOffsets, thread_offsets};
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

/// Low 16 bits of the collector's internal reference bits: `encode` /
/// `decode`, `LAST_REF`, the copier's `forward` interface and forwarding
/// targets. A constant tag that tells a reference from a forwarding word
/// (`copy::FWD16`) or an external pointer, not a phase color. It is never
/// stored in a heap field: field words carry the published `field_color`
/// (`fields.rs`), and every path from these bits to a field re-encodes them.
pub(super) fn ref_tag() -> u64 {
    u64::from(PhaseSnapshot::initial().color())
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
    ystack: u64,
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
    let ystack = round_up(mstack + MSTACK_ENTRIES * 8, 64);
    let old_mark_pages = round_up(ystack + YSTACK_ENTRIES * 8, 64);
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
        ystack,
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
/// The Young lane's work stack (`young_lane.rs`): a mark bit admits each
/// Young object once per trace, and the smallest object (header plus the
/// minimum payload) takes 32 bytes of a Young semispace.
pub(super) const YSTACK_ENTRIES: u64 = YOUNG_SEMI_BYTES / 32;
const _: () = assert!(size_of::<crate::gc_abi::ObjectHeader>() + 16 >= 32);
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
/// snapshot (a root store must take the SATB barrier): either lane.
pub(crate) fn root_flag_offsets() -> (i32, i32) {
    (d(RT_PHASE_OPEN), d(lane::ROOTS_ANY_PENDING))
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
    /// `--gc-verify` check of an inline fast-path hit (`fields.rs`): V0 =
    /// word, V1 = the inline result, V10 = field address -> V0 = result.
    /// Preserves every other register.
    pub field_load_check: T,
    /// Heap-field store (legacy `gc_store_pointer` ABI): V7 = field
    /// address, V6 = payload address or null.
    pub field_store: T,
    /// `--gc-verify` check of a store fast-path hit (`store_fast.rs`): V0
    /// = old word, V6 = value, V7 = field address. Preserves every register.
    pub field_store_check: T,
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
    /// `--gc-verify`: check every thread's bad masks (`masks.rs`).
    verify_masks: T,
    pub(crate) park_clock: T,
    pub(crate) park_end: T,
    pub(crate) summarize_old_mark: T,
    pub(crate) verify_heap: bool,
    /// `--gc-epoch-stress`: start the epochs near their wrap points
    /// (`epoch_wrap.rs`).
    pub(crate) epoch_stress: bool,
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
            field_load_check: create(),
            field_store_check: create(),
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
            verify_masks: create(),
            park_clock: create(),
            park_end: create(),
            summarize_old_mark: create(),
            verify_heap: false,
            epoch_stress: false,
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
    a.mov_imm64(scratch, ref_tag());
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
    mark::emit_mark(a, l, &lane::OLD);
    mark::emit_mark(a, l, &lane::YOUNG);
    mark::emit_summary(a, l, data.runtime);
    mark::emit_satb_flush(a, l, data.runtime);
    alloc::emit_publish_pending(a, l);
    roots::emit_roots(a, l, data.runtime);
    weak::emit_weak(a, l, data.runtime);
    pause::emit_rendezvous(a, l);
    pause::emit_mutator_park(a, l, data.runtime);
    roots::emit_verify(a, l, data.runtime);
    masks::emit_verify(a, l);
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
        let reference = crate::gc_abi::encode_ref(HEAP_PAGE_BYTES + 32, ref_tag() as u16)
            .expect("initial-phase color is valid reference metadata");
        assert_eq!(reference.bits(), ((HEAP_PAGE_BYTES + 32) << 16) | ref_tag());
    }
}
