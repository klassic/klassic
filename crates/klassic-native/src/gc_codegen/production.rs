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

mod admission;
mod alloc;
mod bounds;
mod collect;
mod copy;
mod director;
mod enums;
mod epoch_wrap;
mod events;
mod fields;
mod geometry;
mod handles;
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
mod old_holes;
mod old_inbound;
mod old_lab;
mod old_reuse;
mod old_runs;
mod old_window;
mod pace;
mod page_help;
mod pause;
mod pins;
mod reclaim;
mod reclaim_old;
mod reloc_set;
mod remset;
mod remset_lease;
mod remset_remap;
mod reserve;
mod root_window;
mod roots;
mod runtime;
mod scan;
mod scanner;
mod sparse_old;
mod stall;
mod starts;
mod startup;
mod stats;
mod store_fast;
#[cfg(test)]
pub(crate) mod test_support;
mod threads;
mod uncommit;
mod weak;
mod worker;
mod young_cap;
mod young_lane;

pub(crate) use geometry::HeapGeometry;

pub(crate) use admission::{
    event_delimiters as assumption_event_delimiters, event_fields as assumption_event_fields,
};
pub(crate) use events::{
    END as CYCLE_EVENT_END, GENERATIONS as CYCLE_EVENT_GENERATIONS, LABELS as CYCLE_EVENT_LABELS,
    START as CYCLE_EVENT_START, WORDS as CYCLE_EVENT_WORDS, offsets as cycle_event_offsets,
};
use offsets::*;
use runtime::Runtime;
pub(crate) use stats::{log_delimiters, log_fields};
pub(crate) use threads::{GATE_SLOTS, MAX_THREADS, ThreadOffsets, thread_offsets};
pub(crate) use worker::WorkerHooks;

/// Forward cells per page: one per smallest object (32-byte header plus
/// 16-byte minimum payload), so a page can never exhaust its table first.
const CELLS_PER_PAGE: u64 = HEAP_PAGE_BYTES / 48;
/// Object-start bitmap words per page (one bit per 16-byte granule).
const STARTS_WORDS: u64 = HEAP_PAGE_BYTES / 16 / 64;
/// Old pages one sparse relocation can move (`reloc_set.rs`).
const RELOC_PAGES: usize = 16;
/// Distinct identity range per page (granules per page).
const IDENTITY_STRIDE: u64 = HEAP_PAGE_BYTES / 16;
/// Frame root cells (LIFO) plus the allocation scratch root.
const ROOT_CELLS: u64 = 1 << 20;
/// Root journal entries; M-G1 has no consumer and drains on FLUSH.
const JOURNAL_ENTRIES: u64 = 4096;
/// Largest payload one page can hold. Larger raw-bytes objects and pointer
/// records are allocated in Old directly.
pub(crate) const MAX_PAYLOAD: u64 = HEAP_PAGE_BYTES - size_of::<ObjectHeader>() as u64;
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

const PAUSE_SAMPLE_CAPACITY: u64 = 32_768;
const PARK_SAMPLE_CAPACITY: u64 = 262_144;
const STALL_SAMPLE_CAPACITY: u64 = 262_144;
/// A pause or park sample: two duration words, then the monotonic time in
/// nanoseconds at which it ended (`end_ns`), so windows can be formed for
/// minimum mutator utilization (step 8c). The fourth word pads to a power
/// of two.
pub(crate) const PAUSE_SAMPLE_BYTES: u64 = 32;

pub(crate) fn pause_sample_offsets(g: &HeapGeometry) -> (i32, i32) {
    (
        d(g.layout.pause_samples as usize),
        d(offset_of!(Runtime, pause_sample_len)),
    )
}

pub(crate) fn park_sample_offsets(g: &HeapGeometry) -> (i32, i32) {
    (
        d(g.layout.park_samples as usize),
        d(offset_of!(Runtime, park_sample_len)),
    )
}

/// (live counter, report copy) pairs the `--gc-log` report copies before
/// it writes its first byte; the summary and the sample lists read the
/// copies.
pub(crate) fn report_snapshot() -> [(i32, i32); 6] {
    [
        (
            d(offset_of!(Runtime, pause_sample_len)),
            d(offset_of!(Runtime, report_pause_len)),
        ),
        (
            d(offset_of!(Runtime, pause_samples_dropped)),
            d(offset_of!(Runtime, report_pause_dropped)),
        ),
        (
            d(offset_of!(Runtime, global_stops)),
            d(offset_of!(Runtime, report_global_stops)),
        ),
        (
            d(offset_of!(Runtime, park_sample_len)),
            d(offset_of!(Runtime, report_park_len)),
        ),
        (
            d(offset_of!(Runtime, park_samples_dropped)),
            d(offset_of!(Runtime, report_park_dropped)),
        ),
        (
            d(offset_of!(Runtime, stall_sample_len)),
            d(offset_of!(Runtime, report_stall_len)),
        ),
    ]
}

/// The report's `(samples, count)` offsets: the count is its copy.
pub(crate) fn report_sample_offsets(g: &HeapGeometry) -> [(i32, i32); 3] {
    [
        (
            d(g.layout.pause_samples as usize),
            d(offset_of!(Runtime, report_pause_len)),
        ),
        (
            d(g.layout.park_samples as usize),
            d(offset_of!(Runtime, report_park_len)),
        ),
        (
            d(g.layout.stall_samples as usize),
            d(offset_of!(Runtime, report_stall_len)),
        ),
    ]
}

pub(crate) fn stall_sample_offsets(g: &HeapGeometry) -> (i32, i32) {
    (
        d(g.layout.stall_samples as usize),
        d(offset_of!(Runtime, stall_sample_len)),
    )
}

pub(crate) const PAUSE_SAMPLE_START: &[u8] =
    br#"{"collector":"generational","event":"pause","version":1,"safepoint_ns":"#;
pub(crate) const PAUSE_SAMPLE_STOPPED: &[u8] = br#", "stopped_ns":"#;
pub(crate) const PARK_SAMPLE_START: &[u8] =
    br#"{"collector":"generational","event":"park","version":1,"mutator_slot":"#;
pub(crate) const PARK_SAMPLE_DURATION: &[u8] = br#", "park_ns":"#;
/// An allocation stall or a pacing assist: the time a mutator spent doing
/// collector work instead of its own (step 8c).
pub(crate) const STALL_SAMPLE_START: &[u8] =
    br#"{"collector":"generational","event":"stall","version":1,"mutator_slot":"#;
pub(crate) const STALL_SAMPLE_DURATION: &[u8] = br#", "stall_ns":"#;
pub(crate) const SAMPLE_END_NS: &[u8] = br#", "end_ns":"#;
pub(crate) const PAUSE_SAMPLE_END: &[u8] = b"}\n";
/// Maximum pending mark work items.
pub(super) const MSTACK_ENTRIES: u64 = 1 << 22;
const _: () = assert!(size_of::<crate::gc_abi::ObjectHeader>() + 16 >= 32);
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

/// Offset (in the runtime block) of the root load barrier's bad-granule
/// table: one word per 64 KiB granule of an address, modulo 2^16.
pub(crate) fn root_bad_table_offset(g: &HeapGeometry) -> i32 {
    root_window::table_offset(g)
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
    /// `V0 -> V0`, before a mutator blocks in `sleep`: help the active Old
    /// mark for a bounded time (V0 != 0) and validate it if it drained;
    /// V0 = 1 while an Old mark is still active (`alloc::emit_idle_assist`).
    /// Preserves every other register.
    pub idle_assist: T,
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
    /// Delayed uncommit (`uncommit.rs`); the backend sets it when the
    /// geometry has an uncommit policy.
    pub uncommit: Option<UncommitLabels<T>>,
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
    /// Strong handles (`handles.rs`). `handle_new`: V0 = payload address
    /// -> V0 = handle (all ones: the table is full). `handle_get`: V0 =
    /// handle -> V0 = payload address or null. `handle_free`: V0 = handle.
    /// Each preserves every other register.
    pub handle_new: T,
    pub handle_get: T,
    pub handle_free: T,
    /// Scoped pins (`pins.rs`). `pin_begin`: V0 = RootCell, V1 = bytes the
    /// caller reads from the payload -> V0 = the payload address, pinned,
    /// or null (not pinnable: the caller copies instead). `pin_end`: V0 =
    /// an address `pin_begin` returned. Each preserves every other register.
    pub pin_begin: T,
    pub pin_end: T,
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
    /// A remembered set is full (`remset::remember`).
    remset_full: T,
    /// Recursive body of `deep_equal`.
    deep_equal_body: T,
    /// One bounded step of the open reclamation job: V0 = 1 when none is
    /// left. The caller holds the collector lock.
    reclaim_step: T,
    /// Run the reclamation job to completion (same contract).
    reclaim_all: T,
    /// Zero the payload a reclamation left behind in a Young page that is
    /// about to be bound (`reclaim::emit_clean_young_page`).
    clean_young_page: T,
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
    pub(crate) stall_sample: T,
    pub(crate) summarize_old_mark: T,
    pub(crate) verify_heap: bool,
    /// `--gc-epoch-stress`: start the epochs near their wrap points
    /// (`epoch_wrap.rs`).
    pub(crate) epoch_stress: bool,
    pub(crate) pause_samples: bool,
    pub(crate) mutators: Option<MutatorHooks<T>>,
    /// The heap geometry (`--gc-hard-max`), fixed at build time.
    pub(crate) geo: HeapGeometry,
}

/// Delayed uncommit labels (`uncommit.rs`).
#[derive(Clone, Copy)]
pub(crate) struct UncommitLabels<T> {
    /// Backend leaf: `(V7 = page-aligned address, V1 = bytes) -> V0 = 1`
    /// when the OS took the pages back, else 0. Clobbers the caller-saved
    /// registers.
    pub(crate) leaf: T,
    /// Same contract: make released pages usable (zeroed) again. None
    /// where a released page is usable as it is (Linux).
    pub(crate) recommit: Option<T>,
    step: T,
    /// With `recommit`: the out-of-memory exit when it fails.
    recommit_oom: Option<T>,
}

impl<T: Copy> UncommitLabels<T> {
    pub(crate) fn new(mut create: impl FnMut() -> T, recommit: bool) -> Self {
        Self {
            leaf: create(),
            recommit: recommit.then(&mut create),
            step: create(),
            recommit_oom: recommit.then(&mut create),
        }
    }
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
            idle_assist: create(),
            root_adopt: create(),
            root_pop: create(),
            root_store: create(),
            root_load: create(),
            verify: create(),
            map,
            heap_map: None,
            discard_payload: None,
            uncommit: None,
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
            handle_new: create(),
            handle_get: create(),
            handle_free: create(),
            pin_begin: create(),
            pin_end: create(),
            forward_cell_entry: create(),
            literals: backend.literals,
            zero: create(),
            drain: create(),
            fail: create(),
            oom: create(),
            too_large: create(),
            old_full: create(),
            remset_full: create(),
            deep_equal_body: create(),
            reclaim_step: create(),
            reclaim_all: create(),
            clean_young_page: create(),
            worker: None,
            timing: false,
            timed_stop: create(),
            timed_start: create(),
            verify_masks: create(),
            park_clock: create(),
            park_end: create(),
            stall_sample: create(),
            summarize_old_mark: create(),
            verify_heap: false,
            epoch_stress: false,
            pause_samples: false,
            mutators: None,
            geo: HeapGeometry::default(),
        }
    }

    /// Time every pause for the `--gc-log` report.
    pub(crate) fn with_timing(mut self, timing: bool) -> Self {
        self.timing = timing;
        self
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

    /// Entry of scanner thread `i`, when the backend spawns one.
    pub(crate) fn scanner_entry(&self, i: usize) -> Option<T> {
        self.worker.as_ref().map(|w| w.scanner_entry[i])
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
pub(crate) const REMSET_FULL_TEXT: &[u8] =
    b"klassic gc: out of memory (--gc=generational remembered set is full: too many Old slots refer to Young objects)
";
pub(crate) const RECOMMIT_TEXT: &[u8] =
    b"klassic gc: out of memory (--gc=generational could not recommit idle heap pages)
";
pub(crate) const TOO_LARGE_TEXT: &[u8] =
    b"klassic gc: object too large for --gc=generational (raw bytes, pointer records and pointer lists must fit in one Old half, less its relocation reserve)\n";

/// Data the routines read: the cell holding the runtime pointer and the
/// three diagnostics above.
pub(crate) struct Data<D> {
    pub runtime: D,
    pub fail_text: D,
    pub oom_text: D,
    pub too_large_text: D,
    pub old_full_text: D,
    pub remset_full_text: D,
    /// Present with `UncommitLabels::recommit`.
    pub recommit_text: Option<D>,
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
fn encode<E: PortableAsm>(a: &mut E, g: &HeapGeometry, value: R, scratch: R) {
    let null = a.create_text_label();
    let external = a.create_text_label();
    a.test_reg_reg(value, value);
    a.jcc_label(C::Equal, null);
    a.load_ptr_disp32(scratch, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(value, scratch);
    a.jcc_label(C::Below, external);
    a.mov_imm64(scratch, g.heap_bytes);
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
    alloc::emit_idle_assist(a, l, data.runtime);
    old_reuse::emit_trim_tail(a, l);
    collect::emit_collect(a, l, stress);
    reclaim::emit_reclaim(a, l);
    reclaim::emit_clean_young_page(a, l);
    uncommit::emit_step(a, l);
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
    handles::emit_handles(a, l, data.runtime);
    pins::emit_pins(a, l, data.runtime);
    pause::emit_rendezvous(a, l);
    pause::emit_mutator_park(a, l, data.runtime);
    pause::emit_stall_sample(a, l);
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
        (l.remset_full, data.remset_full_text, REMSET_FULL_TEXT.len()),
    ] {
        a.bind_text_label(label);
        a.plat_write_data(stderr_fd, text, len);
        a.plat_exit(1);
    }
    if let Some(exit) = l.uncommit.and_then(|u| u.recommit_oom) {
        let text = data.recommit_text.expect("a recommit leaf has its message");
        a.bind_text_label(exit);
        a.plat_write_data(stderr_fd, text, RECOMMIT_TEXT.len());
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
