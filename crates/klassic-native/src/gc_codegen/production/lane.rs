//! Mark lanes: the runtime state of one concurrent mark trace.
//!
//! The marking routines address their trace through a `Lane` instead of
//! fixed runtime offsets, so an independent trace can reuse the same
//! emitted code with its own flags, work stacks, cursors and root
//! snapshot. Each lane has two work stacks in one arena: the Young stack
//! grows up from the arena start and the Old stack grows down from its end.
use super::{
    L, MSTACK_ENTRIES, RT_M_COUNT, RT_M_FIELD, RT_M_OBJ, RT_MARK_ACTIVE, RT_MARK_DONE,
    RT_MARK_VALID, RT_MROOT_REC, RT_MROOT_SCAN, RT_MROOTS_PENDING, RT_MSTACK_LEN, Runtime,
};
use std::mem::offset_of;

/// Runtime byte offsets of one mark trace's state. `snap` is a thread
/// record offset; every other field is an offset into the `Runtime` block
/// or, for `stack`, into the runtime mapping.
pub(super) struct Lane {
    /// Nonzero while the trace runs.
    pub(super) active: usize,
    /// Set when a quantum has drained all work; a SATB enqueue clears it.
    pub(super) done: usize,
    /// Set once the drained trace has been validated.
    pub(super) valid: usize,
    /// The standalone snapshot state between validation and relocation.
    pub(super) cut: usize,
    /// The work stack arena and its capacity in entries.
    pub(super) stack: usize,
    pub(super) stack_entries: u64,
    /// Entries on the Young (bottom-up) and Old (top-down) work stacks.
    pub(super) young_stack_len: usize,
    pub(super) old_stack_len: usize,
    /// The primary tracer's partial object cursor.
    pub(super) obj: usize,
    pub(super) field: usize,
    pub(super) count: usize,
    /// The per-thread root snapshot and its scan position.
    pub(super) snap: i32,
    pub(super) root_rec: usize,
    pub(super) root_scan: usize,
    pub(super) roots_pending: usize,
    /// The helper's partial object cursor and its batch lease.
    pub(super) helper_object: usize,
    pub(super) helper_field: usize,
    pub(super) helper_count: usize,
    pub(super) helper_inflight: usize,
}

/// Today's single combined trace over both generations. Step 1.4 of
/// `docs/gc/completion-plan.md` adds an independent `YOUNG` lane.
pub(super) const OLD: Lane = Lane {
    active: RT_MARK_ACTIVE,
    done: RT_MARK_DONE,
    valid: RT_MARK_VALID,
    cut: offset_of!(Runtime, mark_cut),
    stack: L.mstack as usize,
    stack_entries: MSTACK_ENTRIES,
    young_stack_len: RT_MSTACK_LEN,
    old_stack_len: offset_of!(Runtime, old_mark_stack_len),
    obj: RT_M_OBJ,
    field: RT_M_FIELD,
    count: RT_M_COUNT,
    snap: super::threads::TH_MSNAP,
    root_rec: RT_MROOT_REC,
    root_scan: RT_MROOT_SCAN,
    roots_pending: RT_MROOTS_PENDING,
    helper_object: offset_of!(Runtime, mark_helper_obj),
    helper_field: offset_of!(Runtime, mark_helper_field),
    helper_count: offset_of!(Runtime, mark_helper_count),
    helper_inflight: offset_of!(Runtime, mark_helper_inflight),
};
