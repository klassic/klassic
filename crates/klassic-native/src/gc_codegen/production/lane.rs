//! Mark lanes: the runtime state of one concurrent mark trace.
//!
//! The marking routines address their trace through a `Lane` instead of
//! fixed runtime offsets, so an independent trace can reuse the same
//! emitted code with its own flags, work stacks, cursors and root
//! snapshot. Each lane has two work stacks in one arena: the Young stack
//! grows up from the arena start and the Old stack grows down from its end.
//! Each lane marks one generation only, so one of its stacks stays empty:
//! the Old lane ignores Young targets and the Young lane ignores Old ones.
//! The two generations have separate bitmap epochs (`mark_bits.rs`), so the
//! lanes start, validate and retire their marks independently.
use super::{
    HeapGeometry, MSTACK_ENTRIES, RT_M_COUNT, RT_M_FIELD, RT_M_OBJ, RT_MARK_ACTIVE, RT_MARK_DONE,
    RT_MARK_VALID, RT_MROOT_REC, RT_MROOT_SCAN, RT_MROOTS_PENDING, RT_MSTACK_LEN, Runtime, d,
    worker::WorkerLabels,
};
use crate::gc_abi::{OLD_MARK_MASK, YOUNG_MARK_MASK};
use crate::portable_asm::{PortableAsm, Reg as R};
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
    /// The lane marks only Old objects: `mark_ref` ignores Young targets.
    pub(super) ignores_young: bool,
    /// The lane marks only Young objects: `mark_ref` ignores Old targets.
    pub(super) ignores_old: bool,
    /// Nonzero while the lane's Young boundary walk is pending.
    pub(super) boundary_pending: Option<usize>,
    /// The cursor and end of the lane's remembered-set roots.
    pub(super) remset_roots: Option<(usize, usize)>,
    /// The counter of objects the lane marked.
    pub(super) marked: usize,
    /// The lane's one-hot mark parity field in a heap field word. Its
    /// published value flips at each start of the lane (`fields.rs`).
    pub(super) mark_color: u16,
}

/// The entry points of one lane's emitted trace.
#[derive(Clone, Copy)]
pub(super) struct LaneLabels<T> {
    pub(super) mark_ref: T,
    pub(super) mark_loop: T,
    pub(super) mark_assist_loop: T,
}

impl Lane {
    /// The work stack arena (an offset into the runtime mapping) and its
    /// capacity in entries, both sized by the heap geometry.
    pub(super) fn stack(&self, g: &HeapGeometry) -> usize {
        if self.ignores_old {
            g.layout.ystack as usize
        } else {
            g.layout.mstack as usize
        }
    }

    pub(super) fn stack_entries(&self, g: &HeapGeometry) -> u64 {
        if self.ignores_old {
            g.ystack_entries
        } else {
            MSTACK_ENTRIES
        }
    }

    pub(super) fn labels<T: Copy>(&self, w: &WorkerLabels<T>) -> LaneLabels<T> {
        if self.ignores_old {
            LaneLabels {
                mark_ref: w.young_mark_ref,
                mark_loop: w.young_mark_loop,
                mark_assist_loop: w.young_mark_assist_loop,
            }
        } else {
            LaneLabels {
                mark_ref: w.mark_ref,
                mark_loop: w.mark_loop,
                mark_assist_loop: w.mark_assist_loop,
            }
        }
    }
}

/// The Old trace. It does not trace into Young: its Young boundary roots
/// are the Old referents of the Young objects present at its start
/// (`old_boundary.rs`).
pub(super) const OLD: Lane = Lane {
    active: RT_MARK_ACTIVE,
    done: RT_MARK_DONE,
    valid: RT_MARK_VALID,
    cut: offset_of!(Runtime, mark_cut),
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
    ignores_young: true,
    ignores_old: false,
    boundary_pending: Some(offset_of!(Runtime, old_boundary_pending)),
    remset_roots: None,
    marked: super::RT_MARKED,
    mark_color: OLD_MARK_MASK,
};

/// The Young trace (`young_lane.rs`). Its roots are the thread snapshot,
/// the literal cells and the current remembered set; it lives between two
/// Young flips and its cut is consumed by the relocation that follows.
pub(super) const YOUNG: Lane = Lane {
    active: offset_of!(Runtime, young_mark_active),
    done: offset_of!(Runtime, young_mark_done),
    valid: offset_of!(Runtime, young_mark_valid),
    cut: offset_of!(Runtime, young_mark_cut),
    young_stack_len: offset_of!(Runtime, young_mstack_len),
    old_stack_len: offset_of!(Runtime, young_old_stack_len),
    obj: offset_of!(Runtime, young_m_obj),
    field: offset_of!(Runtime, young_m_field),
    count: offset_of!(Runtime, young_m_count),
    snap: super::threads::TH_YSNAP,
    root_rec: offset_of!(Runtime, young_mroot_rec),
    root_scan: offset_of!(Runtime, young_mroot_scan),
    roots_pending: offset_of!(Runtime, young_mroots_pending),
    helper_object: offset_of!(Runtime, young_helper_obj),
    helper_field: offset_of!(Runtime, young_helper_field),
    helper_count: offset_of!(Runtime, young_helper_count),
    helper_inflight: offset_of!(Runtime, young_helper_inflight),
    ignores_young: false,
    ignores_old: true,
    boundary_pending: None,
    remset_roots: Some((
        offset_of!(Runtime, young_remset_cursor),
        offset_of!(Runtime, young_remset_end),
    )),
    marked: offset_of!(Runtime, young_marked),
    mark_color: YOUNG_MARK_MASK,
};

/// The inline root-store barrier's flag: nonzero while either lane still
/// scans its root snapshot.
pub(super) const ROOTS_ANY_PENDING: usize = offset_of!(Runtime, mroots_any_pending);

/// Store `value` into `lane.roots_pending` and republish the combined flag.
/// The caller holds the collector lock. Clobbers V0 and V1.
pub(super) fn set_roots_pending<E: PortableAsm>(a: &mut E, lane: &Lane, value: u64) {
    super::store_rt_imm(a, lane.roots_pending, value);
    publish_roots_pending(a);
}

/// Recompute the combined root flag. Clobbers V0 and V1.
pub(super) fn publish_roots_pending<E: PortableAsm>(a: &mut E) {
    a.load_ptr_disp32(R::V0, R::V3, d(OLD.roots_pending));
    a.load_ptr_disp32(R::V1, R::V3, d(YOUNG.roots_pending));
    a.or_reg_reg(R::V0, R::V1);
    a.store_ptr_disp32(R::V3, d(ROOTS_ANY_PENDING), R::V0);
}
