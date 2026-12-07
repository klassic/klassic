//! Field order and meanings for the direct generational GC report.
use super::*;

/// Each item has its output label, runtime offset and whether to decode
/// the complemented minimum pause value.
pub(crate) fn log_fields() -> impl Iterator<Item = (&'static [u8], i32, bool)> {
    [
        (&b" collections="[..], RT_COLLECTIONS),
        (&b" full_collections="[..], RT_FULL_COLLECTIONS),
        (&b" healed="[..], RT_HEALED),
        (&b" promoted_bytes="[..], RT_PROMOTED),
        (
            &b" allocated_bytes="[..],
            RT_CTX + offset_of!(MutatorContext, allocated_bytes),
        ),
        (&b" pages_used="[..], RT_PAGES_USED),
        (&b" pretouched_bytes="[..], RT_PRETOUCHED_BYTES),
        (&b" objects="[..], RT_OBJECTS),
        (&b" published="[..], RT_VERIFIED),
        (&b" worker_scanned="[..], RT_WORKER_SCANNED),
        (&b" worker_copies="[..], RT_WORKER_COPIES),
        (&b" worker_lost="[..], RT_WORKER_LOST),
        (&b" mutator_copies="[..], RT_MUTATOR_COPIES),
        (&b" mutator_lost="[..], RT_MUTATOR_LOST),
        (&b" mark_cycles="[..], RT_MARK_CYCLES),
        (&b" mark_young_overlaps="[..], RT_MARK_YOUNG_OVERLAPS),
        (&b" mark_trigger_pages="[..], RT_MARK_TRIGGER_PAGES),
        (&b" marked="[..], RT_MARKED),
        (&b" mark_drains="[..], RT_MARK_DRAINS),
        (&b" unmarked_copied="[..], RT_UNMARKED),
        (&b" remset_dropped="[..], RT_REMSET_DROPPED),
        (&b" remset_len="[..], RT_REMSET_LEN),
        (&b" remset_flips="[..], RT_REMSET_FLIPS),
        (&b" remset_flipped="[..], RT_REMSET_FLIPPED),
        (&b" remset_kept="[..], RT_REMSET_KEPT),
        (&b" weak_handles="[..], RT_WEAK_LEN),
        (&b" weak_cleared="[..], RT_WEAK_CLEARED),
        (&b" pauses="[..], RT_PAUSE_COUNT),
        (&b" max_pause_ns="[..], RT_PAUSE_MAX),
        (&b" min_pause_ns="[..], RT_PAUSE_MIN_INVERSE),
        (&b" total_pause_ns="[..], RT_PAUSE_TOTAL),
        (&b" pause_le_1us="[..], RT_PAUSE_LE_1US),
        (&b" pause_le_10us="[..], RT_PAUSE_LE_10US),
        (&b" pause_le_100us="[..], RT_PAUSE_LE_100US),
        (&b" pause_le_1ms="[..], RT_PAUSE_LE_1MS),
        (&b" pause_over_1ms="[..], RT_PAUSE_OVER_1MS),
        (&b" max_mark_start_ns="[..], RT_PAUSE_MAX_MARK_START),
        (&b" max_relocate_ns="[..], RT_PAUSE_MAX_RELOCATE),
        (&b" max_finish_ns="[..], RT_PAUSE_MAX_FINISH),
        (&b" max_quantum_ns="[..], RT_PAUSE_MAX_QUANTUM),
        (&b" stalls="[..], RT_STALL_COUNT),
        (&b" total_stall_ns="[..], RT_STALL_TOTAL),
        (&b" max_stall_ns="[..], RT_STALL_MAX),
    ]
    .into_iter()
    .map(|(name, offset)| (name, d(offset), offset == RT_PAUSE_MIN_INVERSE))
}
