//! Dead Old page runs that may become a second promotion window
//! (`docs/gc/old-window-plan.md`). This stage only selects them: the
//! stage-5 page walk (`reclaim_old::walk_old_page`) keeps the longest run
//! of pages with no marked byte and no live span reaching into them whose
//! two ends are published object starts, so no dead object crosses either
//! edge. The result is reported; nothing is reused yet.
use super::HeapGeometry;
use super::{Runtime, d, starts};
use crate::gc_abi::HEAP_PAGE_BYTES;
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Runs shorter than this are not worth the metadata work of reuse.
pub(super) const MIN_RUN_PAGES: i32 = 8;

const RUN_START: usize = offset_of!(Runtime, old_window_run_start);
const BEST_LO: usize = offset_of!(Runtime, old_window_candidate_lo);
const BEST_HI: usize = offset_of!(Runtime, old_window_candidate_hi);
pub(super) const CANDIDATES: usize = offset_of!(Runtime, old_window_candidates);
pub(super) const CANDIDATE_BYTES: usize = offset_of!(Runtime, old_window_candidate_bytes);
pub(super) const CANDIDATE_BYTES_MAX: usize = offset_of!(Runtime, old_window_candidate_bytes_max);

/// A walk begins with no run and no candidate. Clobbers V0.
pub(super) fn open<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RUN_START), R::V0);
    a.store_ptr_disp32(R::V3, d(BEST_LO), R::V0);
    a.store_ptr_disp32(R::V3, d(BEST_HI), R::V0);
}

/// Jump to `no` unless an object header begins at the page whose heap
/// offset is in V8. Clobbers V0, V1, V6 and V7.
fn header_at_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry, no: E::TextLabel) {
    a.mov_reg_reg(R::V0, R::V8);
    a.add_reg_imm32(R::V0, super::copy::HEADER);
    starts::require(a, g, R::V0, R::V6, R::V7, no);
}

/// At the page boundary in V8, before the page is classified: if a run is
/// open and an object begins here, the run up to here has clean edges.
/// Keep it if it is the longest. Preserves V3, V8 and V9; clobbers V0, V1,
/// V6 and V7.
pub(super) fn boundary<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_START));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, done);
    header_at_page(a, g, done);
    a.mov_reg_reg(R::V6, R::V8);
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_START));
    a.sub_reg_reg(R::V6, R::V0);
    a.load_ptr_disp32(R::V7, R::V3, d(BEST_HI));
    a.load_ptr_disp32(R::V1, R::V3, d(BEST_LO));
    a.sub_reg_reg(R::V7, R::V1);
    a.cmp_reg_reg(R::V7, R::V6);
    a.jcc_label(C::AboveOrEqual, done);
    a.store_ptr_disp32(R::V3, d(BEST_LO), R::V0);
    a.store_ptr_disp32(R::V3, d(BEST_HI), R::V8);
    a.bind_text_label(done);
}

/// The page at V8 is dead: open a run here if none is open and an object
/// begins at its first byte. Same registers as `boundary`.
pub(super) fn dead_page<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    a.load_ptr_disp32(R::V0, R::V3, d(RUN_START));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, done);
    header_at_page(a, g, done);
    a.store_ptr_disp32(R::V3, d(RUN_START), R::V8);
    a.bind_text_label(done);
}

/// The page at V8 holds live data: close any open run. Clobbers V0.
pub(super) fn live_page<E: PortableAsm>(a: &mut E) {
    a.mov_imm64(R::V0, 0);
    a.store_ptr_disp32(R::V3, d(RUN_START), R::V0);
}

/// At the end of a complete walk (V8 = the walk's end), count a candidate
/// of at least MIN_RUN_PAGES. Clobbers V0, V1, V6 and V7.
pub(super) fn close<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    let done = a.create_text_label();
    let kept = a.create_text_label();
    boundary(a, g);
    a.load_ptr_disp32(R::V6, R::V3, d(BEST_HI));
    a.load_ptr_disp32(R::V1, R::V3, d(BEST_LO));
    a.sub_reg_reg(R::V6, R::V1);
    a.cmp_reg_imm32(R::V6, MIN_RUN_PAGES * HEAP_PAGE_BYTES as i32);
    a.jcc_label(C::Below, done);
    a.mov_imm64(R::V0, 1);
    a.add_shared_word(R::V3, d(CANDIDATES), R::V0, R::V1);
    a.add_shared_word(R::V3, d(CANDIDATE_BYTES), R::V6, R::V1);
    a.load_ptr_disp32(R::V0, R::V3, d(CANDIDATE_BYTES_MAX));
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::AboveOrEqual, kept);
    a.store_ptr_disp32(R::V3, d(CANDIDATE_BYTES_MAX), R::V6);
    a.bind_text_label(kept);
    a.bind_text_label(done);
    live_page(a);
}
