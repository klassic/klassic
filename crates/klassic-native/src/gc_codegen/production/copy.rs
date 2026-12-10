//! M-G6 step 5: copying one from-space object, claimed by a CAS.
//!
//! The mutators and GC workers copy first and then claim the
//! object by a compare-and-swap of the source header's descriptor word
//! from its original id to a forwarding word (the copy's reference bits
//! with `FWD16` in the color bits). The winner's copy is the object; a loser
//! turns its tentative copy into a raw-bytes filler (never traced again) and
//! answers the winner's reference. Mutator Young copies use the TLAB.
//! Each worker has private Young pages taken from the top of the semispace
//! by a CAS on `bounds`. A copy becomes scannable only when it wins the
//! race or becomes a filler. Young publication advances the page top.
//! Old promotions reserve from a common frontier and publish their state
//! after the forwarding claim resolves.
use super::HeapGeometry;
use super::identity;
use super::runtime::ScannerState;
use super::threads::{self, Word};
use super::{
    Labels, RT_BOUNDS, RT_FULL, RT_HEAP_BASE, RT_MUTATOR_COPIES, RT_MUTATOR_LOST, RT_OLD_BASE,
    RT_OLD_TOP, RT_PROMOTED, RT_RO_HI, RT_RO_LO, RT_RY_HI, RT_RY_LO, RT_SURVIVOR, RT_UNMARKED,
    RT_W_DESC, RT_W_LIMIT, RT_W_NEW, RT_W_PAGE, RT_W_PROMOTED, RT_W_SRC, RT_W_TOP, RT_W_UNMARKED,
    RT_WORKER_COPIES, RT_WORKER_LOST, d, ref_tag,
};
use crate::gc_abi::{
    AllocationPage, MarkRecord, OBJECT_INITIALIZING, OBJECT_PUBLISHED, ObjectHeader,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::{offset_of, size_of};

/// Color bits of a forwarding descriptor word; never a descriptor id.
pub(super) const FWD16: i32 = 0xf0f0;
pub(super) const HEADER: i32 = size_of::<ObjectHeader>() as i32;
pub(super) const DESCRIPTOR: i32 = offset_of!(ObjectHeader, descriptor_id) as i32 - HEADER;
pub(super) const PAYLOAD: i32 = offset_of!(ObjectHeader, payload_bytes) as i32 - HEADER;
pub(super) const MARK_RECORD: i32 = offset_of!(ObjectHeader, mark_record) as i32 - HEADER;
const AGE: i32 = offset_of!(MarkRecord, age) as i32;
const HEAP_PAGE: u64 = crate::gc_abi::HEAP_PAGE_BYTES;

/// Jump to `not` unless the descriptor word in `reg` is a forwarding word.
pub(super) fn unless_forwarded<E: PortableAsm>(a: &mut E, reg: R, scratch: R, not: E::TextLabel) {
    a.mov_reg_reg(scratch, reg);
    a.and_reg_imm32(scratch, 0xffff);
    a.cmp_reg_imm32(scratch, FWD16);
    a.jcc_label(C::NotEqual, not);
}

/// Forwarding word in `reg` -> the copy's reference bits.
pub(super) fn forward_target<E: PortableAsm>(a: &mut E, reg: R, scratch: R) {
    a.and_reg_imm32(reg, -0x10000);
    a.mov_imm64(scratch, ref_tag());
    a.or_reg_reg(reg, scratch);
}

/// `[V3 + offset] += 1`.
pub(super) fn bump<E: PortableAsm>(a: &mut E, offset: usize, scratch: R) {
    a.increment_shared_word(R::V3, d(offset), scratch);
}

/// The lower limit of the worker pages is published by the reservation
/// CAS. A second, independently stored frontier could move backward.
pub(super) fn load_copy_low<E: PortableAsm>(a: &mut E, dst: R) {
    super::lea_rt(a, dst, RT_BOUNDS);
    a.atomic_load_acquire(dst, dst);
    a.shr_reg_imm8(dst, 32);
}

/// `dst = max(16, round_up(payload, 16)) + header` for `payload` bytes.
pub(super) fn footprint<E: PortableAsm>(a: &mut E, dst: R, payload: R) {
    let sized = a.create_text_label();
    a.mov_reg_reg(dst, payload);
    a.add_reg_imm32(dst, 15);
    a.and_reg_imm32(dst, -16);
    a.test_reg_reg(dst, dst);
    a.jcc_label(C::NotEqual, sized);
    a.mov_imm64(dst, 16);
    a.bind_text_label(sized);
    a.add_reg_imm32(dst, HEADER);
}

/// One copier's entry and private scratch/counter slots.
struct Copier<T> {
    entry: T,
    kind: CopierKind,
    src: Word,
    new: Word,
    desc: Word,
    promoted: usize,
    unmarked: usize,
    copies: usize,
    lost: usize,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum CopierKind {
    Mutator,
    Worker,
    OldHelper,
    YoungHelper,
    /// Scanner thread `i`'s page claims (`scanner.rs`).
    Scanner(usize),
}

struct CopyPage {
    page: usize,
    top: usize,
    limit: usize,
    closed_bytes: usize,
}

const WORKER_YOUNG: CopyPage = CopyPage {
    page: RT_W_PAGE,
    top: RT_W_TOP,
    limit: RT_W_LIMIT,
    closed_bytes: super::RT_YOUNG_WORKER_CLOSED_BYTES,
};
/// Scanner `i`'s fields (`scanner.rs`).
pub(super) const fn scanner_field(i: usize, field: usize) -> usize {
    super::scanner::at(i, field)
}
const fn scanner_young(i: usize) -> CopyPage {
    CopyPage {
        page: scanner_page(i),
        top: scanner_field(i, offset_of!(ScannerState, top)),
        limit: scanner_field(i, offset_of!(ScannerState, limit)),
        closed_bytes: scanner_closed_bytes(i),
    }
}
pub(super) const fn scanner_page(i: usize) -> usize {
    scanner_field(i, offset_of!(ScannerState, page))
}
pub(super) const fn scanner_closed_bytes(i: usize) -> usize {
    scanner_field(i, offset_of!(ScannerState, closed_bytes))
}
pub(super) const fn scanner_copies(i: usize) -> usize {
    scanner_field(i, offset_of!(ScannerState, copies))
}
pub(super) const fn scanner_survivors(i: usize) -> usize {
    scanner_field(i, offset_of!(ScannerState, survivors))
}
const HELPER_YOUNG: CopyPage = CopyPage {
    page: HELPER_PAGE,
    top: offset_of!(super::Runtime, young_helper_top),
    limit: offset_of!(super::Runtime, young_helper_limit),
    closed_bytes: HELPER_CLOSED_BYTES,
};

pub(super) const HELPER_PAGE: usize = offset_of!(super::Runtime, young_helper_page);
pub(super) const HELPER_CLOSED_BYTES: usize = offset_of!(super::Runtime, young_helper_closed_bytes);
pub(super) const HELPER_PROMOTED: usize = offset_of!(super::Runtime, copy_helper_promoted);
pub(super) const HELPER_UNMARKED: usize = offset_of!(super::Runtime, copy_helper_unmarked);
pub(super) const HELPER_LOST: usize = offset_of!(super::Runtime, copy_helper_lost);
pub(super) const OLD_HELPER_COPIES: usize = offset_of!(super::Runtime, old_helper_copies);
pub(super) const YOUNG_HELPER_COPIES: usize = offset_of!(super::Runtime, young_helper_copies);
pub(super) const YOUNG_HELPER_SURVIVORS: usize = offset_of!(super::Runtime, young_helper_survivors);

pub(super) fn emit_forwards<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    emit_forward(
        a,
        l,
        &Copier {
            entry: l.forward,
            kind: CopierKind::Mutator,
            src: threads::COPY_SOURCE,
            new: threads::COPY_TARGET,
            // alloc_raw reads the shape tag here; descriptor ids equal tags.
            desc: threads::ALLOC_TAG,
            promoted: RT_PROMOTED,
            unmarked: RT_UNMARKED,
            copies: RT_MUTATOR_COPIES,
            lost: RT_MUTATOR_LOST,
        },
    );
    if let Some(w) = &l.worker {
        emit_forward(
            a,
            l,
            &Copier {
                entry: w.wforward,
                kind: CopierKind::Worker,
                src: Word::shared(RT_W_SRC),
                new: Word::shared(RT_W_NEW),
                desc: Word::shared(RT_W_DESC),
                promoted: RT_W_PROMOTED,
                unmarked: RT_W_UNMARKED,
                copies: RT_WORKER_COPIES,
                lost: RT_WORKER_LOST,
            },
        );
        for (entry, kind, copies) in [
            (w.old_help_forward, CopierKind::OldHelper, OLD_HELPER_COPIES),
            (
                w.young_help_forward,
                CopierKind::YoungHelper,
                YOUNG_HELPER_COPIES,
            ),
        ] {
            // Both entry points run on the same auxiliary worker.
            emit_forward(
                a,
                l,
                &Copier {
                    entry,
                    kind,
                    src: Word::shared(offset_of!(super::Runtime, copy_helper_source)),
                    new: Word::shared(offset_of!(super::Runtime, copy_helper_target)),
                    desc: Word::shared(offset_of!(super::Runtime, copy_helper_descriptor)),
                    promoted: HELPER_PROMOTED,
                    unmarked: HELPER_UNMARKED,
                    copies,
                    lost: HELPER_LOST,
                },
            );
        }
        for (i, &entry) in w.scanner_forward.iter().enumerate() {
            let field = |offset| scanner_field(i, offset);
            emit_forward(
                a,
                l,
                &Copier {
                    entry,
                    kind: CopierKind::Scanner(i),
                    src: Word::shared(field(offset_of!(ScannerState, source))),
                    new: Word::shared(field(offset_of!(ScannerState, target))),
                    desc: Word::shared(field(offset_of!(ScannerState, descriptor))),
                    promoted: field(offset_of!(ScannerState, promoted)),
                    unmarked: field(offset_of!(ScannerState, unmarked)),
                    copies: scanner_copies(i),
                    lost: field(offset_of!(ScannerState, lost)),
                },
            );
        }
    }
}

/// Return an unmoved reference, or fall through with its offset in V1.
fn require_moving<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>) {
    // Only words that are references move: the internal reference tag in
    // the low 16 bits (callers re-tag field words, whatever their color)
    // and an offset inside the heap. External tagged pointers and scalars
    // stored in reference slots stay as they are.
    let not_ref = a.create_text_label();
    let heap = a.create_text_label();
    let moving = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V0);
    a.and_reg_imm32(R::V1, 0xffff);
    a.cmp_reg_imm32(R::V1, ref_tag() as i32);
    a.jcc_label(C::NotEqual, not_ref);
    a.mov_reg_reg(R::V1, R::V0);
    a.shr_reg_imm8(R::V1, 16);
    a.cmp_reg_imm32(R::V1, HEAP_PAGE as i32);
    a.jcc_label(C::Below, not_ref);
    a.mov_imm64(R::V2, l.geo.heap_bytes);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::Below, heap);
    a.bind_text_label(not_ref);
    a.ret();
    a.bind_text_label(heap);
    // Only objects in this collection's from-space ranges move: Young
    // from-space and, in a full collection, the Old from-half.
    for (lo, hi) in [(RT_RY_LO, RT_RY_HI), (RT_RO_LO, RT_RO_HI)] {
        a.mov_reg_reg(R::V2, R::V1);
        a.push_reg(R::V1);
        a.load_ptr_disp32(R::V1, R::V3, d(lo));
        a.sub_reg_reg(R::V2, R::V1);
        a.load_ptr_disp32(R::V1, R::V3, d(hi));
        a.push_reg(R::V0);
        a.load_ptr_disp32(R::V0, R::V3, d(lo));
        a.sub_reg_reg(R::V1, R::V0);
        a.pop_reg(R::V0);
        a.cmp_reg_reg(R::V2, R::V1);
        a.pop_reg(R::V1);
        a.jcc_label(C::Below, moving);
    }
    // A sparse move: only the pages of the relocation set move, and only
    // the objects the selecting mark saved as sources.
    a.load_ptr_disp32(R::V2, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, not_ref);
    super::sparse_old::source_offset(a, &l.geo, not_ref);
    super::sparse_old::require_source(a, l.fail);
    a.bind_text_label(moving);
}

/// forward: V3 = runtime, V0 = non-null bits -> V0 = to-space bits.
/// Clobbers every other caller-saved register.
fn emit_forward<E: PortableAsm>(a: &mut E, l: &Labels<E::TextLabel>, c: &Copier<E::TextLabel>) {
    let g = &l.geo;
    let concurrent = l.worker.is_some();
    a.bind_text_label(c.entry);
    if c.kind == CopierKind::OldHelper {
        // The lease holder already checked the selected page and its
        // saved live starts. It never uses a Young or TLS allocator.
        a.mov_reg_reg(R::V1, R::V0);
        a.shr_reg_imm8(R::V1, 16);
    } else {
        require_moving(a, l);
    }
    super::starts::require(a, g, R::V1, R::V2, R::V7, l.fail);
    let copy = a.create_text_label();
    a.shr_reg_imm8(R::V0, 16);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V0, R::V1);
    a.load_ptr_disp32(R::V1, R::V0, DESCRIPTOR);
    unless_forwarded(a, R::V1, R::V2, copy);
    a.mov_reg_reg(R::V0, R::V1);
    forward_target(a, R::V0, R::V1);
    a.ret();
    a.bind_text_label(copy);
    c.src.store(a, R::V0);
    c.desc.store(a, R::V1);
    if concurrent {
        unmarked_check(a, g, c.unmarked);
    }
    if c.kind == CopierKind::OldHelper {
        emit_promotion(a, l, c, concurrent);
        return;
    }
    let promote = a.create_text_label();
    let claim = a.create_text_label();
    let young_only = a.create_text_label();
    let copy_young = a.create_text_label();
    // A full flip needs Old to-space for Old survivors. Keep Young
    // survivors in Young while its destination has room beyond the next
    // allocation page.
    a.load_ptr_disp32(R::V2, R::V3, d(RT_FULL));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, young_only);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, promote);
    a.jmp_label(copy_young);
    a.bind_text_label(young_only);
    let age = a.create_text_label();
    a.load_ptr_disp32(R::V2, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V2, R::V2);
    a.jcc_label(C::Equal, age);
    a.mov_reg_reg(R::V1, R::V0);
    a.load_ptr_disp32(R::V2, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V1, R::V2);
    a.cmp_reg_imm32(R::V1, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, promote);
    a.bind_text_label(age);
    a.load_ptr_disp32(R::V2, R::V0, MARK_RECORD);
    a.load_ptr_disp32(R::V2, R::V2, AGE);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_PROMOTION_AGE));
    a.cmp_reg_reg(R::V2, R::V1);
    a.jcc_label(C::AboveOrEqual, promote);
    // A Young copy that finds the semispace full is promoted instead: at
    // most one semispace of survivors exists and Old always has that much
    // room when a Young collection starts, so relocation cannot run out of
    // space because the mutator allocated faster than the copier copied.
    let overflow = a.create_text_label();
    // So is one that finds half of the semispace in use, by copies or by
    // new objects: the rest is kept for the mutator to allocate in while
    // the phase runs. Its assists (`worker::quantum_handoff`) end the phase
    // long before it has used that much, so a collection never has to
    // complete the previous phase inside its pause because survivors
    // filled to-space.
    load_copy_low(a, R::V2);
    a.load_ptr_disp32(R::V1, R::V3, d(super::RT_NEXT_PAGE));
    a.sub_reg_reg(R::V2, R::V1);
    a.cmp_reg_imm32(R::V2, (g.half / 2) as i32);
    a.jcc_label(C::Less, overflow);
    a.bind_text_label(copy_young);
    match c.kind {
        CopierKind::Worker => worker_young_copy(a, l, c, &WORKER_YOUNG, overflow),
        CopierKind::YoungHelper => worker_young_copy(a, l, c, &HELPER_YOUNG, overflow),
        CopierKind::Scanner(i) => worker_young_copy(a, l, c, &scanner_young(i), overflow),
        CopierKind::Mutator => mutator_young_copy(a, l, c, overflow),
        CopierKind::OldHelper => unreachable!("Old helper has no Young destination"),
    }
    a.jmp_label(claim);
    a.bind_text_label(overflow);
    a.jmp_label(promote);
    a.bind_text_label(claim);
    emit_claim(a, g, c, concurrent, false);

    a.bind_text_label(promote);
    emit_promotion(a, l, c, concurrent);
}

fn emit_promotion<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    c: &Copier<E::TextLabel>,
    concurrent: bool,
) {
    let g = &l.geo;
    if let Some(w) = &l.worker {
        let retry = a.create_text_label();
        let held = a.create_text_label();
        let needs_copy = a.create_text_label();
        promotion_lock_address(a, c);
        a.mov_imm64(R::V6, 1);
        a.bind_text_label(retry);
        a.mov_imm64(R::V0, 0);
        a.atomic_compare_exchange(R::V7, R::V6);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, held);
        a.call_label(w.hooks.relax);
        a.jmp_label(retry);
        a.bind_text_label(held);
        // A competing promotion may already have filled the destination
        // space with this object. Reuse that copy before reserving bytes.
        c.src.load(a, R::V0);
        a.load_ptr_disp32(R::V1, R::V0, DESCRIPTOR);
        unless_forwarded(a, R::V1, R::V2, needs_copy);
        a.mov_reg_reg(R::V0, R::V1);
        copy_done(a, c, true);
        promotion_unlock(a, c);
        forward_target(a, R::V0, R::V1);
        a.ret();
        a.bind_text_label(needs_copy);
    }
    c.src.load(a, R::V0);
    promote_copy(a, l, c, concurrent);
    emit_claim(a, g, c, concurrent, concurrent);
}

/// A stripe shares Old reservation ownership between concurrent promoters
/// of the same source without serializing the Young copy paths.
fn promotion_lock_address<E: PortableAsm>(a: &mut E, c: &Copier<E::TextLabel>) {
    c.src.load(a, R::V7);
    a.mov_reg_reg(R::V8, R::V7);
    a.shr_reg_imm8(R::V7, 4);
    a.shr_reg_imm8(R::V8, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.xor_reg_reg(R::V7, R::V8);
    a.and_reg_imm32(R::V7, (super::runtime::PROMOTE_LOCKS - 1) as i32);
    a.shl_reg_imm8(R::V7, 3);
    a.add_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, d(super::RT_PROMOTE_LOCKS));
}

/// For a thread that holds the collector lock, before it forwards the
/// field word in V0: jump to `busy` when that referent can be copied and
/// its promotion stripe is held, so the caller ends its quantum instead of
/// waiting under the collector lock for a promoter another thread runs,
/// which the scheduler may have preempted. Old referents are checked only
/// while Old objects move (a full collection or a sparse Old move), and
/// the finish's closing pass waits as before (`scan_waits_for_stripes`).
/// A stripe taken after the check is waited for. Preserves V0 and V1;
/// clobbers V8 and V9.
pub(super) fn if_promotion_busy<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    busy: E::TextLabel,
) {
    if l.worker.is_none() {
        return;
    }
    let g = &l.geo;
    let free = a.create_text_label();
    let check = a.create_text_label();
    a.load_ptr_disp32(
        R::V8,
        R::V3,
        d(offset_of!(super::Runtime, scan_waits_for_stripes)),
    );
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::NotEqual, free);
    a.mov_reg_reg(R::V8, R::V0);
    a.shr_reg_imm8(R::V8, 16);
    a.cmp_reg_imm32(R::V8, g.young_end as i32);
    a.jcc_label(C::Below, check);
    a.load_ptr_disp32(R::V9, R::V3, d(super::RT_RO_HI));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::NotEqual, check);
    a.load_ptr_disp32(R::V9, R::V3, d(super::sparse_old::LIMIT));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, free);
    a.bind_text_label(check);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V9);
    a.mov_reg_reg(R::V9, R::V8);
    a.shr_reg_imm8(R::V8, 4);
    a.shr_reg_imm8(R::V9, crate::gc_abi::HEAP_PAGE_SHIFT);
    a.xor_reg_reg(R::V8, R::V9);
    a.and_reg_imm32(R::V8, (super::runtime::PROMOTE_LOCKS - 1) as i32);
    a.shl_reg_imm8(R::V8, 3);
    a.add_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(super::RT_PROMOTE_LOCKS));
    a.atomic_load_acquire(R::V8, R::V8);
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::NotEqual, busy);
    a.bind_text_label(free);
}

fn promotion_unlock<E: PortableAsm>(a: &mut E, c: &Copier<E::TextLabel>) {
    promotion_lock_address(a, c);
    a.mov_imm64(R::V8, 0);
    a.atomic_store_release(R::V7, R::V8);
}

/// With a valid cut of the source's generation: count a copied object the
/// lane did not reach (an invariant violation; it is still copied). A
/// Young source is checked against the Young lane's cut, an Old one
/// against the Old lane's. V0 = source payload address (preserved).
fn unmarked_check<E: PortableAsm>(a: &mut E, g: &HeapGeometry, counter: usize) {
    let checked = a.create_text_label();
    let young = a.create_text_label();
    let gated = a.create_text_label();
    a.mov_reg_reg(R::V2, R::V0);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    a.cmp_reg_imm32(R::V2, d(g.young_end as usize));
    a.jcc_label(C::Below, young);
    a.load_ptr_disp32(R::V1, R::V3, d(super::lane::OLD.valid));
    a.jmp_label(gated);
    a.bind_text_label(young);
    a.load_ptr_disp32(R::V1, R::V3, d(super::lane::YOUNG.valid));
    a.bind_text_label(gated);
    a.test_reg_reg(R::V1, R::V1);
    a.jcc_label(C::Equal, checked);
    super::mark_bits::test(a, g, R::V2, R::V6, R::V7);
    a.jcc_label(C::NotEqual, checked);
    bump(a, counter, R::V2);
    a.bind_text_label(checked);
}

/// Mutator Young copy through its TLAB; leaves the copy's bits in `new`.
fn mutator_young_copy<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    c: &Copier<E::TextLabel>,
    overflow: E::TextLabel,
) {
    a.load_ptr_disp32(R::V1, R::V0, PAYLOAD);
    super::threads::ALLOC_SIZE.store(a, R::V1);
    a.call_label(l.alloc_copy);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, overflow);
    a.mov_reg_reg(R::V7, R::V0);
    a.push_reg(R::V0);
    a.push_reg(R::V0);
    c.src.load(a, R::V6);
    super::threads::ALLOC_SIZE.load(a, R::V1);
    a.rep_movsb();
    a.pop_reg(R::V1);
    a.pop_reg(R::V1);
    young_copy_age(a, c);
    a.store_ptr_disp32(R::V1, MARK_RECORD, R::V2);
    c.src.load(a, R::V2);
    a.load_ptr_disp32(R::V2, R::V2, identity::PAYLOAD_STATE);
    a.store_ptr_disp32(R::V1, identity::PAYLOAD_STATE, R::V2);
    super::threads::LAST_REF.load(a, R::V0);
    c.new.store(a, R::V0);
}

/// Worker Young copy: bump-allocate in the worker's private to-space page
/// (taking a new page from the top of the semispace when it is full, and
/// zeroing its deferred payload), write the header and payload. The page's published top advances only
/// after the forwarding race is resolved. Leaves the copy's bits in `new`.
fn worker_young_copy<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    c: &Copier<E::TextLabel>,
    pages: &CopyPage,
    overflow: E::TextLabel,
) {
    let fit = a.create_text_label();
    let reserve = a.create_text_label();
    let retry = a.create_text_label();
    let have = a.create_text_label();
    a.bind_text_label(fit);
    c.src.load(a, R::V0);
    a.load_ptr_disp32(R::V1, R::V0, PAYLOAD);
    footprint(a, R::V2, R::V1);
    a.load_ptr_disp32(R::V6, R::V3, d(pages.top));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    a.load_ptr_disp32(R::V9, R::V3, d(pages.page));
    a.test_reg_reg(R::V9, R::V9);
    a.jcc_label(C::Equal, reserve);
    a.load_ptr_disp32(R::V8, R::V3, d(pages.limit));
    a.cmp_reg_reg(R::V8, R::V7);
    a.jcc_label(C::AboveOrEqual, have);
    // Take the highest free page, leaving the last one to allocations.
    a.bind_text_label(reserve);
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_BOUNDS));
    a.mov_reg_reg(R::V1, R::V0);
    a.shl_reg_imm8(R::V1, 32);
    a.shr_reg_imm8(R::V1, 32);
    a.mov_reg_reg(R::V2, R::V0);
    a.shr_reg_imm8(R::V2, 32);
    a.cmp_reg_reg(R::V1, R::V2);
    a.jcc_label(C::AboveOrEqual, overflow);
    a.mov_reg_reg(R::V9, R::V2);
    a.sub_reg_reg(R::V9, R::V1);
    a.cmp_reg_imm32(R::V9, 2);
    a.jcc_label(C::Below, overflow);
    a.mov_reg_reg(R::V8, R::V0);
    a.mov_reg_reg(R::V6, R::V0);
    a.mov_imm64(R::V9, 1 << 32);
    a.sub_reg_reg(R::V6, R::V9);
    a.mov_reg_reg(R::V7, R::V3);
    a.add_reg_imm32(R::V7, d(RT_BOUNDS));
    a.atomic_compare_exchange(R::V7, R::V6);
    a.cmp_reg_reg(R::V0, R::V8);
    a.jcc_label(C::NotEqual, retry);
    let first_page = a.create_text_label();
    a.load_ptr_disp32(R::V8, R::V3, d(pages.page));
    a.test_reg_reg(R::V8, R::V8);
    a.jcc_label(C::Equal, first_page);
    super::alloc::account_closed_young_page(a, R::V8, pages.closed_bytes);
    a.bind_text_label(first_page);
    a.sub_reg_imm8(R::V2, 1);
    super::scan::page_ptr(a, R::V8, R::V2, R::V1);
    // The page is this copier's alone from the CAS on: zero what the last
    // reclamation of its space left in it.
    a.mov_reg_reg(R::V0, R::V2);
    a.mov_reg_reg(R::V6, R::V8);
    a.call_label(l.clean_young_page);
    a.store_ptr_disp32(R::V3, d(pages.page), R::V8);
    a.load_ptr_disp32(R::V0, R::V8, d(offset_of!(AllocationPage, start)));
    a.store_ptr_disp32(R::V3, d(pages.top), R::V0);
    a.load_ptr_disp32(R::V0, R::V8, d(offset_of!(AllocationPage, limit)));
    a.store_ptr_disp32(R::V3, d(pages.limit), R::V0);
    a.jmp_label(fit);
    // V6 = header offset, V7 = end offset, V1 = payload bytes.
    a.bind_text_label(have);
    a.store_ptr_disp32(R::V3, d(pages.top), R::V7);
    c.new.store(a, R::V6);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, payload_bytes)), R::V1);
    young_copy_age(a, c);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, mark_record)), R::V2);
    c.src.load(a, R::V2);
    a.load_ptr_disp32(R::V2, R::V2, identity::PAYLOAD_STATE);
    a.store_ptr_disp32(R::V8, identity::STATE, R::V2);
    a.mov_reg_reg(R::V7, R::V8);
    a.add_reg_imm32(R::V7, HEADER);
    c.src.load(a, R::V6);
    a.rep_movsb();
    c.new.load(a, R::V6);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    c.desc.load(a, R::V2);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, descriptor_id)), R::V2);
    a.add_reg_imm32(R::V6, HEADER);
    a.shl_reg_imm8(R::V6, 16);
    a.mov_imm64(R::V2, ref_tag());
    a.or_reg_reg(R::V6, R::V2);
    c.new.store(a, R::V6);
}

/// Promotion: reserve Old space up to the half's end, relocation reserve
/// included (CAS with a worker), and initialize the header and payload. The winner or filler becomes scannable after
/// the claim. V0 = source payload address.
fn promote_copy<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    c: &Copier<E::TextLabel>,
    concurrent: bool,
) {
    let g = &l.geo;
    a.load_ptr_disp32(R::V1, R::V0, PAYLOAD);
    footprint(a, R::V2, R::V1);
    let reserved = a.create_text_label();
    if c.kind == CopierKind::Worker {
        let bump_allocate = a.create_text_label();
        let reused = a.create_text_label();
        let listed = a.create_text_label();
        c.desc.load(a, R::V0);
        a.cmp_reg_imm8(R::V0, super::old_reuse::RAW_BYTES);
        a.jcc_label(C::Equal, listed);
        // A pointer object below the Cheney cursor needs a scan entry.
        super::old_holes::unless_room(a, bump_allocate);
        a.bind_text_label(listed);
        a.load_ptr_disp32(R::V0, R::V3, d(RT_FULL));
        a.test_reg_reg(R::V0, R::V0);
        // A Full flip changes the Old half. Its old pool still names the
        // source half until the phase closes.
        a.jcc_label(C::NotEqual, bump_allocate);
        a.push_reg(R::V1);
        super::old_reuse::take_extent(a, l, reused);
        a.pop_reg(R::V1);
        a.jmp_label(bump_allocate);
        a.bind_text_label(reused);
        a.pop_reg(R::V1);
        bump(a, offset_of!(super::Runtime, old_hole_promotions), R::V0);
        c.desc.load(a, R::V7);
        super::old_holes::count_pointer(a, R::V7, R::V0);
        a.jmp_label(reserved);
        a.bind_text_label(bump_allocate);
    }
    // Every copier fills the phase's window next (`old_window.rs`), so a
    // Young flip decided on the window's room keeps its promotions in it.
    if concurrent {
        super::old_window::alloc(a, reserved);
    }
    // A GC worker fills its own Old buffer; a mutator reserves each copy.
    let lab = match c.kind {
        CopierKind::Worker => Some(super::old_lab::WORKER),
        CopierKind::YoungHelper | CopierKind::OldHelper => Some(super::old_lab::AUX),
        CopierKind::Scanner(i) => Some(super::old_lab::scanner(i)),
        CopierKind::Mutator => None,
    };
    if let (Some(lab), true) = (lab, concurrent) {
        super::old_lab::alloc(a, g, lab, l.discard_payload.is_some(), reserved);
    }
    let retry = a.create_text_label();
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_reg(R::V7, R::V2);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_OLD_BASE));
    a.add_reg_imm32(R::V9, g.old_half as i32);
    a.cmp_reg_reg(R::V7, R::V9);
    a.jcc_label(C::Above, l.old_full);
    if concurrent {
        a.mov_reg_reg(R::V0, R::V6);
        a.atomic_compare_exchange(R::V8, R::V7);
        a.cmp_reg_reg(R::V0, R::V6);
        a.jcc_label(C::NotEqual, retry);
    } else {
        a.store_ptr_disp32(R::V3, d(RT_OLD_TOP), R::V7);
    }
    a.bind_text_label(reserved);
    a.add_shared_word(R::V3, d(c.promoted), R::V2, R::V8);
    // V8 = header address, V6 = header offset.
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, payload_bytes)), R::V1);
    c.src.load(a, R::V2);
    a.load_ptr_disp32(R::V2, R::V2, identity::PAYLOAD_STATE);
    if concurrent {
        a.and_reg_imm32(R::V2, !identity::STATE_MASK);
        a.mov_imm64(R::V7, OBJECT_INITIALIZING);
        a.or_reg_reg(R::V2, R::V7);
    }
    a.store_ptr_disp32(R::V8, identity::STATE, R::V2);
    a.add_reg_imm32(R::V6, HEADER);
    a.shl_reg_imm8(R::V6, 16);
    a.mov_imm64(R::V2, ref_tag());
    a.or_reg_reg(R::V6, R::V2);
    c.new.store(a, R::V6);
    a.mov_reg_reg(R::V7, R::V8);
    a.add_reg_imm32(R::V7, HEADER);
    c.src.load(a, R::V6);
    a.rep_movsb();
    c.new.load(a, R::V7);
    a.shr_reg_imm8(R::V7, 16);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V7, R::V1);
    c.desc.load(a, R::V2);
    a.add_reg_imm32(R::V7, DESCRIPTOR);
    a.atomic_store_release(R::V7, R::V2);
    c.new.load(a, R::V0);
    super::old_reuse::record(a, g);
    if l.discard_payload.is_some() {
        super::starts::protect_old_header(a, g);
    }
    if c.kind == CopierKind::Worker {
        c.desc.load(a, R::V2);
        c.new.load(a, R::V0);
        super::old_holes::enqueue(a, R::V2);
    }
}

/// Return the source's next shared age record in V2: one age more, at
/// most 4.
fn young_copy_age<E: PortableAsm>(a: &mut E, c: &Copier<E::TextLabel>) {
    let done = a.create_text_label();
    c.src.load(a, R::V2);
    a.load_ptr_disp32(R::V2, R::V2, MARK_RECORD);
    a.load_ptr_disp32(R::V2, R::V2, AGE);
    let records = [
        RT_SURVIVOR,
        super::RT_SURVIVOR_TWICE,
        super::RT_SURVIVOR_THREE,
    ];
    for (age, record) in records.into_iter().enumerate() {
        let older = a.create_text_label();
        a.cmp_reg_imm8(R::V2, age as i8);
        a.jcc_label(C::NotEqual, older);
        super::lea_rt(a, R::V2, record);
        a.jmp_label(done);
        a.bind_text_label(older);
    }
    super::lea_rt(a, R::V2, super::RT_SURVIVOR_FOUR);
    a.bind_text_label(done);
}

/// After a won claim: add a Young source's footprint to the survivors of
/// the age its copy reaches (`collect::choose_promotion_age`). Preserves
/// every register.
fn record_survivor<E: PortableAsm>(a: &mut E, g: &HeapGeometry, c: &Copier<E::TextLabel>) {
    let done = a.create_text_label();
    let capped = a.create_text_label();
    for reg in [R::V0, R::V1, R::V2, R::V7] {
        a.push_reg(reg);
    }
    c.src.load(a, R::V7);
    a.mov_reg_reg(R::V2, R::V7);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    a.sub_reg_reg(R::V2, R::V1);
    a.cmp_reg_imm32(R::V2, g.young_end as i32);
    a.jcc_label(C::AboveOrEqual, done);
    // The copy's age is the source's plus one, at most 4: index it from 0.
    a.load_ptr_disp32(R::V2, R::V7, MARK_RECORD);
    a.load_ptr_disp32(R::V2, R::V2, AGE);
    a.cmp_reg_imm8(R::V2, 3);
    a.jcc_label(C::Below, capped);
    a.mov_imm64(R::V2, 3);
    a.bind_text_label(capped);
    a.shl_reg_imm8(R::V2, 3);
    a.add_reg_reg(R::V2, R::V3);
    a.load_ptr_disp32(R::V1, R::V7, PAYLOAD);
    footprint(a, R::V0, R::V1);
    a.add_shared_word(R::V2, d(super::RT_YOUNG_SURVIVED), R::V0, R::V1);
    a.bind_text_label(done);
    for reg in [R::V7, R::V2, R::V1, R::V0] {
        a.pop_reg(reg);
    }
}

/// Claim the source for the copy in `new` (CAS with a worker, a plain
/// forwarding store without). A lost race turns the copy into a filler and
/// answers the winner's bits.
fn emit_claim<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    c: &Copier<E::TextLabel>,
    concurrent: bool,
    promoted: bool,
) {
    let lost = concurrent.then(|| a.create_text_label());
    c.new.load(a, R::V0);
    super::starts::publish(a, g, promoted);
    c.new.load(a, R::V6);
    a.and_reg_imm32(R::V6, -0x10000);
    a.mov_imm64(R::V1, FWD16 as u64);
    a.or_reg_reg(R::V6, R::V1);
    c.src.load(a, R::V7);
    a.add_reg_imm32(R::V7, DESCRIPTOR);
    if concurrent {
        c.desc.load(a, R::V0);
        a.atomic_compare_exchange(R::V7, R::V6);
        c.desc.load(a, R::V1);
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, lost.expect("concurrent claim"));
    } else {
        a.store_ptr_disp32(R::V7, 0, R::V6);
    }
    bump(a, c.copies, R::V1);
    record_survivor(a, g, c);
    if c.kind == CopierKind::YoungHelper && !promoted {
        bump(a, YOUNG_HELPER_SURVIVORS, R::V1);
    }
    if let (CopierKind::Scanner(i), false) = (c.kind, promoted) {
        bump(a, scanner_survivors(i), R::V1);
    }
    copy_done(a, c, promoted);
    if promoted {
        c.src.load(a, R::V0);
        super::sparse_old::record_copy(a, g);
        promotion_unlock(a, c);
    }
    c.new.load(a, R::V0);
    if concurrent {
        c.src.load(a, R::V2);
        super::mark::preserve_copy_mark(a, g, &super::lane::OLD);
    }
    if promoted {
        // A load barrier may already use the initialized payload, but
        // the Old frontier must only visit a winner or a finished filler.
        a.mov_reg_reg(R::V7, R::V0);
        a.shr_reg_imm8(R::V7, 16);
        a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V7, R::V1);
        a.add_reg_imm32(R::V7, identity::PAYLOAD_STATE);
        a.load_ptr_disp32(R::V6, R::V7, 0);
        a.and_reg_imm32(R::V6, !identity::STATE_MASK);
        a.mov_imm64(R::V1, OBJECT_PUBLISHED);
        a.or_reg_reg(R::V6, R::V1);
        a.atomic_store_release(R::V7, R::V6);
    }
    a.ret();
    if let Some(lost) = lost {
        // V0 = the winner's forwarding word.
        a.bind_text_label(lost);
        a.push_reg(R::V0);
        c.new.load(a, R::V0);
        super::starts::unpublish(a, g, promoted);
        a.pop_reg(R::V0);
        a.mov_reg_reg(R::V2, R::V0);
        c.new.load(a, R::V1);
        a.shr_reg_imm8(R::V1, 16);
        a.load_ptr_disp32(R::V6, R::V3, d(RT_HEAP_BASE));
        a.add_reg_reg(R::V1, R::V6);
        a.mov_imm64(R::V6, 1);
        a.store_ptr_disp32(R::V1, DESCRIPTOR, R::V6);
        a.add_reg_imm32(R::V1, identity::PAYLOAD_STATE);
        a.mov_imm64(R::V6, OBJECT_PUBLISHED);
        a.atomic_store_release(R::V1, R::V6);
        bump(a, c.lost, R::V1);
        copy_done(a, c, promoted);
        if promoted {
            promotion_unlock(a, c);
        }
        a.mov_reg_reg(R::V0, R::V2);
        forward_target(a, R::V0, R::V1);
        a.ret();
    }
}

/// Publish a completed Young copy or filler to the page scan.
fn copy_done<E: PortableAsm>(a: &mut E, c: &Copier<E::TextLabel>, promoted: bool) {
    if c.kind != CopierKind::Mutator {
        let pages = match c.kind {
            CopierKind::Worker if !promoted => WORKER_YOUNG,
            CopierKind::YoungHelper if !promoted => HELPER_YOUNG,
            CopierKind::Scanner(i) if !promoted => scanner_young(i),
            _ => return,
        };
        a.load_ptr_disp32(R::V7, R::V3, d(pages.page));
        a.load_ptr_disp32(R::V1, R::V3, d(pages.top));
        a.add_reg_imm32(R::V7, d(offset_of!(AllocationPage, allocated_top)));
        a.atomic_store_release(R::V7, R::V1);
        return;
    }
    // A zero or one means the mutator reserved no bytes in the TLAB.
    let done = a.create_text_label();
    threads::COPY_TOP.load(a, R::V1);
    a.cmp_reg_imm8(R::V1, 2);
    a.jcc_label(C::Below, done);
    threads::TLAB_PAGE.load(a, R::V7);
    a.add_reg_imm32(R::V7, d(offset_of!(AllocationPage, allocated_top)));
    a.atomic_store_release(R::V7, R::V1);
    a.bind_text_label(done);
    a.mov_imm64(R::V1, 0);
    threads::COPY_TOP.store(a, R::V1);
}
