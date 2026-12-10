//! Old promotion buffers of the GC workers.
//!
//! Every promotion used to reserve its own footprint by a CAS on the
//! shared Old frontier (`old_top`). Copies from the primary worker, the
//! second worker and the mutators then lay interleaved in Old, so their
//! object-start bits, mark bits and payload lines were written by several
//! threads at once. In a full collection, which copies every live Old
//! object, each GC worker now reserves `CHUNK` bytes at a time and fills
//! the chunk from the bottom (`alloc`); a mutator's copy still reserves
//! its own footprint, and so does every copy of a Young flip, whose
//! placement the sparse page moves of the next Old mark depend on.
//!
//! The chunk lies above the Old scan frontier, so the Cheney pass visits
//! it like any promoted object. Its unfilled tail is zero: the scan sees
//! a reservation without a descriptor there, as for a copy in progress.
//! Any thread may close a buffer (`close`): it claims the free tail with
//! a CAS of `top` to `end` and turns the tail into one RawBytes filler
//! the scan steps over; the filler has an object start, as a dead
//! RawBytes object does. The owner bumps `top` by the same CAS, so an
//! object and a filler never overlap; an owner whose bump lost finds the
//! buffer closed and takes a new chunk. A scan that waits at a buffer's
//! tail closes it (`waiting_at`) instead of waiting for the owner, which
//! may itself wait for the lock the scanning thread holds. A finish
//! closes open buffers and keeps the phase open one more pass
//! (`if_open`), and a collection closes both before it sets the Old scan
//! frontier, so no chunk lies below it: a worker copy below the frontier
//! would take an entry of the bounded holes list (`old_holes.rs`). Only the owner writes `end`; a refill writes `top` before
//! `end` (release) and `close` reads `end` (acquire) before `top`, so a
//! closer never pairs the old chunk's end with the new chunk's top.
use super::{HeapGeometry, Labels, RT_HEAP_BASE, RT_OLD_BASE, RT_OLD_TOP, Runtime, d};
use crate::gc_abi::{OBJECT_PUBLISHED, ObjectHeader};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use std::mem::offset_of;

/// Bytes a worker reserves on the shared Old frontier at once.
const CHUNK: i32 = 8 * 1024;
const HEADER: i32 = super::copy::HEADER;
const PAGE: i32 = crate::gc_abi::HEAP_PAGE_BYTES as i32;
/// Smallest object footprint (`copy::footprint`, `scan::advance`): a
/// header and 16 payload bytes. A filler needs this much.
const MIN_FOOTPRINT: i32 = HEADER + 16;

/// One worker's buffer: `[top, end)` is free; closed when `top >= end`.
#[derive(Clone, Copy)]
pub(super) struct Lab {
    top: usize,
    end: usize,
}

macro_rules! lab {
    ($field:ident) => {
        Lab {
            top: offset_of!(Runtime, $field.top),
            end: offset_of!(Runtime, $field.end),
        }
    };
}

pub(super) const RETRACTED: usize = offset_of!(Runtime, old_lab_retracted);
pub(super) const FILLER_BYTES: usize = offset_of!(Runtime, old_lab_filler_bytes);

/// The primary worker's buffer.
pub(super) const WORKER: Lab = lab!(old_lab_worker);
/// The second worker's buffer (its Young and Old helper copiers).
pub(super) const AUX: Lab = lab!(old_lab_aux);
/// Scanner `i`'s buffer (`scanner.rs`).
pub(super) const fn scanner(i: usize) -> Lab {
    use super::runtime::ScannerState;
    Lab {
        top: super::scanner::at(i, offset_of!(ScannerState, lab.top)),
        end: super::scanner::at(i, offset_of!(ScannerState, lab.end)),
    }
}
pub(super) const LABS: [Lab; 2 + super::scanner::MAX] = [WORKER, AUX, scanner(0), scanner(1)];

/// In `copy::promote_copy`, owner only: V2 = footprint (preserved), V1 =
/// payload bytes (preserved). On success V6 = the header offset and
/// control goes to `reserved`; otherwise falls through to the shared
/// frontier. Clobbers V0, V6..V9.
pub(super) fn alloc<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    lab: Lab,
    discard: bool,
    reserved: E::TextLabel,
) {
    let shared = a.create_text_label();
    let refill = a.create_text_label();
    let close_refill = a.create_text_label();
    let take = a.create_text_label();
    let retry = a.create_text_label();
    // Only a full collection copies into buffers: a Young flip places
    // each promotion at the frontier, the layout the sparse page moves
    // and reused runs of the next Old mark are chosen from.
    a.load_ptr_disp32(R::V0, R::V3, d(super::RT_FULL));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, shared);
    // An object of more than half a chunk takes the shared frontier.
    a.cmp_reg_imm32(R::V2, CHUNK / 2);
    a.jcc_label(C::Above, shared);
    a.load_ptr_disp32(R::V7, R::V3, d(lab.end));
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, refill);
    a.load_ptr_disp32(R::V6, R::V3, d(lab.top));
    a.mov_reg_reg(R::V9, R::V6);
    a.add_reg_reg(R::V9, R::V2);
    a.cmp_reg_reg(R::V9, R::V7);
    a.jcc_label(C::Above, close_refill);
    // What remains must be empty or hold a filler.
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V9);
    a.jcc_label(C::Equal, take);
    a.cmp_reg_imm32(R::V0, MIN_FOOTPRINT);
    a.jcc_label(C::Below, close_refill);
    a.bind_text_label(take);
    // Another thread may have closed the buffer meanwhile.
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(lab.top));
    a.mov_reg_reg(R::V0, R::V6);
    a.atomic_compare_exchange(R::V8, R::V9);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, refill);
    a.jmp_label(reserved);

    a.bind_text_label(close_refill);
    close(a, g, lab, discard);
    a.bind_text_label(refill);
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.bind_text_label(retry);
    a.load_ptr_disp32(R::V6, R::V3, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V7, R::V6);
    a.add_reg_imm32(R::V7, CHUNK);
    // A chunk ends at the next heap page boundary when the copy fits
    // before it, so the boundary is an object start: a page cut that
    // meets one can be retired by a sparse move (`sparse_old::recyclable`).
    let whole = a.create_text_label();
    let cut = a.create_text_label();
    a.mov_reg_reg(R::V9, R::V6);
    a.add_reg_imm32(R::V9, PAGE);
    a.and_reg_imm32(R::V9, -PAGE);
    a.cmp_reg_reg(R::V9, R::V7);
    a.jcc_label(C::AboveOrEqual, whole);
    a.mov_reg_reg(R::V0, R::V9);
    a.sub_reg_reg(R::V0, R::V6);
    a.sub_reg_reg(R::V0, R::V2);
    a.jcc_label(C::Equal, cut);
    a.cmp_reg_imm32(R::V0, MIN_FOOTPRINT);
    a.jcc_label(C::Less, whole);
    a.bind_text_label(cut);
    a.mov_reg_reg(R::V7, R::V9);
    a.bind_text_label(whole);
    a.load_ptr_disp32(R::V9, R::V3, d(RT_OLD_BASE));
    a.add_reg_imm32(R::V9, g.old_half as i32);
    a.cmp_reg_reg(R::V7, R::V9);
    a.jcc_label(C::Above, shared);
    a.mov_reg_reg(R::V0, R::V6);
    a.atomic_compare_exchange(R::V8, R::V7);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, retry);
    // The rest is empty or holds a filler. `top` first, so a
    // closer that reads the new `end` also reads the new `top`.
    a.mov_reg_reg(R::V9, R::V6);
    a.add_reg_reg(R::V9, R::V2);
    a.store_ptr_disp32(R::V3, d(lab.top), R::V9);
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(lab.end));
    a.atomic_store_release(R::V8, R::V7);
    a.jmp_label(reserved);
    a.bind_text_label(shared);
}

/// Any thread: close the buffer if it is open, turning its free tail into
/// one RawBytes filler the scan can step over. Preserves V1 and V2;
/// clobbers V0 and V6..V9.
pub(super) fn close<E: PortableAsm>(a: &mut E, g: &HeapGeometry, lab: Lab, discard: bool) {
    let done = a.create_text_label();
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(lab.end));
    a.atomic_load_acquire(R::V7, R::V8);
    a.test_reg_reg(R::V7, R::V7);
    a.jcc_label(C::Equal, done);
    a.load_ptr_disp32(R::V6, R::V3, d(lab.top));
    a.cmp_reg_reg(R::V6, R::V7);
    a.jcc_label(C::AboveOrEqual, done);
    // Claim the tail: a bump by the owner or another close wins instead.
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(lab.top));
    a.mov_reg_reg(R::V0, R::V6);
    a.atomic_compare_exchange(R::V8, R::V7);
    a.cmp_reg_reg(R::V0, R::V6);
    a.jcc_label(C::NotEqual, done);
    // A tail that ends at the shared frontier goes back to it: it was
    // never written, so it is still zero for the next reservation. Scans
    // read `old_top` again before each object, and a scan waiting at the
    // tail now sees the frontier there. Otherwise the tail is a filler.
    let filler = a.create_text_label();
    a.mov_reg_reg(R::V8, R::V3);
    a.add_reg_imm32(R::V8, d(RT_OLD_TOP));
    a.mov_reg_reg(R::V0, R::V7);
    a.atomic_compare_exchange(R::V8, R::V6);
    a.cmp_reg_reg(R::V0, R::V7);
    a.jcc_label(C::NotEqual, filler);
    a.increment_shared_word(R::V3, d(RETRACTED), R::V9);
    a.jmp_label(done);
    a.bind_text_label(filler);
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V6);
    a.add_shared_word(R::V3, d(FILLER_BYTES), R::V0, R::V9);
    a.mov_reg_reg(R::V0, R::V7);
    a.sub_reg_reg(R::V0, R::V6);
    a.sub_reg_imm32(R::V0, HEADER);
    a.load_ptr_disp32(R::V8, R::V3, d(RT_HEAP_BASE));
    a.add_reg_reg(R::V8, R::V6);
    a.store_ptr_disp32(R::V8, d(offset_of!(ObjectHeader, payload_bytes)), R::V0);
    a.mov_imm64(R::V0, OBJECT_PUBLISHED);
    a.mov_reg_reg(R::V9, R::V8);
    a.add_reg_imm32(R::V9, super::identity::STATE);
    a.atomic_store_release(R::V9, R::V0);
    if discard {
        // The filler's header stays readable, as a losing copy's does.
        a.push_reg(R::V1);
        a.push_reg(R::V2);
        a.push_reg(R::V8);
        a.mov_reg_reg(R::V0, R::V6);
        a.add_reg_imm32(R::V0, HEADER);
        a.shl_reg_imm8(R::V0, 16);
        super::starts::protect_old_header(a, g);
        a.pop_reg(R::V8);
        a.pop_reg(R::V2);
        a.pop_reg(R::V1);
    }
    // The descriptor before the start bit: a scan that sees it finds a
    // complete filler.
    a.mov_imm64(R::V0, super::old_reuse::RAW_BYTES as u64);
    a.add_reg_imm32(R::V8, d(offset_of!(ObjectHeader, descriptor_id)));
    a.atomic_store_release(R::V8, R::V0);
    // A dead RawBytes object like any other: the cuts of a sparse page
    // (`sparse_old::recyclable`) and the reuse of dead extents need its
    // start.
    a.push_reg(R::V1);
    a.push_reg(R::V2);
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, HEADER);
    a.shl_reg_imm8(R::V0, 16);
    super::starts::publish(a, g, true);
    a.pop_reg(R::V2);
    a.pop_reg(R::V1);
    a.bind_text_label(done);
}

/// A scan waits at the reservation whose header offset is in `[cursor]`:
/// if it is a buffer's free tail, close the buffer and go to `again`.
/// Clobbers V0, V1 and V6..V9.
pub(super) fn waiting_at<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    cursor: usize,
    again: E::TextLabel,
) {
    for lab in LABS {
        let other = a.create_text_label();
        a.mov_reg_reg(R::V8, R::V3);
        a.add_reg_imm32(R::V8, d(lab.end));
        a.atomic_load_acquire(R::V0, R::V8);
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, other);
        a.load_ptr_disp32(R::V0, R::V3, d(lab.top));
        a.load_ptr_disp32(R::V1, R::V3, d(cursor));
        a.cmp_reg_reg(R::V0, R::V1);
        a.jcc_label(C::NotEqual, other);
        close(a, &l.geo, lab, l.discard_payload.is_some());
        a.jmp_label(again);
        a.bind_text_label(other);
    }
}

/// In the finish, holding the lock: close any open buffer and keep the
/// phase open one more pass, so the scan steps over its filler. Clobbers
/// V0 and V6..V9.
pub(super) fn if_open<E: PortableAsm>(
    a: &mut E,
    g: &HeapGeometry,
    discard: bool,
    target: E::TextLabel,
) {
    let open = a.create_text_label();
    let closed = a.create_text_label();
    for lab in LABS {
        a.load_ptr_disp32(R::V7, R::V3, d(lab.end));
        a.load_ptr_disp32(R::V6, R::V3, d(lab.top));
        a.cmp_reg_reg(R::V6, R::V7);
        a.jcc_label(C::Below, open);
    }
    a.jmp_label(closed);
    a.bind_text_label(open);
    for lab in LABS {
        close(a, g, lab, discard);
    }
    a.jmp_label(target);
    a.bind_text_label(closed);
}
