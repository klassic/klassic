//! Pthread mutator entry points for the direct generational collector.
use super::super::{DataLabel, gc_macos};
use super::{Assembler, BranchKind, Cond, Label, PortDataAddr, Reg};
use crate::gc_codegen::production::{Labels, MAX_THREADS, MutatorHooks, thread_offsets};
use crate::macho::ImportSymbol;
use crate::portable_asm::{PortableAsm, Reg as P};

#[derive(Clone, Copy)]
pub(super) struct Mutators {
    pub spawn: Label,
    pub join: Label,
    pub block: Label,
    pub unblock: Label,
    pub heap_write: Label,
    /// A pthread the runtime did not start becomes a mutator: x0 = 1, or 0
    /// when no record is free. Its own x28 is kept in the record and x28
    /// then points at the record, until `detach` gives it back.
    pub attach: Label,
    /// An attached pthread stops being a mutator and gets its x28 back.
    pub detach: Label,
    child: Label,
    yield_cpu: Label,
    resume_event: DataLabel,
    init_resume_event: Label,
    wait_for_resume: Label,
    broadcast_resume: Label,
    resume_error: Label,
    pub hooks: MutatorHooks<Label>,
}

impl Mutators {
    pub(super) fn new(a: &mut Assembler) -> Self {
        Self {
            spawn: a.new_label(),
            join: a.new_label(),
            block: a.new_label(),
            unblock: a.new_label(),
            heap_write: a.new_label(),
            attach: a.new_label(),
            detach: a.new_label(),
            child: a.new_label(),
            yield_cpu: a.new_label(),
            resume_event: a.reserve_data_cells(size_of::<gc_macos::ParkEvent>() / 8),
            init_resume_event: a.new_label(),
            wait_for_resume: a.new_label(),
            broadcast_resume: a.new_label(),
            resume_error: a.new_label(),
            hooks: MutatorHooks {
                enter_gate: a.new_label(),
                leave_gate: a.new_label(),
                stop: a.new_label(),
                start: a.new_label(),
                poll: a.new_label(),
            },
        }
    }

    pub(super) fn initialize_resume_event(self, a: &mut Assembler) {
        a.load_data_address(Reg::X0, self.resume_event);
        call(a, self.init_resume_event);
        a.branch(self.resume_error, BranchKind::CompareNonZero(Reg::X0));
    }
}

/// Write a string. An Old string is written in place under a scoped pin
/// (`production/pins.rs`), released on every exit of the write loop; any
/// other string goes through a native stack buffer: a RootCell keeps the
/// owner live while write blocks, the collector heals the cell
/// concurrently and each chunk reads the owner back through the root load
/// barrier. x0 = owner, x1 = fd. Returns x0 = errno with carry set on
/// failure.
pub(super) fn emit_heap_write(a: &mut Assembler, t: Mutators, l: &Labels<Label>) {
    const CHUNK: u32 = 2048;
    let saved = [Reg::X19, Reg::X20, Reg::X21, Reg::X24, Reg::X25];
    let chunk = a.new_label();
    let sized = a.new_label();
    let copy = a.new_label();
    let write = a.new_label();
    let error = a.new_label();
    let written = a.new_label();
    let done = a.new_label();

    a.bind(t.heap_write);
    push(a, &CALLER[1..]);
    for &reg in &saved {
        a.push(reg);
    }
    a.mov_reg(Reg::X24, Reg::X1);
    a.ldr_imm(Reg::X20, Reg::X0, 0);
    a.mov_imm64(Reg::X19, 8);
    a.mov_imm64(Reg::X25, 0);
    a.push(Reg::X0);
    a.add_reg_sp_imm(Reg::X0, 0);
    call(a, l.root_adopt); // [sp] = the owner's cell
    a.sub_sp_imm(CHUNK);
    // x21 = the pinned payload, or the copy-out loop below.
    let pinned = a.new_label();
    let pinned_write = a.new_label();
    let pinned_written = a.new_label();
    let pinned_advanced = a.new_label();
    let unpin = a.new_label();
    a.add_reg_sp_imm(Reg::X0, CHUNK);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.add_reg_imm(Reg::X1, Reg::X20, 8);
    call(a, l.pin_begin);
    a.branch(chunk, BranchKind::CompareZero(Reg::X0));
    a.mov_reg(Reg::X21, Reg::X0);
    a.bind(pinned);
    a.branch(unpin, BranchKind::CompareZero(Reg::X20));
    a.bind(pinned_write);
    call(a, t.block);
    a.mov_reg(Reg::X0, Reg::X24);
    a.add_reg(Reg::X1, Reg::X21, Reg::X19);
    a.mov_reg(Reg::X2, Reg::X20);
    a.mov_imm64(Reg::X16, u64::from(super::super::SYS_WRITE));
    a.svc_0x80();
    a.branch(pinned_written, BranchKind::Conditional(Cond::Cc));
    call(a, t.unblock);
    a.cmp_imm(Reg::X0, 4); // EINTR
    a.branch(pinned_write, BranchKind::Conditional(Cond::Eq));
    a.mov_reg(Reg::X25, Reg::X0);
    a.branch(unpin, BranchKind::Unconditional);
    a.bind(pinned_written);
    call(a, t.unblock);
    a.branch(pinned_advanced, BranchKind::CompareNonZero(Reg::X0));
    a.mov_imm64(Reg::X25, 5); // EIO: a nonempty write made no progress.
    a.branch(unpin, BranchKind::Unconditional);
    a.bind(pinned_advanced);
    a.add_reg(Reg::X19, Reg::X19, Reg::X0);
    a.sub_reg(Reg::X20, Reg::X20, Reg::X0);
    a.branch(pinned, BranchKind::Unconditional);
    // Every exit of the pinned loop (done, error, no progress) ends the pin.
    a.bind(unpin);
    a.mov_reg(Reg::X0, Reg::X21);
    call(a, l.pin_end);
    a.branch(done, BranchKind::Unconditional);
    a.bind(chunk);
    a.branch(done, BranchKind::CompareZero(Reg::X20));
    a.add_reg_sp_imm(Reg::X0, CHUNK);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    call(a, l.root_load);
    a.mov_reg(Reg::X6, Reg::X0);
    a.add_reg(Reg::X6, Reg::X6, Reg::X19);
    a.add_reg_sp_imm(Reg::X5, 0);
    a.mov_imm64(Reg::X4, u64::from(CHUNK));
    a.cmp_reg(Reg::X20, Reg::X4);
    a.branch(sized, BranchKind::Conditional(Cond::Hs));
    a.mov_reg(Reg::X4, Reg::X20);
    a.bind(sized);
    a.mov_reg(Reg::X7, Reg::X4);
    a.bind(copy);
    a.ldrb_post_increment(Reg::X0, Reg::X6);
    a.strb_post_increment(Reg::X0, Reg::X5);
    a.sub_reg_imm(Reg::X7, Reg::X7, 1);
    a.branch(copy, BranchKind::CompareNonZero(Reg::X7));
    a.bind(write);
    call(a, t.block);
    a.mov_reg(Reg::X0, Reg::X24);
    a.add_reg_sp_imm(Reg::X1, 0);
    a.mov_reg(Reg::X2, Reg::X4);
    a.mov_imm64(Reg::X16, u64::from(super::super::SYS_WRITE));
    a.svc_0x80();
    a.branch(written, BranchKind::Conditional(Cond::Cc));
    call(a, t.unblock);
    a.cmp_imm(Reg::X0, 4); // EINTR leaves the native buffer untouched.
    a.branch(write, BranchKind::Conditional(Cond::Eq));
    a.branch(error, BranchKind::Unconditional);
    a.bind(written);
    call(a, t.unblock);
    let advanced = a.new_label();
    a.branch(advanced, BranchKind::CompareNonZero(Reg::X0));
    a.mov_imm64(Reg::X0, 5); // EIO: a nonempty write made no progress.
    a.branch(error, BranchKind::Unconditional);
    a.bind(advanced);
    a.add_reg(Reg::X19, Reg::X19, Reg::X0);
    a.sub_reg(Reg::X20, Reg::X20, Reg::X0);
    a.branch(chunk, BranchKind::Unconditional);
    a.bind(error);
    a.mov_reg(Reg::X25, Reg::X0);
    a.bind(done);
    call(a, l.root_pop);
    a.add_sp_imm(CHUNK + 16);
    a.mov_reg(Reg::X0, Reg::X25);
    for &reg in saved.iter().rev() {
        a.pop(reg);
    }
    a.cmp_imm(Reg::X0, 1);
    ret(a, &CALLER[1..]);
}

const CALLER: [Reg; 14] = [
    Reg::X0,
    Reg::X1,
    Reg::X2,
    Reg::X3,
    Reg::X4,
    Reg::X5,
    Reg::X6,
    Reg::X7,
    Reg::X8,
    Reg::X9,
    Reg::X10,
    Reg::X11,
    Reg::X12,
    Reg::X16,
];
const SAVED: [Reg; 9] = [
    Reg::X19,
    Reg::X20,
    Reg::X21,
    Reg::X22,
    Reg::X23,
    Reg::X24,
    Reg::X25,
    Reg::X26,
    Reg::X28,
];

fn push(a: &mut Assembler, regs: &[Reg]) {
    a.push_frame_record();
    for &reg in regs {
        a.push(reg);
    }
}

fn ret(a: &mut Assembler, regs: &[Reg]) {
    for &reg in regs.iter().rev() {
        a.pop(reg);
    }
    a.pop_frame_record();
    a.ret();
}

fn call(a: &mut Assembler, label: Label) {
    a.branch(label, BranchKind::Link);
}

fn runtime(a: &mut Assembler, dst: Reg, data: PortDataAddr) {
    let PortDataAddr::Bss(cell) = data else {
        unreachable!("runtime pointer lives in __bss");
    };
    a.load_data_address(dst, cell);
    a.ldr_imm(dst, dst, 0);
}

fn address(a: &mut Assembler, dst: Reg, base: Reg, offset: i32) {
    if (0..4096).contains(&offset) {
        a.add_reg_imm(dst, base, offset as u32);
    } else {
        assert_ne!(dst, base);
        a.mov_imm64(dst, offset as u64);
        a.add_reg(dst, base, dst);
    }
}

fn load(a: &mut Assembler, dst: Reg, base: Reg, offset: i32) {
    address(a, dst, base, offset);
    a.ldr_imm(dst, dst, 0);
    a.atomic_fence();
}

fn publish(a: &mut Assembler, base: Reg, offset: i32, value: Reg) {
    a.atomic_fence();
    a.str_imm(value, base, offset as u32);
    a.atomic_fence();
}

fn emit_resume_event(a: &mut Assembler, t: Mutators) {
    a.bind(t.init_resume_event);
    gc_macos::emit_event_init(a);
    a.bind(t.resume_error);
    a.cmp_imm(Reg::X0, 1);
    a.emit_abort_if_syscall_failed(b"klassic gc: pthread rendezvous failed\n");

    let checked_call = |a: &mut Assembler, symbol| {
        gc_macos::call_int(a, symbol);
        a.branch(t.resume_error, BranchKind::CompareNonZero(Reg::X0));
    };
    for (entry, wait) in [(t.wait_for_resume, true), (t.broadcast_resume, false)] {
        a.bind(entry);
        push(a, &CALLER);
        a.push(Reg::X19);
        if wait {
            a.push(Reg::X20);
            a.mov_reg(Reg::X20, Reg::X2); // pause_requested
        }
        a.load_data_address(Reg::X19, t.resume_event);
        a.mov_reg(Reg::X0, Reg::X19);
        checked_call(a, ImportSymbol::PthreadMutexLock);
        if wait {
            // Recheck under the mutex. A resume that happened before
            // this lock needs no wakeup and a spurious wake resumes the
            // wait if there is still a pause.
            let check = a.new_label();
            let ready = a.new_label();
            a.bind(check);
            a.mov_reg(Reg::X2, Reg::X20);
            PortableAsm::atomic_load_acquire(a, P::V0, P::V2);
            a.branch(ready, BranchKind::CompareZero(Reg::X0));
            a.add_reg_imm(Reg::X0, Reg::X19, gc_macos::COND);
            a.mov_reg(Reg::X1, Reg::X19);
            checked_call(a, ImportSymbol::PthreadCondWait);
            a.branch(check, BranchKind::Unconditional);
            a.bind(ready);
        } else {
            a.add_reg_imm(Reg::X0, Reg::X19, gc_macos::COND);
            checked_call(a, ImportSymbol::PthreadCondBroadcast);
        }
        a.mov_reg(Reg::X0, Reg::X19);
        checked_call(a, ImportSymbol::PthreadMutexUnlock);
        if wait {
            a.pop(Reg::X20);
        }
        a.pop(Reg::X19);
        ret(a, &CALLER);
    }
}

pub(super) fn emit_protocol(a: &mut Assembler, t: Mutators, l: &Labels<Label>, data: PortDataAddr) {
    let o = thread_offsets();
    emit_resume_event(a, t);
    a.bind(t.yield_cpu);
    push(a, &CALLER);
    a.call_import(ImportSymbol::SchedYield);
    ret(a, &CALLER);

    a.bind(t.block);
    push(a, &CALLER);
    call(a, l.flush_satb);
    call(a, l.flush_remembered);
    a.mov_imm64(Reg::X0, 0);
    publish(a, Reg::X28, o.running, Reg::X0);
    ret(a, &CALLER);

    a.bind(t.unblock);
    push(a, &CALLER[..3]);
    runtime(a, Reg::X1, data);
    address(a, Reg::X2, Reg::X1, o.pause_requested);
    let arm = a.new_label();
    let running = a.new_label();
    a.bind(arm);
    a.mov_imm64(Reg::X0, 1);
    publish(a, Reg::X28, o.running, Reg::X0);
    PortableAsm::atomic_load_acquire(a, P::V0, P::V2);
    a.branch(running, BranchKind::CompareZero(Reg::X0));
    a.mov_imm64(Reg::X0, 0);
    publish(a, Reg::X28, o.running, Reg::X0);
    call(a, t.wait_for_resume);
    a.branch(arm, BranchKind::Unconditional);
    a.bind(running);
    ret(a, &CALLER[..3]);

    a.bind(t.hooks.poll);
    push(a, &CALLER[..2]);
    runtime(a, Reg::X1, data);
    load(a, Reg::X0, Reg::X1, o.pause_requested);
    let ready = a.new_label();
    a.branch(ready, BranchKind::CompareZero(Reg::X0));
    if l.pause_samples {
        push(a, &CALLER[2..]);
        call(a, l.flush_satb);
        call(a, l.flush_remembered);
        call(a, l.park_clock);
        a.push(Reg::X0);
        a.mov_imm64(Reg::X0, 0);
        publish(a, Reg::X28, o.running, Reg::X0);
    } else {
        call(a, t.block);
    }
    call(a, t.unblock);
    if l.pause_samples {
        a.pop(Reg::X0);
        call(a, l.park_end);
        for reg in CALLER[2..].iter().rev() {
            a.pop(*reg);
        }
        a.pop_frame_record();
    }
    a.bind(ready);
    ret(a, &CALLER[..2]);

    a.bind(t.hooks.enter_gate);
    push(a, &CALLER);
    call(a, t.block);
    runtime(a, Reg::X3, data);
    take_gate(a, t);
    call(a, t.unblock);
    ret(a, &CALLER);

    a.bind(t.hooks.leave_gate);
    push(a, &CALLER[..2]);
    runtime(a, Reg::X0, data);
    address(a, Reg::X1, Reg::X0, o.gate_serving);
    a.ldr_imm(Reg::X0, Reg::X1, 0);
    a.add_reg_imm(Reg::X0, Reg::X0, 1);
    PortableAsm::atomic_store_release(a, P::V1, P::V0);
    ret(a, &CALLER[..2]);

    a.bind(t.hooks.stop);
    push(a, &CALLER[..6]);
    address(a, Reg::X2, Reg::X3, o.pause_requested);
    a.ldr_imm(Reg::X0, Reg::X2, 0);
    a.add_reg_imm(Reg::X0, Reg::X0, 1);
    PortableAsm::atomic_store_release(a, P::V2, P::V0);
    a.atomic_fence();
    let stopped = a.new_label();
    a.cmp_imm(Reg::X0, 1);
    a.branch(stopped, BranchKind::Conditional(Cond::Ne));
    address(a, Reg::X4, Reg::X3, o.threads);
    load(a, Reg::X5, Reg::X3, o.high);
    let record = a.new_label();
    let parked = a.new_label();
    a.bind(record);
    a.cmp_reg(Reg::X4, Reg::X28);
    a.branch(parked, BranchKind::Conditional(Cond::Eq));
    load(a, Reg::X0, Reg::X4, o.running);
    a.branch(parked, BranchKind::CompareZero(Reg::X0));
    call(a, t.yield_cpu);
    a.branch(record, BranchKind::Unconditional);
    a.bind(parked);
    a.add_reg_imm(Reg::X4, Reg::X4, o.record_bytes as u32);
    a.sub_reg_imm(Reg::X5, Reg::X5, 1);
    a.branch(record, BranchKind::CompareNonZero(Reg::X5));
    a.bind(stopped);
    ret(a, &CALLER[..6]);

    a.bind(t.hooks.start);
    push(a, &CALLER[..2]);
    address(a, Reg::X1, Reg::X3, o.pause_requested);
    a.ldr_imm(Reg::X0, Reg::X1, 0);
    a.sub_reg_imm(Reg::X0, Reg::X0, 1);
    PortableAsm::atomic_store_release(a, P::V1, P::V0);
    let nested = a.new_label();
    a.branch(nested, BranchKind::CompareNonZero(Reg::X0));
    // A waiter holds the same mutex while checking the predicate and
    // releases it atomically when it goes to sleep.
    call(a, t.broadcast_resume);
    a.bind(nested);
    ret(a, &CALLER[..2]);

    a.bind(t.join);
    push(a, &CALLER[..2]);
    call(a, t.block);
    runtime(a, Reg::X1, data);
    let wait = a.new_label();
    let joined = a.new_label();
    a.bind(wait);
    load(a, Reg::X0, Reg::X1, o.live);
    a.branch(joined, BranchKind::CompareZero(Reg::X0));
    call(a, t.yield_cpu);
    a.branch(wait, BranchKind::Unconditional);
    a.bind(joined);
    call(a, t.unblock);
    ret(a, &CALLER[..2]);
}

/// Take a ticket of the registry gate and wait for its turn (x3 =
/// runtime). Clobbers x0-x2 and x4; needs no thread record, so a pthread
/// that is not a mutator yet can take it.
fn take_gate(a: &mut Assembler, t: Mutators) {
    let o = thread_offsets();
    address(a, Reg::X1, Reg::X3, o.gate_next);
    let take = a.new_label();
    let wait = a.new_label();
    let taken = a.new_label();
    a.bind(take);
    PortableAsm::atomic_load_acquire(a, P::V0, P::V1);
    a.mov_reg(Reg::X4, Reg::X0);
    a.add_reg_imm(Reg::X2, Reg::X0, 1);
    PortableAsm::atomic_compare_exchange(a, P::V1, P::V2);
    a.cmp_reg(Reg::X0, Reg::X4);
    a.branch(take, BranchKind::Conditional(Cond::Ne));
    address(a, Reg::X1, Reg::X3, o.gate_serving);
    a.bind(wait);
    PortableAsm::atomic_load_acquire(a, P::V0, P::V1);
    a.cmp_reg(Reg::X0, Reg::X4);
    a.branch(taken, BranchKind::Conditional(Cond::Eq));
    call(a, t.yield_cpu);
    a.branch(wait, BranchKind::Unconditional);
    a.bind(taken);
}

/// Attach and detach (completion plan step 4.4): a pthread the runtime
/// did not start borrows a free record, as `spawn` gives one to a child,
/// and x28 points at it until `detach`; the thread's own x28 is kept in
/// the record. The record is published under the registry gate, which
/// excludes a rendezvous, so the thread then enters the heap through
/// `unblock` like a spawned child. Both preserve every register but x0
/// and x28.
pub(super) fn emit_attach(a: &mut Assembler, t: Mutators, l: &Labels<Label>, data: PortDataAddr) {
    let o = thread_offsets();
    let root_bytes = (1u64 << 16) * o.cell_bytes as u64;
    let saved = [
        Reg::X1,
        Reg::X2,
        Reg::X3,
        Reg::X4,
        Reg::X5,
        Reg::X6,
        Reg::X7,
        Reg::X8,
        Reg::X9,
        Reg::X10,
        Reg::X11,
        Reg::X12,
        Reg::X16,
        Reg::X19,
        Reg::X20,
    ];
    let refused = a.new_label();
    let attached = a.new_label();
    a.bind(t.attach);
    push(a, &saved);
    runtime(a, Reg::X3, data);
    take_gate(a, t);
    runtime(a, Reg::X19, data);
    address(a, Reg::X20, Reg::X19, o.threads + o.record_bytes);
    let find = a.new_label();
    let found = a.new_label();
    a.mov_imm64(Reg::X8, 1);
    a.bind(find);
    a.ldr_imm(Reg::X0, Reg::X20, o.state as u32);
    a.branch(found, BranchKind::CompareZero(Reg::X0));
    a.add_reg_imm(Reg::X20, Reg::X20, o.record_bytes as u32);
    a.add_reg_imm(Reg::X8, Reg::X8, 1);
    a.cmp_imm(Reg::X8, MAX_THREADS as u32);
    a.branch(find, BranchKind::Conditional(Cond::Cc));
    a.branch(refused, BranchKind::Unconditional);
    a.bind(found);
    let known = a.new_label();
    a.add_reg_imm(Reg::X8, Reg::X8, 1);
    load(a, Reg::X0, Reg::X19, o.high);
    a.cmp_reg(Reg::X0, Reg::X8);
    a.branch(known, BranchKind::Conditional(Cond::Hs));
    address(a, Reg::X9, Reg::X19, o.high);
    a.str_imm(Reg::X8, Reg::X9, 0);
    a.bind(known);
    // No captured cells: the thread pushes its own roots.
    mapped(a, o.cells, root_bytes, l.map, refused);
    a.ldr_imm(Reg::X0, Reg::X20, o.cells as u32);
    a.str_imm(Reg::X0, Reg::X20, o.top as u32);
    a.mov_imm64(Reg::X1, root_bytes);
    a.add_reg(Reg::X0, Reg::X0, Reg::X1);
    a.str_imm(Reg::X0, Reg::X20, o.limit as u32);
    a.mov_imm64(Reg::X0, 0);
    for field in [o.snap, o.mark_snap, o.young_mark_snap, o.random] {
        a.str_imm(Reg::X0, Reg::X20, field as u32);
    }
    // The registry gate excludes a rendezvous: the runtime's bad masks are
    // current until the record is published.
    for (field, current) in [
        (o.load_bad, o.runtime_load_bad),
        (o.store_bad, o.runtime_store_bad),
        (o.field_color, o.runtime_field_color),
        (o.heap_base, o.runtime_heap_base),
    ] {
        load(a, Reg::X0, Reg::X19, current);
        a.str_imm(Reg::X0, Reg::X20, field as u32);
    }
    for field in [o.self_ptr, o.context_id] {
        a.str_imm(Reg::X20, Reg::X20, field as u32);
    }
    a.mov_imm64(Reg::X0, u64::from(crate::gc_abi::ABI_VERSION));
    a.str_imm(Reg::X0, Reg::X20, o.context_abi as u32);
    a.str_imm(Reg::X28, Reg::X20, o.foreign_fs as u32);
    a.mov_imm64(Reg::X0, 0);
    publish(a, Reg::X20, o.running, Reg::X0);
    a.mov_imm64(Reg::X0, 1);
    publish(a, Reg::X20, o.state, Reg::X0);
    address(a, Reg::X9, Reg::X19, o.live);
    a.ldr_imm(Reg::X0, Reg::X9, 0);
    a.add_reg_imm(Reg::X0, Reg::X0, 1);
    publish(a, Reg::X9, 0, Reg::X0);
    a.mov_reg(Reg::X28, Reg::X20);
    call(a, t.hooks.leave_gate);
    call(a, t.unblock);
    a.mov_imm64(Reg::X0, 1);
    a.branch(attached, BranchKind::Unconditional);
    a.bind(refused);
    call(a, t.hooks.leave_gate);
    a.mov_imm64(Reg::X0, 0);
    a.bind(attached);
    ret(a, &saved);

    // detach: as a spawned child's exit, but the thread lives on with its
    // own x28.
    a.bind(t.detach);
    push(a, &saved);
    call(a, t.hooks.enter_gate);
    runtime(a, Reg::X3, data);
    call(a, l.close_tlab);
    let clear = a.new_label();
    let cleared = a.new_label();
    a.bind(clear);
    a.ldr_imm(Reg::X0, Reg::X28, o.cells as u32);
    a.ldr_imm(Reg::X1, Reg::X28, o.top as u32);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(cleared, BranchKind::Conditional(Cond::Hs));
    call(a, l.root_pop);
    a.branch(clear, BranchKind::Unconditional);
    a.bind(cleared);
    call(a, l.flush_satb);
    call(a, l.flush_remembered);
    runtime(a, Reg::X3, data);
    a.ldr_imm(Reg::X20, Reg::X28, o.foreign_fs as u32);
    a.mov_imm64(Reg::X0, 0);
    publish(a, Reg::X28, o.state, Reg::X0);
    publish(a, Reg::X28, o.running, Reg::X0);
    address(a, Reg::X9, Reg::X3, o.live);
    a.ldr_imm(Reg::X0, Reg::X9, 0);
    a.sub_reg_imm(Reg::X0, Reg::X0, 1);
    publish(a, Reg::X9, 0, Reg::X0);
    call(a, t.hooks.leave_gate);
    // From here on the record may be another thread's.
    a.mov_reg(Reg::X28, Reg::X20);
    a.mov_imm64(Reg::X0, 0);
    ret(a, &saved);
}

fn mapped(a: &mut Assembler, field: i32, bytes: u64, map: Label, failed: Label) {
    let ready = a.new_label();
    a.ldr_imm(Reg::X0, Reg::X20, field as u32);
    a.branch(ready, BranchKind::CompareNonZero(Reg::X0));
    a.mov_imm64(Reg::X5, bytes);
    call(a, map);
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.str_imm(Reg::X0, Reg::X20, field as u32);
    a.bind(ready);
}

/// x0 = parent frame, x1 = used bytes, x2 = child entry, x3 = the frame's
/// RootCell offset table (terminated by all ones, or null for no cells).
pub(super) fn emit_spawn(a: &mut Assembler, t: Mutators, l: &Labels<Label>, data: PortDataAddr) {
    let o = thread_offsets();
    let root_bytes = (1u64 << 16) * o.cell_bytes as u64;
    let failed = a.new_label();
    a.bind(t.spawn);
    push(a, &SAVED);
    a.mov_reg(Reg::X24, Reg::X0);
    a.mov_reg(Reg::X25, Reg::X1);
    a.mov_reg(Reg::X26, Reg::X2);
    a.push(Reg::X3);
    call(a, t.hooks.enter_gate);
    runtime(a, Reg::X19, data);
    address(a, Reg::X20, Reg::X19, o.threads + o.record_bytes);
    let find = a.new_label();
    let found = a.new_label();
    a.mov_imm64(Reg::X8, 1);
    a.bind(find);
    a.ldr_imm(Reg::X0, Reg::X20, o.state as u32);
    a.branch(found, BranchKind::CompareZero(Reg::X0));
    a.add_reg_imm(Reg::X20, Reg::X20, o.record_bytes as u32);
    a.add_reg_imm(Reg::X8, Reg::X8, 1);
    a.cmp_imm(Reg::X8, MAX_THREADS as u32);
    a.branch(find, BranchKind::Conditional(Cond::Cc));
    a.branch(failed, BranchKind::Unconditional);
    a.bind(found);
    let known = a.new_label();
    a.add_reg_imm(Reg::X8, Reg::X8, 1);
    load(a, Reg::X0, Reg::X19, o.high);
    a.cmp_reg(Reg::X0, Reg::X8);
    a.branch(known, BranchKind::Conditional(Cond::Hs));
    address(a, Reg::X9, Reg::X19, o.high);
    a.str_imm(Reg::X8, Reg::X9, 0);
    a.bind(known);
    mapped(a, o.stack, 4096, l.map, failed);
    mapped(a, o.cells, root_bytes, l.map, failed);
    a.ldr_imm(Reg::X0, Reg::X20, o.cells as u32);
    a.str_imm(Reg::X0, Reg::X20, o.top as u32);
    a.mov_imm64(Reg::X1, root_bytes);
    a.add_reg(Reg::X0, Reg::X0, Reg::X1);
    a.str_imm(Reg::X0, Reg::X20, o.limit as u32);
    a.mov_imm64(Reg::X0, 0);
    a.str_imm(Reg::X0, Reg::X20, o.snap as u32);
    a.str_imm(Reg::X0, Reg::X20, o.mark_snap as u32);
    a.str_imm(Reg::X0, Reg::X20, o.young_mark_snap as u32);
    // The registry gate excludes a rendezvous: the runtime's bad masks are
    // current until the child is published. The heap base is constant;
    // the child's load fast path reads its own copy.
    for (field, current) in [
        (o.load_bad, o.runtime_load_bad),
        (o.store_bad, o.runtime_store_bad),
        (o.field_color, o.runtime_field_color),
        (o.heap_base, o.runtime_heap_base),
    ] {
        load(a, Reg::X0, Reg::X19, current);
        a.str_imm(Reg::X0, Reg::X20, field as u32);
    }

    // The child uses this private mapping for its copied frame. Its
    // machine stack is still the one owned by pthreads.
    a.ldr_imm(Reg::X7, Reg::X20, o.stack as u32);
    a.mov_reg(Reg::X4, Reg::X24);
    a.mov_reg(Reg::X5, Reg::X7);
    a.add_reg(Reg::X6, Reg::X24, Reg::X25);
    let copy = a.new_label();
    let frame_ready = a.new_label();
    a.bind(copy);
    a.cmp_reg(Reg::X4, Reg::X6);
    a.branch(frame_ready, BranchKind::Conditional(Cond::Hs));
    a.ldr_imm(Reg::X0, Reg::X4, 0);
    a.str_imm(Reg::X0, Reg::X5, 0);
    a.add_reg_imm(Reg::X4, Reg::X4, 8);
    a.add_reg_imm(Reg::X5, Reg::X5, 8);
    a.branch(copy, BranchKind::Unconditional);
    a.bind(frame_ready);
    // Resolve parent cells under the registry gate and publish fresh child
    // cells before the child is visible. The frame copy keeps its layout,
    // with each parent cell pointer replaced by the corresponding child cell.
    a.pop(Reg::X5);
    let cells_ready = a.new_label();
    let cell = a.new_label();
    a.branch(cells_ready, BranchKind::CompareZero(Reg::X5));
    a.ldr_imm(Reg::X8, Reg::X20, o.top as u32);
    a.mov_imm64(Reg::X1, u64::MAX);
    a.bind(cell);
    a.ldr_imm(Reg::X0, Reg::X5, 0);
    a.cmp_reg(Reg::X0, Reg::X1);
    let publish_top = a.new_label();
    a.branch(publish_top, BranchKind::Conditional(Cond::Eq));
    a.add_reg(Reg::X4, Reg::X7, Reg::X0);
    a.ldr_imm(Reg::X0, Reg::X4, 0);
    call(a, l.root_load);
    a.add_reg_imm(Reg::X8, Reg::X8, o.cell_bytes as u32);
    a.str_imm(Reg::X0, Reg::X8, 0);
    a.str_imm(Reg::X8, Reg::X4, 0);
    a.add_reg_imm(Reg::X5, Reg::X5, 8);
    a.branch(cell, BranchKind::Unconditional);
    a.bind(publish_top);
    a.str_imm(Reg::X8, Reg::X20, o.top as u32);
    a.bind(cells_ready);

    for (field, reg) in [
        (o.arm_entry, Reg::X26),
        (o.arm_argc, Reg::X21),
        (o.arm_argv, Reg::X22),
        (o.arm_envp, Reg::X23),
        (o.self_ptr, Reg::X20),
        (o.context_id, Reg::X20),
    ] {
        a.str_imm(reg, Reg::X20, field as u32);
    }
    a.mov_imm64(Reg::X0, u64::from(crate::gc_abi::ABI_VERSION));
    a.str_imm(Reg::X0, Reg::X20, o.context_abi as u32);
    a.mov_imm64(Reg::X0, 0);
    a.str_imm(Reg::X0, Reg::X20, o.random as u32);
    a.mov_imm64(Reg::X0, 1);
    publish(a, Reg::X20, o.state, Reg::X0);
    address(a, Reg::X9, Reg::X19, o.live);
    a.ldr_imm(Reg::X0, Reg::X9, 0);
    a.add_reg_imm(Reg::X0, Reg::X0, 1);
    publish(a, Reg::X9, 0, Reg::X0);
    a.sub_sp_imm(16);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.mov_imm64(Reg::X1, 0);
    a.branch(t.child, BranchKind::Address(Reg::X2));
    a.mov_reg(Reg::X3, Reg::X20);
    a.call_import(ImportSymbol::PthreadCreate);
    a.word(0x2a00_03e0); // mov w0, w0
    a.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    a.pop(Reg::X0);
    a.call_import(ImportSymbol::PthreadDetach);
    call(a, t.hooks.leave_gate);
    ret(a, &SAVED);

    a.bind(failed);
    a.emit_write_rodata(
        super::super::STDERR_FD,
        b"klassic: cannot start managed pthread\n",
    );
    a.emit_exit(1);

    a.bind(t.child);
    push(a, &SAVED);
    a.mov_reg(Reg::X28, Reg::X0);
    a.ldr_imm(Reg::X29, Reg::X28, o.stack as u32);
    a.ldr_imm(Reg::X21, Reg::X28, o.arm_argc as u32);
    a.ldr_imm(Reg::X22, Reg::X28, o.arm_argv as u32);
    a.ldr_imm(Reg::X23, Reg::X28, o.arm_envp as u32);
    call(a, t.unblock);
    a.ldr_imm(Reg::X0, Reg::X28, o.arm_entry as u32);
    a.word(0xd63f_0000); // blr x0
    call(a, t.hooks.enter_gate);
    runtime(a, Reg::X3, data);
    call(a, l.close_tlab);
    // The captured cells outlive the entry's own scopes. Pop them through
    // `root_pop`, which records a value a pending root snapshot has not
    // visited yet, and flush that record before the record is freed: a
    // later spawn resets the record's cells and snapshot fields.
    let clear = a.new_label();
    let cleared = a.new_label();
    a.bind(clear);
    a.ldr_imm(Reg::X0, Reg::X28, o.cells as u32);
    a.ldr_imm(Reg::X1, Reg::X28, o.top as u32);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(cleared, BranchKind::Conditional(Cond::Hs));
    call(a, l.root_pop);
    a.branch(clear, BranchKind::Unconditional);
    a.bind(cleared);
    call(a, l.flush_satb);
    runtime(a, Reg::X3, data);
    a.mov_imm64(Reg::X0, 0);
    publish(a, Reg::X28, o.state, Reg::X0);
    publish(a, Reg::X28, o.running, Reg::X0);
    address(a, Reg::X9, Reg::X3, o.live);
    a.ldr_imm(Reg::X0, Reg::X9, 0);
    a.sub_reg_imm(Reg::X0, Reg::X0, 1);
    publish(a, Reg::X9, 0, Reg::X0);
    call(a, t.hooks.leave_gate);
    a.mov_imm64(Reg::X0, 0);
    ret(a, &SAVED);
}
