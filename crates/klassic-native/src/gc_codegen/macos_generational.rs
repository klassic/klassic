//! `--gc=generational` on the direct AArch64 Mach-O backend.
//!
//! The generational runtime (`gc_codegen::production`) is written over
//! `PortableAsm`. `FlagAsm` supplies the arithmetic flags the shared routines
//! expect and orders their memory accesses for the pthread collector worker.
//! Generational mutator code keeps its runtime record in the callee-saved x28
//! for TLAB, SATB, remembered-set, and barrier scratch accesses.
//! The legacy collector keeps the plain `Assembler` implementation.
use super::{Assembler, PortDataAddr};
use crate::gc_codegen::production::{self, WorkerHooks};
use crate::gc_options::GcOptions;
use crate::machine::*;
use crate::macho::ImportSymbol;
use crate::portable_asm::{Condition, PortableAsm, Reg as P};

#[path = "macos_mutators.rs"]
mod mutators;
pub(super) use mutators::Mutators;

/// Create the collector's labels and, for a program that can start threads,
/// the thread routines'.
pub(super) fn prepare(
    asm: &mut Assembler,
    entries: CollectorEntries,
    can_spawn: bool,
    options: &GcOptions,
) -> Collector<Assembler> {
    let mutators = can_spawn.then(|| Mutators::new(asm));
    let stack_overflow = asm.stack_overflow_label();
    let host = production::Host {
        stack_overflow,
        alloc: entries.alloc,
        field_store: entries.field_store,
        mutators: mutators.map(|threads| threads.hooks),
        separate_parks: false,
        recommit: !asm.linux,
        reserves: false,
    };
    let runtime = asm.reserve_cells(1);
    let (labels, data) = production::prepare(asm, options, host, runtime);
    asm.mutators = mutators;
    Collector {
        labels,
        data,
        threads: mutators.map(|threads| threads.routines()),
    }
}

/// Start the collector, then find the main mutator's record and keep it in
/// x28.
pub(super) fn start(asm: &mut Assembler, collector: &Collector<Assembler>) {
    asm.call_label(collector.labels.startup);
    if let Some(threads) = asm.mutators {
        threads.initialize_resume_event(asm);
    }
    let PortDataAddr::Bss(runtime) = collector.data.runtime else {
        unreachable!("generational runtime pointer lives in __bss");
    };
    asm.load_data_address(Reg::X28, runtime);
    asm.ldr_imm(Reg::X28, Reg::X28, 0);
    asm.mov_imm64(Reg::X0, production::thread_offsets().threads as u64);
    asm.add_reg(Reg::X28, Reg::X28, Reg::X0);
}

/// The mapping leaves, the collector threads, the thread routines and the
/// collector.
pub(super) fn emit(asm: &mut Assembler, collector: &Collector<Assembler>, options: &GcOptions) {
    let l = &collector.labels;
    let runtime = collector.data.runtime;
    emit_map(asm, l.map);
    if let Some(uncommit) = l.uncommit {
        let release = if asm.linux {
            MADV_DONTNEED
        } else {
            MADV_FREE_REUSABLE
        };
        emit_madvise(asm, uncommit.leaf, release, false);
        if let Some(recommit) = uncommit.recommit {
            emit_madvise(asm, recommit, MADV_FREE_REUSE, true);
        }
    }
    if let Some(hooks) = l.worker_hooks() {
        for spawn in l.worker_spawns() {
            emit_worker_spawn(asm, spawn.leaf, spawn.entry, spawn.minimum_cpus.into());
        }
        emit_worker_wait(asm, hooks);
    }
    if let Some(threads) = asm.mutators {
        mutators::emit_protocol(asm, threads, l, runtime);
        mutators::emit_spawn(asm, threads, l, runtime);
        mutators::emit_heap_write(asm, threads, l);
    }
    production::emit(&mut FlagAsm(asm), l, &collector.data, options);
}

fn emit_worker_spawn(asm: &mut Assembler, spawn: Label, entry: Label, minimum_cpus: u32) {
    // spawn() -> 1 on success, 0 on failure. libSystem owns the worker's
    // stack. The callback loads the runtime itself and stays in its loop
    // until the process exits.
    asm.bind(spawn);
    asm.push_frame_record();
    asm.push(Reg::X3);
    asm.sub_sp_imm(16);
    let failed = asm.new_label();
    if minimum_cpus != 0 {
        let name = asm.intern_rodata(b"hw.logicalcpu\0");
        asm.load_rodata_address(Reg::X0, name);
        asm.add_reg_sp_imm(Reg::X1, 0); // int output
        asm.add_reg_sp_imm(Reg::X2, 8); // size_t in/out
        asm.mov_imm64(Reg::X9, 4);
        asm.str_imm(Reg::X9, Reg::X2, 0);
        asm.mov_imm64(Reg::X3, 0);
        asm.mov_imm64(Reg::X4, 0);
        super::gc_macos::call_int(asm, ImportSymbol::SysctlByName);
        asm.branch(failed, BranchKind::CompareNonZero(Reg::X0));
        asm.add_reg_sp_imm(Reg::X1, 8);
        asm.ldr_imm(Reg::X0, Reg::X1, 0);
        asm.cmp_imm(Reg::X0, 4);
        asm.branch(failed, BranchKind::Conditional(Cond::Ne));
        asm.add_reg_sp_imm(Reg::X1, 0);
        asm.ldr_imm32(Reg::X0, Reg::X1, 0);
        asm.cmp_imm(Reg::X0, minimum_cpus);
        asm.branch(failed, BranchKind::Conditional(Cond::Cc));
    }
    asm.add_reg_sp_imm(Reg::X0, 0); // pthread_t output
    asm.mov_imm64(Reg::X1, 0); // default attributes
    asm.branch(entry, BranchKind::Address(Reg::X2));
    asm.mov_imm64(Reg::X3, 0); // unused callback argument
    asm.call_import(ImportSymbol::PthreadCreate);
    asm.word(0x2a00_03e0); // mov w0, w0: int result
    asm.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    asm.mov_imm64(Reg::X0, 1);
    let started = asm.new_label();
    asm.branch(started, BranchKind::Unconditional);
    asm.bind(failed);
    asm.mov_imm64(Reg::X0, 0);
    asm.bind(started);
    asm.add_sp_imm(16);
    asm.pop(Reg::X3);
    asm.pop_frame_record();
    asm.ret();
}

fn emit_worker_wait(asm: &mut Assembler, hooks: &WorkerHooks<Label>) {
    // park(sequence, expected): return promptly if the work sequence has
    // already changed. No wake syscall is needed on the mutator path.
    for (entry, milliseconds) in [(hooks.park, 1), (hooks.doze, production::DOZE_MILLISECONDS)] {
        asm.bind(entry);
        asm.atomic_load_acquire(P::V0, P::V7);
        asm.cmp_reg(Reg::X0, Reg::X4);
        let ready = asm.new_label();
        asm.branch(ready, BranchKind::Conditional(Cond::Ne));
        asm.push_frame_record();
        asm.mov_imm64(Reg::X0, milliseconds * 1000);
        asm.call_import(ImportSymbol::Usleep);
        asm.pop_frame_record();
        asm.bind(ready);
        asm.ret();
    }

    // relax is called from ticket-lock and copy loops with live registers.
    let caller_saved = [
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
    // Lock waiters yield on Mach-O (no address wait yet).
    asm.bind(hooks.lock_wait);
    asm.bind(hooks.relax);
    asm.push_frame_record();
    for reg in caller_saved {
        asm.push(reg);
    }
    asm.call_import(ImportSymbol::SchedYield);
    for reg in caller_saved.into_iter().rev() {
        asm.pop(reg);
    }
    asm.pop_frame_record();
    asm.ret();
    asm.bind(hooks.lock_wake);
    asm.ret();
}

/// `(x5 = bytes) -> x0 = zeroed anonymous mapping, or 0`. Darwin reports a
/// failed `mmap` with the carry flag. Preserves x3 (the runtime pointer the
/// caller may hold).
fn emit_map(asm: &mut Assembler, entry: Label) {
    let ok = asm.new_label();
    asm.bind(entry);
    asm.push(Reg::X3);
    asm.mov_reg(Reg::X1, Reg::X5);
    asm.mov_imm64(Reg::X0, 0);
    asm.mov_imm64(Reg::X2, super::PROT_READ_WRITE);
    asm.mov_imm64(Reg::X3, super::MMAP_ANON_PRIVATE);
    asm.mov_imm64(Reg::X4, u64::MAX);
    asm.mov_imm64(Reg::X5, 0);
    asm.os_call(OsCall::Map);
    asm.branch(ok, super::BranchKind::Conditional(super::Cond::Cc));
    asm.mov_imm64(Reg::X0, 0);
    asm.bind(ok);
    asm.pop(Reg::X3);
    asm.ret();
}

/// Darwin `MADV_FREE_REUSABLE` / `MADV_FREE_REUSE`: release the pages from
/// the process footprint, and account them again before reuse.
const MADV_FREE_REUSABLE: u64 = 7;
const MADV_FREE_REUSE: u64 = 8;
/// Linux drops the pages, and they come back as zeros when touched.
const MADV_DONTNEED: u64 = 4;

/// Delayed heap uncommit (`production/uncommit.rs`): `(x5 = page-aligned
/// address, x1 = bytes) -> x0 = 1` when `madvise(advice)` succeeded, else
/// 0. A released region is all zero pages, so whether Darwin drops them or
/// keeps their contents, they read as zero. The recommit form reports
/// success either way: `MADV_FREE_REUSE` only restores accounting, and the
/// pages are usable without it.
fn emit_madvise(asm: &mut Assembler, entry: Label, advice: u64, always: bool) {
    let ok = asm.new_label();
    let done = asm.new_label();
    asm.bind(entry);
    asm.mov_reg(Reg::X0, Reg::X5);
    asm.mov_imm64(Reg::X2, advice);
    asm.os_call(OsCall::Advise);
    if !always {
        asm.branch(ok, super::BranchKind::Conditional(super::Cond::Cc));
        asm.mov_imm64(Reg::X0, 0);
        asm.branch(done, super::BranchKind::Unconditional);
    }
    asm.bind(ok);
    asm.mov_imm64(Reg::X0, 1);
    asm.bind(done);
    asm.ret();
}

/// `PortableAsm` with x86 flag semantics after arithmetic, for the
/// generational routines (see the module comment). `sub` is preceded by the
/// equivalent `cmp`, so every condition matches x86; `add`, logic ops and
/// shifts are followed by `tst d, d`, which gives x86's ZF/SF (and the
/// cleared CF/OF of the logic ops).
struct FlagAsm<'a>(&'a mut Assembler);

impl FlagAsm<'_> {
    fn is_frame(r: P) -> bool {
        matches!(r, P::V4 | P::V5)
    }
    fn settle(&mut self, r: P) {
        if !Self::is_frame(r) {
            self.0.test_reg_reg(r, r);
        }
    }
    fn update_shared(&mut self, base: P, offset: i32, value: Option<P>, scratch: P) {
        let a = &mut self.0;
        let base = super::port_reg(base);
        let scratch = super::port_reg(scratch);
        let retry = a.new_label();
        a.mov_imm64(Reg::X10, offset as u64);
        a.add_reg(Reg::X10, base, Reg::X10);
        a.bind(retry);
        a.word(0xc85f_fc00 | (10 << 5) | scratch as u32); // ldaxr
        if let Some(value) = value {
            a.add_reg(scratch, scratch, super::port_reg(value));
        } else {
            a.add_reg_imm(scratch, scratch, 1);
        }
        a.word(0xc800_fc00 | (11 << 16) | (10 << 5) | scratch as u32); // stlxr
        a.branch(retry, BranchKind::CompareNonZero(Reg::X11));
    }
}

impl PortableAsm for FlagAsm<'_> {
    type TextLabel = Label;
    type DataLabel = PortDataAddr;

    fn create_text_label(&mut self) -> Label {
        self.0.create_text_label()
    }
    fn bind_text_label(&mut self, label: Label) {
        self.0.bind_text_label(label);
    }
    fn jmp_label(&mut self, label: Label) {
        self.0.jmp_label(label);
    }
    fn jcc_label(&mut self, cond: Condition, label: Label) {
        self.0.jcc_label(cond, label);
    }
    fn call_label(&mut self, label: Label) {
        self.0.call_label(label);
    }
    fn call_native_unary(&mut self, target: P) {
        self.0.call_native_unary(target);
    }
    fn call_native_binary(&mut self, target: P) {
        self.0.call_native_binary(target);
    }
    fn native_entry_begin(&mut self, locals: u32) {
        self.0.native_entry_begin(locals);
    }
    fn native_entry_end(&mut self) {
        self.0.native_entry_end();
    }
    fn mov_text_addr(&mut self, dst: P, label: Label) {
        self.0.mov_text_addr(dst, label);
    }
    fn ret(&mut self) {
        PortableAsm::ret(self.0);
    }
    fn leave(&mut self) {
        self.0.leave();
    }
    fn push_reg(&mut self, r: P) {
        self.0.push_reg(r);
    }
    fn pop_reg(&mut self, r: P) {
        self.0.pop_reg(r);
    }
    fn mov_reg_reg(&mut self, dst: P, src: P) {
        self.0.mov_reg_reg(dst, src);
    }
    fn mov_imm64(&mut self, dst: P, imm: u64) {
        PortableAsm::mov_imm64(self.0, dst, imm);
    }
    fn mov_data_addr(&mut self, dst: P, label: PortDataAddr) {
        self.0.mov_data_addr(dst, label);
    }
    fn load_ptr(&mut self, dst: P, base: P, disp: i32) {
        self.0.load_ptr(dst, base, disp);
        // The shared collector originally relied on x86 load/store ordering.
        // Order its ordinary qword reads too, including forwarding words and
        // worker control fields. Stronger fences also keep plain accesses to
        // interior fields valid when their addresses are unaligned.
        self.0.atomic_fence();
    }
    fn store_ptr(&mut self, base: P, disp: i32, src: P) {
        self.0.atomic_fence();
        self.0.store_ptr(base, disp, src);
    }
    fn store_byte(&mut self, base: P, disp: i32, src: P) {
        self.0.store_byte(base, disp, src);
    }
    fn store_private_word(&mut self, base: P, disp: i32, src: P) {
        self.0.store_ptr(base, disp, src);
    }
    fn mutator_uses_tls(&self) -> bool {
        true
    }
    fn load_mutator_word(&mut self, dst: P, _runtime: P, _shared: i32, local: i32) {
        self.0.ldr_imm(super::port_reg(dst), Reg::X28, local as u32);
    }
    fn store_mutator_word(&mut self, _runtime: P, _shared: i32, local: i32, src: P) {
        self.0.str_imm(super::port_reg(src), Reg::X28, local as u32);
    }
    fn add_shared_word(&mut self, base: P, disp: i32, value: P, scratch: P) {
        assert_ne!(scratch, value);
        self.update_shared(base, disp, Some(value), scratch);
    }
    fn increment_shared_word(&mut self, base: P, disp: i32, scratch: P) {
        self.update_shared(base, disp, None, scratch);
    }
    fn atomic_load_acquire(&mut self, dst: P, address: P) {
        self.0.atomic_load_acquire(dst, address);
    }
    fn atomic_store_release(&mut self, address: P, value: P) {
        self.0.atomic_store_release(address, value);
    }
    fn atomic_compare_exchange(&mut self, address: P, desired: P) {
        self.0.atomic_compare_exchange(address, desired);
    }
    fn atomic_load_acquire_u32(&mut self, dst: P, address: P) {
        self.0.atomic_load_acquire_u32(dst, address);
    }
    fn atomic_store_release_u32(&mut self, address: P, value: P) {
        self.0.atomic_store_release_u32(address, value);
    }
    fn atomic_compare_exchange_u32(&mut self, address: P, desired: P) {
        self.0.atomic_compare_exchange_u32(address, desired);
    }
    fn atomic_fence(&mut self) {
        self.0.atomic_fence();
    }
    fn load_rbp_slot(&mut self, dst: P, offset: i32) {
        self.0.load_rbp_slot(dst, offset);
    }
    fn store_rbp_slot(&mut self, offset: i32, src: P) {
        self.0.store_rbp_slot(offset, src);
    }
    fn add_reg_reg(&mut self, dst: P, src: P) {
        self.0.add_reg_reg(dst, src);
        self.settle(dst);
    }
    fn sub_reg_reg(&mut self, dst: P, src: P) {
        self.0.cmp_reg_reg(dst, src);
        self.0.sub_reg_reg(dst, src);
    }
    fn and_reg_reg(&mut self, dst: P, src: P) {
        self.0.and_reg_reg(dst, src);
        self.settle(dst);
    }
    fn or_reg_reg(&mut self, dst: P, src: P) {
        self.0.or_reg_reg(dst, src);
        self.settle(dst);
    }
    fn xor_reg_reg(&mut self, dst: P, src: P) {
        self.0.xor_reg_reg(dst, src);
        self.settle(dst);
    }
    fn cmp_reg_reg(&mut self, a: P, b: P) {
        self.0.cmp_reg_reg(a, b);
    }
    fn test_reg_reg(&mut self, a: P, b: P) {
        self.0.test_reg_reg(a, b);
    }
    fn add_reg_imm32(&mut self, dst: P, imm: i32) {
        self.0.add_reg_imm32(dst, imm);
        self.settle(dst);
    }
    fn sub_reg_imm8(&mut self, r: P, imm: i8) {
        if !Self::is_frame(r) {
            self.0.cmp_reg_imm32(r, i32::from(imm));
        }
        self.0.sub_reg_imm8(r, imm);
    }
    fn sub_reg_imm32(&mut self, r: P, imm: i32) {
        if !Self::is_frame(r) {
            self.0.cmp_reg_imm32(r, imm);
        }
        self.0.sub_reg_imm32(r, imm);
    }
    fn and_reg_imm32(&mut self, r: P, imm: i32) {
        self.0.and_reg_imm32(r, imm);
        self.settle(r);
    }
    fn cmp_reg_imm8(&mut self, r: P, imm: i8) {
        self.0.cmp_reg_imm8(r, imm);
    }
    fn cmp_reg_imm32(&mut self, r: P, imm: i32) {
        self.0.cmp_reg_imm32(r, imm);
    }
    fn shl_reg_imm8(&mut self, r: P, imm: u8) {
        self.0.shl_reg_imm8(r, imm);
        self.settle(r);
    }
    fn shr_reg_imm8(&mut self, r: P, imm: u8) {
        self.0.shr_reg_imm8(r, imm);
        self.settle(r);
    }
    fn shl_reg_count(&mut self, r: P) {
        self.0.shl_reg_count(r);
        self.settle(r);
    }
    fn shr_reg_count(&mut self, r: P) {
        self.0.shr_reg_count(r);
        self.settle(r);
    }
    fn mul_unsigned_wide(&mut self, rhs: P) {
        self.0.mul_unsigned_wide(rhs);
    }
    fn div_unsigned(&mut self, rhs: P) {
        self.0.div_unsigned(rhs);
    }
    fn bt_reg_imm8(&mut self, r: P, bit: u8) {
        self.0.bt_reg_imm8(r, bit);
    }
    fn rep_movsb(&mut self) {
        self.0.rep_movsb();
    }
    fn plat_write_data(&mut self, fd: u64, data: PortDataAddr, len: usize) {
        self.0.plat_write_data(fd, data, len);
    }
    fn plat_exit(&mut self, code: u64) {
        self.0.plat_exit(code);
    }
    fn const_bytes(&mut self, bytes: &[u8]) -> PortDataAddr {
        self.0.const_bytes(bytes)
    }
    fn plat_map_zeroed(&mut self, bytes: u64) {
        self.0.plat_map_zeroed(bytes);
    }
    fn plat_report_text(&mut self, text: &[u8]) {
        self.0.plat_report_text(text);
    }
    fn plat_report_number(&mut self) {
        self.0.plat_report_number();
    }
    fn plat_read_monotonic_ns(&mut self) {
        self.0.plat_read_monotonic_ns();
    }
    fn plat_read_thread_cpu_ns(&mut self) {
        self.0.plat_read_thread_cpu_ns();
    }
    fn read_cycle_counter(&mut self) {
        self.0.read_cycle_counter();
    }
    fn cycle_counter_rate(&mut self) {
        self.0.cycle_counter_rate();
    }
}

#[cfg(test)]
#[test]
fn native_pthread_attaches_relocates_a_root_and_detaches() {
    use super::gc_macos;
    use production::test_support::{
        emit_collection, emit_full_collection, emit_is_old, emit_object_size, emit_settle,
        emit_weak_chunk_boundary, harness_labels,
    };

    let mut emitter = super::Emitter::<Assembler> {
        has_threads: true,
        ..super::Emitter::default()
    };
    emitter.prepare_generational();
    emitter.emit_generational_startup();
    let runtime = emitter.gc_gen.as_ref().unwrap();
    let threads = emitter.asm.mutators.unwrap();
    let labels = harness_labels(&runtime.collector.labels);
    let PortDataAddr::Bss(runtime) = runtime.collector.data.runtime else {
        unreachable!()
    };
    let a = &mut emitter.asm;
    let child = a.new_label();
    let failed = a.new_label();
    a.sub_sp_imm(32);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.mov_imm64(Reg::X1, 0);
    a.branch(child, BranchKind::Address(Reg::X2));
    a.mov_imm64(Reg::X3, 0);
    gc_macos::call_int(a, ImportSymbol::PthreadCreate);
    a.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    a.branch(threads.block, BranchKind::Link);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.add_reg_sp_imm(Reg::X1, 16);
    gc_macos::call_int(a, ImportSymbol::PthreadJoin);
    a.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    a.branch(threads.unblock, BranchKind::Link);
    a.branch(threads.join, BranchKind::Link);
    // No new foreign owner can register after a zero-live join.
    a.add_reg_sp_imm(Reg::X0, 0);
    a.branch(threads.attach, BranchKind::Link);
    a.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    a.add_reg_sp_imm(Reg::X0, 16);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.branch(failed, BranchKind::CompareNonZero(Reg::X0));
    a.emit_exit(0);

    a.bind(child);
    a.push_frame_record();
    a.push(Reg::X28);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.mov_imm64(Reg::X1, 64 << 10);
    a.sub_reg(Reg::X0, Reg::X0, Reg::X1);
    a.branch(threads.attach, BranchKind::Link);
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.mov_reg(Reg::X28, Reg::X0);
    a.mov_imm64(Reg::X5, 16); // allocation bytes (V7)
    a.mov_imm64(Reg::X4, 1); // record kind (V6)
    a.branch(labels.alloc, BranchKind::Link);
    a.mov_imm64(Reg::X1, 1234);
    a.str_imm(Reg::X1, Reg::X0, 0);
    a.mov_reg(Reg::X1, Reg::X0);
    emit_object_size(&mut FlagAsm(a));
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.push(Reg::X0);
    a.mov_reg(Reg::X0, Reg::X1);
    // Keep the original address as an opaque value for the move check.
    a.push(Reg::X0);
    a.push(Reg::X0);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.branch(labels.root_adopt, BranchKind::Link);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    emit_weak_chunk_boundary(&mut FlagAsm(a), &labels);
    a.mov_imm64(Reg::X1, 4096);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(failed, BranchKind::Conditional(Cond::Ne));
    a.branch(threads.hooks.enter_gate, BranchKind::Link);
    a.load_data_address(Reg::X3, runtime);
    a.ldr_imm(Reg::X3, Reg::X3, 0);
    emit_collection(&mut FlagAsm(a), &labels);
    a.branch(threads.hooks.leave_gate, BranchKind::Link);
    a.mov_imm64(Reg::X0, 4096);
    a.branch(labels.weak_alive, BranchKind::Link);
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.add_reg_sp_imm(Reg::X0, 0);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.branch(labels.root_load, BranchKind::Link);
    a.add_reg_sp_imm(Reg::X1, 16);
    a.ldr_imm(Reg::X1, Reg::X1, 0);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(failed, BranchKind::Conditional(Cond::Eq));
    a.mov_reg(Reg::X2, Reg::X0);
    emit_object_size(&mut FlagAsm(a));
    a.add_reg_sp_imm(Reg::X1, 32);
    a.ldr_imm(Reg::X1, Reg::X1, 0);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(failed, BranchKind::Conditional(Cond::Ne));
    a.mov_reg(Reg::X0, Reg::X2);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.cmp_imm(Reg::X0, 1234);
    a.branch(failed, BranchKind::Conditional(Cond::Ne));
    emit_settle(&mut FlagAsm(a), &labels);
    for _ in 0..4 {
        a.branch(threads.hooks.enter_gate, BranchKind::Link);
        emit_collection(&mut FlagAsm(a), &labels);
        a.branch(threads.hooks.leave_gate, BranchKind::Link);
        emit_settle(&mut FlagAsm(a), &labels);
    }
    a.add_reg_sp_imm(Reg::X0, 0);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.branch(labels.root_load, BranchKind::Link);
    a.add_reg_sp_imm(Reg::X1, 16);
    a.str_imm(Reg::X0, Reg::X1, 0);
    emit_is_old(&mut FlagAsm(a));
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.branch(threads.hooks.enter_gate, BranchKind::Link);
    emit_full_collection(&mut FlagAsm(a), &labels);
    a.branch(threads.hooks.leave_gate, BranchKind::Link);
    emit_settle(&mut FlagAsm(a), &labels);
    a.add_reg_sp_imm(Reg::X0, 0);
    a.ldr_imm(Reg::X0, Reg::X0, 0);
    a.branch(labels.root_load, BranchKind::Link);
    a.add_reg_sp_imm(Reg::X1, 16);
    a.ldr_imm(Reg::X1, Reg::X1, 0);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(failed, BranchKind::Conditional(Cond::Eq));
    emit_object_size(&mut FlagAsm(a));
    a.add_reg_sp_imm(Reg::X1, 32);
    a.ldr_imm(Reg::X1, Reg::X1, 0);
    a.cmp_reg(Reg::X0, Reg::X1);
    a.branch(failed, BranchKind::Conditional(Cond::Ne));
    a.mov_imm64(Reg::X0, 4096);
    a.branch(labels.weak_alive, BranchKind::Link);
    a.branch(failed, BranchKind::CompareZero(Reg::X0));
    a.mov_imm64(Reg::X0, 0);
    a.add_reg_sp_imm(Reg::X1, 0);
    a.branch(labels.root_store, BranchKind::Link);
    a.branch(threads.hooks.enter_gate, BranchKind::Link);
    emit_full_collection(&mut FlagAsm(a), &labels);
    a.branch(threads.hooks.leave_gate, BranchKind::Link);
    emit_settle(&mut FlagAsm(a), &labels);
    a.mov_imm64(Reg::X0, 4096);
    a.branch(labels.weak_alive, BranchKind::Link);
    a.cmp_imm(Reg::X0, 0);
    a.branch(failed, BranchKind::Conditional(Cond::Ne));
    a.branch(threads.detach, BranchKind::Link);
    a.add_sp_imm(48);
    a.pop(Reg::X28);
    a.pop_frame_record();
    a.mov_imm64(Reg::X0, 0);
    a.ret();
    a.bind(failed);
    a.emit_exit(1);

    emitter.emit_generational_runtime();
    let image = emitter.asm.into_executable(Default::default()).unwrap();
    assert_eq!(&image[..4], &[0xcf, 0xfa, 0xed, 0xfe]);
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    {
        use std::os::unix::fs::PermissionsExt;
        let path =
            std::env::temp_dir().join(format!("klassic-pthread-attach-{}", std::process::id()));
        std::fs::write(&path, image).unwrap();
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
        let output = crate::gc_atomic_tests::run_with_deadline(&path);
        std::fs::remove_file(&path).unwrap();
        assert!(output.status.success(), "{output:?}");
    }
}
