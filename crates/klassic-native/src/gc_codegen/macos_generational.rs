//! `--gc=generational` on the direct AArch64 Mach-O backend.
//!
//! The generational runtime (`gc_codegen::production`) is written over
//! `PortableAsm`. `FlagAsm` supplies the arithmetic flags the shared routines
//! expect and orders their memory accesses for the pthread collector worker.
//! Generational mutator code keeps its runtime record in the callee-saved x28
//! for TLAB, SATB, remembered-set, and barrier scratch accesses.
//! The legacy collector keeps the plain `Assembler` implementation.
//!
//! Heap-reference parameters, local declarations, captured arguments of
//! returned lambdas, and every temporary the code generator roots (frame
//! slots of match, foreach, fold and inline-call helpers, machine-stack
//! operands, string-routine scratch slots, a blocked write's buffer) use the
//! shared RootCell barriers and each mutator's concurrent root scan. Spawned
//! mutators copy the frame's cells into private cells. No raw shadow slot is
//! left, so the `literals` hook has nothing to visit and no pause does work
//! proportional to stack depth.
//! Heap fields use the shared load and store barriers.
use super::{Assembler, BranchKind, Cond, Emitter, Label, PortDataAddr, Reg};
use crate::gc_codegen::production::{self, Backend, Data, Labels, WorkerHooks};
use crate::macho::ImportSymbol;
use crate::portable_asm::{Condition, PortableAsm, Reg as P};

#[path = "macos_mutators.rs"]
mod mutators;

/// Darwin `munmap`.
const SYS_MUNMAP: u64 = 73;

/// The generational routines' labels and data, present under the flag.
pub(super) struct GenRuntime {
    labels: Labels<Label>,
    data: Data<PortDataAddr>,
    mutators: Option<mutators::Mutators>,
    /// (legacy label every call site uses, generational routine) pairs:
    /// call sites rely on the legacy routines keeping x1-x12, which the
    /// generational ones do not promise, so a wrapper keeps them.
    wrapped: [(Label, Label); 3],
}

impl Emitter {
    /// Create the labels and data. `alloc`, `field_store`, `deep_equal` are
    /// the legacy labels every call site already uses.
    pub(super) fn prepare_generational(&mut self) {
        use production::{
            FAIL_TEXT, INVALID_FIELD_TEXT, MISSING_HEAP_TARGET_TEXT, OLD_FULL_TEXT, OOM_TEXT,
            RECOMMIT_TEXT, REMSET_FULL_TEXT, TOO_LARGE_TEXT,
        };
        let map = self.asm.new_label();
        let legacy = [
            self.gc_alloc_entry_label(),
            self.gc_store_pointer_entry(),
            self.gc_deep_equal_label(),
        ];
        let inner = [
            self.asm.new_label(),
            self.asm.new_label(),
            self.asm.new_label(),
        ];
        let alloc = inner[0];
        let backend = Backend {
            field_store: inner[1],
            deep_equal: inner[2],
            literals: self.asm.new_label(),
        };
        let gc_log = self.gc_log;
        let asm = &mut self.asm;
        let park = asm.new_label();
        let hooks = WorkerHooks {
            spawn: asm.new_label(),
            spawn_reclaimer: asm.new_label(),
            spawn_scanner: Some(asm.new_label()),
            spawn_mark_extra: Some(asm.new_label()),
            park,
            park_reclaimer: park,
            park_scanner: park,
            park_mark_extra: park,
            relax: asm.new_label(),
            lock_wait: asm.new_label(),
            lock_wake: asm.new_label(),
        };
        let mut labels = Labels::new(|| asm.new_label(), map, alloc, backend)
            .with_timing(gc_log)
            .with_worker(hooks, || asm.new_label());
        labels.verify_heap = self.gc_verify;
        labels.poison = self.gc_poison;
        labels.epoch_stress = self.gc_epoch_stress;
        labels.pause_samples = self.gc_pause_samples;
        labels.cycle_events = self.gc_log_json;
        labels.geo = self.gc_geometry;
        if labels.geo.uncommit.is_some() {
            labels.uncommit = Some(production::UncommitLabels::new(|| asm.new_label(), true));
        }
        let mutators = self
            .box_mutable_captures
            .then(|| mutators::Mutators::new(asm));
        if let Some(threads) = mutators {
            labels.mutators = Some(threads.hooks);
        }
        let runtime = PortDataAddr::Bss(self.asm.reserve_data_cells(1));
        let mut text = |bytes: &[u8]| PortDataAddr::Rodata(self.asm.intern_rodata(bytes));
        let data = Data {
            runtime,
            fail_text: text(FAIL_TEXT),
            invalid_field_text: text(INVALID_FIELD_TEXT),
            missing_heap_target_text: text(MISSING_HEAP_TARGET_TEXT),
            oom_text: text(OOM_TEXT),
            too_large_text: text(TOO_LARGE_TEXT),
            old_full_text: text(OLD_FULL_TEXT),
            remset_full_text: text(REMSET_FULL_TEXT),
            recommit_text: labels
                .uncommit
                .and_then(|u| u.recommit)
                .map(|_| text(RECOMMIT_TEXT)),
        };
        let wrapped = [0, 1, 2].map(|i| (legacy[i], inner[i]));
        self.gc_gen = Some(GenRuntime {
            labels,
            data,
            mutators,
            wrapped,
        });
    }

    /// Startup under the flag: map the runtime and find the main mutator's
    /// record (x28). Roots live in RootCells, so no shadow stack is mapped.
    pub(super) fn emit_generational_startup(&mut self) {
        let startup = self.gen_labels().startup;
        PortableAsm::call_label(&mut self.asm, startup);
        let runtime = self.gc_gen.as_ref().expect("generational runtime prepared");
        if let Some(threads) = runtime.mutators {
            threads.initialize_resume_event(&mut self.asm);
        }
        let PortDataAddr::Bss(runtime) = runtime.data.runtime else {
            unreachable!("generational runtime pointer lives in __bss");
        };
        self.asm.load_data_address(Reg::X28, runtime);
        self.asm.ldr_imm(Reg::X28, Reg::X28, 0);
        self.asm
            .mov_imm64(Reg::X0, production::thread_offsets().threads as u64);
        self.asm.add_reg(Reg::X28, Reg::X28, Reg::X0);
    }

    pub(super) fn gen_labels(&self) -> &Labels<Label> {
        &self
            .gc_gen
            .as_ref()
            .expect("generational runtime prepared")
            .labels
    }

    pub(super) fn gen_thread_spawn(&self) -> Option<Label> {
        self.gc_gen.as_ref()?.mutators.map(|threads| threads.spawn)
    }

    pub(super) fn emit_gen_thread_join(&mut self) {
        if let Some(threads) = self.gc_gen.as_ref().and_then(|runtime| runtime.mutators) {
            self.asm.branch(threads.join, BranchKind::Link);
        }
    }

    pub(super) fn emit_gen_mutator_poll(&mut self) {
        if let Some(threads) = self.gc_gen.as_ref().and_then(|runtime| runtime.mutators) {
            self.asm.push_frame_record();
            self.asm.branch(threads.hooks.poll, BranchKind::Link);
            self.asm.pop_frame_record();
        }
    }

    pub(super) fn emit_gen_sleep_step(&mut self) {
        if self.gen_thread_spawn().is_some() {
            self.asm.mov_imm64(Reg::X0, 1000);
            self.emit_gen_native_import(ImportSymbol::Usleep);
        }
    }

    pub(super) fn emit_gen_finish_ready(&mut self) {
        if self.gc_gen.is_some() {
            let finish = self.gen_labels().finish_ready;
            self.asm.push_frame_record();
            self.asm.branch(finish, BranchKind::Link);
            self.asm.pop_frame_record();
        }
    }

    pub(super) fn emit_gen_string_write(&mut self, fd: Reg) -> bool {
        let Some(threads) = self.gc_gen.as_ref().and_then(|runtime| runtime.mutators) else {
            return false;
        };
        self.asm.mov_reg(Reg::X1, fd);
        self.asm.push_frame_record();
        self.asm.branch(threads.heap_write, BranchKind::Link);
        self.asm.pop_frame_record();
        true
    }

    /// Syscall whose arguments and live temporary values are native or rooted.
    pub(super) fn emit_gen_native_syscall(&mut self) {
        if let Some(threads) = self.gc_gen.as_ref().and_then(|runtime| runtime.mutators) {
            self.asm.push_frame_record();
            self.asm.branch(threads.block, BranchKind::Link);
            self.asm.svc_0x80();
            self.asm.push(Reg::X10);
            self.asm.word(0xd53b_420a); // mrs x10, nzcv
            self.asm.push(Reg::X10);
            self.asm.branch(threads.unblock, BranchKind::Link);
            self.asm.pop(Reg::X10);
            self.asm.word(0xd51b_420a); // msr nzcv, x10
            self.asm.pop(Reg::X10);
            self.asm.pop_frame_record();
        } else {
            self.asm.svc_0x80();
        }
    }

    /// A native call with stack-backed arguments may run while the
    /// mutator is outside the managed heap.
    pub(super) fn emit_gen_native_import(&mut self, symbol: ImportSymbol) {
        self.asm.push_frame_record();
        let threads = self.gc_gen.as_ref().and_then(|runtime| runtime.mutators);
        if let Some(threads) = threads {
            self.asm.branch(threads.block, BranchKind::Link);
        }
        self.asm.call_import(symbol);
        if let Some(threads) = threads {
            self.asm.branch(threads.unblock, BranchKind::Link);
        }
        self.asm.pop_frame_record();
    }

    /// File operations can sleep. Copy their pathname arguments out of
    /// the managed heap before publishing the blocked state.
    pub(super) fn emit_path_syscall(&mut self, syscall: u16, paths: &[Reg]) {
        if self.gen_thread_spawn().is_none() {
            self.asm.mov_imm64(Reg::X16, u64::from(syscall));
            self.asm.svc_0x80();
            return;
        }
        // XNU's MAXLONGPATHLEN includes the final NUL. Reserve the stack
        // space in chunks that fit the AArch64 immediate form.
        const PATH_BYTES: u32 = 8192;
        const STACK_CHUNK: u32 = 2048;
        const ENAMETOOLONG: u64 = 63;
        let chunks = paths.len() as u32 * PATH_BYTES / STACK_CHUNK;
        for _ in 0..chunks {
            self.asm.sub_sp_imm(STACK_CHUNK);
        }
        let too_long = self.asm.new_label();
        let finished = self.asm.new_label();
        self.asm.add_reg_sp_imm(Reg::X8, 0);
        self.asm.mov_imm64(Reg::X11, u64::from(PATH_BYTES));
        for (index, &path) in paths.iter().enumerate() {
            if index != 0 {
                self.asm.add_reg(Reg::X8, Reg::X8, Reg::X11);
            }
            self.asm.mov_imm64(Reg::X9, 0);
            let copy = self.asm.new_label();
            let ready = self.asm.new_label();
            self.asm.bind(copy);
            self.asm.ldrb_reg_offset(Reg::X10, path, Reg::X9);
            self.asm.strb_reg_offset(Reg::X10, Reg::X8, Reg::X9);
            self.asm.branch(ready, BranchKind::CompareZero(Reg::X10));
            self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
            self.asm.cmp_reg(Reg::X9, Reg::X11);
            self.asm
                .branch(copy, BranchKind::Conditional(super::Cond::Ne));
            self.asm.branch(too_long, BranchKind::Unconditional);
            self.asm.bind(ready);
            self.asm.mov_reg(path, Reg::X8);
        }
        self.asm.mov_imm64(Reg::X16, u64::from(syscall));
        self.emit_gen_native_syscall();
        self.asm.branch(finished, BranchKind::Unconditional);
        self.asm.bind(too_long);
        self.asm.mov_imm64(Reg::X0, ENAMETOOLONG);
        self.asm.cmp_x0_zero(); // carry set, as on a failed Darwin syscall
        self.asm.bind(finished);
        for _ in 0..chunks {
            self.asm.add_sp_imm(STACK_CHUNK);
        }
    }

    /// The heap-field load under the flag: x8 = field address, x0 = the
    /// loaded word on entry and the payload address on exit.
    /// The inline fast path tests the word against this mutator's
    /// `TH_LOAD_BAD` and decodes it; only a miss calls the wrapper around
    /// `field_load` (`Assembler::emit_field_load_fast`).
    pub(super) fn emit_generational_field_load(&mut self) {
        let o = production::thread_offsets();
        let check = self
            .gen_labels()
            .verify_heap
            .then(|| self.check_trampoline_label());
        let wrapper = self.barrier_trampoline_label();
        self.asm
            .emit_field_load_fast(o.load_bad as u32, o.heap_base as u32, wrapper, check);
    }

    /// `emit_read_fd_to_string` under the flag (x0 = fd -> x0 = string).
    /// The kernel reads into a native mapping rather than a heap object --
    /// a megabyte buffer is larger than a generational page, and no managed
    /// address should reach the kernel -- then only the bytes read are
    /// copied into the result string and the mapping is released.
    pub(super) fn emit_generational_read_fd_to_string(&mut self, cap: u64, close_fd: bool) {
        let map = self.gen_labels().map;
        self.asm.push(Reg::X0); // fd
        self.asm.mov_imm64(Reg::X5, cap);
        PortableAsm::call_label(&mut self.asm, map);
        let mapped = self.asm.new_label();
        self.asm
            .branch(mapped, super::BranchKind::CompareNonZero(Reg::X0));
        self.asm
            .emit_write_rodata(super::STDERR_FD, b"klassic gc: mmap failed\n");
        self.asm.emit_exit(1);
        self.asm.bind(mapped);
        self.asm.pop(Reg::X3); // fd
        self.asm.push(Reg::X0); // buffer
        self.asm.push(Reg::X3);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.push(Reg::X0); // bytes read so far
        let read = self.asm.new_label();
        let read_done = self.asm.new_label();
        self.asm.bind(read);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, 0);
        self.asm.mov_imm64(Reg::X2, cap);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X3);
        self.asm.branch(read_done, BranchKind::CompareZero(Reg::X2));
        self.asm.ldr_imm(Reg::X0, Reg::X4, 16);
        self.asm.ldr_imm(Reg::X1, Reg::X4, 32);
        self.asm.add_reg(Reg::X1, Reg::X1, Reg::X3);
        self.asm.mov_imm64(Reg::X16, u64::from(super::SYS_READ));
        self.emit_gen_native_syscall();
        self.asm
            .emit_abort_if_syscall_failed(b"klassic: FileInput#all failed to read file\n");
        self.asm.branch(read_done, BranchKind::CompareZero(Reg::X0));
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, 0);
        self.asm.add_reg(Reg::X3, Reg::X3, Reg::X0);
        self.asm.str_imm(Reg::X3, Reg::X4, 0);
        self.asm.branch(read, BranchKind::Unconditional);
        self.asm.bind(read_done);
        self.asm.pop(Reg::X0); // bytes read
        self.asm.pop(Reg::X3); // fd
        self.asm.push(Reg::X0); // bytes read
        if close_fd {
            self.asm.mov_reg(Reg::X0, Reg::X3);
            self.asm.mov_imm64(Reg::X16, u64::from(super::SYS_CLOSE));
            self.emit_gen_native_syscall();
            self.asm
                .emit_abort_if_syscall_failed(b"klassic: FileInput#all failed to close file\n");
        }
        self.emit_gen_finish_ready();
        self.asm.pop(Reg::X2);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = result, x2 kept
        self.asm.pop(Reg::X2); // bytes read
        self.asm.pop(Reg::X6); // buffer
        self.asm.push(Reg::X6);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.pop(Reg::X0); // buffer
        self.asm.mov_imm64(Reg::X1, cap);
        self.asm.mov_imm64(Reg::X16, SYS_MUNMAP);
        self.asm.svc_0x80();
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `--gc-log`: publish/verify, then one line of runtime statistics.
    pub(super) fn emit_generational_log_report(&mut self) {
        let PortDataAddr::Bss(cell) = self.gc_gen.as_ref().expect("prepared").data.runtime else {
            unreachable!("the runtime cell lives in __bss");
        };
        self.emit_generational_verify();
        if self.gc_log_json {
            let seal = self.gen_labels().seal_cycle_events;
            PortableAsm::call_label(&mut self.asm, seal);
        }
        let summarize = self.gen_labels().summarize_old_mark;
        PortableAsm::call_label(&mut self.asm, summarize);
        let (start, end) = production::log_delimiters(self.gc_log_json);
        self.emit_generational_log_fields(
            cell,
            start,
            end,
            production::log_fields(self.gc_log_json),
        );
        if self.gc_log_json && self.gc_geometry.has_assumptions() {
            let done = self.asm.new_label();
            self.asm.load_data_address(Reg::X0, cell);
            self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
            PortableAsm::load_ptr_disp32(
                &mut self.asm,
                P::V0,
                P::V0,
                production::ASSUMPTION_COUNT_OFFSET,
            );
            self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
            self.emit_generational_log_fields(
                cell,
                production::ASSUMPTION_EVENT_START,
                end,
                production::assumption_log_fields(),
            );
            self.asm.bind(done);
        }
        if self.gc_pause_samples {
            use production::{
                PARK_SAMPLE_DURATION, PARK_SAMPLE_START, PAUSE_SAMPLE_START, PAUSE_SAMPLE_STOPPED,
                park_sample_offsets, pause_sample_offsets,
            };
            let geometry = self.gc_geometry;
            self.emit_generational_timing_samples(
                cell,
                pause_sample_offsets(&geometry),
                [PAUSE_SAMPLE_START, PAUSE_SAMPLE_STOPPED],
            );
            self.emit_generational_timing_samples(
                cell,
                park_sample_offsets(&geometry),
                [PARK_SAMPLE_START, PARK_SAMPLE_DURATION],
            );
        }
        if self.gc_log_json {
            self.emit_generational_timing_samples(
                cell,
                production::cycle_event_offsets(&self.gc_geometry),
                production::CYCLE_EVENT_FIELDS,
            );
        }
    }

    fn emit_generational_log_fields(
        &mut self,
        cell: super::DataLabel,
        start: &[u8],
        end: &[u8],
        fields: impl Iterator<Item = (String, i32, bool)>,
    ) {
        self.asm.emit_write_rodata(super::STDERR_FD, start);
        for (name, offset, invert) in fields {
            self.asm
                .emit_write_rodata(super::STDERR_FD, name.as_bytes());
            self.asm.load_data_address(Reg::X0, cell);
            self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
            PortableAsm::load_ptr_disp32(&mut self.asm, P::V0, P::V0, offset);
            if invert {
                let none = self.asm.new_label();
                self.asm.branch(none, BranchKind::CompareZero(Reg::X0));
                self.asm.mov_imm64(Reg::X1, u64::MAX);
                self.asm.eor_reg(Reg::X0, Reg::X0, Reg::X1);
                self.asm.bind(none);
            }
            self.emit_gc_stat_digits();
        }
        self.asm.emit_write_rodata(super::STDERR_FD, end);
    }

    fn emit_gc_stat_digits(&mut self) {
        self.asm.sub_sp_imm(32);
        self.asm.emit_int_digits(false);
        self.asm.add_reg_sp_imm(Reg::X2, 32);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.asm.mov_imm64(Reg::X0, super::STDERR_FD);
        self.asm.mov_imm64(Reg::X16, u64::from(super::SYS_WRITE));
        self.asm.svc_0x80();
        self.asm.add_sp_imm(32);
    }

    fn emit_generational_timing_samples<const N: usize>(
        &mut self,
        cell: super::DataLabel,
        (samples, len): (i32, i32),
        fields: [&[u8]; N],
    ) {
        use production::PAUSE_SAMPLE_END;
        let fd = super::STDERR_FD;
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.push(Reg::X19);
        self.asm.push(Reg::X20);
        self.asm.load_data_address(Reg::X19, cell);
        self.asm.ldr_imm(Reg::X19, Reg::X19, 0);
        self.asm.mov_imm64(Reg::X1, len as u64);
        self.asm.add_reg(Reg::X1, Reg::X19, Reg::X1);
        self.asm.ldr_imm(Reg::X20, Reg::X1, 0);
        self.asm.mov_imm64(Reg::X1, samples as u64);
        self.asm.add_reg(Reg::X19, Reg::X19, Reg::X1);
        self.asm.bind(next);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X20));
        for (index, prefix) in fields.into_iter().enumerate() {
            self.asm.emit_write_rodata(fd, prefix);
            self.asm.ldr_imm(Reg::X0, Reg::X19, (index * 8) as u32);
            self.emit_gc_stat_digits();
        }
        self.asm.emit_write_rodata(fd, PAUSE_SAMPLE_END);
        self.asm.add_reg_imm(Reg::X19, Reg::X19, (N * 8) as u32);
        self.asm.sub_reg_imm(Reg::X20, Reg::X20, 1);
        self.asm.branch(next, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.pop(Reg::X20);
        self.asm.pop(Reg::X19);
    }

    pub(super) fn emit_generational_verify(&mut self) {
        let verify = self.gen_labels().verify;
        PortableAsm::call_label(&mut self.asm, verify);
    }

    /// Emit the runtime, the Darwin mapping leaf and the root hook.
    pub(super) fn emit_generational_runtime(&mut self) {
        let runtime = self.gc_gen.take().expect("generational runtime prepared");
        let l = &runtime.labels;
        emit_map(&mut self.asm, l.map);
        if let Some(uncommit) = l.uncommit {
            emit_madvise(&mut self.asm, uncommit.leaf, MADV_FREE_REUSABLE, false);
            if let Some(recommit) = uncommit.recommit {
                emit_madvise(&mut self.asm, recommit, MADV_FREE_REUSE, true);
            }
        }
        if let Some(hooks) = l.worker_hooks() {
            emit_worker_spawn(&mut self.asm, hooks.spawn, l.worker_entry().unwrap(), 0);
            emit_worker_spawn(
                &mut self.asm,
                hooks.spawn_reclaimer,
                l.reclaim_worker_entry().unwrap(),
                0,
            );
            if let Some(spawn) = hooks.spawn_scanner {
                emit_worker_spawn(&mut self.asm, spawn, l.scanner_entry().unwrap(), 4);
            }
            if let Some(spawn) = hooks.spawn_mark_extra {
                emit_worker_spawn(&mut self.asm, spawn, l.mark_extra_entry().unwrap(), 5);
            }
            emit_worker_wait(&mut self.asm, hooks);
        }
        for (legacy, inner) in runtime.wrapped {
            emit_keep_registers(&mut self.asm, legacy, inner);
        }
        if let Some(threads) = runtime.mutators {
            mutators::emit_protocol(&mut self.asm, threads, l, runtime.data.runtime);
            mutators::emit_spawn(&mut self.asm, threads, l, runtime.data.runtime);
            mutators::emit_heap_write(&mut self.asm, threads, l);
        }
        emit_root_hook(&mut self.asm, l);
        let mut flags = FlagAsm(&mut self.asm);
        production::emit(
            &mut flags,
            l,
            &runtime.data,
            super::STDERR_FD,
            self.gc_stress,
            self.gc_pre_touch,
        );
        self.gc_gen = Some(runtime);
    }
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
    asm.bind(hooks.park);
    asm.atomic_load_acquire(P::V0, P::V7);
    asm.cmp_reg(Reg::X0, Reg::X4);
    let ready = asm.new_label();
    asm.branch(ready, BranchKind::Conditional(Cond::Ne));
    asm.push_frame_record();
    asm.mov_imm64(Reg::X0, 1000);
    asm.call_import(ImportSymbol::Usleep);
    asm.pop_frame_record();
    asm.bind(ready);
    asm.ret();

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

/// `entry`: call `target` keeping x1-x12 (x0 carries the result, or is
/// kept by the target).
fn emit_keep_registers(asm: &mut Assembler, entry: Label, target: Label) {
    const KEPT: [Reg; 12] = [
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
    ];
    asm.bind(entry);
    asm.push_frame_record();
    for reg in KEPT {
        asm.push(reg);
    }
    asm.branch(target, super::BranchKind::Link);
    for reg in KEPT.into_iter().rev() {
        asm.pop(reg);
    }
    asm.pop_frame_record();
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
    asm.mov_imm64(Reg::X16, u64::from(super::SYS_MMAP));
    asm.svc_0x80();
    asm.branch(ok, super::BranchKind::Conditional(super::Cond::Cc));
    asm.mov_imm64(Reg::X0, 0);
    asm.bind(ok);
    asm.pop(Reg::X3);
    asm.ret();
}

const SYS_MADVISE: u64 = 75;
/// Darwin `MADV_FREE_REUSABLE` / `MADV_FREE_REUSE`: release the pages from
/// the process footprint, and account them again before reuse.
const MADV_FREE_REUSABLE: u64 = 7;
const MADV_FREE_REUSE: u64 = 8;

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
    asm.mov_imm64(Reg::X16, SYS_MADVISE);
    asm.svc_0x80();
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

/// `literals`: the Mach-O backend has no literal root cells and no raw
/// shadow slots (every root is a RootCell, scanned concurrently), so the
/// pause hook returns at once.
fn emit_root_hook(asm: &mut Assembler, l: &Labels<Label>) {
    asm.bind_text_label(l.literals);
    PortableAsm::ret(asm);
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
    fn load_ptr_disp32(&mut self, dst: P, base: P, disp: i32) {
        self.0.load_ptr_disp32(dst, base, disp);
        // The shared collector originally relied on x86 load/store ordering.
        // Order its ordinary qword reads too, including forwarding words and
        // worker control fields. Stronger fences also keep plain accesses to
        // interior fields valid when their addresses are unaligned.
        self.0.atomic_fence();
    }
    fn store_ptr_disp32(&mut self, base: P, disp: i32, src: P) {
        self.0.atomic_fence();
        self.0.store_ptr_disp32(base, disp, src);
    }
    fn store_byte(&mut self, base: P, disp: i32, src: P) {
        self.0.store_byte(base, disp, src);
    }
    fn store_private_word(&mut self, base: P, disp: i32, src: P) {
        self.0.store_ptr_disp32(base, disp, src);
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
    fn plat_read_monotonic_ns(&mut self) {
        self.0.plat_read_monotonic_ns();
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
        emit_collection, emit_full_collection, emit_is_old, emit_object_identity, emit_settle,
        emit_weak_chunk_boundary, harness_labels,
    };

    let mut emitter = Emitter {
        box_mutable_captures: true,
        ..Emitter::default()
    };
    emitter.prepare_generational();
    emitter.emit_generational_startup();
    let runtime = emitter.gc_gen.as_ref().unwrap();
    let threads = runtime.mutators.unwrap();
    let labels = harness_labels(&runtime.labels);
    let PortDataAddr::Bss(runtime) = runtime.data.runtime else {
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
    emit_object_identity(&mut FlagAsm(a));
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
    emit_object_identity(&mut FlagAsm(a));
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
    emit_object_identity(&mut FlagAsm(a));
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
    emitter.asm.finish();
    let a = emitter.asm;
    let image = crate::macho::write_executable(
        a.code,
        a.rodata,
        &a.fixups,
        "klassic-pthread-attach",
        a.bss_len as u64,
        &a.imports,
    );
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
