//! The generator's side of the generational collector: what a call site does
//! around allocations, heap fields, roots and calls that may sleep. The
//! routines themselves are shared (`gc_codegen::production`) and the leaves
//! underneath them belong to the machine.
//!
//! Heap-reference parameters, local declarations, captured arguments of
//! returned lambdas, and every temporary the code generator roots (frame
//! slots of match, foreach, fold and inline-call helpers, machine-stack
//! operands, string-routine scratch slots, a blocked write's buffer) use the
//! shared RootCell barriers and each mutator's concurrent root scan. Spawned
//! mutators copy the frame's cells into private cells. No pause does work
//! proportional to stack depth.
//! Heap fields use the shared load and store barriers.
use super::Emitter;
use crate::gc_codegen::production::{self, Labels};
use crate::machine::*;
use crate::portable_asm::PortableAsm;

/// The collector and the wrappers around it, present under the flag.
pub(super) struct GenRuntime<M: Machine> {
    pub(super) collector: Collector<M>,
    /// (legacy label every call site uses, generational routine) pairs:
    /// call sites rely on the legacy routines keeping x1-x12, which the
    /// generational ones do not promise, so a wrapper keeps them.
    wrapped: [(Label, Label); 2],
}

impl<M: Machine> Emitter<M> {
    /// Create the labels and data. `alloc` and `field_store` are the
    /// legacy labels every call site already uses.
    pub(super) fn prepare_generational(&mut self) {
        let legacy = [self.gc_alloc_entry_label(), self.gc_store_pointer_entry()];
        let options = self.gc_options;
        let asm = &mut self.asm;
        let inner = [asm.new_label(), asm.new_label()];
        let entries = CollectorEntries {
            alloc: inner[0],
            field_store: inner[1],
        };
        let collector = asm.prepare_collector(entries, self.has_threads, &options);
        let wrapped = [0, 1].map(|i| (legacy[i], inner[i]));
        self.gc_gen = Some(GenRuntime { collector, wrapped });
    }

    /// Startup under the flag. Roots live in RootCells, so no shadow stack
    /// is mapped.
    pub(super) fn emit_generational_startup(&mut self) {
        let runtime = self.gc_gen.as_ref().expect("generational runtime prepared");
        self.asm.start_collector(&runtime.collector);
    }

    pub(super) fn gen_labels(&self) -> &Labels<Label> {
        &self
            .gc_gen
            .as_ref()
            .expect("generational runtime prepared")
            .collector
            .labels
    }

    /// The thread routines, when the program can start threads.
    pub(super) fn thread_routines(&self) -> Option<ThreadRoutines> {
        self.gc_gen.as_ref()?.collector.threads
    }

    pub(super) fn gen_thread_spawn(&self) -> Option<Label> {
        self.thread_routines().map(|threads| threads.spawn)
    }

    pub(super) fn emit_gen_thread_join(&mut self) {
        if let Some(threads) = self.thread_routines() {
            self.asm.branch(threads.join, BranchKind::Link);
        }
    }

    pub(super) fn emit_gen_mutator_poll(&mut self) {
        if let Some(threads) = self.thread_routines() {
            self.asm.save_link();
            self.asm.branch(threads.hooks.poll, BranchKind::Link);
            self.asm.restore_link();
        }
    }

    pub(super) fn emit_gen_sleep_step(&mut self) {
        if self.gen_thread_spawn().is_some() {
            self.asm.mov_imm64(Reg::X0, 1000);
            self.emit_native_call(NativeCall::Sleep);
        }
    }

    pub(super) fn emit_gen_finish_ready(&mut self) {
        if self.gc_gen.is_some() {
            let finish = self.gen_labels().finish_ready;
            self.asm.save_link();
            self.asm.branch(finish, BranchKind::Link);
            self.asm.restore_link();
        }
    }

    pub(super) fn emit_gen_string_write(&mut self, fd: Reg) -> bool {
        let Some(threads) = self.thread_routines() else {
            return false;
        };
        self.asm.mov_reg(Reg::X1, fd);
        self.asm.save_link();
        self.asm.branch(threads.heap_write, BranchKind::Link);
        self.asm.restore_link();
        true
    }

    /// An OS call whose arguments and live temporary values are native or
    /// rooted, so other threads may collect while it blocks.
    pub(super) fn emit_os_call(&mut self, call: OsCall) {
        self.asm.os_select(call);
        if let Some(threads) = self.thread_routines() {
            self.asm.save_link();
            self.asm.branch(threads.block, BranchKind::Link);
            self.asm.os_trap();
            self.asm.push_flags();
            self.asm.branch(threads.unblock, BranchKind::Link);
            self.asm.pop_flags();
            self.asm.restore_link();
        } else {
            self.asm.os_trap();
        }
    }

    /// A native call with stack-backed arguments may run while the
    /// mutator is outside the managed heap.
    pub(super) fn emit_native_call(&mut self, call: NativeCall) {
        self.asm.save_link();
        let threads = self.thread_routines();
        if let Some(threads) = threads {
            self.asm.branch(threads.block, BranchKind::Link);
        }
        self.asm.native_call(call);
        if let Some(threads) = threads {
            self.asm.branch(threads.unblock, BranchKind::Link);
        }
        self.asm.restore_link();
    }

    /// File operations can sleep. Copy their pathname arguments out of
    /// the managed heap before publishing the blocked state.
    pub(super) fn emit_path_call(&mut self, call: OsCall, paths: &[Reg]) {
        if self.gen_thread_spawn().is_none() {
            self.asm.os_call(call);
            return;
        }
        // Reserve the stack space in chunks that fit an AArch64 immediate.
        const STACK_CHUNK: u32 = 2048;
        let chunks = paths.len() as u32 * M::PATH_BYTES / STACK_CHUNK;
        for _ in 0..chunks {
            self.asm.sub_sp_imm(STACK_CHUNK);
        }
        let too_long = self.asm.new_label();
        let finished = self.asm.new_label();
        self.asm.add_reg_sp_imm(Reg::X8, 0);
        self.asm.mov_imm64(Reg::X11, u64::from(M::PATH_BYTES));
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
            self.asm.branch(copy, BranchKind::Conditional(Cond::Ne));
            self.asm.branch(too_long, BranchKind::Unconditional);
            self.asm.bind(ready);
            self.asm.mov_reg(path, Reg::X8);
        }
        self.emit_os_call(call);
        self.asm.branch(finished, BranchKind::Unconditional);
        self.asm.bind(too_long);
        self.asm.os_fail_path_too_long();
        self.asm.bind(finished);
        for _ in 0..chunks {
            self.asm.add_sp_imm(STACK_CHUNK);
        }
    }

    /// The heap-field load under the flag: x8 = field address, x0 = the
    /// payload address on exit.
    /// The inline fast path tests the word against this mutator's
    /// `TH_LOAD_BAD` and decodes it; only a miss calls the wrapper around
    /// `field_load`.
    pub(super) fn emit_generational_field_load(&mut self) {
        let check = self
            .gen_labels()
            .verify_heap
            .then(|| self.check_trampoline_label());
        let wrapper = self.barrier_trampoline_label();
        self.asm.emit_heap_field_load(wrapper, check);
    }

    /// `emit_read_fd_to_string` under the flag (x0 = fd -> x0 = string).
    /// The kernel reads into a native mapping rather than a heap object --
    /// a megabyte buffer is larger than a generational page, and no managed
    /// address should reach the kernel -- which doubles whenever it is full.
    /// Then only the bytes read are copied into the result string and the
    /// mapping is released.
    pub(super) fn emit_generational_read_fd_to_string(&mut self, first_cap: u64, close_fd: bool) {
        // Offsets from sp while reading.
        const DONE: u32 = 0;
        const FD: u32 = 16;
        const BUFFER: u32 = 32;
        const CAP: u32 = 48;
        const OLD_BUFFER: u32 = 64;
        self.asm.push(Reg::X0); // old buffer; only its place matters now
        self.asm.mov_imm64(Reg::X1, first_cap);
        self.asm.push(Reg::X1); // cap
        self.asm.push(Reg::X0); // buffer
        self.asm.push(Reg::X0); // fd
        self.asm.mov_imm64(Reg::X1, 0);
        self.asm.push(Reg::X1); // bytes read so far
        self.emit_map_read_buffer(CAP, BUFFER);
        let read = self.asm.new_label();
        let full = self.asm.new_label();
        let read_done = self.asm.new_label();
        self.asm.bind(read);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, DONE);
        self.asm.ldr_imm(Reg::X2, Reg::X4, CAP);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X3);
        self.asm.branch(full, BranchKind::CompareZero(Reg::X2));
        self.asm.ldr_imm(Reg::X0, Reg::X4, FD);
        self.asm.ldr_imm(Reg::X1, Reg::X4, BUFFER);
        self.asm.add_reg(Reg::X1, Reg::X1, Reg::X3);
        self.emit_os_call(OsCall::Read);
        self.emit_abort_after("failed to read file", |emitter| {
            if close_fd {
                emitter.asm.add_reg_sp_imm(Reg::X4, 0);
                emitter.asm.ldr_imm(Reg::X0, Reg::X4, FD);
                emitter.emit_os_call(OsCall::Close);
            }
            emitter.asm.add_reg_sp_imm(Reg::X4, 0);
            emitter.asm.ldr_imm(Reg::X0, Reg::X4, BUFFER);
            emitter.asm.ldr_imm(Reg::X1, Reg::X4, CAP);
            emitter.asm.os_call(OsCall::Unmap);
        });
        self.asm.branch(read_done, BranchKind::CompareZero(Reg::X0));
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, DONE);
        self.asm.add_reg(Reg::X3, Reg::X3, Reg::X0);
        self.asm.str_imm(Reg::X3, Reg::X4, DONE);
        self.asm.branch(read, BranchKind::Unconditional);

        self.asm.bind(full);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X0, Reg::X4, BUFFER);
        self.asm.str_imm(Reg::X0, Reg::X4, OLD_BUFFER);
        self.asm.ldr_imm(Reg::X0, Reg::X4, CAP);
        self.asm.lsl_imm(Reg::X0, Reg::X0, 1);
        self.asm.str_imm(Reg::X0, Reg::X4, CAP);
        self.emit_map_read_buffer(CAP, BUFFER);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, DONE);
        self.asm.ldr_imm(Reg::X6, Reg::X4, OLD_BUFFER);
        self.asm.ldr_imm(Reg::X7, Reg::X4, BUFFER);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X0, Reg::X4, OLD_BUFFER);
        self.asm.ldr_imm(Reg::X1, Reg::X4, DONE); // it was full
        self.asm.os_call(OsCall::Unmap);
        self.asm.branch(read, BranchKind::Unconditional);

        self.asm.bind(read_done);
        if close_fd {
            self.asm.add_reg_sp_imm(Reg::X4, 0);
            self.asm.ldr_imm(Reg::X0, Reg::X4, FD);
            self.emit_os_call(OsCall::Close);
            self.emit_abort_if_os_failed("failed to close file");
        }
        self.emit_gen_finish_ready();
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, DONE);
        self.emit_alloc_raw_string(Reg::X2); // x5 = result
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, DONE);
        self.asm.ldr_imm(Reg::X6, Reg::X4, BUFFER);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X0, Reg::X4, BUFFER);
        self.asm.ldr_imm(Reg::X1, Reg::X4, CAP);
        self.asm.push(Reg::X5);
        self.asm.os_call(OsCall::Unmap);
        self.asm.pop(Reg::X0);
        self.asm.add_sp_imm(OLD_BUFFER + 16);
    }

    /// Map as many bytes as the stack slot at `cap` says and put the address
    /// in the slot at `buffer`.
    fn emit_map_read_buffer(&mut self, cap: u32, buffer: u32) {
        let map = self.gen_labels().map;
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X5, Reg::X4, cap);
        self.asm.shared().call_label(map);
        let mapped = self.asm.new_label();
        self.asm.branch(mapped, BranchKind::CompareNonZero(Reg::X0));
        self.asm
            .emit_write_rodata(STDERR_FD, b"klassic gc: mmap failed\n");
        self.asm.emit_exit(1);
        self.asm.bind(mapped);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.str_imm(Reg::X0, Reg::X4, buffer);
    }

    /// Verification and statistics before a normal exit, as the flags ask.
    pub(super) fn emit_generational_exit_report(&mut self) {
        let runtime = self.gc_gen.as_ref().expect("generational runtime prepared");
        production::emit_exit_report(
            self.asm.shared(),
            &runtime.collector.labels,
            &runtime.collector.data,
            &self.gc_options,
        );
    }

    /// Emit the runtime, the machine's leaves and the root hook.
    pub(super) fn emit_generational_runtime(&mut self) {
        let runtime = self.gc_gen.take().expect("generational runtime prepared");
        let trampolines = [self.alloc_trampoline_label(), self.store_trampoline_label()];
        let allocates = trampolines[0];
        for ((legacy, inner), trampoline) in runtime.wrapped.into_iter().zip(trampolines) {
            self.asm.bind(trampoline);
            let counted = self.profile.as_ref();
            let counted = counted.filter(|_| trampoline == allocates);
            // The wrapper of `alloc`, which the call sites reach first.
            let mut legacy = legacy;
            if trampoline == allocates
                && counted.is_none()
                && !self.has_threads
                && !self.gc_options.stress
            {
                let slow = self.asm.new_label();
                self.asm.bind(legacy);
                production::emit_in_window(
                    self.asm.shared(),
                    &runtime.collector.labels,
                    runtime.collector.data.runtime,
                    slow,
                );
                legacy = slow;
            }
            emit_keep_registers(&mut self.asm, legacy, inner, |asm| {
                if let Some(profile) = counted {
                    Self::emit_count_allocation(asm, profile);
                }
            });
        }
        self.asm
            .emit_collector(&runtime.collector, &self.gc_options);
        self.gc_gen = Some(runtime);
    }
}

/// `entry`: call `target` keeping x1-x12 (x0 carries the result, or is
/// kept by the target), after what `before` emits.
fn emit_keep_registers<M: Machine>(
    asm: &mut M,
    entry: Label,
    target: Label,
    before: impl FnOnce(&mut M),
) {
    const KEPT: [Reg; 9] = [
        Reg::X1,
        Reg::X2,
        Reg::X3,
        Reg::X4,
        Reg::X5,
        Reg::X6,
        Reg::X7,
        Reg::X8,
        Reg::X9,
    ];
    asm.bind(entry);
    asm.push_frame_record();
    asm.push_group(&KEPT);
    asm.push_group(M::ATOMIC_TEMPORARIES);
    before(asm);
    asm.branch(target, BranchKind::Link);
    asm.pop_group(M::ATOMIC_TEMPORARIES);
    asm.pop_group(&KEPT);
    asm.pop_frame_record();
    asm.ret();
}
