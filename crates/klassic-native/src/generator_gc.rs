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
//! mutators copy the frame's cells into private cells. No raw shadow slot is
//! left, so the `literals` hook has nothing to visit and no pause does work
//! proportional to stack depth.
//! Heap fields use the shared load and store barriers.
use super::Emitter;
use crate::gc_codegen::production::{self, Data, Labels};
use crate::machine::*;
use crate::portable_asm::PortableAsm;

/// The generational routines' labels and data, present under the flag.
pub(super) struct GenRuntime<M: Machine> {
    pub(super) labels: Labels<Label>,
    pub(super) data: Data<PortDataAddr>,
    /// The thread routines, when the program can start threads.
    pub(super) mutators: Option<M::Mutators>,
    /// (legacy label every call site uses, generational routine) pairs:
    /// call sites rely on the legacy routines keeping x1-x12, which the
    /// generational ones do not promise, so a wrapper keeps them.
    wrapped: [(Label, Label); 3],
}

impl<M: Machine> Emitter<M> {
    /// Create the labels and data. `alloc`, `field_store`, `deep_equal` are
    /// the legacy labels every call site already uses.
    pub(super) fn prepare_generational(&mut self) {
        let legacy = [
            self.gc_alloc_entry_label(),
            self.gc_store_pointer_entry(),
            self.gc_deep_equal_label(),
        ];
        let options = self.gc_options;
        let asm = &mut self.asm;
        let inner = [asm.new_label(), asm.new_label(), asm.new_label()];
        let mutators = self.box_mutable_captures.then(|| asm.create_mutators());
        let host = production::Host {
            alloc: inner[0],
            field_store: inner[1],
            deep_equal: inner[2],
            mutators: mutators
                .as_ref()
                .map(|mutators| M::thread_routines(mutators).hooks),
            separate_parks: M::SEPARATE_PARKS,
            recommit: M::RECOMMIT,
        };
        let runtime = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let (labels, data) = production::prepare(asm.shared(), &options, host, runtime);
        let wrapped = [0, 1, 2].map(|i| (legacy[i], inner[i]));
        self.gc_gen = Some(GenRuntime {
            labels,
            data,
            mutators,
            wrapped,
        });
    }

    /// Startup under the flag: map the runtime and find the main mutator's
    /// record. Roots live in RootCells, so no shadow stack is mapped.
    pub(super) fn emit_generational_startup(&mut self) {
        let startup = self.gen_labels().startup;
        self.asm.shared().call_label(startup);
        let runtime = self.gc_gen.as_ref().expect("generational runtime prepared");
        let PortDataAddr::Bss(cell) = runtime.data.runtime else {
            unreachable!("generational runtime pointer lives in a writable cell");
        };
        self.asm.enter_main_mutator(runtime.mutators.as_ref(), cell);
    }

    pub(super) fn gen_labels(&self) -> &Labels<Label> {
        &self
            .gc_gen
            .as_ref()
            .expect("generational runtime prepared")
            .labels
    }

    /// The thread routines, when the program can start threads.
    fn thread_routines(&self) -> Option<ThreadRoutines> {
        let runtime = self.gc_gen.as_ref()?;
        runtime.mutators.as_ref().map(M::thread_routines)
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
    /// loaded word on entry and the payload address on exit.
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
    /// address should reach the kernel -- then only the bytes read are
    /// copied into the result string and the mapping is released.
    pub(super) fn emit_generational_read_fd_to_string(&mut self, cap: u64, close_fd: bool) {
        let map = self.gen_labels().map;
        self.asm.push(Reg::X0); // fd
        self.asm.mov_imm64(Reg::X5, cap);
        self.asm.shared().call_label(map);
        let mapped = self.asm.new_label();
        self.asm.branch(mapped, BranchKind::CompareNonZero(Reg::X0));
        self.asm
            .emit_write_rodata(STDERR_FD, b"klassic gc: mmap failed\n");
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
        self.emit_os_call(OsCall::Read);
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
            self.emit_os_call(OsCall::Close);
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
        self.asm.os_call(OsCall::Unmap);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// Verification and statistics before a normal exit, as the flags ask.
    pub(super) fn emit_generational_exit_report(&mut self) {
        let runtime = self.gc_gen.as_ref().expect("generational runtime prepared");
        production::emit_exit_report(
            self.asm.shared(),
            &runtime.labels,
            &runtime.data,
            &self.gc_options,
        );
    }

    /// Emit the runtime, the machine's leaves and the root hook.
    pub(super) fn emit_generational_runtime(&mut self) {
        let runtime = self.gc_gen.take().expect("generational runtime prepared");
        let l = &runtime.labels;
        self.asm.emit_collector_leaves(l);
        for (legacy, inner) in runtime.wrapped {
            emit_keep_registers(&mut self.asm, legacy, inner);
        }
        if let Some(mutators) = runtime.mutators {
            self.asm
                .emit_thread_routines(mutators, l, runtime.data.runtime);
        }
        // Every root is a RootCell, so the hook for raw slots visits nothing.
        self.asm.shared().bind_text_label(l.literals);
        self.asm.shared().ret();
        self.asm.emit_collector(l, &runtime.data, &self.gc_options);
        self.gc_gen = Some(runtime);
    }
}

/// `entry`: call `target` keeping x1-x12 (x0 carries the result, or is
/// kept by the target).
fn emit_keep_registers(asm: &mut impl Machine, entry: Label, target: Label) {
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
    asm.branch(target, BranchKind::Link);
    for reg in KEPT.into_iter().rev() {
        asm.pop(reg);
    }
    asm.pop_frame_record();
    asm.ret();
}
