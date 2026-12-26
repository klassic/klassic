//! An executable made of the x86-64 run-time system and one hand-written
//! routine in place of a compiled program.

use crate::{GcTestProgram, ObjectFile, Reg, X64Runtime, gc_codegen};

impl X64Runtime {
    /// Start the run-time system as a program does, run `test`, and exit.
    /// With `threads`, the routine may start mutator threads.
    pub(super) fn assemble_test_program(
        mut self,
        test: GcTestProgram,
        threads: bool,
    ) -> ObjectFile {
        self.gc_generational = true;
        self.can_spawn_mutators = threads;
        self.gc_test = Some(test);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_init);
        }
        self.emit_store_command_line_state();
        self.prepare_generational_runtime();
        self.emit_start_generational_runtime();
        self.emit_initialize_stack_floor();
        (test.body)(&mut self, test.arg);
        if let Some(runtime) = self.gc_gen.take() {
            let options = self.gc_options;
            gc_codegen::production::emit_exit_report(
                &mut self,
                &runtime.labels,
                &runtime.data,
                &options,
            );
            self.gc_gen = Some(runtime);
        }
        self.emit_exit_code(0);
        self.emit_stack_overflow_abort_runtime();
        self.emit_print_i64_runtime();
        self.emit_generational_runtime();
        self.emit_windows_runtime();
        self.asm.finish()
    }

    pub(super) fn emit_gc_store_pointer_call(&mut self) {
        let fast = self.store_fast();
        let routine = self.asm.create_text_label();
        let behind = self.asm.create_text_label();
        self.asm.call_label(routine);
        self.asm.jmp_label(behind);
        self.asm.bind_text_label(routine);
        self.asm.emit_field_store_fast(&fast);
        self.asm.bind_text_label(behind);
    }

    pub(super) fn emit_mutator_poll(&mut self) {
        if let Some(hooks) = self.gc_gen.as_ref().and_then(|r| r.labels.mutators) {
            self.asm.call_label(hooks.poll);
        }
    }
}
