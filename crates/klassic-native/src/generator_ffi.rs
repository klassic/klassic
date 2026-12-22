//! Calls into C libraries, and what those libraries call back.
//!
//! `extern "library" def ...` is a function whose body is
//! `__extern(library, symbol, signature, parameters...)`. Numbers pass as
//! they are; a `String` argument is copied out of the managed heap, with a
//! zero byte after it, into one buffer that the next foreign call reuses, so
//! a library must copy what it wants to keep. A collection may run while the
//! foreign function does.
//!
//! A library never calls Klassic code. The callbacks here only add their
//! arguments to a queue that the program reads when the foreign call that ran
//! them has returned, so no handler runs inside a library and no collector
//! has to know about C frames.
//!
//! Foreign functions may be called from the main thread only: the buffer and
//! the queue are one each, and so is what most user interface libraries
//! require.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::{Emitter, ValueType, unsupported};
use crate::machine::{
    Address, BranchKind, Cond, EVENT_QUEUE_CELLS, ForeignArg, ForeignFunction, Label, Machine, Reg,
};
use crate::portable_asm::{self, PortableAsm};

/// The buffer that holds the `String` arguments of one call.
const TEXT_CELLS: usize = 16 * 1024;
const TEXT_BYTES: u32 = 8 * TEXT_CELLS as u32;

/// What the program's foreign calls share, made when first used.
pub(super) struct ForeignState<M: Machine> {
    text: Option<Address<M>>,
    events: Option<Address<M>>,
    /// The main thread's record, when the program can start others.
    pub(super) main_record: Option<Address<M>>,
    callbacks: Vec<(Label, Callback<M>)>,
}

impl<M: Machine> Default for ForeignState<M> {
    fn default() -> Self {
        Self {
            text: None,
            events: None,
            main_record: None,
            callbacks: Vec::new(),
        }
    }
}

enum Callback<M: Machine> {
    Event {
        result: u64,
    },
    Message {
        fallback: Address<M>,
        messages: Vec<u32>,
    },
}

/// The type a `__extern` signature names after its `>`.
pub(super) fn extern_result_type(signature: &str) -> ValueType {
    match signature.rsplit('>').next() {
        Some("d") => ValueType::Double,
        Some("s") => ValueType::Str,
        Some("v") => ValueType::Unit,
        _ => ValueType::Int,
    }
}

impl<M: Machine> Emitter<M> {
    /// Remember which thread may call foreign functions.
    pub(super) fn emit_note_main_thread(&mut self) {
        if !self.box_mutable_captures {
            return; // no `thread` anywhere
        }
        let cell = self.asm.reserve_cells(1);
        self.foreign.main_record = Some(cell);
        self.asm.mutator_field_address(Reg::X0, 0);
        self.load_cell_address(Reg::X1, cell);
        self.asm.str_imm(Reg::X0, Reg::X1, 0);
    }

    /// `reg` = the address of `cell`; `reg` is `X0` or `X1`.
    fn load_cell_address(&mut self, reg: Reg, cell: Address<M>) {
        let shared = match reg {
            Reg::X0 => portable_asm::Reg::V0,
            Reg::X1 => portable_asm::Reg::V1,
            other => unreachable!("no address is loaded into {other:?}"),
        };
        self.asm.shared().mov_data_addr(shared, cell);
    }

    fn text_buffer(&mut self) -> Address<M> {
        match self.foreign.text {
            Some(cell) => cell,
            None => *self.foreign.text.insert(self.asm.reserve_cells(TEXT_CELLS)),
        }
    }

    fn event_queue(&mut self) -> Address<M> {
        match self.foreign.events {
            Some(cell) => cell,
            None => *self
                .foreign
                .events
                .insert(self.asm.reserve_cells(EVENT_QUEUE_CELLS)),
        }
    }

    /// The builtins of this module.
    pub(super) fn foreign_builtin(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let ty = match (name, arguments) {
            (
                "__extern",
                [
                    Expr::String { value: library, .. },
                    Expr::String { value: symbol, .. },
                    Expr::String {
                        value: signature, ..
                    },
                    parameters @ ..,
                ],
            ) => self.emit_extern(library, symbol, signature, parameters, span)?,
            ("__peekByte" | "__peekWord", [address]) => {
                self.integer(address)?;
                if name == "__peekByte" {
                    self.asm.ldrb(Reg::X0, Reg::X0);
                } else {
                    self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                }
                ValueType::Int
            }
            ("__pokeByte" | "__pokeWord", [address, value]) => {
                self.integer(address)?;
                self.asm.push(Reg::X0);
                self.integer(value)?;
                self.asm.pop(Reg::X1);
                if name == "__pokeByte" {
                    self.asm.mov_imm64(Reg::X2, 0);
                    self.asm.strb_reg_offset(Reg::X0, Reg::X1, Reg::X2);
                } else {
                    self.asm.str_imm(Reg::X0, Reg::X1, 0);
                }
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__stringAt", [address]) => {
                self.integer(address)?;
                self.emit_string_at();
                ValueType::Str
            }
            ("__eventQueue", []) => {
                let queue = self.event_queue();
                self.load_cell_address(Reg::X0, queue);
                ValueType::Int
            }
            ("__eventCallback", [Expr::Int { value: result, .. }]) => {
                self.event_queue();
                let label = self.asm.new_label();
                let result = *result as u64;
                self.foreign
                    .callbacks
                    .push((label, Callback::Event { result }));
                self.asm.branch(label, BranchKind::FarAddress(Reg::X0));
                ValueType::Int
            }
            ("__messageCallback", [fallback, messages @ ..]) => {
                let mut numbers = Vec::new();
                for message in messages {
                    let Expr::Int { value, .. } = message else {
                        return Err(unsupported(
                            message.span(),
                            "a message that is not a literal",
                        ));
                    };
                    if *value >= 0 {
                        numbers.push(*value as u32);
                    }
                }
                self.event_queue();
                let cell = self.asm.reserve_cells(1);
                self.integer(fallback)?;
                self.load_cell_address(Reg::X1, cell);
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                let label = self.asm.new_label();
                let callback = Callback::Message {
                    fallback: cell,
                    messages: numbers,
                };
                self.foreign.callbacks.push((label, callback));
                self.asm.branch(label, BranchKind::FarAddress(Reg::X0));
                ValueType::Int
            }
            _ => return Ok(None),
        };
        Ok(Some(ty))
    }

    pub(super) fn integer(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        if self.present_expression(expr)? != ValueType::Int {
            return Err(unsupported(
                expr.span(),
                "this value as an address or number",
            ));
        }
        Ok(())
    }

    fn emit_extern(
        &mut self,
        library: &str,
        symbol: &str,
        signature: &str,
        parameters: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        if !self.asm.calls_libraries() {
            return Err(unsupported(span, "`extern` on Linux on arm64"));
        }
        let (kinds, _) = signature.split_once('>').unwrap_or((signature, ""));
        if kinds.len() != parameters.len() {
            return Err(unsupported(span, "this foreign function"));
        }
        let mark = self.open_temp_roots();
        // All arguments first: one of them may make a foreign call itself.
        let mut slots = Vec::with_capacity(parameters.len());
        for (kind, parameter) in kinds.chars().zip(parameters) {
            let fits = match kind {
                's' => matches!(
                    self.expression(parameter)?,
                    ValueType::Str | ValueType::Null
                ),
                'd' => self.present_expression(parameter)? == ValueType::Double,
                _ => self.present_expression(parameter)? == ValueType::Int,
            };
            if !fits {
                return Err(unsupported(parameter.span(), "this foreign argument"));
            }
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            if kind == 's' {
                self.emit_root_frame_slot(slot);
            }
            slots.push((kind, slot));
        }
        if let Some(cell) = self.foreign.main_record {
            self.asm.mutator_field_address(Reg::X0, 0);
            self.load_cell_address(Reg::X1, cell);
            self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            let main = self.asm.new_label();
            self.asm.branch(main, BranchKind::Conditional(Cond::Eq));
            self.emit_runtime_error("a foreign function can be called from the main thread only");
            self.asm.bind(main);
        }
        let used = self.reserve_locals(8);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, used);
        let threads = self.thread_routines();
        self.asm.save_link();
        for &(kind, slot) in &slots {
            self.load_slot(Reg::X0, slot);
            if kind == 's' {
                self.emit_text_argument(used);
            }
            self.asm.push(Reg::X0);
        }
        let arguments: Vec<ForeignArg> = slots
            .iter()
            .map(|&(kind, _)| match kind {
                'd' => ForeignArg::Double,
                _ => ForeignArg::Word,
            })
            .collect();
        if let Some(threads) = threads {
            self.asm.branch(threads.block, BranchKind::Link);
        }
        self.asm.foreign_call(&ForeignFunction {
            library,
            symbol,
            arguments: &arguments,
        });
        match signature.rsplit('>').next() {
            // A C `int` is 32 bits; the rest of the register is anything.
            Some("i") => self.asm.sxtw_reg(Reg::X0, Reg::X0),
            Some("d") => self.asm.fmov_x_from_d(Reg::X0, 0),
            Some("v") => self.asm.mov_imm64(Reg::X0, 0),
            _ => {}
        }
        for _ in 0..arguments.len() {
            self.asm.add_sp_imm(16);
        }
        if let Some(threads) = threads {
            self.asm.push(Reg::X0);
            self.asm.branch(threads.unblock, BranchKind::Link);
            self.asm.pop(Reg::X0);
        }
        self.asm.restore_link();
        let result = extern_result_type(signature);
        if result == ValueType::Str {
            self.emit_string_at();
        }
        self.close_temp_roots(mark);
        Ok(result)
    }

    /// Replace the string object in x0 (or null) by the address of a copy of
    /// its bytes with a zero after them. The slot at `used` counts how much
    /// of the buffer this call's arguments have taken.
    fn emit_text_argument(&mut self, used: u32) {
        let done = self.asm.new_label();
        let fits = self.asm.new_label();
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        let buffer = self.text_buffer();
        self.load_cell_address(Reg::X1, buffer);
        self.load_slot(Reg::X3, used);
        self.asm.add_reg(Reg::X7, Reg::X1, Reg::X3);
        self.asm.add_reg(Reg::X3, Reg::X3, Reg::X2);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.mov_imm64(Reg::X1, u64::from(TEXT_BYTES));
        self.asm.cmp_reg(Reg::X3, Reg::X1);
        self.asm.branch(fits, BranchKind::Conditional(Cond::Ls));
        self.emit_runtime_error("the strings given to a foreign function are too long");
        self.asm.bind(fits);
        self.store_slot(Reg::X3, used);
        self.asm.mov_reg(Reg::X0, Reg::X7);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_imm64(Reg::X3, 0);
        self.asm.strb_post_increment(Reg::X3, Reg::X7);
        self.asm.bind(done);
    }

    /// The C string at x0 as a `String`; empty for a null pointer.
    fn emit_string_at(&mut self) {
        let null = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.branch(null, BranchKind::CompareZero(Reg::X0));
        self.emit_heap_string_from_cstring();
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(null);
        self.emit_interned_string("");
        self.asm.bind(done);
    }

    /// The callbacks the program asked for, after its functions.
    pub(super) fn emit_foreign_callbacks(&mut self) {
        let callbacks = std::mem::take(&mut self.foreign.callbacks);
        let Some(queue) = self.foreign.events else {
            return;
        };
        for (label, callback) in callbacks {
            match callback {
                Callback::Event { result } => {
                    self.asm.emit_event_callback(label, queue, result);
                }
                Callback::Message { fallback, messages } => {
                    self.asm
                        .emit_message_callback(label, queue, fallback, &messages);
                }
            }
        }
    }
}
