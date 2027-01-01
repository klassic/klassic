//! Calls into C libraries, and what those libraries call back.
//!
//! `extern "library" def ...` is a function whose body is
//! `__extern(library, symbol, signature, parameters...)`. Numbers pass as
//! they are; a `String` argument is copied out of the managed heap, with a
//! zero byte after it, into storage owned by the current call, so
//! a library must copy what it wants to keep. A collection may run while the
//! foreign function does.
//!
//! A parameter of a function type passes a stub that C can call while the
//! foreign call runs. The stub ends the state in which the thread is away,
//! calls the function value, which the foreign call has rooted, and goes back.
//! C frames in between hold nothing a collector has to know about, and
//! `attempt` does not reach across them.
//!
//! The callbacks of a user interface outlive the call they are given to.
//! `__lasting(signature, f)` is the address of a stub that calls `f` for as
//! long as the program runs; `f` is rooted in the frame of the program.
//!
//! Foreign functions may be called from the main thread only: there is one
//! buffer, and most user interface libraries require it.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::generator_closures::ClosureSet;
use super::{Emitter, ErrorSite, FunctionInfo, ListElem, ValueType, unsupported};
use crate::foreign_abi::{CStruct, CType, Convention, ForeignArg, Signature, StructResult};
use crate::machine::{Address, BranchKind, Cond, ForeignFunction, Label, Machine, NetCall, Reg};
use crate::portable_asm::{self, PortableAsm};
use crate::root_lifetimes::Event;

/// The buffer that holds the `String` arguments of one call.
const TEXT_CELLS: usize = crate::machine::SharedCell::TEXT_WORDS;
const TEXT_BYTES: u32 = 8 * TEXT_CELLS as u32;

/// How many places of a program may call `__lasting`.
pub(super) const LASTING_FUNCTIONS: usize = 64;

/// What the program's foreign calls share, made when first used.
pub(super) struct ForeignState<M: Machine> {
    pub(super) text: Option<Address<M>>,
    /// How much of that buffer belongs to calls that are running.
    pub(super) text_used: Option<Address<M>>,
    /// The main thread's record, when the program can start others.
    pub(super) main_record: Option<Address<M>>,
    pub(super) functions: Vec<PassedFunction<M>>,
    /// Where the function values of `__lasting` are rooted, in a program that
    /// uses it.
    pub(super) lasting: Option<Address<M>>,
    /// See `Machine::keep_thread_registers`.
    pub(super) registers: Option<Address<M>>,
}

/// Klassic functions of one type that C calls through `entry`.
pub(super) struct PassedFunction<M: Machine> {
    pub(super) set: ClosureSet,
    pub(super) parameters: Vec<CType>,
    pub(super) result: CType,
    pub(super) entry: Label,
    /// The function that calls the function value it gets first.
    pub(super) body: Label,
    /// Where the function value of the running foreign call is rooted, or 0.
    current: Address<M>,
    /// Whether `__lasting` made it, for one function only.
    pub(super) lasting: bool,
    pub(super) offset: u32,
    /// Where the program gives it away.
    pub(super) span: Span,
}

impl<M: Machine> Default for ForeignState<M> {
    fn default() -> Self {
        Self {
            text: None,
            text_used: None,
            main_record: None,
            functions: Vec::new(),
            lasting: None,
            registers: None,
        }
    }
}

/// Frame offsets for the current call. The cursor is a native address;
/// a nonzero mapping is owned exclusively by this call.
struct TextArea {
    cursor: u32,
    previous: u32,
    mapping: u32,
    length: u32,
}

/// An argument on its way: what C gets, and the frame slot that holds the
/// word for it.
enum Argument {
    Number(ForeignArg),
    Text,
    Struct(CStruct, u32),
    Function(usize),
}

impl<M: Machine> Emitter<M> {
    /// Remember which thread may call foreign functions.
    pub(super) fn emit_note_main_thread(&mut self) {
        if !self.has_threads {
            return; // no `thread` anywhere
        }
        let cell = self.asm.reserve_cells(1);
        self.foreign.main_record = Some(cell);
        self.asm.mutator_field_address(Reg::X0, 0);
        self.load_cell_address(Reg::X1, cell);
        self.asm.str_imm(Reg::X0, Reg::X1, 0);
    }

    /// Root the function values that `__lasting` will be given, in the frame
    /// of the program, which stays to its end.
    pub(super) fn emit_lasting_roots(&mut self) {
        // The first half holds root locations. The second holds the
        // active cells addressed by the C entry stubs. Both halves
        // move with the same data symbol when a caller is linked.
        let cells = self.asm.reserve_cells(2 * LASTING_FUNCTIONS);
        self.foreign.lasting = Some(cells);
        for at in 0..LASTING_FUNCTIONS as u32 {
            let slot = self.reserve_locals(8);
            self.asm.mov_imm64(Reg::X0, 0);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
            // `emit_lasting` and the stubs use the cell itself.
            self.keep_slot_in_cell(slot);
            self.asm.add_reg_imm(Reg::X0, Reg::X29, slot);
            self.load_cell_address(Reg::X1, cells);
            self.asm.str_imm(Reg::X0, Reg::X1, 8 * at);
        }
    }

    /// `__lasting(signature, f)`: the address of a C function that calls `f`.
    fn emit_lasting(
        &mut self,
        signature: &str,
        function: &Expr,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let signature = Signature::parse(signature)
            .filter(|signature| signature.named.is_none())
            .ok_or_else(|| unsupported(span, "this C function type"))?;
        let cells = self
            .foreign
            .lasting
            .expect("the program was searched for `__lasting`");
        let known = self.foreign.functions.iter();
        let at = known.filter(|known| known.lasting).count();
        if at == LASTING_FUNCTIONS {
            return Err(unsupported(span, "this many lasting C functions"));
        }
        let set = self.emit_c_function_value(function)?;
        let passed = self.passed_function(
            set,
            &signature.parameters,
            &signature.result,
            true,
            span,
            None,
        )?;
        self.load_cell_address(Reg::X1, cells);
        self.asm.ldr_imm(Reg::X1, Reg::X1, 8 * at as u32);
        if self.gc_gen.is_some() {
            self.asm.push(Reg::X1);
            self.emit_root_cell_call(self.gen_labels().root_store);
            self.asm.pop(Reg::X1);
            self.asm.ldr_imm(Reg::X0, Reg::X1, 0); // the root cell
        } else {
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
            self.asm.mov_reg(Reg::X0, Reg::X1);
        }
        let PassedFunction {
            current,
            offset,
            entry,
            ..
        } = self.foreign.functions[passed];
        self.load_cell_address(Reg::X1, current);
        self.asm.str_imm(Reg::X0, Reg::X1, offset);
        self.asm.branch(entry, BranchKind::FarAddress(Reg::X0));
        Ok(())
    }

    /// Evaluate a function that C will call.
    fn emit_c_function_value(&mut self, function: &Expr) -> Result<ClosureSet, Diagnostic> {
        let is_name =
            matches!(function, Expr::Identifier { name, .. } if self.lookup(name).is_none());
        let value = if is_name || matches!(function, Expr::Lambda { .. }) {
            self.emit_function_value(function)?
        } else {
            self.expression(function)?
        };
        match value {
            ValueType::Closure(set) => Ok(set),
            _ => Err(unsupported(function.span(), "this foreign argument")),
        }
    }

    /// `reg` = the address of `cell`; `reg` is `X0` or `X1`.
    pub(super) fn load_cell_address(&mut self, reg: Reg, cell: Address<M>) {
        let shared = match reg {
            Reg::X0 => portable_asm::Reg::V0,
            Reg::X1 => portable_asm::Reg::V1,
            other => unreachable!("no address is loaded into {other:?}"),
        };
        self.asm.shared().mov_data_addr(shared, cell);
    }

    /// The type a `__extern` signature names after its `>`.
    pub(super) fn extern_result_type(&self, signature: &str) -> Option<ValueType> {
        Some(match Signature::parse(signature)?.result {
            CType::Record(name) => self.c_record(&name)?,
            other => value_type(&other)?,
        })
    }

    fn c_record(&self, name: &str) -> Option<ValueType> {
        self.records
            .places(name)
            .find(|place| self.records[*place].usable)
            .map(|index| ValueType::Record(index as u32))
    }

    /// How C lays out the record with this index.
    fn c_struct(&self, record: u32, span: Span) -> Result<CStruct, Diagnostic> {
        const LARGEST: u32 = 512;
        let record = &self.records[record as usize];
        let mut layout = CStruct::default();
        for ((_, ty), declared) in record.fields.iter().zip(&record.declared) {
            match (ty, CType::of_field(declared)) {
                (_, Some(ty)) => {
                    layout.add(&ty);
                }
                (ValueType::Record(inner), None) => {
                    let inner = self.c_struct(*inner, span)?;
                    layout.add_struct(&inner);
                }
                _ => {
                    return Err(unsupported(
                        span,
                        &format!(
                            "`{}` as a C structure, which holds numbers only",
                            record.name
                        ),
                    ));
                }
            }
        }
        layout.finish();
        if layout.leaves.is_empty() || layout.size > LARGEST {
            return Err(unsupported(
                span,
                &format!("a C structure of the size of `{}`", record.name),
            ));
        }
        Ok(layout)
    }

    fn text_buffer(&mut self) -> Address<M> {
        self.shared_cell(crate::machine::SharedCell::ForeignBuffer)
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
            ("__profileTo", [path]) => self.emit_profile_to(path)?,
            // Whether the program is here for the first time.
            ("__firstTime", [_]) => {
                let cell = self.asm.reserve_cells(1);
                let done = self.asm.new_label();
                self.load_cell_address(Reg::X1, cell);
                self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.branch(done, BranchKind::CompareNonZero(Reg::X2));
                self.asm.mov_imm64(Reg::X0, 1);
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                self.asm.bind(done);
                ValueType::Bool
            }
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
            (
                "__lasting",
                [
                    Expr::String {
                        value: signature, ..
                    },
                    function,
                ],
            ) => {
                self.emit_lasting(signature, function, span)?;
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
        let signature = Signature::parse(signature)
            .filter(|signature| signature.parameters.len() == parameters.len())
            .ok_or_else(|| unsupported(span, "this foreign function"))?;
        // Without a library, the first parameter is the function's address.
        let by_address = library.is_empty();
        if by_address
            && !matches!(
                signature.parameters.first(),
                Some(CType::Integer { bytes: 8, .. })
            )
        {
            return Err(Diagnostic::compile(
                span,
                "an `extern` without a library calls the address in its first parameter, \
                 which must be a `Long`",
            ));
        }
        let mark = self.open_temp_roots();
        // All arguments first: one of them may make a foreign call itself.
        let mut arguments = Vec::with_capacity(parameters.len());
        for (at, (ty, parameter)) in signature.parameters.iter().zip(parameters).enumerate() {
            let variadic = signature.named.is_some_and(|named| at >= named);
            let argument = self.emit_foreign_argument(ty, variadic, parameter)?;
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            if matches!(argument, Argument::Text | Argument::Function(_)) {
                self.emit_root_frame_slot(slot);
            }
            arguments.push((argument, slot));
        }
        let address = by_address.then(|| arguments.remove(0).1);
        // The structure that comes back.
        let result = match &signature.result {
            CType::Record(name) => {
                let Some(ValueType::Record(record)) = self.c_record(name) else {
                    return Err(unsupported(span, &format!("`{name}` as a C structure")));
                };
                let layout = self.c_struct(record, span)?;
                self.object_structs.push(record);
                let buffer = self.struct_buffer(&layout);
                let returned = self.asm.convention().struct_result(&layout);
                Some((record, returned, buffer))
            }
            _ => None,
        };
        if let Some(cell) = self.foreign.main_record {
            self.asm.mutator_field_address(Reg::X0, 0);
            self.load_cell_address(Reg::X1, cell);
            self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.emit_report_unless(Cond::Eq, super::MAIN_THREAD_ONLY);
        }
        let functions: Vec<(usize, u32)> = arguments
            .iter()
            .filter_map(|(argument, slot)| match argument {
                Argument::Function(function) => Some((*function, *slot)),
                _ => None,
            })
            .collect();
        let text = arguments
            .iter()
            .any(|(arg, _)| matches!(arg, Argument::Text))
            .then(|| self.prepare_foreign_text(&arguments));
        let threads = self.thread_routines();
        self.asm.save_link();
        let mut passed = Vec::with_capacity(arguments.len() + 1);
        if let Some((_, StructResult::Memory, buffer)) = &result
            && matches!(
                self.asm.convention(),
                Convention::SystemV | Convention::Windows
            )
        {
            self.asm.add_reg_imm(Reg::X0, Reg::X29, *buffer);
            self.asm.push(Reg::X0);
            passed.push(ForeignArg::Word(8));
        }
        let hidden = passed.len();
        for (argument, slot) in arguments {
            passed.push(match argument {
                Argument::Number(kind) => {
                    self.load_slot(Reg::X0, slot);
                    kind
                }
                Argument::Text => {
                    self.load_slot(Reg::X0, slot);
                    self.emit_text_argument(text.as_ref().unwrap().cursor);
                    ForeignArg::Word(8)
                }
                Argument::Struct(layout, buffer) => {
                    self.asm.add_reg_imm(Reg::X0, Reg::X29, buffer);
                    ForeignArg::Struct(layout)
                }
                Argument::Function(function) => {
                    let entry = self.foreign.functions[function].entry;
                    self.asm.branch(entry, BranchKind::FarAddress(Reg::X0));
                    ForeignArg::Word(8)
                }
            });
            self.asm.push(Reg::X0);
        }
        // What the functions given to C need, and what an outer call of the
        // same function had there.
        let mut outer = Vec::new();
        for &(function, slot) in &functions {
            let saved = self.reserve_locals(8);
            let current = self.foreign.functions[function].current;
            self.load_cell_address(Reg::X1, current);
            self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
            self.store_slot(Reg::X0, saved);
            if self.gc_gen.is_some() {
                self.keep_slot_in_cell(slot);
                self.asm.load_local(Reg::X0, slot); // the root cell
            } else {
                self.asm.add_reg_imm(Reg::X0, Reg::X29, slot);
            }
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
            outer.push((current, saved));
        }
        // A lasting function can be called by any foreign one.
        let calls_back = !functions.is_empty() || self.foreign.lasting.is_some();
        if calls_back {
            let registers = self.thread_registers();
            self.asm.keep_thread_registers(registers);
        }
        if let Some(threads) = threads {
            self.asm.branch(threads.block, BranchKind::Link);
        }
        // A function of the program that is called back may run the collector.
        self.note(Event::Stop);
        self.asm.foreign_call(&ForeignFunction {
            library,
            symbol,
            arguments: &passed,
            named: signature
                .named
                .map(|named| named + hidden - usize::from(by_address)),
            address,
            returns: result
                .as_ref()
                .map(|(_, returned, buffer)| (returned.clone(), *buffer)),
        });
        match &signature.result {
            CType::Single => {
                self.asm.fcvt_d_from_s(0, 0);
                self.asm.fmov_x_from_d(Reg::X0, 0);
            }
            CType::Double => self.asm.fmov_x_from_d(Reg::X0, 0),
            CType::Unit | CType::Record(_) => self.asm.mov_imm64(Reg::X0, 0),
            _ => {}
        }
        if calls_back {
            let registers = self.thread_registers();
            self.asm.reload_thread_registers(registers);
        }
        self.asm.add_sp_imm(M::PUSH_STRIDE * passed.len() as u32);
        if threads.is_some() || calls_back {
            self.asm.push(Reg::X0);
            if let Some(threads) = threads {
                self.asm.branch(threads.unblock, BranchKind::Link);
            }
            for (cell, saved) in outer {
                self.load_slot(Reg::X0, saved);
                self.load_cell_address(Reg::X1, cell);
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
            }
            self.asm.pop(Reg::X0);
        }
        self.asm.restore_link();
        let ty = match (&signature.result, result) {
            (_, Some((record, _, buffer))) => {
                self.emit_record_from_struct(record, buffer, span)?;
                ValueType::Record(record)
            }
            (CType::Text, _) => {
                self.emit_string_at();
                ValueType::Str
            }
            (CType::TextOrNull, _) => {
                let done = self.asm.new_label();
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_heap_string_from_cstring();
                self.asm.bind(done);
                ValueType::Nullable(ListElem::Str)
            }
            (number, _) => {
                self.emit_extend(number);
                value_type(number).ok_or_else(|| unsupported(span, "this foreign result"))?
            }
        };
        // A returned C string can point into an argument (e.g. strchr).
        // Its managed copy must be complete before we give up that storage.
        if let Some(text) = text {
            self.release_foreign_text(text);
        }
        self.close_temp_roots(mark);
        Ok(ty)
    }

    /// Evaluate an argument. For a number the word to pass is in x0, for a
    /// string or a function the value.
    fn emit_foreign_argument(
        &mut self,
        ty: &CType,
        variadic: bool,
        parameter: &Expr,
    ) -> Result<Argument, Diagnostic> {
        let span = parameter.span();
        let refused = || Err(unsupported(span, "this foreign argument"));
        Ok(match ty {
            CType::Text => match self.expression(parameter)? {
                ValueType::Str | ValueType::Null | ValueType::Nullable(ListElem::Str) => {
                    Argument::Text
                }
                _ => return refused(),
            },
            CType::Record(_) => {
                let ValueType::Record(record) = self.present_expression(parameter)? else {
                    return refused();
                };
                let layout = self.c_struct(record, span)?;
                self.object_structs.push(record);
                let buffer = self.struct_buffer(&layout);
                self.emit_struct_from_record(record, buffer, span)?;
                Argument::Struct(layout, buffer)
            }
            CType::Function(parameters, result) => {
                let set = self.emit_c_function_value(parameter)?;
                Argument::Function(
                    self.passed_function(set, parameters, result, false, span, None)?,
                )
            }
            number => {
                let found = self.present_expression(parameter)?;
                if value_type(number) != Some(found) {
                    return refused();
                }
                Argument::Number(match number {
                    CType::Integer { bytes, .. } => ForeignArg::Word(*bytes),
                    // C passes a `float` after `...` as a `double`.
                    CType::Single if !variadic => {
                        self.emit_single_bits();
                        ForeignArg::Single
                    }
                    _ => ForeignArg::Double,
                })
            }
        })
    }

    /// The Double in x0 as the bits of a C `float`.
    fn emit_single_bits(&mut self) {
        self.asm.fmov_d_from_x(0, Reg::X0);
        self.asm.fcvt_s_from_d(0, 0);
        self.asm.fmov_x_from_d(Reg::X0, 0);
    }

    /// The number in the low bytes of x0, where the others are anything, as a
    /// whole word. Clobbers x1. Leaves floating point numbers alone.
    fn emit_extend(&mut self, ty: &CType) {
        let CType::Integer { bytes, signed } = *ty else {
            return;
        };
        let unused = 64 - 8 * bytes;
        match (bytes, signed) {
            (8, _) => {}
            (4, true) => self.asm.sxtw_reg(Reg::X0, Reg::X0),
            _ => {
                // Flipping the sign bit and taking it away again extends it.
                let sign = 1_u64 << (8 * bytes - 1);
                if signed {
                    self.asm.mov_imm64(Reg::X1, sign);
                    self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
                }
                self.asm.lsl_imm(Reg::X0, Reg::X0, unused);
                self.asm.lsr_imm(Reg::X0, Reg::X0, unused);
                if signed {
                    self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                }
            }
        }
    }

    /// Frame space for a structure. Whole words are written to it and read
    /// from it at any of its offsets.
    fn struct_buffer(&mut self, layout: &CStruct) -> u32 {
        self.reserve_locals((layout.size + 8).next_multiple_of(8))
    }

    /// Write the fields of the record in x0 to the frame at `buffer`.
    fn emit_struct_from_record(
        &mut self,
        record: u32,
        buffer: u32,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let slot = self.reserve_locals(8);
        self.store_slot(Reg::X0, slot);
        self.emit_root_frame_slot(slot);
        for (field, (offset, ty)) in self.c_fields(record, span)?.into_iter().enumerate() {
            self.load_slot(Reg::X0, slot);
            self.emit_gc_load_ptr(Reg::X0, 8 * field as u32);
            let Some(ty) = ty else {
                let ValueType::Record(inner) = self.records[record as usize].fields[field].1 else {
                    unreachable!("a field without a C type is a record");
                };
                self.emit_struct_from_record(inner, buffer + offset, span)?;
                continue;
            };
            let kept = self.records[record as usize].fields[field].1;
            self.emit_unbox_scalar(kept);
            if ty == CType::Single {
                self.emit_single_bits();
            }
            self.asm.add_reg_imm(Reg::X1, Reg::X29, buffer + offset);
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
        }
        Ok(())
    }

    /// Make the record whose fields are in the frame at `buffer`, in x0.
    fn emit_record_from_struct(
        &mut self,
        record: u32,
        buffer: u32,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let fields = self.c_fields(record, span)?;
        let count = fields.len();
        for (field, (offset, ty)) in fields.into_iter().enumerate() {
            if let Some(ty) = ty {
                self.asm.add_reg_imm(Reg::X1, Reg::X29, buffer + offset);
                self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
                self.emit_number(&ty);
                let kept = self.records[record as usize].fields[field].1;
                self.emit_box_scalar(kept);
            } else if let ValueType::Record(inner) = self.records[record as usize].fields[field].1 {
                self.emit_record_from_struct(inner, buffer + offset, span)?;
            }
            self.push_rooted(Reg::X0);
        }
        self.emit_record_object(count);
        Ok(())
    }

    /// The offset of each field, and its type if it is a number.
    fn c_fields(&self, record: u32, span: Span) -> Result<Vec<(u32, Option<CType>)>, Diagnostic> {
        let info = &self.records[record as usize];
        let mut layout = CStruct::default();
        info.fields
            .iter()
            .zip(&info.declared)
            .map(|((_, ty), declared)| {
                Ok(match (ty, CType::of_field(declared)) {
                    (ValueType::Record(inner), None) => {
                        (layout.add_struct(&self.c_struct(*inner, span)?), None)
                    }
                    (_, ty) => {
                        let ty = ty.expect("`c_struct` accepted the record");
                        (layout.add(&ty), Some(ty))
                    }
                })
            })
            .collect()
    }

    /// A number as C has it, in x0, as a value.
    fn emit_number(&mut self, ty: &CType) {
        if *ty == CType::Single {
            self.asm.fmov_d_from_x(0, Reg::X0);
            self.asm.fcvt_d_from_s(0, 0);
            self.asm.fmov_x_from_d(Reg::X0, 0);
        } else {
            self.emit_extend(ty);
        }
    }

    fn text_used(&mut self) -> Address<M> {
        self.shared_cell(crate::machine::SharedCell::ForeignUsed)
    }

    fn thread_registers(&mut self) -> Address<M> {
        self.shared_cell(crate::machine::SharedCell::ForeignRegisters)
    }

    /// The stub through which C calls function values of this type.
    pub(super) fn passed_function(
        &mut self,
        set: ClosureSet,
        parameters: &[CType],
        result: &CType,
        lasting: bool,
        span: Span,
        reserved: Option<Address<M>>,
    ) -> Result<usize, Diagnostic> {
        if !lasting
            && let Some(known) = self.foreign.functions.iter().position(|known| {
                !known.lasting
                    && known.set == set
                    && known.parameters == parameters
                    && known.result == *result
            })
        {
            return Ok(known);
        }
        const FUNCTION: &str = "$function";
        let name = |at: usize| format!("$argument{at}");
        let mut params = vec![(FUNCTION.to_owned(), ValueType::Closure(set))];
        for (at, ty) in parameters.iter().enumerate() {
            let ty = value_type(ty).ok_or_else(|| unsupported(span, "this C function type"))?;
            params.push((name(at), ty));
        }
        let ret = value_type(result).ok_or_else(|| unsupported(span, "this C function type"))?;
        let arguments = (0..parameters.len())
            .map(|at| crate::en_ident(&name(at), span))
            .collect();
        let mut body = crate::en_call(FUNCTION, arguments, span);
        if ret == ValueType::Unit {
            body = crate::en_block(vec![body, Expr::Unit { span }], span);
        }
        let number = self.foreign.functions.len();
        let label = self.asm.new_label();
        self.functions.push((
            format!("$passed{number}"),
            FunctionInfo {
                label,
                params,
                lambda_params: Vec::new(),
                dict_params: Vec::new(),
                capture_params: Vec::new(),
                global_params: Some(Vec::new()),
                ret,
                body: body.into(),
            },
        ));
        self.pending.push(self.functions.len() - 1);
        let (current, offset) = if lasting {
            let position = self.foreign.functions.iter().filter(|f| f.lasting).count();
            if position >= LASTING_FUNCTIONS {
                return Err(unsupported(span, "this many lasting C functions"));
            }
            (
                self.foreign.lasting.expect("reserved callback roots"),
                8 * (LASTING_FUNCTIONS + position) as u32,
            )
        } else {
            let cell = reserved.unwrap_or_else(|| {
                let cell = self.asm.reserve_cells(1);
                self.object_cells.push((
                    super::generator_object::CellImport::Callback,
                    M::cell_symbol(cell),
                    true,
                ));
                cell
            });
            (cell, 0)
        };
        let passed = PassedFunction {
            set,
            parameters: parameters.to_vec(),
            result: result.clone(),
            entry: self.asm.new_label(),
            body: label,
            current,
            offset,
            lasting,
            span,
        };
        self.foreign.functions.push(passed);
        Ok(number)
    }

    /// The function C calls for `function`.
    fn emit_passed_function(&mut self, function: &PassedFunction<M>) {
        let parameters: Vec<ForeignArg> = function
            .parameters
            .iter()
            .map(|ty| match ty {
                CType::Integer { bytes, .. } => ForeignArg::Word(*bytes),
                CType::Single => ForeignArg::Single,
                CType::Double => ForeignArg::Double,
                _ => ForeignArg::Word(8),
            })
            .collect();
        let threads = self.thread_routines();
        let registers = self.thread_registers();
        self.asm.bind(function.entry);
        self.asm.enter_from_library(&parameters);
        self.asm.reload_thread_registers(registers);
        if let Some(threads) = threads {
            self.asm.branch(threads.unblock, BranchKind::Link);
        }
        // A failure must not jump over the frames of the library.
        if self.keeps_records {
            self.emit_innermost_address(Reg::X1);
            self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        }
        self.asm.push(Reg::X0);
        self.emit_reset_recovery();
        self.error_site = ErrorSite::at(function.span);

        let given = self.asm.new_label();
        self.load_cell_address(Reg::X1, function.current);
        self.asm.ldr_imm(Reg::X0, Reg::X1, function.offset);
        self.asm.branch(given, BranchKind::CompareNonZero(Reg::X0));
        self.emit_runtime_error("a library called a function after the call it was given to");
        self.asm.bind(given);
        if self.gc_gen.is_some() {
            self.emit_cell_value(Reg::X0);
        } else {
            self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
        }
        let mut rooted = Vec::with_capacity(1 + parameters.len());
        self.push_argument(true, &mut rooted);
        let count = parameters.len();
        for (at, ty) in function.parameters.iter().enumerate() {
            // Above are the later ones, the record and what is pushed now.
            let from = M::PUSH_STRIDE * (count - 1 - at + 1 + rooted.len()) as u32;
            self.asm.add_reg_sp_imm(Reg::X1, 0);
            self.asm.ldr_imm(Reg::X0, Reg::X1, from);
            if *ty == CType::Text {
                self.emit_string_at();
            } else {
                self.emit_number(ty);
            }
            self.push_argument(*ty == CType::Text, &mut rooted);
        }
        // The library calls it, which has no place in the program.
        self.error_site = ErrorSite::at(Span::new(0, 0));
        self.emit_call_with_pushed(function.body, &rooted);
        if function.result == CType::Single {
            self.emit_single_bits();
        }

        self.asm.pop(Reg::X2);
        if self.keeps_records {
            self.emit_innermost_address(Reg::X1);
            self.asm.str_imm(Reg::X2, Reg::X1, 0);
        }
        if let Some(threads) = threads {
            self.asm.push(Reg::X0);
            self.asm.branch(threads.block, BranchKind::Link);
            self.asm.pop(Reg::X0);
        }
        self.asm.keep_thread_registers(registers);
        let float = matches!(function.result, CType::Single | CType::Double);
        self.asm.return_to_library(count, float);
    }

    /// Measure all strings before exposing any pointers. Nested calls may use
    /// the unused tail of the shared buffer or get their own temporary mapping.
    fn prepare_foreign_text(&mut self, arguments: &[(Argument, u32)]) -> TextArea {
        let area = TextArea {
            cursor: self.reserve_locals(8),
            previous: self.reserve_locals(8),
            mapping: self.reserve_locals(8),
            length: self.reserve_locals(8),
        };
        let shared = self.asm.new_label();
        let ready = self.asm.new_label();
        self.asm.mov_imm64(Reg::X2, 0);
        for (arg, slot) in arguments {
            if !matches!(arg, Argument::Text) {
                continue;
            }
            let skip = self.asm.new_label();
            self.load_slot(Reg::X0, *slot);
            self.asm.branch(skip, BranchKind::CompareZero(Reg::X0));
            self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
            self.asm.add_reg(Reg::X2, Reg::X2, Reg::X1);
            self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
            self.asm.bind(skip);
        }
        let used = self.text_used();
        self.load_cell_address(Reg::X1, used);
        self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
        self.store_slot(Reg::X0, area.previous);
        self.asm.add_reg(Reg::X3, Reg::X0, Reg::X2);
        self.asm.mov_imm64(Reg::X4, u64::from(TEXT_BYTES));
        self.asm.cmp_reg(Reg::X3, Reg::X4);
        self.asm.branch(shared, BranchKind::Conditional(Cond::Ls));

        self.store_slot(Reg::X2, area.length);
        self.asm.save_link();
        self.asm.push(Reg::X2);
        self.note(Event::Stop);
        self.emit_net_call(NetCall::Allocate, 1);
        self.asm.cmp_imm(Reg::X0, 0);
        self.emit_report_unless(
            Cond::Gt,
            "could not allocate space for foreign string arguments",
        );
        self.store_slot(Reg::X0, area.mapping);
        self.asm.branch(ready, BranchKind::Unconditional);

        self.asm.bind(shared);
        self.asm.str_imm(Reg::X3, Reg::X1, 0);
        self.asm.mov_imm64(Reg::X2, 0);
        self.store_slot(Reg::X2, area.mapping);
        let buffer = self.text_buffer();
        self.load_cell_address(Reg::X1, buffer);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.bind(ready);
        self.store_slot(Reg::X0, area.cursor);
        area
    }

    fn release_foreign_text(&mut self, area: TextArea) {
        let done = self.asm.new_label();
        let used = self.text_used();
        self.load_cell_address(Reg::X1, used);
        self.load_slot(Reg::X2, area.previous);
        self.asm.str_imm(Reg::X2, Reg::X1, 0);
        self.load_slot(Reg::X1, area.mapping);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
        // No safepoint between saving the managed result and restoring it.
        self.asm.push(Reg::X0);
        self.asm.save_link();
        self.asm.push(Reg::X1);
        self.load_slot(Reg::X0, area.length);
        self.asm.push(Reg::X0);
        self.asm.net_call(NetCall::Release, 2);
        self.asm.add_sp_imm(2 * M::PUSH_STRIDE);
        self.asm.restore_link();
        self.asm.pop(Reg::X0);
        self.asm.bind(done);
    }

    /// Replace the string object in x0 by the address of a zero-terminated
    /// copy. Null passes through without taking any space.
    fn emit_text_argument(&mut self, cursor: u32) {
        let done = self.asm.new_label();
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.load_slot(Reg::X7, cursor);
        self.asm.mov_reg(Reg::X0, Reg::X7);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_imm64(Reg::X3, 0);
        self.asm.strb_post_increment(Reg::X3, Reg::X7);
        self.store_slot(Reg::X7, cursor);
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
        for function in std::mem::take(&mut self.foreign.functions) {
            self.emit_passed_function(&function);
        }
    }
}

/// The type of a number of C, a `char *` or nothing as a value.
fn value_type(ty: &CType) -> Option<ValueType> {
    Some(match ty {
        CType::Integer { .. } => ValueType::Int,
        CType::Single | CType::Double => ValueType::Double,
        CType::Text => ValueType::Str,
        CType::TextOrNull => ValueType::Nullable(ListElem::Str),
        CType::Unit => ValueType::Unit,
        CType::Record(_) | CType::Function(..) => return None,
    })
}
