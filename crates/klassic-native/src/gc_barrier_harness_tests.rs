//! A machine-code harness for the production `--gc=generational` runtime.
//!
//! No Klassic program can overwrite a heap reference, so the write barriers
//! (`field_store`'s SATB pre-barrier and remembered-set registration) are
//! unreachable from source. This harness compiles the real runtime
//! (`production::emit`, worker build) into a tiny ELF whose "program" is a
//! hand-written instruction sequence instead of compiled source: it
//! allocates through the real `gc_alloc`, roots through the real RootCells,
//! stores through the real `field_store`, drives the real `mark_start` /
//! `mark_loop` and collections, and prints observations (`name=value`) that
//! the tests assert. By default no worker thread is started (`spawn` fails),
//! so every interleaving is deterministic; the worker code is still emitted.
use crate::gc_codegen::production::test_support::{
    Counter, HarnessLabels, counter_offset, emit_cell_referent, emit_current_entry,
    emit_field_address, emit_field_bits, emit_is_old, emit_marked, emit_scan_budget,
    harness_labels,
};
use crate::portable_asm::{Condition as C, PortableAsm, Reg as R};
use crate::{
    DataLabel, GcTestProgram, NativeCodeGenerator, NativeTarget, NativeTargetContext, SourceFile,
    TextLabel, write_executable_for_target,
};
use std::collections::HashMap;
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::process::Command;

/// Where an operand comes from.
#[derive(Clone, Copy)]
pub(super) enum Src {
    /// A raw payload address kept in a frame slot (valid until a collection).
    Raw(u32),
    /// A RootCell pointer kept in a frame slot (survives collections).
    Root(u32),
    Null,
    Imm(u64),
}

pub(super) struct H<'a> {
    pub g: &'a mut NativeCodeGenerator,
    l: HarnessLabels<TextLabel>,
    runtime: DataLabel,
    print_i64: TextLabel,
}

/// Frame slots reserved for the harness's own loops.
const SCRATCH_SLOT: u32 = 40;
const LOOP_SLOT: u32 = 41;

fn slot_offset(slot: u32) -> i32 {
    8 * (slot as i32 + 1)
}

impl<'a> H<'a> {
    pub(super) fn begin(g: &'a mut NativeCodeGenerator) -> Self {
        let gen_runtime = g.gc_gen.as_ref().expect("generational runtime");
        let l = harness_labels(&gen_runtime.labels);
        let runtime = gen_runtime.data.runtime;
        let print_i64 = g.print_i64;
        let mut h = Self {
            g,
            l,
            runtime,
            print_i64,
        };
        h.g.sub_reg_imm32(R::V4, 2048);
        h.reload();
        // Promote at the second flip, as these tests assume; the tenuring
        // policy is tested with its own cap (`roots::tenuring_*`).
        crate::gc_codegen::production::test_support::emit_promotion_age_cap(h.g, 1);
        h
    }

    fn reload(&mut self) {
        self.g.mov_data_addr(R::V3, self.runtime);
        self.g.load_ptr_disp32(R::V3, R::V3, 0);
    }

    /// V0 = the operand's payload address (or immediate).
    pub(super) fn value(&mut self, src: Src) {
        match src {
            Src::Raw(slot) => self.g.load_rbp_slot(R::V0, slot_offset(slot)),
            Src::Root(slot) => {
                self.g.load_rbp_slot(R::V0, slot_offset(slot));
                self.g.call_label(self.l.root_load);
            }
            Src::Null => self.g.mov_imm64(R::V0, 0),
            Src::Imm(value) => self.g.mov_imm64(R::V0, value),
        }
    }

    /// Allocate `bytes` of shape `tag` (1 raw, 2 record) into a raw slot.
    pub(super) fn alloc(&mut self, tag: u64, bytes: u64, slot: u32) {
        self.g.mov_imm64(R::V7, bytes);
        self.g.mov_imm64(R::V6, tag);
        self.g.call_label(self.l.alloc);
        self.g.store_rbp_slot(slot_offset(slot), R::V0);
    }

    /// Root the raw address in `slot`; the slot then holds the cell pointer.
    pub(super) fn root(&mut self, slot: u32) {
        self.g.mov_reg_reg(R::V0, R::V5);
        self.g.add_reg_imm32(R::V0, -slot_offset(slot));
        self.g.call_label(self.l.root_adopt);
    }

    /// `slot = V0`.
    pub(super) fn keep(&mut self, slot: u32) {
        self.g.store_rbp_slot(slot_offset(slot), R::V0);
    }

    /// Raw store of a scalar into a field of a freshly allocated object.
    pub(super) fn set_scalar(&mut self, obj: Src, index: u32, scalar: u64) {
        self.value(obj);
        self.g.mov_imm64(R::V1, scalar);
        self.g.store_ptr_disp32(R::V0, (index * 8) as i32, R::V1);
    }

    /// `obj.field[index] = val`: through the real `field_store` barrier, or
    /// (`barrier == false`) a plain store that bypasses it.
    pub(super) fn store(&mut self, obj: Src, index: u32, val: Src, barrier: bool) {
        self.value(val);
        self.g.mov_reg_reg(R::V6, R::V0);
        self.value(obj);
        self.g.add_reg_imm32(R::V0, (index * 8) as i32);
        self.g.mov_reg_reg(R::V7, R::V0);
        if barrier {
            self.g.call_label(self.l.field_store);
        } else {
            emit_field_bits(self.g);
            self.g.store_ptr_disp32(R::V7, 0, R::V6);
        }
    }

    /// `obj.field[index] = val` through the backend's store site: the
    /// inline fast path of step 2.4, which calls `field_store` on a miss.
    pub(super) fn store_fast(&mut self, obj: Src, index: u32, val: Src) {
        self.value(val);
        self.g.mov_reg_reg(R::V6, R::V0);
        self.value(obj);
        self.g.add_reg_imm32(R::V0, (index * 8) as i32);
        self.g.mov_reg_reg(R::V7, R::V0);
        self.g.emit_gc_store_pointer_call();
    }

    /// Store `obj.field[index]` (read through the load barrier) back into
    /// the same field through the store fast path.
    pub(super) fn restore_fast(&mut self, obj: Src, index: u32) {
        self.load_barriered(obj, index);
        self.g.mov_reg_reg(R::V6, R::V0);
        self.g.mov_reg_reg(R::V7, R::V10);
        self.g.emit_gc_store_pointer_call();
    }

    /// V0 = `obj.field[index]`, read raw (no phase may be open).
    pub(super) fn load(&mut self, obj: Src, index: u32) {
        self.value(obj);
        self.g.load_ptr_disp32(R::V0, R::V0, (index * 8) as i32);
    }

    /// Decode an address without healing the field or forwarding the referent.
    pub(super) fn load_address(&mut self, obj: Src, index: u32) {
        self.load(obj, index);
        emit_field_address(self.g);
    }

    /// V0 = `obj.field[index]` through the load barrier.
    pub(super) fn load_barriered(&mut self, obj: Src, index: u32) {
        self.value(obj);
        self.g.add_reg_imm32(R::V0, (index * 8) as i32);
        self.g.mov_reg_reg(R::V10, R::V0);
        self.g.load_ptr_disp32(R::V0, R::V10, 0);
        self.g.call_label(self.l.field_load);
    }

    /// V0 = a counter or flag.
    pub(super) fn counter(&mut self, counter: Counter) {
        self.g
            .load_ptr_disp32(R::V0, R::V3, counter_offset(counter));
    }

    pub(super) fn mark_start(&mut self) {
        // Direct harness calls bypass the allocator's idle-job check.
        self.g.call_label(self.l.reclaim_all);
        self.g.call_label(self.l.mark_start);
    }

    /// Publish this mutator's buffer and finish the current mark work.
    pub(super) fn drain_marks(&mut self) {
        self.g.call_label(self.l.flush_satb);
        self.mark_step(u64::MAX);
    }

    pub(super) fn mark_step(&mut self, budget: u64) {
        self.g.call_label(self.l.lock);
        emit_scan_budget(self.g, budget);
        self.g.call_label(self.l.mark_loop);
        self.g.call_label(self.l.unlock);
    }

    /// Start the Young lane (`young_lane.rs`) as its trigger would.
    pub(super) fn young_mark_start(&mut self) {
        self.g.call_label(self.l.reclaim_all);
        self.g.call_label(self.l.young_mark_start);
    }

    /// One budgeted quantum of the Young lane.
    pub(super) fn young_mark_step(&mut self, budget: u64) {
        self.g.call_label(self.l.lock);
        emit_scan_budget(self.g, budget);
        self.g.call_label(self.l.young_mark_loop);
        self.g.call_label(self.l.unlock);
    }

    /// Publish this mutator's buffer and finish the Young lane's work.
    pub(super) fn drain_young(&mut self) {
        self.g.call_label(self.l.flush_satb);
        self.young_mark_step(u64::MAX);
    }

    /// One step of the Old lane's Young boundary walk.
    pub(super) fn boundary_step(&mut self, budget: u64) {
        self.g.call_label(self.l.lock);
        emit_scan_budget(self.g, budget);
        self.g.call_label(self.l.old_boundary);
        self.g.call_label(self.l.unlock);
    }

    /// Pop the newest RootCell (root cells are LIFO).
    pub(super) fn pop_root(&mut self) {
        self.g.call_label(self.l.root_pop);
    }

    pub(super) fn marked(&mut self, obj: Src) {
        self.value(obj);
        emit_marked(self.g);
    }

    pub(super) fn is_old(&mut self, obj: Src) {
        self.value(obj);
        emit_is_old(self.g);
    }

    pub(super) fn entry(&mut self, index: u32) {
        emit_current_entry(self.g, index);
    }

    /// V0 = 1 if `obj.field[index]` (through the load barrier) is the
    /// payload address of `other`.
    pub(super) fn field_is(&mut self, obj: Src, index: u32, other: Src) {
        let no = self.g.create_text_label();
        let end = self.g.create_text_label();
        self.load_barriered(obj, index);
        self.g.mov_reg_reg(R::V8, R::V0);
        self.value(other);
        self.g.cmp_reg_reg(R::V8, R::V0);
        self.g.jcc_label(C::NotEqual, no);
        self.g.mov_imm64(R::V0, 1);
        self.g.jmp_label(end);
        self.g.bind_text_label(no);
        self.g.mov_imm64(R::V0, 0);
        self.g.bind_text_label(end);
    }

    /// Allocate 60 000-byte raw objects until `n` collections have run.
    pub(super) fn gc_until(&mut self, n: i32) {
        let top = self.g.create_text_label();
        self.g.bind_text_label(top);
        self.g.mov_imm64(R::V7, 60000);
        self.g.mov_imm64(R::V6, 1);
        self.g.call_label(self.l.alloc);
        self.counter(Counter::Collections);
        self.g.cmp_reg_imm32(R::V0, n);
        self.g.jcc_label(C::Below, top);
    }

    /// Allocate until `n` *more* collections have run (target kept in a slot).
    pub(super) fn gc_more(&mut self, n: i32) {
        let top = self.g.create_text_label();
        self.counter(Counter::Collections);
        self.g.add_reg_imm32(R::V0, n);
        self.keep(SCRATCH_SLOT);
        self.g.bind_text_label(top);
        self.g.mov_imm64(R::V7, 60000);
        self.g.mov_imm64(R::V6, 1);
        self.g.call_label(self.l.alloc);
        self.g.load_rbp_slot(R::V1, slot_offset(SCRATCH_SLOT));
        self.counter(Counter::Collections);
        self.g.cmp_reg_reg(R::V0, R::V1);
        self.g.jcc_label(C::Below, top);
    }

    /// V0 = 1 if the RootCell in `slot` names (raw, no barrier) the payload
    /// address `other`.
    pub(super) fn cell_names(&mut self, slot: u32, other: Src) {
        let no = self.g.create_text_label();
        let end = self.g.create_text_label();
        self.g.load_rbp_slot(R::V0, slot_offset(slot));
        emit_cell_referent(self.g);
        self.g.mov_reg_reg(R::V8, R::V0);
        self.value(other);
        self.g.cmp_reg_reg(R::V8, R::V0);
        self.g.jcc_label(C::NotEqual, no);
        self.g.mov_imm64(R::V0, 1);
        self.g.jmp_label(end);
        self.g.bind_text_label(no);
        self.g.mov_imm64(R::V0, 0);
        self.g.bind_text_label(end);
    }

    /// V0 = 1 if the root in `slot` (through the load barrier) is not the
    /// payload address `other`.
    pub(super) fn field_differs(&mut self, slot: u32, other: Src) {
        let same = self.g.create_text_label();
        let end = self.g.create_text_label();
        self.value(Src::Root(slot));
        self.g.mov_reg_reg(R::V8, R::V0);
        self.value(other);
        self.g.cmp_reg_reg(R::V8, R::V0);
        self.g.jcc_label(C::Equal, same);
        self.g.mov_imm64(R::V0, 1);
        self.g.jmp_label(end);
        self.g.bind_text_label(same);
        self.g.mov_imm64(R::V0, 0);
        self.g.bind_text_label(end);
    }

    /// Small allocations until the relocation phase has finished.
    pub(super) fn settle(&mut self) {
        let top = self.g.create_text_label();
        self.g.bind_text_label(top);
        self.g.mov_imm64(R::V7, 16);
        self.g.mov_imm64(R::V6, 1);
        self.g.call_label(self.l.alloc);
        self.counter(Counter::PhaseOpen);
        self.g.test_reg_reg(R::V0, R::V0);
        self.g.jcc_label(C::NotEqual, top);
    }

    /// Repeat `body` `times` times (the count lives in a frame slot).
    pub(super) fn repeat(&mut self, times: u64, mut body: impl FnMut(&mut Self)) {
        let top = self.g.create_text_label();
        self.g.mov_imm64(R::V0, times);
        self.keep(LOOP_SLOT);
        self.g.bind_text_label(top);
        body(self);
        self.g.load_rbp_slot(R::V0, slot_offset(LOOP_SLOT));
        self.g.sub_reg_imm8(R::V0, 1);
        self.keep(LOOP_SLOT);
        self.g.test_reg_reg(R::V0, R::V0);
        self.g.jcc_label(C::NotEqual, top);
    }

    /// Store V0 through the RootCell whose pointer is in `slot`.
    pub(super) fn set_root(&mut self, slot: u32) {
        self.g.mov_reg_reg(R::V1, R::V5);
        self.g.add_reg_imm32(R::V1, -slot_offset(slot));
        self.g.call_label(self.l.root_store);
    }

    /// V0 = 1 if current remembered-set entry `index` is `&obj.field[field]`.
    pub(super) fn entry_is_slot(&mut self, index: u32, obj: Src, field: u32) {
        let no = self.g.create_text_label();
        let end = self.g.create_text_label();
        self.entry(index);
        self.g.mov_reg_reg(R::V8, R::V0);
        self.value(obj);
        self.g.add_reg_imm32(R::V0, (field * 8) as i32);
        self.g.cmp_reg_reg(R::V8, R::V0);
        self.g.jcc_label(C::NotEqual, no);
        self.g.mov_imm64(R::V0, 1);
        self.g.jmp_label(end);
        self.g.bind_text_label(no);
        self.g.mov_imm64(R::V0, 0);
        self.g.bind_text_label(end);
    }

    /// V0 = 1 if the object `obj.field[index]` refers to is Old.
    pub(super) fn field_is_old(&mut self, obj: Src, index: u32) {
        self.load_barriered(obj, index);
        emit_is_old(self.g);
    }

    /// V0 = word `word` of the object `obj.field[index]` refers to.
    pub(super) fn deref_field(&mut self, obj: Src, index: u32, word: u32) {
        self.load_barriered(obj, index);
        self.g.load_ptr_disp32(R::V0, R::V0, (word * 8) as i32);
    }

    /// `name=value` on stdout, `value` computed into V0 by `compute`.
    /// The writes are raw, like the runtime's own diagnostics: in a build
    /// that can spawn mutators an ordinary output write publishes a blocked
    /// state, which flushes the private buffers a test is observing.
    pub(super) fn report(&mut self, name: &str, compute: impl FnOnce(&mut Self)) {
        let text = format!("{name}=");
        let label = self.g.asm.data_label_with_bytes(text.as_bytes());
        self.g.emit_write_data_raw(1, label, text.len());
        self.reload();
        compute(self);
        self.g.mov_reg_reg(R::V7, R::V0);
        self.g.mov_imm64(R::V6, 1);
        self.g.mov_imm64(R::V2, 0);
        self.g.call_label(self.print_i64);
        let newline = self.g.newline;
        self.g.emit_write_data_raw(1, newline, 1);
        self.reload();
    }

    pub(super) fn report_counter(&mut self, name: &str, counter: Counter) {
        self.report(name, |h| h.counter(counter));
    }
}

/// What a harness run printed.
pub(super) struct Observed {
    values: HashMap<String, i64>,
    text: String,
}

impl Observed {
    pub(super) fn get(&self, name: &str) -> i64 {
        *self
            .values
            .get(name)
            .unwrap_or_else(|| panic!("no `{name}` in the harness output:\n{}", self.text))
    }

    /// The raw output, for assertion messages.
    pub(super) fn text(&self) -> &str {
        &self.text
    }
}

/// Compile the production runtime around `body`, run it, and parse its
/// `name=value` lines. `worker_thread` starts the real GC worker.
pub(super) fn run(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
) -> Observed {
    observe(run_output(body, arg, worker_thread, false))
}

/// `run` for a test of a mutator's private SATB or remembered buffer. On
/// Windows only a build that can spawn mutators keeps those buffers in
/// TLS (`mutator_uses_tls`); a single-mutator PE records each store under
/// the collector's lock instead. So on Windows this builds the TLS
/// variant; on Linux every build already has the buffers.
pub(super) fn run_buffered(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
) -> Observed {
    observe(run_output_buffered(body, arg, worker_thread, false))
}

/// `run_output` with the private buffers of `run_buffered`.
pub(super) fn run_output_buffered(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
) -> std::process::Output {
    run_built_with(
        body,
        arg,
        worker_thread,
        verify,
        false,
        false,
        Default::default(),
        cfg!(windows),
    )
}

fn run_with_discard(body: fn(&mut NativeCodeGenerator, u64)) -> Observed {
    observe(run_configured(body, 0, false, false, true))
}

fn observe(output: std::process::Output) -> Observed {
    let text = String::from_utf8_lossy(&output.stdout).into_owned();
    if std::env::var_os("KLASSIC_HARNESS_DUMP").is_some() {
        eprintln!("--- harness output ---\n{text}");
    }
    assert!(
        output.status.success(),
        "harness failed ({:?})\nstdout:\n{text}\nstderr:\n{}",
        output.status,
        String::from_utf8_lossy(&output.stderr)
    );
    let values = text
        .lines()
        .filter_map(|line| line.split_once('='))
        .filter_map(|(name, value)| Some((name.to_string(), value.trim().parse().ok()?)))
        .collect();
    Observed { values, text }
}

fn run_output(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
) -> std::process::Output {
    run_configured(body, arg, worker_thread, verify, false)
}

fn run_configured(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
    discard: bool,
) -> std::process::Output {
    run_built(
        body,
        arg,
        worker_thread,
        verify,
        discard,
        false,
        Default::default(),
    )
}

/// `run` with a geometry other than the default (`admission.rs` bounds).
pub(super) fn run_with_geometry(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    geometry: crate::gc_codegen::production::HeapGeometry,
) -> Observed {
    observe(run_built(body, arg, false, false, false, false, geometry))
}

/// `run_configured` with `--gc-epoch-stress` (`epoch_wrap.rs`) as well.
fn run_epoch_stressed(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
) -> std::process::Output {
    run_built(
        body,
        arg,
        worker_thread,
        verify,
        false,
        true,
        Default::default(),
    )
}

fn run_built(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
    discard: bool,
    epoch_stress: bool,
    geometry: crate::gc_codegen::production::HeapGeometry,
) -> std::process::Output {
    run_built_with(
        body,
        arg,
        worker_thread,
        verify,
        discard,
        epoch_stress,
        geometry,
        false,
    )
}

/// `run` for a body that starts mutator threads of its own.
pub(super) fn run_with_mutators(body: fn(&mut NativeCodeGenerator, u64), arg: u64) -> Observed {
    observe(run_built_with(
        body,
        arg,
        false,
        true,
        false,
        false,
        Default::default(),
        true,
    ))
}

#[allow(clippy::too_many_arguments)]
fn run_built_with(
    body: fn(&mut NativeCodeGenerator, u64),
    arg: u64,
    worker_thread: bool,
    verify: bool,
    discard: bool,
    epoch_stress: bool,
    geometry: crate::gc_codegen::production::HeapGeometry,
    mutators: bool,
) -> std::process::Output {
    // The same runtime runs on both x86-64 hosts: Linux writes an ELF and
    // Windows a PE whose OS calls go through the import table.
    #[cfg(target_os = "linux")]
    let target = NativeTargetContext::for_target(NativeTarget::LinuxX86_64);
    #[cfg(windows)]
    let target = NativeTargetContext::for_target(NativeTarget::WindowsX86_64);
    let source = SourceFile::new("<gc-harness>", "1");
    let expr =
        klassic_syntax::parse_inline_expression("<gc-harness>", "1").expect("trivial source");
    let mut generator = NativeCodeGenerator::new(source, None, target.platform);
    generator.gc_generational = true;
    generator.gc_verify = verify;
    generator.gc_discard_retired = discard;
    generator.gc_epoch_stress = epoch_stress;
    generator.gc_geometry = geometry;
    generator.gc_test = Some(GcTestProgram {
        body,
        arg,
        no_worker_thread: !worker_thread,
        mutators,
    });
    let object = generator.compile(&expr).expect("harness program compiles");
    let bytes = write_executable_for_target(target, object);
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_nanos());
    let path = std::env::temp_dir().join(format!(
        "klassic-harness-{}-{nanos}{}",
        std::process::id(),
        std::env::consts::EXE_SUFFIX
    ));
    std::fs::write(&path, bytes).expect("write harness executable");
    #[cfg(unix)]
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).expect("chmod");
    let output = (0..50)
        .find_map(|attempt| match Command::new(&path).output() {
            Ok(output) => Some(output),
            Err(error) if error.raw_os_error() == Some(26) && attempt < 49 => {
                // ETXTBSY: another test thread forked while the file was open.
                std::thread::sleep(std::time::Duration::from_millis(20));
                None
            }
            Err(error) => panic!("run harness: {error}"),
        })
        .expect("harness ran");
    if let Some(keep) = std::env::var_os("KLASSIC_HARNESS_KEEP") {
        let _ = std::fs::copy(&path, keep);
    }
    let _ = std::fs::remove_file(&path);
    output
}

#[test]
fn leased_young_payload_delays_page_retirement() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::gc_codegen::production::test_support::{emit_collection, emit_payload_lease_probe};

    fn lease(h: &mut H<'_>, release: bool) {
        let runtime = h.g.gc_gen.take().expect("generational runtime");
        emit_payload_lease_probe(h.g, &runtime.labels, release);
        h.g.gc_gen = Some(runtime);
    }

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        let bytes = HEAP_PAGE_BYTES * 3 / 4;
        h.alloc(1, bytes, 0);
        h.alloc(1, bytes, 1);
        h.set_scalar(Src::Raw(0), 0, 41);
        h.set_scalar(Src::Raw(1), 0, 42);
        emit_collection(h.g, &h.l);
        h.settle();
        lease(&mut h, false);
        h.report("cleared_head", |h| h.load(Src::Raw(0), 0));
        h.report("leased_tail", |h| h.load(Src::Raw(1), 0));
        lease(&mut h, true);
        h.report("released_tail", |h| h.load(Src::Raw(1), 0));
    }

    for discard in [false, true] {
        let output = observe(run_configured(probe, 0, false, true, discard));
        // The primary leaves the head page's payload to its next bind
        // (`reclaim::emit_clean_young_page`); a discarding build still
        // clears it in the job.
        let head = if discard { 0 } else { 41 };
        assert_eq!(output.get("cleared_head"), head, "{}", output.text());
        assert_eq!(output.get("leased_tail"), 42, "{}", output.text());
        assert_eq!(output.get("released_tail"), 0, "{}", output.text());
    }
}

#[test]
fn a_reclaimed_young_page_is_zeroed_when_it_is_bound_again() {
    use crate::gc_abi::HEAP_PAGE_BYTES;
    use crate::gc_codegen::production::test_support::emit_collection;

    fn probe(g: &mut NativeCodeGenerator, _: u64) {
        let mut h = H::begin(g);
        let bytes = HEAP_PAGE_BYTES * 3 / 4;
        let last = (bytes / 8 - 1) as u32;
        // Garbage that fills most of a page with nonzero words.
        h.alloc(1, bytes, 0);
        h.set_scalar(Src::Raw(0), 0, 41);
        h.set_scalar(Src::Raw(0), last, 43);
        emit_collection(h.g, &h.l);
        h.settle();
        // This flip completes the reclamation of the page's semispace and
        // hands it back to the allocator, which has not bound a page yet.
        emit_collection(h.g, &h.l);
        h.report("reclaimed_head", |h| h.load(Src::Raw(0), 0));
        h.report("reclaimed_tail", |h| h.load(Src::Raw(0), last));
        h.alloc(1, bytes, 1);
        h.report("same_page", |h| {
            h.value(Src::Raw(0));
            h.g.mov_reg_reg(R::V1, R::V0);
            h.value(Src::Raw(1));
            h.g.xor_reg_reg(R::V0, R::V1);
            h.g.shr_reg_imm8(R::V0, HEAP_PAGE_BYTES.trailing_zeros() as u8);
        });
        h.report("bound_head", |h| h.load(Src::Raw(0), 0));
        h.report("bound_tail", |h| h.load(Src::Raw(0), last));
        h.report("fresh_tail", |h| h.load(Src::Raw(1), last));
    }

    for discard in [false, true] {
        let output = observe(run_configured(probe, 0, false, true, discard));
        let text = output.text();
        // Without discarding, the job leaves the payload to the next bind.
        let (head, tail) = if discard { (0, 0) } else { (41, 43) };
        assert_eq!(output.get("reclaimed_head"), head, "{text}");
        assert_eq!(output.get("reclaimed_tail"), tail, "{text}");
        assert_eq!(output.get("same_page"), 0, "{text}");
        assert_eq!(output.get("bound_head"), 0, "{text}");
        assert_eq!(output.get("bound_tail"), 0, "{text}");
        assert_eq!(output.get("fresh_tail"), 0, "{text}");
    }
}

mod attach;
mod colors;
mod epochs;
mod free_runs;
mod mark_help;
mod masks;
mod pace;
mod reloc_set;
mod remset;
mod remset_lease;
mod reserve;
mod roots;
mod satb;
mod store_fast;
mod young_lane;
