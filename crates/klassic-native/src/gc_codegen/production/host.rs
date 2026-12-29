//! The part of a backend's generational wiring that does not depend on the
//! backend: creating the labels and diagnostics from the flags, listing the
//! collector threads to start, and writing the exit report. A backend adds
//! its operating-system leaves and its own calling conventions.
use super::stats::{
    ASSUMPTION_EVENT_START, assumption_count_offset, assumption_log_fields, log_delimiters,
    log_fields,
};
use super::*;
use crate::gc_options::GcOptions;

/// The labels and platform facts a backend brings to `prepare`.
pub(crate) struct Host<T> {
    /// Entry points its call sites already use.
    pub alloc: T,
    pub field_store: T,
    /// Where a program goes that has used up its stack.
    pub stack_overflow: T,
    /// Rendezvous leaves, when the program can start threads.
    pub mutators: Option<MutatorHooks<T>>,
    /// Each collector thread needs a park routine of its own (Windows).
    pub separate_parks: bool,
    /// Released pages must be committed again before use (not on Linux).
    pub recommit: bool,
    /// Memory can be reserved and is committed separately (Windows).
    pub reserves: bool,
}

/// Create every label and diagnostic for one program. `runtime` is the
/// writable cell that will hold the runtime's address.
pub(crate) fn prepare<E: PortableAsm>(
    a: &mut E,
    options: &GcOptions,
    host: Host<E::TextLabel>,
    runtime: E::DataLabel,
) -> (Labels<E::TextLabel>, Data<E::DataLabel>) {
    let map = a.create_text_label();
    let backend = Backend {
        field_store: host.field_store,
    };
    let park = a.create_text_label();
    let mut park_for = || {
        if host.separate_parks {
            a.create_text_label()
        } else {
            park
        }
    };
    let (park_reclaimer, park_scanner, park_mark_extra) = (park_for(), park_for(), park_for());
    let hooks = WorkerHooks {
        spawn: a.create_text_label(),
        spawn_reclaimer: a.create_text_label(),
        spawn_scanner: (options.geometry.worker_limit >= 3).then(|| a.create_text_label()),
        spawn_mark_extra: (options.geometry.worker_limit >= 4).then(|| a.create_text_label()),
        clock: options.clock.then(|| Clock {
            spawn: a.create_text_label(),
            entry: a.create_text_label(),
            sleeps: !host.separate_parks,
        }),
        park,
        park_reclaimer,
        park_scanner,
        park_mark_extra,
        doze: a.create_text_label(),
        relax: a.create_text_label(),
        lock_wait: a.create_text_label(),
        lock_wake: a.create_text_label(),
    };
    let mut labels = Labels::new(|| a.create_text_label(), map, host.alloc, backend)
        .with_timing(options.log)
        .with_worker(hooks, || a.create_text_label());
    labels.verify_heap = options.verify;
    labels.poison = options.poison;
    labels.epoch_stress = options.epoch_stress;
    labels.pause_samples = options.pause_samples;
    labels.cycle_events = options.log_json;
    labels.geo = options.geometry;
    labels.mutators = host.mutators;
    labels.stack_overflow = Some(host.stack_overflow);
    if options.geometry.uncommit.is_some() {
        labels.uncommit = Some(UncommitLabels::new(|| a.create_text_label(), host.recommit));
    }
    if host.reserves {
        labels.commit = Some(CommitLabels::new(|| a.create_text_label()));
    }
    let data = Data {
        runtime,
        fail_text: a.const_bytes(FAIL_TEXT),
        invalid_field_text: a.const_bytes(INVALID_FIELD_TEXT),
        missing_heap_target_text: a.const_bytes(MISSING_HEAP_TARGET_TEXT),
        oom_text: a.const_bytes(OOM_TEXT),
        metadata_oom_text: a.const_bytes(METADATA_OOM_TEXT),
        too_large_text: a.const_bytes(TOO_LARGE_TEXT),
        old_full_text: a.const_bytes(OLD_FULL_TEXT),
        recommit_text: labels
            .uncommit
            .and_then(|uncommit| uncommit.recommit)
            .map(|_| a.const_bytes(RECOMMIT_TEXT)),
    };
    (labels, data)
}

/// A thread the backend must be able to start.
pub(crate) struct WorkerSpawn<T> {
    /// Label of the leaf that starts it: `() -> V0 = 1`, or 0 if it did not.
    pub leaf: T,
    /// Where the thread begins.
    pub entry: T,
    /// Do not start it on fewer processors than this (0: always start).
    pub minimum_cpus: u8,
}

impl<T: Copy> Labels<T> {
    pub(crate) fn worker_spawns(&self) -> Vec<WorkerSpawn<T>> {
        let Some(worker) = &self.worker else {
            return Vec::new();
        };
        let hooks = &worker.hooks;
        let clock = hooks.clock.map(|clock| WorkerSpawn {
            leaf: clock.spawn,
            entry: clock.entry,
            minimum_cpus: 0,
        });
        [
            (Some(hooks.spawn), worker.entry, 0),
            (Some(hooks.spawn_reclaimer), worker.reclaim_entry, 0),
            (hooks.spawn_scanner, worker.scanner_entry, 4),
            (hooks.spawn_mark_extra, worker.mark_extra_entry, 5),
        ]
        .into_iter()
        .filter_map(|(leaf, entry, minimum_cpus)| {
            Some(WorkerSpawn {
                leaf: leaf?,
                entry,
                minimum_cpus,
            })
        })
        .chain(clock)
        .collect()
    }
}

/// What a normal exit does under the reporting flags: publish the pending
/// object and verify the heap, then write the statistics.
pub(crate) fn emit_exit_report<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    data: &Data<E::DataLabel>,
    options: &GcOptions,
) {
    if !options.log && !options.verify {
        return;
    }
    a.call_label(l.verify);
    if !options.log {
        return;
    }
    let cell = data.runtime;
    let geometry = &options.geometry;
    if options.log_json {
        a.call_label(l.seal_cycle_events);
    }
    a.call_label(l.summarize_old_mark);
    let (start, end) = log_delimiters(options.log_json);
    emit_fields(a, cell, start, end, log_fields(options.log_json));
    if options.log_json && geometry.has_assumptions() {
        let done = a.create_text_label();
        load_field(a, cell, assumption_count_offset());
        a.test_reg_reg(R::V0, R::V0);
        a.jcc_label(C::Equal, done);
        emit_fields(
            a,
            cell,
            ASSUMPTION_EVENT_START,
            end,
            assumption_log_fields(),
        );
        a.bind_text_label(done);
    }
    if options.pause_samples {
        emit_samples(
            a,
            cell,
            pause_sample_offsets(geometry),
            [PAUSE_SAMPLE_START, PAUSE_SAMPLE_STOPPED],
        );
        emit_samples(
            a,
            cell,
            park_sample_offsets(geometry),
            [PARK_SAMPLE_START, PARK_SAMPLE_DURATION],
        );
        emit_samples(
            a,
            cell,
            stall_sample_offsets(geometry),
            [STALL_SAMPLE_START, STALL_SAMPLE_DURATION],
        );
    }
    if options.log_json {
        emit_samples(a, cell, cycle_event_offsets(geometry), CYCLE_EVENT_FIELDS);
    }
}

/// `V0 = runtime[offset]`.
fn load_field<E: PortableAsm>(a: &mut E, cell: E::DataLabel, offset: i32) {
    a.mov_data_addr(R::V0, cell);
    a.load_ptr(R::V0, R::V0, 0);
    a.load_ptr(R::V0, R::V0, offset);
}

fn emit_fields<E: PortableAsm>(
    a: &mut E,
    cell: E::DataLabel,
    start: &[u8],
    end: &[u8],
    fields: impl Iterator<Item = (String, i32, bool)>,
) {
    a.plat_report_text(start);
    for (name, offset, inverted) in fields {
        a.plat_report_text(name.as_bytes());
        load_field(a, cell, offset);
        if inverted {
            // A minimum is stored inverted, so zero means "none yet".
            let none = a.create_text_label();
            a.test_reg_reg(R::V0, R::V0);
            a.jcc_label(C::Equal, none);
            a.mov_reg_reg(R::V1, R::V0);
            a.mov_imm64(R::V0, u64::MAX);
            a.sub_reg_reg(R::V0, R::V1);
            a.bind_text_label(none);
        }
        a.plat_report_number();
    }
    a.plat_report_text(end);
}

/// One JSON line per sample: `N` consecutive qwords, each after its prefix.
fn emit_samples<E: PortableAsm, const N: usize>(
    a: &mut E,
    cell: E::DataLabel,
    (samples, len): (i32, i32),
    fields: [&[u8]; N],
) {
    let next = a.create_text_label();
    let done = a.create_text_label();
    // V6 = the current sample, V3 = samples left; the stack keeps both over
    // the report calls.
    a.mov_data_addr(R::V6, cell);
    a.load_ptr(R::V6, R::V6, 0);
    a.load_ptr(R::V3, R::V6, len);
    a.add_reg_imm32(R::V6, samples);
    a.bind_text_label(next);
    a.test_reg_reg(R::V3, R::V3);
    a.jcc_label(C::Equal, done);
    for (index, prefix) in fields.into_iter().enumerate() {
        a.push_reg(R::V3);
        a.push_reg(R::V6);
        a.plat_report_text(prefix);
        a.pop_reg(R::V6);
        a.push_reg(R::V6);
        a.load_ptr(R::V0, R::V6, (index * 8) as i32);
        a.plat_report_number();
        a.pop_reg(R::V6);
        a.pop_reg(R::V3);
    }
    a.push_reg(R::V3);
    a.push_reg(R::V6);
    a.plat_report_text(PAUSE_SAMPLE_END);
    a.pop_reg(R::V6);
    a.pop_reg(R::V3);
    a.add_reg_imm32(R::V6, (N * 8) as i32);
    a.sub_reg_imm8(R::V3, 1);
    a.jmp_label(next);
    a.bind_text_label(done);
}
