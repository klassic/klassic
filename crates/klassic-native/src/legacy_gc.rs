//! The legacy collector (`--gc=legacy`) as one unit both backends share.
//!
//! `portable_asm` holds the collector's routines; this module holds what ties
//! them together: which cells and labels exist, how the heap starts, which
//! routine calls which, and what `--gc-log` prints. A backend supplies its
//! `PortableAsm`, a way to reserve writable cells, and the labels its own code
//! calls (`MutatorEntries`). Adding a cell or a routine is a change to this
//! file only.

use crate::gc_layout as layout;
use crate::gc_options::GcOptions;
use crate::portable_asm::{self as pa, PortableAsm, Reg};

const STDERR_FD: u64 = 2;

/// Whether the collector stays non-moving. A bisection switch: `true` never
/// enters the Relocate phase and keeps the last mark colour good while idle.
const EVACUATION_OFF: bool = false;

/// The routines generated code calls. The backend creates these labels,
/// because its call sites are emitted before the collector is.
#[derive(Clone, Copy)]
pub(crate) struct MutatorEntries<T: Copy> {
    pub alloc: T,
    pub store_pointer: T,
    pub deep_equal: T,
    pub load_barrier_slow: T,
    pub shadow_push: T,
    pub shadow_pop: T,
}

macro_rules! cells {
    ($($(#[$doc:meta])* $name:ident: $words:expr,)*) => {
        /// The collector's mutable globals, all zero in the image.
        #[derive(Clone, Copy)]
        struct Cells<D: Copy> {
            $($(#[$doc])* $name: D,)*
        }

        impl<D: Copy> Cells<D> {
            fn new(mut reserve: impl FnMut(usize) -> D) -> Self {
                Self { $($name: reserve($words),)* }
            }
        }
    };
}

const REGIONS: usize = layout::GC_RESERVE_REGIONS as usize;

cells! {
    /// Base, bump pointer and end of the current allocation region.
    heap_base: 1,
    heap_top: 1,
    heap_end: 1,
    /// Head of the free-region list, linked through each region's first word.
    free_region_head: 1,
    /// Pointers to the two tables that share one mapping, and their tops.
    mark_worklist: 1,
    mark_worklist_top: 1,
    trace_cursor: 1,
    trace_end: 1,
    shadow_stack: 1,
    shadow_stack_top: 1,
    /// Bump watermark per region; `top == base` means the region is empty.
    region_top: REGIONS,
    /// Base of the whole reservation.
    region_base: 1,
    /// High-water count of regions ever handed out.
    committed_count: 1,
    /// Regions the mutator may touch before a forced collection.
    budget_regions: 1,
    phase: 1,
    /// The current colour and its test mask; the colour registers cache them.
    good_color: 1,
    bad_mask: 1,
    bytes_since_cycle: 1,
    bytes_since_quantum: 1,
    stw_fallback_pending: 1,
    stw_fallbacks: 1,
    /// Live bytes per region, and whether it is from-space this cycle.
    region_live: REGIONS,
    region_fromspace: REGIONS,
    /// Header mark bit and pointer mark colour of the current cycle.
    header_mark: 1,
    mark_color: 1,
    /// To-space bump used by evacuation, separate from the mutator's.
    evac_region_base: 1,
    evac_top: 1,
    evac_end: 1,
    reloc_scan_idx: 1,
    reloc_block: 1,
    relocated_count: 1,
    collect_counter: 1,
    /// `--gc-log` statistics.
    alloc_count: 1,
    bytes_allocated: 1,
    pause_max_ns: 1,
    pause_total_ns: 1,
    pause_start_ns: 1,
}

/// Cells of one program's collector plus the labels its backend calls.
#[derive(Clone, Copy)]
pub(crate) struct LegacyGc<T: Copy, D: Copy> {
    cells: Cells<D>,
    entries: MutatorEntries<T>,
    options: GcOptions,
}

impl<T: Copy, D: Copy> LegacyGc<T, D> {
    /// The cell that counts the roots on the shadow stack.
    pub(crate) fn shadow_stack_top(&self) -> D {
        self.cells.shadow_stack_top
    }

    /// `reserve(n)` returns `n` consecutive zero-initialized qwords.
    pub(crate) fn new(
        entries: MutatorEntries<T>,
        options: GcOptions,
        reserve: impl FnMut(usize) -> D,
    ) -> Self {
        Self {
            cells: Cells::new(reserve),
            entries,
            options,
        }
    }

    /// `entry`: call `routine` with the colour registers loaded, keeping what
    /// they held, for a generator that uses them for itself.
    pub(crate) fn emit_with_colors<E>(&self, out: &mut E, entry: T, routine: T)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        const COLORS: [Reg; 3] = [Reg::ColorStrip, Reg::GoodColor, Reg::BadMask];
        out.bind_text_label(entry);
        for register in COLORS {
            out.push_reg(register);
        }
        self.emit_load_colors(out);
        out.call_label(routine);
        for register in COLORS.into_iter().rev() {
            out.pop_reg(register);
        }
        out.ret();
    }

    fn emit_load_colors<E>(&self, out: &mut E)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        out.mov_imm64(Reg::ColorStrip, layout::GC_COLOR_STRIP);
        for (register, cell) in [
            (Reg::GoodColor, self.cells.good_color),
            (Reg::BadMask, self.cells.bad_mask),
        ] {
            out.mov_data_addr(register, cell);
            out.load_ptr_disp32(register, register, 0);
        }
    }

    /// `portable_asm::emit_gc_load_barrier` for a generator that has no
    /// colour registers: the masks come from their cells through `scratch`.
    pub(crate) fn emit_load_barrier<E>(&self, out: &mut E, slow: T, scratch: Reg)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        let ok = out.create_text_label();
        out.mov_data_addr(scratch, self.cells.bad_mask);
        out.load_ptr_disp32(scratch, scratch, 0);
        out.test_reg_reg(Reg::V0, scratch);
        out.jcc_label(pa::Condition::Equal, ok);
        out.call_label(slow);
        out.bind_text_label(ok);
        out.mov_imm64(scratch, layout::GC_COLOR_STRIP);
        out.and_reg_reg(Reg::V0, scratch);
    }

    /// Map the heap and the tables, install region 0, and seed the colour
    /// registers. Runs before any managed code; clobbers the scratch registers.
    pub(crate) fn emit_startup<E>(&self, out: &mut E)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        let c = &self.cells;
        out.plat_map_zeroed(layout::GC_RESERVE_BYTES);
        for cell in [c.region_base, c.heap_base, c.heap_top, c.region_top] {
            store_cell(out, cell);
        }
        out.mov_imm64(Reg::V1, layout::GC_REGION_SIZE);
        out.add_reg_reg(Reg::V0, Reg::V1);
        store_cell(out, c.heap_end);
        set_cell(out, c.free_region_head, 0);
        set_cell(out, c.committed_count, 1);
        set_cell(out, c.budget_regions, layout::GC_INITIAL_BUDGET_REGIONS);

        out.plat_map_zeroed(layout::GC_TABLES_BYTES);
        store_cell(out, c.shadow_stack);
        out.add_reg_imm32(Reg::V0, (layout::GC_SHADOW_STACK_LEN * 8) as i32);
        store_cell(out, c.mark_worklist);

        // While idle or relocating, a moving collector accepts only R: a
        // pointer still in a mark colour may name a moved object, so its next
        // load must take the slow path and follow the forwarding word.
        let good = match (self.options.poison, EVACUATION_OFF) {
            (true, true) => layout::GC_COLOR_M1,
            (false, true) => layout::GC_COLOR_M0,
            (_, false) => layout::GC_COLOR_R,
        };
        let bad = if self.options.poison {
            layout::GC_COLOR_MASK
        } else if EVACUATION_OFF {
            layout::GC_COLOR_BAD_MASK
        } else {
            layout::GC_COLOR_M0 | layout::GC_COLOR_M1
        };
        set_cell(out, c.good_color, good);
        set_cell(out, c.bad_mask, bad);
        self.emit_load_colors(out);
        // Zero would make the first mark a no-op.
        set_cell(out, c.header_mark, layout::GC_HMARK1);
        set_cell(out, c.mark_color, layout::GC_COLOR_M1);
    }

    /// Emit every routine. Reached only by calls, so this belongs after the
    /// program's own code.
    pub(crate) fn emit_routines<E>(&self, out: &mut E)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        let c = &self.cells;
        let e = &self.entries;
        let GcOptions {
            log,
            stress,
            poison,
            ..
        } = self.options;
        let scan = pa::MarkScanCells {
            top: c.mark_worklist_top,
            cursor: c.trace_cursor,
            end: c.trace_end,
        };
        let tables = pa::RegionTables {
            heap_base: c.heap_base,
            heap_top: c.heap_top,
            region_base: c.region_base,
            region_top: c.region_top,
            committed_count: c.committed_count,
            region_fromspace: c.region_fromspace,
        };
        let pause = pa::PauseCells {
            start_ns: c.pause_start_ns,
            total_ns: c.pause_total_ns,
            max_ns: c.pause_max_ns,
        };

        let collect = out.create_text_label();
        let mark_roots = out.create_text_label();
        let trace = out.create_text_label();
        let sweep = out.create_text_label();
        let clear_all_marks = out.create_text_label();
        let stw_mark_complete = out.create_text_label();
        let drain = out.create_text_label();
        let evacuate = out.create_text_label();
        let acquire_evac_region = out.create_text_label();
        let relocate_start = out.create_text_label();
        let relocate_quantum = out.create_text_label();
        let relocate_finish = out.create_text_label();
        let free_ghost_regions = out.create_text_label();
        let relocate_fix_roots = out.create_text_label();
        let mark_start = out.create_text_label();
        let mark_end = out.create_text_label();
        let mark_visit = out.create_text_label();
        let acquire_region = out.create_text_label();
        let alloc_large = out.create_text_label();
        let grow_budget = out.create_text_label();

        pa::emit_gc_mark_visit(
            out,
            mark_visit,
            pa::MarkWorklist {
                header_mark: c.header_mark,
                worklist: c.mark_worklist,
                worklist_top: c.mark_worklist_top,
                stw_fallback_pending: c.stw_fallback_pending,
            },
        );
        pa::emit_gc_deep_equal(out, e.deep_equal);
        pa::emit_gc_load_barrier_slow(
            out,
            e.load_barrier_slow,
            c.phase,
            c.region_base,
            c.region_fromspace,
            evacuate,
            mark_visit,
        );
        let oom = b"klassic gc: out of memory\n";
        let oom_text = out.const_bytes(oom);
        pa::emit_gc_alloc(
            out,
            e.alloc,
            pa::AllocCells {
                phase: c.phase,
                bytes_since_cycle: c.bytes_since_cycle,
                budget_regions: c.budget_regions,
                bytes_since_quantum: c.bytes_since_quantum,
                mark_scan: scan,
                header_mark: c.header_mark,
                alloc_count: c.alloc_count,
                bytes_allocated: c.bytes_allocated,
                heap_top: c.heap_top,
                heap_end: c.heap_end,
                oom_text,
            },
            pa::AllocTargets {
                mark_start,
                trace,
                mark_end,
                relocate_quantum,
                collect,
                grow_budget,
                acquire_region,
                alloc_large,
            },
            pa::AllocFlags { stress, log },
            oom.len(),
            STDERR_FD,
        );
        pa::emit_gc_collect(
            out,
            collect,
            log,
            pause,
            c.phase,
            pa::CollectTargets {
                stw_mark_complete,
                free_ghost_regions,
                sweep,
                relocate_quantum,
                mark_end,
            },
        );
        pa::emit_gc_mark_roots(
            out,
            mark_roots,
            c.shadow_stack,
            c.shadow_stack_top,
            mark_visit,
        );
        pa::emit_gc_trace(out, trace, scan, c.mark_worklist, mark_visit);
        pa::emit_gc_store_pointer(out, e.store_pointer, c.phase, mark_visit);
        pa::emit_gc_sweep(
            out,
            sweep,
            tables,
            c.collect_counter,
            c.free_region_head,
            c.header_mark,
            c.region_live,
        );
        pa::emit_gc_clear_all_marks(out, clear_all_marks, tables);
        let overflow = b"klassic gc: mark worklist overflow\n";
        let overflow_text = out.const_bytes(overflow);
        pa::emit_gc_stw_mark_complete(
            out,
            stw_mark_complete,
            pa::StwMarkTargets {
                clear_all_marks,
                mark_roots,
                drain,
            },
            c.stw_fallback_pending,
            scan,
            overflow_text,
            overflow.len(),
        );
        pa::emit_gc_drain(out, drain, trace, scan);
        let oversized = b"klassic gc: evacuation object exceeds a region\n";
        let oversized_text = out.const_bytes(oversized);
        pa::emit_gc_evacuate(
            out,
            evacuate,
            pa::EvacBumpCells {
                evac_top: c.evac_top,
                evac_end: c.evac_end,
                relocated_count: c.relocated_count,
            },
            acquire_evac_region,
            oversized_text,
            oversized.len(),
            STDERR_FD,
        );
        let exhausted = b"klassic gc: evacuation exhausted the heap reservation\n";
        let exhausted_text = out.const_bytes(exhausted);
        pa::emit_gc_acquire_evac_region(
            out,
            acquire_evac_region,
            pa::EvacRegionCells {
                evac_region_base: c.evac_region_base,
                evac_top: c.evac_top,
                evac_end: c.evac_end,
                region_base: c.region_base,
                region_top: c.region_top,
                committed_count: c.committed_count,
                free_region_head: c.free_region_head,
            },
            exhausted_text,
            exhausted.len(),
            STDERR_FD,
        );
        pa::emit_gc_relocate_start(
            out,
            relocate_start,
            pa::RelocateStartCells {
                good_color: c.good_color,
                bad_mask: c.bad_mask,
                free_region_head: c.free_region_head,
                budget_regions: c.budget_regions,
                committed_count: c.committed_count,
                heap_base: c.heap_base,
                region_base: c.region_base,
                region_top: c.region_top,
                region_live: c.region_live,
                region_fromspace: c.region_fromspace,
                evac_region_base: c.evac_region_base,
                evac_top: c.evac_top,
                evac_end: c.evac_end,
                reloc_scan_idx: c.reloc_scan_idx,
                reloc_block: c.reloc_block,
                bytes_since_quantum: c.bytes_since_quantum,
                phase: c.phase,
                bytes_since_cycle: c.bytes_since_cycle,
            },
            relocate_fix_roots,
            EVACUATION_OFF,
            poison,
        );
        pa::emit_gc_relocate_quantum(
            out,
            relocate_quantum,
            tables,
            pa::RelocQuantumCells {
                reloc_scan_idx: c.reloc_scan_idx,
                reloc_block: c.reloc_block,
                header_mark: c.header_mark,
            },
            evacuate,
            relocate_finish,
        );
        pa::emit_gc_relocate_finish(
            out,
            relocate_finish,
            tables,
            c.evac_region_base,
            c.evac_top,
            c.phase,
            c.bytes_since_cycle,
        );
        pa::emit_gc_free_ghost_regions(
            out,
            free_ghost_regions,
            tables,
            c.free_region_head,
            c.region_live,
        );
        pa::emit_gc_relocate_fix_roots(
            out,
            relocate_fix_roots,
            c.shadow_stack,
            c.shadow_stack_top,
            c.region_base,
            c.region_fromspace,
            evacuate,
        );
        pa::emit_gc_mark_start(
            out,
            mark_start,
            log,
            pause,
            pa::MarkStartCells {
                header_mark: c.header_mark,
                good_color: c.good_color,
                bad_mask: c.bad_mask,
                mark_color: c.mark_color,
                scan,
                phase: c.phase,
            },
            mark_roots,
            pa::MarkColorMode {
                evac_off: EVACUATION_OFF,
                poison,
            },
        );
        pa::emit_gc_mark_end(
            out,
            mark_end,
            log,
            pause,
            pa::MarkEndTargets {
                drain,
                stw_mark_complete,
                free_ghost_regions,
                sweep,
                relocate_start,
            },
            c.stw_fallback_pending,
            c.stw_fallbacks,
        );
        pa::emit_gc_acquire_region(
            out,
            acquire_region,
            tables,
            c.free_region_head,
            c.budget_regions,
            c.heap_end,
        );
        pa::emit_gc_alloc_large(
            out,
            alloc_large,
            tables,
            c.budget_regions,
            c.free_region_head,
        );
        pa::emit_gc_grow_budget(out, grow_budget, c.committed_count, c.budget_regions);

        let overflow = b"klassic gc: shadow stack overflow\n";
        let overflow_text = out.const_bytes(overflow);
        pa::emit_gc_shadow_push_runtime(
            out,
            e.shadow_push,
            c.shadow_stack,
            c.shadow_stack_top,
            overflow_text,
            overflow.len(),
        );
        let underflow = b"klassic gc: shadow stack underflow\n";
        let underflow_text = out.const_bytes(underflow);
        pa::emit_gc_shadow_pop_runtime(
            out,
            e.shadow_pop,
            c.shadow_stack_top,
            underflow_text,
            underflow.len(),
        );
    }

    /// `--gc-log`: the statistics line, written to stderr before a normal exit.
    pub(crate) fn emit_exit_report<E>(&self, out: &mut E)
    where
        E: PortableAsm<TextLabel = T, DataLabel = D>,
    {
        if !self.options.log {
            return;
        }
        let c = &self.cells;
        for (name, cell) in [
            (b"gc: collections=".as_slice(), c.collect_counter),
            (b" allocs=", c.alloc_count),
            (b" bytes=", c.bytes_allocated),
            (b" max_pause_ns=", c.pause_max_ns),
            (b" total_pause_ns=", c.pause_total_ns),
            (b" stw_fallbacks=", c.stw_fallbacks),
            (b" committed=", c.committed_count),
            (b" relocated=", c.relocated_count),
        ] {
            out.plat_report_text(name);
            out.mov_data_addr(Reg::V0, cell);
            out.load_ptr_disp32(Reg::V0, Reg::V0, 0);
            out.plat_report_number();
        }
        out.plat_report_text(b"\n");
    }
}

/// `cell = V0`, through V10.
fn store_cell<E: PortableAsm>(out: &mut E, cell: E::DataLabel) {
    out.mov_data_addr(Reg::V10, cell);
    out.store_ptr_disp32(Reg::V10, 0, Reg::V0);
}

fn set_cell<E: PortableAsm>(out: &mut E, cell: E::DataLabel, value: u64) {
    out.mov_imm64(Reg::V0, value);
    store_cell(out, cell);
}
