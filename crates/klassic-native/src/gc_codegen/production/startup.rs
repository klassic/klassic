//! M-G startup: map the runtime block and heap, prepare pages, descriptors
//! and root storage.
use super::*;
use crate::gc_abi::Generation;

pub(super) fn emit_startup<E: PortableAsm>(
    a: &mut E,
    l: &Labels<E::TextLabel>,
    runtime: E::DataLabel,
    pre_touch: bool,
) {
    let g = &l.geo;
    a.bind_text_label(l.startup);
    a.push_reg(R::V3);
    // Metadata mapping; the runtime block sits at its start.
    a.mov_imm64(
        R::V7,
        if l.cycle_events {
            g.layout.total
        } else if l.pause_samples {
            g.layout.cycle_events
        } else {
            super::round_up(g.layout.pause_samples, 4096)
        },
    );
    a.call_label(l.map);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, l.oom);
    a.mov_reg_reg(R::V3, R::V0);
    a.mov_data_addr(R::V1, runtime);
    a.store_ptr_disp32(R::V1, 0, R::V3);
    // Heap mapping: offset 0 is never a page, so page i starts at (i+1) pages.
    a.mov_imm64(R::V7, g.heap_bytes);
    a.call_label(l.heap_map.unwrap_or(l.map));
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::Equal, l.oom);
    a.store_ptr_disp32(R::V3, d(RT_HEAP_BASE), R::V0);
    if pre_touch {
        emit_pre_touch(a, g);
    }
    // The single mutator: ABI version, Running (0), thread 1, initial phase.
    store_rt_imm(a, RT_CTX, u64::from(ABI_VERSION));
    store_rt_imm(a, RT_CTX + offset_of!(MutatorContext, thread_id), 1);
    store_rt_imm(a, RT_IDENTITY_HIGH, 1);
    // Page table: every page READY, owning its start bitmap and forward table.
    let page = |field: usize| d(field);
    a.load_ptr_disp32(R::V1, R::V3, d(RT_HEAP_BASE));
    lea_rt(a, R::V8, g.layout.pages as usize);
    lea_rt(a, R::V10, g.layout.starts as usize);
    lea_rt(a, R::V11, g.layout.tables as usize);
    lea_rt(a, R::V2, g.layout.cells as usize);
    a.mov_imm64(R::V6, HEAP_PAGE_BYTES);
    a.mov_imm64(R::V7, 1);
    a.mov_imm64(R::V9, 0);
    let fill = a.create_text_label();
    a.bind_text_label(fill);
    a.mov_reg_reg(R::V0, R::V9);
    a.shl_reg_imm8(R::V0, 3);
    a.add_reg_reg(R::V0, R::V3);
    a.store_ptr_disp32(R::V0, g.layout.young_slots as i32, R::V8);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, heap_base)), R::V1);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, start)), R::V6);
    a.store_ptr_disp32(
        R::V8,
        page(offset_of!(AllocationPage, allocated_top)),
        R::V6,
    );
    a.mov_reg_reg(R::V0, R::V6);
    a.add_reg_imm32(R::V0, imm(HEAP_PAGE_BYTES));
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, limit)), R::V0);
    a.mov_reg_reg(R::V0, R::V9);
    a.add_reg_imm32(R::V0, 1);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, incarnation)), R::V0);
    a.store_ptr_disp32(
        R::V8,
        page(offset_of!(AllocationPage, identity_base)),
        R::V7,
    );
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, run_head)), R::V9);
    a.mov_imm64(R::V0, PAGE_READY);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, state)), R::V0);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, starts)), R::V10);
    a.mov_imm64(R::V0, STARTS_WORDS);
    a.store_ptr_disp32(R::V8, page(offset_of!(AllocationPage, starts_words)), R::V0);
    a.store_ptr_disp32(
        R::V8,
        page(offset_of!(AllocationPage, forward_table)),
        R::V11,
    );
    a.store_ptr_disp32(R::V11, d(offset_of!(ForwardTable, cells)), R::V2);
    a.mov_imm64(R::V0, CELLS_PER_PAGE);
    a.store_ptr_disp32(R::V11, d(offset_of!(ForwardTable, capacity)), R::V0);
    a.add_reg_imm32(R::V8, d(size_of::<AllocationPage>()));
    a.add_reg_imm32(R::V10, imm(STARTS_WORDS * 8));
    a.add_reg_imm32(R::V11, d(size_of::<ForwardTable>()));
    a.add_reg_imm32(R::V2, imm(CELLS_PER_PAGE * size_of::<ForwardCell>() as u64));
    a.add_reg_imm32(R::V6, imm(HEAP_PAGE_BYTES));
    a.add_reg_imm32(R::V7, imm(IDENTITY_STRIDE));
    a.add_reg_imm32(R::V9, 1);
    a.cmp_reg_imm32(R::V9, imm(g.pages));
    a.jcc_label(C::Below, fill);
    store_rt_addr(a, RT_YOUNG_SLOTS, g.layout.young_slots as usize);
    store_rt_addr(
        a,
        offset_of!(Runtime, page_metadata),
        g.layout.page_generations as usize,
    );
    // The zero-initialized first Young half uses generation and domain
    // zero. The other regions store the generation in bit zero and the
    // bitmap epoch domain in the remaining bits.
    lea_rt(a, R::V8, (g.layout.page_generations + g.half * 8) as usize);
    for (domain, count, generation) in [
        (1, g.half, Generation::Young),
        (2, g.old_pages / 2, Generation::Old),
        (3, g.old_pages / 2, Generation::Old),
    ] {
        let next = a.create_text_label();
        a.mov_imm64(R::V9, count);
        a.mov_imm64(R::V0, (domain << 1) | generation as u64);
        a.bind_text_label(next);
        a.store_ptr_disp32(R::V8, 0, R::V0);
        a.add_reg_imm32(R::V8, 8);
        a.sub_reg_imm8(R::V9, 1);
        a.test_reg_reg(R::V9, R::V9);
        a.jcc_label(C::NotEqual, next);
    }
    // Mark-record arena covering every possible object.
    store_rt_addr(
        a,
        RT_MARKS + offset_of!(MarkArena, records),
        g.layout.marks as usize,
    );
    store_rt_imm(
        a,
        RT_MARKS + offset_of!(MarkArena, capacity),
        g.half * CELLS_PER_PAGE,
    );
    store_rt_imm(a, RT_SPACE_END, g.half);
    store_rt_imm(a, RT_BOUNDS, g.half << 32);
    store_rt_imm(a, RT_OLD_TOP, g.young_end);
    store_rt_imm(a, RT_OLD_BASE, g.young_end);
    store_rt_imm(a, RT_REMSET_BASE, g.layout.remset);
    for age in 1..=MAX_YOUNG_AGE {
        store_rt_imm(
            a,
            RT_SURVIVOR + (age - 1) * size_of::<MarkRecord>() + offset_of!(MarkRecord, age),
            age as u64,
        );
    }
    store_rt_imm(a, RT_PROMOTION_AGE, 1);
    store_rt_imm(a, RT_YOUNG_ALLOCATION_EPOCH, 1);
    store_rt_imm(a, RT_MARK_TRIGGER_PAGES, g.mark_trigger_pages);
    super::root_window::startup(a, g);
    super::uncommit::startup(a, l);
    super::reserve::startup(a, g);
    super::pace::calibrate(a);
    super::mark_bits::initialize(a);
    super::mark::reset_old_trigger(a, g);
    store_rt_imm(a, RT_FIELD_COLOR, super::fields::initial_field_color());
    if l.epoch_stress {
        super::epoch_wrap::stress(a, g);
    }
    // Builtin descriptors; raw bytes (id 1) is the only one M-G1 allocates.
    lea_rt(a, R::V7, RT_BUILTINS);
    a.call_label(l.builtin_prepare);
    // Root storage: one unregistered segment owned by thread 1, scope 1.
    store_rt_imm(a, RT_SPEC + offset_of!(RootStorageSpec, owner), 1);
    store_rt_imm(a, RT_SPEC + offset_of!(RootStorageSpec, cells), ROOT_CELLS);
    store_rt_imm(
        a,
        RT_SPEC + offset_of!(RootStorageSpec, entries),
        JOURNAL_ENTRIES,
    );
    store_rt_imm(
        a,
        RT_SPEC + offset_of!(RootStorageSpec, bytes),
        g.layout.roots_bytes,
    );
    lea_rt(a, R::V7, g.layout.roots as usize);
    lea_rt(a, R::V6, RT_SPEC);
    a.call_label(l.root_storage_prepare);
    a.test_reg_reg(R::V0, R::V0);
    a.jcc_label(C::NotEqual, l.fail);
    lea_rt(
        a,
        R::V1,
        g.layout.roots as usize + offset_of!(RootStorage, segment),
    );
    a.store_ptr_disp32(R::V3, d(RT_SEGMENT), R::V1);
    a.mov_imm64(R::V0, SEGMENT_SCOPE);
    a.store_ptr_disp32(R::V1, d(offset_of!(RootSegment, scope)), R::V0);
    a.mov_imm64(R::V0, ROOT_SEGMENT_ACTIVE);
    a.store_ptr_disp32(R::V1, d(offset_of!(RootSegment, state)), R::V0);
    a.store_ptr_disp32(
        R::V3,
        d(RT_ALLOC_ROOT + offset_of!(RootRequest, segment)),
        R::V1,
    );
    a.store_ptr_disp32(
        R::V3,
        d(RT_FRAME_ROOT + offset_of!(RootRequest, segment)),
        R::V1,
    );
    store_rt_addr(
        a,
        RT_JOURNAL,
        g.layout.roots as usize + offset_of!(RootStorage, journal),
    );
    // Allocation requests: raw-bytes descriptor, result, mark arena.
    store_rt_addr(
        a,
        RT_REQUEST + offset_of!(AllocationRequest, descriptor),
        RT_BUILTINS + 8,
    );
    store_rt_addr(
        a,
        RT_REQUEST + offset_of!(AllocationRequest, output),
        RT_RESULT,
    );
    store_rt_addr(
        a,
        RT_REQUEST + offset_of!(AllocationRequest, marks),
        RT_MARKS,
    );
    store_rt_addr(
        a,
        RT_INTO + offset_of!(AllocationInto, allocation),
        RT_REQUEST,
    );
    store_rt_addr(a, RT_INTO + offset_of!(AllocationInto, root), RT_ALLOC_ROOT);
    // Cell 0 is the allocation scratch root; frame roots use cells 1...
    root_step(a, l, RT_ALLOC_ROOT, ROOT_RESERVE);
    a.load_ptr_disp32(R::V0, R::V3, d(RT_SEGMENT));
    a.load_ptr_disp32(R::V1, R::V0, d(offset_of!(RootSegment, cells)));
    a.store_ptr_disp32(R::V3, d(RT_CELLS), R::V1);
    a.store_ptr_disp32(R::V3, d(RT_CELL_TOP), R::V1);
    a.add_reg_imm32(R::V1, d(size_of::<RootCell>()));
    a.store_ptr_disp32(R::V3, d(RT_CELL_LIMIT), R::V1);
    threads::init_main(a);
    if l.poison {
        store_rt_imm(a, super::masks::POISON, 1);
    }
    super::masks::publish(a);
    super::director::start_allocation_sample(a, g);
    if g.soft_max != 0 {
        a.mov_imm64(R::V0, 0);
        super::director::update_soft_target(a, g);
    }
    super::worker::emit_spawn_call(a, l);
    a.pop_reg(R::V3);
    a.ret();
}

/// Touch the heap mapping before workers start. A 4 KiB stride also
/// covers native pages larger than 4 KiB. Offset zero stays reserved.
fn emit_pre_touch<E: PortableAsm>(a: &mut E, g: &HeapGeometry) {
    const STRIDE: i32 = 4096;
    let touch = a.create_text_label();
    a.mov_reg_reg(R::V1, R::V0);
    a.add_reg_imm32(R::V1, imm(g.heap_bytes));
    a.add_reg_imm32(R::V0, imm(HEAP_PAGE_BYTES));
    a.mov_imm64(R::V2, 0);
    a.bind_text_label(touch);
    a.store_ptr_disp32(R::V0, 0, R::V2);
    a.add_reg_imm32(R::V0, STRIDE);
    a.cmp_reg_reg(R::V0, R::V1);
    a.jcc_label(C::Below, touch);
    store_rt_imm(a, RT_PRETOUCHED_BYTES, g.heap_bytes - HEAP_PAGE_BYTES);
}
