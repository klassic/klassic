//! Completion plan step 4.4: a thread the runtime did not start (a raw
//! `clone` with an FS base of its own on Linux, a `CreateThread` thread
//! with a value of its own in the mutator TLS slot on Windows) attaches,
//! allocates, roots and reads across collections it runs itself, and
//! detaches, on the real emitted runtime.
use super::H;
use crate::gc_codegen::production::test_support::{Counter, emit_collection};
use crate::portable_asm::{PortableAsm, Reg as R};
use crate::{NativeCodeGenerator, Reg};

const MAGIC: u64 = 0x5eed_0001;
#[cfg(target_os = "linux")]
const STACK: u64 = 1 << 20;
/// CLONE_VM | FS | FILES | SIGHAND | THREAD | SYSVSEM: no SETTLS, so the
/// thread starts with the parent's FS base, as foreign code would have.
#[cfg(target_os = "linux")]
const FLAGS: u64 = 0x0005_0f00;

/// Words shared with the attached thread: done flag, attach result, the
/// payload it read after its collections, whether its object had moved,
/// and the live thread count it saw after detaching.
const DONE: i32 = 0;
const ATTACHED: i32 = 8;
const PAYLOAD: i32 = 16;
const MOVED: i32 = 24;
/// The FS base (or TLS slot value) the thread reads back after detaching.
const FS_AFTER: i32 = 32;
/// The thread's own FS base (or TLS slot value): a page of the mapping
/// above the shared words.
const OWN_FS: i32 = 4096;
/// The main thread's frame slot that holds the shared mapping.
const SHARED_SLOT: i32 = 8 * 35;

fn probe(g: &mut NativeCodeGenerator, _: u64) {
    let mut h = H::begin(g);
    let t =
        h.g.gc_gen
            .as_ref()
            .and_then(|r| r.threads)
            .expect("thread leaves");
    let child = h.g.asm.create_text_label();
    let wait = h.g.asm.create_text_label();
    let joined = h.g.asm.create_text_label();
    let skip = h.g.asm.create_text_label();
    h.report_counter("collections_before", Counter::Collections);
    start_thread(h.g, child);
    // The main thread waits blocked, so the attached thread's collections
    // need not stop it.
    h.g.asm.call_label(t.block);
    h.g.asm.bind_text_label(wait);
    h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rbp, -SHARED_SLOT);
    h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, DONE);
    h.g.asm.test_reg_reg(Reg::Rax, Reg::Rax);
    h.g.asm.jcc_label(crate::Condition::NotEqual, joined);
    yield_now(h.g);
    h.g.asm.jmp_label(wait);
    h.g.asm.bind_text_label(joined);
    h.g.asm.call_label(t.unblock);
    h.report("fs_restored", |h| {
        h.g.asm.load_ptr_disp32(Reg::Rcx, Reg::Rbp, -SHARED_SLOT);
        h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rcx, FS_AFTER);
        h.g.asm.sub_reg_reg(Reg::Rax, Reg::Rcx);
    });
    for (name, offset) in [
        ("attached", ATTACHED),
        ("payload", PAYLOAD),
        ("moved", MOVED),
    ] {
        h.report(name, |h| {
            h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rbp, -SHARED_SLOT);
            h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, offset);
        });
    }
    h.report_counter("collections_after", Counter::Collections);
    h.report("live_threads", |h| {
        let o = crate::gc_codegen::production::thread_offsets();
        h.g.load_ptr_disp32(R::V0, R::V3, o.live);
    });
    h.g.asm.jmp_label(skip);

    // The attached thread: no FS of its own until `attach`.
    h.g.asm.bind_text_label(child);
    child_prologue(h.g);
    let done = h.g.asm.create_text_label();
    // An FS base (or TLS slot value) of its own, as foreign code would have.
    set_own(h.g);
    h.g.asm.call_label(t.attach);
    shared_in_child(h.g);
    h.g.asm.store_ptr_disp32(Reg::Rcx, ATTACHED, Reg::Rax);
    h.g.asm.test_reg_reg(Reg::Rax, Reg::Rax);
    h.g.asm.jcc_label(crate::Condition::Equal, done);
    // Allocate a record, store a scalar and root it in a cell of its own.
    h.reload();
    h.g.mov_imm64(R::V7, 16);
    h.g.mov_imm64(R::V6, 2);
    h.g.call_label(h.l.alloc);
    h.g.mov_imm64(R::V1, MAGIC);
    h.g.store_ptr_disp32(R::V0, 8, R::V1);
    h.g.asm.store_ptr_disp32(Reg::Rbp, -8, Reg::Rax);
    h.g.asm.store_ptr_disp32(Reg::Rbp, -16, Reg::Rax);
    h.g.asm.lea_disp32(Reg::Rax, Reg::Rbp, -8);
    h.g.call_label(h.l.root_adopt);
    // Its own collections move the record (Young, then promoted).
    for _ in 0..3 {
        h.reload();
        emit_collection(h.g, &h.l);
    }
    h.reload();
    h.g.asm.load_ptr_disp32(Reg::Rax, Reg::Rbp, -8);
    h.g.call_label(h.l.root_load);
    shared_in_child(h.g);
    h.g.asm.load_ptr_disp32(Reg::Rdx, Reg::Rax, 8);
    h.g.asm.store_ptr_disp32(Reg::Rcx, PAYLOAD, Reg::Rdx);
    h.g.asm.load_ptr_disp32(Reg::Rdx, Reg::Rbp, -16);
    h.g.asm.sub_reg_reg(Reg::Rax, Reg::Rdx);
    h.g.asm.store_ptr_disp32(Reg::Rcx, MOVED, Reg::Rax);
    h.g.call_label(h.l.root_pop);
    h.g.asm.call_label(t.detach);
    read_own(h.g);
    h.g.asm.bind_text_label(done);
    shared_in_child(h.g);
    h.g.asm.mov_imm64(Reg::Rax, 1);
    h.g.asm.store_ptr_disp32(Reg::Rcx, DONE, Reg::Rax);
    exit_thread(h.g);
    h.g.asm.bind_text_label(skip);
}

#[test]
fn a_foreign_thread_attaches_allocates_and_detaches() {
    let output = super::run_with_mutators(probe, 0);
    let text = output.text();
    assert_eq!(output.get("attached"), 1, "{text}");
    assert_eq!(output.get("payload"), MAGIC as i64, "{text}");
    assert_ne!(output.get("moved"), 0, "{text}");
    assert!(
        output.get("collections_after") >= output.get("collections_before") + 3,
        "{text}"
    );
    assert_eq!(output.get("live_threads"), 0, "{text}");
    assert_eq!(output.get("fs_restored"), i64::from(OWN_FS), "{text}");
}

/// Map the shared words and a stack, keep the base in the main frame, and
/// start the thread at `child` with no FS base of its own yet.
#[cfg(target_os = "linux")]
fn start_thread(g: &mut NativeCodeGenerator, child: crate::TextLabel) {
    // mmap(0, STACK, RW, PRIVATE | ANON).
    g.asm.mov_imm64(Reg::Rdi, 0);
    g.asm.mov_imm64(Reg::Rsi, STACK);
    g.asm.mov_imm64(Reg::Rdx, 3);
    g.asm.mov_imm64(Reg::R10, 0x22);
    g.asm.mov_imm64(Reg::R8, u64::MAX);
    g.asm.mov_imm64(Reg::R9, 0);
    g.asm.mov_imm64(Reg::Rax, 9);
    g.asm.syscall();
    // The mapping's lowest words are shared; the main thread keeps its
    // base in a frame slot, the thread finds it below its stack.
    g.asm.store_ptr_disp32(Reg::Rbp, -SHARED_SLOT, Reg::Rax);
    g.asm.mov_reg_reg(Reg::Rsi, Reg::Rax);
    g.asm.add_reg_imm32(Reg::Rsi, (STACK - 64) as i32);
    g.asm.mov_imm64(Reg::Rdi, FLAGS);
    g.asm.mov_imm64(Reg::Rdx, 0);
    g.asm.mov_imm64(Reg::R10, 0);
    g.asm.mov_imm64(Reg::R8, 0);
    g.asm.mov_imm64(Reg::Rax, 56);
    g.asm.syscall();
    g.asm.test_reg_reg(Reg::Rax, Reg::Rax);
    g.asm.jcc_label(crate::Condition::Equal, child);
}

#[cfg(target_os = "linux")]
fn yield_now(g: &mut NativeCodeGenerator) {
    g.asm.mov_imm64(Reg::Rax, 24); // sched_yield
    g.asm.syscall();
}

#[cfg(target_os = "linux")]
fn child_prologue(g: &mut NativeCodeGenerator) {
    g.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
    g.asm.sub_reg_imm32(Reg::Rsp, 64);
}

/// rcx = the shared words, from the attached thread's rbp (the top of the
/// mapping less 64 bytes).
#[cfg(target_os = "linux")]
fn shared_in_child(g: &mut NativeCodeGenerator) {
    g.asm.mov_reg_reg(Reg::Rcx, Reg::Rbp);
    g.asm.sub_reg_imm32(Reg::Rcx, (STACK - 64) as i32);
}

#[cfg(target_os = "linux")]
fn set_own(g: &mut NativeCodeGenerator) {
    shared_in_child(g);
    g.asm.mov_reg_reg(Reg::Rsi, Reg::Rcx);
    g.asm.add_reg_imm32(Reg::Rsi, OWN_FS);
    arch_prctl(g, 0x1002);
}

#[cfg(target_os = "linux")]
fn read_own(g: &mut NativeCodeGenerator) {
    shared_in_child(g);
    g.asm.mov_reg_reg(Reg::Rsi, Reg::Rcx);
    g.asm.add_reg_imm32(Reg::Rsi, FS_AFTER);
    arch_prctl(g, 0x1003);
}

#[cfg(target_os = "linux")]
fn exit_thread(g: &mut NativeCodeGenerator) {
    g.asm.mov_imm64(Reg::Rdi, 0);
    g.asm.mov_imm64(Reg::Rax, 60); // exit (this thread only)
    g.asm.syscall();
}

/// arch_prctl(code, rsi).
#[cfg(target_os = "linux")]
fn arch_prctl(g: &mut NativeCodeGenerator, code: u64) {
    g.asm.mov_imm64(Reg::Rdi, code);
    g.asm.mov_imm64(Reg::Rax, 158);
    g.asm.syscall();
}

/// The attached thread's frame slot that holds the shared words.
#[cfg(windows)]
const CHILD_SHARED: i32 = 24;

/// Call a Windows import with rcx, rdx, r8 and r9 already set: align the
/// stack, leave the shadow space, and restore rsp afterwards (rax keeps
/// the result). `stack_args` fill the fifth and later argument slots.
#[cfg(windows)]
fn win_call(g: &mut NativeCodeGenerator, symbol: crate::ImportSymbol, stack_args: &[u64]) {
    g.asm.mov_reg_reg(Reg::Rax, Reg::Rsp);
    g.asm.and_reg_imm32(Reg::Rsp, -16);
    g.asm.sub_reg_imm32(Reg::Rsp, 64);
    g.asm.store_ptr_disp32(Reg::Rsp, 56, Reg::Rax);
    for (i, value) in stack_args.iter().enumerate() {
        g.asm.mov_imm64(Reg::Rax, *value);
        g.asm
            .store_ptr_disp32(Reg::Rsp, 32 + 8 * i as i32, Reg::Rax);
    }
    g.asm.call_import(symbol);
    g.asm.load_ptr_disp32(Reg::Rsp, Reg::Rsp, 56);
}

/// rcx = the mutator TLS index.
#[cfg(windows)]
fn tls_index(g: &mut NativeCodeGenerator) {
    let tls = g
        .gc_gen
        .as_ref()
        .and_then(|r| r.windows_tls)
        .expect("mutator TLS");
    g.asm.mov_data_addr(Reg::Rcx, tls.index);
    g.asm.load_u32_ptr_disp32(Reg::Rcx, Reg::Rcx, 0);
}

/// Allocate the shared words, keep their base in the main frame, and start
/// the thread at `child` with the shared words as its parameter.
#[cfg(windows)]
fn start_thread(g: &mut NativeCodeGenerator, child: crate::TextLabel) {
    use crate::ImportSymbol as I;
    // VirtualAlloc(0, 8192, MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE).
    g.asm.mov_imm64(Reg::Rcx, 0);
    g.asm.mov_imm64(Reg::Rdx, 8192);
    g.asm.mov_imm64(Reg::R8, 0x3000);
    g.asm.mov_imm64(Reg::R9, 4);
    win_call(g, I::VirtualAlloc, &[]);
    g.asm.store_ptr_disp32(Reg::Rbp, -SHARED_SLOT, Reg::Rax);
    // CreateThread(0, 0, child, shared, 0, 0); the handle is not needed.
    g.asm.mov_imm64(Reg::Rcx, 0);
    g.asm.mov_imm64(Reg::Rdx, 0);
    g.asm.lea_text_addr(Reg::R8, child);
    g.asm.mov_reg_reg(Reg::R9, Reg::Rax);
    win_call(g, I::CreateThread, &[0, 0]);
}

#[cfg(windows)]
fn yield_now(g: &mut NativeCodeGenerator) {
    g.asm.mov_imm64(Reg::Rcx, 1);
    win_call(g, crate::ImportSymbol::Sleep, &[]);
}

/// The thread procedure's entry: rcx = the shared words.
#[cfg(windows)]
fn child_prologue(g: &mut NativeCodeGenerator) {
    g.asm.push_reg(Reg::Rbp);
    g.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
    g.asm.sub_reg_imm32(Reg::Rsp, 64);
    g.asm.store_ptr_disp32(Reg::Rbp, -CHILD_SHARED, Reg::Rcx);
}

/// rcx = the shared words, from the attached thread's frame.
#[cfg(windows)]
fn shared_in_child(g: &mut NativeCodeGenerator) {
    g.asm.load_ptr_disp32(Reg::Rcx, Reg::Rbp, -CHILD_SHARED);
}

/// TlsSetValue(index, shared + OWN_FS).
#[cfg(windows)]
fn set_own(g: &mut NativeCodeGenerator) {
    shared_in_child(g);
    g.asm.mov_reg_reg(Reg::Rdx, Reg::Rcx);
    g.asm.add_reg_imm32(Reg::Rdx, OWN_FS);
    tls_index(g);
    win_call(g, crate::ImportSymbol::TlsSetValue, &[]);
}

/// shared[FS_AFTER] = TlsGetValue(index).
#[cfg(windows)]
fn read_own(g: &mut NativeCodeGenerator) {
    tls_index(g);
    win_call(g, crate::ImportSymbol::TlsGetValue, &[]);
    shared_in_child(g);
    g.asm.store_ptr_disp32(Reg::Rcx, FS_AFTER, Reg::Rax);
}

#[cfg(windows)]
fn exit_thread(g: &mut NativeCodeGenerator) {
    g.asm.mov_imm64(Reg::Rcx, 0);
    win_call(g, crate::ImportSymbol::ExitThread, &[]);
}
