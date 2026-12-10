//! Completion plan step 4.4 on the Mach-O path: a pthread the runtime did
//! not start (created here with `pthread_create`, with an x28 of its own)
//! attaches, allocates, roots and reads across collections it runs itself,
//! and detaches, on the real emitted generational runtime. Apple Silicon
//! runs the image itself; elsewhere `tools/run-macho-aarch64.py` runs it
//! when a Python with unicorn is available.
use super::super::{BranchKind, Cond, Emitter, PortDataAddr, Reg};
use crate::gc_codegen::production::test_support::{
    Counter, counter_offset, emit_collection, harness_labels,
};
use crate::gc_codegen::production::thread_offsets;
use crate::macho::ImportSymbol;
use crate::portable_asm::PortableAsm;
use std::path::PathBuf;
use std::process::Command;

const MAGIC: u64 = 0x5eed_0001;
/// The x28 the thread has before `attach`, as foreign code would have.
const OWN_X28: u64 = 0x0000_4242_0000_0000;
/// Words shared with the attached thread.
const DONE: u32 = 0;
const ATTACHED: u32 = 8;
const PAYLOAD: u32 = 16;
const MOVED: u32 = 24;
const X28_AFTER: u32 = 32;
const BEFORE: u32 = 40;
const WORDS: usize = 6;

pub(super) fn call(e: &mut Emitter, label: super::super::Label) {
    e.asm.branch(label, BranchKind::Link);
}

pub(super) fn runtime(e: &mut Emitter, dst: Reg) {
    let PortDataAddr::Bss(cell) = e.gc_gen.as_ref().expect("runtime").data.runtime else {
        unreachable!("runtime pointer lives in __bss");
    };
    e.asm.load_data_address(dst, cell);
    e.asm.ldr_imm(dst, dst, 0);
}

/// Print `name=1` when `reg` is nonzero, else `name=0`.
pub(super) fn report(e: &mut Emitter, name: &str, reg: Reg) {
    let zero = e.asm.new_label();
    let done = e.asm.new_label();
    e.asm.branch(zero, BranchKind::CompareZero(reg));
    e.asm.emit_write_rodata(1, format!("{name}=1\n").as_bytes());
    e.asm.branch(done, BranchKind::Unconditional);
    e.asm.bind(zero);
    e.asm.emit_write_rodata(1, format!("{name}=0\n").as_bytes());
    e.asm.bind(done);
}

fn probe(e: &mut Emitter) {
    let rt = e.gc_gen.as_ref().expect("generational runtime");
    let t = rt.mutators.expect("a build that can spawn mutators");
    let l = harness_labels(&rt.labels);
    let shared = e.asm.reserve_data_cells(WORDS);
    let tid = e.asm.reserve_data_cells(1);
    let child = e.asm.new_label();
    let skip = e.asm.new_label();
    let collections = counter_offset(Counter::Collections) as u32;
    let o = thread_offsets();

    runtime(e, Reg::X3);
    e.asm.ldr_imm(Reg::X0, Reg::X3, collections);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.str_imm(Reg::X0, Reg::X1, BEFORE);
    e.asm.load_data_address(Reg::X0, tid);
    e.asm.mov_imm64(Reg::X1, 0);
    e.asm.branch(child, BranchKind::Address(Reg::X2));
    // A nonzero argument: the emulator refuses a null one, which only the
    // collector's own threads pass, and runs their work synchronously.
    e.asm.mov_imm64(Reg::X3, 1);
    e.asm.call_import(ImportSymbol::PthreadCreate);
    let started = e.asm.new_label();
    e.asm.branch(started, BranchKind::CompareZero(Reg::X0));
    e.asm.emit_write_rodata(2, b"pthread_create failed\n");
    e.asm.emit_exit(1);
    e.asm.bind(started);
    // The main thread waits blocked, so the attached thread's collections
    // need not stop it.
    call(e, t.block);
    let wait = e.asm.new_label();
    let joined = e.asm.new_label();
    e.asm.bind(wait);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.ldr_imm(Reg::X0, Reg::X1, DONE);
    PortableAsm::atomic_fence(&mut e.asm);
    e.asm.branch(joined, BranchKind::CompareNonZero(Reg::X0));
    e.asm.call_import(ImportSymbol::SchedYield);
    e.asm.branch(wait, BranchKind::Unconditional);
    e.asm.bind(joined);
    call(e, t.unblock);

    e.asm.load_data_address(Reg::X19, shared);
    e.asm.ldr_imm(Reg::X0, Reg::X19, ATTACHED);
    e.asm.sub_reg_imm(Reg::X0, Reg::X0, 1);
    e.asm.cmp_imm(Reg::X0, 0);
    e.asm.cset(Reg::X0, Cond::Eq);
    report(e, "attached", Reg::X0);
    e.asm.ldr_imm(Reg::X0, Reg::X19, PAYLOAD);
    e.asm.mov_imm64(Reg::X1, MAGIC);
    e.asm.cmp_reg(Reg::X0, Reg::X1);
    e.asm.cset(Reg::X0, Cond::Eq);
    report(e, "payload", Reg::X0);
    e.asm.ldr_imm(Reg::X0, Reg::X19, MOVED);
    report(e, "moved", Reg::X0);
    e.asm.ldr_imm(Reg::X0, Reg::X19, X28_AFTER);
    e.asm.mov_imm64(Reg::X1, OWN_X28);
    e.asm.cmp_reg(Reg::X0, Reg::X1);
    e.asm.cset(Reg::X0, Cond::Eq);
    report(e, "x28_restored", Reg::X0);
    runtime(e, Reg::X3);
    e.asm.ldr_imm(Reg::X0, Reg::X3, collections);
    e.asm.ldr_imm(Reg::X1, Reg::X19, BEFORE);
    e.asm.add_reg_imm(Reg::X1, Reg::X1, 3);
    e.asm.cmp_reg(Reg::X0, Reg::X1);
    e.asm.cset(Reg::X0, Cond::Hs);
    report(e, "collected", Reg::X0);
    runtime(e, Reg::X3);
    e.asm.mov_imm64(Reg::X1, o.live as u64);
    e.asm.add_reg(Reg::X1, Reg::X3, Reg::X1);
    e.asm.ldr_imm(Reg::X0, Reg::X1, 0);
    e.asm.cmp_imm(Reg::X0, 0);
    e.asm.cset(Reg::X0, Cond::Eq);
    report(e, "no_live_threads", Reg::X0);
    e.asm.branch(skip, BranchKind::Unconditional);

    // The attached thread: a pthread start routine with an x28 of its own.
    e.asm.bind(child);
    e.asm.push_frame_record();
    for reg in [
        Reg::X19,
        Reg::X20,
        Reg::X21,
        Reg::X22,
        Reg::X23,
        Reg::X24,
        Reg::X25,
        Reg::X26,
        Reg::X28,
    ] {
        e.asm.push(reg);
    }
    let done = e.asm.new_label();
    e.asm.mov_imm64(Reg::X28, OWN_X28);
    call(e, t.attach);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.str_imm(Reg::X0, Reg::X1, ATTACHED);
    e.asm.branch(done, BranchKind::CompareZero(Reg::X0));
    // Allocate a record, store a scalar and root it in a cell of its own:
    // [sp] holds the cell, [sp + 8] the address before the collections.
    runtime(e, Reg::X3);
    e.asm.mov_imm64(Reg::X5, 16); // V7: payload bytes
    e.asm.mov_imm64(Reg::X4, 2); // V6: tag
    call(e, l.alloc);
    e.asm.mov_imm64(Reg::X1, MAGIC);
    e.asm.str_imm(Reg::X1, Reg::X0, 8);
    e.asm.sub_sp_imm(16);
    e.asm.add_reg_sp_imm(Reg::X1, 0);
    e.asm.str_imm(Reg::X0, Reg::X1, 0);
    e.asm.str_imm(Reg::X0, Reg::X1, 8);
    e.asm.add_reg_sp_imm(Reg::X0, 0);
    call(e, l.root_adopt);
    // Its own collections move the record (Young, then promoted).
    for _ in 0..3 {
        runtime(e, Reg::X3);
        emit_collection(&mut e.asm, &l);
    }
    runtime(e, Reg::X3);
    e.asm.add_reg_sp_imm(Reg::X0, 0);
    e.asm.ldr_imm(Reg::X0, Reg::X0, 0);
    call(e, l.root_load);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.ldr_imm(Reg::X2, Reg::X0, 8);
    e.asm.str_imm(Reg::X2, Reg::X1, PAYLOAD);
    e.asm.add_reg_sp_imm(Reg::X2, 0);
    e.asm.ldr_imm(Reg::X2, Reg::X2, 8);
    e.asm.sub_reg(Reg::X0, Reg::X0, Reg::X2);
    e.asm.str_imm(Reg::X0, Reg::X1, MOVED);
    runtime(e, Reg::X3);
    call(e, l.root_pop);
    e.asm.add_sp_imm(16);
    call(e, t.detach);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.str_imm(Reg::X28, Reg::X1, X28_AFTER);
    e.asm.bind(done);
    e.asm.load_data_address(Reg::X1, shared);
    e.asm.mov_imm64(Reg::X0, 1);
    PortableAsm::atomic_fence(&mut e.asm);
    e.asm.str_imm(Reg::X0, Reg::X1, DONE);
    PortableAsm::atomic_fence(&mut e.asm);
    for reg in [
        Reg::X28,
        Reg::X26,
        Reg::X25,
        Reg::X24,
        Reg::X23,
        Reg::X22,
        Reg::X21,
        Reg::X20,
        Reg::X19,
    ] {
        e.asm.pop(reg);
    }
    e.asm.pop_frame_record();
    e.asm.mov_imm64(Reg::X0, 0);
    e.asm.ret();
    e.asm.bind(skip);
}

fn emulator_python() -> Option<PathBuf> {
    let mut candidates: Vec<PathBuf> = std::env::var_os("KLASSIC_UNICORN_PYTHON")
        .map(PathBuf::from)
        .into_iter()
        .collect();
    candidates.push(PathBuf::from("python3"));
    candidates.into_iter().find(|python| {
        Command::new(python)
            .args(["-c", "import unicorn"])
            .output()
            .is_ok_and(|out| out.status.success())
    })
}

/// Write `image` to a temporary file and run it: natively on Apple
/// Silicon, elsewhere through `tools/run-macho-aarch64.py` when a Python
/// with unicorn is available (otherwise `None`, after a note).
pub(super) fn run_image(image: Vec<u8>, name: &str) -> Option<std::process::Output> {
    let nanos = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_or(0, |d| d.as_nanos());
    let path = std::env::temp_dir().join(format!(
        "klassic-macho-{name}-{}-{nanos}",
        std::process::id()
    ));
    std::fs::write(&path, image).expect("write the Mach-O image");
    let output = if cfg!(all(target_os = "macos", target_arch = "aarch64")) {
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).expect("chmod");
        }
        Some(Command::new(&path).output().expect("run the Mach-O image"))
    } else if let Some(python) = emulator_python() {
        let script =
            PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tools/run-macho-aarch64.py");
        Some(
            Command::new(python)
                .arg(script)
                .arg(&path)
                .output()
                .expect("run the emulator"),
        )
    } else {
        eprintln!("note: no Python with unicorn; the {name} image was built but not executed");
        None
    };
    let _ = std::fs::remove_file(&path);
    output
}

#[test]
fn a_foreign_pthread_attaches_allocates_and_detaches() {
    let image = super::super::emit_macho_gc_harness(probe);
    let Some(output) = run_image(image, "attach") else {
        return;
    };
    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(output.status.success(), "{stdout}\n{stderr}");
    assert_eq!(
        stdout, "attached=1\npayload=1\nmoved=1\nx28_restored=1\ncollected=1\nno_live_threads=1\n",
        "{stderr}"
    );
}
