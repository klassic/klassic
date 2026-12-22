//! The ELF64 files around x86-64 and arm64 programs.

use super::macho::{DataFixup, FixupSection, patch_data_fixup};
use super::{NativeArchitecture, NativeTargetSpec, ObjectFile, RelocKind, RelocTarget};

const PAGE_SIZE: u64 = 0x1000;
const ELF_HEADER_SIZE: u64 = 64;
const PROGRAM_HEADER_SIZE: u64 = 56;
const PROGRAM_HEADER_COUNT: u16 = 2;
const TEXT_VADDR: u64 = 0x401000;
const TEXT_OFFSET: u64 = 0x1000;

pub(super) fn write_executable(mut object: ObjectFile, spec: &NativeTargetSpec) -> Vec<u8> {
    let data_offset = align_to(TEXT_OFFSET + object.text.len() as u64, PAGE_SIZE);
    let data_vaddr = TEXT_VADDR + (data_offset - TEXT_OFFSET);
    patch_relocations(&mut object, data_vaddr);

    let mut bytes = Vec::new();
    write_elf_header(&mut bytes, spec);
    write_program_header(
        &mut bytes,
        TEXT_OFFSET,
        TEXT_VADDR,
        object.text.len() as u64,
        0x5,
    );
    write_program_header(
        &mut bytes,
        data_offset,
        data_vaddr,
        object.data.len() as u64,
        0x6,
    );
    bytes.resize(TEXT_OFFSET as usize, 0);
    bytes.extend_from_slice(&object.text);
    bytes.resize(data_offset as usize, 0);
    bytes.extend_from_slice(&object.data);
    bytes
}

fn align_to(value: u64, align: u64) -> u64 {
    value.div_ceil(align) * align
}

fn patch_relocations(object: &mut ObjectFile, data_vaddr: u64) {
    for reloc in &object.relocs {
        let target = match reloc.target {
            RelocTarget::Text(label) => TEXT_VADDR + object.text_labels[label.0] as u64,
            RelocTarget::Data(label) => data_vaddr + object.data_labels[label.0] as u64,
            // `call_import` (the only source of an `Import`
            // target) is only ever emitted by Windows-gated
            // codegen paths; the Linux ELF backend never reaches
            // one.
            RelocTarget::Import(_) => {
                unreachable!("ELF relocations never target a PE import")
            }
        };
        match reloc.kind {
            RelocKind::Rel32 => {
                let next = TEXT_VADDR + reloc.pos as u64 + 4;
                let value = (target as i64 - next as i64) as i32;
                object.text[reloc.pos..reloc.pos + 4].copy_from_slice(&value.to_le_bytes());
            }
            RelocKind::Abs64 => {
                object.text[reloc.pos..reloc.pos + 8].copy_from_slice(&target.to_le_bytes());
            }
        }
    }
}

fn write_elf_header(bytes: &mut Vec<u8>, spec: &NativeTargetSpec) {
    bytes.extend_from_slice(b"\x7fELF");
    bytes.extend_from_slice(&[2, spec.data_layout.endianness.elf_data_encoding(), 1, 0]);
    bytes.extend_from_slice(&[0; 8]);
    write_u16(bytes, 2);
    write_u16(bytes, spec.architecture.elf_machine());
    write_u32(bytes, 1);
    write_u64(bytes, TEXT_VADDR);
    write_u64(bytes, ELF_HEADER_SIZE);
    write_u64(bytes, 0);
    write_u32(bytes, 0);
    write_u16(bytes, ELF_HEADER_SIZE as u16);
    write_u16(bytes, PROGRAM_HEADER_SIZE as u16);
    write_u16(bytes, PROGRAM_HEADER_COUNT);
    write_u16(bytes, 0);
    write_u16(bytes, 0);
    write_u16(bytes, 0);
}

fn write_program_header(bytes: &mut Vec<u8>, offset: u64, vaddr: u64, size: u64, flags: u32) {
    write_u32(bytes, 1);
    write_u32(bytes, flags);
    write_u64(bytes, offset);
    write_u64(bytes, vaddr);
    write_u64(bytes, vaddr);
    write_u64(bytes, size);
    write_u64(bytes, size);
    write_u64(bytes, PAGE_SIZE);
}

fn write_u16(bytes: &mut Vec<u8>, value: u16) {
    bytes.extend_from_slice(&value.to_le_bytes());
}

fn write_u32(bytes: &mut Vec<u8>, value: u32) {
    bytes.extend_from_slice(&value.to_le_bytes());
}

fn write_u64(bytes: &mut Vec<u8>, value: u64) {
    bytes.extend_from_slice(&value.to_le_bytes());
}

/// The boundary the arm64 segments start on, the largest page of any arm64
/// kernel. Smaller pages divide it.
const ARM64_PAGE_SIZE: u64 = 0x1_0000;
const ARM64_BASE: u64 = 0x40_0000;

/// A static ELF64 executable for arm64: the code, the constants after it, and
/// `bss_len` writable bytes of zeros. The code starts with the entry point.
pub(super) fn write_arm64_executable(
    mut code: Vec<u8>,
    rodata: Vec<u8>,
    fixups: &[DataFixup],
    bss_len: u64,
) -> Vec<u8> {
    const LOAD: u32 = 1;
    const GNU_STACK: u32 = 0x6474_e551;
    const READ: u32 = 4;
    const WRITE: u32 = 2;
    const EXECUTE: u32 = 1;
    const SEGMENTS: u16 = 4;

    let code_offset = align_to(
        ELF_HEADER_SIZE + u64::from(SEGMENTS) * PROGRAM_HEADER_SIZE,
        16,
    );
    let code_end = code_offset + code.len() as u64;
    // In the file the constants directly follow the code. In memory they are a
    // page further on, so that no page belongs to both.
    let rodata_offset = align_to(code_end, 16);
    let rodata_address = ARM64_BASE + ARM64_PAGE_SIZE + rodata_offset;
    let rodata_end = rodata_offset + rodata.len() as u64;
    let bss_address = align_to(rodata_address + rodata.len() as u64, ARM64_PAGE_SIZE);
    for fixup in fixups {
        let section = match fixup.section {
            FixupSection::Rodata => rodata_address,
            FixupSection::Data => bss_address,
            FixupSection::Imports => unreachable!("a Linux program imports nothing"),
        };
        patch_data_fixup(&mut code, ARM64_BASE + code_offset, section, fixup);
    }

    let mut bytes = Vec::with_capacity(rodata_end as usize);
    bytes.extend_from_slice(b"\x7fELF");
    bytes.extend_from_slice(&[2, 1, 1, 0]); // 64-bit, little-endian
    bytes.extend_from_slice(&[0; 8]);
    write_u16(&mut bytes, 2); // ET_EXEC
    write_u16(&mut bytes, NativeArchitecture::Aarch64.elf_machine());
    write_u32(&mut bytes, 1);
    write_u64(&mut bytes, ARM64_BASE + code_offset);
    write_u64(&mut bytes, ELF_HEADER_SIZE);
    write_u64(&mut bytes, 0);
    write_u32(&mut bytes, 0);
    write_u16(&mut bytes, ELF_HEADER_SIZE as u16);
    write_u16(&mut bytes, PROGRAM_HEADER_SIZE as u16);
    write_u16(&mut bytes, SEGMENTS);
    for _ in 0..3 {
        write_u16(&mut bytes, 0);
    }
    for (kind, flags, offset, address, in_file, in_memory) in [
        (LOAD, READ | EXECUTE, 0, ARM64_BASE, code_end, code_end),
        (
            LOAD,
            READ,
            rodata_offset,
            rodata_address,
            rodata.len() as u64,
            rodata.len() as u64,
        ),
        (LOAD, READ | WRITE, 0, bss_address, 0, bss_len),
        (GNU_STACK, READ | WRITE, 0, 0, 0, 0),
    ] {
        write_u32(&mut bytes, kind);
        write_u32(&mut bytes, flags);
        for word in [offset, address, address, in_file, in_memory] {
            write_u64(&mut bytes, word);
        }
        write_u64(&mut bytes, ARM64_PAGE_SIZE);
    }
    bytes.resize(code_offset as usize, 0);
    bytes.extend_from_slice(&code);
    bytes.resize(rodata_offset as usize, 0);
    bytes.extend_from_slice(&rodata);
    bytes
}
