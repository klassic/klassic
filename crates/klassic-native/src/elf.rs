//! The ELF64 files around x86-64 and arm64 programs.

use super::macho::{DataFixup, FixupSection, Import, patch_data_fixup};
use super::{NativeArchitecture, NativeTargetSpec, ObjectFile, RelocKind, RelocTarget};

const PAGE_SIZE: u64 = 0x1000;
const ELF_HEADER_SIZE: u64 = 64;
const PROGRAM_HEADER_SIZE: u64 = 56;
const PROGRAM_HEADER_COUNT: u16 = 2;
const TEXT_VADDR: u64 = 0x401000;
const TEXT_OFFSET: u64 = 0x1000;

pub(super) fn write_executable(mut object: ObjectFile, spec: &NativeTargetSpec) -> Vec<u8> {
    if !object.foreign.is_empty() {
        return write_dynamic_executable(object, spec);
    }
    let data_offset = align_to(TEXT_OFFSET + object.text.len() as u64, PAGE_SIZE);
    let data_vaddr = TEXT_VADDR + (data_offset - TEXT_OFFSET);
    patch_relocations(&mut object, data_vaddr, 0);

    let mut bytes = Vec::new();
    write_elf_header(&mut bytes, spec, PROGRAM_HEADER_COUNT);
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

const HEADERS_VADDR: u64 = TEXT_VADDR - TEXT_OFFSET;
const PT_LOAD: u32 = 1;
const PT_DYNAMIC: u32 = 2;
const PT_INTERP: u32 = 3;
const PT_PHDR: u32 = 6;
const PT_GNU_STACK: u32 = 0x6474_e551;

/// What the dynamic loader of a machine is told apart by.
struct Loader {
    interpreter: &'static [u8],
    /// The relocation that writes a symbol's address into a slot.
    glob_dat: u64,
}

const X86_64_LOADER: Loader = Loader {
    interpreter: b"/lib64/ld-linux-x86-64.so.2\0",
    glob_dat: 6, // R_X86_64_GLOB_DAT
};

const ARM64_LOADER: Loader = Loader {
    interpreter: b"/lib/ld-linux-aarch64.so.1\0",
    glob_dat: 1025, // R_AARCH64_GLOB_DAT
};

/// Where the parts the loader needs are, in bytes from the start of the data.
struct Imports {
    slots: u64,
    interpreter: u64,
    dynamic: u64,
    dynamic_bytes: u64,
}

/// Append to `data`, which is loaded at `data_vaddr`, one slot per function
/// of `functions` (library, symbol) and everything the loader reads to fill
/// them.
fn append_imports(
    data: &mut Vec<u8>,
    data_vaddr: u64,
    functions: &[(&str, &str)],
    loader: &Loader,
) -> Imports {
    let align = |data: &mut Vec<u8>| data.resize(data.len().next_multiple_of(8), 0);

    align(data);
    let slots = data.len() as u64;
    data.resize(data.len() + 8 * functions.len(), 0);

    let mut strings = vec![0u8];
    let intern = |strings: &mut Vec<u8>, text: &str| {
        let at = strings.len() as u32;
        strings.extend_from_slice(text.as_bytes());
        strings.push(0);
        at
    };
    let mut libraries: Vec<&str> = Vec::new();
    for &(library, _) in functions {
        if !libraries.contains(&library) {
            libraries.push(library);
        }
    }
    let needed: Vec<u32> = libraries
        .iter()
        .map(|library| intern(&mut strings, library))
        .collect();

    let symbols = data.len() as u64;
    data.extend_from_slice(&[0; 24]); // the null symbol
    for &(_, symbol) in functions {
        write_u32(data, intern(&mut strings, symbol));
        data.extend_from_slice(&[0x12, 0]); // global function, default visibility
        write_u16(data, 0); // undefined
        write_u64(data, 0);
        write_u64(data, 0);
    }
    let relocations = data.len() as u64;
    for index in 0..functions.len() as u64 {
        write_u64(data, data_vaddr + slots + 8 * index);
        write_u64(data, ((index + 1) << 32) | loader.glob_dat);
        write_u64(data, 0);
    }
    let relocation_bytes = data.len() as u64 - relocations;
    // A hash table that offers no symbol to the libraries.
    let hash = data.len() as u64;
    let count = functions.len() as u32 + 1;
    write_u32(data, 1);
    write_u32(data, count);
    data.resize(data.len() + 4 * (1 + count as usize), 0);
    let interpreter = data.len() as u64;
    data.extend_from_slice(loader.interpreter);
    let string_table = data.len() as u64;
    data.extend_from_slice(&strings);
    align(data);
    let dynamic = data.len() as u64;
    let entry = |data: &mut Vec<u8>, tag: u64, value: u64| {
        write_u64(data, tag);
        write_u64(data, value);
    };
    for &name in &needed {
        entry(data, 1, u64::from(name)); // DT_NEEDED
    }
    entry(data, 4, data_vaddr + hash); // DT_HASH
    entry(data, 5, data_vaddr + string_table); // DT_STRTAB
    entry(data, 6, data_vaddr + symbols); // DT_SYMTAB
    entry(data, 7, data_vaddr + relocations); // DT_RELA
    entry(data, 8, relocation_bytes); // DT_RELASZ
    entry(data, 9, 24); // DT_RELAENT
    entry(data, 10, strings.len() as u64); // DT_STRSZ
    entry(data, 11, 24); // DT_SYMENT
    entry(data, 30, 8); // DT_FLAGS: bind now
    entry(data, 0, 0); // DT_NULL
    Imports {
        slots,
        interpreter,
        dynamic,
        dynamic_bytes: data.len() as u64 - dynamic,
    }
}

fn program_header(bytes: &mut Vec<u8>, kind: u32, flags: u32, place: [u64; 4], align: u64) {
    let [offset, vaddr, in_file, in_memory] = place;
    write_u32(bytes, kind);
    write_u32(bytes, flags);
    for value in [offset, vaddr, vaddr, in_file, in_memory, align] {
        write_u64(bytes, value);
    }
}

/// The same file for a program that calls C libraries: the kernel starts the
/// dynamic loader, which loads them, fills in one slot per function and then
/// jumps to the program. Everything it reads follows the program's data.
fn write_dynamic_executable(mut object: ObjectFile, spec: &NativeTargetSpec) -> Vec<u8> {
    let data_offset = align_to(TEXT_OFFSET + object.text.len() as u64, PAGE_SIZE);
    let data_vaddr = TEXT_VADDR + (data_offset - TEXT_OFFSET);
    let mut data = std::mem::take(&mut object.data);
    let functions: Vec<(&str, &str)> = object
        .foreign
        .iter()
        .map(|(library, symbol)| (library.as_str(), symbol.as_str()))
        .collect();
    let imports = append_imports(&mut data, data_vaddr, &functions, &X86_64_LOADER);

    patch_relocations(&mut object, data_vaddr, data_vaddr + imports.slots);

    const HEADERS: u16 = 6;
    let mut bytes = Vec::new();
    write_elf_header(&mut bytes, spec, HEADERS);
    let table = u64::from(HEADERS) * PROGRAM_HEADER_SIZE;
    let at = |offset: u64, size: u64| [data_offset + offset, data_vaddr + offset, size, size];
    let interpreter = X86_64_LOADER.interpreter.len() as u64;
    let headers = [
        ELF_HEADER_SIZE,
        HEADERS_VADDR + ELF_HEADER_SIZE,
        table,
        table,
    ];
    program_header(&mut bytes, PT_PHDR, 0x4, headers, 8);
    program_header(
        &mut bytes,
        PT_INTERP,
        0x4,
        at(imports.interpreter, interpreter),
        1,
    );
    // The first segment holds the headers too: the loader reads them there.
    let code = TEXT_OFFSET + object.text.len() as u64;
    program_header(
        &mut bytes,
        PT_LOAD,
        0x5,
        [0, HEADERS_VADDR, code, code],
        PAGE_SIZE,
    );
    program_header(
        &mut bytes,
        PT_LOAD,
        0x6,
        at(0, data.len() as u64),
        PAGE_SIZE,
    );
    let dynamic = at(imports.dynamic, imports.dynamic_bytes);
    program_header(&mut bytes, PT_DYNAMIC, 0x6, dynamic, 8);
    program_header(&mut bytes, PT_GNU_STACK, 0x6, [0; 4], 16);
    bytes.resize(TEXT_OFFSET as usize, 0);
    bytes.extend_from_slice(&object.text);
    bytes.resize(data_offset as usize, 0);
    bytes.extend_from_slice(&data);
    bytes
}

fn patch_relocations(object: &mut ObjectFile, data_vaddr: u64, slots_vaddr: u64) {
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
            RelocTarget::Foreign(index) => slots_vaddr + 8 * u64::from(index),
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

fn write_elf_header(bytes: &mut Vec<u8>, spec: &NativeTargetSpec, headers: u16) {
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
    write_u16(bytes, headers);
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

/// An ELF64 executable for arm64: the code, the constants after it, and
/// `bss_len` writable bytes of zeros. The code starts with the entry point.
/// It is static, unless it calls the functions of `imports`; then a data
/// segment in front of the zeros holds what the dynamic loader reads.
pub(super) fn write_arm64_executable(
    mut code: Vec<u8>,
    rodata: Vec<u8>,
    fixups: &[DataFixup],
    bss_len: u64,
    imports: &[Import],
) -> Vec<u8> {
    const READ: u32 = 4;
    const WRITE: u32 = 2;
    const EXECUTE: u32 = 1;
    let dynamic = !imports.is_empty();
    // A static program: code, constants, zeros and the stack's permissions.
    // A dynamic one adds PHDR, INTERP, the data and DYNAMIC.
    let segments: u16 = if dynamic { 8 } else { 4 };

    let code_offset = align_to(
        ELF_HEADER_SIZE + u64::from(segments) * PROGRAM_HEADER_SIZE,
        16,
    );
    let code_end = code_offset + code.len() as u64;
    // In the file the constants directly follow the code. In memory they are a
    // page further on, so that no page belongs to both.
    let rodata_offset = align_to(code_end, 16);
    let rodata_address = ARM64_BASE + ARM64_PAGE_SIZE + rodata_offset;
    let rodata_end = rodata_offset + rodata.len() as u64;
    // The data is likewise a page further on than the constants.
    let data_offset = align_to(rodata_end, 16);
    let data_address = ARM64_BASE + 2 * ARM64_PAGE_SIZE + data_offset;
    let mut data = Vec::new();
    let tables = dynamic.then(|| {
        let functions: Vec<(&str, &str)> = imports
            .iter()
            .map(|import| {
                // Imports carry the names Mach-O gives them.
                let symbol = import.symbol.strip_prefix('_').unwrap_or(&import.symbol);
                (import.library.as_str(), symbol)
            })
            .collect();
        append_imports(&mut data, data_address, &functions, &ARM64_LOADER)
    });
    let bss_address = if dynamic {
        align_to(data_address + data.len() as u64, 16)
    } else {
        align_to(rodata_address + rodata.len() as u64, ARM64_PAGE_SIZE)
    };
    for fixup in fixups {
        let section = match fixup.section {
            FixupSection::Rodata => rodata_address,
            FixupSection::Data => bss_address,
            FixupSection::Imports => {
                data_address + tables.as_ref().expect("an import has a table").slots
            }
        };
        patch_data_fixup(&mut code, ARM64_BASE + code_offset, section, fixup);
    }

    let mut bytes = Vec::with_capacity(data_offset as usize + data.len());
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
    write_u16(&mut bytes, segments);
    for _ in 0..3 {
        write_u16(&mut bytes, 0);
    }

    let page = ARM64_PAGE_SIZE;
    let at = |offset: u64, size: u64| [data_offset + offset, data_address + offset, size, size];
    if let Some(tables) = &tables {
        let table = u64::from(segments) * PROGRAM_HEADER_SIZE;
        let headers = [ELF_HEADER_SIZE, ARM64_BASE + ELF_HEADER_SIZE, table, table];
        program_header(&mut bytes, PT_PHDR, READ, headers, 8);
        let name = ARM64_LOADER.interpreter.len() as u64;
        program_header(&mut bytes, PT_INTERP, READ, at(tables.interpreter, name), 1);
    }
    let code_segment = [0, ARM64_BASE, code_end, code_end];
    program_header(&mut bytes, PT_LOAD, READ | EXECUTE, code_segment, page);
    let size = rodata.len() as u64;
    let constants = [rodata_offset, rodata_address, size, size];
    program_header(&mut bytes, PT_LOAD, READ, constants, page);
    if let Some(tables) = &tables {
        let in_memory = bss_address + bss_len - data_address;
        let written = [data_offset, data_address, data.len() as u64, in_memory];
        program_header(&mut bytes, PT_LOAD, READ | WRITE, written, page);
        let dynamic = at(tables.dynamic, tables.dynamic_bytes);
        program_header(&mut bytes, PT_DYNAMIC, READ | WRITE, dynamic, 8);
    } else {
        let zeros = [0, bss_address, 0, bss_len];
        program_header(&mut bytes, PT_LOAD, READ | WRITE, zeros, page);
    }
    program_header(&mut bytes, PT_GNU_STACK, READ | WRITE, [0; 4], 16);
    bytes.resize(code_offset as usize, 0);
    bytes.extend_from_slice(&code);
    bytes.resize(rodata_offset as usize, 0);
    bytes.extend_from_slice(&rodata);
    if dynamic {
        bytes.resize(data_offset as usize, 0);
        bytes.extend_from_slice(&data);
    }
    bytes
}
