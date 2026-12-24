//! The ELF64 files around x86-64 and arm64 programs.

use super::debug_info::{DebugInfo, Image, append_to_elf, writable_part};
use super::macho::{DataFixup, FixupSection, patch_data_fixup};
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

/// Add what debuggers and profilers read to a finished executable, whose code
/// starts at its entry point. The writable data ends with `cells` bytes that
/// the program's cells are counted from, or begins with them if that is `None`.
pub(super) fn add_debug_info(
    image: &mut Vec<u8>,
    mut debug: DebugInfo,
    architecture: NativeArchitecture,
    code_len: usize,
    cells: Option<u64>,
) {
    let entry = image[0x18..0x20].try_into().expect("an address");
    let address = u64::from_le_bytes(entry);
    let offset = match architecture {
        NativeArchitecture::X86_64 => TEXT_OFFSET,
        NativeArchitecture::Aarch64 => address - ARM64_BASE,
    };
    debug.end_at(code_len);
    let (data, end) = writable_part(image);
    let loaded = Image {
        code: address,
        code_len,
        data: cells.map_or(data, |cells| end - cells),
    };
    append_to_elf(image, &debug, architecture, offset, loaded);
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

/// What the dynamic loader reads in a program that calls C libraries, as
/// places within the bytes it was appended to.
struct DynamicTables {
    /// One word per function, which the loader fills in.
    slots: u64,
    interpreter: u64,
    interpreter_bytes: u64,
    dynamic: u64,
    dynamic_bytes: u64,
}

impl DynamicTables {
    /// Append the tables for the functions `foreign` (library, symbol) to
    /// `data`, which will be at `address`.
    fn append(
        data: &mut Vec<u8>,
        address: u64,
        foreign: &[(String, String)],
        architecture: NativeArchitecture,
    ) -> Self {
        // A program for musl says so by the name of its C library, such as
        // `libc.musl-x86_64.so.1`.
        let musl = foreign
            .iter()
            .any(|(library, _)| library.starts_with("libc.musl-"));
        let loader: &[u8] = match (architecture, musl) {
            (NativeArchitecture::X86_64, false) => b"/lib64/ld-linux-x86-64.so.2\0",
            (NativeArchitecture::X86_64, true) => b"/lib/ld-musl-x86_64.so.1\0",
            (NativeArchitecture::Aarch64, false) => b"/lib/ld-linux-aarch64.so.1\0",
            (NativeArchitecture::Aarch64, true) => b"/lib/ld-musl-aarch64.so.1\0",
        };
        let glob_dat = match architecture {
            NativeArchitecture::X86_64 => 6,
            NativeArchitecture::Aarch64 => 1025,
        };
        let align = |data: &mut Vec<u8>| data.resize(data.len().next_multiple_of(8), 0);

        align(data);
        let slots = data.len() as u64;
        data.resize(data.len() + 8 * foreign.len(), 0);

        let mut strings = vec![0u8];
        let intern = |strings: &mut Vec<u8>, text: &str| {
            let at = strings.len() as u32;
            strings.extend_from_slice(text.as_bytes());
            strings.push(0);
            at
        };
        let mut libraries: Vec<&str> = Vec::new();
        for (library, _) in foreign {
            if !libraries.contains(&library.as_str()) {
                libraries.push(library);
            }
        }
        let needed: Vec<u32> = libraries
            .iter()
            .map(|library| intern(&mut strings, library))
            .collect();

        let symbols = data.len() as u64;
        data.extend_from_slice(&[0; 24]); // the null symbol
        for (_, symbol) in foreign {
            write_u32(data, intern(&mut strings, symbol));
            data.extend_from_slice(&[0x12, 0]); // global function, default visibility
            write_u16(data, 0); // undefined
            write_u64(data, 0);
            write_u64(data, 0);
        }
        let relocations = data.len() as u64;
        for index in 0..foreign.len() as u64 {
            write_u64(data, address + slots + 8 * index);
            write_u64(data, ((index + 1) << 32) | glob_dat);
            write_u64(data, 0);
        }
        let relocation_bytes = data.len() as u64 - relocations;
        // A hash table that offers no symbol to the libraries.
        let hash = data.len() as u64;
        let count = foreign.len() as u32 + 1;
        write_u32(data, 1);
        write_u32(data, count);
        data.resize(data.len() + 4 * (1 + count as usize), 0);
        let interpreter = data.len() as u64;
        data.extend_from_slice(loader);
        let string_table = data.len() as u64;
        data.extend_from_slice(&strings);
        align(data);
        let dynamic = data.len() as u64;
        let mut entry = |tag: u64, value: u64| {
            write_u64(data, tag);
            write_u64(data, value);
        };
        for &name in &needed {
            entry(1, u64::from(name)); // DT_NEEDED
        }
        entry(4, address + hash); // DT_HASH
        entry(5, address + string_table); // DT_STRTAB
        entry(6, address + symbols); // DT_SYMTAB
        entry(7, address + relocations); // DT_RELA
        entry(8, relocation_bytes); // DT_RELASZ
        entry(9, 24); // DT_RELAENT
        entry(10, strings.len() as u64); // DT_STRSZ
        entry(11, 24); // DT_SYMENT
        entry(30, 8); // DT_FLAGS: bind now
        entry(0, 0); // DT_NULL
        Self {
            slots,
            interpreter,
            interpreter_bytes: loader.len() as u64,
            dynamic,
            dynamic_bytes: data.len() as u64 - dynamic,
        }
    }
}

/// The same file for a program that calls C libraries: the kernel starts the
/// dynamic loader, which loads them, fills in one slot per function and then
/// jumps to the program. Everything it reads follows the program's data.
fn write_dynamic_executable(mut object: ObjectFile, spec: &NativeTargetSpec) -> Vec<u8> {
    let data_offset = align_to(TEXT_OFFSET + object.text.len() as u64, PAGE_SIZE);
    let data_vaddr = TEXT_VADDR + (data_offset - TEXT_OFFSET);
    let mut data = std::mem::take(&mut object.data);
    let tables = DynamicTables::append(
        &mut data,
        data_vaddr,
        &object.foreign,
        NativeArchitecture::X86_64,
    );

    patch_relocations(&mut object, data_vaddr, data_vaddr + tables.slots);

    const HEADERS: u16 = 6;
    let mut bytes = Vec::new();
    write_elf_header(&mut bytes, spec, HEADERS);
    let mut header = |kind: u32, flags: u32, offset: u64, vaddr: u64, size: u64, align: u64| {
        write_u32(&mut bytes, kind);
        write_u32(&mut bytes, flags);
        for value in [offset, vaddr, vaddr, size, size, align] {
            write_u64(&mut bytes, value);
        }
    };
    let table = u64::from(HEADERS) * PROGRAM_HEADER_SIZE;
    header(
        PT_PHDR,
        0x4,
        ELF_HEADER_SIZE,
        HEADERS_VADDR + ELF_HEADER_SIZE,
        table,
        8,
    );
    header(
        PT_INTERP,
        0x4,
        data_offset + tables.interpreter,
        data_vaddr + tables.interpreter,
        tables.interpreter_bytes,
        1,
    );
    // The first segment holds the headers too: the loader reads them there.
    header(
        PT_LOAD,
        0x5,
        0,
        HEADERS_VADDR,
        TEXT_OFFSET + object.text.len() as u64,
        PAGE_SIZE,
    );
    header(
        PT_LOAD,
        0x6,
        data_offset,
        data_vaddr,
        data.len() as u64,
        PAGE_SIZE,
    );
    header(
        PT_DYNAMIC,
        0x6,
        data_offset + tables.dynamic,
        data_vaddr + tables.dynamic,
        tables.dynamic_bytes,
        8,
    );
    header(PT_GNU_STACK, 0x6, 0, 0, 0, 16);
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
/// Static, unless the program calls the functions `foreign` (library, symbol)
/// of C libraries.
pub(super) fn write_arm64_executable(
    mut code: Vec<u8>,
    rodata: Vec<u8>,
    fixups: &[DataFixup],
    bss_len: u64,
    foreign: &[(String, String)],
) -> Vec<u8> {
    const READ: u32 = 4;
    const WRITE: u32 = 2;
    const EXECUTE: u32 = 1;
    let segments: u16 = if foreign.is_empty() { 4 } else { 7 };
    let headers = u64::from(segments) * PROGRAM_HEADER_SIZE;

    let code_offset = align_to(ELF_HEADER_SIZE + headers, 16);
    let code_end = code_offset + code.len() as u64;
    // In the file the constants directly follow the code. In memory they are a
    // page further on, so that no page belongs to both.
    let rodata_offset = align_to(code_end, 16);
    let rodata_address = ARM64_BASE + ARM64_PAGE_SIZE + rodata_offset;
    let rodata_end = rodata_offset + rodata.len() as u64;
    let writable_address = align_to(rodata_address + rodata.len() as u64, ARM64_PAGE_SIZE);
    // The loader's tables, if any, come before the zeros. An address and its
    // place in the file are equal modulo the page size.
    let mut linked = Vec::new();
    let mut linked_offset = 0;
    let mut linked_address = writable_address;
    let mut bss_address = writable_address;
    let mut tables = None;
    if !foreign.is_empty() {
        linked_offset = align_to(rodata_end, 16);
        linked_address += linked_offset % ARM64_PAGE_SIZE;
        tables = Some(DynamicTables::append(
            &mut linked,
            linked_address,
            foreign,
            NativeArchitecture::Aarch64,
        ));
        bss_address = align_to(linked_address + linked.len() as u64, ARM64_PAGE_SIZE);
    }
    for fixup in fixups {
        let section = match fixup.section {
            FixupSection::Rodata => rodata_address,
            FixupSection::Data => bss_address,
            FixupSection::Imports => {
                linked_address + tables.as_ref().map_or(0, |tables| tables.slots)
            }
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
    write_u16(&mut bytes, segments);
    for _ in 0..3 {
        write_u16(&mut bytes, 0);
    }
    let mut header =
        |kind: u32, flags: u32, offset: u64, address: u64, in_file: u64, in_memory: u64| {
            write_u32(&mut bytes, kind);
            write_u32(&mut bytes, flags);
            for word in [offset, address, address, in_file, in_memory] {
                write_u64(&mut bytes, word);
            }
            let align = match kind {
                PT_PHDR | PT_DYNAMIC => 8,
                PT_INTERP => 1,
                _ => ARM64_PAGE_SIZE,
            };
            write_u64(&mut bytes, align);
        };
    if let Some(tables) = &tables {
        let (at, size) = (tables.interpreter, tables.interpreter_bytes);
        let table = ARM64_BASE + ELF_HEADER_SIZE;
        header(PT_PHDR, READ, ELF_HEADER_SIZE, table, headers, headers);
        header(
            PT_INTERP,
            READ,
            linked_offset + at,
            linked_address + at,
            size,
            size,
        );
    }
    header(PT_LOAD, READ | EXECUTE, 0, ARM64_BASE, code_end, code_end);
    let size = rodata.len() as u64;
    header(PT_LOAD, READ, rodata_offset, rodata_address, size, size);
    header(
        PT_LOAD,
        READ | WRITE,
        linked_offset,
        linked_address,
        linked.len() as u64,
        bss_address + bss_len - linked_address,
    );
    if let Some(tables) = &tables {
        let (at, size) = (tables.dynamic, tables.dynamic_bytes);
        header(
            PT_DYNAMIC,
            READ | WRITE,
            linked_offset + at,
            linked_address + at,
            size,
            size,
        );
    }
    header(PT_GNU_STACK, READ | WRITE, 0, 0, 0, 0);
    bytes.resize(code_offset as usize, 0);
    bytes.extend_from_slice(&code);
    bytes.resize(rodata_offset as usize, 0);
    bytes.extend_from_slice(&rodata);
    if !linked.is_empty() {
        bytes.resize(linked_offset as usize, 0);
        bytes.extend_from_slice(&linked);
    }
    bytes
}
