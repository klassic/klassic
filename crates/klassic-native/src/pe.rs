//! Minimal PE32+ (PE64) console executable writer for the
//! `x86_64-pc-windows-msvc` direct backend. Unlike the Mach-O arm64
//! backend, Windows does not get its own codegen module: it reuses
//! the *entire* `DirectX86_64` (Linux) code generator (see
//! `X64Runtime`), which threads an `is_windows` flag through
//! every OS-boundary site (writing to stdout/stderr, growing the GC
//! heap via `mmap`, and process exit) so those sites call a small set
//! of Win64 import-call shims (`__win_write`, `__win_mmap`,
//! `__win_exit`, `__win_init`) instead of emitting a bare Linux
//! `syscall` instruction. This module's only job is serializing the
//! resulting `ObjectFile` (flat `text`/`data` byte buffers plus a
//! label-based relocation list -- the exact same shape the ELF writer
//! in `mod elf` consumes) as a valid, unsigned, import-only-from-
//! `kernel32.dll` PE64 image: no linker, no CRT. All addresses in it are
//! relative, so Windows may load it anywhere.
//!
//! Layout follows the shape a real linker would produce (`.text` RX, `.rdata` R holding the import
//! directory/ILT/IAT/hint-name table, `.data` RW holding the
//! generator's `object.data` blob verbatim -- it mixes read-only
//! string constants with mutable globals like the GC heap pointers,
//! so it must be writable as a whole; `.rsrc` R holding the manifest). `AddressOfEntryPoint` is the
//! very first byte of `.text`, exactly like the ELF writer's
//! `_start`.

use super::{ImportSymbol, NativeArchitecture, ObjectFile, RelocTarget};
use crate::debug_info::{DWARF_SECTIONS, DebugInfo, Image, dwarf_sections};

const IMAGE_BASE: u64 = 0x1_4000_0000;
const SECTION_ALIGNMENT: u64 = 0x1000;
const FILE_ALIGNMENT: u64 = 0x200;

const DOS_HEADER_SIZE: u64 = 64;
const PE_SIGNATURE_SIZE: u64 = 4;
const COFF_HEADER_SIZE: u64 = 20;
/// Fixed PE32+ optional header: 112 bytes of scalar fields plus 16
/// data directories * 8 bytes = 240. Must match
/// `COFF.SizeOfOptionalHeader` exactly (checked by
/// `build_target_windows_x86_64_emits_pe`).
const OPTIONAL_HEADER_SIZE: u64 = 112 + 16 * 8;
const SECTION_HEADER_SIZE: u64 = 40;
const NUMBER_OF_RVA_AND_SIZES: u32 = 16;

const IMAGE_FILE_MACHINE_AMD64: u16 = 0x8664;
const IMAGE_FILE_EXECUTABLE_IMAGE: u16 = 0x0002;
const IMAGE_FILE_LARGE_ADDRESS_AWARE: u16 = 0x0020;

const OPTIONAL_HEADER_MAGIC_PE32_PLUS: u16 = 0x020b;
const IMAGE_SUBSYSTEM_WINDOWS_GUI: u16 = 2;
const IMAGE_SUBSYSTEM_WINDOWS_CUI: u16 = 3;
/// `HIGH_ENTROPY_VA`, `DYNAMIC_BASE` and `NX_COMPAT`: an attacker cannot know
/// where the program is, nor run its data.
const DLL_CHARACTERISTICS: u16 = 0x0020 | 0x0040 | 0x0100;
/// The base relocations Windows asks for before it moves a program: one block, for
/// the first page of code, whose two entries are only padding.
const NO_RELOCATIONS: [u8; 12] = [0, 0x10, 0, 0, 12, 0, 0, 0, 0, 0, 0, 0];

const IMAGE_SCN_CNT_CODE: u32 = 0x0000_0020;
const IMAGE_SCN_CNT_INITIALIZED_DATA: u32 = 0x0000_0040;
const IMAGE_SCN_MEM_DISCARDABLE: u32 = 0x0200_0000;
const IMAGE_SCN_MEM_EXECUTE: u32 = 0x2000_0000;
const IMAGE_SCN_MEM_READ: u32 = 0x4000_0000;
const IMAGE_SCN_MEM_WRITE: u32 = 0x8000_0000;

const IMAGE_SYM_TYPE_FUNCTION: u16 = 0x20;
const IMAGE_SYM_CLASS_STATIC: u8 = 3;

/// 8 MiB -- Klassic programs recurse deeply (the native backend's own
/// stack-overflow probe assumes real headroom); the default MSVC 1 MiB
/// reserve is too small.
const SIZE_OF_STACK_RESERVE: u64 = 0x0080_0000;
const SIZE_OF_STACK_COMMIT: u64 = 0x0001_0000;
/// The program never uses the default process heap (all dynamic
/// allocation goes through `VirtualAlloc` directly), so these are
/// harmless linker-style defaults.
const SIZE_OF_HEAP_RESERVE: u64 = 0x0010_0000;
const SIZE_OF_HEAP_COMMIT: u64 = 0x0000_1000;

/// What a program tells Windows about itself. Its texts are UTF-8 in every
/// call: command lines, paths and the environment, which the functions whose
/// names end in `A` otherwise read in the code page of the system. Windows knows
/// this from version 1903 on.
///
/// One with `controls` also asks for version 6 of the common controls, the ones
/// that follow the look of the system. Without it Windows gives a program the
/// controls of Windows 95.
fn manifest(controls: bool) -> String {
    const CONTROLS: &str = concat!(
        r#"<dependency><dependentAssembly><assemblyIdentity type="win32" "#,
        r#"name="Microsoft.Windows.Common-Controls" version="6.0.0.0" "#,
        r#"processorArchitecture="*" publicKeyToken="6595b64144ccf1df" language="*"/>"#,
        r#"</dependentAssembly></dependency>"#,
    );
    // It knows Windows 10 and later.
    const SYSTEMS: &str = concat!(
        r#"<compatibility xmlns="urn:schemas-microsoft-com:compatibility.v1"><application>"#,
        r#"<supportedOS Id="{8e0f7a12-bfb3-4fe8-b9a5-48fd50a15a9a}"/></application></compatibility>"#,
    );
    // The program scales to each screen itself; Windows would blur it.
    const SCALING: &str = concat!(
        r#"<dpiAware xmlns="http://schemas.microsoft.com/SMI/2005/WindowsSettings">true</dpiAware>"#,
        r#"<dpiAwareness xmlns="http://schemas.microsoft.com/SMI/2016/WindowsSettings">"#,
        r#"PerMonitorV2, PerMonitor</dpiAwareness>"#,
    );
    let (controls, systems, scaling) = if controls {
        (CONTROLS, SYSTEMS, SCALING)
    } else {
        ("", "", "")
    };
    format!(
        concat!(
            r#"<?xml version="1.0" encoding="UTF-8" standalone="yes"?>"#,
            r#"<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">{}{}"#,
            r#"<application xmlns="urn:schemas-microsoft-com:asm.v3"><windowsSettings>{}"#,
            r#"<activeCodePage xmlns="http://schemas.microsoft.com/SMI/2019/WindowsSettings">UTF-8</activeCodePage>"#,
            r#"</windowsSettings></application></assembly>"#,
        ),
        controls, systems, scaling
    )
}

pub(crate) const RT_ICON: u32 = 3;
pub(crate) const RT_GROUP_ICON: u32 = 14;
pub(crate) const RT_VERSION: u32 = 16;
const RT_MANIFEST: u32 = 24;

/// Something that Windows finds in a program by its kind and id.
pub(crate) struct Resource {
    pub(crate) kind: u32,
    pub(crate) id: u32,
    pub(crate) bytes: Vec<u8>,
}

/// The id 1 is the manifest of the program itself.
fn manifest_resource(bytes: Vec<u8>) -> Resource {
    Resource {
        kind: RT_MANIFEST,
        id: 1,
        bytes,
    }
}

/// A `.rsrc` section with `resources`, ordered by kind and id, loaded at `rva`:
/// the directories of the kinds, of the ids of each, and of the one language of
/// each resource, then the descriptions of the data and the data.
fn resource_section(resources: &[Resource], rva: u64) -> Vec<u8> {
    const SUBDIRECTORY: u32 = 0x8000_0000;
    const US_ENGLISH: u32 = 0x409;
    let directory_size = |entries: usize| 16 + 8 * entries as u32;
    let directory = |out: &mut Writer, entries: &[(u32, u32)]| {
        out.u32(0); // Characteristics
        out.u32(0); // TimeDateStamp
        out.u32(0); // version
        out.u16(0); // named entries
        out.u16(entries.len() as u16); // entries by id
        for (id, place) in entries {
            out.u32(*id);
            out.u32(*place);
        }
    };
    let kinds: Vec<&[Resource]> = resources.chunk_by(|a, b| a.kind == b.kind).collect();
    let ids_at = directory_size(kinds.len());
    let languages_at = ids_at
        + kinds
            .iter()
            .map(|kind| directory_size(kind.len()))
            .sum::<u32>();
    let descriptions_at = languages_at + resources.len() as u32 * directory_size(1);
    let data_at = descriptions_at + resources.len() as u32 * 16;

    let mut out = Writer { bytes: Vec::new() };
    let mut place = ids_at;
    let mut entries = Vec::new();
    for kind in &kinds {
        entries.push((kind[0].kind, place | SUBDIRECTORY));
        place += directory_size(kind.len());
    }
    directory(&mut out, &entries);
    for kind in &kinds {
        let mut entries = Vec::new();
        for resource in *kind {
            entries.push((resource.id, place | SUBDIRECTORY));
            place += directory_size(1);
        }
        directory(&mut out, &entries);
    }
    for _ in resources {
        directory(&mut out, &[(US_ENGLISH, place)]);
        place += 16;
    }
    let mut place = data_at;
    for resource in resources {
        out.u32(rva as u32 + place);
        out.u32(resource.bytes.len() as u32);
        out.u32(0); // code page
        out.u32(0); // reserved
        place += align_to(resource.bytes.len() as u64, 8) as u32;
    }
    for resource in resources {
        out.push_bytes(&resource.bytes);
        out.pad_to(align_to(out.bytes.len() as u64, 8) as usize);
    }
    out.bytes
}

/// Add `resources` (ordered by kind and id) beside the manifest of the image
/// from `write_executable`, and set the GUI subsystem for windowed programs.
/// They go into a section of their own at the end, for which there is a place in
/// the headers.
pub(crate) fn decorate(
    mut image: Vec<u8>,
    windowed: bool,
    mut resources: Vec<Resource>,
) -> Vec<u8> {
    const COFF: usize = (DOS_HEADER_SIZE + PE_SIGNATURE_SIZE) as usize;
    const OPTIONAL: usize = COFF + COFF_HEADER_SIZE as usize;
    const SECTION_COUNT: usize = COFF + 2;
    const SIZE_OF_IMAGE: usize = OPTIONAL + 56;
    const SUBSYSTEM: usize = OPTIONAL + 68;
    const RESOURCE_DIRECTORY: usize = OPTIONAL + 112 + 2 * 8;
    let number = |image: &[u8], at: usize| {
        u32::from_le_bytes(image[at..at + 4].try_into().expect("4 bytes"))
    };
    if windowed {
        image[SUBSYSTEM..SUBSYSTEM + 2].copy_from_slice(&IMAGE_SUBSYSTEM_WINDOWS_GUI.to_le_bytes());
    }
    if resources.is_empty() {
        return image;
    }
    let count = number(&image, SECTION_COUNT) as u16;
    let header_of = |at: u16| OPTIONAL + OPTIONAL_HEADER_SIZE as usize + 40 * usize::from(at);
    // The manifest is the only resource there is: behind three directories with one
    // entry each stand where it is and its size, and then the manifest.
    let old_rva = number(&image, RESOURCE_DIRECTORY);
    let old = (0..count)
        .map(header_of)
        .find(|&header| number(&image, header + 12) == old_rva)
        .map(|header| number(&image, header + 20) as usize)
        .expect("the section with the manifest");
    let (entry, size) = (old + 3 * 24, number(&image, old + 3 * 24 + 4) as usize);
    let start = old + (number(&image, entry) - old_rva) as usize;
    resources.push(manifest_resource(image[start..start + size].to_vec()));
    let rva = u64::from(number(&image, SIZE_OF_IMAGE));
    let section = resource_section(&resources, rva);
    let size = section.len() as u64;
    let file_offset = align_to(image.len() as u64, FILE_ALIGNMENT);
    let mut header = Writer { bytes: Vec::new() };
    write_section_header(
        &mut header,
        b".icons",
        size,
        rva,
        align_to(size, FILE_ALIGNMENT),
        file_offset,
        IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ,
    );
    let place = header_of(count);
    image[place..place + 40].copy_from_slice(&header.bytes);
    image[SECTION_COUNT..SECTION_COUNT + 2].copy_from_slice(&(count + 1).to_le_bytes());
    let end = align_to(rva + size, SECTION_ALIGNMENT) as u32;
    image[SIZE_OF_IMAGE..SIZE_OF_IMAGE + 4].copy_from_slice(&end.to_le_bytes());
    image[RESOURCE_DIRECTORY..RESOURCE_DIRECTORY + 4].copy_from_slice(&(rva as u32).to_le_bytes());
    image[RESOURCE_DIRECTORY + 4..RESOURCE_DIRECTORY + 8]
        .copy_from_slice(&(size as u32).to_le_bytes());
    let mut out = Writer { bytes: image };
    out.pad_to(file_offset as usize);
    out.push_bytes(&section);
    out.pad_to(align_to(out.bytes.len() as u64, FILE_ALIGNMENT) as usize);
    out.bytes
}

fn align_to(value: u64, alignment: u64) -> u64 {
    value.div_ceil(alignment) * alignment
}

struct Writer {
    bytes: Vec<u8>,
}

impl Writer {
    fn u8(&mut self, value: u8) {
        self.bytes.push(value);
    }

    fn u16(&mut self, value: u16) {
        self.bytes.extend_from_slice(&value.to_le_bytes());
    }

    fn u32(&mut self, value: u32) {
        self.bytes.extend_from_slice(&value.to_le_bytes());
    }

    fn u64(&mut self, value: u64) {
        self.bytes.extend_from_slice(&value.to_le_bytes());
    }

    fn push_bytes(&mut self, data: &[u8]) {
        self.bytes.extend_from_slice(data);
    }

    fn pad_to(&mut self, offset: usize) {
        debug_assert!(self.bytes.len() <= offset);
        self.bytes.resize(offset, 0);
    }
}

/// Serialize `object` (the same flat text/data/relocs shape
/// `elf::write_executable` consumes) as a complete PE32+ executable.
/// `debug`, which may be empty, is written the way MinGW's tools do: DWARF in
/// sections of its own and a COFF symbol table at the end of the file.
pub(crate) fn write_executable(mut object: ObjectFile, debug: &DebugInfo) -> Vec<u8> {
    let controls = object
        .foreign
        .iter()
        .any(|(library, _)| library.eq_ignore_ascii_case("comctl32.dll"));
    let dwarf_count = if debug.is_empty() { 0 } else { DWARF_SECTIONS };
    // .text, .rdata, .data and .rsrc.
    let section_count: u16 = 4 + dwarf_count as u16;
    let section_headers_size = SECTION_HEADER_SIZE * u64::from(section_count);
    let headers_end = DOS_HEADER_SIZE
        + PE_SIGNATURE_SIZE
        + COFF_HEADER_SIZE
        + OPTIONAL_HEADER_SIZE
        + section_headers_size;
    // With a place for the section that `decorate` may add.
    let size_of_headers = align_to(headers_end + SECTION_HEADER_SIZE, FILE_ALIGNMENT);

    // ---- .text ----
    let text_rva = SECTION_ALIGNMENT;
    let text_file_offset = size_of_headers;
    let text_virtual_size = object.text.len() as u64;
    let text_raw_size = align_to(text_virtual_size, FILE_ALIGNMENT);

    // ---- .rdata: import directory table + ILT + IAT + hint/name + DLL name ----
    let rdata_rva = align_to(text_rva + text_virtual_size, SECTION_ALIGNMENT);
    let rdata_file_offset = align_to(text_file_offset + text_raw_size, FILE_ALIGNMENT);

    // One import descriptor per library: KERNEL32 for the run-time system,
    // then those of the program's `extern` declarations.
    let mut libraries: Vec<(&str, Vec<&str>)> = vec![(
        "KERNEL32.DLL",
        ImportSymbol::ALL
            .iter()
            .map(|symbol| symbol.name())
            .collect(),
    )];
    // Where each `extern` landed: (library, place in its list).
    let mut foreign_places = Vec::with_capacity(object.foreign.len());
    let foreign = object.foreign.clone();
    for (library, symbol) in &foreign {
        let at = libraries[1..]
            .iter()
            .position(|(known, _)| known == library)
            .map_or_else(
                || {
                    libraries.push((library, Vec::new()));
                    libraries.len() - 1
                },
                |at| at + 1,
            );
        foreign_places.push((at, libraries[at].1.len()));
        libraries[at].1.push(symbol);
    }

    let import_dir_off: u64 = 0;
    let import_dir_size: u64 = 20 * (libraries.len() as u64 + 1); // + a zero terminator
    let mut cursor = align_to(import_dir_off + import_dir_size, 8);
    // Lookup tables, then address tables, each ending in a zero.
    let mut table_offsets = || -> Vec<u64> {
        libraries
            .iter()
            .map(|(_, symbols)| {
                let at = cursor;
                cursor += 8 * (symbols.len() as u64 + 1);
                at
            })
            .collect()
    };
    let ilt_offsets = table_offsets();
    let iat_offsets = table_offsets();

    let mut hint_name_offsets = Vec::new();
    for (_, symbols) in &libraries {
        for symbol in symbols {
            hint_name_offsets.push(cursor);
            // WORD Hint + ASCIIZ name, padded to an even total length.
            cursor += align_to(2 + symbol.len() as u64 + 1, 2);
        }
    }
    let library_name_offsets: Vec<u64> = libraries
        .iter()
        .map(|(library, _)| {
            let at = cursor;
            cursor += library.len() as u64 + 1;
            at
        })
        .collect();
    let relocations_offset = align_to(cursor, 4);
    let rdata_virtual_size = relocations_offset + NO_RELOCATIONS.len() as u64;
    let rdata_raw_size = align_to(rdata_virtual_size, FILE_ALIGNMENT);

    // ---- .data: the generator's object.data verbatim (RW: mixes
    // read-only string constants with mutable globals) ----
    let data_rva = align_to(rdata_rva + rdata_virtual_size, SECTION_ALIGNMENT);
    let data_file_offset = align_to(rdata_file_offset + rdata_raw_size, FILE_ALIGNMENT);
    let data_virtual_size = object.data.len() as u64;
    let data_raw_size = align_to(data_virtual_size, FILE_ALIGNMENT);

    let rsrc_rva = align_to(data_rva + data_virtual_size, SECTION_ALIGNMENT);
    let rsrc_file_offset = align_to(data_file_offset + data_raw_size, FILE_ALIGNMENT);
    let rsrc = resource_section(
        &[manifest_resource(manifest(controls).into_bytes())],
        rsrc_rva,
    );
    let rsrc_virtual_size = rsrc.len() as u64;
    let rsrc_raw_size = align_to(rsrc_virtual_size, FILE_ALIGNMENT);

    // Sections with names too long for their headers, which refer to the
    // strings behind the symbols instead.
    let mut end_rva = align_to(rsrc_rva + rsrc_virtual_size, SECTION_ALIGNMENT);
    let mut end_of_file = rsrc_file_offset + rsrc_raw_size;
    let mut strings = Vec::new();
    let mut long_name = |name: String| {
        let at = 4 + strings.len(); // behind the length of the strings
        strings.extend(name.bytes().filter(|byte| *byte != 0));
        strings.push(0);
        at as u32
    };
    let dwarf = (!debug.is_empty()).then(|| {
        let image = Image {
            code: IMAGE_BASE + text_rva,
            code_len: object.text.len(),
            data: IMAGE_BASE + data_rva,
        };
        dwarf_sections(debug, NativeArchitecture::X86_64, image)
    });
    let dwarf = dwarf.as_ref().map_or(&[][..], |sections| sections);
    let mut dwarf_headers = Vec::new();
    for (name, bytes) in dwarf {
        let name = long_name(format!(".{name}"));
        dwarf_headers.push((name, end_rva, end_of_file));
        end_rva += align_to(bytes.len() as u64, SECTION_ALIGNMENT);
        end_of_file += align_to(bytes.len() as u64, FILE_ALIGNMENT);
    }
    let size_of_image = end_rva;
    let symbols_file_offset = end_of_file;
    let mut symbols = Vec::new();
    for function in &debug.functions {
        symbols.extend_from_slice(&0u32.to_le_bytes()); // the name is a string
        symbols.extend_from_slice(&long_name(function.name.clone()).to_le_bytes());
        symbols.extend_from_slice(&(function.start as u32).to_le_bytes());
        symbols.extend_from_slice(&1u16.to_le_bytes()); // in .text
        symbols.extend_from_slice(&IMAGE_SYM_TYPE_FUNCTION.to_le_bytes());
        symbols.extend_from_slice(&[IMAGE_SYM_CLASS_STATIC, 0]);
    }

    // ---- patch relocations now that every section's VA is final ----
    let text_va = IMAGE_BASE + text_rva;
    let data_va = IMAGE_BASE + data_rva;
    let iat_va = IMAGE_BASE + rdata_rva + iat_offsets[0];
    let foreign_slots: Vec<u64> = foreign_places
        .iter()
        .map(|&(library, at)| IMAGE_BASE + rdata_rva + iat_offsets[library] + 8 * at as u64)
        .collect();
    patch_relocations(&mut object, text_va, data_va, iat_va, &foreign_slots);

    // ---- build .rdata content ----
    let mut rdata = Writer {
        bytes: Vec::with_capacity(rdata_virtual_size as usize),
    };
    for (index, _) in libraries.iter().enumerate() {
        rdata.u32((rdata_rva + ilt_offsets[index]) as u32); // OriginalFirstThunk (-> ILT)
        rdata.u32(0); // TimeDateStamp
        rdata.u32(0); // ForwarderChain
        rdata.u32((rdata_rva + library_name_offsets[index]) as u32); // Name
        rdata.u32((rdata_rva + iat_offsets[index]) as u32); // FirstThunk (-> IAT)
    }
    rdata.push_bytes(&[0u8; 20]); // null descriptor terminator
    // The address tables start as copies of the lookup tables: RVAs into the
    // hint/name table. The loader overwrites them with the addresses, and
    // generated `call [rip+disp32]` instructions read those.
    for offsets in [&ilt_offsets, &iat_offsets] {
        let mut names = hint_name_offsets.iter();
        for (index, (_, symbols)) in libraries.iter().enumerate() {
            rdata.pad_to(offsets[index] as usize);
            for _ in symbols {
                rdata.u64(rdata_rva + names.next().expect("one name per symbol"));
            }
            rdata.u64(0);
        }
    }
    let names = libraries.iter().flat_map(|(_, symbols)| symbols);
    for (symbol, &offset) in names.zip(hint_name_offsets.iter()) {
        rdata.pad_to(offset as usize);
        rdata.u16(0); // Hint
        rdata.push_bytes(symbol.as_bytes());
        rdata.u8(0); // NUL terminator
    }
    for ((library, _), &offset) in libraries.iter().zip(&library_name_offsets) {
        rdata.pad_to(offset as usize);
        rdata.push_bytes(library.as_bytes());
        rdata.u8(0);
    }
    rdata.pad_to(relocations_offset as usize);
    rdata.push_bytes(&NO_RELOCATIONS);
    debug_assert_eq!(rdata.bytes.len() as u64, rdata_virtual_size);
    rdata.pad_to(rdata_raw_size as usize);

    // ---- assemble the full file ----
    let mut out = Writer {
        bytes: Vec::with_capacity(size_of_image as usize),
    };

    // DOS header: the Windows loader only reads e_magic and follows
    // e_lfanew straight to the PE signature, so a stub-less "tiny PE"
    // (zero bytes between the two) loads fine.
    out.push_bytes(b"MZ");
    out.pad_to(0x3c);
    out.u32(DOS_HEADER_SIZE as u32); // e_lfanew
    debug_assert_eq!(out.bytes.len() as u64, DOS_HEADER_SIZE);

    out.push_bytes(b"PE\0\0");

    // COFF file header.
    out.u16(IMAGE_FILE_MACHINE_AMD64);
    out.u16(section_count);
    out.u32(0); // TimeDateStamp
    let has_symbols = !debug.is_empty();
    out.u32(if has_symbols {
        symbols_file_offset as u32
    } else {
        0
    }); // PointerToSymbolTable
    out.u32(debug.functions.len() as u32); // NumberOfSymbols
    out.u16(OPTIONAL_HEADER_SIZE as u16);
    out.u16(IMAGE_FILE_EXECUTABLE_IMAGE | IMAGE_FILE_LARGE_ADDRESS_AWARE);

    // Optional header (IMAGE_OPTIONAL_HEADER64 / PE32+).
    out.u16(OPTIONAL_HEADER_MAGIC_PE32_PLUS);
    out.u8(14); // MajorLinkerVersion (arbitrary, unchecked by the loader)
    out.u8(0); // MinorLinkerVersion
    out.u32(text_raw_size as u32); // SizeOfCode
    out.u32((rdata_raw_size + data_raw_size + rsrc_raw_size) as u32); // SizeOfInitializedData
    out.u32(0); // SizeOfUninitializedData (no .bss; heap comes from VirtualAlloc)
    out.u32(text_rva as u32); // AddressOfEntryPoint
    out.u32(text_rva as u32); // BaseOfCode
    out.u64(IMAGE_BASE);
    out.u32(SECTION_ALIGNMENT as u32);
    out.u32(FILE_ALIGNMENT as u32);
    out.u16(6); // MajorOperatingSystemVersion
    out.u16(0); // MinorOperatingSystemVersion
    out.u16(0); // MajorImageVersion
    out.u16(0); // MinorImageVersion
    out.u16(6); // MajorSubsystemVersion
    out.u16(0); // MinorSubsystemVersion
    out.u32(0); // Win32VersionValue (reserved, must be zero)
    out.u32(size_of_image as u32);
    out.u32(size_of_headers as u32);
    out.u32(0); // CheckSum (not enforced for ordinary console EXEs)
    out.u16(IMAGE_SUBSYSTEM_WINDOWS_CUI);
    out.u16(DLL_CHARACTERISTICS);
    out.u64(SIZE_OF_STACK_RESERVE);
    out.u64(SIZE_OF_STACK_COMMIT);
    out.u64(SIZE_OF_HEAP_RESERVE);
    out.u64(SIZE_OF_HEAP_COMMIT);
    out.u32(0); // LoaderFlags (obsolete, must be zero)
    out.u32(NUMBER_OF_RVA_AND_SIZES);
    // Data directories: only Import(1), Resource(2) and Base relocation(5) are populated
    // (IAT(12) is deliberately left {0,0} -- the loader resolves
    // imports from the Import Directory Table, not this entry).
    out.u32(0);
    out.u32(0); // 0: Export
    out.u32((rdata_rva + import_dir_off) as u32);
    out.u32(import_dir_size as u32); // 1: Import
    out.u32(rsrc_rva as u32);
    out.u32(rsrc_virtual_size as u32); // 2: Resource
    for directory in 3..16 {
        let relocations = directory == 5;
        out.u32(if relocations {
            (rdata_rva + relocations_offset) as u32
        } else {
            0
        });
        out.u32(if relocations {
            NO_RELOCATIONS.len() as u32
        } else {
            0
        });
    }
    debug_assert_eq!(
        out.bytes.len() as u64,
        DOS_HEADER_SIZE + PE_SIGNATURE_SIZE + COFF_HEADER_SIZE + OPTIONAL_HEADER_SIZE
    );

    write_section_header(
        &mut out,
        b".text",
        text_virtual_size,
        text_rva,
        text_raw_size,
        text_file_offset,
        IMAGE_SCN_CNT_CODE | IMAGE_SCN_MEM_EXECUTE | IMAGE_SCN_MEM_READ,
    );
    write_section_header(
        &mut out,
        b".rdata",
        rdata_virtual_size,
        rdata_rva,
        rdata_raw_size,
        rdata_file_offset,
        IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ,
    );
    write_section_header(
        &mut out,
        b".data",
        data_virtual_size,
        data_rva,
        data_raw_size,
        data_file_offset,
        IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_WRITE,
    );
    write_section_header(
        &mut out,
        b".rsrc",
        rsrc_virtual_size,
        rsrc_rva,
        rsrc_raw_size,
        rsrc_file_offset,
        IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ,
    );
    for ((_, bytes), (name, rva, file_offset)) in dwarf.iter().zip(&dwarf_headers) {
        write_section_header(
            &mut out,
            format!("/{name}").as_bytes(),
            bytes.len() as u64,
            *rva,
            align_to(bytes.len() as u64, FILE_ALIGNMENT),
            *file_offset,
            IMAGE_SCN_CNT_INITIALIZED_DATA | IMAGE_SCN_MEM_READ | IMAGE_SCN_MEM_DISCARDABLE,
        );
    }
    debug_assert_eq!(out.bytes.len() as u64, headers_end);

    out.pad_to(size_of_headers as usize);
    debug_assert_eq!(out.bytes.len() as u64, text_file_offset);
    out.push_bytes(&object.text);
    out.pad_to((text_file_offset + text_raw_size) as usize);

    debug_assert_eq!(out.bytes.len() as u64, rdata_file_offset);
    out.push_bytes(&rdata.bytes);
    out.pad_to((rdata_file_offset + rdata_raw_size) as usize);

    debug_assert_eq!(out.bytes.len() as u64, data_file_offset);
    out.push_bytes(&object.data);
    out.pad_to((data_file_offset + data_raw_size) as usize);

    debug_assert_eq!(out.bytes.len() as u64, rsrc_file_offset);
    out.push_bytes(&rsrc);
    out.pad_to((rsrc_file_offset + rsrc_raw_size) as usize);

    for ((_, bytes), (_, _, file_offset)) in dwarf.iter().zip(&dwarf_headers) {
        out.pad_to(*file_offset as usize);
        out.push_bytes(bytes);
    }
    if has_symbols {
        out.pad_to(symbols_file_offset as usize);
        out.push_bytes(&symbols);
        out.u32(4 + strings.len() as u32);
        out.push_bytes(&strings);
    }

    out.bytes
}

fn write_section_header(
    out: &mut Writer,
    name: &[u8],
    virtual_size: u64,
    virtual_address: u64,
    size_of_raw_data: u64,
    pointer_to_raw_data: u64,
    characteristics: u32,
) {
    let mut name_field = [0u8; 8];
    name_field[..name.len()].copy_from_slice(name);
    out.push_bytes(&name_field);
    out.u32(virtual_size as u32);
    out.u32(virtual_address as u32);
    out.u32(size_of_raw_data as u32);
    out.u32(pointer_to_raw_data as u32);
    out.u32(0); // PointerToRelocations
    out.u32(0); // PointerToLinenumbers
    out.u16(0); // NumberOfRelocations
    out.u16(0); // NumberOfLinenumbers
    out.u32(characteristics);
}

fn patch_relocations(
    object: &mut ObjectFile,
    text_va: u64,
    data_va: u64,
    iat_va: u64,
    foreign_slots: &[u64],
) {
    for reloc in &object.relocs {
        let target = match reloc.target {
            RelocTarget::Text(label) => text_va + object.text_labels[label.place()] as u64,
            RelocTarget::Data(label) => data_va + object.data_labels[label.0] as u64,
            RelocTarget::Import(symbol) => iat_va + (symbol.iat_index() as u64) * 8,
            RelocTarget::Foreign(index) => foreign_slots[index as usize],
        };
        let next = text_va + reloc.pos as u64 + 4;
        let value = (target as i64 - next as i64) as i32;
        object.text[reloc.pos..reloc.pos + 4].copy_from_slice(&value.to_le_bytes());
    }
}

pub(crate) fn text_start(image: &[u8]) -> Option<usize> {
    let start =
        (DOS_HEADER_SIZE + PE_SIGNATURE_SIZE + COFF_HEADER_SIZE + OPTIONAL_HEADER_SIZE) as usize;
    if image.get(start..start + 5)? != b".text" {
        return None;
    }
    Some(u32::from_le_bytes(image.get(start + 20..start + 24)?.try_into().ok()?) as usize)
}
