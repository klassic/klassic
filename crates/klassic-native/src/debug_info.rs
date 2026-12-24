//! What debuggers and profilers read: the names of functions, the source line
//! of each instruction and how to find a caller's frame.
//!
//! A program gets a symbol table and DWARF sections behind the parts that are
//! used at run time, so they cost space in the file but no time. The tables of
//! DWARF are the same for ELF, Mach-O and PE; `elf.rs`, `macho.rs` and `pe.rs`
//! have symbol tables of their own.

use super::NativeArchitecture;

/// A place in the source.
#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct Place {
    pub(crate) file: String,
    pub(crate) line: usize,
    pub(crate) column: usize,
}

/// One function of the machine code. All addresses count from the start of
/// the code.
#[derive(Clone, Debug)]
pub(crate) struct Function {
    pub(crate) name: String,
    pub(crate) place: Option<Place>,
    pub(crate) start: usize,
    pub(crate) end: usize,
    pub(crate) frame: Frame,
}

/// How a function finds its caller.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Frame {
    /// Nothing is known about it.
    Unknown,
    /// Code of a function that stands apart from the rest of it: the frame is
    /// there from the start, with `slots` bytes above the frame register.
    Inside { slots: u32 },
    /// Nothing called it: from `ready` on the frame register points to the
    /// lowest of `slots` bytes.
    Outermost { ready: usize, slots: u32 },
    /// The prologue has saved the caller's frame register at `pushed`, made
    /// room for the slots at `reserved` and set the frame register at `ready`.
    Called {
        pushed: usize,
        reserved: usize,
        ready: usize,
        slots: u32,
    },
}

#[derive(Clone, Debug, Default)]
pub(crate) struct DebugInfo {
    pub(crate) functions: Vec<Function>,
    /// Where the instructions from an address on were written; `None` for
    /// code of the compiler's own. Ascending.
    pub(crate) lines: Vec<(usize, Option<Place>)>,
}

impl DebugInfo {
    /// The code ends at `code_len`, and the last function with it.
    pub(crate) fn end_at(&mut self, code_len: usize) {
        if let Some(last) = self.functions.last_mut() {
            last.end = code_len;
        }
    }

    pub(crate) fn is_empty(&self) -> bool {
        self.functions.is_empty()
    }
}

/// The sections of DWARF, by their names without the mark in front that each
/// file format has, for code of `code_len` bytes at `code_address`.
pub(crate) fn dwarf_sections(
    info: &DebugInfo,
    architecture: NativeArchitecture,
    code_address: u64,
    code_len: usize,
) -> [(&'static str, Vec<u8>); 4] {
    let tables = Tables::new(info, architecture, code_address, code_len);
    let (units, abbreviations) = tables.units();
    [
        ("debug_info", units),
        ("debug_abbrev", abbreviations),
        ("debug_line", tables.lines()),
        ("debug_frame", tables.frames()),
    ]
}

fn uleb(out: &mut Vec<u8>, mut value: u64) {
    loop {
        let byte = (value & 0x7f) as u8;
        value >>= 7;
        out.push(if value == 0 { byte } else { byte | 0x80 });
        if value == 0 {
            return;
        }
    }
}

fn sleb(out: &mut Vec<u8>, mut value: i64) {
    loop {
        let byte = (value & 0x7f) as u8;
        value >>= 7;
        let done = (value == 0 && byte & 0x40 == 0) || (value == -1 && byte & 0x40 != 0);
        out.push(if done { byte } else { byte | 0x80 });
        if done {
            return;
        }
    }
}

fn text(out: &mut Vec<u8>, value: &str) {
    out.extend(value.bytes().filter(|byte| *byte != 0));
    out.push(0);
}

fn u32_at(out: &mut [u8], at: usize, value: usize) {
    out[at..at + 4].copy_from_slice(&(value as u32).to_le_bytes());
}

/// Append to `out` a unit that starts with its own length.
fn with_length(out: &mut Vec<u8>, write: impl FnOnce(&mut Vec<u8>)) {
    let at = out.len();
    out.extend_from_slice(&[0; 4]);
    write(out);
    let length = out.len() - at - 4;
    u32_at(out, at, length);
}

struct Tables<'a> {
    info: &'a DebugInfo,
    architecture: NativeArchitecture,
    code_address: u64,
    code_len: usize,
    files: Vec<&'a str>,
}

impl<'a> Tables<'a> {
    fn new(
        info: &'a DebugInfo,
        architecture: NativeArchitecture,
        code_address: u64,
        code_len: usize,
    ) -> Self {
        let mut files: Vec<&str> = Vec::new();
        let functions = info.functions.iter().map(|function| &function.place);
        for place in functions.chain(info.lines.iter().map(|(_, place)| place)) {
            if let Some(place) = place
                && !files.contains(&place.file.as_str())
            {
                files.push(&place.file);
            }
        }
        Self {
            info,
            architecture,
            code_address,
            code_len,
            files,
        }
    }

    /// The number of a file in the line table, which counts from 1.
    fn file(&self, place: &Place) -> u64 {
        let at = self.files.iter().position(|file| *file == place.file);
        at.map_or(0, |at| at as u64 + 1)
    }

    /// `.debug_line`, version 4.
    fn lines(&self) -> Vec<u8> {
        const LINE_BASE: i64 = -5;
        const LINE_RANGE: i64 = 14;
        const OPCODE_BASE: u8 = 13;
        let mut out = Vec::new();
        with_length(&mut out, |out| {
            out.extend_from_slice(&4u16.to_le_bytes());
            with_length(out, |out| {
                out.extend_from_slice(&[1, 1, 1, LINE_BASE as u8, LINE_RANGE as u8, OPCODE_BASE]);
                out.extend_from_slice(&[0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 0, 1]);
                out.push(0); // no directories
                for file in &self.files {
                    text(out, file);
                    out.extend_from_slice(&[0, 0, 0]);
                }
                out.push(0);
            });
            // Code of the compiler's own ends a sequence: it has no line.
            let mut current: Option<(usize, u64, i64, u64)> = None;
            let end = |out: &mut Vec<u8>, bytes: usize| {
                out.push(2);
                uleb(out, bytes as u64);
                out.extend_from_slice(&[0, 1, 1]);
            };
            for (at, place) in &self.info.lines {
                let Some(place) = place else {
                    if let Some((address, ..)) = current.take() {
                        end(out, at - address);
                    }
                    continue;
                };
                let (address, file, line, column) = current.unwrap_or_else(|| {
                    out.extend_from_slice(&[0, 9, 2]); // set the address
                    let start = self.code_address + *at as u64;
                    out.extend_from_slice(&start.to_le_bytes());
                    (*at, 1, 1, 0)
                });
                let new_file = self.file(place);
                let (new_line, new_column) = (place.line as i64, place.column as u64);
                if new_file != file {
                    out.push(4);
                    uleb(out, new_file);
                }
                if new_column != column {
                    out.push(5);
                    uleb(out, new_column);
                }
                let lines = new_line - line;
                let special = (lines - LINE_BASE)
                    + LINE_RANGE * (at - address) as i64
                    + i64::from(OPCODE_BASE);
                if (LINE_BASE..LINE_BASE + LINE_RANGE).contains(&lines) && special <= 255 {
                    out.push(special as u8);
                } else {
                    out.push(2);
                    uleb(out, (at - address) as u64);
                    out.push(3);
                    sleb(out, lines);
                    out.push(1);
                }
                current = Some((*at, new_file, new_line, new_column));
            }
            if let Some((address, ..)) = current {
                end(out, self.code_len - address);
            }
        });
        out
    }

    /// `.debug_info` and `.debug_abbrev`, version 4.
    fn units(&self) -> (Vec<u8>, Vec<u8>) {
        const UNIT: u8 = 1;
        const FUNCTION: u8 = 2;
        const PLACED_FUNCTION: u8 = 3;
        let abbreviations: &[u8] = &[
            // DW_TAG_compile_unit with children: producer, language, name,
            // statement list, low and high address.
            UNIT,
            0x11,
            1,
            0x25,
            0x08,
            0x13,
            0x05,
            0x03,
            0x08,
            0x10,
            0x17,
            0x11,
            0x01,
            0x12,
            0x07,
            0,
            0, // DW_TAG_subprogram: name, low and high address.
            FUNCTION,
            0x2e,
            0,
            0x03,
            0x08,
            0x11,
            0x01,
            0x12,
            0x07,
            0,
            0,
            // The same with file and line.
            PLACED_FUNCTION,
            0x2e,
            0,
            0x03,
            0x08,
            0x11,
            0x01,
            0x12,
            0x07,
            0x3a,
            0x0f,
            0x3b,
            0x0f,
            0,
            0,
            0,
        ];
        let mut out = Vec::new();
        with_length(&mut out, |out| {
            out.extend_from_slice(&4u16.to_le_bytes());
            out.extend_from_slice(&0u32.to_le_bytes());
            out.push(8);
            out.push(UNIT);
            text(out, concat!("klassic ", env!("CARGO_PKG_VERSION")));
            // DW_LANG_C: no number stands for Klassic, and debuggers read
            // expressions in the way of the language named here.
            out.extend_from_slice(&2u16.to_le_bytes());
            text(out, self.files.first().unwrap_or(&""));
            out.extend_from_slice(&0u32.to_le_bytes());
            out.extend_from_slice(&self.code_address.to_le_bytes());
            out.extend_from_slice(&(self.code_len as u64).to_le_bytes());
            for function in &self.info.functions {
                // A breakpoint on a function stops where it begins.
                if matches!(function.frame, Frame::Inside { .. }) {
                    continue;
                }
                out.push(match function.place {
                    Some(_) => PLACED_FUNCTION,
                    None => FUNCTION,
                });
                text(out, &function.name);
                let address = self.code_address + function.start as u64;
                out.extend_from_slice(&address.to_le_bytes());
                out.extend_from_slice(&((function.end - function.start) as u64).to_le_bytes());
                if let Some(place) = &function.place {
                    uleb(out, self.file(place));
                    uleb(out, place.line as u64);
                }
            }
            out.push(0);
        });
        (out, abbreviations.to_vec())
    }

    /// `.debug_frame`: where the caller's frame is at each instruction.
    fn frames(&self) -> Vec<u8> {
        const DEFINE: u8 = 0x0c; // register and offset
        const DEFINE_OFFSET: u8 = 0x0e;
        const UNDEFINED: u8 = 0x07;
        const SAVED: u8 = 0x80; // or'ed with the register
        const ADVANCE: u8 = 0x04; // by 32 bits
        // DWARF's numbers of the frame register, the stack pointer and the
        // return address, and what a call leaves on the stack.
        let (frame, stack, link, called) = match self.architecture {
            NativeArchitecture::X86_64 => (6u8, 7u8, 16u8, 8u64),
            NativeArchitecture::Aarch64 => (29, 31, 30, 0),
        };
        let pad = |out: &mut Vec<u8>, from: usize| {
            while !(out.len() - from).is_multiple_of(8) {
                out.push(0);
            }
        };
        let mut out = Vec::new();
        with_length(&mut out, |out| {
            out.extend_from_slice(&u32::MAX.to_le_bytes());
            out.extend_from_slice(&[1, 0, 1]); // version, no additions, units of code
            sleb(out, -8);
            out.push(link);
            out.push(DEFINE);
            uleb(out, u64::from(stack));
            uleb(out, called);
            if called != 0 {
                out.extend_from_slice(&[SAVED | link, 1]);
            }
            pad(out, 0);
        });
        for function in &self.info.functions {
            if matches!(function.frame, Frame::Unknown) {
                continue;
            }
            let begin = out.len();
            with_length(&mut out, |out| {
                out.extend_from_slice(&0u32.to_le_bytes());
                let address = self.code_address + function.start as u64;
                out.extend_from_slice(&address.to_le_bytes());
                out.extend_from_slice(&((function.end - function.start) as u64).to_le_bytes());
                let mut at = function.start;
                let mut advance = |out: &mut Vec<u8>, to: usize| {
                    out.push(ADVANCE);
                    out.extend_from_slice(&((to - at) as u32).to_le_bytes());
                    at = to;
                };
                match function.frame {
                    Frame::Unknown => {}
                    Frame::Inside { slots } => {
                        out.push(DEFINE);
                        uleb(out, u64::from(frame));
                        uleb(out, 16 + u64::from(slots));
                        out.extend_from_slice(&[SAVED | frame, 2]);
                        if called == 0 {
                            out.extend_from_slice(&[SAVED | link, 1]);
                        }
                    }
                    Frame::Outermost { ready, slots } => {
                        out.push(UNDEFINED);
                        uleb(out, u64::from(link));
                        advance(out, ready);
                        out.push(DEFINE);
                        uleb(out, u64::from(frame));
                        uleb(out, u64::from(slots));
                    }
                    Frame::Called {
                        pushed,
                        reserved,
                        ready,
                        slots,
                    } => {
                        advance(out, pushed);
                        out.push(DEFINE_OFFSET);
                        uleb(out, 16);
                        out.extend_from_slice(&[SAVED | frame, 2]);
                        if called == 0 {
                            out.extend_from_slice(&[SAVED | link, 1]);
                        }
                        advance(out, reserved);
                        out.push(DEFINE_OFFSET);
                        uleb(out, 16 + u64::from(slots));
                        advance(out, ready);
                        out.push(DEFINE);
                        uleb(out, u64::from(frame));
                        uleb(out, 16 + u64::from(slots));
                    }
                }
                pad(out, begin);
            });
        }
        out
    }

    /// `.symtab` and `.strtab`. Every symbol is local.
    fn symbols(&self) -> (Vec<u8>, Vec<u8>) {
        let mut symbols = vec![0u8; 24];
        let mut names = vec![0u8];
        for function in &self.info.functions {
            symbols.extend_from_slice(&(names.len() as u32).to_le_bytes());
            text(&mut names, &function.name);
            symbols.extend_from_slice(&[2, 0]); // a local function
            symbols.extend_from_slice(&1u16.to_le_bytes());
            let address = self.code_address + function.start as u64;
            symbols.extend_from_slice(&address.to_le_bytes());
            symbols.extend_from_slice(&((function.end - function.start) as u64).to_le_bytes());
        }
        (symbols, names)
    }
}

// Kinds of segments.
const LOAD: u32 = 1;
const DYNAMIC_SEGMENT: u32 = 2;
const INTERPRETER: u32 = 3;

/// A program header.
struct Segment {
    kind: u32,
    flags: u32,
    offset: u64,
    address: u64,
    in_file: u64,
    in_memory: u64,
}

fn segments(image: &[u8]) -> Vec<Segment> {
    let count = usize::from(u16::from_le_bytes([image[0x38], image[0x39]]));
    let headers = image[0x40..].as_chunks::<56>().0.iter().take(count);
    let segments = headers.map(|header| {
        let half = |at: usize| u32::from_le_bytes(header[at..at + 4].try_into().unwrap());
        let word = |at: usize| u64::from_le_bytes(header[at..at + 8].try_into().unwrap());
        Segment {
            kind: half(0),
            flags: half(4),
            offset: word(8),
            address: word(16),
            in_file: word(32),
            in_memory: word(40),
        }
    });
    segments.collect()
}

/// Address and size of the names that the table `dynamic` refers to.
fn dynamic_strings(image: &[u8], dynamic: &Segment) -> (u64, u64) {
    const ADDRESS: u64 = 5;
    const SIZE: u64 = 10;
    let table = &image[dynamic.offset as usize..][..dynamic.in_file as usize];
    let entry = |tag: u64| {
        let word = |bytes: &[u8]| u64::from_le_bytes(bytes.try_into().unwrap());
        let mut entries = table.as_chunks::<16>().0.iter();
        let entry = entries.find(|entry| word(&entry[..8]) == tag);
        entry.map_or(0, |entry| word(&entry[8..]))
    };
    (entry(ADDRESS), entry(SIZE))
}

/// Add the tables, and a section table that names them, to the ELF executable
/// `image`, whose code of `code_len` bytes is at `code_offset` in the file and
/// at `code_address` in memory.
pub(crate) fn append_to_elf(
    image: &mut Vec<u8>,
    info: &DebugInfo,
    architecture: NativeArchitecture,
    (code_offset, code_address, code_len): (u64, u64, usize),
) {
    let tables = Tables::new(info, architecture, code_address, code_len);
    let (symbols, names) = tables.symbols();
    let symbol_count = symbols.len() / 24;
    let dwarf = dwarf_sections(info, architecture, code_address, code_len);
    let mut sections = dwarf
        .map(|(name, bytes)| (format!(".{name}"), bytes))
        .to_vec();
    sections.push((".symtab".to_owned(), symbols));
    sections.push((".strtab".to_owned(), names));

    struct Header {
        name: u32,
        kind: u32,
        flags: u64,
        address: u64,
        offset: u64,
        size: u64,
        link: u32,
        info: u32,
        align: u64,
        entry: u64,
    }
    let mut section_names = vec![0u8];
    let mut named = |name: &str| {
        let at = section_names.len() as u32;
        text(&mut section_names, name);
        at
    };
    const PROGRAM: u32 = 1;
    const SYMBOLS: u32 = 2;
    const STRINGS: u32 = 3;
    const DYNAMIC: u32 = 6;
    const ZEROS: u32 = 8;
    let mut headers = vec![Header {
        name: named(".text"),
        kind: PROGRAM,
        flags: 6, // in memory, executable
        address: code_address,
        offset: code_offset,
        size: code_len as u64,
        link: 0,
        info: 0,
        align: 16,
        entry: 0,
    }];
    // `strip` keeps of the loaded parts what a section names. The parts that
    // the dynamic loader finds by headers of their own are sections as well.
    let segments = segments(image);
    for segment in &segments {
        let end = segment.address + segment.in_file;
        if segment.kind != LOAD || (segment.address..end).contains(&code_address) {
            continue;
        }
        let writable = segment.flags & 2 != 0;
        let mut section = |name: &str, kind: u32, address: u64, size: u64| {
            if size > 0 {
                // The names in `.dynamic` are in the strings before it.
                let strings = headers.iter().position(|header| header.kind == STRINGS);
                let link = strings.filter(|_| kind == DYNAMIC).unwrap_or(0) as u32 + 1;
                headers.push(Header {
                    name: named(name),
                    kind,
                    flags: if writable { 3 } else { 2 },
                    address,
                    offset: segment.offset + (address - segment.address),
                    size,
                    link: if kind == DYNAMIC { link } else { 0 },
                    info: 0,
                    align: 1,
                    entry: if kind == DYNAMIC { 16 } else { 0 },
                });
            }
        };
        let name = if writable { ".data" } else { ".rodata" };
        let mut parts: Vec<(&str, u32, u64, u64)> = Vec::new();
        for part in &segments {
            match part.kind {
                INTERPRETER => parts.push((".interp", PROGRAM, part.address, part.in_file)),
                DYNAMIC_SEGMENT => {
                    parts.push((".dynamic", DYNAMIC, part.address, part.in_file));
                    let (address, bytes) = dynamic_strings(image, part);
                    parts.push((".dynstr", STRINGS, address, bytes));
                }
                _ => {}
            }
        }
        parts.retain(|(_, _, address, _)| (segment.address..end).contains(address));
        parts.sort_by_key(|(_, _, address, _)| *address);
        let mut at = segment.address;
        for (part, kind, address, bytes) in parts {
            section(name, PROGRAM, at, address - at);
            section(part, kind, address, bytes);
            at = address + bytes;
        }
        section(name, PROGRAM, at, end - at);
        section(".bss", ZEROS, end, segment.in_memory - segment.in_file);
    }
    for (name, bytes) in &sections {
        image.resize(image.len().next_multiple_of(8), 0);
        let symbols = name == ".symtab";
        headers.push(Header {
            name: named(name),
            kind: match name.as_str() {
                ".symtab" => SYMBOLS,
                ".strtab" => STRINGS,
                _ => PROGRAM,
            },
            flags: 0,
            address: 0,
            offset: image.len() as u64,
            size: bytes.len() as u64,
            // The names of the symbols are in the section after them. All
            // symbols are local, so the first other one is behind the last.
            link: if symbols { headers.len() as u32 + 2 } else { 0 },
            info: if symbols { symbol_count as u32 } else { 0 },
            align: if symbols { 8 } else { 1 },
            entry: if symbols { 24 } else { 0 },
        });
        image.extend_from_slice(bytes);
    }
    let name = named(".shstrtab");
    headers.push(Header {
        name,
        kind: STRINGS,
        flags: 0,
        address: 0,
        offset: image.len() as u64,
        size: section_names.len() as u64,
        link: 0,
        info: 0,
        align: 1,
        entry: 0,
    });
    image.extend_from_slice(&section_names);

    image.resize(image.len().next_multiple_of(8), 0);
    let table = image.len() as u64;
    image.extend_from_slice(&[0; 64]);
    for header in &headers {
        image.extend_from_slice(&header.name.to_le_bytes());
        image.extend_from_slice(&header.kind.to_le_bytes());
        for word in [header.flags, header.address, header.offset, header.size] {
            image.extend_from_slice(&word.to_le_bytes());
        }
        image.extend_from_slice(&header.link.to_le_bytes());
        image.extend_from_slice(&header.info.to_le_bytes());
        image.extend_from_slice(&header.align.to_le_bytes());
        image.extend_from_slice(&header.entry.to_le_bytes());
    }
    image[0x28..0x30].copy_from_slice(&table.to_le_bytes());
    image[0x3a..0x3c].copy_from_slice(&64u16.to_le_bytes());
    let count = headers.len() as u16 + 1;
    image[0x3c..0x3e].copy_from_slice(&count.to_le_bytes());
    image[0x3e..0x40].copy_from_slice(&(count - 1).to_le_bytes());
}
