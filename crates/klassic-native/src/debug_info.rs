//! What debuggers and profilers read: the names of functions, the source line
//! of each instruction, how to find a caller's frame, and the variables.
//!
//! A program gets a symbol table and DWARF sections behind the parts that are
//! used at run time, so they cost space in the file but no time. The tables of
//! DWARF are the same for ELF, Mach-O and PE; `elf.rs`, `macho.rs` and `pe.rs`
//! have symbol tables of their own.

use super::NativeArchitecture;
use super::gc_codegen::production::HEAP_BASE;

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
    pub(crate) variables: Vec<Variable>,
}

/// A variable, which has a value between two addresses. It is in a slot of the
/// frame, counted from the frame register.
#[derive(Clone, Debug)]
pub(crate) struct Variable {
    pub(crate) name: String,
    /// Its place in `DebugInfo::types`.
    pub(crate) ty: usize,
    pub(crate) parameter: bool,
    pub(crate) start: usize,
    pub(crate) end: usize,
    pub(crate) slot: u32,
    /// The slot has the address of the value.
    pub(crate) in_cell: bool,
    /// Between which addresses the value is in a register instead, whose
    /// number is DWARF's. Ascending.
    pub(crate) registers: Vec<(usize, usize, u8)>,
}

#[derive(Clone, Copy, Debug)]
pub(crate) enum NumberKind {
    Signed,
    Unsigned,
    Float,
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct Number {
    pub(crate) kind: NumberKind,
    pub(crate) bytes: u8,
}

/// A type of variables. All values take eight bytes. What is not one of the
/// first three is a reference: the address of an object.
#[derive(Clone, Debug)]
pub(crate) enum Type {
    Whole,
    Double,
    Boolean,
    /// A number in an array, which can take less than a word.
    Packed(String, Number),
    /// A reference to an object that holds one of the three.
    Boxed {
        name: String,
        of: usize,
    },
    Object {
        name: String,
        members: Vec<Member>,
    },
}

/// A part of an object. `support/klassic_debugger.py` knows the names that
/// begin with `$`.
#[derive(Clone, Debug)]
pub(crate) struct Member {
    name: String,
    offset: u32,
    holds: Holds,
}

#[derive(Clone, Debug)]
pub(crate) enum Holds {
    /// A value itself.
    Value(usize),
    /// The collector's word for the address of an object, which holds a value
    /// of the type if that is no reference itself.
    Reference(usize),
    /// The number of one of these names.
    Tag(Vec<String>),
    /// The members of one variant of an enum.
    Part(Vec<Member>),
}

impl Member {
    pub(crate) fn new(name: &str, offset: u32, holds: Holds) -> Self {
        Self {
            name: name.to_owned(),
            offset,
            holds,
        }
    }
}

/// How a function finds its caller.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Frame {
    /// Routines whose way back is known only where they begin, which is what
    /// a debugger needs to step over a call of them.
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
    pub(crate) types: Vec<Type>,
    /// Where in the writable data the address of the collector's state is.
    pub(crate) runtime: Option<usize>,
}

/// The places of a program's code and of its writable data in memory.
#[derive(Clone, Copy, Debug)]
pub(crate) struct Image {
    pub(crate) code: u64,
    pub(crate) code_len: usize,
    pub(crate) data: u64,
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

pub(crate) const DWARF_SECTIONS: usize = 5;

/// The sections of DWARF, by their names without the mark in front that each
/// file format has.
pub(crate) fn dwarf_sections(
    info: &DebugInfo,
    architecture: NativeArchitecture,
    image: Image,
) -> [(&'static str, Vec<u8>); DWARF_SECTIONS] {
    let tables = Tables::new(info, architecture, image);
    let Units {
        info,
        mut locations,
    } = tables.units();
    if locations.is_empty() {
        // An empty list: Windows does not start a program that has a section
        // without contents.
        locations.resize(16, 0);
    }
    [
        ("debug_info", info),
        ("debug_abbrev", abbreviations()),
        ("debug_loc", locations),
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

/// The kinds of entries in `.debug_info`: a tag with its attributes.
#[derive(Clone, Copy)]
#[repr(u8)]
enum Entry {
    Unit = 1,
    Function,
    PlacedFunction,
    FunctionWithVariables,
    PlacedFunctionWithVariables,
    ListedParameter,
    Block,
    Variable,
    ListedVariable,
    Base,
    Pointer,
    Named,
    Structure,
    Member,
    Enumeration,
    Enumerator,
    Global,
}

/// `.debug_abbrev`, for the entries above.
fn abbreviations() -> Vec<u8> {
    const NAME: [u8; 2] = [0x03, 0x08];
    const LOW: [u8; 2] = [0x11, 0x01];
    const HIGH: [u8; 2] = [0x12, 0x07];
    const FILE: [u8; 2] = [0x3a, 0x0f];
    const LINE: [u8; 2] = [0x3b, 0x0f];
    const TYPE: [u8; 2] = [0x49, 0x13];
    const SIZE: [u8; 2] = [0x0b, 0x0f];
    const FRAME: [u8; 2] = [0x40, 0x18];
    const PLACE: [u8; 2] = [0x02, 0x18];
    const PLACES: [u8; 2] = [0x02, 0x17];
    // Tag, whether there are entries inside, and attributes with their forms.
    let entries: [(Entry, u8, bool, &[[u8; 2]]); 17] = [
        // Producer, language, name, table of lines and the code.
        (
            Entry::Unit,
            0x11,
            true,
            &[[0x25, 0x08], [0x13, 0x05], NAME, [0x10, 0x17], LOW, HIGH],
        ),
        (Entry::Function, 0x2e, false, &[NAME, LOW, HIGH]),
        (
            Entry::PlacedFunction,
            0x2e,
            false,
            &[NAME, LOW, HIGH, FILE, LINE],
        ),
        (
            Entry::FunctionWithVariables,
            0x2e,
            true,
            &[NAME, LOW, HIGH, FRAME],
        ),
        (
            Entry::PlacedFunctionWithVariables,
            0x2e,
            true,
            &[NAME, LOW, HIGH, FILE, LINE, FRAME],
        ),
        (Entry::ListedParameter, 0x05, false, &[NAME, TYPE, PLACES]),
        (Entry::Block, 0x0b, true, &[LOW, HIGH]),
        (Entry::Variable, 0x34, false, &[NAME, TYPE, PLACE]),
        (Entry::ListedVariable, 0x34, false, &[NAME, TYPE, PLACES]),
        (Entry::Base, 0x24, false, &[NAME, SIZE, [0x3e, 0x0b]]),
        (Entry::Pointer, 0x0f, false, &[SIZE, TYPE]),
        (Entry::Named, 0x16, false, &[NAME, TYPE]),
        // The line keeps types of one name apart.
        (Entry::Structure, 0x13, true, &[NAME, SIZE, LINE]),
        (Entry::Member, 0x0d, false, &[NAME, TYPE, [0x38, 0x0f]]),
        (Entry::Enumeration, 0x04, true, &[SIZE, TYPE]),
        (Entry::Enumerator, 0x28, false, &[NAME, [0x1c, 0x0f]]),
        (Entry::Global, 0x34, false, &[NAME, TYPE, PLACE]),
    ];
    let mut out = Vec::new();
    for (entry, tag, inner, attributes) in entries {
        out.extend_from_slice(&[entry as u8, tag, u8::from(inner)]);
        out.extend(attributes.iter().flatten());
        out.extend_from_slice(&[0, 0]);
    }
    out.push(0);
    out
}

/// A DWARF expression for the address of a variable in the frame.
fn place_in_frame(variable: &Variable) -> Vec<u8> {
    let mut place = vec![0x91]; // DW_OP_fbreg
    sleb(&mut place, i64::from(variable.slot));
    if variable.in_cell {
        place.push(0x06); // DW_OP_deref
    }
    place
}

/// Where the entries of a type are: the one of a variable, and the one of the
/// word in an object that leads to such a value.
#[derive(Clone, Copy, Default)]
struct TypePlaces {
    itself: usize,
    referred: usize,
}

#[derive(Default)]
struct Units {
    info: Vec<u8>,
    locations: Vec<u8>,
}

impl Units {
    fn text(&mut self, value: &str) {
        text(&mut self.info, value);
    }

    fn address(&mut self, value: u64) {
        self.info.extend_from_slice(&value.to_le_bytes());
    }

    fn reference(&mut self, to: usize) {
        self.info.extend_from_slice(&(to as u32).to_le_bytes());
    }

    fn base(&mut self, name: &str, size: u8, encoding: u8) -> usize {
        let at = self.info.len();
        self.info.push(Entry::Base as u8);
        self.text(name);
        self.info.extend_from_slice(&[size, encoding]);
        at
    }

    fn pointer(&mut self, to: usize) -> usize {
        let at = self.info.len();
        self.info.extend_from_slice(&[Entry::Pointer as u8, 8]);
        self.reference(to);
        at
    }

    fn named(&mut self, name: &str, of: usize) -> usize {
        let at = self.info.len();
        self.info.push(Entry::Named as u8);
        self.text(name);
        self.reference(of);
        at
    }

    fn types(&mut self, types: &[Type]) -> Vec<TypePlaces> {
        const SIGNED: u8 = 5;
        const UNSIGNED: u8 = 7;
        const FLOAT: u8 = 4;
        const BOOLEAN: u8 = 2;
        let mut places = vec![TypePlaces::default(); types.len()];
        for (at, ty) in types.iter().enumerate() {
            let itself = match ty {
                Type::Whole => self.base("Int", 8, SIGNED),
                Type::Double => self.base("Double", 8, FLOAT),
                // All but the lowest byte is zero.
                Type::Boolean => self.base("Boolean", 1, BOOLEAN),
                Type::Packed(name, number) => {
                    let encoding = match number.kind {
                        NumberKind::Signed => SIGNED,
                        NumberKind::Unsigned => UNSIGNED,
                        NumberKind::Float => FLOAT,
                    };
                    self.base(name, number.bytes, encoding)
                }
                _ => continue,
            };
            let referred = self.pointer(itself);
            places[at] = TypePlaces { itself, referred };
        }
        // References from the entries of types to such that come later.
        let mut open = Vec::new();
        for (at, ty) in types.iter().enumerate() {
            let place = match ty {
                Type::Whole | Type::Double | Type::Boolean | Type::Packed(..) => continue,
                Type::Boxed { name, of } => {
                    let referred = places[*of].referred;
                    self.named(name, referred)
                }
                Type::Object { name, members } => {
                    // Each type of objects has a name that no other one has.
                    let unique = format!("{name}#{at}");
                    let structure = self.structure(&unique, at, members, &mut open);
                    let pointer = self.pointer(structure);
                    self.named(name, pointer)
                }
            };
            places[at] = TypePlaces {
                itself: place,
                referred: place,
            };
        }
        for (at, ty, itself) in open {
            let places: TypePlaces = places[ty];
            let to = if itself {
                places.itself
            } else {
                places.referred
            };
            u32_at(&mut self.info, at, to);
        }
        places
    }

    /// Notes in `open` where the entry of a type is still to be filled in:
    /// the place, the type, and whether its values are meant themselves.
    fn structure(
        &mut self,
        name: &str,
        number: usize,
        members: &[Member],
        open: &mut Vec<(usize, usize, bool)>,
    ) -> usize {
        // The entries of a member's type come before it.
        let inner: Vec<usize> = members
            .iter()
            .map(|member| match &member.holds {
                Holds::Part(parts) => self.structure(&member.name, number, parts, open),
                Holds::Tag(names) => self.enumeration(names),
                _ => 0,
            })
            .collect();
        let at = self.info.len();
        self.info.push(Entry::Structure as u8);
        self.text(name);
        uleb(&mut self.info, size_of(members));
        uleb(&mut self.info, number as u64 + 1);
        for (member, inner) in members.iter().zip(inner) {
            self.info.push(Entry::Member as u8);
            self.text(&member.name);
            match member.holds {
                Holds::Value(ty) => open.push((self.info.len(), ty, true)),
                Holds::Reference(ty) => open.push((self.info.len(), ty, false)),
                _ => {}
            }
            self.reference(inner);
            uleb(&mut self.info, u64::from(member.offset));
        }
        self.info.push(0);
        at
    }

    fn enumeration(&mut self, names: &[String]) -> usize {
        let number = self.base("Tag", 8, 7);
        let at = self.info.len();
        self.info.extend_from_slice(&[Entry::Enumeration as u8, 8]);
        self.reference(number);
        for (value, name) in names.iter().enumerate() {
            self.info.push(Entry::Enumerator as u8);
            self.text(name);
            uleb(&mut self.info, value as u64);
        }
        self.info.push(0);
        at
    }

    /// The variable `__klassic_runtime`, by which a reference in an object can
    /// be followed.
    fn runtime(&mut self, address: u64) {
        let word = self.base("Word", 8, 7);
        let structure = self.info.len();
        let offset = HEAP_BASE as u64;
        self.info.push(Entry::Structure as u8);
        self.text("Runtime");
        uleb(&mut self.info, offset + 8);
        uleb(&mut self.info, 0);
        self.info.push(Entry::Member as u8);
        self.text("heap_base");
        self.reference(word);
        uleb(&mut self.info, offset);
        self.info.push(0);
        let pointer = self.pointer(structure);
        self.info.push(Entry::Global as u8);
        self.text("__klassic_runtime");
        self.reference(pointer);
        self.info.extend_from_slice(&[9, 0x03]); // DW_OP_addr
        self.address(address);
    }

    /// Refer to a list, in `.debug_loc`, of where `variable` is when. Its
    /// addresses count from the start of the code.
    fn locations_of(&mut self, variable: &Variable) {
        let at = self.locations.len();
        self.reference(at);
        let mut add = |start: usize, end: usize, place: &[u8]| {
            if start < end {
                for word in [start as u64, end as u64] {
                    self.locations.extend_from_slice(&word.to_le_bytes());
                }
                let length = place.len() as u16;
                self.locations.extend_from_slice(&length.to_le_bytes());
                self.locations.extend_from_slice(place);
            }
        };
        let in_frame = place_in_frame(variable);
        let mut from = variable.start;
        for (start, end, register) in &variable.registers {
            add(from, *start, &in_frame);
            // DW_OP_regx
            let mut place = vec![0x90];
            uleb(&mut place, u64::from(*register));
            add(*start, *end, &place);
            from = *end;
        }
        add(from, variable.end, &in_frame);
        self.locations.extend_from_slice(&[0; 16]);
    }
}

/// The bytes that `members` take, as far as they are known.
fn size_of(members: &[Member]) -> u64 {
    let ends = members.iter().map(|member| {
        let bytes = match &member.holds {
            Holds::Part(parts) => size_of(parts),
            _ => 8,
        };
        u64::from(member.offset) + bytes
    });
    ends.max().unwrap_or(0)
}

struct Tables<'a> {
    info: &'a DebugInfo,
    architecture: NativeArchitecture,
    image: Image,
    // Emit files in first-use order. Index them separately so each line
    // can reference its file without scanning the module list.
    files: Vec<&'a str>,
    file_numbers: std::collections::HashMap<&'a str, u64>,
}

impl<'a> Tables<'a> {
    fn new(info: &'a DebugInfo, architecture: NativeArchitecture, image: Image) -> Self {
        let mut files = Vec::new();
        let mut file_numbers = std::collections::HashMap::new();
        let functions = info.functions.iter().map(|function| &function.place);
        let lines = info.lines.iter().map(|(_, place)| place);
        for place in functions.chain(lines).flatten() {
            let file = place.file.as_str();
            file_numbers.entry(file).or_insert_with(|| {
                files.push(file);
                files.len() as u64
            });
        }
        Self {
            info,
            architecture,
            image,
            files,
            file_numbers,
        }
    }

    /// The number of a file in the line table, which counts from 1.
    fn file(&self, place: &Place) -> u64 {
        self.file_numbers
            .get(place.file.as_str())
            .copied()
            .unwrap_or(0)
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
            // Where functions have their arguments, and a debugger stops that
            // is told their names.
            let mut begun = self.info.functions.iter().filter_map(|function| {
                let Frame::Called { ready, .. } = function.frame else {
                    return None;
                };
                Some((ready, function.end))
            });
            let mut next = begun.next();
            for (at, place) in &self.info.lines {
                while next.is_some_and(|(_, end)| end <= *at) {
                    next = begun.next();
                }
                let Some(place) = place else {
                    if let Some((address, ..)) = current.take() {
                        end(out, at - address);
                    }
                    continue;
                };
                let (address, file, line, column) = current.unwrap_or_else(|| {
                    out.extend_from_slice(&[0, 9, 2]); // set the address
                    let start = self.image.code + *at as u64;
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
                if next.is_some_and(|(ready, _)| ready < *at) {
                    out.push(10);
                    next = begun.next();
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
                end(out, self.image.code_len - address);
            }
        });
        out
    }

    /// `.debug_info` and `.debug_loc`, version 4.
    fn units(&self) -> Units {
        let mut out = Units::default();
        out.info.extend_from_slice(&[0; 4]);
        out.info.extend_from_slice(&4u16.to_le_bytes());
        out.info.extend_from_slice(&0u32.to_le_bytes());
        out.info.push(8);
        out.info.push(Entry::Unit as u8);
        out.text(concat!("klassic ", env!("CARGO_PKG_VERSION")));
        // DW_LANG_C: no number stands for Klassic, and debuggers read
        // expressions in the way of the language named here.
        out.info.extend_from_slice(&2u16.to_le_bytes());
        out.text(self.files.first().unwrap_or(&""));
        out.info.extend_from_slice(&0u32.to_le_bytes());
        out.address(self.image.code);
        out.address(self.image.code_len as u64);
        let types = if self.info.types.is_empty() {
            Vec::new()
        } else {
            out.types(&self.info.types)
        };
        if let (Some(cell), false) = (self.info.runtime, types.is_empty()) {
            out.runtime(self.image.data + cell as u64);
        }
        for function in &self.info.functions {
            // A breakpoint on a function stops where it begins, and a part
            // that stands apart has a name of its own. It is worth an entry
            // for its variables.
            if matches!(function.frame, Frame::Inside { .. }) && function.variables.is_empty() {
                continue;
            }
            self.function(&mut out, function, &types);
        }
        out.info.push(0);
        let length = out.info.len() - 4;
        u32_at(&mut out.info, 0, length);
        out
    }

    fn function(&self, out: &mut Units, function: &Function, types: &[TypePlaces]) {
        let inner = !function.variables.is_empty();
        out.info.push(match (&function.place, inner) {
            (Some(_), true) => Entry::PlacedFunctionWithVariables,
            (Some(_), false) => Entry::PlacedFunction,
            (None, true) => Entry::FunctionWithVariables,
            (None, false) => Entry::Function,
        } as u8);
        out.text(&function.name);
        out.address(self.image.code + function.start as u64);
        out.address((function.end - function.start) as u64);
        if let Some(place) = &function.place {
            uleb(&mut out.info, self.file(place));
            uleb(&mut out.info, place.line as u64);
        }
        if !inner {
            return;
        }
        // DW_OP_breg29 or DW_OP_breg6.
        let frame = match self.architecture {
            NativeArchitecture::X86_64 => 0x76,
            NativeArchitecture::Aarch64 => 0x8d,
        };
        out.info.extend_from_slice(&[2, frame, 0]);
        let of = |variable: &Variable| types[variable.ty].itself;
        let (parameters, mut variables): (Vec<_>, Vec<_>) =
            function.variables.iter().partition(|it| it.parameter);
        for parameter in parameters {
            // The debugger asks for these everywhere in the function.
            out.info.push(Entry::ListedParameter as u8);
            out.text(&parameter.name);
            out.reference(of(parameter));
            out.locations_of(parameter);
        }
        // A variable is known in a block of its own, inside of the blocks of
        // those that were there before it.
        // Replayed callbacks can install independent captures in another
        // order. Keep their DWARF entries deterministic within a block.
        variables.sort_by_key(|it| (it.start, std::cmp::Reverse(it.end), it.name.as_str()));
        let mut blocks: Vec<(usize, usize)> = Vec::new();
        for variable in variables {
            while blocks.last().is_some_and(|(_, end)| *end <= variable.start) {
                blocks.pop();
                out.info.push(0);
            }
            let end = blocks
                .last()
                .map_or(variable.end, |(_, end)| variable.end.min(*end));
            if blocks.last() != Some(&(variable.start, end)) {
                blocks.push((variable.start, end));
                out.info.push(Entry::Block as u8);
                out.address(self.image.code + variable.start as u64);
                out.address((end - variable.start) as u64);
            }
            let listed = !variable.registers.is_empty();
            out.info.push(match listed {
                true => Entry::ListedVariable,
                false => Entry::Variable,
            } as u8);
            out.text(&variable.name);
            out.reference(of(variable));
            if listed {
                out.locations_of(variable);
            } else {
                let place = place_in_frame(variable);
                uleb(&mut out.info, place.len() as u64);
                out.info.extend_from_slice(&place);
            }
        }
        // The blocks, and the function around them.
        out.info.extend(blocks.iter().map(|_| 0));
        out.info.push(0);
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
            let begin = out.len();
            with_length(&mut out, |out| {
                out.extend_from_slice(&0u32.to_le_bytes());
                let address = self.image.code + function.start as u64;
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
            let address = self.image.code + function.start as u64;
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

/// Where the writable part of an executable is in memory: its start and end.
pub(crate) fn writable_part(image: &[u8]) -> (u64, u64) {
    let segments = segments(image);
    let mut writable = segments
        .iter()
        .filter(|it| it.kind == LOAD && it.flags & 2 != 0);
    let part = writable.next().expect("a program has writable data");
    (part.address, part.address + part.in_memory)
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
/// `image`, whose code is at `code_offset` in the file.
pub(crate) fn append_to_elf(
    image: &mut Vec<u8>,
    info: &DebugInfo,
    architecture: NativeArchitecture,
    code_offset: u64,
    loaded: Image,
) {
    let Image {
        code: code_address,
        code_len,
        ..
    } = loaded;
    let tables = Tables::new(info, architecture, loaded);
    let (symbols, names) = tables.symbols();
    let symbol_count = symbols.len() / 24;
    let dwarf = dwarf_sections(info, architecture, loaded);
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
