//! The x86-64 assembler, and what it hands to the file writers.

use crate::root_lifetimes::{Event, FlowLog};
use crate::*;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct DataLabel(pub(crate) usize);

/// A `kernel32.dll` function imported by the PE64 backend's Win64
/// shims. `ImportSymbol::ALL`'s order is the single source of truth
/// for import-table layout: it fixes the ILT/IAT slot order the `pe`
/// writer lays the import table out in (derived automatically from
/// `ALL` -- see `pe::write_executable`), and `ImportSymbol::iat_index`
/// derives each symbol's slot from its position in `ALL` too, so every
/// `call [rip+disp32]` emitted by `Assembler::call_import` resolves
/// against that same order. Adding a new imported function only ever
/// needs a new variant, an `ALL` entry, and a `name()` arm -- nothing
/// in `pe.rs` or `iat_index` needs to change.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum ImportSymbol {
    GetStdHandle,
    WriteFile,
    ExitProcess,
    VirtualAlloc,
    VirtualFree,
    GetSystemTimeAsFileTime,
    FileTimeToSystemTime,
    SystemTimeToFileTime,
    GetTimeZoneInformationForYear,
    SystemTimeToTzSpecificLocalTime,
    Sleep,
    QueryPerformanceCounter,
    QueryPerformanceFrequency,
    CreateDirectoryA,
    RemoveDirectoryA,
    MoveFileExA,
    CopyFileA,
    GetCurrentDirectoryA,
    GetTempPathA,
    GetFileAttributesA,
    GetLastError,
    ReadFile,
    GetConsoleMode,
    ReadConsoleW,
    WriteConsoleW,
    MultiByteToWideChar,
    WideCharToMultiByte,
    FindFirstFileA,
    FindNextFileA,
    FindClose,
    GetCommandLineA,
    GetEnvironmentStringsA,
    CreateFileA,
    CloseHandle,
    DeleteFileA,
    GetEnvironmentVariableA,
    CreateThread,
    ExitThread,
    WaitForSingleObject,
    GetExitCodeThread,
    TlsAlloc,
    TlsFree,
    TlsSetValue,
    TlsGetValue,
    CreateEventA,
    SetEvent,
    GetFileType,
    GetCurrentProcess,
    GetProcessAffinityMask,
    CreatePipe,
    SetHandleInformation,
    CreateProcessA,
    GetExitCodeProcess,
    PeekNamedPipe,
    AcquireSRWLockExclusive,
    ReleaseSRWLockExclusive,
    GetCurrentThread,
    GetThreadTimes,
}

impl ImportSymbol {
    pub(crate) const ALL: [ImportSymbol; 58] = [
        ImportSymbol::GetStdHandle,
        ImportSymbol::WriteFile,
        ImportSymbol::ExitProcess,
        ImportSymbol::VirtualAlloc,
        ImportSymbol::VirtualFree,
        ImportSymbol::GetSystemTimeAsFileTime,
        ImportSymbol::FileTimeToSystemTime,
        ImportSymbol::SystemTimeToFileTime,
        ImportSymbol::GetTimeZoneInformationForYear,
        ImportSymbol::SystemTimeToTzSpecificLocalTime,
        ImportSymbol::Sleep,
        ImportSymbol::QueryPerformanceCounter,
        ImportSymbol::QueryPerformanceFrequency,
        ImportSymbol::CreateDirectoryA,
        ImportSymbol::RemoveDirectoryA,
        ImportSymbol::MoveFileExA,
        ImportSymbol::CopyFileA,
        ImportSymbol::GetCurrentDirectoryA,
        ImportSymbol::GetTempPathA,
        ImportSymbol::GetFileAttributesA,
        ImportSymbol::GetLastError,
        ImportSymbol::ReadFile,
        ImportSymbol::GetConsoleMode,
        ImportSymbol::ReadConsoleW,
        ImportSymbol::WriteConsoleW,
        ImportSymbol::MultiByteToWideChar,
        ImportSymbol::WideCharToMultiByte,
        ImportSymbol::FindFirstFileA,
        ImportSymbol::FindNextFileA,
        ImportSymbol::FindClose,
        ImportSymbol::GetCommandLineA,
        ImportSymbol::GetEnvironmentStringsA,
        ImportSymbol::CreateFileA,
        ImportSymbol::CloseHandle,
        ImportSymbol::DeleteFileA,
        ImportSymbol::GetEnvironmentVariableA,
        ImportSymbol::CreateThread,
        ImportSymbol::ExitThread,
        ImportSymbol::WaitForSingleObject,
        ImportSymbol::GetExitCodeThread,
        ImportSymbol::TlsAlloc,
        ImportSymbol::TlsFree,
        ImportSymbol::TlsSetValue,
        ImportSymbol::TlsGetValue,
        ImportSymbol::CreateEventA,
        ImportSymbol::SetEvent,
        ImportSymbol::CreatePipe,
        ImportSymbol::SetHandleInformation,
        ImportSymbol::CreateProcessA,
        ImportSymbol::GetExitCodeProcess,
        ImportSymbol::PeekNamedPipe,
        ImportSymbol::AcquireSRWLockExclusive,
        ImportSymbol::ReleaseSRWLockExclusive,
        ImportSymbol::GetCurrentThread,
        ImportSymbol::GetThreadTimes,
        ImportSymbol::GetFileType,
        ImportSymbol::GetCurrentProcess,
        ImportSymbol::GetProcessAffinityMask,
    ];

    /// Exact, case-sensitive export name from `kernel32.dll`.
    pub(crate) fn name(self) -> &'static str {
        match self {
            ImportSymbol::GetStdHandle => "GetStdHandle",
            ImportSymbol::GetFileType => "GetFileType",
            ImportSymbol::GetCurrentProcess => "GetCurrentProcess",
            ImportSymbol::GetProcessAffinityMask => "GetProcessAffinityMask",
            ImportSymbol::WriteFile => "WriteFile",
            ImportSymbol::ExitProcess => "ExitProcess",
            ImportSymbol::VirtualAlloc => "VirtualAlloc",
            ImportSymbol::VirtualFree => "VirtualFree",
            ImportSymbol::GetSystemTimeAsFileTime => "GetSystemTimeAsFileTime",
            ImportSymbol::FileTimeToSystemTime => "FileTimeToSystemTime",
            ImportSymbol::SystemTimeToFileTime => "SystemTimeToFileTime",
            ImportSymbol::GetTimeZoneInformationForYear => "GetTimeZoneInformationForYear",
            ImportSymbol::SystemTimeToTzSpecificLocalTime => "SystemTimeToTzSpecificLocalTime",
            ImportSymbol::Sleep => "Sleep",
            ImportSymbol::QueryPerformanceCounter => "QueryPerformanceCounter",
            ImportSymbol::QueryPerformanceFrequency => "QueryPerformanceFrequency",
            ImportSymbol::CreateDirectoryA => "CreateDirectoryA",
            ImportSymbol::RemoveDirectoryA => "RemoveDirectoryA",
            ImportSymbol::MoveFileExA => "MoveFileExA",
            ImportSymbol::CopyFileA => "CopyFileA",
            ImportSymbol::GetCurrentDirectoryA => "GetCurrentDirectoryA",
            ImportSymbol::GetTempPathA => "GetTempPathA",
            ImportSymbol::GetFileAttributesA => "GetFileAttributesA",
            ImportSymbol::GetLastError => "GetLastError",
            ImportSymbol::ReadFile => "ReadFile",
            ImportSymbol::GetConsoleMode => "GetConsoleMode",
            ImportSymbol::ReadConsoleW => "ReadConsoleW",
            ImportSymbol::WriteConsoleW => "WriteConsoleW",
            ImportSymbol::MultiByteToWideChar => "MultiByteToWideChar",
            ImportSymbol::WideCharToMultiByte => "WideCharToMultiByte",
            ImportSymbol::FindFirstFileA => "FindFirstFileA",
            ImportSymbol::FindNextFileA => "FindNextFileA",
            ImportSymbol::FindClose => "FindClose",
            ImportSymbol::GetCommandLineA => "GetCommandLineA",
            ImportSymbol::GetEnvironmentStringsA => "GetEnvironmentStringsA",
            ImportSymbol::CreateFileA => "CreateFileA",
            ImportSymbol::CloseHandle => "CloseHandle",
            ImportSymbol::DeleteFileA => "DeleteFileA",
            ImportSymbol::GetEnvironmentVariableA => "GetEnvironmentVariableA",
            ImportSymbol::CreateThread => "CreateThread",
            ImportSymbol::ExitThread => "ExitThread",
            ImportSymbol::WaitForSingleObject => "WaitForSingleObject",
            ImportSymbol::GetExitCodeThread => "GetExitCodeThread",
            ImportSymbol::TlsAlloc => "TlsAlloc",
            ImportSymbol::TlsFree => "TlsFree",
            ImportSymbol::TlsSetValue => "TlsSetValue",
            ImportSymbol::TlsGetValue => "TlsGetValue",
            ImportSymbol::CreateEventA => "CreateEventA",
            ImportSymbol::SetEvent => "SetEvent",
            ImportSymbol::CreatePipe => "CreatePipe",
            ImportSymbol::SetHandleInformation => "SetHandleInformation",
            ImportSymbol::CreateProcessA => "CreateProcessA",
            ImportSymbol::GetExitCodeProcess => "GetExitCodeProcess",
            ImportSymbol::PeekNamedPipe => "PeekNamedPipe",
            ImportSymbol::AcquireSRWLockExclusive => "AcquireSRWLockExclusive",
            ImportSymbol::ReleaseSRWLockExclusive => "ReleaseSRWLockExclusive",
            ImportSymbol::GetCurrentThread => "GetCurrentThread",
            ImportSymbol::GetThreadTimes => "GetThreadTimes",
        }
    }

    /// This symbol's zero-based slot in the ILT/IAT arrays, derived
    /// from its position in `ALL` so `ALL`'s order is the only place
    /// that fixes the layout.
    pub(crate) fn iat_index(self) -> usize {
        Self::ALL
            .iter()
            .position(|&symbol| symbol == self)
            .expect("every ImportSymbol variant must appear in ImportSymbol::ALL")
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum RelocTarget {
    Text(TextLabel),
    Data(DataLabel),
    /// Only produced by `Assembler::call_import` (PE64/Windows target
    /// only). Patched by `pe::write_executable` against the IAT slot
    /// for the symbol; `elf::patch_relocations` never sees one since
    /// the Linux backend never calls `call_import`.
    Import(ImportSymbol),
    /// A function an `extern` names: its place in `ObjectFile::foreign`,
    /// reached through a slot the dynamic loader fills in.
    Foreign(u32),
}

/// A place that holds the distance to `target` from the byte behind it, in
/// four bytes.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct Reloc {
    pub(crate) pos: usize,
    pub(crate) target: RelocTarget,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(crate) struct ObjectFile {
    pub(crate) text: Vec<u8>,
    pub(crate) data: Vec<u8>,
    pub(crate) text_labels: Vec<usize>,
    pub(crate) data_labels: Vec<usize>,
    pub(crate) relocs: Vec<Reloc>,
    /// The (library, symbol) pairs `extern` declarations name.
    pub(crate) foreign: Vec<(String, String)>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Reg {
    Rax = 0,
    Rcx = 1,
    Rdx = 2,
    Rbx = 3,
    Rsp = 4,
    Rbp = 5,
    Rsi = 6,
    Rdi = 7,
    R8 = 8,
    R9 = 9,
    R10 = 10,
    R11 = 11,
    R12 = 12,
    // R13-R15 are the ZGC
    // reserved registers: r13 = color strip mask, r14 = good color,
    // r15 = bad-color test mask. They are set once in the prologue and,
    // being callee-saved, survive every syscall and Windows shim.
    R13 = 13,
    R14 = 14,
    R15 = 15,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Reg8 {
    Al = 0,
    Dl = 2,
}

/// SSE scratch registers used for `RuntimeDouble` arithmetic/comparison/
/// formatting. Only two are ever needed (binary ops have exactly two
/// operands), so the set is deliberately minimal rather than a full
/// xmm0-xmm15 allocator.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum XmmReg {
    Xmm0 = 0,
    Xmm1 = 1,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Condition {
    Equal,
    NotEqual,
    Below,
    BelowOrEqual,
    Above,
    AboveOrEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    NoOverflow,
    Overflow,
    NoParity,
    /// PF=1 (x86 "parity"). `ucomisd` sets PF=1 exactly when the operands
    /// are unordered (either is NaN) -- used to guard NaN-aware Double
    /// equality/inequality before trusting the ZF-based Equal/NotEqual
    /// setcc, which alone can't distinguish "equal" from "unordered"
    /// (both set ZF=1).
    Parity,
}

impl Condition {
    pub(crate) fn setcc_opcode(self) -> u8 {
        match self {
            Self::Equal => 0x94,
            Self::NotEqual => 0x95,
            Self::Below => 0x92,
            Self::BelowOrEqual => 0x96,
            Self::Above => 0x97,
            Self::AboveOrEqual => 0x93,
            Self::Less => 0x9c,
            Self::LessEqual => 0x9e,
            Self::Greater => 0x9f,
            Self::GreaterEqual => 0x9d,
            Self::NoOverflow => 0x91,
            Self::Overflow => 0x90,
            Self::NoParity => 0x9b,
            Self::Parity => 0x9a,
        }
    }

    /// What holds exactly when `self` does not, but for unordered doubles.
    pub(crate) fn negated(self) -> Self {
        match self {
            Self::Equal => Self::NotEqual,
            Self::NotEqual => Self::Equal,
            Self::Below => Self::AboveOrEqual,
            Self::BelowOrEqual => Self::Above,
            Self::Above => Self::BelowOrEqual,
            Self::AboveOrEqual => Self::Below,
            Self::Less => Self::GreaterEqual,
            Self::LessEqual => Self::Greater,
            Self::Greater => Self::LessEqual,
            Self::GreaterEqual => Self::Less,
            Self::NoOverflow => Self::Overflow,
            Self::Overflow => Self::NoOverflow,
            Self::Parity => Self::NoParity,
            Self::NoParity => Self::Parity,
        }
    }

    fn jcc_opcode(self) -> u8 {
        match self {
            Self::Equal => 0x84,
            Self::NotEqual => 0x85,
            Self::Below => 0x82,
            Self::BelowOrEqual => 0x86,
            Self::Above => 0x87,
            Self::AboveOrEqual => 0x83,
            Self::Less => 0x8c,
            Self::LessEqual => 0x8e,
            Self::Greater => 0x8f,
            Self::GreaterEqual => 0x8d,
            Self::NoOverflow => 0x81,
            Self::Overflow => 0x80,
            Self::NoParity => 0x8b,
            Self::Parity => 0x8a,
        }
    }
}

#[derive(Default)]
pub(crate) struct Assembler {
    pub(crate) runtime_labels: Vec<(&'static str, TextLabel)>,
    pub(crate) text: Vec<u8>,
    pub(crate) data: Vec<u8>,
    pub(crate) text_labels: Vec<Option<usize>>,
    /// Where the text label bound last points.
    pub(crate) last_bound: usize,
    pub(crate) flow: FlowLog,
    pub(crate) data_labels: Vec<usize>,
    pub(crate) windows_current_mutator: Option<TextLabel>,
    pub(crate) relocs: Vec<Reloc>,
    pub(crate) foreign: Vec<(String, String)>,
    /// Linux: the thread record is reached through GS, because the C
    /// libraries of a program with `extern` declarations own FS.
    pub(crate) record_in_gs: bool,
    // Segment operands of mutator accesses, in instruction order.
    pub(crate) mutator_segments: Vec<usize>,
}

/// Where the x86 generational load fast path finds the current mutator's
/// thread record (`production::threads`): its load bad mask and heap base.
#[derive(Clone, Copy, Debug)]
pub(crate) enum LoadRecord {
    /// Linux: FS points at the record.
    Fs,
    /// Windows mutator builds: the record is the value of the TLS index
    /// held in the cell, read straight from the TEB's `TlsSlots`
    /// (`gs:[0x1480 + index * 8]`, what `TlsGetValue` returns for an index
    /// below 64; startup rejects any other index). No call, no API.
    WindowsTeb(DataLabel),
    /// Single-mutator Windows builds: record 0 inside the runtime block,
    /// whose address the cell holds.
    Runtime(DataLabel),
}

/// What `Assembler::emit_field_load_fast` needs.
#[derive(Clone, Copy, Debug)]
pub(crate) struct LoadFast {
    pub(crate) record: LoadRecord,
    /// Record offsets of `TH_LOAD_BAD` and `TH_HEAP_BASE`, and the runtime
    /// block offset of record 0.
    pub(crate) load_bad: i32,
    pub(crate) heap_base: i32,
    pub(crate) threads: i32,
    pub(crate) field_load: TextLabel,
    /// `--gc-verify`: `field_load_check`, called on every hit.
    pub(crate) check: Option<TextLabel>,
}

/// What `Assembler::emit_field_store_fast` needs.
#[derive(Clone, Debug)]
pub(crate) struct StoreFast {
    pub(crate) record: LoadRecord,
    /// Record offsets of `TH_STORE_BAD` and `TH_HEAP_BASE`, and the
    /// runtime block offset of record 0.
    pub(crate) store_bad: i32,
    pub(crate) heap_base: i32,
    pub(crate) page_metadata: i32,
    /// Record offset of `TH_FIELD_COLOR` (the null-slot path).
    pub(crate) field_color: i32,
    pub(crate) threads: i32,
    pub(crate) heap_pages: i32,
    pub(crate) field_store: TextLabel,
    /// `--gc-verify`: `field_store_check`, called on every hit.
    pub(crate) check: Option<TextLabel>,
    /// The slot is an empty one of an object no other thread has seen, so
    /// filling it needs no CAS. A store is a release on this processor.
    pub(crate) fresh: bool,
}

/// `TEB.TlsSlots` on x86-64 Windows.
pub(crate) const WINDOWS_TEB_TLS_SLOTS: i32 = 0x1480;
/// `DeallocationStack` in the TEB: the lowest address of this thread's stack.
pub(crate) const WINDOWS_TEB_DEALLOCATION_STACK: i32 = 0x1478;
/// `TlsSlots` entries; a higher index lives in the expansion slots.
pub(crate) const WINDOWS_TEB_TLS_SLOT_COUNT: u64 = 64;

impl Assembler {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    pub(crate) fn finish(self) -> ObjectFile {
        // A label nothing refers to may stay unbound: each collector defines
        // only the entry points its own barriers call, and code that was
        // rolled back leaves its labels behind.
        for reloc in &self.relocs {
            if let RelocTarget::Text(label) = reloc.target {
                assert!(
                    self.text_labels[label.place()].is_some(),
                    "a referenced text label should be bound"
                );
            }
        }
        ObjectFile {
            text: self.text,
            data: self.data,
            text_labels: self
                .text_labels
                .into_iter()
                .map(|offset| offset.unwrap_or(usize::MAX))
                .collect(),
            data_labels: self.data_labels,
            foreign: self.foreign,
            relocs: self.relocs,
        }
    }

    pub(crate) fn runtime_label(&mut self, name: &'static str) -> TextLabel {
        let label = self.create_text_label();
        self.runtime_labels.push((name, label));
        label
    }

    pub(crate) fn create_text_label(&mut self) -> TextLabel {
        let id = self.text_labels.len();
        self.text_labels.push(None);
        TextLabel(id as u32)
    }

    pub(crate) fn bind_text_label(&mut self, label: TextLabel) {
        let slot = self
            .text_labels
            .get_mut(label.place())
            .expect("text label should exist");
        assert!(slot.is_none(), "text label should be bound once");
        *slot = Some(self.text.len());
        self.last_bound = self.text.len();
        self.flow.note(self.text.len(), Event::Bind(label));
    }

    pub(crate) fn data_label_with_bytes(&mut self, bytes: &[u8]) -> DataLabel {
        let id = self.data_labels.len();
        let offset = self.data.len();
        self.data_labels.push(offset);
        self.data.extend_from_slice(bytes);
        DataLabel(id)
    }

    /// Words at a multiple of their size: one that crosses a cache line is not
    /// read and written as a whole, and a locked instruction on it stops the
    /// memory of the whole machine.
    pub(crate) fn data_label_with_i64s(&mut self, values: &[i64]) -> DataLabel {
        let aligned = self.data.len().next_multiple_of(8);
        self.data.resize(aligned, 0);
        let id = self.data_labels.len();
        let offset = self.data.len();
        self.data_labels.push(offset);
        for value in values {
            self.data.extend_from_slice(&value.to_le_bytes());
        }
        DataLabel(id)
    }

    pub(crate) fn byte(&mut self, value: u8) {
        self.text.push(value);
    }

    /// Fill up to a multiple of `bytes` with instructions that do nothing, as
    /// few as possible.
    pub(crate) fn align(&mut self, bytes: usize) {
        const IDLE: [&[u8]; 9] = [
            &[0x90],
            &[0x66, 0x90],
            &[0x0f, 0x1f, 0x00],
            &[0x0f, 0x1f, 0x40, 0],
            &[0x0f, 0x1f, 0x44, 0, 0],
            &[0x66, 0x0f, 0x1f, 0x44, 0, 0],
            &[0x0f, 0x1f, 0x80, 0, 0, 0, 0],
            &[0x0f, 0x1f, 0x84, 0, 0, 0, 0, 0],
            &[0x66, 0x0f, 0x1f, 0x84, 0, 0, 0, 0, 0],
        ];
        let mut missing = self.text.len().next_multiple_of(bytes) - self.text.len();
        while missing > 0 {
            let length = missing.min(IDLE.len());
            self.bytes(IDLE[length - 1]);
            missing -= length;
        }
    }

    pub(crate) fn bytes(&mut self, values: &[u8]) {
        self.text.extend_from_slice(values);
    }

    pub(crate) fn imm32(&mut self, value: i32) {
        self.text.extend_from_slice(&value.to_le_bytes());
    }

    fn imm64(&mut self, value: u64) {
        self.text.extend_from_slice(&value.to_le_bytes());
    }

    pub(crate) fn rex_w(&mut self, reg: Reg, rm: Reg) {
        let r = ((reg as u8) >> 3) & 1;
        let b = ((rm as u8) >> 3) & 1;
        self.byte(0x48 | (r << 2) | b);
    }

    pub(crate) fn modrm(&mut self, reg: u8, rm: u8) {
        self.byte(0xc0 | ((reg & 7) << 3) | (rm & 7));
    }

    /// The shortest load of a constant that leaves the flags alone.
    pub(crate) fn mov_imm64(&mut self, reg: Reg, value: u64) {
        let code = reg as u8;
        if let Ok(low) = u32::try_from(value) {
            if code >= 8 {
                self.byte(0x41);
            }
            self.byte(0xb8 | (code & 7));
            self.imm32(low as i32);
        } else if let Ok(low) = i32::try_from(value as i64) {
            self.byte(0x48 | (code >> 3));
            self.bytes(&[0xc7, 0xc0 | (code & 7)]);
            self.imm32(low);
        } else {
            self.byte(0x48 | (code >> 3));
            self.byte(0xb8 | (code & 7));
            self.imm64(value);
        }
    }

    pub(crate) fn mov_data_addr(&mut self, reg: Reg, label: DataLabel) {
        self.lea_address(reg, RelocTarget::Data(label));
    }

    /// `test [rip+data], rsp`
    pub(crate) fn test_data_rsp(&mut self, label: DataLabel) {
        self.bytes(&[0x48, 0x85, 0x25]);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Data(label),
        });
    }

    pub(crate) fn lea(&mut self, dst: Reg, base: Reg, disp: i32) {
        self.memory_word(0x8d, dst, base, disp);
    }

    /// `lea rsp, [rsp + disp32]` with a displacement that is filled in later:
    /// the last four bytes.
    pub(crate) fn lea_rsp_placeholder(&mut self) {
        self.bytes(&[0x48, 0x8d, 0xa4, 0x24]);
        self.imm32(0);
    }

    pub(crate) fn mov_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x89);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn mov_u32_reg_reg(&mut self, dst: Reg, src: Reg) {
        let rex = 0x40 | (((src as u8) >> 3) << 2) | ((dst as u8) >> 3);
        if rex != 0x40 {
            self.byte(rex);
        }
        self.byte(0x89);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn lea_text_addr(&mut self, dst: Reg, label: TextLabel) {
        self.lea_address(dst, RelocTarget::Text(label));
    }

    /// `lea dst, [rip + target]`
    fn lea_address(&mut self, dst: Reg, target: RelocTarget) {
        self.byte(0x48 | (((dst as u8) >> 3) << 2));
        self.byte(0x8d);
        self.byte((((dst as u8) & 7) << 3) | 5);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc { pos, target });
    }

    pub(crate) fn load_rbp_slot(&mut self, dst: Reg, offset: i32) {
        self.memory_word(0x8b, dst, Reg::Rbp, -offset);
    }

    pub(crate) fn load_ptr(&mut self, dst: Reg, base: Reg, disp: i32) {
        self.memory_word(0x8b, dst, base, disp);
    }

    pub(crate) fn store_ptr(&mut self, base: Reg, disp: i32, src: Reg) {
        self.memory_word(0x89, src, base, disp);
    }

    /// `opcode reg, [base + disp]` for 64 bits, either way around.
    fn memory_word(&mut self, opcode: u8, reg: Reg, base: Reg, disp: i32) {
        self.rex_w(reg, base);
        self.byte(opcode);
        self.memory(reg as u8, base, disp);
    }

    /// The operand `[base + disp]` beside the register or digit `reg`, in its
    /// shortest form.
    fn memory(&mut self, reg: u8, base: Reg, disp: i32) {
        let low = base as u8 & 7;
        let short = i8::try_from(disp);
        // Without a displacement rbp and r13 would mean `[rip + disp32]`.
        let mode = match short {
            Ok(0) if low != 5 => 0x00,
            Ok(_) => 0x40,
            Err(_) => 0x80,
        };
        self.byte(mode | ((reg & 7) << 3) | low);
        // ModRM.rm == 100b (rsp and r12) is the escape code that requires a
        // SIB byte: `0x24` = scale 00, no index, that base.
        if low == 4 {
            self.byte(0x24);
        }
        match (mode, short) {
            (0x00, _) => {}
            (_, Ok(short)) => self.byte(short as u8),
            (_, Err(_)) => self.imm32(disp),
        }
    }

    /// Aligned 64-bit CAS. RAX is both expected input and observed output.
    pub(crate) fn lock_cmpxchg(&mut self, base: Reg, desired: Reg) {
        assert!(base != Reg::Rax && desired != Reg::Rax);
        self.byte(0xf0); // LOCK must precede REX
        self.rex_w(desired, base);
        self.bytes(&[0x0f, 0xb1]);
        self.memory(desired as u8, base, 0);
    }

    /// Exchange `reg` and the word at `base` in one step, as this instruction
    /// does without being told to.
    pub(crate) fn xchg_mem_reg(&mut self, base: Reg, reg: Reg) {
        self.rex_w(reg, base);
        self.byte(0x87);
        self.memory(reg as u8, base, 0);
    }

    pub(crate) fn load_u32_ptr(&mut self, dst: Reg, base: Reg, disp: i32) {
        let rex = 0x40 | (((dst as u8) >> 3) << 2) | ((base as u8) >> 3);
        if rex != 0x40 {
            self.byte(rex);
        }
        self.byte(0x8b);
        self.memory(dst as u8, base, disp);
    }

    pub(crate) fn store_u32_ptr(&mut self, base: Reg, disp: i32, src: Reg) {
        let rex = 0x40 | (((src as u8) >> 3) << 2) | ((base as u8) >> 3);
        if rex != 0x40 {
            self.byte(rex);
        }
        self.byte(0x89);
        self.memory(src as u8, base, disp);
    }

    pub(crate) fn lock_cmpxchg_u32(&mut self, base: Reg, desired: Reg) {
        assert!(base != Reg::Rax && desired != Reg::Rax);
        self.byte(0xf0);
        let rex = 0x40 | (((desired as u8) >> 3) << 2) | ((base as u8) >> 3);
        if rex != 0x40 {
            self.byte(rex);
        }
        self.bytes(&[0x0f, 0xb1]);
        self.memory(desired as u8, base, 0);
        // On successful CMPXCHG, EAX need not be written by the CPU. Normalize
        // the full return register even when the caller supplied dirty high bits.
        self.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
    }

    pub(crate) fn load_fs_u64(&mut self, dst: Reg, offset: i32) {
        self.fs_u64(0x8b, dst, offset);
    }

    pub(crate) fn load_local_mutator_word(&mut self, dst: Reg, offset: i32) {
        if let Some(tls) = self.windows_current_mutator {
            if dst != Reg::Rax {
                self.push_reg(Reg::Rax);
            }
            self.call_label(tls);
            self.load_ptr(dst, Reg::Rax, offset);
            if dst != Reg::Rax {
                self.pop_reg(Reg::Rax);
            }
        } else {
            self.load_fs_u64(dst, offset);
        }
    }

    pub(crate) fn store_local_mutator_word(&mut self, offset: i32, src: Reg) {
        if let Some(tls) = self.windows_current_mutator {
            self.push_reg(Reg::Rax);
            self.call_label(tls);
            if src == Reg::Rax {
                self.push_reg(Reg::Rcx);
                self.load_ptr(Reg::Rcx, Reg::Rsp, 8);
                self.store_ptr(Reg::Rax, offset, Reg::Rcx);
                self.pop_reg(Reg::Rcx);
            } else {
                self.store_ptr(Reg::Rax, offset, src);
            }
            self.pop_reg(Reg::Rax);
        } else {
            self.store_fs_u64(offset, src);
        }
    }

    fn store_fs_u64(&mut self, offset: i32, src: Reg) {
        self.fs_u64(0x89, src, offset);
    }

    fn fs_u64(&mut self, opcode: u8, reg: Reg, offset: i32) {
        // FS, or GS when a C library's own thread block is in FS.
        self.mutator_segments.push(self.text.len());
        self.byte(if self.record_in_gs { 0x65 } else { 0x64 });
        self.rex_w(reg, Reg::Rsp);
        self.byte(opcode);
        self.byte((((reg as u8) & 7) << 3) | 4);
        self.byte(0x25); // absolute disp32 SIB, no base/index
        self.imm32(offset);
    }

    /// `op reg, qword [base + disp]` for a two-operand ALU opcode whose
    /// memory operand is the source (`0x85` test, `0x03` add).
    fn alu_reg_mem(&mut self, opcode: u8, reg: Reg, base: Reg, disp: i32) {
        self.memory_word(opcode, reg, base, disp);
    }

    /// `reg` = the lowest address the running thread's stack can reach.
    pub(crate) fn load_windows_stack_bottom(&mut self, reg: Reg) {
        let (low, high) = ((reg as u8) & 7, (reg as u8) >> 3);
        self.byte(0x65); // GS segment: the TEB
        self.byte(0x48 | (high << 2));
        self.bytes(&[0x8b, (low << 3) | 4, 0x25]); // absolute disp32
        self.imm32(WINDOWS_TEB_DEALLOCATION_STACK);
    }

    /// `mov reg, gs:[reg * 8 + TlsSlots]`: `reg` holds a TLS index below
    /// 64 and receives that slot of the current thread's TEB.
    pub(crate) fn load_windows_tls_slot(&mut self, reg: Reg) {
        let low = (reg as u8) & 7;
        let high = ((reg as u8) >> 3) & 1;
        self.byte(0x65); // GS segment: the TEB on x86-64 Windows
        self.byte(0x48 | (high << 2) | (high << 1));
        self.byte(0x8b);
        self.byte((low << 3) | 4); // mod 00, SIB follows
        self.byte(0xc0 | (low << 3) | 5); // scale 8, index reg, no base
        self.imm32(WINDOWS_TEB_TLS_SLOTS);
    }

    /// The generational field load at an x86 site (completion plan step
    /// 2.3): Rax = the loaded field word, R10 = the field address -> Rax =
    /// payload address or null. Preserves every other register. A word
    /// that tests zero against this thread's `TH_LOAD_BAD` is decoded
    /// inline (`(word >> 16) + TH_HEAP_BASE`, null staying null); any
    /// other word calls `field_load`, the slow path (`production/fields.rs`
    /// documents why a hit needs no slow path). On Linux the hit path is
    ///
    /// ```text
    ///   test rax, fs:[TH_LOAD_BAD]
    ///   jnz  slow
    ///   shr  rax, 16
    ///   jz   decoded              ; null
    ///   add  rax, fs:[TH_HEAP_BASE]
    /// decoded:
    ///   jmp  done
    /// slow:
    ///   call field_load
    /// done:
    /// ```
    ///
    /// and on Windows the record pointer is first loaded into R11, saved
    /// around the sequence (TEB slot or runtime block, see `LoadRecord`).
    /// Returns the byte range of the hit path, `[start, slow)`.
    pub(crate) fn emit_field_load_fast(&mut self, fast: &LoadFast) -> std::ops::Range<usize> {
        const RECORD: Reg = Reg::R11;
        let start = self.text.len();
        let slow = self.create_text_label();
        let done = self.create_text_label();
        let decoded = self.create_text_label();
        let (load_bad, heap_base) = match fast.record {
            LoadRecord::Runtime(_) => (fast.threads + fast.load_bad, fast.threads + fast.heap_base),
            _ => (fast.load_bad, fast.heap_base),
        };
        let in_register = !matches!(fast.record, LoadRecord::Fs);
        let restore = if in_register {
            self.create_text_label()
        } else {
            slow
        };
        match fast.record {
            LoadRecord::Fs => self.fs_u64(0x85, Reg::Rax, load_bad),
            LoadRecord::WindowsTeb(index) => {
                self.push_reg(RECORD);
                self.mov_data_addr(RECORD, index);
                self.load_u32_ptr(RECORD, RECORD, 0);
                self.load_windows_tls_slot(RECORD);
                self.alu_reg_mem(0x85, Reg::Rax, RECORD, load_bad);
            }
            LoadRecord::Runtime(runtime) => {
                self.push_reg(RECORD);
                self.mov_data_addr(RECORD, runtime);
                self.load_ptr(RECORD, RECORD, 0);
                self.alu_reg_mem(0x85, Reg::Rax, RECORD, load_bad);
            }
        }
        self.jcc_label(Condition::NotEqual, restore);
        if fast.check.is_some() {
            self.push_reg(Reg::Rcx);
            self.mov_reg_reg(Reg::Rcx, Reg::Rax);
        }
        // A managed payload offset is at least one page: zero is null.
        self.shr_reg_imm8(Reg::Rax, 16);
        self.jcc_label(Condition::Equal, decoded);
        if in_register {
            self.alu_reg_mem(0x03, Reg::Rax, RECORD, heap_base);
        } else {
            self.fs_u64(0x03, Reg::Rax, heap_base);
        }
        self.bind_text_label(decoded);
        if let Some(check) = fast.check {
            // field_load_check: V0 = the word, V1 = the inline result.
            self.push_reg(Reg::Rax);
            self.mov_reg_reg(Reg::Rax, Reg::Rcx);
            self.pop_reg(Reg::Rcx);
            self.call_label(check);
            self.pop_reg(Reg::Rcx);
        }
        if in_register {
            self.pop_reg(RECORD);
        }
        self.jmp_label(done);
        let hit = start..self.text.len();
        if in_register {
            self.bind_text_label(restore);
            self.pop_reg(RECORD);
        }
        self.bind_text_label(slow);
        // A word for something else than an address in the heap has bit 0 set
        // and the rest above it (`production/fields.rs`).
        let call = self.create_text_label();
        self.bt_reg_imm8(Reg::Rax, 0);
        self.jcc_label(Condition::AboveOrEqual, call);
        self.shr_reg_imm8(Reg::Rax, 1);
        self.jmp_label(done);
        self.bind_text_label(call);
        self.call_label(fast.field_load);
        self.bind_text_label(done);
        hit
    }

    /// The routine of the generational heap-field store (completion plan step
    /// 2.4), which the sites call: Rdi = the field address, Rsi = the payload address or
    /// null (the `field_store` ABI). Preserves every other register; Rsi
    /// is the stored value on a hit and `field_store`'s result on a miss.
    /// The old word is tested against this thread's `TH_STORE_BAD`; a hit
    /// (a non-null old word that tests zero, and a null or Young value)
    /// stores here, anything else goes to `field_store`
    /// (`production/store_fast.rs` documents why a hit needs no slow
    /// path). On Linux the hit path is
    ///
    /// ```text
    ///   push rax ; push rcx ; push rdx
    ///   mov  rax, [rdi]
    ///   test rax, fs:[TH_STORE_BAD]
    ///   jnz  miss
    ///   test rax, rax
    ///   jz   null_old
    ///   mov  rcx, rsi
    ///   test rcx, rcx
    ///   jz   hit                  ; null value
    ///   sub  rcx, fs:[TH_HEAP_BASE]
    ///   check rcx is in the heap and its page is Young, or branch to miss
    /// hit:
    ///   test rcx, rcx
    ///   jz   store
    ///   shl  rcx, 16
    ///   and  rax, 0xffff          ; the old word's (certified) color
    ///   or   rcx, rax
    /// store:
    ///   mov  [rdi], rcx
    ///   pop  rdx ; pop rcx ; pop rax
    ///   ret
    /// miss:
    ///   pop  rdx ; pop rcx ; pop rax
    ///   jmp  field_store
    /// ```
    ///
    /// and on Windows the record pointer is loaded into R11 first, saved
    /// around the sequence, as for the load fast path. Returns the byte
    /// range of the hit path, `[start, miss)`.
    pub(crate) fn emit_field_store_fast(&mut self, fast: &StoreFast) -> std::ops::Range<usize> {
        const RECORD: Reg = Reg::R11;
        let start = self.text.len();
        let miss = self.create_text_label();
        let hit = self.create_text_label();
        let store = self.create_text_label();
        let null_old = self.create_text_label();
        let (store_bad, heap_base, field_color, page_metadata) = match fast.record {
            LoadRecord::Runtime(_) => (
                fast.threads + fast.store_bad,
                fast.threads + fast.heap_base,
                fast.threads + fast.field_color,
                fast.threads + fast.page_metadata,
            ),
            _ => (
                fast.store_bad,
                fast.heap_base,
                fast.field_color,
                fast.page_metadata,
            ),
        };
        let in_register = !matches!(fast.record, LoadRecord::Fs);
        let young = |asm: &mut Self, value: Reg| {
            let subtract_heap_base = |asm: &mut Self| {
                if in_register {
                    asm.alu_reg_mem(0x2b, Reg::Rcx, RECORD, heap_base);
                } else {
                    asm.fs_u64(0x2b, Reg::Rcx, heap_base);
                }
            };
            asm.mov_reg_reg(Reg::Rcx, value);
            subtract_heap_base(asm);
            asm.cmp_reg_imm32(
                Reg::Rcx,
                gc_abi::HEAP_PAGE_BYTES as i32
                    + size_of::<crate::gc_codegen::production::ObjectHeader>() as i32,
            );
            asm.jcc_label(Condition::Below, miss);
            asm.shr_reg_imm8(Reg::Rcx, gc_abi::HEAP_PAGE_SHIFT);
            asm.sub_reg_imm8(Reg::Rcx, 1);
            asm.cmp_reg_imm32(Reg::Rcx, fast.heap_pages);
            asm.jcc_label(Condition::AboveOrEqual, miss);
            asm.shl_reg_imm8(Reg::Rcx, 3);
            if in_register {
                asm.load_ptr(Reg::Rdx, RECORD, page_metadata);
            } else {
                asm.fs_u64(0x8b, Reg::Rdx, page_metadata);
            }
            asm.add_reg_reg(Reg::Rdx, Reg::Rcx);
            asm.load_ptr(Reg::Rcx, Reg::Rdx, 0);
            asm.and_reg_imm32(Reg::Rcx, 1);
            asm.jcc_label(Condition::NotEqual, miss);
            asm.mov_reg_reg(Reg::Rcx, value);
            subtract_heap_base(asm);
        };
        self.push_reg(Reg::Rax);
        self.push_reg(Reg::Rcx);
        self.push_reg(Reg::Rdx);
        match fast.record {
            LoadRecord::Fs => {}
            LoadRecord::WindowsTeb(index) => {
                self.push_reg(RECORD);
                self.mov_data_addr(RECORD, index);
                self.load_u32_ptr(RECORD, RECORD, 0);
                self.load_windows_tls_slot(RECORD);
            }
            LoadRecord::Runtime(runtime) => {
                self.push_reg(RECORD);
                self.mov_data_addr(RECORD, runtime);
                self.load_ptr(RECORD, RECORD, 0);
            }
        }
        self.load_ptr(Reg::Rax, Reg::Rdi, 0);
        if in_register {
            self.alu_reg_mem(0x85, Reg::Rax, RECORD, store_bad);
        } else {
            self.fs_u64(0x85, Reg::Rax, store_bad);
        }
        self.jcc_label(Condition::NotEqual, miss);
        self.test_reg_reg(Reg::Rax, Reg::Rax);
        self.jcc_label(Condition::Equal, null_old);
        self.mov_reg_reg(Reg::Rcx, Reg::Rsi);
        self.test_reg_reg(Reg::Rcx, Reg::Rcx);
        self.jcc_label(Condition::Equal, hit);
        young(self, Reg::Rsi);
        self.bind_text_label(hit);
        if let Some(check) = fast.check {
            // field_store_check: V0 = the old word, V6 = the value, V7 =
            // the slot; it preserves every register.
            self.call_label(check);
        }
        self.test_reg_reg(Reg::Rcx, Reg::Rcx);
        self.jcc_label(Condition::Equal, store);
        self.shl_reg_imm8(Reg::Rcx, 16);
        self.and_reg_imm32(Reg::Rax, 0xffff);
        self.or_reg_reg(Reg::Rcx, Reg::Rax);
        self.bind_text_label(store);
        // A plain store, as `field_store` outside marking: a hit holds no
        // lock and needs none (`store_fast.rs`).
        self.store_ptr(Reg::Rdi, 0, Reg::Rcx);
        if in_register {
            self.pop_reg(RECORD);
        }
        self.pop_reg(Reg::Rdx);
        self.pop_reg(Reg::Rcx);
        self.pop_reg(Reg::Rax);
        self.ret();
        let hit_range = start..self.text.len();
        self.bind_text_label(miss);
        if in_register {
            self.pop_reg(RECORD);
        }
        self.pop_reg(Reg::Rdx);
        self.pop_reg(Reg::Rcx);
        self.pop_reg(Reg::Rax);
        // It returns to where this routine was called.
        self.jmp_label(fast.field_store);
        // A null slot of a Young holder (an initializing store, mostly):
        // no referent to record, no remembered set or Old edge to keep, so
        // a null or Young value is encoded with the record's field color
        // and installed by CAS against null, as `field_store` does. A lost
        // race (another writer filled the slot) takes the slow path.
        // Outside the hit range: the CAS is a locked access.
        let cas = self.create_text_label();
        self.bind_text_label(null_old);
        young(self, Reg::Rdi);
        self.mov_reg_reg(Reg::Rcx, Reg::Rsi);
        self.test_reg_reg(Reg::Rcx, Reg::Rcx);
        self.jcc_label(Condition::Equal, cas);
        // A scalar in place of an address has bit 62 set (`emit_box_scalar`).
        let reference = self.create_text_label();
        self.bt_reg_imm8(Reg::Rcx, 62);
        self.jcc_label(Condition::AboveOrEqual, reference);
        self.shl_reg_imm8(Reg::Rcx, 1);
        self.add_reg_imm32(Reg::Rcx, 1);
        self.jmp_label(cas);
        self.bind_text_label(reference);
        young(self, Reg::Rsi);
        self.shl_reg_imm8(Reg::Rcx, 16);
        if in_register {
            self.alu_reg_mem(0x0b, Reg::Rcx, RECORD, field_color);
        } else {
            self.fs_u64(0x0b, Reg::Rcx, field_color);
        }
        self.bind_text_label(cas);
        if fast.fresh {
            self.store_ptr(Reg::Rdi, 0, Reg::Rcx);
        } else {
            self.lock_cmpxchg(Reg::Rdi, Reg::Rcx);
            self.jcc_label(Condition::NotEqual, miss);
        }
        if in_register {
            self.pop_reg(RECORD);
        }
        self.pop_reg(Reg::Rdx);
        self.pop_reg(Reg::Rcx);
        self.pop_reg(Reg::Rax);
        self.ret();
        hit_range
    }

    pub(crate) fn call_reg(&mut self, target: Reg) {
        if target as u8 >= 8 {
            self.byte(0x41);
        }
        self.byte(0xff);
        self.modrm(2, target as u8);
    }

    pub(crate) fn movzx_byte_indexed(&mut self, dst: Reg, base: Reg, index: Reg) {
        let dst_code = dst as u8;
        let base_code = base as u8;
        let index_code = index as u8;
        let r = (dst_code >> 3) & 1;
        let x = (index_code >> 3) & 1;
        let b = (base_code >> 3) & 1;
        self.byte(0x40 | (r << 2) | (x << 1) | b);
        self.bytes(&[0x0f, 0xb6]);
        self.byte(0x04 | ((dst_code & 7) << 3));
        self.byte(((index_code & 7) << 3) | (base_code & 7));
    }

    pub(crate) fn movzx_byte(&mut self, dst: Reg, base: Reg, disp: i32) {
        let dst_code = dst as u8;
        let base_code = base as u8;
        let r = (dst_code >> 3) & 1;
        let b = (base_code >> 3) & 1;
        self.byte(0x40 | (r << 2) | b);
        self.bytes(&[0x0f, 0xb6]);
        self.memory(dst_code, base, disp);
    }

    pub(crate) fn lock_add(&mut self, base: Reg, disp: i32, src: Reg) {
        self.lock_word(0x01, base, disp, src);
    }

    pub(crate) fn lock_increment(&mut self, base: Reg, disp: i32) {
        self.lock_word(0xff, base, disp, Reg::Rax); // /0
    }

    fn lock_word(&mut self, opcode: u8, base: Reg, disp: i32, field: Reg) {
        self.byte(0xf0);
        self.rex_w(field, base);
        self.byte(opcode);
        self.memory(field as u8, base, disp);
    }

    pub(crate) fn store_rbp_slot(&mut self, offset: i32, src: Reg) {
        self.memory_word(0x89, src, Reg::Rbp, -offset);
    }

    pub(crate) fn push_reg(&mut self, reg: Reg) {
        let reg_code = reg as u8;
        if reg_code >= 8 {
            self.byte(0x41);
        }
        self.byte(0x50 + (reg_code & 7));
    }

    pub(crate) fn pop_reg(&mut self, reg: Reg) {
        let reg_code = reg as u8;
        if reg_code >= 8 {
            self.byte(0x41);
        }
        self.byte(0x58 + (reg_code & 7));
    }

    pub(crate) fn add_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x01);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn sub_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x29);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn and_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x21);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn or_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x09);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn xor_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(src, dst);
        self.byte(0x31);
        self.modrm(src as u8, dst as u8);
    }

    pub(crate) fn imul_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(dst, src);
        self.bytes(&[0x0f, 0xaf]);
        self.modrm(dst as u8, src as u8);
    }

    pub(crate) fn idiv_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rdi, reg);
        self.byte(0xf7);
        self.modrm(7, reg as u8);
    }

    pub(crate) fn div_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rsi, reg);
        self.byte(0xf7);
        self.modrm(6, reg as u8);
    }

    /// Unsigned full-width product, RDX:RAX = RAX * reg.
    pub(crate) fn mul_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rsp, reg);
        self.byte(0xf7);
        self.modrm(4, reg as u8);
    }

    pub(crate) fn cqo(&mut self) {
        self.bytes(&[0x48, 0x99]);
    }

    /// REX.W prefix with R/B extension bits computed from raw register
    /// numbers, generalizing `rex_w` (which is typed to `Reg`) to `XmmReg`
    /// operands -- both follow the same "low 3 bits in ModRM, bit 3 in
    /// REX.R/B" scheme, so the raw `u8` form works for either.
    fn rex_w_raw(&mut self, reg_field: u8, rm_field: u8) {
        let r = (reg_field >> 3) & 1;
        let b = (rm_field >> 3) & 1;
        self.byte(0x48 | (r << 2) | b);
    }

    /// `MOVQ xmm, r/m64` (66 REX.W 0F 6E /r): load a GPR's 64 bits into an
    /// XMM register's low qword. The entry point for operating on a
    /// `RuntimeDouble`'s raw bits (which live in a GPR exactly like
    /// `Int`, per `NativeValue::RuntimeDouble`'s doc comment) with an SSE
    /// instruction.
    pub(crate) fn movq_xmm_from_gpr(&mut self, xmm: XmmReg, gpr: Reg) {
        self.byte(0x66);
        self.rex_w_raw(xmm as u8, gpr as u8);
        self.bytes(&[0x0f, 0x6e]);
        self.modrm(xmm as u8, gpr as u8);
    }

    /// `MOVQ r/m64, xmm` (66 REX.W 0F 7E /r): the inverse of
    /// `movq_xmm_from_gpr` -- spill an XMM register's low 64 bits back
    /// into a GPR so a `RuntimeDouble` result can be stored/returned the
    /// same way `Int` is (a raw qword in Rax).
    pub(crate) fn movq_gpr_from_xmm(&mut self, gpr: Reg, xmm: XmmReg) {
        self.byte(0x66);
        self.rex_w_raw(xmm as u8, gpr as u8);
        self.bytes(&[0x0f, 0x7e]);
        self.modrm(xmm as u8, gpr as u8);
    }

    /// `MOVSXD r64, r/m32` (REX.W 63 /r): sign-extend the low 32 bits.
    pub(crate) fn movsxd_reg_reg(&mut self, dst: Reg, src: Reg) {
        self.rex_w(dst, src);
        self.byte(0x63);
        self.modrm(dst as u8, src as u8);
    }

    pub(crate) fn neg_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rbx, reg);
        self.byte(0xf7);
        self.modrm(3, reg as u8);
    }

    /// `bt reg, imm8` -- copy bit `imm` of `reg` into CF, leaving every
    /// general register unchanged (only flags move). Encoded as
    /// REX.W 0F BA /4 ib. Use with jcc(Below)=CF set / jcc(AboveOrEqual)=
    /// CF clear to branch on a single bit without a scratch register.
    pub(crate) fn bt_reg_imm8(&mut self, reg: Reg, bit: u8) {
        self.rex_w(Reg::Rax, reg); // reg-field placeholder (no REX.R); REX.B if reg>=8
        self.byte(0x0f);
        self.byte(0xba);
        self.modrm(4, reg as u8); // /4 opcode extension
        self.byte(bit);
    }

    pub(crate) fn cmp_reg_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.rex_w(rhs, lhs);
        self.byte(0x39);
        self.modrm(rhs as u8, lhs as u8);
    }

    pub(crate) fn cmp_reg_imm8(&mut self, reg: Reg, imm: i8) {
        self.rex_w(Reg::Rdi, reg);
        self.byte(0x83);
        self.modrm(7, reg as u8);
        self.byte(imm as u8);
    }

    pub(crate) fn cmp_reg_imm32(&mut self, reg: Reg, imm: i32) {
        self.rex_w(Reg::Rdi, reg);
        self.byte(0x81);
        self.modrm(7, reg as u8);
        self.text.extend_from_slice(&imm.to_le_bytes());
    }

    pub(crate) fn test_reg_reg(&mut self, lhs: Reg, rhs: Reg) {
        self.rex_w(rhs, lhs);
        self.byte(0x85);
        self.modrm(rhs as u8, lhs as u8);
    }

    pub(crate) fn jcc_label(&mut self, condition: Condition, label: TextLabel) {
        let jump = Event::Jump {
            to: label,
            always: false,
        };
        self.flow.note(self.text.len(), jump);
        self.bytes(&[0x0f, condition.jcc_opcode()]);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Text(label),
        });
    }

    /// A jump by its opcode to a place at most 127 bytes ahead, which
    /// `land_short_jump` names. What is skipped must not matter to the search
    /// for roots in `root_lifetimes.rs`, which does not learn of it.
    pub(crate) fn short_jump(&mut self, opcode: u8) -> usize {
        self.bytes(&[opcode, 0]);
        self.text.len()
    }

    pub(crate) fn land_short_jump(&mut self, from: usize) {
        self.text[from - 1] = i8::try_from(self.text.len() - from).expect("a short jump") as u8;
        self.last_bound = self.text.len();
    }

    /// `cmp qword [base + disp], value`
    pub(crate) fn cmp_mem_imm8(&mut self, base: Reg, disp: i32, value: i8) {
        self.rex_w(Reg::Rax, base);
        self.byte(0x83);
        self.memory(7, base, disp);
        self.byte(value as u8);
    }

    pub(crate) fn jmp_label(&mut self, label: TextLabel) {
        let jump = Event::Jump {
            to: label,
            always: true,
        };
        self.flow.note(self.text.len(), jump);
        self.byte(0xe9);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Text(label),
        });
    }

    pub(crate) fn call_label(&mut self, label: TextLabel) {
        self.flow.note(self.text.len(), Event::Call(label));
        self.byte(0xe8);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Text(label),
        });
    }

    /// Have the call whose distance is at `pos` go to `label`.
    pub(crate) fn relocate_call(&mut self, pos: usize, label: TextLabel) {
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Text(label),
        });
    }

    /// `call qword ptr [rip+disp32]` (`FF 15 <disp32>`) through an
    /// import's IAT slot -- the idiomatic Win64 way to call a DLL
    /// import.
    pub(crate) fn call_import(&mut self, symbol: ImportSymbol) {
        self.flow.note(self.text.len(), Event::Stop);
        self.bytes(&[0xff, 0x15]);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Import(symbol),
        });
    }

    pub(crate) fn foreign_index(&mut self, library: &str, symbol: &str) -> usize {
        self.foreign
            .iter()
            .position(|(known, name)| known == library && name == symbol)
            .unwrap_or_else(|| {
                self.foreign.push((library.to_owned(), symbol.to_owned()));
                self.foreign.len() - 1
            })
    }

    /// `call [rip+slot]` of a function of another library.
    pub(crate) fn call_foreign(&mut self, library: &str, symbol: &str) {
        let index = self.foreign_index(library, symbol);
        self.flow.note(self.text.len(), Event::Stop);
        self.bytes(&[0xff, 0x15]);
        let pos = self.text.len();
        self.imm32(0);
        self.relocs.push(Reloc {
            pos,
            target: RelocTarget::Foreign(index as u32),
        });
    }

    pub(crate) fn inc_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0xff);
        self.modrm(0, reg as u8);
    }

    pub(crate) fn dec_reg(&mut self, reg: Reg) {
        self.rex_w(Reg::Rcx, reg);
        self.byte(0xff);
        self.modrm(1, reg as u8);
    }

    pub(crate) fn sub_reg_imm8(&mut self, reg: Reg, imm: i8) {
        self.rex_w(Reg::Rbp, reg);
        self.byte(0x83);
        self.modrm(5, reg as u8);
        self.byte(imm as u8);
    }

    pub(crate) fn sar_reg_imm8(&mut self, reg: Reg, imm: u8) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0xc1);
        self.modrm(7, reg as u8);
        self.byte(imm);
    }

    pub(crate) fn shr_reg_imm8(&mut self, reg: Reg, imm: u8) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0xc1);
        self.modrm(5, reg as u8);
        self.byte(imm);
    }

    pub(crate) fn rol_reg_imm8(&mut self, reg: Reg, imm: u8) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0xc1);
        self.modrm(0, reg as u8);
        self.byte(imm);
    }

    pub(crate) fn shl_reg_imm8(&mut self, reg: Reg, imm: u8) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0xc1);
        self.modrm(4, reg as u8);
        self.byte(imm);
    }

    pub(crate) fn and_reg_imm32(&mut self, reg: Reg, imm: i32) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0x81);
        self.modrm(4, reg as u8);
        self.text.extend_from_slice(&imm.to_le_bytes());
    }

    pub(crate) fn sub_reg_imm32(&mut self, reg: Reg, imm: i32) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0x81);
        self.modrm(5, reg as u8);
        self.text.extend_from_slice(&imm.to_le_bytes());
    }

    pub(crate) fn add_reg_imm32(&mut self, reg: Reg, imm: i32) {
        self.rex_w(Reg::Rax, reg);
        self.byte(0x81);
        self.modrm(0, reg as u8);
        self.text.extend_from_slice(&imm.to_le_bytes());
    }

    pub(crate) fn lea_reg_rbp_disp8(&mut self, dst: Reg, disp: i8) {
        self.rex_w(dst, Reg::Rbp);
        self.byte(0x8d);
        self.byte(0x45 | (((dst as u8) & 7) << 3));
        self.byte(disp as u8);
    }

    pub(crate) fn mov_byte_ptr_reg_imm8(&mut self, base: Reg, imm: u8) {
        self.byte(if (base as u8) >= 8 { 0x41 } else { 0x40 });
        self.byte(0xc6);
        self.byte((base as u8) & 7);
        self.byte(imm);
    }

    pub(crate) fn mov_byte_ptr_reg8(&mut self, base: Reg, src: Reg8) {
        self.byte(if (base as u8) >= 8 { 0x41 } else { 0x40 });
        self.byte(0x88);
        self.byte(((src as u8) << 3) | ((base as u8) & 7));
    }

    pub(crate) fn mov_byte_indexed_reg8(&mut self, base: Reg, index: Reg, src: Reg8) {
        let base_code = base as u8;
        let index_code = index as u8;
        let x = (index_code >> 3) & 1;
        let b = (base_code >> 3) & 1;
        self.byte(0x40 | (x << 1) | b);
        self.byte(0x88);
        self.byte(0x04 | ((src as u8) << 3));
        self.byte(((index_code & 7) << 3) | (base_code & 7));
    }

    pub(crate) fn add_reg8_imm8(&mut self, reg: Reg8, imm: u8) {
        self.bytes(&[0x80, 0xc0 | (reg as u8), imm]);
    }

    pub(crate) fn syscall(&mut self) {
        self.bytes(&[0x0f, 0x05]);
    }

    /// `ud2` — guaranteed-invalid instruction, used as a defensive
    /// trap after a call that should never return (e.g. `ExitProcess`).
    pub(crate) fn ud2(&mut self) {
        self.bytes(&[0x0f, 0x0b]);
    }

    /// `rep movsb` — copy `rcx` bytes from `[rsi]` to `[rdi]`, advancing
    /// both pointers and decrementing rcx until it reaches zero. The
    /// caller is responsible for setting up rsi / rdi / rcx beforehand.
    pub(crate) fn rep_movsb(&mut self) {
        self.bytes(&[0xf3, 0xa4]);
    }

    pub(crate) fn leave(&mut self) {
        self.byte(0xc9);
    }

    pub(crate) fn ret(&mut self) {
        self.flow.note(self.text.len(), Event::End);
        self.byte(0xc3);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn words_behind_text_lie_at_a_multiple_of_eight() {
        let mut asm = Assembler::new();
        for length in 0..9 {
            asm.data_label_with_bytes(&vec![b'x'; length]);
            let DataLabel(words) = asm.data_label_with_i64s(&[-1, 2]);
            let place = asm.data_labels[words];
            assert_eq!(place % 8, 0);
            assert_eq!(asm.data[place..place + 8], [0xff; 8]);
        }
    }
}
