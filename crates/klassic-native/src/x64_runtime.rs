//! What an x86-64 executable carries besides the program: start-up code, the
//! `win_*` routines over the Windows API, and the thread, wait and mapping
//! leaves of the generational collector.

use crate::*;

/// 100ns ticks from 1601, where a FILETIME starts, to 1970.
const FILETIME_UNIX_EPOCH_DIFF_100NS: u64 = 116_444_736_000_000_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct TargetPlatform {
    pub(crate) target: NativeTarget,
    pub(crate) constants: &'static PlatformConstants,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct PlatformConstants {
    pub(crate) stderr_fd: u64,
    pub(crate) open_read_flags: u64,
    pub(crate) open_write_truncate_flags: u64,
    pub(crate) open_write_append_flags: u64,
    pub(crate) open_directory_flags: u64,
    pub(crate) errno_no_entry: i8,
    pub(crate) errno_exists: i8,
    pub(crate) stat_file_type_mask: u64,
    pub(crate) stat_regular_file_type: u64,
    pub(crate) clock_monotonic: u64,
    pub(crate) mmap_prot_read_write: u64,
    pub(crate) mmap_private_anonymous_flags: u64,
    pub(crate) mmap_anonymous_fd: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct PlatformConstantsEntry {
    pub(crate) target: NativeTarget,
    pub(crate) constants: &'static PlatformConstants,
}

pub(crate) const LINUX_X86_64_PLATFORM_CONSTANTS: PlatformConstants = PlatformConstants {
    stderr_fd: 2,
    open_read_flags: 0,
    open_write_truncate_flags: 1 | 64 | 512,
    open_write_append_flags: 1 | 64 | 1024,
    open_directory_flags: 0o200000,
    errno_no_entry: -2,
    errno_exists: -17,
    stat_file_type_mask: 0o170000,
    stat_regular_file_type: 0o100000,
    clock_monotonic: 1,
    mmap_prot_read_write: 3,
    mmap_private_anonymous_flags: 0x22,
    mmap_anonymous_fd: (-1_i64) as u64,
};

/// Constants for the Windows target. The stat and mmap fields are never read:
/// Windows has no system calls to pass them to, and
/// `TargetPlatform::syscall_number` panics for it. The `open_*` fields are not
/// `O_*` bits here but the selector `win_create_file` takes (0 = read, 1 =
/// write from the start, 2 = append). The two error numbers are what the
/// shims translate `GetLastError` into, and `stderr_fd` is what `win_write`
/// picks a standard handle by.
pub(crate) const WINDOWS_X86_64_PLATFORM_CONSTANTS: PlatformConstants = PlatformConstants {
    stderr_fd: 2,
    open_read_flags: 0,
    open_write_truncate_flags: 1,
    open_write_append_flags: 2,
    open_directory_flags: 0,
    errno_no_entry: -2,
    errno_exists: -17,
    stat_file_type_mask: 0,
    stat_regular_file_type: 0,
    clock_monotonic: 0,
    mmap_prot_read_write: 0,
    mmap_private_anonymous_flags: 0,
    mmap_anonymous_fd: 0,
};

pub(crate) const PLATFORM_CONSTANTS_BY_TARGET: &[PlatformConstantsEntry] = &[
    PlatformConstantsEntry {
        target: NativeTarget::LinuxX86_64,
        constants: &LINUX_X86_64_PLATFORM_CONSTANTS,
    },
    PlatformConstantsEntry {
        target: NativeTarget::WindowsX86_64,
        constants: &WINDOWS_X86_64_PLATFORM_CONSTANTS,
    },
];

impl TargetPlatform {
    pub(crate) fn for_target(target: NativeTarget) -> Self {
        let constants = PLATFORM_CONSTANTS_BY_TARGET
            .iter()
            .find(|entry| entry.target == target)
            .map(|entry| entry.constants)
            .expect("every NativeTarget variant must have PlatformConstants");
        Self { target, constants }
    }

    /// Linux syscall number for `syscall`. **Deliberate invariant
    /// tripwire**: panics unconditionally when `self.target` is
    /// Windows, since Windows has no raw syscall ABI available to
    /// user code at all -- every codegen call site that can reach a
    /// raw syscall instruction must check `is_windows` and dispatch
    /// to a Win64 import-call shim *before* ever calling this method.
    /// A panic here at compile time means some syscall-emission site
    /// is missing that gate, which is far better than silently
    /// emitting a Linux syscall number into a Windows binary.
    pub(crate) fn syscall_number(self, syscall: PlatformSyscall) -> u64 {
        if self.target.operating_system() == NativeOperatingSystem::Windows {
            panic!(
                "internal error: Linux syscall emission reached on x86_64-pc-windows-msvc target (missing Windows gate)"
            );
        }
        syscall as u64
    }

    pub(crate) fn stderr_fd(self) -> u64 {
        self.constants.stderr_fd
    }

    pub(crate) fn open_read_flags(self) -> u64 {
        self.constants.open_read_flags
    }

    pub(crate) fn open_write_flags(self, append: bool) -> u64 {
        if append {
            self.constants.open_write_append_flags
        } else {
            self.constants.open_write_truncate_flags
        }
    }

    pub(crate) fn open_directory_flags(self) -> u64 {
        self.constants.open_directory_flags
    }

    pub(crate) fn errno_no_entry(self) -> i8 {
        self.constants.errno_no_entry
    }

    pub(crate) fn errno_exists(self) -> i8 {
        self.constants.errno_exists
    }

    fn stat_file_type_mask(self) -> u64 {
        self.constants.stat_file_type_mask
    }

    fn stat_regular_file_type(self) -> u64 {
        self.constants.stat_regular_file_type
    }

    fn clock_monotonic(self) -> u64 {
        self.constants.clock_monotonic
    }

    pub(crate) fn mmap_prot_read_write(self) -> u64 {
        self.constants.mmap_prot_read_write
    }

    pub(crate) fn mmap_private_anonymous_flags(self) -> u64 {
        self.constants.mmap_private_anonymous_flags
    }

    pub(crate) fn mmap_anonymous_fd(self) -> u64 {
        self.constants.mmap_anonymous_fd
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) struct NativeTargetContext {
    pub(crate) spec: &'static NativeTargetSpec,
    pub(crate) platform: TargetPlatform,
}

impl NativeTargetContext {
    pub(crate) fn for_target(target: NativeTarget) -> Self {
        Self {
            spec: target.spec(),
            platform: TargetPlatform::for_target(target),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u64)]
pub(crate) enum PlatformSyscall {
    Write = 1,
    Mmap = 9,
    Exit = 60,
    Getrlimit = 97,
    ClockGettime = 228,
    Newfstatat = 262,
}

/// Windows-only runtime resources: the four Win64 import-call shims
/// (each a self-aligning routine emitted once, called via
/// `Assembler::call_label` from every OS-boundary site) plus the
/// `.data` slots they use. `None` on every non-Windows target, so
/// neither the shim bodies nor these `.data` slots are ever allocated
/// (and therefore never shift a single byte of Linux codegen output).
#[derive(Clone, Copy, Debug)]
pub(crate) struct WindowsRuntime {
    /// Calls `GetStdHandle` for stdout and stderr once at startup and
    /// caches the two handles; called before any code that could
    /// print or allocate.
    pub(crate) win_init: TextLabel,
    /// `write(fd, buf, len)`-shaped shim: rdi=fd (1, 2 or a file's
    /// HANDLE), rsi=buf, rdx=len in, rax=bytes written out. Wraps `WriteFile`.
    pub(crate) win_write: TextLabel,
    pub(crate) win_output_file_type: TextLabel,
    /// `mmap`-shaped shim: rsi=len in (other Linux mmap staging
    /// registers are ignored), rax=base pointer or -1 out. Wraps
    /// `VirtualAlloc`, converting its 0-on-failure return to -1 so
    /// existing `cmp rax,0; jge ok`-style call sites keep working
    /// unmodified.
    pub(crate) win_mmap: TextLabel,
    /// `munmap`-shaped shim wrapping `VirtualFree`.
    pub(crate) win_unmap: TextLabel,
    /// `exit(code)`-shaped shim: rdi=code in, never returns. Wraps
    /// `ExitProcess`.
    pub(crate) win_exit: TextLabel,
    /// `Sleep(dwMilliseconds)`-shaped shim: rdi=millis in, no output.
    /// Wraps `Sleep`.
    pub(crate) win_sleep: TextLabel,
    /// Wall-clock shim: no input, rax=unix epoch millis out. Wraps
    /// `GetSystemTimeAsFileTime`, converting its FILETIME output to
    /// the same epoch-millis value `Time#nowMillis` returns elsewhere.
    pub(crate) win_time_now_millis: TextLabel,
    /// Milliseconds since the epoch in rdi -> how far local time is ahead of
    /// UTC then, in milliseconds.
    pub(crate) win_zone_offset: TextLabel,
    /// Monotonic tick-count shim: no input, rax=raw performance
    /// counter value out. Wraps `QueryPerformanceCounter`. Paired
    /// with `win_qpf` to turn two snapshots into elapsed milliseconds
    /// for `stopwatch`.
    pub(crate) win_qpc: TextLabel,
    /// Monotonic counter frequency shim: no input, rax=ticks-per-second
    /// out. Wraps `QueryPerformanceFrequency`.
    pub(crate) win_qpf: TextLabel,
    /// Concurrent-safe GC clock: legacy register contract, nanoseconds in RAX.
    pub(crate) win_monotonic_ns: TextLabel,
    /// Cached `GetStdHandle(STD_OUTPUT_HANDLE)` result, populated by
    /// `win_init`.
    pub(crate) stdout_handle: DataLabel,
    /// Cached `GetStdHandle(STD_ERROR_HANDLE)` result, populated by
    /// `win_init`.
    pub(crate) stderr_handle: DataLabel,
    // Slice 2 (directory operations) shims below.
    /// `mkdir(path, mode)`-shaped shim wrapping `CreateDirectoryA`.
    /// Input: rdi=path (rsi=mode ignored, `CreateDirectoryA` has no
    /// mode concept). Output: rax=0 on success, or a translated
    /// `-errno` (see `emit_win_normalize_bool_result`) on failure.
    pub(crate) win_mkdir: TextLabel,
    /// `rmdir(path)`-shaped shim wrapping `RemoveDirectoryA`. Input:
    /// rdi=path. Output: same convention as `win_mkdir`.
    pub(crate) win_rmdir: TextLabel,
    /// `rename(src, dst)`-shaped shim wrapping `MoveFileExA` with
    /// `MOVEFILE_REPLACE_EXISTING`. Input: rdi=src, rsi=dst. Output:
    /// same convention as `win_mkdir`.
    pub(crate) win_move: TextLabel,
    /// Whole-file-copy shim wrapping `CopyFileA` (`bFailIfExists` =
    /// FALSE), replacing the Linux open/sendfile-loop/close sequence
    /// entirely. Input: rdi=src, rsi=dst. Output: same convention as
    /// `win_mkdir`.
    pub(crate) win_copy_file: TextLabel,
    /// `getcwd(buf, cap)`-shaped shim wrapping `GetCurrentDirectoryA`.
    /// Input: rdi=buf, rsi=cap (same "capacity incl. NUL room"
    /// convention the reused Linux `Getcwd`-syscall call site
    /// already passes). Output: rax = length **incl.** NUL on
    /// success (this shim does `+1` on `GetCurrentDirectoryA`'s
    /// excl.-NUL result to match the Linux `Getcwd` syscall's own
    /// convention, so `emit_dir_current`'s existing `dec_reg(Rax)`
    /// needs zero changes), or -1 on failure.
    pub(crate) win_getcwd: TextLabel,
    /// `GetTempPathA`-shaped shim: rdi=buf, rsi=cap. Output: rax =
    /// length **excl.** NUL with exactly one trailing `\` already
    /// stripped (for parity with the Linux `Dir#temp`/`"/tmp"`
    /// no-trailing-separator convention), or -1 on failure.
    pub(crate) win_get_temp_path: TextLabel,
    /// `GetFileAttributesA`-shaped shim: rdi=path. Output: rax = the
    /// DWORD attributes bitmask (bit `0x10` =
    /// `FILE_ATTRIBUTE_DIRECTORY`) on success -- always
    /// non-negative, since defined attribute flags never set the
    /// 64-bit sign bit once zero-extended -- or a translated
    /// `-errno` (same `GetLastError()` translation as
    /// `emit_win_normalize_bool_result`, `-errno_no_entry()` for
    /// `ERROR_FILE_NOT_FOUND`/`ERROR_PATH_NOT_FOUND`, else -1) on
    /// failure. Callers must not compare the raw `GetFileAttributesA`
    /// return value against `INVALID_FILE_ATTRIBUTES` themselves --
    /// `0xFFFFFFFF` zero-extends to a *positive* 64-bit value, which
    /// is exactly what this shim exists to translate away.
    pub(crate) win_get_file_attributes: TextLabel,
    /// Cached `GetStdHandle(STD_INPUT_HANDLE)` result, populated by
    /// `win_init`. Slice 3 addition.
    pub(crate) stdin_handle: DataLabel,
    /// Nonzero where the handle above is a console: standard output, standard
    /// error (`windows_console.rs`).
    pub(crate) consoles: DataLabel,
    /// Typed text no read has asked for yet: its bytes, then their number.
    pub(crate) typed_ahead: DataLabel,
    /// `FindFirstFileA(lpFileName, lpFindFileData)`-shaped shim: rdi=
    /// pattern pointer, rsi=`WIN32_FIND_DATAA*` in, rax=handle or a
    /// normalized negative error out. Slice 3 addition.
    pub(crate) win_find_first_file: TextLabel,
    /// `FindNextFileA(hFindFile, lpFindFileData)`-shaped shim: rdi=
    /// handle, rsi=`WIN32_FIND_DATAA*` in, rax=BOOL out (0/nonzero,
    /// zero-extended straight from `FindNextFileA`'s own return).
    /// Slice 3 addition.
    pub(crate) win_find_next_file: TextLabel,
    /// `FindClose(hFindFile)`-shaped shim: rdi=handle in, return value
    /// ignored (mirrors the Linux path's unchecked `close` on the
    /// directory fd). Slice 3 addition.
    pub(crate) win_find_close: TextLabel,
    /// 0-arg shim wrapping `GetCommandLineA`: rax=pointer to the
    /// process's single ANSI command-line string out (part of the PEB,
    /// never freed). Used once, at startup, by
    /// `emit_win_store_command_line_state`'s hand tokenizer.
    pub(crate) win_get_command_line: TextLabel,
    /// 0-arg shim wrapping `GetEnvironmentStringsA`: rax=pointer to a
    /// flat `"KEY=VALUE\0"`-per-entry block, double-NUL terminated, out
    /// (never freed -- see `env_pointer_array`). Used once, at startup.
    pub(crate) win_get_environment_strings: TextLabel,
    /// `Open`-shaped shim wrapping `CreateFileA`. Input: rdi=path
    /// (LPCSTR), rsi=disposition selector (0=read, 1=write-truncate,
    /// 2=write-append -- see `TargetPlatform::open_read_flags`/
    /// `open_write_flags`'s Windows constants, which carry this
    /// selector instead of Linux `O_*` bits on this target), rdx=mode
    /// (ignored, Windows has no POSIX mode bits). Output: rax=HANDLE,
    /// or `INVALID_HANDLE_VALUE` (already -1) on failure -- no extra
    /// normalization needed, every existing `cmp rax,0;jge ok` call
    /// site keeps working unmodified.
    pub(crate) win_create_file: TextLabel,
    /// `read(fd, buf, cap)`-shaped shim wrapping `ReadFile`, the twin
    /// of `win_write`: rdi=HANDLE, or 0 for standard input, rsi=buf,
    /// rdx=cap in, rax=bytes read out.
    pub(crate) win_read: TextLabel,
    /// `close(fd)`-shaped shim wrapping `CloseHandle`: rdi=HANDLE in,
    /// rax=0 on success or -1 on failure out (normalized from
    /// `CloseHandle`'s BOOL 0/nonzero return).
    pub(crate) win_close_handle: TextLabel,
    /// `unlink(path)`-shaped shim wrapping `DeleteFileA`: rdi=path in,
    /// rax=0 on success out; on failure, `GetLastError()` is translated
    /// via `emit_win_translate_last_error_to_errno` (ERROR_FILE_NOT_FOUND
    /// /ERROR_PATH_NOT_FOUND -> `errno_no_entry`, else -1), so the
    /// existing `emit_runtime_error_if_rax_negative_except_errno`
    /// call site keeps working unmodified.
    pub(crate) win_delete_file: TextLabel,
    /// `access(path, F_OK)`-existence-shaped shim wrapping
    /// `GetFileAttributesA`: rdi=path in, rax=0 if the path exists
    /// (attributes != `INVALID_FILE_ATTRIBUTES`) or 1 if it does not,
    /// out -- matches the exact `cmp rax,0` contract
    /// `emit_runtime_path_exists_label`'s shared tail already expects
    /// from the Linux `Access` syscall's return value.
    /// Synthesized envp-style pointer array populated once at startup
    /// by `emit_win_store_command_line_state`: up to 8192 `char*`
    /// entries (each pointing directly into the still-live
    /// `GetEnvironmentStringsA` block -- never freed, a deliberate
    /// one-time process-lifetime leak mirroring this backend's "never
    /// free" GC-heap philosophy) followed by one NULL terminator entry,
    /// i.e. 8193 qword slots total. `environment_base` points here on
    /// Windows, so every existing `emit_find_environment_*` consumer
    /// needs zero changes.
    pub(crate) env_pointer_array: DataLabel,
    /// Scratch NUL-separated byte buffer (65536 bytes) that
    /// `emit_win_tokenize_command_line` copies each token's bytes into;
    /// `argv_pointer_array`'s entries point into this buffer.
    pub(crate) argv_token_buffer: DataLabel,
    /// Synthesized argv-style pointer array populated once at startup
    /// by `emit_win_tokenize_command_line`: up to 4096 `char*` entries
    /// (each pointing into `argv_token_buffer`) followed by one NULL
    /// terminator entry, i.e. 4097 qword slots total.
    /// `command_line_argv1_base` = this array's base address + 8 (its
    /// second slot), matching the Linux layout's "already argv[1]"
    /// semantics.
    pub(crate) argv_pointer_array: DataLabel,
    /// `GetEnvironmentVariableA(name, buf, cap)`-shaped shim: rdi=
    /// lpName (NUL-terminated ANSI key), rsi=lpBuffer, rdx=nSize (DWORD
    /// capacity incl. NUL) in, rax=value length **excl.** NUL on
    /// success, -2 if the variable does not exist, or -1 for any other
    /// failure (including `nSize` too small) out. Lets the OS resolve
    /// env-var lookups directly -- real Windows env-var names are
    /// case-insensitive, unlike the byte-for-byte comparison the
    /// emulated `environment_base` envp-array scan performs, so single
    /// -key lookups (`Environment#get`/`#exists`, `Dir#home`) use this
    /// shim instead of that scan. `Environment#vars` (full enumeration,
    /// where case doesn't matter) still walks `environment_base`.
    pub(crate) win_get_env_var: TextLabel,
    /// Directory listings and child processes.
    pub(crate) system: windows_system::WindowsSystem,
}

/// Test-only machine-code program run in place of the source (the GC
/// barrier harness): `body(generator, arg)` emits it after startup.
#[cfg(test)]
#[derive(Clone, Copy)]
pub(crate) struct GcTestProgram {
    pub(crate) body: fn(&mut X64Runtime, u64),
    pub(crate) arg: u64,
    /// `spawn` fails, so no worker thread runs and the harness is
    /// deterministic (the worker-build code is still emitted).
    pub(crate) no_worker_thread: bool,
}

/// The M-G1 `--gc=generational` routines' labels and data.
pub(crate) struct GenerationalRuntime {
    pub(crate) labels: gc_codegen::production::Labels<TextLabel>,
    pub(crate) data: gc_codegen::production::Data<DataLabel>,
    /// rax = heap-string payload, rdi = fd: write the bytes through the
    /// runtime's copy-out buffer.
    pub(crate) write_heap_string: TextLabel,
    /// Mutator runtime. Linux installs FS even for single-mutator programs;
    /// Windows initializes OS TLS when the program references `thread`.
    pub(crate) threads: Option<GenerationalThreads>,
    pub(crate) windows_tls: Option<WindowsMutatorTls>,
}

#[derive(Clone, Copy)]
pub(crate) struct WindowsMutatorTls {
    pub(crate) index: DataLabel,
    pub(crate) current: TextLabel,
    pub(crate) bind: TextLabel,
}

/// Leaves of `emit_generational_thread_leaves`.
#[derive(Clone, Copy)]
pub(crate) struct GenerationalThreads {
    /// rdi = entry, rsi = frame bytes, rdx = capture table: start a thread.
    pub(crate) spawn: TextLabel,
    /// The running thread ends (does not return).
    pub(crate) exit: TextLabel,
    /// Publish the mutator as blocked before entering native code.
    pub(crate) block: TextLabel,
    /// Re-enter managed code after any pending pause.
    pub(crate) unblock: TextLabel,
    /// The main thread waits for every other thread to end.
    pub(crate) join: TextLabel,
    /// Internal native entry/exit for an existing OS thread.
    pub(crate) foreign: Option<(TextLabel, TextLabel)>,
}

pub(crate) struct X64Runtime {
    pub(crate) platform: TargetPlatform,
    /// True when `platform.target`'s operating system is Windows.
    /// Cached at construction so OS-boundary call sites can branch
    /// without re-deriving it from `platform` each time.
    pub(crate) is_windows: bool,
    /// Win64 shim labels and `.data` slots, present only when
    /// `is_windows`. See `WindowsRuntime`.
    pub(crate) windows: Option<WindowsRuntime>,
    pub(crate) asm: Assembler,
    pub(crate) print_i64: TextLabel,
    pub(crate) command_line_argc: DataLabel,
    pub(crate) command_line_argv1_base: DataLabel,
    pub(crate) environment_base: DataLabel,
    /// The collector flags every backend shares; the two below are Linux-only.
    pub(crate) gc_options: gc_options::GcOptions,
    /// `--gc=generational` (M-G1): heap strings use the generational GC
    /// ABI (offset references, RootCells, TLAB allocation) instead of the
    /// legacy collector. Off by default; the default path is unchanged.
    pub(crate) gc_generational: bool,
    /// Labels and data of the M-G1 routines, created by `compile` when
    /// `gc_generational` is set.
    pub(crate) gc_gen: Option<GenerationalRuntime>,
    /// `--gc=generational` spawned a GC worker thread (Linux): exits use
    /// `exit_group`.
    pub(crate) gc_worker_thread: bool,
    /// Test-only: a machine-code program that replaces the compiled source
    /// (see `gc_barrier_harness_tests`).
    #[cfg(test)]
    pub(crate) gc_test: Option<GcTestProgram>,
    pub(crate) gc_alloc: TextLabel,
    pub(crate) gc_store_pointer: TextLabel,
    pub(crate) can_spawn_mutators: bool,
    /// Lowest rsp the program may reach before the prologue probe
    /// aborts: initial rsp minus RLIMIT_STACK plus a safety margin,
    /// computed at startup. Zero (probe never fires) when the limit is
    /// unlimited or unavailable, or when the program uses threads
    /// (thread stacks live at unrelated addresses).
    pub(crate) stack_floor: DataLabel,
    pub(crate) stack_overflow_abort: TextLabel,
    /// What follows the message, instead of the end of the program.
    pub(crate) stack_overflow_trace: Option<TextLabel>,
    /// What to try before the report, and the label of the report.
    pub(crate) stack_overflow_receiver: Option<(TextLabel, TextLabel)>,
    pub(crate) stack_overflow_text: DataLabel,
}

impl X64Runtime {
    pub(crate) fn new(platform: TargetPlatform) -> Self {
        let mut asm = Assembler::new();
        let print_i64 = asm.create_text_label();
        let command_line_argc = asm.data_label_with_i64s(&[0]);
        let command_line_argv1_base = asm.data_label_with_i64s(&[0]);
        let environment_base = asm.data_label_with_i64s(&[0]);
        let gc_alloc = asm.create_text_label();
        let gc_store_pointer = asm.create_text_label();
        let stack_floor = asm.data_label_with_i64s(&[0]);
        let stack_overflow_abort = asm.create_text_label();
        let stack_overflow_text = asm.data_label_with_bytes(b"klassic: stack overflow\n");
        let is_windows = platform.target.operating_system() == NativeOperatingSystem::Windows;
        // Only allocated for the Windows target, so a Linux build's
        // `.data`/`.text` label sequence -- and therefore its emitted
        // bytes -- is completely unaffected by this branch.
        let windows = if is_windows {
            Some(WindowsRuntime {
                win_init: asm.runtime_label("win_init"),
                win_write: asm.runtime_label("win_write"),
                win_output_file_type: asm.runtime_label("win_output_file_type"),
                win_mmap: asm.runtime_label("win_mmap"),
                win_unmap: asm.runtime_label("win_unmap"),
                win_exit: asm.runtime_label("win_exit"),
                win_sleep: asm.runtime_label("win_sleep"),
                win_time_now_millis: asm.runtime_label("win_time_now_millis"),
                win_zone_offset: asm.runtime_label("win_zone_offset"),
                win_qpc: asm.runtime_label("win_qpc"),
                win_qpf: asm.runtime_label("win_qpf"),
                win_monotonic_ns: asm.runtime_label("win_monotonic_ns"),
                stdout_handle: asm.data_label_with_i64s(&[0]),
                stderr_handle: asm.data_label_with_i64s(&[0]),
                win_mkdir: asm.runtime_label("win_mkdir"),
                win_rmdir: asm.runtime_label("win_rmdir"),
                win_move: asm.runtime_label("win_move"),
                win_copy_file: asm.runtime_label("win_copy_file"),
                win_getcwd: asm.runtime_label("win_getcwd"),
                win_get_temp_path: asm.runtime_label("win_get_temp_path"),
                win_get_file_attributes: asm.runtime_label("win_get_file_attributes"),
                stdin_handle: asm.data_label_with_i64s(&[0]),
                consoles: asm.data_label_with_i64s(&[0, 0]),
                typed_ahead: asm.data_label_with_i64s(&[0, 0]),
                win_find_first_file: asm.runtime_label("win_find_first_file"),
                win_find_next_file: asm.runtime_label("win_find_next_file"),
                win_find_close: asm.runtime_label("win_find_close"),
                win_get_command_line: asm.runtime_label("win_get_command_line"),
                win_get_environment_strings: asm.runtime_label("win_get_environment_strings"),
                win_create_file: asm.runtime_label("win_create_file"),
                win_read: asm.runtime_label("win_read"),
                win_close_handle: asm.runtime_label("win_close_handle"),
                win_delete_file: asm.runtime_label("win_delete_file"),
                // 8192 entries + 1 NULL terminator slot.
                env_pointer_array: asm.data_label_with_i64s(&vec![0; 8193]),
                argv_token_buffer: asm.data_label_with_bytes(&vec![0; 65_536]),
                // 4096 entries + 1 NULL terminator slot.
                argv_pointer_array: asm.data_label_with_i64s(&vec![0; 4097]),
                win_get_env_var: asm.runtime_label("win_get_env_var"),
                system: windows_system::WindowsSystem::new(&mut asm),
            })
        } else {
            None
        };
        Self {
            platform,
            is_windows,
            windows,
            asm,
            print_i64,
            command_line_argc,
            command_line_argv1_base,
            environment_base,
            gc_options: gc_options::GcOptions::default(),
            gc_generational: false,
            gc_gen: None,
            gc_worker_thread: false,
            #[cfg(test)]
            gc_test: None,
            gc_alloc,
            gc_store_pointer,
            can_spawn_mutators: false,
            stack_floor,
            stack_overflow_abort,
            stack_overflow_trace: None,
            stack_overflow_receiver: None,
            stack_overflow_text,
        }
    }

    /// The Windows shim labels/data slots. Only call when
    /// `self.is_windows` is true (every call site that reaches this
    /// is itself behind an `is_windows` check).
    pub(crate) fn windows_runtime(&self) -> WindowsRuntime {
        self.windows
            .expect("windows_runtime() called without a Windows target")
    }

    /// The shims over the Windows API that generated code calls.
    pub(crate) fn emit_windows_runtime(&mut self) {
        if !self.is_windows {
            return;
        }
        self.emit_win_init_runtime();
        self.emit_win_write_runtime();
        self.emit_win_mmap_runtime();
        self.emit_win_unmap_runtime();
        self.emit_win_exit_runtime();
        self.emit_win_sleep_runtime();
        self.emit_win_time_now_millis_runtime();
        self.emit_win_zone_offset_runtime();
        self.emit_win_qpc_runtime();
        self.emit_win_qpf_runtime();
        self.emit_win_monotonic_ns_runtime();
        self.emit_win_mkdir_runtime();
        self.emit_win_rmdir_runtime();
        self.emit_win_move_runtime();
        self.emit_win_copy_file_runtime();
        self.emit_win_getcwd_runtime();
        self.emit_win_get_temp_path_runtime();
        self.emit_win_get_file_attributes_runtime();
        self.emit_win_find_first_file_runtime();
        self.emit_win_find_next_file_runtime();
        self.emit_win_find_close_runtime();
        self.emit_win_get_command_line_runtime();
        self.emit_win_get_environment_strings_runtime();
        self.emit_win_create_file_runtime();
        self.emit_win_read_runtime();
        self.emit_win_close_handle_runtime();
        self.emit_win_delete_file_runtime();
        self.emit_win_get_env_var_runtime();
        self.emit_windows_system_runtime();
    }

    /// Start the generational collector, if the program has it, and make the
    /// main thread's record the current one.
    pub(crate) fn emit_start_generational_runtime(&mut self) {
        if let Some(runtime) = &self.gc_gen {
            let startup = runtime.labels.startup;
            self.asm.call_label(startup);
            if runtime.threads.is_some() {
                let o = gc_codegen::production::thread_offsets();
                let windows_tls = runtime.windows_tls;
                self.asm.mov_data_addr(Reg::Rsi, runtime.data.runtime);
                self.asm.load_ptr(Reg::Rsi, Reg::Rsi, 0);
                self.asm.add_reg_imm32(Reg::Rsi, o.threads);
                if let Some(tls) = windows_tls {
                    self.emit_windows_mutator_tls_startup(tls);
                } else {
                    let ready = self.asm.create_text_label();
                    let set = if self.asm.record_in_gs {
                        0x1001 // ARCH_SET_GS
                    } else {
                        0x1002 // ARCH_SET_FS
                    };
                    self.asm.mov_imm64(Reg::Rdi, set);
                    self.asm.mov_imm64(Reg::Rax, 158); // arch_prctl
                    self.asm.syscall();
                    self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
                    self.asm.jcc_label(Condition::Equal, ready);
                    self.emit_exit_code(1);
                    self.asm.bind_text_label(ready);
                }
            }
        }
    }

    fn emit_syscall_number(&mut self, syscall: PlatformSyscall) {
        if self.gc_worker_thread && !self.is_windows && matches!(syscall, PlatformSyscall::Exit) {
            // exit_group: the generational GC worker thread must end too.
            self.asm.mov_imm64(Reg::Rax, 231);
            return;
        }
        self.asm
            .mov_imm64(Reg::Rax, self.platform.syscall_number(syscall));
    }

    pub(crate) fn emit_store_command_line_state(&mut self) {
        if self.is_windows {
            // No CRT means no kernel-populated argc/argv/envp at this
            // raw entry point on Windows (this is a normal `call`ed
            // function, not the Linux initial-stack layout `[rbp+8]`
            // reads below assume) -- so command-line/environment
            // access is synthesized from `GetCommandLineA`/
            // `GetEnvironmentStringsA` instead. See design doc A.3/A.4.
            self.emit_win_store_command_line_state();
            return;
        }
        self.asm.mov_data_addr(Reg::R10, self.command_line_argc);
        self.asm.load_ptr(Reg::R8, Reg::Rbp, 8);
        self.asm.store_ptr(Reg::R10, 0, Reg::R8);

        self.asm
            .mov_data_addr(Reg::R10, self.command_line_argv1_base);
        self.asm.lea_reg_rbp_disp8(Reg::R8, 24);
        self.asm.store_ptr(Reg::R10, 0, Reg::R8);

        self.asm.mov_data_addr(Reg::R10, self.environment_base);
        self.asm.load_ptr(Reg::R8, Reg::Rbp, 8);
        self.asm.mov_imm64(Reg::R9, 8);
        self.asm.imul_reg_reg(Reg::R8, Reg::R9);
        self.asm.add_reg_imm32(Reg::R8, 24);
        self.asm.add_reg_reg(Reg::R8, Reg::Rbp);
        self.asm.store_ptr(Reg::R10, 0, Reg::R8);
    }

    /// Windows implementation of `emit_store_command_line_state`.
    /// Populates the same three slots (`environment_base`,
    /// `command_line_argc`, `command_line_argv1_base`) the Linux path
    /// does, with the same memory shape (`char*` array + count/NULL
    /// terminator), so every existing consumer (`emit_command_line_args`,
    /// `emit_environment_vars`, `emit_find_environment_*`, ...) needs
    /// zero changes -- see design doc A.3.
    fn emit_win_store_command_line_state(&mut self) {
        let windows = self.windows_runtime();

        // ---- Environment: GetEnvironmentStringsA -> synthesized
        // envp-style pointer array. Never freed: each recorded pointer
        // aims directly into the still-live GetEnvironmentStringsA
        // block (no string copy), so freeing it would dangle every
        // entry -- a deliberate one-time process-lifetime leak
        // mirroring this backend's "never free" GC-heap philosophy.
        self.asm.call_label(windows.win_get_environment_strings);

        const ENV_ARRAY_CAP: i32 = 8192; // usable slots; array[8192] is reserved for the NULL terminator

        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rax); // read cursor into the raw block
        self.asm.mov_data_addr(Reg::Rbx, windows.env_pointer_array); // write cursor into the synthesized array
        self.asm.mov_imm64(Reg::R9, 0); // entries recorded so far

        let env_loop = self.asm.create_text_label();
        let env_write_terminator = self.asm.create_text_label();
        let env_cap_reached = self.asm.create_text_label();
        let env_scan = self.asm.create_text_label();
        let env_scan_done = self.asm.create_text_label();

        self.asm.bind_text_label(env_loop);
        self.asm.mov_imm64(Reg::R8, 0);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        // A zero first byte means this "entry" is the block's own
        // double-NUL terminator -- end of the environment block.
        self.asm.jcc_label(Condition::Equal, env_write_terminator);

        self.asm.cmp_reg_imm32(Reg::R9, ENV_ARRAY_CAP);
        self.asm.jcc_label(Condition::GreaterEqual, env_cap_reached);

        self.asm.store_ptr(Reg::Rbx, 0, Reg::Rsi);
        self.asm.add_reg_imm32(Reg::Rbx, 8);
        self.asm.inc_reg(Reg::R9);

        // Advance the read cursor past this entry's own NUL to the
        // next entry's start.
        self.asm.bind_text_label(env_scan);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, env_scan_done);
        self.asm.inc_reg(Reg::R8);
        self.asm.jmp_label(env_scan);
        self.asm.bind_text_label(env_scan_done);
        self.asm.inc_reg(Reg::R8); // step past the NUL itself
        self.asm.add_reg_reg(Reg::Rsi, Reg::R8);
        self.asm.jmp_label(env_loop);

        // Either the natural end of the block was reached (rbx already
        // points at the next free slot, <= array[8192]) or the cap was
        // hit (r9 == ENV_ARRAY_CAP, so rbx == &array[8192], the
        // reserved terminator slot) -- both cases write the terminator
        // at the current rbx.
        self.asm.bind_text_label(env_cap_reached);
        self.asm.bind_text_label(env_write_terminator);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr(Reg::Rbx, 0, Reg::Rax);

        self.asm.mov_data_addr(Reg::R10, self.environment_base);
        self.asm.mov_data_addr(Reg::R8, windows.env_pointer_array);
        self.asm.store_ptr(Reg::R10, 0, Reg::R8);

        // ---- Command line: GetCommandLineA -> hand tokenizer (A.4) ----
        self.asm.call_label(windows.win_get_command_line);
        self.emit_win_tokenize_command_line();
    }

    /// Hand-tokenizes the `GetCommandLineA()` result (in rax) into
    /// `argv_token_buffer` (NUL-separated bytes) and
    /// `argv_pointer_array` (pointers into that buffer), then stores
    /// `command_line_argc`/`command_line_argv1_base`. Two-state FSA
    /// (in-quotes / not), byte-at-a-time, by the rules of the C run-time
    /// library, which every program that starts another writes for:
    ///   1. Before a quote, two backslashes stand for one and a single one
    ///      makes the quote an ordinary character. Elsewhere a backslash is
    ///      an ordinary character.
    ///   2. `""` inside a quoted run is a quote.
    ///   3. Neither holds in `argv[0]`, which is a path.
    fn emit_win_tokenize_command_line(&mut self) {
        const ARGV_ARRAY_CAP: i32 = 4096; // usable slots; array[4096] is reserved for the NULL terminator
        const ARGV_BUFFER_CAP: i32 = 65_536;

        let windows = self.windows_runtime();

        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rax); // source base (const)
        self.asm.mov_imm64(Reg::R8, 0); // source index
        self.asm.mov_data_addr(Reg::Rdi, windows.argv_token_buffer); // dest base (const)
        self.asm.mov_imm64(Reg::R9, 0); // dest write cursor
        self.asm.mov_data_addr(Reg::Rbx, windows.argv_pointer_array); // next array slot (advances by 8 per token)
        self.asm.mov_imm64(Reg::R10, 0); // token count so far
        self.asm.mov_imm64(Reg::Rcx, 0); // in_quotes
        self.asm.mov_imm64(Reg::Rdx, 0); // token_active

        let tok_loop = self.asm.create_text_label();
        let tok_end = self.asm.create_text_label();
        let tok_quote_char = self.asm.create_text_label();
        let tok_quote_toggle = self.asm.create_text_label();
        let tok_separator_char = self.asm.create_text_label();
        let tok_regular_char = self.asm.create_text_label();
        let tok_copy_char = self.asm.create_text_label();
        let tok_advance = self.asm.create_text_label();
        let tok_finish = self.asm.create_text_label();

        self.asm.bind_text_label(tok_loop);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, tok_end);

        // `argv[0]` lasts while no token or an unfinished first one was seen.
        let tok_plain = self.asm.create_text_label();
        let tok_not_backslash = self.asm.create_text_label();
        let tok_run = self.asm.create_text_label();
        let tok_literal_backslash = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::R11, Reg::R10);
        self.asm.sub_reg_reg(Reg::R11, Reg::Rdx);
        self.asm.cmp_reg_imm8(Reg::R11, 0);
        self.asm.jcc_label(Condition::Equal, tok_plain);

        self.asm.cmp_reg_imm8(Reg::Rax, b'\\' as i8);
        self.asm.jcc_label(Condition::NotEqual, tok_not_backslash);
        self.asm.mov_reg_reg(Reg::R11, Reg::R8);
        self.asm.bind_text_label(tok_run);
        self.asm.inc_reg(Reg::R11);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R11);
        self.asm.cmp_reg_imm8(Reg::Rax, b'\\' as i8);
        self.asm.jcc_label(Condition::Equal, tok_run);
        self.asm.cmp_reg_imm8(Reg::Rax, b'"' as i8);
        self.asm
            .jcc_label(Condition::NotEqual, tok_literal_backslash);
        self.asm.inc_reg(Reg::R8); // two characters become one
        self.asm.cmp_reg_reg(Reg::R11, Reg::R8);
        self.asm.jcc_label(Condition::Equal, tok_regular_char); // the quote
        self.asm.bind_text_label(tok_literal_backslash);
        self.asm.mov_imm64(Reg::Rax, u64::from(b'\\'));
        self.asm.jmp_label(tok_regular_char);

        self.asm.bind_text_label(tok_not_backslash);
        self.asm.cmp_reg_imm8(Reg::Rax, b'"' as i8);
        self.asm.jcc_label(Condition::NotEqual, tok_plain);
        self.asm.cmp_reg_imm8(Reg::Rcx, 0);
        self.asm.jcc_label(Condition::Equal, tok_quote_char);
        self.asm.mov_reg_reg(Reg::R11, Reg::R8);
        self.asm.inc_reg(Reg::R11);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R11);
        self.asm.cmp_reg_imm8(Reg::Rax, b'"' as i8);
        self.asm.jcc_label(Condition::NotEqual, tok_quote_char);
        self.asm.inc_reg(Reg::R8);
        self.asm.jmp_label(tok_regular_char);

        self.asm.bind_text_label(tok_plain);
        self.asm.cmp_reg_imm8(Reg::Rax, b'"' as i8);
        self.asm.jcc_label(Condition::Equal, tok_quote_char);

        // Outside quotes, space/tab separate tokens; inside quotes
        // every non-quote byte (including space/tab) is a regular,
        // literal character.
        self.asm.cmp_reg_imm8(Reg::Rcx, 0);
        self.asm.jcc_label(Condition::NotEqual, tok_regular_char);
        self.asm.cmp_reg_imm8(Reg::Rax, 0x20); // ' '
        self.asm.jcc_label(Condition::Equal, tok_separator_char);
        self.asm.cmp_reg_imm8(Reg::Rax, 0x09); // '\t'
        self.asm.jcc_label(Condition::Equal, tok_separator_char);
        self.asm.jmp_label(tok_regular_char);

        self.asm.bind_text_label(tok_quote_char);
        self.asm.cmp_reg_imm8(Reg::Rdx, 0);
        self.asm.jcc_label(Condition::NotEqual, tok_quote_toggle);
        self.emit_win_tok_start_token(ARGV_ARRAY_CAP);
        self.asm.bind_text_label(tok_quote_toggle);
        self.asm.mov_imm64(Reg::R11, 1);
        self.asm.xor_reg_reg(Reg::Rcx, Reg::R11); // in_quotes = !in_quotes
        self.asm.jmp_label(tok_advance);

        self.asm.bind_text_label(tok_separator_char);
        self.asm.cmp_reg_imm8(Reg::Rdx, 0);
        self.asm.jcc_label(Condition::Equal, tok_advance);
        self.emit_win_tok_end_token(ARGV_BUFFER_CAP);
        self.asm.jmp_label(tok_advance);

        self.asm.bind_text_label(tok_regular_char);
        self.asm.cmp_reg_imm8(Reg::Rdx, 0);
        self.asm.jcc_label(Condition::NotEqual, tok_copy_char);
        self.emit_win_tok_start_token(ARGV_ARRAY_CAP);
        self.asm.bind_text_label(tok_copy_char);
        self.asm.cmp_reg_imm32(Reg::R9, ARGV_BUFFER_CAP);
        self.asm.jcc_label(Condition::GreaterEqual, tok_advance); // silently drop bytes past the cap
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::R9, Reg8::Al);
        self.asm.inc_reg(Reg::R9);
        self.asm.jmp_label(tok_advance);

        self.asm.bind_text_label(tok_advance);
        self.asm.inc_reg(Reg::R8);
        self.asm.jmp_label(tok_loop);

        self.asm.bind_text_label(tok_end);
        self.asm.cmp_reg_imm8(Reg::Rdx, 0);
        self.asm.jcc_label(Condition::Equal, tok_finish);
        self.emit_win_tok_end_token(ARGV_BUFFER_CAP);
        self.asm.bind_text_label(tok_finish);

        // NULL-terminate the pointer array for defensive symmetry with
        // the envp array, even though `emit_command_line_args` only
        // relies on `command_line_argc`, never a NULL sentinel, for
        // argv.
        let no_term = self.asm.create_text_label();
        self.asm.cmp_reg_imm32(Reg::R10, ARGV_ARRAY_CAP);
        self.asm.jcc_label(Condition::GreaterEqual, no_term);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr(Reg::Rbx, 0, Reg::Rax);
        self.asm.bind_text_label(no_term);

        self.asm.mov_data_addr(Reg::R11, self.command_line_argc);
        self.asm.store_ptr(Reg::R11, 0, Reg::R10);

        // command_line_argv1_base = &argv_pointer_array[1], a fixed
        // address independent of how many tokens were actually parsed
        // -- matches the Linux layout's "already argv[1]" semantics.
        self.asm.mov_data_addr(Reg::R11, windows.argv_pointer_array);
        self.asm.add_reg_imm32(Reg::R11, 8);
        self.asm
            .mov_data_addr(Reg::R10, self.command_line_argv1_base);
        self.asm.store_ptr(Reg::R10, 0, Reg::R11);
    }

    /// Starts a new argv token at the tokenizer's current output
    /// position (`rdi+r9`): records that address into the next
    /// `argv_pointer_array` slot (`rbx`) and marks `token_active`
    /// (rdx=1). Silently drops the token (does not record a pointer or
    /// advance `rbx`/`r10`) once `r10` (token count) reaches `cap`,
    /// but still marks `token_active` so the overlong token's
    /// remaining bytes are consistently treated as "inside a token"
    /// rather than repeatedly retrying to start one.
    fn emit_win_tok_start_token(&mut self, cap: i32) {
        let skip = self.asm.create_text_label();
        self.asm.cmp_reg_imm32(Reg::R10, cap);
        self.asm.jcc_label(Condition::GreaterEqual, skip);
        self.asm.mov_reg_reg(Reg::R11, Reg::Rdi);
        self.asm.add_reg_reg(Reg::R11, Reg::R9);
        self.asm.store_ptr(Reg::Rbx, 0, Reg::R11);
        self.asm.add_reg_imm32(Reg::Rbx, 8);
        self.asm.inc_reg(Reg::R10);
        self.asm.bind_text_label(skip);
        self.asm.mov_imm64(Reg::Rdx, 1); // token_active = true
    }

    /// Ends the current argv token: writes a NUL terminator at the
    /// tokenizer's current output position (`rdi+r9`, silently dropped
    /// once `r9` reaches `cap`) and clears `token_active` (rdx=0).
    fn emit_win_tok_end_token(&mut self, cap: i32) {
        let skip = self.asm.create_text_label();
        self.asm.cmp_reg_imm32(Reg::R9, cap);
        self.asm.jcc_label(Condition::GreaterEqual, skip);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::R9, Reg8::Al);
        self.asm.inc_reg(Reg::R9);
        self.asm.bind_text_label(skip);
        self.asm.mov_imm64(Reg::Rdx, 0); // token_active = false
    }

    /// Issue a syscall whose arguments and live results refer only to
    /// native memory. Preserve the syscall number and result across the
    /// blocking bracket.
    fn emit_blocking_syscall(&mut self) {
        let threads = self.gc_gen.as_ref().and_then(|r| r.threads);
        Self::emit_blocking_syscall_with(
            &mut self.asm,
            threads.filter(|_| self.can_spawn_mutators),
        );
    }

    fn emit_blocking_syscall_with(asm: &mut Assembler, threads: Option<GenerationalThreads>) {
        if let Some(threads) = threads {
            asm.push_reg(Reg::Rax);
            asm.call_label(threads.block);
            asm.pop_reg(Reg::Rax);
        }
        asm.syscall();
        if let Some(threads) = threads {
            asm.push_reg(Reg::Rax);
            asm.call_label(threads.unblock);
            asm.pop_reg(Reg::Rax);
        }
    }

    fn emit_blocking_win_call(&mut self, call: TextLabel) {
        let threads = self.gc_gen.as_ref().and_then(|runtime| runtime.threads);
        Self::emit_blocking_win_call_with(&mut self.asm, call, threads);
    }

    fn emit_blocking_win_call_with(
        asm: &mut Assembler,
        call: TextLabel,
        threads: Option<GenerationalThreads>,
    ) {
        if let Some(threads) = threads {
            asm.call_label(threads.block);
        }
        asm.call_label(call);
        if let Some(threads) = threads {
            asm.push_reg(Reg::Rax);
            asm.call_label(threads.unblock);
            asm.pop_reg(Reg::Rax);
        }
    }

    /// Program output from native data. When mutators can spawn, the write
    /// runs in the blocked state, so a full pipe or a slow terminal never
    /// holds up a collection rendezvous; the bytes live outside the heap.
    pub(crate) fn emit_write_data(&mut self, fd: u64, label: DataLabel, len: usize) {
        self.emit_write_data_with(fd, label, len, self.can_spawn_mutators);
    }

    /// Runtime-internal diagnostics: startup and collector failures, the
    /// stack-overflow handler, thread-registry failures and the exit-time
    /// GC report. These run outside an ordinary mutator state (before the
    /// thread record exists, on a worker, inside a pause, or after every
    /// other mutator ended), so they must not publish a blocked state.
    pub(crate) fn emit_write_data_raw(&mut self, fd: u64, label: DataLabel, len: usize) {
        self.emit_write_data_with(fd, label, len, false);
    }

    fn emit_write_data_with(&mut self, fd: u64, label: DataLabel, len: usize, blocking: bool) {
        if !self.is_windows {
            self.emit_syscall_number(PlatformSyscall::Write);
        }
        self.asm.mov_imm64(Reg::Rdi, fd);
        self.asm.mov_data_addr(Reg::Rsi, label);
        self.asm.mov_imm64(Reg::Rdx, len as u64);
        if self.is_windows {
            let write = self.windows_runtime().win_write;
            if blocking {
                self.emit_blocking_win_call(write);
            } else {
                self.asm.call_label(write);
            }
        } else if blocking {
            self.emit_blocking_syscall();
        } else {
            self.asm.syscall();
        }
    }

    pub(crate) fn emit_exit_code(&mut self, code: u64) {
        if !self.is_windows {
            self.emit_syscall_number(PlatformSyscall::Exit);
        }
        self.asm.mov_imm64(Reg::Rdi, code);
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_exit);
        } else {
            self.asm.syscall();
        }
    }

    pub(crate) fn emit_print_i64_runtime(&mut self) {
        self.asm.bind_text_label(self.print_i64);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.asm.sub_reg_imm8(Reg::Rsp, 48);
        if self.can_spawn_mutators {
            self.asm.store_ptr(Reg::Rbp, -48, Reg::Rdx);
        }
        self.asm.mov_reg_reg(Reg::R10, Reg::Rsi);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rdi);
        let after_newline = self.asm.create_text_label();
        self.asm.lea_reg_rbp_disp8(Reg::Rsi, 0);
        self.asm.mov_imm64(Reg::Rcx, 0);
        if self.can_spawn_mutators {
            self.asm.cmp_reg_imm8(Reg::Rdx, 1);
            self.asm.jcc_label(Condition::NotEqual, after_newline);
        } else {
            self.asm.cmp_reg_imm8(Reg::Rdx, 0);
            self.asm.jcc_label(Condition::Equal, after_newline);
        }
        self.asm.lea_reg_rbp_disp8(Reg::Rsi, -1);
        self.asm.mov_byte_ptr_reg_imm8(Reg::Rsi, b'\n');
        self.asm.mov_imm64(Reg::Rcx, 1);
        self.asm.bind_text_label(after_newline);
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        let nonzero = self.asm.create_text_label();
        let digits = self.asm.create_text_label();
        let digit_loop = self.asm.create_text_label();
        let write = self.asm.create_text_label();
        self.asm.jcc_label(Condition::NotEqual, nonzero);
        self.asm.dec_reg(Reg::Rsi);
        self.asm.mov_byte_ptr_reg_imm8(Reg::Rsi, b'0');
        self.asm.inc_reg(Reg::Rcx);
        self.asm.jmp_label(write);
        self.asm.bind_text_label(nonzero);
        self.asm.xor_reg_reg(Reg::R8, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::GreaterEqual, digits);
        self.asm.neg_reg(Reg::Rax);
        self.asm.mov_imm64(Reg::R8, 1);
        self.asm.bind_text_label(digits);
        self.asm.mov_imm64(Reg::Rbx, 10);
        self.asm.bind_text_label(digit_loop);
        self.asm.xor_reg_reg(Reg::Rdx, Reg::Rdx);
        self.asm.div_reg(Reg::Rbx);
        self.asm.add_reg8_imm8(Reg8::Dl, b'0');
        self.asm.dec_reg(Reg::Rsi);
        self.asm.mov_byte_ptr_reg8(Reg::Rsi, Reg8::Dl);
        self.asm.inc_reg(Reg::Rcx);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, digit_loop);
        self.asm.cmp_reg_imm8(Reg::R8, 0);
        self.asm.jcc_label(Condition::Equal, write);
        self.asm.dec_reg(Reg::Rsi);
        self.asm.mov_byte_ptr_reg_imm8(Reg::Rsi, b'-');
        self.asm.inc_reg(Reg::Rcx);
        self.asm.bind_text_label(write);
        if !self.is_windows {
            self.emit_syscall_number(PlatformSyscall::Write);
        }
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R10);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rcx);
        let written = self.asm.create_text_label();
        if self.can_spawn_mutators {
            let fragment = self.asm.create_text_label();
            self.asm.load_ptr(Reg::Rcx, Reg::Rbp, -48);
            self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
            self.asm.jcc_label(Condition::Equal, fragment);
            // Program output refers only to the native stack buffer while
            // the pipe or terminal is blocked; mode 0 (the exit-time GC
            // report) stays a raw write.
            if self.is_windows {
                self.emit_blocking_win_call(self.windows_runtime().win_write);
            } else {
                self.emit_blocking_syscall();
            }
            self.asm.jmp_label(written);
            self.asm.bind_text_label(fragment);
        }
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_write);
        } else {
            self.asm.syscall();
        }
        self.asm.bind_text_label(written);
        self.asm.leave();
        self.asm.ret();
    }

    /// Compute the stack floor at startup: `getrlimit(RLIMIT_STACK)`
    /// gives the stack size; the floor is the current rsp (≈ the stack
    /// top this early) minus that size, plus a safety margin so the
    /// abort fires while there is still room for builtin leaf routines.
    /// Unlimited / failed lookups leave the floor at zero, which the
    /// prologue probe can never go below — probing disabled.
    pub(crate) fn emit_initialize_stack_floor(&mut self) {
        if self.is_windows {
            // `stack_floor`'s backing `.data` qword is already
            // zero-initialized, and zero means "the prologue probe
            // never fires" (see the field's doc comment) -- there is
            // no Windows equivalent of `getrlimit(RLIMIT_STACK)`
            // wired up in this slice, so the probe stays disabled.
            return;
        }
        const RLIMIT_STACK: u64 = 3;
        const STACK_FLOOR_MARGIN: i32 = 256 * 1024;
        let done = self.asm.create_text_label();
        // struct rlimit { rlim_cur; rlim_max } on the stack.
        self.asm.sub_reg_imm8(Reg::Rsp, 16);
        self.asm.mov_imm64(Reg::Rdi, RLIMIT_STACK);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
        self.emit_syscall_number(PlatformSyscall::Getrlimit);
        self.asm.syscall();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, done);
        // r10 = rlim_cur; RLIM_INFINITY (= -1) keeps the floor at zero.
        // (rsp cannot be a memory base for these helpers — hop via r11.)
        self.asm.mov_reg_reg(Reg::R11, Reg::Rsp);
        self.asm.load_ptr(Reg::R10, Reg::R11, 0);
        self.asm.cmp_reg_imm8(Reg::R10, -1);
        self.asm.jcc_label(Condition::Equal, done);
        // floor = rsp + 16 (undo the buffer) - rlim_cur + margin.
        self.asm.mov_reg_reg(Reg::R8, Reg::Rsp);
        self.asm.add_reg_imm32(Reg::R8, 16);
        self.asm.sub_reg_reg(Reg::R8, Reg::R10);
        self.asm.add_reg_imm32(Reg::R8, STACK_FLOOR_MARGIN);
        // A limit larger than the address itself would wrap below zero;
        // treat that like unlimited.
        self.asm.test_reg_reg(Reg::R8, Reg::R8);
        self.asm.jcc_label(Condition::Less, done);
        if self.gc_generational {
            let o = gc_codegen::production::thread_offsets();
            self.asm.store_local_mutator_word(o.floor, Reg::R8);
        } else {
            self.asm.mov_data_addr(Reg::R10, self.stack_floor);
            self.asm.store_ptr(Reg::R10, 0, Reg::R8);
        }
        self.asm.bind_text_label(done);
        self.asm.add_reg_imm32(Reg::Rsp, 16);
    }

    /// Save every general-purpose register the codegen might have a
    /// live value in in a fixed `rbp`-relative save area -- strictly
    /// more conservative than a Linux `syscall`, which only clobbers
    /// `rax`/`rcx`/`r11` -- so a Win64 shim is free to clobber any of
    /// them internally, and pairs with `emit_win_shim_epilogue`.
    ///
    /// Deliberately does **not** assume anything about the incoming
    /// `rsp` alignment: the ELF/Linux codegen this backend reuses was
    /// never written to maintain the Win64 "16-byte aligned
    /// immediately before every `call`" invariant (Linux `syscall`
    /// has no such requirement), so a shim reached from inside a
    /// deeply-nested call chain (closures passed to `.map`/
    /// `foldLeft`, GC allocation paths, ...) can see `rsp` at any
    /// parity. This save area is addressed purely via `rbp` (an
    /// invariant reference point, set once and never adjusted here),
    /// so it doesn't care what `rsp` becomes; the subsequent `and rsp,
    /// -16` in `emit_win_shim_align_stack` then forces correct
    /// alignment before the shim's own `call [rip+iat]` regardless of
    /// how it was entered. Caller must have already done `push rbp;
    /// mov rbp, rsp`.
    pub(crate) fn emit_win_shim_save_registers(&mut self) {
        self.asm
            .sub_reg_imm32(Reg::Rsp, Self::WIN_SHIM_SAVE_AREA_SIZE);
        self.asm.store_rbp_slot(8, Reg::Rbx);
        self.asm.store_rbp_slot(16, Reg::Rcx);
        self.asm.store_rbp_slot(24, Reg::Rdx);
        self.asm.store_rbp_slot(32, Reg::Rsi);
        self.asm.store_rbp_slot(40, Reg::Rdi);
        self.asm.store_rbp_slot(48, Reg::R8);
        self.asm.store_rbp_slot(56, Reg::R9);
        self.asm.store_rbp_slot(64, Reg::R10);
        self.asm.store_rbp_slot(72, Reg::R11);
    }

    /// 9 saved registers * 8 bytes, rounded up to a 16-byte multiple.
    const WIN_SHIM_SAVE_AREA_SIZE: i32 = 80;

    /// Forces 16-byte `rsp` alignment regardless of how the shim was
    /// entered (`and rsp, -16` rounds down unconditionally, discarding
    /// at most 15 bytes of headroom that already belongs to nothing),
    /// then reserves `extra_bytes` more (must itself be a multiple of
    /// 16 to preserve alignment) for the call's shadow space and any
    /// stack arguments. Must run after `emit_win_shim_save_registers`
    /// (which needs the *unaligned* `rsp` to still be usable via
    /// `rbp`-relative addressing, unaffected either way) and before
    /// the shim's `call_import`.
    pub(crate) fn emit_win_shim_align_stack(&mut self, extra_bytes: i32) {
        self.asm.and_reg_imm32(Reg::Rsp, -16);
        self.asm.sub_reg_imm32(Reg::Rsp, extra_bytes);
    }

    /// Restores every register `emit_win_shim_save_registers` saved
    /// (via `rbp`-relative loads, so this doesn't care what `rsp` was
    /// left at by the shim body), then unwinds the whole frame in one
    /// step (`mov rsp, rbp` undoes every `sub`/`and` since the
    /// prologue) and returns. `rax` is left untouched -- callers set
    /// it to the shim's return value before calling this.
    pub(crate) fn emit_win_shim_epilogue(&mut self) {
        self.emit_win_shim_restore_registers();
        self.asm.leave();
        self.asm.ret();
    }

    pub(crate) fn emit_win_shim_restore_registers(&mut self) {
        self.asm.load_rbp_slot(Reg::R11, 72);
        self.asm.load_rbp_slot(Reg::R10, 64);
        self.asm.load_rbp_slot(Reg::R9, 56);
        self.asm.load_rbp_slot(Reg::R8, 48);
        self.asm.load_rbp_slot(Reg::Rdi, 40);
        self.asm.load_rbp_slot(Reg::Rsi, 32);
        self.asm.load_rbp_slot(Reg::Rdx, 24);
        self.asm.load_rbp_slot(Reg::Rcx, 16);
        self.asm.load_rbp_slot(Reg::Rbx, 8);
    }

    /// Startup shim: caches `GetStdHandle(STD_OUTPUT_HANDLE)` and
    /// `GetStdHandle(STD_ERROR_HANDLE)` into `.data` so `__win_write`
    /// never has to call `GetStdHandle` itself. Called once, before
    /// any code that could print or allocate.
    fn emit_win_init_runtime(&mut self) {
        const STD_INPUT_HANDLE: u64 = (-10i64) as u64;
        const STD_OUTPUT_HANDLE: u64 = (-11i64) as u64;
        const STD_ERROR_HANDLE: u64 = (-12i64) as u64;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_init);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x20); // shadow space only

        self.asm.mov_imm64(Reg::Rcx, STD_OUTPUT_HANDLE);
        self.asm.call_import(ImportSymbol::GetStdHandle);
        self.asm.mov_data_addr(Reg::R10, windows.stdout_handle);
        self.asm.store_ptr(Reg::R10, 0, Reg::Rax);

        self.asm.mov_imm64(Reg::Rcx, STD_ERROR_HANDLE);
        self.asm.call_import(ImportSymbol::GetStdHandle);
        self.asm.mov_data_addr(Reg::R10, windows.stderr_handle);
        self.asm.store_ptr(Reg::R10, 0, Reg::Rax);

        // Slice 3 addition: cache stdin too, so `win_read` never
        // has to call `GetStdHandle` itself.
        self.asm.mov_imm64(Reg::Rcx, STD_INPUT_HANDLE);
        self.asm.call_import(ImportSymbol::GetStdHandle);
        self.asm.mov_data_addr(Reg::R10, windows.stdin_handle);
        self.asm.store_ptr(Reg::R10, 0, Reg::Rax);

        self.emit_find_consoles();
        self.emit_win_shim_epilogue();
    }

    /// `write(fd, buf, len)`-shaped shim wrapping `WriteFile`. Input:
    /// rdi=fd (1 or 2, selecting the cached stdout/stderr handle from
    /// `win_init`), rsi=buf, rdx=len -- the same three registers every
    /// existing Linux `write` syscall call site already stages.
    /// Output: rax=bytes written, or -1 on failure.
    fn emit_win_write_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_write);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.emit_win_output_handle();
        self.emit_console_write();

        // r8 = len (original rdx) captured before rdx is overwritten
        // with the buffer pointer below.
        self.asm.mov_reg_reg(Reg::R8, Reg::Rdx);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi);
        self.emit_win_io_count(ImportSymbol::WriteFile);
        self.emit_win_shim_epilogue();

        self.asm.bind_text_label(windows.win_output_file_type);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_output_handle();
        self.emit_win_shim_align_stack(32);
        self.asm.call_import(ImportSymbol::GetFileType);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.emit_win_shim_epilogue();
    }

    /// rcx = the handle to write to for the descriptor in rdi: 1 and 2 stand
    /// for the cached standard handles, anything else is a handle already
    /// (the system's are multiples of four).
    fn emit_win_output_handle(&mut self) {
        let windows = self.windows_runtime();
        let use_stderr = self.asm.create_text_label();
        let handle_loaded = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.cmp_reg_imm8(Reg::Rdi, 2);
        self.asm.jcc_label(Condition::Equal, use_stderr);
        self.asm.jcc_label(Condition::Above, handle_loaded);
        self.asm.mov_data_addr(Reg::R10, windows.stdout_handle);
        self.asm.load_ptr(Reg::Rcx, Reg::R10, 0);
        self.asm.jmp_label(handle_loaded);
        self.asm.bind_text_label(use_stderr);
        self.asm.mov_data_addr(Reg::R10, windows.stderr_handle);
        self.asm.load_ptr(Reg::Rcx, Reg::R10, 0);
        self.asm.bind_text_label(handle_loaded);
    }

    /// Synchronous ReadFile/WriteFile: reserve the fifth argument and the
    /// DWORD result in this call's frame. rcx/rdx/r8 hold handle/buffer/len.
    fn emit_win_io_count(&mut self, api: ImportSymbol) {
        const RESULT: i32 = 40;
        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.emit_win_shim_align_stack(48);
        self.asm.lea(Reg::R9, Reg::Rsp, RESULT);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr(Reg::Rsp, 32, Reg::Rax);
        self.asm.call_import(api);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.load_u32_ptr(Reg::Rax, Reg::Rsp, RESULT);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.bind_text_label(done);
    }

    /// `mmap`-shaped shim wrapping `VirtualAlloc`. Input: rsi=len
    /// (every existing Linux `mmap` staging site sets rdi/rdx/r10/r8/r9
    /// too, for the syscall's addr/prot/flags/fd/offset arguments --
    /// this shim ignores all of them and always requests a fresh
    /// read-write anonymous mapping). Output: rax=base pointer, or -1
    /// on failure -- `VirtualAlloc` itself returns 0 on failure, which
    /// this shim converts to -1 so every existing `cmp rax,0; jge ok`
    /// Linux-mmap-errno-style call site keeps working unmodified.
    fn emit_win_mmap_runtime(&mut self) {
        const MEM_COMMIT_RESERVE: u64 = 0x1000 | 0x2000;
        const PAGE_READWRITE: u64 = 0x04;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_mmap);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x20); // shadow space only

        self.asm.mov_imm64(Reg::Rcx, 0); // lpAddress = NULL
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi); // dwSize
        self.asm.mov_imm64(Reg::R8, MEM_COMMIT_RESERVE);
        self.asm.mov_imm64(Reg::R9, PAGE_READWRITE);
        self.asm.call_import(ImportSymbol::VirtualAlloc);

        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::NotEqual, done);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.bind_text_label(done);

        self.emit_win_shim_epilogue();
    }

    /// `munmap(address)`-shaped shim wrapping `VirtualFree`, for a mapping
    /// `VirtualAlloc` made. Input: rdi=address. Output: rax=0 or -1.
    fn emit_win_unmap_runtime(&mut self) {
        const MEM_RELEASE: u64 = 0x8000;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_unmap);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x20);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.mov_imm64(Reg::Rdx, 0);
        self.asm.mov_imm64(Reg::R8, MEM_RELEASE);
        self.asm.call_import(ImportSymbol::VirtualFree);
        self.emit_win_normalize_bool_result();
        self.emit_win_shim_epilogue();
    }

    /// `exit(code)`-shaped shim wrapping `ExitProcess`. Input: rdi=code.
    /// Never returns, so unlike the other shims there is nothing to
    /// restore; a trailing `ud2` is a defensive trap that should never
    /// execute (mirrors the ELF backend's own exit call sites, which
    /// also never expect control to fall through). Still forces
    /// alignment via `and rsp, -16` for the same reason the other
    /// shims do -- it can be reached from anywhere.
    fn emit_win_exit_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_exit);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.asm.and_reg_imm32(Reg::Rsp, -16);
        self.asm.sub_reg_imm32(Reg::Rsp, 0x20);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.call_import(ImportSymbol::ExitProcess);
        self.asm.ud2();
    }

    /// `Sleep(dwMilliseconds)`-shaped shim. Input: rdi=millis. Unlike
    /// Linux's `nanosleep(const struct timespec*, ...)`, `Sleep` takes
    /// the duration directly in milliseconds -- no seconds/nanos split
    /// needed. Output: none (`Sleep` returns `void`); rax is left
    /// however `Sleep` happened to leave it, which is fine since
    /// `compile_sleep` always yields `NativeValue::Unit` and never
    /// reads rax afterward.
    fn emit_win_sleep_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_sleep);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        // ecx = dwMilliseconds. `emit_win_shim_save_registers` only
        // *copies* rdi into the save area, so the register itself
        // still holds the caller's millis value here.
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::Sleep);

        self.emit_win_shim_epilogue();
    }

    // ---- Slice 3 additions (directory listing / stdin) below ----

    /// Convert the time to local time and take the difference. The zone and
    /// its daylight saving rules for that year come from the system. A year
    /// Windows cannot represent counts as UTC.
    fn emit_win_zone_offset_runtime(&mut self) {
        const TICKS: i32 = 32;
        const LOCAL_TICKS: i32 = 40;
        const SYSTEM_TIME: i32 = 48;
        const LOCAL_TIME: i32 = 64;
        const ZONE: i32 = 80; // TIME_ZONE_INFORMATION, 172 bytes
        let windows = self.windows_runtime();
        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(windows.win_zone_offset);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x100);

        self.asm.mov_imm64(Reg::Rax, 10_000); // ms -> 100ns ticks
        self.asm.imul_reg_reg(Reg::Rdi, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, FILETIME_UNIX_EPOCH_DIFF_100NS);
        self.asm.add_reg_reg(Reg::Rdi, Reg::Rax);
        self.asm.store_ptr(Reg::Rsp, TICKS, Reg::Rdi);

        self.asm.lea(Reg::Rcx, Reg::Rsp, TICKS);
        self.asm.lea(Reg::Rdx, Reg::Rsp, SYSTEM_TIME);
        self.asm.call_import(ImportSymbol::FileTimeToSystemTime);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);

        // The rules differ from year to year. The year comes first in a
        // SYSTEMTIME, in 16 bits.
        self.asm.load_ptr(Reg::Rcx, Reg::Rsp, SYSTEM_TIME);
        self.asm.and_reg_imm32(Reg::Rcx, 0xffff);
        self.asm.xor_reg_reg(Reg::Rdx, Reg::Rdx); // the current zone
        self.asm.lea(Reg::R8, Reg::Rsp, ZONE);
        self.asm
            .call_import(ImportSymbol::GetTimeZoneInformationForYear);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);

        self.asm.lea(Reg::Rcx, Reg::Rsp, ZONE);
        self.asm.lea(Reg::Rdx, Reg::Rsp, SYSTEM_TIME);
        self.asm.lea(Reg::R8, Reg::Rsp, LOCAL_TIME);
        self.asm
            .call_import(ImportSymbol::SystemTimeToTzSpecificLocalTime);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);

        self.asm.lea(Reg::Rcx, Reg::Rsp, LOCAL_TIME);
        self.asm.lea(Reg::Rdx, Reg::Rsp, LOCAL_TICKS);
        self.asm.call_import(ImportSymbol::SystemTimeToFileTime);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);

        self.asm.load_ptr(Reg::Rax, Reg::Rsp, LOCAL_TICKS);
        self.asm.load_ptr(Reg::Rcx, Reg::Rsp, TICKS);
        self.asm.sub_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.cqo();
        self.asm.mov_imm64(Reg::Rbx, 10_000);
        self.asm.idiv_reg(Reg::Rbx);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.xor_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// Wall-clock shim wrapping `GetSystemTimeAsFileTime`, converting
    /// its FILETIME (100ns ticks since 1601-01-01 UTC) output to the
    /// same "milliseconds since the UNIX epoch" value the Linux
    /// path (`clock_gettime(CLOCK_REALTIME, ..)`) produces.
    /// `116_444_736_000_000_000` is the fixed, well-known number of
    /// 100ns ticks between 1601-01-01 and 1970-01-01 (the FILETIME /
    /// UNIX epoch offset). Output: rax = unix epoch millis
    /// (`NativeValue::Int`) -- the whole conversion happens inside the
    /// shim, so the call site just needs `call_label` then treat rax
    /// as the result, exactly like the Linux path leaves its computed
    /// value in rax.
    fn emit_win_time_now_millis_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_time_now_millis);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x30); // shadow + private output

        self.asm.lea(Reg::Rcx, Reg::Rsp, 32);
        self.asm.call_import(ImportSymbol::GetSystemTimeAsFileTime);

        // The FILETIME struct's two DWORDs (dwLowDateTime then
        // dwHighDateTime) sit contiguously on the stack,
        // which on this little-endian target is exactly the bytes of
        // the 64-bit tick count -- one plain qword load.
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 32);
        self.asm.mov_imm64(Reg::Rcx, FILETIME_UNIX_EPOCH_DIFF_100NS);
        self.asm.sub_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.cqo();
        self.asm.mov_imm64(Reg::Rbx, 10_000); // 100ns ticks -> ms
        self.asm.idiv_reg(Reg::Rbx);

        self.emit_win_shim_epilogue();
    }

    /// `QueryPerformanceCounter`-wrapping shim: reads the current raw
    /// tick count of Windows' monotonic high-resolution counter into
    /// rax. Paired with `emit_win_qpf_runtime` (and
    /// `emit_win_elapsed_millis_qpc`) to turn a `start`/`end` pair of
    /// these raw counts into elapsed milliseconds, mirroring how the
    /// Linux `stopwatch` path snapshots `CLOCK_MONOTONIC` twice via
    /// `emit_clock_gettime`.
    fn emit_win_qpc_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_qpc);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x30); // shadow + private output

        self.asm.lea(Reg::Rcx, Reg::Rsp, 32);
        self.asm.call_import(ImportSymbol::QueryPerformanceCounter);

        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 32);

        self.emit_win_shim_epilogue();
    }

    /// `QueryPerformanceFrequency`-wrapping shim: reads the counter's
    /// fixed ticks-per-second denominator into rax. This value is
    /// constant for the life of the process, but this shim is
    /// re-queried on every `stopwatch` call rather than cached at
    /// startup -- correctness over a negligible extra import call.
    fn emit_win_qpf_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_qpf);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x30); // shadow + private output

        self.asm.lea(Reg::Rcx, Reg::Rsp, 32);
        self.asm
            .call_import(ImportSymbol::QueryPerformanceFrequency);

        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 32);

        self.emit_win_shim_epilogue();
    }

    /// Adapt the native Win64 clock to the direct emitter's register/stack
    /// convention. Every scratch and result slot belongs to this call's stack.
    fn emit_win_monotonic_ns_runtime(&mut self) {
        let leaf = self.asm.create_text_label();
        let ok = self.asm.create_text_label();
        self.asm
            .bind_text_label(self.windows_runtime().win_monotonic_ns);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x30); // shadow + private output
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rsp);
        self.asm.add_reg_imm32(Reg::Rcx, 32);
        self.asm.call_label(leaf);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, ok);
        // The collector's clock: a worker can reach it, so stay raw.
        let text = b"GC monotonic clock failed\n";
        let label = self.asm.data_label_with_bytes(text);
        self.emit_write_data_raw(self.platform.stderr_fd(), label, text.len());
        self.emit_exit_code(1);
        self.asm.bind_text_label(ok);
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 32);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(leaf);
        gc_codegen::windows::emit_monotonic_ns(self);
    }

    // ---- Slice 2 (directory operations) shims ----

    /// Shared BOOL-result normalizer for the Win32 "BOOL WINAPI
    /// Foo(...)"-shaped imports used by the directory shims
    /// (`CreateDirectoryA`, `RemoveDirectoryA`, `MoveFileExA`,
    /// `CopyFileA`): translates a 0-on-failure/nonzero-on-success
    /// `rax` (as left by the immediately preceding `call_import`)
    /// into this backend's Linux "-errno on failure, >=0 on success"
    /// convention, so every existing
    /// `emit_runtime_error_if_rax_negative[_except_errno]` call site
    /// keeps working unmodified on both targets. On failure, calls
    /// `GetLastError()` (reusing the caller's already-reserved 0x20
    /// shadow space -- every one of this slice's WinAPI calls has
    /// <=4 register arguments, so `emit_win_shim_align_stack(0x20)`
    /// always leaves enough room) and maps `ERROR_FILE_NOT_FOUND`(2)/
    /// `ERROR_PATH_NOT_FOUND`(3) to `-errno_no_entry()`,
    /// `ERROR_ALREADY_EXISTS`(183)/`ERROR_FILE_EXISTS`(80) to
    /// `-errno_exists()`, and anything else to -1. Must run with
    /// `rsp` still at the position `emit_win_shim_align_stack` left
    /// it (i.e. immediately after the primal `call_import`, before
    /// `emit_win_shim_epilogue`).
    fn emit_win_normalize_bool_result(&mut self) {
        const ERROR_FILE_NOT_FOUND: i32 = 2;
        const ERROR_PATH_NOT_FOUND: i32 = 3;
        const ERROR_ALREADY_EXISTS: i32 = 183;
        const ERROR_FILE_EXISTS: i32 = 80;
        let ok = self.asm.create_text_label();
        let no_entry = self.asm.create_text_label();
        let exists = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::NotEqual, ok);
        self.asm.call_import(ImportSymbol::GetLastError);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_FILE_NOT_FOUND);
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_PATH_NOT_FOUND);
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_ALREADY_EXISTS);
        self.asm.jcc_label(Condition::Equal, exists);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_FILE_EXISTS);
        self.asm.jcc_label(Condition::Equal, exists);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(no_entry);
        self.asm
            .mov_imm64(Reg::Rax, self.platform.errno_no_entry() as i64 as u64);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(exists);
        self.asm
            .mov_imm64(Reg::Rax, self.platform.errno_exists() as i64 as u64);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(ok);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.bind_text_label(done);
    }

    /// `mkdir(path, mode)`-shaped shim wrapping
    /// `CreateDirectoryA(path, NULL)`. See `WindowsRuntime::win_mkdir`
    /// for the register contract.
    fn emit_win_mkdir_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_mkdir);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpPathName
        self.asm.mov_imm64(Reg::Rdx, 0); // lpSecurityAttributes = NULL
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::CreateDirectoryA);
        self.emit_win_normalize_bool_result();
        self.emit_win_shim_epilogue();
    }

    /// `rmdir(path)`-shaped shim wrapping `RemoveDirectoryA`. See
    /// `WindowsRuntime::win_rmdir` for the register contract.
    fn emit_win_rmdir_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_rmdir);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpPathName
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::RemoveDirectoryA);
        self.emit_win_normalize_bool_result();
        self.emit_win_shim_epilogue();
    }

    /// `rename(src, dst)`-shaped shim wrapping `MoveFileExA` with
    /// `MOVEFILE_REPLACE_EXISTING` (matching the Linux `rename(2)`
    /// syscall's own overwrite-destination semantics that
    /// `emit_dir_move_labels`'s callers already assume). See
    /// `WindowsRuntime::win_move` for the register contract.
    fn emit_win_move_runtime(&mut self) {
        const MOVEFILE_REPLACE_EXISTING: u64 = 0x1;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_move);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpExistingFileName
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi); // lpNewFileName
        self.asm.mov_imm64(Reg::R8, MOVEFILE_REPLACE_EXISTING);
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::MoveFileExA);
        self.emit_win_normalize_bool_result();
        self.emit_win_shim_epilogue();
    }

    /// Whole-file-copy shim wrapping `CopyFileA(src, dst,
    /// bFailIfExists=FALSE)`, replacing the entire Linux
    /// open/sendfile-loop/close sequence
    /// `emit_file_copy_path_labels` otherwise uses. See
    /// `WindowsRuntime::win_copy_file` for the register contract.
    fn emit_win_copy_file_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_copy_file);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpExistingFileName
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi); // lpNewFileName
        self.asm.mov_imm64(Reg::R8, 0); // bFailIfExists = FALSE
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::CopyFileA);
        self.emit_win_normalize_bool_result();
        self.emit_win_shim_epilogue();
    }

    /// `getcwd(buf, cap)`-shaped shim wrapping
    /// `GetCurrentDirectoryA`. See `WindowsRuntime::win_getcwd` for
    /// the register contract and the len-incl-NUL ABI-absorption
    /// rationale.
    fn emit_win_getcwd_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_getcwd);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        // rdi=lpBuffer, rsi=nBufferLength (both Win64 non-volatile,
        // so still valid read directly after `call_import` too, but
        // staged into the WinAPI argument registers up front here).
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rsi); // nBufferLength
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rdi); // lpBuffer
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::GetCurrentDirectoryA);

        let fail = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, fail);
        // GetCurrentDirectoryA returns length **excl.** NUL;
        // absorb the delta from the reused Linux `Getcwd` syscall's
        // "len incl. NUL" convention here so `emit_dir_current`'s
        // existing `dec_reg(Rax)` call site needs zero changes.
        self.asm.inc_reg(Reg::Rax);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(fail);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// `GetTempPathA`-shaped shim. See
    /// `WindowsRuntime::win_get_temp_path` for the register contract
    /// and the trailing-backslash-stripping rationale (design doc
    /// Risk 5: parity with the Linux `Dir#temp`/`"/tmp"`
    /// no-trailing-separator convention).
    fn emit_win_get_temp_path_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_get_temp_path);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        // rdi=lpBuffer, rsi=nBufferLength.
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rdi); // lpBuffer
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rsi); // nBufferLength
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::GetTempPathA);

        let fail = self.asm.create_text_label();
        let not_backslash = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, fail);
        // rdi is Win64 non-volatile, so it's still the original
        // lpBuffer pointer here. rax = length excl. NUL; check
        // buffer[rax-1] for the trailing '\' GetTempPathA always
        // appends on success and drop it from the returned length if
        // present.
        self.asm.mov_reg_reg(Reg::R8, Reg::Rax);
        self.asm.dec_reg(Reg::R8);
        self.asm.movzx_byte_indexed(Reg::R9, Reg::Rdi, Reg::R8);
        self.asm.cmp_reg_imm8(Reg::R9, b'\\' as i8);
        self.asm.jcc_label(Condition::NotEqual, not_backslash);
        self.asm.dec_reg(Reg::Rax);
        self.asm.bind_text_label(not_backslash);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(fail);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// `GetFileAttributesA`-shaped shim. See
    /// `WindowsRuntime::win_get_file_attributes` for the full
    /// register contract, including the `INVALID_FILE_ATTRIBUTES`
    /// zero-extension trap this shim exists to absorb.
    fn emit_win_get_file_attributes_runtime(&mut self) {
        const ERROR_FILE_NOT_FOUND: i32 = 2;
        const ERROR_PATH_NOT_FOUND: i32 = 3;
        const INVALID_FILE_ATTRIBUTES: u64 = 0xFFFF_FFFF;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_get_file_attributes);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpFileName
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::GetFileAttributesA);

        // rax = zero-extended DWORD result. Compare against a
        // register holding the zero-extended sentinel (not a
        // sign-extending `cmp_reg_imm32`, which would compare against
        // 0xFFFFFFFF_FFFFFFFF and never match).
        let invalid = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.mov_imm64(Reg::R10, INVALID_FILE_ATTRIBUTES);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::R10);
        self.asm.jcc_label(Condition::Equal, invalid);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(invalid);
        self.asm.call_import(ImportSymbol::GetLastError);
        let no_entry = self.asm.create_text_label();
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_FILE_NOT_FOUND);
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_PATH_NOT_FOUND);
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(no_entry);
        self.asm
            .mov_imm64(Reg::Rax, self.platform.errno_no_entry() as i64 as u64);
        self.asm.bind_text_label(done);

        self.emit_win_shim_epilogue();
    }

    /// `FindFirstFileA(lpFileName, lpFindFileData)`-shaped shim. Input:
    /// rdi=pointer to a NUL-terminated ANSI search pattern (a path with
    /// `\*` appended, staged by `emit_win_dir_search_pattern_buffer`),
    /// rsi=pointer to a `WIN32_FIND_DATAA` scratch buffer that receives
    /// the first matching entry as a side effect. Output: rax=handle on
    /// success. On failure (`INVALID_HANDLE_VALUE`, all-ones), this
    /// shim calls `GetLastError` and normalizes to the Linux `-errno`
    /// convention so the existing `emit_runtime_error_if_rax_negative`
    /// call site at the `Dir#list`/`Dir#listFull` call site needs no
    /// changes: `ERROR_FILE_NOT_FOUND`(2)/`ERROR_PATH_NOT_FOUND`(3) ->
    /// -2 (matches Linux `ENOENT`), anything else -> -1.
    fn emit_win_find_first_file_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_find_first_file);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi);
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::FindFirstFileA);

        let done = self.asm.create_text_label();
        let no_entry = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, -1);
        self.asm.jcc_label(Condition::NotEqual, done);
        self.asm.call_import(ImportSymbol::GetLastError);
        self.asm.cmp_reg_imm32(Reg::Rax, 2); // ERROR_FILE_NOT_FOUND
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.cmp_reg_imm32(Reg::Rax, 3); // ERROR_PATH_NOT_FOUND
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(no_entry);
        self.asm.mov_imm64(Reg::Rax, (-2i64) as u64);
        self.asm.bind_text_label(done);

        self.emit_win_shim_epilogue();
    }

    /// `FindNextFileA(hFindFile, lpFindFileData)`-shaped shim. Input:
    /// rdi=handle, rsi=`WIN32_FIND_DATAA*` (overwritten with the next
    /// matching entry as a side effect). Output: rax=BOOL, straight
    /// from `FindNextFileA`'s own zero-extended 32-bit return -- 0
    /// means enumeration is finished (whether because there are no
    /// more files or because of a genuine I/O error; this shim does
    /// not distinguish the two, matching the "loop until 0" contract
    /// the Linux `getdents64` loop also follows), nonzero means
    /// `lpFindFileData` holds a fresh entry.
    fn emit_win_find_next_file_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_find_next_file);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi);
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::FindNextFileA);

        self.emit_win_shim_epilogue();
    }

    /// `FindClose(hFindFile)`-shaped shim. Input: rdi=handle. Return
    /// value ignored, mirroring the Linux path's unchecked `close` on
    /// the directory fd at the end of `Dir#list`/`Dir#listFull`.
    fn emit_win_find_close_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_find_close);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::FindClose);

        self.emit_win_shim_epilogue();
    }

    /// 0-arg shim wrapping `GetCommandLineA`. Output: rax=pointer to
    /// the process's single ANSI command-line string (owned by the
    /// PEB, never freed).
    fn emit_win_get_command_line_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_get_command_line);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x20); // shadow space only, 0 args
        self.asm.call_import(ImportSymbol::GetCommandLineA);
        self.emit_win_shim_epilogue();
    }

    /// 0-arg shim wrapping `GetEnvironmentStringsA`. Output:
    /// rax=pointer to a flat block of `"KEY=VALUE\0"` entries,
    /// terminated by one extra NUL after the last entry's own NUL
    /// (never freed -- see `WindowsRuntime::env_pointer_array`'s doc
    /// comment).
    fn emit_win_get_environment_strings_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm
            .bind_text_label(windows.win_get_environment_strings);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(0x20); // shadow space only, 0 args
        self.asm.call_import(ImportSymbol::GetEnvironmentStringsA);
        self.emit_win_shim_epilogue();
    }

    /// `GetEnvironmentVariableA(lpName, lpBuffer, nSize)`-shaped shim.
    /// Input: rdi=lpName (NUL-terminated ANSI key), rsi=lpBuffer,
    /// rdx=nSize (DWORD capacity incl. NUL room). Output: rax=value
    /// length **excl.** NUL on success, -2 if the variable does not
    /// exist (`GetLastError() == ERROR_ENVVAR_NOT_FOUND`), or -1 for
    /// any other failure.
    ///
    /// A 0 return from `GetEnvironmentVariableA` is ambiguous between
    /// "not found" and "found, but the value is the empty string" --
    /// disambiguated here via `GetLastError`, matching the same
    /// pattern `emit_win_get_file_attributes_runtime` uses for
    /// `INVALID_FILE_ATTRIBUTES`. A nonzero return that is `>=` the
    /// `nSize` that was passed in means the buffer was too small:
    /// `GetEnvironmentVariableA` reports that case by returning the
    /// *required* size (incl. NUL), which is always `>=` an
    /// insufficient `nSize`, whereas a successful copy always writes
    /// strictly fewer chars (excl. NUL) than `nSize`. `nSize` is
    /// stashed in the Win64 non-volatile `rbx` across the call (`rdi`/
    /// `rsi` also survive unclobbered, but `rdx` -- where `nSize`
    /// started -- is volatile and gets overwritten by the call).
    ///
    /// Exists so `Environment#get`/`Environment#exists`/`Dir#home` can
    /// let the OS resolve the lookup directly instead of walking the
    /// emulated `environment_base` envp array by hand: real Windows
    /// env-var names are case-insensitive (e.g. the block stores
    /// `Path=`, not `PATH=`), but that scan compares keys byte-for-
    /// byte, so `Environment#get("PATH")` silently failed to find a
    /// variable that plainly exists. `Environment#vars` (full
    /// enumeration, where case doesn't matter) is unaffected and still
    /// uses the scan.
    fn emit_win_get_env_var_runtime(&mut self) {
        const ERROR_ENVVAR_NOT_FOUND: i32 = 203;
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_get_env_var);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        // rdi=lpName, rsi=lpBuffer, rdx=nSize. Stash nSize in `rbx`
        // (Win64 non-volatile, so it survives the call below) before
        // shuffling registers into the WinAPI argument order.
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rdx); // nSize (kept for the too-small check)
        self.asm.mov_reg_reg(Reg::R8, Reg::Rdx); // nSize
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi); // lpBuffer
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpName
        self.emit_win_shim_align_stack(0x20); // shadow space only
        self.asm.call_import(ImportSymbol::GetEnvironmentVariableA);

        let zero_result = self.asm.create_text_label();
        let too_small = self.asm.create_text_label();
        let not_found = self.asm.create_text_label();
        let done = self.asm.create_text_label();

        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, zero_result);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rbx);
        self.asm.jcc_label(Condition::GreaterEqual, too_small);
        self.asm.jmp_label(done); // success; rax = value length excl. NUL

        self.asm.bind_text_label(zero_result);
        self.asm.call_import(ImportSymbol::GetLastError);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_ENVVAR_NOT_FOUND);
        self.asm.jcc_label(Condition::Equal, not_found);
        // 0 without ERROR_ENVVAR_NOT_FOUND: an empty-valued variable
        // (e.g. `FOO=`) -- success, length 0.
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(not_found);
        self.asm.mov_imm64(Reg::Rax, (-2i64) as u64);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(too_small);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);

        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// `open(path, flags, mode)`-shaped shim wrapping `CreateFileA`.
    /// Input: rdi=path (LPCSTR), rsi=disposition selector
    /// (0=read,1=write-truncate,2=write-append -- see
    /// `TargetPlatform::open_read_flags`/`open_write_flags`'s Windows
    /// constants), rdx=mode (ignored -- Windows has no POSIX mode
    /// bits). Output: rax=HANDLE, or `INVALID_HANDLE_VALUE` (already
    /// -1 as a 64-bit value) on failure -- satisfies the "negative =
    /// error" convention every `emit_runtime_error_if_rax_negative`
    /// call site already expects, with no extra normalization needed.
    ///
    /// Disposition mapping (design doc B.1): read=`GENERIC_READ`+
    /// `OPEN_EXISTING`; write-truncate=`GENERIC_WRITE`+
    /// `CREATE_ALWAYS`; write-append=`FILE_APPEND_DATA`+`OPEN_ALWAYS`
    /// (granting only `FILE_APPEND_DATA`, not `GENERIC_WRITE`, makes
    /// NTFS auto-position every write at EOF, mirroring Linux
    /// `O_APPEND`).
    fn emit_win_create_file_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_create_file);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        // Park the inputs before the register shuffle below: rdi=path,
        // rsi=selector.
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rdi); // path
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rsi); // selector

        let is_write_truncate = self.asm.create_text_label();
        let is_write_append = self.asm.create_text_label();
        let access_selected = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rbx, 1);
        self.asm.jcc_label(Condition::Equal, is_write_truncate);
        self.asm.cmp_reg_imm8(Reg::Rbx, 2);
        self.asm.jcc_label(Condition::Equal, is_write_append);
        // selector == 0 (read)
        self.asm.mov_imm64(Reg::Rdx, 0x8000_0000); // GENERIC_READ
        self.asm.mov_imm64(Reg::R10, 3); // OPEN_EXISTING
        self.asm.jmp_label(access_selected);
        self.asm.bind_text_label(is_write_truncate);
        self.asm.mov_imm64(Reg::Rdx, 0x4000_0000); // GENERIC_WRITE
        self.asm.mov_imm64(Reg::R10, 2); // CREATE_ALWAYS
        self.asm.jmp_label(access_selected);
        self.asm.bind_text_label(is_write_append);
        self.asm.mov_imm64(Reg::Rdx, 0x0000_0004); // FILE_APPEND_DATA
        self.asm.mov_imm64(Reg::R10, 4); // OPEN_ALWAYS
        self.asm.bind_text_label(access_selected);

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax); // lpFileName
        // dwShareMode = FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE:
        // as elsewhere, a file can be deleted or renamed while it is open, say
        // by a thread that is about to close it.
        self.asm.mov_imm64(Reg::R8, 0x1 | 0x2 | 0x4);
        self.asm.mov_imm64(Reg::R9, 0); // lpSecurityAttributes = NULL

        // Shadow space (0x20) + 3 stack args (dwCreationDisposition,
        // dwFlagsAndAttributes, hTemplateFile; 0x18) rounded up to a
        // 16-byte multiple.
        self.emit_win_shim_align_stack(0x40);
        self.asm.store_ptr(Reg::Rsp, 0x20, Reg::R10); // dwCreationDisposition
        self.asm.mov_imm64(Reg::Rax, 0x80); // FILE_ATTRIBUTE_NORMAL
        self.asm.store_ptr(Reg::Rsp, 0x28, Reg::Rax); // dwFlagsAndAttributes
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr(Reg::Rsp, 0x30, Reg::Rax); // hTemplateFile = NULL
        self.asm.call_import(ImportSymbol::CreateFileA);

        self.emit_win_shim_epilogue();
    }

    /// `read(fd, buf, cap)`-shaped shim wrapping `ReadFile`, the twin
    /// of `win_write`. Input: rdi=HANDLE, or 0 for standard input, rsi=buf,
    /// rdx=cap. Output: rax=bytes read, 0 at the end, -1 on failure.
    fn emit_win_read_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_read);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        let file = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.test_reg_reg(Reg::Rdi, Reg::Rdi);
        self.asm.jcc_label(Condition::NotEqual, file);
        self.asm.mov_data_addr(Reg::Rcx, windows.stdin_handle);
        self.asm.load_ptr(Reg::Rcx, Reg::Rcx, 0);
        self.emit_console_read();
        self.asm.bind_text_label(file);
        // r8 = cap (original rdx), captured before rdx is overwritten
        // with the buffer pointer below.
        self.asm.mov_reg_reg(Reg::R8, Reg::Rdx);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi); // lpBuffer
        self.emit_win_io_count(ImportSymbol::ReadFile);
        // A pipe whose writers are gone is at its end, not broken.
        const ERROR_BROKEN_PIPE: i32 = 109;
        let done = self.asm.create_text_label();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::GreaterEqual, done);
        self.asm.call_import(ImportSymbol::GetLastError);
        self.asm.mov_u32_reg_reg(Reg::Rcx, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.cmp_reg_imm32(Reg::Rcx, ERROR_BROKEN_PIPE);
        self.asm.jcc_label(Condition::Equal, done);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// `close(fd)`-shaped shim wrapping `CloseHandle`. Input:
    /// rdi=HANDLE. Output: rax=0 on success, or -1 on failure --
    /// normalized from `CloseHandle`'s BOOL 0(fail)/nonzero(success)
    /// return so the "negative = error" convention holds even though
    /// nothing currently checks this shim's result (Linux `Close` call
    /// sites are fire-and-forget too).
    fn emit_win_close_handle_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_close_handle);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // hObject
        self.emit_win_shim_align_stack(0x20);
        self.asm.call_import(ImportSymbol::CloseHandle);

        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);
        self.asm.bind_text_label(done);

        self.emit_win_shim_epilogue();
    }

    /// `unlink(path)`-shaped shim wrapping `DeleteFileA`. Input:
    /// rdi=path. Output: rax=0 on success; on failure, `GetLastError()`
    /// is normalized via `emit_win_translate_last_error_to_errno` so
    /// the existing `emit_runtime_error_if_rax_negative_except_errno`
    /// call site in `emit_file_delete_label` keeps working unmodified.
    fn emit_win_delete_file_runtime(&mut self) {
        let windows = self.windows_runtime();
        self.asm.bind_text_label(windows.win_delete_file);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi); // lpFileName
        self.emit_win_shim_align_stack(0x20);
        self.asm.call_import(ImportSymbol::DeleteFileA);

        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(failed);
        // rsp is already 16-aligned with 0x20 of shadow space reserved
        // from the DeleteFileA call above, and GetLastError takes no
        // arguments, so it can reuse that same shadow space with no
        // further alignment work.
        self.asm.call_import(ImportSymbol::GetLastError);
        self.emit_win_translate_last_error_to_errno();

        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    /// Normalizes a raw `GetLastError()` result (already in rax) into
    /// this backend's Linux `-errno`-on-failure convention:
    /// `ERROR_FILE_NOT_FOUND`(2)/`ERROR_PATH_NOT_FOUND`(3) ->
    /// `errno_no_entry` (-2), `ERROR_ALREADY_EXISTS`(183)/
    /// `ERROR_FILE_EXISTS`(80) -> `errno_exists` (-17), anything else
    /// -> -1. Every existing
    /// `emit_runtime_error_if_rax_negative[_except_errno]` call site
    /// can then stay target-agnostic.
    fn emit_win_translate_last_error_to_errno(&mut self) {
        let no_entry = self.asm.create_text_label();
        let check_exists = self.asm.create_text_label();
        let exists = self.asm.create_text_label();
        let other = self.asm.create_text_label();
        let done = self.asm.create_text_label();

        self.asm.cmp_reg_imm32(Reg::Rax, 2); // ERROR_FILE_NOT_FOUND
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.cmp_reg_imm32(Reg::Rax, 3); // ERROR_PATH_NOT_FOUND
        self.asm.jcc_label(Condition::Equal, no_entry);
        self.asm.jmp_label(check_exists);

        self.asm.bind_text_label(no_entry);
        self.asm
            .mov_imm64(Reg::Rax, self.platform.errno_no_entry() as i64 as u64);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(check_exists);
        self.asm.cmp_reg_imm32(Reg::Rax, 183); // ERROR_ALREADY_EXISTS
        self.asm.jcc_label(Condition::Equal, exists);
        self.asm.cmp_reg_imm32(Reg::Rax, 80); // ERROR_FILE_EXISTS
        self.asm.jcc_label(Condition::Equal, exists);
        self.asm.jmp_label(other);

        self.asm.bind_text_label(exists);
        self.asm
            .mov_imm64(Reg::Rax, self.platform.errno_exists() as i64 as u64);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(other);
        self.asm.mov_imm64(Reg::Rax, (-1i64) as u64);

        self.asm.bind_text_label(done);
    }
    /// Shared abort target for the function-prologue stack probe:
    /// report and exit instead of dying on the guard page with a bare
    /// SIGSEGV.
    pub(crate) fn emit_stack_overflow_abort_runtime(&mut self) {
        self.asm.bind_text_label(self.stack_overflow_abort);
        if let Some((receiver, report)) = self.stack_overflow_receiver {
            self.asm.jmp_label(receiver);
            self.asm.bind_text_label(report);
        }
        self.emit_write_data_raw(
            self.platform.stderr_fd(),
            self.stack_overflow_text,
            b"klassic: stack overflow\n".len(),
        );
        match self.stack_overflow_trace {
            Some(trace) => self.asm.jmp_label(trace),
            None => self.emit_exit_code(1),
        }
    }

    /// rax = a new zero-filled mapping of `bytes` bytes; exits with a
    /// diagnostic when the system refuses. Linux demand-pages the mapping;
    /// on Windows win_mmap commits it, zero-filled on touch.
    pub(crate) fn emit_map_zeroed(&mut self, bytes: u64) {
        if !self.is_windows {
            self.emit_syscall_number(PlatformSyscall::Mmap);
        }
        self.asm.mov_imm64(Reg::Rdi, 0); // addr = NULL
        self.asm.mov_imm64(Reg::Rsi, bytes);
        self.asm
            .mov_imm64(Reg::Rdx, self.platform.mmap_prot_read_write());
        self.asm
            .mov_imm64(Reg::R10, self.platform.mmap_private_anonymous_flags());
        self.asm
            .mov_imm64(Reg::R8, self.platform.mmap_anonymous_fd());
        self.asm.mov_imm64(Reg::R9, 0); // offset = 0
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_mmap);
        } else {
            self.asm.syscall();
        }
        // A failed mmap returns a negative errno value.
        let mapped = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::GreaterEqual, mapped);
        let message = b"klassic gc: mmap failed\n";
        let label = self.asm.data_label_with_bytes(message);
        self.emit_write_data_raw(self.platform.stderr_fd(), label, message.len());
        self.emit_exit_code(1);
        self.asm.bind_text_label(mapped);
    }

    /// Read a monotonic nanosecond timestamp into RAX. Windows calls a QPC shim
    /// with private stack scratch. Linux folds CLOCK_MONOTONIC's timespec.
    /// The Linux path clobbers
    /// rax/rcx/rdi/rsi/r8/r11 (the clock_gettime syscall's registers
    /// plus the fold); the Windows shim preserves the legacy scratch registers.
    pub(crate) fn emit_read_monotonic_ns_to_rax(&mut self) {
        self.emit_monotonic_read(None);
    }

    pub(crate) const CLOCK_FAILURE: &'static [u8] = b"klassic gc: monotonic clock failed\n";

    pub(crate) fn emit_monotonic_read(&mut self, diagnostic: Option<DataLabel>) {
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_monotonic_ns);
            return;
        }
        self.asm.sub_reg_imm8(Reg::Rsp, 16);
        self.emit_syscall_number(PlatformSyscall::ClockGettime);
        self.asm
            .mov_imm64(Reg::Rdi, self.platform.clock_monotonic());
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
        self.asm.syscall();
        let available = self.asm.create_text_label();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, available);
        let message = Self::CLOCK_FAILURE;
        let diagnostic = diagnostic.unwrap_or_else(|| self.asm.data_label_with_bytes(message));
        self.emit_write_data_raw(self.platform.stderr_fd(), diagnostic, message.len());
        self.emit_exit_code(1);
        self.asm.bind_text_label(available);
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 0); // tv_sec
        self.asm.mov_imm64(Reg::R8, 1_000_000_000);
        self.asm.imul_reg_reg(Reg::Rax, Reg::R8);
        self.asm.load_ptr(Reg::R8, Reg::Rsp, 8); // tv_nsec
        self.asm.add_reg_reg(Reg::Rax, Reg::R8);
        self.asm.add_reg_imm32(Reg::Rsp, 16);
    }

    /// CPU consumed by this worker since it started. The optional report
    /// cannot turn an unsupported platform clock into an application error.
    pub(crate) fn emit_thread_cpu_ns_to_rax(&mut self) {
        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        if self.is_windows {
            self.asm.push_reg(Reg::Rbp);
            self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
            // Shadow space, fifth argument and four FILETIME outputs.
            self.emit_win_shim_align_stack(80);
            self.asm.call_import(ImportSymbol::GetCurrentThread);
            self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
            self.asm.lea(Reg::Rdx, Reg::Rsp, 40);
            self.asm.lea(Reg::R8, Reg::Rsp, 48);
            self.asm.lea(Reg::R9, Reg::Rsp, 56);
            self.asm.lea(Reg::Rax, Reg::Rsp, 64);
            self.asm.store_ptr(Reg::Rsp, 32, Reg::Rax);
            self.asm.call_import(ImportSymbol::GetThreadTimes);
            self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, failed);
            self.asm.load_ptr(Reg::Rax, Reg::Rsp, 56); // kernel
            self.asm.load_ptr(Reg::Rcx, Reg::Rsp, 64); // user
            self.asm.add_reg_reg(Reg::Rax, Reg::Rcx);
            self.asm.mov_imm64(Reg::Rcx, 100); // FILETIME ticks to ns
            self.asm.imul_reg_reg(Reg::Rax, Reg::Rcx);
        } else {
            self.asm.sub_reg_imm8(Reg::Rsp, 16);
            self.emit_syscall_number(PlatformSyscall::ClockGettime);
            self.asm.mov_imm64(Reg::Rdi, 3); // CLOCK_THREAD_CPUTIME_ID
            self.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
            self.asm.syscall();
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, failed);
            self.asm.load_ptr(Reg::Rax, Reg::Rsp, 0);
            self.asm.mov_imm64(Reg::R8, 1_000_000_000);
            self.asm.imul_reg_reg(Reg::Rax, Reg::R8);
            self.asm.load_ptr(Reg::R8, Reg::Rsp, 8);
            self.asm.add_reg_reg(Reg::Rax, Reg::R8);
        }
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.bind_text_label(done);
        if self.is_windows {
            self.asm.leave();
        } else {
            self.asm.add_reg_imm32(Reg::Rsp, 16);
        }
    }

    /// Create the M-G1 labels and data (`--gc=generational`).
    pub(crate) fn prepare_generational_runtime(&mut self) {
        use gc_codegen::production::{Host, MutatorHooks, prepare};
        let host = Host {
            alloc: self.gc_alloc,
            field_store: self.gc_store_pointer,
            stack_overflow: self.stack_overflow_abort,
            mutators: self.can_spawn_mutators.then(|| {
                let mut hooks = MutatorHooks::new(|| self.asm.create_text_label());
                hooks.commit_cells = self.is_windows.then(|| self.asm.create_text_label());
                hooks
            }),
            separate_parks: self.is_windows,
            recommit: self.is_windows,
            reserves: self.is_windows,
        };
        let runtime = self.asm.data_label_with_bytes(&[0; 8]);
        let options = self.gc_options;
        let (mut labels, data) = prepare(self, &options, host, runtime);
        if self.gc_options.large_pages != GcLargePages::Off {
            labels.heap_map = Some(self.asm.create_text_label());
        }
        if self.gc_options.discard_retired {
            labels.discard_payload = Some(self.asm.create_text_label());
        }
        // On Linux the worker threads outlive `exit`; every exit must end the
        // group. `ExitProcess` already does.
        self.gc_worker_thread = true;
        let write_heap_string = self.asm.create_text_label();
        let windows_tls = (self.is_windows && self.can_spawn_mutators).then(|| WindowsMutatorTls {
            index: self.asm.data_label_with_i64s(&[0]),
            current: self.asm.runtime_label("tls_current"),
            bind: self.asm.runtime_label("tls_bind"),
        });
        self.asm.windows_current_mutator = windows_tls.map(|tls| tls.current);
        let threads = (!self.is_windows || windows_tls.is_some()).then(|| GenerationalThreads {
            spawn: self.asm.create_text_label(),
            exit: self.asm.create_text_label(),
            block: labels
                .mutators
                .map_or_else(|| self.asm.create_text_label(), |hooks| hooks.block),
            unblock: self.asm.create_text_label(),
            join: self.asm.create_text_label(),
            foreign: labels
                .mutators
                .is_some()
                .then(|| (self.asm.create_text_label(), self.asm.create_text_label())),
        });
        self.gc_gen = Some(GenerationalRuntime {
            labels,
            data,
            write_heap_string,
            threads,
            windows_tls,
        });
    }

    /// Emit the M-G1 routines and the mapping leaf they call.
    pub(crate) fn emit_generational_runtime(&mut self) {
        let Some(runtime) = self.gc_gen.take() else {
            return;
        };
        self.asm.bind_text_label(runtime.labels.map);
        if self.is_windows {
            // (rdi = bytes) -> rax: realign for the Win64 VirtualAlloc leaf,
            // which takes its size in rcx.
            let leaf = self.asm.create_text_label();
            self.asm.push_reg(Reg::Rbp);
            self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
            self.asm.and_reg_imm32(Reg::Rsp, -16);
            self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
            self.asm.call_label(leaf);
            self.asm.leave();
            self.asm.ret();
            self.asm.bind_text_label(leaf);
            gc_codegen::native_metadata::emit_windows_map(self);
        } else {
            gc_codegen::native_metadata::emit_linux_map(self);
        }
        if let Some(commit) = runtime.labels.commit {
            self.asm.bind_text_label(commit.reserve);
            gc_codegen::native_metadata::emit_windows_reserve(self);
            self.asm.bind_text_label(commit.commit);
            gc_codegen::native_metadata::emit_windows_heap_recommit(self);
        }
        if let Some(heap_map) = runtime.labels.heap_map {
            self.emit_generational_linux_heap_map(heap_map, runtime.labels.map);
        }
        if let Some(discard) = runtime.labels.discard_payload {
            self.asm.bind_text_label(discard);
            gc_codegen::native_metadata::emit_linux_discard_payload(self);
        }
        if let Some(uncommit) = runtime.labels.uncommit {
            self.asm.bind_text_label(uncommit.leaf);
            if self.is_windows {
                gc_codegen::native_metadata::emit_windows_heap_uncommit(self);
            } else {
                gc_codegen::native_metadata::emit_linux_heap_uncommit(self);
            }
            if let Some(recommit) = uncommit.recommit {
                self.asm.bind_text_label(recommit);
                gc_codegen::native_metadata::emit_windows_heap_recommit(self);
            }
        }
        if let Some(hooks) = runtime.labels.worker_hooks() {
            if self.is_windows {
                for spawn in runtime.labels.worker_spawns() {
                    self.emit_generational_windows_worker_spawn(
                        spawn.leaf,
                        spawn.entry,
                        spawn.minimum_cpus,
                    );
                }
                self.emit_generational_windows_worker_park(hooks.park);
                self.emit_generational_windows_worker_park(hooks.park_reclaimer);
                self.emit_generational_windows_worker_park(hooks.park_scanner);
                self.emit_generational_windows_worker_park(hooks.park_mark_extra);
                self.emit_generational_windows_worker_doze(hooks.doze);
                // Lock waiters yield on Windows (no address wait yet).
                self.asm.bind_text_label(hooks.lock_wait);
                self.emit_generational_windows_worker_relax(hooks.relax);
                self.asm.bind_text_label(hooks.lock_wake);
                self.asm.ret();
            } else {
                for spawn in runtime.labels.worker_spawns() {
                    let mut leaf = spawn.leaf;
                    if spawn.minimum_cpus != 0 {
                        leaf = self.asm.create_text_label();
                        let cpus = i32::from(spawn.minimum_cpus);
                        self.emit_generational_linux_cpu_gate(spawn.leaf, leaf, cpus);
                    }
                    self.emit_generational_linux_worker_spawn(
                        leaf,
                        spawn.entry,
                        runtime.labels.map,
                    );
                }
                let doze = gc_codegen::production::DOZE_MILLISECONDS;
                self.emit_generational_linux_worker_park(hooks.park, 1);
                self.emit_generational_linux_worker_park(hooks.doze, doze);
                self.emit_generational_linux_lock_wait(hooks.lock_wait, hooks.lock_wake);
                // relax: sched_yield, keeping every register.
                self.asm.bind_text_label(hooks.relax);
                for reg in [Reg::Rax, Reg::Rcx, Reg::R11] {
                    self.asm.push_reg(reg);
                }
                self.asm.mov_imm64(Reg::Rax, 24);
                self.asm.syscall();
                for reg in [Reg::R11, Reg::Rcx, Reg::Rax] {
                    self.asm.pop_reg(reg);
                }
                self.asm.ret();
            }
        }
        let options = self.gc_options;
        gc_codegen::production::emit(self, &runtime.labels, &runtime.data, &options);
        if let Some(threads) = runtime
            .threads
            .filter(|_| runtime.labels.mutators.is_some())
        {
            self.emit_parallel_heap_write(runtime.write_heap_string, threads, &runtime.labels);
        } else {
            self.emit_generational_write_heap_string(
                runtime.write_heap_string,
                runtime.data.runtime,
            );
        }
        if let Some(threads) = runtime.threads {
            if let Some(tls) = runtime.windows_tls {
                self.emit_windows_mutator_tls(tls);
            }
            self.emit_generational_thread_leaves(
                threads,
                runtime.data.runtime,
                &runtime.labels,
                runtime.windows_tls,
            );
        }
        self.gc_gen = Some(runtime);
    }

    fn emit_generational_linux_heap_map(&mut self, entry: TextLabel, regular: TextLabel) {
        use gc_codegen::production::hugetlb_bytes_offset;
        const HUGE_PAGE: u64 = 2 * 1024 * 1024;
        let heap_bytes = self.gc_options.geometry.heap_bytes;
        let mapped_bytes = heap_bytes.next_multiple_of(HUGE_PAGE);
        let large = self.asm.create_text_label();
        let success = self.asm.create_text_label();
        self.asm.bind_text_label(entry);
        self.asm.mov_imm64(Reg::Rdi, mapped_bytes);
        self.asm.call_label(large);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, success);
        if self.gc_options.large_pages == GcLargePages::Required {
            let text = b"klassic gc: required Linux 2 MiB huge pages are unavailable\n";
            let data = self.asm.data_label_with_bytes(text);
            self.emit_write_data_raw(self.platform.stderr_fd(), data, text.len());
            self.emit_exit_code(1);
        } else {
            self.asm.mov_imm64(Reg::Rdi, heap_bytes);
            self.asm.jmp_label(regular);
        }
        self.asm.bind_text_label(success);
        self.asm.mov_imm64(Reg::Rdx, mapped_bytes);
        self.asm
            .store_ptr(Reg::Rbx, hugetlb_bytes_offset(), Reg::Rdx);
        self.asm.ret();
        self.asm.bind_text_label(large);
        gc_codegen::native_metadata::emit_linux_hugetlb_map(self);
    }

    /// Win64 `CreateThread` with the default stack on `entry`, which
    /// never returns (`ExitProcess` ends it); rax = 1 when the thread
    /// exists. The Win64 shims realign the stack themselves.
    fn emit_generational_windows_worker_spawn(
        &mut self,
        spawn: TextLabel,
        entry: TextLabel,
        minimum_cpus: u8,
    ) {
        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(spawn);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        // Shadow space plus the two stack arguments.
        self.emit_win_shim_align_stack(0x30);
        if minimum_cpus != 0 {
            self.asm.call_import(ImportSymbol::GetCurrentProcess);
            self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
            self.asm.lea(Reg::Rdx, Reg::Rsp, 0x20);
            self.asm.lea(Reg::R8, Reg::Rsp, 0x28);
            self.asm.call_import(ImportSymbol::GetProcessAffinityMask);
            self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, failed);
            self.asm.load_ptr(Reg::Rax, Reg::Rsp, 0x20);
            // Remove all but one of the required CPU bits, then test
            // whether a bit remains.
            for _ in 1..minimum_cpus {
                self.asm.lea(Reg::Rcx, Reg::Rax, -1);
                self.asm.and_reg_reg(Reg::Rax, Reg::Rcx);
            }
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, failed);
        }
        self.asm.mov_imm64(Reg::Rcx, 0); // lpThreadAttributes
        self.asm.mov_imm64(Reg::Rdx, 0); // dwStackSize: the default
        self.asm.lea_text_addr(Reg::R8, entry); // lpStartAddress
        self.asm.mov_imm64(Reg::R9, 0); // lpParameter
        self.asm.mov_imm64(Reg::R10, 0);
        self.asm.store_ptr(Reg::Rsp, 0x20, Reg::R10); // dwCreationFlags
        self.asm.store_ptr(Reg::Rsp, 0x28, Reg::R10); // lpThreadId
        self.asm.call_import(ImportSymbol::CreateThread);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
        self.asm.call_import(ImportSymbol::CloseHandle);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    fn emit_generational_windows_worker_park(&mut self, park: TextLabel) {
        // park. `Sleep(1)` really sleeps until the next timer tick (about
        // 15 ms), which is as long as a whole collection cycle of a
        // fast-allocating program: a worker that slept after every piece of
        // work was late for the next one, and the mutator finished the mark
        // or the phase in its pause. So after its last work the worker
        // keeps watching the work sequence for `AWAKE_TICKS` of the
        // time-stamp counter (some tens of milliseconds) and only then
        // starts sleeping; an idle program costs it nothing more.
        const AWAKE_TICKS: u64 = 150_000_000;
        let idle = self.asm.data_label_with_i64s(&[0]);
        let changed = self.asm.create_text_label();
        let sleep = self.asm.create_text_label();
        let spin = self.asm.create_text_label();
        let read_tsc = |asm: &mut Assembler| {
            asm.bytes(&[0x0f, 0x31]); // rdtsc -> edx:eax
            asm.shl_reg_imm8(Reg::Rdx, 32);
            asm.or_reg_reg(Reg::Rax, Reg::Rdx);
        };
        self.asm.bind_text_label(park);
        self.asm.mov_data_addr(Reg::Rcx, idle);
        self.asm.load_ptr(Reg::Rax, Reg::Rcx, 0);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, sleep);
        read_tsc(&mut self.asm);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
        self.asm.bind_text_label(spin);
        self.asm.load_ptr(Reg::Rax, Reg::Rdi, 0);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rsi);
        self.asm.jcc_label(Condition::NotEqual, changed);
        self.asm.bytes(&[0xf3, 0x90]); // pause
        read_tsc(&mut self.asm);
        self.asm.sub_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.mov_imm64(Reg::Rdx, AWAKE_TICKS);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rdx);
        self.asm.jcc_label(Condition::Below, spin);
        self.asm.mov_data_addr(Reg::Rcx, idle);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.store_ptr(Reg::Rcx, 0, Reg::Rax);
        self.asm.ret();
        self.asm.bind_text_label(sleep);
        self.asm.load_ptr(Reg::Rax, Reg::Rdi, 0);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rsi);
        self.asm.jcc_label(Condition::NotEqual, changed);
        self.asm.mov_imm64(Reg::Rdi, 1);
        self.asm.call_label(self.windows_runtime().win_sleep);
        self.asm.ret();
        self.asm.bind_text_label(changed);
        self.asm.mov_data_addr(Reg::Rcx, idle);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr(Reg::Rcx, 0, Reg::Rax);
        self.asm.ret();
    }

    fn emit_generational_windows_worker_doze(&mut self, doze: TextLabel) {
        let changed = self.asm.create_text_label();
        self.asm.bind_text_label(doze);
        self.asm.load_ptr(Reg::Rax, Reg::Rdi, 0);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rsi);
        self.asm.jcc_label(Condition::NotEqual, changed);
        self.asm
            .mov_imm64(Reg::Rdi, gc_codegen::production::DOZE_MILLISECONDS);
        self.asm.call_label(self.windows_runtime().win_sleep);
        self.asm.bind_text_label(changed);
        self.asm.ret();
    }

    /// `Sleep(0)`, preserving every register.
    fn emit_generational_windows_worker_relax(&mut self, relax: TextLabel) {
        self.asm.bind_text_label(relax);
        self.asm.push_reg(Reg::Rax);
        self.asm.push_reg(Reg::Rdi);
        self.asm.mov_imm64(Reg::Rdi, 0);
        self.asm.call_label(self.windows_runtime().win_sleep);
        self.asm.pop_reg(Reg::Rdi);
        self.asm.pop_reg(Reg::Rax);
        self.asm.ret();
    }

    /// Linux leaves for mutator threads under `--gc=generational` (see
    /// `gc_codegen/production/threads.rs` for the model).
    ///
    /// `spawn` (rdi = entry, rsi = bytes of the spawning frame below rbp,
    /// rdx = table `[count, rbp offsets...]` of the captured heap slots):
    /// take a free thread record, map its FrameRoot array and stack once,
    /// copy the frame onto the new stack, give every captured heap slot a
    /// cell of the new thread (read through the root load barrier), then call
    /// `clone`. The child enters managed code on the copied frame.
    fn emit_generational_thread_leaves(
        &mut self,
        t: GenerationalThreads,
        runtime: DataLabel,
        labels: &gc_codegen::production::Labels<TextLabel>,
        windows_tls: Option<WindowsMutatorTls>,
    ) {
        let (map, root_load) = (labels.map, labels.root_load);
        let hooks = labels.mutators;
        const STACK_BYTES: i32 = 8 << 20;
        // Every root has a word of the stack that points to it, so the stack
        // runs out first. Windows counts what a thread can use as memory in
        // use, so there it begins with a part of its cells.
        const CELLS: i32 = STACK_BYTES / 8;
        const STACK_FLOOR_MARGIN: i32 = 256 * 1024;
        // CLONE_VM | FS | FILES | SIGHAND | THREAD | SYSVSEM | SETTLS
        const FLAGS: u64 = 0x000d_0f00;
        const FUTEX: u64 = 202;
        const WAIT: u64 = 128;
        const WAKE: u64 = 129;
        let o = gc_codegen::production::thread_offsets();
        let commit_cells = hooks.as_ref().and_then(|hooks| hooks.commit_cells);
        let usable = match commit_cells {
            Some(_) => o.cells_step,
            None => CELLS * o.cell_bytes,
        };
        let map_cells = self.asm.create_text_label();
        let saved = [Reg::Rbx, Reg::R12, Reg::R13, Reg::R14, Reg::R15];

        // rbx = the runtime block.
        fn load_runtime(asm: &mut Assembler, runtime: DataLabel) {
            asm.mov_data_addr(Reg::Rbx, runtime);
            asm.load_ptr(Reg::Rbx, Reg::Rbx, 0);
        }
        // Linux parks on the exact word. Windows yields and rechecks the
        // same predicate.
        fn park_word(asm: &mut Assembler, windows_sleep: Option<TextLabel>, field: i32, op: u64) {
            if let Some(sleep) = windows_sleep {
                if op == WAIT {
                    asm.mov_imm64(Reg::Rdi, 0);
                    asm.call_label(sleep);
                }
                return;
            }
            asm.mov_reg_reg(Reg::Rdi, Reg::Rbx);
            asm.add_reg_imm32(Reg::Rdi, field);
            asm.mov_imm64(Reg::Rsi, op);
            asm.mov_imm64(Reg::R10, 0);
            asm.mov_imm64(Reg::Rax, FUTEX);
            asm.syscall();
        }
        // Take the next ticket: rax (clobbers rcx, rdx).
        fn take_ticket(asm: &mut Assembler, gate_next: i32) {
            let retry = asm.create_text_label();
            asm.mov_reg_reg(Reg::Rcx, Reg::Rbx);
            asm.add_reg_imm32(Reg::Rcx, gate_next);
            asm.bind_text_label(retry);
            asm.load_ptr(Reg::Rax, Reg::Rcx, 0);
            asm.mov_reg_reg(Reg::Rdx, Reg::Rax);
            asm.add_reg_imm32(Reg::Rdx, 1);
            asm.lock_cmpxchg(Reg::Rcx, Reg::Rdx);
            asm.jcc_label(Condition::NotEqual, retry);
        }
        // rdi = the wake slot of the ticket in rax (clobbers rax).
        fn gate_slot(asm: &mut Assembler, slots: i32) {
            asm.and_reg_imm32(Reg::Rax, (gc_codegen::production::GATE_SLOTS - 1) as i32);
            asm.shl_reg_imm8(Reg::Rax, 3);
            asm.mov_reg_reg(Reg::Rdi, Reg::Rbx);
            asm.add_reg_imm32(Reg::Rdi, slots);
            asm.add_reg_reg(Reg::Rdi, Reg::Rax);
        }
        // Wait until the ticket in `ticket` is served. On Linux the waiter
        // sleeps on its own ticket's slot, read before `serving`, so a
        // release wakes only the next holder instead of every waiter.
        fn wait_turn(
            asm: &mut Assembler,
            windows_sleep: Option<TextLabel>,
            o: &gc_codegen::production::ThreadOffsets,
            ticket: Reg,
        ) {
            let wait = asm.create_text_label();
            let turn = asm.create_text_label();
            if windows_sleep.is_none() {
                asm.mov_reg_reg(Reg::Rax, ticket);
                gate_slot(asm, o.gate_slots);
            }
            asm.bind_text_label(wait);
            if windows_sleep.is_none() {
                asm.load_u32_ptr(Reg::Rdx, Reg::Rdi, 0);
            }
            asm.load_ptr(Reg::Rax, Reg::Rbx, o.gate_serving);
            asm.cmp_reg_reg(Reg::Rax, ticket);
            asm.jcc_label(Condition::Equal, turn);
            if let Some(sleep) = windows_sleep {
                asm.mov_imm64(Reg::Rdi, 0);
                asm.call_label(sleep);
            } else {
                asm.push_reg(Reg::Rdi);
                asm.mov_imm64(Reg::Rsi, WAIT);
                asm.mov_imm64(Reg::R10, 0);
                asm.mov_imm64(Reg::Rax, FUTEX);
                asm.syscall();
                asm.pop_reg(Reg::Rdi);
            }
            asm.jmp_label(wait);
            asm.bind_text_label(turn);
        }
        // Serve the next ticket and wake whoever holds it: the serving
        // increment is ordered before the slot bump by the locked RMWs.
        fn release(
            asm: &mut Assembler,
            windows_sleep: Option<TextLabel>,
            o: &gc_codegen::production::ThreadOffsets,
        ) {
            let done = asm.create_text_label();
            asm.lock_increment(Reg::Rbx, o.gate_serving);
            asm.load_ptr(Reg::Rax, Reg::Rbx, o.gate_serving);
            asm.load_ptr(Reg::Rdx, Reg::Rbx, o.gate_next);
            asm.cmp_reg_reg(Reg::Rax, Reg::Rdx);
            asm.jcc_label(Condition::Equal, done);
            if windows_sleep.is_none() {
                gate_slot(asm, o.gate_slots);
                asm.lock_increment(Reg::Rdi, 0);
                asm.mov_imm64(Reg::Rdx, i32::MAX as u64);
                asm.mov_imm64(Reg::Rsi, WAKE);
                asm.mov_imm64(Reg::R10, 0);
                asm.mov_imm64(Reg::Rax, FUTEX);
                asm.syscall();
            }
            asm.bind_text_label(done);
        }
        let windows_sleep = windows_tls.map(|_| self.windows_runtime().win_sleep);
        let flush_mutator_buffers = |asm: &mut Assembler| {
            for (top, flush) in [
                (o.satb_top, labels.flush_satb),
                (o.remembered_top, labels.flush_remembered),
            ] {
                let empty = asm.create_text_label();
                asm.load_local_mutator_word(Reg::Rax, top);
                asm.test_reg_reg(Reg::Rax, Reg::Rax);
                asm.jcc_label(Condition::Equal, empty);
                asm.call_label(flush);
                asm.bind_text_label(empty);
            }
        };
        if let Some(h) = hooks {
            let wait = self.asm.create_text_label();
            let next = self.asm.create_text_label();
            let done = self.asm.create_text_label();
            self.asm.bind_text_label(h.stop);
            for reg in [Reg::Rax, Reg::Rcx, Reg::Rdx, Reg::Rsi, Reg::R8, Reg::R11] {
                self.asm.push_reg(reg);
            }
            self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.pause_requested);
            self.asm.add_reg_imm32(Reg::Rax, 1);
            self.asm.store_ptr(Reg::Rbx, o.pause_requested, Reg::Rax);
            self.asm.cmp_reg_imm8(Reg::Rax, 1);
            self.asm.jcc_label(Condition::NotEqual, done);
            self.asm.bytes(&[0x0f, 0xae, 0xf0]); // mfence
            self.asm.load_local_mutator_word(Reg::Rsi, o.self_ptr);
            self.asm.mov_reg_reg(Reg::R8, Reg::Rbx);
            self.asm.add_reg_imm32(Reg::R8, o.threads);
            self.asm.load_ptr(Reg::Rdx, Reg::Rbx, o.high);
            self.asm.bind_text_label(wait);
            self.asm.cmp_reg_reg(Reg::R8, Reg::Rsi);
            self.asm.jcc_label(Condition::Equal, next);
            self.asm.load_ptr(Reg::Rax, Reg::R8, o.running);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, next);
            if let Some(sleep) = windows_sleep {
                self.asm.push_reg(Reg::Rdi);
                self.asm.mov_imm64(Reg::Rdi, 0);
                self.asm.call_label(sleep);
                self.asm.pop_reg(Reg::Rdi);
            } else {
                self.asm.mov_imm64(Reg::Rax, 24); // sched_yield
                self.asm.syscall();
            }
            self.asm.jmp_label(wait);
            self.asm.bind_text_label(next);
            self.asm.add_reg_imm32(Reg::R8, o.record_bytes);
            self.asm.sub_reg_imm8(Reg::Rdx, 1);
            self.asm.jcc_label(Condition::NotEqual, wait);
            self.asm.bind_text_label(done);
            for reg in [Reg::R11, Reg::R8, Reg::Rsi, Reg::Rdx, Reg::Rcx, Reg::Rax] {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();

            let resumed = self.asm.create_text_label();
            self.asm.bind_text_label(h.start);
            self.asm.push_reg(Reg::Rax);
            self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.pause_requested);
            self.asm.sub_reg_imm8(Reg::Rax, 1);
            self.asm.store_ptr(Reg::Rbx, o.pause_requested, Reg::Rax);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, resumed);
            self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.live);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, resumed);
            let wake = self.asm.create_text_label();
            self.asm.jmp_label(wake);

            // The main mutator may be the only waiter when the worker
            // owns the pause. The live count only tracks its children.
            self.asm.bind_text_label(h.start_from_worker);
            self.asm.push_reg(Reg::Rax);
            self.asm.mov_imm64(Reg::Rax, 0);
            self.asm.store_ptr(Reg::Rbx, o.pause_requested, Reg::Rax);
            self.asm.bind_text_label(wake);
            let args = [Reg::Rcx, Reg::Rdx, Reg::Rsi, Reg::Rdi, Reg::R10, Reg::R11];
            for reg in args {
                self.asm.push_reg(reg);
            }
            self.asm.mov_imm64(Reg::Rdx, i32::MAX as u64);
            park_word(&mut self.asm, windows_sleep, o.pause_requested, WAKE);
            for reg in args.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.bind_text_label(resumed);
            self.asm.pop_reg(Reg::Rax);
            self.asm.ret();

            let done = self.asm.create_text_label();
            self.asm.bind_text_label(h.poll);
            self.asm.push_reg(Reg::Rax);
            self.asm.mov_data_addr(Reg::Rax, runtime);
            self.asm.load_ptr(Reg::Rax, Reg::Rax, 0);
            self.asm.load_ptr(Reg::Rax, Reg::Rax, o.pause_requested);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, done);
            if labels.pause_samples {
                flush_mutator_buffers(&mut self.asm);
                self.asm.call_label(labels.park_clock);
                self.asm.push_reg(Reg::Rax);
                self.asm.mov_imm64(Reg::Rax, 0);
                self.asm.store_local_mutator_word(o.running, Reg::Rax);
            } else {
                self.asm.call_label(t.block);
            }
            self.asm.call_label(t.unblock);
            if labels.pause_samples {
                self.asm.pop_reg(Reg::Rax);
                self.asm.call_label(labels.park_end);
            }
            self.asm.bind_text_label(done);
            self.asm.pop_reg(Reg::Rax);
            self.asm.ret();

            let gate_scratch = [
                Reg::Rax,
                Reg::Rbx,
                Reg::Rcx,
                Reg::Rdx,
                Reg::Rsi,
                Reg::Rdi,
                Reg::R10,
                Reg::R11,
                Reg::R12,
            ];
            self.asm.bind_text_label(h.enter_gate);
            for reg in gate_scratch {
                self.asm.push_reg(reg);
            }
            self.asm.call_label(t.block);
            load_runtime(&mut self.asm, runtime);
            take_ticket(&mut self.asm, o.gate_next);
            self.asm.mov_reg_reg(Reg::R12, Reg::Rax);
            wait_turn(&mut self.asm, windows_sleep, &o, Reg::R12);
            self.asm.call_label(t.unblock);
            for reg in gate_scratch.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();

            self.asm.bind_text_label(h.leave_gate);
            for reg in gate_scratch {
                self.asm.push_reg(reg);
            }
            load_runtime(&mut self.asm, runtime);
            release(&mut self.asm, windows_sleep, &o);
            for reg in gate_scratch.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();
        }

        // Claim and publish are shared by spawned and attached mutators.
        // The caller holds the registry gate for the entire transition.
        let claim_record = |asm: &mut Assembler, exhausted| {
            let find = asm.create_text_label();
            let found = asm.create_text_label();
            asm.mov_reg_reg(Reg::R15, Reg::Rbx);
            asm.add_reg_imm32(Reg::R15, o.threads + o.record_bytes);
            asm.mov_imm64(Reg::Rcx, gc_codegen::production::MAX_THREADS - 1);
            asm.bind_text_label(find);
            asm.load_ptr(Reg::Rax, Reg::R15, o.state);
            asm.test_reg_reg(Reg::Rax, Reg::Rax);
            asm.jcc_label(Condition::Equal, found);
            asm.add_reg_imm32(Reg::R15, o.record_bytes);
            asm.sub_reg_imm8(Reg::Rcx, 1);
            asm.jcc_label(Condition::NotEqual, find);
            asm.jmp_label(exhausted);
            asm.bind_text_label(found);
        };
        let publish_record = |asm: &mut Assembler| {
            let seen = asm.create_text_label();
            asm.mov_reg_reg(Reg::Rax, Reg::R15);
            asm.sub_reg_reg(Reg::Rax, Reg::Rbx);
            asm.sub_reg_imm32(Reg::Rax, o.threads);
            asm.shr_reg_imm8(Reg::Rax, o.record_bytes.trailing_zeros() as u8);
            asm.add_reg_imm32(Reg::Rax, 1);
            asm.load_ptr(Reg::Rcx, Reg::Rbx, o.high);
            asm.cmp_reg_reg(Reg::Rcx, Reg::Rax);
            asm.jcc_label(Condition::AboveOrEqual, seen);
            asm.store_ptr(Reg::Rbx, o.high, Reg::Rax);
            asm.bind_text_label(seen);
            asm.mov_imm64(Reg::Rax, 0);
            for field in [o.snap, o.mark_snap, o.young_mark_snap, o.running, o.random] {
                asm.store_ptr(Reg::R15, field, Reg::Rax);
            }
            for (field, current) in [
                (o.phase_open, o.runtime_phase_open),
                (o.load_bad, o.runtime_load_bad),
                (o.store_bad, o.runtime_store_bad),
                (o.field_color, o.runtime_field_color),
                (o.heap_base, o.runtime_heap_base),
                (o.page_metadata, o.runtime_page_metadata),
            ] {
                asm.load_ptr(Reg::Rax, Reg::Rbx, current);
                asm.store_ptr(Reg::R15, field, Reg::Rax);
            }
            asm.store_ptr(Reg::R15, o.self_ptr, Reg::R15);
            asm.store_ptr(Reg::R15, o.context_id, Reg::R15);
            asm.mov_imm64(Reg::Rax, u64::from(gc_abi::ABI_VERSION));
            asm.store_ptr(Reg::R15, o.context_abi, Reg::Rax);
            asm.load_ptr(Reg::Rax, Reg::Rbx, o.live);
            asm.add_reg_imm32(Reg::Rax, 1);
            asm.store_ptr(Reg::Rbx, o.live, Reg::Rax);
            asm.mov_imm64(Reg::Rax, 1);
            asm.store_ptr(Reg::R15, o.state, Reg::Rax);
        };

        // ---- the cells of a thread ----
        // rax = their address, or 0.
        self.asm.bind_text_label(map_cells);
        if let Some(commit) = commit_cells {
            let none = self.asm.create_text_label();
            let reserve = self.asm.create_text_label();
            self.asm.mov_imm64(Reg::Rcx, (CELLS * o.cell_bytes) as u64);
            self.asm.call_label(reserve);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, none);
            self.asm.mov_reg_reg(Reg::Rdi, Reg::Rax);
            self.asm.mov_imm64(Reg::Rcx, usable as u64);
            self.asm.call_label(commit);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, none);
            self.asm.mov_reg_reg(Reg::Rax, Reg::Rdi);
            self.asm.bind_text_label(none);
            self.asm.ret();
            self.asm.bind_text_label(reserve);
            gc_codegen::native_metadata::emit_windows_reserve(self);
            self.asm.bind_text_label(commit);
            gc_codegen::native_metadata::emit_windows_heap_recommit(self);
        } else {
            self.asm.mov_imm64(Reg::Rdi, usable as u64);
            self.asm.jmp_label(map);
        }

        // ---- spawn ----
        let too_many = self.asm.create_text_label();
        let too_many_roots = self.asm.create_text_label();
        let failed = self.asm.create_text_label();
        let have_cells = self.asm.create_text_label();
        let have_stack = self.asm.create_text_label();
        let capture = self.asm.create_text_label();
        let captured = self.asm.create_text_label();
        let child = self.asm.create_text_label();
        let win_start = windows_tls.map(|_| self.asm.create_text_label());
        self.asm.bind_text_label(t.spawn);
        for reg in saved {
            self.asm.push_reg(reg);
        }
        if let Some(h) = hooks {
            self.asm.call_label(h.enter_gate);
        }
        load_runtime(&mut self.asm, runtime);
        self.asm.mov_reg_reg(Reg::R12, Reg::Rdi);
        self.asm.mov_reg_reg(Reg::R13, Reg::Rsi);
        self.asm.mov_reg_reg(Reg::R14, Reg::Rdx);
        self.asm
            .cmp_reg_imm32(Reg::R13, STACK_BYTES - STACK_FLOOR_MARGIN);
        self.asm.jcc_label(Condition::AboveOrEqual, failed);
        claim_record(&mut self.asm, too_many);
        // Leave the sentinel at index zero and reject captures that would
        // extend past the fixed child FrameRoot array.
        self.asm.load_ptr(Reg::Rax, Reg::R14, 0);
        self.asm.cmp_reg_imm32(Reg::Rax, usable / o.cell_bytes);
        self.asm.jcc_label(Condition::AboveOrEqual, too_many_roots);
        for (field, map, have) in [(o.cells, map_cells, have_cells), (o.stack, map, have_stack)] {
            self.asm.load_ptr(Reg::Rax, Reg::R15, field);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, have);
            self.asm.mov_imm64(Reg::Rdi, STACK_BYTES as u64);
            self.asm.call_label(map);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, failed);
            self.asm.store_ptr(Reg::R15, field, Reg::Rax);
            self.asm.bind_text_label(have);
        }
        // Deep recursion on this stack stops at its floor, like the main
        // thread's.
        self.asm.load_ptr(Reg::Rax, Reg::R15, o.stack);
        self.asm.add_reg_imm32(Reg::Rax, STACK_FLOOR_MARGIN);
        self.asm.store_ptr(Reg::R15, o.floor, Reg::Rax);
        // r8 = the child's rbp; copy the frame below it.
        self.asm.load_ptr(Reg::R8, Reg::R15, o.stack);
        self.asm.add_reg_imm32(Reg::R8, STACK_BYTES - 16);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rbp);
        self.asm.sub_reg_reg(Reg::Rsi, Reg::R13);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R8);
        self.asm.sub_reg_reg(Reg::Rdi, Reg::R13);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::R13);
        self.asm.rep_movsb();
        // Captured heap slots: the child's cell i + 1 takes the value, the
        // child's frame slot the cell.
        self.asm.mov_imm64(Reg::R9, 0);
        self.asm.bind_text_label(capture);
        self.asm.load_ptr(Reg::Rax, Reg::R14, 0);
        self.asm.cmp_reg_reg(Reg::R9, Reg::Rax);
        self.asm.jcc_label(Condition::AboveOrEqual, captured);
        self.asm.mov_reg_reg(Reg::R10, Reg::R9);
        self.asm.shl_reg_imm8(Reg::R10, 3);
        self.asm.add_reg_reg(Reg::R10, Reg::R14);
        self.asm.load_ptr(Reg::R10, Reg::R10, 8);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rbp);
        self.asm.sub_reg_reg(Reg::Rax, Reg::R10);
        self.asm.load_ptr(Reg::Rax, Reg::Rax, 0);
        self.asm.call_label(root_load);
        self.asm.mov_reg_reg(Reg::R11, Reg::R9);
        self.asm.add_reg_imm32(Reg::R11, 1);
        self.asm
            .shl_reg_imm8(Reg::R11, o.cell_bytes.trailing_zeros() as u8);
        self.asm.load_ptr(Reg::Rcx, Reg::R15, o.cells);
        self.asm.add_reg_reg(Reg::R11, Reg::Rcx);
        self.asm.store_ptr(Reg::R11, 0, Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rax, Reg::R8);
        self.asm.sub_reg_reg(Reg::Rax, Reg::R10);
        self.asm.store_ptr(Reg::Rax, 0, Reg::R11);
        self.asm.add_reg_imm32(Reg::R9, 1);
        self.asm.jmp_label(capture);
        self.asm.bind_text_label(captured);
        self.asm.load_ptr(Reg::Rax, Reg::R14, 0);
        self.asm
            .shl_reg_imm8(Reg::Rax, o.cell_bytes.trailing_zeros() as u8);
        self.asm.load_ptr(Reg::Rcx, Reg::R15, o.cells);
        self.asm.add_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.store_ptr(Reg::R15, o.top, Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rcx, usable);
        self.asm.store_ptr(Reg::R15, o.limit, Reg::Rcx);
        publish_record(&mut self.asm);
        if let Some(start) = win_start {
            self.asm.store_ptr(Reg::R8, 0, Reg::R12);
            self.asm.store_ptr(Reg::R8, 8, Reg::R13);
            self.asm.call_label(start);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, failed);
        } else {
            // Without CLONE_SETTLS the child keeps the caller's FS and sets
            // its GS itself.
            const CLONE_SETTLS: u64 = 0x0008_0000;
            let flags = if self.asm.record_in_gs {
                FLAGS & !CLONE_SETTLS
            } else {
                FLAGS
            };
            self.asm.mov_imm64(Reg::Rdi, flags);
            self.asm.mov_reg_reg(Reg::Rsi, Reg::R8);
            self.asm.mov_imm64(Reg::Rdx, 0);
            self.asm.mov_imm64(Reg::R10, 0);
            self.asm.mov_reg_reg(Reg::R8, Reg::R15); // child FS base
            self.asm.mov_imm64(Reg::Rax, 56); // clone
            self.asm.syscall();
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, child);
            self.asm.jcc_label(Condition::Less, failed);
        }
        // Capacity is recoverable: no record was claimed or published.
        // Return to the parent only after releasing the registry gate.
        let returning = self.asm.create_text_label();
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.jmp_label(returning);
        self.asm.bind_text_label(too_many);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.bind_text_label(returning);
        if let Some(h) = hooks {
            self.asm.call_label(h.leave_gate);
        }
        for reg in saved.iter().rev() {
            self.asm.pop_reg(*reg);
        }
        self.asm.ret();
        self.asm.bind_text_label(child);
        if let Some(tls) = windows_tls {
            self.asm.mov_reg_reg(Reg::R15, Reg::Rcx); // WINAPI callback argument
            let probe = self.asm.create_text_label();
            self.asm.mov_reg_reg(Reg::Rsi, Reg::R15);
            self.asm.call_label(tls.bind);
            load_runtime(&mut self.asm, runtime);
            self.asm.load_ptr(Reg::Rsi, Reg::R15, o.stack);
            self.asm.add_reg_imm32(Reg::Rsi, STACK_BYTES - 16);
            self.asm.load_ptr(Reg::R12, Reg::Rsi, 0);
            self.asm.load_ptr(Reg::R13, Reg::Rsi, 8);
            self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
            self.asm.mov_reg_reg(Reg::Rax, Reg::Rbp);
            self.asm
                .sub_reg_imm32(Reg::Rax, STACK_BYTES - STACK_FLOOR_MARGIN);
            self.asm.store_ptr(Reg::R15, o.floor, Reg::Rax);
            // Touch each intervening guard page before copying into the
            // Windows-owned stack, then enter the copied Klassic frame.
            self.asm.mov_reg_reg(Reg::Rdi, Reg::Rbp);
            self.asm.sub_reg_reg(Reg::Rdi, Reg::R13);
            self.asm.lea(Reg::Rdx, Reg::Rdi, -256);
            self.asm.bind_text_label(probe);
            self.asm.sub_reg_imm32(Reg::Rsp, 4096);
            self.asm.store_ptr(Reg::Rsp, 0, Reg::Rax);
            self.asm.cmp_reg_reg(Reg::Rsp, Reg::Rdx);
            self.asm.jcc_label(Condition::Above, probe);
            self.asm.sub_reg_reg(Reg::Rsi, Reg::R13);
            self.asm.mov_reg_reg(Reg::Rcx, Reg::R13);
            self.asm.rep_movsb();
        } else {
            if self.asm.record_in_gs {
                self.asm.mov_imm64(Reg::Rdi, 0x1001); // ARCH_SET_GS
                self.asm.mov_reg_reg(Reg::Rsi, Reg::R15);
                self.asm.mov_imm64(Reg::Rax, 158); // arch_prctl
                self.asm.syscall();
            }
            // Linux clone starts on the staging stack itself.
            self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
            self.asm.sub_reg_reg(Reg::Rsp, Reg::R13);
            self.asm.sub_reg_imm32(Reg::Rsp, 256);
        }
        self.asm.call_label(t.unblock);
        self.asm.push_reg(Reg::R12);
        self.asm.ret();
        if let Some(start) = win_start {
            self.asm.bind_text_label(start);
            self.asm.push_reg(Reg::Rbp);
            self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
            self.emit_win_shim_save_registers();
            self.emit_win_shim_align_stack(48);
            self.asm.mov_imm64(Reg::Rcx, 0);
            self.asm.mov_imm64(Reg::Rdx, STACK_BYTES as u64);
            self.asm.lea_text_addr(Reg::R8, child);
            self.asm.mov_reg_reg(Reg::R9, Reg::R15);
            self.asm.mov_imm64(Reg::Rax, 0x10000); // reserve the stack
            self.asm.store_ptr(Reg::Rsp, 32, Reg::Rax);
            self.asm.mov_imm64(Reg::Rax, 0);
            self.asm.store_ptr(Reg::Rsp, 40, Reg::Rax);
            self.asm.call_import(ImportSymbol::CreateThread);
            let done = self.asm.create_text_label();
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, done);
            // The registry owns the join protocol. The handle is expendable.
            self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
            self.asm.call_import(ImportSymbol::CloseHandle);
            self.asm.mov_imm64(Reg::Rax, 1);
            self.asm.bind_text_label(done);
            self.emit_win_shim_epilogue();
        }
        self.asm.bind_text_label(too_many_roots);
        const TOO_MANY_ROOTS: &[u8] = b"generational GC: too many native thread roots\n";
        let message = self.asm.data_label_with_bytes(TOO_MANY_ROOTS);
        self.emit_write_data_raw(self.platform.stderr_fd(), message, TOO_MANY_ROOTS.len());
        self.asm.bind_text_label(failed);
        self.emit_exit_code(1);

        // ---- exit: the running thread ends. Its cells are cleared and its
        // record freed before the lock is released; from there on it does
        // not touch its stack, which the next spawn may reuse. ----
        let clear = self.asm.create_text_label();
        let cleared = self.asm.create_text_label();
        let retire_record = self.asm.create_text_label();
        self.asm.bind_text_label(t.exit);
        if let Some(h) = hooks {
            self.asm.call_label(h.enter_gate);
        }
        load_runtime(&mut self.asm, runtime);
        self.asm.call_label(retire_record);
        if hooks.is_some() {
            release(&mut self.asm, windows_sleep, &o);
        }
        self.asm.mov_imm64(Reg::Rdx, i32::MAX as u64);
        park_word(&mut self.asm, windows_sleep, o.live, WAKE);
        if windows_tls.is_some() {
            self.emit_win_shim_align_stack(32);
            self.asm.mov_imm64(Reg::Rcx, 0);
            self.asm.call_import(ImportSymbol::ExitThread);
        } else {
            self.asm.mov_imm64(Reg::Rdi, 0);
            self.asm.mov_imm64(Reg::Rax, 60); // exit (this thread only)
            self.asm.syscall();
        }

        // Retire a record while its TLS and registry ticket are still owned.
        self.asm.bind_text_label(retire_record);
        self.asm.call_label(labels.close_tlab);
        self.asm.load_local_mutator_word(Reg::R15, o.self_ptr);
        self.asm.load_ptr(Reg::Rax, Reg::R15, o.cells);
        self.asm.bind_text_label(clear);
        self.asm.load_ptr(Reg::Rcx, Reg::R15, o.top);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.jcc_label(Condition::AboveOrEqual, cleared);
        self.asm.call_label(labels.root_pop);
        self.asm.jmp_label(clear);
        self.asm.bind_text_label(cleared);
        if hooks.is_some() {
            flush_mutator_buffers(&mut self.asm);
        }
        self.asm.mov_imm64(Reg::Rdx, 0);
        // A root buffer may be reused, but the native stack it described
        // belongs to the departing thread.
        self.asm.store_ptr(Reg::R15, o.floor, Reg::Rdx);
        self.asm.store_ptr(Reg::R15, o.recover, Reg::Rdx);
        self.asm.store_ptr(Reg::R15, o.state, Reg::Rdx);
        self.asm.store_ptr(Reg::R15, o.running, Reg::Rdx);
        self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.live);
        self.asm.sub_reg_imm8(Reg::Rax, 1);
        self.asm.store_ptr(Reg::Rbx, o.live, Reg::Rax);
        self.asm.ret();

        if let (Some((attach, detach)), Some(h)) = (t.foreign, hooks) {
            const ARCH_PRCTL: u64 = 158;
            let (arch_set, arch_get): (u64, u64) = if self.asm.record_in_gs {
                (0x1001, 0x1004) // ARCH_SET_GS, ARCH_GET_GS
            } else {
                (0x1002, 0x1003) // ARCH_SET_FS, ARCH_GET_FS
            };
            let unavailable = self.asm.create_text_label();
            let cells_ready = self.asm.create_text_label();
            let returned = self.asm.create_text_label();
            // rdi = caller's stack floor. Runtime leaves can use the
            // resulting record until detach removes the TLS binding.
            self.asm.bind_text_label(attach);
            for reg in saved {
                self.asm.push_reg(reg);
            }
            self.asm.mov_reg_reg(Reg::R13, Reg::Rdi);
            load_runtime(&mut self.asm, runtime);
            take_ticket(&mut self.asm, o.gate_next);
            self.asm.mov_reg_reg(Reg::R12, Reg::Rax);
            wait_turn(&mut self.asm, windows_sleep, &o, Reg::R12);
            // A failed late attach must not claim a record or replace native TLS.
            self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.foreign_closed);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, unavailable);
            claim_record(&mut self.asm, unavailable);
            self.asm.load_ptr(Reg::Rax, Reg::R15, o.cells);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, cells_ready);
            self.asm.call_label(map_cells);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, unavailable);
            self.asm.store_ptr(Reg::R15, o.cells, Reg::Rax);
            self.asm.bind_text_label(cells_ready);
            self.asm.store_ptr(Reg::R15, o.top, Reg::Rax);
            self.asm.add_reg_imm32(Reg::Rax, usable);
            self.asm.store_ptr(Reg::R15, o.limit, Reg::Rax);
            if let Some(tls) = windows_tls {
                self.asm.mov_reg_reg(Reg::Rsi, Reg::R15);
                self.asm.call_label(tls.bind);
            } else {
                // Keep the native base private until installing the new
                // one succeeds. Failed admission leaves the slot clean.
                self.asm.push_reg(Reg::R12);
                self.asm.mov_imm64(Reg::Rdi, arch_get);
                self.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
                self.asm.mov_imm64(Reg::Rax, ARCH_PRCTL);
                self.asm.syscall();
                self.asm.pop_reg(Reg::R12);
                self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
                self.asm.jcc_label(Condition::NotEqual, unavailable);
                self.asm.mov_imm64(Reg::Rdi, arch_set);
                self.asm.mov_reg_reg(Reg::Rsi, Reg::R15);
                self.asm.mov_imm64(Reg::Rax, ARCH_PRCTL);
                self.asm.syscall();
                self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
                self.asm.jcc_label(Condition::NotEqual, unavailable);
                self.asm.store_ptr(Reg::R15, o.native_fs, Reg::R12);
            }
            self.asm.store_ptr(Reg::R15, o.floor, Reg::R13);
            publish_record(&mut self.asm);
            self.asm.call_label(t.unblock);
            release(&mut self.asm, windows_sleep, &o);
            self.asm.mov_imm64(Reg::Rax, 1);
            self.asm.jmp_label(returned);
            self.asm.bind_text_label(unavailable);
            release(&mut self.asm, windows_sleep, &o);
            self.asm.mov_imm64(Reg::Rax, 0);
            self.asm.bind_text_label(returned);
            for reg in saved.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();

            self.asm.bind_text_label(detach);
            for reg in saved {
                self.asm.push_reg(reg);
            }
            self.asm.call_label(h.enter_gate);
            load_runtime(&mut self.asm, runtime);
            self.asm.call_label(retire_record);
            if let Some(tls) = windows_tls {
                self.asm.mov_imm64(Reg::Rsi, 0);
                self.asm.call_label(tls.bind);
            } else {
                self.asm.load_ptr(Reg::Rsi, Reg::R15, o.native_fs);
                self.asm.mov_imm64(Reg::Rax, 0);
                self.asm.store_ptr(Reg::R15, o.native_fs, Reg::Rax);
                self.asm.mov_imm64(Reg::Rdi, arch_set);
                self.asm.mov_imm64(Reg::Rax, ARCH_PRCTL);
                self.asm.syscall();
                self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
                self.asm.jcc_label(Condition::NotEqual, failed);
            }
            release(&mut self.asm, windows_sleep, &o);
            self.asm.mov_imm64(Reg::Rdx, i32::MAX as u64);
            park_word(&mut self.asm, windows_sleep, o.live, WAKE);
            for reg in saved.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();
        }

        // ---- block and unblock: leave and re-enter the managed heap. ----
        self.asm.bind_text_label(t.block);
        if hooks.is_some() {
            flush_mutator_buffers(&mut self.asm);
        }
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_local_mutator_word(o.running, Reg::Rax);
        self.asm.ret();

        let retry = self.asm.create_text_label();
        let wait_pause = self.asm.create_text_label();
        let enter = self.asm.create_text_label();
        self.asm.bind_text_label(t.unblock);
        self.asm.push_reg(Reg::Rbx);
        self.asm.push_reg(Reg::Rcx);
        self.asm.push_reg(Reg::R11);
        load_runtime(&mut self.asm, runtime);
        self.asm.bind_text_label(retry);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.store_local_mutator_word(o.running, Reg::Rax);
        self.asm.bytes(&[0x0f, 0xae, 0xf0]); // publish before reading request
        self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.pause_requested);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, enter);
        let args = [Reg::Rdx, Reg::Rsi, Reg::Rdi, Reg::R10];
        for reg in args {
            self.asm.push_reg(reg);
        }
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_local_mutator_word(o.running, Reg::Rax);
        // The futex compares the pause depth before sleeping, so a pause
        // that already ended cannot lose its wakeup.
        self.asm.bind_text_label(wait_pause);
        park_word(&mut self.asm, windows_sleep, o.pause_requested, WAIT);
        self.asm.load_ptr(Reg::Rdx, Reg::Rbx, o.pause_requested);
        self.asm.test_reg_reg(Reg::Rdx, Reg::Rdx);
        self.asm.jcc_label(Condition::NotEqual, wait_pause);
        for reg in args.into_iter().rev() {
            self.asm.pop_reg(reg);
        }
        self.asm.jmp_label(retry);
        self.asm.bind_text_label(enter);
        self.asm.pop_reg(Reg::R11);
        self.asm.pop_reg(Reg::Rcx);
        self.asm.pop_reg(Reg::Rbx);
        self.asm.ret();

        // ---- join: the main thread lets every other thread finish. ----
        let none = self.asm.create_text_label();
        let wait = self.asm.create_text_label();
        let joined = self.asm.create_text_label();
        self.asm.bind_text_label(t.join);
        self.asm.push_reg(Reg::Rbx);
        load_runtime(&mut self.asm, runtime);
        if let Some(h) = hooks {
            // Close admission before even the zero-live fast path. An attach
            // already inside the gate must publish before we count owners.
            self.asm.call_label(h.enter_gate);
            self.asm.mov_imm64(Reg::Rax, 1);
            self.asm.store_ptr(Reg::Rbx, o.foreign_closed, Reg::Rax);
            self.asm.call_label(h.leave_gate);
        }
        self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.live);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, none);
        self.asm.call_label(t.block);
        self.asm.bind_text_label(wait);
        self.asm.load_ptr(Reg::Rax, Reg::Rbx, o.live);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, joined);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rax);
        park_word(&mut self.asm, windows_sleep, o.live, WAIT);
        self.asm.jmp_label(wait);
        self.asm.bind_text_label(joined);
        self.asm.call_label(t.unblock);
        self.asm.bind_text_label(none);
        self.asm.pop_reg(Reg::Rbx);
        self.asm.ret();
    }

    /// Linux leaves for the `--gc=generational` worker thread.
    /// `spawn`: `() -> rax = 1` when a thread now runs `entry` on a fresh
    /// mapped stack (`clone` with a shared address space), else 0; keeps rbx.
    /// `gate`: continue at `spawn` when the process may run on at least
    /// `cpus` CPUs (`sched_getaffinity`), else answer V0 = 0.
    fn emit_generational_linux_cpu_gate(&mut self, gate: TextLabel, spawn: TextLabel, cpus: i32) {
        const WORDS: i32 = 16;
        let word = self.asm.create_text_label();
        let bit = self.asm.create_text_label();
        let next = self.asm.create_text_label();
        let few = self.asm.create_text_label();
        self.asm.bind_text_label(gate);
        self.asm.mov_imm64(Reg::Rax, 0);
        for _ in 0..WORDS {
            self.asm.push_reg(Reg::Rax);
        }
        self.asm.mov_imm64(Reg::Rdi, 0);
        self.asm.mov_imm64(Reg::Rsi, (WORDS * 8) as u64);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsp);
        self.asm.mov_imm64(Reg::Rax, 204); // sched_getaffinity
        self.asm.syscall();
        // A failed call leaves the mask zero: no CPUs counted.
        self.asm.mov_imm64(Reg::Rcx, 0);
        self.asm.mov_imm64(Reg::R8, WORDS as u64);
        self.asm.bind_text_label(word);
        self.asm.pop_reg(Reg::Rax);
        self.asm.bind_text_label(bit);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, next);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rax);
        self.asm.sub_reg_imm8(Reg::Rdx, 1);
        self.asm.and_reg_reg(Reg::Rax, Reg::Rdx);
        self.asm.add_reg_imm32(Reg::Rcx, 1);
        self.asm.jmp_label(bit);
        self.asm.bind_text_label(next);
        self.asm.sub_reg_imm8(Reg::R8, 1);
        self.asm.jcc_label(Condition::NotEqual, word);
        self.asm.cmp_reg_imm32(Reg::Rcx, cpus);
        self.asm.jcc_label(Condition::Below, few);
        self.asm.jmp_label(spawn);
        self.asm.bind_text_label(few);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.ret();
    }

    fn emit_generational_linux_worker_spawn(
        &mut self,
        spawn: TextLabel,
        entry: TextLabel,
        map: TextLabel,
    ) {
        const STACK: u64 = 256 << 10;
        // CLONE_VM | FS | FILES | SIGHAND | THREAD | SYSVSEM
        const FLAGS: u64 = 0x100 | 0x200 | 0x400 | 0x800 | 0x10000 | 0x40000;
        let failed = self.asm.create_text_label();
        let child = self.asm.create_text_label();
        self.asm.bind_text_label(spawn);
        #[cfg(test)]
        if self.gc_test.is_some_and(|test| test.no_worker_thread) {
            // Harness: a worker-build runtime whose worker never starts.
            self.asm.mov_imm64(Reg::Rax, 0);
            self.asm.ret();
        }
        self.asm.push_reg(Reg::Rbx);
        self.asm.mov_imm64(Reg::Rdi, STACK);
        self.asm.call_label(map);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rsi, STACK as i32);
        self.asm.mov_imm64(Reg::Rdi, FLAGS);
        self.asm.mov_imm64(Reg::Rdx, 0);
        self.asm.mov_imm64(Reg::R10, 0);
        self.asm.mov_imm64(Reg::R8, 0);
        self.asm.mov_imm64(Reg::Rax, 56); // clone
        self.asm.syscall();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, child);
        self.asm.jcc_label(Condition::Less, failed);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.pop_reg(Reg::Rbx);
        self.asm.ret();
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.pop_reg(Reg::Rbx);
        self.asm.ret();
        // The child starts on the empty new stack with the parent's
        // registers; it never returns.
        self.asm.bind_text_label(child);
        self.asm.jmp_label(entry);
    }

    /// The collector lock's sleep and wake-up on its `serving` word
    /// (rcx = address, r9 = observed value), keeping every register. The
    /// wait is bounded by a timeout as well as woken by `lock_wake`.
    fn emit_generational_linux_lock_wait(&mut self, wait: TextLabel, wake: TextLabel) {
        const WAIT_NANOSECONDS: u64 = 1_000_000;
        const SAVED: [Reg; 8] = [
            Reg::Rax,
            Reg::Rcx,
            Reg::Rdx,
            Reg::Rsi,
            Reg::Rdi,
            Reg::R8,
            Reg::R10,
            Reg::R11,
        ];
        for (entry, op) in [(wait, 128u64), (wake, 129u64)] {
            self.asm.bind_text_label(entry);
            for reg in SAVED {
                self.asm.push_reg(reg);
            }
            self.asm.mov_reg_reg(Reg::Rdi, Reg::Rcx);
            self.asm.mov_imm64(Reg::Rsi, op);
            if op == 128 {
                self.asm.mov_imm64(Reg::Rax, WAIT_NANOSECONDS);
                self.asm.push_reg(Reg::Rax); // tv_nsec
                self.asm.mov_imm64(Reg::Rax, 0);
                self.asm.push_reg(Reg::Rax); // tv_sec
                self.asm.mov_reg_reg(Reg::R10, Reg::Rsp);
                self.asm.mov_reg_reg(Reg::Rdx, Reg::R9);
            } else {
                self.asm.mov_imm64(Reg::Rdx, i32::MAX as u64);
            }
            self.asm.mov_imm64(Reg::Rax, 202); // futex
            self.asm.syscall();
            if op == 128 {
                self.asm.pop_reg(Reg::Rax);
                self.asm.pop_reg(Reg::Rax);
            }
            for reg in SAVED.into_iter().rev() {
                self.asm.pop_reg(reg);
            }
            self.asm.ret();
        }
    }

    /// `futex(FUTEX_WAIT_PRIVATE)` on (rdi = u32 address, rsi = expected),
    /// bounded by a timeout.
    fn emit_generational_linux_worker_park(&mut self, park: TextLabel, milliseconds: u64) {
        // park: futex(FUTEX_WAIT_PRIVATE) with a relative timeout, so the
        // mutator never has to issue a wake-up system call.
        self.asm.bind_text_label(park);
        self.asm.mov_imm64(Reg::Rax, milliseconds * 1_000_000);
        self.asm.push_reg(Reg::Rax); // tv_nsec
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.push_reg(Reg::Rax); // tv_sec
        self.asm.mov_reg_reg(Reg::R10, Reg::Rsp);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsi);
        self.asm.mov_imm64(Reg::Rsi, 128);
        self.asm.mov_imm64(Reg::Rax, 202); // futex
        self.asm.syscall();
        self.asm.pop_reg(Reg::Rax);
        self.asm.pop_reg(Reg::Rax);
        self.asm.ret();
    }

    /// `write(fd, bytes)` for a heap string without handing the kernel a
    /// managed address: copy at most `COPY_OUT_BYTES` at a time into the
    /// runtime's native buffer and write from there. Like the legacy path it
    /// issues one `write` per chunk. rax = payload, rdi = fd.
    fn emit_generational_write_heap_string(&mut self, entry: TextLabel, runtime: DataLabel) {
        use gc_codegen::production::{COPY_OUT_BYTES, copy_out_offset};
        let chunk = self.asm.create_text_label();
        let sized = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(entry);
        self.asm.push_reg(Reg::Rbx);
        self.asm.push_reg(Reg::R12);
        self.asm.push_reg(Reg::R13);
        self.asm.mov_reg_reg(Reg::R12, Reg::Rdi);
        // A null heap string writes `null`, from a static object of the same
        // `[len][bytes]` layout.
        let non_null = self.asm.create_text_label();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, non_null);
        let null_text = self.asm.data_label_with_bytes(&{
            let mut bytes = 4i64.to_le_bytes().to_vec();
            bytes.extend_from_slice(b"null");
            bytes
        });
        self.asm.mov_data_addr(Reg::Rax, null_text);
        self.asm.bind_text_label(non_null);
        self.asm.load_ptr(Reg::R13, Reg::Rax, 0);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rbx, 8);
        self.asm.bind_text_label(chunk);
        self.asm.test_reg_reg(Reg::R13, Reg::R13);
        self.asm.jcc_label(Condition::Equal, done);
        self.asm.mov_imm64(Reg::Rcx, COPY_OUT_BYTES);
        self.asm.cmp_reg_reg(Reg::R13, Reg::Rcx);
        self.asm.jcc_label(Condition::AboveOrEqual, sized);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::R13);
        self.asm.bind_text_label(sized);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rbx);
        self.asm.mov_data_addr(Reg::Rdi, runtime);
        self.asm.load_ptr(Reg::Rdi, Reg::Rdi, 0);
        self.asm.add_reg_imm32(Reg::Rdi, copy_out_offset());
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rcx);
        self.asm.add_reg_reg(Reg::Rbx, Reg::Rcx);
        self.asm.sub_reg_reg(Reg::R13, Reg::Rcx);
        self.asm.rep_movsb();
        self.asm.mov_data_addr(Reg::Rsi, runtime);
        self.asm.load_ptr(Reg::Rsi, Reg::Rsi, 0);
        self.asm.add_reg_imm32(Reg::Rsi, copy_out_offset());
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        if self.is_windows {
            self.asm.call_label(self.windows_runtime().win_write);
            // A console leaves a character that ends in the next chunk.
            self.asm.cmp_reg_imm8(Reg::Rax, 0);
            self.asm.jcc_label(Condition::LessEqual, chunk);
            self.asm.sub_reg_reg(Reg::Rdx, Reg::Rax);
            self.asm.sub_reg_reg(Reg::Rbx, Reg::Rdx);
            self.asm.add_reg_reg(Reg::R13, Reg::Rdx);
        } else {
            self.emit_syscall_number(PlatformSyscall::Write);
            self.asm.syscall();
        }
        self.asm.jmp_label(chunk);
        self.asm.bind_text_label(done);
        self.asm.pop_reg(Reg::R13);
        self.asm.pop_reg(Reg::R12);
        self.asm.pop_reg(Reg::Rbx);
        self.asm.ret();
    }

    /// Keep the string rooted across blocking writes. Regular
    /// files can pin the string; other writes use the stack buffer.
    /// rax = 0, or a negative error number.
    fn emit_parallel_heap_write(
        &mut self,
        entry: TextLabel,
        threads: GenerationalThreads,
        labels: &gc_codegen::production::Labels<TextLabel>,
    ) {
        let bytes = gc_codegen::production::COPY_OUT_BYTES as i32;
        let chunk = self.asm.create_text_label();
        let sized = self.asm.create_text_label();
        let write = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.bind_text_label(entry);
        for reg in [Reg::Rbx, Reg::R12, Reg::R13] {
            self.asm.push_reg(reg);
        }
        self.asm.mov_reg_reg(Reg::R12, Reg::Rdi);
        self.asm.load_ptr(Reg::R13, Reg::Rax, 0);
        self.asm.push_reg(Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rsp);
        self.asm.call_label(labels.root_adopt);
        self.asm.sub_reg_imm32(Reg::Rsp, bytes);
        self.asm.mov_imm64(Reg::Rbx, 8);
        if labels.mutators.is_some() {
            self.emit_pinned_regular_heap_write(threads, labels, chunk, done);
        }
        self.asm.bind_text_label(chunk);
        self.asm.test_reg_reg(Reg::R13, Reg::R13);
        self.asm.jcc_label(Condition::Equal, done);
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, bytes);
        self.asm.call_label(labels.root_load);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rax);
        self.asm.add_reg_reg(Reg::Rsi, Reg::Rbx);
        self.asm.mov_imm64(Reg::Rcx, bytes as u64);
        self.asm.cmp_reg_reg(Reg::R13, Reg::Rcx);
        self.asm.jcc_label(Condition::AboveOrEqual, sized);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::R13);
        self.asm.bind_text_label(sized);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rcx);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rsp);
        self.asm.rep_movsb();
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rsp);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        self.asm.bind_text_label(write);
        if self.is_windows {
            let write = self.windows_runtime().win_write;
            Self::emit_blocking_win_call_with(&mut self.asm, write, Some(threads));
        } else {
            self.emit_syscall_number(PlatformSyscall::Write);
            Self::emit_blocking_syscall_with(&mut self.asm, Some(threads));
            self.asm.cmp_reg_imm8(Reg::Rax, -4); // EINTR
            self.asm.jcc_label(Condition::Equal, write);
        }
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::LessEqual, done);
        self.asm.add_reg_reg(Reg::Rbx, Reg::Rax);
        self.asm.sub_reg_reg(Reg::R13, Reg::Rax);
        self.asm.jmp_label(chunk);
        self.asm.bind_text_label(done);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rax);
        self.asm.call_label(labels.root_pop);
        // Something is left only after an error, or a write without progress.
        let ended = self.asm.create_text_label();
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.test_reg_reg(Reg::R13, Reg::R13);
        self.asm.jcc_label(Condition::Equal, ended);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rbx);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, ended);
        self.asm.mov_imm64(Reg::Rax, (-5i64) as u64); // EIO
        self.asm.bind_text_label(ended);
        self.asm.add_reg_imm32(Reg::Rsp, bytes + 8);
        for reg in [Reg::R13, Reg::R12, Reg::Rbx] {
            self.asm.pop_reg(reg);
        }
        self.asm.ret();
    }

    /// Attempt direct writes only for regular files. Holding
    /// a pin across a write to a pipe could delay a Full collection
    /// needed by the consumer. Each regular-file syscall owns one pin.
    fn emit_pinned_regular_heap_write(
        &mut self,
        threads: GenerationalThreads,
        labels: &gc_codegen::production::Labels<TextLabel>,
        fallback: TextLabel,
        done: TextLabel,
    ) {
        const AT_EMPTY_PATH: u64 = 0x1000;
        const STAT_MODE: i32 = 24;
        const FILE_TYPE_DISK: i8 = 1;
        const MAX_WRITE: u64 = 64 * 1024;
        let bytes = gc_codegen::production::COPY_OUT_BYTES as i32;
        let next = self.asm.create_text_label();
        let sized = self.asm.create_text_label();

        self.asm.cmp_reg_imm32(Reg::R13, bytes);
        self.asm.jcc_label(Condition::Below, fallback);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        if self.is_windows {
            let file_type = self.windows_runtime().win_output_file_type;
            Self::emit_blocking_win_call_with(&mut self.asm, file_type, Some(threads));
            self.asm.cmp_reg_imm8(Reg::Rax, FILE_TYPE_DISK);
        } else {
            let empty = self.asm.data_label_with_bytes(&[0]);
            self.asm.mov_data_addr(Reg::Rsi, empty);
            self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsp);
            self.asm.mov_imm64(Reg::R10, AT_EMPTY_PATH);
            self.emit_syscall_number(PlatformSyscall::Newfstatat);
            Self::emit_blocking_syscall_with(&mut self.asm, Some(threads));
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, fallback);
            self.asm.load_ptr(Reg::Rax, Reg::Rsp, STAT_MODE);
            self.asm
                .and_reg_imm32(Reg::Rax, self.platform.stat_file_type_mask() as i32);
            self.asm
                .cmp_reg_imm32(Reg::Rax, self.platform.stat_regular_file_type() as i32);
        }
        self.asm.jcc_label(Condition::NotEqual, fallback);

        self.asm.bind_text_label(next);
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, bytes);
        self.asm.call_label(labels.pin_begin);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, fallback);
        self.asm.push_reg(Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::Rax);
        self.asm.add_reg_reg(Reg::Rsi, Reg::Rbx);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R12);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::R13);
        self.asm.cmp_reg_imm32(Reg::Rdx, MAX_WRITE as i32);
        self.asm.jcc_label(Condition::Below, sized);
        self.asm.mov_imm64(Reg::Rdx, MAX_WRITE);
        self.asm.bind_text_label(sized);
        if self.is_windows {
            let write = self.windows_runtime().win_write;
            Self::emit_blocking_win_call_with(&mut self.asm, write, Some(threads));
        } else {
            self.emit_syscall_number(PlatformSyscall::Write);
            Self::emit_blocking_syscall_with(&mut self.asm, Some(threads));
        }
        self.asm.push_reg(Reg::Rax);
        self.asm.load_ptr(Reg::Rax, Reg::Rsp, 8);
        self.asm.call_label(labels.pin_end);
        self.asm.pop_reg(Reg::Rax);
        self.asm.add_reg_imm32(Reg::Rsp, 8);
        if !self.is_windows {
            self.asm.cmp_reg_imm8(Reg::Rax, -4); // EINTR
            self.asm.jcc_label(Condition::Equal, next);
        }
        self.asm.cmp_reg_imm8(Reg::Rax, 0);
        self.asm.jcc_label(Condition::LessEqual, done);
        self.asm.add_reg_reg(Reg::Rbx, Reg::Rax);
        self.asm.sub_reg_reg(Reg::R13, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, next);
        self.asm.jmp_label(done);
    }

    pub(crate) fn load_fast(&self) -> LoadFast {
        let runtime = self.gc_gen.as_ref().expect("generational runtime");
        let o = gc_codegen::production::thread_offsets();
        let record = match (self.is_windows, runtime.windows_tls) {
            (false, _) => LoadRecord::Fs,
            (true, Some(tls)) => LoadRecord::WindowsTeb(tls.index),
            (true, None) => LoadRecord::Runtime(runtime.data.runtime),
        };
        LoadFast {
            record,
            load_bad: o.load_bad,
            heap_base: o.heap_base,
            threads: o.threads,
            field_load: runtime.labels.field_load,
            check: runtime
                .labels
                .verify_heap
                .then_some(runtime.labels.field_load_check),
        }
    }

    pub(crate) fn store_fast(&self) -> StoreFast {
        let runtime = self.gc_gen.as_ref().expect("generational runtime");
        let o = gc_codegen::production::thread_offsets();
        let record = match (self.is_windows, runtime.windows_tls) {
            (false, _) => LoadRecord::Fs,
            (true, Some(tls)) => LoadRecord::WindowsTeb(tls.index),
            (true, None) => LoadRecord::Runtime(runtime.data.runtime),
        };
        StoreFast {
            record,
            store_bad: o.store_bad,
            heap_base: o.heap_base,
            page_metadata: o.page_metadata,
            field_color: o.field_color,
            threads: o.threads,
            heap_pages: self.gc_options.geometry.payload_pages() as i32,
            field_store: self.gc_store_pointer,
            check: runtime
                .labels
                .verify_heap
                .then_some(runtime.labels.field_store_check),
            fresh: false,
        }
    }
}
