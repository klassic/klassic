//! The Windows shims behind directory listings and child processes, for the
//! generator. They answer like the Linux system calls their callers
//! are written for: arguments in rdi, rsi and rdx, a negative number in rax
//! on failure, every other register kept.

use super::{Assembler, Condition, DataLabel, ImportSymbol, Reg, Reg8, TextLabel, X64Runtime};

/// Labels of the shims in this file.
#[derive(Clone, Copy, Debug)]
pub(super) struct WindowsSystem {
    /// (path) -> listing
    pub(super) open_directory: TextLabel,
    /// (listing, buffer, length) -> bytes of `struct linux_dirent64` records
    pub(super) directory_entries: TextLabel,
    /// (listing)
    pub(super) close_directory: TextLabel,
    /// () -> reading end in the low half, writing end in the high half
    pub(super) pipe: TextLabel,
    /// (command line, output pipe, error pipe, input pipe in r10) -> process.
    /// Closes the ends of the pipes that the process gets; see
    /// `Machine::os_start_program`. Fails with the number of the Windows error.
    pub(super) start_program: TextLabel,
    /// (`struct pollfd[2]`) -> 1 once either can be read
    pub(super) poll: TextLabel,
    /// (process, status cell): the status is the exit code itself
    pub(super) wait_process: TextLabel,
    /// Held while a pipe can be inherited, so that no other child gets it.
    start_lock: DataLabel,
}

impl WindowsSystem {
    pub(super) fn new(asm: &mut Assembler) -> Self {
        Self {
            open_directory: asm.create_text_label(),
            directory_entries: asm.create_text_label(),
            close_directory: asm.create_text_label(),
            pipe: asm.create_text_label(),
            start_program: asm.create_text_label(),
            poll: asm.create_text_label(),
            wait_process: asm.create_text_label(),
            start_lock: asm.data_label_with_i64s(&[0]),
        }
    }
}

/// An open listing: the search handle, whether an entry waits in the
/// `WIN32_FIND_DATAA`, and that structure. The pattern is only needed to open.
const LISTING_HANDLE: i32 = 0;
const LISTING_WAITING: i32 = 8;
const LISTING_ENTRY: i32 = 16;
const LISTING_NAME: i32 = LISTING_ENTRY + 44;
const LISTING_PATTERN: i32 = 512;
const LISTING_BYTES: u64 = 8192;
/// Longest path of a directory to list.
const DIRECTORY_PATH_BYTES: i32 = 4096;

/// `struct linux_dirent64`.
const RECORD_LENGTH: i32 = 16;
const RECORD_NAME: i32 = 19;
/// More than any record takes: a name has at most 259 bytes.
const RECORD_BYTES: i32 = 288;

impl X64Runtime {
    pub(super) fn emit_windows_system_runtime(&mut self) {
        self.emit_win_open_directory();
        self.emit_win_directory_entries();
        self.emit_win_close_directory();
        self.emit_win_pipe();
        self.emit_win_start_program();
        self.emit_win_poll();
        self.emit_win_wait_process();
    }

    fn begin_win_shim(&mut self, label: TextLabel, frame: i32) {
        self.asm.bind_text_label(label);
        self.asm.push_reg(Reg::Rbp);
        self.asm.mov_reg_reg(Reg::Rbp, Reg::Rsp);
        self.emit_win_shim_save_registers();
        self.emit_win_shim_align_stack(frame);
    }

    /// `call_import` for a function that answers with 32 bits.
    fn call_import_u32(&mut self, symbol: ImportSymbol) {
        self.asm.call_import(symbol);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
    }

    fn store_frame_imm(&mut self, offset: i32, value: u64) {
        self.asm.mov_imm64(Reg::Rax, value);
        self.asm.store_ptr_disp32(Reg::Rsp, offset, Reg::Rax);
    }

    fn close_frame_handle(&mut self, offset: i32) {
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, offset);
        self.asm.call_import(ImportSymbol::CloseHandle);
    }

    /// Release the listing at rbx.
    fn free_listing(&mut self) {
        const MEM_RELEASE: u64 = 0x8000;
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rbx);
        self.asm.mov_imm64(Reg::Rdx, 0);
        self.asm.mov_imm64(Reg::R8, MEM_RELEASE);
        self.asm.call_import(ImportSymbol::VirtualFree);
    }

    fn emit_win_open_directory(&mut self) {
        const MEM_COMMIT_RESERVE: u64 = 0x1000 | 0x2000;
        const PAGE_READWRITE: u64 = 0x04;
        const INVALID_HANDLE_VALUE: i8 = -1;
        const PATH: i32 = 0x20;
        let label = self.windows_runtime().system.open_directory;
        self.begin_win_shim(label, 0x30);
        let failed = self.asm.create_text_label();
        let free = self.asm.create_text_label();
        let done = self.asm.create_text_label();

        // The empty path names nothing; its pattern would list the root.
        self.asm.movzx_byte_disp32(Reg::Rax, Reg::Rdi, 0);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.store_ptr_disp32(Reg::Rsp, PATH, Reg::Rdi);
        self.asm.mov_imm64(Reg::Rcx, 0);
        self.asm.mov_imm64(Reg::Rdx, LISTING_BYTES);
        self.asm.mov_imm64(Reg::R8, MEM_COMMIT_RESERVE);
        self.asm.mov_imm64(Reg::R9, PAGE_READWRITE);
        self.asm.call_import(ImportSymbol::VirtualAlloc);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rax);

        // The pattern: the path, a separator unless it ends in one or in the
        // colon of a drive, and `*`. The mapping is zero after it.
        let copy = self.asm.create_text_label();
        let copied = self.asm.create_text_label();
        let separated = self.asm.create_text_label();
        self.asm.load_ptr_disp32(Reg::Rsi, Reg::Rsp, PATH);
        self.asm.lea_disp32(Reg::Rdi, Reg::Rbx, LISTING_PATTERN);
        self.asm.mov_imm64(Reg::R8, 0);
        self.asm.bind_text_label(copy);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, copied);
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::R8, Reg8::Al);
        self.asm.mov_reg_reg(Reg::R9, Reg::Rax);
        self.asm.inc_reg(Reg::R8);
        self.asm.cmp_reg_imm32(Reg::R8, DIRECTORY_PATH_BYTES);
        self.asm.jcc_label(Condition::Equal, free);
        self.asm.jmp_label(copy);
        self.asm.bind_text_label(copied);
        for end in *b"/\\:" {
            self.asm.cmp_reg_imm8(Reg::R9, end as i8);
            self.asm.jcc_label(Condition::Equal, separated);
        }
        self.asm.mov_imm64(Reg::Rax, u64::from(b'\\'));
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::R8, Reg8::Al);
        self.asm.inc_reg(Reg::R8);
        self.asm.bind_text_label(separated);
        self.asm.mov_imm64(Reg::Rax, u64::from(b'*'));
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::R8, Reg8::Al);

        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rbx, LISTING_ENTRY);
        self.asm.call_import(ImportSymbol::FindFirstFileA);
        self.asm.cmp_reg_imm8(Reg::Rax, INVALID_HANDLE_VALUE);
        self.asm.jcc_label(Condition::Equal, free);
        self.asm
            .store_ptr_disp32(Reg::Rbx, LISTING_HANDLE, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm
            .store_ptr_disp32(Reg::Rbx, LISTING_WAITING, Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rbx);
        self.asm.jmp_label(done);

        self.asm.bind_text_label(free);
        self.free_listing();
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    fn emit_win_directory_entries(&mut self) {
        const BUFFER: i32 = 0x20;
        const USED: i32 = 0x28;
        const LENGTH: i32 = 0x30;
        const ERROR_NO_MORE_FILES: i32 = 18;
        let label = self.windows_runtime().system.directory_entries;
        self.begin_win_shim(label, 0x40);
        let entry = self.asm.create_text_label();
        let waiting = self.asm.create_text_label();
        let copy = self.asm.create_text_label();
        let full = self.asm.create_text_label();
        let done = self.asm.create_text_label();

        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rdi);
        self.asm.store_ptr_disp32(Reg::Rsp, BUFFER, Reg::Rsi);
        self.asm.store_ptr_disp32(Reg::Rsp, LENGTH, Reg::Rdx);
        self.store_frame_imm(USED, 0);

        self.asm.bind_text_label(entry);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, USED);
        self.asm.add_reg_imm32(Reg::Rax, RECORD_BYTES);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, LENGTH);
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.jcc_label(Condition::Above, full);
        self.asm
            .load_ptr_disp32(Reg::Rax, Reg::Rbx, LISTING_WAITING);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, waiting);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rbx, LISTING_HANDLE);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rbx, LISTING_ENTRY);
        self.call_import_u32(ImportSymbol::FindNextFileA);
        self.asm.jcc_label(Condition::NotEqual, waiting);
        self.call_import_u32(ImportSymbol::GetLastError);
        self.asm.cmp_reg_imm32(Reg::Rax, ERROR_NO_MORE_FILES);
        self.asm.jcc_label(Condition::Equal, full);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.jmp_label(done);

        // One record: a file number, which only has to differ from 0, the
        // length, and the name with its zero.
        self.asm.bind_text_label(waiting);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm
            .store_ptr_disp32(Reg::Rbx, LISTING_WAITING, Reg::Rax);
        self.asm.load_ptr_disp32(Reg::Rdi, Reg::Rsp, BUFFER);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, USED);
        self.asm.add_reg_reg(Reg::Rdi, Reg::Rcx);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.store_ptr_disp32(Reg::Rdi, 0, Reg::Rax);
        self.asm.lea_disp32(Reg::Rsi, Reg::Rbx, LISTING_NAME);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rdi, RECORD_NAME);
        self.asm.mov_imm64(Reg::R8, 0);
        self.asm.bind_text_label(copy);
        self.asm.movzx_byte_indexed(Reg::Rax, Reg::Rsi, Reg::R8);
        self.asm.mov_byte_indexed_reg8(Reg::Rdx, Reg::R8, Reg8::Al);
        self.asm.inc_reg(Reg::R8);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, copy);
        self.asm.add_reg_imm32(Reg::R8, RECORD_NAME);
        self.asm.mov_reg_reg(Reg::Rax, Reg::R8);
        self.asm.mov_imm64(Reg::Rcx, RECORD_LENGTH as u64);
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::Rcx, Reg8::Al);
        self.asm.shr_reg_imm8(Reg::Rax, 8);
        self.asm.inc_reg(Reg::Rcx);
        self.asm.mov_byte_indexed_reg8(Reg::Rdi, Reg::Rcx, Reg8::Al);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, USED);
        self.asm.add_reg_reg(Reg::Rax, Reg::R8);
        self.asm.store_ptr_disp32(Reg::Rsp, USED, Reg::Rax);
        self.asm.jmp_label(entry);

        self.asm.bind_text_label(full);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, USED);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    fn emit_win_close_directory(&mut self) {
        let label = self.windows_runtime().system.close_directory;
        self.begin_win_shim(label, 0x20);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rdi);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rbx, LISTING_HANDLE);
        self.asm.call_import(ImportSymbol::FindClose);
        self.free_listing();
        self.asm.mov_imm64(Reg::Rax, 0);
        self.emit_win_shim_epilogue();
    }

    /// Windows keeps handles within 32 bits, so two fit one register.
    fn emit_win_pipe(&mut self) {
        const READ: i32 = 0x20;
        const WRITE: i32 = 0x28;
        let label = self.windows_runtime().system.pipe;
        self.begin_win_shim(label, 0x30);
        self.asm.lea_disp32(Reg::Rcx, Reg::Rsp, READ);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rsp, WRITE);
        self.asm.mov_imm64(Reg::R8, 0); // not inherited
        self.asm.mov_imm64(Reg::R9, 0); // the usual size
        self.call_import_u32(ImportSymbol::CreatePipe);
        let failed = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.load_u32_ptr_disp32(Reg::Rcx, Reg::Rsp, WRITE);
        self.asm.shl_reg_imm8(Reg::Rcx, 32);
        self.asm.load_u32_ptr_disp32(Reg::Rax, Reg::Rsp, READ);
        self.asm.or_reg_reg(Reg::Rax, Reg::Rcx);
        self.asm.jmp_label(done);
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.asm.bind_text_label(done);
        self.emit_win_shim_epilogue();
    }

    fn emit_win_start_program(&mut self) {
        const INHERIT_HANDLES: i32 = 0x20; // the fifth argument on
        const CREATION_FLAGS: i32 = 0x28;
        const ENVIRONMENT: i32 = 0x30;
        const DIRECTORY: i32 = 0x38;
        const STARTUP: i32 = 0x40;
        const PROCESS: i32 = 0x48;
        const PROCESS_INFORMATION: i32 = 0x50; // 24 bytes
        const OUTPUT: i32 = 0x68;
        const ERRORS: i32 = 0x70;
        const RESULT: i32 = 0x78;
        const COMMAND: i32 = 0x80;
        const STARTUP_INFO: i32 = 0x90; // STARTUPINFOA, 104 bytes
        const STARTUP_INFO_BYTES: i32 = 104;
        const INPUT: i32 = 0x88;
        const FRAME: i32 = 0x100;
        const FLAGS: i32 = STARTUP_INFO + 60;
        const STANDARD_HANDLES: i32 = STARTUP_INFO + 80;
        const STARTF_USESTDHANDLES: u64 = 0x100;
        const HANDLE_FLAG_INHERIT: u64 = 1;
        let windows = self.windows_runtime();
        let (label, lock) = (windows.system.start_program, windows.system.start_lock);
        let (stdin, stderr) = (windows.stdin_handle, windows.stderr_handle);
        self.begin_win_shim(label, FRAME);
        self.asm.store_ptr_disp32(Reg::Rsp, COMMAND, Reg::Rdi);
        self.asm.shr_reg_imm8(Reg::Rsi, 32);
        self.asm.store_ptr_disp32(Reg::Rsp, OUTPUT, Reg::Rsi);
        self.asm.shr_reg_imm8(Reg::Rdx, 32);
        self.asm.store_ptr_disp32(Reg::Rsp, ERRORS, Reg::Rdx);
        self.asm.mov_u32_reg_reg(Reg::R10, Reg::R10);
        self.asm.store_ptr_disp32(Reg::Rsp, INPUT, Reg::R10);
        self.asm.store_ptr_disp32(Reg::Rsp, DIRECTORY, Reg::R8);
        self.asm.store_ptr_disp32(Reg::Rsp, ENVIRONMENT, Reg::R9);
        self.asm.mov_data_addr(Reg::Rcx, lock);
        self.asm.call_import(ImportSymbol::AcquireSRWLockExclusive);

        for offset in (0..STARTUP_INFO_BYTES).step_by(8) {
            self.store_frame_imm(STARTUP_INFO + offset, 0);
        }
        self.store_frame_imm(STARTUP_INFO, STARTUP_INFO_BYTES as u64);
        self.asm.mov_imm64(Reg::Rax, STARTF_USESTDHANDLES);
        self.asm.store_u32_ptr_disp32(Reg::Rsp, FLAGS, Reg::Rax);
        for (index, (handle, own)) in [(INPUT, Some(stdin)), (OUTPUT, None), (ERRORS, Some(stderr))]
            .into_iter()
            .enumerate()
        {
            let place = STANDARD_HANDLES + 8 * index as i32;
            let next = self.asm.create_text_label();
            if let Some(own) = own {
                self.asm.mov_data_addr(Reg::Rax, own);
                self.asm.load_ptr_disp32(Reg::Rax, Reg::Rax, 0);
                self.asm.store_ptr_disp32(Reg::Rsp, place, Reg::Rax);
            }
            self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, handle);
            self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
            self.asm.jcc_label(Condition::Equal, next);
            self.asm.store_ptr_disp32(Reg::Rsp, place, Reg::Rcx);
            self.asm.mov_imm64(Reg::Rdx, HANDLE_FLAG_INHERIT);
            self.asm.mov_imm64(Reg::R8, HANDLE_FLAG_INHERIT);
            self.asm.call_import(ImportSymbol::SetHandleInformation);
            self.asm.bind_text_label(next);
        }

        self.store_frame_imm(CREATION_FLAGS, 0);
        self.store_frame_imm(INHERIT_HANDLES, 1);
        for (argument, structure) in [(STARTUP, STARTUP_INFO), (PROCESS, PROCESS_INFORMATION)] {
            self.asm.lea_disp32(Reg::Rax, Reg::Rsp, structure);
            self.asm.store_ptr_disp32(Reg::Rsp, argument, Reg::Rax);
        }
        // Without a separate name the first word is looked up, in `PATH` too.
        self.asm.mov_imm64(Reg::Rcx, 0);
        self.asm.load_ptr_disp32(Reg::Rdx, Reg::Rsp, COMMAND);
        self.asm.mov_imm64(Reg::R8, 0);
        self.asm.mov_imm64(Reg::R9, 0);
        self.call_import_u32(ImportSymbol::CreateProcessA);
        let failed = self.asm.create_text_label();
        let answered = self.asm.create_text_label();
        self.asm.jcc_label(Condition::Equal, failed);
        self.close_frame_handle(PROCESS_INFORMATION + 8); // the first thread
        self.asm
            .load_ptr_disp32(Reg::Rax, Reg::Rsp, PROCESS_INFORMATION);
        self.asm.jmp_label(answered);
        self.asm.bind_text_label(failed);
        self.call_import_u32(ImportSymbol::GetLastError);
        self.asm.neg_reg(Reg::Rax);
        self.asm.bind_text_label(answered);
        self.asm.store_ptr_disp32(Reg::Rsp, RESULT, Reg::Rax);

        for (handle, other) in [(INPUT, None), (ERRORS, Some(OUTPUT)), (OUTPUT, None)] {
            let next = self.asm.create_text_label();
            self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, handle);
            self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
            self.asm.jcc_label(Condition::Equal, next);
            if let Some(other) = other {
                self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, other);
                self.asm.cmp_reg_reg(Reg::Rcx, Reg::Rax);
                self.asm.jcc_label(Condition::Equal, next);
            }
            self.close_frame_handle(handle);
            self.asm.bind_text_label(next);
        }
        self.asm.mov_data_addr(Reg::Rcx, lock);
        self.asm.call_import(ImportSymbol::ReleaseSRWLockExclusive);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, RESULT);
        self.emit_win_shim_epilogue();
    }

    /// Windows cannot wait for a pipe to have something in it. With one pipe
    /// left there is no need to: reading it waits. With two, look again every
    /// millisecond.
    fn emit_win_poll(&mut self) {
        const AVAILABLE: i32 = 0x30;
        const EVENTS_PRESENT: i32 = 6;
        const POLL_RECORD_BYTES: i32 = 8;
        let label = self.windows_runtime().system.poll;
        self.begin_win_shim(label, 0x40);
        let look = self.asm.create_text_label();
        let done = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rdi);
        for (one, other) in [(0, POLL_RECORD_BYTES), (POLL_RECORD_BYTES, 0)] {
            let open = self.asm.create_text_label();
            self.asm.load_u32_ptr_disp32(Reg::Rax, Reg::Rbx, other);
            self.asm.movsxd_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.cmp_reg_imm8(Reg::Rax, -1);
            self.asm.jcc_label(Condition::NotEqual, open);
            self.mark_readable(one + EVENTS_PRESENT);
            self.asm.jmp_label(done);
            self.asm.bind_text_label(open);
        }
        self.asm.bind_text_label(look);
        for record in [0, POLL_RECORD_BYTES] {
            let readable = self.asm.create_text_label();
            let nothing = self.asm.create_text_label();
            self.asm.load_u32_ptr_disp32(Reg::Rcx, Reg::Rbx, record);
            self.asm.mov_imm64(Reg::Rdx, 0);
            self.asm.mov_imm64(Reg::R8, 0);
            self.asm.mov_imm64(Reg::R9, 0);
            self.store_frame_imm(AVAILABLE, 0);
            self.asm.lea_disp32(Reg::Rax, Reg::Rsp, AVAILABLE);
            self.asm.store_ptr_disp32(Reg::Rsp, 0x20, Reg::Rax);
            self.store_frame_imm(0x28, 0);
            self.call_import_u32(ImportSymbol::PeekNamedPipe);
            // A pipe whose writers are gone fails here; reading it answers
            // at once.
            self.asm.jcc_label(Condition::Equal, readable);
            self.asm.load_u32_ptr_disp32(Reg::Rax, Reg::Rsp, AVAILABLE);
            self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.jcc_label(Condition::Equal, nothing);
            self.asm.bind_text_label(readable);
            self.mark_readable(record + EVENTS_PRESENT);
            self.asm.jmp_label(done);
            self.asm.bind_text_label(nothing);
        }
        self.asm.mov_imm64(Reg::Rcx, 1);
        self.asm.call_import(ImportSymbol::Sleep);
        self.asm.jmp_label(look);
        self.asm.bind_text_label(done);
        self.asm.mov_imm64(Reg::Rax, 1);
        self.emit_win_shim_epilogue();
    }

    fn mark_readable(&mut self, offset: i32) {
        self.asm.mov_imm64(Reg::Rax, 1);
        self.asm.mov_imm64(Reg::Rcx, offset as u64);
        self.asm.mov_byte_indexed_reg8(Reg::Rbx, Reg::Rcx, Reg8::Al);
    }

    fn emit_win_wait_process(&mut self) {
        const INFINITE: u64 = 0xffff_ffff;
        const PROCESS: i32 = 0x20;
        const RESULT: i32 = 0x28;
        let label = self.windows_runtime().system.wait_process;
        self.begin_win_shim(label, 0x30);
        let failed = self.asm.create_text_label();
        let answered = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rsi);
        self.asm.store_ptr_disp32(Reg::Rsp, PROCESS, Reg::Rdi);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.mov_imm64(Reg::Rdx, INFINITE);
        self.call_import_u32(ImportSymbol::WaitForSingleObject);
        self.asm.jcc_label(Condition::NotEqual, failed);
        self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rsp, PROCESS);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rbx);
        self.call_import_u32(ImportSymbol::GetExitCodeProcess);
        self.asm.jcc_label(Condition::Equal, failed);
        self.store_frame_imm(RESULT, 0);
        self.asm.jmp_label(answered);
        self.asm.bind_text_label(failed);
        self.store_frame_imm(RESULT, u64::MAX);
        self.asm.bind_text_label(answered);
        self.close_frame_handle(PROCESS);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::Rsp, RESULT);
        self.emit_win_shim_epilogue();
    }
}
