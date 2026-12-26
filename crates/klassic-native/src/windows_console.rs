//! Text on a Windows console.
//!
//! `WriteFile` and `ReadFile` take the bytes of a console for text in its code
//! page, which is 932 on a Japanese system and never UTF-8 unless somebody
//! changed it. The console's own functions take UTF-16 whatever the code page
//! is. The shims for `write` and `read` call them where a standard handle is a
//! console; files and pipes get the bytes as they are.

use crate::x64_asm::{Condition, ImportSymbol, Reg};
use crate::x64_runtime::X64Runtime;

const CP_UTF8: u64 = 65001;

/// UTF-8 bytes converted at once. The buffer for them stays below a page, as
/// the system extends a stack page by page.
const PIECE: u64 = 1024;

/// In a shim's frame, above the shadow space and the arguments of a call.
const RESULT: i32 = 64;
const TAKEN: i32 = 72;
const WIDE: i32 = 80;
const FRAME: i32 = WIDE + 2 * PIECE as i32;

/// Bytes of the longest character.
const LONGEST: i32 = 4;

impl X64Runtime {
    /// Note which standard handles are consoles. In `win_init`, whose frame
    /// has the shadow space only.
    pub(crate) fn emit_find_consoles(&mut self) {
        self.asm.sub_reg_imm32(Reg::Rsp, 16);
        let windows = self.windows_runtime();
        for (index, handle) in [windows.stdout_handle, windows.stderr_handle]
            .into_iter()
            .enumerate()
        {
            self.asm.mov_data_addr(Reg::Rcx, handle);
            self.asm.load_ptr_disp32(Reg::Rcx, Reg::Rcx, 0);
            self.asm.lea_disp32(Reg::Rdx, Reg::Rsp, 32);
            self.asm.call_import(ImportSymbol::GetConsoleMode);
            self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
            self.asm.mov_data_addr(Reg::R10, windows.consoles);
            self.asm
                .store_ptr_disp32(Reg::R10, index as i32 * 8, Reg::Rax);
        }
    }

    /// In `win_write`: rcx = the handle for the descriptor in rdi, rsi and rdx
    /// the bytes. Goes on behind this unless it is a console. Else the shim is
    /// left with the number of bytes written, which is smaller than rdx when
    /// the last of them are the beginning of a character: the caller has the
    /// rest of it and writes it with what follows.
    pub(crate) fn emit_console_write(&mut self) {
        let windows = self.windows_runtime();
        let other = self.asm.create_text_label();
        let next = self.asm.create_text_label();
        let sized = self.asm.create_text_label();
        let whole = self.asm.create_text_label();
        let written = self.asm.create_text_label();
        let failed = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rdi, 2);
        self.asm.jcc_label(Condition::Above, other);
        self.asm.mov_data_addr(Reg::R10, windows.consoles);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::R10, 0);
        let is_stdout = self.asm.create_text_label();
        self.asm.jcc_label(Condition::NotEqual, is_stdout);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::R10, 8);
        self.asm.bind_text_label(is_stdout);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, other);

        // rdi = handle, rsi = next byte, rbx = bytes left. The system's
        // functions keep all three.
        self.emit_win_shim_align_stack(FRAME);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rcx);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::Rdx);
        self.asm.bind_text_label(next);
        self.asm.test_reg_reg(Reg::Rbx, Reg::Rbx);
        self.asm.jcc_label(Condition::Equal, written);
        self.asm.mov_imm64(Reg::R9, PIECE);
        self.asm.cmp_reg_reg(Reg::Rbx, Reg::R9);
        self.asm.jcc_label(Condition::AboveOrEqual, sized);
        self.asm.mov_reg_reg(Reg::R9, Reg::Rbx);
        self.asm.bind_text_label(sized);
        // r9 = the bytes of this piece, without a character that goes on
        // behind it: look back for the byte the last one begins with.
        for back in 1..LONGEST {
            let continues = self.asm.create_text_label();
            self.asm.cmp_reg_imm8(Reg::R9, back as i8);
            self.asm.jcc_label(Condition::Below, whole);
            self.asm.mov_reg_reg(Reg::R10, Reg::Rsi);
            self.asm.add_reg_reg(Reg::R10, Reg::R9);
            self.asm.movzx_byte_disp32(Reg::Rax, Reg::R10, -back);
            self.asm.cmp_reg_imm32(Reg::Rax, 0x80);
            self.asm.jcc_label(Condition::Below, whole);
            self.asm.cmp_reg_imm32(Reg::Rax, 0xc0);
            self.asm.jcc_label(Condition::Below, continues);
            // The first byte of a character of more than `back` bytes?
            let longer = [0xc0, 0xe0, 0xf0][back as usize - 1];
            self.asm.cmp_reg_imm32(Reg::Rax, longer);
            self.asm.jcc_label(Condition::Below, whole);
            self.asm.sub_reg_imm32(Reg::R9, back);
            self.asm.jcc_label(Condition::NotEqual, whole);
            // Nothing else is left. After other bytes that is for the caller;
            // alone it is no text, and shown as such.
            self.asm.load_rbp_slot(Reg::Rax, 24);
            self.asm.cmp_reg_reg(Reg::Rbx, Reg::Rax);
            self.asm.jcc_label(Condition::NotEqual, written);
            self.asm.mov_reg_reg(Reg::R9, Reg::Rbx);
            self.asm.jmp_label(whole);
            self.asm.bind_text_label(continues);
        }
        self.asm.bind_text_label(whole);
        self.asm.store_ptr_disp32(Reg::Rsp, TAKEN, Reg::R9);
        self.asm.mov_imm64(Reg::Rcx, CP_UTF8);
        self.asm.mov_imm64(Reg::Rdx, 0);
        self.asm.mov_reg_reg(Reg::R8, Reg::Rsi);
        self.asm.lea_disp32(Reg::Rax, Reg::Rsp, WIDE);
        self.asm.store_ptr_disp32(Reg::Rsp, 32, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, PIECE);
        self.asm.store_ptr_disp32(Reg::Rsp, 40, Reg::Rax);
        self.asm.call_import(ImportSymbol::MultiByteToWideChar);
        self.asm.mov_u32_reg_reg(Reg::R8, Reg::Rax);
        self.asm.test_reg_reg(Reg::R8, Reg::R8);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rsp, WIDE);
        self.asm.lea_disp32(Reg::R9, Reg::Rsp, RESULT);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr_disp32(Reg::Rsp, 32, Reg::Rax);
        self.asm.call_import(ImportSymbol::WriteConsoleW);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.load_ptr_disp32(Reg::R9, Reg::Rsp, TAKEN);
        self.asm.add_reg_reg(Reg::Rsi, Reg::R9);
        self.asm.sub_reg_reg(Reg::Rbx, Reg::R9);
        self.asm.jmp_label(next);

        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(written);
        self.asm.load_rbp_slot(Reg::Rax, 24);
        self.asm.sub_reg_reg(Reg::Rax, Reg::Rbx);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(other);
    }

    /// In `win_read`: rcx = the handle of standard input, rsi and rdx the
    /// buffer. Goes on behind this unless it is a console. Else the shim is
    /// left with the number of bytes read, 0 at the end, which is Ctrl-Z at
    /// the beginning of a line as in `ReadFile`.
    pub(crate) fn emit_console_read(&mut self) {
        const LINE_INPUT: i32 = 2;
        const COUNT: i32 = 8;
        let typed_ahead = self.windows_runtime().typed_ahead;
        let other = self.asm.create_text_label();
        let serve = self.asm.create_text_label();
        let sized = self.asm.create_text_label();
        let halved = self.asm.create_text_label();
        let paired = self.asm.create_text_label();
        let text = self.asm.create_text_label();
        let direct = self.asm.create_text_label();
        let failed = self.asm.create_text_label();
        let ended = self.asm.create_text_label();
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rcx);
        self.emit_win_shim_align_stack(FRAME);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rsp, RESULT);
        self.asm.call_import(ImportSymbol::GetConsoleMode);
        self.asm.load_u32_ptr_disp32(Reg::Rbx, Reg::Rsp, RESULT);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.load_rbp_slot(Reg::Rdx, 24);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, other);

        self.asm.mov_data_addr(Reg::R10, typed_ahead);
        self.asm.load_ptr_disp32(Reg::Rax, Reg::R10, COUNT);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::NotEqual, serve);
        // A UTF-16 unit gives three bytes at most, and one place is for the
        // second half of a pair. Too little room for that: read one character
        // and hand its bytes on as they are asked for.
        self.asm.mov_imm64(Reg::R8, PIECE - 1);
        self.asm.cmp_reg_imm32(Reg::Rdx, 3 * PIECE as i32);
        self.asm.jcc_label(Condition::AboveOrEqual, sized);
        self.asm.mov_reg_reg(Reg::R8, Reg::Rdx);
        self.asm.shr_reg_imm8(Reg::R8, 2);
        self.asm.sub_reg_imm32(Reg::R8, 1);
        self.asm.jcc_label(Condition::Below, ended); // room for 0 to 3 bytes
        self.asm.jcc_label(Condition::NotEqual, sized);
        self.asm.bind_text_label(ended);
        self.asm.mov_imm64(Reg::R8, 1);
        self.asm.bind_text_label(sized);
        self.asm.lea_disp32(Reg::Rdx, Reg::Rsp, WIDE);
        self.emit_read_units();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        let nothing = self.asm.create_text_label();
        self.asm.load_u32_ptr_disp32(Reg::R8, Reg::Rsp, RESULT);
        self.asm.test_reg_reg(Reg::R8, Reg::R8);
        self.asm.jcc_label(Condition::Equal, nothing);
        self.asm.and_reg_imm32(Reg::Rbx, LINE_INPUT);
        self.asm.jcc_label(Condition::Equal, text);
        self.asm.mov_reg_reg(Reg::Rdx, Reg::Rsp);
        self.asm.movzx_byte_disp32(Reg::Rax, Reg::Rdx, WIDE);
        self.asm.movzx_byte_disp32(Reg::Rcx, Reg::Rdx, WIDE + 1);
        self.asm.cmp_reg_imm8(Reg::Rax, 0x1a);
        self.asm.jcc_label(Condition::NotEqual, text);
        self.asm.test_reg_reg(Reg::Rcx, Reg::Rcx);
        self.asm.jcc_label(Condition::Equal, nothing);
        self.asm.bind_text_label(text);
        // A pair or a line end can be cut in two: fetch the second half.
        // rdi = handle, rbx = the units read, r10 = behind the last of them.
        self.asm.mov_reg_reg(Reg::R11, Reg::Rbx);
        self.asm.mov_reg_reg(Reg::Rbx, Reg::R8);
        self.emit_end_of_units();
        self.asm.movzx_byte_disp32(Reg::Rax, Reg::R10, WIDE - 1);
        self.asm.and_reg_imm32(Reg::Rax, 0xfc);
        self.asm.cmp_reg_imm32(Reg::Rax, 0xd8);
        self.asm.jcc_label(Condition::Equal, halved);
        self.asm.test_reg_reg(Reg::R11, Reg::R11);
        self.asm.jcc_label(Condition::Equal, paired);
        self.emit_unit_before_end(Reg::Rax, 1);
        self.asm.cmp_reg_imm32(Reg::Rax, 0x0d);
        self.asm.jcc_label(Condition::NotEqual, paired);
        self.asm.bind_text_label(halved);
        self.asm.lea_disp32(Reg::Rdx, Reg::R10, WIDE);
        self.asm.mov_imm64(Reg::R8, 1);
        self.emit_read_units();
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.load_u32_ptr_disp32(Reg::R8, Reg::Rsp, RESULT);
        self.asm.add_reg_reg(Reg::Rbx, Reg::R8);
        self.asm.bind_text_label(paired);
        // The Enter key ends a line with "\r\n", which is "\n" here as on the
        // other systems. A console reads one line at a time.
        let ends_plain = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rbx, 2);
        self.asm.jcc_label(Condition::Below, ends_plain);
        self.emit_end_of_units();
        self.emit_unit_before_end(Reg::Rax, 1);
        self.asm.cmp_reg_imm32(Reg::Rax, 0x0a);
        self.asm.jcc_label(Condition::NotEqual, ends_plain);
        self.emit_unit_before_end(Reg::Rax, 2);
        self.asm.cmp_reg_imm32(Reg::Rax, 0x0d);
        self.asm.jcc_label(Condition::NotEqual, ends_plain);
        self.asm.mov_imm64(Reg::Rax, 0x0a);
        self.asm.store_u32_ptr_disp32(Reg::R10, WIDE - 4, Reg::Rax);
        self.asm.sub_reg_imm32(Reg::Rbx, 1);
        self.asm.bind_text_label(ends_plain);
        // To the caller's buffer if one unit was not all there was room for.
        self.asm.mov_imm64(Reg::Rcx, CP_UTF8);
        self.asm.mov_imm64(Reg::Rdx, 0);
        self.asm.lea_disp32(Reg::R8, Reg::Rsp, WIDE);
        self.asm.mov_reg_reg(Reg::R9, Reg::Rbx);
        self.asm.load_rbp_slot(Reg::Rax, 24);
        self.asm.mov_reg_reg(Reg::R10, Reg::Rsi);
        self.asm.cmp_reg_imm8(Reg::Rax, 2 * LONGEST as i8);
        self.asm.jcc_label(Condition::AboveOrEqual, direct);
        self.asm.mov_data_addr(Reg::R10, typed_ahead);
        self.asm.mov_imm64(Reg::Rax, COUNT as u64);
        self.asm.bind_text_label(direct);
        self.asm.store_ptr_disp32(Reg::Rsp, 32, Reg::R10);
        self.asm.store_ptr_disp32(Reg::Rsp, 40, Reg::Rax);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr_disp32(Reg::Rsp, 48, Reg::Rax);
        self.asm.store_ptr_disp32(Reg::Rsp, 56, Reg::Rax);
        self.asm.call_import(ImportSymbol::WideCharToMultiByte);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.test_reg_reg(Reg::Rax, Reg::Rax);
        self.asm.jcc_label(Condition::Equal, failed);
        self.asm.load_rbp_slot(Reg::Rdx, 24);
        let given = self.asm.create_text_label();
        self.asm.cmp_reg_imm8(Reg::Rdx, 2 * LONGEST as i8);
        self.asm.jcc_label(Condition::AboveOrEqual, given);

        // rax = the bytes in `typed_ahead`, rdx = the room for them.
        self.asm.bind_text_label(serve);
        self.asm.mov_data_addr(Reg::R10, typed_ahead);
        self.asm.mov_reg_reg(Reg::R8, Reg::Rax);
        let fits = self.asm.create_text_label();
        self.asm.cmp_reg_reg(Reg::Rax, Reg::Rdx);
        self.asm.jcc_label(Condition::Below, fits);
        self.asm.mov_reg_reg(Reg::Rax, Reg::Rdx);
        self.asm.bind_text_label(fits);
        self.asm.sub_reg_reg(Reg::R8, Reg::Rax);
        self.asm.store_ptr_disp32(Reg::R10, COUNT, Reg::R8);
        self.asm.mov_reg_reg(Reg::Rdi, Reg::Rsi);
        self.asm.mov_reg_reg(Reg::Rsi, Reg::R10);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rax);
        self.asm.rep_movsb();
        self.asm.mov_reg_reg(Reg::Rdi, Reg::R10);
        self.asm.mov_reg_reg(Reg::Rcx, Reg::R8);
        self.asm.rep_movsb();
        self.asm.bind_text_label(given);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(nothing);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(failed);
        self.asm.mov_imm64(Reg::Rax, u64::MAX);
        self.emit_win_shim_epilogue();
        self.asm.bind_text_label(other);
    }

    /// r10 + `WIDE` = the place behind the rbx units in the buffer.
    fn emit_end_of_units(&mut self) {
        self.asm.mov_reg_reg(Reg::R10, Reg::Rsp);
        self.asm.add_reg_reg(Reg::R10, Reg::Rbx);
        self.asm.add_reg_reg(Reg::R10, Reg::Rbx);
    }

    /// `dst` = the unit `back` places before the end `emit_end_of_units` left.
    fn emit_unit_before_end(&mut self, dst: Reg, back: i32) {
        self.asm.load_u32_ptr_disp32(dst, Reg::R10, WIDE - 2 * back);
        self.asm.and_reg_imm32(dst, 0xffff);
    }

    /// Read up to r8 units from the console rdi to rdx. rax = 0 if that
    /// failed, else the number is in `RESULT`.
    fn emit_read_units(&mut self) {
        self.asm.mov_reg_reg(Reg::Rcx, Reg::Rdi);
        self.asm.lea_disp32(Reg::R9, Reg::Rsp, RESULT);
        self.asm.mov_imm64(Reg::Rax, 0);
        self.asm.store_ptr_disp32(Reg::Rsp, 32, Reg::Rax);
        self.asm.call_import(ImportSymbol::ReadConsoleW);
        self.asm.mov_u32_reg_reg(Reg::Rax, Reg::Rax);
    }
}
