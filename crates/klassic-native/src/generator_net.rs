//! What `std.net` and `std.file` are written with: calls of the system, and
//! memory outside the managed heap for their structures and data.
//!
//! `__net("connect", socket, address, length)` makes one call. Its arguments
//! are numbers and its answer is the call's, or a negated error number. Other
//! threads run and collect while it waits. The calls are system calls on
//! Linux and macOS and functions of `ws2_32.dll` on Windows, so a program
//! with sockets needs no more of its system than one without.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::Expr;

use super::{Emitter, ValueType, unsupported};
use crate::cipher_instructions::emit_cipher_call;
use crate::machine::{BranchKind, Machine, NetCall, OsCall, Reg};

/// The functions of `kernel32.dll` that `std.file` and `std.terminal` use, with how many
/// arguments they take.
const KERNEL_FUNCTIONS: [(&str, usize); 23] = [
    ("CloseHandle", 1),
    ("CreateDirectoryA", 2),
    ("CreateFileA", 7),
    ("DeleteFileA", 1),
    ("FlushFileBuffers", 1),
    ("GetConsoleMode", 2),
    ("GetConsoleScreenBufferInfo", 2),
    ("GetFileAttributesExA", 3),
    ("GetFileInformationByHandle", 2),
    ("GetFileInformationByHandleEx", 4),
    ("GetStdHandle", 1),
    ("LockFileEx", 6),
    ("MoveFileExA", 3),
    ("ReadConsoleInputW", 4),
    ("ReadConsoleW", 5),
    ("ReadFile", 5),
    ("SetConsoleMode", 2),
    ("SetEndOfFile", 1),
    ("SetFileAttributesA", 2),
    ("SetFilePointerEx", 4),
    ("SetFileTime", 4),
    ("UnlockFileEx", 5),
    ("WriteFile", 5),
];

impl NetCall {
    /// The call `__net` names, and how many arguments it takes.
    fn named(name: &str) -> Option<(NetCall, usize)> {
        Some(match name {
            "allocate" => (NetCall::Allocate, 1),
            "release" => (NetCall::Release, 2),
            "start" => (NetCall::Start, 2),
            "socket" => (NetCall::Socket, 3),
            "connect" => (NetCall::Connect, 3),
            "bind" => (NetCall::Bind, 3),
            "listen" => (NetCall::Listen, 2),
            "accept" => (NetCall::Accept, 3),
            "send" => (NetCall::Send, 4),
            "receive" => (NetCall::Receive, 4),
            "sendTo" => (NetCall::SendTo, 6),
            "receiveFrom" => (NetCall::ReceiveFrom, 6),
            "wait" => (NetCall::Wait, 3),
            "limit" => (NetCall::File(OsCall::Limit), 2),
            "control" => (NetCall::File(OsCall::Control), 3),
            "setLimit" => (NetCall::File(OsCall::SetLimit), 2),
            "name" => (NetCall::Name, 3),
            "option" => (NetCall::Option, 5),
            "shutdown" => (NetCall::Shutdown, 2),
            "close" => (NetCall::Close, 1),
            "lookup" => (NetCall::Lookup, 4),
            "forget" => (NetCall::Forget, 1),
            "swap" => (NetCall::Swap, 2),
            "park" => (NetCall::Park, 6),
            "wake" => (NetCall::Wake, 2),
            "hasCiphers" => (NetCall::HasCiphers, 0),
            "counterBlocks" => (NetCall::CounterBlocks, 3),
            "hashBlocks" => (NetCall::HashBlocks, 3),
            "random" => (NetCall::Random, 2),
            "openStore" => (NetCall::OpenStore, 5),
            "addCertificate" => (NetCall::AddCertificate, 6),
            "buildChain" => (NetCall::BuildChain, 8),
            "checkChain" => (NetCall::CheckChain, 4),
            "freeChain" => (NetCall::FreeChain, 1),
            "freeCertificate" => (NetCall::FreeCertificate, 1),
            "closeStore" => (NetCall::CloseStore, 2),
            "fileOpen" => (NetCall::File(OsCall::Open), 3),
            "fileRead" => (NetCall::File(OsCall::Read), 3),
            "fileWrite" => (NetCall::File(OsCall::Write), 3),
            "fileClose" => (NetCall::File(OsCall::Close), 1),
            "fileSeek" => (NetCall::File(OsCall::Seek), 3),
            "fileStatus" => (NetCall::File(OsCall::Stat), 4),
            "fileStatusExtended" => (NetCall::File(OsCall::StatExtended), 5),
            "fileTruncate" => (NetCall::File(OsCall::Truncate), 2),
            "fileSync" => (NetCall::File(OsCall::Sync), 1),
            "fileLock" => (NetCall::File(OsCall::LockFile), 2),
            "fileMode" => (NetCall::File(OsCall::ChangeMode), 2),
            "fileTimes" => (NetCall::File(OsCall::SetTimes), 2),
            "fileTimesAt" => (NetCall::File(OsCall::SetTimesAt), 4),
            "fileMove" => (NetCall::File(OsCall::Rename), 2),
            "fileRemove" => (NetCall::File(OsCall::Unlink), 1),
            "directoryMake" => (NetCall::File(OsCall::Mkdir), 2),
            _ => {
                let &(name, count) = KERNEL_FUNCTIONS.iter().find(|(known, _)| *known == name)?;
                (NetCall::Kernel(name), count)
            }
        })
    }
}

impl<M: Machine> Emitter<M> {
    /// The builtins of this module.
    pub(super) fn net_builtin(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let ty = match (name, arguments) {
            ("__net", [Expr::String { value: call, .. }, parameters @ ..]) => {
                let Some((call, count)) = NetCall::named(call) else {
                    return Err(unsupported(span, "this network call"));
                };
                if parameters.len() != count {
                    return Err(unsupported(span, "this number of arguments"));
                }
                // Below the arguments, which the call looks for on top.
                self.asm.save_link();
                for parameter in parameters {
                    self.integer(parameter)?;
                    self.asm.push(Reg::X0);
                }
                self.emit_net_call(call, count);
                ValueType::Int
            }
            // The `count` bytes at `address`, whatever they are.
            ("__bytesAt", [address, count]) => {
                self.integer(address)?;
                self.asm.push(Reg::X0);
                self.integer(count)?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X9);
                self.emit_heap_string_from_bytes();
                ValueType::Str
            }
            // Copy the bytes of `text` in `from` up to `to`, which the
            // caller has checked, to `address`.
            ("__pokeText", [address, text, from, to]) => {
                for number in [address, from, to] {
                    self.integer(number)?;
                    self.asm.push(Reg::X0);
                }
                self.expression(text)?;
                self.asm.pop(Reg::X2);
                self.asm.pop(Reg::X1);
                self.asm.pop(Reg::X7);
                self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
                self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
                self.asm.add_reg(Reg::X6, Reg::X6, Reg::X1);
                self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            _ => return Ok(None),
        };
        Ok(Some(ty))
    }

    /// Make `call` with the `count` arguments on the stack, and drop them and
    /// the link saved below them.
    pub(super) fn emit_net_call(&mut self, call: NetCall, count: usize) {
        let is_cipher = matches!(
            call,
            NetCall::HasCiphers | NetCall::CounterBlocks | NetCall::HashBlocks
        );
        // An exchange takes no longer than any other instruction, and a few thousand
        // blocks some microseconds.
        let threads = self
            .thread_routines()
            .filter(|_| call != NetCall::Swap && !is_cipher);
        if let Some(threads) = threads {
            self.asm.branch(threads.block, BranchKind::Link);
        }
        if is_cipher {
            emit_cipher_call(&mut self.asm, call);
        } else {
            self.asm.net_call(call, count);
        }
        if count != 0 {
            self.asm.add_sp_imm(M::PUSH_STRIDE * count as u32);
        }
        if let Some(threads) = threads {
            self.asm.push(Reg::X0);
            self.asm.branch(threads.unblock, BranchKind::Link);
            self.asm.pop(Reg::X0);
        }
        self.asm.restore_link();
    }
}
