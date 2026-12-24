//! Builtins that talk to the operating system: directory listings, file
//! copies, nested directories and child processes.
//!
//! Each is a short Klassic program over a few primitives that wrap one or two
//! system calls each. Only the primitives emit instructions, and they name
//! their calls through `Machine`, so every target gets the same behaviour.

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{Expr, parse_inline_expression};

use super::{Emitter, ErrorSite, ListElem, ValueType, unsupported};
use crate::machine::*;

/// Bytes the kernel transfers per call, on the machine stack.
const BUFFER_BYTES: u32 = 16_384;
/// What the stack pointer moves by at once; an AArch64 immediate has 12 bits.
const STACK_CHUNK: u32 = 2048;
/// A machine-stack slot, as `Machine::push` makes them.
const SLOT: u32 = 16;

/// The entries of a directory in order, each after `prefix`. A slash, which
/// no name holds, separates them at first.
const LIST: &str = r#"
  val directory = __openDirectory(path)
  mutable names = ""
  {
    mutable more = __directoryNames(directory)
    while (more != "") {
      names = names + more
      more = __directoryNames(directory)
    }
  } cleanup {
    __closeDirectory(directory)
  }
  mutable found: List<String> = []
  foreach (name in split(names, "/")) {
    if (name != "") {
      found = cons(prefix + name)(found)
    }
  }
  klassicBuiltinSortNames(found, size(found))
}"#;

const COPY: &str = r#"{
  val input = __openSource(source)
  {
    val output = __openTarget(target)
    {
      mutable part = __readPart(input, "failed to copy file")
      while (part != "") {
        __writePart(output, part, "failed to copy file")
        part = __readPart(input, "failed to copy file")
      }
    } cleanup {
      __closeDescriptor(output)
    }
  } cleanup {
    __closeDescriptor(input)
  }
}"#;

/// A prefix that is a directory is left alone: creating the `C:` of a Windows
/// path does not fail the way creating an existing directory does.
const MAKE_DIRECTORIES: &str = r#"
  mutable prefix = ""
  foreach (part in split(slashed, "/")) {
    prefix = prefix + part
    if (part != "" && !Dir#isDirectory(prefix)) {
      __makeDirectory(prefix)
    }
    prefix = prefix + "/"
  }
}"#;

/// Runs `program`, looked up in `PATH` unless it names a directory. A third
/// pipe tells a program that did not start from one that ran: it closes
/// without a byte when the child becomes the program, and carries the error
/// number otherwise. The command stays empty, which no system can run, when
/// there is no such program. `\0` stands for a zero byte.
const RUN: &str = r#"{
  mutable command = ""
  if (contains(program, "/")) {
    command = program
  } else {
    val searched = if (Environment#exists("PATH")) Environment#get("PATH") else "/usr/local/bin:/usr/bin:/bin"
    mutable runnable = false
    foreach (directory in split(searched, ":")) {
      val candidate = (if (directory == "") "." else directory) + "/" + program
      if (!runnable && Dir#isFile(candidate)) {
        runnable = __isExecutable(candidate)
        if (runnable || command == "") {
          command = candidate
        }
      }
    }
  }
  mutable words = command + "\0" + program + "\0"
  foreach (word in arguments) {
    words = words + word + "\0"
  }
  val out = __openPipe()
  val err = __openPipe()
  val status = __openPipe()
  if (out < 0 || err < 0 || status < 0) {
    __closePipe(out)
    __closePipe(err)
    __closePipe(status)
    __giveUp("failed to create a pipe")
  }
  val child = __startProcess(out, err, status, size(arguments) + 1, words)
  if (child < 0) {
    __closeDescriptor(__readEnd(out))
    __closeDescriptor(__readEnd(err))
    __closeDescriptor(__readEnd(status))
    __giveUp("failed to fork")
  }
  val failure = __readNumber(__readEnd(status))
  __closeDescriptor(__readEnd(status))
  val failureText = if (failure == 0) ""
    else if (failure == 2) "No such file or directory (os error 2)"
    else if (failure == 13) "Permission denied (os error 13)"
    else if (failure == 8) "Exec format error (os error 8)"
    else if (failure == 20) "Not a directory (os error 20)"
    else "failed to start process"
"#;

/// The same where a process is not started as a copy of this one. The system
/// takes one command line and looks the program up. It hands batch files to a
/// command interpreter, which reads the words by rules of its own, so that a
/// word could become a command. Elsewhere words are written the way the C
/// run-time library reads them: backslashes are doubled where a quote follows.
const RUN_COMMAND_LINE: &str = r#"{
  val out = __openPipe()
  val err = __openPipe()
  if (out < 0 || err < 0) {
    __closePipe(out)
    __closePipe(err)
    __giveUp("failed to create a pipe")
  }
  mutable name = toLowerCase(program)
  while (endsWith(name, ".") || endsWith(name, " ")) {
    name = substring(name, 0, length(name) - 1)
  }
  val batch = endsWith(name, ".bat") || endsWith(name, ".cmd")
  val refused = (batch && size(arguments) > 0) || program == "" || contains(program, "\"")
  mutable line = "\"" + replaceAll(program, "/", "\\") + "\""
  foreach (word in arguments) {
    if (word != "" && !contains(word, " ") && !contains(word, "\t") && !contains(word, "\"")) {
      line = line + " " + word
    } else {
      line = line + " \""
      mutable quote = ""
      foreach (piece in split(word, "\"")) {
        mutable slashes = ""
        while (endsWith(piece, slashes + "\\")) {
          slashes = slashes + "\\"
        }
        line = line + quote + piece + slashes
        quote = "\\\""
      }
      line = line + "\""
    }
  }
  val child = __startProgram(out, err, (if (refused) "\"\"" else line) + "\0")
  val failure = if (child < 0) 0 - child else 0
  val failureText = if (failure == 0) ""
    else if (batch && refused) "a batch file cannot be given arguments safely"
    else if (failure == 2 || program == "") "The system cannot find the file specified. (os error 2)"
    else if (failure == 3) "The system cannot find the path specified. (os error 3)"
    else if (failure == 5) "Access is denied. (os error 5)"
    else if (failure == 193) "%1 is not a valid Win32 application. (os error 193)"
    else "failed to start process"
"#;

/// The rest of both: collect what the child writes and wait for it.
const COLLECT: &str = r#"
  mutable outText = ""
  mutable errText = failureText
  mutable outOpen = __readEnd(out)
  mutable errOpen = __readEnd(err)
  while (outOpen >= 0 || errOpen >= 0) {
    val ready = __waitReadable(outOpen, errOpen)
    if (ready == 1) {
      val part = __readPart(outOpen, "failed to read the child's output")
      outText = outText + part
      if (part == "") {
        __closeDescriptor(outOpen)
        outOpen = 0 - 1
      }
    }
    if (ready == 2) {
      val part = __readPart(errOpen, "failed to read the child's output")
      errText = errText + part
      if (part == "") {
        __closeDescriptor(errOpen)
        errOpen = 0 - 1
      }
    }
  }
  val ended = if (child > 0) __waitProcess(child) else 0 - 1
  record { stdout: outText; stderr: errText; exitCode: if (failure == 0) ended else 0 - 1 }
}"#;

impl<M: Machine> Emitter<M> {
    /// Where a run-time error of the expression being emitted is reported:
    /// at the call, for the inside of a builtin's own program.
    pub(super) fn error_site_at(&self, span: Span) -> ErrorSite {
        match &self.expansion {
            Some(call) => call.clone(),
            None => ErrorSite {
                inlined_at: self.inlined_at.clone(),
                ..ErrorSite::at(span)
            },
        }
    }

    pub(super) fn system_builtin(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let str_ty = ValueType::Str;
        let list_ty = ValueType::List(ListElem::Str);
        let result = match (name, arguments) {
            ("Dir#list" | "Dir#listFull", [path]) => {
                let prefix = match name {
                    "Dir#list" => r#""""#,
                    _ if M::BACKSLASH_SEPARATES => {
                        r#"if (path == "" || endsWith(path, "/") || endsWith(path, "\\")) path else path + "/""#
                    }
                    _ => r#"if (path == "" || endsWith(path, "/")) path else path + "/""#,
                };
                let program = format!("{{\n  val prefix = {prefix}{LIST}");
                self.run_program(&program, &[("path", path, str_ty)], span)?
            }
            ("Dir#copy", [source, target]) => self.run_program(
                COPY,
                &[("source", source, str_ty), ("target", target, str_ty)],
                span,
            )?,
            ("Dir#mkdirs", [path]) => {
                let slashed = if M::BACKSLASH_SEPARATES {
                    r#"replaceAll(path, "\\", "/")"#
                } else {
                    "path"
                };
                let program = format!("{{\n  val slashed = {slashed}{MAKE_DIRECTORIES}");
                self.run_program(&program, &[("path", path, str_ty)], span)?
            }
            ("Process#run", [program, words]) => {
                let start = if M::COPIES_PROCESSES {
                    RUN
                } else {
                    RUN_COMMAND_LINE
                };
                self.run_program(
                    &format!("{start}{COLLECT}").replace(r"\0", "\0"),
                    &[("program", program, str_ty), ("arguments", words, list_ty)],
                    span,
                )?
            }
            _ if self.expansion.is_some() => return self.system_primitive(name, arguments),
            _ => return Ok(None),
        };
        Ok(Some(result))
    }

    /// The type `system_builtin` answers with.
    pub(super) fn system_builtin_type(&mut self, name: &str) -> Option<ValueType> {
        match name {
            "Dir#list" | "Dir#listFull" => Some(ValueType::List(ListElem::Str)),
            "Process#run" => {
                let fields = [
                    ("stdout", ValueType::Str),
                    ("stderr", ValueType::Str),
                    ("exitCode", ValueType::Int),
                ];
                let fields = fields.map(|(name, ty)| (name.to_owned(), ty)).to_vec();
                Some(ValueType::Record(self.intern_structural_record(fields)))
            }
            _ => None,
        }
    }

    /// Emit `program` with its parameters bound to the arguments, which are
    /// evaluated first and outside its scope.
    fn run_program(
        &mut self,
        program: &str,
        parameters: &[(&str, &Expr, ValueType)],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let site = self.error_site.clone();
        let body = parse_inline_expression("<builtin>", program).expect("a builtin's own program");
        self.mutable_names.extend(super::mutable_names(&body));
        let mark = self.open_temp_roots();
        let mut slots = Vec::with_capacity(parameters.len());
        for (_, argument, expected) in parameters {
            let ty = self.expression(argument)?;
            if ty != *expected && !(ty == ValueType::EmptyList && *expected != ValueType::Str) {
                return Err(unsupported(
                    argument.span(),
                    &format!("this argument of {}", site.call),
                ));
            }
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
            slots.push(slot);
        }
        self.push_binding_scopes();
        for ((name, _, ty), slot) in parameters.iter().zip(slots) {
            self.bind_local(name, *ty, slot);
        }
        let outer = self.expansion.replace(ErrorSite { span, ..site });
        let result = self.expression(&body);
        self.expansion = outer;
        self.pop_binding_scopes();
        self.close_temp_roots(mark);
        result
    }

    /// The operations the programs above are written in.
    fn system_primitive(
        &mut self,
        name: &str,
        arguments: &[Expr],
    ) -> Result<Option<ValueType>, Diagnostic> {
        let ty = match (name, arguments) {
            ("__openDirectory", [path]) => {
                self.emit_open(path, OpenFor::Listing, "failed to open directory")?
            }
            ("__openSource", [path]) => {
                self.emit_open(path, OpenFor::Reading, "failed to open source file")?
            }
            ("__openTarget", [path]) => {
                self.emit_open(path, OpenFor::Writing, "failed to open target file")?
            }
            ("__closeDescriptor", [descriptor]) => {
                self.expression(descriptor)?;
                self.emit_os_call(OsCall::Close);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__closeDirectory", [directory]) => {
                self.expression(directory)?;
                self.emit_os_call(OsCall::CloseDirectory);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__directoryNames", [directory]) => {
                self.expression(directory)?;
                self.emit_directory_names();
                ValueType::Str
            }
            ("__makeDirectory", [path]) => {
                self.emit_path_cstring(path)?;
                self.emit_dir_mkdir_tolerating_eexist();
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__isExecutable", [path]) => {
                self.emit_path_cstring(path)?;
                self.asm.mov_imm64(Reg::X1, 1); // X_OK
                self.emit_path_call(OsCall::Access, &[Reg::X0]);
                self.asm.cset_syscall_succeeded();
                ValueType::Bool
            }
            ("__readPart", [descriptor, Expr::String { value: failure, .. }]) => {
                self.expression(descriptor)?;
                self.reserve_stack(BUFFER_BYTES);
                self.asm.add_reg_sp_imm(Reg::X1, 0);
                self.asm.mov_imm64(Reg::X2, u64::from(BUFFER_BYTES));
                self.emit_os_call(OsCall::Read);
                self.emit_abort_if_os_failed(failure);
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.add_reg_sp_imm(Reg::X9, 0);
                self.emit_heap_string_from_bytes();
                self.release_stack(BUFFER_BYTES);
                ValueType::Str
            }
            ("__writePart", [descriptor, text, Expr::String { value: failure, .. }]) => {
                self.expression(descriptor)?;
                self.asm.push(Reg::X0);
                self.expression(text)?;
                self.asm.pop(Reg::X3);
                self.emit_string_write();
                self.emit_abort_if_os_failed(failure);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            // Both ends in one number: reading low, writing high; -1 if the
            // system has none to give.
            ("__openPipe", []) => {
                let opened = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.os_pipe();
                self.asm.os_branch_if_ok(opened);
                self.asm.mov_imm64(Reg::X0, u64::MAX);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(opened);
                self.asm.lsl_imm(Reg::X1, Reg::X1, 32);
                self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X1);
                self.asm.bind(done);
                ValueType::Int
            }
            // Close both ends of a pipe, if it is one.
            ("__closePipe", [pipe]) => {
                let none = self.asm.new_label();
                self.expression(pipe)?;
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(none, BranchKind::Conditional(Cond::Lt));
                self.asm.push(Reg::X0);
                self.low_half(Reg::X0);
                self.emit_os_call(OsCall::Close);
                self.load_write_end(Reg::X0, 0);
                self.emit_os_call(OsCall::Close);
                self.asm.pop(Reg::X0);
                self.asm.bind(none);
                self.asm.mov_imm64(Reg::X0, 0);
                ValueType::Unit
            }
            ("__giveUp", [Expr::String { value: what, .. }]) => {
                self.emit_call_error(what);
                ValueType::Unit
            }
            ("__readEnd", [pipe]) => {
                self.expression(pipe)?;
                self.low_half(Reg::X0);
                ValueType::Int
            }
            ("__startProcess", [out, err, status, count, words]) => {
                for number in [out, err, status, count] {
                    self.expression(number)?;
                    self.asm.push(Reg::X0);
                }
                self.expression(words)?;
                self.emit_start_process();
                ValueType::Int
            }
            // The process, or a negative error number. The text stays where
            // it is: nothing here lets the collector run.
            ("__startProgram", [out, err, line]) => {
                for pipe in [out, err] {
                    self.expression(pipe)?;
                    self.asm.push(Reg::X0);
                }
                self.expression(line)?;
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                self.asm.pop(Reg::X2);
                self.asm.pop(Reg::X1);
                self.asm.os_start_program();
                ValueType::Int
            }
            // The number a pipe holds, or 0 when it closes empty.
            ("__readNumber", [descriptor]) => {
                self.expression(descriptor)?;
                self.push_zero();
                self.asm.add_reg_sp_imm(Reg::X1, 0);
                self.asm.mov_imm64(Reg::X2, 8);
                self.emit_os_call(OsCall::Read);
                self.asm.pop(Reg::X0);
                ValueType::Int
            }
            ("__waitReadable", [first, second]) => {
                self.expression(first)?;
                self.asm.push(Reg::X0);
                self.expression(second)?;
                self.emit_wait_readable();
                ValueType::Int
            }
            ("__waitProcess", [child]) => {
                self.expression(child)?;
                self.emit_wait_process();
                ValueType::Int
            }
            _ => return Ok(None),
        };
        Ok(Some(ty))
    }

    fn emit_open(
        &mut self,
        path: &Expr,
        purpose: OpenFor,
        failure: &str,
    ) -> Result<ValueType, Diagnostic> {
        self.emit_path_cstring(path)?;
        self.asm.os_open_arguments(purpose);
        let call = match purpose {
            OpenFor::Listing => OsCall::OpenDirectory,
            _ => OsCall::Open,
        };
        self.emit_path_call(call, &[Reg::X0]);
        self.emit_abort_if_os_failed(failure);
        Ok(ValueType::Int)
    }

    fn reserve_stack(&mut self, bytes: u32) {
        for _ in 0..bytes / STACK_CHUNK {
            self.asm.sub_sp_imm(STACK_CHUNK);
        }
    }

    fn release_stack(&mut self, bytes: u32) {
        for _ in 0..bytes / STACK_CHUNK {
            self.asm.add_sp_imm(STACK_CHUNK);
        }
    }

    fn push_zero(&mut self) {
        self.asm.mov_imm64(Reg::X6, 0);
        self.asm.push(Reg::X6);
    }

    fn low_half(&mut self, reg: Reg) {
        self.asm.lsl_imm(reg, reg, 32);
        self.asm.lsr_imm(reg, reg, 32);
    }

    /// Some more names of the directory open as x0, each followed by a
    /// slash; an empty string at the end. `.` and `..` leave their slash
    /// only, so that a part with nothing else in it does not look like the
    /// end. The names are gathered at the front of the kernel's buffer, where
    /// they always take less room than the records they come from.
    fn emit_directory_names(&mut self) {
        self.push_zero(); // position, which some kernels report
        self.reserve_stack(BUFFER_BYTES);
        self.asm.add_reg_sp_imm(Reg::X1, 0);
        self.asm.mov_imm64(Reg::X2, u64::from(BUFFER_BYTES));
        self.asm.add_reg(Reg::X3, Reg::X1, Reg::X2);
        self.emit_os_call(OsCall::DirectoryEntries);
        self.emit_abort_if_os_failed("failed to read directory");

        let record = self.asm.new_label();
        let named = self.asm.new_label();
        let copy = self.asm.new_label();
        let copied = self.asm.new_label();
        let next = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.add_reg_sp_imm(Reg::X6, 0); // record
        self.asm.add_reg(Reg::X7, Reg::X6, Reg::X0); // end of the records
        self.asm.mov_reg(Reg::X8, Reg::X6); // end of the names
        self.asm.bind(record);
        self.asm.cmp_reg(Reg::X6, Reg::X7);
        self.asm.branch(done, BranchKind::Conditional(Cond::Eq));
        // Every kernel keeps the file number at 0, which is 0 for a deleted
        // entry, and the record's length at 16, in two bytes.
        self.asm.ldr_imm(Reg::X0, Reg::X6, 0);
        self.asm.add_reg_imm(Reg::X10, Reg::X6, 16);
        self.asm.ldrb_post_increment(Reg::X9, Reg::X10);
        self.asm.ldrb(Reg::X11, Reg::X10);
        self.asm.lsl_imm(Reg::X11, Reg::X11, 8);
        self.asm.add_reg(Reg::X9, Reg::X9, Reg::X11);
        self.asm.add_reg(Reg::X9, Reg::X9, Reg::X6); // following record
        let name = self.asm.directory_name_offset();
        self.asm.add_reg_imm(Reg::X10, Reg::X6, name);
        self.asm.branch(copied, BranchKind::CompareZero(Reg::X0));

        self.asm.ldrb(Reg::X11, Reg::X10);
        self.asm.cmp_imm(Reg::X11, u32::from(b'.'));
        self.asm.branch(named, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X12, Reg::X10, 1);
        self.asm.ldrb_post_increment(Reg::X11, Reg::X12);
        self.asm.branch(copied, BranchKind::CompareZero(Reg::X11));
        self.asm.cmp_imm(Reg::X11, u32::from(b'.'));
        self.asm.branch(named, BranchKind::Conditional(Cond::Ne));
        self.asm.ldrb(Reg::X11, Reg::X12);
        self.asm.branch(copied, BranchKind::CompareZero(Reg::X11));
        self.asm.bind(named);
        self.asm.bind(copy);
        self.asm.ldrb_post_increment(Reg::X11, Reg::X10);
        self.asm.branch(copied, BranchKind::CompareZero(Reg::X11));
        self.asm.strb_post_increment(Reg::X11, Reg::X8);
        self.asm.branch(copy, BranchKind::Unconditional);
        self.asm.bind(copied);
        self.asm.mov_imm64(Reg::X11, u64::from(b'/'));
        self.asm.strb_post_increment(Reg::X11, Reg::X8);
        self.asm.bind(next);
        self.asm.mov_reg(Reg::X6, Reg::X9);
        self.asm.branch(record, BranchKind::Unconditional);

        self.asm.bind(done);
        self.asm.add_reg_sp_imm(Reg::X9, 0);
        self.asm.sub_reg(Reg::X2, Reg::X8, Reg::X9);
        self.emit_heap_string_from_bytes();
        self.release_stack(BUFFER_BYTES);
        self.asm.add_sp_imm(SLOT);
    }

    /// Start a child process: x0 = the file to run and the words of its
    /// command line, each ended by a zero byte. The stack holds, last pushed
    /// first, the number of words and the status, error and output pipes.
    /// Leaves the child's number, or -1, in x0 and closes the pipes' writing ends.
    ///
    /// The child is a copy of this thread alone. It makes system calls and
    /// nothing else: the collector's threads do not exist there.
    fn emit_start_process(&mut self) {
        let [count, status, err, out] = [0, SLOT, 2 * SLOT, 3 * SLOT];
        self.asm.add_reg_imm(Reg::X4, Reg::X0, 8); // bytes of the words
        self.asm.os_fork();
        let parent = self.asm.new_label();
        let copied = self.asm.new_label();
        self.asm.os_branch_if_ok(copied);
        self.asm.mov_imm64(Reg::X0, u64::MAX);
        self.asm.branch(parent, BranchKind::Unconditional);
        self.asm.bind(copied);
        self.asm.branch(parent, BranchKind::CompareNonZero(Reg::X0));

        for (pipe, stream) in [(out, STDOUT_FD), (err, STDERR_FD)] {
            self.load_write_end(Reg::X0, pipe);
            self.asm.mov_imm64(Reg::X1, stream);
            self.asm.os_call(OsCall::Duplicate);
        }
        self.load_write_end(Reg::X12, status);
        self.asm.add_reg_sp_imm(Reg::X6, count);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 0); // words left

        // Room for the word addresses and the null after them.
        const AT_ONCE: u32 = 32;
        let reserve = self.asm.new_label();
        self.asm.add_reg_imm(Reg::X6, Reg::X7, AT_ONCE);
        self.asm.bind(reserve);
        self.asm.sub_sp_imm(8 * AT_ONCE);
        self.asm.sub_reg_imm(Reg::X6, Reg::X6, AT_ONCE);
        self.asm.cmp_imm(Reg::X6, 0);
        self.asm.branch(reserve, BranchKind::Conditional(Cond::Ge));

        let word = self.asm.new_label();
        let skip = self.asm.new_label();
        let first_skip = self.asm.new_label();
        let run = self.asm.new_label();
        self.asm.mov_reg(Reg::X5, Reg::X4); // the file to run
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        self.asm.bind(first_skip);
        self.asm.ldrb_post_increment(Reg::X9, Reg::X4);
        self.asm
            .branch(first_skip, BranchKind::CompareNonZero(Reg::X9));
        self.asm.bind(word);
        self.asm.branch(run, BranchKind::CompareZero(Reg::X7));
        self.asm.str_post_increment(Reg::X4, Reg::X6);
        self.asm.bind(skip);
        self.asm.ldrb_post_increment(Reg::X9, Reg::X4);
        self.asm.branch(skip, BranchKind::CompareNonZero(Reg::X9));
        self.asm.sub_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(word, BranchKind::Unconditional);
        self.asm.bind(run);
        self.asm.str_imm(Reg::X7, Reg::X6, 0); // zero
        let environment = self.asm.environment(Reg::X2);
        self.asm.mov_reg(Reg::X2, environment);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.add_reg_sp_imm(Reg::X1, 0);
        self.asm.os_call(OsCall::Execute);

        self.asm.os_error_number();
        self.asm.push(Reg::X0);
        self.asm.mov_reg(Reg::X0, Reg::X12);
        self.asm.add_reg_sp_imm(Reg::X1, 0);
        self.asm.mov_imm64(Reg::X2, 8);
        self.asm.os_call(OsCall::Write);
        self.asm.emit_exit(127);

        self.asm.bind(parent);
        self.asm.push(Reg::X0);
        for pipe in [out, err, status] {
            self.load_write_end(Reg::X0, pipe + SLOT);
            self.emit_os_call(OsCall::Close);
        }
        self.asm.pop(Reg::X0);
        self.asm.add_sp_imm(4 * SLOT);
    }

    /// The writing end of the pipe kept `offset` bytes up the stack.
    fn load_write_end(&mut self, reg: Reg, offset: u32) {
        self.asm.add_reg_sp_imm(reg, offset);
        self.asm.ldr_imm(reg, reg, 0);
        self.asm.lsr_imm(reg, reg, 32);
    }

    /// Wait until one of two descriptors can be read, the one on the stack or
    /// the one in x0; -1 stands for one already closed. x0 = 1 for the
    /// first, 2 for the second and 0 when there is reason to ask again.
    fn emit_wait_readable(&mut self) {
        // struct pollfd: descriptor in 4 bytes, wanted and present events in
        // 2 each. An end of file is an event nobody has to ask for.
        const READABLE: u64 = 1 << 32;
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.asm.pop(Reg::X0);
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        self.asm.mov_imm64(Reg::X7, READABLE);
        for (descriptor, offset) in [(Reg::X0, 0), (Reg::X1, 8)] {
            self.low_half(descriptor);
            self.asm.orr_reg(descriptor, descriptor, Reg::X7);
            self.asm.str_imm(descriptor, Reg::X6, offset);
        }
        self.asm.mov_reg(Reg::X0, Reg::X6);
        self.asm.mov_imm64(Reg::X1, 2);
        self.asm.mov_imm64(Reg::X2, u64::MAX); // no time limit
        self.emit_os_call(OsCall::Poll);

        let polled = self.asm.new_label();
        let again = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.os_branch_if_ok(polled);
        self.asm.os_branch_if_error(OsError::Interrupted, again);
        self.emit_call_error("failed to poll the child");
        self.asm.bind(polled);
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        for (offset, answer) in [(0, 1), (8, 2)] {
            self.asm.ldr_imm(Reg::X1, Reg::X6, offset);
            self.asm.lsr_imm(Reg::X1, Reg::X1, 48);
            self.asm.mov_imm64(Reg::X0, answer);
            self.asm.branch(done, BranchKind::CompareNonZero(Reg::X1));
        }
        self.asm.bind(again);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        self.asm.add_sp_imm(16);
    }

    /// Wait for the child x0 to end: x0 = its exit code, or -1 if a signal
    /// ended it.
    fn emit_wait_process(&mut self) {
        self.push_zero();
        self.asm.add_reg_sp_imm(Reg::X1, 0);
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.mov_imm64(Reg::X3, 0);
        self.emit_os_call(OsCall::WaitProcess);
        self.emit_abort_if_os_failed("failed to wait for the child");
        self.asm.pop(Reg::X0);
        if !M::COPIES_PROCESSES {
            self.asm.sxtw_reg(Reg::X0, Reg::X0); // the code itself
            return;
        }
        let exited = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.lsl_imm(Reg::X1, Reg::X0, 57); // the signal, in 7 bits
        self.asm.branch(exited, BranchKind::CompareZero(Reg::X1));
        self.asm.mov_imm64(Reg::X0, u64::MAX);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(exited);
        self.asm.lsl_imm(Reg::X0, Reg::X0, 48);
        self.asm.lsr_imm(Reg::X0, Reg::X0, 56);
        self.asm.bind(done);
    }
}
