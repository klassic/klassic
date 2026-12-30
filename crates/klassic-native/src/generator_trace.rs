//! The calls that led to a run-time error.
//!
//! A program carries a table of its calls: where each returns to, how large
//! the frame around it is, and its place in the source. A run-time error ends
//! in a routine that goes from frame to frame and looks each return address
//! up. The frame register points to the lowest slot of a frame, and the
//! caller's frame register and the return address stand right above the slots.
//!
//! A function that was called in tail position has taken the place of its
//! caller, which the list then leaves out.

use klassic_span::collections::HashMap;

use klassic_span::Span;
use klassic_syntax::with_written_names;

use super::generator_profile::ProfiledPlace;
use super::{Emitter, STDERR_FD};
use crate::debug_info::Frame;
use crate::machine::{BranchKind, Cond, Label, Machine, OsCall, Reg};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum CallKind {
    Call,
    /// A look at the clock (`generator_profile.rs`), and the one where a
    /// function begins.
    Look,
    Begin,
}

/// One call: its return address, the function it is in and its place.
struct CallSite {
    kind: CallKind,
    returns_to: Label,
    function: usize,
    span: Span,
    /// The calls around it that have no frame, the innermost last.
    inlined_at: Vec<Span>,
}

#[derive(Default)]
pub(super) struct Trace {
    /// The bytes of the slots of each function, `None` while it is emitted.
    frames: Vec<Option<u32>>,
    /// The name of each and its definition.
    names: Vec<(String, Option<Span>)>,
    /// The function being emitted, counted from 1. 0 is code that nothing in
    /// the program called, where the list ends.
    function: usize,
    sites: Vec<CallSite>,
    entry: Option<Label>,
}

pub(super) type RelativeSite = (usize, Span, Vec<Span>);
impl Trace {
    pub(super) fn site_count(&self) -> usize {
        self.sites.len()
    }

    pub(super) fn relative_sites(&self, start: usize, base: usize) -> Option<Vec<RelativeSite>> {
        self.sites[start..]
            .iter()
            .map(|site| {
                if site.kind != CallKind::Call || site.function != self.function {
                    return None;
                }
                Some((
                    site.returns_to.place().checked_sub(base)?,
                    site.span,
                    site.inlined_at.clone(),
                ))
            })
            .collect()
    }

    pub(super) fn restore_sites(&mut self, sites: Vec<RelativeSite>, base: usize) {
        self.sites.extend(
            sites
                .into_iter()
                .map(|(offset, span, inlined_at)| CallSite {
                    kind: CallKind::Call,
                    function: self.function,
                    returns_to: Label((base + offset) as u32),
                    span,
                    inlined_at,
                }),
        );
    }
}

// A table entry, four words of 32 bits: the return address from the start of
// the routine, the frame size, and place and length of the text.
const ENTRY_BYTES: u32 = 16;
/// Stands for the frame size where the list ends.
const OUTERMOST: u32 = u32::MAX;
/// Calls that are listed. Functions that call each other have no end of them.
const LISTED: u32 = 24;

// The slots of the routine.
const RETURN: u32 = 0;
const FRAME: u32 = 8;
const COUNT: u32 = 16;
const SIZE: u32 = 24;
/// The entry last listed, and whether its call was met again since.
const LAST: u32 = 32;
const AGAIN: u32 = 40;
const SLOT_BYTES: u32 = 48;

impl<M: Machine> Emitter<M> {
    /// Begin a function, and answer what `end_traced_function` needs.
    pub(super) fn begin_traced_function(&mut self, name: (String, Option<Span>)) -> usize {
        self.trace.names.push(name);
        self.trace.frames.push(None);
        let index = self.trace.frames.len();
        std::mem::replace(&mut self.trace.function, index)
    }

    pub(super) fn end_traced_function(&mut self, outer: usize, frame_size: u32) {
        let index = self.trace.function;
        self.trace.frames[index - 1] = Some(frame_size);
        self.trace.function = outer;
    }

    /// The function being emitted, for code that is written later but runs in
    /// its frame.
    pub(super) fn traced_function(&self) -> usize {
        self.trace.function
    }

    pub(super) fn set_traced_function(&mut self, function: usize) -> usize {
        std::mem::replace(&mut self.trace.function, function)
    }

    /// The code from here on belongs to `span` in a function whose other code
    /// ended before.
    pub(super) fn debug_apart(&mut self, function: usize, span: Span) {
        let ((name, _), frame) = match function.checked_sub(1) {
            Some(index) => {
                let slots = self.trace.frames[index].expect("the function is complete");
                (self.trace.names[index].clone(), Frame::Inside { slots })
            }
            None => {
                let ready = self.asm.code_end();
                let frame = Frame::Outermost { ready, slots: 0 };
                (("main".to_owned(), None), frame)
            }
        };
        self.debug_function(format!("{name}.overflow"), Some(span), frame);
    }

    /// Right behind a call: remember where it was written.
    pub(super) fn note_call_site(&mut self) {
        self.note_site(CallKind::Call);
    }

    pub(super) fn note_site(&mut self, kind: CallKind) {
        let returns_to = self.asm.new_label();
        self.asm.bind(returns_to);
        self.trace.sites.push(CallSite {
            kind,
            returns_to,
            function: self.trace.function,
            span: self.error_site.span,
            inlined_at: self.error_site.inlined_at.clone(),
        });
    }

    /// The message of a run-time error is written: list the calls around it and
    /// end the program.
    pub(super) fn emit_trace_and_exit(&mut self) {
        // Calls that have no frame because the function is written out there.
        for span in self.error_site.inlined_at.clone().into_iter().rev() {
            if let Some(place) = self.source.place_of_call(span) {
                self.emit_native_output(STDERR_FD, format!("  at {place}\n").as_bytes());
            }
        }
        let entry = self.trace_entry();
        self.asm.branch(entry, BranchKind::Link);
        self.note_call_site();
        self.note_failure();
    }

    /// The routine that lists the calls and ends the program.
    pub(super) fn trace_entry(&mut self) -> Label {
        *self.trace.entry.get_or_insert_with(|| self.asm.new_label())
    }

    pub(super) fn emit_trace_routine(&mut self) {
        let entry = match self.trace.entry {
            Some(entry) => entry,
            None => self.asm.new_label(),
        };
        let start = self.asm.new_label();
        let next = self.asm.new_label();
        let search = self.asm.new_label();
        let found = self.asm.new_label();
        let step = self.asm.new_label();
        let more = self.asm.new_label();
        let other = self.asm.new_label();
        let once = self.asm.new_label();
        let done = self.asm.new_label();

        // The function whose stack ran out has made its frame record but no
        // slots, which is how this routine begins as well. All its callers
        // are listed; the place of an error was in its message.
        let overflow = self.asm.new_label();
        self.asm.set_overflow_trace(overflow);
        self.asm.bind(overflow);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(start, BranchKind::Unconditional);
        // A breakpoint here stops at every run-time error.
        self.debug_routine("error");
        self.asm.bind(entry);
        self.asm.push_frame_record();
        let pushed = self.asm.code_end();
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(start);
        self.asm.sub_sp_imm(SLOT_BYTES);
        let reserved = self.asm.code_end();
        self.asm.mov_fp_sp();
        let ready = self.asm.code_end();
        self.debug_frame(Frame::Called {
            pushed,
            reserved,
            ready,
            slots: SLOT_BYTES,
        });
        self.asm.store_local(Reg::X0, COUNT);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.store_local(Reg::X0, LAST);
        self.asm.store_local(Reg::X0, AGAIN);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, SLOT_BYTES);

        // x0 = a frame record.
        self.asm.bind(next);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
        self.asm.store_local(Reg::X1, FRAME);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 8);
        self.asm.store_local(Reg::X1, RETURN);

        self.asm.branch(entry, BranchKind::FarAddress(Reg::X2));
        self.asm.sub_reg(Reg::X1, Reg::X1, Reg::X2);
        let table = self.trace_table(entry);
        let entries = self.asm.intern_rodata(&table);
        self.asm.load_rodata_address(Reg::X2, entries);
        self.asm
            .mov_imm64(Reg::X3, table.len() as u64 / u64::from(ENTRY_BYTES));
        // Most calls stand before this routine: 32 bits of a negative number.
        self.asm.mov_imm64(Reg::X6, u64::from(u32::MAX));
        self.asm.and_reg(Reg::X1, Reg::X1, Reg::X6);
        self.asm.bind(search);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X3));
        self.asm.ldr_imm(Reg::X4, Reg::X2, 0);
        self.asm.and_reg(Reg::X5, Reg::X4, Reg::X6);
        self.asm.cmp_reg(Reg::X5, Reg::X1);
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));
        self.asm.add_reg_imm(Reg::X2, Reg::X2, ENTRY_BYTES);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(search, BranchKind::Unconditional);

        self.asm.bind(found);
        self.asm.lsr_imm(Reg::X4, Reg::X4, 32);
        self.asm.store_local(Reg::X4, SIZE);
        // Calls within what the compiler adds to a program have no place to
        // name. The first call is the one the message was about.
        let placed = self.asm.new_label();
        self.asm.load_local(Reg::X0, COUNT);
        self.asm.branch(placed, BranchKind::CompareZero(Reg::X0));
        self.asm.ldr_imm(Reg::X4, Reg::X2, 8);
        self.asm.lsr_imm(Reg::X4, Reg::X4, 32);
        self.asm.branch(step, BranchKind::CompareZero(Reg::X4));
        self.asm.bind(placed);
        // A recursion is one line, and one that says so.
        self.asm.load_local(Reg::X1, LAST);
        self.asm.store_local(Reg::X2, LAST);
        self.asm.cmp_reg(Reg::X1, Reg::X2);
        self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.store_local(Reg::X0, AGAIN);
        self.asm.branch(step, BranchKind::Unconditional);
        self.asm.bind(other);
        self.asm.load_local(Reg::X0, AGAIN);
        self.asm.branch(once, BranchKind::CompareZero(Reg::X0));
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.store_local(Reg::X0, AGAIN);
        self.emit_native_output(STDERR_FD, b"  ... and again\n");
        self.asm.bind(once);
        self.asm.load_local(Reg::X2, LAST);
        self.asm.load_local(Reg::X0, COUNT);
        self.asm.add_reg_imm(Reg::X1, Reg::X0, 1);
        self.asm.store_local(Reg::X1, COUNT);
        self.asm.branch(step, BranchKind::CompareZero(Reg::X0));
        self.asm.mov_imm64(Reg::X1, u64::from(LISTED));
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.branch(more, BranchKind::Conditional(Cond::Hi));
        self.asm.ldr_imm(Reg::X4, Reg::X2, 8);
        self.asm.lsr_imm(Reg::X2, Reg::X4, 32);
        self.asm.branch(step, BranchKind::CompareZero(Reg::X2));
        self.asm.and_reg(Reg::X4, Reg::X4, Reg::X6);
        self.asm.load_rodata_address(Reg::X1, 0);
        self.asm.add_reg(Reg::X1, Reg::X1, Reg::X4);
        self.asm.mov_imm64(Reg::X0, STDERR_FD);
        self.emit_os_call(OsCall::Write);

        self.asm.bind(step);
        self.asm.load_local(Reg::X1, SIZE);
        self.asm.mov_imm64(Reg::X0, u64::from(OUTERMOST));
        self.asm.cmp_reg(Reg::X1, Reg::X0);
        self.asm.branch(done, BranchKind::Conditional(Cond::Eq));
        self.asm.load_local(Reg::X0, FRAME);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.branch(next, BranchKind::Unconditional);

        self.asm.bind(more);
        self.emit_native_output(STDERR_FD, b"  ...\n");
        self.asm.bind(done);
        self.emit_end_after_failure();
    }

    /// The bytes of the slots of the function a call is in.
    fn slots_around(&self, site: &CallSite) -> u32 {
        match site.function.checked_sub(1) {
            Some(index) => self.trace.frames[index].unwrap_or(OUTERMOST),
            None => OUTERMOST,
        }
    }

    /// For every call noted, by its address relative to `base`: 32 bits of
    /// that and the frame size. Leaves in `profile` what the addresses mean.
    pub(super) fn profile_table(&mut self, base: Label) -> Vec<u8> {
        let base = self.asm.label_offset(base);
        let mut rows = Vec::new();
        let mut places = Vec::new();
        for site in &self.trace.sites {
            let returns_to = self.asm.label_offset(site.returns_to);
            let address = returns_to.wrapping_sub(base) as u32;
            rows.push((address, self.slots_around(site)));
            let function = match site.function.checked_sub(1) {
                Some(index) => with_written_names(&self.trace.names[index].0),
                None => "main".to_owned(),
            };
            let view = self.source.user_view.as_ref();
            let place = view.and_then(|view| view.place(site.span));
            places.push(ProfiledPlace {
                address,
                function,
                place: place
                    .filter(|place| !place.file.starts_with('<'))
                    .map(|place| (place.file, place.line)),
                begins: site.kind == CallKind::Begin,
            });
        }
        rows.sort_unstable();
        if let Some(profile) = &mut self.profile {
            profile.places = places;
        }
        while !self.asm.rodata_len().is_multiple_of(8) {
            self.asm.intern_rodata(&[0]);
        }
        let words = rows.into_iter().flat_map(|(address, size)| [address, size]);
        words.flat_map(u32::to_le_bytes).collect()
    }

    /// The entries for every call noted, with addresses relative to `base`.
    fn trace_table(&mut self, base: Label) -> Vec<u8> {
        let mut table = Vec::new();
        if self.is_draft {
            return table;
        }
        let base = self.asm.label_offset(base);
        let mut texts: HashMap<String, (u32, u32)> = HashMap::default();
        for site in std::mem::take(&mut self.trace.sites) {
            if site.kind != CallKind::Call {
                continue;
            }
            // A call in a function that was written out stands for two lines, or
            // one if they are the same.
            let calls = std::iter::once(&site.span).chain(site.inlined_at.iter().rev());
            let mut places: Vec<String> = calls
                .filter_map(|span| self.source.place_of_call(*span))
                .collect();
            places.dedup();
            let text: String = places
                .iter()
                .map(|place| format!("  at {place}\n"))
                .collect();
            let (at, bytes) = match texts.get(&text) {
                Some(known) => *known,
                None => {
                    let at = self.asm.intern_rodata(text.as_bytes()) as u32;
                    texts.insert(text.clone(), (at, text.len() as u32));
                    (at, text.len() as u32)
                }
            };
            let returns_to = self.asm.label_offset(site.returns_to);
            let size = self.slots_around(&site);
            let address = returns_to.wrapping_sub(base) as u32;
            for word in [address, size, at, bytes] {
                table.extend_from_slice(&word.to_le_bytes());
            }
        }
        while !self.asm.rodata_len().is_multiple_of(8) {
            self.asm.intern_rodata(&[0]);
        }
        table
    }
}
