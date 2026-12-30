//! Loops that only compute.
//!
//! A loop that calls nothing and allocates nothing, neither do the loops in
//! it, keeps its variables in registers (`homes`) instead of the frame, and
//! looks up where the elements of an array are only once, before it starts.
//! `survey_*` decides whether a loop is one and counts what it uses. The code
//! itself comes from the same functions as everywhere: `load_slot` and
//! `store_slot` know the homes.
//!
//! What makes this sound:
//!
//! - Nothing in such a loop is a point where the collector may stop the
//!   program, so an address the load barrier gave stays right until the end of
//!   the loop. A program with threads polls in each turn. There the arrays are
//!   looked up at each access; the routine that polls keeps the registers.
//! - The code used for what `survey_*` lets through touches x0 to x4, x8 and
//!   the floating-point registers only, all others being in `REGISTERS`.
//! - A run-time error does not come back. Where something in the same function
//!   could receive it and read the variables, there are no homes.
//!
//! The report for an index out of range is written behind the loop.

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{ArithOp, BinaryOp, ExitKind, Expr, IntLiteralKind, NarrowKind, UnaryOp};

use super::generator_arrays::{ELEMENTS, SIZE, STORAGE};
use super::generator_calls::global_name;
use super::generator_inline::inlined_call;
use super::generator_parts::RecordInParts;
use super::{
    Emitter, ErrorSite, ValueType, elem_value_type, is_boxed_scalar, unpacked, unsupported,
};
use crate::expr_walk::children;
use crate::machine::{BranchKind, Cond, Label, Machine, Reg};
use crate::owned_tables::{assigns, is_unclear};

/// What a loop may keep its variables in.
const REGISTERS: [Reg; 7] = [
    Reg::X5,
    Reg::X6,
    Reg::X7,
    Reg::X9,
    Reg::X10,
    Reg::X11,
    Reg::X12,
];

/// The same for `Double`s. `COMPUTING` hold what is being computed; the first
/// two floating-point registers are free for any single operation.
const DOUBLES: [u32; 7] = [8, 9, 10, 11, 12, 13, 14];
const COMPUTING: std::ops::Range<u32> = 2..8;

/// Where a variable is during a loop that only computes.
#[derive(Clone, Copy, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(super) enum Home {
    Word(Reg),
    Double(u32),
}

/// How much more a turn of an inner loop counts.
const TURNS: u64 = 8;
/// How much more a variable counts that changes: a processor waits longer for
/// a value it has just written to memory than for one that lies there.
const CHANGES: u64 = 3;

/// The loop being compiled.
pub(super) struct ComputingLoop {
    /// Registers for variables declared inside.
    inner: HashMap<String, Home>,
    /// Outer variables in registers that the loop changes.
    changed: Vec<u32>,
    /// Arrays by the slot of their variable.
    arrays: HashMap<u32, LoopArray>,
    /// Slots of integers in registers that are below another integer until
    /// they are counted up.
    below: Vec<u32>,
    /// Registers for operands that wait for others.
    free: Vec<Reg>,
    /// The first of the registers in `COMPUTING` that is free.
    next_double: u32,
    /// Accesses out of range: where to report them, what holds the index, the
    /// slot of the length, which is in x1 if there is none, and the place in
    /// the source.
    out_of_range: Vec<(Label, Reg, Option<u32>, ErrorSite, Span)>,
}

#[derive(Clone, Copy)]
pub(super) struct LoopArray {
    /// Slots for the address of the storage and the number of elements.
    storage: u32,
    pub(super) length: u32,
    element: ValueType,
}

#[derive(Default)]
struct Survey {
    /// How often variables from outside are used.
    outer: HashMap<String, u64>,
    changed: HashSet<String>,
    arrays: HashMap<String, u64>,
    /// The same for the variables declared inside.
    inner: HashMap<String, u64>,
    /// Names declared inside in the scope of another one of that name.
    shadowing: HashSet<String>,
    /// Loop variables, which stay what they are.
    counters: HashSet<String>,
    scopes: Vec<HashSet<String>>,
    /// The variables in `scopes` whose types are known, the innermost last,
    /// and the names of all that are `Double`s.
    types: Vec<(String, ValueType)>,
    doubles: HashSet<String>,
    words: HashSet<String>,
    turns: u64,
    /// The exits whose targets are inside the loop and in reach of a jump.
    exits: Vec<ExitKind>,
    /// The most operands that wait at once.
    waiting: usize,
}

impl Survey {
    fn is_inner(&self, name: &str) -> bool {
        self.scopes.iter().any(|scope| scope.contains(name))
    }

    fn declare(&mut self, name: &str, ty: Option<ValueType>) {
        if self.is_inner(name) {
            self.shadowing.insert(name.to_owned());
        }
        self.scopes
            .last_mut()
            .expect("a scope inside the loop")
            .insert(name.to_owned());
        self.count(name, CHANGES);
        if let Some(ty) = ty {
            self.types.push((name.to_owned(), ty));
            let of_type = match ty {
                ValueType::Double => &mut self.doubles,
                _ => &mut self.words,
            };
            of_type.insert(name.to_owned());
        }
    }

    fn count(&mut self, name: &str, times: u64) {
        let uses = if self.is_inner(name) {
            &mut self.inner
        } else {
            &mut self.outer
        };
        *uses.entry(name.to_owned()).or_default() += times * self.turns;
    }
}

impl Survey {
    /// A function calls a variable of the program by a name of its own
    /// (`global_key`): count both as one.
    fn name_once<M: Machine>(&mut self, emitter: &Emitter<M>) {
        fn merge(uses: &mut HashMap<String, u64>, key: &str, name: &str) {
            if let Some(times) = uses.remove(key) {
                *uses.entry(name.to_owned()).or_default() += times;
            }
        }
        let keys: Vec<String> = self
            .outer
            .keys()
            .chain(self.arrays.keys())
            .cloned()
            .collect();
        for key in keys {
            let Some(name) = global_name(&key) else {
                continue;
            };
            let slot = |name: &str| emitter.lookup(name).map(|(slot, _)| slot);
            if slot(name) == slot(&key) {
                merge(&mut self.outer, &key, name);
                merge(&mut self.arrays, &key, name);
            }
        }
    }
}

/// The variables of `records` that do not have their values during the loop.
fn stale_slots(records: &[RecordInParts]) -> Vec<u32> {
    let changed = records.iter().filter(|record| record.changed);
    changed.map(|record| record.slot).collect()
}

/// The name under which the end of `foreach(name in range(...))` is counted.
fn end_of(counter: &str) -> String {
    format!("{counter} end")
}

/// The name under which the place in the list that `foreach` walks over is
/// counted.
fn cell_of(element: &str) -> String {
    format!("{element} cell")
}

/// The bounds of `range(start, end)` and when a counter is behind them.
pub(super) fn counted_range(iterable: &Expr) -> Option<(&Expr, &Expr, Cond)> {
    let Expr::Call {
        callee, arguments, ..
    } = iterable
    else {
        return None;
    };
    let Expr::Identifier { name, .. } = callee.as_ref() else {
        return None;
    };
    let [start, end] = arguments.as_slice() else {
        return None;
    };
    let past_end = match name.as_str() {
        "__mod_std_list__range" => Cond::Ge,
        "__mod_std_list__rangeInclusive" => Cond::Gt,
        _ => return None,
    };
    Some((start, end, past_end))
}

pub(super) fn zero(span: Span) -> Expr {
    Expr::Int {
        value: 0,
        kind: IntLiteralKind::Int,
        span,
    }
}

/// `foreach(binding in array) body` written with an index. A `foreach` walks
/// over the elements that were there when it started, so this is the same only
/// if the body changes none.
pub(super) fn foreach_by_index(
    binding: &str,
    array: &Expr,
    body: &Expr,
    span: Span,
) -> Option<Expr> {
    fn changes_arrays(expr: &Expr) -> bool {
        matches!(expr, Expr::Identifier { name, .. } if name == "Array#set")
            || crate::expr_walk::children(expr).any(changes_arrays)
    }
    if !matches!(array, Expr::Identifier { .. }) || changes_arrays(body) {
        return None;
    }
    let index = format!("{binding} at");
    let element = crate::en_call(
        "Array#get",
        vec![array.clone(), crate::en_ident(&index, span)],
        span,
    );
    let end = crate::en_call("Array#size", vec![array.clone()], span);
    Some(Expr::Foreach {
        binding: index,
        iterable: Box::new(crate::en_call(
            "__mod_std_list__range",
            vec![zero(span), end],
            span,
        )),
        body: Box::new(crate::en_block(
            vec![crate::en_vardecl(binding, element, span), body.clone()],
            span,
        )),
        span,
    })
}

/// `name += 1`.
pub(super) fn is_step(expr: &Expr, name: &str) -> bool {
    let Expr::Assign {
        name: assigned,
        value,
        ..
    } = expr
    else {
        return false;
    };
    let Expr::Binary { lhs, op, rhs, .. } = value.as_ref() else {
        return false;
    };
    assigned == name
        && matches!(op, BinaryOp::Add | BinaryOp::Long(ArithOp::Add))
        && matches!(lhs.as_ref(), Expr::Identifier { name: read, .. } if read == name)
        && matches!(rhs.as_ref(), Expr::Int { value: 1, .. })
}

/// The variables that `condition` says are below something, and that change in
/// a turn of `body` by one `name += 1` at most.
fn counted_up<'e>(condition: &'e Expr, body: &Expr) -> Vec<&'e str> {
    let mut names = Vec::new();
    let mut parts = vec![condition];
    while let Some(part) = parts.pop() {
        match part {
            Expr::Binary {
                lhs,
                op: BinaryOp::LogicalAnd,
                rhs,
                ..
            } => parts.extend([lhs.as_ref(), rhs.as_ref()]),
            Expr::Binary {
                lhs,
                op: BinaryOp::Less,
                ..
            } => {
                if let Expr::Identifier { name, .. } = lhs.as_ref() {
                    names.push(name.as_str());
                }
            }
            _ => {}
        }
    }
    names.retain(|name| {
        !assigns(condition, name)
            && !is_unclear(condition, name)
            && !is_unclear(body, name)
            && steps(body, name).is_some_and(|steps| steps <= 1)
    });
    names
}

/// How many `name += 1` are in `expr`. None if `name` is assigned in another
/// way, or in a loop inside.
fn steps(expr: &Expr, name: &str) -> Option<usize> {
    match expr {
        Expr::While { .. } | Expr::Foreach { .. } => (!assigns(expr, name)).then_some(0),
        Expr::Assign { name: assigned, .. } if assigned == name => is_step(expr, name).then_some(1),
        _ => children(expr).map(|child| steps(child, name)).sum(),
    }
}

impl<M: Machine> Emitter<M> {
    /// Compile `expr` with its variables in registers, if it is a loop that
    /// only computes. Answers None, having done nothing, otherwise.
    pub(super) fn computing_loop(&mut self, expr: &Expr) -> Result<Option<()>, Diagnostic> {
        let is_loop = match expr {
            Expr::While { .. } | Expr::Foreach { .. } => true,
            Expr::ExitTarget { kind, body, .. } => {
                *kind == ExitKind::Break
                    && matches!(body.as_ref(), Expr::While { .. } | Expr::Foreach { .. })
            }
            _ => false,
        };
        if !is_loop || self.computing.is_some() || self.guards > 0 || self.gc_gen.is_none() {
            return Ok(None);
        }
        let with_calls_inlined = self.with_calls_inlined(expr);
        let expr = with_calls_inlined.as_ref().unwrap_or(expr);
        if let Some((in_parts, records)) = self.with_records_in_parts(expr) {
            return self.computing_loop_of(&in_parts, &records);
        }
        self.computing_loop_of(expr, &[])
    }

    /// The same for a loop with `records` in parts.
    fn computing_loop_of(
        &mut self,
        expr: &Expr,
        records: &[RecordInParts],
    ) -> Result<Option<()>, Diagnostic> {
        let slots = self.next_local_offset;
        self.push_binding_scopes();
        self.declare_parts(records);
        let result = self.computing_loop_in_scope(expr, records);
        self.pop_binding_scopes();
        self.release_locals_to(slots);
        if let Ok(Some(())) = result {
            self.debug_show(&stale_slots(records));
        }
        result
    }

    fn computing_loop_in_scope(
        &mut self,
        expr: &Expr,
        records: &[RecordInParts],
    ) -> Result<Option<()>, Diagnostic> {
        let mut survey = Survey {
            turns: 1,
            ..Survey::default()
        };
        survey.scopes.push(HashSet::default());
        if self.survey_statement(expr, &mut survey).is_none() {
            return Ok(None);
        }
        survey.name_once(self);
        if let Some(retreat) = self.retreat {
            let mut changed = survey.changed.iter();
            if !changed.all(|name| self.lookup(name).is_some_and(|it| it.0 == retreat.result)) {
                return Ok(None);
            }
        }
        self.emit_take_apart(records);
        self.debug_line(Some(self.error_site.span));
        self.debug_hide(&stale_slots(records));

        let mut candidates = Vec::new();
        for (name, uses) in &survey.outer {
            let (slot, ty) = self.lookup(name).expect("surveyed");
            let is_plain =
                !self.boxed_mutable_slots.contains(&slot) && self.root_at(slot).is_none();
            if is_plain {
                let changed = survey.changed.contains(name);
                candidates.push((*uses, slot, None, changed, ty == ValueType::Double));
            }
        }
        for (name, uses) in &survey.inner {
            let is_double = survey.doubles.contains(name);
            if !survey.shadowing.contains(name) && is_double != survey.words.contains(name) {
                candidates.push((*uses, 0, Some(name.clone()), true, is_double));
            }
        }
        let mut arrays = HashMap::default();
        if self.thread_routines().is_none() {
            let mut names: Vec<_> = survey.arrays.iter().collect();
            names.sort();
            for (name, uses) in names {
                let (variable, _) = self.lookup(name).expect("surveyed");
                let ty = self.expression(&crate::en_ident(name, expr.span()))?;
                let element = self.stored_element(ty).expect("surveyed");
                let storage = self.reserve_locals(16);
                let array = LoopArray {
                    storage,
                    length: storage + 8,
                    element,
                };
                self.emit_find_storage(array);
                candidates.push((uses + 1, array.storage, None, false, false));
                candidates.push((*uses, array.length, None, false, false));
                arrays.insert(variable, array);
            }
        }
        // The most used first; the rest is there to give the same program
        // each time.
        candidates.sort_by(|a, b| (b.0, a.1, &a.2).cmp(&(a.0, b.1, &b.2)));
        let mut free = REGISTERS.to_vec();
        let kept = free.len() - survey.waiting.min(2);
        let mut words = free.drain(..kept).collect::<Vec<_>>().into_iter();
        // The routine that polls keeps the other registers only.
        let doubles: &[u32] = match self.thread_routines() {
            Some(_) => &[],
            None => &DOUBLES,
        };
        let mut doubles = doubles.iter();
        let mut inner = HashMap::default();
        let mut changed = Vec::new();
        for (_, slot, name, is_changed, is_double) in candidates {
            let double = if is_double { doubles.next() } else { None };
            let home = match double {
                Some(double) => Home::Double(*double),
                None => match words.next() {
                    Some(word) => Home::Word(word),
                    None => continue,
                },
            };
            if let Some(name) = name {
                inner.insert(name, home);
                continue;
            }
            match home {
                Home::Word(home) => self.asm.load_local(home, slot),
                Home::Double(home) => {
                    self.asm.load_local(Reg::X0, slot);
                    self.asm.fmov_d_from_x(home, Reg::X0);
                }
            }
            self.homes.insert(slot, home);
            self.debug_home(slot, home);
            if is_changed {
                changed.push(slot);
            }
        }
        self.computing = Some(ComputingLoop {
            inner,
            changed,
            arrays,
            below: Vec::new(),
            free,
            next_double: COMPUTING.start,
            out_of_range: Vec::new(),
        });
        let result = self.statement_inner(expr);
        self.emit_leave_homes();
        let computing = self.computing.take().expect("set above");
        if result.is_err() {
            self.homes.clear();
            self.debug_homes_end();
            return result.map(Some);
        }
        self.debug_homes_end();
        if !computing.out_of_range.is_empty() {
            let behind = self.asm.new_label();
            self.asm.branch(behind, BranchKind::Unconditional);
            for (label, index, length, site, span) in computing.out_of_range {
                self.asm.bind(label);
                if self.emit_retreat() {
                    continue;
                }
                self.debug_line(Some(site.span));
                let outer = std::mem::replace(&mut self.error_site, site);
                self.asm.mov_reg(Reg::X4, index);
                if let Some(length) = length {
                    self.load_slot(Reg::X1, length);
                }
                let homes = self.debug_surroundings().homes;
                self.asm.push(Reg::X1);
                self.emit_store_homes(&homes);
                self.asm.pop(Reg::X1);
                self.emit_array_range_error(span)?;
                self.error_site = outer;
            }
            self.asm.bind(behind);
        }
        self.homes.clear();
        self.emit_put_together(records);
        Ok(Some(()))
    }

    /// Whether the integer in `slot` is below another one here, so that one
    /// more is still in the range of its type.
    pub(super) fn is_below_bound(&self, slot: u32) -> bool {
        let computing = self.computing.as_ref();
        computing.is_some_and(|computing| computing.below.contains(&slot))
    }

    /// `while(condition) body` in a loop that only computes. The condition
    /// stands behind the body, so that a turn has one jump.
    pub(super) fn computing_while(
        &mut self,
        condition: &Expr,
        body: &Expr,
    ) -> Result<(), Diagnostic> {
        let turn = self.asm.new_label();
        let test = self.asm.new_label();
        self.asm.branch(test, BranchKind::Unconditional);
        self.asm.bind(turn);
        let below: Vec<u32> = counted_up(condition, body)
            .into_iter()
            .filter_map(|name| self.lookup(name))
            .map(|(slot, _)| slot)
            .filter(|slot| matches!(self.homes.get(slot), Some(Home::Word(_))))
            .collect();
        let computing = self.computing.as_mut().expect("in a loop");
        let known = computing.below.len();
        computing.below.extend(below);
        let result = self.loop_body(body);
        let computing = self.computing.as_mut().expect("in a loop");
        computing.below.truncate(known);
        result?;
        self.asm.bind(test);
        self.emit_gen_mutator_poll();
        self.emit_branch_on(condition, true, turn)
    }

    /// Put what the loop changed back where the code around it looks. Clobbers
    /// x1.
    pub(super) fn emit_leave_homes(&mut self) {
        let Some(computing) = &self.computing else {
            return;
        };
        for slot in &computing.changed {
            match self.homes[slot] {
                Home::Word(home) => self.asm.store_local(home, *slot),
                Home::Double(home) => {
                    self.asm.fmov_x_from_d(Reg::X1, home);
                    self.asm.store_local(Reg::X1, *slot);
                }
            }
        }
    }

    /// Fill in the slots of `array` for the array in x0.
    fn emit_find_storage(&mut self, array: LoopArray) {
        let empty = self.asm.new_label();
        let fits = self.asm.new_label();
        self.asm.mov_reg(Reg::X3, Reg::X0);
        self.asm.ldr_imm(Reg::X1, Reg::X3, SIZE);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.branch(empty, BranchKind::CompareZero(Reg::X1));
        self.emit_gc_load_ptr(Reg::X3, STORAGE);
        self.asm.ldr_imm(Reg::X1, Reg::X3, SIZE);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // the capacity
        self.asm.cmp_reg(Reg::X1, Reg::X2);
        self.asm.branch(fits, BranchKind::Conditional(Cond::Cc));
        self.asm.mov_reg(Reg::X1, Reg::X2);
        self.asm.bind(fits);
        self.asm.bind(empty);
        self.store_slot(Reg::X0, array.storage);
        self.store_slot(Reg::X1, array.length);
    }

    /// The register that holds a slot: its home, or `otherwise` after a load.
    pub(super) fn slot_register(&mut self, slot: u32, otherwise: Reg) -> Reg {
        if let Some(Home::Word(home)) = self.homes.get(&slot) {
            return *home;
        }
        self.load_slot(otherwise, slot);
        otherwise
    }

    /// What the loop knows about the array that `array` names.
    pub(super) fn loop_array(&self, array: &Expr) -> Option<LoopArray> {
        let Expr::Identifier { name, .. } = array else {
            return None;
        };
        let (slot, _) = self.lookup(name)?;
        self.computing.as_ref()?.arrays.get(&slot).copied()
    }

    /// The index `at`, and the register that holds it: x0, x4 or a home.
    fn loop_index(&mut self, at: &Expr) -> Result<Reg, Diagnostic> {
        if self.plain_operand(at) != Some(ValueType::Int) {
            self.array_index(at)?;
            return Ok(Reg::X0);
        }
        if let Expr::Identifier { name, .. } = at
            && let Some((slot, _)) = self.lookup(name)
        {
            return Ok(self.slot_register(slot, Reg::X4));
        }
        self.load_plain_operand(Reg::X4, at);
        Ok(Reg::X4)
    }

    /// Go to a report unless `index` is below `length`.
    fn emit_check_index(&mut self, index: Reg, length: Reg, slot: Option<u32>, span: Span) {
        self.asm.cmp_reg(index, length);
        let label = self.asm.new_label();
        self.asm.leave_unless(label, Cond::Cc);
        let site = self.error_site.clone();
        let computing = self.computing.as_mut().expect("in a loop");
        computing
            .out_of_range
            .push((label, index, slot, site, span));
    }

    /// Go to a report unless `index` is one of `array`. Answers the register
    /// with the address of the storage. Clobbers x1 and x3.
    fn emit_loop_access(&mut self, array: LoopArray, index: Reg, span: Span) -> Reg {
        let length = self.slot_register(array.length, Reg::X1);
        self.emit_check_index(index, length, Some(array.length), span);
        self.slot_register(array.storage, Reg::X3)
    }

    /// x0 = the storage of the array in x3, of which `index`, which is not x0
    /// or x1, is an element.
    fn emit_access(&mut self, index: Reg, span: Span) {
        self.asm.ldr_imm(Reg::X1, Reg::X3, SIZE);
        self.emit_check_index(index, Reg::X1, None, span);
        self.emit_gc_load_ptr(Reg::X3, STORAGE);
        self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
        self.emit_check_index(index, Reg::X1, None, span);
    }

    /// `array[at]` in a loop that only computes. The element can be another
    /// array; nothing here needs a root.
    pub(super) fn loop_array_get(
        &mut self,
        array: &Expr,
        at: &Expr,
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        if self.computing.is_none() {
            return Ok(None);
        }
        let (element, storage, index) = if let Some(array) = self.loop_array(array) {
            let index = self.loop_index(at)?;
            let storage = self.emit_loop_access(array, index, span);
            (array.element, storage, index)
        } else {
            let (_, element) = self.array(array)?;
            let index = if self.plain_operand(at) == Some(ValueType::Int) {
                self.asm.mov_reg(Reg::X3, Reg::X0);
                self.loop_index(at)?
            } else {
                let waiting = self.emit_wait(Reg::X0);
                self.array_index(at)?;
                self.asm.mov_reg(Reg::X4, Reg::X0);
                self.emit_take_back(waiting, Reg::X3);
                Reg::X4
            };
            self.emit_access(index, span);
            (element, Reg::X0, index)
        };
        self.emit_load_element(element, storage, index);
        Ok(Some(unpacked(element)))
    }

    /// `array[at] = value` in a loop that only computes.
    pub(super) fn loop_array_set(
        &mut self,
        array: &Expr,
        at: &Expr,
        value: &Expr,
        span: Span,
    ) -> Result<bool, Diagnostic> {
        if self.computing.is_none() {
            return Ok(false);
        }
        let known = self.loop_array(array);
        let (element, waiting_array) = match known {
            Some(array) => (array.element, None),
            None => {
                let (_, element) = self.array(array)?;
                (element, Some(self.emit_wait(Reg::X0)))
            }
        };
        // Assigning to a variable in the value must not move the index.
        let quiet = self.is_quiet(value);
        let index = if quiet
            && unpacked(element) == ValueType::Double
            && self.has_doubles(1)
            && self.is_double(value)
            && self.is_quiet(at)
        {
            let value = self.double_operand(value)?;
            let index = self.loop_index(at)?;
            self.asm.fmov_x_from_d(Reg::X2, value);
            self.release_double(value);
            index
        } else if quiet && self.plain_operand(at) == Some(ValueType::Int) {
            self.array_value(value, element)?;
            self.asm.mov_reg(Reg::X2, Reg::X0);
            self.loop_index(at)?
        } else {
            self.array_index(at)?;
            let waiting = self.emit_wait(Reg::X0);
            self.array_value(value, element)?;
            self.asm.mov_reg(Reg::X2, Reg::X0);
            self.emit_take_back(waiting, Reg::X4);
            Reg::X4
        };
        let (storage, index) = match (known, waiting_array) {
            (Some(array), _) => (self.emit_loop_access(array, index, span), index),
            (None, waiting) => {
                let index = if index == Reg::X0 {
                    self.asm.mov_reg(Reg::X4, Reg::X0);
                    Reg::X4
                } else {
                    index
                };
                self.emit_take_back(waiting.flatten(), Reg::X3);
                self.emit_access(index, span);
                (Reg::X0, index)
            }
        };
        self.emit_store_element(element, storage, index);
        self.asm.mov_imm64(Reg::X0, 0);
        Ok(true)
    }

    /// The builtin behind a method of the prelude's arrays that only looks.
    pub(super) fn array_method(
        &mut self,
        target: &Expr,
        method: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Option<Expr> {
        if !arguments.is_empty() || !matches!(method, "size" | "isEmpty") {
            return None;
        }
        let ty = self.static_type_under(target, &mut Vec::new(), 0)?;
        self.array_element(ty)?;
        let size = crate::en_call("Array#size", vec![target.clone()], span);
        if method == "size" {
            return Some(size);
        }
        Some(Expr::Binary {
            lhs: Box::new(size),
            op: BinaryOp::Equal,
            rhs: Box::new(zero(span)),
            span,
        })
    }

    /// Keep an operand, which is no reference, while another one is computed:
    /// in a register if one is free, or else on the stack.
    pub(super) fn emit_wait(&mut self, operand: Reg) -> Option<Reg> {
        let free = self
            .computing
            .as_mut()
            .and_then(|computing| computing.free.pop());
        match free {
            Some(register) => self.asm.mov_reg(register, operand),
            None => self.asm.push(operand),
        }
        free
    }

    pub(super) fn emit_take_back(&mut self, waiting: Option<Reg>, operand: Reg) {
        let Some(register) = waiting else {
            self.asm.pop(operand);
            return;
        };
        self.asm.mov_reg(operand, register);
        let computing = self.computing.as_mut().expect("in a loop");
        computing.free.push(register);
    }

    /// A slot for a variable `name` declared in the loop, if there is a
    /// register for it.
    pub(super) fn slot_in_register(&mut self, name: &str, ty: ValueType) -> Option<u32> {
        let home = *self.computing.as_ref()?.inner.get(name)?;
        if matches!(home, Home::Double(_)) && ty != ValueType::Double {
            return None;
        }
        let slot = self.reserve_locals(8);
        self.homes.insert(slot, home);
        self.debug_home(slot, home);
        Some(slot)
    }

    /// `name = value` for a `Double` declared in the loop that has a register:
    /// its slot, or None, having done nothing, for anything else.
    pub(super) fn declare_double(
        &mut self,
        name: &str,
        value: &Expr,
    ) -> Result<Option<u32>, Diagnostic> {
        let Some(Home::Double(home)) = self
            .computing
            .as_ref()
            .and_then(|computing| computing.inner.get(name).copied())
        else {
            return Ok(None);
        };
        if !self.is_double(value) {
            return Ok(None);
        }
        self.double_into(value, home)?;
        Ok(self.slot_in_register(name, ValueType::Double))
    }

    /// The slots of a loop that counts: the counter's and its end's.
    pub(super) fn counter_slots(&mut self, counter: &str) -> (u32, u32) {
        let mut slot = |name: &str| {
            self.slot_in_register(name, ValueType::Int)
                .unwrap_or_else(|| self.reserve_locals(8))
        };
        (slot(counter), slot(&end_of(counter)))
    }

    // ---- operations on registers

    /// Whether `expr` is known to be a `Double`.
    pub(super) fn is_double(&mut self, expr: &Expr) -> bool {
        self.static_type_under(expr, &mut Vec::new(), 0) == Some(ValueType::Double)
    }

    /// Whether `needed` more doubles can be computed at once.
    fn has_doubles(&self, needed: u32) -> bool {
        self.computing
            .as_ref()
            .is_some_and(|computing| computing.next_double + needed <= COMPUTING.end)
    }

    fn take_double(&mut self) -> u32 {
        let computing = self.computing.as_mut().expect("in a loop");
        computing.next_double += 1;
        computing.next_double - 1
    }

    /// Give back what `double_operand` answered, the last one first.
    fn release_double(&mut self, register: u32) {
        if COMPUTING.contains(&register) {
            let computing = self.computing.as_mut().expect("in a loop");
            computing.next_double -= 1;
            debug_assert_eq!(computing.next_double, register);
        }
    }

    /// The register with the value of `expr`, a number that counts as a
    /// `Double`: the home of a variable, or a new one of `COMPUTING`.
    fn double_operand(&mut self, expr: &Expr) -> Result<u32, Diagnostic> {
        if let Expr::Identifier { name, .. } = expr
            && let Some((slot, _)) = self.lookup(name)
            && let Some(Home::Double(home)) = self.homes.get(&slot)
        {
            return Ok(*home);
        }
        let register = self.take_double();
        self.double_into(expr, register)?;
        Ok(register)
    }

    /// Two operands. The first one waits in its register for the second.
    fn double_operands(&mut self, lhs: &Expr, rhs: &Expr) -> Result<(u32, u32), Diagnostic> {
        let mut left = self.double_operand(lhs)?;
        if !COMPUTING.contains(&left) && !self.is_quiet(rhs) {
            // The second one could change the variable.
            let copy = self.take_double();
            self.asm.fmov_d(copy, left);
            left = copy;
        }
        Ok((left, self.double_operand(rhs)?))
    }

    /// `register` = the value of `expr`, a number that counts as a `Double`.
    /// The register changes last, so `expr` may read what is in it.
    pub(super) fn double_into(&mut self, expr: &Expr, register: u32) -> Result<(), Diagnostic> {
        if let Expr::Identifier { name, .. } = expr
            && let Some((slot, _)) = self.lookup(name)
            && let Some(Home::Double(home)) = self.homes.get(&slot).copied()
        {
            // Not by way of x0, which takes several cycles.
            if home != register {
                self.asm.fmov_d(register, home);
            }
            return Ok(());
        }
        match expr {
            Expr::Binary { lhs, op, rhs, .. }
                if matches!(
                    op,
                    BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide
                ) && self.has_doubles(2)
                    && self.is_double(expr) =>
            {
                let (left, right) = self.double_operands(lhs, rhs)?;
                match op {
                    BinaryOp::Add => self.asm.fadd_d(register, left, right),
                    BinaryOp::Subtract => self.asm.fsub_d(register, left, right),
                    BinaryOp::Multiply => self.asm.fmul_d(register, left, right),
                    _ => self.asm.fdiv_d(register, left, right),
                }
                self.release_double(right);
                self.release_double(left);
            }
            Expr::Unary {
                op: op @ (UnaryOp::Minus | UnaryOp::Narrow(NarrowKind::Float32)),
                expr: operand,
                ..
            } if self.has_doubles(1) && self.is_double(operand) => {
                let operand = self.double_operand(operand)?;
                if *op == UnaryOp::Minus {
                    self.asm.fneg_d(register, operand);
                } else {
                    self.asm.fcvt_s_from_d(0, operand);
                    self.asm.fcvt_d_from_s(register, 0);
                }
                self.release_double(operand);
            }
            _ => match self.present_expression(expr)? {
                ValueType::Int => self.asm.scvtf_d_from_x(register, Reg::X0),
                ValueType::Double => self.emit_double_from_x0(register),
                _ => return Err(unsupported(expr.span(), "this operand")),
            },
        }
        Ok(())
    }

    /// `register` = the double in x0, or right from the array if x0 was just
    /// loaded from one. x0 is of no use afterwards.
    fn emit_double_from_x0(&mut self, register: u32) {
        match self.last_double.take() {
            Some((start, end, storage, index))
                if end == self.asm.code_end() && self.asm.undo_to(start) =>
            {
                self.asm
                    .load_double_item(register, storage, index, ELEMENTS);
            }
            _ => self.asm.fmov_d_from_x(register, Reg::X0),
        }
    }

    /// `lhs op rhs` in a loop that only computes, straight from the registers
    /// of the variables. Answers None, having done nothing, for what the
    /// general code is as good for.
    pub(super) fn binary_of_registers(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
    ) -> Result<Option<ValueType>, Diagnostic> {
        if self.computing.is_none() {
            return Ok(None);
        }
        let types = [lhs, rhs].map(|side| self.static_type_under(side, &mut Vec::new(), 0));
        match types {
            [Some(ValueType::Int), Some(ValueType::Int)] => self.binary_of_words(lhs, op, rhs),
            [
                Some(ValueType::Int | ValueType::Double),
                Some(ValueType::Int | ValueType::Double),
            ] if self.has_doubles(2) => {
                let compared = match op {
                    BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide => {
                        None
                    }
                    BinaryOp::Less => Some(Cond::Mi),
                    BinaryOp::LessEqual => Some(Cond::Ls),
                    BinaryOp::Greater => Some(Cond::Gt),
                    BinaryOp::GreaterEqual => Some(Cond::Ge),
                    BinaryOp::Equal => Some(Cond::Eq),
                    BinaryOp::NotEqual => Some(Cond::Ne),
                    _ => return Ok(None),
                };
                let (left, right) = self.double_operands(lhs, rhs)?;
                self.release_double(right);
                self.release_double(left);
                if let Some(cond) = compared {
                    self.asm.fcmp_d(left, right);
                    self.emit_condition(cond);
                    return Ok(Some(ValueType::Bool));
                }
                match op {
                    BinaryOp::Add => self.asm.fadd_d(0, left, right),
                    BinaryOp::Subtract => self.asm.fsub_d(0, left, right),
                    BinaryOp::Multiply => self.asm.fmul_d(0, left, right),
                    _ => self.asm.fdiv_d(0, left, right),
                }
                self.asm.fmov_x_from_d(Reg::X0, 0);
                Ok(Some(ValueType::Double))
            }
            _ => Ok(None),
        }
    }

    /// The same for integers. The answer is in x0.
    fn binary_of_words(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let compared = match op {
            BinaryOp::Less => Some(Cond::Lt),
            BinaryOp::LessEqual => Some(Cond::Le),
            BinaryOp::Greater => Some(Cond::Gt),
            BinaryOp::GreaterEqual => Some(Cond::Ge),
            BinaryOp::Equal => Some(Cond::Eq),
            BinaryOp::NotEqual => Some(Cond::Ne),
            BinaryOp::Add
            | BinaryOp::Subtract
            | BinaryOp::Multiply
            | BinaryOp::BitAnd
            | BinaryOp::BitOr
            | BinaryOp::BitXor
            | BinaryOp::Long(ArithOp::Add | ArithOp::Subtract | ArithOp::Multiply) => None,
            _ => return Ok(None),
        };
        // `n % 8 == 0` looks at three bits.
        if let (
            Expr::Binary {
                lhs: number,
                op: BinaryOp::Remainder | BinaryOp::Long(ArithOp::Remainder),
                rhs: divisor,
                ..
            },
            Expr::Int { value: 0, .. },
            BinaryOp::Equal | BinaryOp::NotEqual,
        ) = (lhs, rhs, op)
            && let Expr::Int { value: divisor, .. } = divisor.as_ref()
            && *divisor > 1
            && divisor.count_ones() == 1
        {
            let number = self.word_operand(number, Reg::X0)?;
            self.asm.mov_imm64(Reg::X1, *divisor as u64 - 1);
            self.asm.tst_reg(number, Reg::X1);
            self.emit_condition(compared.expect("a comparison"));
            return Ok(Some(ValueType::Bool));
        }
        let small = match rhs {
            Expr::Int { value, .. } => u32::try_from(*value).ok().filter(|value| *value < 4096),
            _ => None,
        };
        if let Some(value) = small
            && (compared.is_some() || matches!(op, BinaryOp::Add | BinaryOp::Subtract))
        {
            let left = self.word_operand(lhs, Reg::X0)?;
            if let Some(cond) = compared {
                self.asm.cmp_imm(left, value);
                self.emit_condition(cond);
                return Ok(Some(ValueType::Bool));
            }
            if op == BinaryOp::Add {
                self.asm.add_reg_imm(Reg::X0, left, value);
            } else {
                self.asm.sub_reg_imm(Reg::X0, left, value);
            }
            self.emit_int_range_check();
            return Ok(Some(ValueType::Int));
        }
        let (left, right) = if self.plain_operand(rhs).is_some() {
            let left = self.word_operand(lhs, Reg::X0)?;
            (left, self.word_operand(rhs, Reg::X1)?)
        } else if self.plain_operand(lhs).is_some() && self.is_quiet(rhs) {
            let right = self.word_operand(rhs, Reg::X0)?;
            (self.word_operand(lhs, Reg::X1)?, right)
        } else {
            self.word(lhs)?;
            let waiting = self.emit_wait(Reg::X0);
            self.word(rhs)?;
            match waiting {
                Some(register) => {
                    // Read before anything else can take it.
                    let computing = self.computing.as_mut().expect("in a loop");
                    computing.free.push(register);
                    (register, Reg::X0)
                }
                None => {
                    self.asm.pop(Reg::X1);
                    (Reg::X1, Reg::X0)
                }
            }
        };
        if let Some(cond) = compared {
            self.asm.cmp_reg(left, right);
            self.emit_condition(cond);
            return Ok(Some(ValueType::Bool));
        }
        let x0 = Reg::X0;
        match op {
            BinaryOp::Add => self.asm.add_reg(x0, left, right),
            BinaryOp::Subtract => self.asm.sub_reg(x0, left, right),
            BinaryOp::Multiply => self.asm.mul_reg(x0, left, right),
            BinaryOp::BitAnd => self.asm.and_reg(x0, left, right),
            BinaryOp::BitOr => self.asm.orr_reg(x0, left, right),
            BinaryOp::BitXor => self.asm.eor_reg(x0, left, right),
            BinaryOp::Long(ArithOp::Add) => {
                self.asm.adds_reg(x0, left, right);
                self.emit_overflow_unless(Cond::Vc);
            }
            BinaryOp::Long(ArithOp::Subtract) => {
                self.asm.subs_reg(x0, left, right);
                self.emit_overflow_unless(Cond::Vc);
            }
            _ => {
                let fits = self.asm.mul_checked(x0, left, right, Reg::X2);
                self.emit_overflow_unless(fits);
            }
        }
        if matches!(op, BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply) {
            self.emit_int_range_check();
        }
        Ok(Some(ValueType::Int))
    }

    /// The value of `expr`, an integer, in x0.
    fn word(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        match self.present_expression(expr)? {
            ValueType::Int => Ok(()),
            _ => Err(unsupported(expr.span(), "this operand")),
        }
    }

    /// The register that has the integer `expr`: the home of a variable, or
    /// `otherwise`, for which x0 is computed first.
    fn word_operand(&mut self, expr: &Expr, otherwise: Reg) -> Result<Reg, Diagnostic> {
        if self.plain_operand(expr).is_none() {
            self.word(expr)?;
            self.asm.mov_reg(otherwise, Reg::X0);
            return Ok(otherwise);
        }
        if let Expr::Identifier { name, .. } = expr
            && let Some((slot, _)) = self.lookup(name)
        {
            return Ok(self.slot_register(slot, otherwise));
        }
        self.load_plain_operand(otherwise, expr);
        Ok(otherwise)
    }

    fn survey_statement(&mut self, expr: &Expr, survey: &mut Survey) -> Option<()> {
        match expr {
            Expr::Unit { .. } => Some(()),
            Expr::Block { expressions, .. } => {
                let known = survey.types.len();
                survey.scopes.push(HashSet::default());
                for expression in expressions {
                    self.survey_statement(expression, survey)?;
                }
                survey.scopes.pop();
                survey.types.truncate(known);
                Some(())
            }
            Expr::VarDecl {
                name,
                value,
                mutable,
                annotation,
                ..
            } => {
                self.survey_value(value, survey)?;
                let ty = self.static_type_under(value, &mut survey.types, 0);
                // A number in a variable that may be null is an object.
                if *mutable
                    && let Some(annotation) = annotation
                    && !is_boxed_scalar(
                        self.declared_mutable_type(annotation, ty.unwrap_or(ValueType::Int)),
                    )
                {
                    return None;
                }
                // One that functions share is an object.
                if *mutable
                    && (self.shares_mutable(name)
                        || self.binding_query(
                            super::generator_object::BindingFact::SharedGlobal,
                            name,
                        ))
                {
                    return None;
                }
                survey.declare(name, ty);
                Some(())
            }
            Expr::Assign { name, value, .. } => {
                self.survey_value(value, survey)?;
                if survey.counters.contains(name) {
                    return None;
                }
                self.survey_variable(name, CHANGES, survey)?;
                if !survey.is_inner(name) {
                    survey.changed.insert(name.clone());
                }
                Some(())
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                self.survey_value(condition, survey)?;
                self.survey_statement(then_branch, survey)?;
                match else_branch {
                    Some(branch) => self.survey_statement(branch, survey),
                    None => Some(()),
                }
            }
            Expr::While {
                condition, body, ..
            } => {
                let turns = survey.turns;
                survey.turns = turns.saturating_mul(TURNS).min(1 << 40);
                self.survey_value(condition, survey)?;
                self.survey_statement(body, survey)?;
                survey.turns = turns;
                Some(())
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                span,
            } => {
                let Some((start, end, _)) = counted_range(iterable) else {
                    if let Some(element) = self.computing_list(iterable, survey) {
                        let turns = survey.turns;
                        survey.turns = turns.saturating_mul(TURNS).min(1 << 40);
                        survey.scopes.push(HashSet::default());
                        let known = survey.types.len();
                        survey.declare(binding, Some(element));
                        survey.declare(&cell_of(binding), Some(ValueType::Int));
                        self.survey_statement(body, survey)?;
                        survey.scopes.pop();
                        survey.types.truncate(known);
                        survey.turns = turns;
                        return Some(());
                    }
                    let by_index = foreach_by_index(binding, iterable, body, *span)?;
                    return self.survey_statement(&by_index, survey);
                };
                self.survey_value(start, survey)?;
                self.survey_value(end, survey)?;
                let turns = survey.turns;
                survey.turns = turns.saturating_mul(TURNS).min(1 << 40);
                survey.scopes.push(HashSet::default());
                let known = survey.types.len();
                survey.declare(binding, Some(ValueType::Int));
                survey.declare(&end_of(binding), Some(ValueType::Int));
                survey.counters.insert(binding.clone());
                self.survey_statement(body, survey)?;
                survey.scopes.pop();
                survey.types.truncate(known);
                survey.turns = turns;
                Some(())
            }
            Expr::ExitTarget { kind, body, .. } if *kind != ExitKind::Return => {
                survey.exits.push(*kind);
                self.survey_statement(body, survey)?;
                survey.exits.pop();
                Some(())
            }
            Expr::Exit { kind, value, .. } => {
                if *kind != ExitKind::Return {
                    return survey.exits.contains(kind).then_some(());
                }
                match value.as_ref() {
                    Expr::Unit { .. } => Some(()),
                    value => self.survey_value(value, survey),
                }
            }
            Expr::Call { .. } if let Some((number, body, arguments)) = inlined_call(expr) => {
                if !self.arguments_fit(number, arguments, &mut survey.types) {
                    return None;
                }
                self.survey_statement(body, survey)
            }
            Expr::Call {
                callee, arguments, ..
            } => match (callee.as_ref(), arguments.as_slice()) {
                (Expr::Identifier { name, .. }, [array, at, value]) if name == "Array#set" => {
                    self.retreat.is_none().then_some(())?;
                    let element = self.survey_array(array, survey)?;
                    self.survey_operands(at, value, survey)?;
                    survey.waiting += 1;
                    is_boxed_scalar(element).then_some(())
                }
                _ => self.survey_value(expr, survey),
            },
            other => self.survey_value(other, survey),
        }
    }

    /// The type of the elements if `iterable` is a list from outside that a
    /// loop can walk over without knowing the collector: its elements are no
    /// references, and nothing polls.
    fn computing_list(&mut self, iterable: &Expr, survey: &Survey) -> Option<ValueType> {
        let Expr::Identifier { name, .. } = iterable else {
            return None;
        };
        if survey.is_inner(name) || self.thread_routines().is_some() {
            return None;
        }
        let (slot, ValueType::List(element)) = self.lookup(name)? else {
            return None;
        };
        let element = elem_value_type(element);
        let plain = is_boxed_scalar(element) && !self.boxed_mutable_slots.contains(&slot);
        plain.then_some(element)
    }

    /// `foreach(binding in list) body` in a loop that only computes, if `list`
    /// is a list.
    pub(super) fn computing_list_loop(
        &mut self,
        binding: &str,
        list: &Expr,
        body: &Expr,
    ) -> Result<bool, Diagnostic> {
        let Some(ValueType::List(element)) = self.static_type_under(list, &mut Vec::new(), 0)
        else {
            return Ok(false);
        };
        let ty = elem_value_type(element);
        // The cell is a reference that no root holds. Nothing moves it before
        // the loop is over, and the list keeps it alive.
        let mut slot = |name: &str, ty| {
            self.slot_in_register(name, ty)
                .unwrap_or_else(|| self.reserve_locals(8))
        };
        let cell = slot(&cell_of(binding), ValueType::Int);
        let element = slot(binding, ty);
        self.expression(list)?;
        self.store_slot(Reg::X0, cell);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cell);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_load_field(Reg::X0, 0, ty);
        self.store_slot(Reg::X0, element);
        self.loop_turn(binding, element, ty, body)?;
        self.load_slot(Reg::X0, cell);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cell);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        Ok(true)
    }

    fn survey_variable(&mut self, name: &str, times: u64, survey: &mut Survey) -> Option<()> {
        if !survey.is_inner(name) {
            let (_, ty) = self.lookup(name)?;
            if !is_boxed_scalar(ty) {
                return None;
            }
        }
        survey.count(name, times);
        Some(())
    }

    /// An array from outside, or one that is an element of such an array.
    /// Answers the type of its elements.
    fn survey_array(&mut self, array: &Expr, survey: &mut Survey) -> Option<ValueType> {
        match array {
            Expr::Identifier { name, .. } if !survey.is_inner(name) => {
                let (_, ty) = self.lookup(name)?;
                let element = self.array_element(ty)?;
                *survey.arrays.entry(name.clone()).or_default() += survey.turns;
                Some(element)
            }
            Expr::Call {
                callee, arguments, ..
            } => match (callee.as_ref(), arguments.as_slice()) {
                (Expr::Identifier { name, .. }, [array, at]) if name == "Array#get" => {
                    let element = self.survey_element(array, at, survey)?;
                    self.array_element(element)
                }
                _ => None,
            },
            _ => None,
        }
    }

    /// `array[at]`. Answers its type.
    fn survey_element(
        &mut self,
        array: &Expr,
        at: &Expr,
        survey: &mut Survey,
    ) -> Option<ValueType> {
        let element = self.survey_array(array, survey)?;
        let outer = std::mem::take(&mut survey.waiting);
        self.survey_value(at, survey)?;
        survey.waiting = outer.max(survey.waiting + 1);
        Some(element)
    }

    /// Two values, the first of which may have to wait for the second.
    fn survey_operands(&mut self, first: &Expr, second: &Expr, survey: &mut Survey) -> Option<()> {
        let outer = std::mem::take(&mut survey.waiting);
        self.survey_value(second, survey)?;
        let while_waiting = match second {
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } => 0,
            Expr::Identifier { .. } => 0,
            _ => survey.waiting + 1,
        };
        survey.waiting = 0;
        self.survey_value(first, survey)?;
        survey.waiting = survey.waiting.max(while_waiting).max(outer);
        Some(())
    }

    /// A number or truth value. Exits are left to statements: here operands
    /// may be waiting on the stack.
    fn survey_value(&mut self, expr: &Expr, survey: &mut Survey) -> Option<()> {
        match expr {
            Expr::Int { .. } | Expr::Double { .. } | Expr::Bool { .. } => Some(()),
            Expr::Identifier { name, .. } => self.survey_variable(name, 1, survey),
            Expr::Unary { expr, .. } => self.survey_value(expr, survey),
            Expr::Binary { lhs, rhs, .. } => self.survey_operands(lhs, rhs, survey),
            Expr::If {
                condition,
                then_branch,
                else_branch: Some(else_branch),
                ..
            } => {
                self.survey_value(condition, survey)?;
                self.survey_value(then_branch, survey)?;
                self.survey_value(else_branch, survey)
            }
            Expr::Block { expressions, .. } => {
                let (last, before) = expressions.split_last()?;
                let exits = std::mem::take(&mut survey.exits);
                let known = survey.types.len();
                survey.scopes.push(HashSet::default());
                for expression in before {
                    self.survey_statement(expression, survey)?;
                }
                self.survey_value(last, survey)?;
                survey.scopes.pop();
                survey.types.truncate(known);
                survey.exits = exits;
                Some(())
            }
            Expr::Call { .. } if let Some((number, body, arguments)) = inlined_call(expr) => {
                let fits = self.arguments_fit(number, arguments, &mut survey.types)
                    && self.result_fits(number, body, &mut survey.types);
                fits.then_some(())?;
                self.survey_value(body, survey)
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref() {
                    let builtin = self.array_method(target, field, arguments, expr.span())?;
                    return self.survey_value(&builtin, survey);
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                match (name.as_str(), arguments.as_slice()) {
                    ("Array#get", [array, at]) => {
                        let element = self.survey_element(array, at, survey)?;
                        is_boxed_scalar(element).then_some(())
                    }
                    ("Array#size", [array]) => self.survey_array(array, survey).map(|_| ()),
                    (
                        "double" | "int" | "floor" | "ceil" | "round" | "abs" | "sqrt"
                        | "__float64ToInt64" | "__doubleBits" | "__doubleFromBits",
                        [value],
                    ) if self.is_builtin_name(name) => self.survey_value(value, survey),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// Whether nothing in the program goes by the name of this builtin.
    fn is_builtin_name(&self, name: &str) -> bool {
        self.lookup(name).is_none()
            && self.lookup_lambda(name).is_none()
            && self.lookup_alias(name).is_none()
            && !self.functions.has(name)
            && !self.generic_functions.has(name)
    }
}
