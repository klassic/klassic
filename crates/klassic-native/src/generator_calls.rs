//! How the generator passes values a function reads besides its
//! arguments: the program's own bindings, and what a lambda argument closed
//! over. Both travel as hidden trailing arguments, so a function's frame holds
//! everything it reads and a thread's copy of a frame is complete.

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::Span;
use klassic_syntax::Expr;

use super::generator_closures::plain_name;
use super::{ARG_REGS, Emitter, ValueType, is_heap_pointer, unsupported};
use crate::machine::{BranchKind, Label, Machine, Reg};
use crate::owned_tables::assigns;
use klassic_span::Diagnostic;

/// A value passed besides the declared arguments.
#[derive(Clone, Debug)]
pub(super) struct Hidden {
    /// What the callee binds it to.
    pub(super) name: String,
    pub(super) ty: ValueType,
    /// The slot holds a box shared with whoever else sees the variable.
    pub(super) boxed: bool,
}

/// Which of the program's own bindings each function needs, itself or through
/// what it calls.
#[derive(Clone, Debug, Default)]
pub(crate) struct GlobalUses {
    names: HashSet<String>,
    uses: HashMap<String, HashSet<String>>,
    /// Those of `names` that are declared `mutable`.
    mutable: HashSet<String>,
}

/// The scope entry that finds a program binding whatever shadows its name.
pub(super) fn global_key(name: &str) -> String {
    format!("$global${name}")
}

/// The program binding a scope entry made by `global_key` stands for.
pub(super) fn global_name(key: &str) -> Option<&str> {
    key.strip_prefix("$global$")
}

/// The variables and functions `expr` mentions and does not bind itself. A
/// method call names its function by the field, which is listed with a dot in
/// front: `r.count()` can call `count` but does not read a variable of that name.
/// Without a call `r.count` is a field.
fn mentioned_names(expr: &Expr) -> HashSet<String> {
    fn methods(expr: &Expr, names: &mut HashSet<String>) {
        if let Expr::Call { callee, .. } = expr
            && let Expr::FieldAccess { field, .. } = callee.as_ref()
        {
            names.insert(format!(".{field}"));
        }
        for child in crate::expr_walk::children(expr) {
            methods(child, names);
        }
    }
    let mut names = crate::expr_walk::free_names(expr);
    methods(expr, &mut names);
    names
}

impl GlobalUses {
    pub(crate) fn of_program(program: &Expr) -> Self {
        let Expr::Block { expressions, .. } = program else {
            return Self::default();
        };
        let mut globals = HashSet::default();
        let mut changing = HashSet::default();
        let mut uses: HashMap<String, HashSet<String>> = HashMap::default();
        let mut add =
            |name: &str, params: &[String], body: &Expr, function: bool, method: Option<&str>| {
                let mut mentioned = mentioned_names(body);
                for param in params {
                    mentioned.remove(param);
                }
                // The field of a record may have the name of a variable, which has
                // nothing to do with it: only functions are called with a dot.
                let dotted = [Some(name), method]
                    .into_iter()
                    .flatten()
                    .filter(|_| function)
                    .map(|name| format!(".{name}"));
                let plain = [Some(name), method].into_iter().flatten();
                for key in plain.map(str::to_owned).chain(dotted) {
                    uses.entry(key)
                        .or_default()
                        .extend(mentioned.iter().cloned());
                }
            };
        for expression in expressions {
            match expression {
                Expr::VarDecl {
                    name,
                    value,
                    mutable,
                    ..
                } => {
                    globals.insert(name.clone());
                    if *mutable {
                        changing.insert(name.clone());
                    }
                    // A name bound to a function needs what the function does.
                    // What any other value mentions was read when it was made.
                    let mut rest = vec![value.as_ref()];
                    if matches!(value.as_ref(), Expr::Identifier { .. }) {
                        add(name, &[], value, false, None);
                    }
                    while let Some(part) = rest.pop() {
                        if matches!(part, Expr::Lambda { .. }) {
                            add(name, &[], part, false, None);
                        } else {
                            rest.extend(crate::expr_walk::children(part));
                        }
                    }
                }
                Expr::DefDecl {
                    name,
                    details,
                    body,
                    ..
                } => {
                    let params = &details.params;
                    // Desugaring puts the receiver in parameter zero.
                    // Type names, module paths and methods may all contain
                    // underscores, so splitting the symbol is ambiguous.
                    let method = name.strip_prefix("__ext_").and_then(|suffix| {
                        let receiver = details.param_annotations.first()?.as_ref()?;
                        let key = crate::normalise_native_receiver(&receiver.text);
                        suffix.strip_prefix(&key)?.strip_prefix('_')
                    });
                    add(name, params, body, true, method)
                }
                Expr::InstanceDeclaration { methods, .. }
                | Expr::ExtensionDeclaration { methods, .. } => {
                    for method in methods {
                        if let Expr::DefDecl {
                            name,
                            details,
                            body,
                            ..
                        } = method
                        {
                            let params = &details.params;
                            add(name, params, body, true, None);
                        }
                    }
                }
                _ => {}
            }
        }
        let mut uses = Self {
            names: globals,
            mutable: changing,
            uses,
        };
        uses.close();
        uses
    }

    pub(super) fn is_global(&self, name: &str) -> bool {
        self.names.contains(name)
    }

    pub(super) fn is_mutable_global(&self, name: &str) -> bool {
        self.mutable.contains(name)
    }

    /// What calling the function a mention stands for reads.
    fn used_through(&self, mention: &str) -> Option<&HashSet<String>> {
        self.uses.get(mention)
    }

    /// The first program binding that the function `name` can reach.
    pub(super) fn any_reached_by(&self, name: &str) -> Option<&String> {
        self.uses.get(name)?.iter().min()
    }

    /// Follow the calls until nothing new turns up, then keep only globals.
    fn close(&mut self) {
        if self.names.is_empty() {
            self.uses.clear();
            return;
        }
        let mut globals: Vec<&String> = self.names.iter().collect();
        globals.sort_unstable();
        let number_of: HashMap<&str, usize> = globals
            .iter()
            .enumerate()
            .map(|(number, name)| (name.as_str(), number))
            .collect();
        let keys: Vec<&String> = self.uses.keys().collect();
        let place_of: HashMap<&str, usize> = keys
            .iter()
            .enumerate()
            .map(|(place, name)| (name.as_str(), place))
            .collect();
        // A bit for each global that a name reaches, and what it leads to.
        let mut reached = vec![vec![0u64; globals.len().div_ceil(64)]; keys.len()];
        let mut leads_to: Vec<Vec<usize>> = Vec::with_capacity(keys.len());
        for (place, name) in keys.iter().enumerate() {
            let mentioned = &self.uses[*name];
            for global in mentioned.iter().filter_map(|name| number_of.get(&**name)) {
                reached[place][global / 64] |= 1 << (global % 64);
            }
            let next = mentioned.iter().filter_map(|name| place_of.get(&**name));
            leads_to.push(next.copied().filter(|next| *next != place).collect());
        }
        // Functions after those they call, so that few rounds are enough.
        let order = callees_first(&leads_to);
        loop {
            let mut grew = false;
            for &place in &order {
                let mut own = std::mem::take(&mut reached[place]);
                for next in &leads_to[place] {
                    for (own, more) in own.iter_mut().zip(&reached[*next]) {
                        grew |= more & !*own != 0;
                        *own |= more;
                    }
                }
                reached[place] = own;
            }
            if !grew {
                break;
            }
        }
        let closed = keys.iter().zip(&reached).map(|(name, bits)| {
            let used = globals
                .iter()
                .enumerate()
                .filter(|(number, _)| bits[number / 64] >> (number % 64) & 1 == 1)
                .map(|(_, global)| (*global).clone())
                .collect();
            ((*name).clone(), used)
        });
        self.uses = closed.collect();
        // What a program binding's own initial value mentions was read when
        // the binding was made; only functions read later.
        self.uses.retain(|_, used| !used.is_empty());
    }

    /// The program bindings that some function, or a lambda handed to one,
    /// reads or assigns.
    pub(super) fn captured_by_functions(&self, program: &Expr) -> HashSet<String> {
        let Expr::Block { expressions, .. } = program else {
            return HashSet::default();
        };
        let mut captured = HashSet::default();
        for expression in expressions {
            captured.extend(match expression {
                Expr::VarDecl { value, .. } if !matches!(**value, Expr::Lambda { .. }) => {
                    let mut lambdas = HashSet::default();
                    self.in_lambdas(value, &mut lambdas);
                    lambdas
                }
                Expr::VarDecl { .. } | Expr::DefDecl { .. } | Expr::InstanceDeclaration { .. } => {
                    self.reached_by(expression).into_iter().collect()
                }
                other => {
                    let mut lambdas = HashSet::default();
                    self.in_lambdas(other, &mut lambdas);
                    lambdas
                }
            });
        }
        captured
    }

    fn in_lambdas(&self, expr: &Expr, captured: &mut HashSet<String>) {
        if let Expr::Lambda { .. } = expr {
            captured.extend(self.reached_by(expr));
        } else {
            for child in crate::expr_walk::children(expr) {
                self.in_lambdas(child, captured);
            }
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.names.is_empty()
    }

    /// The globals evaluating `expr` can reach, in a fixed order.
    pub(super) fn reached_by(&self, expr: &Expr) -> Vec<String> {
        self.reached_from(&[], expr)
    }

    /// The globals running a function of these parameters can reach, in a
    /// fixed order. A parameter hides the program binding of its name.
    pub(super) fn reached_from(&self, params: &[String], body: &Expr) -> Vec<String> {
        self.reached(params, body, true)
    }

    /// Like `reached_from`, without the globals only `body` itself reads.
    pub(crate) fn reached_through_calls(&self, params: &[String], body: &Expr) -> Vec<String> {
        self.reached(params, body, false)
    }

    fn reached(&self, params: &[String], body: &Expr, directly: bool) -> Vec<String> {
        if self.names.is_empty() {
            return Vec::new();
        }
        let mut mentioned = mentioned_names(body);
        for param in params {
            mentioned.remove(param);
        }
        let mut reached: HashSet<&String> = HashSet::default();
        for name in &mentioned {
            if directly {
                reached.extend(self.names.get(name));
            }
            reached.extend(self.used_through(name).into_iter().flatten());
        }
        let mut reached: Vec<String> = reached.into_iter().cloned().collect();
        reached.sort();
        reached
    }
}

/// All places, each behind those it leads to except where they form a circle.
fn callees_first(leads_to: &[Vec<usize>]) -> Vec<usize> {
    let mut order = Vec::with_capacity(leads_to.len());
    let mut seen = vec![false; leads_to.len()];
    let mut path = Vec::new();
    for start in 0..leads_to.len() {
        if !std::mem::replace(&mut seen[start], true) {
            path.push((start, 0));
        }
        while let Some((place, tried)) = path.last_mut() {
            let Some(&next) = leads_to[*place].get(*tried) else {
                order.push(*place);
                path.pop();
                continue;
            };
            *tried += 1;
            if !std::mem::replace(&mut seen[next], true) {
                path.push((next, 0));
            }
        }
    }
    order
}

/// Where an argument waits for the call.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Passed {
    /// On the machine stack, above those before it.
    Pushed {
        rooted: bool,
    },
    /// In the slot of a variable.
    Slot(u32),
    Constant(u64),
}

impl<M: Machine> Emitter<M> {
    /// Make the program binding just stored at `offset` visible to functions.
    pub(super) fn bind_global(&mut self, name: &str, ty: ValueType, offset: u32) {
        if self.at_top_level() {
            self.bind_local(&global_key(name), ty, offset);
        }
    }

    /// The slot and current type of a program binding in this frame. The
    /// binding's own entry may have been given a wider type since.
    pub(super) fn lookup_global(&self, name: &str) -> Option<(u32, ValueType)> {
        let (offset, ty) = self.lookup(&global_key(name))?;
        let current = self
            .scopes
            .iter()
            .rev()
            .filter_map(|scope| scope.get(name))
            .find(|(slot, _)| *slot == offset);
        Some((offset, current.map_or(ty, |(_, ty)| *ty)))
    }

    /// The program binding a lambda of another frame captured under `name`,
    /// if that is what it captured, in this frame.
    pub(super) fn captured_global(&self, index: usize, name: &str) -> Option<(u32, ValueType)> {
        let slot_of = |wanted: &str| {
            self.lambda_envs[index]
                .values
                .iter()
                .rev()
                .find(|(captured, _, _)| captured == wanted)
                .map(|(_, slot, _)| *slot)
        };
        let slot = slot_of(name)?;
        if slot_of(&global_key(name)) != Some(slot) {
            return None;
        }
        self.lookup_global(name)
    }

    pub(super) fn note_hidden_box(&mut self, name: &str, boxed: bool) {
        let plain = plain_name(name);
        if !boxed
            && self.binding_query(
                super::generator_object::BindingFact::WrittenByFunction,
                plain,
            )
        {
            // The callee would assign its own copy.
            self.object_boxes.push(plain.to_owned());
            self.wants_box.insert(plain.to_owned());
        }
    }

    /// Push the value of the binding at `offset`, rooted when it is a heap
    /// reference, or have it read `late`.
    pub(super) fn push_hidden(
        &mut self,
        name: &str,
        (offset, ty): (u32, ValueType),
        late: bool,
        passed: &mut Vec<Passed>,
    ) -> Hidden {
        let boxed = self.boxed_mutable_slots.contains(&offset);
        self.note_hidden_box(name, boxed);
        if late {
            passed.push(Passed::Slot(offset));
        } else {
            self.load_binding(offset);
            self.push_argument(is_heap_pointer(ty) || boxed, passed);
        }
        Hidden {
            name: name.to_owned(),
            ty,
            boxed,
        }
    }

    /// Push the evaluated argument in x0. The remaining arguments can
    /// allocate, so a heap reference is a root until the callee has it.
    pub(super) fn push_argument(&mut self, heap: bool, passed: &mut Vec<Passed>) {
        if heap {
            self.push_rooted(Reg::X0);
        } else {
            self.push_word(Reg::X0);
        }
        passed.push(Passed::Pushed { rooted: heap });
    }

    /// An argument that is as good read when all others are evaluated, right
    /// into the register it travels in, and its type: a constant, or a variable
    /// that the arguments behind it, `later`, leave alone.
    pub(super) fn late_argument(
        &self,
        argument: &Expr,
        later: &[Expr],
    ) -> Option<(Passed, ValueType)> {
        match argument {
            Expr::Int { value, .. } => Some((Passed::Constant(*value as u64), ValueType::Int)),
            Expr::Double { value, .. } => {
                Some((Passed::Constant(value.to_bits()), ValueType::Double))
            }
            Expr::Bool { value, .. } => {
                Some((Passed::Constant(u64::from(*value)), ValueType::Bool))
            }
            Expr::Identifier { name, .. } => {
                let (slot, ty) = self.lookup(name)?;
                let stays = !self.boxed_mutable_slots.contains(&slot)
                    && !self.homes.contains_key(&slot)
                    && !(self.is_ever_assigned(name)
                        && later.iter().any(|argument| assigns(argument, name)));
                stays.then_some((Passed::Slot(slot), ty))
            }
            _ => None,
        }
    }

    /// Whether a function with these parameters, body and number of arguments
    /// gets all of them in registers, the program bindings it reads included.
    pub(super) fn travels_in_registers(&self, params: &[String], body: &Expr) -> bool {
        params.len() <= ARG_REGS.len()
            && params.len() + self.global_uses.reached_from(params, body).len() <= ARG_REGS.len()
    }

    /// Bring the arguments into their registers: the pushed ones, last one on
    /// top, then the others. x0 comes last, since reading a cell needs it.
    pub(super) fn emit_take_arguments(&mut self, passed: &[Passed]) {
        let registers = || ARG_REGS.iter().zip(passed).rev();
        for (register, passed) in registers() {
            match passed {
                Passed::Pushed { rooted: true } => self.pop_rooted(*register),
                Passed::Pushed { rooted: false } => self.pop_word(*register),
                _ => {}
            }
        }
        for (register, passed) in registers() {
            match passed {
                Passed::Slot(slot) => self.load_slot(*register, *slot),
                Passed::Constant(value) => self.asm.mov_imm64(*register, *value),
                Passed::Pushed { .. } => {}
            }
        }
    }

    /// Pass the program bindings that running any of `functions`, given as
    /// parameters and body, can read.
    pub(super) fn push_globals<'a>(
        &mut self,
        functions: impl IntoIterator<Item = (&'a [String], &'a Expr)>,
        late: bool,
        passed: &mut Vec<Passed>,
    ) -> Vec<Hidden> {
        let mut names: Vec<String> = functions
            .into_iter()
            .flat_map(|(params, body)| self.global_uses.reached_from(params, body))
            .collect();
        names.sort();
        names.dedup();
        let mut hidden = Vec::new();
        for name in names {
            // One without a slot is a function, resolved while compiling, or
            // has not been given its value yet.
            if let Some(binding) = self.lookup_global(&name) {
                hidden.push(self.push_hidden(&name, binding, late, passed));
            }
        }
        hidden
    }

    /// Record what a function compiled once is passed besides its arguments,
    /// or check that this call agrees with the first.
    pub(super) fn settle_globals(
        &mut self,
        function: usize,
        passed: Vec<Hidden>,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let Some(first) = self.functions[function].1.global_params.clone() else {
            self.functions[function].1.global_params = Some(passed);
            return Ok(());
        };
        let agrees = first.len() == passed.len()
            && first.iter().zip(&passed).all(|(a, b)| {
                a.name == b.name && a.boxed == b.boxed && self.same_shape(a.ty, b.ty)
            });
        if agrees {
            Ok(())
        } else {
            Err(unsupported(
                span,
                "calling a function before and after a binding it reads is made",
            ))
        }
    }

    /// Call `label` with the arguments pushed so far, first one deepest, and
    /// drop them. The result is in x0.
    ///
    /// Up to eight travel in registers. More stay on the stack, and x7 points
    /// at the last.
    pub(super) fn emit_call_with_pushed(&mut self, label: Label, passed: &[Passed]) {
        if passed.len() <= ARG_REGS.len() {
            self.emit_take_arguments(passed);
            self.asm.branch(label, BranchKind::Link);
            self.note_call_site();
            return;
        }
        self.asm.add_reg_sp_imm(Reg::X7, 0);
        self.asm.branch(label, BranchKind::Link);
        self.note_call_site();
        // The function reads them through their cells.
        let roots = passed
            .iter()
            .filter(|passed| matches!(passed, Passed::Pushed { rooted: true }))
            .count();
        self.keep_pushed_roots(roots);
        self.forget_pushed_roots(roots);
        self.emit_shadow_pop(roots);
        self.asm.add_sp_imm(M::PUSH_STRIDE * passed.len() as u32);
    }

    /// In a function's prologue: store argument `position` of `count` in the
    /// slot at `offset`. `heap` tells whether it was pushed as a root.
    fn emit_receive_argument(&mut self, position: usize, count: usize, heap: bool, offset: u32) {
        if count <= ARG_REGS.len() {
            self.store_slot(ARG_REGS[position], offset);
            return;
        }
        let from = M::PUSH_STRIDE * (count - 1 - position) as u32;
        if heap {
            self.load_rooted_field(Reg::X0, Reg::X7, from);
        } else {
            self.asm.ldr_imm(Reg::X0, Reg::X7, from);
        }
        self.store_slot(Reg::X0, offset);
    }

    /// In a function's prologue: bind the arguments, declared ones first, and
    /// root the heap references among them.
    pub(super) fn emit_receive_arguments(
        &mut self,
        params: &[(String, ValueType)],
        captures: &[(usize, Hidden)],
        globals: &[Hidden],
    ) {
        let count = params.len() + captures.len() + globals.len();
        let mut roots = Vec::new();
        for (position, (param, ty)) in params.iter().enumerate() {
            let offset = self.declare_local(param, *ty);
            self.emit_receive_argument(position, count, is_heap_pointer(*ty), offset);
            if is_heap_pointer(*ty) {
                roots.push(offset);
            }
        }
        if let Some((_, parameter)) = &mut self.debug.receiving {
            *parameter = false;
        }
        let hidden = captures
            .iter()
            .map(|(lambda, hidden)| (Some(*lambda), hidden))
            .chain(globals.iter().map(|hidden| (None, hidden)));
        for (position, (lambda, hidden)) in hidden.enumerate() {
            let Hidden { name, ty, boxed } = hidden;
            // The names cannot clash with a binding (`$` is not an identifier
            // character).
            let offset = match lambda {
                Some(lambda) => self.declare_local(&format!("$capture{lambda}${name}"), *ty),
                None => self.declare_local(&global_key(name), *ty),
            };
            let heap = is_heap_pointer(*ty) || *boxed;
            self.emit_receive_argument(params.len() + position, count, heap, offset);
            if heap {
                roots.push(offset);
            }
            if *boxed {
                self.boxed_mutable_slots.insert(offset);
                self.borrowed_slots.insert(offset);
            }
            match lambda {
                Some(lambda) => {
                    self.capture_slots
                        .insert((lambda, name.clone()), (offset, *ty));
                }
                // A parameter of the same name hides the program's binding.
                None if params.iter().any(|(param, _)| param == name) => {}
                None => self.bind_local(name, *ty, offset),
            }
        }
        // Only after every argument register has been spilled: rooting a slot
        // uses x0.
        for offset in roots {
            self.adopt_binding_root(offset);
        }
    }
}
