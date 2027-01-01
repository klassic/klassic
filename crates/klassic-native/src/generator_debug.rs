//! What the generator notes down for `debug_info.rs` while it writes code:
//! where each function is, which expression an instruction belongs to, and
//! where the variables are.

use klassic_span::Span;
use klassic_span::collections::HashMap;
use klassic_syntax::{MODULE_PREFIX, with_written_names};

use super::generator_arrays::width;
use super::generator_loops::Home;
use super::{
    Emitter, ListElem, ValueType, is_boxed_scalar, is_collection, is_heap_pointer, shown_variant,
    unpacked,
};
use crate::debug_info::{
    DebugInfo, Frame, Function, Holds, Member, Number, NumberKind, Place, Type, Variable,
};
use crate::machine::{Machine, Reg, Width};

/// How many variables, the innermost ones, are described again for the code
/// that stands apart from its function.
const SHOWN_APART: usize = 32;

/// A function or a routine of the runtime, whose code ends where the next one
/// begins.
struct Noted {
    name: String,
    span: Option<Span>,
    start: usize,
    frame: Frame,
}

/// A variable in a frame slot.
struct NotedVariable {
    /// Counted in `DebugNotes::functions`.
    function: usize,
    name: String,
    span: Span,
    parameter: bool,
    slot: u32,
    ty: ValueType,
    /// How many scopes there were in the generator.
    depth: usize,
    /// The slot refers to a cell of the collector that holds the value.
    in_cell: bool,
    /// The value is a reference to an object that holds the variable.
    boxed: bool,
    start: usize,
    end: usize,
}

impl NotedVariable {
    /// The same variable, described for the code from `start` on.
    fn again(&self, start: usize) -> Self {
        NotedVariable {
            name: self.name.clone(),
            parameter: false,
            start,
            end: usize::MAX,
            ..*self
        }
    }
}

/// A slot whose value is in a register between two addresses.
#[derive(serde::Serialize, serde::Deserialize)]
struct NotedHome {
    slot: u32,
    home: Home,
    start: usize,
    end: usize,
}

#[derive(Default)]
pub(super) struct DebugNotes {
    functions: Vec<Noted>,
    /// The expression that the code from an address on belongs to.
    lines: Vec<(usize, Option<Span>)>,
    variables: Vec<NotedVariable>,
    /// Those whose scope has not ended, by their places in `variables`.
    open: Vec<usize>,
    /// Those of `open`, the last ones, that have no value yet.
    unset: usize,
    homes: Vec<NotedHome>,
    /// While a function takes its arguments: where it was written, and
    /// whether the next one is a declared parameter.
    pub(super) receiving: Option<(Span, bool)>,
}

/// The variable `name` as the program calls it, unless it is one of the
/// compiler's own or of the standard library.
fn shown_name(name: &str) -> Option<String> {
    let name = crate::own_names::given_name(name);
    let module = name.strip_prefix(MODULE_PREFIX);
    if module.is_some_and(|module| module.starts_with("std_")) {
        return None;
    }
    let shown = with_written_names(name);
    (!name.contains('$') && !shown.starts_with("__")).then_some(shown)
}

/// What a debugger can be told in code that stands apart from its function.
#[derive(Clone, Default, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(super) struct Surroundings {
    variables: Vec<usize>,
    /// The slots that have to be stored first.
    pub(super) homes: Vec<(u32, Home)>,
}

impl<M: Machine> Emitter<M> {
    /// The code from here on belongs to the function `name`, written at
    /// `span`.
    pub(super) fn debug_function(&mut self, name: String, span: Option<Span>, frame: Frame) {
        let start = self.asm.code_end();
        self.debug_end_variables(0);
        self.debug.functions.push(Noted {
            name,
            span,
            start,
            frame,
        });
        self.debug_line(span);
    }

    /// The code from here on is the routine `name` of the runtime.
    pub(super) fn debug_routine(&mut self, name: &str) {
        self.debug_function(format!("klassic.{name}"), None, Frame::Unknown);
    }

    /// Say how the function begun last finds its caller, once that is known.
    pub(super) fn debug_frame(&mut self, frame: Frame) {
        let function = self.debug.functions.last_mut();
        function.expect("a function was begun").frame = frame;
    }

    /// The code from here on was written at `span`.
    pub(super) fn debug_line(&mut self, span: Option<Span>) {
        let at = self.asm.code_end();
        // Nothing was written since, or it was taken back.
        while self.debug.lines.last().is_some_and(|(from, _)| *from >= at) {
            self.debug.lines.pop();
        }
        if self
            .debug
            .lines
            .last()
            .is_none_or(|(_, last)| *last != span)
        {
            self.debug.lines.push((at, span));
        }
        let unset = std::mem::take(&mut self.debug.unset);
        let first = self.debug.open.len() - unset;
        for index in self.debug.open[first..].iter().copied() {
            let slot = self.debug.variables[index].slot;
            let in_cell = self.is_in_cell(slot);
            let variable = &mut self.debug.variables[index];
            variable.start = at;
            variable.in_cell = in_cell;
            variable.boxed = self.boxed_mutable_slots.contains(&slot);
        }
    }

    /// `name` now means what is in `slot`. It has its value at the next
    /// `debug_line`.
    pub(super) fn debug_variable(&mut self, name: &str, ty: ValueType, slot: u32) {
        let Some(shown) = shown_name(name) else {
            return;
        };
        // Addresses that the legacy collector keeps say nothing to others.
        if self.gc_gen.is_none() && !is_boxed_scalar(ty) {
            return;
        }
        let (span, parameter) = match self.debug.receiving {
            Some((span, parameter)) => (span, parameter),
            None => (self.error_site.span, false),
        };
        // The body of a lambda sees again what is around it.
        let notes = &mut self.debug;
        let known = notes
            .open
            .iter()
            .rposition(|index| notes.variables[*index].name == shown);
        let depth = self.scopes.len();
        if let Some(at) = known {
            let variable = &notes.variables[notes.open[at]];
            if variable.slot == slot {
                return;
            }
            if at >= notes.open.len() - notes.unset && variable.depth == depth {
                notes.open.remove(at);
                notes.unset -= 1;
            }
        }
        notes.open.push(notes.variables.len());
        notes.unset += 1;
        notes.variables.push(NotedVariable {
            function: notes.functions.len() - 1,
            name: shown,
            span,
            parameter,
            slot,
            ty,
            depth,
            in_cell: false,
            boxed: false,
            start: 0,
            end: 0,
        });
    }

    /// The variables in `slots` do not have their values from here on.
    ///
    /// A variable is described for the code up to the end of its scope, those
    /// declared later for a part of that code. So those behind one that ends
    /// here end as well and begin again.
    pub(super) fn debug_hide(&mut self, slots: &[u32]) {
        let at = self.asm.code_end();
        let notes = &mut self.debug;
        let mut ending = false;
        for index in &mut notes.open {
            let variable = &mut notes.variables[*index];
            let hidden = slots.contains(&variable.slot);
            ending |= hidden;
            if hidden || (ending && !variable.parameter) {
                variable.end = at;
            }
            if ending && !hidden && !variable.parameter {
                let again = variable.again(at);
                *index = notes.variables.len();
                notes.variables.push(again);
            }
        }
    }

    /// They have them again.
    pub(super) fn debug_show(&mut self, slots: &[u32]) {
        let at = self.asm.code_end();
        let notes = &mut self.debug;
        for index in &mut notes.open {
            let hidden = &notes.variables[*index];
            if slots.contains(&hidden.slot) {
                let again = hidden.again(at);
                *index = notes.variables.len();
                notes.variables.push(again);
            }
        }
    }

    /// The innermost scope ends here.
    pub(super) fn debug_scope_end(&mut self) {
        let depth = self.scopes.len();
        let last = self.debug.open.last();
        if last.is_some_and(|index| self.debug.variables[*index].depth >= depth) {
            self.debug_end_variables(depth);
        }
    }

    /// The scopes from the one at `depth` on end here.
    fn debug_end_variables(&mut self, depth: usize) {
        let end = self.asm.code_end();
        let notes = &mut self.debug;
        while let Some(index) = notes.open.last().copied() {
            let variable = &mut notes.variables[index];
            if variable.depth < depth {
                break;
            }
            // Its type may have become a wider one since.
            let scope = variable.depth.checked_sub(1);
            let scope = scope.and_then(|at| self.scopes.get(at));
            let mut entries = scope.into_iter().flatten();
            if let Some((_, (_, ty))) = entries.find(|(name, (slot, _))| {
                *slot == variable.slot && shown_name(name).as_ref() == Some(&variable.name)
            }) {
                variable.ty = *ty;
            }
            if notes.unset > 0 {
                notes.unset -= 1;
            } else {
                variable.end = end;
            }
            notes.open.pop();
        }
    }

    /// The value of `slot` is in `home` from here on.
    pub(super) fn debug_home(&mut self, slot: u32, home: Home) {
        let start = self.asm.code_end();
        self.debug.homes.push(NotedHome {
            slot,
            home,
            start,
            end: usize::MAX,
        });
    }

    /// The slots have their values from here on, not the registers.
    pub(super) fn debug_homes_end(&mut self) {
        let end = self.asm.code_end();
        let homes = self.debug.homes.iter_mut().rev();
        for home in homes.take_while(|home| home.end == usize::MAX) {
            home.end = end;
        }
    }

    /// What a debugger could be told here.
    pub(super) fn debug_surroundings(&self) -> Surroundings {
        let set = &self.debug.open[..self.debug.open.len() - self.debug.unset];
        // One that has ended and is still open is hidden.
        let set: Vec<usize> = set
            .iter()
            .copied()
            .filter(|index| matches!(self.debug.variables[*index].end, 0 | usize::MAX))
            .collect();
        let mut homes: Vec<(u32, Home)> = self
            .homes
            .iter()
            .map(|(slot, home)| (*slot, *home))
            .collect();
        homes.sort_unstable_by_key(|(slot, _)| *slot);
        Surroundings {
            variables: set[set.len().saturating_sub(SHOWN_APART)..].to_vec(),
            homes,
        }
    }

    /// The program is about to end by an error. Where that is written to,
    /// registers lose what a debugger would show. Clobbers x1.
    pub(super) fn emit_store_homes(&mut self, homes: &[(u32, Home)]) {
        for (slot, home) in homes {
            match home {
                Home::Word(home) => self.asm.store_local(*home, *slot),
                Home::Double(home) => {
                    self.asm.fmov_x_from_d(Reg::X1, *home);
                    self.asm.store_local(Reg::X1, *slot);
                }
            }
        }
    }

    /// `write` the report of an error in the midst of other code.
    pub(super) fn with_stored_homes<T>(&mut self, write: impl FnOnce(&mut Self) -> T) -> T {
        if self.homes.is_empty() {
            return write(self);
        }
        let homes = self.debug_surroundings().homes;
        self.emit_store_homes(&homes);
        self.debug_homes_end();
        let result = write(self);
        for (slot, home) in homes {
            self.debug_home(slot, home);
        }
        result
    }

    /// The function begun last is a part of the one around `surroundings`.
    pub(super) fn debug_inside(&mut self, surroundings: &Surroundings) {
        let function = self.debug.functions.len() - 1;
        let start = self.asm.code_end();
        for index in &surroundings.variables {
            let mut again = self.debug.variables[*index].again(start);
            again.function = function;
            self.debug.variables.push(again);
        }
    }

    /// The name and the definition of the function around `span`.
    pub(super) fn debug_name(&self, span: Span, internal: &str) -> (String, Option<Span>) {
        let view = self.source.user_view.as_ref();
        match view.and_then(|view| view.definition_at(span)) {
            Some((definition, name)) => (name.to_owned(), Some(definition)),
            None => (internal.to_owned(), None),
        }
    }

    pub(super) fn take_debug_info(&mut self) -> DebugInfo {
        self.debug_end_variables(0);
        self.debug_homes_end();
        let mut notes = std::mem::take(&mut self.debug);
        let mut places: HashMap<(usize, usize), Option<Place>> = HashMap::default();
        let mut place = |span: Option<Span>| {
            let span = span?;
            let view = self.source.user_view.as_ref()?;
            let locate = || view.place(span);
            places
                .entry((span.start, span.end))
                .or_insert_with(locate)
                .clone()
        };
        let mut lines: Vec<(usize, Option<Place>)> = Vec::new();
        for (at, span) in notes.lines {
            let place = place(span);
            if lines.last().is_none_or(|(_, last)| *last != place) {
                lines.push((at, place));
            }
        }
        let ends: Vec<usize> = notes.functions.iter().skip(1).map(|it| it.start).collect();
        let functions = notes.functions.into_iter().enumerate();
        let mut functions: Vec<Function> = functions
            .map(|(index, noted)| Function {
                place: place(noted.span),
                name: noted.name,
                start: noted.start,
                // The last one goes on to the end of the code.
                end: ends.get(index).copied().unwrap_or(usize::MAX),
                frame: noted.frame,
                variables: Vec::new(),
            })
            .collect();
        // The variables of the library's functions are of no interest.
        notes.variables.retain(|it| place(Some(it.span)).is_some());
        let mut types = Types {
            emitter: self,
            known: HashMap::default(),
            types: Vec::new(),
        };
        notes.homes.sort_by_key(|home| home.start);
        for noted in notes.variables {
            let function = &mut functions[noted.function];
            let (start, end) = (noted.start, noted.end.min(function.end));
            if start >= end {
                continue;
            }
            let first = notes
                .homes
                .partition_point(|home| home.start < function.start);
            let homes = notes.homes[first..].iter();
            let homes = homes.take_while(|home| home.start < end);
            let registers = homes
                .filter(|home| home.slot == noted.slot && home.end > start)
                .map(|home| {
                    let register = match home.home {
                        Home::Word(register) => M::dwarf_register(register),
                        Home::Double(register) => M::dwarf_double_register(register),
                    };
                    (home.start.max(start), home.end.min(end), register)
                })
                .filter(|(start, end, _)| start < end);
            function.variables.push(Variable {
                ty: types.of_variable(noted.ty, noted.boxed),
                name: noted.name,
                parameter: noted.parameter,
                start,
                end,
                slot: noted.slot,
                in_cell: noted.in_cell,
                registers: registers.collect(),
            });
        }
        let types = types.types;
        let runtime = self.gc_gen.as_ref().map(|gc| gc.collector.data.runtime);
        DebugInfo {
            functions,
            lines,
            types,
            runtime: runtime.map(|cell| self.asm.cell_offset(cell)),
        }
    }
}

/// The types of variables, as a debugger is told about them.
struct Types<'a, M: Machine> {
    emitter: &'a Emitter<M>,
    /// The places of types in `types`.
    known: HashMap<(ValueType, Kept), usize>,
    types: Vec<Type>,
}

/// How a value is kept.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Kept {
    Plain,
    /// In an object of its own, which functions share.
    Shared,
    /// In an object of its own, so that it can be null.
    Nullable,
    /// As an element of an array.
    Element,
}

impl<M: Machine> Types<'_, M> {
    fn of_variable(&mut self, ty: ValueType, boxed: bool) -> usize {
        if boxed {
            self.around(ty, Kept::Shared)
        } else {
            self.of(ty)
        }
    }

    fn add(&mut self, key: (ValueType, Kept), make: impl FnOnce(&mut Self) -> Type) -> usize {
        if let Some(known) = self.known.get(&key) {
            return *known;
        }
        // A type may contain itself.
        let at = self.types.len();
        self.types.push(Type::Whole);
        self.known.insert(key, at);
        self.types[at] = make(self);
        at
    }

    /// The type of an object that holds just one value.
    fn around(&mut self, ty: ValueType, kept: Kept) -> usize {
        self.add((ty, kept), |types| {
            let mut name = types.name(ty, 0);
            if kept == Kept::Nullable {
                name.push('?');
            }
            let inner = types.of(ty);
            if is_heap_pointer(ty) {
                let members = vec![Member::new("$value", 0, Holds::Reference(inner))];
                Type::Object { name, members }
            } else {
                Type::Boxed { name, of: inner }
            }
        })
    }

    fn of(&mut self, ty: ValueType) -> usize {
        if let ValueType::Nullable(elem) = ty {
            let inner = self.emitter.types.elem_value_type(elem);
            return if is_boxed_scalar(inner) || is_collection(inner) {
                self.around(inner, Kept::Nullable)
            } else {
                self.of(inner)
            };
        }
        self.add((ty, Kept::Plain), |types| {
            let name = types.name(ty, 0);
            let members = match ty {
                ValueType::Int => return Type::Whole,
                ValueType::Double => return Type::Double,
                ValueType::Bool => return Type::Boolean,
                ValueType::Str => {
                    let length = types.of(ValueType::Int);
                    vec![Member::new("$length", 0, Holds::Value(length))]
                }
                ValueType::List(elem) => types.list(self.emitter.types.elem_value_type(elem), ty),
                ValueType::EmptyList => types.list(ValueType::Unit, ty),
                ValueType::Set(elem) => types.table(None, self.emitter.types.elem_value_type(elem)),
                ValueType::EmptySet => types.table(None, ValueType::Unit),
                ValueType::Map(key, value) => types.table(
                    Some(self.emitter.types.elem_value_type(key)),
                    self.emitter.types.elem_value_type(value),
                ),
                ValueType::EmptyMap => types.table(Some(ValueType::Unit), ValueType::Unit),
                ValueType::Record(index) => {
                    let fields = types.emitter.records[index as usize].fields.clone();
                    types.members(
                        fields.iter().map(|(name, ty)| (name.as_str(), *ty)),
                        types.emitter.raw_record(index),
                    )
                }
                ValueType::Enum(shape) => types.variants(ty, shape),
                ValueType::Closure(_) => {
                    let number = types.of(ValueType::Int);
                    vec![Member::new("$function", 0, Holds::Value(number))]
                }
                ValueType::Unit
                | ValueType::Packed(_)
                | ValueType::Ptr
                | ValueType::Null
                | ValueType::Never
                | ValueType::Nullable(_) => Vec::new(),
            };
            Type::Object { name, members }
        })
    }

    /// The elements of an array that keeps them as `kept`.
    fn element(&mut self, kept: ValueType) -> usize {
        let Some(width) = width(kept).filter(|_| unpacked(kept) != kept || kept == ValueType::Int)
        else {
            return self.of(kept);
        };
        self.add((kept, Kept::Element), |types| {
            let kind = match unpacked(kept) {
                ValueType::Double => NumberKind::Float,
                _ if width.signed || width == Width::WORD => NumberKind::Signed,
                _ => NumberKind::Unsigned,
            };
            let bytes = 1 << width.shift;
            Type::Packed(types.name(kept, 0), Number { kind, bytes })
        })
    }

    /// Consecutive fields, either all raw words or all collector slots.
    fn members<'n>(
        &mut self,
        fields: impl Iterator<Item = (&'n str, ValueType)>,
        raw: bool,
    ) -> Vec<Member> {
        let members = fields.enumerate().map(|(at, (name, ty))| {
            let holds = if raw {
                Holds::Value(self.of(ty))
            } else {
                Holds::Reference(self.of(ty))
            };
            Member::new(name, 8 * at as u32, holds)
        });
        members.collect()
    }

    fn list(&mut self, element: ValueType, list: ValueType) -> Vec<Member> {
        self.members([("$head", element), ("$tail", list)].into_iter(), false)
    }

    /// A map or a set (`tables.kl`). `$items` is described as what the leaves
    /// of that tree are.
    fn table(&mut self, key: Option<ValueType>, value: ValueType) -> Vec<Member> {
        let counts = self.of(ValueType::Int);
        let names = [("$key", key), ("$value", Some(value))];
        let parts = names.into_iter().filter_map(|(name, ty)| Some((name, ty?)));
        let members = self.members(parts, false);
        let item = self.types.len();
        self.types.push(Type::Object {
            name: "item".to_owned(),
            members,
        });
        vec![
            Member::new(
                "$counts",
                0,
                if self.emitter.gc_gen.is_some() {
                    Holds::Value(counts)
                } else {
                    Holds::Reference(counts)
                },
            ),
            Member::new("$items", 8, Holds::Reference(item)),
        ]
    }

    fn variants(&mut self, ty: ValueType, shape: u32) -> Vec<Member> {
        if let Some(element) = self.emitter.array_element(ty) {
            let size = self.of(ValueType::Int);
            let kept = self.emitter.stored_element(ty).expect("an array");
            let inner = self.element(kept);
            let first = if is_boxed_scalar(element) {
                Holds::Value(inner)
            } else {
                Holds::Reference(inner)
            };
            let storage = self.types.len();
            self.types.push(Type::Object {
                name: "storage".to_owned(),
                members: vec![
                    Member::new("$capacity", 0, Holds::Value(size)),
                    Member::new("$first", 8, first),
                ],
            });
            return vec![
                Member::new("$size", 0, Holds::Value(size)),
                Member::new("$storage", 8, Holds::Reference(storage)),
            ];
        }
        let (index, payloads) = self.emitter.enum_shapes[shape as usize].clone();
        let variants = self.emitter.generic_enums[index].1.clone();
        let names: Vec<String> = variants
            .iter()
            .map(|(name, _)| shown_variant(name).to_owned())
            .collect();
        let mut members = vec![Member::new("$tag", 0, Holds::Tag(names.clone()))];
        for (tag, (name, payload)) in names.into_iter().zip(payloads).enumerate() {
            let parts: Vec<String> = (1..=payload.len()).map(|at| format!("_{at}")).collect();
            let raw = self.emitter.raw_variant(index, tag, &payload);
            let fields = parts.iter().map(String::as_str).zip(payload);
            let members_of = self.members(fields, raw);
            members.push(Member::new(&name, 8, Holds::Part(members_of)));
        }
        members
    }

    /// The type as the program would write it.
    fn name(&self, ty: ValueType, depth: u32) -> String {
        let of = |elem: ListElem| self.name(self.emitter.types.elem_value_type(elem), depth + 1);
        if depth > 6 {
            return "...".to_owned();
        }
        match ty {
            ValueType::Int => "Int".to_owned(),
            ValueType::Double => "Double".to_owned(),
            ValueType::Bool => "Boolean".to_owned(),
            ValueType::Str => "String".to_owned(),
            ValueType::Packed(packed) => packed.written().to_owned(),
            ValueType::Unit => "Unit".to_owned(),
            ValueType::EmptyList => "List".to_owned(),
            ValueType::EmptySet => "Set".to_owned(),
            ValueType::EmptyMap => "Map".to_owned(),
            ValueType::List(elem) => format!("List<{}>", of(elem)),
            ValueType::Set(elem) => format!("Set<{}>", of(elem)),
            ValueType::Map(key, value) => format!("Map<{}, {}>", of(key), of(value)),
            ValueType::Nullable(elem) => format!("{}?", of(elem)),
            ValueType::Closure(_) => "Function".to_owned(),
            ValueType::Ptr | ValueType::Null | ValueType::Never => "Any".to_owned(),
            ValueType::Record(index) => {
                let record = &self.emitter.records[index as usize];
                if record.name.is_empty() {
                    let fields = record.fields.iter();
                    let fields =
                        fields.map(|(name, ty)| format!("{name}: {}", self.name(*ty, depth + 1)));
                    return format!("record {{ {} }}", fields.collect::<Vec<_>>().join("; "));
                }
                with_written_names(&record.name)
            }
            ValueType::Enum(shape) => {
                if let Some(element) = self.emitter.stored_element(ty) {
                    return format!("Array<{}>", self.name(element, depth + 1));
                }
                let (index, payloads) = &self.emitter.enum_shapes[shape as usize];
                let name = with_written_names(&self.emitter.generic_enums[*index].0);
                if shown_variant(&self.emitter.generic_enums[*index].0).is_empty() {
                    let parts = payloads.iter().flatten();
                    let parts = parts.map(|ty| self.name(*ty, depth + 1));
                    return format!("({})", parts.collect::<Vec<_>>().join(", "));
                }
                name
            }
        }
    }
}

#[derive(Clone, Copy, serde::Serialize, serde::Deserialize)]
pub(super) enum PortableType {
    Text,
    Int,
    Double,
    Bool,
    Unit,
    List(u8, super::ScalarElem),
    Map(super::ScalarElem, super::ScalarElem),
    Set(super::ScalarElem),
    EmptyList,
    EmptySet,
    EmptyMap,
    Packed(super::Packed),
    Ptr,
    Never,
    Layout(usize),
    ListOf(usize),
    NullableOf(usize),
    Nullable(super::ScalarElem),
    Null,
}

impl PortableType {
    pub(super) fn local(
        ty: ValueType,
        tables: &super::TypeTables,
        layouts: &[ValueType],
    ) -> Option<Self> {
        // A generic implementation can create a temporary list of
        // records or enum values even if the list itself never crosses
        // the ABI. Its elements still have an imported layout.
        if let Some(simple) = Self::of(ty) {
            return Some(simple);
        }
        if let Some(i) = layouts.iter().position(|&t| t == ty) {
            return Some(Self::Layout(i));
        }
        if let ValueType::List(e) | ValueType::Nullable(e) = ty {
            let known = tables.elem_value_type(e);
            if tables.list_elem_of(known) == Some(e) {
                let index = layouts.iter().position(|&t| t == known)?;
                return Some(if matches!(ty, ValueType::Nullable(_)) {
                    Self::NullableOf(index)
                } else {
                    Self::ListOf(index)
                });
            }
        }
        None
    }

    pub(super) fn valid(&self, tables: &super::TypeTables, layouts: &[ValueType]) -> bool {
        match self {
            Self::Layout(i) => *i < layouts.len(),
            Self::ListOf(i) | Self::NullableOf(i) => layouts
                .get(*i)
                .is_some_and(|t| tables.list_elem_of(*t).is_some()),
            _ => true,
        }
    }

    pub(super) fn of(ty: ValueType) -> Option<Self> {
        Some(match ty {
            ValueType::Str => Self::Text,
            ValueType::Int => Self::Int,
            ValueType::Double => Self::Double,
            ValueType::Bool => Self::Bool,
            ValueType::Unit => Self::Unit,
            ValueType::List(ListElem::Nested { depth, base }) => Self::List(depth, base),
            ValueType::List(elem) => Self::List(0, elem.as_scalar()?),
            ValueType::Map(k, v) => Self::Map(k.as_scalar()?, v.as_scalar()?),
            ValueType::Set(e) => Self::Set(e.as_scalar()?),
            ValueType::EmptyList => Self::EmptyList,
            ValueType::EmptyMap => Self::EmptyMap,
            ValueType::EmptySet => Self::EmptySet,
            ValueType::Packed(p) => Self::Packed(p),
            ValueType::Ptr => Self::Ptr,
            ValueType::Never => Self::Never,
            ValueType::Nullable(elem) => Self::Nullable(elem.as_scalar()?),
            ValueType::Null => Self::Null,
            _ => return None,
        })
    }

    pub(super) fn value(self, tables: &super::TypeTables, layouts: &[ValueType]) -> ValueType {
        match self {
            Self::Text => ValueType::Str,
            Self::Int => ValueType::Int,
            Self::Double => ValueType::Double,
            Self::Bool => ValueType::Bool,
            Self::Unit => ValueType::Unit,
            Self::List(0, base) => ValueType::List(base.as_elem()),
            Self::Map(k, v) => ValueType::Map(k.as_elem(), v.as_elem()),
            Self::Set(e) => ValueType::Set(e.as_elem()),
            Self::List(depth, base) => ValueType::List(ListElem::Nested { depth, base }),
            Self::EmptyList => ValueType::EmptyList,
            Self::EmptyMap => ValueType::EmptyMap,
            Self::EmptySet => ValueType::EmptySet,
            Self::Packed(p) => ValueType::Packed(p),
            Self::Ptr => ValueType::Ptr,
            Self::Never => ValueType::Never,
            Self::Layout(i) => layouts[i],
            Self::NullableOf(i) => ValueType::Nullable(
                tables
                    .list_elem_of(layouts[i])
                    .expect("validated nullable element"),
            ),
            Self::ListOf(i) => ValueType::List(
                tables
                    .list_elem_of(layouts[i])
                    .expect("validated list element"),
            ),
            Self::Nullable(base) => ValueType::Nullable(base.as_elem()),
            Self::Null => ValueType::Null,
        }
    }
}

/// Debug records travel with the text fragment. Variable ordinals are
/// relative to the first parameter, addresses to the start of the text.
#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct ObjectNotes {
    homes: Vec<NotedHome>,
    lines: Vec<(usize, Option<Span>)>,
    locals: Vec<ObjectLocal>,
}

#[derive(serde::Serialize, serde::Deserialize)]
struct ObjectLocal {
    name: String,
    span: Span,
    slot: u32,
    ty: PortableType,
    depth: usize,
    // A shadowed binding can be superseded before acquiring a range.
    // Keep its ordinal, since error reports still index this table.
    range: Option<(usize, usize)>,
    in_cell: bool,
    boxed: bool,
    parameter: bool,
}

#[derive(Clone, Copy)]
pub(super) struct NotePosition {
    variables: usize,
    lines: usize,
    homes: usize,
    first: usize,
}

impl ObjectNotes {
    pub(super) fn valid_layouts(&self, tables: &super::TypeTables, layouts: &[ValueType]) -> bool {
        self.locals.iter().all(|v| v.ty.valid(tables, layouts))
    }
}

impl DebugNotes {
    pub(super) fn position(&self, at: usize) -> NotePosition {
        NotePosition {
            variables: self.variables.len(),
            lines: self.lines.partition_point(|(pos, _)| *pos < at),
            homes: self.homes.len(),
            first: self.open.first().copied().unwrap_or(self.variables.len()),
        }
    }
    pub(super) fn local_types(&self, from: NotePosition) -> impl Iterator<Item = ValueType> + '_ {
        self.variables[from.variables..].iter().map(|v| v.ty)
    }

    pub(super) fn extract(
        &self,
        from: NotePosition,
        at: usize,
        tables: &super::TypeTables,
        layouts: &[ValueType],
    ) -> Option<ObjectNotes> {
        if self.open.iter().any(|i| *i >= from.variables) {
            return None;
        }
        let mut locals = vec![];
        for v in &self.variables[from.variables..] {
            if v.function + 1 != self.functions.len() || v.end == usize::MAX {
                return None;
            }
            locals.push(ObjectLocal {
                name: v.name.clone(),
                span: v.span,
                slot: v.slot,
                ty: PortableType::local(v.ty, tables, layouts)?,
                depth: v.depth,
                range: if v.start == 0 && v.end == 0 {
                    None
                } else {
                    Some((v.start.checked_sub(at)?, v.end.checked_sub(at)?))
                },
                in_cell: v.in_cell,
                boxed: v.boxed,
                parameter: v.parameter,
            });
        }
        let lines = self.lines[from.lines..]
            .iter()
            .map(|(pos, span)| (*pos - at, *span))
            .collect();
        let homes = self.homes[from.homes..]
            .iter()
            .map(|h| {
                if h.end == usize::MAX {
                    return None;
                }
                Some(NotedHome {
                    slot: h.slot,
                    home: h.home,
                    start: h.start.checked_sub(at)?,
                    end: h.end.checked_sub(at)?,
                })
            })
            .collect::<Option<_>>()?;
        Some(ObjectNotes {
            locals,
            lines,
            homes,
        })
    }
    pub(super) fn insert(
        &mut self,
        pos: NotePosition,
        at: usize,
        notes: ObjectNotes,
        tables: &super::TypeTables,
        layouts: &[ValueType],
    ) {
        self.homes.extend(notes.homes.into_iter().map(|mut h| {
            h.start += at;
            h.end += at;
            h
        }));
        self.lines.truncate(pos.lines);
        self.lines.extend(
            notes
                .lines
                .into_iter()
                .map(|(offset, span)| (at + offset, span)),
        );
        for v in notes.locals {
            self.variables.push(NotedVariable {
                function: self.functions.len() - 1,
                name: v.name,
                span: v.span,
                parameter: v.parameter,
                slot: v.slot,
                ty: v.ty.value(tables, layouts),
                depth: v.depth,
                in_cell: v.in_cell,
                boxed: v.boxed,
                start: v.range.map_or(0, |(start, _)| at + start),
                end: v.range.map_or(0, |(_, end)| at + end),
            });
        }
    }
}
impl Surroundings {
    pub(super) fn relative(&self, pos: NotePosition) -> Option<Self> {
        let variables = self
            .variables
            .iter()
            .map(|v| v.checked_sub(pos.first))
            .collect::<Option<_>>()?;
        Some(Self {
            variables,
            homes: self.homes.clone(),
        })
    }
    pub(super) fn at(mut relative: Self, pos: NotePosition) -> Self {
        for index in &mut relative.variables {
            *index += pos.first;
        }
        relative
    }
}
