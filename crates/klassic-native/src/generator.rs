//! Direct AArch64 backend for `aarch64-apple-darwin` (Apple Silicon
//! macOS). Like the x86_64 ELF backend it emits machine code and the
//! executable container directly — no `cc` / `as` / `ld` / `codesign`
//! — and like that backend's early history it starts from a small
//! vertical slice and grows. The current subset covers top-level
//! `Int` / `Bool` expressions (arithmetic, comparisons, short-circuit
//! logic), `val` / `mutable` locals with assignment, `if` / `while`,
//! and `println` of runtime `Int` / `Bool` values plus string and
//! double literals. Everything else fails with a source-located
//! diagnostic, never wrong code. Generated code is
//! position-independent (`adrp`+`add` for data, relative branches)
//! because the kernel slides `MH_PIE` images.
//!
//! Darwin arm64 syscall convention: number in `x16`, arguments in
//! `x0..`, trap via `svc #0x80`. BSD numbers: `exit` = 1, `write` = 4.

use klassic_span::collections::{HashMap, HashSet};
use std::cell::RefCell;
use std::rc::Rc;

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{
    ArithOp, BinaryOp, DefDetails, ExitKind, Expr, MatchArm, NarrowKind, Pattern, ShiftKind,
    StringPart, UnaryOp, is_tuple_name, written_name,
};
use klassic_types::numeric::UNSUPPORTED_PREFIX;

use crate::double_format::Precision;
use crate::embedded::{EMBEDDED, bytes_of};
use crate::gc_options::GcOptions;
use crate::indexed::{Indexed, Keyed};
use crate::legacy_gc::{LegacyGc, MutatorEntries};
use crate::machine::*;
use crate::owned_tables::Owners;
use crate::portable_asm::{self, PortableAsm};
use crate::root_lifetimes::Event;
#[path = "arm64_asm.rs"]
mod asm;
#[path = "gc_codegen/macos_generational.rs"]
mod gc_generational;
#[path = "gc_codegen/macos.rs"]
mod gc_macos;
#[path = "generator_arrays.rs"]
mod generator_arrays;
#[path = "generator_calls.rs"]
mod generator_calls;
pub(crate) use generator_calls::GlobalUses;
#[path = "generator_closures.rs"]
mod generator_closures;
#[path = "generator_debug.rs"]
mod generator_debug;
#[path = "generator_escape.rs"]
mod generator_escape;
#[path = "generator_exits.rs"]
mod generator_exits;
#[path = "generator_ffi.rs"]
mod generator_ffi;
#[path = "generator_fusion.rs"]
mod generator_fusion;
#[path = "generator_gc.rs"]
mod generator_gc;
#[path = "generator_inline.rs"]
mod generator_inline;
#[path = "generator_loops.rs"]
mod generator_loops;
#[path = "generator_net.rs"]
mod generator_net;
#[path = "generator_object.rs"]
pub(crate) mod generator_object;
#[path = "generator_parts.rs"]
mod generator_parts;
#[path = "generator_profile.rs"]
pub(crate) mod generator_profile;
#[path = "generator_recover.rs"]
mod generator_recover;
#[path = "generator_system.rs"]
mod generator_system;
#[path = "generator_tables.rs"]
mod generator_tables;
#[path = "generator_tail.rs"]
mod generator_tail;
#[path = "generator_text_place.rs"]
mod generator_text_place;
#[path = "generator_trace.rs"]
mod generator_trace;
#[path = "os_darwin.rs"]
mod os;
#[path = "os_linux.rs"]
mod os_linux;

use crate::debug_info::Frame;
use crate::divide_by_constant::Reciprocal;
pub(crate) use asm::Assembler as Arm64;
use asm::*;
use generator_calls::{Hidden, global_name};
pub(crate) use generator_closures::function_type_parts;
use generator_closures::{
    ClosureDef, ClosureSet, OpenFunctions, is_closure_function, merge_closure_sets,
};
use generator_exits::{ExitFrame, RETURNED};
use generator_fusion::Fold;
use generator_gc::GenRuntime;
use generator_inline::inlined_call;
use generator_loops::{ComputingLoop, Home, counted_range, foreach_by_index, is_step};
use generator_profile::ProfiledPlace;
use generator_recover::RecoverRoutines;
use generator_tables::{ITEMS, KEYS, NotedFind, VALUES};
use generator_tail::TailCalls;
use generator_trace::CallKind;

/// The one `replaceAll` pattern that is not literal text.
const DIGIT_CLASS: &[u8] = b"[0-9]";
/// Bytes reserved on the machine stack for one rendered Double: the shared
/// formatter's scratch, whose front receives the text.
const DOUBLE_BUFFER_BYTES: u32 = crate::double_format::SCRATCH_BYTES as u32;

/// What a run-time error names: the expression at fault and, inside a
/// builtin, the function called.
#[derive(Clone, Debug, serde::Serialize, serde::Deserialize)]
struct ErrorSite {
    span: Span,
    call: String,
    /// The calls around it whose functions are written out where they stand.
    inlined_at: Vec<Span>,
}

impl ErrorSite {
    fn at(span: Span) -> Self {
        Self {
            span,
            call: String::new(),
            inlined_at: Vec::new(),
        }
    }
}

impl Default for ErrorSite {
    fn default() -> Self {
        Self::at(Span::new(0, 0))
    }
}

/// `f(arguments)` where `f` is a block or an `if` whose value is a function,
/// possibly under further applications (`({ effects; f })(a)(b)`): the call
/// moved to where the function is named. `None` when a block declares a name
/// the arguments use, which would then mean something else.
fn apply_inside(callee: &Expr, arguments: &[Expr], span: Span) -> Option<Expr> {
    let apply = |f: &Expr| Expr::Call {
        type_args: Default::default(),
        callee: Box::new(f.clone()),
        arguments: arguments.to_vec(),
        span,
    };
    match callee {
        Expr::Block { expressions, span } => {
            let (function, effects) = expressions.split_last()?;
            let declared: HashSet<String> = effects
                .iter()
                .filter_map(|effect| match effect {
                    Expr::VarDecl { name, .. } | Expr::DefDecl { name, .. } => Some(name.clone()),
                    _ => None,
                })
                .collect();
            if arguments
                .iter()
                .any(|argument| crate::expr_references_any_name(argument, &declared))
            {
                return None;
            }
            let mut expressions = effects.to_vec();
            expressions.push(apply(function));
            Some(crate::en_block(expressions, *span))
        }
        Expr::If {
            condition,
            then_branch,
            else_branch: Some(else_branch),
            span,
        } => Some(crate::en_if(
            condition.as_ref().clone(),
            apply(then_branch),
            apply(else_branch),
            *span,
        )),
        Expr::Call {
            type_args: _,
            callee,
            arguments: inner,
            span,
        } => apply_inside(callee, inner, *span).map(|callee| apply(&callee)),
        _ => None,
    }
}

/// `cons(x, xs)` as the curried `cons(x)(xs)`.
fn curried_cons(callee: &Expr, arguments: &[Expr], span: Span) -> Option<Expr> {
    match (callee, arguments) {
        (Expr::Identifier { name, .. }, [head, tail]) if name == "cons" => Some(Expr::Call {
            type_args: Default::default(),
            callee: Box::new(crate::en_call("cons", vec![head.clone()], span)),
            arguments: vec![tail.clone()],
            span,
        }),
        _ => None,
    }
}

/// A value a pattern is tested against.
#[derive(Clone, Copy)]
struct Matched {
    /// The frame slot that holds it.
    slot: u32,
    /// The slot its tag was read into, for an enum with several arms.
    tag_slot: Option<u32>,
    ty: ValueType,
}

/// One of the texts that a concatenation joins.
enum TextPiece<'a> {
    Literal(&'a str),
    Value(&'a Expr),
}

/// Whether `expr` is a string by its form alone.
fn is_text(expr: &Expr) -> bool {
    match expr {
        Expr::String { .. } => true,
        Expr::StringInterpolation { .. } => true,
        Expr::Binary {
            lhs,
            op: BinaryOp::Add,
            rhs,
            ..
        } => is_text(lhs) || is_text(rhs),
        _ => false,
    }
}

/// The pieces of `expr`, an operand of a concatenation, in evaluation order.
fn collect_text_pieces<'a>(expr: &'a Expr, out: &mut Vec<TextPiece<'a>>) {
    match expr {
        Expr::String { value, .. } if is_text(expr) => out.push(TextPiece::Literal(value)),
        Expr::StringInterpolation { parts, .. } => collect_interpolation_pieces(parts, out),
        Expr::Binary { lhs, rhs, .. } if is_text(expr) => {
            collect_text_pieces(lhs, out);
            collect_text_pieces(rhs, out);
        }
        _ => out.push(TextPiece::Value(expr)),
    }
}

fn collect_interpolation_pieces<'a>(parts: &'a [StringPart], out: &mut Vec<TextPiece<'a>>) {
    for part in parts {
        match part {
            StringPart::Literal(text) => out.push(TextPiece::Literal(text)),
            StringPart::Interpolation(hole) => collect_text_pieces(hole, out),
        }
    }
}

/// Whether every value of the type has a text `emit_value_to_str` can build.
fn is_plain_text_type(ty: ValueType) -> bool {
    match ty {
        ValueType::Int | ValueType::Double | ValueType::Bool | ValueType::Str => true,
        ValueType::Closure(_) => true,
        ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => true,
        ValueType::List(elem) | ValueType::Set(elem) => matches!(
            elem_value_type(elem),
            ValueType::Int | ValueType::Double | ValueType::Bool | ValueType::Str
        ),
        _ => false,
    }
}

fn unsupported(span: Span, feature: &str) -> Diagnostic {
    Diagnostic::compile(
        span,
        format!("{feature} is not supported by the native compiler yet"),
    )
}

/// Element types a list can carry in the current subset.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ListElem {
    /// A `Double`, carried as its raw bits like every other Double here.
    /// Printing one is still unsupported (that needs the shortest-round-trip
    /// formatter the x86-64 backend has), but folding and comparing work.
    Double,
    Int,
    Bool,
    Str,
    /// An element that is one of this backend's own enums, which is a pointer
    /// like a string is -- `JArr(items: List<Json>)` is a list of them.
    Enum(u32),
    /// An element that is a record, which is a pointer too. A list of them is
    /// what `toPairs()` hands back.
    Record(u32),
    /// An element that is a map: a cons chain of two-slot entries, which is
    /// the same pointer a set or a list element already is. A list of them is
    /// what grouping produces.
    Map(ScalarElem, ScalarElem),
    /// An element that is itself a list: `depth` levels of list over `base`.
    /// `List<List<Int>>`'s element is `Nested { depth: 1, base: Int }` and
    /// `List<List<List<Int>>>`'s is `depth: 2`.
    ///
    /// Encoding the nesting as a depth rather than a boxed inner element keeps
    /// `ListElem` `Copy` -- which everything from the specialisation keys to
    /// the codegen relies on -- while still describing any depth.
    Nested {
        depth: u8,
        base: ScalarElem,
    },
    /// Any other type: a set, a function, a list of records, a map of lists.
    /// The reference keeps `ListElem` `Copy`.
    Other(&'static ValueType),
}

/// The scalar element types, i.e. `ListElem` minus the nested case. Only used
/// as `Nested`'s base so the nesting can be a plain depth.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, serde::Serialize, serde::Deserialize)]
enum ScalarElem {
    Double,
    Int,
    Bool,
    Str,
}

impl ScalarElem {
    fn as_elem(self) -> ListElem {
        match self {
            ScalarElem::Double => ListElem::Double,
            ScalarElem::Int => ListElem::Int,
            ScalarElem::Bool => ListElem::Bool,
            ScalarElem::Str => ListElem::Str,
        }
    }
}

impl ListElem {
    fn as_scalar(self) -> Option<ScalarElem> {
        match self {
            ListElem::Double => Some(ScalarElem::Double),
            ListElem::Int => Some(ScalarElem::Int),
            ListElem::Bool => Some(ScalarElem::Bool),
            ListElem::Str => Some(ScalarElem::Str),
            ListElem::Enum(_)
            | ListElem::Record(_)
            | ListElem::Map(..)
            | ListElem::Other(_)
            | ListElem::Nested { .. } => None,
        }
    }

    /// For a nested element, the element type of the list it *is*.
    fn nested_inner(self) -> Option<ListElem> {
        match self {
            ListElem::Nested { depth: 1, base } => Some(base.as_elem()),
            ListElem::Nested { depth, base } => Some(ListElem::Nested {
                depth: depth - 1,
                base,
            }),
            ListElem::Other(ValueType::List(inner)) => Some(*inner),
            _ => None,
        }
    }
}

/// The value types the current subset can hold in a register / local.
/// `Str` is a pointer to a `[len: u64][bytes]` object in rodata or on
/// the bump heap; `List` is a pointer to a `[value: u64][next: ptr]`
/// cons cell (nil is the null pointer).
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
enum ValueType {
    Int,
    /// An IEEE 754 double held as raw bits in a GP register / frame
    /// slot, exactly like an Int; arithmetic and comparison bounce
    /// through the FP registers, everything else (storage, calls,
    /// locals) treats it as an opaque qword.
    Double,
    Bool,
    Str,
    List(ListElem),
    /// The type of `[]` before any element pins it down; assignable
    /// to every list type (it is the null pointer).
    EmptyList,
    /// An insertion-ordered set (`tables.kl`).
    Set(ListElem),
    /// An insertion-ordered map (`tables.kl`).
    Map(ListElem, ListElem),
    /// The type of `%[]` before any entry pins it down.
    EmptyMap,
    /// The type of `%()` before any element pins it down.
    EmptySet,
    /// A record value: index into the emitter's record table (nominal
    /// declarations and interned structural shapes).
    Record(u32),
    /// An untyped heap pointer, which the `__gc_*` primitives work on.
    Ptr,
    Unit,
    /// A generic enum's value: an index into the emitter's shape table, which
    /// records what each variant carries. The shared lowering only erases
    /// *monomorphic* enums, so a generic one arrives here as constructor calls
    /// and `match` expressions, and what a variant's payload is has to be
    /// tracked per value -- `Some(42)` and `Some("x")` are the same enum and
    /// not the same shape.
    Enum(u32),
    /// `null` itself, before anything pins down what it stands in for. It is
    /// the null pointer, so it goes into any reference slot; joined with a
    /// value in an `if` it becomes a `Nullable`.
    Null,
    /// `null` *or* a value: a `find` written over `null` returns the element it
    /// found or nothing, and one machine word has to carry both. Null is 0 and
    /// the value is boxed exactly the way a list element is, so a null test
    /// tells them apart -- which is also why the collector can trace this
    /// like any other reference.
    Nullable(ListElem),
    /// A function kept in a run-time value: one of these lambdas.
    Closure(ClosureSet),
    /// The elements of an array that are neither `Int` nor `Double` to the
    /// checker. Only the type of an array says this; an element taken out of
    /// it is an `Int` or a `Double`, see [`unpacked`].
    Packed(Packed),
    /// The "type" of diverging expressions (`Process#exit(1)`): merges
    /// with anything in an if join.
    Never,
}

/// How an array keeps numbers that take less than a word, or a whole one for
/// a `Long`. An `Int` takes four bytes there.
#[derive(
    Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, serde::Serialize, serde::Deserialize,
)]
enum Packed {
    Int8,
    Int16,
    Int64,
    UInt8,
    UInt16,
    UInt32,
    Float32,
}

impl Packed {
    /// `klassic_types::numeric` writes these names into the types of arrays.
    fn named(name: &str) -> Option<Self> {
        Some(match name.strip_prefix(klassic_types::numeric::PACKED)? {
            "Int8" => Self::Int8,
            "Int16" => Self::Int16,
            "Int64" => Self::Int64,
            "UInt8" => Self::UInt8,
            "UInt16" => Self::UInt16,
            "UInt32" => Self::UInt32,
            "Float32" => Self::Float32,
            _ => return None,
        })
    }

    /// The type of the number once it is out of its array.
    fn outside(self) -> &'static str {
        match self {
            Self::Float32 => "Double",
            _ => "Int",
        }
    }

    /// The usual name of the type.
    fn written(self) -> &'static str {
        match self {
            Self::Int8 => "Int8",
            Self::Int16 => "Int16",
            Self::Int64 => "Long",
            Self::UInt8 => "Byte",
            Self::UInt16 => "UInt16",
            Self::UInt32 => "UInt32",
            Self::Float32 => "Float",
        }
    }
}

/// The type of an element once it is out of its array.
fn unpacked(element: ValueType) -> ValueType {
    match element {
        ValueType::Packed(Packed::Float32) => ValueType::Double,
        ValueType::Packed(_) => ValueType::Int,
        _ => element,
    }
}

/// Merge the types of two branches of an `if` expression: a diverging
/// branch adopts the other branch's type, and an empty-list branch
/// adopts the other branch's list type.
fn merge_branch_types(then_ty: ValueType, else_ty: ValueType) -> Option<ValueType> {
    match (then_ty, else_ty) {
        (ValueType::Never, other) | (other, ValueType::Never) => Some(other),
        // `null` joined with a value. `emit_join` boxes the value, so it is
        // one word either way.
        (ValueType::Null, other) | (other, ValueType::Null) if nullable_elem(other).is_some() => {
            nullable_elem(other).map(nullable)
        }
        (ValueType::Nullable(elem), other) | (other, ValueType::Nullable(elem))
            if nullable_elem(other) == Some(elem) =>
        {
            Some(ValueType::Nullable(elem))
        }
        (ValueType::EmptyList, other @ ValueType::List(_))
        | (other @ ValueType::List(_), ValueType::EmptyList) => Some(other),
        (ValueType::EmptySet, other @ ValueType::Set(_))
        | (other @ ValueType::Set(_), ValueType::EmptySet) => Some(other),
        (ValueType::EmptyMap, other @ ValueType::Map(..))
        | (other @ ValueType::Map(..), ValueType::EmptyMap) => Some(other),
        (ValueType::Closure(left), ValueType::Closure(right)) => {
            Some(ValueType::Closure(merge_closure_sets(left, right)))
        }
        (left, right) if left == right => Some(left),
        _ => None,
    }
}

/// Those of `locals` that lambdas passed to the function being typed read. They
/// have names that no function gives its own variables, such as `m#7`. What a
/// closure holds of the program's bindings goes along.
fn carried_locals(locals: &[(String, ValueType)]) -> Vec<(String, ValueType)> {
    locals
        .iter()
        .filter(|(name, _)| name.contains('#') || global_name(name).is_some())
        .cloned()
        .collect()
}

/// Whether the values of a type are lists, sets or maps, all of which are 0
/// when they are empty.
fn is_collection(ty: ValueType) -> bool {
    matches!(
        ty,
        ValueType::List(_)
            | ValueType::EmptyList
            | ValueType::Set(_)
            | ValueType::EmptySet
            | ValueType::Map(..)
            | ValueType::EmptyMap
    )
}

/// Whether a value that may be null is kept in an object of its own when it is
/// there. A number has no spare word for null, and an empty collection is 0 as
/// null is.
fn is_boxed_if_nullable(ty: ValueType) -> bool {
    is_boxed_scalar(ty) || is_collection(ty)
}

/// Whether a value of type `from` kept in a field or as an element is the same
/// word that one of type `to` is.
fn is_kept_alike(from: ValueType, to: ValueType) -> bool {
    let apart =
        |ty| matches!(ty, ValueType::Nullable(elem) if is_collection(elem_value_type(elem)));
    let either = |ty| matches!(ty, ValueType::Null | ValueType::Never);
    apart(from) == apart(to) || either(from) || either(to)
}

/// What a value of type `ty` is if it is not null.
fn without_null(ty: ValueType) -> ValueType {
    match ty {
        ValueType::Nullable(elem) => elem_value_type(elem),
        _ => ty,
    }
}

fn is_record_pattern(pattern: &Pattern) -> bool {
    matches!(pattern, Pattern::Constructor { name, .. }
        if name.starts_with(klassic_syntax::RECORD_PATTERN))
}

fn is_list_pattern(pattern: &Pattern) -> bool {
    matches!(pattern, Pattern::Constructor { name, .. }
        if name == klassic_syntax::EMPTY_LIST_PATTERN || name == klassic_syntax::LIST_PATTERN)
}

/// Whether an expression of a reference type passes on a value that comes
/// from elsewhere, where it may have been null, rather than making a new one.
fn may_answer_null(expr: &Expr) -> bool {
    matches!(
        expr,
        Expr::Identifier { .. }
            | Expr::Call { .. }
            | Expr::FieldAccess { .. }
            | Expr::If { .. }
            | Expr::Match { .. }
            | Expr::Block { .. }
            | Expr::Cleanup { .. }
    )
}

/// Whether a value of type `actual` can flow into a slot of type
/// `expected` (locals, arguments, returns): exact match, or the
/// polymorphic empty list into any list slot.
fn assignable(actual: ValueType, expected: ValueType) -> bool {
    actual == expected
        || matches!(
            (actual, expected),
            (ValueType::Closure(actual), ValueType::Closure(expected))
                if actual.iter().all(|id| expected.contains(id))
        )
        // `null` into any reference slot, including one that may hold nothing.
        || (actual == ValueType::Null && is_heap_pointer(expected))
        // A value that is *sometimes* null fits a slot of what it otherwise
        // is, for the same reason `null` itself does: `std.cli`'s `option`
        // answers a String or nothing, and its annotation says String.
        || matches!(actual, ValueType::Nullable(elem)
            if elem_value_type(elem) == expected && !is_collection(expected))
        || (actual == ValueType::EmptyList
            && matches!(expected, ValueType::List(_) | ValueType::EmptyList))
        || (actual == ValueType::EmptySet
            && matches!(expected, ValueType::Set(_) | ValueType::EmptySet))
        || (actual == ValueType::EmptyMap
            && matches!(expected, ValueType::Map(..) | ValueType::EmptyMap))
}

/// Whether a parameter of type `expected` may take an argument predicted to
/// be `actual`. Only two different kinds of type rule each other out.
fn may_take(expected: ValueType, actual: Option<ValueType>) -> bool {
    actual.is_none_or(|actual| {
        assignable(actual, expected)
            || std::mem::discriminant(&actual) == std::mem::discriminant(&expected)
            || matches!(actual, ValueType::Nullable(_) | ValueType::Never)
            || matches!(expected, ValueType::Nullable(_))
    })
}

/// What the name of an instance method gets when a builtin has it too.
const INSTANCE_METHOD_SUFFIX: &str = "$own";

/// What `m[key]` reports.
const NO_SUCH_KEY: &str = "the map does not have this key";

/// What putting null into a set or in front of a value reports.
const NULL_AS_KEY: &str = "null cannot be an element of a set or a key of a map";

/// Names a record by its place in the table, where its declaration does not.
const RECORD_REFERENCE: &str = "__Record";

/// A run-time error whose report is still to be written, behind the program.
struct LateReport {
    message: ReportMessage,
    function: usize,
    site: ErrorSite,
    label: Label,
    surroundings: generator_debug::Surroundings,
}

#[derive(Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
enum ReportMessage {
    Fixed(std::borrow::Cow<'static, str>),
    // Inlined fail expressions pass the message in the result register.
    InRegister(Span),
}

pub(super) const MAIN_THREAD_ONLY: &str =
    "a foreign function can be called from the main thread only";

/// One nominal record declaration or interned structural shape:
/// values are heap objects with one qword per field in declaration
/// order. A structural shape has an empty name.
#[derive(Clone)]
struct RecordInfo {
    name: String,
    fields: Vec<(String, ValueType)>,
    /// The types a declaration gave the fields, as written.
    declared: Vec<String>,
    /// False when the declaration could not be typed (generics,
    /// function-typed fields): the entry stays so `Record` indices
    /// remain stable, but every lookup skips it.
    usable: bool,
}

impl Keyed for RecordInfo {
    type Key = String;
    fn key(&self) -> String {
        self.name.clone()
    }
}

/// An enum with the types its values carry, by case.
type EnumShape = (usize, Vec<Vec<ValueType>>);

impl Keyed for EnumShape {
    type Key = usize;
    fn key(&self) -> usize {
        self.0
    }
}

/// The value type of one list element of element type `elem`.
/// A scalar value held directly in a GP register (not a heap pointer).
/// The GC's uniform pointer representation requires these to be boxed
/// into a single-slot RAW_BYTES object when stored in a POINTER_RECORD
/// slot (a record field or a cons-cell value), and unboxed on read.
fn is_boxed_scalar(ty: ValueType) -> bool {
    matches!(
        ty,
        ValueType::Int
            | ValueType::Double
            | ValueType::Bool
            | ValueType::Unit
            | ValueType::Packed(_)
    )
}

/// Does a value of this type occupy its slot as a heap reference the
/// collector must trace? `EmptyList`/`EmptySet` are the nil pointer (0),
/// which the root scan and the barriers both pass through untouched, so
/// rooting them is harmless and keeps the classification purely by type.
/// What a lookup answers in a map of these values: one, or null.
fn nullable(elem: ListElem) -> ValueType {
    match elem_value_type(elem) {
        ty @ (ValueType::Null | ValueType::Nullable(_)) => ty,
        _ => ValueType::Nullable(elem),
    }
}

/// Registers that hold what is in slots of the frame, at one place in the code.
#[derive(Clone, Debug, Default)]
struct Held {
    slots: Vec<(Reg, u32)>,
    /// The end of the code there, and the labels bound by then.
    end: usize,
    labels: usize,
}

impl Held {
    fn changes(&mut self, register: Reg) {
        self.slots.retain(|(known, _)| *known != register);
    }
}

/// What a frame with `slots` bytes of slots takes. The stack pointer has to be
/// a multiple of 16, and from 4096 on arm64 can only subtract multiples of that
/// in one instruction.
fn frame_bytes(slots: u32) -> u32 {
    slots.next_multiple_of(if slots < 4096 { 16 } else { 4096 })
}

fn is_heap_pointer(ty: ValueType) -> bool {
    matches!(
        ty,
        ValueType::Str
            | ValueType::List(_)
            | ValueType::EmptyList
            | ValueType::Set(_)
            | ValueType::EmptySet
            | ValueType::Map(..)
            | ValueType::EmptyMap
            | ValueType::Record(_)
            | ValueType::Ptr
            | ValueType::Null
            | ValueType::Nullable(_)
            | ValueType::Enum(_)
            | ValueType::Closure(_)
    )
}

/// A type named the way the language names it, for a diagnostic. The `Debug`
/// spelling of these is an emitter table index and a nesting depth --
/// `Record(0)`, `Nested { depth: 1, base: Int }` -- which says nothing to
/// someone reading their own program.
/// How values of a variant begin when they are printed.
fn shown_variant(name: &str) -> &str {
    if is_tuple_name(name) {
        ""
    } else {
        written_name(name)
    }
}

fn type_display_name(ty: ValueType) -> String {
    match ty {
        ValueType::Int => "Int".to_string(),
        ValueType::Double => "Double".to_string(),
        ValueType::Packed(packed) => packed.written().to_string(),
        ValueType::Bool => "Boolean".to_string(),
        ValueType::Str => "String".to_string(),
        ValueType::Unit => "Unit".to_string(),
        ValueType::Null => "null".to_string(),
        ValueType::Never => "a diverging expression".to_string(),
        ValueType::Ptr => "a heap value".to_string(),
        ValueType::Closure(_) => "a function".to_string(),
        ValueType::Record(_) => "a record".to_string(),
        ValueType::Enum(_) => "an enum".to_string(),
        ValueType::EmptyList => "List".to_string(),
        ValueType::EmptySet => "Set".to_string(),
        ValueType::EmptyMap => "Map".to_string(),
        ValueType::List(elem) => format!("List<{}>", elem_display_name(elem)),
        ValueType::Set(elem) => format!("Set<{}>", elem_display_name(elem)),
        ValueType::Map(key, value) => format!(
            "Map<{}, {}>",
            elem_display_name(key),
            elem_display_name(value)
        ),
        ValueType::Nullable(elem) => format!("a nullable {}", elem_display_name(elem)),
    }
}

/// The same for an element type.
fn elem_display_name(elem: ListElem) -> String {
    match elem {
        ListElem::Nested { .. } => elem
            .nested_inner()
            .map(|inner| format!("List<{}>", elem_display_name(inner)))
            .unwrap_or_else(|| "List".to_string()),
        other => type_display_name(elem_value_type(other)),
    }
}

fn elem_value_type(elem: ListElem) -> ValueType {
    match elem {
        ListElem::Int => ValueType::Int,
        ListElem::Double => ValueType::Double,
        ListElem::Bool => ValueType::Bool,
        ListElem::Str => ValueType::Str,
        ListElem::Enum(shape) => ValueType::Enum(shape),
        ListElem::Record(index) => ValueType::Record(index),
        ListElem::Map(key, value) => ValueType::Map(key.as_elem(), value.as_elem()),
        ListElem::Other(ty) => *ty,
        ListElem::Nested { .. } => ValueType::List(
            elem.nested_inner()
                .expect("a nested element is a list of its inner element"),
        ),
    }
}

/// The element type a value of type `ty` can be a list element of.
/// Replace whole-identifier occurrences of each type parameter in an
/// annotation with its argument: `Chain<a>` with `a = Int` becomes
/// `Chain<Int>`, while `Char` is left alone.
/// The annotation a type would be written as, for the types a type variable
/// can be solved to from an argument. Anything else answers `None`, which
/// leaves the variable unsolved rather than guessing.
/// The fields of a structural record annotation, `{ a: Int; b: String }`, in
/// the order written. `None` when the text is not one. Splitting is done at
/// the top nesting level so a field whose own type is a record or a generic
/// application survives.
fn split_structural_record_fields(text: &str) -> Option<Vec<(String, String)>> {
    let trimmed = text.trim();
    let inner = trimmed.strip_prefix('{')?.strip_suffix('}')?;
    let mut fields = Vec::new();
    let mut depth = 0usize;
    let mut current = String::new();
    for ch in inner.chars() {
        match ch {
            '{' | '<' | '(' | '[' => {
                depth += 1;
                current.push(ch);
            }
            '>' if current.ends_with('=') => current.push(ch),
            '}' | '>' | ')' | ']' => {
                depth = depth.saturating_sub(1);
                current.push(ch);
            }
            ';' | ',' if depth == 0 => {
                fields.push(std::mem::take(&mut current));
            }
            _ => current.push(ch),
        }
    }
    fields.push(current);
    let mut typed = Vec::new();
    for field in fields {
        let field = field.trim();
        if field.is_empty() {
            continue;
        }
        let (name, annotation) = field.split_once(':')?;
        let name = name.trim();
        if name.is_empty() {
            return None;
        }
        typed.push((name.to_string(), annotation.trim().to_string()));
    }
    if typed.is_empty() { None } else { Some(typed) }
}

fn type_annotation_name(ty: ValueType) -> Option<String> {
    Some(
        match ty {
            ValueType::Int => "Int",
            ValueType::Str => "String",
            ValueType::Bool => "Boolean",
            ValueType::Double => "Double",
            _ => return None,
        }
        .to_string(),
    )
}

fn substitute_type_params(text: &str, params: &[String], arguments: &[String]) -> String {
    let mut out = String::with_capacity(text.len());
    let mut token = String::new();
    let flush = |token: &mut String, out: &mut String, next: Option<char>| {
        if token.is_empty() {
            return;
        }
        match params.iter().position(|param| param == token) {
            // Outside of arrays a number takes a word.
            Some(at) if let Some(packed) = Packed::named(&arguments[at]) => {
                let stays = matches!(next, Some('>' | ','))
                    && klassic_types::numeric::holder(out)
                        .is_some_and(|(name, _)| !matches!(name, "List" | "Set" | "Map"));
                out.push_str(match stays {
                    true => &arguments[at],
                    false => packed.outside(),
                });
            }
            Some(at) => out.push_str(&arguments[at]),
            None => out.push_str(token),
        }
        token.clear();
    };
    for ch in text.chars() {
        if ch.is_alphanumeric() || ch == '_' || ch == '\'' {
            token.push(ch);
        } else {
            flush(&mut token, &mut out, Some(ch));
            out.push(ch);
        }
    }
    flush(&mut token, &mut out, None);
    out
}

/// Everything assigned to `name` inside `expr`, each value under the bindings
/// it is evaluated in that it mentions, so that it can be typed on its own.
/// The results are only ever typed, never compiled.
fn collect_assignments(expr: &Expr, name: &str, out: &mut Vec<Expr>) {
    collect_scoped_assignments(expr, name, &mut Vec::new(), out);
}

/// A binding around an assignment.
#[derive(Clone, Copy)]
enum AssignmentScope<'a> {
    /// The declaration and what follows it in its block.
    Declared(&'a Expr, &'a [Expr]),
    Element(&'a str, &'a Expr),
    Arm(&'a Expr, &'a MatchArm),
}

fn collect_scoped_assignments<'a>(
    expr: &'a Expr,
    name: &str,
    scope: &mut Vec<AssignmentScope<'a>>,
    out: &mut Vec<Expr>,
) {
    let depth = scope.len();
    match expr {
        Expr::Assign {
            name: target,
            value,
            ..
        } => {
            if target == name {
                out.push(under_scope(value, scope, name));
            }
            collect_scoped_assignments(value, name, scope, out);
        }
        Expr::Exit {
            kind: ExitKind::Return,
            value,
            ..
        } if name == RETURNED => {
            out.push(under_scope(value, scope, name));
            collect_scoped_assignments(value, name, scope, out);
        }
        // Another function's.
        Expr::ExitTarget {
            kind: ExitKind::Return,
            ..
        } if name == RETURNED => {}
        Expr::Block { expressions, .. } => {
            collect_block_assignments(expressions, name, scope, out);
        }
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            collect_scoped_assignments(iterable, name, scope, out);
            if binding != name {
                scope.push(AssignmentScope::Element(binding, iterable));
                collect_scoped_assignments(body, name, scope, out);
            }
        }
        Expr::Match {
            scrutinee, arms, ..
        } => {
            collect_scoped_assignments(scrutinee, name, scope, out);
            for arm in arms {
                scope.push(AssignmentScope::Arm(scrutinee, arm));
                collect_scoped_assignments(&arm.body, name, scope, out);
                scope.truncate(depth);
            }
        }
        function @ (Expr::Lambda { .. } | Expr::DefDecl { .. })
            if function.parameters().iter().any(|param| param == name) => {}
        other => {
            for child in crate::expr_walk::children(other) {
                collect_scoped_assignments(child, name, scope, out);
            }
        }
    }
    scope.truncate(depth);
}

fn collect_block_assignments<'a>(
    expressions: &'a [Expr],
    name: &str,
    scope: &mut Vec<AssignmentScope<'a>>,
    out: &mut Vec<Expr>,
) {
    for (position, expression) in expressions.iter().enumerate() {
        collect_scoped_assignments(expression, name, scope, out);
        match expression {
            // From here on the name is another variable.
            Expr::VarDecl { name: declared, .. } if declared == name => break,
            Expr::VarDecl { .. } => scope.push(AssignmentScope::Declared(
                expression,
                &expressions[position + 1..],
            )),
            _ => {}
        }
    }
}

/// `value` inside those of the bindings that it mentions.
fn under_scope(value: &Expr, scope: &[AssignmentScope], of: &str) -> Expr {
    let mut value = value.clone();
    for binding in scope.iter().rev() {
        let free = crate::expr_walk::free_names(&value);
        if free.is_empty() {
            break;
        }
        let span = value.span();
        value = match binding {
            AssignmentScope::Declared(declaration @ Expr::VarDecl { name, mutable, .. }, after)
                if free.contains(name) =>
            {
                let mut block = vec![(*declaration).clone()];
                // What is assigned to it can say more about its type.
                if *mutable && of == RETURNED {
                    let mut assigned = Vec::new();
                    collect_block_assignments(after, name, &mut Vec::new(), &mut assigned);
                    block.extend(assigned.into_iter().map(|value| Expr::Assign {
                        name: name.clone(),
                        value: Box::new(value),
                        span,
                    }));
                }
                block.push(value);
                crate::en_block(block, span)
            }
            AssignmentScope::Element(name, iterable) if free.contains(*name) => {
                let element = crate::en_call("head", vec![(*iterable).clone()], span);
                crate::en_block(vec![crate::en_vardecl(name, element, span), value], span)
            }
            AssignmentScope::Arm(scrutinee, arm)
                if free.iter().any(|name| pattern_binds(&arm.pattern, name)) =>
            {
                Expr::Match {
                    scrutinee: Box::new((*scrutinee).clone()),
                    arms: vec![MatchArm {
                        pattern: arm.pattern.clone(),
                        guard: None,
                        body: value,
                        ..(*arm).clone()
                    }],
                    span,
                }
            }
            _ => value,
        };
    }
    value
}

fn pattern_binds(pattern: &Pattern, name: &str) -> bool {
    match pattern {
        Pattern::Variable { name: bound, .. } => bound == name,
        Pattern::Constructor { args, .. } => args.iter().any(|arg| pattern_binds(arg, name)),
        _ => false,
    }
}

pub(crate) fn pattern_binds_any(pattern: &Pattern, names: &HashSet<String>) -> bool {
    match pattern {
        Pattern::Variable { name, .. } => names.contains(name),
        Pattern::Constructor { args, .. } => args.iter().any(|arg| pattern_binds_any(arg, names)),
        _ => false,
    }
}

/// Whether values of the two types are certain to differ: plain ones of
/// different kinds, where one is not a number the other could equal.
fn never_equal(left: ValueType, right: ValueType) -> bool {
    let kind = |ty| match ty {
        ValueType::Int | ValueType::Double => Some(0),
        ValueType::Bool => Some(1),
        ValueType::Str => Some(2),
        ValueType::Unit => Some(3),
        ValueType::List(_) | ValueType::EmptyList => Some(4),
        ValueType::Map(..) | ValueType::EmptyMap => Some(5),
        ValueType::Set(_) | ValueType::EmptySet => Some(6),
        ValueType::Record(_) => Some(7),
        ValueType::Enum(_) => Some(8),
        ValueType::Closure(_) => Some(9),
        _ => None,
    };
    matches!((kind(left), kind(right)), (Some(left), Some(right)) if left != right)
}

/// The type a field with this annotation has for a value of type `ty`: one that
/// may be null by its declaration is kept like that, whatever is in it.
fn kept_in_field(ty: ValueType, annotation: &str) -> ValueType {
    match klassic_types::nullable_annotation(annotation.trim()) {
        Some(_) => nullable_elem(ty).map_or(ty, nullable),
        None => ty,
    }
}

/// The type a parameter has for an argument of type `ty`: one whose annotation
/// is a type without `?` is there, whatever could have been null on the way.
fn parameter_type(ty: ValueType, annotation: Option<&Option<String>>) -> ValueType {
    let names_a_type = annotation.and_then(Option::as_ref).is_some_and(|text| {
        let text = text.trim();
        !text.ends_with('?') && text.starts_with(|first: char| first == '#' || first.is_uppercase())
    });
    if names_a_type { without_null(ty) } else { ty }
}

/// Where null stops for good: the arms behind it are for a value.
fn null_arm(arms: &[MatchArm]) -> Option<usize> {
    arms.iter()
        .position(|arm| arm.guard.is_none() && matches!(arm.pattern, Pattern::LiteralNull { .. }))
}

/// The arms of a match that a value of this type can reach. What follows
/// `case null` is for a value, and when there is never one, nothing is known
/// about it to compile that with.
fn arms_to_try(arms: &[MatchArm], scrutinee: ValueType) -> &[MatchArm] {
    match null_arm(arms) {
        Some(at) if scrutinee == ValueType::Null => &arms[..=at],
        _ => arms,
    }
}

/// A lambda written as the only thing in a block is that lambda.
fn peel_block(expr: &Expr) -> &Expr {
    match expr {
        Expr::Block { expressions, .. } if expressions.len() == 1 => peel_block(&expressions[0]),
        other => other,
    }
}

/// `Name<A, B>` split into its head and its arguments, if it is written that
/// way. Nesting is respected, so `Pair<List<Int>, Int>` gives two arguments.
fn split_type_arguments(text: &str) -> Option<(&str, Vec<String>)> {
    let open = text.find('<')?;
    // `() => List<Int>` is a function.
    if text[..open].contains('(') {
        return None;
    }
    let inner = text.strip_suffix('>')?.get(open + 1..)?;
    let mut arguments = Vec::new();
    let mut depth = 0usize;
    let mut start = 0usize;
    for (at, ch) in inner.char_indices() {
        match ch {
            '<' | '(' => depth += 1,
            '>' if inner[..at].ends_with('=') => {}
            '>' | ')' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                arguments.push(inner[start..at].trim().to_string());
                start = at + 1;
            }
            _ => {}
        }
    }
    arguments.push(inner[start..].trim().to_string());
    if arguments.iter().any(|argument| argument.is_empty()) {
        return None;
    }
    Some((&text[..open], arguments))
}

/// The value a nullable join carries, if this type can be one half of one.
/// A nullable is already that join; anything a list can hold can become one.
fn nullable_elem(ty: ValueType) -> Option<ListElem> {
    match ty {
        ValueType::Nullable(elem) => Some(elem),
        other => list_elem_of(other),
    }
}

/// The text of a `Double`: its shortest round-trip digits, one of them behind
/// the point at least, and an exponent when it is very large or very small.
/// Programs do the same at run time (`double_format.rs`).
fn format_double(value: f64) -> String {
    let shortest = format!("{value:e}");
    let Some((digits, _)) = shortest.split_once('e') else {
        return shortest; // `NaN`, `inf`
    };
    // Of two texts that are equally near Rust takes the greater one here, and
    // the even one when it is told how many digits to write.
    let decimals = digits.split_once('.').map_or(0, |(_, after)| after.len());
    let rounded = format!("{value:.decimals$e}");
    let scientific = if rounded.parse() == Ok(value) {
        rounded
    } else {
        shortest
    };
    let (digits, exponent) = scientific.split_once('e').expect("it has an exponent");
    let exponent: i32 = exponent.parse().expect("Rust writes a number there");
    if value != 0.0 && !(-4..16).contains(&exponent) {
        let point = if digits.contains('.') { "" } else { ".0" };
        format!("{digits}{point}e{exponent}")
    } else if value.fract() == 0.0 {
        format!("{value:.1}")
    } else {
        // As many digits as before, now counted from the point.
        let decimals = usize::try_from(decimals as i32 - exponent).unwrap_or(0);
        format!("{value:.decimals$}")
    }
}

/// The element types live as long as the compiler, which makes few of them.
fn other_elem(ty: ValueType) -> ListElem {
    ListElem::Other(Box::leak(Box::new(ty)))
}

/// How a map keeps a key of type `ty`, or a set an element: `null` is neither,
/// so one that may be null is checked on the way in.
fn key_elem_of(ty: ValueType) -> Option<ListElem> {
    list_elem_of(match ty {
        ValueType::Nullable(elem) => elem_value_type(elem),
        _ => ty,
    })
}

fn list_elem_of(ty: ValueType) -> Option<ListElem> {
    match ty {
        ValueType::Int => Some(ListElem::Int),
        ValueType::Double => Some(ListElem::Double),
        ValueType::Bool => Some(ListElem::Bool),
        ValueType::Str => Some(ListElem::Str),
        ValueType::Enum(shape) => Some(ListElem::Enum(shape)),
        ValueType::Record(index) => Some(ListElem::Record(index)),
        ValueType::Map(key, value) => Some(match (key.as_scalar(), value.as_scalar()) {
            (Some(key), Some(value)) => ListElem::Map(key, value),
            _ => other_elem(ty),
        }),
        // A list of lists: one more level over whatever the inner list holds.
        ValueType::List(inner) => Some(match (inner.as_scalar(), inner) {
            (Some(base), _) => ListElem::Nested { depth: 1, base },
            (None, ListElem::Nested { depth, base }) => ListElem::Nested {
                depth: depth + 1,
                base,
            },
            _ => other_elem(ty),
        }),
        ValueType::Set(_)
        | ValueType::Closure(_)
        | ValueType::Nullable(_)
        | ValueType::EmptyList
        | ValueType::EmptySet
        | ValueType::EmptyMap
        | ValueType::Null
        | ValueType::Unit => Some(other_elem(ty)),
        _ => None,
    }
}

/// A top-level annotated `def` compiled as a real AAPCS64 function:
/// arguments in x0..x7, result in x0, frame record saved by the
/// callee prologue (which is what makes recursion per-frame safe).
/// A def whose signature is not fully concrete, kept whole so each call site
/// can specialise it.
/// The two rooted frame slots of a chain being built front to back.
#[derive(Clone, Copy)]
struct ChainSlots {
    first: u32,
    last: u32,
}

#[derive(Clone)]
struct GenericFunction {
    name: String,
    params: Vec<String>,
    /// Shared, since it is looked at for every call.
    body: Rc<Expr>,
    /// The return type when the annotation names one this backend models.
    declared_return: Option<ValueType>,
    /// The annotations as written. A return type this backend cannot model on
    /// its own -- a type variable, or one applied to something like `'m<Int>`
    /// -- is still pinned down when it is *the same annotation* as a
    /// parameter's: the result is then that argument's type, which is exactly
    /// what `def pairWithNext<'m>(xs: 'm<Int>): 'm<Int>` says.
    param_annotations: Vec<Option<String>>,
    return_annotation: Option<String>,
}

impl Keyed for GenericFunction {
    type Key = String;
    fn key(&self) -> String {
        self.name.clone()
    }
}

#[derive(Clone)]
struct FunctionInfo {
    label: Label,
    params: Vec<(String, ValueType)>,
    /// Parameters bound to a lambda rather than to a runtime slot. A lambda
    /// has no representation at run time in this backend -- it is compiled
    /// where it is called -- so a higher-order def is specialised for the
    /// particular lambda it was handed, and inside the body the parameter
    /// name simply resolves to that lambda.
    lambda_params: Vec<(String, usize)>,
    /// Parameters bound to a dictionary of lambdas, for the same reason.
    dict_params: Vec<(String, Vec<(String, usize)>)>,
    /// Values a lambda parameter closed over in its caller's frame, passed
    /// as hidden trailing arguments: (lambda, captured name, type).
    capture_params: Vec<(usize, Hidden)>,
    /// The program's bindings the body reads, passed after those; settled by
    /// the first call.
    global_params: Option<Vec<Hidden>>,
    ret: ValueType,
    body: Rc<Expr>,
}

/// A record declaration with no layout of its own: either generic, or with a
/// field whose type cannot be written down (`name: *`). Its constructor is what
/// pins the fields down, so the declaration is kept as text and instantiated
/// per set of argument types.
#[derive(Clone)]
struct GenericRecord {
    name: String,
    params: Vec<String>,
    /// Field names with their annotations, as written.
    fields: Vec<(String, String)>,
}

impl Keyed for GenericRecord {
    type Key = String;
    fn key(&self) -> String {
        self.name.clone()
    }
}

/// The compile-time bindings a lambda was written under.
///
/// A lambda has no runtime representation in this backend -- its body is
/// compiled afresh at each call -- so anything it closes over that exists only
/// at compile time has to travel with it. Value bindings are frame slots and
/// stay where they are; another lambda, or a dictionary of them, is a name
/// resolved at compile time, and without carrying those the body would resolve
/// them at the *call* site instead. That is what makes a dictionary-returning
/// function work: the record it answers with holds lambdas that close over the
/// dictionary it was given.
#[derive(Clone, Default)]
struct CapturedEnv {
    lambdas: Vec<(String, usize)>,
    dicts: Vec<(String, Vec<(String, usize)>)>,
    aliases: Vec<(String, String)>,
    /// Frame slots the lambda closed over, as (name, slot, type). A lambda
    /// has no runtime representation here -- its body is compiled where it is
    /// called -- so a value it captured has to be reachable from there. It is,
    /// because the slot outlives the binding: `val add3 = adder(3)` puts the
    /// 3 in a slot of the *caller's* frame and the lambda reads it.
    values: Vec<(String, u32, ValueType)>,
    /// The function activation whose frame `values` index: the slots mean
    /// nothing in another frame (see `Emitter::frame_id`).
    frame: usize,
}

/// The spans of the calls among the program's own statements.
fn statement_calls(expr: &Expr) -> Vec<Span> {
    let statements = match expr {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        other => std::slice::from_ref(other),
    };
    statements
        .iter()
        .filter_map(|statement| match statement {
            Expr::Call { span, .. } => Some(*span),
            _ => None,
        })
        .collect()
}

/// Whether a value of type `ty` can be null: numbers and the like are kept as
/// they are, and only a `Nullable` one has a place for it.
fn may_be_null(ty: ValueType) -> bool {
    matches!(ty, ValueType::Nullable(_) | ValueType::Null)
        || (is_heap_pointer(ty) && !is_collection(ty))
}

fn looks_for_null(pattern: &Pattern) -> bool {
    match pattern {
        Pattern::LiteralNull { .. } => true,
        Pattern::Constructor { args, .. } => args.iter().any(looks_for_null),
        _ => false,
    }
}

/// A call of a function without a full signature: which one, and what its
/// parameters are bound to.
#[derive(PartialEq)]
struct TypedCall {
    generic: usize,
    values: Vec<(String, ValueType)>,
    lambdas: Vec<(String, usize)>,
}

#[derive(Default)]
struct Emitter<M: Machine> {
    library_exports: Vec<usize>,
    link_units: Vec<generator_object::Unit>,
    asm: M,
    functions: Indexed<(String, FunctionInfo)>,
    /// Indices of functions reached from compiled code; only these
    /// are emitted (the stdlib prelude declares many functions the
    /// subset cannot compile — they only fail if actually called).
    pending: Vec<usize>,
    /// Nominal record declarations plus interned structural shapes;
    /// `ValueType::Record` carries an index into this table.
    records: Indexed<RecordInfo>,
    /// The records whose rendering is currently being emitted, so a record
    /// that holds itself is rejected instead of printed forever.
    printing_records: Vec<u32>,
    /// The same, for enums: a cons-style one holds its own shape.
    printing_enums: Vec<u32>,
    /// The pseudo-random generator's state, reserved the first time a program
    /// asks for a random number. Zero until seeded, which is where the
    /// generator starts.
    random_state_cell: Option<Address<M>>,
    /// Lazily emitted set helpers (called via `bl`): scalar / string
    /// membership scans.
    member_scalar_label: Option<Label>,
    /// `emit_init_boxed_routine`, if used.
    init_boxed_label: Option<Label>,
    /// `emit_string_copy_routine` and `emit_concat_routine`, if used.
    string_copy_label: Option<Label>,
    concat_label: Option<Label>,
    /// `emit_fail_routine`, if used.
    fail_label: Option<Label>,
    /// `emit_load_scalar_routine` for integers and for `Double`, if used.
    load_scalar_labels: [Option<Label>; 2],
    /// Both formatters use the same table, supplied at final link.
    double_format: Option<Label>,
    /// The shared run-time text-to-Double routine (`double_parse.rs`).
    double_parse: Option<Label>,
    /// Whether the program says `null` anywhere, so that a `String` may be
    /// the null pointer. Only then do strings pay for the test.
    mentions_null: bool,
    consulted_null: bool,
    binding_queries: std::cell::RefCell<Option<generator_object::BindingQueries>>,
    // Addresses in rodata whose contents depend on the final source map.
    object_prefixes: Vec<(usize, Span)>,
    object_render_types: Vec<ValueType>,
    object_cells: Vec<(generator_object::CellImport, usize, bool)>,
    object_structs: Vec<u32>,
    object_closures: Vec<(u32, Option<usize>)>,
    object_members: Vec<(usize, u32, ValueType)>,
    object_boxes: Vec<String>,
    // Set while emitting a body if it uses state the object cannot replay.
    has_unrelocated_effect: bool,
    /// Whether the program ignores SIGPIPE at some time.
    starts_children: bool,
    /// The same routine for a `Float32`, sharing the table.
    float32_format: Option<Label>,
    /// Where checked arithmetic reports an overflow, emitted once when used.
    /// Reports to emit, by the expression at fault.
    /// The function each is in, the place and the code.
    late_reports: Vec<LateReport>,
    /// What the functions declare whose bodies `generator_inline.rs` wrote
    /// into loops, and the calls of those around the code being emitted.
    inlined: Vec<generator_inline::Declared>,
    inlined_at: Vec<Span>,
    /// Values without an object, by the slot that stands for them.
    parts: HashMap<u32, Rc<generator_escape::ValueInParts>>,
    /// The next declaration is one of those.
    declares_parts: bool,
    /// The values that need an object after all, by their places.
    whole: Rc<RefCell<HashSet<Span>>>,
    /// The functions written out around the code being emitted, and how much
    /// more may be in the function being compiled.
    written_out: Vec<String>,
    /// The body of the function being compiled, whether it calls itself, and
    /// how many loops in it are around the current place.
    emitting: Option<Span>,
    is_recursive: bool,
    loops: u32,
    /// Not for a debugger, which shows a frame for each call.
    writes_out: bool,
    room_to_write_out: usize,
    trace: generator_trace::Trace,
    /// Present if the program is measured.
    profile: Option<generator_profile::Profile<M>>,
    /// What a run-time error raised by the code being emitted names.
    error_site: ErrorSite,
    debug: generator_debug::DebugNotes,
    /// What registers hold right here, which need not be read from the frame
    /// again.
    held: Held,
    /// Where the code that turned a comparison into x0 begins and ends, and
    /// what it asked for, and what was held before it.
    condition: Option<(usize, usize, Cond, Held)>,
    /// Functions whose body can only stop the program, such as `head([])`.
    diverging_functions: HashSet<usize>,
    /// The call of the builtin whose own program is being emitted.
    expansion: Option<ErrorSite>,
    source: crate::ProgramSource,
    member_string_label: Option<Label>,
    /// Whether the functions of `tables.kl` are among `generic_functions`.
    table_functions: Option<std::ops::Range<usize>>,
    /// The variables that own the maps and sets assigned to them.
    owners: Owners,
    /// The lookup that the update being compiled can use as well.
    noted_find: Option<NotedFind>,
    /// How many owners of maps and sets there have been.
    last_owner: Option<Address<M>>,
    /// The routine that hashes a string for a map or a set.
    string_hash_label: Option<Label>,
    tree_get_label: Option<Label>,
    text_place: generator_text_place::TextPlace<M>,
    hash_secret: Option<Address<M>>,
    /// Whether the program can recover from a failure.
    uses_attempt: bool,
    /// Whether it keeps the records of `generator_recover.rs`.
    keeps_records: bool,
    foreign: generator_ffi::ForeignState<M>,
    /// The handlers for `emit_stop_callbacks`, where they return to, and the
    /// words they set.
    stop_callbacks: Vec<(Label, Label, Address<M>)>,
    open_functions: Vec<OpenFunctions>,
    /// Whether an annotation being read is that of a `held_type`.
    open_annotations: bool,
    /// Where `emit_function_text_routine` goes, once something calls it.
    function_text_label: Option<Label>,
    recover: Option<RecoverRoutines>,
    /// `--gc=legacy`: the pointer to the innermost record to come back to.
    recover_cell: Option<Address<M>>,
    /// What `break`, `continue` and `return` can leave from here, innermost
    /// last.
    exits: Vec<ExitFrame>,
    /// The loop being compiled, if it only computes, and the slots of the frame
    /// whose values are in registers meanwhile.
    computing: Option<ComputingLoop>,
    /// Where that loop goes instead of reporting an error.
    retreat: Option<generator_fusion::Retreat>,
    /// The next call is to be compiled as it stands, not as a fold.
    keeps_call: bool,
    homes: HashMap<u32, Home>,
    /// How many records that receive run-time errors are open around the code
    /// being compiled.
    guards: usize,
    /// Membership for elements that are heap values (an enum, a
    /// record). Those compare by *contents*: two separately built `Sm(1)`s
    /// are one value, so the scalar scan -- which compares the boxed word,
    /// i.e. the address -- let a set keep both.
    /// Label of the GC load barrier's slow path (`gc_load_barrier_slow`).
    /// Created lazily so the first user -- a barriered read or
    /// `prepare_legacy_gc`, whichever comes first -- owns it; the routine
    /// body itself is always emitted with the rest of the GC runtime.
    gc_load_barrier_label: Option<Label>,
    /// Wrappers around the two GC routines that save what this backend has
    /// live across them. Emitted once each; the call sites just `bl` here, so
    /// no site carries a register list of its own and none can drift from
    /// what the routine actually clobbers.
    gc_barrier_trampoline_label: Option<Label>,
    gc_alloc_trampoline_label: Option<Label>,
    gc_store_trampoline_label: Option<Label>,
    /// `emit_store_fast_routine`, also for a field of a new object.
    gc_store_fast_labels: [Option<Label>; 2],
    /// `--gc-verify`: the same wrapper around `field_load_check`, called
    /// on every load fast-path hit.
    gc_check_trampoline_label: Option<Label>,
    /// `--gc-verify`: the same wrapper around `field_store_check`, called
    /// on every store fast-path hit.
    gc_store_check_trampoline_label: Option<Label>,
    /// Labels of the two tiny shadow-stack helpers, emitted on demand.
    shadow_push_label: Option<Label>,
    shadow_pop_label: Option<Label>,
    /// The collector under `--gc=legacy`.
    legacy_gc: Option<LegacyGc<Label, Address<M>>>,
    /// (label call sites use, routine) pairs that need the colour registers
    /// loaded in between, where they are not set aside for it.
    legacy_color_entries: Vec<(Label, Label)>,
    /// Label of `gc_alloc`, shared between the mutator's allocation sites
    /// and the GC runtime that defines it.
    gc_alloc_label: Option<Label>,
    gc_store_pointer_label: Option<Label>,
    /// The collector flags from the command line.
    gc_options: GcOptions,
    /// `--gc=generational`: the generational runtime replaces the legacy
    /// collector (see `gc_generational`).
    gc_gen: Option<GenRuntime<M>>,
    /// Number of shadow-stack roots pushed in each open scope, so leaving
    /// a scope pops exactly its own.
    scope_root_counts: Vec<usize>,
    scopes: Vec<HashMap<String, (u32, ValueType)>>,
    /// The slots of rooted bindings, in the order they became roots.
    cell_slots: Vec<RootSlot>,
    /// RootCell stack depth on entry to each lexical binding scope.
    cell_scope_bases: Vec<usize>,
    /// `--gc=generational`: frame offsets rooted as temporaries (loop
    /// cursors, accumulators, scrutinees, helper-bound names), in the order
    /// they were rooted. Every frame access to one goes through `load_slot` /
    /// `store_slot`. They are popped by the `scope_root_counts` bookkeeping,
    /// not by binding scopes.
    temp_cells: Vec<RootSlot>,
    /// The roots on the machine stack.
    pushed_roots: Vec<Root>,
    /// Whether pushes and pops of roots did not match somewhere. What is known
    /// about the roots on the machine stack is then not to be used.
    unmatched_roots: bool,
    /// How many roots there were so far; numbers them.
    roots: u32,
    /// For each root whether it needs a cell. All do if this is not known yet.
    roots_in_cells: Option<Vec<bool>>,
    deferred_cells: Option<DeferredCells>,
    /// Tail calls of the function being emitted; see `generator_tail.rs`.
    tail: TailCalls,
    /// Lambda bodies interned by `val f = (x) => ...`, and the names bound to
    /// them, scoped like ordinary locals. A lambda has no runtime
    /// representation here: it is compiled where it is *called*, with the
    /// parameter types taken from the arguments at that site, so no closure
    /// object or indirect call is needed for the cases the language's own
    /// programs use.
    /// Defs whose signature is not fully concrete -- `def fact(n) = ...`, or
    /// a generic one like `def display<'a>(x: 'a): Unit where Show<'a>`.
    /// They are compiled once per distinct tuple of argument types, keyed in
    /// `specializations`, because the parameter types only exist at the call
    /// site.
    generic_functions: Indexed<GenericFunction>,
    /// The calls of them whose result `static_type_under` is working out.
    typed_calls: Vec<TypedCall>,
    /// Whether the code is only written to see which roots it needs, so that
    /// its texts do not matter.
    is_draft: bool,
    specializations: HashMap<(usize, Vec<ValueType>), usize>,
    /// The same, by the generic function and the types of what it takes as
    /// values.
    specialized: HashMap<(usize, Vec<ValueType>), Vec<usize>>,
    lambdas: Vec<(Vec<String>, Rc<Expr>)>,
    /// The environment each lambda was interned under, indexed as `lambdas`.
    lambda_envs: Vec<CapturedEnv>,
    /// The function activation being compiled (0: the program's own frame).
    /// A lambda's captured slots are offsets into the frame it was interned
    /// in; compiled in another function's body, they would read whatever
    /// that frame holds at the same offset.
    frame_id: usize,
    next_frame_id: usize,
    /// In a function that received lambdas, where each captured value of
    /// theirs arrived: (lambda, name) -> this frame's slot and type.
    capture_slots: HashMap<(usize, String), (u32, ValueType)>,
    lambda_bindings: Vec<HashMap<String, usize>>,
    /// Names bound to another name -- `val sub = substring` binds a builtin
    /// (or any function) as a value. There is no function value at run time
    /// here, so the binding is compile-time and `sub(...)` compiles as a call
    /// to what it names.
    alias_bindings: Vec<HashMap<String, String>>,
    /// Names bound to a *record of lambdas* -- the dictionary-passing shape
    /// `val Show_Int_dict = record { show: (x: Int) => ... }`. Like a lambda,
    /// such a record has no runtime representation here: `dict.show(x)`
    /// resolves the field to its lambda and compiles the body at the call.
    dict_bindings: Vec<HashMap<String, Vec<(String, usize)>>>,
    /// Generic record declarations, kept as text: `record GPoint<'x, 'y>` has
    /// no single layout, so an instantiation is interned when one is named --
    /// `#GPoint<Int, Int>` in a field's type, or a constructor whose arguments
    /// pin the parameters down.
    generic_records: Indexed<GenericRecord>,
    /// Generic enum declarations: the enum's name and its variants in
    /// declaration order, each with how many fields it carries. The order is
    /// the tag, so it has to be the declaration's.
    generic_enums: Indexed<(String, Vec<(String, usize)>)>,
    /// The enum that a constructor belongs to, its tag and how many fields it
    /// has. Of several with one name, the last declared.
    enum_variants: HashMap<String, (usize, usize, usize)>,
    /// Where the roots of the values without fields are kept, by their tag.
    shared_cases: Vec<(usize, Address<M>)>,
    /// Whether each enum has type parameters, i.e. whether its payloads vary
    /// per value rather than being fixed by the declaration.
    enum_is_generic: Vec<bool>,
    /// Each enum's type parameters, for instantiating an applied one.
    enum_type_params: Vec<Vec<String>>,
    /// Interned shapes for applied generic enums, keyed by the enum and its
    /// type arguments, so `Chain<Int>` is one shape however often it is named.
    applied_enum_shapes: HashMap<(usize, bool, Vec<String>), u32>,
    /// The same for generic records that lead back to themselves.
    applied_records: HashMap<(String, bool, Vec<String>), u32>,
    merging_records: Vec<(u32, u32)>,
    /// Frame slots that a `match` has already been compiled against. Widening
    /// one of those in place would be wrong -- the match decided which arms
    /// were reachable from the shape it saw -- so those assignments are still
    /// reported instead.
    matched_enum_slots: klassic_span::collections::HashSet<u32>,
    /// Payload annotations per enum, per variant, as written -- what a
    /// canonical shape is built from.
    enum_annotations: Vec<Vec<Vec<String>>>,
    /// The canonical shape of each enum that has one (no type parameters).
    canonical_enum_shapes: Vec<Option<u32>>,
    /// Interned shapes: the enum's index in `generic_enums`, and what each
    /// variant carries here. `Never` means "not known from this value", which
    /// is what a nullary constructor says about the other variants' payloads.
    enum_shapes: Indexed<EnumShape>,
    /// The pairs of enum shapes that `merge_types` is at work on, with the
    /// shape the result will be if one leads back to itself.
    merging: Vec<(u32, u32, Option<u32>)>,
    /// Deferred thread bodies on the legacy backend.
    queued_threads: Vec<(usize, Span)>,
    /// The calls that are statements of the program itself, which run exactly
    /// once and in order.
    statement_calls: Vec<Span>,
    spawned_threads: Vec<SpawnedThread>,
    /// Values assigned to a `mutable` binding later in the block it is
    /// declared in, collected before the block is compiled so the binding's
    /// slot can be typed for all of them; one map for each open block.
    pending_widenings: Vec<HashMap<String, Vec<Expr>>>,
    /// Names that a `val` binds to a string literal. Some builtins need the *text* of an
    /// argument at compile time -- `Dir#mkdirs` creates each parent directory,
    /// so it splits the path here -- and a literal put in a `val` first is the
    /// ordinary way to write one.
    literal_strings: Vec<HashMap<String, String>>,
    /// `val`-bound doubles whose value is known while compiling, which is the
    /// only kind this backend can print -- the same limit the x86-64 backend
    /// has, reached a different way. A `mutable` is never recorded: what it
    /// holds at a given point depends on the paths taken to get there.
    literal_doubles: Vec<HashMap<String, f64>>,
    next_local_offset: u32,
    /// The deepest `next_local_offset` reached in the function being emitted.
    /// Slots are handed back when an inlined lambda's parameters die, so the
    /// current offset is not the frame's size -- this is.
    max_local_offset: u32,
    /// Where the code of the latest `push_rooted` starts and ends, and the
    /// register it pushed.
    last_rooted_push: Option<(usize, usize, Reg)>,
    /// The same of the last `push_word`.
    last_push: Option<(usize, usize, Reg)>,
    /// Where the code that loaded a double from an array into x0 last starts
    /// and ends, with the registers of the storage and the index.
    last_double: Option<(usize, usize, Reg, Reg)>,
    has_threads: bool,
    /// What functions use of their surroundings, in a program with threads. A
    /// thread starts on a copy of the frame, so such a `mutable` is an object.
    used_by_functions: HashSet<String>,
    boxed_mutable_slots: HashSet<u32>,
    /// Slots of this function that hold the box of another one's variable.
    borrowed_slots: HashSet<u32>,
    /// Slots that hold a `mutable` itself rather than its box.
    mutable_slots: HashSet<u32>,
    /// Every name the program declares `mutable`.
    mutable_names: HashSet<String>,
    builtin_mutables: Vec<HashSet<String>>,
    /// The names that a function assigns without declaring them.
    assigned_by_functions: HashSet<String>,
    /// The `mutable` names to box because a function value captures them, and
    /// those found on the way that were not (see `generator_closures`).
    must_box: HashSet<String>,
    wants_box: HashSet<String>,
    closures: Indexed<ClosureDef>,
    fresh_names: usize,
    global_uses: Rc<GlobalUses>,
    /// Program bindings that some function reads or assigns.
    shared_globals: HashSet<String>,
}

struct SpawnedThread {
    entry: Label,
    lambda: usize,
    frame_bytes: u32,
    boxed_slots: HashSet<u32>,
    cell_slots: Vec<RootSlot>,
    /// Those of the function that started it, whose frame it copies.
    capture_slots: HashMap<(usize, String), (u32, ValueType)>,
    span: Span,
}

/// A reference the generator keeps for later, by number. It is in a RootCell if
/// the collector may run meanwhile, and plain otherwise.
#[derive(Clone, Copy, Debug)]
struct Root {
    number: u32,
    in_cell: bool,
}

/// Fields from this offset on are out of reach for a single load or store.
const FAR: u32 = 1 << 15;

/// What was put on the machine stack to become part of an object.
#[derive(Clone, Copy, Debug)]
enum Part {
    /// A root.
    Reference,
    /// A plain number.
    Scalar(ValueType),
}

/// A slot of the frame that is a root. It holds a pointer to the cell or the
/// reference itself.
#[derive(Clone, Copy, Debug)]
struct RootSlot {
    offset: u32,
    root: Root,
}

/// How many of `slots` have cells.
fn cells_among(slots: &[RootSlot]) -> usize {
    slots.iter().filter(|slot| slot.root.in_cell).count()
}

/// Whether time can pass in a statement itself.
fn does_something(statement: &Expr) -> bool {
    match statement {
        // Its statements are looked at.
        Expr::Block { .. } => false,
        Expr::VarDecl { .. } => true,
        other => !crate::is_top_level_declaration(other),
    }
}

impl<M: Machine> Emitter<M> {
    // A module may mention null solely in unreachable exports. Record
    // dependence on that program-wide fact only when codegen consulted it.
    fn null_checks(&mut self) -> bool {
        self.consulted_null = true;
        self.mentions_null
    }

    fn lookup(&self, name: &str) -> Option<(u32, ValueType)> {
        self.innermost(&self.scopes, name).copied()
    }

    /// Whether this condition is decided while compiling, and how. Narrow on
    /// purpose: it answers for the emptiness of a collection whose type says
    /// it has no elements, which is the shape a generic helper's base case is
    /// written in, and for whether a value is there that never is, such as
    /// what a map without entries answers.
    fn static_condition(
        &mut self,
        condition: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<bool> {
        let (callee, arguments) = match condition {
            Expr::Call {
                callee, arguments, ..
            } => (callee, arguments),
            Expr::Block { expressions, .. } if expressions.len() == 1 => {
                return self.static_condition(&expressions[0], locals, depth);
            }
            Expr::Unary {
                op: UnaryOp::Not,
                expr,
                ..
            } => {
                return self
                    .static_condition(expr, locals, depth)
                    .map(|holds| !holds);
            }
            Expr::Binary { lhs, op, rhs, .. } => {
                let settling = match op {
                    BinaryOp::LogicalAnd => false,
                    BinaryOp::LogicalOr => true,
                    BinaryOp::Equal | BinaryOp::NotEqual => {
                        let tested = match (lhs.as_ref(), rhs.as_ref()) {
                            (Expr::Null { .. }, tested) | (tested, Expr::Null { .. }) => tested,
                            _ => return None,
                        };
                        return self
                            .is_always_null(tested, locals, depth)
                            .then_some(*op == BinaryOp::Equal);
                    }
                    _ => return None,
                };
                let left = self.static_condition(lhs, locals, depth);
                if left == Some(settling) {
                    return left;
                }
                // The right side alone settles nothing: the left one runs.
                return left.and_then(|_| self.static_condition(rhs, locals, depth));
            }
            _ => return None,
        };
        let name = match callee.as_ref() {
            Expr::Identifier { name, .. } => name.as_str(),
            _ => return None,
        };
        let name = Self::canonical_builtin_name(name);
        if !matches!(
            name,
            "isEmpty" | "Set#isEmpty" | "Map#isEmpty" | "isEmptyString"
        ) {
            return None;
        }
        let argument = arguments.first()?;
        match self.static_type_under(argument, locals, depth + 1)? {
            ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => Some(true),
            _ => None,
        }
    }

    /// Whether `tested`, a name or a field of one, is null whatever happens.
    /// The type of a `mutable` says what it holds here, not in a function
    /// that assigns it.
    fn is_always_null(
        &mut self,
        tested: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> bool {
        let mut root = tested;
        while let Expr::FieldAccess { target, .. } = root {
            root = target;
        }
        let Expr::Identifier { name, .. } = root else {
            return false;
        };
        let kept = if locals.iter().any(|(local, _)| local == name) {
            !self.is_ever_assigned(name)
        } else {
            self.lookup(name).is_some_and(|(slot, _)| {
                !self.mutable_slots.contains(&slot) && !self.boxed_mutable_slots.contains(&slot)
            })
        };
        kept && self.static_type_under(tested, locals, depth + 1) == Some(ValueType::Null)
    }

    /// Whether nothing runs after `expr` in its block, as after an `if` that
    /// is known to `return`.
    fn never_passes(
        &mut self,
        expr: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> bool {
        match expr {
            Expr::Exit { .. } => true,
            Expr::VarDecl { value, .. } | Expr::Assign { value, .. } => {
                self.never_passes(value, locals, depth)
            }
            Expr::Block { expressions, .. } => expressions
                .iter()
                .any(|expression| self.never_passes(expression, locals, depth)),
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => match self.static_condition(condition, locals, depth) {
                Some(true) => self.never_passes(then_branch, locals, depth),
                Some(false) => else_branch
                    .as_ref()
                    .is_some_and(|branch| self.never_passes(branch, locals, depth)),
                None => false,
            },
            _ => false,
        }
    }

    /// Resolve a type annotation against scalars, list types, lowered
    /// enums, and declared records (`#Point` or `Point`).
    fn annotation_type(&mut self, text: &str, span: Span) -> Result<ValueType, Diagnostic> {
        let trimmed = text.trim();
        if let Some(inner) = klassic_types::nullable_annotation(trimmed) {
            let inner = self.annotation_type(inner, span)?;
            return nullable_elem(inner)
                .map(nullable)
                .ok_or_else(|| unsupported(span, "a nullable type of this kind"));
        }
        let bare = trimmed.trim_start_matches('#');
        if let Some(index) = bare.strip_prefix(RECORD_REFERENCE)
            && let Ok(index) = index.parse()
        {
            return Ok(ValueType::Record(index));
        }
        if let Some(index) = self
            .records
            .places(bare)
            .find(|place| !bare.is_empty() && self.records[*place].usable)
        {
            return Ok(ValueType::Record(index as u32));
        }
        // An enum this backend compiles itself, named by its declaration.
        if let Some(enum_index) = self.generic_enums.places(bare).next_back()
            && !self.enum_is_generic[enum_index]
            && let Some(shape) = self.canonical_enum_shape(enum_index, span)
        {
            return Ok(ValueType::Enum(shape));
        }
        // `Result<JsonStep, String>`: a generic enum applied to concrete types.
        if let Some((head, arguments)) = split_type_arguments(bare)
            && let Some(shape) = self.instantiate_generic_enum(head, &arguments, span)
        {
            return Ok(ValueType::Enum(shape));
        }
        // `List<X>` / `Set<X>` over anything nameable, not just the three
        // spellings written out below.
        if let Some((head, arguments)) = split_type_arguments(trimmed)
            && arguments.len() == 1
            && (head == "List" || head == "Set")
            && let Ok(inner) = self.annotation_type(&arguments[0], span)
            && let Some(elem) = list_elem_of(inner)
        {
            return Ok(if head == "List" {
                ValueType::List(elem)
            } else {
                ValueType::Set(elem)
            });
        }
        if let Some((head, arguments)) = split_type_arguments(trimmed)
            && head == "Map"
            && let [key, value] = arguments.as_slice()
            && let Ok(key) = self.annotation_type(key, span)
            && let Ok(value) = self.annotation_type(value, span)
            && let (Some(key), Some(value)) = (list_elem_of(key), list_elem_of(value))
        {
            return Ok(ValueType::Map(key, value));
        }
        // A structural record written as its fields: `{ year: Int; month: Int }`.
        // `std.time` returns one of these, and without this the whole module
        // is refused for a reason that reads as if the backend could not model
        // an `Int`.
        if let Some(fields) = split_structural_record_fields(trimmed) {
            let mut typed = Vec::with_capacity(fields.len());
            for (field, annotation) in fields {
                let resolved = self.annotation_type(&annotation, span)?;
                typed.push((field, resolved));
            }
            if let Some(index) = self
                .records
                .places("")
                .find(|place| self.records[*place].usable && self.records[*place].fields == typed)
            {
                return Ok(ValueType::Record(index as u32));
            }
            self.records.push(RecordInfo {
                declared: Vec::new(),
                name: String::new(),
                fields: typed,
                usable: true,
            });
            return Ok(ValueType::Record((self.records.len() - 1) as u32));
        }
        // `#GPoint<Int, Int>`: a generic record named with its arguments. The
        // parameters are substituted into the field types and the result is
        // interned under the same name, so two mentions of the same
        // instantiation are the same type.
        if let Some((head, arguments)) = split_type_arguments(bare) {
            return self.instantiate_generic_record(head, &arguments, span);
        }
        match trimmed {
            "Int" => Ok(ValueType::Int),
            "Double" => Ok(ValueType::Double),
            "Bool" | "Boolean" => Ok(ValueType::Bool),
            "String" => Ok(ValueType::Str),
            "List<Int>" => Ok(ValueType::List(ListElem::Int)),
            "List<Bool>" => Ok(ValueType::List(ListElem::Bool)),
            "List<String>" => Ok(ValueType::List(ListElem::Str)),
            "Set<Int>" => Ok(ValueType::Set(ListElem::Int)),
            "Set<Bool>" => Ok(ValueType::Set(ListElem::Bool)),
            "Set<String>" => Ok(ValueType::Set(ListElem::Str)),
            "Unit" => Ok(ValueType::Unit),
            other if let Some(packed) = Packed::named(other) => Ok(ValueType::Packed(packed)),
            other => match self.open_annotations {
                true => self.open_functions_type(other, span),
                false => None,
            }
            .ok_or_else(|| unsupported(span, &format!("type annotation `{other}`"))),
        }
    }

    /// The type `text` names for what changes while the program runs. A
    /// function in it can be any function of its type: which lambdas end up
    /// there is not known where the first one is put in or called.
    fn held_type(&mut self, text: &str, span: Span) -> Option<ValueType> {
        let outer = std::mem::replace(&mut self.open_annotations, true);
        let ty = self.annotation_type(text, span);
        self.open_annotations = outer;
        ty.ok()
    }

    /// Intern a structural record shape, reusing an existing entry so
    /// equal shapes share one `ValueType::Record` index.
    /// Intern the instantiation of a generic record for these type arguments,
    /// answering with its type. Interned by name *and* field types, so the
    /// same instantiation named twice is one record.
    fn instantiate_generic_record(
        &mut self,
        name: &str,
        arguments: &[String],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let Some(GenericRecord { params, fields, .. }) = self
            .generic_records
            .with(name)
            .find(|record| record.params.len() == arguments.len())
            .cloned()
        else {
            return Err(unsupported(span, &format!("record `{name}`")));
        };
        let arguments = &self.arguments_as_kept(name, arguments);
        // One that leads back to itself, as a node with a next one does, is
        // recorded before its fields are: they find it there.
        let written = arguments
            .iter()
            .map(|text| text.replace(['#', ' '], ""))
            .collect();
        let open = self.open_annotations && arguments.iter().any(|text| text.contains("=>"));
        let key = (name.to_string(), open, written);
        let reserved = if self.is_recursive_record(name) {
            if let Some(index) = self.applied_records.get(&key) {
                return Ok(ValueType::Record(*index));
            }
            self.records.push(RecordInfo {
                declared: Vec::new(),
                name: name.to_string(),
                fields: Vec::new(),
                usable: false,
            });
            let index = self.records.len() - 1;
            self.applied_records.insert(key.clone(), index as u32);
            Some(index)
        } else {
            None
        };
        let mut typed = Vec::with_capacity(fields.len());
        for (field, annotation) in &fields {
            let text = substitute_type_params(annotation.trim(), &params, arguments);
            match self.annotation_type(&text, span) {
                Ok(ty) => typed.push((field.clone(), ty)),
                Err(error) => {
                    self.applied_records.remove(&key);
                    return Err(error);
                }
            }
        }
        if let Some(index) = reserved {
            self.records[index].fields = typed;
            self.records[index].usable = true;
            return Ok(ValueType::Record(index as u32));
        }
        Ok(self.intern_record_instance(name, typed))
    }

    fn intern_record_instance(&mut self, name: &str, typed: Vec<(String, ValueType)>) -> ValueType {
        if let Some(index) = self
            .records
            .places(name)
            .find(|place| self.records[*place].usable && self.records[*place].fields == typed)
        {
            return ValueType::Record(index as u32);
        }
        self.records.push(RecordInfo {
            declared: Vec::new(),
            name: name.to_string(),
            fields: typed,
            usable: true,
        });
        ValueType::Record((self.records.len() - 1) as u32)
    }

    /// The arguments of the type `name`, where only those that end up as the
    /// elements of an array in a record say how an array keeps a number.
    fn arguments_as_kept(&self, name: &str, arguments: &[String]) -> Vec<String> {
        let outside = |(at, argument): (usize, &String)| match Packed::named(argument) {
            Some(packed) if !self.packs(name, at, &mut Vec::new()) => packed.outside().to_owned(),
            _ => argument.clone(),
        };
        arguments.iter().enumerate().map(outside).collect()
    }

    /// Whether a record `name` has an array of what its type parameter `at`
    /// stands for.
    fn packs(&self, name: &str, at: usize, met: &mut Vec<(String, usize)>) -> bool {
        if name == "Array" {
            return true;
        }
        let place = (name.to_owned(), at);
        if met.contains(&place) {
            return false;
        }
        met.push(place);
        let Some(record) = self.generic_records.with(name).next() else {
            return false;
        };
        let Some(param) = record.params.get(at) else {
            return false;
        };
        record.fields.iter().any(|(_, annotation)| {
            let is_part = |ch: char| ch.is_alphanumeric() || ch == '_' || ch == '\'';
            annotation.match_indices(param.as_str()).any(|(start, _)| {
                !annotation[..start].ends_with(is_part)
                    && !annotation[start + param.len()..].starts_with(is_part)
                    && klassic_types::numeric::holder(&annotation[..start])
                        .is_some_and(|(holder, position)| self.packs(holder, position, met))
            })
        })
    }

    /// Whether a value of the generic record `name` can have another one inside.
    fn is_recursive_record(&self, name: &str) -> bool {
        let mut reached = HashSet::default();
        let mut open = vec![name.to_string()];
        while let Some(next) = open.pop() {
            let records = self.generic_records.iter();
            let of_record = records
                .filter(|record| record.name == next)
                .flat_map(|record| record.fields.iter().map(|(_, annotation)| annotation));
            let enums = self.generic_enums.iter().zip(&self.enum_annotations);
            let of_enum = enums
                .filter(|((declared, _), _)| *declared == next)
                .flat_map(|(_, annotations)| annotations.iter().flatten());
            for annotation in of_record.chain(of_enum) {
                let words = annotation.split(|c: char| !c.is_alphanumeric() && c != '_');
                for word in words.filter(|word| word.starts_with(char::is_uppercase)) {
                    if word == name {
                        return true;
                    }
                    if reached.insert(word.to_string()) {
                        open.push(word.to_string());
                    }
                }
            }
        }
        false
    }

    /// The canonical shape of an enum with no type parameters, whose payloads
    /// come from its declaration rather than from each value.
    ///
    /// A recursive enum needs this: `JArr(items: List<Json>)` describes itself,
    /// so shapes taken per value would grow one level deeper on every merge and
    /// never settle. With no type parameters there is nothing to vary anyway --
    /// the declaration says everything -- so the shape is allocated first,
    /// empty, and then filled in, which lets a payload name the enum it is
    /// part of.
    fn canonical_enum_shape(&mut self, enum_index: usize, span: Span) -> Option<u32> {
        if let Some(shape) = self.canonical_enum_shapes[enum_index] {
            return Some(shape);
        }
        let variants = self.generic_enums[enum_index].1.clone();
        let empty: Vec<Vec<ValueType>> = variants.iter().map(|_| Vec::new()).collect();
        self.enum_shapes.push((enum_index, empty));
        let shape = (self.enum_shapes.len() - 1) as u32;
        self.canonical_enum_shapes[enum_index] = Some(shape);
        let annotations = self.enum_annotations[enum_index].clone();
        let mut payloads = Vec::with_capacity(variants.len());
        for fields in &annotations {
            let mut typed = Vec::with_capacity(fields.len());
            for annotation in fields {
                match self.held_type(annotation, span) {
                    Some(ty) => typed.push(ty),
                    None => {
                        // A payload this backend cannot name: leave the shape
                        // unfilled and let the constructor report it.
                        self.canonical_enum_shapes[enum_index] = None;
                        return None;
                    }
                }
            }
            payloads.push(typed);
        }
        self.enum_shapes[shape as usize].1 = payloads;
        Some(shape)
    }

    /// The shape of a generic enum named with its arguments -- `Result<JsonStep,
    /// String>`. Applied to concrete types the declaration says everything, so
    /// the shape is built once from it rather than accumulated per value, which
    /// is what lets an annotated function's return type be complete instead of
    /// as much as the first constructor happened to reveal.
    fn instantiate_generic_enum(
        &mut self,
        name: &str,
        arguments: &[String],
        span: Span,
    ) -> Option<u32> {
        let enum_index = self.generic_enums.places(name).next_back()?;
        if !self.enum_is_generic[enum_index] {
            return None;
        }
        let params = self.enum_type_params[enum_index].clone();
        if params.len() != arguments.len() {
            return None;
        }
        let arguments = &match self.is_array_enum(enum_index) {
            true => arguments.to_vec(),
            false => self.arguments_as_kept(name, arguments),
        };
        // An array changes in place, whoever asks for it. Without a function
        // in it there is one instantiation: two that name themselves could
        // not be told to be the same. Nor is there an end to the lambdas in a
        // lazy list, `Cons(head: a, tail: () => Stream<a>)`, each of which
        // captures the one before it.
        let declares_function = |fields: &Vec<String>| fields.iter().any(|f| f.contains("=>"));
        let open = self.is_array_enum(enum_index)
            || self.enum_annotations[enum_index]
                .iter()
                .any(declares_function)
            || (self.open_annotations && arguments.iter().any(|text| text.contains("=>")));
        // `#P` and `P` are one type.
        let written = arguments
            .iter()
            .map(|text| text.replace(['#', ' '], ""))
            .collect();
        let key = (enum_index, open, written);
        if let Some(shape) = self.applied_enum_shapes.get(&key) {
            return Some(*shape);
        }
        let outer = std::mem::replace(&mut self.open_annotations, open);
        let shape = self.new_enum_instance(key, &params, arguments, span);
        self.open_annotations = outer;
        shape
    }

    fn new_enum_instance(
        &mut self,
        key: (usize, bool, Vec<String>),
        params: &[String],
        arguments: &[String],
        span: Span,
    ) -> Option<u32> {
        let enum_index = key.0;
        // Allocated empty and recorded first, so a payload that names this
        // very instantiation -- `Cons(head: 'a, tail: Chain<'a>)` -- finds it
        // instead of recursing forever.
        let variants = self.generic_enums[enum_index].1.len();
        self.enum_shapes
            .push((enum_index, vec![Vec::new(); variants]));
        let shape = (self.enum_shapes.len() - 1) as u32;
        self.applied_enum_shapes.insert(key.clone(), shape);
        let annotations = self.enum_annotations[enum_index].clone();
        let mut payloads = Vec::with_capacity(annotations.len());
        for fields in &annotations {
            let mut typed = Vec::with_capacity(fields.len());
            for annotation in fields {
                // Substitute the arguments into the annotation, so both `a`
                // and `Chain<a>` resolve. Whole identifiers only: a plain
                // `replace` would rewrite the `a` inside `Char`.
                let text = match self.is_array_enum(enum_index) {
                    true => arguments[0].clone(),
                    false => substitute_type_params(annotation.trim(), params, arguments),
                };
                match self.annotation_type(&text, span) {
                    // A payload that is a lowered enum is stored as the bare
                    // pointer it is. Which enum it is only matters where the
                    // value is printed, and letting the distinction into a
                    // shape would make `Ok(step)` built from an argument and
                    // `Ok(step)` built from an annotation two different
                    // shapes of the same instantiation.
                    Ok(ty) => typed.push(ty),
                    Err(_) => {
                        self.applied_enum_shapes.remove(&key);
                        return None;
                    }
                }
            }
            payloads.push(typed);
        }
        self.enum_shapes[shape as usize].1 = payloads;
        Some(shape)
    }

    /// The enum and variant a constructor name belongs to, with the variant's
    /// tag and how many fields it carries.
    /// A later declaration shadows an earlier one with the same variant name
    /// (the user's `enum Maybe { case Some(..) }` over the prelude's
    /// `Option`), so the search runs from the last declaration back.
    fn enum_variant(&self, name: &str) -> Option<(usize, usize, usize)> {
        self.enum_variants.get(name).copied()
    }

    /// The names of the cases without fields that have this tag in some enum.
    fn fieldless_cases(&self, tag: usize) -> HashSet<String> {
        let cases = self.generic_enums.iter().map(|(_, cases)| cases.get(tag));
        let fieldless = cases.flatten().filter(|(_, fields)| *fields == 0);
        fieldless.map(|(name, _)| name.clone()).collect()
    }

    /// The annotation text for a type, for the cases that have a name. Used to
    /// turn a constructor's argument types back into the enum's type arguments.
    fn annotation_of(&mut self, ty: ValueType, span: Span) -> Option<String> {
        Some(match ty {
            ValueType::Int => "Int".to_string(),
            ValueType::Double => "Double".to_string(),
            ValueType::Packed(packed) => {
                format!("{}{packed:?}", klassic_types::numeric::PACKED)
            }
            ValueType::Bool => "Boolean".to_string(),
            ValueType::Str => "String".to_string(),
            ValueType::List(elem) => {
                format!("List<{}>", self.annotation_of(elem_value_type(elem), span)?)
            }
            ValueType::Set(elem) => {
                format!("Set<{}>", self.annotation_of(elem_value_type(elem), span)?)
            }
            ValueType::Record(index) => {
                let record = self.records.get(index as usize)?;
                if record.name.is_empty() {
                    return None;
                }
                let name = record.name.clone();
                if !self.generic_records.has(&name) {
                    return Some(name);
                }
                // `Pair<Int, String>` and `Pair<Int, Int>` share a name.
                self.applied_record_name(index, span)
                    .unwrap_or_else(|| format!("{RECORD_REFERENCE}{index}"))
            }
            ValueType::Map(key, value) => format!(
                "Map<{}, {}>",
                self.annotation_of(elem_value_type(key), span)?,
                self.annotation_of(elem_value_type(value), span)?
            ),
            ValueType::Enum(shape) => {
                let (enum_index, payloads) = self.enum_shapes.get(shape as usize)?.clone();
                let name = self.generic_enums.get(enum_index)?.0.clone();
                if !self.enum_is_generic[enum_index] {
                    return Some(name);
                }
                let annotations = self.enum_annotations[enum_index].clone();
                let mut arguments = Vec::new();
                for param in self.enum_type_params[enum_index].clone() {
                    let payload = annotations.iter().flatten().zip(payloads.iter().flatten());
                    let known = payload
                        .filter(|(annotation, _)| annotation.trim() == param)
                        .map(|(_, ty)| *ty)
                        .find(|ty| *ty != ValueType::Never)?;
                    arguments.push(self.annotation_of(known, span)?);
                }
                format!("{name}<{}>", arguments.join(", "))
            }
            _ => return None,
        })
    }

    /// The type of a generic record built from values of these types.
    fn constructed_record(
        &mut self,
        name: &str,
        fields: Vec<(String, ValueType)>,
        span: Span,
    ) -> u32 {
        if let Some(index) = self.record_of_functions(name, &fields, span) {
            return index;
        }
        let known = self
            .records
            .places(name)
            .find(|place| self.records[*place].usable && self.records[*place].fields == fields);
        let index = known.unwrap_or_else(|| {
            self.records.push(RecordInfo {
                declared: Vec::new(),
                name: name.to_string(),
                fields,
                usable: true,
            });
            self.records.len() - 1
        }) as u32;
        // A chain would have a type of its own for each length.
        if self.is_recursive_record(name)
            && let Some(text) = self.applied_record_name(index, span)
            && let Ok(ValueType::Record(named)) = self.annotation_type(&text, span)
        {
            return named;
        }
        index
    }

    /// A generic record named with its arguments, if its fields say them and
    /// the name stands for a type that takes in every such value.
    fn applied_record_name(&mut self, index: u32, span: Span) -> Option<String> {
        let RecordInfo { name, fields, .. } = self.records[index as usize].clone();
        let declaration = self.generic_records.with(&name).next()?.clone();
        let mut arguments = Vec::with_capacity(declaration.params.len());
        for param in &declaration.params {
            let given = declaration.fields.iter().zip(&fields);
            let argument = given
                .filter_map(|((_, annotation), (_, ty))| {
                    let annotation = annotation.trim();
                    if annotation == param {
                        return Some(*ty);
                    }
                    if let Some(("Array", [element])) = split_type_arguments(annotation)
                        .as_ref()
                        .map(|(head, arguments)| (*head, arguments.as_slice()))
                        && element.trim() == param
                    {
                        return self.stored_element(*ty);
                    }
                    match (klassic_types::nullable_annotation(annotation), ty) {
                        (Some(inner), ValueType::Nullable(elem)) if inner.trim() == param => {
                            Some(elem_value_type(*elem))
                        }
                        _ => None,
                    }
                })
                .next()?;
            arguments.push(self.annotation_of(argument, span)?);
        }
        let text = format!("{name}<{}>", arguments.join(", "));
        let actual = ValueType::Record(index);
        let named = self.annotation_type(&text, span).ok()?;
        self.merge_types(actual, named)
            .is_some_and(|merged| self.says_the_same(merged, named, &mut Vec::new()))
            .then_some(text)
    }

    /// The canonical shape for a *generic* enum whose type arguments this
    /// constructor pins down: `Cons(1, rest)` on `Chain<'a>` says `'a` is Int,
    /// so the value has the shape of `Chain<Int>`.
    ///
    /// Without this, a self-referential constructor's shape describes one more
    /// level on every use -- `Cons(Int, <shape of the tail>)` -- and a loop
    /// that rebuilds the value never settles on a type.
    fn canonical_applied_enum_shape(
        &mut self,
        enum_index: usize,
        tag: usize,
        payload: &[ValueType],
        span: Span,
    ) -> Option<u32> {
        let params = self.enum_type_params.get(enum_index)?.clone();
        if params.is_empty() {
            return None;
        }
        let annotations = self.enum_annotations.get(enum_index)?.get(tag)?.clone();
        if annotations.len() != payload.len() {
            return None;
        }
        let mut arguments: Vec<Option<String>> = vec![None; params.len()];
        for (annotation, ty) in annotations.iter().zip(payload.iter()) {
            // Only a payload that *is* a parameter says what that parameter is.
            if let Some(at) = params.iter().position(|param| param == annotation.trim()) {
                let named = self.annotation_of(*ty, span)?;
                match &arguments[at] {
                    Some(existing) if *existing != named => return None,
                    _ => arguments[at] = Some(named),
                }
            }
        }
        let mut arguments: Vec<String> = arguments.into_iter().collect::<Option<Vec<_>>>()?;
        let name = self.generic_enums[enum_index].0.clone();
        let takes_payload = |emitter: &mut Self, arguments: &[String]| {
            let shape = emitter.instantiate_generic_enum(&name, arguments, span)?;
            let kept = emitter.enum_shapes[shape as usize].1[tag].clone();
            let hides = kept
                .iter()
                .zip(payload)
                .any(|(kept, given)| emitter.hides_null(*kept, *given, 0));
            (!hides).then_some(shape)
        };
        // `Several([1, null], 3)`: the 3 alone would make the null a number.
        takes_payload(self, &arguments).or_else(|| {
            for argument in &mut arguments {
                if klassic_types::nullable_annotation(argument).is_none() {
                    argument.push('?');
                }
            }
            takes_payload(self, &arguments)
        })
    }

    /// Whether a value of type `given` can have a null where one of type `kept`
    /// has none, or keeps something in another way.
    fn hides_null(&self, kept: ValueType, given: ValueType, depth: u32) -> bool {
        if !is_kept_alike(kept, given) || may_be_null(given) && !may_be_null(kept) {
            return true;
        }
        let elements =
            |kept, given| self.hides_null(elem_value_type(kept), elem_value_type(given), depth + 1);
        match (without_null(kept), without_null(given)) {
            _ if depth > 8 => false,
            (ValueType::List(kept), ValueType::List(given))
            | (ValueType::Set(kept), ValueType::Set(given)) => elements(kept, given),
            (ValueType::Map(key, kept), ValueType::Map(given_key, given)) => {
                elements(key, given_key) || elements(kept, given)
            }
            (ValueType::Record(kept), ValueType::Record(given)) if kept != given => {
                let kept = &self.records[kept as usize].fields;
                let given = &self.records[given as usize].fields;
                kept.iter()
                    .zip(given)
                    .any(|((_, kept), (_, given))| self.hides_null(*kept, *given, depth + 1))
            }
            (ValueType::Enum(kept), ValueType::Enum(given)) if kept != given => {
                let kept = self.enum_shapes[kept as usize].1.iter().flatten();
                let given = self.enum_shapes[given as usize].1.iter().flatten();
                kept.zip(given)
                    .any(|(kept, given)| self.hides_null(*kept, *given, depth + 1))
            }
            _ => false,
        }
    }

    /// Intern the shape of an enum whose `tag` variant carries `payload` and
    /// whose other variants are not described by this value.
    fn intern_enum_shape(&mut self, enum_index: usize, tag: usize, payload: Vec<ValueType>) -> u32 {
        let variants = self.generic_enums[enum_index].1.len();
        let mut shape: Vec<Vec<ValueType>> = (0..variants)
            .map(|which| {
                if which == tag {
                    payload.clone()
                } else {
                    vec![ValueType::Never; self.generic_enums[enum_index].1[which].1]
                }
            })
            .collect();
        shape.shrink_to_fit();
        self.intern_shape(enum_index, shape)
    }

    fn intern_shape(&mut self, enum_index: usize, shape: Vec<Vec<ValueType>>) -> u32 {
        let mut known = self.enum_shapes.places(&enum_index);
        if let Some(index) = known.find(|place| self.enum_shapes[*place].1 == shape) {
            return index as u32;
        }
        self.enum_shapes.push((enum_index, shape));
        (self.enum_shapes.len() - 1) as u32
    }

    /// Build a generic enum's value: `[tag][field...]`, every slot a pointer so
    /// the collector traces it like any other record.
    fn emit_enum_value(
        &mut self,
        enum_index: usize,
        tag: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let mut payload = Vec::with_capacity(arguments.len());
        let mut parts = Vec::with_capacity(arguments.len());
        let annotations = self.enum_annotations[enum_index][tag].clone();
        for (argument, annotation) in arguments.iter().zip(&annotations) {
            let given = self.expression(argument)?;
            let ty = kept_in_field(given, annotation);
            if ty != given {
                self.emit_box_nullable(given);
            }
            parts.push(self.push_part(ty));
            payload.push(ty);
        }
        let shared = self.shared_cases.iter().find(|(of, _)| *of == tag);
        if arguments.is_empty()
            && let Some(&(_, cell)) = shared
        {
            self.load_cell_address(Reg::X0, cell);
            self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
            self.emit_root_load();
        } else {
            self.emit_enum_object(tag, &parts);
        }
        // An enum with no type parameters has one shape for every value, taken
        // from its declaration. A generic one whose arguments this constructor
        // pins down has one too, which is what keeps a self-referential one
        // from describing one more level on every use.
        let declared = if self.enum_is_generic[enum_index] {
            self.canonical_applied_enum_shape(enum_index, tag, &payload, span)
        } else {
            self.canonical_enum_shape(enum_index, span)
        };
        let Some(shape) = declared else {
            let shape = self.intern_enum_shape(enum_index, tag, payload);
            return Ok(ValueType::Enum(shape));
        };
        // A function that goes into a payload becomes one of those a call of
        // the payload can reach.
        let declared = self.enum_shapes[shape as usize].1[tag].clone();
        for (given, declared) in payload.into_iter().zip(declared) {
            self.merge_types(given, declared);
        }
        Ok(ValueType::Enum(shape))
    }

    /// Build the object of a case, whose fields are on the machine stack: the
    /// tag, a plain number, and then the fields. That is a shape whose first
    /// word the collector does not follow.
    fn emit_enum_object(&mut self, tag: usize, fields: &[Part]) {
        self.emit_gc_alloc_object(fields.len() + 1, crate::gc_shape::BuiltinShape::PointerList);
        self.emit_fill_object(8, fields);
        self.asm.mov_imm64(Reg::X1, tag as u64);
        self.asm.str_imm(Reg::X1, Reg::X0, 0);
    }

    /// Make the values of the cases without fields that `program` mentions, one
    /// for each tag, rooted in the frame of the program, which stays to its end.
    /// They are the same in every enum, and nothing changes them.
    ///
    /// A program with threads makes a new one each time: a root cell belongs to
    /// one thread.
    fn emit_shared_cases(&mut self, program: &Expr) {
        if self.gc_gen.is_none() || self.has_threads {
            return;
        }
        for tag in 0..crate::machine::SHARED_CASES {
            let names = self.fieldless_cases(tag);
            if !crate::expr_references_any_name(program, &names) {
                continue;
            }
            self.emit_enum_object(tag, &[]);
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
            // It is read through the cell itself.
            self.keep_slot_in_cell(slot);
            let cell = self.asm.reserve_cells(1);
            self.asm.load_local(Reg::X0, slot);
            self.load_cell_address(Reg::X1, cell);
            self.asm.str_imm(Reg::X0, Reg::X1, 0);
            self.shared_cases.push((tag, cell));
        }
    }

    /// `f(a)(b)(c)` where `f` is a def whose body is `(b) => (c) => ...`.
    ///
    /// The curried levels are parameters like any other, so the whole chain is
    /// compiled as one call taking all of them. That is what lets such a def
    /// *recurse*: inlining the lambdas one level at a time would have to unroll
    /// the recursion, and how many times is a run-time answer.
    ///
    /// Answers `None` when the shape does not fit, so the ordinary paths run.
    fn curried_generic_call(
        &mut self,
        callee: &Expr,
        arguments: &[Expr],
        span: Span,
    ) -> Option<Result<ValueType, Diagnostic>> {
        let mut spine: Vec<&[Expr]> = vec![arguments];
        let mut head = callee;
        while let Expr::Call {
            callee, arguments, ..
        } = head
        {
            spine.push(arguments);
            head = callee;
        }
        if spine.len() < 2 {
            return None;
        }
        spine.reverse();
        let Expr::Identifier { name, .. } = head else {
            return None;
        };
        let generic = self
            .generic_functions
            .places(name)
            .rev()
            .find(|place| self.generic_functions[*place].params.len() == spine[0].len())?;
        // Peel one lambda per applied level, collecting their parameters.
        let mut params = self.generic_functions[generic].params.clone();
        let mut body = self.generic_functions[generic].body.clone();
        for group in &spine[1..] {
            let Expr::Lambda {
                params: level,
                body: inner,
                ..
            } = peel_block(&body)
            else {
                return None;
            };
            if level.len() != group.len() {
                return None;
            }
            params.extend(level.iter().cloned());
            body = Rc::new((**inner).clone());
        }
        let flattened: Vec<Expr> = spine
            .iter()
            .flat_map(|group| group.iter().cloned())
            .collect();
        let curried = format!("{name}#curried{}", params.len());
        let index = match self
            .generic_functions
            .places(&curried)
            .find(|place| self.generic_functions[*place].params.len() == params.len())
        {
            Some(index) => index,
            None => {
                let annotations = vec![None; params.len()];
                self.generic_functions.push(GenericFunction {
                    name: curried,
                    params,
                    body,
                    declared_return: None,
                    param_annotations: annotations,
                    return_annotation: None,
                });
                self.generic_functions.len() - 1
            }
        };
        Some(self.emit_generic_function_call(index, &flattened, span))
    }

    /// Note, for every `mutable` declared in this block, what is assigned to
    /// it later on, so its slot can be typed for all of them.
    fn collect_block_widenings(&mut self, expressions: &[Expr]) {
        let mut widenings = HashMap::default();
        for (position, expression) in expressions.iter().enumerate() {
            let Expr::VarDecl {
                name,
                mutable: true,
                ..
            } = expression
            else {
                continue;
            };
            let mut assigned = Vec::new();
            collect_block_assignments(
                &expressions[position + 1..],
                name,
                &mut Vec::new(),
                &mut assigned,
            );
            widenings.insert(name.clone(), assigned);
        }
        self.pending_widenings.push(widenings);
    }

    /// The type a `mutable` binding's slot needs: its initial type merged with
    /// every type assigned to it later in the statement being compiled.
    ///
    /// Only widening merges apply -- two shapes of one enum, an empty list and
    /// a list -- so a genuine type change is still reported at the assignment.
    fn widened_mutable_type(&mut self, name: &str, initial: ValueType) -> ValueType {
        let assigned = self
            .pending_widenings
            .last()
            .and_then(|widenings| widenings.get(name))
            .cloned()
            .unwrap_or_default();
        if assigned.is_empty() {
            return initial;
        }
        self.settled_type(name, initial, &assigned, &mut Vec::new(), 0)
    }

    /// `initial` merged with the type the binding was declared with. A function
    /// that assigns the binding is compiled apart from what reads it, so the
    /// declaration has to say what an empty initial value leaves open.
    fn declared_mutable_type(
        &mut self,
        annotation: &klassic_syntax::TypeAnnotation,
        initial: ValueType,
    ) -> ValueType {
        self.held_type(&annotation.text, annotation.span)
            .and_then(|declared| self.merge_types(initial, declared))
            .unwrap_or(initial)
    }

    /// `initial` merged with the types of the values `assigned` to `name`.
    ///
    /// What is assigned usually mentions the name -- `c = Cons(v, c)` -- so it
    /// is bound to the type so far and the whole thing settles by repetition.
    fn settled_type(
        &mut self,
        name: &str,
        initial: ValueType,
        assigned: &[Expr],
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> ValueType {
        let mut widened = initial;
        for _ in 0..4 {
            let mut grew = false;
            for value in assigned {
                locals.push((name.to_string(), widened));
                let ty = self.static_type_under(value, locals, depth);
                locals.pop();
                let Some(ty) = ty else {
                    continue;
                };
                let Some(merged) = self.merge_types(widened, ty) else {
                    return initial;
                };
                if merged != widened {
                    widened = merged;
                    grew = true;
                }
            }
            if !grew {
                break;
            }
        }
        widened
    }

    /// Whether two types are the same, comparing enum shapes by what they say
    /// rather than by which entry they are.
    ///
    /// One shape can be interned more than once -- an annotation names an
    /// instantiation, a constructor builds one, a merge produces one -- and
    /// two entries with identical contents describe the same values, so an
    /// index comparison would reject a value that fits perfectly.
    /// Whether a value of type `actual` can go where `expected` is: the same
    /// representation, and nothing the wider type does not describe.
    fn fits(&mut self, actual: ValueType, expected: ValueType) -> bool {
        if let (ValueType::Nullable(actual), ValueType::Nullable(expected)) = (actual, expected) {
            return actual == expected
                || self.fits(elem_value_type(actual), elem_value_type(expected));
        }
        // Nothing gets there from what ends the program.
        actual == ValueType::Never
            || assignable(actual, expected)
            || (!matches!(expected, ValueType::Nullable(_))
                && is_kept_alike(actual, expected)
                && self.merge_types(actual, expected).is_some_and(|merged| {
                    self.same_shape(merged, expected) || self.same_payloads(merged, expected, 0)
                }))
    }

    /// Whether two enum shapes differ only in payloads that one of them says
    /// may be null: `Some(Map#get(m, k))` where an `Option<Int>` belongs. A
    /// payload is a reference either way, and reading a scalar one checks it.
    fn same_payloads(&self, actual: ValueType, expected: ValueType, depth: u32) -> bool {
        match (actual, expected) {
            (ValueType::Enum(actual), ValueType::Enum(expected)) if depth < 8 => {
                let (actual_enum, actual) = &self.enum_shapes[actual as usize];
                let (expected_enum, expected) = &self.enum_shapes[expected as usize];
                actual_enum == expected_enum
                    && !self.is_array_enum(*actual_enum)
                    && actual.iter().zip(expected).all(|(actual, expected)| {
                        actual.len() == expected.len()
                            && actual.iter().zip(expected).all(|(actual, expected)| {
                                self.same_payloads(*actual, *expected, depth + 1)
                            })
                    })
            }
            // So is what a record or a collection holds.
            (ValueType::Record(actual), ValueType::Record(expected)) if depth < 8 => {
                let actual = &self.records[actual as usize];
                let expected = &self.records[expected as usize];
                actual.name == expected.name
                    && actual.usable == expected.usable
                    && actual.fields.len() == expected.fields.len()
                    && actual.fields.iter().zip(&expected.fields).all(
                        |((actual_name, actual), (expected_name, expected))| {
                            actual_name == expected_name
                                && self.same_payloads(*actual, *expected, depth + 1)
                        },
                    )
            }
            (ValueType::List(actual), ValueType::List(expected))
            | (ValueType::Set(actual), ValueType::Set(expected)) => self.same_payloads(
                elem_value_type(actual),
                elem_value_type(expected),
                depth + 1,
            ),
            (ValueType::Map(actual_key, actual), ValueType::Map(expected_key, expected)) => {
                actual_key == expected_key
                    && self.same_payloads(
                        elem_value_type(actual),
                        elem_value_type(expected),
                        depth + 1,
                    )
            }
            (ValueType::Nullable(elem), expected) => {
                actual == expected
                    || (elem_value_type(elem) == expected && !is_collection(expected))
            }
            _ => self.same_shape(actual, expected),
        }
    }

    /// Turn the record in x0 into one with just the fields of `expected`, when
    /// it has those and others. Records do not change, so a copy will do.
    fn narrow_record(&mut self, actual: ValueType, expected: ValueType) -> ValueType {
        let (ValueType::Record(from), ValueType::Record(to)) = (actual, expected) else {
            return actual;
        };
        if from == to {
            return actual;
        }
        let from = self.records[from as usize].fields.clone();
        let to = self.records[to as usize].fields.clone();
        let mut positions = Vec::with_capacity(to.len());
        for (name, wanted) in &to {
            let Some(position) = from.iter().position(|(known, _)| known == name) else {
                return actual;
            };
            if !self.fits(from[position].1, *wanted) {
                return actual;
            }
            positions.push(position);
        }
        let mark = self.open_temp_roots();
        let record = self.reserve_locals(8);
        self.store_slot(Reg::X0, record);
        self.emit_root_frame_slot(record);
        for position in positions {
            self.load_slot(Reg::X0, record);
            self.emit_gc_load_ptr(Reg::X0, 8 * position as u32);
            self.push_rooted(Reg::X0);
        }
        self.emit_record_object(to.len());
        self.close_temp_roots(mark);
        expected
    }

    fn same_shape(&self, left: ValueType, right: ValueType) -> bool {
        match (left, right) {
            (ValueType::Enum(_), ValueType::Enum(_)) => {
                self.says_the_same(left, right, &mut Vec::new())
            }
            (ValueType::Record(left_index), ValueType::Record(right_index)) => {
                self.says_the_same(left, right, &mut Vec::new())
                    || self.records[left_index as usize].fields
                        == self.records[right_index as usize].fields
            }
            (left, right) => left == right,
        }
    }

    /// Whether two types say the same about every value inside. The shape of an
    /// enum like `Tree<a>` leads back to itself, so two of them are the same
    /// unless a difference turns up: `known` has the pairs being compared.
    fn says_the_same(
        &self,
        left: ValueType,
        right: ValueType,
        known: &mut Vec<(ValueType, ValueType)>,
    ) -> bool {
        if left == right || known.contains(&(left, right)) {
            return true;
        }
        match (left, right) {
            (ValueType::Enum(left_shape), ValueType::Enum(right_shape)) => {
                let (left_enum, left_payloads) = &self.enum_shapes[left_shape as usize];
                let (right_enum, right_payloads) = &self.enum_shapes[right_shape as usize];
                known.push((left, right));
                left_enum == right_enum
                    && left_payloads.len() == right_payloads.len()
                    && left_payloads
                        .iter()
                        .zip(right_payloads)
                        .all(|(left, right)| {
                            left.len() == right.len()
                                && left
                                    .iter()
                                    .zip(right)
                                    .all(|(left, right)| self.says_the_same(*left, *right, known))
                        })
            }
            (ValueType::Record(left_index), ValueType::Record(right_index)) => {
                let left_record = &self.records[left_index as usize];
                let right_record = &self.records[right_index as usize];
                known.push((left, right));
                left_record.name == right_record.name
                    && left_record.usable == right_record.usable
                    && left_record.fields.len() == right_record.fields.len()
                    && left_record.fields.iter().zip(&right_record.fields).all(
                        |((left_name, left), (right_name, right))| {
                            left_name == right_name && self.says_the_same(*left, *right, known)
                        },
                    )
            }
            (ValueType::List(left), ValueType::List(right))
            | (ValueType::Set(left), ValueType::Set(right))
            | (ValueType::Nullable(left), ValueType::Nullable(right)) => {
                self.says_the_same(elem_value_type(left), elem_value_type(right), known)
            }
            (ValueType::Map(left_key, left), ValueType::Map(right_key, right)) => {
                self.says_the_same(elem_value_type(left_key), elem_value_type(right_key), known)
                    && self.says_the_same(elem_value_type(left), elem_value_type(right), known)
            }
            _ => false,
        }
    }

    /// Merge two branch types, including two shapes of the same enum -- which
    /// the free function cannot do, since what a shape knows lives in a table
    /// here. `Never` in a payload means "not known from that value", so the two
    /// merge field by field and a nullary constructor learns the other's
    /// payload.
    fn merge_types(&mut self, left: ValueType, right: ValueType) -> Option<ValueType> {
        if let (ValueType::Closure(left), ValueType::Closure(right)) = (left, right) {
            self.open_to(left, right);
        }
        if let (ValueType::Enum(left_shape), ValueType::Enum(right_shape)) = (left, right)
            && left != right
        {
            // The older one, whatever the order, so that merging settles.
            if self.says_the_same(left, right, &mut Vec::new()) {
                return Some(ValueType::Enum(left_shape.min(right_shape)));
            }
            // Two shapes that lead back to themselves: so does the result.
            if let Some(at) = self.merging.iter().position(|(left, right, _)| {
                (*left, *right) == (left_shape, right_shape)
                    || (*right, *left) == (left_shape, right_shape)
            }) {
                if self.merging[at].2.is_none() {
                    let enum_index = self.enum_shapes[left_shape as usize].0;
                    self.enum_shapes.push((enum_index, Vec::new()));
                    self.merging[at].2 = Some((self.enum_shapes.len() - 1) as u32);
                }
                return self.merging[at].2.map(ValueType::Enum);
            }
            self.merging.push((left_shape, right_shape, None));
            let merged = self.merge_enum_shapes(left_shape, right_shape);
            let (_, _, result) = self.merging.pop().expect("pushed above");
            let (enum_index, payloads) = merged?;
            let Some(result) = result else {
                return Some(ValueType::Enum(self.intern_shape(enum_index, payloads)));
            };
            self.enum_shapes[result as usize].1 = payloads;
            let known = (0..result).find(|known| {
                self.says_the_same(
                    ValueType::Enum(*known),
                    ValueType::Enum(result),
                    &mut Vec::new(),
                )
            });
            return Some(ValueType::Enum(known.unwrap_or(result)));
        }
        // Two that may be null, or one: what they are otherwise decides.
        if left != right
            && (matches!(left, ValueType::Nullable(_)) || matches!(right, ValueType::Nullable(_)))
            && ![left, right]
                .iter()
                .any(|ty| matches!(ty, ValueType::Null | ValueType::Never))
        {
            let (left, right) = (without_null(left), without_null(right));
            return self
                .merge_types(left, right)
                .and_then(nullable_elem)
                .map(ValueType::Nullable);
        }
        merge_branch_types(left, right)
            .or_else(|| self.merge_element_types(left, right))
            .or_else(|| self.merge_record_types(left, right))
    }

    fn merge_enum_shapes(&mut self, left: u32, right: u32) -> Option<(usize, Vec<Vec<ValueType>>)> {
        let (left_enum, left_shape) = self.enum_shapes[left as usize].clone();
        let (right_enum, right_shape) = self.enum_shapes[right as usize].clone();
        if left_enum != right_enum {
            return None;
        }
        let mut merged = Vec::with_capacity(left_shape.len());
        for (left_payload, right_payload) in left_shape.iter().zip(right_shape.iter()) {
            let mut fields = Vec::with_capacity(left_payload.len());
            for (left_field, right_field) in left_payload.iter().zip(right_payload.iter()) {
                // Payloads can be enums themselves -- `Ok(Step(...))` --
                // so this recurses.
                let field = self.merge_types(*left_field, *right_field)?;
                if !is_kept_alike(*left_field, field) || !is_kept_alike(*right_field, field) {
                    return None;
                }
                if self.is_array_enum(left_enum)
                    && !(Self::same_storage(*left_field, field)
                        && Self::same_storage(*right_field, field))
                {
                    return None;
                }
                fields.push(field);
            }
            merged.push(fields);
        }
        Some((left_enum, merged))
    }

    /// Two records of the same fields whose references differ in what they are
    /// known to hold.
    fn merge_record_types(&mut self, left: ValueType, right: ValueType) -> Option<ValueType> {
        let (ValueType::Record(left), ValueType::Record(right)) = (left, right) else {
            return None;
        };
        let pair = (left.min(right), left.max(right));
        let same = (ValueType::Record(left), ValueType::Record(right));
        if self.says_the_same(same.0, same.1, &mut Vec::new()) {
            return Some(ValueType::Record(pair.0));
        }
        let left = self.records[left as usize].clone();
        let right = self.records[right as usize].clone();
        if left.name != right.name
            || left.fields.len() != right.fields.len()
            || self.merging_records.contains(&pair)
        {
            return None;
        }
        self.merging_records.push(pair);
        let merged = self.merge_fields(left, right);
        self.merging_records.pop();
        merged
    }

    fn merge_fields(&mut self, left: RecordInfo, right: RecordInfo) -> Option<ValueType> {
        let mut fields = Vec::with_capacity(left.fields.len());
        for ((name, left), (other, right)) in left.fields.iter().zip(&right.fields) {
            let merged = self.merge_types(*left, *right)?;
            if name != other || !is_kept_alike(*left, merged) || !is_kept_alike(*right, merged) {
                return None;
            }
            fields.push((name.clone(), merged));
        }
        let index = match self
            .records
            .places(&left.name)
            .find(|place| self.records[*place].usable && self.records[*place].fields == fields)
        {
            Some(index) => index,
            None => {
                self.records.push(RecordInfo { fields, ..left });
                self.records.len() - 1
            }
        };
        Some(ValueType::Record(index as u32))
    }

    /// The bindings a pattern makes, as types: the inference's half of
    /// `emit_pattern`. Answers false when the pattern cannot match this shape,
    /// which is how an unreachable arm is skipped rather than typed.
    fn bind_pattern_types(
        &mut self,
        ty: ValueType,
        pattern: &Pattern,
        locals: &mut Vec<(String, ValueType)>,
    ) -> bool {
        let present = match ty {
            ValueType::Nullable(elem) => elem_value_type(elem),
            ty => ty,
        };
        match pattern {
            Pattern::Field { value, .. } => self.bind_pattern_types(ty, value, locals),
            Pattern::Wildcard { .. } => true,
            Pattern::Variable { name, .. } => {
                locals.push((name.clone(), ty));
                true
            }
            Pattern::LiteralNull { .. } => may_be_null(ty),
            Pattern::LiteralInt { .. } => present == ValueType::Int,
            Pattern::LiteralBool { .. } => present == ValueType::Bool,
            Pattern::LiteralString { .. } => present == ValueType::Str,
            Pattern::Constructor { args, .. } if is_list_pattern(pattern) => match present {
                ValueType::List(elem) => args
                    .iter()
                    .zip([elem_value_type(elem), present])
                    .all(|(argument, ty)| self.bind_pattern_types(ty, argument, locals)),
                ValueType::EmptyList => args.is_empty(),
                _ => false,
            },
            Pattern::Constructor { args, .. } if is_record_pattern(pattern) => {
                let ValueType::Record(index) = present else {
                    return false;
                };
                let fields = self.records[index as usize].fields.clone();
                args.iter()
                    .zip(fields)
                    .all(|(argument, (_, ty))| self.bind_pattern_types(ty, argument, locals))
            }
            Pattern::Constructor { name, args, .. } => {
                let ValueType::Enum(shape) = present else {
                    return false;
                };
                let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
                let Some((which, tag, arity)) = self.enum_variant(name) else {
                    return false;
                };
                if which != enum_index || arity != args.len() {
                    return false;
                }
                if payloads[tag].contains(&ValueType::Never) && !args.is_empty() {
                    return false;
                }
                for (position, argument) in args.iter().enumerate() {
                    if !self.bind_pattern_types(payloads[tag][position], argument, locals) {
                        return false;
                    }
                }
                true
            }
        }
    }

    /// Test one pattern against the value in `slot`, jumping to `next` when it
    /// does not match, and answer with the slots it bound.
    ///
    /// Recursive, because patterns are: `case Ok(Step(value, next))` tests two
    /// tags and binds from the inner value. Nothing is rooted here -- a test
    /// that fails jumps out, and a root pushed on the way would never be
    /// dropped -- so the caller roots the slots once the whole pattern held.
    /// Between the tests only loads happen, so nothing can move in between.
    fn emit_pattern(
        &mut self,
        matched: Matched,
        pattern: &Pattern,
        next: Label,
        bound: &mut Vec<(String, u32, ValueType)>,
        span: Span,
    ) -> Result<bool, Diagnostic> {
        let Matched { slot, tag_slot, ty } = matched;
        match pattern {
            Pattern::Wildcard { .. } => return Ok(true),
            Pattern::Variable { name, .. } => {
                bound.push((name.clone(), slot, ty));
                return Ok(true);
            }
            _ => {}
        }
        if let Some(parts) = self.parts.get(&slot).cloned() {
            return self.emit_pattern_of_parts(&parts, pattern, next, bound, span);
        }
        if let Pattern::LiteralNull { .. } = pattern {
            if !may_be_null(ty) {
                return Ok(false);
            }
            self.load_slot(Reg::X0, slot);
            self.asm.branch(next, BranchKind::CompareNonZero(Reg::X0));
            return Ok(true);
        }
        // Null matches none of the patterns that look at a value.
        if ty == ValueType::Null {
            return Ok(false);
        }
        let nullable = matches!(ty, ValueType::Nullable(_));
        let ty = match ty {
            ValueType::Nullable(elem) => elem_value_type(elem),
            ty => ty,
        };
        if nullable || (is_heap_pointer(ty) && !is_collection(ty) && self.null_checks()) {
            self.load_slot(Reg::X0, slot);
            self.asm.branch(next, BranchKind::CompareZero(Reg::X0));
        }
        if nullable && is_collection(ty) {
            self.load_slot(Reg::X0, slot);
            self.emit_unbox_nullable(ty);
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            let inner = Matched {
                slot,
                tag_slot: None,
                ty,
            };
            return self.emit_pattern(inner, pattern, next, bound, span);
        }
        let value = |emitter: &mut Self| {
            emitter.load_slot(Reg::X0, slot);
            if nullable && is_boxed_scalar(ty) {
                emitter.emit_unbox_scalar(ty);
            }
        };
        match pattern {
            Pattern::LiteralInt { value: number, .. } if ty == ValueType::Int => {
                value(self);
                self.asm.mov_imm64(Reg::X1, *number as u64);
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
                Ok(true)
            }
            Pattern::LiteralBool { value: wanted, .. } if ty == ValueType::Bool => {
                value(self);
                self.asm.cmp_imm(Reg::X0, u32::from(*wanted));
                self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
                Ok(true)
            }
            Pattern::LiteralString { value: text, .. } if ty == ValueType::Str => {
                value(self);
                let text = self.asm.intern_string_object(text);
                self.asm.load_rodata_address(Reg::X1, text);
                self.emit_str_eq();
                self.asm.branch(next, BranchKind::CompareZero(Reg::X0));
                Ok(true)
            }
            Pattern::Constructor { args, .. } if is_list_pattern(pattern) => {
                let elem = match ty {
                    ValueType::List(elem) => elem,
                    ValueType::EmptyList => return Ok(args.is_empty()),
                    _ => {
                        return Err(unsupported(
                            span,
                            &format!("a list pattern on {}", type_display_name(ty)),
                        ));
                    }
                };
                self.load_slot(Reg::X0, slot);
                let [head, tail] = args.as_slice() else {
                    self.asm.branch(next, BranchKind::CompareNonZero(Reg::X0));
                    return Ok(true);
                };
                self.asm.branch(next, BranchKind::CompareZero(Reg::X0));
                for (position, (argument, ty)) in [(head, elem_value_type(elem)), (tail, ty)]
                    .iter()
                    .enumerate()
                {
                    if matches!(argument, Pattern::Wildcard { .. }) {
                        continue;
                    }
                    self.load_slot(Reg::X0, slot);
                    self.emit_gc_load_ptr(Reg::X0, position as u32 * 8);
                    if is_boxed_scalar(*ty) {
                        self.emit_unbox_present(*ty);
                    }
                    let part = self.reserve_locals(8);
                    self.store_slot(Reg::X0, part);
                    let part = Matched {
                        slot: part,
                        tag_slot: None,
                        ty: *ty,
                    };
                    if !self.emit_pattern(part, argument, next, bound, span)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Pattern::Constructor { args, .. } if is_record_pattern(pattern) => {
                let ValueType::Record(index) = ty else {
                    return Err(unsupported(
                        span,
                        &format!("a record pattern on {}", type_display_name(ty)),
                    ));
                };
                let fields = self.records[index as usize].fields.clone();
                for (position, (argument, (_, ty))) in args.iter().zip(fields).enumerate() {
                    if matches!(argument, Pattern::Wildcard { .. }) {
                        continue;
                    }
                    self.load_slot(Reg::X0, slot);
                    self.emit_load_field(Reg::X0, position as u32 * 8, ty);
                    let part = self.reserve_locals(8);
                    self.store_slot(Reg::X0, part);
                    let part = Matched {
                        slot: part,
                        tag_slot: None,
                        ty,
                    };
                    if !self.emit_pattern(part, argument, next, bound, span)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            Pattern::Constructor { name, args, .. } => {
                let (tag, fields) = match ty {
                    ValueType::Enum(shape) => {
                        let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
                        let Some((which, tag, arity)) = self.enum_variant(name) else {
                            return Err(unsupported(span, "a pattern of this kind"));
                        };
                        if which != enum_index || arity != args.len() {
                            return Err(unsupported(span, "a pattern from another enum"));
                        }
                        (tag, payloads[tag].clone())
                    }
                    other => {
                        return Err(unsupported(
                            span,
                            &format!("a constructor pattern on {}", type_display_name(other)),
                        ));
                    }
                };
                // A payload this shape never carries means the arm is dead.
                if fields.contains(&ValueType::Never) {
                    return Ok(false);
                }
                match tag_slot {
                    Some(tag_slot) => self.load_slot(Reg::X0, tag_slot),
                    None => self.emit_enum_tag(slot),
                }
                self.asm.cmp_imm(Reg::X0, tag as u32);
                self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
                for (position, argument) in args.iter().enumerate() {
                    let field_ty = fields[position];
                    if matches!(argument, Pattern::Wildcard { .. }) {
                        continue;
                    }
                    self.load_slot(Reg::X0, slot);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    if is_boxed_scalar(field_ty) {
                        self.emit_unbox_present(field_ty);
                    }
                    let field_slot = self.reserve_locals(8);
                    self.store_slot(Reg::X0, field_slot);
                    let field = Matched {
                        slot: field_slot,
                        tag_slot: None,
                        ty: field_ty,
                    };
                    if !self.emit_pattern(field, argument, next, bound, span)? {
                        return Ok(false);
                    }
                }
                Ok(true)
            }
            _ => Err(unsupported(
                span,
                &format!("this pattern on {}", type_display_name(ty)),
            )),
        }
    }

    /// Load the tag of the enum value in `slot` into x0.
    fn emit_enum_tag(&mut self, slot: u32) {
        self.load_slot(Reg::X0, slot);
        self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
    }

    /// `foreach (x in xs) { ... }`: walk a cons chain, binding each element and
    /// running the body for its effect.
    ///
    /// The cursor lives in a rooted slot and is re-read each turn, because the
    /// body allocates -- the collector may move the chain while the loop is
    /// halfway along it.
    fn emit_foreach(
        &mut self,
        binding: &str,
        iterable: &Expr,
        body: &Expr,
        span: Span,
    ) -> Result<(), Diagnostic> {
        if let Some((start, end, past_end)) = counted_range(iterable) {
            return self.emit_counting_loop(binding, start, end, past_end, body);
        }
        if self.computing.is_some() {
            if self.computing_list_loop(binding, iterable, body)? {
                return Ok(());
            }
            let by_index = foreach_by_index(binding, iterable, body, span)
                .expect("a loop that only computes was surveyed this way");
            return self.statement_inner(&by_index);
        }
        let walked = match self
            .static_type_under(iterable, &mut Vec::new(), 0)
            .map(without_null)
        {
            Some(ValueType::Map(..)) => Some(crate::en_call(
                "klassicBuiltinPairs",
                vec![iterable.clone()],
                iterable.span(),
            )),
            _ => None,
        };
        let iterable = walked.as_ref().unwrap_or(iterable);
        let mark = self.open_temp_roots();
        let iterated = self.present_expression(iterable)?;
        if let Some(element) = self.stored_element(iterated) {
            if element != ValueType::Never {
                self.emit_array_loop(element, binding, body)?;
            }
            self.close_temp_roots(mark);
            return Ok(());
        }
        let elem = match iterated {
            ValueType::List(elem) => elem,
            ValueType::Set(elem) => {
                self.emit_table_list(KEYS, span)?;
                elem
            }
            ValueType::Str => {
                self.emit_character_loop(binding, body)?;
                self.close_temp_roots(mark);
                return Ok(());
            }
            // Nothing to walk, but the iterable still had to be evaluated.
            ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => {
                self.close_temp_roots(mark);
                return Ok(());
            }
            _ => return Err(unsupported(iterable.span(), "iterating over this value")),
        };
        let cursor = self.reserve_locals(16);
        let element = cursor + 8;
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let elem_ty = elem_value_type(elem);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.store_slot(Reg::X0, element);
        self.loop_turn(binding, element, elem_ty, body)?;
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// The body of a loop, with `binding` for the value in slot `element`.
    pub(super) fn loop_turn(
        &mut self,
        binding: &str,
        element: u32,
        ty: ValueType,
        body: &Expr,
    ) -> Result<(), Diagnostic> {
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.bind_slot(binding, ty, element);
        if is_heap_pointer(ty) {
            self.emit_root_frame_slot(element);
        }
        // The body's reads have to see what the body's writes will make of a
        // binding, because every turn after the first reads what the previous
        // one wrote.
        self.loop_body(body)?;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        Ok(())
    }

    /// `foreach(c in text)` for the text in x0. Each character is made when its
    /// turn comes: a list of all would take many times the room of the text.
    /// What starts one is said at `emit_str_split_chars`.
    fn emit_character_loop(&mut self, binding: &str, body: &Expr) -> Result<(), Diagnostic> {
        let text = self.reserve_locals(24);
        let next = text + 8;
        let element = text + 16;
        self.store_slot(Reg::X0, text);
        self.emit_root_frame_slot(text);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, next);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        let inside = self.asm.new_label();
        let ended = self.asm.new_label();
        self.asm.bind(loop_start);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X0, text);
        self.load_slot(Reg::X10, next);
        self.asm.ldr_imm(Reg::X9, Reg::X0, 0);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_reg(Reg::X11, Reg::X10);
        self.asm.add_reg_imm(Reg::X8, Reg::X0, 8);
        self.asm.bind(inside);
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm.branch(ended, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X1, Reg::X8, Reg::X10);
        self.asm.lsr_imm(Reg::X1, Reg::X1, 6);
        self.asm.cmp_imm(Reg::X1, 2);
        self.asm.branch(inside, BranchKind::Conditional(Cond::Eq));
        self.asm.bind(ended);
        self.store_slot(Reg::X10, next);
        self.asm.sub_reg(Reg::X2, Reg::X10, Reg::X11);
        self.asm.push(Reg::X11);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = the character
        self.asm.push(Reg::X5);
        self.load_slot(Reg::X0, text);
        self.asm.pop(Reg::X5);
        self.asm.pop(Reg::X2);
        self.asm.pop(Reg::X11);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
        self.asm.add_reg(Reg::X3, Reg::X0, Reg::X11);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X7, Reg::X1);
        self.store_slot(Reg::X5, element);
        self.loop_turn(binding, element, ValueType::Str, body)?;
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        Ok(())
    }

    /// `foreach(i in range(start, end))`, without making the list.
    fn emit_counting_loop(
        &mut self,
        binding: &str,
        start: &Expr,
        end: &Expr,
        past_end: Cond,
        body: &Expr,
    ) -> Result<(), Diagnostic> {
        // In a loop that only computes, nothing changes the counter that the
        // body sees, or keeps it for later.
        let counts_in_place = self.computing.is_some();
        let (next, limit) = self.counter_slots(binding);
        let element = if counts_in_place {
            next
        } else {
            self.reserve_locals(8)
        };
        for (bound, slot) in [(start, next), (end, limit)] {
            match self.present_expression(bound)? {
                ValueType::Int => self.store_slot(Reg::X0, slot),
                ValueType::Never => return Ok(()),
                _ => return Err(unsupported(bound.span(), "a range of these values")),
            }
        }
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X0, next);
        self.load_slot(Reg::X1, limit);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.branch(done, BranchKind::Conditional(past_end));
        if !counts_in_place {
            self.store_slot(Reg::X0, element);
            self.asm.add_reg_imm(Reg::X0, Reg::X0, 1);
            self.store_slot(Reg::X0, next);
        }
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.bind_slot(binding, ValueType::Int, element);
        self.loop_body(body)?;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        if counts_in_place {
            self.load_slot(Reg::X0, next);
            self.asm.add_reg_imm(Reg::X0, Reg::X0, 1);
            self.store_slot(Reg::X0, next);
        }
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        Ok(())
    }

    /// The `match` that reads `t._1` of the tuple `target`. The type checker
    /// writes it out where it knows the tuple; the body of a lambda without
    /// types learns that at each call.
    fn tuple_part(&mut self, target: &Expr, field: &str, ty: Option<ValueType>) -> Option<Expr> {
        let ValueType::Enum(shape) = without_null(ty?) else {
            return None;
        };
        let (enum_index, _) = self.enum_shapes.get(shape as usize)?;
        let name = &self.generic_enums.get(*enum_index)?.0;
        klassic_types::read_tuple_part(target.clone(), name, field)
    }

    /// `o match { case Some(v) => ...; case None => ... }`.
    ///
    /// An enum value carries its tag in its first slot, so an arm is a
    /// comparison against that and, when it matches, its fields bound to
    /// locals. The scrutinee lives in a rooted slot because the arms allocate.
    fn emit_match(
        &mut self,
        scrutinee: &Expr,
        arms: &[MatchArm],
        span: Span,
        into: Option<&Rc<generator_escape::ValueInParts>>,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let parts = self.matched_parts(scrutinee, arms)?;
        if let Expr::Identifier { name, .. } = scrutinee
            && let Some((offset, _)) = self.lookup(name)
        {
            self.matched_enum_slots.insert(offset);
        }
        let mut scrutinee_ty = match &parts {
            Some(parts) => parts.ty,
            None => self.expression(scrutinee)?,
        };
        if scrutinee_ty == ValueType::Never {
            self.close_temp_roots(mark);
            return Ok(ValueType::Never);
        }
        let mut value = match &parts {
            Some(parts) => parts.slot,
            None => self.reserve_locals(8),
        };
        if parts.is_none() {
            self.store_slot(Reg::X0, value);
            if is_heap_pointer(scrutinee_ty) {
                self.emit_root_frame_slot(value);
            }
        }
        // Behind `case null` the value is there, and kept as such.
        let present = match scrutinee_ty {
            ValueType::Nullable(elem) if null_arm(arms).is_some_and(|at| at + 1 < arms.len()) => {
                let ty = elem_value_type(elem);
                let slot = self.reserve_locals(8);
                if is_heap_pointer(ty) {
                    self.asm.mov_imm64(Reg::X0, 0);
                    self.store_slot(Reg::X0, slot);
                    self.emit_root_frame_slot(slot);
                }
                Some((slot, ty))
            }
            _ => None,
        };
        // Several arms look at the tag: read it once.
        let tag = (parts.is_none()
            && matches!(scrutinee_ty, ValueType::Enum(_))
            && !self.null_checks()
            && arms
                .iter()
                .filter(|arm| matches!(arm.pattern, Pattern::Constructor { .. }))
                .count()
                > 1)
        .then(|| {
            self.emit_enum_tag(value);
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            slot
        });

        let mut exits = Vec::new();
        let mut result: Option<ValueType> = None;
        let mut exhaustive = false;
        for (at, arm) in arms_to_try(arms, scrutinee_ty).iter().enumerate() {
            if arm.guard.is_none()
                && matches!(
                    arm.pattern,
                    Pattern::Wildcard { .. } | Pattern::Variable { .. }
                )
            {
                exhaustive = true;
            }
            let next = self.asm.new_label();
            let mut bound = Vec::new();
            let reachable = self.emit_pattern(
                Matched {
                    slot: value,
                    tag_slot: tag,
                    ty: scrutinee_ty,
                },
                &arm.pattern,
                next,
                &mut bound,
                arm.span,
            )?;
            if !reachable {
                // An arm the shape says cannot be taken: its comparison stands
                // (it always falls through) and its body is left uncompiled.
                self.asm.bind(next);
                continue;
            }
            self.push_binding_scopes();
            self.scope_root_counts.push(0);
            for (name, slot, ty) in &bound {
                self.bind_slot(name, *ty, *slot);
                // The scrutinee's own slot is a root already.
                // So is that of a field of a value in parts.
                if is_heap_pointer(*ty) && *slot != value && self.root_at(*slot).is_none() {
                    self.emit_root_frame_slot(*slot);
                }
            }
            if let Some(guard) = &arm.guard {
                if self.present_expression(guard)? != ValueType::Bool {
                    return Err(unsupported(guard.span(), "a guard of this type"));
                }
                let holds = self.asm.new_label();
                self.asm.branch(holds, BranchKind::CompareNonZero(Reg::X0));
                let roots = *self.scope_root_counts.last().expect("emitter root scope");
                self.emit_drop_temp_roots(roots);
                self.asm.branch(next, BranchKind::Unconditional);
                self.asm.bind(holds);
            }
            let arm_ty = self.expression_into(&arm.body, into)?;
            self.pop_binding_scopes();
            let roots = self.scope_root_counts.pop().expect("emitter root scope");
            self.drop_frame_roots(roots);
            result = Some(match result {
                None => arm_ty,
                Some(previous) => self
                    .merge_types(previous, arm_ty)
                    .ok_or_else(|| unsupported(arm.span, "match arms with different types"))?,
            });
            let exit = self.asm.new_label();
            self.asm.branch(exit, BranchKind::Unconditional);
            exits.push((exit, arm_ty));
            self.asm.bind(next);
            if let Some((slot, ty)) = present
                && null_arm(arms) == Some(at)
            {
                self.load_slot(Reg::X0, value);
                self.emit_unbox_nullable(ty);
                self.store_slot(Reg::X0, slot);
                (value, scrutinee_ty) = (slot, ty);
            }
        }
        // Falling past every arm is a match error.
        if !exhaustive {
            self.emit_late_error("match: no pattern matched");
        }
        let result = result.ok_or_else(|| unsupported(span, "a match with no arms"))?;
        self.emit_join(&exits, ValueType::Never, result);
        self.close_temp_roots(mark);
        Ok(result)
    }

    /// Where branches meet with a value of type `joined` in x0. Each of
    /// `exits` was jumped to with a value of its type, and one of type `last`
    /// comes from above. A bare scalar gets its box here when another branch
    /// has null, or may have it.
    fn emit_join(&mut self, exits: &[(Label, ValueType)], last: ValueType, joined: ValueType) {
        let needs_box =
            |ty: ValueType| matches!(joined, ValueType::Nullable(_)) && is_boxed_if_nullable(ty);
        if needs_box(last) {
            self.emit_box_nullable(last);
        }
        let boxed = exits.iter().filter(|(_, ty)| needs_box(*ty));
        let (scalars, collections): (Vec<_>, Vec<_>) =
            boxed.partition(|(_, ty)| is_boxed_scalar(*ty));
        let end = self.asm.new_label();
        for group in [scalars, collections] {
            let Some((_, ty)) = group.first() else {
                continue;
            };
            self.asm.branch(end, BranchKind::Unconditional);
            for (exit, _) in &group {
                self.asm.bind(*exit);
            }
            self.emit_box_nullable(*ty);
        }
        self.asm.bind(end);
        for (exit, _) in exits.iter().filter(|(_, ty)| !needs_box(*ty)) {
            self.asm.bind(*exit);
        }
    }

    fn intern_structural_record(&mut self, fields: Vec<(String, ValueType)>) -> u32 {
        if let Some(index) = self
            .records
            .places("")
            .find(|place| self.records[*place].usable && self.records[*place].fields == fields)
        {
            return index as u32;
        }
        self.records.push(RecordInfo {
            declared: Vec::new(),
            name: String::new(),
            fields,
            usable: true,
        });
        (self.records.len() - 1) as u32
    }

    /// Hand out `bytes` of frame space, remembering the high-water mark so the
    /// prologue's reservation can be patched to the real size.
    fn reserve_locals(&mut self, bytes: u32) -> u32 {
        let offset = self.next_local_offset;
        self.homes
            .retain(|slot, _| !(offset..offset + bytes).contains(slot));
        self.parts
            .retain(|slot, _| !(offset..offset + bytes).contains(slot));
        self.next_local_offset += bytes;
        self.max_local_offset = self.max_local_offset.max(self.next_local_offset);
        offset
    }

    /// Hand slots back: the offset shrinks, the high-water mark does not.
    fn release_locals_to(&mut self, offset: u32) {
        // An argument's cleanup can declare a root in the caller's scope.
        let offset = self
            .cell_slots
            .iter()
            .chain(&self.temp_cells)
            .map(|slot| slot.offset + 8)
            .fold(offset, u32::max);
        self.next_local_offset = offset;
        self.parts.retain(|slot, _| *slot < offset);
        self.matched_enum_slots.retain(|slot| *slot < offset);
        self.boxed_mutable_slots.retain(|slot| *slot < offset);
        self.mutable_slots.retain(|slot| *slot < offset);
        self.borrowed_slots.retain(|slot| *slot < offset);
    }

    fn declare_local(&mut self, name: &str, ty: ValueType) -> u32 {
        let offset = self.reserve_locals(8);
        self.bind_local(name, ty, offset);
        offset
    }

    fn bind_local(&mut self, name: &str, ty: ValueType, offset: u32) {
        self.bind_slot(name, ty, offset);
    }

    /// Forget what the innermost scope has under `name`, which is about to
    /// mean something else there.
    fn unbind(&mut self, name: &str) {
        self.scopes.last_mut().expect("emitter scope").remove(name);
        self.lambda_bindings
            .last_mut()
            .expect("emitter lambda scope")
            .remove(name);
        self.dict_bindings
            .last_mut()
            .expect("emitter dict scope")
            .remove(name);
        self.alias_bindings
            .last_mut()
            .expect("emitter alias scope")
            .remove(name);
    }

    /// Make `name` mean the value in the slot at `offset` until the current
    /// scope ends.
    fn bind_slot(&mut self, name: &str, ty: ValueType, offset: u32) {
        self.unbind(name);
        self.scopes
            .last_mut()
            .expect("emitter scope")
            .insert(name.to_string(), (offset, ty));
        self.debug_variable(name, ty, offset);
    }

    /// Keep the value in x0 in a frame slot until the current scope ends.
    fn store_scoped_value(&mut self, rooted: bool) -> u32 {
        let is_deferred = rooted
            && self
                .deferred_cells
                .as_ref()
                .is_some_and(|cells| cells.depth == self.cell_scope_bases.len());
        let root = is_deferred.then(|| self.new_root());
        let deferred_root = root.is_some_and(|root| root.in_cell);
        if deferred_root {
            // The entry code fills this slot before any branch or temporary
            // runs. Use a slot no previous code can touch.
            self.next_local_offset = self.max_local_offset;
        }
        let slot = self.reserve_locals(8);
        if deferred_root {
            self.deferred_cells
                .as_mut()
                .expect("deferred root cells")
                .roots
                .extend(root.map(|root| RootSlot { offset: slot, root }));
            self.tail.defer_root();
        }
        if let Some(root) = root {
            self.cell_slots.push(RootSlot { offset: slot, root });
            self.store_slot(Reg::X0, slot);
        } else {
            self.store_slot(Reg::X0, slot);
            if rooted {
                self.adopt_binding_root(slot);
            }
        }
        slot
    }

    fn load_binding(&mut self, offset: u32) {
        self.load_slot(Reg::X0, offset);
    }

    /// The root that the slot at `offset` is now.
    fn root_at(&self, offset: u32) -> Option<Root> {
        self.temp_cells
            .iter()
            .chain(&self.cell_slots)
            .find(|slot| slot.offset == offset)
            .map(|slot| slot.root)
    }

    /// Whether the slot at `offset` holds a pointer to a RootCell.
    pub(super) fn is_in_cell(&self, offset: u32) -> bool {
        self.root_at(offset).is_some_and(|root| root.in_cell)
    }

    fn new_root(&mut self) -> Root {
        let number = self.roots;
        self.roots += 1;
        let in_cell = match &self.roots_in_cells {
            Some(known) => known.get(number as usize).is_none_or(|needed| *needed),
            None => true,
        };
        Root { number, in_cell }
    }

    fn note(&mut self, event: Event) {
        let at = self.asm.code_end();
        self.asm.flow().note(at, event);
    }

    /// What is done to roots here is more than the log shows: those of this
    /// function stay in cells.
    pub(super) fn keep_roots_in_cells(&mut self) {
        self.note(Event::KeepAll);
    }

    /// The same for the root in the slot at `offset`.
    pub(super) fn keep_slot_in_cell(&mut self, offset: u32) {
        if let Some(root) = self.root_at(offset) {
            self.note(Event::Keep(root.number));
        }
    }

    /// The same for the `count` roots on top of the machine stack.
    pub(super) fn keep_pushed_roots(&mut self, count: usize) {
        for at in self.pushed_roots.len().saturating_sub(count)..self.pushed_roots.len() {
            self.note(Event::Keep(self.pushed_roots[at].number));
        }
    }

    /// They are dropped without `pop_rooted`.
    pub(super) fn forget_pushed_roots(&mut self, count: usize) {
        if self.gc_gen.is_some() {
            for _ in 0..count {
                match self.pushed_roots.pop() {
                    Some(root) => self.note(Event::Pop(root.number)),
                    None => self.unmatched_roots = true,
                }
            }
        }
    }

    /// The program does not go on here, because of a run-time error.
    pub(super) fn note_failure(&mut self) {
        self.note(Event::Fail);
    }

    /// The program does not go on here.
    pub(super) fn note_end(&mut self) {
        self.note(Event::End);
    }

    /// After the program is written: for each root whether it needs a cell, or
    /// None if the log cannot tell.
    fn find_roots_in_cells(&mut self) -> Option<Vec<bool>> {
        if self.unmatched_roots || !self.pushed_roots.is_empty() {
            return None;
        }
        let labels = self.gen_labels();
        let loads = self.load_scalar_labels;
        // None of these runs the collector, or lets it stop the program.
        let mut quiet = HashSet::from_iter([
            labels.root_adopt,
            labels.root_pop,
            labels.root_pop_n,
            labels.root_load,
            labels.root_store,
            self.barrier_trampoline_label(),
            self.check_trampoline_label(),
            self.store_trampoline_label(),
        ]);
        quiet.extend(loads.into_iter().chain(self.gc_store_fast_labels).flatten());
        quiet.extend(self.tree_get_label);
        quiet.extend(self.string_hash_label);
        let roots = self.roots;
        Some(self.asm.flow().roots_needing_cells(roots, &quiet))
    }

    /// A function that is called by `label` begins here.
    fn begin_flow(&mut self, label: Label) {
        self.unmatched_roots |= !self.pushed_roots.is_empty();
        self.note(Event::Begin(label));
    }

    /// Replace the RootCell pointer in x0 by the cell's value. Preserves every
    /// other register.
    fn emit_root_load(&mut self) {
        self.asm.load_root_cell(self.gen_labels().root_load);
    }

    /// The portable root barrier preserves the other portable registers.
    fn emit_root_cell_call(&mut self, label: Label) {
        self.asm.call_atomic_routine(label);
    }

    fn adopt_binding_root(&mut self, offset: u32) {
        if self.gc_gen.is_some() {
            debug_assert!(self.root_at(offset).is_none());
            let root = self.new_root();
            self.cell_slots.push(RootSlot { offset, root });
            self.emit_open_root(RootSlot { offset, root });
        } else {
            self.emit_root_frame_slot(offset);
        }
    }

    /// The slot, which holds its value, is a root from here on.
    fn emit_open_root(&mut self, slot: RootSlot) {
        self.note(Event::Open(slot.root.number));
        if slot.root.in_cell {
            self.emit_adopt_cell(slot.offset);
        }
    }

    fn emit_adopt_cell(&mut self, offset: u32) {
        self.asm.push(Reg::X0);
        self.asm.add_reg_imm(Reg::X0, Reg::X29, offset);
        self.emit_root_cell_call(self.gen_labels().root_adopt);
        self.asm.pop(Reg::X0);
    }

    fn emit_store_cell(&mut self, offset: u32) {
        self.asm.push(Reg::X1);
        self.asm.add_reg_imm(Reg::X1, Reg::X29, offset);
        self.emit_root_cell_call(self.gen_labels().root_store);
        self.asm.pop(Reg::X1);
    }

    fn emit_pop_cells(&mut self, count: usize) {
        match count {
            0 => {}
            1 => self.emit_root_cell_call(self.gen_labels().root_pop),
            _ => {
                self.asm.push(Reg::X0);
                self.asm.mov_imm64(Reg::X0, count as u64);
                self.emit_root_cell_call(self.gen_labels().root_pop_n);
                self.asm.pop(Reg::X0);
            }
        }
    }

    /// Compile `expr`, leaving its value in x0. Binary operands use
    /// the machine stack with the target-specific push stride.
    fn expression(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        self.asm.extend_branches();
        let site = self.error_site_at(expr.span());
        let outer = std::mem::replace(&mut self.error_site, site);
        self.debug_line(Some(self.error_site.span));
        let value = self.expression_with_cells(expr);
        self.error_site = outer;
        self.debug_line(Some(self.error_site.span));
        value
    }

    fn expression_with_cells(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        if matches!(
            expr,
            Expr::If { .. }
                | Expr::Binary {
                    op: BinaryOp::LogicalAnd | BinaryOp::LogicalOr,
                    ..
                }
        ) {
            self.with_deferred_cells(|emitter| emitter.expression_inner(expr))
        } else {
            self.expression_inner(expr)
        }
    }

    fn expression_inner(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        self.tail.enter(expr);
        match expr {
            Expr::Int { value, .. } => {
                self.asm.mov_imm64(Reg::X0, *value as u64);
                Ok(ValueType::Int)
            }
            // The unit literal. `()` is what a function written for its
            // effect ends with -- `std.option`'s `ifPresent` is
            // `{ f(v); () }` -- so without it every such helper was refused.
            Expr::Unit { .. } => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Unit)
            }
            // An assignment, a loop or an `if` without `else` in expression
            // position: done for its effect, so it yields unit. Two `match` arms that both end in one
            // therefore agree, which is what lets a `match` be written for
            // effect.
            Expr::Assign { .. }
            | Expr::While { .. }
            | Expr::Foreach { .. }
            | Expr::If {
                else_branch: None, ..
            }
            | Expr::PegRuleBlock { .. } => {
                self.statement(expr)?;
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Unit)
            }
            Expr::ExitTarget { kind, body, span } => {
                self.with_deferred_cells(|emitter| emitter.emit_exit_target(*kind, body, *span))
            }
            Expr::Exit { kind, value, span } => self.emit_exit(*kind, value, *span),
            // `expr cleanup { ... }`: the clause runs after the expression it
            // is attached to, and the expression's value is still the value.
            // A heap result is parked as a root, because the clause can
            // allocate.
            Expr::Cleanup { body, cleanup, .. } => {
                let body_ty = self.emit_guarded(body, cleanup)?;
                let rooted = is_heap_pointer(body_ty);
                if rooted {
                    self.push_rooted(Reg::X0);
                } else {
                    self.asm.push(Reg::X0);
                }
                self.statement(cleanup)?;
                if rooted {
                    self.pop_rooted(Reg::X0);
                } else {
                    self.asm.pop(Reg::X0);
                }
                Ok(body_ty)
            }
            Expr::Double { value, .. } => {
                // The double travels as its raw IEEE 754 bits in x0.
                self.asm.mov_imm64(Reg::X0, value.to_bits());
                Ok(ValueType::Double)
            }
            Expr::Bool { value, .. } => {
                self.asm.mov_imm64(Reg::X0, u64::from(*value));
                Ok(ValueType::Bool)
            }
            Expr::String { value, .. } => {
                let offset = self.asm.intern_string_object(value);
                self.asm.load_rodata_address(Reg::X0, offset);
                // Materialise the literal as a real heap object (see
                // emit_heap_string_copy) so `Str` is always traceable.
                self.emit_heap_string_copy();
                Ok(ValueType::Str)
            }
            Expr::StringInterpolation { parts, .. } => {
                let mut pieces = Vec::new();
                collect_interpolation_pieces(parts, &mut pieces);
                self.emit_joined_text(&pieces)
            }
            Expr::Identifier { name, span } => {
                if let Some(what) = name.strip_prefix(UNSUPPORTED_PREFIX) {
                    return Err(unsupported(*span, what));
                }
                // A nullary constructor is a value, not a call: `None`.
                if self.lookup(name).is_none()
                    && let Some((enum_index, tag, 0)) = self.enum_variant(name)
                {
                    return self.emit_enum_value(enum_index, tag, &[], *span);
                }
                let Some((offset, ty)) = self.lookup(name) else {
                    // A builtin mentioned as a value rather than called:
                    // `Process#exit != null` asks whether it is there, and it
                    // is. Calling one through a name is a different path (an
                    // alias), so the only thing this has to be is not null.
                    if name.contains('#') && self.lambda_argument(expr).is_none() {
                        self.asm.mov_imm64(Reg::X0, 1);
                        return Ok(ValueType::Ptr);
                    }
                    return self.emit_function_value(expr);
                };
                self.load_binding(offset);
                if self.boxed_mutable_slots.contains(&offset) {
                    if is_heap_pointer(ty) {
                        self.emit_gc_load_ptr(Reg::X0, 0);
                    } else {
                        self.asm
                            .shared()
                            .atomic_load_acquire(portable_asm::Reg::V0, portable_asm::Reg::V0);
                    }
                }
                Ok(ty)
            }
            Expr::Binary { lhs, op, rhs, span } => self.binary(lhs, *op, rhs, *span),
            // `null` is the null pointer. Typed as a heap reference so a
            // binding holding it is rooted like any other -- the root scan and
            // both barriers already treat 0 as "nothing here", so a null slot
            // costs nothing and needs no special case.
            Expr::Null { .. } => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Null)
            }
            Expr::Unary { op, expr, span } => {
                let ty = self.present_expression(expr)?;
                match (op, ty) {
                    (UnaryOp::Plus, ValueType::Int | ValueType::Double) | (UnaryOp::Present, _) => {
                        Ok(ty)
                    }
                    (UnaryOp::Minus, ValueType::Double) => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fneg_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(ValueType::Double)
                    }
                    (UnaryOp::Minus, ValueType::Int) => {
                        // 0 - value, so that the least value overflows.
                        self.asm.mov_reg(Reg::X1, Reg::X0);
                        self.asm.mov_imm64(Reg::X0, 0);
                        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                        // The one Int whose negation is not an Int is -2^31.
                        self.asm.sxtw_reg(Reg::X2, Reg::X0);
                        self.asm.cmp_reg(Reg::X2, Reg::X0);
                        self.emit_report_unless(Cond::Eq, "integer overflow in unary negation");
                        Ok(ValueType::Int)
                    }
                    (UnaryOp::Narrow(NarrowKind::Range { min, max }), ValueType::Int) => {
                        self.asm.mov_imm64(Reg::X1, *min as u64);
                        self.asm.cmp_reg(Reg::X0, Reg::X1);
                        self.emit_overflow_unless(Cond::Ge);
                        self.asm.mov_imm64(Reg::X1, *max as u64);
                        self.asm.cmp_reg(Reg::X0, Reg::X1);
                        self.emit_overflow_unless(Cond::Le);
                        Ok(ValueType::Int)
                    }
                    (UnaryOp::Narrow(NarrowKind::Float32), ValueType::Double) => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fcvt_s_from_d(0, 0);
                        self.asm.fcvt_d_from_s(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(ValueType::Double)
                    }
                    (UnaryOp::Not, ValueType::Bool) => {
                        // Bools are 0/1, so flipping the low bit negates.
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm.cset(Reg::X0, Cond::Eq);
                        Ok(ValueType::Bool)
                    }
                    (_, ValueType::Never) => Ok(ValueType::Never),
                    _ => Err(unsupported(*span, "this unary operator")),
                }
            }
            Expr::ListLiteral { elements, span } => {
                // Build the cons chain back to front: all elements go
                // onto the machine stack first, then each pop becomes
                // the head of a fresh cell whose tail is in x0.
                let mut elem = None;
                let mut types = Vec::with_capacity(elements.len());
                for element in elements {
                    let ty = self.expression(element)?;
                    types.push(ty);
                    if ty == ValueType::Never {
                        // The program does not get past this element.
                        self.push_rooted(Reg::X0);
                        continue;
                    }
                    let Some(this_elem) = list_elem_of(ty) else {
                        return Err(unsupported(element.span(), "a list element of this type"));
                    };
                    elem = Some(match elem {
                        None => this_elem,
                        Some(known) => self
                            .merge_types(elem_value_type(known), ty)
                            .and_then(list_elem_of)
                            .ok_or_else(|| unsupported(*span, "mixed list element types"))?,
                    });
                    // Box a scalar element so the cons cell's head slot is
                    // a pointer (string/list/record heads already are).
                    if is_boxed_scalar(ty) {
                        self.emit_box_scalar(ty);
                    }
                    self.push_rooted(Reg::X0);
                }
                self.asm.mov_imm64(Reg::X0, 0); // nil
                let kept = elem.map(elem_value_type);
                for ty in types.into_iter().rev() {
                    // Beside a `null`, a collection is kept in an object.
                    if is_collection(ty) && kept.is_some_and(|kept| !is_kept_alike(ty, kept)) {
                        self.pop_rooted(Reg::X1);
                        self.push_rooted(Reg::X0); // the rest of the list
                        self.asm.mov_reg(Reg::X0, Reg::X1);
                        self.emit_box_nullable(ty);
                        self.pop_rooted(Reg::X1);
                        self.push_rooted(Reg::X0);
                        self.asm.mov_reg(Reg::X0, Reg::X1);
                    }
                    self.emit_cons_cell();
                }
                Ok(match elem {
                    Some(elem) => ValueType::List(elem),
                    None => ValueType::EmptyList,
                })
            }
            Expr::SetLiteral { elements, span } => self.set_literal(elements, *span),
            Expr::Match {
                scrutinee,
                arms,
                span,
            } => self.emit_match(scrutinee, arms, *span, None),
            Expr::MapLiteral { entries, .. } => self.map_literal(entries),
            // Nominal construction `#Point(3, 4)`.
            Expr::RecordConstructor {
                name,
                arguments,
                span,
            } => {
                // A declaration whose layout depends on its arguments always
                // goes through the inference below, even after one
                // instantiation has been interned under the same name --
                // otherwise `#Pair(true, 1)` would be checked against whatever
                // `#Pair(1.5, 2.5)` made of it.
                let inferred = self
                    .generic_records
                    .with(name.as_str())
                    .any(|record| record.fields.len() == arguments.len());
                let concrete = if inferred {
                    None
                } else {
                    self.records
                        .places(name.as_str())
                        .find(|place| self.records[*place].usable)
                };
                let Some(index) = concrete else {
                    // A generic record's constructor pins its parameters down
                    // by what it is given: the arguments' own types become the
                    // instantiation's field types.
                    if let Some(GenericRecord {
                        fields: declared, ..
                    }) = self
                        .generic_records
                        .with(name.as_str())
                        .find(|record| record.fields.len() == arguments.len())
                        .cloned()
                    {
                        let mut typed = Vec::with_capacity(arguments.len());
                        let mut parts = Vec::with_capacity(arguments.len());
                        for (argument, (field, annotation)) in arguments.iter().zip(&declared) {
                            let given = self.expression(argument)?;
                            let ty = kept_in_field(given, annotation);
                            if ty != given {
                                self.emit_box_nullable(given);
                            }
                            if ty == ValueType::Unit || ty == ValueType::Never {
                                return Err(unsupported(
                                    argument.span(),
                                    "a record field of this type",
                                ));
                            }
                            typed.push((field.clone(), ty));
                            parts.push(self.push_part(ty));
                        }
                        let index = self.constructed_record(name, typed.clone(), *span);
                        // The functions become some a call of the field reaches.
                        let fields = self.records[index as usize].fields.clone();
                        for ((_, given), (_, kept)) in typed.into_iter().zip(fields) {
                            self.merge_types(given, kept);
                        }
                        self.emit_object_of(&parts);
                        return Ok(ValueType::Record(index));
                    }
                    return Err(unsupported(*span, &format!("record `{name}`")));
                };
                let fields = self.records[index].fields.clone();
                if fields.len() != arguments.len() {
                    return Err(Diagnostic::compile(
                        *span,
                        format!(
                            "{name} expects {} fields but got {}",
                            fields.len(),
                            arguments.len()
                        ),
                    ));
                }
                let mut parts = Vec::with_capacity(fields.len());
                for (argument, (_, expected)) in arguments.iter().zip(fields.iter()) {
                    let ty = self.expression(argument)?;
                    let ty = self.unbox_nullable_for(ty, *expected);
                    if !self.fits(ty, *expected) {
                        return Err(unsupported(argument.span(), "a record field of this type"));
                    }
                    parts.push(self.push_part(ty));
                }
                self.emit_object_of(&parts);
                Ok(ValueType::Record(index as u32))
            }
            // Structural literal `record { x: 1; y: 2 }`: the shape
            // is interned so equal shapes share one type.
            Expr::RecordLiteral { fields, .. } => {
                let mut typed = Vec::with_capacity(fields.len());
                let mut parts = Vec::with_capacity(fields.len());
                for (field_name, value) in fields {
                    let ty = self.expression(value)?;
                    if ty == ValueType::Unit || ty == ValueType::Never {
                        return Err(unsupported(value.span(), "a record field of this type"));
                    }
                    typed.push((field_name.clone(), ty));
                    parts.push(self.push_part(ty));
                }
                let index = self.intern_structural_record(typed);
                self.emit_object_of(&parts);
                Ok(ValueType::Record(index))
            }
            Expr::FieldAccess {
                target,
                field,
                span,
            } => {
                if field.starts_with('_') {
                    let ty = self.static_type_under(target, &mut Vec::new(), 0);
                    if let Some(read) = self.tuple_part(target, field, ty) {
                        return self.expression(&read);
                    }
                }
                if let Some(ty) = self.field_in_parts(target, field) {
                    return Ok(ty);
                }
                let target_ty = self.present_expression(target)?;
                if target_ty == ValueType::Never {
                    return Ok(target_ty);
                }
                let ValueType::Record(index) = target_ty else {
                    return Err(Diagnostic::compile(
                        *span,
                        format!(
                            "no field `{field}` here; if `{field}` is a method, call it as `{field}()`"
                        ),
                    ));
                };
                let info = &self.records[index as usize];
                let Some(position) = info
                    .fields
                    .iter()
                    .position(|(field_name, _)| field_name == field)
                else {
                    return Err(unsupported(*span, &format!("field `{field}`")));
                };
                let ty = info.fields[position].1;
                // Every record slot is a heap pointer (M6), so the read goes
                // through the load barrier; the scalar inside its box is
                // then a plain unbarriered load.
                self.emit_load_field(Reg::X0, (position * 8) as u32, ty);
                Ok(ty)
            }
            Expr::Call { .. } if let Some(lookup) = self.noted_lookup(expr) => {
                self.expression_inner(&lookup)
            }
            Expr::Call { span, .. } if let Some((_, body, _)) = inlined_call(expr) => {
                self.emit_inlined(body, *span, None)
            }
            Expr::Call {
                type_args: _,
                callee,
                arguments,
                span,
            } => {
                if let Some(ty) = self.call_in_loop(expr)? {
                    return Ok(ty);
                }
                if let Expr::Identifier { name, span } = callee.as_ref()
                    && let Some(what) = name.strip_prefix(UNSUPPORTED_PREFIX)
                {
                    return Err(unsupported(*span, what));
                }
                if let Some(builtin) = self.builtin_behind_instance(expr, &mut Vec::new(), 0) {
                    return self.expression(&builtin);
                }
                if let Some(resolved) = self.resolve_curried_builtin(expr) {
                    return self.expression(&resolved);
                }
                if let Some(bound) = self.bind_function_arguments(expr) {
                    return self.expression(&bound);
                }
                if let Some(curried) = curried_cons(callee, arguments, *span) {
                    return self.expression(&curried);
                }
                if matches!(
                    callee.as_ref(),
                    Expr::Identifier { .. } | Expr::FieldAccess { .. }
                ) && let Some(applied) = self.closure_call(callee, arguments, &mut Vec::new(), 0)
                {
                    return self.expression(&applied);
                }
                // Curried builtins: the callee is itself a call, so the
                // whole thing reads `f(a)(b)`. The language has no general
                // first-class application in this backend yet, but several
                // builtins are *defined* in curried form, and the x86-64
                // backend recognises them the same way -- by matching the
                // shape rather than by building closures.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: first_args,
                        ..
                    } = callee.as_ref()
                    && first_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && name == "assertResult"
                {
                    return self.emit_assert_result(&first_args[0], &arguments[0], *span);
                }
                // `map(list, f)` -- the same operation as the curried form,
                // with both arguments at once.
                if arguments.len() == 2
                    && let Expr::Identifier { name, .. } = callee.as_ref()
                    && name == "map"
                    // The builtin's shape is `map(list, f)`. A *function* first
                    // means this is something else called `map` -- a `Functor`
                    // instance's own `map(f, xs)`, say -- so leave it to the
                    // function resolution below.
                    && self.lambda_argument(&arguments[0]).is_none()
                    && let Some((params, body)) = self.lambda_argument(&arguments[1])
                    && params.len() == 1
                {
                    return self.emit_list_map(&arguments[0], &params[0], &body, *span);
                }
                // Curried `foldLeft(list)(init)(f)` -- which is also what
                // `xs reduce init => r + e` desugars to -- with a lambda
                // literal for f.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: with_initial,
                        arguments: initial_args,
                        ..
                    } = callee.as_ref()
                    && initial_args.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = with_initial.as_ref()
                    && list_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && name == "foldLeft"
                    && let Some((params, body)) = self.lambda_argument(&arguments[0])
                    && params.len() == 2
                {
                    return self.emit_list_fold_left(Fold {
                        list: &list_args[0],
                        initial: &initial_args[0],
                        acc: &params[0],
                        element: &params[1],
                        body: &body,
                        span: *span,
                    });
                }
                // Curried `map(list)(f)`: the list's element type gives the
                // lambda's parameter type, so the body can be compiled straight
                // into the loop. The lambda is either written here or passed in
                // under a name, which is how a higher-order def hands its own
                // function parameter on.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = callee.as_ref()
                    && list_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && matches!(name.as_str(), "map" | "__mapped" | "__filtered")
                    && let Some((params, body)) = self.lambda_argument(&arguments[0])
                    && params.len() == 1
                {
                    if name == "__filtered" {
                        return self.emit_list_filter(&list_args[0], &params[0], &body);
                    }
                    return self.emit_list_map(&list_args[0], &params[0], &body, *span);
                }
                // Curried `cons(head)(tail)` — the list prepend
                // builtin.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: head_args,
                        ..
                    } = callee.as_ref()
                    && head_args.len() == 1
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "cons")
                {
                    let head_ty = self.expression(&head_args[0])?;
                    let Some(elem) = list_elem_of(head_ty) else {
                        return Err(unsupported(
                            head_args[0].span(),
                            "a list element of this type",
                        ));
                    };
                    let head = self.push_part(head_ty);
                    let tail_ty = self.present_expression(&arguments[0])?;
                    let Some(list) = self.merge_types(tail_ty, ValueType::List(elem)) else {
                        return Err(unsupported(arguments[0].span(), "consing onto this value"));
                    };
                    self.emit_cons_of(head);
                    return Ok(list);
                }
                // A generic enum's constructor: `Some(v)`.
                if let Expr::Identifier { name, .. } = callee.as_ref()
                    && let Some((enum_index, tag, arity)) = self.enum_variant(name)
                {
                    if arity != arguments.len() {
                        return Err(Diagnostic::compile(
                            *span,
                            format!(
                                "{name} carries {arity} field(s) but got {}",
                                arguments.len()
                            ),
                        ));
                    }
                    return self.emit_enum_value(enum_index, tag, arguments, *span);
                }
                // Method-style builtin call `target.method(args)`:
                // dispatch as `method(target, args)`.
                // `dict.show(x)` on a dictionary-bound name: the field names a
                // lambda, so the call is that lambda inlined here.
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref()
                    && let Expr::Identifier { name, .. } = target.as_ref()
                    && let Some(mapping) = self.lookup_dict(name)
                {
                    let Some((_, index)) = mapping.iter().find(|(f, _)| f == field) else {
                        return Err(unsupported(
                            *span,
                            &format!("field `{field}` on this dictionary"),
                        ));
                    };
                    let index = *index;
                    // A function-typed *record* field is called as a method:
                    // `s.to_string()` passes the record itself as the `this`
                    // the lambda declares. A dictionary's field takes only
                    // what the call site writes, so the receiver is prepended
                    // exactly when the arities say it is expected.
                    if self.lambdas[index].0.len() == arguments.len() + 1 {
                        let mut with_receiver = Vec::with_capacity(arguments.len() + 1);
                        with_receiver.push((**target).clone());
                        with_receiver.extend(arguments.iter().cloned());
                        return self.emit_inline_lambda_call(index, &with_receiver, *span);
                    }
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref()
                    && let Some(builtin) = self.array_method(target, field, arguments, *span)
                {
                    return self.expression(&builtin);
                }
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref() {
                    // Resolve the receiver before accepting a built-in.
                    // Its cached code depends on the same extension lookup.
                    use generator_object::BindingFact;
                    let mut all = Vec::with_capacity(arguments.len() + 1);
                    all.push((**target).clone());
                    all.extend(arguments.iter().cloned());
                    // `xs.foldLeft(init, (acc, x) => ...)`: the builtin's
                    // two-argument method form, compiled as the curried one.
                    if field == "foldLeft"
                        && arguments.len() == 2
                        && !matches!(
                            self.static_type_under(target, &mut Vec::new(), 0),
                            Some(ty) if !matches!(
                                without_null(ty),
                                ValueType::List(_) | ValueType::EmptyList | ValueType::Never
                            )
                        )
                        && let Some((params, body)) = self.lambda_argument(&arguments[1])
                        && params.len() == 2
                    {
                        return self.emit_list_fold_left(Fold {
                            list: target,
                            initial: &arguments[0],
                            acc: &params[0],
                            element: &params[1],
                            body: &body,
                            span: *span,
                        });
                    }
                    // An extension on the receiver's own type wins over a
                    // builtin of the same name: `std.list`'s `.reverse()`
                    // on a list, and `std.result`'s `.contains(x)` on a
                    // `Result`, while a string keeps the builtin.
                    if let Some(key) = self.extension_type_key_of(target)
                        && key != "String"
                    {
                        let mangled = format!("__ext_{key}_{field}");
                        if self.binding_query(BindingFact::Function(all.len()), &mangled) {
                            // Object capture verifies that this selected
                            // method has a matching dependency record.
                            return self.function_call(&mangled, &all, *span);
                        }
                    }
                    // `s.add(x)` on a set is `Set#add(s, x)`: the bare name
                    // means something else on a list or a map.
                    if field == "add"
                        && all.len() == 2
                        && self.extension_type_key_of(target).as_deref() == Some("Set")
                        && let Some(ty) = self.builtin_call("Set#add", &all, *span)?
                    {
                        return Ok(ty);
                    }
                    if let Some(ty) = self.builtin_call(field, &all, *span)? {
                        return Ok(ty);
                    }
                    // Include both the plain-name probe and the receiver
                    // lookup in the object's positive and negative edges.
                    // A method that is not a builtin is a function taking the
                    // receiver first -- which is what an extension method on
                    // an enum is left as when its name is also a builtin's
                    // (`Result`'s `getOrElse` and a map's are both spelled
                    // that way, with different arities).
                    if self.binding_query(BindingFact::Function(all.len()), field) {
                        return self.function_call(field, &all, *span);
                    }
                    // An extension method declared on more than one type is
                    // left as a method call by the shared desugar, because a
                    // name alone does not say which extension is meant. The
                    // receiver's type does: `Result`'s `getOrElse` and
                    // `Option`'s are two functions, and this picks between
                    // them the way the checker does.
                    if let Some(key) = self.extension_type_key_of(target) {
                        let mangled = format!("__ext_{key}_{field}");
                        if self.binding_query(BindingFact::Function(all.len()), &mangled) {
                            return self.function_call(&mangled, &all, *span);
                        }
                    }
                    // An element of an array that nothing is ever put into:
                    // getting it fails, and nothing is known of its functions.
                    if self.static_type_under(target, &mut Vec::new(), 0) == Some(ValueType::Never)
                    {
                        return self.expression(target);
                    }
                    return Err(unsupported(*span, &format!("method `{field}`")));
                }
                // `myFoldLeft(list)(z)(f)`: a def whose body is a chain of
                // lambdas, applied all the way down.
                if let Some(result) = self.curried_generic_call(callee, arguments, *span) {
                    return result;
                }
                // An immediately applied lambda literal, `((x) => x + 1)(3)`.
                if let Expr::Lambda { params, body, .. } = callee.as_ref() {
                    let index = self.intern_lambda(params.clone().into(), body.as_ref().clone());
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                // `outer(2)(3)` where `outer` is a lambda returning a
                // lambda: bind the inner one the way a `val` would, then
                // apply it. The binding path already knows how to carry the
                // captures (`returned_lambda_binding`); this is the same
                // thing without a name in between.
                if let Expr::Call { .. } = callee.as_ref()
                    && let Some(index) = self.returned_lambda_binding(callee)?
                {
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    if let Some(applied) = apply_inside(callee, arguments, *span) {
                        return self.expression(&applied);
                    }
                    if let Some(applied) = self.closure_call(callee, arguments, &mut Vec::new(), 0)
                    {
                        return self.expression(&applied);
                    }
                    return Err(unsupported(*span, "calling a non-identifier"));
                };
                // A name bound to a lambda shadows the function table, the
                // same way a local shadows a top-level definition.
                if let Some(index) = self.lookup_lambda(name) {
                    return self.emit_inline_lambda_call(index, arguments, *span);
                }
                // An alias stands for whatever name it was bound to.
                if let Some(target) = self.lookup_alias(name) {
                    let callee = Expr::Identifier {
                        name: target,
                        span: *span,
                    };
                    return self.expression(&Expr::Call {
                        type_args: Default::default(),
                        callee: Box::new(callee),
                        arguments: arguments.clone(),
                        span: *span,
                    });
                }
                // Three map builtins have no free-standing form in the
                // language: `get(m, k)` is an undefined variable, and only `Map#get(m, k)` and `m.get(k)` exist.
                // The method form reaches `builtin_call` with the same bare
                // name, so the two are told apart here -- by the callee being
                // a plain identifier -- rather than inside the dispatch.
                if matches!(name.as_str(), "get" | "containsKey" | "containsValue") {
                    if self.function_exists(name, arguments.len()) {
                        return self.function_call(name, arguments, *span);
                    }
                    return Err(Diagnostic::compile(
                        *span,
                        format!("undefined variable `{name}`"),
                    ));
                }
                let name = self.array_builtin_behind(name, arguments).unwrap_or(name);
                // Builtins first.
                if let Some(ty) = self.builtin_call(name, arguments, *span)? {
                    return Ok(ty);
                }
                self.function_call(name, arguments, *span)
            }
            Expr::If {
                condition,
                then_branch,
                else_branch: Some(else_branch),
                span,
            } => self.emit_if(condition, then_branch, else_branch, *span, None),
            Expr::Block { expressions, .. } => self.emit_block(expressions, None),
            Expr::Lambda { .. } => self.emit_function_value(expr),

            Expr::VarDecl { .. }
            | Expr::DefDecl { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeAlias { .. } => {
                self.statement(expr)?;
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(ValueType::Unit)
            }
            other => Err(unsupported(other.span(), "this expression")),
        }
    }

    /// An `if` whose value is wanted, in x0 or in parts.
    fn emit_if(
        &mut self,
        condition: &Expr,
        then_branch: &Expr,
        else_branch: &Expr,
        span: Span,
        into: Option<&Rc<generator_escape::ValueInParts>>,
    ) -> Result<ValueType, Diagnostic> {
        // A condition settled while compiling takes only its own
        // branch. The other one is unreachable for *this*
        // specialisation, and compiling it anyway is what refuses a
        // generic helper written as `if (isEmpty(xs)) xs else
        // <something about head(xs)>` when it is called with `[]`.
        if let Some(taken) = self.static_condition(condition, &mut Vec::new(), 0) {
            return self.expression_into(if taken { then_branch } else { else_branch }, into);
        }
        let else_label = self.asm.new_label();
        let end_label = self.asm.new_label();
        self.emit_branch_unless(condition, else_label)?;
        // The only way to the other branch is from here, unless the
        // condition has parts that branch themselves.
        let held = match condition {
            Expr::Binary {
                op: BinaryOp::LogicalAnd | BinaryOp::LogicalOr,
                ..
            }
            | Expr::Unary { .. } => Held::default(),
            _ => self.held_here(),
        };
        let then_ty = self.expression_into(then_branch, into)?;
        self.asm.branch(end_label, BranchKind::Unconditional);
        self.asm.bind(else_label);
        self.hold_on(held);
        let else_ty = self.expression_into(else_branch, into)?;
        let merged = self
            .merge_types(then_ty, else_ty)
            .ok_or_else(|| unsupported(span, "if branches with different types"))?;
        self.emit_join(&[(end_label, then_ty)], else_ty, merged);
        Ok(merged)
    }

    /// A block in expression position: statements, then the value of the final
    /// expression (the enum lowering leans on this shape heavily).
    fn emit_block(
        &mut self,
        expressions: &[Expr],
        into: Option<&Rc<generator_escape::ValueInParts>>,
    ) -> Result<ValueType, Diagnostic> {
        let Some((last, init)) = expressions.split_last() else {
            self.asm.mov_imm64(Reg::X0, 0);
            return Ok(ValueType::Unit);
        };
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.collect_block_widenings(expressions);
        let mut ends = false;
        for (at, expression) in init.iter().enumerate() {
            self.declares_parts = self.is_declared_in_parts(expression, &expressions[at + 1..]);
            self.statement(expression)?;
            ends = self.never_passes(expression, &mut Vec::new(), 0);
            if ends {
                break;
            }
        }
        let ty = if ends {
            ValueType::Never
        } else {
            let ty = self.expression_into(last, into)?;
            self.emit_look_after(last.span());
            ty
        };
        self.pending_widenings.pop();
        self.pop_binding_scopes();
        // The block's value is already in x0 and nothing allocates
        // between here and its use, so dropping the block's roots
        // now is safe (and the slots themselves are dead).
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        Ok(ty)
    }

    /// The text of `pieces` one after another, as a new string in x0. Every
    /// piece is evaluated first, so the string is allocated once, at its final
    /// length. Integers stay numbers until then and are written into the stack.
    fn emit_joined_text(&mut self, pieces: &[TextPiece]) -> Result<ValueType, Diagnostic> {
        /// `add_reg_sp_imm` reaches 4095 bytes.
        const MAX_INTEGERS: usize = 64;
        const DIGITS: u32 = 32;
        enum Part {
            Literal {
                offset: usize,
                length: usize,
            },
            /// A frame slot that holds the string.
            Text(u32),
            /// A frame slot that holds the integer, then its number of digits.
            Integer(u32),
        }
        let mark = self.open_temp_roots();
        let locals = self.next_local_offset;
        let mut parts = Vec::new();
        let mut integers = 0;
        let mut literal = String::new();
        for (index, piece) in pieces.iter().enumerate() {
            let hole = match piece {
                TextPiece::Literal(text) => {
                    literal.push_str(text);
                    None
                }
                TextPiece::Value(value) => match self.static_double_of(value) {
                    Some(number) => {
                        literal.push_str(&format_double(number));
                        None
                    }
                    None => Some(*value),
                },
            };
            if !literal.is_empty() && (hole.is_some() || index + 1 == pieces.len()) {
                let length = literal.len();
                let offset = self.asm.intern_string_object(&literal);
                parts.push(Part::Literal { offset, length });
                literal.clear();
            }
            let Some(value) = hole else {
                continue;
            };
            let ty = self.expression(value)?;
            if ty == ValueType::Int && integers < MAX_INTEGERS {
                integers += 1;
                let slot = self.reserve_locals(8);
                self.store_slot(Reg::X0, slot);
                parts.push(Part::Integer(slot));
                continue;
            }
            self.emit_value_to_str(ty, "string interpolation of", value.span())?;
            let slot = self.reserve_locals(8);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
            parts.push(Part::Text(slot));
        }

        // Where the digits of integer `index` end, above the stack pointer.
        let digits_end = |index: usize| (integers - index) as u32 * DIGITS;
        match parts.as_slice() {
            [] => self.emit_interned_string(""),
            [Part::Literal { offset, .. }] => {
                self.asm.load_rodata_address(Reg::X0, *offset);
                self.emit_heap_string_copy();
            }
            [Part::Text(slot)] => self.load_slot(Reg::X0, *slot),
            parts => {
                let mut fixed = 0;
                for part in parts {
                    match part {
                        Part::Literal { length, .. } => fixed += length,
                        Part::Text(_) => {}
                        Part::Integer(slot) => {
                            self.asm.sub_sp_imm(DIGITS);
                            self.load_slot(Reg::X0, *slot);
                            self.asm.emit_int_digits(false);
                            self.asm.add_reg_sp_imm(Reg::X2, DIGITS);
                            self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
                            self.store_slot(Reg::X2, *slot);
                        }
                    }
                }
                self.asm.mov_imm64(Reg::X2, fixed as u64);
                for part in parts {
                    match part {
                        Part::Literal { .. } => continue,
                        Part::Text(slot) => {
                            self.load_slot(Reg::X1, *slot);
                            self.asm.ldr_imm(Reg::X1, Reg::X1, 0);
                        }
                        Part::Integer(slot) => self.load_slot(Reg::X1, *slot),
                    }
                    self.asm.add_reg(Reg::X2, Reg::X2, Reg::X1);
                }
                self.emit_alloc_raw_string(Reg::X2); // x5 = result, x2 kept
                self.asm.str_imm(Reg::X2, Reg::X5, 0);
                self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
                let mut integer = 0;
                for part in parts {
                    match part {
                        Part::Literal { offset, length } => {
                            self.asm.load_rodata_address(Reg::X6, *offset);
                            self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
                            self.asm.mov_imm64(Reg::X2, *length as u64);
                        }
                        Part::Text(slot) => {
                            self.load_slot(Reg::X6, *slot);
                            self.asm.ldr_imm(Reg::X2, Reg::X6, 0);
                            self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
                        }
                        Part::Integer(slot) => {
                            self.load_slot(Reg::X2, *slot);
                            self.asm.add_reg_sp_imm(Reg::X6, digits_end(integer));
                            self.asm.sub_reg(Reg::X6, Reg::X6, Reg::X2);
                            integer += 1;
                        }
                    }
                    self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
                }
                self.asm.mov_reg(Reg::X0, Reg::X5);
                if integers != 0 {
                    self.asm.add_sp_imm(digits_end(0));
                }
            }
        }
        self.close_temp_roots(mark);
        self.release_locals_to(locals);
        Ok(ValueType::Str)
    }

    /// `FileOutput#write`/`FileOutput#append`(path, content): x0 is
    /// the NUL-terminated path and the content object is rooted
    /// on the stack. Opens with
    /// `O_WRONLY|O_CREAT|` (`O_TRUNC` or `O_APPEND`), writes the
    /// content bytes, then closes -- aborting with a source-located
    /// message on any syscall failure (M14, issue #538).
    fn emit_file_write(&mut self, append: bool) {
        self.asm.os_open_arguments(if append {
            OpenFor::Appending
        } else {
            OpenFor::Writing
        });
        self.emit_path_call(OsCall::Open, &[Reg::X0]);
        self.emit_abort_if_os_failed("failed to open file");
        self.asm.mov_reg(Reg::X3, Reg::X0); // fd
        self.pop_rooted(Reg::X0); // content object
        self.emit_string_write();
        self.emit_abort_after("failed to write file", |emitter| {
            emitter.asm.mov_reg(Reg::X0, Reg::X3);
            emitter.emit_os_call(OsCall::Close);
        });

        self.asm.mov_reg(Reg::X0, Reg::X3); // fd
        self.emit_os_call(OsCall::Close);
        self.emit_abort_if_os_failed("failed to close file");

        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// Write the string object in x0 to the descriptor in x3, which is kept.
    /// The caller looks whether that failed.
    fn emit_string_write(&mut self) {
        if !self.emit_gen_string_write(Reg::X3) {
            self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
            self.asm.add_reg_imm(Reg::X1, Reg::X0, 8); // bytes
            self.asm.mov_reg(Reg::X0, Reg::X3);
            self.asm.os_call(OsCall::Write);
        }
    }

    /// `FileInput#all`(path): opens the NUL-terminated path in x0 with
    /// `O_RDONLY`, reads to the end of the file and closes it.
    fn emit_file_read_all(&mut self) {
        self.asm.os_open_arguments(OpenFor::Reading);
        self.emit_path_call(OsCall::Open, &[Reg::X0]);
        self.emit_abort_if_os_failed("failed to open file");
        self.emit_read_fd_to_string(true);
    }

    /// Read the descriptor in x0 into a fresh string, returned in x0.
    /// Close owned file descriptors and leave standard input open.
    fn emit_read_fd_to_string(&mut self, close_fd: bool) {
        const FIRST_CAP: u64 = 1_048_576;
        if self.gc_gen.is_some() {
            self.emit_generational_read_fd_to_string(FIRST_CAP, close_fd);
            return;
        }

        // The read buffer is a real GC object (a header + RAW_BYTES payload
        // the sweep can walk) shaped like a string: length slot at [x5],
        // bytes from [x5 + 8]. It doubles whenever it is full. While reading,
        // the stack holds, from the top: the buffer, rooted; the bytes read so
        // far; the capacity; the descriptor.
        let [rooted, done, cap, fd] = [0, 1, 2, 3].map(|slot| slot * M::PUSH_STRIDE);
        self.asm.push(Reg::X0); // fd
        self.asm.mov_imm64(Reg::X2, FIRST_CAP);
        self.asm.push(Reg::X2); // capacity
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.push(Reg::X0); // bytes read so far
        self.emit_alloc_raw_string(Reg::X2); // x5 = buffer
        self.push_rooted(Reg::X5);

        let read = self.asm.new_label();
        let full = self.asm.new_label();
        let read_done = self.asm.new_label();
        self.asm.bind(read);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, done);
        self.asm.ldr_imm(Reg::X2, Reg::X4, cap);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X3);
        self.asm.branch(full, BranchKind::CompareZero(Reg::X2));
        self.asm.ldr_imm(Reg::X1, Reg::X4, rooted);
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8);
        self.asm.add_reg(Reg::X1, Reg::X1, Reg::X3);
        self.asm.ldr_imm(Reg::X0, Reg::X4, fd);
        self.asm.os_call(OsCall::Read);
        self.emit_abort_after("failed to read file", |emitter| {
            if close_fd {
                emitter.asm.add_reg_sp_imm(Reg::X4, 0);
                emitter.asm.ldr_imm(Reg::X0, Reg::X4, fd);
                emitter.asm.os_call(OsCall::Close);
            }
        });
        self.asm.branch(read_done, BranchKind::CompareZero(Reg::X0));
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X4, done);
        self.asm.add_reg(Reg::X3, Reg::X3, Reg::X0);
        self.asm.str_imm(Reg::X3, Reg::X4, done);
        self.asm.branch(read, BranchKind::Unconditional);

        self.asm.bind(full);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, cap);
        self.asm.lsl_imm(Reg::X2, Reg::X2, 1);
        self.asm.str_imm(Reg::X2, Reg::X4, cap);
        self.emit_alloc_raw_string(Reg::X2); // x5 = the larger buffer
        self.pop_rooted(Reg::X6);
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.push_rooted(Reg::X5);
        self.asm.branch(read, BranchKind::Unconditional);

        self.asm.bind(read_done);
        if close_fd {
            self.asm.add_reg_sp_imm(Reg::X4, 0);
            self.asm.ldr_imm(Reg::X0, Reg::X4, fd);
            self.asm.os_call(OsCall::Close);
            self.emit_abort_if_os_failed("failed to close file");
        }
        // The buffer is a heap object waiting across the result's
        // allocation, so its stack slot is a root for that window.
        self.asm.add_reg_sp_imm(Reg::X4, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X4, done);
        self.emit_alloc_raw_string(Reg::X2); // x5 = result object
        self.pop_rooted(Reg::X6); // read buffer
        self.asm.pop(Reg::X2); // bytes read

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.add_sp_imm(2 * M::PUSH_STRIDE); // capacity, fd
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `FileOutput#delete`(path): unlinks the NUL-terminated path
    /// (rodata, `path_offset`). Tolerates a missing file (`ENOENT`,
    /// errno 2) as success, since the file is gone
    /// either way; any other failure
    /// aborts with a source-located message (M14, issue #538).
    fn emit_file_delete(&mut self) {
        self.emit_path_call(OsCall::Unlink, &[Reg::X0]);
        let ok = self.asm.new_label();
        self.asm.os_branch_if_ok(ok);
        self.asm.os_branch_if_error(OsError::NotFound, ok);
        self.emit_call_error("failed to delete file");
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#mkdir`(path): mkdir syscall on the NUL-terminated path
    /// (rodata, `path_offset`) with mode `0o755`. Aborts with a
    /// source-located message on any failure, an
    /// already-existing path included (M15, issue #538).
    fn emit_dir_mkdir(&mut self) {
        self.asm.os_mkdir_arguments();
        self.emit_path_call(OsCall::Mkdir, &[Reg::X0]);
        self.emit_abort_if_os_failed("failed to create directory");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#mkdirs` per-prefix step: mkdir syscall on the
    /// NUL-terminated path (rodata, `path_offset`), tolerating
    /// `EEXIST` (errno 17) as success -- an intermediate or final
    /// directory may already exist. Aborts with a source-located
    /// message on any other failure. Does not set a return value;
    /// callers run this once per `/`-separated prefix and set the
    /// `Unit` result after the last one (M15, issue #538).
    fn emit_dir_mkdir_tolerating_eexist(&mut self) {
        self.asm.os_mkdir_arguments();
        self.emit_path_call(OsCall::Mkdir, &[Reg::X0]);
        let ok = self.asm.new_label();
        self.asm.os_branch_if_ok(ok);
        self.asm.os_branch_if_error(OsError::AlreadyExists, ok);
        self.emit_call_error("failed to create directory");
        self.asm.bind(ok);
    }

    /// `Dir#delete`(path): rmdir syscall on the NUL-terminated path
    /// (rodata, `path_offset`). Aborts with a source-located message
    /// on any failure, a non-empty or missing directory included (M15, issue
    /// #538).
    fn emit_dir_delete(&mut self) {
        self.emit_path_call(OsCall::Rmdir, &[Reg::X0]);
        self.emit_abort_if_os_failed("failed to delete directory");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Dir#isDirectory` and `Dir#isFile`: whether the path in x0 stats to
    /// a file of the given type. A path that does not stat at all, such as
    /// a missing one, answers false rather than aborting.
    fn emit_dir_stat_kind_is(&mut self, kind: FileKind) {
        self.asm.mov_reg(Reg::X7, Reg::X0); // the path, past the buffer setup

        // A transient syscall buffer, so it lives on the machine stack, not
        // in the GC heap: the collector's sweep walks a region block by
        // block through object headers, and a raw header-less block would
        // desynchronise that walk.
        self.asm.sub_sp_imm(M::STAT_BUFFER_BYTES);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        let path = self.asm.os_stat_arguments(Reg::X7, Reg::X6);
        self.emit_path_call(OsCall::Stat, &[path]);

        let success = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.os_branch_if_ok(success);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(success);
        self.asm.os_compare_stat_kind(Reg::X6, kind);
        self.asm.cset(Reg::X0, Cond::Eq);
        self.asm.bind(done);
        self.asm.add_sp_imm(M::STAT_BUFFER_BYTES);
    }

    /// `Dir#move`(source, target): rename syscall on the two
    /// NUL-terminated paths (rodata, `source_offset`/`target_offset`).
    /// Aborts with a source-located message on any failure
    /// (M15, issue #538).
    fn emit_dir_move(&mut self) {
        self.emit_path_call(OsCall::Rename, &[Reg::X0, Reg::X1]);
        self.emit_abort_if_os_failed("failed to move path");
        self.asm.mov_imm64(Reg::X0, 0); // Unit
    }

    /// `Environment#exists`(key): walks the NUL-terminated `envp`
    /// array (x23, captured from dyld's `LC_MAIN` entry) looking for
    /// an entry whose `"KEY="` prefix matches `key`. Each `envp`
    /// entry is a NUL-terminated C string `"KEY=VALUE"`; a match
    /// means the first `key.len()` bytes equal `key` and the very
    /// next byte is `'='` (so `"FOO"` doesn't spuriously match an
    /// entry for `"FOOBAR"`) (M16, issue #538).
    /// Find the environment entry whose name is the `x10` bytes at `x9`,
    /// leaving a pointer to the byte after its `=` in x0, or 0 when there is
    /// no such variable.
    ///
    /// The key comes in as a pointer and a length rather than as text, so a
    /// name computed at run time -- `env_or(name)` reading its own parameter --
    /// searches the same way a literal one does.
    fn emit_environment_lookup(&mut self) {
        let environment = self.asm.environment(Reg::X6);
        self.asm.mov_reg(Reg::X6, environment); // cursor
        self.asm.mov_reg(Reg::X4, Reg::X9); // key bytes, kept for each entry
        self.asm.mov_reg(Reg::X5, Reg::X10); // key length
        let loop_start = self.asm.new_label();
        let try_match = self.asm.new_label();
        let check_equals = self.asm.new_label();
        let advance_entry = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        let done = self.asm.new_label();

        self.asm.bind(loop_start);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 0); // entry ptr
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X7));
        self.asm.mov_reg(Reg::X8, Reg::X7); // entry byte cursor
        self.asm.mov_reg(Reg::X9, Reg::X4); // key byte cursor
        self.asm.mov_reg(Reg::X10, Reg::X5); // remaining length

        self.asm.bind(try_match);
        self.asm
            .branch(check_equals, BranchKind::CompareZero(Reg::X10));
        self.asm.ldrb_post_increment(Reg::X11, Reg::X8);
        self.asm.ldrb_post_increment(Reg::X12, Reg::X9);
        if M::ENVIRONMENT_IGNORES_CASE {
            for byte in [Reg::X11, Reg::X12] {
                self.emit_ascii_lowercase(byte);
            }
        }
        self.asm.cmp_reg(Reg::X11, Reg::X12);
        self.asm
            .branch(advance_entry, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(try_match, BranchKind::Unconditional);

        self.asm.bind(check_equals);
        self.asm.ldrb(Reg::X11, Reg::X8); // peek, no advance
        self.asm.cmp_imm(Reg::X11, u32::from(b'='));
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));

        self.asm.bind(advance_entry);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // next envp slot
        self.asm.branch(loop_start, BranchKind::Unconditional);

        self.asm.bind(found);
        // x8 points at the `=`; the value starts after it.
        self.asm.add_reg_imm(Reg::X0, Reg::X8, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// Turn the byte in `byte` into lower case if it is an ASCII capital.
    fn emit_ascii_lowercase(&mut self, byte: Reg) {
        let done = self.asm.new_label();
        self.asm.cmp_imm(byte, u32::from(b'A'));
        self.asm.branch(done, BranchKind::Conditional(Cond::Cc));
        self.asm.cmp_imm(byte, u32::from(b'Z'));
        self.asm.branch(done, BranchKind::Conditional(Cond::Hi));
        self.asm.add_reg_imm(byte, byte, u32::from(b'a' - b'A'));
        self.asm.bind(done);
    }

    /// Leave the key of an `Environment#*` call in x9 (bytes) and x10 (length),
    /// whether it is written at the call site or computed.
    fn emit_environment_key(&mut self, key: &Expr) -> Result<(), Diagnostic> {
        if let Expr::String { value, .. } = key {
            let offset = self.asm.intern_rodata(value.as_bytes());
            self.asm.load_rodata_address(Reg::X9, offset);
            self.asm.mov_imm64(Reg::X10, value.len() as u64);
            return Ok(());
        }
        if self.expression(key)? != ValueType::Str {
            return Err(unsupported(
                key.span(),
                "an environment variable name that is not a string",
            ));
        }
        self.asm.ldr_imm(Reg::X10, Reg::X0, 0); // length
        self.asm.add_reg_imm(Reg::X9, Reg::X0, 8); // bytes
        Ok(())
    }

    /// `Time#nowMillis`(): milliseconds since the epoch.
    fn emit_time_now_millis(&mut self) {
        self.asm
            .os_wall_clock_millis(b"klassic: Time#nowMillis failed\n");
    }

    /// `Time#nanos`(): nanoseconds on a clock that only goes forward.
    fn emit_time_nanos(&mut self) {
        self.asm.os_monotonic_ns();
    }

    /// Whether `lhs + rhs` makes one list of two.
    fn joins_lists(&mut self, lhs: &Expr, rhs: &Expr) -> bool {
        let mut is_list = |operand| {
            self.static_type_under(operand, &mut Vec::new(), 0)
                .map(without_null)
                .is_some_and(|ty| matches!(ty, ValueType::List(_) | ValueType::EmptyList))
        };
        // The checker has seen to it that one is a list when the other is,
        // unless that is a string.
        is_list(lhs) && is_list(rhs)
    }

    /// `lhs < rhs` of two tuples, written as comparisons of their parts: the
    /// first ones that differ decide.
    fn compared_tuples(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
        span: Span,
    ) -> Option<Expr> {
        let strict = match op {
            BinaryOp::Less | BinaryOp::LessEqual => BinaryOp::Less,
            BinaryOp::Greater | BinaryOp::GreaterEqual => BinaryOp::Greater,
            _ => return None,
        };
        let ValueType::Enum(shape) =
            without_null(self.static_type_under(lhs, &mut Vec::new(), 0)?)
        else {
            return None;
        };
        let (enum_index, _) = self.enum_shapes.get(shape as usize)?;
        let name = self.generic_enums.get(*enum_index)?.0.clone();
        let parts: usize = name.strip_prefix("__Tuple")?.parse().ok()?;
        let (left, right) = (self.fresh_name(), self.fresh_name());
        let part = |of: &str, at: usize| {
            klassic_types::read_tuple_part(crate::en_ident(of, span), &name, &format!("_{at}"))
        };
        let compare = |at: usize, op: BinaryOp| {
            Some(Expr::Binary {
                lhs: Box::new(part(&left, at)?),
                op,
                rhs: Box::new(part(&right, at)?),
                span,
            })
        };
        let mut compared = compare(parts, op)?;
        for at in (1..parts).rev() {
            compared = crate::en_if(
                compare(at, BinaryOp::Equal)?,
                compared,
                compare(at, strict)?,
                span,
            );
        }
        Some(crate::en_block(
            vec![
                crate::en_vardecl(&left, lhs.clone(), span),
                crate::en_vardecl(&right, rhs.clone(), span),
                compared,
            ],
            span,
        ))
    }

    fn binary(
        &mut self,
        lhs: &Expr,
        op: BinaryOp,
        rhs: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        if op == BinaryOp::Add && (is_text(lhs) || is_text(rhs)) {
            let mut pieces = Vec::new();
            collect_text_pieces(lhs, &mut pieces);
            collect_text_pieces(rhs, &mut pieces);
            return self.emit_joined_text(&pieces);
        }
        if op == BinaryOp::Add && self.joins_lists(lhs, rhs) {
            let joined =
                crate::en_call("klassicBuiltinConcat", vec![lhs.clone(), rhs.clone()], span);
            return self.expression(&joined);
        }
        if let Some(compared) = self.compared_tuples(lhs, op, rhs, span) {
            return self.expression(&compared);
        }

        // Short-circuit logic first: rhs must not evaluate eagerly.
        if matches!(op, BinaryOp::LogicalAnd | BinaryOp::LogicalOr) {
            if self.static_condition(lhs, &mut Vec::new(), 0) == Some(op == BinaryOp::LogicalOr) {
                return self.expression(lhs);
            }
            let lhs_ty = self.present_expression(lhs)?;
            let end_label = self.asm.new_label();
            match op {
                BinaryOp::LogicalAnd => {
                    self.asm.branch(end_label, BranchKind::CompareZero(Reg::X0))
                }
                _ => self
                    .asm
                    .branch(end_label, BranchKind::CompareNonZero(Reg::X0)),
            }
            let rhs_ty = self.present_expression(rhs)?;
            self.asm.bind(end_label);
            if lhs_ty == ValueType::Never {
                return Ok(lhs_ty);
            }
            if lhs_ty != ValueType::Bool || !matches!(rhs_ty, ValueType::Bool | ValueType::Never) {
                return Err(unsupported(span, "logical operator on non-Bool operands"));
            }
            return Ok(ValueType::Bool);
        }

        if let Some(ty) = self.binary_of_registers(lhs, op, rhs)? {
            return Ok(ty);
        }

        // A literal, or an integer that nothing assigns, is as good read after
        // the right operand, and then needs no stack slot meanwhile.
        let simple_lhs = match lhs {
            Expr::Int { .. } => true,
            Expr::Identifier { name, .. } => {
                !self.is_ever_assigned(name)
                    && matches!(self.lookup(name), Some((_, ValueType::Int)))
            }
            _ => false,
        };
        let simple_rhs = self.plain_operand(rhs);
        let simple_lhs = simple_lhs && simple_rhs.is_none();
        let mut lhs_ty = if simple_lhs {
            ValueType::Int
        } else {
            self.expression(lhs)?
        };
        if let Some(rhs_ty) = simple_rhs
            && lhs_ty == rhs_ty
        {
            // Nothing can happen to x0 while the right operand is read.
            if lhs_ty == ValueType::Int
                && let Expr::Int { value, .. } = rhs
                && self.emit_division_by_constant(op, *value)
            {
                return Ok(ValueType::Int);
            }
            if let Expr::Int { value, .. } = rhs
                && let Ok(value @ 0..4096) = u32::try_from(*value)
                && let Some(ty) = self.emit_with_constant(op, lhs_ty, value)
            {
                return Ok(ty);
            }
            self.load_plain_operand(Reg::X1, rhs);
            return self.same_type_operation(op, lhs_ty, span);
        }
        // A heap-reference left operand (a string being concatenated, a
        // collection being compared) waits while the right operand is
        // evaluated, which can allocate -- root its slot for that window.
        let root_lhs = is_heap_pointer(lhs_ty);
        if root_lhs {
            self.push_rooted(Reg::X0);
        }
        let waiting = (!root_lhs && !simple_lhs).then(|| self.emit_wait(Reg::X0));
        let mut rhs_ty = self.expression(rhs)?;
        // `"n=" + 42` and `"ok=" + true`: appending to a string converts the
        // right operand. The
        // conversion allocates, so it happens while the left operand is still
        // parked as a root, before it is taken back.
        let text = op == BinaryOp::Add
            && [lhs_ty, rhs_ty]
                .iter()
                .any(|ty| without_null(*ty) == ValueType::Str);
        if text && rhs_ty != ValueType::Str {
            self.emit_value_to_str(rhs_ty, "appending", rhs.span())?;
            rhs_ty = ValueType::Str;
        }
        if op == BinaryOp::Add
            && rhs_ty == ValueType::Str
            && !matches!(rhs, Expr::String { .. } | Expr::StringInterpolation { .. })
        {
            self.emit_null_string_as_text();
        }
        self.asm.mov_reg(Reg::X1, Reg::X0);
        match lhs {
            Expr::Int { value, .. } if simple_lhs => {
                self.asm.mov_imm64(Reg::X0, *value as u64);
            }
            Expr::Identifier { name, .. } if simple_lhs => {
                let (slot, _) = self.lookup(name).expect("found above");
                self.load_slot(Reg::X0, slot);
            }
            _ => match waiting {
                Some(waiting) => self.emit_take_back(waiting, Reg::X0),
                None => self.pop_rooted(Reg::X0),
            },
        }
        // `42 + "px"` converts the left operand the same way.
        if text && (lhs_ty != ValueType::Str || may_answer_null(lhs)) {
            self.push_rooted(Reg::X1);
            self.emit_value_to_str(lhs_ty, "appending to", lhs.span())?;
            self.pop_rooted(Reg::X1);
            lhs_ty = ValueType::Str;
        }
        // A value that may be null, used as the value it is: `Map#get` answers
        // one, and `std.map`'s `mapValues` and `filterValues` do arithmetic on
        // the result. It arrives boxed, so unboxing it is what makes the two
        // sides the same type. A genuinely null operand stops the program.
        if !matches!(op, BinaryOp::Equal | BinaryOp::NotEqual) {
            for (ty, register) in [(&mut lhs_ty, Reg::X0), (&mut rhs_ty, Reg::X1)] {
                let ValueType::Nullable(elem) = *ty else {
                    continue;
                };
                let present = elem_value_type(elem);
                if is_boxed_scalar(present) {
                    self.emit_require_present(register, "null used as a value");
                    self.emit_unbox_scalar_in(register, present);
                    *ty = present;
                } else if is_collection(present) && op == BinaryOp::Add && !text {
                    self.emit_require_present(register, "null used as a value");
                    self.emit_unbox_operand(register, present);
                    *ty = present;
                } else if present == ValueType::Str && op != BinaryOp::Add {
                    self.emit_require_present(register, "a string operation was given null");
                    *ty = present;
                }
            }
        }
        if lhs_ty == ValueType::Never || rhs_ty == ValueType::Never {
            return Ok(ValueType::Never);
        }
        if !matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && (lhs_ty == ValueType::Null || rhs_ty == ValueType::Null)
        {
            self.emit_late_error("null used as a value");
            return Ok(ValueType::Never);
        }
        // An Int beside a Double takes part as the Double it equals.
        if (lhs_ty, rhs_ty) == (ValueType::Int, ValueType::Double) {
            self.asm.scvtf_d_from_x(0, Reg::X0);
            self.asm.fmov_x_from_d(Reg::X0, 0);
            lhs_ty = ValueType::Double;
        } else if (lhs_ty, rhs_ty) == (ValueType::Double, ValueType::Int) {
            self.asm.scvtf_d_from_x(0, Reg::X1);
            self.asm.fmov_x_from_d(Reg::X1, 0);
            rhs_ty = ValueType::Double;
        }
        // Nothing else is null, so asking such a value answers no.
        if matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && [(lhs_ty, rhs_ty), (rhs_ty, lhs_ty)]
                .iter()
                .any(|(null, other)| *null == ValueType::Null && !may_be_null(*other))
        {
            self.asm
                .mov_imm64(Reg::X0, u64::from(op == BinaryOp::NotEqual));
            return Ok(ValueType::Bool);
        }
        // Asking whether a heap reference is `null` compares a pointer with
        // nothing, so the two sides are different types by construction.
        let comparing_with_null = matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && ((lhs_ty == ValueType::Null && is_heap_pointer(rhs_ty))
                || (rhs_ty == ValueType::Null && is_heap_pointer(lhs_ty)));
        // Collections that hold different functions, or enums that carry
        // different payloads, still compare by content.
        if lhs_ty != rhs_ty
            && is_heap_pointer(lhs_ty)
            && matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && let Some(merged) = self.merge_types(lhs_ty, rhs_ty)
            && !matches!(merged, ValueType::Nullable(_))
        {
            lhs_ty = merged;
            rhs_ty = merged;
        }
        if matches!(
            (lhs_ty, rhs_ty),
            (ValueType::Closure(_), ValueType::Closure(_))
        ) {
            rhs_ty = lhs_ty;
        }
        if matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && !comparing_with_null
            && let Some(ty) = self.nullable_operand_type(lhs_ty, rhs_ty)
        {
            return self.nullable_equality(op, (lhs_ty, rhs_ty), ty, span);
        }
        let is_function = |ty| match ty {
            ValueType::Nullable(elem) => matches!(elem_value_type(elem), ValueType::Closure(_)),
            other => matches!(other, ValueType::Closure(_)),
        };
        if lhs_ty != rhs_ty
            && !comparing_with_null
            && matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
            && is_function(lhs_ty) != is_function(rhs_ty)
        {
            // A function is not equal to anything of another type.
            self.asm
                .mov_imm64(Reg::X0, u64::from(op == BinaryOp::NotEqual));
            return Ok(ValueType::Bool);
        }
        if lhs_ty != rhs_ty && !comparing_with_null {
            return Err(unsupported(
                span,
                &format!(
                    "an operator between {} and {}",
                    type_display_name(lhs_ty),
                    type_display_name(rhs_ty)
                ),
            ));
        }
        if comparing_with_null {
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            self.asm.cset(
                Reg::X0,
                if op == BinaryOp::Equal {
                    Cond::Eq
                } else {
                    Cond::Ne
                },
            );
            return Ok(ValueType::Bool);
        }
        self.same_type_operation(op, lhs_ty, span)
    }

    /// Compare the integer in x0 with a small constant, add or subtract it.
    /// Answers None, having done nothing, for other operations.
    fn emit_with_constant(&mut self, op: BinaryOp, ty: ValueType, value: u32) -> Option<ValueType> {
        if ty != ValueType::Int {
            return None;
        }
        let cond = match op {
            BinaryOp::Add | BinaryOp::Subtract => {
                if op == BinaryOp::Add {
                    self.asm.add_reg_imm(Reg::X0, Reg::X0, value);
                } else {
                    self.asm.sub_reg_imm(Reg::X0, Reg::X0, value);
                }
                self.emit_int_range_check();
                return Some(ValueType::Int);
            }
            BinaryOp::Less => Cond::Lt,
            BinaryOp::LessEqual => Cond::Le,
            BinaryOp::Greater => Cond::Gt,
            BinaryOp::GreaterEqual => Cond::Ge,
            BinaryOp::Equal => Cond::Eq,
            BinaryOp::NotEqual => Cond::Ne,
            _ => return None,
        };
        let held = self.held_here();
        self.asm.cmp_imm(Reg::X0, value);
        self.hold_on(held);
        self.emit_condition(cond);
        Some(ValueType::Bool)
    }

    /// The type of an operand that one instruction reads into any register: a
    /// constant, or a number or truth value in a slot of the frame.
    pub(super) fn plain_operand(&self, expr: &Expr) -> Option<ValueType> {
        match expr {
            Expr::Int { .. } => Some(ValueType::Int),
            Expr::Double { .. } => Some(ValueType::Double),
            Expr::Bool { .. } => Some(ValueType::Bool),
            Expr::Identifier { name, .. } => {
                let (slot, ty) = self.lookup(name)?;
                let plain = matches!(ty, ValueType::Int | ValueType::Double | ValueType::Bool)
                    && !self.boxed_mutable_slots.contains(&slot)
                    && self.root_at(slot).is_none();
                plain.then_some(ty)
            }
            _ => None,
        }
    }

    /// Read a `plain_operand` into `register`. Changes nothing else.
    pub(super) fn load_plain_operand(&mut self, register: Reg, expr: &Expr) {
        let mut held = self.held_here();
        held.changes(register);
        match expr {
            Expr::Int { value, .. } => self.asm.mov_imm64(register, *value as u64),
            Expr::Double { value, .. } => self.asm.mov_imm64(register, value.to_bits()),
            Expr::Bool { value, .. } => self.asm.mov_imm64(register, u64::from(*value)),
            Expr::Identifier { name, .. } => {
                let (slot, _) = self.lookup(name).expect("a plain operand has a slot");
                return self.load_slot(register, slot);
            }
            _ => unreachable!("not a plain operand"),
        }
        self.hold_on(held);
    }

    /// Divide the integer in x0 by a constant, or take the remainder, without
    /// a division. Answers false, having done nothing, for other operations
    /// and for divisors that need a check. Clobbers x1 and x2.
    fn emit_division_by_constant(&mut self, op: BinaryOp, divisor: i64) -> bool {
        let remainder = match op {
            BinaryOp::Divide | BinaryOp::Long(ArithOp::Divide) => false,
            BinaryOp::Remainder | BinaryOp::Long(ArithOp::Remainder) => true,
            _ => return false,
        };
        let size = divisor.unsigned_abs();
        if size < 2 || divisor == i64::MIN {
            return false;
        }
        let (x0, x1, x2) = (Reg::X0, Reg::X1, Reg::X2);
        if size.is_power_of_two() {
            // Shifting rounds down; adding `size - 1` to a negative number
            // before makes that rounding towards zero.
            let shift = size.trailing_zeros();
            self.asm.asr_imm(x2, x0, 63);
            self.asm.lsr_imm(x2, x2, 64 - shift);
            self.asm.add_reg(x2, x2, x0);
            self.asm.asr_imm(x2, x2, shift);
            if remainder {
                self.asm.lsl_imm(x2, x2, shift);
                self.asm.sub_reg(x0, x0, x2);
                return true;
            }
        } else {
            let by = Reciprocal::of(size);
            self.asm.mov_imm64(x1, by.factor);
            self.asm.smulh_reg(x2, x0, x1);
            if by.factor >> 63 != 0 {
                // The factor was read as `factor - 2^64`.
                self.asm.add_reg(x2, x2, x0);
            }
            if by.shift > 0 {
                self.asm.asr_imm(x2, x2, by.shift);
            }
            self.asm.lsr_imm(x1, x0, 63);
            self.asm.add_reg(x2, x2, x1);
            if remainder {
                self.asm.mov_imm64(x1, size);
                self.asm.msub_reg(x0, x2, x1, x0);
                return true;
            }
        }
        if divisor < 0 {
            self.asm.mov_imm64(x0, 0);
            self.asm.sub_reg(x0, x0, x2);
        } else {
            self.asm.mov_reg(x0, x2);
        }
        true
    }

    /// x0 = whether `cond` holds after a comparison. A branch on it right
    /// behind (`branch_if`) takes the comparison's flags instead.
    fn emit_condition(&mut self, cond: Cond) {
        let held = self.held_here();
        let start = self.asm.code_end();
        self.asm.cset(Reg::X0, cond);
        self.condition = Some((start, self.asm.code_end(), cond, held));
    }

    /// Go to `label` when the condition just evaluated into x0 is `value`. x0 is
    /// lost.
    fn branch_if(&mut self, value: bool, label: Label) {
        if let Some((start, end, cond, held)) = self.condition.take()
            && self.asm.code_end() == end
            && self.asm.undo_to(start)
        {
            if value {
                self.asm.branch(label, BranchKind::Conditional(cond));
            } else {
                self.asm.branch_unless(label, cond);
            }
            // A branch changes no register.
            self.hold_on(held);
        } else if value {
            self.asm.branch(label, BranchKind::CompareNonZero(Reg::X0));
        } else {
            self.asm.branch(label, BranchKind::CompareZero(Reg::X0));
        }
    }

    /// Evaluate the condition of an `if` or a loop, and go to `label` when it
    /// is false.
    fn emit_branch_unless(&mut self, condition: &Expr, label: Label) -> Result<(), Diagnostic> {
        self.emit_branch_on(condition, false, label)
    }

    /// Evaluate `condition`, and go to `label` when it is `value`. The parts of
    /// `&&`, `||` and `!` branch themselves, without a value in between.
    pub(super) fn emit_branch_on(
        &mut self,
        condition: &Expr,
        value: bool,
        label: Label,
    ) -> Result<(), Diagnostic> {
        match condition {
            Expr::Unary {
                op: UnaryOp::Not,
                expr,
                ..
            } => return self.emit_branch_on(expr, !value, label),
            Expr::Binary {
                lhs,
                op: op @ (BinaryOp::LogicalAnd | BinaryOp::LogicalOr),
                rhs,
                ..
            } => {
                // What the left side alone decides the condition with.
                let settling = *op == BinaryOp::LogicalOr;
                if self.static_condition(lhs, &mut Vec::new(), 0) == Some(settling) {
                    return self.emit_branch_on(lhs, value, label);
                }
                return self.with_deferred_cells(|emitter| {
                    if settling == value {
                        emitter.emit_branch_on(lhs, value, label)?;
                        return emitter.emit_branch_on(rhs, value, label);
                    }
                    let settled = emitter.asm.new_label();
                    emitter.emit_branch_on(lhs, settling, settled)?;
                    emitter.emit_branch_on(rhs, value, label)?;
                    emitter.asm.bind(settled);
                    Ok(())
                });
            }
            _ => {}
        }
        match self.present_expression(condition)? {
            ValueType::Bool => {}
            // The program does not get past it.
            ValueType::Never => return Ok(()),
            _ => return Err(unsupported(condition.span(), "a non-Bool condition")),
        }
        self.branch_if(value, label);
        Ok(())
    }

    /// Replace the operand in x0 or x1, which may be null but is there, by what
    /// its object holds. Keeps the other one.
    fn emit_unbox_operand(&mut self, register: Reg, ty: ValueType) {
        if is_boxed_scalar(ty) {
            self.emit_unbox_scalar_in(register, ty);
        } else if register == Reg::X0 {
            self.push_rooted(Reg::X1);
            self.emit_unbox_nullable(ty);
            self.pop_rooted(Reg::X1);
        } else {
            self.push_rooted(Reg::X0);
            self.asm.mov_reg(Reg::X0, Reg::X1);
            self.emit_unbox_nullable(ty);
            self.asm.mov_reg(Reg::X1, Reg::X0);
            self.pop_rooted(Reg::X0);
        }
    }

    /// What two operands are once neither is null, when either may be.
    fn nullable_operand_type(&mut self, left: ValueType, right: ValueType) -> Option<ValueType> {
        let present = |ty| match ty {
            ValueType::Nullable(elem) => elem_value_type(elem),
            other => other,
        };
        if present(left) == left && present(right) == right {
            return None;
        }
        let (left, right) = (present(left), present(right));
        if left == right
            || matches!(
                (left, right),
                (ValueType::Closure(_), ValueType::Closure(_))
            )
        {
            return Some(left);
        }
        self.merge_types(left, right).filter(|merged| {
            !matches!(merged, ValueType::Nullable(_))
                && is_boxed_scalar(left) == is_boxed_scalar(*merged)
                && is_boxed_scalar(right) == is_boxed_scalar(*merged)
                && is_kept_alike(left, *merged)
                && is_kept_alike(right, *merged)
        })
    }

    /// `==` or `!=` on x0 and x1 when either may be null. A scalar that may be
    /// null is a pointer to its box, and `ty` is what both are otherwise.
    fn nullable_equality(
        &mut self,
        op: BinaryOp,
        (left, right): (ValueType, ValueType),
        ty: ValueType,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let some_null = self.asm.new_label();
        let done = self.asm.new_label();
        let sides = [(left, Reg::X0), (right, Reg::X1)];
        let nullable = |ty| matches!(ty, ValueType::Nullable(_));
        for (_, register) in sides.iter().filter(|(side, _)| nullable(*side)) {
            self.asm
                .branch(some_null, BranchKind::CompareZero(*register));
        }
        if is_boxed_if_nullable(ty) {
            for (_, register) in sides.iter().filter(|(side, _)| nullable(*side)) {
                self.emit_unbox_operand(*register, ty);
            }
        }
        self.same_type_operation(op, ty, span)?;
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(some_null);
        if is_boxed_if_nullable(ty) && !(nullable(left) && nullable(right)) {
            // The other side is there, though its bits may be zero.
            self.asm
                .mov_imm64(Reg::X0, u64::from(op == BinaryOp::NotEqual));
        } else {
            self.asm.cmp_reg(Reg::X0, Reg::X1);
            let equal = op == BinaryOp::Equal;
            self.asm
                .cset(Reg::X0, if equal { Cond::Eq } else { Cond::Ne });
        }
        self.asm.bind(done);
        Ok(ValueType::Bool)
    }

    /// `x0 op x1` for two present operands of one type.
    fn same_type_operation(
        &mut self,
        op: BinaryOp,
        ty: ValueType,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        if matches!(ty, ValueType::Closure(_)) && matches!(op, BinaryOp::Equal | BinaryOp::NotEqual)
        {
            // No function equals another, or itself.
            self.asm
                .mov_imm64(Reg::X0, u64::from(op == BinaryOp::NotEqual));
            return Ok(ValueType::Bool);
        }
        if ty == ValueType::Unit && matches!(op, BinaryOp::Equal | BinaryOp::NotEqual) {
            self.asm
                .mov_imm64(Reg::X0, u64::from(op == BinaryOp::Equal));
            return Ok(ValueType::Bool);
        }
        if ty == ValueType::Str {
            return match op {
                BinaryOp::Add => {
                    self.emit_null_left_operand_as_text();
                    self.emit_str_concat();
                    Ok(ValueType::Str)
                }
                BinaryOp::Equal => {
                    self.emit_nullable_str_eq();
                    Ok(ValueType::Bool)
                }
                BinaryOp::NotEqual => {
                    self.emit_nullable_str_eq();
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Eq);
                    Ok(ValueType::Bool)
                }
                BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual => {
                    // 0 / 1 / 2 for less / equal / greater, then one
                    // unsigned compare against 1 answers the operator.
                    self.emit_str_order();
                    self.asm.cmp_imm(Reg::X0, 1);
                    self.asm.cset(
                        Reg::X0,
                        match op {
                            BinaryOp::Less => Cond::Cc,
                            BinaryOp::LessEqual => Cond::Ls,
                            BinaryOp::Greater => Cond::Hi,
                            _ => Cond::Hs,
                        },
                    );
                    Ok(ValueType::Bool)
                }
                _ => Err(unsupported(span, "this string operator")),
            };
        }
        if ty == ValueType::Double {
            // Both operands are raw double bits in x0 / x1; move them
            // into d0 / d1 for the FP unit. IEEE division by zero is
            // defined (it yields an infinity), so no zero guard.
            self.asm.fmov_d_from_x(0, Reg::X0);
            self.asm.fmov_d_from_x(1, Reg::X1);
            return match op {
                BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide => {
                    match op {
                        BinaryOp::Add => self.asm.fadd_d(0, 0, 1),
                        BinaryOp::Subtract => self.asm.fsub_d(0, 0, 1),
                        BinaryOp::Multiply => self.asm.fmul_d(0, 0, 1),
                        _ => self.asm.fdiv_d(0, 0, 1),
                    }
                    self.asm.fmov_x_from_d(Reg::X0, 0);
                    Ok(ValueType::Double)
                }
                BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
                | BinaryOp::Equal
                | BinaryOp::NotEqual => {
                    let cond = match op {
                        BinaryOp::Less => Cond::Mi,
                        BinaryOp::LessEqual => Cond::Ls,
                        BinaryOp::Greater => Cond::Gt,
                        BinaryOp::GreaterEqual => Cond::Ge,
                        BinaryOp::Equal => Cond::Eq,
                        _ => Cond::Ne,
                    };
                    self.asm.fcmp_d(0, 1);
                    self.emit_condition(cond);
                    Ok(ValueType::Bool)
                }
                _ => Err(unsupported(span, "this double operator")),
            };
        }
        match op {
            BinaryOp::Add
            | BinaryOp::Subtract
            | BinaryOp::Multiply
            | BinaryOp::Divide
            | BinaryOp::Remainder
            | BinaryOp::Long(_)
            | BinaryOp::ULong(_) => {
                if ty != ValueType::Int {
                    return Err(unsupported(span, "arithmetic on non-Int operands"));
                }
                self.emit_int_arithmetic(op);
                Ok(ValueType::Int)
            }
            BinaryOp::ShiftLeft | BinaryOp::ShiftRight if ty == ValueType::Int => {
                self.emit_shift(ShiftKind {
                    left: op == BinaryOp::ShiftLeft,
                    bits: 32,
                    signed: true,
                });
                Ok(ValueType::Int)
            }
            BinaryOp::Shift(kind) if ty == ValueType::Int => {
                self.emit_shift(kind);
                Ok(ValueType::Int)
            }
            BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor if ty == ValueType::Int => {
                match op {
                    BinaryOp::BitAnd => self.asm.and_reg(Reg::X0, Reg::X0, Reg::X1),
                    BinaryOp::BitOr => self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X1),
                    _ => self.asm.eor_reg(Reg::X0, Reg::X0, Reg::X1),
                }
                Ok(ValueType::Int)
            }
            BinaryOp::Less | BinaryOp::LessEqual | BinaryOp::Greater | BinaryOp::GreaterEqual => {
                if !matches!(ty, ValueType::Int | ValueType::Bool) {
                    return Err(unsupported(
                        span,
                        "ordering anything but numbers, strings, Booleans and tuples of them",
                    ));
                }
                let cond = match op {
                    BinaryOp::Less => Cond::Lt,
                    BinaryOp::LessEqual => Cond::Le,
                    BinaryOp::Greater => Cond::Gt,
                    _ => Cond::Ge,
                };
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.emit_condition(cond);
                Ok(ValueType::Bool)
            }
            BinaryOp::Equal | BinaryOp::NotEqual => {
                // Two collections are equal when their *contents* are, which
                // is what `assertResult([1 2 3])(xs)` in the sample programs
                // relies on. Comparing the pointers
                // would call two separately built lists different.
                if is_heap_pointer(ty) {
                    self.emit_values_same(ty, span)?;
                    if op == BinaryOp::NotEqual {
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm.cset(Reg::X0, Cond::Eq);
                    }
                    return Ok(ValueType::Bool);
                }
                let cond = if op == BinaryOp::Equal {
                    Cond::Eq
                } else {
                    Cond::Ne
                };
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.emit_condition(cond);
                Ok(ValueType::Bool)
            }
            _ => Err(unsupported(span, "this binary operator")),
        }
    }

    /// `x0 op x1` into x0, reporting a result outside the range the operator
    /// names instead of wrapping. An `Int` lives in the full register, so its
    /// operations are done in 64 bits, where they cannot overflow, and only
    /// the result is checked. Clobbers x2.
    fn emit_int_arithmetic(&mut self, op: BinaryOp) {
        let (x0, x1, x2) = (Reg::X0, Reg::X1, Reg::X2);
        if matches!(
            op,
            BinaryOp::Divide
                | BinaryOp::Remainder
                | BinaryOp::Long(ArithOp::Divide | ArithOp::Remainder)
                | BinaryOp::ULong(ArithOp::Divide | ArithOp::Remainder)
        ) {
            // The instruction answers 0 for a division by zero.
            self.asm.cmp_imm(x1, 0);
            self.emit_report_unless(Cond::Ne, "division by zero");
        }
        match op {
            BinaryOp::Add => self.asm.add_reg(x0, x0, x1),
            BinaryOp::Subtract => self.asm.sub_reg(x0, x0, x1),
            BinaryOp::Multiply => self.asm.mul_reg(x0, x0, x1),
            BinaryOp::Remainder | BinaryOp::Long(ArithOp::Remainder) => {
                // `i64::MIN / -1` wraps to itself, which leaves the right 0.
                self.asm.sdiv_reg(x2, x0, x1);
                self.asm.msub_reg(x0, x2, x1, x0);
                return;
            }
            BinaryOp::Long(op) => {
                match op {
                    ArithOp::Remainder => unreachable!("handled above"),
                    ArithOp::Add => {
                        self.asm.adds_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Vc);
                    }
                    ArithOp::Subtract => {
                        self.asm.subs_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Vc);
                    }
                    ArithOp::Multiply => {
                        let fits = self.asm.mul_checked(x0, x0, x1, x2);
                        self.emit_overflow_unless(fits);
                    }
                    ArithOp::Divide => {
                        // Only i64::MIN / -1 leaves the range, where the
                        // instruction answers i64::MIN.
                        let ok = self.asm.new_label();
                        self.asm.mov_imm64(x2, u64::MAX);
                        self.asm.cmp_reg(x1, x2);
                        self.asm.branch(ok, BranchKind::Conditional(Cond::Ne));
                        self.asm.mov_imm64(x2, i64::MIN as u64);
                        self.asm.cmp_reg(x0, x2);
                        self.emit_overflow_unless(Cond::Ne);
                        self.asm.bind(ok);
                        self.asm.sdiv_reg(x0, x0, x1);
                    }
                }
                return;
            }
            BinaryOp::ULong(op) => {
                match op {
                    ArithOp::Add => {
                        self.asm.adds_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Cc);
                    }
                    ArithOp::Subtract => {
                        self.asm.subs_reg(x0, x0, x1);
                        self.emit_overflow_unless(Cond::Hs);
                    }
                    ArithOp::Multiply => {
                        self.asm.umulh_reg(x2, x0, x1);
                        self.asm.mul_reg(x0, x0, x1);
                        self.asm.cmp_imm(x2, 0);
                        self.emit_overflow_unless(Cond::Eq);
                    }
                    ArithOp::Divide => self.asm.udiv_reg(x0, x0, x1),
                    ArithOp::Remainder => {
                        self.asm.udiv_reg(x2, x0, x1);
                        self.asm.msub_reg(x0, x2, x1, x0);
                    }
                }
                return;
            }
            _ => self.asm.sdiv_reg(x0, x0, x1),
        }
        self.emit_int_range_check();
    }

    /// Shift x0 by the count in x1. Clobbers x2.
    fn emit_shift(&mut self, kind: ShiftKind) {
        let (x0, x1, x2) = (Reg::X0, Reg::X1, Reg::X2);
        let ShiftKind { left, bits, signed } = kind;
        self.asm.cmp_imm(x1, u32::from(bits));
        self.emit_report_unless(Cond::Cc, "shift count out of range"); // unsigned
        // The machines' own shifts by a register fill with zeros. Turning the
        // bits of a negative number over before and after fills with ones.
        let flip = |asm: &mut M| {
            asm.eor_reg(x0, x0, x2);
        };
        if left {
            self.asm.shared().shl_reg_count(portable_asm::Reg::V0);
            if bits == 64 {
                return;
            }
            let rest = u32::from(64 - bits);
            self.asm.lsl_imm(x0, x0, rest);
            if !signed {
                self.asm.lsr_imm(x0, x0, rest);
                return;
            }
            self.asm.mov_imm64(x1, u64::from(rest));
        }
        if signed {
            // x2 = all ones when negative, else 0.
            self.asm.lsr_imm(x2, x0, 63);
            self.asm.push(x1);
            self.asm.mov_imm64(x1, 0);
            self.asm.sub_reg(x2, x1, x2);
            self.asm.pop(x1);
            flip(&mut self.asm);
        }
        self.asm.shared().shr_reg_count(portable_asm::Reg::V0);
        if signed {
            flip(&mut self.asm);
        }
    }

    /// Report an x0 outside the range of `Int`. Clobbers x2.
    fn emit_int_range_check(&mut self) {
        self.asm.sxtw_reg(Reg::X2, Reg::X0);
        self.asm.cmp_reg(Reg::X2, Reg::X0);
        self.emit_overflow_unless(Cond::Eq);
    }

    /// Stop the program with `integer overflow` unless `cond` holds. The
    /// report itself is emitted out of line, once for each expression.
    fn emit_overflow_unless(&mut self, cond: Cond) {
        self.emit_report_unless(cond, "integer overflow");
    }

    /// The same with another message.
    fn emit_report_unless(
        &mut self,
        cond: Cond,
        message: impl Into<std::borrow::Cow<'static, str>>,
    ) {
        if self.emit_retreat_unless(cond) {
            return;
        }
        let label = self.report_label(ReportMessage::Fixed(message.into()));
        self.asm.leave_unless(label, cond);
    }

    fn emit_late_error(&mut self, message: impl Into<std::borrow::Cow<'static, str>>) {
        if !self.emit_retreat() {
            let label = self.report_label(ReportMessage::Fixed(message.into()));
            self.asm.branch(label, BranchKind::Unconditional);
        }
    }

    fn report_label(&mut self, message: ReportMessage) -> Label {
        let function = self.traced_function();
        let surroundings = self.debug_surroundings();
        let site = &self.error_site;
        let of_function = self.late_reports.iter().rev();
        let mut of_function = of_function.take_while(|known| known.function == function);
        let known = of_function.find(|known| {
            known.message == message
                && known.site.span == site.span
                && known.site.inlined_at == site.inlined_at
                && known.surroundings == surroundings
        });
        match known {
            Some(site) => site.label,
            None => {
                let label = self.asm.new_label();
                self.late_reports.push(LateReport {
                    message,
                    function,
                    site: self.error_site.clone(),
                    label,
                    surroundings,
                });
                label
            }
        }
    }

    /// The Double whose bits are in x0 as an integer in x0, rounded the way
    /// `name` says. NaN and values outside the result type report an
    /// overflow. Clobbers x2, d0 and d1.
    fn emit_double_to_int(&mut self, name: &str) {
        self.asm.fmov_d_from_x(0, Reg::X0);
        match name {
            "floor" => self.asm.frintm_d(0, 0),
            "ceil" => self.asm.frintp_d(0, 0),
            "round" => self.asm.frinta_d(0, 0),
            _ => self.asm.frintz_d(0, 0),
        }
        // The conversion saturates, and gives 0 for NaN; converting back
        // shows either, except that 2^63 looks right after saturating to
        // i64::MAX, which no Double is.
        self.asm.fcvtzs_x_from_d(Reg::X0, 0);
        self.asm.scvtf_d_from_x(1, Reg::X0);
        self.asm.fcmp_d(0, 1);
        self.emit_overflow_unless(Cond::Eq);
        if name == "__float64ToInt64" {
            self.asm.mov_imm64(Reg::X2, i64::MAX as u64);
            self.asm.cmp_reg(Reg::X0, Reg::X2);
            self.emit_overflow_unless(Cond::Ne);
        } else {
            self.emit_int_range_check();
        }
    }

    /// `assertResult(expected)(actual)`: the test-program assertion. Equal
    /// values yield Unit; unequal ones abort with a message on
    /// stderr, which is what the sample programs rely on to fail
    /// loudly rather than print a wrong answer.
    ///
    /// The two values are bound first, so that the report can show them. The
    /// comparison reuses the ordinary `==` path, so it inherits its type
    /// checking and its per-type semantics (byte-wise for strings, value for
    /// scalars) instead of duplicating them.
    fn emit_assert_result(
        &mut self,
        expected: &Expr,
        actual: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let names = ["expected", "actual"].map(|name| format!("__assert{}_{name}", span.start));
        let [expected_name, actual_name] = [&names[0], &names[1]];
        let ident = |name: &str| crate::en_ident(name, span);
        let same = Expr::Binary {
            lhs: Box::new(ident(expected_name)),
            op: BinaryOp::Equal,
            rhs: Box::new(ident(actual_name)),
            span,
        };
        let report = crate::en_call(
            "__assert_failed",
            vec![ident(expected_name), ident(actual_name)],
            span,
        );
        let check = crate::en_block(
            vec![
                crate::en_vardecl(expected_name, expected.clone(), span),
                crate::en_vardecl(actual_name, actual.clone(), span),
                crate::en_if(same, Expr::Unit { span }, report, span),
            ],
            span,
        );
        self.expression(&check)?;
        Ok(ValueType::Unit)
    }

    fn gc_alloc_entry_label(&mut self) -> Label {
        match self.gc_alloc_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_alloc_label = Some(label);
                label
            }
        }
    }

    /// M7 (go-live): call the collector's `gc_alloc` -- payload size in x5,
    /// logical shape supplied here, user pointer (block + 16) back in x0.
    ///
    /// This replaces the old bump allocator, so an allocation is now a
    /// *collection point*: it can mark, sweep and (from M9) relocate. Two
    /// consequences shape every caller. The portable routine works in
    /// x0-x9 plus the x10 immediate scratch, so this saves x1-x3 and x6-x12
    /// around it (x4/x5 are the arguments, x0 the result) -- callers keep
    /// their scalars and interior pointers. And a heap *reference* the
    /// caller still needs must be rooted across the call, because being in
    /// a register (or on the invisible machine stack) is not reachability:
    /// callers park those with `push_rooted` and take them back afterwards,
    /// which also picks up the new address once the collector moves objects.
    fn emit_gc_alloc_call(&mut self, shape: crate::gc_shape::BuiltinShape) {
        let entry = self.alloc_trampoline_label();
        self.asm.save_link();
        crate::portable_asm::emit_gc_alloc_dynamic(self.asm.shared(), entry, shape);
        self.asm.restore_link();
    }

    /// Allocate a GC-shaped heap object: a 16-byte header
    /// `[size|mark][type_tag]` followed by `words` 8-byte payload slots.
    /// `gc_alloc` writes the header and hands back the *user* pointer
    /// (block + 16) in x0, so every `[x0 + off]` payload access is
    /// unchanged. The tag distinguishes RAW_BYTES (no inner pointers) from
    /// POINTER_RECORD (every payload slot a heap pointer), so the collector
    /// traces only the latter.
    fn emit_gc_alloc_object(&mut self, words: usize, shape: crate::gc_shape::BuiltinShape) {
        // Collection can use adapter scratch registers (including x12 in
        // CAS). Preserve live caller state just as dynamic allocations do.
        let entry = self.alloc_trampoline_label();
        crate::portable_asm::emit_gc_alloc_object(
            self.asm.shared(),
            entry,
            (words * 8) as u64,
            shape,
        );
    }

    /// Turn the scalar of type `ty` in x0 into a word that a slot for
    /// references can hold. Clobbers x1 and x8.
    ///
    /// Most scalars become a word with bit 62 set and bit 63 clear, which no
    /// address has. The collector leaves words alone that are not addresses in
    /// its heap.
    ///
    /// - An integer that 62 bits can hold is in the low bits.
    /// - Of a `Double` between about 2^-255 and 2^256, bits 60 to 62 are 011 or
    ///   100. Adding one to them gives 10x, so that bit 62 is set, and bit 61
    ///   can take the sign.
    ///
    /// 0.0 is the address of a constant. Any other scalar goes into an object
    /// of its own, as all do for the legacy collector, whose references have
    /// their color in these bits.
    fn emit_box_scalar(&mut self, ty: ValueType) {
        if self.gc_gen.is_none() {
            self.emit_scalar_object();
            return;
        }
        let object = self.asm.new_label();
        let done = self.asm.new_label();
        if ty == ValueType::Double {
            let other = self.asm.new_label();
            self.asm.mov_imm64(Reg::X1, 1 << 60);
            self.asm.add_reg(Reg::X1, Reg::X0, Reg::X1);
            self.asm.lsl_imm(Reg::X8, Reg::X1, 1);
            self.asm.lsr_imm(Reg::X8, Reg::X8, 62);
            self.asm.cmp_imm(Reg::X8, 0b10);
            self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
            self.asm.lsr_imm(Reg::X0, Reg::X0, 63);
            self.asm.lsl_imm(Reg::X0, Reg::X0, 61);
            self.asm.lsl_imm(Reg::X1, Reg::X1, 1);
            self.asm.lsr_imm(Reg::X1, Reg::X1, 1);
            self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X1);
            self.asm.branch(done, BranchKind::Unconditional);
            self.asm.bind(other);
            self.asm.branch(object, BranchKind::CompareNonZero(Reg::X0));
            // The length of the empty string.
            let zero = self.asm.intern_string_object("");
            self.asm.load_rodata_address(Reg::X0, zero);
        } else {
            self.asm.lsl_imm(Reg::X1, Reg::X0, 2);
            self.asm.asr_imm(Reg::X8, Reg::X1, 2);
            self.asm.cmp_reg(Reg::X8, Reg::X0);
            self.asm.branch(object, BranchKind::Conditional(Cond::Ne));
            self.asm.lsr_imm(Reg::X0, Reg::X1, 2);
            self.asm.mov_imm64(Reg::X1, 1 << 62);
            self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X1);
        }
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(object);
        self.emit_scalar_object();
        self.asm.bind(done);
    }

    /// Put the scalar in x0 into an object of its own, whose address is then
    /// in x0.
    fn emit_scalar_object(&mut self) {
        let entry = self.alloc_trampoline_label();
        crate::portable_asm::emit_gc_box_scalar(self.asm.shared(), entry);
    }

    /// Replace the value in x0 with a box that holds it, for a `mutable` that
    /// more than one frame sees.
    fn emit_box_binding(&mut self, ty: ValueType) {
        if !is_heap_pointer(ty) {
            // Assignments write into it, so it is an object always.
            self.emit_scalar_object();
            return;
        }
        self.push_rooted(Reg::X0);
        self.emit_gc_alloc_object(1, crate::gc_shape::BuiltinShape::PointerRecord);
        self.pop_rooted(Reg::X1);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.emit_gc_init_field(Reg::X2, 0, Reg::X1);
        self.asm.mov_reg(Reg::X0, Reg::X2);
    }

    /// Unbox a scalar: load it from the single-slot box whose user
    /// pointer is in x0.
    /// The value in x0, of type `ty`, about to fill a slot of type `expected`.
    /// A scalar that may be null (what `Map#get` answers) is a pointer to its
    /// box, so a slot for the scalar itself takes what is in the box. As with
    /// an operand, one that *is* null faults rather than reading as zero.
    fn unbox_nullable_for(&mut self, ty: ValueType, expected: ValueType) -> ValueType {
        match ty {
            ValueType::Nullable(elem)
                if is_boxed_if_nullable(expected)
                    && (elem_value_type(elem) == expected || is_collection(expected)) =>
            {
                self.emit_require_present(Reg::X0, "null used as a value");
                self.emit_unbox_nullable(expected);
                elem_value_type(elem)
            }
            ValueType::Nullable(_) | ValueType::Null | ValueType::Never => ty,
            _ => match expected {
                ValueType::Nullable(elem)
                    if self
                        .merge_types(ty, elem_value_type(elem))
                        .is_some_and(|merged| merged == elem_value_type(elem)) =>
                {
                    self.emit_box_nullable(ty);
                    expected
                }
                _ => ty,
            },
        }
    }

    /// Turn the value of type `ty` in x0 into one that may be null.
    fn emit_box_nullable(&mut self, ty: ValueType) {
        if is_boxed_scalar(ty) {
            self.emit_box_scalar(ty);
        } else if is_collection(ty) {
            self.push_rooted(Reg::X0);
            self.emit_record_object(1);
        }
    }

    /// Turn the value in x0, which may be null but is there, into the plain
    /// value of type `ty` it is.
    fn emit_unbox_nullable(&mut self, ty: ValueType) {
        if is_boxed_scalar(ty) {
            self.emit_unbox_scalar(ty);
        } else if is_collection(ty) {
            self.emit_gc_load_ptr(Reg::X0, 0);
        }
    }

    /// Unbox the scalar in x0, stopping the program if it is null.
    fn emit_unbox_present(&mut self, ty: ValueType) {
        self.emit_require_present(Reg::X0, "null used as a value");
        self.emit_unbox_scalar(ty);
    }

    fn emit_unbox_scalar(&mut self, ty: ValueType) {
        self.emit_unbox_scalar_in(Reg::X0, ty);
    }

    /// The scalar of type `ty` that `emit_box_scalar` made the word in
    /// `register` of. Clobbers x8.
    fn emit_unbox_scalar_in(&mut self, register: Reg, ty: ValueType) {
        if self.gc_gen.is_none() {
            self.asm.ldr_imm(register, register, 0);
            return;
        }
        let in_place = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.lsr_imm(Reg::X8, register, 62);
        self.asm
            .branch(in_place, BranchKind::CompareNonZero(Reg::X8));
        self.asm.ldr_imm(register, register, 0);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(in_place);
        if ty == ValueType::Double {
            self.asm.lsr_imm(Reg::X8, register, 61);
            self.asm.lsl_imm(Reg::X8, Reg::X8, 63); // the sign
            self.asm.lsl_imm(register, register, 3);
            self.asm.lsr_imm(register, register, 3);
            self.asm.orr_reg(register, register, Reg::X8);
            self.asm.mov_imm64(Reg::X8, 0b011 << 60);
            self.asm.add_reg(register, register, Reg::X8);
        } else {
            self.asm.lsl_imm(register, register, 2);
            self.asm.asr_imm(register, register, 2);
        }
        self.asm.bind(done);
    }

    /// Shared pointer-store barrier: marks old/new references during Mark.
    fn gc_store_pointer_entry(&mut self) -> Label {
        if let Some(label) = self.gc_store_pointer_label {
            return label;
        }
        let label = self.asm.new_label();
        self.gc_store_pointer_label = Some(label);
        label
    }

    /// Store a raw reference while preserving every live caller register.
    /// The legacy store routine never polls or allocates, so temporary raw
    /// addresses remain valid across this call.
    fn emit_gc_store_field(&mut self, base: Reg, offset: u32, value: Reg) {
        self.emit_gc_store_field_in(base, offset, value, false);
    }

    /// The same for a field of the object just allocated, which is empty.
    fn emit_gc_init_field(&mut self, base: Reg, offset: u32, value: Reg) {
        self.emit_gc_store_field_in(base, offset, value, true);
    }

    fn emit_gc_store_field_in(&mut self, base: Reg, offset: u32, value: Reg, fresh: bool) {
        assert!(base != Reg::X5 && value != Reg::X5);
        let entry = self.store_trampoline_label();
        self.asm.save_link();
        self.asm.push(Reg::X4);
        self.asm.push(Reg::X5);
        self.asm.mov_imm64(Reg::X5, offset as u64);
        self.asm.add_reg(Reg::X5, base, Reg::X5);
        self.asm.mov_reg(Reg::X4, value);
        self.emit_gc_store_call(entry, fresh);
        self.asm.pop(Reg::X5);
        self.asm.pop(Reg::X4);
        self.asm.restore_link();
    }

    /// The field store at a site (x5 = field address, x4 = value): under
    /// `--gc=generational` the routine of the fast path, whose miss calls
    /// `slow`; otherwise a plain call of `slow`.
    fn emit_gc_store_call(&mut self, slow: Label, fresh: bool) {
        if self.gc_gen.is_none() {
            self.asm.branch(slow, BranchKind::Link);
            return;
        }
        let label = self.store_fast_label(fresh);
        self.asm.branch(label, BranchKind::Link);
    }

    fn store_fast_label(&mut self, fresh: bool) -> Label {
        *self.gc_store_fast_labels[usize::from(fresh)].get_or_insert_with(|| self.asm.new_label())
    }

    /// The fast path of a field store. It is one routine since a program can
    /// have thousands of stores, and the call is a small part of its time.
    fn emit_store_fast_routine(&mut self, fresh: bool) {
        let label = self.store_fast_label(fresh);
        let slow = self.store_trampoline_label();
        let heap_pages = self.gc_options.geometry.payload_pages();
        let check = self
            .gen_labels()
            .verify_heap
            .then(|| self.store_check_trampoline_label());
        self.asm.bind(label);
        self.asm
            .emit_heap_field_store(heap_pages, slow, check, fresh);
    }

    fn shadow_push_routine_label(&mut self) -> Label {
        match self.shadow_push_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.shadow_push_label = Some(label);
                label
            }
        }
    }

    fn shadow_pop_routine_label(&mut self) -> Label {
        match self.shadow_pop_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.shadow_pop_label = Some(label);
                label
            }
        }
    }

    /// M7: root the stack slot whose address is `[x29 + offset]`'s home --
    /// i.e. make the collector treat that frame slot as a live reference.
    /// The shadow stack holds slot *addresses*, so a moving collector can
    /// rewrite the slot in place and the mutator observes the new address.
    ///
    /// Only x0 and x30 are touched at the call site (x0 is restored), so
    /// this is safe to emit anywhere regardless of what is live.
    /// Note where the current scope's roots stand, so temporaries rooted from
    /// here can be dropped again by `close_temp_roots`.
    ///
    /// A helper called *inside* an expression has to leave the shadow stack
    /// exactly as it found it. The stack is strictly last-in-first-out and its
    /// entries are slot *addresses*, so a frame-slot root left behind is popped
    /// by whatever `pop_rooted` comes next -- which then leaves that machine
    /// stack slot rooted after its value is gone, and the next collection reads
    /// whatever has since been pushed there as a heap reference.
    fn open_temp_roots(&self) -> usize {
        *self.scope_root_counts.last().expect("emitter root scope")
    }

    /// Drop every root taken since `mark`. Preserves x0, so a result being
    /// returned survives.
    fn close_temp_roots(&mut self, mark: usize) {
        let count = self.open_temp_roots();
        debug_assert!(count >= mark);
        self.drop_frame_roots(count - mark);
        *self
            .scope_root_counts
            .last_mut()
            .expect("emitter root scope") = mark;
    }

    fn emit_root_frame_slot(&mut self, offset: u32) {
        if self.gc_gen.is_some() {
            // The slot moves into a RootCell and keeps the cell pointer
            // until `drop_frame_roots` pops it; `load_slot` / `store_slot`
            // reach the value through the cell meanwhile. Nothing here is
            // left for a pause to walk.
            self.adopt_temp_cell(offset);
            *self
                .scope_root_counts
                .last_mut()
                .expect("emitter root scope") += 1;
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(Reg::X0); // x0 is the argument register below
        self.asm.save_link();
        self.asm.add_reg_imm(Reg::X0, Reg::X29, offset);
        self.asm.branch(push, BranchKind::Link);
        self.asm.restore_link();
        self.asm.pop(Reg::X0);
        *self
            .scope_root_counts
            .last_mut()
            .expect("emitter root scope") += 1;
    }

    /// M9: root the stack slot at `base + offset`, which must hold a heap
    /// reference (or null).
    ///
    /// This is what makes a scratch struct relocation-proof. A routine that
    /// caches an interior pointer (a string's payload base) across an
    /// allocation would be left holding a dangling address once the
    /// collector starts moving objects. Storing the *object* in a rooted
    /// slot instead lets the collector rewrite it in place, so every
    /// interior pointer can be re-derived from the slot and is always
    /// current.
    ///
    /// Under `--gc=generational` the slot is adopted into a RootCell and
    /// holds the cell pointer from here on: readers take the value with
    /// `emit_cell_value`.
    fn emit_root_address(&mut self, base: Reg, offset: u32) {
        if self.gc_gen.is_some() {
            let adopt = self.gen_labels().root_adopt;
            self.asm.push(Reg::X0);
            self.asm.add_reg_imm(Reg::X0, base, offset);
            self.emit_root_cell_call(adopt);
            self.asm.pop(Reg::X0);
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(Reg::X0); // the argument register below
        self.asm.save_link();
        self.asm.add_reg_imm(Reg::X0, base, offset);
        self.asm.branch(push, BranchKind::Link);
        self.asm.restore_link();
        self.asm.pop(Reg::X0);
    }

    /// Push `reg` onto the machine stack *and* root that stack slot, for a
    /// heap pointer that must stay live while a later subexpression
    /// allocates. The machine stack is invisible to the collector, so a
    /// plain `push` would leave the value unreachable at a collection --
    /// this makes the temporary a precise root for exactly its lifetime.
    /// Pair with `pop_rooted`. Preserves every register.
    ///
    /// Under `--gc=generational` the machine-stack slot holds a RootCell
    /// pointer instead of the value, so a pause has no slot to visit.
    fn push_rooted(&mut self, reg: Reg) {
        let start = self.asm.code_end();
        self.emit_push_rooted(reg);
        self.last_rooted_push = Some((start, self.asm.code_end(), reg));
    }

    /// Push a value that is no reference.
    fn push_word(&mut self, reg: Reg) {
        let start = self.asm.code_end();
        self.asm.push(reg);
        self.last_push = Some((start, self.asm.code_end(), reg));
    }

    /// Pop what `push_word` pushed.
    fn pop_word(&mut self, reg: Reg) {
        // Nothing ran since the push: the value is still in its register.
        if let Some((start, end, pushed)) = self.last_push.take()
            && end == self.asm.code_end()
            && self.asm.undo_to(start)
        {
            if pushed != reg {
                self.asm.mov_reg(reg, pushed);
            }
            return;
        }
        self.asm.pop(reg);
    }

    fn emit_push_rooted(&mut self, reg: Reg) {
        if self.gc_gen.is_some() {
            let root = self.new_root();
            self.pushed_roots.push(root);
            self.note(Event::Push(root.number));
            let adopt = self.gen_labels().root_adopt;
            self.asm.push(reg); // [sp] = the value, then its cell
            if !root.in_cell {
                return;
            }
            self.asm.push(Reg::X0); // x0 is the argument register below
            self.asm.add_reg_sp_imm(Reg::X0, M::PUSH_STRIDE); // &value slot
            self.emit_root_cell_call(adopt);
            self.asm.pop(Reg::X0);
            return;
        }
        let push = self.shadow_push_routine_label();
        self.asm.push(reg); // [sp] = the value, and the slot to root
        self.asm.save_link();
        self.asm.push(Reg::X0); // x0 is the argument register below
        self.asm
            .add_reg_sp_imm(Reg::X0, M::PUSH_STRIDE + M::LINK_BYTES); // &value slot
        self.asm.branch(push, BranchKind::Link);
        self.asm.pop(Reg::X0);
        self.asm.restore_link();
    }

    /// Pop a `push_rooted` temporary into `reg`, dropping its root.
    fn pop_rooted(&mut self, reg: Reg) {
        // Nothing ran since the push, as for the last argument of a call: the
        // value is still in its register.
        let root = self.pushed_roots.pop();
        self.unmatched_roots |= self.gc_gen.is_some() && root.is_none();
        if let Some((start, end, pushed)) = self.last_rooted_push.take()
            && end == self.asm.code_end()
            && self.asm.undo_to(start)
        {
            if pushed != reg {
                self.asm.mov_reg(reg, pushed);
            }
            return;
        }
        if self.gc_gen.is_some() {
            let in_cell = root.is_none_or(|root| root.in_cell);
            if let Some(root) = root {
                self.note(Event::Pop(root.number));
            }
            self.asm.pop(reg);
            if !in_cell {
                return;
            }
            // Read the value through the cell before the cell is popped.
            self.emit_cell_value(reg);
            self.emit_pop_cells(1);
            return;
        }
        self.emit_shadow_pop(1);
        self.asm.pop(reg);
    }

    /// `reg` holds a RootCell pointer: replace it with the cell's value,
    /// through the root load barrier. Preserves every other register.
    fn emit_cell_value(&mut self, reg: Reg) {
        if reg == Reg::X0 {
            self.emit_root_load();
        } else {
            self.asm.push(Reg::X0);
            self.asm.mov_reg(Reg::X0, reg);
            self.emit_root_load();
            self.asm.mov_reg(reg, Reg::X0);
            self.asm.pop(Reg::X0);
        }
    }

    /// `ldr dst, [base, #offset]` of a slot rooted by `emit_root_address`
    /// or `push_rooted`: under `--gc=generational` the slot holds a RootCell
    /// pointer, so the value is read through the cell.
    fn load_rooted_field(&mut self, dst: Reg, base: Reg, offset: u32) {
        self.asm.ldr_imm(dst, base, offset);
        if self.gc_gen.is_some() {
            self.emit_cell_value(dst);
        }
    }

    /// Generational: move the frame slot at `offset` (which holds a heap
    /// reference or null) into a fresh RootCell, as a temporary.
    fn adopt_temp_cell(&mut self, offset: u32) {
        debug_assert!(self.root_at(offset).is_none());
        let root = self.new_root();
        let slot = RootSlot { offset, root };
        self.emit_open_root(slot);
        self.temp_cells.push(slot);
    }

    /// Drop `count` roots counted in `scope_root_counts`: the frame-slot
    /// temporaries taken last. Preserves every register.
    fn drop_frame_roots(&mut self, count: usize) {
        self.emit_drop_temp_roots(count);
        if self.gc_gen.is_some() {
            self.temp_cells.truncate(self.temp_cells.len() - count);
        }
    }

    /// The code for that alone, on a way that leaves early.
    fn emit_drop_temp_roots(&mut self, count: usize) {
        let mut cells = count;
        if self.gc_gen.is_some() {
            let keep = self
                .temp_cells
                .len()
                .checked_sub(count)
                .expect("generational temporary roots balanced");
            cells = cells_among(&self.temp_cells[keep..]);
        }
        self.emit_shadow_pop(cells);
    }

    /// `ldr reg, [x29, #offset]`, through the RootCell when the slot is a
    /// rooted generational temporary. Preserves every other register.
    fn load_slot(&mut self, reg: Reg, offset: u32) {
        if let Some(parts) = self.parts.get(&offset).cloned() {
            self.note_whole(&parts);
        }
        let root = self.root_at(offset);
        if let Some(root) = root {
            self.note(Event::Read(root.number));
        }
        match self.homes.get(&offset) {
            Some(Home::Word(home)) => return self.asm.mov_reg(reg, *home),
            Some(Home::Double(home)) => return self.asm.fmov_x_from_d(reg, *home),
            None => {}
        }
        if root.is_some_and(|root| root.in_cell) {
            self.asm.load_local(reg, offset);
            self.emit_cell_value(reg);
            return;
        }
        let mut held = self.held_here();
        match held.slots.iter().find(|(_, slot)| *slot == offset) {
            Some((register, _)) if *register == reg => {}
            Some((register, _)) => self.asm.mov_reg(reg, *register),
            None => self.asm.load_local(reg, offset),
        }
        held.changes(reg);
        held.slots.push((reg, offset));
        self.hold_on(held);
    }

    /// What registers hold at the end of the code so far: nothing if other code
    /// came since that was noted, or a label that something may jump to.
    fn held_here(&mut self) -> Held {
        let here = (self.asm.code_end(), self.asm.flow().labels);
        if (self.held.end, self.held.labels) == here {
            self.held.clone()
        } else {
            Held::default()
        }
    }

    /// `held` still holds at the end of the code so far.
    fn hold_on(&mut self, held: Held) {
        self.held = Held {
            end: self.asm.code_end(),
            labels: self.asm.flow().labels,
            ..held
        };
    }

    /// `str reg, [x29, #offset]`, through the RootCell when the slot is a
    /// rooted generational temporary. Preserves every register.
    fn store_slot(&mut self, reg: Reg, offset: u32) {
        match self.homes.get(&offset) {
            Some(Home::Word(home)) => return self.asm.mov_reg(*home, reg),
            Some(Home::Double(home)) => return self.asm.fmov_d_from_x(*home, reg),
            None => {}
        }
        let root = self.root_at(offset);
        if let Some(root) = root {
            self.note(Event::Write(root.number));
        }
        if !root.is_some_and(|root| root.in_cell) {
            let mut held = self.held_here();
            self.asm.store_local(reg, offset);
            held.slots.retain(|(_, slot)| *slot != offset);
            held.slots.push((reg, offset));
            self.hold_on(held);
            return;
        }
        if reg == Reg::X0 {
            self.emit_store_cell(offset);
            return;
        }
        self.asm.push(Reg::X0);
        self.asm.mov_reg(Reg::X0, reg);
        self.emit_store_cell(offset);
        self.asm.pop(Reg::X0);
    }

    /// Drop `count` shadow-stack roots. Preserves every register.
    fn emit_shadow_pop(&mut self, count: usize) {
        if count == 0 {
            return;
        }
        if self.gc_gen.is_some() {
            self.emit_pop_cells(count);
            return;
        }
        let pop = self.shadow_pop_routine_label();
        self.asm.save_link();
        for _ in 0..count {
            self.asm.branch(pop, BranchKind::Link);
        }
        self.asm.restore_link();
    }

    /// M7: copy the string object in x0 onto the GC heap, leaving the copy
    /// in x0.
    ///
    /// String *literals* live in the read-only `__TEXT,__const` image, so
    /// they have no object header: the collector cannot size them, and
    /// marking one would try to write a mark bit into read-only memory.
    /// Every literal is therefore materialised as a heap copy, which makes
    /// `Str` mean "heap string" everywhere and keeps every reference the
    /// mutator can store or root a real, traceable object. (The x86-64
    /// backend gets the same guarantee by distinguishing StaticString from
    /// HeapString in its value model and copying at the boundary.)
    ///
    /// The source is in the immovable image, so it is parked on the machine
    /// stack *without* a root -- rooting a non-heap pointer would send the
    /// collector into `__const` looking for a header.
    /// A heap string holding the NUL-terminated bytes at the pointer in x0.
    /// The length is measured first, since a C string does not carry one.
    /// A heap string from the `x2` bytes at `x9`, which must lie outside the
    /// heap (rodata or the machine stack) so the allocation cannot move them.
    fn emit_heap_string_from_bytes(&mut self) {
        self.asm.push(Reg::X9);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = object, x2 preserved
        self.asm.pop(Reg::X2);
        self.asm.pop(Reg::X6);
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // destination bytes
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// An environment-variable name known while compiling, left in the
    /// (x9 bytes, x10 length) pair `emit_environment_lookup` reads.
    fn emit_environment_static_key(&mut self, key: &[u8]) {
        let offset = self.asm.intern_rodata(key);
        self.asm.load_rodata_address(Reg::X9, offset);
        self.asm.mov_imm64(Reg::X10, key.len() as u64);
    }

    /// `Dir#current()`: libSystem getcwd returns the supplied native
    /// buffer on success or a null pointer on failure.
    fn emit_dir_current(&mut self) {
        self.emit_directory_name(NativeCall::CurrentDirectory, "Dir#current failed");
    }

    /// x0 = the path `call` writes into the buffer it is given.
    fn emit_directory_name(&mut self, call: NativeCall, failure: &str) {
        const PATH_BUF_SIZE: u32 = 4096;
        // Allocate the buffer with the immediate form of sub, whose operand
        // is limited to 12 bits.
        self.asm.sub_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.sub_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.add_reg_sp_imm(Reg::X0, 0);
        self.asm.mov_imm64(Reg::X1, u64::from(PATH_BUF_SIZE));
        self.emit_native_call(call);
        let ready = self.asm.new_label();
        self.asm.branch(ready, BranchKind::CompareNonZero(Reg::X0));
        self.emit_late_error(failure.to_owned());
        self.asm.bind(ready);
        self.emit_heap_string_from_cstring();
        self.asm.add_sp_imm(PATH_BUF_SIZE / 2);
        self.asm.add_sp_imm(PATH_BUF_SIZE / 2);
    }

    fn emit_print_int_line(&mut self) {
        self.asm.prepare_int_line_write();
        self.emit_os_call(OsCall::Write);
        self.asm.add_sp_imm(32);
    }

    fn emit_heap_string_from_cstring(&mut self) {
        // x9 = the bytes; x2 = length, counted to the terminator.
        self.asm.mov_reg(Reg::X9, Reg::X0);
        self.asm.mov_imm64(Reg::X2, 0);
        let measure = self.asm.new_label();
        let measured = self.asm.new_label();
        self.asm.bind(measure);
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X9, Reg::X2);
        self.asm.branch(measured, BranchKind::CompareZero(Reg::X11));
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(measure, BranchKind::Unconditional);
        self.asm.bind(measured);
        // The source is outside the heap (it is argv), so it cannot move
        // during the allocation and needs no root.
        self.asm.push(Reg::X9);
        self.asm.push(Reg::X2);
        self.emit_alloc_raw_string(Reg::X2); // x5 = object, x2 preserved
        self.asm.pop(Reg::X2);
        self.asm.pop(Reg::X6);
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // destination bytes
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// A NUL-terminated copy of the string object in x0, left as a byte pointer
    /// in x0: the syscalls take C strings, and a Klassic string is
    /// length-prefixed without a terminator. Used for a path that is only known
    /// at run time -- a literal one interns into rodata already terminated.
    fn emit_cstring_copy(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.push_rooted(Reg::X0); // the source survives the allocation
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1); // room for the terminator
        self.emit_alloc_raw_string(Reg::X2); // x5 = buffer, x2 preserved
        self.pop_rooted(Reg::X6); // source
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // the buffer's own length
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1); // bytes to copy
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst payload
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // src payload
        // The copy advances x7 past the last byte, which is where the
        // terminator goes.
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_imm64(Reg::X3, 0);
        self.asm.strb_post_increment(Reg::X3, Reg::X7);
        self.asm.add_reg_imm(Reg::X0, Reg::X5, 8);
    }

    /// Leave a C string for `path` in x0, whether it is a literal or computed.
    fn emit_path_cstring(&mut self, path: &Expr) -> Result<(), Diagnostic> {
        if let Expr::String { value, .. } = path {
            let offset = self.asm.intern_nul_terminated(value);
            self.asm.load_rodata_address(Reg::X0, offset);
            return Ok(());
        }
        if self.expression(path)? != ValueType::Str {
            return Err(unsupported(path.span(), "a path that is not a string"));
        }
        self.emit_cstring_copy();
        Ok(())
    }

    /// Replace a string in x0 that is `null` with the text it shows as.
    fn emit_null_string_as_text(&mut self) {
        if !self.null_checks() {
            return;
        }
        let present = self.asm.new_label();
        self.asm
            .branch(present, BranchKind::CompareNonZero(Reg::X0));
        let text = self.asm.intern_string_object("null");
        self.asm.load_rodata_address(Reg::X0, text);
        self.emit_heap_string_copy();
        self.asm.bind(present);
    }

    /// `emit_str_eq` of two strings either of which may be `null`, which
    /// equals only itself.
    fn emit_nullable_str_eq(&mut self) {
        if !self.null_checks() {
            self.emit_str_eq();
            return;
        }
        let by_address = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm
            .branch(by_address, BranchKind::CompareZero(Reg::X0));
        self.asm
            .branch(by_address, BranchKind::CompareZero(Reg::X1));
        self.emit_str_eq();
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(by_address);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.cset(Reg::X0, Cond::Eq);
        self.asm.bind(done);
    }

    /// x0 = an object of its own for the string in x0, which is a literal.
    fn emit_heap_string_copy(&mut self) {
        let label = *self
            .string_copy_label
            .get_or_insert_with(|| self.asm.new_label());
        self.emit_routine_call(label);
    }

    /// Call a routine that comes at the end of the program.
    fn emit_routine_call(&mut self, label: Label) {
        self.asm.call_routine(label);
    }

    fn emit_string_copy_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.push(Reg::X0); // source: rodata never moves
        self.emit_alloc_raw_string(Reg::X2); // x5 = copy, x2 preserved
        self.asm.pop(Reg::X6); // source
        self.asm.str_imm(Reg::X2, Reg::X5, 0); // copy's length
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst payload
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8); // src payload
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// The routine itself, which the GC emission binds.
    fn load_barrier_label(&mut self) -> Label {
        match self.gc_load_barrier_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_load_barrier_label = Some(label);
                label
            }
        }
    }

    /// What a barriered read calls: the wrapper that saves this backend's
    /// live registers around the routine.
    fn barrier_trampoline_label(&mut self) -> Label {
        match self.gc_barrier_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_barrier_trampoline_label = Some(label);
                label
            }
        }
    }

    /// The same around `field_load_check` (`--gc-verify` only).
    fn store_check_trampoline_label(&mut self) -> Label {
        match self.gc_store_check_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_store_check_trampoline_label = Some(label);
                label
            }
        }
    }

    fn check_trampoline_label(&mut self) -> Label {
        match self.gc_check_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_check_trampoline_label = Some(label);
                label
            }
        }
    }

    /// The same for an allocation.
    fn alloc_trampoline_label(&mut self) -> Label {
        match self.gc_alloc_trampoline_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.gc_alloc_trampoline_label = Some(label);
                label
            }
        }
    }

    fn store_trampoline_label(&mut self) -> Label {
        if let Some(label) = self.gc_store_trampoline_label {
            return label;
        }
        let label = self.asm.new_label();
        self.gc_store_trampoline_label = Some(label);
        label
    }

    /// Emit the call wrappers. Each saves the registers this backend has live
    /// across its routine, calls it, restores, and returns -- so the policy
    /// lives in one place instead of at every call site, and a register the
    /// routine clobbers cannot be forgotten at one site and remembered at
    /// another.
    fn emit_gc_call_trampolines(&mut self) {
        // The generational collector's own wrappers serve these two.
        if self.gc_gen.is_none() {
            let store_wrapper = self.store_trampoline_label();
            let store = self.gc_store_pointer_entry();
            self.asm.bind(store_wrapper);
            self.asm.push_frame_record();
            self.asm.push(Reg::X0);
            self.asm.push_group(&ALLOC_SAVED);
            self.asm.branch(store, BranchKind::Link);
            self.asm.pop_group(&ALLOC_SAVED);
            self.asm.pop(Reg::X0);
            self.asm.pop_frame_record();
            self.asm.ret();

            let alloc_wrapper = self.alloc_trampoline_label();
            let alloc = self.gc_alloc_entry_label();
            self.asm.bind(alloc_wrapper);
            self.asm.push_frame_record();
            self.asm.push_group(&ALLOC_SAVED);
            self.asm.branch(alloc, BranchKind::Link);
            self.asm.pop_group(&ALLOC_SAVED);
            self.asm.pop_frame_record();
            self.asm.ret();
        }

        let barrier = self.barrier_trampoline_label();
        let slow = match &self.gc_gen {
            Some(_) => self.gen_labels().field_load,
            None => self.load_barrier_label(),
        };
        self.asm.bind(barrier);
        self.asm.push_frame_record(); // the bl clobbers x30
        self.asm.push_group(&BARRIER_SAVED);
        self.asm.branch(slow, BranchKind::Link);
        self.asm.pop_group(&BARRIER_SAVED);
        self.asm.pop_frame_record();
        self.asm.ret();

        if self.gc_gen.is_some() {
            self.emit_store_fast_routine(false);
            self.emit_store_fast_routine(true);
        }
        if self.gc_gen.is_some() && self.gen_labels().verify_heap {
            let check = self.gen_labels().field_load_check;
            // x0 = the word, x1 = the inline result (saved and restored
            // unchanged by the list).
            let wrapper = self.check_trampoline_label();
            self.asm.bind(wrapper);
            self.asm.push_frame_record();
            self.asm.push_group(&BARRIER_SAVED);
            self.asm.branch(check, BranchKind::Link);
            self.asm.pop_group(&BARRIER_SAVED);
            self.asm.pop_frame_record();
            self.asm.ret();

            // x0 = the old word, x4 = the value, x5 = the slot; the check
            // preserves every register.
            let check = self.gen_labels().field_store_check;
            let wrapper = self.store_check_trampoline_label();
            self.asm.bind(wrapper);
            self.asm.push_frame_record();
            self.asm.push_group(&BARRIER_SAVED);
            self.asm.branch(check, BranchKind::Link);
            self.asm.pop_group(&BARRIER_SAVED);
            self.asm.pop_frame_record();
            self.asm.ret();
        }
    }

    /// M7: load a heap *pointer* out of `[base + offset]` through the GC
    /// load barrier, leaving the raw (colour-stripped) pointer in x0.
    ///
    /// This is the read half of the collector's mutator contract, and it is
    /// what makes incremental marking sound: a load of a
    /// not-currently-good-coloured reference takes the slow path, which
    /// follows forwarding, self-heals the field, and -- during Mark -- marks
    /// the loaded object. Without it a mutator could move the last reference
    /// to an object from an untraced slot into an already-traced one and
    /// hide it from the marker.
    ///
    /// Fast path (4 instructions):
    /// ```text
    ///   add x8, base, #offset   ; field address, also the slow-path arg
    ///   ldr x0, [x8]            ; the colour-tagged value
    ///   tst x0, x26             ; bad colour? (BadMask)
    ///   b.eq fast               ; good / raw / null -> no slow path
    ///   ...slow...
    /// fast:
    ///   and x0, x0, x24         ; strip the colour (ColorStrip)
    /// ```
    /// Until go-live nothing colours a stored pointer, so `tst` always sees
    /// zero and `and` changes nothing: the barrier is a semantic no-op that
    /// can land and be CI-validated ahead of the flip.
    ///
    /// Contract: result in x0; clobbers x0 and x8 only. The rare slow path
    /// saves x29/x30 (it makes a `bl`) plus every caller-saved register the
    /// portable routine may touch, so leaf helpers can barrier without
    /// building a frame.
    fn emit_gc_load_ptr(&mut self, base: Reg, offset: u32) {
        self.asm.add_reg_imm(Reg::X8, base, offset);
        self.emit_gc_load_barriered();
    }

    /// The barrier proper: x8 = field address on entry, x0 = the raw
    /// pointer on exit. The test, the call and the strip are the shared
    /// ones; what this backend adds is a wrapper around the slow routine
    /// that saves the registers it has live there -- once, rather than at
    /// each of these sites.
    fn emit_gc_load_barriered(&mut self) {
        if self.gc_gen.is_some() {
            self.emit_generational_field_load();
            return;
        }
        self.asm.ldr_imm(Reg::X0, Reg::X8, 0);
        let slow = self.barrier_trampoline_label();
        match &self.legacy_gc {
            Some(gc) if !M::HAS_COLOR_REGISTERS => {
                gc.emit_load_barrier(self.asm.shared(), slow, portable_asm::Reg::OwnerContext);
            }
            _ => crate::portable_asm::emit_gc_load_barrier(self.asm.shared(), slow),
        }
    }

    /// Allocate a GC heap string whose payload is `[len][bytes...]`, with
    /// the character count in `len` (any register other than x4/x5). The
    /// object gets the usual 16-byte header from `gc_alloc` and the *user*
    /// pointer lands in x5, so callers keep writing the length at
    /// `[x5 + 0]` and the bytes from `[x5 + 8]`. A string has no inner
    /// pointers, hence RAW_BYTES.
    ///
    /// `len` survives the call unless it is x0 (the result register the
    /// allocator returns in). Callers holding a heap reference across this
    /// must root it -- allocating can now collect.
    fn emit_alloc_raw_string(&mut self, len: Reg) {
        // payload = align8(len + 8): the 8-byte length field plus the bytes.
        self.asm.add_reg_imm(Reg::X5, len, 15);
        self.asm.lsr_imm(Reg::X5, Reg::X5, 3);
        self.asm.lsl_imm(Reg::X5, Reg::X5, 3);
        self.emit_gc_alloc_call(crate::gc_shape::BuiltinShape::RawBytes); // x0 = user pointer
        self.asm.mov_reg(Reg::X5, Reg::X0); // the documented result register
    }

    /// Copy `count` bytes into a separate destination in normal memory.
    /// `count` reaches zero, `src`/`dst` advance, `scratch` is clobbered.
    pub(super) fn emit_copy_bytes(&mut self, count: Reg, src: Reg, dst: Reg, scratch: Reg) {
        let words = self.asm.new_label();
        let copy_loop = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(words);
        self.asm.cmp_imm(count, 8);
        self.asm
            .branch(copy_loop, BranchKind::Conditional(Cond::Cc));
        self.asm.ldr_post_increment(scratch, src);
        self.asm.str_post_increment(scratch, dst);
        self.asm.sub_reg_imm(count, count, 8);
        self.asm.branch(words, BranchKind::Unconditional);
        self.asm.bind(copy_loop);
        self.asm.branch(done, BranchKind::CompareZero(count));
        self.asm.ldrb_post_increment(scratch, src);
        self.asm.strb_post_increment(scratch, dst);
        self.asm.sub_reg_imm(count, count, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(done);
    }

    /// String concatenation: a in x0, b in x1 → fresh heap object in
    /// x0. Layout is `[len][a bytes][b bytes]`.
    fn emit_str_concat(&mut self) {
        let label = *self
            .concat_label
            .get_or_insert_with(|| self.asm.new_label());
        self.emit_routine_call(label);
    }

    fn emit_concat_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X3);
        // Allocating can collect, so both operands are parked as roots and
        // taken back (with their post-collection addresses) afterwards.
        self.push_rooted(Reg::X0);
        self.push_rooted(Reg::X1);
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X1);
        self.pop_rooted(Reg::X0);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X1, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// `startsWith(s, prefix)`: s in x0, prefix in x1 -> Bool in x0.
    fn emit_str_starts_with(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        let fail = self.asm.new_label();
        let ok = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(ok, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(fail);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// `String#byteIndexOf(s, needle)` / `String#byteLastIndexOf(s, needle)`:
    /// s in x0, needle in x1 -> the byte offset in x0, or -1, and in x2 the
    /// address of the bytes of s. Scanning forward and keeping the last match
    /// finds the last one.
    fn emit_str_index_of(&mut self, last: bool) {
        self.asm.mov_imm64(Reg::X6, 0);
        self.emit_str_index_from(last);
    }

    /// The same from the byte offset in x6 on. Leaves x1 as it is.
    fn emit_str_index_from(&mut self, last: bool) {
        let not_found = self.asm.new_label();
        let done = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X3, Reg::X0, 0); // haystack length
        self.asm.ldr_imm(Reg::X5, Reg::X1, 0); // needle length
        self.asm.add_reg_imm(Reg::X2, Reg::X0, 8); // haystack bytes
        self.asm.add_reg_imm(Reg::X4, Reg::X1, 8); // needle bytes
        self.asm.cmp_reg(Reg::X5, Reg::X3);
        self.asm
            .branch(not_found, BranchKind::Conditional(Cond::Gt));
        self.asm.mov_imm64(Reg::X7, u64::MAX); // best so far = -1
        let outer = self.asm.new_label();
        let inner = self.asm.new_label();
        let matched = self.asm.new_label();
        let advance = self.asm.new_label();
        self.asm.bind(outer);
        // Stop once fewer bytes are left than the needle needs.
        self.asm.sub_reg(Reg::X11, Reg::X3, Reg::X6);
        self.asm.cmp_reg(Reg::X11, Reg::X5);
        self.asm.branch(done, BranchKind::Conditional(Cond::Lt));
        self.asm.add_reg(Reg::X10, Reg::X2, Reg::X6); // haystack cursor
        self.asm.mov_reg(Reg::X11, Reg::X4); // needle cursor
        self.asm.mov_reg(Reg::X8, Reg::X5); // bytes left to compare
        self.asm.bind(inner);
        self.asm.branch(matched, BranchKind::CompareZero(Reg::X8));
        self.asm.ldrb_post_increment(Reg::X9, Reg::X10);
        self.asm.ldrb_post_increment(Reg::X12, Reg::X11);
        self.asm.cmp_reg(Reg::X9, Reg::X12);
        self.asm.branch(advance, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X8, Reg::X8, 1);
        self.asm.branch(inner, BranchKind::Unconditional);
        self.asm.bind(matched);
        if last {
            self.asm.mov_reg(Reg::X7, Reg::X6);
        } else {
            self.asm.mov_reg(Reg::X0, Reg::X6);
            self.asm.branch(end, BranchKind::Unconditional);
        }
        self.asm.bind(advance);
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 1);
        self.asm.branch(outer, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X7);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, u64::MAX);
        self.asm.bind(end);
    }

    /// `endsWith(s, suffix)`: s in x0, suffix in x1 -> Bool in x0.
    fn emit_str_ends_with(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        let fail = self.asm.new_label();
        let ok = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
        self.asm.sub_reg(Reg::X8, Reg::X2, Reg::X3);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg(Reg::X6, Reg::X6, Reg::X8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        self.asm.bind(byte_loop);
        self.asm.branch(ok, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(fail, BranchKind::Conditional(Cond::Ne));
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(ok);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(fail);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// Order two strings by code point, which is UTF-8 byte order: lhs in
    /// x0, rhs in x1 -> x0 = 0 (less), 1 (equal) or 2 (greater). A proper
    /// prefix orders first.
    fn emit_str_order(&mut self) {
        let less = self.asm.new_label();
        let greater = self.asm.new_label();
        let lhs_end = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X1, 8);
        let byte_loop = self.asm.new_label();
        // Pass over words that are the same.
        let words = self.asm.new_label();
        self.asm.bind(words);
        for left in [Reg::X2, Reg::X3] {
            self.asm.cmp_imm(left, 8);
            self.asm
                .branch(byte_loop, BranchKind::Conditional(Cond::Cc));
        }
        self.asm.ldr_imm(Reg::X4, Reg::X6, 0);
        self.asm.ldr_imm(Reg::X5, Reg::X7, 0);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm
            .branch(byte_loop, BranchKind::Conditional(Cond::Ne));
        for (left, at) in [(Reg::X2, Reg::X6), (Reg::X3, Reg::X7)] {
            self.asm.sub_reg_imm(left, left, 8);
            self.asm.add_reg_imm(at, at, 8);
        }
        self.asm.branch(words, BranchKind::Unconditional);
        self.asm.bind(byte_loop);
        self.asm.branch(lhs_end, BranchKind::CompareZero(Reg::X2));
        self.asm.branch(greater, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X4, Reg::X6);
        self.asm.ldrb_post_increment(Reg::X5, Reg::X7);
        self.asm.cmp_reg(Reg::X4, Reg::X5);
        self.asm.branch(less, BranchKind::Conditional(Cond::Cc));
        self.asm.branch(greater, BranchKind::Conditional(Cond::Hi));
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.sub_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(byte_loop, BranchKind::Unconditional);
        self.asm.bind(lhs_end);
        self.asm.branch(less, BranchKind::CompareNonZero(Reg::X3));
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(less);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(greater);
        self.asm.mov_imm64(Reg::X0, 2);
        self.asm.bind(end);
    }

    /// x0 = whether the strings in x0 and x1 are the same.
    fn emit_str_eq(&mut self) {
        let differ = self.asm.new_label();
        let same = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.branch(same, BranchKind::Conditional(Cond::Eq));
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        self.asm.branch(differ, BranchKind::Conditional(Cond::Ne));
        // x6 and x7 are 8 bytes before what is to be compared, x2 its length.
        self.asm.mov_reg(Reg::X6, Reg::X0);
        self.asm.mov_reg(Reg::X7, Reg::X1);
        let words = self.asm.new_label();
        let rest = self.asm.new_label();
        self.asm.bind(words);
        self.asm.cmp_imm(Reg::X2, 8);
        self.asm.branch(rest, BranchKind::Conditional(Cond::Cc));
        self.asm.ldr_imm(Reg::X3, Reg::X6, 8);
        self.asm.ldr_imm(Reg::X4, Reg::X7, 8);
        self.asm.cmp_reg(Reg::X3, Reg::X4);
        self.asm.branch(differ, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X6, Reg::X6, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X7, 8);
        self.asm.sub_reg_imm(Reg::X2, Reg::X2, 8);
        self.asm.branch(words, BranchKind::Unconditional);
        // The word that ends with the last byte. It begins with bytes that are
        // the same already, of the length if the strings are short.
        self.asm.bind(rest);
        self.asm.add_reg(Reg::X6, Reg::X6, Reg::X2);
        self.asm.add_reg(Reg::X7, Reg::X7, Reg::X2);
        self.asm.ldr_imm(Reg::X3, Reg::X6, 0);
        self.asm.ldr_imm(Reg::X4, Reg::X7, 0);
        self.asm.cmp_reg(Reg::X3, Reg::X4);
        self.asm.branch(differ, BranchKind::Conditional(Cond::Ne));
        self.asm.bind(same);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(differ);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(end);
    }

    /// `toUpperCase`/`toLowerCase`: s in x0 -> fresh string object in
    /// x0, ASCII bytes shifted, everything else copied unchanged
    /// (ASCII only -- no full Unicode case tables).
    fn emit_str_ascii_case(&mut self, to_upper: bool) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        // The source is a heap object that must survive the allocation, and
        // its payload pointer is re-derived afterwards rather than carried
        // across (so a relocating collector cannot leave it dangling).
        self.push_rooted(Reg::X0);
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X7, Reg::X2);
        let loop_start = self.asm.new_label();
        let store = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X7));
        self.asm.ldrb_post_increment(Reg::X1, Reg::X3);
        let (lo, hi) = if to_upper { (b'a', b'z') } else { (b'A', b'Z') };
        self.asm.cmp_imm(Reg::X1, u32::from(lo));
        self.asm.branch(store, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X1, u32::from(hi));
        self.asm.branch(store, BranchKind::Conditional(Cond::Gt));
        if to_upper {
            self.asm.sub_reg_imm(Reg::X1, Reg::X1, 32);
        } else {
            self.asm.add_reg_imm(Reg::X1, Reg::X1, 32);
        }
        self.asm.bind(store);
        self.asm.strb_post_increment(Reg::X1, Reg::X6);
        self.asm.sub_reg_imm(Reg::X7, Reg::X7, 1);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// UTF-8 aware `reverse`: s in x0 -> fresh string object in x0
    /// with characters in reverse order (bytes within each character
    /// preserved). Scans backward from the end to find each
    /// character's start byte (top bits != `10`), then copies that
    /// character's bytes forward into the output at the current write
    /// cursor -- characters are discovered in reverse order, so
    /// writing them in discovery order reverses the string.
    fn emit_str_reverse(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.push_rooted(Reg::X0); // survives the allocation
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8); // re-derived payload
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X8, Reg::X2);
        self.asm.mov_imm64(Reg::X9, 0);

        let outer_loop = self.asm.new_label();
        let find_start = self.asm.new_label();
        let copy_start = self.asm.new_label();
        let copy_loop = self.asm.new_label();
        let copy_done = self.asm.new_label();
        let done = self.asm.new_label();

        self.asm.bind(outer_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X8));
        self.asm.mov_reg(Reg::X10, Reg::X8);

        self.asm.bind(find_start);
        self.asm.sub_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X3, Reg::X10);
        self.asm.lsr_imm(Reg::X11, Reg::X11, 6);
        self.asm.cmp_imm(Reg::X11, 2);
        self.asm
            .branch(copy_start, BranchKind::Conditional(Cond::Ne));
        self.asm
            .branch(find_start, BranchKind::CompareNonZero(Reg::X10));

        self.asm.bind(copy_start);
        self.asm.mov_reg(Reg::X12, Reg::X10);
        self.asm.bind(copy_loop);
        self.asm.cmp_reg(Reg::X12, Reg::X8);
        self.asm
            .branch(copy_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X11, Reg::X3, Reg::X12);
        self.asm.strb_reg_offset(Reg::X11, Reg::X6, Reg::X9);
        self.asm.add_reg_imm(Reg::X12, Reg::X12, 1);
        self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);

        self.asm.bind(copy_done);
        self.asm.mov_reg(Reg::X8, Reg::X10);
        self.asm.branch(outer_loop, BranchKind::Unconditional);

        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `trim`/`trimLeft`/`trimRight`: s in x0 -> fresh string object
    /// in x0 with leading/trailing ASCII whitespace stripped (ASCII
    /// only, matching the x86_64 backend's accepted precedent -- not
    /// Rust's Unicode-aware `str::trim`).
    fn emit_str_trim(&mut self, trim_left: bool, trim_right: bool) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_imm64(Reg::X9, 0);

        if trim_left {
            let left_loop = self.asm.new_label();
            let left_done = self.asm.new_label();
            self.asm.bind(left_loop);
            self.asm.cmp_reg(Reg::X9, Reg::X2);
            self.asm
                .branch(left_done, BranchKind::Conditional(Cond::Ge));
            self.asm.ldrb_reg_offset(Reg::X4, Reg::X3, Reg::X9);
            self.asm.is_ascii_whitespace_into(Reg::X4, Reg::X5);
            self.asm.branch(left_done, BranchKind::CompareZero(Reg::X5));
            self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
            self.asm.branch(left_loop, BranchKind::Unconditional);
            self.asm.bind(left_done);
        }

        self.asm.mov_reg(Reg::X8, Reg::X2);
        if trim_right {
            let right_loop = self.asm.new_label();
            let right_done = self.asm.new_label();
            self.asm.bind(right_loop);
            self.asm.cmp_reg(Reg::X8, Reg::X9);
            self.asm
                .branch(right_done, BranchKind::Conditional(Cond::Le));
            self.asm.sub_reg_imm(Reg::X8, Reg::X8, 1);
            self.asm.ldrb_reg_offset(Reg::X4, Reg::X3, Reg::X8);
            self.asm.is_ascii_whitespace_into(Reg::X4, Reg::X5);
            self.asm
                .branch(right_loop, BranchKind::CompareNonZero(Reg::X5));
            self.asm.add_reg_imm(Reg::X8, Reg::X8, 1);
            self.asm.bind(right_done);
        }

        self.asm.sub_reg(Reg::X2, Reg::X8, Reg::X9);
        // X9 (trim start index) is outside the X0-X5 range
        // `emit_alloc`'s heap-grow path preserves, so it must be saved
        // across the call explicitly rather than folded into X6
        // beforehand (a prior version computed the slice pointer here
        // and lost it to a heap-grow mmap when the bump allocator's
        // segment was full).
        self.asm.push(Reg::X9); // a scalar index
        self.push_rooted(Reg::X0); // the source object
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.pop(Reg::X9);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8); // re-derived payload
        self.asm.add_reg(Reg::X6, Reg::X3, Reg::X9);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X8);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `join(list, separator)`: cons-list head in x0, separator
    /// string in x1 -> fresh string object in x0. Two passes: the
    /// first walks the list to total the element byte lengths and
    /// count them (so the separator's contribution, `sep_len` times
    /// `count minus one`, is known before allocating); the second
    /// walks it again, copying each element into a single exact-size
    /// allocation with the separator interspersed between elements
    /// (never before the first or after the last).
    fn emit_str_join(&mut self) {
        self.asm.mov_reg(Reg::X10, Reg::X0);
        // The barriered cell reads below clobber x0, so the list head is
        // parked for the second pass -- as a root, since a collection can
        // now happen while it waits.
        self.push_rooted(Reg::X0);
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.mov_imm64(Reg::X9, 0);
        let count_loop = self.asm.new_label();
        let count_done = self.asm.new_label();
        self.asm.bind(count_loop);
        self.asm
            .branch(count_done, BranchKind::CompareZero(Reg::X10));
        self.emit_gc_load_ptr(Reg::X10, 0); // x0 = element (barriered)
        self.asm.mov_reg(Reg::X11, Reg::X0);
        self.asm.ldr_imm(Reg::X12, Reg::X11, 0); // its length (a scalar)
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X12);
        self.asm.add_reg_imm(Reg::X9, Reg::X9, 1);
        self.emit_gc_load_ptr(Reg::X10, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_done);
        self.pop_rooted(Reg::X0); // the list head again

        let no_sep = self.asm.new_label();
        self.asm.cmp_imm(Reg::X9, 0);
        self.asm.branch(no_sep, BranchKind::Conditional(Cond::Eq));
        self.asm.ldr_imm(Reg::X11, Reg::X1, 0);
        self.asm.sub_reg_imm(Reg::X12, Reg::X9, 1);
        self.asm.mul_reg(Reg::X11, Reg::X11, Reg::X12);
        self.asm.add_reg(Reg::X2, Reg::X2, Reg::X11);
        self.asm.bind(no_sep);

        // X9 (count) is outside emit_alloc's x0-x5 preserved range, so
        // it must be saved across the call explicitly (see the
        // emit_str_trim fix for why this matters once a heap-grow
        // mmap actually fires).
        self.asm.push(Reg::X9); // the element count, a scalar
        self.push_rooted(Reg::X0); // the list
        self.push_rooted(Reg::X1); // the separator
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X1);
        self.pop_rooted(Reg::X0);
        self.asm.pop(Reg::X9);

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X5, 8);
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.mov_imm64(Reg::X12, 0);

        let copy_loop = self.asm.new_label();
        let copy_done = self.asm.new_label();
        let skip_sep = self.asm.new_label();
        self.asm.bind(copy_loop);
        self.asm
            .branch(copy_done, BranchKind::CompareZero(Reg::X10));
        self.asm.cmp_imm(Reg::X12, 0);
        self.asm.branch(skip_sep, BranchKind::Conditional(Cond::Eq));
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X1, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X6, Reg::X4);
        self.asm.bind(skip_sep);
        self.emit_gc_load_ptr(Reg::X10, 0); // x0 = element (barriered)
        self.asm.mov_reg(Reg::X11, Reg::X0);
        self.asm.ldr_imm(Reg::X2, Reg::X11, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X11, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X6, Reg::X4);
        self.asm.add_reg_imm(Reg::X12, Reg::X12, 1);
        self.emit_gc_load_ptr(Reg::X10, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X10, Reg::X0);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(copy_done);

        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `replaceAll`(input, pattern, replacement): the pattern `[0-9]` stands
    /// for any digit, every other one for itself. An empty pattern aborts.
    /// Non-overlapping matches, scanning left to right.
    ///
    /// This needs six fixed values alive across the whole two-pass
    /// operation (each of input/pattern/replacement's byte-base
    /// pointer and length) plus a running match count and total
    /// result length -- more than fits resident in registers across
    /// two `emit_alloc` calls without a deliberate spill scheme (this
    /// is exactly the register-pressure wall an earlier attempt at
    /// this routine hit and abandoned). Instead of spilling to
    /// individual stack slots, the six fixed values are written once
    /// into a single scratch heap object right after they're
    /// computed, and re-loaded from it by offset wherever needed --
    /// so the only value that must stay resident in a register across
    /// every subsequent `emit_alloc` call is the one pointer to that
    /// object (`x6`), the same one-value-survives-the-call discipline
    /// every other M13 routine already uses (M13 slice 1's `trim` bug
    /// was exactly a missed instance of it).
    fn emit_str_replace_all(&mut self) {
        // x0=input, x1=pattern, x2=replacement. The scratch struct below
        // holds all three as rooted slots, which is both what keeps them
        // alive across the result allocation and what keeps the payload
        // pointers derived from them current if the collector moves them.
        // The pattern is not empty: `klassicBuiltinReplaceAll` takes that one.
        self.asm.ldr_imm(Reg::X3, Reg::X1, 0); // pattern_len

        // The scratch struct lives on the machine stack rather than the GC
        // heap: the collector's sweep walks each region block by block
        // through object headers, so a raw header-less block inside the heap
        // would desynchronise that walk.
        //
        // Slots 0/16/32 hold the three *objects* and are GC roots, so the
        // collector keeps them alive and rewrites them if it moves them;
        // every payload pointer below is re-derived as `object + 8` at the
        // point of use and can therefore never go stale.
        self.asm.sub_sp_imm(64);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        // Scratch layout: [0]=input_bytes_base [8]=input_len
        // [16]=pattern_bytes_base [24]=pattern_len
        // [32]=replacement_bytes_base [40]=replacement_len
        // [48]=whether the pattern is `[0-9]`, any one digit
        self.asm.ldr_imm(Reg::X7, Reg::X0, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 8); // input_len
        self.asm.str_imm(Reg::X0, Reg::X6, 0); // input object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X1, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.str_imm(Reg::X1, Reg::X6, 16); // pattern object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X2, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 40); // replacement_len
        self.asm.str_imm(Reg::X2, Reg::X6, 32); // replacement object (rooted)
        let class_known = self.asm.new_label();
        self.asm.mov_imm64(Reg::X3, 0);
        self.asm.str_imm(Reg::X3, Reg::X6, 48);
        self.asm.ldr_imm(Reg::X2, Reg::X6, 24);
        self.asm.cmp_imm(Reg::X2, DIGIT_CLASS.len() as u32);
        self.asm
            .branch(class_known, BranchKind::Conditional(Cond::Ne));
        let class = self.asm.intern_rodata(DIGIT_CLASS);
        self.asm.add_reg_imm(Reg::X0, Reg::X1, 8);
        self.asm.load_rodata_address(Reg::X1, class);
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X12);
        self.asm
            .branch(class_known, BranchKind::CompareZero(Reg::X3));
        self.asm.str_imm(Reg::X3, Reg::X6, 48);
        self.asm.str_imm(Reg::X3, Reg::X6, 24); // it matches one byte
        self.asm.bind(class_known);
        self.emit_root_address(Reg::X6, 0);
        self.emit_root_address(Reg::X6, 16);
        self.emit_root_address(Reg::X6, 32);

        // Pass 1: count non-overlapping matches.
        self.load_rooted_field(Reg::X8, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8); // payload of the rooted object
        self.asm.ldr_imm(Reg::X9, Reg::X6, 8); // input_len
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.mov_imm64(Reg::X11, 0); // match_count

        let count_loop = self.asm.new_label();
        let count_done = self.asm.new_label();
        let count_is_match = self.asm.new_label();
        self.asm.bind(count_loop);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X0, Reg::X10, Reg::X7);
        self.asm.cmp_reg(Reg::X0, Reg::X9);
        self.asm
            .branch(count_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10); // a_ptr
        self.emit_replace_pattern_test();
        self.asm
            .branch(count_is_match, BranchKind::CompareNonZero(Reg::X3));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_is_match);
        self.asm.add_reg_imm(Reg::X11, Reg::X11, 1);
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(count_done);

        // total_content_len = input_len + match_count*(replacement_len - pattern_len)
        self.asm.ldr_imm(Reg::X0, Reg::X6, 40); // replacement_len
        self.asm.ldr_imm(Reg::X1, Reg::X6, 24); // pattern_len
        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X11);
        self.asm.add_reg(Reg::X0, Reg::X9, Reg::X0);

        self.asm.push(Reg::X6);
        self.asm.push(Reg::X0); // total_content_len
        self.emit_alloc_raw_string(Reg::X0); // x5 = result object user pointer
        self.asm.pop(Reg::X12); // total_content_len
        self.asm.pop(Reg::X6); // scratch struct ptr

        self.asm.str_imm(Reg::X12, Reg::X5, 0);

        // Pass 2: copy, substituting at each match.
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.add_reg_imm(Reg::X11, Reg::X5, 8); // dst cursor

        let copy_loop = self.asm.new_label();
        let copy_no_match = self.asm.new_label();
        let copy_is_match = self.asm.new_label();
        let copy_done = self.asm.new_label();
        self.asm.bind(copy_loop);
        self.asm.ldr_imm(Reg::X0, Reg::X6, 8); // input_len
        self.asm.cmp_reg(Reg::X10, Reg::X0);
        self.asm
            .branch(copy_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X0, Reg::X10, Reg::X7);
        self.asm.ldr_imm(Reg::X1, Reg::X6, 8); // input_len
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm
            .branch(copy_no_match, BranchKind::Conditional(Cond::Gt));
        self.load_rooted_field(Reg::X0, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X10);
        self.emit_replace_pattern_test();
        self.asm
            .branch(copy_is_match, BranchKind::CompareNonZero(Reg::X3));

        self.asm.bind(copy_no_match);
        self.load_rooted_field(Reg::X0, Reg::X6, 0); // input_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X10);
        self.asm.ldrb_post_increment(Reg::X1, Reg::X0);
        self.asm.strb_post_increment(Reg::X1, Reg::X11);
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(copy_loop, BranchKind::Unconditional);

        self.asm.bind(copy_is_match);
        self.load_rooted_field(Reg::X0, Reg::X6, 32); // replacement_bytes_base
        self.asm.add_reg_imm(Reg::X0, Reg::X0, 8); // payload of the rooted object
        self.asm.ldr_imm(Reg::X1, Reg::X6, 40); // replacement_len
        self.emit_copy_bytes(Reg::X1, Reg::X0, Reg::X11, Reg::X2);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // pattern_len
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.branch(copy_loop, BranchKind::Unconditional);
        self.asm.bind(copy_done);

        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.emit_shadow_pop(3); // the three rooted scratch slots
        self.asm.add_sp_imm(64); // then the scratch itself
    }

    /// Whether the pattern matches at x0, in x3. Expects the scratch struct
    /// of `emit_str_replace_all` in x6 and the matched length in x7.
    /// Clobbers x0-x4 and x12.
    fn emit_replace_pattern_test(&mut self) {
        let literal = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.ldr_imm(Reg::X3, Reg::X6, 48);
        self.asm.branch(literal, BranchKind::CompareZero(Reg::X3));
        self.asm.ldrb_post_increment(Reg::X1, Reg::X0);
        self.asm.sub_reg_imm(Reg::X1, Reg::X1, u32::from(b'0'));
        self.asm.cmp_imm(Reg::X1, 9);
        self.asm.cset(Reg::X3, Cond::Ls);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(literal);
        self.load_rooted_field(Reg::X1, Reg::X6, 16); // the pattern object
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8);
        self.asm.mov_reg(Reg::X2, Reg::X7);
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X12);
        self.asm.bind(done);
    }

    /// Append a fresh string with the bytes `start` to `end` of the input, in
    /// x0 or up, to `chain`. The scratch slots of the split, whose first is
    /// the rooted input, are where x6 points. Keeps x6, the length of the
    /// input in x9, the position in x10 and the start of the segment in x11,
    /// and finds the bytes of the input anew for x8: they may have moved.
    fn emit_split_segment(&mut self, chain: ChainSlots, start: Reg, end: Reg) {
        self.asm.sub_reg(Reg::X2, end, start); // len = end - start
        for kept in [Reg::X6, Reg::X9, Reg::X10, Reg::X11] {
            self.asm.push(kept);
        }
        self.asm.push(Reg::X2); // len
        self.asm.push(start);
        self.emit_alloc_raw_string(Reg::X2); // x5 = new segment string object
        self.asm.pop(Reg::X0); // start offset
        self.asm.pop(Reg::X2); // len
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        self.asm.ldr_imm(Reg::X6, Reg::X6, 3 * M::PUSH_STRIDE); // the first one kept

        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.load_rooted_field(Reg::X8, Reg::X6, 0);
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8);
        self.asm.add_reg(Reg::X3, Reg::X8, Reg::X0); // src = payload + start
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8); // dst = new object's payload
        self.emit_copy_bytes(Reg::X2, Reg::X3, Reg::X7, Reg::X1);
        self.push_rooted(Reg::X5);
        self.emit_chain_append(chain);
        for kept in [Reg::X11, Reg::X10, Reg::X9, Reg::X6] {
            self.asm.pop(kept);
        }
        self.load_rooted_field(Reg::X8, Reg::X6, 0);
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8);
    }

    /// `split`(input, delimiter) with a delimiter that is not empty: matches
    /// are looked for from left to right and do not overlap, and what stands
    /// between two of them, or before the first or behind the last, may be
    /// empty.
    fn emit_str_split_nonempty_delimiter(&mut self, chain: ChainSlots) {
        // x0 = input, x1 = delimiter. Machine-stack scratch, not a GC-heap
        // block, and slots 0/16 hold the two *objects* as GC roots: that is
        // what keeps them alive across the segment allocations and what lets
        // every payload pointer be re-derived as `object + 8`, so none can
        // dangle once the collector moves objects (see
        // emit_str_replace_all).
        self.asm.sub_sp_imm(32);
        self.asm.add_reg_sp_imm(Reg::X6, 0);

        // Scratch layout: [0]=input_bytes_base [8]=input_len
        // [16]=delimiter_bytes_base [24]=delimiter_len
        self.asm.ldr_imm(Reg::X7, Reg::X0, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 8); // input_len
        self.asm.str_imm(Reg::X0, Reg::X6, 0); // input object (rooted)
        self.asm.ldr_imm(Reg::X7, Reg::X1, 0);
        self.asm.str_imm(Reg::X7, Reg::X6, 24); // delimiter_len
        self.asm.str_imm(Reg::X1, Reg::X6, 16); // delimiter object (rooted)
        self.emit_root_address(Reg::X6, 0);
        self.emit_root_address(Reg::X6, 16);

        self.load_rooted_field(Reg::X8, Reg::X6, 0); // the rooted input object
        self.asm.add_reg_imm(Reg::X8, Reg::X8, 8); // its payload
        self.asm.ldr_imm(Reg::X9, Reg::X6, 8); // input_len
        self.asm.mov_imm64(Reg::X10, 0); // pos
        self.asm.mov_imm64(Reg::X11, 0); // segment_start

        let scan_loop = self.asm.new_label();
        let scan_is_match = self.asm.new_label();
        let scan_done = self.asm.new_label();
        self.asm.bind(scan_loop);
        self.asm.ldr_imm(Reg::X0, Reg::X6, 24); // delimiter_len
        self.asm.add_reg(Reg::X1, Reg::X10, Reg::X0);
        self.asm.cmp_reg(Reg::X1, Reg::X9);
        self.asm
            .branch(scan_done, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10); // a_ptr
        self.load_rooted_field(Reg::X1, Reg::X6, 16); // the rooted delimiter object
        self.asm.add_reg_imm(Reg::X1, Reg::X1, 8); // b_ptr = its payload
        self.asm.ldr_imm(Reg::X2, Reg::X6, 24); // len = delimiter_len
        self.asm
            .bytes_equal(Reg::X2, Reg::X0, Reg::X1, Reg::X3, Reg::X4, Reg::X7);
        self.asm
            .branch(scan_is_match, BranchKind::CompareNonZero(Reg::X3));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1);
        self.asm.branch(scan_loop, BranchKind::Unconditional);

        self.asm.bind(scan_is_match);
        self.emit_split_segment(chain, Reg::X11, Reg::X10);
        self.asm.ldr_imm(Reg::X7, Reg::X6, 24); // delimiter_len
        self.asm.add_reg(Reg::X10, Reg::X10, Reg::X7);
        self.asm.mov_reg(Reg::X11, Reg::X10);
        self.asm.branch(scan_loop, BranchKind::Unconditional);

        self.asm.bind(scan_done);
        self.emit_split_segment(chain, Reg::X11, Reg::X9);
        self.emit_shadow_pop(2); // the two rooted scratch slots
        self.asm.add_sp_imm(32); // then the scratch itself
    }

    /// `split`(input, ""): each character by itself. Every byte whose top two
    /// bits are not `10` starts one, as in `emit_count_chars`.
    fn emit_str_split_chars(&mut self, chain: ChainSlots) {
        // x0 = input. A one-slot machine-stack scratch holds the object as a
        // GC root, so the segment builder can re-derive the payload pointer
        // after each allocation instead of carrying a stale one (see
        // emit_str_split_nonempty_delimiter).
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X6, 0);
        self.asm.str_imm(Reg::X0, Reg::X6, 0);
        self.emit_root_address(Reg::X6, 0);
        self.asm.ldr_imm(Reg::X9, Reg::X0, 0); // input_len
        self.asm.add_reg_imm(Reg::X8, Reg::X0, 8); // input_bytes_base
        self.asm.mov_imm64(Reg::X10, 0); // pos

        let scan_loop = self.asm.new_label();
        let scan_done = self.asm.new_label();
        let continuation_loop = self.asm.new_label();
        let char_end_found = self.asm.new_label();
        self.asm.bind(scan_loop);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm
            .branch(scan_done, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_reg(Reg::X11, Reg::X10); // char_start = pos
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1); // consume the lead byte

        self.asm.bind(continuation_loop);
        self.asm.cmp_reg(Reg::X10, Reg::X9);
        self.asm
            .branch(char_end_found, BranchKind::Conditional(Cond::Ge));
        self.asm.add_reg(Reg::X0, Reg::X8, Reg::X10);
        self.asm.ldrb(Reg::X1, Reg::X0);
        self.asm.lsr_imm(Reg::X1, Reg::X1, 6);
        self.asm.cmp_imm(Reg::X1, 2);
        self.asm
            .branch(char_end_found, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X10, Reg::X10, 1); // consume continuation byte
        self.asm
            .branch(continuation_loop, BranchKind::Unconditional);

        self.asm.bind(char_end_found);
        self.emit_split_segment(chain, Reg::X11, Reg::X10);
        self.asm.branch(scan_loop, BranchKind::Unconditional);
        self.asm.bind(scan_done);
        self.emit_shadow_pop(1); // the rooted scratch slot
        self.asm.add_sp_imm(16); // then the scratch itself
    }

    /// `split`(input, delimiter): dispatches to the empty-delimiter
    /// (per-character) or non-empty-delimiter path, which append to `chain`.
    fn emit_str_split(&mut self, chain: ChainSlots) {
        // x0 = input, x1 = delimiter
        self.asm.push(Reg::X0);
        self.asm.push(Reg::X1);
        self.asm.ldr_imm(Reg::X2, Reg::X1, 0); // delimiter_len
        let non_empty = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm
            .branch(non_empty, BranchKind::CompareNonZero(Reg::X2));
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.emit_str_split_chars(chain);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(non_empty);
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.emit_str_split_nonempty_delimiter(chain);
        self.asm.bind(done);
    }

    /// Turn what `emit_str_index_of` answered into a count of characters.
    fn emit_char_index_from_byte_offset(&mut self) {
        let absent = self.asm.new_label();
        self.asm.cmp_imm(Reg::X0, 0);
        self.asm.branch(absent, BranchKind::Conditional(Cond::Lt));
        self.asm.mov_reg(Reg::X3, Reg::X2);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.emit_count_chars();
        self.asm.bind(absent);
    }

    /// `s.indexOf(part, from)`: s in x0, part in x1, from in x2 -> the
    /// character in x0, or -1. Only the characters from there on are looked at,
    /// so that a loop over all places takes the time of one walk.
    fn emit_char_index_from(&mut self) {
        let counted = self.asm.new_label();
        let absent = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.cmp_imm(Reg::X2, 0);
        self.asm.branch(counted, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.bind(counted);
        self.asm.ldr_imm(Reg::X4, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_reg(Reg::X5, Reg::X2);
        self.asm.push(Reg::X2);
        self.asm.push(Reg::X1);
        self.asm.mov_reg(Reg::X1, Reg::X2);
        self.emit_find_char();
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X2);
        // Behind the end nothing begins, not even an empty text.
        self.asm.branch(absent, BranchKind::CompareNonZero(Reg::X5));
        self.asm.sub_reg(Reg::X6, Reg::X3, Reg::X0);
        self.asm.sub_reg_imm(Reg::X6, Reg::X6, 8);
        self.asm.push(Reg::X2);
        self.asm.push(Reg::X6);
        self.emit_str_index_from(false);
        self.asm.pop(Reg::X6);
        self.asm.pop(Reg::X1);
        self.asm.cmp_imm(Reg::X0, 0);
        self.asm.branch(done, BranchKind::Conditional(Cond::Lt));
        self.asm.add_reg(Reg::X3, Reg::X2, Reg::X6);
        self.asm.sub_reg(Reg::X2, Reg::X0, Reg::X6);
        self.asm.push(Reg::X1);
        self.emit_count_chars();
        self.asm.pop(Reg::X1);
        self.asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(absent);
        self.asm.mov_imm64(Reg::X0, u64::MAX);
        self.asm.bind(done);
    }

    /// `substring(s, start, end)` as the language defines it:
    /// char-indexed, negatives clamp to 0, everything clamps to the
    /// string, `end < start` yields the empty string. In: s = x0,
    /// start = x1, end = x2; out: fresh object pointer in x0.
    fn emit_substring(&mut self) {
        // Clamp negative indices to zero.
        for reg in [Reg::X1, Reg::X2] {
            let non_negative = self.asm.new_label();
            self.asm.cmp_imm(reg, 0);
            self.asm
                .branch(non_negative, BranchKind::Conditional(Cond::Ge));
            self.asm.mov_imm64(reg, 0);
            self.asm.bind(non_negative);
        }
        // First scan: skip `start` characters from the payload. x9 keeps
        // the source object itself (emit_skip_chars only touches x3-x6) so
        // that it stays reachable across the allocation below, from which
        // the slice pointer is re-derived.
        self.asm.mov_reg(Reg::X9, Reg::X0);
        self.asm.ldr_imm(Reg::X4, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X3, Reg::X0, 8);
        self.asm.mov_reg(Reg::X5, Reg::X1);
        // chars to take = max(end - start, 0); computed before the
        // scans clobber x1/x2.
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.emit_find_char();
        // x0 is free now: keep the slice's first byte there.
        self.asm.mov_reg(Reg::X0, Reg::X3);
        let non_negative_take = self.asm.new_label();
        self.asm.cmp_imm(Reg::X2, 0);
        self.asm
            .branch(non_negative_take, BranchKind::Conditional(Cond::Ge));
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.bind(non_negative_take);
        // Second scan: advance over the characters being taken.
        self.asm.mov_reg(Reg::X5, Reg::X2);
        self.emit_skip_chars();
        // Slice byte length and its offset within the source object, then
        // allocate (which can collect) and copy from the re-derived slice.
        self.asm.sub_reg(Reg::X2, Reg::X3, Reg::X0);
        self.asm.sub_reg(Reg::X1, Reg::X0, Reg::X9); // slice offset
        self.emit_copy_slice();
    }

    /// x0 = a fresh string of the x2 bytes at offset x1 of the string object
    /// in x9.
    fn emit_copy_slice(&mut self) {
        self.asm.push(Reg::X1); // a scalar
        self.push_rooted(Reg::X9); // the source object
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X9);
        self.asm.pop(Reg::X1);
        self.asm.add_reg(Reg::X0, Reg::X9, Reg::X1); // re-derived slice
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X0, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
    }

    /// `toString` of the integer in x0 → fresh string object in x0.
    fn emit_int_to_str(&mut self) {
        self.asm.sub_sp_imm(32);
        self.asm.emit_int_digits(false);
        self.asm.add_reg_sp_imm(Reg::X2, 32);
        self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
        self.emit_alloc_raw_string(Reg::X2);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X1, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.add_sp_imm(32);
    }

    /// `toString` of the Double in x0 -> fresh string object in x0. The
    /// Double sibling of `emit_int_to_str`, and copied out of the stack
    /// buffer the same way, so the allocation that follows cannot disturb
    /// the bytes it is about to copy.
    fn emit_double_to_str(&mut self) {
        self.emit_number_to_str(Precision::Double);
    }

    fn emit_number_to_str(&mut self, precision: Precision) {
        self.asm.sub_sp_imm(DOUBLE_BUFFER_BYTES);
        self.asm.add_reg_sp_imm(Reg::X12, 0);
        self.emit_runtime_double_ascii(Reg::X12, precision);
        self.emit_alloc_raw_string(Reg::X2);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X1, Reg::X7, Reg::X3);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.asm.add_sp_imm(DOUBLE_BUFFER_BYTES);
    }

    /// Render the Double whose raw bits are in x0 into the
    /// `DOUBLE_BUFFER_BYTES` buffer at `buffer`, leaving the first byte's
    /// address in x1 and the length in x2. The text is that of
    /// `format_double`, made by `double_format.rs`. Clobbers x0-x11; the caller reserves and
    /// releases the stack space.
    fn emit_runtime_double_ascii(&mut self, buffer: Reg, precision: Precision) {
        let slot = match precision {
            Precision::Double => &mut self.double_format,
            Precision::Single => &mut self.float32_format,
        };
        let entry = *slot.get_or_insert_with(|| self.asm.new_label());
        self.asm.mov_reg(Reg::X5, Reg::X0); // V7 = bits
        self.asm.mov_reg(Reg::X4, buffer); // V6 = scratch
        self.asm.shared().call_label(entry);
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.mov_reg(Reg::X1, Reg::X4);
    }

    /// Convert the value in x0, of type `ty`, into a string object in x0.
    ///
    /// Shared by the two places that need a value's text without printing it:
    /// a `#{...}` hole and `toString`. They rendered different sets before --
    /// a hole took a collection or an enum, `toString` took only the scalars --
    /// which is not a difference anyone writing the program would expect.
    /// `context` names the caller for the refusal a type neither can render.
    fn emit_value_to_str(
        &mut self,
        ty: ValueType,
        context: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        // Rendering traverses layouts even when the enclosing function
        // only returns a string. Validate those layouts on import.
        if self.binding_queries.borrow().is_some() && !self.object_render_types.contains(&ty) {
            self.object_render_types.push(ty);
        }
        match ty {
            ValueType::Never => {} // the program has stopped
            ValueType::Str => self.emit_null_string_as_text(),
            ValueType::Int => self.emit_int_to_str(),
            ValueType::Double => self.emit_double_to_str(),
            ValueType::Bool => self.emit_bool_to_str(),
            // A collection renders the way `println` renders it, through the
            // same builder.
            ValueType::List(elem) => self.emit_list_to_str(elem, "[", "]", span)?,
            ValueType::Set(elem) => {
                self.emit_table_list(KEYS, span)?;
                self.emit_list_to_str(elem, "%(", ")", span)?;
            }
            ValueType::EmptyList => self.emit_interned_string("[]"),
            ValueType::EmptySet => self.emit_interned_string("%()"),
            ValueType::EmptyMap => self.emit_interned_string("%[]"),
            ValueType::Enum(shape) => {
                self.emit_text_unless_null(|emitter| emitter.emit_enum_to_str(shape, span))?;
            }
            ValueType::Unit => self.emit_interned_string("()"),
            ValueType::Null => self.emit_interned_string("null"),
            ValueType::Closure(set) => self.emit_closure_to_str(set),
            ValueType::Map(key, value) => self.emit_map_to_str(key, value, span)?,
            ValueType::Record(index) => {
                self.emit_text_unless_null(|emitter| emitter.emit_record_to_str(index, span))?;
            }
            ValueType::Nullable(elem) => {
                let null = self.asm.new_label();
                let end = self.asm.new_label();
                self.asm.branch(null, BranchKind::CompareZero(Reg::X0));
                let inner = elem_value_type(elem);
                self.emit_unbox_nullable(inner);
                self.emit_value_to_str(inner, context, span)?;
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(null);
                self.emit_interned_string("null");
                self.asm.bind(end);
            }
            ValueType::Ptr | ValueType::Packed(_) => {
                return Err(unsupported(
                    span,
                    &format!("{context} {}", type_display_name(ty)),
                ));
            }
        }
        Ok(())
    }

    /// The text that `emit` makes of the reference in x0, or that of `null`.
    fn emit_text_unless_null(
        &mut self,
        emit: impl FnOnce(&mut Self) -> Result<(), Diagnostic>,
    ) -> Result<(), Diagnostic> {
        if !self.null_checks() {
            return emit(self);
        }
        let null = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.branch(null, BranchKind::CompareZero(Reg::X0));
        emit(self)?;
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(null);
        self.emit_interned_string("null");
        self.asm.bind(end);
        Ok(())
    }

    /// Append the text of a field of the object in x0 to the builder in slot
    /// `acc`. The field holds a reference, or a scalar's box.
    fn emit_append_field(
        &mut self,
        acc: u32,
        offset: u32,
        ty: ValueType,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.emit_load_field(Reg::X0, offset, ty);
        self.emit_value_to_str(ty, "rendering", span)?;
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.store_slot(Reg::X0, acc);
        Ok(())
    }

    /// Open a string builder for the value in x0: the slots of the value and
    /// of the text so far, both roots until `close_temp_roots`.
    fn open_text(&mut self, open: &str) -> (u32, u32) {
        let value = self.reserve_locals(16);
        let acc = value + 8;
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);
        self.emit_interned_string(open);
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);
        (value, acc)
    }

    /// The text of the map in x0, `%[a: 1, b: 2]`.
    fn emit_map_to_str(
        &mut self,
        key: ListElem,
        value: ListElem,
        span: Span,
    ) -> Result<(), Diagnostic> {
        self.emit_table_list(ITEMS, span)?;
        let mark = self.open_temp_roots();
        let (cursor, acc) = self.open_text("");
        let texts = self.open_chain();
        let entry = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(entry);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_interned_string("");
        self.store_slot(Reg::X0, acc);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.emit_append_field(acc, 0, elem_value_type(key), span)?;
        self.emit_append_literal(acc, ": ");
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.emit_append_field(acc, 8, elem_value_type(value), span)?;
        self.load_slot(Reg::X0, acc);
        self.push_rooted(Reg::X0);
        self.emit_chain_append(texts);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(entry, BranchKind::Unconditional);
        self.asm.bind(done);
        self.emit_joined_texts(texts, "%[", "]", span)?;
        self.close_temp_roots(mark);
        Ok(())
    }

    /// The text of the record in x0, `Point { x = 1; y = 2 }`.
    /// The text of the value in x0 through a function compiled for its type.
    /// A type that contains itself needs one: its text cannot be written out
    /// in place to every depth.
    fn text_function(&mut self, span: Span) -> usize {
        const NAME: &str = "$text";
        match self.generic_functions.places(NAME).next() {
            Some(function) => function,
            None => {
                let value = crate::en_ident("value", span);
                self.generic_functions.push(GenericFunction {
                    name: NAME.to_owned(),
                    params: vec!["value".to_owned()],
                    body: Rc::new(crate::en_call("toString", vec![value], span)),
                    declared_return: Some(ValueType::Str),
                    param_annotations: vec![None],
                    return_annotation: None,
                });
                self.generic_functions.len() - 1
            }
        }
    }

    fn emit_text_by_call(&mut self, ty: ValueType, span: Span) -> Result<(), Diagnostic> {
        let function = self.text_function(span);
        self.push_binding_scopes();
        let slot = self.declare_local("$value", ty);
        self.store_slot(Reg::X0, slot);
        let argument = crate::en_ident("$value", span);
        self.emit_generic_function_call(function, &[argument], span)?;
        self.pop_binding_scopes();
        Ok(())
    }

    /// The text of the value in x0 by the `toString` that the program declares
    /// for its type. The answer is whether there is one.
    fn emit_own_text(&mut self, ty: ValueType, span: Span) -> Result<bool, Diagnostic> {
        let Some(function) = self.extension_method_for(ty, "toString", 1) else {
            return Ok(false);
        };
        // Nothing where a value is shown says that this runs, so it is not
        // passed what it would read.
        if let Some(binding) = self.global_uses.any_reached_by(&function) {
            let binding = written_name(binding);
            return Err(Diagnostic::compile(
                span,
                format!(
                    "the `toString` that shows this value reads `{binding}`, a variable outside of \
                     functions, which it cannot; `def {binding}() = ...` would do"
                ),
            ));
        }
        let mark = self.open_temp_roots();
        self.push_binding_scopes();
        let slot = self.declare_local("$value", ty);
        self.store_slot(Reg::X0, slot);
        // The function may be written out here and read it more than once.
        if is_heap_pointer(ty) {
            self.emit_root_frame_slot(slot);
        }
        self.function_call(&function, &[crate::en_ident("$value", span)], span)?;
        self.pop_binding_scopes();
        self.close_temp_roots(mark);
        Ok(true)
    }

    fn emit_record_to_str(&mut self, index: u32, span: Span) -> Result<(), Diagnostic> {
        if self.emit_own_text(ValueType::Record(index), span)? {
            return Ok(());
        }
        if self.printing_records.contains(&index) {
            return self.emit_text_by_call(ValueType::Record(index), span);
        }
        self.printing_records.push(index);
        let info = &self.records[index as usize];
        // One without a name is written `record { x: 1 }`.
        let (open, sets) = match written_name(&info.name) {
            "" => ("record {".to_string(), ":"),
            name => (format!("{name} {{"), " ="),
        };
        let fields = info.fields.clone();
        let mark = self.open_temp_roots();
        let (record, acc) = self.open_text(&open);
        for (position, (name, ty)) in fields.iter().enumerate() {
            let before = if position > 0 { ";" } else { "" };
            self.emit_append_literal(acc, &format!("{before} {name}{sets} "));
            self.load_slot(Reg::X0, record);
            self.emit_append_field(acc, 8 * position as u32, *ty, span)?;
        }
        self.emit_append_literal(acc, if fields.is_empty() { "}" } else { " }" });
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        self.printing_records.pop();
        Ok(())
    }

    /// A fixed string as a fresh heap object in x0.
    fn emit_interned_string(&mut self, text: &str) {
        let offset = self.asm.intern_string_object(text);
        self.asm.load_rodata_address(Reg::X0, offset);
        self.emit_heap_string_copy();
    }

    /// `toString` of the Bool in x0 → interned "true"/"false" object.
    fn emit_bool_to_str(&mut self) {
        let false_label = self.asm.new_label();
        let end_label = self.asm.new_label();
        let true_offset = self.asm.intern_string_object("true");
        let false_offset = self.asm.intern_string_object("false");
        self.asm
            .branch(false_label, BranchKind::CompareZero(Reg::X0));
        self.asm.load_rodata_address(Reg::X0, true_offset);
        self.asm.branch(end_label, BranchKind::Unconditional);
        self.asm.bind(false_label);
        self.asm.load_rodata_address(Reg::X0, false_offset);
        self.asm.bind(end_label);
        // Like any other literal, hand back a heap copy so the result is a
        // traceable object rather than an image address.
        self.emit_heap_string_copy();
    }

    /// Put the value in x0, of type `ty`, on the machine stack as a part of
    /// the next object. A scalar goes there as it is and becomes a word for
    /// references only in the object, so that nothing is allocated before.
    fn push_part(&mut self, ty: ValueType) -> Part {
        if !is_boxed_scalar(ty) {
            self.push_rooted(Reg::X0);
            Part::Reference
        } else if self.gc_gen.is_some() {
            self.asm.push(Reg::X0);
            Part::Scalar(ty)
        } else {
            self.emit_box_scalar(ty);
            self.push_rooted(Reg::X0);
            Part::Reference
        }
    }

    /// Build a record of the parts on the machine stack; its address is then
    /// in x0.
    fn emit_object_of(&mut self, parts: &[Part]) {
        self.emit_gc_alloc_object(parts.len(), crate::gc_shape::BuiltinShape::PointerRecord);
        self.emit_fill_object(0, parts);
    }

    /// Move the parts from the machine stack into the object in x0, which was
    /// just allocated, from `offset` on. Clobbers x1, x2 and x8.
    pub(super) fn emit_fill_object(&mut self, offset: u32, parts: &[Part]) {
        for (position, part) in parts.iter().enumerate().rev() {
            // There can be thousands of parts.
            self.asm.extend_branches();
            let offset = offset + 8 * position as u32;
            match part {
                Part::Reference => {
                    self.pop_rooted(Reg::X1);
                    self.emit_gc_init_field(Reg::X0, offset, Reg::X1);
                }
                Part::Scalar(ty) => {
                    self.asm.pop(Reg::X1);
                    self.emit_init_scalar(offset, *ty);
                }
            }
        }
        if parts.iter().any(|part| matches!(part, Part::Scalar(_))) {
            // Before another thread can see the address.
            self.asm.publish_stores();
        }
    }

    /// Store the scalar in x1 in the empty field at `offset` of the object in
    /// x0. A scalar in place is no reference, so the store needs no barrier;
    /// the word is what `field_store` makes of one, shifted left with bit 0
    /// set.
    fn emit_init_scalar(&mut self, offset: u32, ty: ValueType) {
        let object = self.asm.new_label();
        let done = self.asm.new_label();
        if ty == ValueType::Double {
            let store = self.asm.new_label();
            // See `emit_box_scalar`.
            let other = self.asm.new_label();
            self.asm.mov_imm64(Reg::X8, 1 << 60);
            self.asm.add_reg(Reg::X2, Reg::X1, Reg::X8);
            self.asm.lsl_imm(Reg::X8, Reg::X2, 1);
            self.asm.lsr_imm(Reg::X8, Reg::X8, 62);
            self.asm.cmp_imm(Reg::X8, 0b10);
            self.asm.branch(other, BranchKind::Conditional(Cond::Ne));
            self.asm.lsr_imm(Reg::X1, Reg::X1, 63);
            self.asm.lsl_imm(Reg::X1, Reg::X1, 62);
            self.asm.lsl_imm(Reg::X2, Reg::X2, 1);
            self.asm.orr_reg(Reg::X1, Reg::X1, Reg::X2);
            self.asm.branch(store, BranchKind::Unconditional);
            self.asm.bind(other);
            self.asm.branch(object, BranchKind::CompareNonZero(Reg::X1));
            let zero = self.asm.intern_string_object("");
            self.asm.load_rodata_address(Reg::X1, zero);
            self.asm.lsl_imm(Reg::X1, Reg::X1, 1);
            self.asm.bind(store);
            self.asm.add_reg_imm(Reg::X1, Reg::X1, 1);
        } else {
            self.asm.lsl_imm(Reg::X8, Reg::X1, 2);
            self.asm.asr_imm(Reg::X8, Reg::X8, 2);
            self.asm.cmp_reg(Reg::X8, Reg::X1);
            self.asm.branch(object, BranchKind::Conditional(Cond::Ne));
            self.asm.lsl_imm(Reg::X1, Reg::X1, 1);
            self.asm.mov_imm64(Reg::X8, 1 << 63 | 1);
            self.asm.orr_reg(Reg::X1, Reg::X1, Reg::X8);
        }
        if offset < FAR {
            self.asm.str_imm(Reg::X1, Reg::X0, offset);
        } else {
            self.asm.add_reg_imm(Reg::X8, Reg::X0, offset);
            self.asm.str_imm(Reg::X1, Reg::X8, 0);
        }
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(object);
        let label = match self.init_boxed_label {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.init_boxed_label = Some(label);
                label
            }
        };
        self.asm.mov_imm64(Reg::X2, u64::from(offset));
        self.asm.save_link();
        self.asm.branch(label, BranchKind::Link);
        self.asm.restore_link();
        self.asm.bind(done);
    }

    /// The rare rest of `emit_init_scalar`: x0 = the object, x1 = the scalar,
    /// x2 = the offset. The scalar gets an object of its own. x0 is the first
    /// object again behind it.
    fn emit_init_boxed_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.asm.push(Reg::X2);
        self.push_rooted(Reg::X0);
        self.asm.mov_reg(Reg::X0, Reg::X1);
        self.emit_scalar_object();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.pop_rooted(Reg::X0);
        self.asm.pop(Reg::X2);
        self.asm.add_reg(Reg::X2, Reg::X0, Reg::X2);
        self.emit_gc_init_field(Reg::X2, 0, Reg::X1);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// x0 = the field of type `ty` at `offset` of the object in `base`: a
    /// reference, or a scalar as it is. Clobbers x8.
    fn emit_load_field(&mut self, base: Reg, offset: u32, ty: ValueType) {
        if !is_boxed_scalar(ty) || self.gc_gen.is_none() {
            self.emit_gc_load_ptr(base, offset);
            if is_boxed_scalar(ty) {
                self.emit_unbox_scalar(ty);
            }
            return;
        }
        let elsewhere = self.asm.new_label();
        let done = self.asm.new_label();
        if base == Reg::X0 || offset >= FAR {
            self.asm.add_reg_imm(Reg::X0, base, offset);
            self.asm.ldr_imm(Reg::X8, Reg::X0, 0);
        } else {
            self.asm.ldr_imm(Reg::X8, base, offset);
        }
        // Only the word of a scalar in place has bit 63 set.
        self.asm.cmp_imm(Reg::X8, 0);
        self.asm
            .branch(elsewhere, BranchKind::Conditional(Cond::Ge));
        if ty == ValueType::Double {
            self.asm.lsl_imm(Reg::X0, Reg::X8, 2);
            self.asm.lsr_imm(Reg::X0, Reg::X0, 3);
            self.asm.lsr_imm(Reg::X8, Reg::X8, 62);
            self.asm.lsl_imm(Reg::X8, Reg::X8, 63); // the sign
            self.asm.orr_reg(Reg::X0, Reg::X0, Reg::X8);
            self.asm.mov_imm64(Reg::X8, 0b011 << 60);
            self.asm.add_reg(Reg::X0, Reg::X0, Reg::X8);
        } else {
            self.asm.lsl_imm(Reg::X0, Reg::X8, 1);
            self.asm.asr_imm(Reg::X0, Reg::X0, 2);
        }
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(elsewhere);
        if base != Reg::X0 && offset < FAR {
            self.asm.add_reg_imm(Reg::X0, base, offset);
        }
        let label = self.load_scalar_label(ty);
        self.asm.save_link();
        self.asm.branch(label, BranchKind::Link);
        self.asm.restore_link();
        self.asm.bind(done);
    }

    fn load_scalar_label(&mut self, ty: ValueType) -> Label {
        let which = usize::from(ty == ValueType::Double);
        match self.load_scalar_labels[which] {
            Some(label) => label,
            None => {
                let label = self.asm.new_label();
                self.load_scalar_labels[which] = Some(label);
                label
            }
        }
    }

    /// The rare rest of `emit_load_field`: x0 = the address of the field, and
    /// then its scalar, which is behind a reference. Clobbers x8 besides.
    fn emit_load_scalar_routine(&mut self, label: Label, ty: ValueType) {
        self.asm.bind(label);
        self.asm.push_frame_record();
        self.emit_gc_load_ptr(Reg::X0, 0);
        self.emit_unbox_scalar(ty);
        self.asm.pop_frame_record();
        self.asm.ret();
    }

    /// Build a record object from `count` field values pushed onto
    /// the machine stack in declaration order → object pointer in x0.
    fn emit_record_object(&mut self, count: usize) {
        // M6: a GC-shaped POINTER_RECORD -- every field is a heap pointer
        // (scalar fields were boxed by the caller as they were evaluated),
        // so the collector can trace the payload uniformly. The 16-byte
        // header shifts the user pointer to block + 16, but fields still
        // live at [user_ptr + position*8], so field access is unchanged.
        self.emit_gc_alloc_object(count, crate::gc_shape::BuiltinShape::PointerRecord); // x0 = user ptr
        for position in (0..count).rev() {
            // The caller parked each field as a rooted machine-stack slot.
            self.pop_rooted(Reg::X1);
            self.emit_gc_init_field(Reg::X0, (position * 8) as u32, Reg::X1);
        }
    }

    /// Prepend a cons cell: head value on top of the machine stack,
    /// tail pointer in x0 → fresh cell pointer in x0.
    ///
    /// M6: a GC-shaped `POINTER_RECORD` with two pointer slots
    /// `[head][next]`. The head on the stack is already a pointer -- a
    /// scalar head was boxed by the caller, a string/list/record head is
    /// a pointer already -- and `next` in x0 is a cell pointer or 0
    /// (nil), so the collector can trace both slots uniformly. The
    /// 16-byte header shifts the user pointer to block + 16, but the head
    /// and next still live at `[cell + 0]`/`[cell + 8]`, so every list
    /// read keeps the same offsets.
    fn emit_cons_cell(&mut self) {
        // Both `next` (parked here) and `head` (parked by the caller) are
        // heap references waiting across an allocation, so both machine-
        // stack slots are GC roots for that window.
        self.push_rooted(Reg::X0); // `next`
        self.emit_gc_alloc_object(2, crate::gc_shape::BuiltinShape::PointerRecord); // x0 = user ptr
        self.pop_rooted(Reg::X1);
        self.emit_gc_init_field(Reg::X0, 8, Reg::X1); // next
        self.pop_rooted(Reg::X1);
        self.emit_gc_init_field(Reg::X0, 0, Reg::X1); // head
    }

    /// The same for a head that `push_part` has put on the stack.
    fn emit_cons_of(&mut self, head: Part) {
        self.push_rooted(Reg::X0);
        self.emit_gc_alloc_object(2, crate::gc_shape::BuiltinShape::PointerRecord);
        self.pop_rooted(Reg::X1);
        self.emit_gc_init_field(Reg::X0, 8, Reg::X1);
        self.emit_fill_object(0, &[head]);
    }

    /// Get/create the lazily-emitted membership-scan routine label for
    /// an element type. Both the routines take `x0` = list head and
    /// `x1` = candidate and return a Bool in `x0`.
    fn member_label(&mut self, elem: ListElem) -> Label {
        let slot = match elem {
            ListElem::Str => &mut self.member_string_label,
            _ => &mut self.member_scalar_label,
        };
        match slot {
            Some(label) => *label,
            None => {
                let label = self.asm.new_label();
                *slot = Some(label);
                label
            }
        }
    }

    /// An empty chain to append to. Its roots go with the open temporaries.
    fn open_chain(&mut self) -> ChainSlots {
        let first = self.reserve_locals(16);
        let chain = ChainSlots {
            first,
            last: first + 8,
        };
        self.asm.mov_imm64(Reg::X0, 0);
        for slot in [chain.first, chain.last] {
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
        }
        chain
    }

    /// Append the element that `push_part` has put on the machine stack.
    fn emit_chain_append_part(&mut self, chain: ChainSlots, part: Part) {
        if self.gc_gen.is_some() {
            // The other field of a new cell is null already.
            self.emit_gc_alloc_object(2, crate::gc_shape::BuiltinShape::PointerRecord);
            self.emit_fill_object(0, &[part]);
        } else {
            self.asm.mov_imm64(Reg::X0, 0);
            self.emit_cons_of(part);
        }
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.emit_chain_link(chain);
        self.store_slot(Reg::X1, chain.last);
    }

    /// Append the element on top of the machine stack, a rooted pointer.
    fn emit_chain_append(&mut self, chain: ChainSlots) {
        self.asm.mov_imm64(Reg::X0, 0);
        self.emit_cons_cell();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.emit_chain_link(chain);
        self.store_slot(Reg::X1, chain.last);
    }

    /// Make the chain in x1 follow what has been appended. Nothing can be
    /// appended after it. Preserves x1.
    fn emit_chain_link(&mut self, chain: ChainSlots) {
        let empty = self.asm.new_label();
        let linked = self.asm.new_label();
        self.load_slot(Reg::X0, chain.last);
        self.asm.branch(empty, BranchKind::CompareZero(Reg::X0));
        // The last cell's empty field, which no other thread has seen.
        self.emit_gc_init_field(Reg::X0, 8, Reg::X1);
        self.asm.branch(linked, BranchKind::Unconditional);
        self.asm.bind(empty);
        self.store_slot(Reg::X1, chain.first);
        self.asm.bind(linked);
    }

    /// Compile a `%(...)` set literal: a duplicate collapses to its first
    /// occurrence.
    fn set_literal(&mut self, elements: &[Expr], span: Span) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let set = self.open_table();
        let mut elem_ty = None;
        for element in elements {
            let ty = self.key_expression(element)?;
            if ty == ValueType::Null {
                continue;
            }
            if list_elem_of(ty).is_none() {
                return Err(unsupported(element.span(), "a set element of this type"));
            }
            let Some(elem) = self.merge_key(elem_ty, ty) else {
                return Err(unsupported(span, "mixed set element types"));
            };
            elem_ty = Some(elem);
            self.emit_set_add(set, elem_value_type(elem), None, span)?;
        }
        self.load_slot(Reg::X0, set);
        self.close_temp_roots(mark);
        Ok(match elem_ty {
            Some(elem) => ValueType::Set(elem),
            None => ValueType::EmptySet,
        })
    }

    /// `%["a": 1 "b": 2]`: a later entry with the same key gives an earlier
    /// one its value.
    fn map_literal(&mut self, entries: &[(Expr, Expr)]) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let map = self.open_table();
        let mut map_ty = ValueType::EmptyMap;
        let nullable = entries.iter().any(|(_, value)| {
            matches!(
                self.static_type_under(value, &mut Vec::new(), 0),
                Some(ValueType::Null | ValueType::Nullable(_))
            )
        });
        for (key, value) in entries {
            map_ty = self.emit_put(map, map_ty, None, key, value, nullable)?;
        }
        self.load_slot(Reg::X0, map);
        self.close_temp_roots(mark);
        Ok(map_ty)
    }

    /// A slot that holds the empty table, a root until the open temporaries go.
    pub(super) fn open_table(&mut self) -> u32 {
        let table = self.reserve_locals(8);
        self.asm.mov_imm64(Reg::X0, 0);
        self.store_slot(Reg::X0, table);
        self.emit_root_frame_slot(table);
        table
    }

    /// Put an entry into the map of type `map_ty` in the rooted slot `map`,
    /// and answer the type it then has. With `nullable`, other values of the
    /// map may be null. `update` is the variable the map came from and the call.
    fn emit_put(
        &mut self,
        map: u32,
        map_ty: ValueType,
        update: Option<(&str, Span)>,
        key: &Expr,
        value: &Expr,
        nullable: bool,
    ) -> Result<ValueType, Diagnostic> {
        let key_ty = self.key_expression(key)?;
        if key_ty == ValueType::Null {
            return Ok(map_ty);
        }
        if list_elem_of(key_ty).is_none() {
            return Err(unsupported(key.span(), "a map key of this type"));
        }
        let existing = match map_ty {
            ValueType::Map(existing, _) => Some(existing),
            _ => None,
        };
        let Some(key_elem) = self.merge_key(existing, key_ty) else {
            return Err(unsupported(key.span(), "mixed map key types"));
        };
        let key_ty = elem_value_type(key_elem);
        let mark = self.open_temp_roots();
        let waiting = self.reserve_locals(8);
        self.store_slot(Reg::X0, waiting);
        let noted = update.and_then(|(name, call)| self.note_find(name, key, value, call));
        self.load_slot(Reg::X0, waiting);
        // The key waits on the machine stack while the value is evaluated.
        let rooted = is_heap_pointer(key_ty);
        self.push_value(rooted);
        let outer = std::mem::replace(&mut self.noted_find, noted);
        let value_ty = self.expression(value);
        self.noted_find = outer;
        let mut value_ty = value_ty?;
        let nullable = nullable
            || matches!(map_ty, ValueType::Map(_, elem) if may_be_null(elem_value_type(elem)));
        if nullable
            && is_collection(value_ty)
            && let Some(elem) = nullable_elem(value_ty)
        {
            self.emit_box_nullable(value_ty);
            value_ty = ValueType::Nullable(elem);
        }
        // `Map#get` answers the value *or nothing*, and rebuilding a map is
        // written as `Map#put(acc, k, Map#get(m, k))` -- so a value that may
        // be null is a value of its own element type. It is already one boxed
        // word either way.
        let Some(mut value_elem) = list_elem_of(value_ty) else {
            return Err(unsupported(value.span(), "a map value of this type"));
        };
        if let ValueType::Map(_, existing) = map_ty {
            value_elem = self
                .merge_elements(existing, value_elem)
                .ok_or_else(|| unsupported(value.span(), "mixed map value types"))?;
        }
        if is_boxed_scalar(value_ty) {
            self.emit_box_scalar(value_ty);
        }
        let slots = self.reserve_locals(16);
        self.store_slot(Reg::X0, slots + 8);
        self.pop_value(rooted, Reg::X0);
        self.store_slot(Reg::X0, slots);
        let call = update.map(|(_, call)| call);
        self.emit_map_put(map, (slots, key_ty), slots + 8, noted, call, value.span())?;
        self.close_temp_roots(mark);
        Ok(ValueType::Map(key_elem, value_elem))
    }

    /// The elements of a list of `elem` that is searched for a `candidate`,
    /// which `emit_list_contains` turns into one of them.
    fn merge_candidate(&mut self, elem: ListElem, candidate: ValueType) -> Option<ListElem> {
        let candidate = match elem_value_type(elem) {
            ValueType::Nullable(_) if candidate != ValueType::Null => {
                ValueType::Nullable(nullable_elem(candidate)?)
            }
            _ => without_null(candidate),
        };
        self.merge_elements(elem, list_elem_of(candidate)?)
    }

    /// x0 = whether the list of `elem` in x0 holds the value in x1. Equal
    /// values of types that never are cannot be asked for here.
    fn emit_list_contains(
        &mut self,
        elem: ListElem,
        candidate_ty: ValueType,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let absent = self.asm.new_label();
        let done = self.asm.new_label();
        let kept = elem_value_type(elem);
        match (candidate_ty, kept) {
            (ValueType::Nullable(_), ValueType::Nullable(_)) => {}
            (ValueType::Nullable(_), _) => {
                self.asm.branch(absent, BranchKind::CompareZero(Reg::X1));
                if is_boxed_if_nullable(kept) {
                    self.emit_unbox_operand(Reg::X1, kept);
                }
            }
            (plain, ValueType::Nullable(_)) if is_boxed_if_nullable(plain) => {
                self.push_rooted(Reg::X0);
                self.asm.mov_reg(Reg::X0, Reg::X1);
                self.emit_box_nullable(plain);
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
            }
            _ => {}
        }
        if !matches!(elem, ListElem::Int | ListElem::Bool | ListElem::Str) {
            let slots = self.reserve_locals(16);
            self.store_slot(Reg::X0, slots);
            self.store_slot(Reg::X1, slots + 8);
            let list = (slots, ValueType::List(elem));
            let wanted = (slots + 8, elem_value_type(elem));
            self.call_table_function("klassicListHas", &[list, wanted], span)?;
        } else {
            let member = self.member_label(elem);
            self.asm.branch(member, BranchKind::Link);
        }
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(absent);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        Ok(())
    }

    /// The length of the list in x0 -> x0.
    fn emit_chain_length(&mut self) {
        let count_loop = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        // The barriered next-reads clobber x0, so the running count lives in
        // x2 (which the barrier preserves) until the end.
        self.asm.mov_imm64(Reg::X2, 0);
        self.asm.bind(count_loop);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
        self.emit_gc_load_ptr(Reg::X1, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
        self.asm.branch(count_loop, BranchKind::Unconditional);
        self.asm.bind(done);
        self.asm.mov_reg(Reg::X0, Reg::X2);
    }

    /// `bl`-called scalar membership scan: x0 = list, x1 = candidate
    /// (a raw Int/Bool qword) → x0 = Bool. No frame: it calls nothing.
    fn emit_member_scalar_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.mov_reg(Reg::X2, Reg::X0); // cursor
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X2));
        // Both cell slots are heap pointers, so both reads are barriered
        // (x0/x8 clobbered, the cursor x2 and candidate x1 preserved).
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = boxed element pointer
        self.emit_unbox_scalar(ValueType::Int);
        self.asm.cmp_reg(Reg::X0, Reg::X1);
        self.asm.branch(found, BranchKind::Conditional(Cond::Eq));
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.ret();
        self.asm.bind(not_found);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ret();
    }

    /// `bl`-called string membership scan: x0 = list, x1 = candidate
    /// (a string pointer) → x0 = Bool. The candidate and cursor live
    /// in a 16-byte stack scratch addressed off x5, which the inlined
    /// `str_eq` (using x0-x4/x6/x7) never touches.
    fn emit_member_string_routine(&mut self, label: Label) {
        self.asm.bind(label);
        self.asm.sub_sp_imm(16);
        self.asm.add_reg_sp_imm(Reg::X5, 0); // scratch base
        self.asm.str_imm(Reg::X1, Reg::X5, 0); // candidate
        self.asm.mov_reg(Reg::X2, Reg::X0); // cursor
        let loop_start = self.asm.new_label();
        let found = self.asm.new_label();
        let not_found = self.asm.new_label();
        self.asm.bind(loop_start);
        self.asm.branch(not_found, BranchKind::CompareZero(Reg::X2));
        self.asm.str_imm(Reg::X2, Reg::X5, 8); // save cursor
        self.emit_gc_load_ptr(Reg::X2, 0); // x0 = element (barriered)
        self.asm.ldr_imm(Reg::X1, Reg::X5, 0); // candidate
        self.emit_str_eq();
        self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
        self.asm.ldr_imm(Reg::X2, Reg::X5, 8); // restore cursor
        self.emit_gc_load_ptr(Reg::X2, 8); // x0 = next (barriered)
        self.asm.mov_reg(Reg::X2, Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(found);
        self.asm.add_sp_imm(16);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.ret();
        self.asm.bind(not_found);
        self.asm.add_sp_imm(16);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.ret();
    }

    /// Write the string in x0 and the end of the line at once, so that lines of
    /// several threads do not mix. Only long lines take two writes: they would
    /// take several anyway, and another copy of them is not worth it.
    fn emit_print_line(&mut self, fd: u64) {
        const LONG: u64 = 4096;
        let long = self.asm.new_label();
        let end = self.asm.new_label();
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.mov_imm64(Reg::X3, LONG);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        self.asm.branch(long, BranchKind::Conditional(Cond::Ge));
        self.asm.add_reg_imm(Reg::X2, Reg::X2, 1);
        self.push_rooted(Reg::X0);
        self.emit_alloc_raw_string(Reg::X2);
        self.pop_rooted(Reg::X0);
        self.asm.str_imm(Reg::X2, Reg::X5, 0);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
        self.asm.add_reg_imm(Reg::X6, Reg::X0, 8);
        self.asm.add_reg_imm(Reg::X7, Reg::X5, 8);
        self.emit_copy_bytes(Reg::X2, Reg::X6, Reg::X7, Reg::X3);
        self.asm.mov_imm64(Reg::X3, u64::from(b'\n'));
        self.asm.strb_post_increment(Reg::X3, Reg::X7);
        self.asm.mov_reg(Reg::X0, Reg::X5);
        self.emit_print_str_to(fd);
        self.asm.branch(end, BranchKind::Unconditional);
        self.asm.bind(long);
        self.emit_print_str_to(fd);
        self.emit_native_output(fd, b"\n");
        self.asm.bind(end);
    }

    fn emit_native_output(&mut self, fd: u64, bytes: &[u8]) {
        let data = self.asm.intern_rodata(bytes);
        self.asm.mov_imm64(Reg::X0, fd);
        self.asm.load_rodata_address(Reg::X1, data);
        self.asm.mov_imm64(Reg::X2, bytes.len() as u64);
        self.emit_os_call(OsCall::Write);
        self.emit_exit_if_unread(fd);
    }

    /// End the program, as SIGPIPE does otherwise, if the preceding write to
    /// `fd` failed because nobody reads its output any more. A program that
    /// starts others ignores that signal.
    fn emit_exit_if_unread(&mut self, fd: u64) {
        const SIGPIPE: u64 = 13;
        if !self.starts_children || fd != STDOUT_FD {
            return;
        }
        let ok = self.asm.new_label();
        let unread = self.asm.new_label();
        self.asm.os_branch_if_ok(ok);
        self.asm.os_branch_if_error(OsError::BrokenPipe, unread);
        self.asm.branch(ok, BranchKind::Unconditional);
        self.asm.bind(unread);
        self.asm.mov_imm64(Reg::X0, 128 + SIGPIPE);
        self.asm.os_call(OsCall::Exit);
        self.asm.bind(ok);
    }

    /// Stop the program with `message`, placed at the expression being
    /// emitted. It is written like any other program output (blocked when
    /// mutators can spawn), then the process exits.
    pub(super) fn emit_runtime_error(&mut self, message: &str) {
        if self.emit_retreat() {
            return;
        }
        let line = if self.is_draft {
            String::new()
        } else {
            self.has_unrelocated_effect = true;
            let prefix = self.source.error_prefix(self.error_site.span);
            format!("{prefix}{message}\n")
        };
        self.with_stored_homes(|emitter| {
            emitter.emit_raise_text(message);
            emitter.emit_native_output(STDERR_FD, line.as_bytes());
            emitter.emit_trace_and_exit();
        });
    }

    /// `emit_runtime_error` about the builtin being called.
    fn emit_call_error(&mut self, what: &str) {
        let call = crate::written_builtin_name(&self.error_site.call);
        let message = format!("{call} {what}");
        // Profiling can still emit I/O after the late-report pass.
        if self.profile.is_some() {
            self.emit_runtime_error(&message);
        } else {
            self.emit_late_error(message);
        }
    }

    /// Fail because the text in x0 is not `what`.
    fn emit_unread_text(&mut self, what: &str, span: Span) -> Result<(), Diagnostic> {
        let before = format!(
            "{} failed to parse ",
            crate::written_builtin_name(&self.error_site.call)
        );
        let mark = self.open_temp_roots();
        let slots = self.reserve_locals(24);
        self.store_slot(Reg::X0, slots + 8);
        self.emit_root_frame_slot(slots + 8);
        let around = [(slots, before), (slots + 16, format!(" as {what}"))];
        for (slot, value) in around {
            self.expression(&Expr::String { value, span })?;
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
        }
        self.call_table_function(
            "klassicUnread",
            &[
                (slots, ValueType::Str),
                (slots + 8, ValueType::Str),
                (slots + 16, ValueType::Str),
            ],
            span,
        )?;
        self.emit_fail(self.error_site.span);
        self.close_temp_roots(mark);
        Ok(())
    }

    fn emit_call_error_unless(&mut self, fine: Cond, what: &str) {
        let call = crate::written_builtin_name(&self.error_site.call);
        self.emit_report_unless(fine, format!("{call} {what}"));
    }

    /// `emit_call_error` if the preceding system call failed.
    pub(super) fn emit_abort_if_os_failed(&mut self, what: &str) {
        let ok = self.asm.new_label();
        self.asm.os_branch_if_ok(ok);
        self.emit_call_error(what);
        self.asm.bind(ok);
    }

    /// The same after `tidy`, which gives back what the program would keep:
    /// the error may be received, and the program go on.
    pub(super) fn emit_abort_after(&mut self, what: &str, tidy: impl FnOnce(&mut Self)) {
        let ok = self.asm.new_label();
        self.asm.os_branch_if_ok(ok);
        tidy(self);
        self.emit_call_error(what);
        self.asm.bind(ok);
    }

    /// The same for the left operand of a concatenation, in x0, keeping the
    /// right one in x1.
    fn emit_null_left_operand_as_text(&mut self) {
        if !self.null_checks() {
            return;
        }
        let present = self.asm.new_label();
        self.asm
            .branch(present, BranchKind::CompareNonZero(Reg::X0));
        self.push_rooted(Reg::X1);
        self.emit_interned_string("null");
        self.pop_rooted(Reg::X1);
        self.asm.bind(present);
    }

    fn emit_print_str_to(&mut self, fd: u64) {
        // Printing must not allocate: callers keep unrooted cursors.
        if self.null_checks() {
            let present = self.asm.new_label();
            self.asm
                .branch(present, BranchKind::CompareNonZero(Reg::X0));
            let null = self.asm.intern_string_object("null");
            self.asm.load_rodata_address(Reg::X0, null);
            self.asm.bind(present);
        }
        self.asm.mov_imm64(Reg::X1, fd);
        if !self.emit_gen_string_write(Reg::X1) {
            self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
            self.asm.add_reg_imm(Reg::X1, Reg::X0, 8);
            self.asm.mov_imm64(Reg::X0, fd);
            self.asm.os_call(OsCall::Write);
        }
        self.emit_exit_if_unread(fd);
    }

    /// The shared heap-grow routine: mmap a fresh segment into
    /// x19/x20. Preserves x0-x5 because allocation sites have live
    /// String / display builtins, mirroring the x86_64 backend's surface.
    /// Returns Ok(None) when `name` is not a builtin.
    /// The v0.1 prelude spells several builtins without their namespace:
    /// `getEnv` is `Environment#get`, `args` is `CommandLine#args`, and so
    /// on. The stdlib modules are written against those short names, so a
    /// backend that only knows the namespaced spelling refuses `std.env`
    /// and `std.process` for a reason that has nothing to do with what it
    /// can emit.
    fn canonical_builtin_name(name: &str) -> &str {
        match name {
            "args" => "CommandLine#args",
            "exit" => "Process#exit",
            "stdin" => "StandardInput#all",
            "stdinLines" => "StandardInput#lines",
            "env" => "Environment#vars",
            "getEnv" => "Environment#get",
            "hasEnv" => "Environment#exists",
            other => other,
        }
    }

    /// The set and map combinators this backend has no routine of its own
    /// for, written as folds over the builtins it does have: each operand is
    /// bound once to a fresh `val`, then `foldLeft` rebuilds the result with
    /// `Set#add` / `Map#put`, keeping insertion order the way x86-64 does.
    fn desugar_collection_op(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Option<Expr> {
        let base = format!("__collop{}_{}", span.start, arguments.len());
        let ident = |suffix: &str| crate::en_ident(&format!("{base}_{suffix}"), span);
        let bind = |suffix: &str, value: &Expr| {
            crate::en_vardecl(&format!("{base}_{suffix}"), value.clone(), span)
        };
        let fold = |list: Expr, init: Expr, acc: &str, elem: &str, body: Expr| Expr::Call {
            type_args: Default::default(),
            callee: Box::new(Expr::Call {
                type_args: Default::default(),
                callee: Box::new(crate::en_call("foldLeft", vec![list], span)),
                arguments: vec![init],
                span,
            }),
            arguments: vec![Expr::Lambda {
                params: vec![format!("{base}_{acc}"), format!("{base}_{elem}")].into(),
                param_annotations: vec![None, None].into(),
                body: Box::new(body),
                span,
            }],
            span,
        };
        // `Map#fromPairs([[k, v], ...])`: each pair is a two-element list,
        // put into the map in order, so a later duplicate key wins.
        if matches!(name, "Map#fromPairs" | "fromPairs") && arguments.len() == 1 {
            let pair = ident("p");
            let entry = |index: i64| {
                let rest = (0..index).fold(pair.clone(), |list, _| {
                    crate::en_call("tail", vec![list], span)
                });
                crate::en_call("head", vec![rest], span)
            };
            let body = fold(
                ident("a"),
                crate::en_call("Map#empty", vec![], span),
                "acc",
                "p",
                crate::en_call("Map#put", vec![ident("acc"), entry(0), entry(1)], span),
            );
            return Some(crate::en_block(vec![bind("a", &arguments[0]), body], span));
        }
        let op = match (name, arguments.len()) {
            ("Set#union" | "union", 2) => "union",
            ("Set#intersect" | "intersect", 2) => "intersect",
            ("Set#subtract" | "subtract", 2) => "subtract",
            _ => return None,
        };
        let filtered = |keep_when_member: bool| {
            let member = crate::en_call("Set#contains", vec![ident("b"), ident("x")], span);
            let add = crate::en_call("Set#add", vec![ident("acc"), ident("x")], span);
            let (then_branch, else_branch) = if keep_when_member {
                (add, ident("acc"))
            } else {
                (ident("acc"), add)
            };
            fold(
                crate::en_call("Set#toList", vec![ident("a")], span),
                crate::en_call("Set#empty", vec![], span),
                "acc",
                "x",
                crate::en_if(member, then_branch, else_branch, span),
            )
        };
        let body = match op {
            "union" => fold(
                crate::en_call("Set#toList", vec![ident("b")], span),
                ident("a"),
                "acc",
                "x",
                crate::en_call("Set#add", vec![ident("acc"), ident("x")], span),
            ),
            "intersect" => filtered(true),
            "subtract" => filtered(false),
            _ => unreachable!("collection op {op}"),
        };
        Some(crate::en_block(
            vec![bind("a", &arguments[0]), bind("b", &arguments[1]), body],
            span,
        ))
    }

    fn builtin_call(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<ValueType>, Diagnostic> {
        let name = Self::canonical_builtin_name(name);
        if let Some(ty) = self.table_operation(name, arguments, span)? {
            return Ok(Some(ty));
        }
        self.error_site = self.expansion.clone().unwrap_or_else(|| ErrorSite {
            span,
            inlined_at: self.inlined_at.clone(),
            call: match name {
                "FileInput#readAll" => "FileInput#all",
                "FileInput#readLines" => "FileInput#lines",
                other => other,
            }
            .to_owned(),
        });
        if let Some(ty) = self.array_operation(name, arguments, span)? {
            return Ok(Some(ty));
        }
        if let Some(ty) = self.system_builtin(name, arguments, span)? {
            return Ok(Some(ty));
        }
        if let Some(desugared) = self.desugar_collection_op(name, arguments, span) {
            return self.expression(&desugared).map(Some);
        }
        if let Some(ty) = self.foreign_builtin(name, arguments, span)? {
            return Ok(Some(ty));
        }
        if let Some(ty) = self.net_builtin(name, arguments, span)? {
            return Ok(Some(ty));
        }
        if let Some(ty) = self.emit_closure_primitive(name, arguments)? {
            return Ok(Some(ty));
        }
        match (name, arguments.len()) {
            ("length", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "length of a non-string"));
                }
                self.emit_str_char_count();
                Ok(Some(ValueType::Int))
            }
            ("isEmptyString", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "isEmptyString of a non-string"));
                }
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.asm.cmp_imm(Reg::X1, 0);
                // Reuse the comparison: x0 = (byte length == 0).
                self.asm.cset(Reg::X0, Cond::Eq);
                Ok(Some(ValueType::Bool))
            }
            ("toString", 1) => {
                let ty = self.expression(&arguments[0])?;
                self.emit_value_to_str(ty, "toString of", span)?;
                Ok(Some(ValueType::Str))
            }
            ("__float32ToString", 1) => {
                match self.expression(&arguments[0])? {
                    ValueType::Double => {}
                    // What `Map#get` answers; the key was just read off the
                    // map, so the value is there.
                    ValueType::Nullable(ListElem::Double) => {
                        self.emit_unbox_scalar(ValueType::Double);
                    }
                    _ => return Err(unsupported(span, "Float text of this type")),
                }
                self.emit_number_to_str(Precision::Single);
                Ok(Some(ValueType::Str))
            }
            ("toUpperCase", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "toUpperCase of a non-string"));
                }
                self.emit_str_ascii_case(true);
                Ok(Some(ValueType::Str))
            }
            ("toLowerCase", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "toLowerCase of a non-string"));
                }
                self.emit_str_ascii_case(false);
                Ok(Some(ValueType::Str))
            }
            ("reverse", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "reverse of a non-string"));
                }
                self.emit_str_reverse();
                Ok(Some(ValueType::Str))
            }
            ("trim", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trim of a non-string"));
                }
                self.emit_str_trim(true, true);
                Ok(Some(ValueType::Str))
            }
            ("trimLeft", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trimLeft of a non-string"));
                }
                self.emit_str_trim(true, false);
                Ok(Some(ValueType::Str))
            }
            ("trimRight", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "trimRight of a non-string"));
                }
                self.emit_str_trim(false, true);
                Ok(Some(ValueType::Str))
            }
            ("substring", 3) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "substring of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "substring with a non-Int start"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[2])? != ValueType::Int {
                    return Err(unsupported(span, "substring with a non-Int end"));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X1);
                self.pop_rooted(Reg::X0);
                self.emit_substring();
                Ok(Some(ValueType::Str))
            }
            ("at", 2) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "at of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "at with a non-Int index"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                // at(s, i) = substring(s, i, i + 1), which is empty behind the end.
                let missing = self.asm.new_label();
                let found = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(missing, BranchKind::Conditional(Cond::Lt));
                self.asm.add_reg_imm(Reg::X2, Reg::X1, 1);
                self.emit_substring();
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.asm.branch(found, BranchKind::CompareNonZero(Reg::X1));
                self.asm.bind(missing);
                self.emit_index_error(&arguments[0], &arguments[1], span)?;
                self.asm.bind(found);
                Ok(Some(ValueType::Str))
            }
            ("String#byteLength", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "the bytes of a non-string"));
                }
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                Ok(Some(ValueType::Int))
            }
            ("String#byteAt", 2) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "the bytes of a non-string"));
                }
                self.push_rooted(Reg::X0);
                self.expression(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.asm.ldr_imm(Reg::X2, Reg::X0, 0);
                // Unsigned, so that a negative index is too large.
                self.asm.cmp_reg(Reg::X1, Reg::X2);
                self.emit_call_error_unless(Cond::Cc, "expects an index inside the string");
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                self.asm.ldrb_reg_offset(Reg::X0, Reg::X0, Reg::X1);
                Ok(Some(ValueType::Int))
            }
            // The bytes from `start` up to `end`, both at a character's start.
            ("String#byteSlice", 3) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "the bytes of a non-string"));
                }
                self.push_rooted(Reg::X0);
                self.expression(&arguments[1])?;
                self.asm.push(Reg::X0);
                self.expression(&arguments[2])?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.asm.pop(Reg::X1);
                self.pop_rooted(Reg::X9);
                let range = "expects a range inside the string";
                self.asm.ldr_imm(Reg::X3, Reg::X9, 0);
                self.asm.cmp_reg(Reg::X2, Reg::X3);
                self.emit_call_error_unless(Cond::Ls, range);
                self.asm.cmp_reg(Reg::X1, Reg::X2);
                self.emit_call_error_unless(Cond::Ls, range);
                self.asm.add_reg_imm(Reg::X4, Reg::X9, 8);
                for at in [Reg::X1, Reg::X2] {
                    let boundary = self.asm.new_label();
                    self.asm.cmp_reg(at, Reg::X3);
                    self.asm.branch(boundary, BranchKind::Conditional(Cond::Eq));
                    self.asm.ldrb_reg_offset(Reg::X5, Reg::X4, at);
                    self.asm.lsr_imm(Reg::X5, Reg::X5, 6);
                    self.asm.cmp_imm(Reg::X5, 0b10);
                    self.emit_call_error_unless(Cond::Ne, "expects a range of whole characters");
                    self.asm.bind(boundary);
                }
                self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
                self.asm.add_reg_imm(Reg::X1, Reg::X1, 8);
                self.emit_copy_slice();
                Ok(Some(ValueType::Str))
            }
            // The text of a file that is part of the executable.
            (EMBEDDED, 1) => {
                let Expr::String { value, .. } = &arguments[0] else {
                    return Err(unsupported(span, EMBEDDED));
                };
                let offset = self.asm.intern_bytes_object(&bytes_of(value));
                self.asm.load_rodata_address(Reg::X0, offset);
                self.emit_heap_string_copy();
                Ok(Some(ValueType::Str))
            }
            // A string of the `count` lowest bytes of `bytes`, lowest first.
            ("__stringOfBytes", 2) => {
                self.expression(&arguments[0])?;
                self.asm.push(Reg::X0);
                self.expression(&arguments[1])?;
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.emit_alloc_raw_string(Reg::X2); // x5 = the string
                self.asm.pop(Reg::X1);
                self.asm.str_imm(Reg::X2, Reg::X5, 0);
                self.asm.add_reg_imm(Reg::X3, Reg::X5, 8);
                let next = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(next);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X2));
                self.asm.strb_post_increment(Reg::X1, Reg::X3);
                self.asm.lsr_imm(Reg::X1, Reg::X1, 8);
                self.asm.sub_reg_imm(Reg::X2, Reg::X2, 1);
                self.asm.branch(next, BranchKind::Unconditional);
                self.asm.bind(done);
                self.asm.mov_reg(Reg::X0, Reg::X5);
                Ok(Some(ValueType::Str))
            }
            // `println` in expression position, which is where it lands when it
            // is the last thing in a block -- the body of a timed or mapped
            // block, say. It answers with unit, like every other statement.
            ("println", 1) => {
                self.println_call(arguments, span)?;
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Unit))
            }
            // The same on standard error, or without the end of the line.
            ("print" | "printError" | "printlnError", 1) => {
                let fd = if name == "print" {
                    STDOUT_FD
                } else {
                    STDERR_FD
                };
                let end = if name == "printlnError" { "\n" } else { "" };
                if let Some(line) = Self::literal_line(&arguments[0])? {
                    let text = line.strip_suffix('\n').unwrap_or(&line);
                    self.emit_native_output(fd, format!("{text}{end}").as_bytes());
                } else {
                    let ty = self.expression(&arguments[0])?;
                    self.emit_value_to_str(ty, "printing", arguments[0].span())?;
                    if end.is_empty() {
                        self.emit_print_str_to(fd);
                    } else {
                        self.emit_print_line(fd);
                    }
                }
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Unit))
            }
            ("assert", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Bool {
                    return Err(unsupported(span, "assert of a non-Bool"));
                }
                let ok = self.asm.new_label();
                self.asm.branch(ok, BranchKind::CompareNonZero(Reg::X0));
                self.emit_late_error("assertion failed");
                self.asm.bind(ok);
                Ok(Some(ValueType::Unit))
            }
            // `String#isInt` / `String#isDouble`: folded when the text is known
            // while compiling (Rust's own parse decides), scanned when it is
            // not.
            ("String#isInt" | "__isInt64" | "String#isDouble", 1) => {
                if let Some(text) = self.literal_string(&arguments[0]) {
                    let answer = if name == "String#isDouble" {
                        crate::numeric_fold::trim_number(&text)
                            .parse::<f64>()
                            .is_ok()
                    } else {
                        crate::numeric_fold::parse_int(name, &text).is_some()
                    };
                    self.asm.mov_imm64(Reg::X0, u64::from(answer));
                    return Ok(Some(ValueType::Bool));
                }
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "a string test of a non-string"));
                }
                match name {
                    "String#isInt" => self.emit_str_is_int(b"2147483647", b"2147483648"),
                    "__isInt64" => {
                        self.emit_str_is_int(b"9223372036854775807", b"9223372036854775808")
                    }
                    _ => {
                        self.emit_str_to_double();
                        self.asm.mov_reg(Reg::X0, Reg::X1);
                    }
                }
                Ok(Some(ValueType::Bool))
            }
            ("indexOf", 2)
            | ("lastIndexOf", 2)
            | ("String#byteIndexOf", 2)
            | ("String#byteLastIndexOf", 2) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "indexOf of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "indexOf with a non-string needle"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_index_of(matches!(name, "lastIndexOf" | "String#byteLastIndexOf"));
                if matches!(name, "indexOf" | "lastIndexOf") {
                    self.emit_char_index_from_byte_offset();
                }
                Ok(Some(ValueType::Int))
            }
            // `s.indexOf(part, from)`, which there is as a method only.
            ("indexOf", 3) => {
                for text in &arguments[..2] {
                    if self.present_expression(text)? != ValueType::Str {
                        return Err(unsupported(span, "indexOf of a non-string"));
                    }
                    self.push_rooted(Reg::X0);
                }
                if self.expression(&arguments[2])? != ValueType::Int {
                    return Err(unsupported(span, "indexOf from a non-Int place"));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.pop_rooted(Reg::X1);
                self.pop_rooted(Reg::X0);
                self.emit_char_index_from();
                Ok(Some(ValueType::Int))
            }
            // `repeat(s, n)`: n copies of s, put together from 1, 2, 4, ...
            // copies. A negative count stops the program.
            ("repeat", 2) => {
                let mark = self.open_temp_roots();
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "repeat of a non-string"));
                }
                let source = self.reserve_locals(24);
                let acc = source + 8;
                let count = acc + 8;
                self.store_slot(Reg::X0, source);
                self.emit_root_frame_slot(source);
                let empty = self.asm.intern_string_object("");
                self.asm.load_rodata_address(Reg::X0, empty);
                self.emit_heap_string_copy();
                self.store_slot(Reg::X0, acc);
                self.emit_root_frame_slot(acc);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "repeat with a non-Int count"));
                }
                let valid = self.asm.new_label();
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(valid, BranchKind::Conditional(Cond::Ge));
                self.emit_late_error("repeat expects a non-negative count");
                self.asm.bind(valid);
                self.store_slot(Reg::X0, count);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, count);
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Le));
                let even = self.asm.new_label();
                self.asm.mov_imm64(Reg::X1, 1);
                self.asm.tst_reg(Reg::X0, Reg::X1);
                self.asm.branch(even, BranchKind::Conditional(Cond::Eq));
                self.load_slot(Reg::X1, source);
                self.load_slot(Reg::X0, acc);
                self.emit_str_concat();
                self.store_slot(Reg::X0, acc);
                self.asm.bind(even);
                self.load_slot(Reg::X0, count);
                self.asm.lsr_imm(Reg::X0, Reg::X0, 1);
                self.store_slot(Reg::X0, count);
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Le));
                self.load_slot(Reg::X1, source);
                self.load_slot(Reg::X0, source);
                self.emit_str_concat();
                self.store_slot(Reg::X0, source);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, acc);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Str))
            }
            // `replace(s, from, to)`: the *first* occurrence. `replaceAll` is the
            // pattern-matching one and lives elsewhere.
            ("replace", 3) => {
                let mark = self.open_temp_roots();
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "replace of a non-string"));
                }
                let source = self.reserve_locals(40);
                let from = source + 8;
                let to = from + 8;
                let head = to + 8;
                let at = head + 8;
                self.store_slot(Reg::X0, source);
                self.emit_root_frame_slot(source);
                // Every slot that will hold a string is rooted before the
                // branch below, so both paths have pushed the same roots.
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, from);
                self.emit_root_frame_slot(from);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, to);
                self.emit_root_frame_slot(to);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, head);
                self.emit_root_frame_slot(head);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "replace with a non-string pattern"));
                }
                self.store_slot(Reg::X0, from);
                if self.present_expression(&arguments[2])? != ValueType::Str {
                    return Err(unsupported(span, "replace with a non-string replacement"));
                }
                self.store_slot(Reg::X0, to);
                self.load_slot(Reg::X1, from);
                self.load_slot(Reg::X0, source);
                self.emit_str_index_of(false);
                self.store_slot(Reg::X0, at);
                let absent = self.asm.new_label();
                let end = self.asm.new_label();
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.branch(absent, BranchKind::Conditional(Cond::Lt));
                // head = the `at` bytes before the match
                self.load_slot(Reg::X2, at);
                self.asm.mov_imm64(Reg::X1, 8);
                self.load_slot(Reg::X9, source);
                self.emit_copy_slice();
                self.store_slot(Reg::X0, head);
                // head = head + to
                self.load_slot(Reg::X1, to);
                self.load_slot(Reg::X0, head);
                self.emit_str_concat();
                self.store_slot(Reg::X0, head);
                // tail = the bytes after it
                self.load_slot(Reg::X0, from);
                self.asm.ldr_imm(Reg::X1, Reg::X0, 0);
                self.load_slot(Reg::X0, at);
                self.asm.add_reg(Reg::X1, Reg::X0, Reg::X1);
                self.load_slot(Reg::X9, source);
                self.asm.ldr_imm(Reg::X2, Reg::X9, 0);
                self.asm.sub_reg(Reg::X2, Reg::X2, Reg::X1);
                self.asm.add_reg_imm(Reg::X1, Reg::X1, 8);
                self.emit_copy_slice();
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.load_slot(Reg::X0, head);
                self.emit_str_concat();
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(absent);
                self.load_slot(Reg::X0, source);
                self.asm.bind(end);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Str))
            }
            // `Random#seed(n)` / `Random#nextInt(bound)`: a 64-bit LCG
            // whose high half is the answer. The constants are part of the
            // language: a seeded program prints the same numbers everywhere.
            ("Random#seed", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Random#seed of a non-Int"));
                }
                self.emit_random_state_address();
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                Ok(Some(ValueType::Unit))
            }
            ("Random#nextInt", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Random#nextInt of a non-Int"));
                }
                self.asm.mov_reg(Reg::X4, Reg::X0); // bound
                let positive = self.asm.new_label();
                self.asm.cmp_imm(Reg::X4, 0);
                self.asm.branch(positive, BranchKind::Conditional(Cond::Gt));
                self.emit_late_error("Random#nextInt expects a positive bound");
                self.asm.bind(positive);
                self.emit_random_state_address();
                self.asm.ldr_imm(Reg::X0, Reg::X1, 0);
                self.asm.mov_imm64(Reg::X2, 6_364_136_223_846_793_005);
                self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X2);
                self.asm.mov_imm64(Reg::X2, 1_442_695_040_888_963_407);
                self.asm.add_reg(Reg::X0, Reg::X0, Reg::X2);
                self.asm.str_imm(Reg::X0, Reg::X1, 0);
                self.asm.lsr_imm(Reg::X0, Reg::X0, 32);
                self.asm.sdiv_reg(Reg::X2, Reg::X0, Reg::X4);
                self.asm.msub_reg(Reg::X0, Reg::X2, Reg::X4, Reg::X0);
                Ok(Some(ValueType::Int))
            }
            // The `Math#*` integer helpers: Euclid on the absolute values, square-and-multiply, and Newton's
            // iteration. A negative exponent or radicand is a runtime error, as
            // on x86-64.
            ("Math#gcd", 2) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#gcd of a non-Int"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "Math#gcd of a non-Int"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.asm.pop(Reg::X0);
                for reg in [Reg::X0, Reg::X1] {
                    let non_negative = self.asm.new_label();
                    self.asm.cmp_imm(reg, 0);
                    self.asm
                        .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                    self.asm.mov_imm64(Reg::X2, 0);
                    self.asm.sub_reg(reg, Reg::X2, reg);
                    self.asm.bind(non_negative);
                }
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
                self.asm.sdiv_reg(Reg::X2, Reg::X0, Reg::X1);
                self.asm.msub_reg(Reg::X2, Reg::X2, Reg::X1, Reg::X0); // a % b
                self.asm.mov_reg(Reg::X0, Reg::X1);
                self.asm.mov_reg(Reg::X1, Reg::X2);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                // gcd(-2^31, 0) is 2^31.
                self.emit_int_range_check();
                Ok(Some(ValueType::Int))
            }
            ("Math#powInt", 2) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#powInt of a non-Int"));
                }
                self.asm.push(Reg::X0);
                if self.expression(&arguments[1])? != ValueType::Int {
                    return Err(unsupported(span, "Math#powInt of a non-Int"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0); // exponent
                self.asm.pop(Reg::X4); // base
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_late_error("Math#powInt expects a non-negative exponent");
                self.asm.bind(non_negative);
                self.asm.mov_imm64(Reg::X0, 1); // result
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                let skip = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Le));
                self.asm.mov_imm64(Reg::X3, 1);
                self.asm.tst_reg(Reg::X1, Reg::X3);
                self.asm.branch(skip, BranchKind::Conditional(Cond::Eq));
                self.asm.mul_reg(Reg::X0, Reg::X0, Reg::X4);
                self.emit_int_range_check();
                self.asm.bind(skip);
                self.asm.lsr_imm(Reg::X1, Reg::X1, 1);
                self.asm.branch(done, BranchKind::CompareZero(Reg::X1));
                // A set bit is left, so a base past Int takes the result
                // with it.
                self.asm.mul_reg(Reg::X4, Reg::X4, Reg::X4);
                self.asm.sxtw_reg(Reg::X2, Reg::X4);
                self.asm.cmp_reg(Reg::X2, Reg::X4);
                self.emit_overflow_unless(Cond::Eq);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            ("Math#sqrtInt", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "Math#sqrtInt of a non-Int"));
                }
                let done = self.asm.new_label();
                let positive = self.asm.new_label();
                self.asm.mov_reg(Reg::X1, Reg::X0); // n
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_late_error("Math#sqrtInt expects a non-negative argument");
                self.asm.bind(non_negative);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(positive, BranchKind::Conditional(Cond::Gt));
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(positive);
                // x = n; y = (x + 1) / 2; while y < x { x = y; y = (x + n/x)/2 }
                self.asm.mov_reg(Reg::X0, Reg::X1); // x
                self.asm.add_reg_imm(Reg::X2, Reg::X0, 1);
                self.asm.mov_imm64(Reg::X3, 2);
                self.asm.sdiv_reg(Reg::X2, Reg::X2, Reg::X3); // y
                let loop_start = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_reg(Reg::X2, Reg::X0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                self.asm.mov_reg(Reg::X0, Reg::X2); // x = y
                self.asm.sdiv_reg(Reg::X4, Reg::X1, Reg::X0); // n / x
                self.asm.add_reg(Reg::X2, Reg::X0, Reg::X4);
                self.asm.mov_imm64(Reg::X3, 2);
                self.asm.sdiv_reg(Reg::X2, Reg::X2, Reg::X3);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            ("startsWith", 2) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "startsWith of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "startsWith with a non-string prefix"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_starts_with();
                Ok(Some(ValueType::Bool))
            }
            ("endsWith", 2) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "endsWith of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "endsWith with a non-string suffix"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_ends_with();
                Ok(Some(ValueType::Bool))
            }
            // What is no string is joined as it prints.
            ("join", 2)
                if matches!(
                    self.static_type_under(&arguments[0], &mut Vec::new(), 0),
                    Some(ValueType::List(elem)) if elem != ListElem::Str
                ) =>
            {
                let shown = crate::en_ident("$shown", span);
                let show = Expr::Lambda {
                    params: vec!["$shown".to_string()].into(),
                    param_annotations: vec![None].into(),
                    body: Box::new(crate::en_call("toString", vec![shown], span)),
                    span,
                };
                let partial = crate::en_call("map", vec![arguments[0].clone()], span);
                let texts = Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(partial),
                    arguments: vec![show],
                    span,
                };
                self.expression(&crate::en_call(
                    "join",
                    vec![texts, arguments[1].clone()],
                    span,
                ))
                .map(Some)
            }
            ("join", 2) => {
                let list_ty = self.present_expression(&arguments[0])?;
                if !matches!(
                    list_ty,
                    ValueType::List(ListElem::Str) | ValueType::EmptyList
                ) {
                    return Err(unsupported(span, "join of a non-string list"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "join with a non-string separator"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_join();
                Ok(Some(ValueType::Str))
            }
            ("replaceAll", 3)
                if self
                    .literal_string(&arguments[1])
                    .is_none_or(|pattern| pattern.is_empty() || pattern == "[0-9]") =>
            {
                let helper = Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(Expr::Identifier {
                        name: "klassicBuiltinReplaceAll".to_string(),
                        span,
                    }),
                    arguments: arguments.to_vec(),
                    span,
                };
                self.expression(&helper).map(Some)
            }
            ("replaceAll" | "__replaceLiteral", 3) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "replaceAll of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "replaceAll with a non-string pattern"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[2])? != ValueType::Str {
                    return Err(unsupported(
                        span,
                        "replaceAll with a non-string replacement",
                    ));
                }
                self.asm.mov_reg(Reg::X2, Reg::X0);
                self.pop_rooted(Reg::X1);
                self.pop_rooted(Reg::X0);
                self.emit_str_replace_all();
                Ok(Some(ValueType::Str))
            }
            ("split", 2) => {
                let mark = self.open_temp_roots();
                let chain = self.open_chain();
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "split of a non-string"));
                }
                self.push_rooted(Reg::X0);
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(span, "split with a non-string delimiter"));
                }
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.emit_str_split(chain);
                self.load_slot(Reg::X0, chain.first);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            ("head", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                if ty == ValueType::EmptyList {
                    self.emit_late_error("head expects a non-empty list");
                    return Ok(Some(ValueType::Never));
                }
                let ValueType::List(elem) = ty else {
                    return Err(unsupported(span, "head of a non-list"));
                };
                self.asm.cmp_imm(Reg::X0, 0);
                self.emit_report_unless(Cond::Ne, "head expects a non-empty list");
                self.emit_load_field(Reg::X0, 0, elem_value_type(elem));
                Ok(Some(elem_value_type(elem)))
            }
            ("tail", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                if !matches!(ty, ValueType::List(_) | ValueType::EmptyList) {
                    return Err(unsupported(span, "tail of a non-list"));
                }
                // tail([]) is [] — nil stays nil.
                let end = self.asm.new_label();
                self.asm.branch(end, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 8); // barriered: next is a pointer
                self.asm.bind(end);
                Ok(Some(ty))
            }
            // `Map#empty()`: the empty chain, which is the null pointer.
            ("Map#empty", 0) => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::EmptyMap))
            }
            // `Map#put(m, key, value)`: the map with that binding. An existing
            // key keeps its position and takes the new value; a new one goes
            // on the end.
            ("Map#put", 3) | ("put", 3) => {
                let mark = self.open_temp_roots();
                let map_ty = self.present_expression(&arguments[0])?;
                if !matches!(map_ty, ValueType::Map(..) | ValueType::EmptyMap) {
                    return Err(unsupported(span, "a map builtin on a non-map"));
                }
                let map = self.reserve_locals(8);
                self.store_slot(Reg::X0, map);
                self.emit_root_frame_slot(map);
                let update = match &arguments[0] {
                    Expr::Identifier { name, .. } => Some((name.as_str(), span)),
                    _ => None,
                };
                let (key, value) = (&arguments[1], &arguments[2]);
                let map_ty = self.emit_put(map, map_ty, update, key, value, false)?;
                self.load_slot(Reg::X0, map);
                self.close_temp_roots(mark);
                Ok(Some(map_ty))
            }
            // `Map#containsValue(m, value)`: a scan of the values.
            ("Map#containsValue", 2) | ("containsValue", 2) => {
                let value_elem = match self.present_expression(&arguments[0])? {
                    ValueType::Map(_, value) => Some(value),
                    // An empty map holds nothing, so it contains no value.
                    ValueType::EmptyMap => None,
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                if value_elem.is_some() {
                    self.emit_table_list(VALUES, span)?;
                }
                self.push_rooted(Reg::X0);
                let candidate_ty = self.expression(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                let Some(value_elem) = value_elem else {
                    self.asm.mov_imm64(Reg::X0, 0);
                    return Ok(Some(ValueType::Bool));
                };
                let value_elem = self
                    .merge_candidate(value_elem, candidate_ty)
                    .ok_or_else(|| unsupported(arguments[1].span(), "mixed map value types"))?;
                self.emit_list_contains(value_elem, candidate_ty, span)?;
                Ok(Some(ValueType::Bool))
            }
            ("Map#remove", 2) | ("remove", 2) => Ok(Some(self.emit_table_remove(
                &arguments[0],
                &arguments[1],
                "a map key of this type",
                span,
            )?)),
            // `Map#fromLists(keys, values)`: the first key with the first value,
            // and so on, to the end of the shorter list.
            ("Map#fromLists", 2) => {
                let keys = self.present_expression(&arguments[0])?;
                self.push_rooted(Reg::X0);
                let values = self.present_expression(&arguments[1])?;
                let slots = self.reserve_locals(24);
                self.store_slot(Reg::X0, slots + 16);
                self.pop_rooted(Reg::X0);
                self.store_slot(Reg::X0, slots + 8);
                self.asm.mov_imm64(Reg::X0, 0);
                self.store_slot(Reg::X0, slots);
                let (ValueType::List(key), ValueType::List(value)) = (keys, values) else {
                    return Ok(Some(ValueType::EmptyMap));
                };
                self.call_table_function(
                    "klassicMapFill",
                    &[
                        (slots, ValueType::Ptr),
                        (slots + 8, keys),
                        (slots + 16, ValueType::Ptr),
                    ],
                    span,
                )?;
                Ok(Some(ValueType::Map(key, value)))
            }
            ("Set#remove", 2) => Ok(Some(self.emit_table_remove(
                &arguments[0],
                &arguments[1],
                "a set element of this type",
                span,
            )?)),
            // `Map#keys(m)` / `Map#values(m)`: one half of every entry, in
            // insertion order.
            ("Map#keys", 1) | ("Map#values", 1) | ("keys", 1) | ("values", 1) => {
                let (key_elem, value_elem) = match self.present_expression(&arguments[0])? {
                    ValueType::Map(key, value) => (key, value),
                    ValueType::EmptyMap => return Ok(Some(ValueType::EmptyList)),
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                let (field, elem) = if name.ends_with("keys") {
                    (KEYS, key_elem)
                } else {
                    (VALUES, value_elem)
                };
                self.emit_table_list(field, span)?;
                Ok(Some(ValueType::List(elem)))
            }
            ("isEmpty", 1) | ("Map#isEmpty", 1) | ("Set#isEmpty", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                if ty == ValueType::Str {
                    self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Eq);
                    return Ok(Some(ValueType::Bool));
                }
                if !matches!(
                    ty,
                    ValueType::List(_)
                        | ValueType::EmptyList
                        | ValueType::Set(_)
                        | ValueType::EmptySet
                        | ValueType::Map(..)
                        | ValueType::EmptyMap
                ) {
                    return Err(unsupported(span, "isEmpty of a non-collection"));
                }
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Eq);
                Ok(Some(ValueType::Bool))
            }
            // `xs.map(f)`: the method spelling is dispatched as a builtin
            // call, so it lands here rather than in the two-argument and
            // curried forms the function spelling matches.
            ("map", 2) => {
                // Declining rather than failing here matters: a `Functor`
                // instance declares its own `map(f, xs)`, and that call has to
                // reach the function resolution instead of stopping at the
                // builtin table.
                if self.lambda_argument(&arguments[0]).is_some() {
                    return Ok(None);
                }
                let Some((params, body)) = self.lambda_argument(&arguments[1]) else {
                    return Ok(None);
                };
                if params.len() != 1 {
                    return Err(unsupported(span, "mapping with a function of this arity"));
                }
                Ok(Some(self.emit_list_map(
                    &arguments[0],
                    &params[0],
                    &body,
                    span,
                )?))
            }
            ("size", 1) | ("Map#size", 1) | ("Set#size", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                if !matches!(
                    ty,
                    ValueType::List(_)
                        | ValueType::EmptyList
                        | ValueType::Set(_)
                        | ValueType::EmptySet
                        | ValueType::Map(..)
                        | ValueType::EmptyMap
                ) {
                    return Err(unsupported(span, "size of a non-collection"));
                }
                match ty {
                    ValueType::Map(..) | ValueType::Set(_) => self.emit_table_size(span)?,
                    _ => self.emit_chain_length(),
                }
                Ok(Some(ValueType::Int))
            }
            // The `Map#*` builtins the stdlib's `std.map` extension methods
            // delegate to.
            // `m.getOrElse(key, fallback)`: the value if the key is there, the
            // fallback otherwise -- so unlike `get` this answers with the
            // value's own type. The fallback is only evaluated when it is
            // needed, which is what the stdlib's own definition does.
            ("getOrElse", 3) | ("Map#getOrElse", 3) => self.with_deferred_cells(|emitter| {
                let map_ty = emitter.expression(&arguments[0])?;
                let (key_elem, value_elem) = match map_ty {
                    ValueType::Map(key, value) => (key, value),
                    ValueType::EmptyMap => {
                        emitter.expression(&arguments[1])?;
                        return Ok(Some(emitter.expression(&arguments[2])?));
                    }
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                emitter.push_rooted(Reg::X0);
                emitter.emit_map_entry(&arguments[0], &arguments[1], key_elem)?;
                let absent = emitter.asm.new_label();
                let end = emitter.asm.new_label();
                let value_ty = elem_value_type(value_elem);
                emitter.asm.branch(absent, BranchKind::CompareZero(Reg::X0));
                emitter.emit_load_field(Reg::X0, 8, value_ty);
                emitter.asm.branch(end, BranchKind::Unconditional);
                emitter.asm.bind(absent);
                let fallback_ty = emitter.expression(&arguments[2])?;
                let merged = emitter.merge_types(value_ty, fallback_ty).ok_or_else(|| {
                    unsupported(
                        arguments[2].span(),
                        "a fallback of a different type than the map's values",
                    )
                })?;
                emitter.emit_join(&[(end, value_ty)], fallback_ty, merged);
                Ok(Some(merged))
            }),
            // `CommandLine#args()`: the arguments this binary was run with,
            // as a list of strings, taken from the `argv` the entry point
            // stashed. Skips element 0, the program name.
            // `Environment#vars()`: every `KEY=VALUE` entry of the `envp`
            // array captured at entry, as a list of heap strings. The same
            // walk `Environment#get` does, without a key to match.
            ("Environment#vars", 0) => {
                let cursor = self.reserve_locals(8);
                let mark = self.open_temp_roots();
                let chain = self.open_chain();
                let environment = self.asm.environment(Reg::X0);
                self.asm.mov_reg(Reg::X0, environment);
                self.store_slot(Reg::X0, cursor);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, cursor);
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0); // this entry
                self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
                self.emit_heap_string_from_cstring();
                self.push_rooted(Reg::X0);
                self.emit_chain_append(chain);
                self.load_slot(Reg::X0, cursor);
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                self.store_slot(Reg::X0, cursor);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, chain.first);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            ("CommandLine#args", 0) => {
                let mark = self.open_temp_roots();
                let chain = self.open_chain();
                let index = self.reserve_locals(8);
                self.asm.mov_imm64(Reg::X0, 1);
                self.store_slot(Reg::X0, index);
                let loop_start = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(loop_start);
                self.load_slot(Reg::X0, index);
                let count = self.asm.argument_count(Reg::X1);
                self.asm.cmp_reg(Reg::X0, count);
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                // argv[index]
                self.asm.lsl_imm(Reg::X0, Reg::X0, 3);
                let arguments = self.asm.arguments(Reg::X1);
                self.asm.add_reg(Reg::X0, arguments, Reg::X0);
                self.asm.ldr_imm(Reg::X0, Reg::X0, 0);
                self.emit_heap_string_from_cstring();
                self.push_rooted(Reg::X0);
                self.emit_chain_append(chain);
                self.load_slot(Reg::X0, index);
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 1);
                self.store_slot(Reg::X0, index);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(done);
                self.load_slot(Reg::X0, chain.first);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::List(ListElem::Str)))
            }
            // `String#parseInt(text)`: a decimal integer in the range of its
            // type, with an optional sign. Anything else stops the program with a
            // message, since there is no value to answer
            // with that would not be a lie.
            ("String#parseInt" | "__parseInt64", 1) => {
                // The magnitude of the least value.
                let limit: u64 = if name == "String#parseInt" {
                    1 << 31
                } else {
                    1 << 63
                };
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(arguments[0].span(), "parsing a non-string"));
                }
                // What `String#isInt` calls a number may have space around it.
                self.emit_str_trim(true, true);
                let fail = self.asm.new_label();
                let done = self.asm.new_label();
                let digits = self.asm.new_label();
                let negative = self.asm.new_label();
                let sign = self.asm.new_label();
                let signed = self.asm.new_label();
                self.asm.ldr_imm(Reg::X10, Reg::X0, 0); // length
                self.asm.add_reg_imm(Reg::X9, Reg::X0, 8); // bytes
                self.asm.mov_imm64(Reg::X11, 0); // index
                self.asm.mov_imm64(Reg::X12, 0); // accumulated value
                self.asm.mov_imm64(Reg::X1, 0); // negative?
                self.asm.cmp_imm(Reg::X10, 0);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Eq));
                // A leading `-` shifts the first digit along.
                self.asm.ldrb_reg_offset(Reg::X2, Reg::X9, Reg::X11);
                self.asm.cmp_imm(Reg::X2, u32::from(b'-'));
                self.asm.branch(negative, BranchKind::Conditional(Cond::Eq));
                self.asm.cmp_imm(Reg::X2, u32::from(b'+'));
                self.asm.branch(sign, BranchKind::Conditional(Cond::Eq));
                self.asm.branch(digits, BranchKind::Unconditional);
                self.asm.bind(negative);
                self.asm.mov_imm64(Reg::X1, 1);
                self.asm.bind(sign);
                self.asm.mov_imm64(Reg::X11, 1);
                // A sign on its own is not a number.
                self.asm.cmp_reg(Reg::X11, Reg::X10);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Ge));
                self.asm.bind(digits);
                let loop_start = self.asm.new_label();
                self.asm.bind(loop_start);
                self.asm.cmp_reg(Reg::X11, Reg::X10);
                self.asm.branch(signed, BranchKind::Conditional(Cond::Ge));
                self.asm.ldrb_reg_offset(Reg::X2, Reg::X9, Reg::X11);
                self.asm.cmp_imm(Reg::X2, u32::from(b'0'));
                self.asm.branch(fail, BranchKind::Conditional(Cond::Lt));
                self.asm.cmp_imm(Reg::X2, u32::from(b'9'));
                self.asm.branch(fail, BranchKind::Conditional(Cond::Gt));
                // Past a tenth of the limit, one more digit is too many. This
                // also keeps the product inside 64 bits.
                self.asm.mov_imm64(Reg::X3, limit / 10);
                self.asm.cmp_reg(Reg::X12, Reg::X3);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Hi));
                self.asm.mov_imm64(Reg::X3, 10);
                self.asm.mul_reg(Reg::X12, Reg::X12, Reg::X3);
                self.asm.sub_reg_imm(Reg::X2, Reg::X2, u32::from(b'0'));
                self.asm.add_reg(Reg::X12, Reg::X12, Reg::X2);
                self.asm.add_reg_imm(Reg::X11, Reg::X11, 1);
                self.asm.branch(loop_start, BranchKind::Unconditional);
                self.asm.bind(signed);
                // The magnitude may be the limit itself only for a negative.
                self.asm.mov_imm64(Reg::X3, limit - 1);
                self.asm.add_reg(Reg::X3, Reg::X3, Reg::X1);
                self.asm.cmp_reg(Reg::X12, Reg::X3);
                self.asm.branch(fail, BranchKind::Conditional(Cond::Hi));
                self.asm.mov_reg(Reg::X0, Reg::X12);
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(done, BranchKind::Conditional(Cond::Eq));
                self.asm.mov_imm64(Reg::X3, 0);
                self.asm.sub_reg(Reg::X0, Reg::X3, Reg::X0);
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(fail);
                self.emit_unread_text("a decimal integer", span)?;
                self.asm.bind(done);
                Ok(Some(ValueType::Int))
            }
            // `Process#exit(code)`: stop here with that status.
            ("Process#exit", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(arguments[0].span(), "exiting with a non-Int"));
                }
                self.asm.mov_reg(Reg::X0, Reg::X0);
                self.asm.os_call(OsCall::Exit);
                // Never returns, so the value left behind is unreachable.
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::Never))
            }
            ("StandardInput#all", 0) => {
                self.asm.mov_imm64(Reg::X0, 0); // stdin
                self.emit_read_fd_to_string(false);
                Ok(Some(ValueType::Str))
            }
            // `StandardInput#lines()`: everything on standard input, split the
            // way `FileInput#lines` splits a file -- no trailing empty line.
            ("StandardInput#lines", 0) => {
                let mark = self.open_temp_roots();
                self.asm.mov_imm64(Reg::X0, 0); // fd 0
                self.emit_read_fd_to_string(false);
                let text = self.declare_local("__stdin_text", ValueType::Str);
                self.store_slot(Reg::X0, text);
                self.emit_root_frame_slot(text);
                let name_expr = |name: &str| Expr::Identifier {
                    name: name.to_string(),
                    span,
                };
                let call = |name: &str, args: Vec<Expr>| Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(Expr::Identifier {
                        name: name.to_string(),
                        span,
                    }),
                    arguments: args,
                    span,
                };
                let split = call(
                    "split",
                    vec![
                        name_expr("__stdin_text"),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                );
                let parts_ty = self.expression(&split)?;
                let parts = self.declare_local("__stdin_parts", parts_ty);
                self.store_slot(Reg::X0, parts);
                self.emit_root_frame_slot(parts);
                let trimmed = Expr::If {
                    condition: Box::new(call(
                        "isEmptyString",
                        vec![call("klassicBuiltinLast", vec![name_expr("__stdin_parts")])],
                    )),
                    then_branch: Box::new(call(
                        "klassicBuiltinTake",
                        vec![
                            name_expr("__stdin_parts"),
                            Expr::Binary {
                                op: BinaryOp::Subtract,
                                lhs: Box::new(call("size", vec![name_expr("__stdin_parts")])),
                                rhs: Box::new(Expr::Int {
                                    value: 1,
                                    kind: klassic_syntax::IntLiteralKind::Int,
                                    span,
                                }),
                                span,
                            },
                        ],
                    )),
                    else_branch: Some(Box::new(name_expr("__stdin_parts"))),
                    span,
                };
                let lines = self.expression(&trimmed)?;
                self.close_temp_roots(mark);
                Ok(Some(lines))
            }
            // `sleep(millis)`: naps until the clock has reached the deadline,
            // since a nap may end early. The thread counts as blocked
            // meanwhile, so others can collect.
            ("sleep", 1) => {
                if self.expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(arguments[0].span(), "sleeping for a non-Int"));
                }
                self.asm.push(Reg::X0); // millis
                self.emit_time_nanos(); // x0 = now
                self.asm.pop(Reg::X1); // millis
                // A negative duration is a run-time error.
                let non_negative = self.asm.new_label();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm
                    .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                self.emit_late_error("sleep expects a non-negative number of milliseconds");
                self.asm.bind(non_negative);
                self.asm.mov_imm64(Reg::X2, 1_000_000);
                self.asm.mul_reg(Reg::X1, Reg::X1, Reg::X2);
                self.asm.add_reg(Reg::X1, Reg::X0, Reg::X1); // deadline
                self.asm.push(Reg::X1);
                let wait = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm.bind(wait);
                self.emit_gen_mutator_poll();
                self.emit_time_nanos(); // x0 = now
                self.asm.add_reg_sp_imm(Reg::X1, 0);
                self.asm.ldr_imm(Reg::X1, Reg::X1, 0); // deadline
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.branch(done, BranchKind::Conditional(Cond::Ge));
                const LONGEST_NAP: u64 = 500_000; // microseconds
                let nap = self.asm.new_label();
                self.asm.sub_reg(Reg::X0, Reg::X1, Reg::X0);
                // In microseconds, rounded up.
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 999);
                self.asm.mov_imm64(Reg::X1, 1000);
                self.asm.udiv_reg(Reg::X0, Reg::X0, Reg::X1);
                self.asm.mov_imm64(Reg::X1, LONGEST_NAP);
                self.asm.cmp_reg(Reg::X0, Reg::X1);
                self.asm.branch(nap, BranchKind::Conditional(Cond::Le));
                self.asm.mov_reg(Reg::X0, Reg::X1);
                self.asm.bind(nap);
                self.emit_native_call(NativeCall::Sleep);
                self.asm.branch(wait, BranchKind::Unconditional);
                self.asm.bind(done);
                self.asm.pop(Reg::X1); // deadline, discarded
                self.emit_gen_finish_ready();
                self.asm.mov_imm64(Reg::X0, 0); // Unit
                Ok(Some(ValueType::Unit))
            }
            ("thread", 1) => {
                let Some((params, body)) = self.lambda_argument(&arguments[0]) else {
                    return Err(unsupported(arguments[0].span(), "threading this argument"));
                };
                if !params.is_empty() {
                    return Err(unsupported(
                        arguments[0].span(),
                        "a thread body that takes arguments",
                    ));
                }
                let index = self.intern_lambda(params, body);
                if let Some(spawn) = self.gen_thread_spawn() {
                    self.want_boxes_for_thread(index);
                    let entry = self.asm.new_label();
                    let frame_bytes = self.next_local_offset;
                    // A rooted temporary can be a name the body reads (a
                    // `foreach` element, a match binding, an inlined lambda's
                    // parameter), so the child copies those cells as well.
                    let copied: Vec<RootSlot> = self
                        .cell_slots
                        .iter()
                        .chain(&self.temp_cells)
                        .copied()
                        .collect();
                    for slot in &copied {
                        self.note(Event::Keep(slot.root.number));
                    }
                    let offsets: Vec<u32> = copied
                        .iter()
                        .filter(|slot| slot.root.in_cell)
                        .map(|slot| slot.offset)
                        .collect();
                    self.asm.spawn_thread(spawn, entry, frame_bytes, &offsets);
                    let started = self.asm.new_label();
                    self.asm
                        .branch(started, BranchKind::CompareNonZero(Reg::X0));
                    self.emit_raise_text("too many threads");
                    self.emit_native_output(STDERR_FD, b"klassic: too many threads\n");
                    self.emit_end_after_failure();
                    self.asm.bind(started);
                    self.spawned_threads.push(SpawnedThread {
                        entry,
                        lambda: index,
                        frame_bytes,
                        boxed_slots: self.boxed_mutable_slots.clone(),
                        cell_slots: copied,
                        capture_slots: self.capture_slots.clone(),
                        span,
                    });
                } else if self.statement_calls.contains(&span) {
                    self.queued_threads.push((index, span));
                } else {
                    // The queue is drawn up while compiling, so it holds a
                    // thread once, whether or not control gets there.
                    return Err(unsupported(
                        span,
                        "a thread started inside another construct under --gc=legacy",
                    ));
                }
                self.asm.mov_imm64(Reg::X0, 0); // Unit
                Ok(Some(ValueType::Unit))
            }
            // `stopwatch(block)`: how many milliseconds the block took. Its
            // value is discarded.
            ("stopwatch", 1) => {
                let Some((params, body)) = self.lambda_argument(&arguments[0]) else {
                    return Err(unsupported(arguments[0].span(), "timing this argument"));
                };
                if !params.is_empty() {
                    return Err(unsupported(
                        arguments[0].span(),
                        "timing a block that takes arguments",
                    ));
                }
                self.emit_time_nanos(); // x0 = start
                self.asm.push(Reg::X0);
                let index = self.intern_lambda(params, body);
                self.emit_inline_lambda_call(index, &[], span)?;
                self.emit_time_nanos(); // x0 = end
                self.asm.pop(Reg::X1); // start
                self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                self.asm.mov_imm64(Reg::X1, 1_000_000);
                self.asm.udiv_reg(Reg::X0, Reg::X0, Reg::X1);
                Ok(Some(ValueType::Int))
            }
            ("Map#containsKey", 2)
            | ("containsKey", 2)
            | ("Map#get", 2)
            | ("get", 2)
            | ("klassicMapAt", 2) => {
                let map_ty = self.present_expression(&arguments[0])?;
                let (key_elem, value_elem) = match map_ty {
                    ValueType::Map(key, value) => (key, value),
                    // Nothing is in an empty map, whatever is asked of it --
                    // but the key still has to be evaluated for its effects.
                    ValueType::EmptyMap => {
                        self.expression(&arguments[1])?;
                        if name == "klassicMapAt" {
                            self.emit_key_error(&arguments[1], span)?;
                            return Ok(Some(ValueType::Never));
                        }
                        self.asm.mov_imm64(Reg::X0, 0);
                        return Ok(Some(if name.ends_with("containsKey") {
                            ValueType::Bool
                        } else {
                            ValueType::Null
                        }));
                    }
                    _ => return Err(unsupported(span, "a map builtin on a non-map")),
                };
                self.push_rooted(Reg::X0); // the map survives the key
                self.emit_map_entry(&arguments[0], &arguments[1], key_elem)?;
                if name.ends_with("containsKey") {
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Ne);
                    return Ok(Some(ValueType::Bool));
                }
                if name == "klassicMapAt" {
                    let found = self.asm.new_label();
                    self.asm.branch(found, BranchKind::CompareNonZero(Reg::X0));
                    self.emit_key_error(&arguments[1], span)?;
                    self.asm.bind(found);
                    let value = elem_value_type(value_elem);
                    self.emit_load_field(Reg::X0, 8, value);
                    return Ok(Some(value));
                }
                // `get` answers with the value or nothing, which is exactly a
                // nullable: the entry's value slot already holds it the way a
                // nullable wants it (boxed scalar or pointer),
                // but for collections, which get a box here.
                let absent = self.asm.new_label();
                let end = self.asm.new_label();
                self.asm.branch(absent, BranchKind::CompareZero(Reg::X0));
                self.emit_gc_load_ptr(Reg::X0, 8);
                let value = elem_value_type(value_elem);
                if is_collection(value) {
                    self.emit_box_nullable(value);
                }
                self.asm.branch(end, BranchKind::Unconditional);
                self.asm.bind(absent);
                self.asm.mov_imm64(Reg::X0, 0);
                self.asm.bind(end);
                Ok(Some(nullable(value_elem)))
            }
            ("contains", 2) | ("Set#contains", 2) => {
                let set_ty = self.present_expression(&arguments[0])?;
                // `contains` reads as membership on a set and as substring
                // containment on a string -- the receiver decides, and `std.string`'s `containsText` is the second.
                if set_ty == ValueType::Str {
                    self.push_rooted(Reg::X0);
                    if self.present_expression(&arguments[1])? != ValueType::Str {
                        return Err(unsupported(span, "contains with a non-string needle"));
                    }
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.pop_rooted(Reg::X0);
                    self.emit_str_index_of(false);
                    self.asm.cmp_imm(Reg::X0, 0);
                    self.asm.cset(Reg::X0, Cond::Ge);
                    return Ok(Some(ValueType::Bool));
                }
                let elem = match set_ty {
                    ValueType::Set(elem) | ValueType::List(elem) => Some(elem),
                    ValueType::EmptySet | ValueType::EmptyList => None,
                    _ => return Err(unsupported(span, "contains on a non-set")),
                };
                self.push_rooted(Reg::X0); // survives the candidate's evaluation
                let candidate_ty = self.expression(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0); // candidate
                self.pop_rooted(Reg::X0);
                match elem {
                    Some(elem) if !never_equal(candidate_ty, elem_value_type(elem)) => {
                        let mismatched = || unsupported(span, "contains with a mismatched element");
                        let merged = self
                            .merge_candidate(elem, candidate_ty)
                            .ok_or_else(mismatched)?;
                        if matches!(set_ty, ValueType::List(_)) {
                            self.emit_list_contains(merged, candidate_ty, span)?;
                        } else {
                            self.emit_set_contains(elem, candidate_ty, span)?;
                        }
                    }
                    // Nothing in it can equal the candidate.
                    _ => self.asm.mov_imm64(Reg::X0, 0),
                }
                Ok(Some(ValueType::Bool))
            }
            // The rest of the `Set#*` family `std.set`'s extension methods
            // delegate to.
            ("Set#empty", 0) => {
                self.asm.mov_imm64(Reg::X0, 0);
                Ok(Some(ValueType::EmptySet))
            }
            ("Set#toList", 1) | ("toList", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Set(elem) => {
                        self.emit_table_list(KEYS, span)?;
                        Ok(Some(ValueType::List(elem)))
                    }
                    ValueType::EmptySet => Ok(Some(ValueType::EmptyList)),
                    ValueType::List(_) | ValueType::EmptyList => Ok(Some(ty)),
                    _ => Err(unsupported(span, "a set builtin on a non-set")),
                }
            }
            // `Set#add(s, x)`: the same set when `x` is already in it.
            ("Set#add", 2) => {
                let mark = self.open_temp_roots();
                let declared = match self.present_expression(&arguments[0])? {
                    ValueType::Set(elem) => Some(elem),
                    ValueType::EmptySet => None,
                    _ => return Err(unsupported(span, "a set builtin on a non-set")),
                };
                let set = self.reserve_locals(8);
                self.store_slot(Reg::X0, set);
                self.emit_root_frame_slot(set);
                let value_ty = self.key_expression(&arguments[1])?;
                if value_ty == ValueType::Null {
                    self.close_temp_roots(mark);
                    return Ok(Some(declared.map_or(ValueType::EmptySet, ValueType::Set)));
                }
                if list_elem_of(value_ty).is_none() {
                    return Err(unsupported(
                        arguments[1].span(),
                        "a set element of this type",
                    ));
                }
                let Some(elem) = self.merge_key(declared, value_ty) else {
                    return Err(unsupported(span, "adding an element of another type"));
                };
                self.emit_set_add(set, elem_value_type(elem), Some(span), span)?;
                self.load_slot(Reg::X0, set);
                self.close_temp_roots(mark);
                Ok(Some(ValueType::Set(elem)))
            }
            // `Set#fromList(xs)`: the first occurrence of each element, in the
            // order they arrive.
            ("Set#fromList", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::List(elem) => {
                        let slots = self.reserve_locals(16);
                        self.store_slot(Reg::X0, slots + 8);
                        self.asm.mov_imm64(Reg::X0, 0);
                        self.store_slot(Reg::X0, slots);
                        self.call_table_function(
                            "klassicSetFill",
                            &[(slots, ValueType::Ptr), (slots + 8, ty)],
                            span,
                        )?;
                        Ok(Some(ValueType::Set(elem)))
                    }
                    ValueType::EmptyList | ValueType::EmptySet => Ok(Some(ValueType::EmptySet)),
                    ValueType::Set(_) => Ok(Some(ty)),
                    _ => Err(unsupported(span, "a set builtin on a non-collection")),
                }
            }
            // ---- numeric builtins ----
            // Doubles travel as their raw bits in a general register, so each
            // of these moves through d0 and back. `abs` is the only one that
            // also has an integer form.
            ("double", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Int => {
                        self.asm.scvtf_d_from_x(0, Reg::X0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    ValueType::Double => Ok(Some(ValueType::Double)),
                    _ => Err(unsupported(span, "double of this type")),
                }
            }
            ("round", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {}
                    ValueType::Int => return Ok(Some(ValueType::Int)),
                    _ => return Err(unsupported(span, "round of this type")),
                }
                self.emit_double_to_int(name);
                Ok(Some(ValueType::Int))
            }
            // Folded when the text is known while compiling, parsed at run
            // time when it is not.
            ("String#parseDouble", 1) => {
                if let Some(value) = self.literal_parsed_double(&arguments[0]) {
                    self.asm.mov_imm64(Reg::X0, value.to_bits());
                    return Ok(Some(ValueType::Double));
                }
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(arguments[0].span(), "parsing a non-string"));
                }
                let parsed = self.asm.new_label();
                let text = self.reserve_locals(8);
                self.store_slot(Reg::X0, text);
                self.emit_str_to_double();
                self.asm.cmp_imm(Reg::X1, 0);
                self.asm.branch(parsed, BranchKind::Conditional(Cond::Ne));
                self.load_slot(Reg::X0, text);
                self.emit_unread_text("a number", span)?;
                self.asm.bind(parsed);
                Ok(Some(ValueType::Double))
            }
            // Either way the bits are already where they belong, in x0.
            ("__doubleBits" | "__doubleFromBits", 1) => {
                match (name, self.expression(&arguments[0])?) {
                    ("__doubleBits", ValueType::Double) => Ok(Some(ValueType::Int)),
                    ("__doubleFromBits", ValueType::Int) => Ok(Some(ValueType::Double)),
                    _ => Err(unsupported(span, "the bits of this value")),
                }
            }
            ("sqrt", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fsqrt_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    // sqrt is Double-valued for an Int too.
                    ValueType::Int => {
                        self.asm.scvtf_d_from_x(0, Reg::X0);
                        self.asm.fsqrt_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    _ => Err(unsupported(span, "sqrt of this type")),
                }
            }
            // `int` drops the digits behind the point: `int(-4.7)` is -4,
            // `floor(-4.7)` is -5. All are Int-valued.
            ("floor" | "int" | "ceil" | "__float64ToInt64", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {}
                    // An integer is already the answer.
                    ValueType::Int => return Ok(Some(ValueType::Int)),
                    _ => return Err(unsupported(span, &format!("{name} of this type"))),
                }
                self.emit_double_to_int(name);
                Ok(Some(ValueType::Int))
            }
            ("abs", 1) => {
                let ty = self.present_expression(&arguments[0])?;
                match ty {
                    ValueType::Double => {
                        self.asm.fmov_d_from_x(0, Reg::X0);
                        self.asm.fabs_d(0, 0);
                        self.asm.fmov_x_from_d(Reg::X0, 0);
                        Ok(Some(ValueType::Double))
                    }
                    ValueType::Int => {
                        // negative ? 0 - value : value
                        let non_negative = self.asm.new_label();
                        self.asm.cmp_imm(Reg::X0, 0);
                        self.asm
                            .branch(non_negative, BranchKind::Conditional(Cond::Ge));
                        self.asm.mov_reg(Reg::X1, Reg::X0);
                        self.asm.mov_imm64(Reg::X0, 0);
                        self.asm.sub_reg(Reg::X0, Reg::X0, Reg::X1);
                        self.emit_int_range_check();
                        self.asm.bind(non_negative);
                        Ok(Some(ValueType::Int))
                    }
                    _ => Err(unsupported(span, "abs of this type")),
                }
            }
            ("__assert_failed", 2) => {
                let types = [
                    self.expression(&arguments[0])?,
                    self.expression(&arguments[1])?,
                ];
                if !types.iter().all(|ty| is_plain_text_type(*ty)) {
                    self.emit_late_error("assertResult failed");
                    return Ok(Some(ValueType::Never));
                }
                Ok(Some(self.emit_assert_failure(arguments, span)?))
            }
            ("__attempt", 1) => {
                self.emit_attempt(&arguments[0], span)?;
                Ok(Some(ValueType::Str))
            }
            ("__fail", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Str {
                    return Err(unsupported(span, "failing with a non-string"));
                }
                self.emit_fail(span);
                Ok(Some(ValueType::Never))
            }
            ("ToDo", 0) => {
                self.emit_late_error("not implemented yet");
                Ok(Some(ValueType::Never))
            }
            // `access(path, F_OK)`: the carry flag (Cond::Cc = success)
            // becomes the Bool result directly — the first user of the
            // M11 syscall-failure convention (issue #538).
            ("Dir#exists", 1) | ("FileOutput#exists", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.asm.mov_imm64(Reg::X1, 0); // F_OK
                self.emit_path_call(OsCall::Access, &[Reg::X0]);
                self.asm.cset_syscall_succeeded();
                Ok(Some(ValueType::Bool))
            }
            ("FileOutput#write", 2) | ("FileOutput#append", 2) => {
                if self.present_expression(&arguments[1])? != ValueType::Str {
                    return Err(unsupported(
                        span,
                        &format!("{name} with non-string content"),
                    ));
                }
                // The content waits as a root while the path is built, since
                // building one from a run-time string allocates.
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_write(name == "FileOutput#append");
                Ok(Some(ValueType::Unit))
            }
            // `writeLines(path, lines)` is the lines joined with newlines and
            // written -- no trailing one. Building that call rather than a second string
            // walker keeps the two spellings the same code.
            ("FileOutput#writeLines", 2) => {
                let joined = Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(Expr::Identifier {
                        name: "join".to_string(),
                        span,
                    }),
                    arguments: vec![
                        arguments[1].clone(),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                    span,
                };
                if self.expression(&joined)? != ValueType::Str {
                    return Err(unsupported(span, "writeLines of a non-string list"));
                }
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_write(false);
                Ok(Some(ValueType::Unit))
            }
            // `lines(path)` splits the file on newlines *without* a trailing
            // empty line. Built here as the same expression `std.string`'s
            // own `lines` is written as, over two hidden locals so the text and
            // the split are each computed once.
            ("FileInput#lines", 1) | ("FileInput#readLines", 1) => {
                let mark = self.open_temp_roots();
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_read_all();
                let text = self.declare_local("__file_lines_text", ValueType::Str);
                self.store_slot(Reg::X0, text);
                self.emit_root_frame_slot(text);
                let name_expr = |name: &str| Expr::Identifier {
                    name: name.to_string(),
                    span,
                };
                let call = |name: &str, args: Vec<Expr>| Expr::Call {
                    type_args: Default::default(),
                    callee: Box::new(Expr::Identifier {
                        name: name.to_string(),
                        span,
                    }),
                    arguments: args,
                    span,
                };
                let split = call(
                    "split",
                    vec![
                        name_expr("__file_lines_text"),
                        Expr::String {
                            value: "\n".to_string(),
                            span,
                        },
                    ],
                );
                let parts_ty = self.expression(&split)?;
                let parts = self.declare_local("__file_lines_parts", parts_ty);
                self.store_slot(Reg::X0, parts);
                self.emit_root_frame_slot(parts);
                let trimmed = Expr::If {
                    condition: Box::new(call(
                        "isEmptyString",
                        vec![call(
                            "klassicBuiltinLast",
                            vec![name_expr("__file_lines_parts")],
                        )],
                    )),
                    then_branch: Box::new(call(
                        "klassicBuiltinTake",
                        vec![
                            name_expr("__file_lines_parts"),
                            Expr::Binary {
                                op: BinaryOp::Subtract,
                                lhs: Box::new(call("size", vec![name_expr("__file_lines_parts")])),
                                rhs: Box::new(Expr::Int {
                                    value: 1,
                                    kind: klassic_syntax::IntLiteralKind::Int,
                                    span,
                                }),
                                span,
                            },
                        ],
                    )),
                    else_branch: Some(Box::new(name_expr("__file_lines_parts"))),
                    span,
                };
                let lines = self.expression(&trimmed)?;
                self.close_temp_roots(mark);
                Ok(Some(lines))
            }
            // `path FileInput#open { stream => ... }`: the
            // block gets the path itself and its value is the answer, so this
            // is the block inlined with its parameter bound to the path. There
            // is no descriptor to keep or close -- reading happens inside.
            ("FileInput#open", 2) => {
                let Some((params, body)) = self.lambda_argument(&arguments[1]) else {
                    return Err(unsupported(arguments[1].span(), "opening with this block"));
                };
                if params.len() != 1 {
                    return Err(unsupported(
                        arguments[1].span(),
                        "an open block taking other than one stream",
                    ));
                }
                let index = self.intern_lambda(params, body);
                let opened = self.emit_inline_lambda_call(index, &arguments[0..1], span)?;
                Ok(Some(opened))
            }
            ("FileInput#all", 1) | ("FileInput#readAll", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_read_all();
                Ok(Some(ValueType::Str))
            }
            ("FileOutput#delete", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_file_delete();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#mkdir", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_mkdir();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#delete", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_delete();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#isDirectory", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_stat_kind_is(FileKind::Directory);
                Ok(Some(ValueType::Bool))
            }
            ("Dir#isFile", 1) => {
                self.emit_path_cstring(&arguments[0])?;
                self.emit_dir_stat_kind_is(FileKind::Regular);
                Ok(Some(ValueType::Bool))
            }
            ("Dir#move", 2) => {
                self.emit_path_cstring(&arguments[0])?;
                // The source waits as a root: a run-time target path allocates,
                // and a collection would move the buffer it is parked in.
                // A root must address an object's payload, not an interior
                // byte, so the buffer's own address (payload - 8) is what
                // waits; a rodata path stays external.
                self.asm.sub_reg_imm(Reg::X0, Reg::X0, 8);
                self.push_rooted(Reg::X0);
                self.emit_path_cstring(&arguments[1])?;
                self.asm.mov_reg(Reg::X1, Reg::X0);
                self.pop_rooted(Reg::X0);
                self.asm.add_reg_imm(Reg::X0, Reg::X0, 8);
                self.emit_dir_move();
                Ok(Some(ValueType::Unit))
            }
            ("Dir#current", 0) => {
                self.emit_dir_current();
                Ok(Some(ValueType::Str))
            }
            ("Dir#home", 0) => {
                self.emit_environment_static_key(M::HOME_VARIABLE.as_bytes());
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                self.emit_late_error(format!(
                    "failed to get home dir: environment variable {} is not set",
                    M::HOME_VARIABLE
                ));
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                Ok(Some(ValueType::Str))
            }
            ("Dir#temp", 0) => {
                let Some(variable) = M::TEMPORARY_VARIABLE else {
                    self.emit_directory_name(NativeCall::TemporaryDirectory, "Dir#temp failed");
                    return Ok(Some(ValueType::Str));
                };
                self.emit_environment_static_key(variable.as_bytes());
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                let done = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                let fallback = self.asm.intern_rodata(b"/tmp");
                self.asm.load_rodata_address(Reg::X9, fallback);
                self.asm.mov_imm64(Reg::X2, 4);
                self.emit_heap_string_from_bytes();
                self.asm.branch(done, BranchKind::Unconditional);
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                self.asm.bind(done);
                Ok(Some(ValueType::Str))
            }
            ("Environment#exists", 1) => {
                self.emit_environment_key(&arguments[0])?;
                self.emit_environment_lookup();
                self.asm.cmp_imm(Reg::X0, 0);
                self.asm.cset(Reg::X0, Cond::Ne);
                Ok(Some(ValueType::Bool))
            }
            // `Environment#get(name)`: the variable's value, or a
            // run-time error when there is no such variable.
            ("Environment#get", 1) => {
                self.emit_environment_key(&arguments[0])?;
                self.emit_environment_lookup();
                let present = self.asm.new_label();
                self.asm
                    .branch(present, BranchKind::CompareNonZero(Reg::X0));
                self.emit_call_error("missing environment variable");
                self.asm.bind(present);
                self.emit_heap_string_from_cstring();
                Ok(Some(ValueType::Str))
            }
            ("Time#nowMillis", 0) => {
                self.emit_time_now_millis();
                Ok(Some(ValueType::Int))
            }
            ("Time#nanos", 0) => {
                self.emit_time_nanos();
                Ok(Some(ValueType::Int))
            }
            ("__zoneOffset", 1) => {
                if self.present_expression(&arguments[0])? != ValueType::Int {
                    return Err(unsupported(span, "the time zone of a non-number"));
                }
                self.asm.os_zone_offset();
                Ok(Some(ValueType::Int))
            }
            _ => Ok(None),
        }
    }

    /// Call a top-level annotated function: arguments are evaluated
    /// left to right onto the machine stack, then popped into the
    /// AAPCS64 argument registers right to left.
    /// The type of an expression, worked out *without* emitting code, for
    /// decisions that must happen before compiling anything -- currently
    /// choosing between same-named typeclass instance methods. Deliberately
    /// partial: `None` means "cannot tell cheaply", and every caller has a
    /// defined behaviour for that.
    fn static_type_of(&self, expr: &Expr) -> Option<ValueType> {
        match expr {
            Expr::Int { .. } => Some(ValueType::Int),
            Expr::Double { .. } => Some(ValueType::Double),
            Expr::Bool { .. } => Some(ValueType::Bool),
            Expr::String { .. } | Expr::StringInterpolation { .. } => Some(ValueType::Str),
            Expr::Identifier { name, .. } => self.lookup(name).map(|(_, ty)| ty),
            Expr::ListLiteral { elements, .. } => match elements.first() {
                None => Some(ValueType::EmptyList),
                Some(first) => {
                    let elem = self.static_type_of(first)?;
                    let known = |ty| ty != ValueType::EmptyList && ty != ValueType::Null;
                    let alike = elements
                        .iter()
                        .all(|element| self.static_type_of(element).is_none_or(|ty| ty == elem));
                    (known(elem) && alike || elements.len() == 1)
                        .then(|| list_elem_of(elem).map(ValueType::List))?
                }
            },
            Expr::SetLiteral { elements, .. } => match elements.split_first() {
                None => Some(ValueType::EmptySet),
                Some((first, others)) => {
                    let elem = self.static_type_of(first)?;
                    others
                        .iter()
                        .all(|other| self.static_type_of(other) == Some(elem))
                        .then(|| key_elem_of(elem).map(ValueType::Set))?
                }
            },
            Expr::RecordConstructor { name, .. } => self
                .records
                .places(name.as_str())
                .find(|place| self.records[*place].usable)
                .map(|index| ValueType::Record(index as u32)),
            // `p.x` on a record: the field's declared type, which is what
            // picks `show(p.x)`'s instance inside `instance Show<Point>`.
            Expr::FieldAccess { target, field, .. } => {
                let ValueType::Record(index) = self.static_type_of(target)? else {
                    return None;
                };
                self.records
                    .get(index as usize)?
                    .fields
                    .iter()
                    .find(|(name, _)| name == field)
                    .map(|(_, ty)| *ty)
            }
            Expr::Call { callee, .. } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                let mut matching = self.functions.with(name);
                let first = matching.next()?;
                // Only unambiguous when the name has exactly one definition.
                matching.next().is_none().then_some(first.1.ret)
            }
            _ => None,
        }
    }

    /// Build the text of a cons list as a heap string:
    /// `[1, 2, 3]` for a list, `%(1, 2)` for a set, `[]` when empty.
    ///
    /// Every step allocates -- each element's text, each concatenation -- so
    /// the input cursor and the string being built live in rooted slots and
    /// the loop re-reads them rather than holding them in registers.
    fn emit_list_to_str(
        &mut self,
        elem: ListElem,
        open: &str,
        close: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let mark = self.open_temp_roots();
        let cursor = self.reserve_locals(8);
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let texts = self.open_chain();
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        let elem_ty = elem_value_type(elem);
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.emit_value_to_str(elem_ty, "rendering", span)?;
        self.push_rooted(Reg::X0);
        self.emit_chain_append(texts);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.emit_joined_texts(texts, open, close, span)?;
        self.close_temp_roots(mark);
        Ok(())
    }

    /// x0 = `open`, the texts in the chain with commas between them, `close`.
    /// Joining them at the end takes time in proportion to their length.
    fn emit_joined_texts(
        &mut self,
        texts: ChainSlots,
        open: &str,
        close: &str,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let slots = self.reserve_locals(24);
        for (slot, text) in [(slots, open), (slots + 8, close)] {
            self.emit_interned_string(text);
            self.store_slot(Reg::X0, slot);
            self.emit_root_frame_slot(slot);
        }
        self.load_slot(Reg::X0, texts.first);
        self.store_slot(Reg::X0, slots + 16);
        self.call_table_function(
            "klassicTextOfParts",
            &[
                (slots, ValueType::Str),
                (slots + 16, ValueType::List(ListElem::Str)),
                (slots + 8, ValueType::Str),
            ],
            span,
        )
    }

    /// Append the text of a literal to the string builder in `acc`.
    fn emit_append_literal(&mut self, acc: u32, text: &str) {
        let offset = self.asm.intern_string_object(text);
        self.asm.load_rodata_address(Reg::X0, offset);
        self.emit_heap_string_copy();
        self.asm.mov_reg(Reg::X1, Reg::X0);
        self.load_slot(Reg::X0, acc);
        self.emit_str_concat();
        self.store_slot(Reg::X0, acc);
    }

    /// The text of the enum value in x0, such as `Some(3)` or `None`, which
    /// replaces it.
    fn emit_enum_to_str(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        if self.emit_own_text(ValueType::Enum(shape), span)? {
            return Ok(());
        }
        if self.printing_enums.contains(&shape) {
            return self.emit_text_by_call(ValueType::Enum(shape), span);
        }
        self.printing_enums.push(shape);
        let result = match self.array_element(ValueType::Enum(shape)) {
            Some(element) => self
                .emit_array_list(element, ValueType::Enum(shape), span)
                .and_then(|list| self.emit_value_to_str(list, "rendering", span)),
            None => self.emit_enum_to_str_variants(shape, span),
        };
        self.printing_enums.pop();
        result
    }

    fn emit_enum_to_str_variants(&mut self, shape: u32, span: Span) -> Result<(), Diagnostic> {
        let (enum_index, payloads) = self.enum_shapes[shape as usize].clone();
        let variants = self.generic_enums[enum_index].1.clone();
        let mark = self.open_temp_roots();
        let value = self.reserve_locals(16);
        let acc = value + 8;
        self.store_slot(Reg::X0, value);
        self.emit_root_frame_slot(value);
        // The builder starts empty, and is rooted before any branch so every
        // path through the switch below has pushed the same roots.
        let empty = self.asm.intern_string_object("");
        self.asm.load_rodata_address(Reg::X0, empty);
        self.emit_heap_string_copy();
        self.store_slot(Reg::X0, acc);
        self.emit_root_frame_slot(acc);
        let end = self.asm.new_label();
        for (tag, (variant, arity)) in variants.iter().enumerate() {
            if payloads[tag].contains(&ValueType::Never) {
                continue;
            }
            let next = self.asm.new_label();
            self.load_slot(Reg::X0, value);
            self.asm.ldr_imm(Reg::X0, Reg::X0, 0); // the tag
            self.asm.cmp_imm(Reg::X0, tag as u32);
            self.asm.branch(next, BranchKind::Conditional(Cond::Ne));
            self.emit_append_literal(acc, shown_variant(variant));
            if *arity > 0 {
                self.emit_append_literal(acc, "(");
                let fields = payloads[tag].clone();
                for (position, field_ty) in fields.iter().copied().take(*arity).enumerate() {
                    if position > 0 {
                        self.emit_append_literal(acc, ", ");
                    }
                    self.load_slot(Reg::X0, value);
                    self.emit_gc_load_ptr(Reg::X0, (position as u32 + 1) * 8);
                    if is_boxed_scalar(field_ty) {
                        self.emit_unbox_present(field_ty);
                    }
                    self.emit_value_to_str(field_ty, "rendering", span)?;
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.load_slot(Reg::X0, acc);
                    self.emit_str_concat();
                    self.store_slot(Reg::X0, acc);
                }
                self.emit_append_literal(acc, ")");
            }
            self.asm.branch(end, BranchKind::Unconditional);
            self.asm.bind(next);
        }
        self.asm.bind(end);
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        Ok(())
    }

    /// Leave the trimmed window of the string in x0 as `[x3, x2)` over the
    /// bytes at x1: `is_int` starts with `trim_number`, and everything after
    /// reads that window.
    fn emit_trim_window(&mut self) {
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // length
        self.asm.add_reg_imm(Reg::X1, Reg::X0, 8); // bytes
        self.asm.mov_imm64(Reg::X3, 0);
        let left_loop = self.asm.new_label();
        let left_done = self.asm.new_label();
        self.asm.bind(left_loop);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm
            .branch(left_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.emit_branch_unless_ascii_space(Reg::X4, left_done);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(left_loop, BranchKind::Unconditional);
        self.asm.bind(left_done);
        let right_loop = self.asm.new_label();
        let right_done = self.asm.new_label();
        self.asm.bind(right_loop);
        self.asm.cmp_reg(Reg::X2, Reg::X3);
        self.asm
            .branch(right_done, BranchKind::Conditional(Cond::Le));
        self.asm.sub_reg_imm(Reg::X5, Reg::X2, 1);
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X5);
        self.emit_branch_unless_ascii_space(Reg::X4, right_done);
        self.asm.mov_reg(Reg::X2, Reg::X5);
        self.asm.branch(right_loop, BranchKind::Unconditional);
        self.asm.bind(right_done);
    }

    /// Branch to `label` unless the byte in `reg` is ASCII whitespace.
    fn emit_branch_unless_ascii_space(&mut self, reg: Reg, label: Label) {
        let is_space = self.asm.new_label();
        for byte in [b' ', b'\t', b'\n', b'\r', 0x0b, 0x0c] {
            self.asm.cmp_imm(reg, u32::from(byte));
            self.asm.branch(is_space, BranchKind::Conditional(Cond::Eq));
        }
        self.asm.branch(label, BranchKind::Unconditional);
        self.asm.bind(is_space);
    }

    /// `String#isInt(s)` for a string only known at run time: what
    /// Rust's `parse()` accepts after trimming ASCII whitespace, range included. Only a number as
    /// long as the limits needs comparing, and it compares digits, so no
    /// 128-bit arithmetic is involved.
    fn emit_str_is_int(&mut self, positive_limit: &[u8], negative_limit: &[u8]) {
        let limit_digits = positive_limit.len() as u32;
        let positive = self.asm.intern_rodata(positive_limit);
        let negative = self.asm.intern_rodata(negative_limit);
        let no = self.asm.new_label();
        let yes = self.asm.new_label();
        let done = self.asm.new_label();
        self.emit_trim_window();
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        // An optional sign, remembered in x7.
        let signed = self.asm.new_label();
        let after_sign = self.asm.new_label();
        self.asm.mov_imm64(Reg::X7, 0);
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'+'));
        self.asm.branch(signed, BranchKind::Conditional(Cond::Eq));
        self.asm.cmp_imm(Reg::X4, u32::from(b'-'));
        self.asm
            .branch(after_sign, BranchKind::Conditional(Cond::Ne));
        self.asm.mov_imm64(Reg::X7, 1);
        self.asm.bind(signed);
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.bind(after_sign);
        self.asm.cmp_reg(Reg::X3, Reg::X2);
        self.asm.branch(no, BranchKind::Conditional(Cond::Ge));
        // Leading zeros do not count towards the range; keep the last digit.
        let zero_loop = self.asm.new_label();
        let zeros_done = self.asm.new_label();
        self.asm.bind(zero_loop);
        self.asm.sub_reg(Reg::X5, Reg::X2, Reg::X3);
        self.asm.cmp_imm(Reg::X5, 1);
        self.asm
            .branch(zeros_done, BranchKind::Conditional(Cond::Le));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm
            .branch(zeros_done, BranchKind::Conditional(Cond::Ne));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.branch(zero_loop, BranchKind::Unconditional);
        self.asm.bind(zeros_done);
        // Every remaining byte has to be a digit.
        let digit_loop = self.asm.new_label();
        let digits_done = self.asm.new_label();
        self.asm.mov_reg(Reg::X5, Reg::X3);
        self.asm.bind(digit_loop);
        self.asm.cmp_reg(Reg::X5, Reg::X2);
        self.asm
            .branch(digits_done, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X5);
        self.asm.cmp_imm(Reg::X4, u32::from(b'0'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Lt));
        self.asm.cmp_imm(Reg::X4, u32::from(b'9'));
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(digit_loop, BranchKind::Unconditional);
        self.asm.bind(digits_done);
        self.asm.sub_reg(Reg::X5, Reg::X2, Reg::X3);
        self.asm.cmp_imm(Reg::X5, limit_digits);
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.branch(yes, BranchKind::Conditional(Cond::Lt));
        let use_negative = self.asm.new_label();
        let limit_ready = self.asm.new_label();
        self.asm.cmp_imm(Reg::X7, 0);
        self.asm
            .branch(use_negative, BranchKind::Conditional(Cond::Ne));
        self.asm.load_rodata_address(Reg::X6, positive);
        self.asm.branch(limit_ready, BranchKind::Unconditional);
        self.asm.bind(use_negative);
        self.asm.load_rodata_address(Reg::X6, negative);
        self.asm.bind(limit_ready);
        let compare_loop = self.asm.new_label();
        self.asm.mov_imm64(Reg::X5, 0);
        self.asm.bind(compare_loop);
        self.asm.cmp_imm(Reg::X5, limit_digits);
        self.asm.branch(yes, BranchKind::Conditional(Cond::Ge));
        self.asm.ldrb_reg_offset(Reg::X4, Reg::X1, Reg::X3);
        self.asm.ldrb_reg_offset(Reg::X8, Reg::X6, Reg::X5);
        self.asm.cmp_reg(Reg::X4, Reg::X8);
        self.asm.branch(yes, BranchKind::Conditional(Cond::Lt));
        self.asm.branch(no, BranchKind::Conditional(Cond::Gt));
        self.asm.add_reg_imm(Reg::X3, Reg::X3, 1);
        self.asm.add_reg_imm(Reg::X5, Reg::X5, 1);
        self.asm.branch(compare_loop, BranchKind::Unconditional);
        self.asm.bind(yes);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(no);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
    }

    /// Parse the string in x0 as `String#parseDouble` does: the bits in x0,
    /// and in x1 whether it was a number at all. The scratch buffer lives on
    /// the machine stack. Clobbers x2 and x4-x10.
    fn emit_str_to_double(&mut self) {
        let entry = match self.double_parse {
            Some(entry) => entry,
            None => {
                let entry = self.asm.new_label();
                self.double_parse = Some(entry);
                entry
            }
        };
        // In two steps: the immediate has 12 bits.
        const SCRATCH: u32 = (crate::double_parse::SCRATCH_BYTES as u32).next_multiple_of(16);
        const FIRST: u32 = 4080;
        self.asm.sub_sp_imm(FIRST);
        self.asm.sub_sp_imm(SCRATCH - FIRST);
        self.asm.ldr_imm(Reg::X2, Reg::X0, 0); // V2 = length
        self.asm.add_reg_imm(Reg::X5, Reg::X0, 8); // V7 = bytes
        self.asm.add_reg_sp_imm(Reg::X4, 0); // V6 = scratch
        self.asm.shared().call_label(entry);
        self.asm.add_sp_imm(SCRATCH - FIRST);
        self.asm.add_sp_imm(FIRST);
    }

    /// Content equality for two cons chains: x0 and x1 are the heads, x0
    /// becomes the Bool.
    ///
    /// Walks both at once -- equal length, equal elements, in order. The
    /// element comparison is by type: a boxed scalar is unboxed and compared
    /// by value, a string by its bytes. Nothing here allocates, so no rooting
    /// is needed, but the string comparison clobbers x0-x7, so both cursors
    /// live on the machine stack across it.
    fn emit_list_eq(&mut self, elem: ListElem, span: Span) -> Result<(), Diagnostic> {
        let elem_ty = elem_value_type(elem);
        if matches!(elem_ty, ValueType::Closure(_)) {
            // No two functions are equal, so only two empty lists are.
            let some = self.asm.new_label();
            self.asm.branch(some, BranchKind::CompareNonZero(Reg::X0));
            self.asm.mov_reg(Reg::X0, Reg::X1);
            self.asm.bind(some);
            self.asm.cmp_imm(Reg::X0, 0);
            self.asm.cset(Reg::X0, Cond::Eq);
            return Ok(());
        }
        let loop_start = self.asm.new_label();
        let equal = self.asm.new_label();
        let different = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        // Either chain ending decides it: both nil is equal, one nil is not.
        let lhs_more = self.asm.new_label();
        self.asm
            .branch(lhs_more, BranchKind::CompareNonZero(Reg::X0));
        self.asm.branch(equal, BranchKind::CompareZero(Reg::X1));
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(lhs_more);
        self.asm.branch(different, BranchKind::CompareZero(Reg::X1));

        // Park both cursors: the element reads and the string comparison
        // below clobber the registers holding them.
        self.asm.push(Reg::X0); // lhs cursor, one slot above the rhs
        self.asm.push(Reg::X1); // rhs cursor, at [sp]
        self.asm.add_reg_sp_imm(Reg::X3, M::PUSH_STRIDE);
        self.asm.ldr_imm(Reg::X0, Reg::X3, 0);
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.asm.mov_reg(Reg::X2, Reg::X0); // the left element
        self.asm.add_reg_sp_imm(Reg::X3, 0);
        self.asm.ldr_imm(Reg::X0, Reg::X3, 0);
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.asm.mov_reg(Reg::X1, Reg::X0); // the right element
        self.asm.mov_reg(Reg::X0, Reg::X2);
        self.emit_values_same(elem_ty, span)?;
        // Take the cursors back on both paths, so the stack stays balanced.
        let same = self.asm.new_label();
        self.asm.branch(same, BranchKind::CompareNonZero(Reg::X0));
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);
        self.asm.branch(different, BranchKind::Unconditional);
        self.asm.bind(same);
        self.asm.pop(Reg::X1);
        self.asm.pop(Reg::X0);

        // Advance both cursors. The barrier preserves x1-x7, so the right
        // cursor survives the left read.
        self.asm.push(Reg::X1);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.asm.mov_reg(Reg::X2, Reg::X0); // the left next
        self.asm.pop(Reg::X1);
        self.asm.push(Reg::X2);
        self.emit_gc_load_ptr(Reg::X1, 8);
        self.asm.mov_reg(Reg::X1, Reg::X0); // the right next
        self.asm.pop(Reg::X0);
        self.asm.branch(loop_start, BranchKind::Unconditional);

        self.asm.bind(equal);
        self.asm.mov_imm64(Reg::X0, 1);
        self.asm.branch(done, BranchKind::Unconditional);
        self.asm.bind(different);
        self.asm.mov_imm64(Reg::X0, 0);
        self.asm.bind(done);
        Ok(())
    }

    /// `map(list)(f)`: a fresh list of `f` applied to each element.
    ///
    /// The lambda's body is compiled *once*, inside the loop, with its
    /// parameter bound to the current element -- so this is a real runtime
    /// map rather than an unrolling, and it works for a list of any length
    /// including one whose length is not known until run time.
    fn emit_list_map(
        &mut self,
        list: &Expr,
        param: &str,
        body: &Expr,
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let _ = span;
        self.emit_list_from(list, param, |emitter, _, _, chain| {
            let mapped = emitter.expression(body)?;
            let Some(mapped_elem) = list_elem_of(mapped) else {
                return Err(unsupported(body.span(), "a mapped element of this type"));
            };
            let part = emitter.push_part(mapped);
            emitter.emit_chain_append_part(chain, part);
            Ok(mapped_elem)
        })
    }

    /// `__filtered(list)(p)`: a fresh list of the elements for which `body`
    /// holds.
    fn emit_list_filter(
        &mut self,
        list: &Expr,
        param: &str,
        body: &Expr,
    ) -> Result<ValueType, Diagnostic> {
        self.emit_list_from(list, param, |emitter, elem, slot, chain| {
            let without = emitter.asm.new_label();
            emitter.emit_branch_unless(body, without)?;
            emitter.load_slot(Reg::X0, slot);
            let part = emitter.push_part(elem_value_type(elem));
            emitter.emit_chain_append_part(chain, part);
            emitter.asm.bind(without);
            Ok(elem)
        })
    }

    /// A fresh list made by code that `each` emits once: it runs for every
    /// element of `list`, which is then in the slot it is given and bound to
    /// `param`, and may append to the chain. It answers what the elements of
    /// the new list are.
    fn emit_list_from(
        &mut self,
        list: &Expr,
        param: &str,
        each: impl FnOnce(&mut Self, ListElem, u32, ChainSlots) -> Result<ListElem, Diagnostic>,
    ) -> Result<ValueType, Diagnostic> {
        let mark = self.open_temp_roots();
        let list_ty = self.present_expression(list)?;
        let elem = match list_ty {
            ValueType::List(elem) => elem,
            // An empty list gives an empty one, whatever the function is.
            ValueType::EmptyList => {
                self.close_temp_roots(mark);
                return Ok(ValueType::EmptyList);
            }
            _ => return Err(unsupported(list.span(), "mapping over this value")),
        };
        // Three frame slots: the input cursor, the accumulated output and the
        // element the lambda parameter names. The first two hold heap
        // references across the allocations the body and the cons perform, so
        // both are rooted; the parameter slot is rooted only when its type is
        // a reference.
        let cursor = self.reserve_locals(16);
        let param_slot = cursor + 8;
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let chain = self.open_chain();

        let elem_ty = elem_value_type(elem);
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.emit_gen_mutator_poll();
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        // element = [cursor + 0], unboxed when it is a scalar
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.store_slot(Reg::X0, param_slot);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.bind_slot(param, elem_ty, param_slot);
        if is_heap_pointer(elem_ty) {
            self.emit_root_frame_slot(param_slot);
        }
        self.loops += 1;
        let made = each(self, elem, param_slot, chain)?;
        self.loops -= 1;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // cursor = [cursor + 8]
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);

        self.load_slot(Reg::X0, chain.first);
        self.close_temp_roots(mark);
        Ok(ValueType::List(made))
    }

    /// The type of an expression under an overlay of extra bindings, worked
    /// out without emitting code. This is how a generic def's *return* type
    /// is found: bind its parameters to the argument types from the call
    /// site, then read the body's type. `None` means "cannot tell cheaply",
    /// and callers treat that as unsupported rather than guessing.
    ///
    /// The overlay grows as a block's `val`s are walked, so a body that
    /// computes through locals -- the usual shape -- is covered. A recursive
    /// call reads as `None`, which an `if` merges away as long as the other
    /// branch is concrete; that is exactly what makes `def fact(n) = if (n <
    /// 2) 1 else n * fact(n - 1)` work.
    fn static_type_under(
        &mut self,
        expr: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        // Inferring through a call means inferring that callee's body too, so
        // a bound keeps a recursive or mutually recursive chain finite. The
        // `if` merge below is what still gets a useful answer out of a
        // recursive function: the branch that bottoms out types, and the one
        // that recurses contributes nothing.
        if depth > 40 {
            return None;
        }
        match expr {
            Expr::Identifier { name, .. } => locals
                .iter()
                .rev()
                .find(|(n, _)| n == name)
                .map(|(_, ty)| *ty)
                .or_else(|| {
                    if self.lookup_lambda(name).is_some() {
                        return None;
                    }
                    self.lookup(name).map(|(_, ty)| ty)
                })
                .or_else(|| {
                    if let Some((enum_index, tag, arity)) = self.enum_variant(name) {
                        if arity != 0 {
                            return None;
                        }
                        let shape = if self.enum_is_generic[enum_index] {
                            // `None` alone: a shape that carries nothing yet.
                            self.intern_enum_shape(enum_index, tag, Vec::new())
                        } else {
                            self.canonical_enum_shape(enum_index, expr.span())?
                        };
                        return Some(ValueType::Enum(shape));
                    }
                    self.function_value_type(expr, locals, depth)
                }),
            Expr::Lambda { .. } => self.function_value_type(expr, locals, depth),
            // Typed the way the emitter types it, so an `if` with a `null`
            // branch predicts the nullable join rather than the other branch.
            Expr::Null { .. } => Some(ValueType::Null),
            Expr::Unit { .. }
            | Expr::Assign { .. }
            | Expr::While { .. }
            | Expr::Foreach { .. }
            | Expr::If {
                else_branch: None, ..
            }
            | Expr::VarDecl { .. }
            | Expr::DefDecl { .. } => Some(ValueType::Unit),
            Expr::ExitTarget {
                kind: ExitKind::Return,
                body,
                ..
            } => self.returned_type(body, locals, depth),
            Expr::ExitTarget { .. } => Some(ValueType::Unit),
            Expr::Exit { .. } => Some(ValueType::Never),
            Expr::Cleanup { body, .. } => self.static_type_under(body, locals, depth + 1),
            // `#Name(a, b)`. A generic record's fields take their types from
            // the arguments, which is the same rule compiling one uses -- so
            // predicting one interns the shape compilation would intern, and
            // both agree on the index.
            Expr::RecordConstructor {
                name, arguments, ..
            } => {
                if let Some(index) = self
                    .records
                    .places(name.as_str())
                    .find(|place| self.records[*place].usable)
                    .filter(|_| {
                        !self
                            .generic_records
                            .with(name.as_str())
                            .any(|record| record.fields.len() == arguments.len())
                    })
                {
                    return Some(ValueType::Record(index as u32));
                }
                let declared = self
                    .generic_records
                    .with(name.as_str())
                    .find(|record| record.fields.len() == arguments.len())
                    .cloned()?;
                let mut typed = Vec::with_capacity(arguments.len());
                for (argument, (field, annotation)) in arguments.iter().zip(&declared.fields) {
                    let ty = self.static_type_under(argument, locals, depth + 1)?;
                    let ty = kept_in_field(ty, annotation);
                    if ty == ValueType::Unit || ty == ValueType::Never {
                        return None;
                    }
                    typed.push((field.clone(), ty));
                }
                let index = self.constructed_record(name, typed, expr.span());
                Some(ValueType::Record(index))
            }
            // Collection literals over locals: the whole-program inference
            // cannot see these bindings, so the element type is inferred here.
            // `unit(x) = [x]` in a Monad instance is exactly this shape.
            Expr::ListLiteral { elements, .. } => {
                let mut list = ValueType::EmptyList;
                for element in elements {
                    let ty = self.static_type_under(element, locals, depth + 1)?;
                    if ty == ValueType::Never {
                        continue;
                    }
                    let elem = list_elem_of(ty)?;
                    list = self.merge_types(list, ValueType::List(elem))?;
                }
                Some(list)
            }
            Expr::SetLiteral { elements, .. } => {
                let mut set = None;
                for element in elements {
                    let ty = self.static_type_under(element, locals, depth + 1)?;
                    if ty == ValueType::Null {
                        continue;
                    }
                    set = Some(self.merge_key(set, without_null(ty))?);
                }
                Some(set.map_or(ValueType::EmptySet, ValueType::Set))
            }
            Expr::MapLiteral { entries, .. } => {
                let mut map = ValueType::EmptyMap;
                for (key, value) in entries {
                    let key = self.static_type_under(key, locals, depth + 1)?;
                    if key == ValueType::Null {
                        continue;
                    }
                    let key = key_elem_of(key)?;
                    let value = list_elem_of(self.static_type_under(value, locals, depth + 1)?)?;
                    map = self.merge_types(map, ValueType::Map(key, value))?;
                }
                Some(map)
            }
            Expr::Block { expressions, .. } => {
                let mark = locals.len();
                let (last, init) = expressions.split_last()?;
                for (position, expression) in init.iter().enumerate() {
                    if self.never_passes(expression, locals, depth) {
                        locals.truncate(mark);
                        return Some(ValueType::Never);
                    }
                    if let Expr::VarDecl {
                        name,
                        value,
                        mutable,
                        annotation,
                        ..
                    } = expression
                        && let Some(mut ty) = self.static_type_under(value, locals, depth + 1)
                    {
                        if let Some(annotation) = annotation
                            && (*mutable || self.array_element(ty).is_some())
                        {
                            ty = self.declared_mutable_type(annotation, ty);
                        }
                        if *mutable {
                            let mut assigned = Vec::new();
                            collect_block_assignments(
                                &expressions[position + 1..],
                                name,
                                &mut Vec::new(),
                                &mut assigned,
                            );
                            ty = self.settled_type(name, ty, &assigned, locals, depth + 1);
                        }
                        locals.push((name.clone(), ty));
                    }
                }
                let ty = self.static_type_under(last, locals, depth + 1);
                locals.truncate(mark);
                ty
            }
            // A match answers with its arms merged, with each arm's bindings
            // taken from the scrutinee's shape. This is what types the option
            // helpers, whose bodies are nothing but a match.
            Expr::Match {
                scrutinee, arms, ..
            } => {
                let scrutinee_ty = self.static_type_under(scrutinee, locals, depth + 1)?;
                let null = null_arm(arms);
                let mut result: Option<ValueType> = None;
                for (at, arm) in arms_to_try(arms, scrutinee_ty).iter().enumerate() {
                    let scrutinee_ty = match null {
                        Some(null) if at > null => without_null(scrutinee_ty),
                        _ => scrutinee_ty,
                    };
                    let mark = locals.len();
                    // Patterns nest, so the bindings are collected the way the
                    // emitter collects them; an arm the shape says cannot be
                    // taken contributes nothing, exactly as there.
                    if !self.bind_pattern_types(scrutinee_ty, &arm.pattern, locals) {
                        locals.truncate(mark);
                        continue;
                    }
                    let arm_ty = self.static_type_under(&arm.body, locals, depth + 1);
                    locals.truncate(mark);
                    // An arm whose type is unknown does not veto the arms that
                    // are known, the same way an `if`'s unknown branch does
                    // not. `case None => None` says nothing about the payload
                    // -- the empty case carries none -- so vetoing on it left
                    // every `Option`-returning helper untypeable.
                    let Some(arm_ty) = arm_ty else {
                        continue;
                    };
                    result = Some(match result {
                        None => arm_ty,
                        // Two arms this backend cannot reconcile is a real
                        // disagreement, not a missing answer, so the `?`
                        // abandons the whole match rather than skipping one.
                        Some(previous) => self.merge_types(previous, arm_ty)?,
                    });
                }
                result
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                match (self.static_condition(condition, locals, depth), else_branch) {
                    (Some(true), _) => {
                        return self.static_type_under(then_branch, locals, depth + 1);
                    }
                    (Some(false), Some(branch)) => {
                        return self.static_type_under(branch, locals, depth + 1);
                    }
                    _ => {}
                }
                let then_ty = self.static_type_under(then_branch, locals, depth + 1);
                let else_ty = else_branch
                    .as_ref()
                    .and_then(|branch| self.static_type_under(branch, locals, depth + 1));
                match (then_ty, else_ty) {
                    // Merged, so `if (done) [] else cons(x)(rest)` is a list
                    // of x rather than the empty list the first branch shows.
                    (Some(then_ty), Some(else_ty)) => self.merge_types(then_ty, else_ty),
                    // A branch whose type is unknown -- the recursive one --
                    // does not veto the branch that is known.
                    (known, None) | (None, known) => known,
                }
            }
            Expr::Unary { op, expr, .. } => match op {
                UnaryOp::Not => Some(ValueType::Bool),
                UnaryOp::Present => self
                    .static_type_under(expr, locals, depth + 1)
                    .map(without_null),
                _ => self.static_type_under(expr, locals, depth + 1),
            },
            Expr::Binary { lhs, op, rhs, .. } => match op {
                BinaryOp::Equal
                | BinaryOp::NotEqual
                | BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
                | BinaryOp::LogicalAnd
                | BinaryOp::LogicalOr => Some(ValueType::Bool),
                // Arithmetic keeps the operand type; appending to a string
                // yields a string whatever the right side was.
                _ => {
                    let lhs_ty = self.static_type_under(lhs, locals, depth + 1);
                    match lhs_ty.map(without_null) {
                        Some(ty @ (ValueType::Str | ValueType::Double)) => Some(ty),
                        Some(ty @ (ValueType::List(_) | ValueType::EmptyList)) => {
                            let rhs_ty = self.static_type_under(rhs, locals, depth + 1)?;
                            match without_null(rhs_ty) {
                                ValueType::Str => Some(ValueType::Str),
                                other => self.merge_types(ty, other),
                            }
                        }
                        // The other side decides whether it is text, or an Int
                        // stands for a Double.
                        lhs_ty => match self
                            .static_type_under(rhs, locals, depth + 1)
                            .map(without_null)
                        {
                            Some(ty @ (ValueType::Str | ValueType::Double)) => Some(ty),
                            rhs_ty => lhs_ty.or(rhs_ty),
                        },
                    }
                }
            },
            // A structural record literal: its fields' types, interned the
            // way compiling it would, so a def that returns
            // `[record { key: k; items: [x] }]` has a result type.
            Expr::RecordLiteral { fields, .. } => {
                let mut typed = Vec::with_capacity(fields.len());
                for (field_name, value) in fields {
                    let ty = self.static_type_under(value, locals, depth + 1)?;
                    if matches!(ty, ValueType::Unit | ValueType::Never) {
                        return None;
                    }
                    typed.push((field_name.clone(), ty));
                }
                Some(ValueType::Record(self.intern_structural_record(typed)))
            }
            Expr::FieldAccess { target, field, .. } => {
                let target_ty = self.static_type_under(target, locals, depth + 1)?;
                if let Some(read) = self.tuple_part(target, field, Some(target_ty)) {
                    return self.static_type_under(&read, locals, depth + 1);
                }
                let index = match without_null(target_ty) {
                    ValueType::Record(index) => index,
                    ValueType::Never => return Some(ValueType::Never),
                    _ => return None,
                };
                let info = self.records.get(index as usize)?;
                info.fields
                    .iter()
                    .find(|(name, _)| name == field)
                    .map(|(_, ty)| *ty)
            }
            Expr::Call { .. } if let Some((_, body, _)) = inlined_call(expr) => {
                self.static_type_under(body, locals, depth + 1)
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                if let Expr::Call { callee: inner, .. } = callee.as_ref()
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "assertResult")
                {
                    return Some(ValueType::Unit);
                }
                if let Some(applied) = self.dictionary_call(callee, arguments, locals) {
                    return self.static_type_under(&applied, locals, depth + 1);
                }
                if let Some(ty) = self.type_of_call_chain(expr, locals, depth) {
                    return Some(ty);
                }
                if let Some(builtin) = self.builtin_behind_instance(expr, locals, depth) {
                    return self.static_type_under(&builtin, locals, depth + 1);
                }
                if let Some(resolved) = self.resolve_curried_builtin(expr) {
                    return self.static_type_under(&resolved, locals, depth + 1);
                }
                if let Some(ty) = self.closure_primitive_type(expr) {
                    return Some(ty);
                }
                if let Some(curried) = curried_cons(callee, arguments, expr.span()) {
                    return self.static_type_under(&curried, locals, depth + 1);
                }
                if matches!(
                    callee.as_ref(),
                    Expr::Identifier { .. } | Expr::FieldAccess { .. }
                ) && let Some(applied) = self.closure_call(callee, arguments, locals, depth)
                {
                    return self.static_type_under(&applied, locals, depth + 1);
                }
                // Curried `foldLeft(list)(init)(f)` has the accumulator's type,
                // which is the initial value's -- this is what types the
                // prelude's fold-based helpers.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: with_initial,
                        arguments: initial_args,
                        ..
                    } = callee.as_ref()
                    && initial_args.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = with_initial.as_ref()
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "foldLeft")
                {
                    let initial_ty = self.static_type_under(&initial_args[0], locals, depth + 1)?;
                    // ...but the body can widen it, exactly as the emitter's
                    // own fold does: starting from `[]` and appending lists
                    // ends up a list. Take the same fixpoint here so a
                    // fold-based function's return type is the settled one.
                    if let Some((params, body)) =
                        self.function_argument(&arguments[0], locals, depth)
                        && params.len() == 2
                        && list_args.len() == 1
                        && let Some(ValueType::List(elem)) =
                            self.static_type_under(&list_args[0], locals, depth + 1)
                    {
                        let elem_ty = elem_value_type(elem);
                        let mut acc_ty = initial_ty;
                        for _ in 0..3 {
                            locals.push((params[0].clone(), acc_ty));
                            locals.push((params[1].clone(), elem_ty));
                            let folded = self.static_type_under(&body, locals, depth + 1);
                            locals.pop();
                            locals.pop();
                            let Some(merged) = folded.and_then(|f| self.merge_types(acc_ty, f))
                            else {
                                break;
                            };
                            if merged == acc_ty {
                                break;
                            }
                            acc_ty = merged;
                        }
                        return Some(acc_ty);
                    }
                    return Some(initial_ty);
                }
                // Curried `cons(head)(tail)` builds a list of the head's type.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: head_args,
                        ..
                    } = callee.as_ref()
                    && head_args.len() == 1
                    && matches!(inner.as_ref(), Expr::Identifier { name, .. } if name == "cons")
                {
                    let head_ty = self.static_type_under(&head_args[0], locals, depth + 1)?;
                    let list = ValueType::List(list_elem_of(head_ty)?);
                    return self
                        .static_type_under(&arguments[0], locals, depth + 1)
                        .and_then(|tail| self.merge_types(tail, list))
                        .or(Some(list));
                }
                // Curried `map(list)(f)`, the spelling `xs.map(f)` also
                // becomes: a list of whatever the lambda produces.
                if arguments.len() == 1
                    && let Expr::Call {
                        callee: inner,
                        arguments: list_args,
                        ..
                    } = callee.as_ref()
                    && list_args.len() == 1
                    && let Expr::Identifier { name, .. } = inner.as_ref()
                    && matches!(name.as_str(), "map" | "__mapped" | "__filtered")
                {
                    if name == "__filtered" {
                        return self.static_type_under(&list_args[0], locals, depth + 1);
                    }
                    return self.mapped_list_type(&list_args[0], &arguments[0], locals, depth);
                }
                // A curried call `f(a)(b)(c)`: the emitter compiles it as one
                // call to a flattened function, so predict that -- which is
                // what types such a function's *recursion*, and so what its
                // result widens to.
                if let Expr::Call { .. } = callee.as_ref() {
                    let mut spine: Vec<&[Expr]> = vec![arguments];
                    let mut head = callee.as_ref();
                    while let Expr::Call {
                        callee, arguments, ..
                    } = head
                    {
                        spine.push(arguments);
                        head = callee;
                    }
                    spine.reverse();
                    if let Expr::Identifier { name, .. } = head {
                        let flattened: Vec<Expr> = spine
                            .iter()
                            .flat_map(|group| group.iter().cloned())
                            .collect();
                        let curried = format!("{name}#curried{}", flattened.len());
                        if let Some(generic) =
                            self.generic_functions.places(&curried).rev().find(|place| {
                                self.generic_functions[*place].params.len() == flattened.len()
                            })
                        {
                            let (params, body) = {
                                let generic = &self.generic_functions[generic];
                                (generic.params.clone(), generic.body.clone())
                            };
                            let mark = locals.len();
                            self.push_binding_scopes();
                            for (param, argument) in params.iter().zip(flattened.iter()) {
                                // A function argument is bound as one; anything
                                // else contributes its type.
                                if let Some((lambda_params, lambda_body)) =
                                    self.lambda_argument(argument)
                                {
                                    let lambda = self.intern_lambda(lambda_params, lambda_body);
                                    self.bind_scoped_lambda(param, lambda);
                                    continue;
                                }
                                if let Some(ty) =
                                    self.static_type_under(argument, locals, depth + 1)
                                {
                                    locals.push((param.clone(), ty));
                                }
                            }
                            let predicted = self.static_type_under(&body, locals, depth + 1);
                            self.pop_binding_scopes();
                            locals.truncate(mark);
                            return predicted;
                        }
                    }
                }
                // Method-style `target.m(args)`: the emitter dispatches it as
                // `m(target, args)`, so predict that call instead. This is what
                // types an instance method whose body is `xs.map(f)`.
                if let Expr::FieldAccess {
                    target,
                    field,
                    span: access,
                } = callee.as_ref()
                {
                    let mut all = Vec::with_capacity(arguments.len() + 1);
                    all.push((**target).clone());
                    all.extend(arguments.iter().cloned());
                    let receiver = self.static_type_under(target, locals, depth + 1);
                    if receiver == Some(ValueType::Never) {
                        return receiver;
                    }
                    let method =
                        receiver.and_then(|ty| self.extension_method_for(ty, field, all.len()));
                    if let (None, "foldLeft", [initial, folder]) =
                        (&method, field.as_str(), arguments.as_slice())
                    {
                        let mut fold = crate::en_ident(field, *access);
                        for argument in [target.as_ref(), initial, folder] {
                            fold = Expr::Call {
                                type_args: Default::default(),
                                callee: Box::new(fold),
                                arguments: vec![argument.clone()],
                                span: *access,
                            };
                        }
                        return self.static_type_under(&fold, locals, depth + 1);
                    }
                    let dispatched = Expr::Call {
                        type_args: Default::default(),
                        callee: Box::new(Expr::Identifier {
                            name: method.unwrap_or_else(|| field.clone()),
                            span: *access,
                        }),
                        arguments: all,
                        span: *access,
                    };
                    return self.static_type_under(&dispatched, locals, depth + 1);
                }
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    let applied = self.closure_call(callee, arguments, locals, depth)?;
                    return self.static_type_under(&applied, locals, depth + 1);
                };
                // A name bound to a lambda: its result is the lambda body's,
                // with the lambda's parameters bound to these arguments. This
                // is what types a higher-order def like
                // `def applyTwice(f, x) = f(f(x))`.
                if let Some(lambda) = self.lookup_lambda(name) {
                    let (lambda_params, lambda_body) = self.lambdas[lambda].clone();
                    if lambda_params.len() != arguments.len() {
                        return None;
                    }
                    let mut lambda_locals = carried_locals(locals);
                    for (param, argument) in lambda_params.iter().zip(arguments.iter()) {
                        let ty = self.static_type_under(argument, locals, depth + 1)?;
                        lambda_locals.push((param.clone(), ty));
                    }
                    // Compiled in another function's frame, it reads what that
                    // function was passed along with it.
                    self.push_binding_scopes();
                    self.install_captured_env(lambda);
                    let predicted =
                        self.static_type_under(&lambda_body, &mut lambda_locals, depth + 1);
                    self.pop_binding_scopes();
                    return predicted;
                }
                // A builtin's result, for the handful whose type the inference
                // path actually meets. Anything else falls through to the
                // function table.
                let first_type = arguments
                    .first()
                    .and_then(|argument| self.static_type_under(argument, locals, depth + 1))
                    .map(without_null);
                // The prelude's short spellings resolve the same way here as
                // they do when the call is emitted; predicting a type for
                // `Environment#get` and not for `getEnv` would refuse a body
                // the emitter can compile.
                let name = Self::canonical_builtin_name(name);
                if name.starts_with("Array#") {
                    return self.array_builtin_type(name, arguments, callee.span(), locals, depth);
                }
                match name {
                    // head/tail matter more than they look: they are how the
                    // prelude's recursive list functions are written, so
                    // without them a body like `cons(head(xs))(rest)` cannot
                    // be typed and the whole inference collapses to the empty
                    // list its base case shows.
                    //
                    // `under_scope` also writes it for what a `foreach` walks,
                    // which can be anything else that has elements.
                    "head" => {
                        let argument = arguments.first()?;
                        let walked =
                            without_null(self.static_type_under(argument, locals, depth + 1)?);
                        return match walked {
                            ValueType::EmptyList | ValueType::EmptySet | ValueType::EmptyMap => {
                                Some(ValueType::Never)
                            }
                            ValueType::List(elem) | ValueType::Set(elem) => {
                                Some(elem_value_type(elem))
                            }
                            ValueType::Str => Some(ValueType::Str),
                            ValueType::Map(..) => {
                                let pairs = crate::en_call(
                                    "klassicBuiltinPairs",
                                    vec![argument.clone()],
                                    argument.span(),
                                );
                                match self.static_type_under(&pairs, locals, depth + 1)? {
                                    ValueType::List(pair) => Some(elem_value_type(pair)),
                                    _ => None,
                                }
                            }
                            other => self.array_element(other),
                        };
                    }
                    "tail" => {
                        return arguments
                            .first()
                            .and_then(|argument| {
                                self.static_type_under(argument, locals, depth + 1)
                            })
                            .map(without_null)
                            .filter(|ty| matches!(ty, ValueType::List(_) | ValueType::EmptyList));
                    }
                    "println"
                    | "print"
                    | "assert"
                    | "printlnError"
                    | "printError"
                    | "sleep"
                    | "thread"
                    | "Random#seed"
                    | "FileOutput#write"
                    | "FileOutput#append"
                    | "FileOutput#writeLines"
                    | "FileOutput#delete"
                    | "Dir#mkdir"
                    | "Dir#mkdirs"
                    | "Dir#delete"
                    | "Dir#move" => return Some(ValueType::Unit),
                    "Process#exit" | "__assert_failed" | "__fail" => return Some(ValueType::Never),
                    "Random#nextInt" | "stopwatch" | "Time#nowMillis" | "Time#nanos"
                    | "__zoneOffset" => {
                        return Some(ValueType::Int);
                    }
                    "FileOutput#exists" | "Dir#exists" | "Dir#isDirectory" | "Dir#isFile"
                    | "Environment#exists" => return Some(ValueType::Bool),
                    "StandardInput#all" | "FileInput#all" | "FileInput#readAll" | "Dir#current"
                    | "Dir#home" | "Dir#temp" | "Environment#get" => return Some(ValueType::Str),
                    "Environment#vars"
                    | "CommandLine#args"
                    | "StandardInput#lines"
                    | "FileInput#lines"
                    | "FileInput#readLines" => {
                        return Some(ValueType::List(ListElem::Str));
                    }
                    "FileInput#open" if arguments.len() == 2 => {
                        let (params, body) =
                            self.function_argument(&arguments[1], locals, depth)?;
                        locals.push((params.first()?.clone(), ValueType::Str));
                        let opened = self.static_type_under(&body, locals, depth + 1);
                        locals.pop();
                        return opened;
                    }
                    "double" | "sqrt" | "__doubleFromBits" | "sin" | "cos" | "tan" | "asin"
                    | "acos" | "atan" | "exp" | "log" | "log10" | "log2" | "pow" | "atan2"
                    | "String#parseDouble" => {
                        return Some(ValueType::Double);
                    }
                    "round" => return Some(ValueType::Int),
                    "abs" => return first_type,
                    // `floor`/`int`/`ceil` are Int-valued -- keeping this in step with the emitter
                    // matters, since a wrong guess is a rejected build.
                    "size"
                    | "length"
                    | "toInt"
                    | "floor"
                    | "int"
                    | "ceil"
                    | "Map#size"
                    | "String#byteLength"
                    | "String#byteAt"
                    | "String#byteIndexOf"
                    | "String#byteLastIndexOf"
                    | "Set#size"
                    | "indexOf"
                    | "lastIndexOf"
                    | "Math#gcd"
                    | "Math#powInt"
                    | "Math#sqrtInt" => {
                        return Some(ValueType::Int);
                    }
                    "isEmpty" | "contains" | "isEmptyString" | "matches" | "containsKey"
                    | "containsValue" | "Map#containsKey" | "Map#isEmpty" | "Map#containsValue"
                    | "Set#isEmpty" | "Set#contains" | "startsWith" | "endsWith"
                    | "String#isInt" | "__isInt64" | "String#isDouble" => {
                        return Some(ValueType::Bool);
                    }
                    "String#parseInt" | "__parseInt64" | "__float64ToInt64" | "__doubleBits" => {
                        return Some(ValueType::Int);
                    }
                    "__extern" => {
                        return match arguments.get(2) {
                            Some(Expr::String { value, .. }) => self.extern_result_type(value),
                            _ => None,
                        };
                    }
                    "__peekByte" | "__peekWord" | "__lasting" => return Some(ValueType::Int),
                    "__net" => return Some(ValueType::Int),
                    "__firstTime" => return Some(ValueType::Bool),
                    "__profileTo" | "__copyBytes" | "__putText" | "__pokeByte" | "__pokeWord"
                    | "__pokeText" => {
                        return Some(ValueType::Unit);
                    }
                    "__stringAt" | "__bytesAt" => return Some(ValueType::Str),
                    "__handler" => return Some(self.handler_type()),
                    "__closure_id" => return Some(ValueType::Int),
                    "__closure_call_handler" => return Some(ValueType::Unit),
                    "__float32ToString" | "__attempt" | "String#byteSlice" | "__stringOfBytes"
                    | "__textOfBytes" | EMBEDDED => {
                        return Some(ValueType::Str);
                    }
                    // The set builders, so `std.set`'s extension methods can
                    // be typed: two of them answer with a set, and reading one
                    // as a list keeps the element type.
                    "Set#empty" => return Some(ValueType::EmptySet),
                    // The combinators answer a collection of the receiver's
                    // own type; `union` takes the other side's when the
                    // receiver is the empty set.
                    "Set#union" | "union" => {
                        return match first_type {
                            Some(ValueType::EmptySet) => arguments
                                .get(1)
                                .and_then(|argument| {
                                    self.static_type_under(argument, locals, depth + 1)
                                })
                                .or(Some(ValueType::EmptySet)),
                            other => other,
                        };
                    }
                    "Set#intersect" | "intersect" | "Set#subtract" | "subtract" | "Set#remove"
                    | "remove" => return first_type,
                    "Set#toList" | "toList" => {
                        return match first_type {
                            Some(ValueType::Set(elem)) => Some(ValueType::List(elem)),
                            Some(ValueType::EmptySet) => Some(ValueType::EmptyList),
                            other @ (Some(ValueType::List(_)) | Some(ValueType::EmptyList)) => {
                                other
                            }
                            _ => None,
                        };
                    }
                    "Set#add" | "add" | "Set#fromList" => {
                        return match first_type {
                            Some(ValueType::Set(elem)) if name != "Set#fromList" => {
                                let added = arguments.get(1).and_then(|argument| {
                                    self.static_type_under(argument, locals, depth + 1)
                                });
                                let merged = added
                                    .and_then(|ty| self.merge_key(Some(elem), without_null(ty)));
                                Some(ValueType::Set(merged.unwrap_or(elem)))
                            }
                            Some(ValueType::Set(elem)) | Some(ValueType::List(elem)) => {
                                Some(ValueType::Set(elem))
                            }
                            // Adding to the empty set is what fixes its
                            // element type, and it is how every fold that
                            // builds a set starts -- `std.set`'s `setFilter`
                            // folds from `Set#empty()`. The element being
                            // added is the only thing that says what the set
                            // holds, so read it from there.
                            Some(ValueType::EmptySet) if name != "Set#fromList" => arguments
                                .get(1)
                                .and_then(|argument| {
                                    self.static_type_under(argument, locals, depth + 1)
                                })
                                .and_then(key_elem_of)
                                .map(ValueType::Set),
                            Some(ValueType::EmptySet) | Some(ValueType::EmptyList)
                                if name == "Set#fromList" =>
                            {
                                Some(ValueType::EmptySet)
                            }
                            _ => None,
                        };
                    }
                    // Splitting a string is how `std.string`'s `lines` and
                    // `words` start, so the inference has to get through it to
                    // type them at all.
                    "split" => return Some(ValueType::List(ListElem::Str)),
                    "Dir#list" | "Dir#listFull" | "Process#run" | "__startChild"
                    | "__childRead" | "__childWrite" | "__childClose" | "__childWait"
                    | "__childEnded" | "__childStop" | "__stopCell" => {
                        return self.system_builtin_type(name);
                    }
                    // `map(list, f)`, with both arguments at once.
                    "map" if arguments.len() == 2 => {
                        return self.mapped_list_type(&arguments[0], &arguments[1], locals, depth);
                    }
                    // Looking a key up answers with the value or nothing, so
                    // the inference needs the map's own value type -- which is
                    // what types `std.map`'s `getOrElse`, whose body merges a
                    // lookup with its fallback.
                    "get" | "Map#get" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(nullable(value)),
                            Some(ValueType::EmptyMap) => Some(ValueType::Null),
                            _ => None,
                        };
                    }
                    "klassicMapAt" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(elem_value_type(value)),
                            Some(ValueType::EmptyMap) => Some(ValueType::Never),
                            _ => None,
                        };
                    }
                    // A map's keys and values are lists of its two halves,
                    // which is what types every fold that walks a map --
                    // `std.map`'s `toPairs` among them.
                    "Map#keys" | "keys" => {
                        return match first_type {
                            Some(ValueType::Map(key, _)) => Some(ValueType::List(key)),
                            Some(ValueType::EmptyMap) => Some(ValueType::EmptyList),
                            _ => None,
                        };
                    }
                    "Map#values" | "values" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => Some(ValueType::List(value)),
                            Some(ValueType::EmptyMap) => Some(ValueType::EmptyList),
                            _ => None,
                        };
                    }
                    "getOrElse" | "Map#getOrElse" => {
                        return match first_type {
                            Some(ValueType::Map(_, value)) => {
                                let value = elem_value_type(value);
                                let fallback = arguments.get(2).and_then(|fallback| {
                                    self.static_type_under(fallback, locals, depth + 1)
                                });
                                match fallback {
                                    Some(fallback) => self.merge_types(value, fallback),
                                    None => Some(value),
                                }
                            }
                            // On a map with nothing in it the answer is the
                            // fallback, which is what the emitter does -- and
                            // typing it is what lets a `mutable` map that is
                            // grown in a loop settle on a type at all.
                            Some(ValueType::EmptyMap) if arguments.len() == 3 => {
                                self.static_type_under(&arguments[2], locals, depth + 1)
                            }
                            _ => None,
                        };
                    }
                    // `Map#put(m, k, v)`: a map of what the key and value are.
                    // Without this a map grown in a loop stays typed as the
                    // empty map it started as, and every lookup inside the loop
                    // compiles to its fallback.
                    "Map#put" | "put" if arguments.len() == 3 => {
                        let key = key_elem_of(self.static_type_under(
                            &arguments[1],
                            locals,
                            depth + 1,
                        )?)?;
                        // The value may be a lookup, which answers a value or
                        // nothing: `Map#put(acc, k, Map#get(m, k))` is how
                        // `filterKeys` and `merge` rebuild a map.
                        let value = list_elem_of(self.static_type_under(
                            &arguments[2],
                            locals,
                            depth + 1,
                        )?)?;
                        let put = ValueType::Map(key, value);
                        return Some(match first_type {
                            Some(map @ ValueType::Map(..)) => {
                                self.merge_types(map, put).unwrap_or(put)
                            }
                            _ => put,
                        });
                    }
                    "Map#fromLists" if arguments.len() == 2 => {
                        let values = self.static_type_under(&arguments[1], locals, depth + 1)?;
                        return Some(match (first_type?, values) {
                            (ValueType::List(key), ValueType::List(value)) => {
                                ValueType::Map(key, value)
                            }
                            (ValueType::EmptyList, _) | (_, ValueType::EmptyList) => {
                                ValueType::EmptyMap
                            }
                            _ => return None,
                        });
                    }
                    // Dropping an entry keeps the map's type; an empty map
                    // stays empty.
                    "Map#remove" if arguments.len() == 2 => {
                        return match first_type {
                            Some(ty @ (ValueType::Map(..) | ValueType::EmptyMap)) => Some(ty),
                            _ => None,
                        };
                    }
                    "Map#empty" => return Some(ValueType::EmptyMap),
                    // The enum lowering's allocators. A constructor call like
                    // `Some(x)` becomes one of these, so without them a
                    // function that just wraps a constructor cannot be typed.
                    "toString" | "substring" | "trim" | "toUpperCase" | "toLowerCase"
                    | "reverse" | "join" | "replaceAll" | "__replaceLiteral" | "replace"
                    | "repeat" | "at" | "capitalize" | "stripPrefix" | "stripSuffix"
                    | "trimLeft" | "trimRight" => {
                        return Some(ValueType::Str);
                    }
                    _ => {}
                }
                // A generic enum's constructor: the payload types the call
                // site gives are the shape the value carries.
                if let Some((enum_index, tag, arity)) = self.enum_variant(name)
                    && arity == arguments.len()
                {
                    let mut payload = Vec::with_capacity(arity);
                    let annotations = self.enum_annotations[enum_index][tag].clone();
                    for (argument, annotation) in arguments.iter().zip(&annotations) {
                        let ty = self.static_type_under(argument, locals, depth + 1)?;
                        payload.push(kept_in_field(ty, annotation));
                    }
                    if !self.enum_is_generic[enum_index]
                        && let Some(shape) = self.canonical_enum_shape(enum_index, expr.span())
                    {
                        return Some(ValueType::Enum(shape));
                    }
                    if let Some(shape) =
                        self.canonical_applied_enum_shape(enum_index, tag, &payload, expr.span())
                    {
                        return Some(ValueType::Enum(shape));
                    }
                    let shape = self.intern_enum_shape(enum_index, tag, payload);
                    return Some(ValueType::Enum(shape));
                }
                // A generic def's result is its body's, inferred with the
                // parameters bound to these argument types -- the same thing
                // the specialisation itself will do.
                if let Some(generic) =
                    self.generic_functions.places(name).rev().find(|place| {
                        self.generic_functions[*place].params.len() == arguments.len()
                    })
                {
                    let specialised = self.generic_functions[generic].clone();
                    if let Some(declared) = specialised.declared_return {
                        return Some(declared);
                    }
                    // A specialisation already registered for these arguments
                    // answers with its own return type. This is what types a
                    // *recursive* call: the specialisation goes into the table
                    // before its body is compiled, so a call inside that body
                    // gets the real answer here instead of descending into the
                    // body again and running into the depth limit -- and the
                    // depth limit would answer with the base case alone, which
                    // for a function returning `null` or a value is exactly the
                    // half that leaves the other half unboxed.
                    let values: Vec<ValueType> = arguments
                        .iter()
                        .enumerate()
                        .filter_map(|(at, argument)| {
                            let ty = self.static_type_under(argument, locals, depth + 1)?;
                            Some(parameter_type(ty, specialised.param_annotations.get(at)))
                        })
                        .collect();
                    let mut registered = self
                        .specialized
                        .get(&(generic, values))
                        .into_iter()
                        .flatten()
                        .map(|index| self.functions[*index].1.ret);
                    if let Some(first) = registered.next()
                        && registered.all(|ret| ret == first)
                    {
                        return Some(first);
                    }
                    let index_of_generic = generic;
                    let generic = specialised;
                    let params = &generic.params;
                    let body = &generic.body;
                    let mut callee_locals = carried_locals(locals);
                    let carried = callee_locals.len();
                    // A function argument is not a value, so it cannot be
                    // typed as one: it is bound as a lambda for the callee,
                    // the way compiling the specialisation binds it. Without
                    // this a def that hands a lambda on -- `words()` calling
                    // `std.list.filter` -- could not be typed at all.
                    let mut callee_lambdas: Vec<(String, usize)> = Vec::new();
                    for (at, (param, argument)) in params.iter().zip(arguments.iter()).enumerate() {
                        if let Expr::Lambda {
                            params: lambda_params,
                            body: lambda_body,
                            ..
                        } = argument
                        {
                            let mut lambda_body = lambda_body.as_ref().clone();
                            let mut captured = HashMap::default();
                            for name in crate::expr_walk::free_names(&lambda_body) {
                                if !name.contains('#')
                                    && !lambda_params.contains(&name)
                                    && let Some((_, ty)) =
                                        locals.iter().rev().find(|(local, _)| *local == name)
                                {
                                    let renamed = format!("{name}#{}", self.lambdas.len());
                                    callee_locals.push((renamed.clone(), *ty));
                                    captured.insert(name, renamed);
                                }
                            }
                            if !captured.is_empty() {
                                crate::expr_walk::make_names_unique(
                                    &mut lambda_body,
                                    &captured,
                                    &mut HashSet::default(),
                                );
                            }
                            let index =
                                self.intern_lambda(lambda_params.clone().into(), lambda_body);
                            callee_lambdas.push((param.clone(), index));
                            continue;
                        }
                        if let Expr::Identifier { name, .. } = argument
                            && let Some(index) = self.lookup_lambda(name)
                        {
                            callee_lambdas.push((param.clone(), index));
                            continue;
                        }
                        let ty = self.static_type_under(argument, locals, depth + 1)?;
                        let ty = parameter_type(ty, generic.param_annotations.get(at));
                        callee_locals.push((param.clone(), ty));
                    }
                    // A call inside the body with the same arguments is typed by
                    // going through the body again. Twice is enough for what a
                    // turn adds; a body with two such calls would otherwise be
                    // gone through 2^40 times.
                    let call = TypedCall {
                        generic: index_of_generic,
                        values: callee_locals[carried..].to_vec(),
                        lambdas: callee_lambdas.clone(),
                    };
                    if self
                        .typed_calls
                        .iter()
                        .filter(|known| **known == call)
                        .count()
                        >= 2
                    {
                        return None;
                    }
                    self.typed_calls.push(call);
                    self.push_binding_scopes();
                    for (param, lambda) in &callee_lambdas {
                        self.bind_scoped_lambda(param, *lambda);
                    }
                    let predicted = self.static_type_under(body, &mut callee_locals, depth + 1);
                    self.pop_binding_scopes();
                    self.typed_calls.pop();
                    return predicted;
                }
                self.static_type_of(expr)
            }
            _ => self.static_type_of(expr),
        }
    }

    /// Compile a call to a def whose signature was not concrete, by
    /// specialising it for the argument types at this site.
    fn emit_generic_function_call(
        &mut self,
        generic: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let in_tail_position = self.tail.take(arguments);
        let GenericFunction {
            name,
            params,
            body,
            mut declared_return,
            param_annotations,
            return_annotation,
        } = self.generic_functions[generic].clone();
        if params.len() != arguments.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "{name} expects {} argument(s) but got {}",
                    params.len(),
                    arguments.len()
                ),
            ));
        }
        // Arguments first: their types are what selects the specialisation,
        // and a heap-reference one is rooted while the rest are evaluated.
        let mut argument_types = Vec::with_capacity(arguments.len());
        let mut rooted = Vec::with_capacity(arguments.len());
        let mut value_params: Vec<(String, ValueType)> = Vec::new();
        let mut lambda_params: Vec<(String, usize)> = Vec::new();
        let mut dict_params: Vec<(String, Vec<(String, usize)>)> = Vec::new();
        let mut value_annotations: Vec<Option<String>> = Vec::new();
        // What functions among the arguments read is known only later.
        let in_registers = self.travels_in_registers(&params, &body)
            && !arguments
                .iter()
                .any(|argument| self.may_bring_functions(argument));
        for (position, (param, argument)) in params.iter().zip(arguments.iter()).enumerate() {
            // A lambda argument is not a value: it is interned and the
            // parameter name is bound to it inside the specialisation, so a
            // higher-order def is specialised per lambda as well as per type.
            if let Expr::Lambda {
                params: lambda_args,
                body: lambda_body,
                ..
            } = argument
            {
                let index =
                    self.intern_lambda(lambda_args.clone().into(), lambda_body.as_ref().clone());
                lambda_params.push((param.clone(), index));
                continue;
            }
            // A name that is itself bound to a lambda passes the binding
            // along rather than a value -- which is how the prelude's
            // recursive higher-order functions thread their function
            // argument (`filter(tail(xs), p)`).
            if let Expr::Identifier { name, .. } = argument
                && let Some(index) = self.lookup_lambda(name)
            {
                lambda_params.push((param.clone(), index));
                continue;
            }
            // A top-level def passed by name, `apply(g, 5)`: it is wrapped in
            // a lambda that forwards its arguments, and that lambda is what
            // the specialisation binds.
            if let Expr::Identifier { name, .. } = argument
                && self.lookup(name).is_none()
                && let Some((lambda_args, lambda_body)) = self.lambda_argument(argument)
            {
                let index = self.intern_lambda(lambda_args, lambda_body);
                lambda_params.push((param.clone(), index));
                continue;
            }
            // Likewise a dictionary of lambdas: `showValue(Show_Int_dict, 42)`
            // hands over the record's field-to-lambda mapping, not a value.
            // One whose lambdas read variables of this function goes as the
            // record it is, since they are out of reach in the callee.
            if let Some(dict) = self.dict_value_of(argument)
                && !self.reads_locals(&dict)
            {
                dict_params.push((param.clone(), dict));
                continue;
            }
            if in_registers
                && let Some((late, ty)) = self.late_argument(argument, &arguments[position + 1..])
                && !matches!(ty, ValueType::Unit | ValueType::Never)
                && parameter_type(ty, param_annotations.get(position)) == ty
            {
                rooted.push(late);
                argument_types.push(ty);
                value_params.push((param.clone(), ty));
                value_annotations.push(param_annotations.get(position).cloned().flatten());
                continue;
            }
            let mut ty = self.expression(argument)?;
            if ty == ValueType::Unit {
                return Err(unsupported(argument.span(), "a unit-typed argument"));
            }
            let taken = parameter_type(ty, param_annotations.get(position));
            if taken != ty {
                self.emit_require_present(Reg::X0, "null used as a value");
                self.emit_unbox_nullable(taken);
                ty = taken;
            }
            // The program does not get here, but the function is compiled all
            // the same: for what it says it takes.
            if ty == ValueType::Never
                && let Some(Some(annotation)) = param_annotations.get(position)
                && let Ok(declared) = self.annotation_type(annotation, span)
            {
                ty = declared;
            }
            self.push_argument(is_heap_pointer(ty), &mut rooted);
            argument_types.push(ty);
            value_params.push((param.clone(), ty));
            value_annotations.push(param_annotations.get(position).cloned().flatten());
        }
        // A lambda argument is compiled inside the callee's frame, so what it
        // closed over here travels as hidden trailing arguments; the callee
        // binds them to its own slots (`capture_slots`).
        let mut capture_params: Vec<(usize, Hidden)> = Vec::new();
        let passed = self.lambdas_reached(lambda_params.iter().map(|(_, index)| *index).collect());
        for index in &passed {
            let frame = self.lambda_envs[*index].frame;
            for (name, _) in self.lambda_captures_used(*index) {
                let Some((slot, ty)) = self.captured_slot(*index, &name, frame) else {
                    return Err(unsupported(
                        span,
                        &format!("a lambda argument reading `{name}` from another frame"),
                    ));
                };
                if !capture_params
                    .iter()
                    .any(|(known, captured)| known == index && captured.name == name)
                {
                    let hidden = self.push_hidden(&name, (slot, ty), false, &mut rooted);
                    capture_params.push((*index, hidden));
                }
            }
        }
        // The program's bindings that the body reads, or a lambda it calls.
        // `passed` also has the lambdas those lambdas call, whose reads they
        // need just as much.
        let reached: Vec<(Vec<String>, Rc<Expr>)> = passed
            .iter()
            .copied()
            .chain(
                dict_params
                    .iter()
                    .flat_map(|(_, fields)| fields.iter().map(|(_, index)| *index)),
            )
            .map(|index| self.lambdas[index].clone())
            // The body of a closure has what it reads in the closure.
            .chain((!is_closure_function(&name)).then(|| (params.clone(), body.clone())))
            .collect();
        let global_params = self.push_globals(
            reached
                .iter()
                .map(|(params, body)| (params.as_slice(), &**body)),
            in_registers,
            &mut rooted,
        );
        // Solve the definition's type variables from *all* the arguments, and
        // give an enum-typed parameter whose own argument left them open the
        // shape those solutions imply. `put(KMNil, "a", 1)` says nothing
        // through its first argument -- the empty case carries no payloads --
        // while `key: 'k` and `value: 'v` say everything, and without this the
        // body destructures the other variant against payloads it does not
        // know.
        let mut bindings: Vec<(String, String)> = Vec::new();
        for ((_, ty), annotation) in value_params.iter().zip(value_annotations.iter()) {
            let Some(annotation) = annotation else {
                continue;
            };
            let text = annotation.trim();
            if text.starts_with('\'') {
                let Some(name) = type_annotation_name(*ty) else {
                    continue;
                };
                if !bindings.iter().any(|(known, _)| known == text) {
                    bindings.push((text.to_string(), name));
                }
                continue;
            }
            // A variable *inside* a larger annotation: `xs: List<'a>` against
            // a `List<Int>` argument says `'a` is `Int`. Only the one-level
            // application is read, which is what the stdlib's own signatures
            // are written in, and it is what lets a return type mentioning
            // the same variable be resolved below.
            if let Some((head, args)) = split_type_arguments(text)
                && args.len() == 1
                && args[0].trim().starts_with('\'')
            {
                let solved = match (head, *ty) {
                    ("List", ValueType::List(elem)) | ("Set", ValueType::Set(elem)) => {
                        type_annotation_name(elem_value_type(elem))
                    }
                    _ => None,
                };
                let variable = args[0].trim().to_string();
                if let Some(name) = solved
                    && !bindings.iter().any(|(known, _)| *known == variable)
                {
                    bindings.push((variable, name));
                }
            }
        }
        if !bindings.is_empty() {
            let variables: Vec<String> = bindings.iter().map(|(name, _)| name.clone()).collect();
            let solutions: Vec<String> = bindings.iter().map(|(_, name)| name.clone()).collect();
            for position in 0..value_params.len() {
                let ValueType::Enum(shape) = value_params[position].1 else {
                    continue;
                };
                let open = self.enum_shapes[shape as usize]
                    .1
                    .iter()
                    .any(|payload| payload.contains(&ValueType::Never));
                if !open {
                    continue;
                }
                let Some(annotation) = value_annotations[position].clone() else {
                    continue;
                };
                let applied = substitute_type_params(&annotation, &variables, &solutions);
                if applied == annotation {
                    continue;
                }
                if let Ok(resolved @ ValueType::Enum(_)) = self.annotation_type(&applied, span) {
                    value_params[position].1 = resolved;
                    argument_types[position] = resolved;
                }
            }
            // The *return* annotation gets the same substitution. A return
            // that mentions a type variable inside a larger type --
            // `List<{ item: 'a; index: Int }>`, which is what
            // `std.list`'s `zipWithIndex` answers -- cannot be resolved as
            // written, and the body then disagreed with a return type the
            // backend had given up on.
            if declared_return.is_none()
                && let Some(annotation) = return_annotation.as_ref()
            {
                let applied = substitute_type_params(annotation, &variables, &solutions);
                if applied != *annotation
                    && let Ok(resolved) = self.annotation_type(&applied, span)
                {
                    declared_return = Some(resolved);
                }
            }
        }
        // The lambda identities are part of what makes a specialisation
        // distinct, so they join the argument types in the key.
        let key_types = Self::specialization_types(&argument_types, &lambda_params, &dict_params);
        let key = (generic, key_types);
        let fresh = !self.specializations.contains_key(&key);
        let index = match self.specializations.get(&key) {
            Some(&index) => index,
            None => {
                let signature = value_params.clone();
                // A declared return type is the answer when there is one --
                // only the *parameters* were generic in that case.
                //
                // Failing that, a return annotation this backend cannot model
                // on its own is still decided when it is *the same
                // annotation* as one of the parameters: the result is that
                // argument's type. `def id(x: 'a): 'a` and
                // `def pairWithNext<'m>(xs: 'm<Int>): 'm<Int>` both say so
                // without naming a type this backend knows.
                let matched_return = return_annotation.as_ref().and_then(|wanted| {
                    // Those of functions passed along are not among them: they
                    // are no values here.
                    // Nor can they be told from the others: of two functions
                    // for one `'a`, only the body says which it answers.
                    let of = |wanted: &str| {
                        let position = value_annotations
                            .iter()
                            .position(|annotation| annotation.as_deref() == Some(wanted))?;
                        let ty = argument_types[position];
                        let alone = param_annotations
                            .iter()
                            .filter(|annotation| annotation.as_deref() == Some(wanted))
                            .count()
                            == 1;
                        (alone || !matches!(without_null(ty), ValueType::Closure(_))).then_some(ty)
                    };
                    of(wanted).or_else(|| {
                        let present = klassic_types::nullable_annotation(wanted)?;
                        nullable_elem(of(present)?).map(nullable)
                    })
                });
                let mut locals = signature.clone();
                // The lambda parameters must be visible while the body's type
                // is worked out, or a higher-order def's result could not be
                // typed at all.
                self.push_binding_scopes();
                for (param, lambda) in &lambda_params {
                    self.bind_scoped_lambda(param, *lambda);
                }
                for (param, fields) in &dict_params {
                    self.bind_scoped_dict(param, fields.clone());
                }
                let inferred = declared_return
                    .or(matched_return)
                    .or_else(|| self.static_type_under(&body, &mut locals, 0));
                self.pop_binding_scopes();
                // No answer yet is not the same as no answer: a body that calls
                // *another* function which calls back into this one cannot be
                // typed until this specialisation exists to be found. So it is
                // registered with a provisional `Never` -- which merges with
                // anything, so a recursive call contributes nothing rather than
                // poisoning the merge -- and the fixpoint below settles it. If
                // it is still `Never` afterwards, the call really cannot be
                // typed and that is reported there.
                if inferred == Some(ValueType::Never) {
                    self.diverging_functions.insert(self.functions.len());
                }
                let ret = inferred.unwrap_or(ValueType::Never);
                let label = self.asm.new_label();
                // Registered *before* its body is emitted, so a recursive
                // call inside the body finds this specialisation instead of
                // specialising again forever.
                let by_values = (key.0, signature.iter().map(|(_, ty)| *ty).collect());
                self.functions.push((
                    format!("{name}#{}", self.specializations.len()),
                    FunctionInfo {
                        label,
                        params: signature,
                        lambda_params: lambda_params.clone(),
                        dict_params: dict_params.clone(),
                        capture_params: capture_params.clone(),
                        global_params: Some(global_params.clone()),
                        ret,
                        body,
                    },
                ));
                let index = self.functions.len() - 1;
                self.specialized.entry(by_values).or_default().push(index);
                self.specializations.insert(key, index);
                index
            }
        };
        if fresh {
            // The first guess at the return type came from a body in which the
            // recursive call had nothing to resolve to yet, so it is the base
            // case's answer alone: `myFoldLeft` starting from `[]` looked like
            // it returned the empty list. Now that the specialisation is
            // registered the recursion resolves, so take the fixpoint and
            // correct the registration -- before the body is compiled, since
            // the body is checked against it.
            for _ in 0..8 {
                let (params, body, current) = {
                    let info = &self.functions[index].1;
                    (info.params.clone(), info.body.clone(), info.ret)
                };
                let mut locals: Vec<(String, ValueType)> = params
                    .iter()
                    .map(|(name, ty)| (name.clone(), *ty))
                    .collect();
                self.push_binding_scopes();
                for (param, lambda) in &lambda_params {
                    self.bind_scoped_lambda(param, *lambda);
                }
                for (param, fields) in &dict_params {
                    self.bind_scoped_dict(param, fields.clone());
                }
                let predicted = self.static_type_under(&body, &mut locals, 0);
                self.pop_binding_scopes();
                let Some(predicted) = predicted else {
                    break;
                };
                let Some(merged) = self.merge_types(current, predicted) else {
                    break;
                };
                if merged == current {
                    break;
                }
                self.functions[index].1.ret = merged;
            }
        }
        let (label, ret) = {
            let info = &self.functions[index].1;
            (info.label, info.ret)
        };
        if ret == ValueType::Never && !self.diverging_functions.contains(&index) {
            return Err(unsupported(
                span,
                &format!("a call to `{name}`, whose result type cannot be determined"),
            ));
        }
        self.settle_globals(index, global_params, span)?;
        if in_tail_position && self.emit_tail_call(label, &rooted, ret) {
            self.pending.push(index);
            return Ok(ret);
        }
        self.emit_call_with_pushed(label, &rooted);
        self.pending.push(index);
        Ok(ret)
    }

    /// `foldLeft(list)(initial)(f)`: thread an accumulator through the list,
    /// `acc = f(acc, element)` per element.
    ///
    /// Like the map above, the lambda's body is compiled once inside the loop,
    /// so the fold runs at run time over a list of any length. The
    /// accumulator's type has to be stable across iterations -- it is the
    /// initial value's type, and a body that produced something else would be
    /// a different function on the second iteration -- so that is checked
    /// rather than assumed.
    fn emit_list_fold_left(&mut self, fold: Fold) -> Result<ValueType, Diagnostic> {
        match self.fold_in_loop(fold)? {
            Some(ty) => Ok(ty),
            None => self.emit_list_fold_in_steps(fold),
        }
    }

    /// The same without looking for a faster way.
    fn emit_list_fold_in_steps(&mut self, fold: Fold) -> Result<ValueType, Diagnostic> {
        let Fold {
            list,
            initial,
            acc: acc_param,
            element: elem_param,
            body,
            span,
        } = fold;
        let mark = self.open_temp_roots();
        let acc = self.reserve_locals(32);
        let cursor = acc + 8;
        let acc_slot = cursor + 8;
        let elem_slot = acc_slot + 8;
        let mut list_ty = self.present_expression(list)?;
        if let Some(element) = self.array_element(list_ty) {
            list_ty = self.emit_array_list(element, list_ty, list.span())?;
        }
        let elem = match list_ty {
            ValueType::List(elem) => elem,
            // Folding an empty list is the initial value.
            ValueType::EmptyList => {
                let initial_ty = self.expression(initial)?;
                self.close_temp_roots(mark);
                return Ok(initial_ty);
            }
            _ => return Err(unsupported(list.span(), "folding over this value")),
        };
        self.store_slot(Reg::X0, cursor);
        self.emit_root_frame_slot(cursor);
        let initial_ty = self.expression(initial)?;
        self.store_slot(Reg::X0, acc);
        if is_heap_pointer(initial_ty) {
            self.emit_root_frame_slot(acc);
        }

        let elem_ty = elem_value_type(elem);
        // The accumulator's type can be *widened* by the body:
        // `foldLeft(xss)([])((acc, xs) => concat(acc, xs))` starts from the
        // polymorphic empty list and ends up holding a real list, so typing the
        // body against the initial value alone would reject the fold. Settle
        // the type first by inference -- this emits nothing -- and compile the
        // body once against the settled type. Widening only ever turns the
        // empty list/set into a list/set, both of which are heap pointers
        // already, so the accumulator's rooting above is unaffected.
        let mut acc_ty = initial_ty;
        for _ in 0..3 {
            let mut locals = vec![
                (acc_param.to_string(), acc_ty),
                (elem_param.to_string(), elem_ty),
            ];
            let Some(folded) = self.static_type_under(body, &mut locals, 0) else {
                break;
            };
            let Some(merged) = self.merge_types(acc_ty, folded) else {
                break;
            };
            if merged == acc_ty {
                break;
            }
            acc_ty = merged;
        }
        let loop_start = self.asm.new_label();
        let done = self.asm.new_label();
        self.asm.bind(loop_start);
        self.load_slot(Reg::X0, cursor);
        self.asm.branch(done, BranchKind::CompareZero(Reg::X0));
        self.emit_load_field(Reg::X0, 0, elem_ty);
        self.store_slot(Reg::X0, elem_slot);
        self.load_slot(Reg::X0, acc);
        self.store_slot(Reg::X0, acc_slot);
        self.push_binding_scopes();
        self.scope_root_counts.push(0);
        self.bind_slot(acc_param, acc_ty, acc_slot);
        self.bind_slot(elem_param, elem_ty, elem_slot);
        if is_heap_pointer(acc_ty) {
            self.emit_root_frame_slot(acc_slot);
        }
        if is_heap_pointer(elem_ty) {
            self.emit_root_frame_slot(elem_slot);
        }
        self.loops += 1;
        let folded = self.expression(body)?;
        self.loops -= 1;
        let folded = self.unbox_nullable_for(folded, acc_ty);
        if !self.fits(folded, acc_ty) {
            return Err(unsupported(
                body.span(),
                "a fold whose accumulator changes type",
            ));
        }
        self.store_slot(Reg::X0, acc);
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        self.load_slot(Reg::X0, cursor);
        self.emit_gc_load_ptr(Reg::X0, 8);
        self.store_slot(Reg::X0, cursor);
        self.asm.branch(loop_start, BranchKind::Unconditional);
        self.asm.bind(done);
        self.load_slot(Reg::X0, acc);
        self.close_temp_roots(mark);
        let _ = span;
        Ok(acc_ty)
    }

    /// Open a scope for all four kinds of compile-time binding at once.
    ///
    /// These stacks have to move in lockstep: an unmatched pop discards the
    /// *enclosing* scope, and the symptom is a binding that silently stops
    /// existing (or a panic on an empty stack). Two bugs of exactly that shape
    /// happened while these were pushed one by one, so opening and closing
    /// them is a single operation now.
    fn push_binding_scopes(&mut self) {
        self.cell_scope_bases.push(self.cell_slots.len());
        self.scopes.push(HashMap::default());
        self.lambda_bindings.push(HashMap::default());
        self.dict_bindings.push(HashMap::default());
        self.alias_bindings.push(HashMap::default());
        self.literal_strings.push(HashMap::default());
        self.literal_doubles.push(HashMap::default());
    }

    /// Close the scopes `push_binding_scopes` opened.
    fn pop_binding_scopes(&mut self) {
        self.debug_scope_end();
        let base = self
            .cell_scope_bases
            .pop()
            .expect("emitter binding root scope");
        self.emit_pop_cells(cells_among(&self.cell_slots[base..]));
        self.cell_slots.truncate(base);
        self.scopes.pop();
        self.lambda_bindings.pop();
        self.dict_bindings.pop();
        self.alias_bindings.pop();
        self.literal_strings.pop();
        self.literal_doubles.pop();
    }

    /// The `Double` that `text` spells, when it is a string known while
    /// compiling and does spell one.
    fn literal_parsed_double(&self, text: &Expr) -> Option<f64> {
        crate::numeric_fold::trim_number(&self.literal_string(text)?)
            .parse()
            .ok()
    }

    /// The value of a `Double` expression, when it is one this backend can work
    /// out while compiling. Only pure shapes are folded -- literals, arithmetic
    /// on them, and names bound to one by a `val` -- so folding an expression
    /// away can never skip an effect.
    fn static_double_of(&self, expr: &Expr) -> Option<f64> {
        match expr {
            Expr::Double { value, .. } => Some(*value),
            Expr::Identifier { name, .. } => self.innermost(&self.literal_doubles, name).copied(),
            Expr::Unary { op, expr, .. } => match op {
                UnaryOp::Minus => Some(-self.static_double_of(expr)?),
                UnaryOp::Plus => self.static_double_of(expr),
                UnaryOp::Narrow(kind) => {
                    crate::numeric_fold::narrow_double(*kind, self.static_double_of(expr)?)
                }
                _ => None,
            },
            Expr::Binary { lhs, op, rhs, .. } => {
                let left = self.static_double_of(lhs)?;
                let right = self.static_double_of(rhs)?;
                match op {
                    BinaryOp::Add => Some(left + right),
                    BinaryOp::Subtract => Some(left - right),
                    BinaryOp::Multiply => Some(left * right),
                    BinaryOp::Divide => Some(left / right),
                    _ => None,
                }
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                if arguments.len() != 1 {
                    return None;
                }
                match name.as_str() {
                    "String#parseDouble" => self.literal_parsed_double(&arguments[0]),
                    "sqrt" => Some(self.static_double_of(&arguments[0])?.sqrt()),
                    "abs" => Some(self.static_double_of(&arguments[0])?.abs()),
                    // `double(n)` widens an Int, so its argument is one.
                    "double" => match &arguments[0] {
                        Expr::Int { value, .. } => Some(*value as f64),
                        other => self.static_double_of(other),
                    },
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// A name aliasing another name, innermost scope first.
    /// Bind `name` to another name. One bound by the program itself is also
    /// what the functions compiled after it see.
    fn bind_alias(&mut self, name: &str, target: String) {
        if self.at_top_level() {
            self.alias_bindings[0].insert(name.to_owned(), target.clone());
        }
        self.bind_scoped_alias(name, target);
    }

    /// The same for a name bound to a lambda.
    fn bind_lambda(&mut self, name: &str, index: usize) {
        if self.at_top_level() {
            self.lambda_bindings[0].insert(name.to_owned(), index);
        }
        self.bind_scoped_lambda(name, index);
    }

    /// Bind `name` to a lambda in the innermost scope alone, as a parameter.
    fn bind_scoped_lambda(&mut self, name: &str, index: usize) {
        self.unbind(name);
        self.lambda_bindings
            .last_mut()
            .expect("emitter lambda scope")
            .insert(name.to_owned(), index);
    }

    /// The same for a dictionary of lambdas.
    fn bind_scoped_dict(&mut self, name: &str, fields: Vec<(String, usize)>) {
        self.unbind(name);
        self.dict_bindings
            .last_mut()
            .expect("emitter dict scope")
            .insert(name.to_owned(), fields);
    }

    /// The same for another name.
    fn bind_scoped_alias(&mut self, name: &str, target: String) {
        self.unbind(name);
        self.alias_bindings
            .last_mut()
            .expect("emitter alias scope")
            .insert(name.to_owned(), target);
    }

    /// Whether the code being compiled is the program's own block.
    fn at_top_level(&self) -> bool {
        self.frame_id == 0 && self.scopes.len() <= 2
    }

    /// `f(a)(b)` where `f` stands for a builtin or is one that takes both at
    /// once: the same call under the builtin's own name and shape.
    fn resolve_curried_builtin(&self, call: &Expr) -> Option<Expr> {
        let Expr::Call { callee, .. } = call else {
            return None;
        };
        if !matches!(callee.as_ref(), Expr::Call { .. }) {
            return None;
        }
        let mut groups = Vec::new();
        let mut head = call;
        while let Expr::Call {
            type_args: _,
            callee,
            arguments,
            span,
        } = head
        {
            groups.push((arguments, *span));
            head = callee;
        }
        let Expr::Identifier { name, span } = head else {
            return None;
        };
        if self.lookup(name).is_some() || self.lookup_lambda(name).is_some() {
            return None;
        }
        let alias = self.lookup_alias(name);
        let target = alias.as_deref().unwrap_or(name);
        let count: usize = groups.iter().map(|(arguments, _)| arguments.len()).sum();
        if crate::builtin_callable_arity(target) == Some(count)
            && groups.iter().all(|(arguments, _)| !arguments.is_empty())
            && !self.functions.has(target)
            && !self.generic_functions.has(target)
        {
            let arguments = groups
                .iter()
                .rev()
                .flat_map(|(arguments, _)| arguments.iter().cloned())
                .collect();
            return Some(crate::en_call(target, arguments, groups[0].1));
        }
        alias.as_ref()?;
        Some(groups.iter().rev().fold(
            crate::en_ident(target, *span),
            |callee, (arguments, span)| Expr::Call {
                type_args: Default::default(),
                callee: Box::new(callee),
                arguments: (*arguments).clone(),
                span: *span,
            },
        ))
    }

    fn lookup_alias(&self, name: &str) -> Option<String> {
        self.innermost(&self.alias_bindings, name).cloned()
    }

    /// What `name` is bound to among `bindings`, which are of one kind, unless
    /// a binding of another kind further in hides it.
    fn innermost<'s, T>(&self, bindings: &'s [HashMap<String, T>], name: &str) -> Option<&'s T> {
        let depth = bindings
            .iter()
            .rposition(|scope| scope.contains_key(name))?;
        (!self.is_bound_within(depth, name)).then(|| &bindings[depth][name])
    }

    /// Whether a scope further in than the one at `depth` binds `name`.
    fn is_bound_within(&self, depth: usize, name: &str) -> bool {
        fn within<T>(bindings: &[HashMap<String, T>], depth: usize, name: &str) -> bool {
            bindings
                .iter()
                .skip(depth + 1)
                .any(|scope| scope.contains_key(name))
        }
        within(&self.scopes, depth, name)
            || within(&self.lambda_bindings, depth, name)
            || within(&self.dict_bindings, depth, name)
            || within(&self.alias_bindings, depth, name)
    }

    /// Those of `bindings` that nothing hides, outer scopes first.
    fn visible<T: Clone>(&self, bindings: &[HashMap<String, T>]) -> Vec<(String, T)> {
        // Closure fields and hidden arguments are part of the ABI.
        // Loading a binary installs only reachable bindings, so the hash
        // table can have a different size and iteration order. Preserve
        // lexical scope order and name each field within a scope.
        let mut result = Vec::new();
        for (depth, scope) in bindings.iter().enumerate() {
            let first = result.len();
            result.extend(
                scope
                    .iter()
                    .filter(|(name, _)| !self.is_bound_within(depth, name))
                    .map(|(name, value)| (name.clone(), value.clone())),
            );
            result[first..].sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
        }
        result
    }

    /// Intern a lambda together with the compile-time environment it was
    /// written under, and answer with its index.
    fn intern_lambda(&mut self, params: Vec<String>, body: Expr) -> usize {
        // Outer scopes first, so an inner binding of the same name wins when
        // the environment is installed in order. All of it goes into one
        // scope then, so what a binding of another kind hides stays out.
        let env = CapturedEnv {
            lambdas: self.visible(&self.lambda_bindings),
            dicts: self.visible(&self.dict_bindings),
            aliases: self.visible(&self.alias_bindings),
            // The frame slots in scope, so a lambda that closes over one can
            // read it where it is finally compiled. A lambda has no runtime
            // representation here -- its body is compiled at the call site --
            // so without this a predicate like `(y) => y == x` lost the `x` it
            // was written against, which is the shape of every caller-supplied
            // bound (`std.list`'s `contains` is one).
            //
            // Outer scopes first so an inner binding of the same name wins
            // when the environment is installed in order, matching the two
            // above.
            values: self
                .visible(&self.scopes)
                .into_iter()
                .map(|(name, (offset, ty))| (name, offset, ty))
                .collect(),
            frame: self.frame_id,
        };
        self.lambdas.push((params, Rc::new(body)));
        self.lambda_envs.push(env);
        self.lambdas.len() - 1
    }

    /// A call whose callee's body *is* a lambda: compile each argument into a
    /// slot of this frame and intern the lambda with those slots as its
    /// captured environment, so calling it later reads them. Answers `None`
    /// when the call is not that shape, which is every other call.
    fn returned_lambda_binding(&mut self, value: &Expr) -> Result<Option<usize>, Diagnostic> {
        let Expr::Call {
            callee, arguments, ..
        } = value
        else {
            return Ok(None);
        };
        let Expr::Identifier { name, .. } = callee.as_ref() else {
            return Ok(None);
        };
        // `val outer = (x) => (y) => x + y; val inner = outer(2)`: the
        // producer is itself a lambda, so there is no definition to look up.
        // Its parameters become the captures, exactly as for a def below.
        if let Some(index) = self.lookup_lambda(name) {
            let (lambda_params, lambda_body) = self.lambdas[index].clone();
            if lambda_params.len() != arguments.len() {
                return Ok(None);
            }
            let Expr::Lambda {
                params: inner_params,
                body: inner_body,
                ..
            } = &*lambda_body
            else {
                return Ok(None);
            };
            let inner_params = inner_params.clone();
            let inner_body = inner_body.as_ref().clone();
            // What the outer lambda closed over is in reach of the inner one.
            let env = self.lambda_envs[index].clone();
            let mut captured = Vec::with_capacity(arguments.len());
            for (name, _, _) in &env.values {
                if let Some((slot, ty)) = self.captured_slot(index, name, env.frame) {
                    captured.push((name.clone(), slot, ty));
                }
            }
            for (param, argument) in lambda_params.iter().zip(arguments) {
                let ty = self.expression(argument)?;
                let slot = self.store_scoped_value(is_heap_pointer(ty));
                captured.push((param.clone(), slot, ty));
            }
            return Ok(Some(self.intern_lambda_capturing(
                inner_params.into(),
                inner_body,
                captured,
            )));
        }
        // A def whose return type this backend cannot model -- `(Int) => Int`
        // is one -- is kept whole as a generic function and specialised per
        // call, so that is where a lambda-returning def lives.
        let Some(generic) = self.generic_functions.places(name).next() else {
            return Ok(None);
        };
        let function = self.generic_functions[generic].clone();
        if function.params.len() != arguments.len() {
            return Ok(None);
        }
        // The body, past any wrapping block that only produces it.
        let mut body = &*function.body;
        while let Expr::Block { expressions, .. } = body {
            if expressions.len() != 1 {
                break;
            }
            body = &expressions[0];
        }
        let Expr::Lambda {
            params: lambda_params,
            body: lambda_body,
            ..
        } = body
        else {
            return Ok(None);
        };
        let lambda_params = lambda_params.clone();
        let lambda_body = lambda_body.as_ref().clone();
        let mut captured = Vec::with_capacity(arguments.len());
        for (param, argument) in function.params.iter().zip(arguments) {
            let ty = self.expression(argument)?;
            let slot = self.store_scoped_value(is_heap_pointer(ty));
            captured.push((param.clone(), slot, ty));
        }
        Ok(Some(self.intern_lambda_capturing(
            lambda_params.into(),
            lambda_body,
            captured,
        )))
    }

    /// Whether the `mutable` binding `name` is an object because functions, and
    /// with them other threads, may use it as well.
    pub(super) fn shares_mutable(&self, name: &str) -> bool {
        self.binding_query(generator_object::BindingFact::Shared, name)
    }

    /// Ask for boxes for the `mutable` bindings that the thread running
    /// `lambda` would otherwise get copies of. `used_by_functions` knows them
    /// by the names in the program; code that was moved can have others.
    fn want_boxes_for_thread(&mut self, lambda: usize) {
        let mut seen = HashSet::from_iter([lambda]);
        let mut rest = vec![lambda];
        while let Some(index) = rest.pop() {
            let (params, body) = &self.lambdas[index];
            let mut names = crate::expr_walk::free_names(body);
            names.retain(|name| !params.contains(name));
            let captured = self.lambda_envs[index].values.clone();
            for name in names {
                let slot = captured
                    .iter()
                    .rev()
                    .find(|(known, _, _)| *known == name)
                    .map(|(_, slot, _)| *slot)
                    .or_else(|| self.lookup(&name).map(|(slot, _)| slot));
                if slot.is_some_and(|slot| self.mutable_slots.contains(&slot)) {
                    self.object_boxes.push(name.clone());
                    self.wants_box.insert(name);
                } else if let Some(called) = self.lookup_lambda(&name)
                    && seen.insert(called)
                {
                    rest.push(called);
                }
            }
        }
    }

    /// Intern a lambda that also closed over frame slots -- what a function
    /// returning a lambda leaves behind once its arguments are materialised
    /// into the caller's frame.
    fn intern_lambda_capturing(
        &mut self,
        params: Vec<String>,
        body: Expr,
        values: Vec<(String, u32, ValueType)>,
    ) -> usize {
        let index = self.intern_lambda(params, body);
        self.lambda_envs[index].values = values;
        index
    }

    /// Whether an argument may be compiled into the function that gets it, with
    /// what it reads as further arguments.
    fn may_bring_functions(&mut self, argument: &Expr) -> bool {
        match argument {
            Expr::Lambda { .. } | Expr::RecordLiteral { .. } => true,
            Expr::Identifier { name, .. } => {
                self.lookup(name).is_none()
                    || self.lookup_lambda(name).is_some()
                    || self.lookup_dict(name).is_some()
            }
            // One with functions that read variables is an ordinary value.
            Expr::Call { .. } => {
                !self.global_uses.is_empty() && self.dict_value_of(argument).is_some()
            }
            _ => false,
        }
    }

    /// The field-to-lambda mapping of an expression that denotes a dictionary
    /// at compile time.
    ///
    /// Three shapes, and the third is the point: a name bound to one, a record
    /// literal whose fields are all lambdas, and a *call* whose result is one
    /// -- `Show_List_dict(Show_Int_dict)`, a dictionary parameterised by
    /// another. That call is evaluated here rather than at run time, with the
    /// argument bound as a dictionary inside, so the lambdas in the record it
    /// answers with capture it.
    ///
    /// Interning lambdas is all this does; it emits no code, so asking whether
    /// an arbitrary argument happens to be a dictionary costs nothing but a few
    /// unused table entries.
    fn dict_value_of(&mut self, expr: &Expr) -> Option<Vec<(String, usize)>> {
        match expr {
            Expr::Identifier { name, .. } => self.lookup_dict(name),
            Expr::RecordLiteral { fields, .. }
                if !fields.is_empty()
                    && fields
                        .iter()
                        .all(|(_, value)| matches!(value, Expr::Lambda { .. })) =>
            {
                let mut mapping = Vec::with_capacity(fields.len());
                for (field, value) in fields {
                    let Expr::Lambda { params, body, .. } = value else {
                        unreachable!("checked in the guard");
                    };
                    let index = self.intern_lambda(params.clone().into(), body.as_ref().clone());
                    mapping.push((field.clone(), index));
                }
                Some(mapping)
            }
            Expr::Block { expressions, .. } if expressions.len() == 1 => {
                self.dict_value_of(&expressions[0])
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                let index = self.lookup_lambda(name)?;
                let (params, body) = self.lambdas[index].clone();
                if params.len() != arguments.len() {
                    return None;
                }
                self.push_binding_scopes();
                self.install_captured_env(index);
                let mut bound = true;
                for (param, argument) in params.iter().zip(arguments.iter()) {
                    if let Some(dict) = self.dict_value_of(argument) {
                        self.bind_scoped_dict(param, dict);
                        continue;
                    }
                    if let Expr::Identifier { name, .. } = argument
                        && let Some(lambda) = self.lookup_lambda(name)
                    {
                        self.bind_scoped_lambda(param, lambda);
                        continue;
                    }
                    // A value argument cannot be bound without emitting code,
                    // so this is not a compile-time dictionary after all.
                    bound = false;
                    break;
                }
                let mapping = if bound {
                    self.dict_value_of(&body)
                } else {
                    None
                };
                self.pop_binding_scopes();
                mapping
            }
            _ => None,
        }
    }

    /// Install a lambda's captured environment in the innermost scope. Adds to
    /// what is already visible rather than replacing it: the names a lambda
    /// closed over resolve to what they meant then, and nothing else moves.
    fn install_captured_env(&mut self, index: usize) {
        let env = self.lambda_envs[index].clone();
        for (name, lambda) in env.lambdas {
            self.bind_scoped_lambda(&name, lambda);
        }
        for (name, fields) in env.dicts {
            self.bind_scoped_dict(&name, fields);
        }
        for (name, target) in env.aliases {
            self.bind_scoped_alias(&name, target);
        }
        for (name, _, _) in env.values {
            let found = match global_name(&name) {
                // In another frame the program's binding is where that frame
                // received it: the slot of the lambda's own frame means
                // nothing here, and a function the lambda calls looks it up.
                Some(global) if env.frame != self.frame_id => {
                    let Some(here) = self.lookup_global(global) else {
                        continue;
                    };
                    Some(here)
                }
                _ => self.captured_slot(index, &name, env.frame),
            };
            // A slot in the enclosing frame with no corresponding
            // capture has no location in this frame. In particular,
            // never describe it as a local variable in this function's
            // debug scopes. Actual free reads are checked by the caller.
            if let Some((slot, ty)) = found {
                self.bind_slot(&name, ty, slot);
            }
        }
    }

    /// Where lambda `index`'s captured `name` lives in the frame being
    /// compiled: its own slot in the frame it was interned in, or the hidden
    /// parameter a callee received it through. `None` when neither holds.
    fn captured_slot(&self, index: usize, name: &str, frame: usize) -> Option<(u32, ValueType)> {
        if frame == self.frame_id {
            return self.lambda_envs[index]
                .values
                .iter()
                .rev()
                .find(|(captured, _, _)| captured == name)
                .map(|(_, slot, ty)| (*slot, *ty));
        }
        self.capture_slots
            .get(&(index, name.to_string()))
            .copied()
            .or_else(|| self.captured_global(index, name))
    }

    /// The captured values lambda `index`'s body actually reads, innermost
    /// binding of each name only, as (name, type).
    fn lambda_captures_used(&self, index: usize) -> Vec<(String, ValueType)> {
        let (params, body) = &self.lambdas[index];
        let mut seen = HashSet::default();
        let mut used = Vec::new();
        for (name, _, ty) in self.lambda_envs[index].values.iter().rev() {
            if params.contains(name) || !seen.insert(name.clone()) {
                continue;
            }
            let names = HashSet::from_iter([name.clone()]);
            if crate::expr_references_any_name(body, &names) {
                used.push((name.clone(), *ty));
            }
        }
        // Select the innermost value first, then assign its argument
        // slot independently of how many scopes produced the environment.
        used.sort_unstable_by(|(a, _), (b, _)| a.cmp(b));
        used
    }

    /// `lambdas` and the lambdas their bodies call by a captured name.
    fn lambdas_reached(&self, mut lambdas: Vec<usize>) -> Vec<usize> {
        let mut next = 0;
        while let Some(index) = lambdas.get(next).copied() {
            next += 1;
            let (params, body) = &self.lambdas[index];
            let mut seen: HashSet<&String> = params.iter().collect();
            let free = crate::expr_walk::free_names(body);
            for (name, reached) in self.lambda_envs[index].lambdas.iter().rev() {
                if free.contains(name) && seen.insert(name) && !lambdas.contains(reached) {
                    lambdas.push(*reached);
                }
            }
        }
        lambdas
    }

    // The replayed request and source call must use the same identity.
    fn specialization_types(
        argument_types: &[ValueType],
        lambda_params: &[(String, usize)],
        dict_params: &[(String, Vec<(String, usize)>)],
    ) -> Vec<ValueType> {
        let mut key_types = argument_types.to_vec();
        for (_, index) in lambda_params {
            key_types.push(ValueType::Record(*index as u32));
        }
        for (_, fields) in dict_params {
            for (_, index) in fields {
                key_types.push(ValueType::Set(ListElem::Nested {
                    depth: 1,
                    base: ScalarElem::Int,
                }));
                key_types.push(ValueType::Record(*index as u32));
            }
        }
        key_types
    }

    /// Whether a lambda of this dictionary, or one that it calls, reads a
    /// variable of the function it was written in.
    fn reads_locals(&self, dict: &[(String, usize)]) -> bool {
        self.lambdas_reached(dict.iter().map(|(_, index)| *index).collect())
            .iter()
            .any(|index| !self.lambda_captures_used(*index).is_empty())
    }

    fn lookup_dict(&self, name: &str) -> Option<Vec<(String, usize)>> {
        self.innermost(&self.dict_bindings, name).cloned()
    }

    /// A name bound to a lambda, innermost scope first.
    /// The text of an argument that is a string literal, directly or through a
    /// `val` bound to one. Interpolation is deliberately excluded: its value is
    /// not known until it runs.
    fn literal_string(&self, expr: &Expr) -> Option<String> {
        match expr {
            Expr::String { value, .. } => Some(value.clone()),
            Expr::Identifier { name, .. } => self.innermost(&self.literal_strings, name).cloned(),
            _ => None,
        }
    }

    fn lookup_lambda(&self, name: &str) -> Option<usize> {
        self.innermost(&self.lambda_bindings, name).copied()
    }

    /// `call` as a call of the builtin, when it is spelled like an instance
    /// method that shares the builtin's name and no instance takes its
    /// arguments: with a `Functor` instance's `map(f, xs)` in the program,
    /// `map(xs, f)` and `map(xs)(f)` still mean the list builtin.
    fn builtin_behind_instance(
        &mut self,
        call: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<Expr> {
        let (mut head, mut arguments) = (call, None);
        while let Expr::Call {
            callee,
            arguments: applied,
            ..
        } = head
        {
            head = callee;
            arguments = Some(applied);
        }
        let Expr::Identifier { name, .. } = head else {
            return None;
        };
        let builtin = name.strip_suffix(INSTANCE_METHOD_SUFFIX)?;
        let arguments = arguments?;
        let types: Vec<(bool, Option<ValueType>)> = arguments
            .iter()
            .map(|argument| {
                let function = self.lambda_argument(argument).is_some();
                let ty = if function {
                    None
                } else {
                    self.static_type_under(argument, locals, depth + 1)
                };
                (function || matches!(ty, Some(ValueType::Closure(_))), ty)
            })
            .collect();
        let concrete = self.functions.with(name).any(|(_, info)| {
            info.params.len() == types.len()
                && info
                    .params
                    .iter()
                    .zip(&types)
                    .all(|((_, expected), (_, actual))| may_take(*expected, *actual))
        });
        if concrete {
            return None;
        }
        let generic: Vec<Vec<Option<String>>> = self
            .generic_functions
            .with(name)
            .filter(|generic| generic.params.len() == types.len())
            .map(|generic| generic.param_annotations.clone())
            .collect();
        for annotations in generic {
            let accepts = annotations.iter().zip(&types).all(|(annotation, actual)| {
                let Some(text) = annotation else {
                    return true;
                };
                let (is_function, actual) = *actual;
                if text.trim_start().starts_with('(') && text.contains("=>") {
                    return is_function || actual.is_none();
                }
                match self.annotation_type(text, call.span()) {
                    Ok(expected) => !is_function && may_take(expected, actual),
                    // Written over a type variable: only its outermost
                    // constructor can rule an argument out.
                    Err(_) => {
                        let wants_list = text.trim_start().starts_with("List<");
                        !(wants_list
                            && (is_function
                                || actual.is_some_and(|actual| {
                                    !matches!(
                                        actual,
                                        ValueType::List(_)
                                            | ValueType::EmptyList
                                            | ValueType::Nullable(_)
                                    )
                                })))
                    }
                }
            });
            if accepts {
                return None;
            }
        }
        let mut resolved = call.clone();
        let mut head = &mut resolved;
        while let Expr::Call { callee, .. } = head {
            head = callee;
        }
        if let Expr::Identifier { name, .. } = head {
            *name = builtin.to_string();
        }
        Some(resolved)
    }

    /// The parameters and body of a lambda argument, whether it was written
    /// out at the call site or passed in under a name -- a higher-order def
    /// hands its own lambda parameter on, so both spellings turn up.
    fn lambda_argument(&self, expr: &Expr) -> Option<(Vec<String>, Expr)> {
        match expr {
            Expr::Lambda { params, body, .. } => Some((params.clone().into(), (**body).clone())),
            Expr::Identifier { name, span } => {
                let known = self.lookup_lambda(name);
                if known.is_none()
                    && let Some((_, ty)) = self.lookup(name)
                {
                    return self.closure_as_lambda(name, ty, *span);
                }
                if known.is_none()
                    && let Some(target) = self.lookup_alias(name)
                {
                    return self.lambda_argument(&crate::en_ident(&target, *span));
                }
                // A *definition* passed where a function is expected --
                // `foldLeft(xs)([])(insertSorted)`, which is how `std.list`'s
                // sort is written. Wrapping it in a lambda that forwards its
                // arguments is what makes it a value here, since this backend
                // has no way to pass one.
                //
                // A lambda bound to the name is called by it as well. Its body
                // means the variables of the place where it was written, and
                // the caller may have others of the same names here.
                let arity = known
                    .map(|index| self.lambdas[index].0.len())
                    .or_else(|| {
                        self.functions
                            .with(name)
                            .next()
                            .map(|(_, info)| info.params.len())
                    })
                    .or_else(|| {
                        self.generic_functions
                            .with(name)
                            .next_back()
                            .map(|generic| generic.params.len())
                    })
                    .or_else(|| {
                        crate::builtin_callable_arity(Self::canonical_builtin_name(name))
                    })?;
                let params: Vec<String> = (0..arity).map(|i| format!("__arg{i}")).collect();
                let arguments = params
                    .iter()
                    .map(|param| Expr::Identifier {
                        name: param.clone(),
                        span: *span,
                    })
                    .collect();
                Some((
                    params,
                    Expr::Call {
                        type_args: Default::default(),
                        callee: Box::new(Expr::Identifier {
                            name: name.clone(),
                            span: *span,
                        }),
                        arguments,
                        span: *span,
                    },
                ))
            }
            // `{ (x) => ... }` and `{x, y => ...}`: a braced block whose only
            // expression is the lambda, which is how a trailing block argument
            // is written.
            Expr::Block { expressions, .. } if expressions.len() == 1 => {
                self.lambda_argument(&expressions[0])
            }
            _ => None,
        }
    }

    /// Stop the program with `message` if `register` holds null.
    fn emit_require_present(&mut self, register: Reg, message: &'static str) {
        self.asm.cmp_imm(register, 0);
        self.emit_report_unless(Cond::Ne, message);
    }

    /// A value whose use needs it to be there. One that may be null stops the
    /// program when it is.
    fn present_expression(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        let ty = self.expression(expr)?;
        let ty = match ty {
            ValueType::Nullable(elem) => elem_value_type(elem),
            // `null` goes anywhere a reference does, so the type does not say
            // that it is not one.
            ValueType::Str | ValueType::Record(_) if may_answer_null(expr) => ty,
            _ => return Ok(ty),
        };
        let message = if ty == ValueType::Str {
            "a string operation was given null"
        } else {
            "null used as a value"
        };
        self.emit_require_present(Reg::X0, message);
        self.emit_unbox_nullable(ty);
        Ok(ty)
    }

    /// The value of a key of a map or an element of a set, which null cannot
    /// be: it stops the program. The type is `Null` if it always is.
    pub(super) fn key_expression(&mut self, expr: &Expr) -> Result<ValueType, Diagnostic> {
        let ty = self.expression(expr)?;
        let present = without_null(ty);
        // The type of a reference does not say that it is there.
        let unknown = matches!(ty, ValueType::Str | ValueType::Record(_)) && may_answer_null(expr);
        if ty != present || ty == ValueType::Null || unknown {
            self.emit_require_present(Reg::X0, NULL_AS_KEY);
        }
        if ty != present {
            self.emit_unbox_nullable(present);
        }
        Ok(present)
    }

    /// `lambda_argument` for an inference in progress, which can also have the
    /// function in one of its own bindings.
    fn function_argument(
        &mut self,
        expr: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<(Vec<String>, Expr)> {
        if let Expr::Identifier { name, span } = expr
            && let Some((_, ty)) = locals.iter().rev().find(|(local, _)| local == name)
        {
            return self.closure_as_lambda(name, *ty, *span);
        }
        if let Some(function) = self.lambda_argument(expr) {
            return Some(function);
        }
        let arity = self.function_arity(expr, locals, depth)?;
        let params: Vec<String> = (0..arity).map(|at| format!("__arg{at}")).collect();
        let arguments: Vec<Expr> = params
            .iter()
            .map(|param| crate::en_ident(param, expr.span()))
            .collect();
        let applied = Expr::Call {
            type_args: Default::default(),
            callee: Box::new(expr.clone()),
            arguments,
            span: expr.span(),
        };
        Some((params, applied))
    }

    /// The type of `a().b().c()` or `c(b(a()))`. Each rule for a call asks for
    /// the types of its receiver and arguments, some of them more than once,
    /// and each answer asks for the ones before it. So the calls among them are
    /// typed first, and names of those types stand for them. They are parts of
    /// this expression, so they need no bound.
    fn type_of_call_chain(
        &mut self,
        call: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        let Expr::Call {
            callee, arguments, ..
        } = call
        else {
            return None;
        };
        let receiver = match callee.as_ref() {
            Expr::FieldAccess { target, .. } => Some(target.as_ref()),
            Expr::Identifier { .. } => None,
            _ => return None,
        };
        let is_call = |part: &Expr| matches!(part, Expr::Call { .. });
        if !receiver.is_some_and(is_call) && !arguments.iter().any(is_call) {
            return None;
        }
        // A call that has a type is not copied: in a chain, each copy would have
        // all of the calls before it.
        let mut bound = Vec::new();
        let mut name_of = |part: &Expr, locals: &mut Vec<(String, ValueType)>| {
            if !is_call(part) {
                return None;
            }
            let ty = self.static_type_under(part, locals, depth)?;
            let name = self.fresh_name();
            let named = crate::en_ident(&name, part.span());
            bound.push((name, ty));
            Some(named)
        };
        let receiver = receiver.and_then(|receiver| name_of(receiver, locals));
        let named: Vec<Option<Expr>> = arguments
            .iter()
            .map(|argument| name_of(argument, locals))
            .collect();
        if bound.is_empty() {
            return None;
        }
        let callee = match (callee.as_ref(), receiver) {
            (Expr::FieldAccess { field, span, .. }, Some(receiver)) => {
                Box::new(Expr::FieldAccess {
                    target: Box::new(receiver),
                    field: field.clone(),
                    span: *span,
                })
            }
            _ => callee.clone(),
        };
        let named = Expr::Call {
            type_args: Default::default(),
            callee,
            arguments: named
                .into_iter()
                .zip(arguments)
                .map(|(named, argument)| named.unwrap_or_else(|| argument.clone()))
                .collect(),
            span: call.span(),
        };
        let known = locals.len();
        locals.extend(bound);
        let ty = self.static_type_under(&named, locals, depth + 1);
        locals.truncate(known);
        ty
    }

    /// The type of mapping `list` through `f`: a list of whatever the lambda's
    /// body produces with its parameter bound to the element type. Inference
    /// only -- nothing is emitted.
    fn mapped_list_type(
        &mut self,
        list: &Expr,
        f: &Expr,
        locals: &mut Vec<(String, ValueType)>,
        depth: u32,
    ) -> Option<ValueType> {
        let elem = match self.static_type_under(list, locals, depth + 1)? {
            ValueType::List(elem) => elem,
            empty @ ValueType::EmptyList => return Some(empty),
            _ => return None,
        };
        let (params, body) = self.function_argument(f, locals, depth)?;
        if params.len() != 1 {
            return None;
        }
        locals.push((params[0].clone(), elem_value_type(elem)));
        let result = self.static_type_under(&body, locals, depth + 1);
        locals.pop();
        list_elem_of(result?).map(ValueType::List)
    }

    /// Compile a call to a lambda-bound name by compiling the lambda's body
    /// here, with its parameters bound to the arguments' slots and types.
    ///
    /// This is why no closure object is needed: the body is compiled in the
    /// caller's frame, so a captured local is simply still in scope. The
    /// parameter slots are released afterwards, so N call sites reuse them
    /// rather than each growing the frame.
    fn emit_inline_lambda_call(
        &mut self,
        index: usize,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let (params, body) = self.lambdas[index].clone();
        if params.len() != arguments.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "this lambda expects {} argument(s) but got {}",
                    params.len(),
                    arguments.len()
                ),
            ));
        }
        // Evaluate the arguments in the caller's scope, before the parameters
        // shadow anything, and park each one in its own slot.
        let mut bound = Vec::with_capacity(params.len());
        let mut argument_roots = 0;
        let generational = self.gc_gen.is_some();
        let saved_offset = self.next_local_offset;
        for argument in arguments {
            let ty = self.expression(argument)?;
            if ty == ValueType::Unit {
                return Err(unsupported(argument.span(), "a unit-typed argument"));
            }
            let offset = self.reserve_locals(8);
            self.store_slot(Reg::X0, offset);
            if generational && is_heap_pointer(ty) {
                // A later argument can collect before the lambda body's
                // scope exists. The scope will still own the eventual pop.
                // The slot holds a RootCell from here, read by `load_slot`.
                self.adopt_temp_cell(offset);
                argument_roots += 1;
            }
            bound.push((offset, ty));
        }
        let frame = self.lambda_envs[index].frame;
        if let Some((name, _)) = self
            .lambda_captures_used(index)
            .into_iter()
            .find(|(name, _)| self.captured_slot(index, name, frame).is_none())
        {
            return Err(unsupported(
                span,
                &format!("a lambda reading `{name}` from a frame it is not compiled in"),
            ));
        }
        self.push_binding_scopes();
        // What the lambda closed over, before its parameters shadow anything.
        self.install_captured_env(index);
        self.scope_root_counts.push(argument_roots);
        for (param, (offset, ty)) in params.iter().zip(bound.iter()) {
            self.bind_slot(param, *ty, *offset);
            // A heap-reference parameter is a root for the body's duration,
            // exactly like a binding of the same type would be.
            if !generational && is_heap_pointer(*ty) {
                self.emit_root_frame_slot(*offset);
            }
        }
        let result = self.expression(&body)?;
        self.pop_binding_scopes();
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // The parameter slots are dead now; let the next call reuse them.
        self.release_locals_to(saved_offset);
        Ok(result)
    }

    /// Widen the slots of any bindings a loop body assigns to, before that
    /// body is compiled.
    ///
    /// A `mutable` takes its type from what is assigned to it, and the
    /// declaration site can settle that for straight-line code. A loop cannot
    /// be settled there: `m = Map#put(m, k, ...)` mentions the loop's own
    /// variable, which does not exist yet at the declaration. So the same
    /// fixpoint is taken again here, with the loop variable bound -- otherwise
    /// the body's *reads* compile against the type the binding started with
    /// (`Map#empty()` is the empty map, and a lookup on one is its fallback),
    /// which is correct on the first turn and wrong on every turn after it.
    fn widen_loop_mutables(&mut self, body: &Expr) {
        let names: Vec<String> = self
            .scopes
            .iter()
            .flatten()
            .map(|(name, _)| name.clone())
            .collect();
        for name in names {
            let mut assigned = Vec::new();
            collect_assignments(body, &name, &mut assigned);
            if assigned.is_empty() {
                continue;
            }
            let Some((slot, current)) = self.lookup(&name) else {
                continue;
            };
            let mut widened = current;
            for _ in 0..4 {
                let mut grew = false;
                for value in &assigned {
                    let mut locals = Vec::new();
                    let Some(ty) = self.static_type_under(value, &mut locals, 0) else {
                        continue;
                    };
                    let Some(merged) = self.merge_types(widened, ty) else {
                        continue;
                    };
                    if merged != widened {
                        widened = merged;
                        grew = true;
                    }
                }
                if !grew {
                    break;
                }
            }
            if widened == current {
                continue;
            }
            // Both the old type and the new one are heap references, so the
            // root the slot already has still covers it.
            for scope in self.scopes.iter_mut().rev() {
                if let Some(entry) = scope.get_mut(&name) {
                    *entry = (slot, widened);
                    break;
                }
            }
        }
    }

    /// Compile the body of a loop, whose turns read what earlier ones wrote.
    fn loop_body(&mut self, body: &Expr) -> Result<(), Diagnostic> {
        self.widen_loop_mutables(body);
        let slots: HashMap<u32, (String, ValueType)> = self
            .scopes
            .iter()
            .flatten()
            .map(|(name, (slot, ty))| (*slot, (name.clone(), *ty)))
            .collect();
        self.loops += 1;
        self.statement(body)?;
        self.loops -= 1;
        // A call in the body picks from the functions known when it was
        // compiled. One the body itself makes out of what the last turn left
        // would be taken for one of those.
        let changed = self.scopes.iter().flatten().find_map(|(_, (slot, now))| {
            let (name, before) = slots.get(slot)?;
            (before != now && self.more_functions(*before, *now, 0)).then_some(name)
        });
        match changed {
            Some(name) => Err(unsupported(
                body.span(),
                &format!("a loop that builds up functions in `{name}`, whose type is not known"),
            )),
            None => Ok(()),
        }
    }

    /// Whether a value of type `now` can hold a function that one of type
    /// `before` could not.
    fn more_functions(&self, before: ValueType, now: ValueType, depth: u32) -> bool {
        let more = |before: &ValueType, now: &ValueType| {
            before != now && self.more_functions(*before, *now, depth + 1)
        };
        let elements =
            |before: ListElem, now: ListElem| more(&elem_value_type(before), &elem_value_type(now));
        if depth > 8 {
            return false;
        }
        match (before, now) {
            (ValueType::Closure(before), ValueType::Closure(now)) => before != now,
            (ValueType::List(before), ValueType::List(now))
            | (ValueType::Set(before), ValueType::Set(now))
            | (ValueType::Nullable(before), ValueType::Nullable(now)) => elements(before, now),
            (ValueType::Map(_, before), ValueType::Map(_, now)) => elements(before, now),
            (ValueType::Record(before), ValueType::Record(now)) => {
                let fields = |record: u32| self.records[record as usize].fields.iter();
                fields(before)
                    .zip(fields(now))
                    .any(|((_, before), (_, now))| more(before, now))
            }
            (ValueType::Enum(before), ValueType::Enum(now)) => {
                let payloads = |shape: u32| self.enum_shapes[shape as usize].1.iter().flatten();
                payloads(before)
                    .zip(payloads(now))
                    .any(|(before, now)| more(before, now))
            }
            _ => false,
        }
    }

    /// The generator's state cell, reserved on first use so a program that
    /// never asks for a random number carries no data section for one.
    fn emit_random_state_address(&mut self) {
        if self.gc_gen.is_some() {
            let offset = crate::gc_codegen::production::thread_offsets().random as u32;
            self.asm.mutator_field_address(Reg::X1, offset);
        } else {
            let state = self.random_state_cell();
            self.asm
                .shared()
                .mov_data_addr(portable_asm::Reg::V1, state);
        }
    }

    fn random_state_cell(&mut self) -> Address<M> {
        self.shared_cell(crate::machine::SharedCell::RandomState)
    }

    /// The name an `extension (this: T) { ... }` block is keyed by, worked out
    /// from what the receiver's type turns out to be. Typing it emits nothing,
    /// so asking costs only the inference.
    fn extension_type_key_of(&mut self, receiver: &Expr) -> Option<String> {
        let ty = self.static_type_under(receiver, &mut Vec::new(), 0)?;
        self.extension_type_key(ty)
    }

    /// The function a method an extension declares on more than one type
    /// stands for, for a receiver of type `ty`.
    fn extension_method_for(&self, ty: ValueType, method: &str, arity: usize) -> Option<String> {
        let mangled = format!("__ext_{}_{method}", self.extension_type_key(ty)?);
        self.binding_query(generator_object::BindingFact::Function(arity), &mangled)
            .then_some(mangled)
    }

    fn extension_type_key(&self, ty: ValueType) -> Option<String> {
        let ty = match ty {
            ValueType::Nullable(elem) => elem_value_type(elem),
            _ => ty,
        };
        Some(match ty {
            ValueType::Str => "String".to_string(),
            ValueType::Int => "Int".to_string(),
            ValueType::Bool => "Boolean".to_string(),
            ValueType::Double => "Double".to_string(),
            ValueType::List(_) | ValueType::EmptyList => "List".to_string(),
            ValueType::Set(_) | ValueType::EmptySet => "Set".to_string(),
            ValueType::Map(..) | ValueType::EmptyMap => "Map".to_string(),
            ValueType::Enum(shape) => {
                let (enum_index, _) = self.enum_shapes.get(shape as usize)?;
                self.generic_enums.get(*enum_index)?.0.clone()
            }
            ValueType::Record(index) => self.records.get(index as usize)?.name.clone(),
            _ => return None,
        })
    }

    /// Is there a definition of this name that takes this many arguments,
    /// concrete or generic? Asked before turning a method call into one.
    fn function_exists(&self, name: &str, arity: usize) -> bool {
        self.functions
            .with(name)
            .any(|(_, info)| info.params.len() == arity)
            || self
                .generic_functions
                .with(name)
                .any(|generic| generic.params.len() == arity)
    }

    fn function_call(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<ValueType, Diagnostic> {
        let in_tail_position = self.tail.take(arguments);
        // rposition: a later (user) definition shadows an earlier
        // (prelude) one.
        //
        // Typeclass instances break the one-name-one-function assumption:
        // `instance Show<Int>` and `instance Show<String>` both declare
        // `show`, and which one a call means is decided by the argument's
        // type. So when a name has several definitions, prefer the one whose
        // parameters accept the arguments -- typed without emitting code, so
        // the choice happens before any argument is compiled. A single
        // definition keeps the old path exactly, and an unresolvable
        // overload falls back to the innermost one, whose parameter check
        // then produces the diagnostic.
        let candidates: Vec<usize> = self.functions.places(name).collect();
        let Some(&fallback) = candidates.last() else {
            // No concrete definition: a def whose signature was not fully
            // annotated is compiled per call site instead.
            if let Some(generic) = self
                .generic_functions
                .places(name)
                .rev()
                .find(|place| self.generic_functions[*place].params.len() == arguments.len())
            {
                self.tail.restore(in_tail_position, arguments);
                return self.emit_generic_function_call(generic, arguments, span);
            }
            return Err(unsupported(span, &format!("function `{name}`")));
        };
        let index = if candidates.len() == 1 {
            fallback
        } else {
            let argument_types: Vec<Option<ValueType>> =
                arguments.iter().map(|a| self.static_type_of(a)).collect();
            let accepted = candidates.iter().rev().copied().find(|&candidate| {
                let params = &self.functions[candidate].1.params;
                params.len() == arguments.len()
                    && params
                        .iter()
                        .zip(argument_types.iter())
                        .all(|((_, expected), actual)| {
                            actual.is_some_and(|actual| assignable(actual, *expected))
                        })
            });
            match accepted {
                Some(index) => index,
                // No concrete overload accepts these arguments. One of the
                // instances may still be the answer without being concrete:
                // `instance Show<List<'a>>` declares its `show` over a type
                // variable, so it is compiled per call site like any other
                // signature that is not fully annotated.
                None => {
                    if let Some(generic) = self.generic_functions.places(name).rev().find(|place| {
                        self.generic_functions[*place].params.len() == arguments.len()
                    }) {
                        self.tail.restore(in_tail_position, arguments);
                        return self.emit_generic_function_call(generic, arguments, span);
                    }
                    fallback
                }
            }
        };
        if !in_tail_position && let Some(ty) = self.call_written_out(name, arguments, span, None)? {
            return Ok(ty);
        }
        let (label, params, ret) = {
            let info = &self.functions[index].1;
            (info.label, info.params.clone(), info.ret)
        };
        if arguments.len() != params.len() {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "{name} expects {} {} but got {}",
                    params.len(),
                    if params.len() == 1 {
                        "argument"
                    } else {
                        "arguments"
                    },
                    arguments.len()
                ),
            ));
        }
        // Each evaluated argument waits on the machine stack while the
        // remaining ones are evaluated, and those can allocate -- so a
        // heap-reference argument is parked as a root for that window, the
        // same discipline every other multi-operand site follows.
        let mut rooted = Vec::with_capacity(arguments.len());
        let body = self.functions[index].1.body.clone();
        let names: Vec<String> = params.iter().map(|(name, _)| name.clone()).collect();
        let in_registers = self.travels_in_registers(&names, &body);
        for (position, (argument, (_, expected))) in arguments.iter().zip(&params).enumerate() {
            if in_registers
                && let Some((late, ty)) = self.late_argument(argument, &arguments[position + 1..])
                && ty == *expected
            {
                rooted.push(late);
                continue;
            }
            let ty = self.expression(argument)?;
            let ty = self.unbox_nullable_for(ty, *expected);
            let ty = self.narrow_record(ty, *expected);
            if !self.fits(ty, *expected) {
                return Err(unsupported(argument.span(), "an argument of this type"));
            }
            self.push_argument(is_heap_pointer(ty), &mut rooted);
        }
        let globals = self.push_globals([(names.as_slice(), &*body)], in_registers, &mut rooted);
        self.settle_globals(index, globals, span)?;
        if in_tail_position && self.emit_tail_call(label, &rooted, ret) {
            self.pending.push(index);
            return Ok(ret);
        }
        self.emit_call_with_pushed(label, &rooted);
        self.pending.push(index);
        Ok(ret)
    }

    /// Whether a function returns so soon that the collector can wait for it.
    /// Callers then need no cells for what they use after the call. One that
    /// calls no other function does; its loops ask the collector themselves.
    fn is_soon_done(&self, name: &str, body: &Expr) -> bool {
        // They follow the levels of a tree, or a chain that is short unless
        // someone can foresee how keys are hashed.
        const SHORT: [&str; 8] = [
            "klassicSmallFind",
            "klassicChainFind",
            "klassicTableNumber",
            "klassicSmallItem",
            "klassicChainItem",
            "klassicTableFind",
            "klassicTreeChange",
            "klassicTreeFill",
        ];
        fn calls_functions(expr: &Expr, known: &impl Fn(&str) -> bool) -> bool {
            let here = match expr {
                Expr::Call { callee, .. } => {
                    !matches!(callee.as_ref(), Expr::Identifier { name, .. }
                        if name.starts_with("__") && !known(name))
                }
                _ => false,
            };
            here || crate::expr_walk::children(expr).any(|child| calls_functions(child, known))
        }
        let is_table_function = name
            .split_once('#')
            .is_some_and(|(name, _)| SHORT.contains(&name));
        let known = |name: &str| self.functions.has(name) || self.generic_functions.has(name);
        is_table_function || !calls_functions(body, &known)
    }

    /// Emit one collected function: prologue saves the frame record
    /// and binds parameters to frame-pointer slots, the body is a
    /// single expression whose value stays in x0.
    fn emit_function(
        &mut self,
        index: usize,
        session: crate::BuildSession<'_>,
        config: crate::NativeCompilerConfig,
    ) -> Result<(), Diagnostic> {
        let (label, params, lambda_params, dict_params, capture_params, globals, ret, body) = {
            let info = &self.functions[index].1;
            (
                info.label,
                info.params.clone(),
                info.lambda_params.clone(),
                info.dict_params.clone(),
                info.capture_params.clone(),
                info.global_params.clone().unwrap_or_default(),
                info.ret,
                info.body.clone(),
            )
        };
        self.next_frame_id += 1;
        let saved_frame = std::mem::replace(&mut self.frame_id, self.next_frame_id);
        let name = self.debug_name(body.span(), &self.functions[index].0);
        let name_span = name.1.unwrap_or(body.span());
        self.debug_function(name.0.clone(), name.1, Frame::Unknown);
        let outer_function = self.begin_traced_function(name);
        let saved_captures = std::mem::take(&mut self.capture_slots);
        let saved_exits = std::mem::take(&mut self.exits);
        let saved_emitting = self.emitting.replace(body.span());
        let saved_loops = std::mem::take(&mut self.loops);
        let own_name = self.functions[index]
            .0
            .split('#')
            .next()
            .unwrap_or_default();
        let own_name = std::iter::once(own_name.to_owned()).collect();
        let is_recursive = crate::expr_references_any_name(&body, &own_name);
        let saved_recursive = std::mem::replace(&mut self.is_recursive, is_recursive);
        self.room_to_write_out = generator_inline::IN_FUNCTION;
        self.asm.align(16);
        self.begin_flow(label);
        self.asm.bind(label);
        self.asm.push_frame_record();
        let pushed = self.asm.code_end();
        self.asm.mark_function();
        self.asm.check_stack();
        let frame_patch = self.asm.sub_sp_placeholder();
        let reserved = self.asm.code_end();
        self.asm.mov_fp_sp();
        let ready = self.asm.code_end();

        let saved_cells = std::mem::take(&mut self.cell_slots);
        let saved_temps = std::mem::take(&mut self.temp_cells);
        self.push_binding_scopes();
        let roots_below = self.scope_root_counts.iter().sum();
        self.scope_root_counts.push(0);
        for (param, lambda) in &lambda_params {
            self.bind_scoped_lambda(param, *lambda);
        }
        for (param, fields) in &dict_params {
            self.bind_scoped_dict(param, fields.clone());
        }
        let saved_offset = self.next_local_offset;
        let saved_max = self.max_local_offset;
        // Slots are frame offsets, and every function starts its frame at the
        // same place -- so a slot matched in one function has the same offset
        // as an unrelated slot in the next, and the widening guard read it as
        // "already matched". The set belongs to one activation of one body.
        let saved_matched = std::mem::take(&mut self.matched_enum_slots);
        let saved_parts = std::mem::take(&mut self.parts);
        let saved_boxed = std::mem::take(&mut self.boxed_mutable_slots);
        let saved_mutable = std::mem::take(&mut self.mutable_slots);
        let saved_borrowed = std::mem::take(&mut self.borrowed_slots);
        self.next_local_offset = 0;
        self.max_local_offset = 0;
        self.debug.receiving = Some((name_span, true));
        self.emit_receive_arguments(&params, &capture_params, &globals);
        self.debug.receiving = None;
        if !self.is_soon_done(&self.functions[index].0, &body) {
            self.emit_gen_mutator_poll();
        }
        self.emit_look(CallKind::Begin);
        let saved_tail = std::mem::replace(
            &mut self.tail,
            TailCalls::of_function(&body, ret, roots_below),
        );
        // The way out of the function is at its last character.
        let end = body.span().end;
        let outer_site = self.error_site_at(Span::new(end.saturating_sub(1), end));
        let outer_site = std::mem::replace(&mut self.error_site, outer_site);
        let body_ty = self.compile_body(index, &body, session, config)?;
        self.error_site = outer_site;
        if !matches!(*body, Expr::Block { .. }) {
            self.emit_look_after(body.span());
        }
        let tail = std::mem::replace(&mut self.tail, saved_tail);
        self.pop_binding_scopes();
        // Drop this activation's roots before returning; the result is in
        // x0, which the pop helper preserves.
        let roots = self.scope_root_counts.pop().expect("emitter root scope");
        self.drop_frame_roots(roots);
        // The body is compiled, so the frame's real size is known: fill in the
        // reservation and take it back down the same amount.
        let frame_size = frame_bytes(self.max_local_offset);
        if frame_size >= FRAME_LIMIT {
            return Err(unsupported(body.span(), "this many local variables"));
        }
        self.asm.patch_sub_sp(frame_patch, frame_size);
        self.end_traced_function(outer_function, frame_size);
        self.debug_frame(Frame::Called {
            pushed,
            reserved,
            ready,
            slots: frame_size,
        });
        self.next_local_offset = saved_offset;
        self.max_local_offset = saved_max;
        self.parts = saved_parts;
        self.matched_enum_slots = saved_matched;
        self.boxed_mutable_slots = saved_boxed;
        self.mutable_slots = saved_mutable;
        self.borrowed_slots = saved_borrowed;
        self.cell_slots = saved_cells;
        debug_assert!(self.temp_cells.is_empty());
        self.temp_cells = saved_temps;
        self.frame_id = saved_frame;
        self.capture_slots = saved_captures;
        self.exits = saved_exits;
        self.emitting = saved_emitting;
        self.loops = saved_loops;
        self.is_recursive = saved_recursive;
        // A body narrower than the registered return type is fine: two shapes
        // of one enum have the same representation, and the wider one is what
        // callers were told. Merging is how "narrower" is decided, since what a
        // shape knows lives in a table here.
        let body_ty = self.unbox_nullable_for(body_ty, ret);
        if !self.fits(body_ty, ret) {
            return Err(unsupported(
                body.span(),
                "a function body of a different type than its return annotation",
            ));
        }

        if frame_size > 0 {
            self.asm.add_sp_imm(frame_size);
        }
        self.asm.pop_frame_record();
        self.asm.ret();
        self.emit_tail_exits(tail, frame_size);
        Ok(())
    }

    /// Render a `println` argument that is a compile-time literal to
    /// the line it prints. Doubles go through Rust's `f64`
    /// Display, whose text the run-time formatter gives as well.
    fn literal_line(argument: &Expr) -> Result<Option<String>, Diagnostic> {
        match argument {
            Expr::String { value, .. } => Ok(Some(format!("{value}\n"))),
            Expr::Double { value, .. } => Ok(Some(format!("{}\n", format_double(*value)))),
            _ => Ok(None),
        }
    }

    fn println_call(&mut self, arguments: &[Expr], span: Span) -> Result<(), Diagnostic> {
        if arguments.len() != 1 {
            return Err(Diagnostic::compile(
                span,
                format!("println expects 1 argument but got {}", arguments.len()),
            ));
        }
        let argument = &arguments[0];
        if let Some(line) = Self::literal_line(argument)? {
            self.emit_native_output(STDOUT_FD, line.as_bytes());
            return Ok(());
        }
        if let Some(number) = self.static_double_of(argument) {
            let line = format!("{}\n", format_double(number));
            self.emit_native_output(STDOUT_FD, line.as_bytes());
            return Ok(());
        }
        match self.expression(argument)? {
            ValueType::Never => {} // the program has stopped
            ValueType::Int => self.emit_print_int_line(),
            ty => {
                self.emit_value_to_str(ty, "printing", argument.span())?;
                self.emit_print_line(STDOUT_FD);
            }
        }
        Ok(())
    }

    fn statement(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        if self.at_top_level() {
            self.room_to_write_out = generator_inline::IN_FUNCTION;
        }
        let site = self.error_site_at(expr.span());
        let outer = std::mem::replace(&mut self.error_site, site);
        self.debug_line(Some(self.error_site.span));
        let locals = self.next_local_offset;
        let result = if self.computing.is_some() {
            // Nothing in there is a reference to root.
            self.statement_inner(expr)
        } else if let Some(done) = self.computing_loop(expr).transpose() {
            done
        } else if matches!(
            expr,
            Expr::If { .. } | Expr::While { .. } | Expr::ExitTarget { .. }
        ) {
            self.with_deferred_cells(|emitter| emitter.statement_inner(expr))
        } else {
            self.statement_inner(expr)
        };
        // These declare nothing for the statements after them, so what they
        // kept in the frame is of no more use. A long program has more of them
        // than a frame has room for.
        if matches!(
            expr,
            Expr::Call { .. }
                | Expr::If { .. }
                | Expr::While { .. }
                | Expr::Foreach { .. }
                | Expr::Match { .. }
        ) {
            self.release_locals_to(locals);
        }
        if does_something(expr) {
            self.emit_look(CallKind::Look);
        }
        self.error_site = outer;
        self.debug_line(Some(self.error_site.span));
        result
    }

    fn with_deferred_cells<T>(
        &mut self,
        emit: impl FnOnce(&mut Self) -> Result<T, Diagnostic>,
    ) -> Result<T, Diagnostic> {
        let depth = self.cell_scope_bases.len();
        if self.gc_gen.is_none()
            || self
                .deferred_cells
                .as_ref()
                .is_some_and(|cells| cells.depth == depth)
        {
            return emit(self);
        }
        // A declaration in the enclosing scope gets one cell even if its
        // initializer is conditional or runs on every iteration. Discover
        // these roots while emitting the body, then wire up the entry jump.
        let mut held = self.held_here();
        let entry = self.asm.jump_placeholder();
        let body = self.asm.new_label();
        self.asm.bind(body);
        // The code that the jump leads to keeps x0.
        held.slots.retain(|(register, _)| *register == Reg::X0);
        self.hold_on(held);
        let id = self.tail.open_deferral();
        let outer = self.deferred_cells.replace(DeferredCells {
            id,
            depth,
            roots: Vec::new(),
        });
        let result = emit(self);
        let cells =
            std::mem::replace(&mut self.deferred_cells, outer).expect("deferred root cells");
        self.tail.close_deferral(cells.id, cells.roots.len());
        let result = result?;
        if !cells.roots.is_empty() {
            let init = self.asm.new_label();
            let done = self.asm.new_label();
            self.asm.patch_jump(entry, init);
            self.asm.branch(done, BranchKind::Unconditional);
            self.asm.bind(init);
            self.asm.push(Reg::X0);
            self.asm.mov_imm64(Reg::X0, 0);
            for slot in cells.roots {
                self.asm.store_local(Reg::X0, slot.offset);
                self.emit_open_root(slot);
            }
            self.asm.pop(Reg::X0);
            self.asm.branch(body, BranchKind::Unconditional);
            self.asm.bind(done);
        }
        Ok(result)
    }

    fn statement_inner(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        match expr {
            Expr::Block { expressions, .. } => {
                let exports = std::mem::take(&mut self.library_exports);
                self.push_binding_scopes();
                self.scope_root_counts.push(0);
                self.collect_block_widenings(expressions);
                for (at, expression) in expressions.iter().enumerate() {
                    self.declares_parts =
                        self.is_declared_in_parts(expression, &expressions[at + 1..]);
                    self.statement(expression)?;
                }
                // Exported functions have no caller yet. Derive the hidden
                // argument list before leaving the module initialization
                // frame. Late arguments only record slots and never emit a call.
                for index in exports {
                    let info = &self.functions[index].1;
                    let params: Vec<_> = info.params.iter().map(|(name,_)| name.clone()).collect();
                    let body = info.body.clone();
                    let globals = self.push_globals([(params.as_slice(), &*body)], true, &mut Vec::new());
                    self.settle_globals(index, globals, body.span())?;
                    self.pending.push(index);
                }
                self.pending_widenings.pop();
                self.pop_binding_scopes();
                let roots = self.scope_root_counts.pop().expect("emitter root scope");
                self.drop_frame_roots(roots);
                Ok(())
            }
            // Declarations have no runtime effect in the current
            // subset; calling a declared function is rejected at the
            // call site.
            // A typeclass declaration is type-level only, and an instance's
            // methods were already collected as functions, so neither emits
            // code here.
            // An enum declaration is likewise type-level by the time it gets
            // here: the lowering has already turned its constructors and
            // matches into records and calls.
            Expr::ModuleHeader { .. }
            | Expr::Import { .. }
            | Expr::DefDecl { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeAlias { .. }
            | Expr::TypeClassDeclaration { .. }
            // A proof is checked before any backend runs (`analyze_proofs`,
            // and the --warn-trust / --deny-trust flags act there), so by the
            // time it reaches codegen it produces no code -- exactly like the
            // declarations above it.
            | Expr::AxiomDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::PegRuleBlock { .. } => Ok(()),
            Expr::VarDecl {
                name,
                value,
                mutable,
                annotation,
                ..
            } => {
                // Remember a string literal's text for the builtins that need
                // it at compile time, and forget any older binding of this name
                // so a shadowing one does not inherit the wrong text.
                {
                    // A `mutable` may hold another text by the time it is read.
                    let literal = match value.as_ref() {
                        Expr::String { value, .. } if !*mutable => Some(value.clone()),
                        _ => None,
                    };
                    let scope = self
                        .literal_strings
                        .last_mut()
                        .expect("emitter literal scope");
                    match literal {
                        Some(text) => scope.insert(name.clone(), text),
                        None => scope.remove(name),
                    };
                }
                {
                    let folded = if *mutable {
                        None
                    } else {
                        self.static_double_of(value)
                    };
                    let scope = self
                        .literal_doubles
                        .last_mut()
                        .expect("emitter literal scope");
                    match folded {
                        Some(number) => scope.insert(name.clone(), number),
                        None => scope.remove(name),
                    };
                }
                if self.emit_closure_capture(name, value)? {
                    return Ok(());
                }
                // A function that can be assigned another one is a value.
                let fixed = !*mutable;
                // `val f = (x) => ...`: bind the name to the lambda body
                // instead of to a slot. There is nothing to store -- the body
                // is compiled at each call site, where the parameter types
                // are known from the arguments.
                if fixed && let Expr::Lambda { params, body, .. } = value.as_ref() {
                    let index = self.intern_lambda(params.clone().into(), body.as_ref().clone());
                    self.bind_lambda(name, index);
                    return Ok(());
                }
                // `val add3 = adder(3)` where `adder` returns a lambda. The
                // lambda has no runtime representation, so what is bound here
                // is the lambda *plus* the arguments it closed over, each
                // materialised into a slot of this frame. Currying and
                // partial application are ordinary in this language, and
                // without this a returned lambda could only be called on the
                // spot.
                if fixed && let Some(index) = self.returned_lambda_binding(value)? {
                    self.bind_lambda(name, index);
                    return Ok(());
                }
                // `val Show_Int_dict = record { show: (x: Int) => ... }`: a
                // record whose fields are all lambdas is the dictionary-passing
                // shape, and like a lambda it lives only at compile time --
                // the name is bound to its field-to-lambda mapping and
                // `dict.show(x)` compiles the body at the call.
                // `val sub = substring`: a bare name on the right that is not
                // a value in this backend -- a builtin or a function -- becomes
                // an alias resolved at each call.
                if fixed
                    && let Expr::Identifier { name: target, .. } = value.as_ref()
                    && self.lookup(target).is_none()
                    && self.lookup_lambda(target).is_none()
                    && self.lookup_dict(target).is_none()
                    // A nullary constructor is a value, not another name.
                    && self.enum_variant(target).is_none()
                {
                    let target = self.lookup_alias(target).unwrap_or_else(|| target.clone());
                    // One for a function of the program is a function that
                    // calls it: what that reads is known by the function's
                    // name, and a lambda with this name in it can go anywhere.
                    let is_defined = self.functions.has(&target)
                        || self
                            .generic_functions.has(&target);
                    if !self.at_top_level()
                        && is_defined
                        && let Some((params, body)) =
                            self.lambda_argument(&crate::en_ident(&target, value.span()))
                    {
                        let index = self.intern_lambda(params, body);
                        self.bind_lambda(name, index);
                        return Ok(());
                    }
                    self.bind_alias(name, target);
                    return Ok(());
                }
                if let Expr::RecordLiteral { fields, .. } = value.as_ref()
                    && !fields.is_empty()
                    && fields
                        .iter()
                        .all(|(_, value)| matches!(value, Expr::Lambda { .. }))
                {
                    let mapping = self
                        .dict_value_of(value)
                        .expect("a record of lambdas is a dictionary");
                    self.bind_scoped_dict(name, mapping);
                    return Ok(());
                }
                // ...and so is a call that answers with one, which is how a
                // dictionary parameterised by another is bound to a name.
                if matches!(value.as_ref(), Expr::Call { .. })
                    && let Some(mapping) = self.dict_value_of(value)
                {
                    self.bind_scoped_dict(name, mapping);
                    return Ok(());
                }
                if std::mem::take(&mut self.declares_parts) && self.declare_in_parts(name, value)? {
                    return Ok(());
                }
                // A unit-typed binding holds nothing worth storing, but the
                // name still has to exist: `val t = thread(...)` is how a
                // thread is written even when the handle is unused, and since
                // an assignment became unit-typed there is a second way to
                // reach one. The slot is written like any other -- the value
                // in x0 is zero -- so nothing downstream needs a special case.
                let boxed = *mutable
                    && (self.shares_mutable(name)
                        || (self.at_top_level() && self.shared_globals.contains(name)));
                if annotation.is_none()
                    && !boxed
                    && let Some(slot) = self.declare_double(name, value)?
                {
                    self.bind_local(name, ValueType::Double, slot);
                    self.bind_global(name, ValueType::Double, slot);
                    if *mutable {
                        self.mutable_slots.insert(slot);
                    }
                    return Ok(());
                }
                let ty = self.expression(value)?;
                // A `mutable` slot has to hold everything that will be
                // assigned to it, not just what it starts as: `mutable c =
                // Nil` followed by `c = Cons(v, c)` starts as an enum shape
                // that carries nothing and ends as one that does. The
                // assignments are already in the tree, so the slot's type is
                // the merge of them all.
                let initial = ty;
                let ty = self.widened_mutable_type(name, ty);
                let ty = match annotation {
                    // An array changes in place, whatever its name is.
                    Some(annotation) if *mutable || self.array_element(ty).is_some() => {
                        self.declared_mutable_type(annotation, ty)
                    }
                    _ => ty,
                };
                self.unbox_nullable_for(initial, ty);
                if boxed {
                    self.emit_box_binding(ty);
                }
                let in_register = if is_boxed_scalar(ty) && !boxed {
                    self.slot_in_register(name, ty)
                } else {
                    None
                };
                let offset = match in_register {
                    Some(slot) => {
                        self.store_slot(Reg::X0, slot);
                        slot
                    }
                    None => self.store_scoped_value(is_heap_pointer(ty) || boxed),
                };
                self.bind_local(name, ty, offset);
                self.bind_global(name, ty, offset);
                if boxed {
                    self.boxed_mutable_slots.insert(offset);
                } else if *mutable {
                    self.mutable_slots.insert(offset);
                }
                Ok(())
            }
            Expr::Assign { name, value, span } => {
                let Some((offset, expected)) = self.lookup(name) else {
                    return Err(unsupported(*span, &format!("assignment to `{name}`")));
                };
                if let Some(Home::Double(home)) = self.homes.get(&offset).copied()
                    && self.is_double(value)
                {
                    return self.double_into(value, home);
                }
                if self.is_below_bound(offset) && is_step(expr, name) {
                    let home = self.slot_register(offset, Reg::X0);
                    self.asm.add_reg_imm(home, home, 1);
                    return Ok(());
                }
                let ty = self.expression(value)?;
                let ty = self.unbox_nullable_for(ty, expected);
                // A slot typed for everything assigned to it accepts a value
                // that is narrower than it: two shapes of one enum have the
                // same representation, and the slot was widened to hold both.
                let mut fits = self.fits(ty, expected);
                // A slot the declaration could not type for everything -- the
                // value assigned to it mentions a name that was not in scope
                // yet, a `foreach` binding say -- can still widen here, as long
                // as nothing has matched on it. A match settles which arms are
                // reachable from the shape it saw, so widening after one would
                // leave that decision behind.
                if !fits
                    && !self.matched_enum_slots.contains(&offset)
                    && let Some(merged) = self.merge_types(ty, expected)
                    && is_kept_alike(ty, merged)
                    && is_kept_alike(expected, merged)
                {
                    if self.borrowed_slots.contains(&offset) {
                        return Err(unsupported(
                            *span,
                            &format!("a function that settles the type of `{name}`"),
                        ));
                    }
                    // A lambda expanded here has its own entry for the slot.
                    for scope in &mut self.scopes {
                        for entry in scope.values_mut().filter(|entry| entry.0 == offset) {
                            entry.1 = merged;
                        }
                    }
                    fits = true;
                }
                if !fits {
                    return Err(unsupported(*span, "assignment changing a type"));
                }
                if self.boxed_mutable_slots.contains(&offset) {
                    self.asm.push(Reg::X0);
                    self.load_binding(offset);
                    self.asm.mov_reg(Reg::X1, Reg::X0);
                    self.asm.pop(Reg::X0);
                    if is_heap_pointer(expected) {
                        self.emit_gc_store_field(Reg::X1, 0, Reg::X0);
                    } else {
                        self.asm.shared().atomic_store_release(
                            portable_asm::Reg::V1,
                            portable_asm::Reg::V0,
                        );
                    }
                } else {
                    self.store_slot(Reg::X0, offset);
                }
                Ok(())
            }
            Expr::While {
                condition, body, ..
            } => {
                if self.static_condition(condition, &mut Vec::new(), 0) == Some(false) {
                    return Ok(());
                }
                if self.computing.is_some() {
                    return self.computing_while(condition, body);
                }
                let loop_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                if self.computing.is_some() {
                    self.asm.align(32);
                }
                self.asm.bind(loop_label);
                self.emit_gen_mutator_poll();
                // The condition reads what the last turn assigned, too.
                self.widen_loop_mutables(body);
                self.loops += 1;
                self.emit_branch_unless(condition, end_label)?;
                self.loops -= 1;
                self.loop_body(body)?;
                self.asm.branch(loop_label, BranchKind::Unconditional);
                self.asm.bind(end_label);
                Ok(())
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                match (
                    self.static_condition(condition, &mut Vec::new(), 0),
                    else_branch,
                ) {
                    (Some(true), _) => return self.statement(then_branch),
                    (Some(false), Some(else_branch)) => return self.statement(else_branch),
                    (Some(false), None) => return Ok(()),
                    (None, _) => {}
                }
                let else_label = self.asm.new_label();
                let end_label = self.asm.new_label();
                self.emit_branch_unless(condition, else_label)?;
                self.statement(then_branch)?;
                self.asm.branch(end_label, BranchKind::Unconditional);
                self.asm.bind(else_label);
                if let Some(else_branch) = else_branch {
                    self.statement(else_branch)?;
                }
                self.asm.bind(end_label);
                Ok(())
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                span,
            } => self.emit_foreach(binding, iterable, body, *span),
            Expr::Call {
                callee, arguments, ..
            } if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "println") => {
                self.println_call(arguments, expr.span())
            }
            other => {
                // An expression in statement position: evaluate for
                // effect (the subset's expressions are pure, but a
                // discarded value is harmless and keeps parity with
                // the x86_64 backend).
                self.expression(other)?;
                Ok(())
            }
        }
    }
}

struct DeferredCells {
    /// Tells this run apart from the others of one function.
    id: usize,
    depth: usize,
    roots: Vec<RootSlot>,
}

/// Register every monomorphic, fully annotated top-level record
/// declaration. Two passes so records can reference each other in any
/// order; declarations the subset cannot type (generics, function
/// fields) are skipped and produce a use-site diagnostic instead.
fn collect_records<M: Machine>(expr: &Expr, emitter: &mut Emitter<M>) {
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    // Pass 1: names, so field annotations can reference any record.
    for expression in expressions {
        if let Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            ..
        } = expression
            && !type_params.is_empty()
        {
            // No single layout, so nothing is registered yet: an instantiation
            // is interned when one is named.
            emitter.generic_records.push(GenericRecord {
                name: name.clone(),
                params: type_params.clone().into(),
                fields: fields
                    .iter()
                    .map(|field| {
                        (
                            field.name.clone(),
                            field
                                .annotation
                                .as_ref()
                                .map(|annotation| annotation.text.clone())
                                .unwrap_or_default(),
                        )
                    })
                    .collect(),
            });
        }
        if let Expr::RecordDeclaration {
            name, type_params, ..
        } = expression
            && type_params.is_empty()
        {
            // Provisionally usable so pass 2 can resolve mutual
            // references; refined below.
            emitter.records.push(RecordInfo {
                declared: Vec::new(),
                name: name.clone(),
                fields: Vec::new(),
                usable: true,
            });
        }
    }
    // Generic enums are not lowered by the shared pass, so their declarations
    // are still here: remember the variants in order, since that order is the
    // tag every value carries.
    for expression in expressions {
        // Every declaration that is still here is one the shared pass did not
        // lower -- a generic enum, or one whose payload names an applied type
        // like `List<Json>`. Either way this backend compiles it itself.
        if let Expr::EnumDeclaration {
            name,
            type_params,
            variants,
            ..
        } = expression
        {
            let enum_index = emitter.generic_enums.len();
            // Backwards: of two cases with one name, the first counts.
            for (tag, variant) in variants.iter().enumerate().rev() {
                let place = (enum_index, tag, variant.params.len());
                emitter.enum_variants.insert(variant.name.clone(), place);
            }
            emitter.generic_enums.push((
                name.clone(),
                variants
                    .iter()
                    .map(|variant| (variant.name.clone(), variant.params.len()))
                    .collect(),
            ));
            emitter.enum_annotations.push(
                variants
                    .iter()
                    .map(|variant| {
                        variant
                            .params
                            .iter()
                            .map(|(_, annotation)| annotation.text.clone())
                            .collect()
                    })
                    .collect(),
            );
            // Only an enum with no parameters has one shape for every value.
            emitter.canonical_enum_shapes.push(None);
            emitter.enum_is_generic.push(!type_params.is_empty());
            emitter.enum_type_params.push(type_params.clone().into());
        }
    }
    // Pass 2: field types; undecodable declarations are marked
    // unusable (indices must stay stable).
    for expression in expressions {
        let Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            span,
        } = expression
        else {
            continue;
        };
        if !type_params.is_empty() {
            continue;
        }
        let mut typed = Vec::with_capacity(fields.len());
        let mut usable = true;
        for field in fields {
            let Some(annotation) = &field.annotation else {
                usable = false;
                break;
            };
            let Some(ty) = emitter.held_type(&annotation.text, *span) else {
                usable = false;
                break;
            };
            typed.push((field.name.clone(), ty));
        }
        let index = emitter
            .records
            .places(name)
            .next()
            .expect("registered in pass 1");
        emitter.records[index].fields = typed;
        emitter.records[index].declared =
            fields.iter().map(|field| field.declared.clone()).collect();
        emitter.records[index].usable = usable;
        // A declaration whose field types cannot be written down -- `name: *`,
        // say -- has no layout of its own, but its *constructor* pins every
        // field down. So it is remembered the way a generic declaration is, and
        // instantiated from the arguments when one is built.
        if !usable {
            emitter.generic_records.push(GenericRecord {
                name: name.clone(),
                params: Vec::new(),
                fields: fields
                    .iter()
                    .map(|field| {
                        (
                            field.name.clone(),
                            field
                                .annotation
                                .as_ref()
                                .map(|annotation| annotation.text.clone())
                                .unwrap_or_default(),
                        )
                    })
                    .collect(),
            });
        }
    }
}

/// Register every fully annotated top-level `def` as a callable
/// function. Defs with missing or unsupported annotations are skipped
/// silently — the stdlib prelude is full of them — and calling one
/// produces the call-site diagnostic instead.
fn collect_functions<M: Machine>(expr: &Expr, emitter: &mut Emitter<M>) {
    let Expr::Block { expressions, .. } = expr else {
        return;
    };
    // A typeclass instance is a bundle of ordinary, fully annotated defs:
    // `instance Show<Int> where { def show(x: Int): String = ... }`. Treated
    // as plain functions they need no new machinery -- what makes them a
    // typeclass is that several instances declare the *same* method name for
    // different parameter types, which `function_call` resolves by argument
    // type. The `typeclass` declaration itself is type-level only and emits
    // nothing.
    let mut flattened: Vec<&Expr> = Vec::new();
    for expression in expressions {
        match expression {
            Expr::InstanceDeclaration { methods, .. } => flattened.extend(methods.iter()),
            other => flattened.push(other),
        }
    }
    for expression in flattened {
        let Expr::DefDecl {
            name,
            details,
            body,
            span,
            ..
        } = expression
        else {
            continue;
        };
        let DefDetails {
            params,
            param_annotations,
            return_annotation,
            ..
        } = &**details;
        let mut signature = Vec::with_capacity(params.len());
        for (param, annotation) in params.iter().zip(param_annotations.iter()) {
            let Some(annotation) = annotation else {
                signature.clear();
                break;
            };
            let Ok(ty) = emitter.annotation_type(&annotation.text, *span) else {
                signature.clear();
                break;
            };
            signature.push((param.clone(), ty));
        }
        // A signature the backend cannot spell out concretely -- an
        // unannotated parameter, a type variable, a return type it does not
        // model -- becomes a *generic* def instead of being dropped. Its
        // parameter types exist only at the call site, so it is compiled
        // once per distinct tuple of argument types (see
        // emit_generic_function_call).
        let concrete_return = return_annotation.as_ref().and_then(|annotation| {
            // What a function that calls itself answers with can hold a
            // function it got from that call: the lambdas it can be have no
            // end.
            if crate::expr_walk::free_names(body).contains(name) {
                emitter.held_type(&annotation.text, *span)
            } else {
                emitter.annotation_type(&annotation.text, *span).ok()
            }
        });
        if signature.len() != params.len() || concrete_return.is_none() {
            emitter.generic_functions.push(GenericFunction {
                name: name.clone(),
                params: params.clone(),
                body: Rc::new(body.as_ref().clone()),
                declared_return: concrete_return,
                param_annotations: param_annotations
                    .iter()
                    .map(|annotation| {
                        annotation
                            .as_ref()
                            .map(|annotation| annotation.text.clone())
                    })
                    .collect(),
                return_annotation: return_annotation
                    .as_ref()
                    .map(|annotation| annotation.text.clone()),
            });
            continue;
        }
        let ret = concrete_return.expect("checked above");
        let label = emitter.asm.new_label();
        emitter.functions.push((
            name.clone(),
            FunctionInfo {
                label,
                params: signature,
                lambda_params: Vec::new(),
                dict_params: Vec::new(),
                capture_params: Vec::new(),
                global_params: None,
                ret,
                body: Rc::new(body.as_ref().clone()),
            },
        ));
    }
}

impl<M: Machine> Emitter<M> {
    /// Create the legacy collector around the labels the call sites use.
    /// Emits no code.
    fn prepare_legacy_gc(&mut self) -> LegacyGc<Label, Address<M>> {
        let mut entries = MutatorEntries {
            alloc: self.gc_alloc_entry_label(),
            store_pointer: self.gc_store_pointer_entry(),
            load_barrier_slow: self.load_barrier_label(),
            shadow_push: self.shadow_push_routine_label(),
            shadow_pop: self.shadow_pop_routine_label(),
            stack_overflow: self.asm.stack_overflow_label(),
        };
        if !M::HAS_COLOR_REGISTERS {
            for entry in [
                &mut entries.alloc,
                &mut entries.store_pointer,
                &mut entries.load_barrier_slow,
            ] {
                let routine = self.asm.new_label();
                self.legacy_color_entries.push((*entry, routine));
                *entry = routine;
            }
        }
        LegacyGc::new(entries, self.gc_options, |words| {
            self.asm.reserve_cells(words)
        })
    }
}

/// Compile the whole program to an executable for the machine.
pub(crate) fn emit_program<M: Machine + Default>(
    expr: Expr,
    config: crate::NativeCompilerConfig,
    source: crate::ProgramSource,
    profile: Option<&mut Vec<ProfiledPlace>>,
    session: crate::BuildSession<'_>,
) -> Result<Vec<u8>, Diagnostic> {
    let start = std::time::Instant::now();
    let (expr, owners) = crate::owned_tables::find_owners(rename_parameters(
        rename_instance_methods(resolve_builtin_module_aliases(expr)),
    ));
    let mut facts = Facts::of_program(&expr, owners);
    session.measure("native analysis", start);
    // The client selects a collector calling convention after pruning.
    // Publish both conventions for independent code, using the same
    // lowered tree. Neither variant builds an executable or runtime.
    if session.objects_only
        && config.gc_generational
        && session.store.is_some_and(|s| s.publishing().is_some())
    {
        if facts.uses_threads {
            if let Some(single) = generator_object::without_thread_users(&expr) {
                let single_facts = Facts::of_program(&single, facts.owners.clone());
                if !single_facts.uses_threads {
                    emit_with_collector::<M>(
                        &single,
                        config,
                        source.clone(),
                        &single_facts,
                        None,
                        session,
                    )?;
                }
            }
        } else {
            facts.uses_threads = true;
            facts.used_by_functions = crate::expr_walk::used_by_functions(&expr);
            emit_with_collector::<M>(&expr, config, source.clone(), &facts, None, session)?;
            facts.uses_threads = false;
            facts.used_by_functions.clear();
        }
    }
    emit_with_collector::<M>(&expr, config, source, &facts, profile, session)
}

fn emit_with_collector<M: Machine + Default>(
    expr: &Expr,
    config: crate::NativeCompilerConfig,
    source: crate::ProgramSource,
    facts: &Facts,
    mut profile: Option<&mut Vec<ProfiledPlace>>,
    session: crate::BuildSession<'_>,
) -> Result<Vec<u8>, Diagnostic> {
    let mut known = Known {
        // An isolated replacement may use the conservative root convention
        // directly. The linker compares its complete root and relocation
        // records to the original before it can accept the replacement.
        roots_are_known: session.replacing_body()
            || !config.gc_generational
            || config.keep_variables,
        ..Known::default()
    };
    loop {
        let mut found = Found::default();
        let whole = known.whole.borrow().len();
        let image = emit_program_knowing::<M>(
            expr,
            config,
            source.clone(),
            facts,
            &known,
            &mut found,
            profile.as_deref_mut(),
            session,
        );
        if known.whole.borrow().len() > whole {
            // The code is wrong, and what was found out is of no use.
            known.roots_are_known = !config.gc_generational || config.keep_variables;
            known.roots_in_cells = None;
            continue;
        }
        let image = image?;
        if !found.wants_box.is_subset(&known.must_box) {
            known.must_box.extend(found.wants_box);
        } else if let Some(image) = image {
            // The roots were numbered as they were the first time.
            if known.roots_in_cells.is_none() || found.roots == known.roots {
                if let Some(store) = session.store
                    && !found.link_units.is_empty()
                    && let Ok(bytes) = postcard::to_allocvec(&found.link_units)
                {
                    store.write(crate::NATIVE_LAYOUT, &[], &bytes);
                }
                return Ok(image);
            }
            known.roots_in_cells = None;
        } else if config.problems_only {
            // Knowing the roots changes the code, not what can be compiled.
            return Ok(Vec::new());
        } else {
            known.roots_are_known = true;
            known.roots_in_cells = found.roots_in_cells;
            known.roots = found.roots;
        }
    }
}

/// What the whole program says about itself, the same for each attempt.
struct Facts {
    owners: Owners,
    mentions: Mentions,
    uses_attempt: bool,
    uses_threads: bool,
    uses_foreign: bool,
    uses_lasting: bool,
    used_by_functions: HashSet<String>,
    assigned_by_functions: HashSet<String>,
    global_uses: Rc<GlobalUses>,
    shared_globals: HashSet<String>,
}

impl Facts {
    fn of_program(program: &Expr, owners: Owners) -> Self {
        let mut mentions = Mentions::default();
        mentions.find(program);
        // Few programs have the name at all; then what it means there counts.
        let uses = |here: bool, name: &str| {
            here && crate::expr_references_any_name(program, &HashSet::from_iter([name.to_owned()]))
        };
        let uses_threads = uses(mentions.thread, "thread");
        let global_uses = GlobalUses::of_program(program);
        Self {
            uses_attempt: uses(mentions.attempt, "__attempt"),
            uses_threads,
            uses_foreign: uses(mentions.foreign, "__extern"),
            uses_lasting: uses(mentions.lasting, "__lasting"),
            used_by_functions: if uses_threads {
                crate::expr_walk::used_by_functions(program)
            } else {
                HashSet::default()
            },
            assigned_by_functions: crate::expr_walk::assigned_by_functions(program),
            shared_globals: global_uses.captured_by_functions(program),
            global_uses: Rc::new(global_uses),
            mentions,
            owners,
        }
    }
}

/// What occurs anywhere in a program.
#[derive(Default)]
struct Mentions {
    /// `null`, or a pattern for it.
    null: bool,
    cleanup: bool,
    /// The name `__startChild`, and so on.
    start_child: bool,
    attempt: bool,
    thread: bool,
    foreign: bool,
    lasting: bool,
    /// The names declared `mutable`.
    mutable: HashSet<String>,
}

impl Mentions {
    fn find(&mut self, expr: &Expr) {
        match expr {
            Expr::Null { .. } => self.null = true,
            Expr::Cleanup { .. } => self.cleanup = true,
            Expr::Match { arms, .. } => {
                self.null |= arms.iter().any(|arm| looks_for_null(&arm.pattern));
            }
            Expr::VarDecl {
                name,
                mutable: true,
                ..
            } if !self.mutable.contains(name) => {
                self.mutable.insert(name.clone());
            }
            _ => {}
        }
        if let Expr::Identifier { name, .. }
        | Expr::VarDecl { name, .. }
        | Expr::Assign { name, .. }
        | Expr::DefDecl { name, .. } = expr
        {
            match name.as_str() {
                "__startChild" => self.start_child = true,
                "__attempt" => self.attempt = true,
                "thread" => self.thread = true,
                "__extern" => self.foreign = true,
                "__lasting" => self.lasting = true,
                _ => {}
            }
        }
        expr.for_each_child(&mut |child| self.find(child));
    }
}

/// What earlier attempts to compile the program found out about it.
#[derive(Default)]
struct Known {
    /// The `mutable` bindings that are captured by function values.
    must_box: HashSet<String>,
    /// The values that cannot be in parts (`generator_escape.rs`), to which an
    /// attempt adds itself.
    whole: Rc<RefCell<HashSet<Span>>>,
    /// Whether this attempt is to give an executable. Otherwise it is to find
    /// out which roots need cells.
    roots_are_known: bool,
    roots_in_cells: Option<Vec<bool>>,
    roots: u32,
}

/// What one attempt finds out.
#[derive(Default)]
struct Found {
    link_units: Vec<generator_object::Unit>,
    wants_box: HashSet<String>,
    roots_in_cells: Option<Vec<bool>>,
    roots: u32,
}

/// `import Map as M` and then `M#size`: every use under the module's own name.
fn resolve_builtin_module_aliases(program: Expr) -> Expr {
    fn rename(expr: Expr, aliases: &HashMap<String, String>) -> Expr {
        match expr {
            Expr::Identifier { name, span } => {
                let resolved = name.split_once('#').and_then(|(module, member)| {
                    Some(format!("{}#{member}", aliases.get(module)?))
                });
                Expr::Identifier {
                    name: resolved.unwrap_or(name),
                    span,
                }
            }
            other => crate::expr_walk::map_children(other, &mut |child| rename(child, aliases)),
        }
    }
    let aliases: HashMap<String, String> = match &program {
        Expr::Block { expressions, .. } => expressions
            .iter()
            .filter_map(|expression| match expression {
                Expr::Import {
                    path,
                    alias: Some(alias),
                    ..
                } if crate::is_builtin_module(path) => Some((alias.to_string(), path.to_string())),
                _ => None,
            })
            .collect(),
        _ => HashMap::default(),
    };
    if aliases.is_empty() {
        program
    } else {
        rename(program, &aliases)
    }
}

/// Give the methods of instances that have the name of a builtin another one.
/// The generator knows a builtin by its name, and writes calls of builtins
/// itself, so it could not tell the two apart. `own_names.rs` has done the
/// same for the functions and variables of the program.
fn rename_instance_methods(mut program: Expr) -> Expr {
    let Expr::Block { expressions, .. } = &mut program else {
        return program;
    };
    let builtins = klassic_types::builtin_names();
    let mut methods = HashSet::default();
    for expression in expressions.iter_mut() {
        if let Expr::InstanceDeclaration { methods: own, .. } = expression {
            for method in own {
                if let Expr::DefDecl { name, .. } = method
                    && builtins.contains(name)
                {
                    methods.insert(name.clone());
                    name.push_str(INSTANCE_METHOD_SUFFIX);
                }
            }
        }
    }
    for from in methods {
        for expression in expressions.iter_mut() {
            let to = format!("{from}{INSTANCE_METHOD_SUFFIX}");
            crate::monomorphize::rename_free(expression, &from, &to, &HashSet::default());
        }
    }
    program
}

/// Give the variables of functions, and those in the program's own statements,
/// that have the name of a function or variable of the program another one. A lambda is compiled inside the function it is
/// passed to, where `attempt(() => f())` would otherwise call the parameter `f`
/// of `attempt`, and in `attempt(() => f + 1)` the program's `f` would hide it.
/// `val g = f; { val f = 1; g() }` calls the program's `f` by its name as well.
fn rename_parameters(mut program: Expr) -> Expr {
    fn binds_any(expr: &Expr, names: &HashSet<String>) -> bool {
        let here = match expr {
            Expr::DefDecl { .. } | Expr::Lambda { .. } => {
                expr.parameters().iter().any(|param| names.contains(param))
            }
            Expr::VarDecl { name, .. } | Expr::Foreach { binding: name, .. } => {
                names.contains(name)
            }
            Expr::Match { arms, .. } => arms
                .iter()
                .any(|arm| pattern_binds_any(&arm.pattern, names)),
            _ => false,
        };
        here || crate::expr_walk::children(expr).any(|child| binds_any(child, names))
    }
    let Expr::Block { expressions, .. } = &mut program else {
        return program;
    };
    let names: HashSet<String> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => Some(name.clone()),
            _ => None,
        })
        .collect();
    let bodies = expressions
        .iter_mut()
        .flat_map(|expression| match expression {
            Expr::InstanceDeclaration { methods, .. } => methods.iter_mut().collect(),
            // The variable itself is one of the program's.
            Expr::VarDecl { value, .. } => vec![value.as_mut()],
            _ => vec![expression],
        });
    for function in bodies {
        if binds_any(function, &names) {
            let mut taken = names.clone();
            crate::expr_walk::make_names_unique(function, &HashMap::default(), &mut taken);
        }
    }
    program
}

/// Compile the program with the `mutable` bindings that must be boxed, and find
/// those that a function value turned out to capture. Answers None if the
/// attempt was only to find out about the roots.
#[allow(clippy::too_many_arguments)]
fn emit_program_knowing<M: Machine + Default>(
    expr: &Expr,
    config: crate::NativeCompilerConfig,
    source: crate::ProgramSource,
    facts: &Facts,
    known: &Known,
    found: &mut Found,
    profile: Option<&mut Vec<ProfiledPlace>>,
    session: crate::BuildSession<'_>,
) -> Result<Option<Vec<u8>>, Diagnostic> {
    let uses_attempt = facts.uses_attempt;
    let has_threads = config.gc_generational && facts.uses_threads;
    let mut emitter = Emitter::<M> {
        source,
        gc_options: GcOptions::from_config(&config)
            .map_err(|message| Diagnostic::compile(Span::new(0, 0), message))?,
        has_threads,
        used_by_functions: if has_threads {
            facts.used_by_functions.clone()
        } else {
            HashSet::default()
        },
        mentions_null: facts.mentions.null,
        consulted_null: false,
        binding_queries: Default::default(),
        object_prefixes: Vec::new(),
        object_render_types: Vec::new(),
        object_cells: Vec::new(),
        object_structs: Vec::new(),
        object_closures: Vec::new(),
        object_members: Vec::new(),
        object_boxes: Vec::new(),
        has_unrelocated_effect: false,
        starts_children: M::COPIES_PROCESSES && facts.mentions.start_child,
        uses_attempt,
        keeps_records: uses_attempt || facts.mentions.cleanup,
        mutable_names: facts.mentions.mutable.clone(),
        builtin_mutables: Vec::new(),
        writes_out: !config.keep_variables,
        is_draft: !known.roots_are_known,
        assigned_by_functions: facts.assigned_by_functions.clone(),
        must_box: known.must_box.clone(),
        whole: Rc::clone(&known.whole),
        owners: facts.owners.clone(),
        roots_in_cells: known.roots_in_cells.clone(),
        statement_calls: statement_calls(expr),
        ..Emitter::default()
    };
    emitter.asm.prepare_for(config.target);
    if profile.is_some() {
        emitter.gc_options.clock = true;
        emitter.prepare_profile();
    }
    emitter.scopes.push(HashMap::default());
    emitter.lambda_bindings.push(HashMap::default());
    emitter.dict_bindings.push(HashMap::default());
    emitter.alias_bindings.push(HashMap::default());
    emitter.literal_strings.push(HashMap::default());
    emitter.literal_doubles.push(HashMap::default());
    emitter.cell_scope_bases.push(0);
    emitter.scope_root_counts.push(0);
    collect_records(expr, &mut emitter);
    collect_functions(expr, &mut emitter);

    emitter.global_uses = Rc::clone(&facts.global_uses);
    emitter.shared_globals = facts.shared_globals.clone();

    let uses_foreign = facts.uses_foreign;
    if uses_foreign {
        emitter.asm.use_foreign_libraries();
    }
    emitter.debug_function("main".to_owned(), None, Frame::Unknown);
    emitter.asm.capture_entry_arguments();

    // Bring the collector online before the program's own frame exists.
    let legacy_gc = (!config.gc_generational).then(|| emitter.prepare_legacy_gc());
    emitter.legacy_gc = legacy_gc;
    if let Some(gc) = &legacy_gc {
        emitter.asm.start_legacy();
        gc.emit_startup(emitter.asm.shared());
    } else {
        emitter.prepare_generational();
        emitter.emit_generational_startup();
        if uses_foreign {
            emitter.emit_note_main_thread();
        }
    }

    let prepare_program = emitter.asm.jump_placeholder();
    let program_prepared = emitter.asm.new_label();
    emitter.asm.bind(program_prepared);

    emitter.asm.flow().on = !known.roots_are_known;
    let main = emitter.asm.new_label();
    emitter.begin_flow(main);

    // Reserved now, sized once the program has been compiled -- see
    // `sub_sp_placeholder`.
    let frame_patch = emitter.asm.sub_sp_placeholder();
    emitter.asm.mov_fp_sp();
    let ready = emitter.asm.code_end();
    if facts.uses_lasting {
        emitter.emit_lasting_roots();
    }

    let phase = std::time::Instant::now();
    emitter.emit_shared_cases(expr);
    if let Some(store) = session.store
        && store.publishing().is_some()
    {
        let roots = store.link_roots();
        for (index, (name, _)) in emitter.functions.iter().enumerate() {
            if roots.contains(name) {
                emitter.library_exports.push(index);
            }
        }
    }
    emitter.statement(expr)?;
    let phase = session.measure("native initializers and entry", phase);
    // The queued `thread` bodies, in the order they were handed over. They run
    // inside the program's own frame, so anything they closed over is still
    // where they left it.
    for (index, span) in std::mem::take(&mut emitter.queued_threads) {
        emitter.emit_inline_lambda_call(index, &[], span)?;
    }
    emitter.emit_gen_thread_join();
    let frame_size = frame_bytes(emitter.max_local_offset);
    if frame_size >= FRAME_LIMIT {
        // The program begins with the prelude and its modules; what it says
        // itself comes last.
        let span = match expr {
            Expr::Block { expressions, .. } => expressions.last().unwrap_or(expr).span(),
            _ => expr.span(),
        };
        return Err(unsupported(
            span,
            "a program with this many variables outside its functions",
        ));
    }
    emitter.asm.patch_sub_sp(frame_patch, frame_size);
    emitter.debug_frame(Frame::Outermost {
        ready,
        slots: frame_size,
    });
    emitter.debug_line(None);
    if let Some(gc) = &legacy_gc {
        gc.emit_exit_report(emitter.asm.shared());
    } else {
        emitter.emit_generational_exit_report();
    }
    emitter.asm.emit_exit(0);
    emitter.note_end();

    // Emit reached functions; their bodies may reach more.
    let mut emitted = vec![false; emitter.functions.len()];
    loop {
        if let Some(thread) = emitter.spawned_threads.pop() {
            let saved_offset = emitter.next_local_offset;
            let saved_max = emitter.max_local_offset;
            let saved_boxes =
                std::mem::replace(&mut emitter.boxed_mutable_slots, thread.boxed_slots);
            let saved_matched = std::mem::take(&mut emitter.matched_enum_slots);
            let saved_cells = std::mem::replace(&mut emitter.cell_slots, thread.cell_slots);
            let saved_temps = std::mem::take(&mut emitter.temp_cells);
            let saved_captures =
                std::mem::replace(&mut emitter.capture_slots, thread.capture_slots);
            emitter.next_local_offset = thread.frame_bytes;
            emitter.max_local_offset = thread.frame_bytes;
            emitter.debug_function("thread".to_owned(), Some(thread.span), Frame::Unknown);
            emitter.begin_flow(thread.entry);
            emitter.asm.bind(thread.entry);
            emitter.asm.begin_thread(thread.frame_bytes);
            emitter.asm.push_frame_record();
            let ready = emitter.asm.code_end();
            emitter.debug_frame(Frame::Outermost {
                ready,
                slots: thread.frame_bytes,
            });
            emitter.emit_reset_recovery();
            // A thread frame mirrors the frame its lambda was written in.
            let saved_frame = std::mem::replace(
                &mut emitter.frame_id,
                emitter.lambda_envs[thread.lambda].frame,
            );
            let outer_function = emitter.set_traced_function(0);
            emitter.emit_inline_lambda_call(thread.lambda, &[], thread.span)?;
            emitter.set_traced_function(outer_function);
            emitter.frame_id = saved_frame;
            emitter.emit_pop_cells(cells_among(&emitter.cell_slots));
            emitter.asm.pop_frame_record();
            emitter.asm.ret();
            if emitter.max_local_offset >= FRAME_LIMIT {
                return Err(unsupported(thread.span, "this many thread-frame locals"));
            }
            emitter.next_local_offset = saved_offset;
            emitter.max_local_offset = saved_max;
            emitter.boxed_mutable_slots = saved_boxes;
            emitter.matched_enum_slots = saved_matched;
            emitter.cell_slots = saved_cells;
            emitter.temp_cells = saved_temps;
            emitter.capture_slots = saved_captures;
            continue;
        }
        let Some(index) = emitter.pending.pop() else {
            break;
        };
        // Emitting a body can *add* functions: a generic def reached from
        // here gets a fresh specialisation per argument-type tuple, appended
        // to `functions` and queued. So the seen-set has to grow with the
        // list rather than being sized once up front.
        if emitted.len() < emitter.functions.len() {
            emitted.resize(emitter.functions.len(), false);
        }
        if !emitted[index] {
            emitted[index] = true;
            if emitter.is_open_dispatcher(index) {
                // Written last, once every member is known.
                continue;
            }
            emitter.emit_function(index, session, config)?;
        }
    }
    let phase = session.measure("native functions", phase);
    if session.replacing_body() && known.roots_are_known {
        // Helper symbols are imports of the saved object. They have
        // definitions in the previously linked image already.
        found.wants_box = std::mem::take(&mut emitter.wants_box);
        found.roots = emitter.roots;
        found.link_units = std::mem::take(&mut emitter.link_units);
        return Ok(Some(Vec::new()));
    }
    emitter.debug_routine("library");
    if let Some(label) = emitter.member_scalar_label {
        emitter.emit_member_scalar_routine(label);
    }
    // The formatting routines own the power table. Moving, adding or
    // removing their first caller cannot strand it inside a text object.
    if emitter.double_format.is_some() || emitter.float32_format.is_some() {
        let rodata = emitter.asm.rodata();
        rodata.resize(rodata.len().next_multiple_of(16), 0);
        let offset = emitter
            .asm
            .intern_rodata(&crate::double_format::pow5_table());
        let table = emitter.asm.rodata_address(offset);
        if let Some(entry) = emitter.double_format {
            crate::double_format::emit(emitter.asm.shared(), entry, Precision::Double, table);
        }
        if let Some(entry) = emitter.float32_format {
            crate::double_format::emit(emitter.asm.shared(), entry, Precision::Single, table);
        }
    }
    if let Some(entry) = emitter.double_parse {
        crate::double_parse::emit(emitter.asm.shared(), entry);
    }
    for site in std::mem::take(&mut emitter.late_reports) {
        emitter.set_traced_function(site.function);
        emitter.debug_apart(site.function, site.site.span);
        emitter.asm.bind(site.label);
        emitter.emit_store_homes(&site.surroundings.homes);
        emitter.debug_inside(&site.surroundings);
        emitter.error_site = site.site;
        match site.message {
            ReportMessage::Fixed(message) => emitter.emit_runtime_error(&message),
            ReportMessage::InRegister(span) => emitter.emit_inline_failure(span),
        }
    }
    emitter.error_site.inlined_at.clear();
    emitter.set_traced_function(0);
    emitter.debug_routine("library");
    if let Some(label) = emitter.member_string_label {
        emitter.emit_member_string_routine(label);
    }
    emitter.emit_open_dispatchers();
    emitter.emit_function_text_routine();
    emitter.emit_foreign_callbacks();
    emitter.emit_stop_callbacks();
    if let Some(label) = emitter.fail_label {
        emitter.begin_flow(label);
        emitter.emit_fail_routine(label);
    }
    emitter.emit_recover_routines();
    emitter.emit_profile_clock();
    emitter.emit_profile_routine();
    emitter.emit_trace_routine();
    emitter.debug_routine("library");
    if let Some(label) = emitter.string_hash_label {
        emitter.emit_string_hash_routine(label);
    }
    if let Some(label) = emitter.tree_get_label {
        emitter.emit_tree_get_routine(label);
    }
    if let Some(label) = emitter.string_copy_label {
        emitter.begin_flow(label);
        emitter.emit_string_copy_routine(label);
    }
    if let Some(label) = emitter.concat_label {
        emitter.begin_flow(label);
        emitter.emit_concat_routine(label);
    }
    if let Some(label) = emitter.init_boxed_label {
        emitter.begin_flow(label);
        emitter.emit_init_boxed_routine(label);
    }
    for (label, ty) in emitter
        .load_scalar_labels
        .into_iter()
        .zip([ValueType::Int, ValueType::Double])
    {
        if let Some(label) = label {
            emitter.begin_flow(label);
            emitter.emit_load_scalar_routine(label, ty);
        }
    }
    emitter.emit_text_routines();
    emitter.emit_prepare_program(prepare_program, program_prepared);
    // The shadow-stack helpers the mutator's root pushes call. Under
    // `--gc=generational` every root is a RootCell and nothing walks a
    // shadow stack, so a push there would silently unroot its slot.
    if emitter.gc_gen.is_some()
        && (emitter.shadow_push_label.is_some() || emitter.shadow_pop_label.is_some())
    {
        return Err(Diagnostic::compile(
            Span::new(0, 0),
            "internal error: a generational root was emitted as a shadow-stack slot",
        ));
    }

    found.wants_box = std::mem::take(&mut emitter.wants_box);
    found.roots = emitter.roots;
    if !known.roots_are_known {
        let phase = session.measure("native helpers", phase);
        found.roots_in_cells = emitter.find_roots_in_cells();
        session.measure("native root lifetimes", phase);
        return Ok(None);
    }

    session.measure("native helpers", phase);
    if session.objects_only {
        found.link_units = std::mem::take(&mut emitter.link_units);
        return Ok(Some(Vec::new()));
    }

    // Emit the shared runtime and this backend's allocation/barrier wrappers.
    emitter.debug_routine("gc");
    if let Some(gc) = &legacy_gc {
        gc.emit_routines(emitter.asm.shared());
        for (entry, routine) in std::mem::take(&mut emitter.legacy_color_entries) {
            gc.emit_with_colors(emitter.asm.shared(), entry, routine);
        }
    } else {
        emitter.emit_generational_runtime();
    }
    // The two wrappers that save this backend's live registers around the
    // routines above, so no call site carries a list of its own.
    emitter.emit_gc_call_trampolines();

    if let (Some(places), Some(profile)) = (profile, &mut emitter.profile) {
        *places = std::mem::take(&mut profile.places);
    }
    found.link_units = std::mem::take(&mut emitter.link_units);
    let debug = emitter.take_debug_info();
    Ok(Some(emitter.asm.into_executable(debug)))
}

#[cfg(test)]
pub(super) fn gc_clock_test_image() -> Vec<u8> {
    let mut asm = Assembler::default();
    let sample = asm.new_label();
    let not_first = asm.new_label();
    let failed = asm.new_label();
    asm.mov_imm64(Reg::X19, 10000);
    asm.mov_imm64(Reg::X20, 0);
    asm.mov_imm64(Reg::X21, 0);
    asm.bind(sample);
    asm.emit_gc_monotonic_ns();
    asm.cmp_reg(Reg::X0, Reg::X20);
    asm.branch(failed, BranchKind::Conditional(Cond::Cc));
    asm.mov_imm64(Reg::X1, 10000);
    asm.cmp_reg(Reg::X19, Reg::X1);
    asm.branch(not_first, BranchKind::Conditional(Cond::Ne));
    asm.mov_reg(Reg::X21, Reg::X0);
    asm.bind(not_first);
    asm.mov_reg(Reg::X20, Reg::X0);
    asm.mov_imm64(Reg::X1, 1);
    asm.sub_reg(Reg::X19, Reg::X19, Reg::X1);
    asm.branch(sample, BranchKind::CompareNonZero(Reg::X19));
    asm.cmp_reg(Reg::X20, Reg::X21);
    asm.branch(failed, BranchKind::Conditional(Cond::Ls));
    asm.mov_imm64(Reg::X0, 0);
    asm.os_call(OsCall::Exit);
    asm.bind(failed);
    asm.mov_imm64(Reg::X0, 1);
    asm.os_call(OsCall::Exit);
    asm.finish();
    crate::macho::write_executable(
        asm.code,
        asm.rodata,
        &asm.fixups,
        "klassic-clock-test",
        0,
        &asm.imports,
        &Default::default(),
    )
}

/// Relocatable metadata helpers for the native conformance owner. ADR replaces
/// each page-relative GOT address pair, so the payload works at any load base.
#[cfg(test)]
pub(super) fn gc_metadata_test_payload() -> (Vec<u8>, [usize; 8]) {
    let mut asm = Assembler::default();
    gc_macos::emit_metadata_map(&mut asm);
    let unmap = asm.code.len();
    gc_macos::emit_metadata_unmap(&mut asm);
    let roots_prepare = asm.code.len();
    gc_macos::emit_roots_prepare(&mut asm);
    let roots_dispose = asm.code.len();
    gc_macos::emit_roots_dispose(&mut asm);
    let builtin_registry_prepare = asm.code.len();
    gc_macos::emit_builtin_registry_prepare(&mut asm);
    let startup_prepare = asm.code.len();
    gc_macos::emit_startup_prepare(&mut asm);
    asm.finish();
    assert_eq!(
        asm.imports,
        [
            crate::macho::ImportSymbol::Mmap,
            crate::macho::ImportSymbol::Munmap
        ]
        .map(crate::macho::Import::from)
    );
    let got = asm.code.len().next_multiple_of(8);
    asm.code.resize(got + 16, 0);
    for fixup in &asm.fixups {
        assert_eq!(fixup.section, crate::macho::FixupSection::Imports);
        assert_eq!(fixup.add_offset, fixup.adrp_offset + 4);
        let delta = i32::try_from(got + fixup.data_offset).unwrap()
            - i32::try_from(fixup.adrp_offset).unwrap();
        assert!((-0x100000..0x100000).contains(&delta));
        let imm = delta as u32 & 0x1f_ffff;
        let adr = 0x1000_0010 | ((imm & 3) << 29) | ((imm >> 2) << 5);
        asm.code[fixup.adrp_offset..fixup.adrp_offset + 4].copy_from_slice(&adr.to_le_bytes());
        asm.code[fixup.add_offset..fixup.add_offset + 4]
            .copy_from_slice(&0xd503_201f_u32.to_le_bytes());
    }
    (
        asm.code,
        [
            0,
            unmap,
            got,
            got + 8,
            roots_prepare,
            roots_dispose,
            builtin_registry_prepare,
            startup_prepare,
        ],
    )
}

#[cfg(test)]
pub(super) fn gc_atomic_test_code(operation: crate::gc_atomic_tests::Operation) -> Vec<u8> {
    let mut asm = Assembler::default();
    // Normalize the AAPCS64 parameters into the portable operation registers.
    asm.mov_reg(Reg::X5, Reg::X0); // address: V7
    asm.mov_reg(Reg::X4, Reg::X1); // argument: V6
    crate::gc_atomic_tests::emit_body(&mut asm, operation);
    asm.ret();
    asm.finish();
    asm.code
}

/// The load fast path alone (`Assembler::emit_field_load_fast`), followed
/// by the bodies of its two call targets: the code, the hit range, and the
/// offsets of the slow and check targets.
#[cfg(test)]
pub(super) fn gc_load_fast_test_code(
    load_bad: u32,
    heap_base: u32,
    verify: bool,
) -> (Vec<u8>, std::ops::Range<usize>, usize, usize) {
    let mut asm = Assembler::default();
    let slow = asm.new_label();
    let check = asm.new_label();
    let hit = asm.emit_field_load_fast(load_bad, heap_base, slow, verify.then_some(check));
    asm.ret();
    let slow_at = asm.code.len();
    asm.bind(slow);
    asm.ret();
    let check_at = asm.code.len();
    asm.bind(check);
    asm.ret();
    asm.finish();
    (asm.code, hit, slow_at, check_at)
}

/// The store fast path alone (`Assembler::emit_field_store_fast`),
/// followed by the bodies of its two call targets: the code, the hit
/// range, and the offsets of the slow and check targets.
#[cfg(test)]
pub(super) fn gc_store_fast_test_code(
    store_bad: u32,
    heap_base: u32,
    field_color: u32,
    page_metadata: u32,
    heap_pages: u32,
    verify: bool,
) -> (Vec<u8>, std::ops::Range<usize>, usize, usize) {
    let mut asm = Assembler::default();
    let slow = asm.new_label();
    let check = asm.new_label();
    let hit = asm.emit_field_store_fast(
        store_bad,
        heap_base,
        field_color,
        page_metadata,
        heap_pages,
        slow,
        verify.then_some(check),
    );
    asm.ret();
    let slow_at = asm.code.len();
    asm.bind(slow);
    asm.ret();
    let check_at = asm.code.len();
    asm.bind(check);
    asm.ret();
    asm.finish();
    (asm.code, hit, slow_at, check_at)
}

#[cfg(test)]
#[path = "gc_native_frame_arm_fixture.rs"]
pub(crate) mod native_frame_fixture;

#[cfg(test)]
mod tests {
    use super::*;

    fn words(asm: &Assembler) -> Vec<u32> {
        asm.code
            .as_chunks::<4>()
            .0
            .iter()
            .map(|chunk| u32::from_le_bytes(*chunk))
            .collect()
    }

    #[test]
    fn gc_atomic_arm_acquire_release_and_fence_encodings() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_load_acquire(P::V0, P::V7);
        asm.atomic_store_release(P::V7, P::V2);
        asm.atomic_fence();
        assert_eq!(words(&asm), [0xc8df_fca0, 0xc89f_fca2, 0xd503_3bbf]);
    }

    #[test]
    fn gc_atomic_arm_strong_cas_exclusive_retry_and_mismatch() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_compare_exchange(P::V7, P::V2);
        asm.finish();
        // LLVM MC 15 independently assembled the fixed instruction sequence.
        assert_eq!(
            words(&asm),
            [
                0xaa00_03ec,
                0xc85f_fca0,
                0xeb0c_001f,
                0x5400_0081,
                0xc80b_fca2,
                0xb5ff_ff8b,
                0x1400_0002,
                0xd503_3f5f,
            ]
        );
    }

    #[test]
    fn gc_atomic_u32_arm_encodings_preserve_width() {
        use crate::portable_asm::{PortableAsm, Reg as P};
        let mut asm = Assembler::default();
        asm.atomic_load_acquire_u32(P::V0, P::V7);
        asm.atomic_store_release_u32(P::V7, P::V2);
        asm.atomic_compare_exchange_u32(P::V7, P::V2);
        asm.finish();
        assert_eq!(
            words(&asm),
            [
                0x88df_fca0,
                0x889f_fca2,
                0x2a00_03ec,
                0x885f_fca0,
                0x6b0c_001f,
                0x5400_0081,
                0x880b_fca2,
                0xb5ff_ff8b,
                0x1400_0002,
                0xd503_3f5f,
            ]
        );
    }

    #[test]
    fn aarch64_keeps_aligned_expression_slots_and_link_saves() {
        assert_eq!(Assembler::PUSH_STRIDE, 16);
        assert_eq!(Assembler::LINK_BYTES, 16);
        let mut asm = Assembler::default();
        asm.save_link();
        asm.restore_link();
        assert_eq!(words(&asm), [0xa9bf_7bfd, 0xa8c1_7bfd]);
    }

    #[test]
    fn encodes_reference_instructions() {
        let mut asm = Assembler::default();
        asm.movz(Reg::X0, 1, 0);
        asm.movz(Reg::X16, 4, 0);
        asm.movk(Reg::X2, 0xbeef, 1);
        asm.svc_0x80();
        asm.add_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.sub_reg(Reg::X2, Reg::X3, Reg::X4);
        asm.mul_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.sdiv_reg(Reg::X0, Reg::X0, Reg::X1);
        asm.udiv_reg(Reg::X4, Reg::X0, Reg::X3);
        asm.cmp_reg(Reg::X0, Reg::X1);
        asm.cset(Reg::X0, Cond::Lt);
        asm.mov_reg(Reg::X1, Reg::X0);
        asm.push(Reg::X0);
        asm.pop(Reg::X1);
        asm.store_local(Reg::X0, 16);
        asm.load_local(Reg::X2, 8);
        assert_eq!(
            words(&asm),
            vec![
                0xd280_0020, // movz x0, #1
                0xd280_0090, // movz x16, #4
                0xf2b7_dde2, // movk x2, #0xbeef, lsl #16
                0xd400_1001, // svc #0x80
                0x8b01_0000, // add x0, x0, x1
                0xcb04_0062, // sub x2, x3, x4
                0x9b01_7c00, // mul x0, x0, x1
                0x9ac1_0c00, // sdiv x0, x0, x1
                0x9ac3_0804, // udiv x4, x0, x3
                0xeb01_001f, // cmp x0, x1
                0x9a9f_a7e0, // cset x0, lt
                0xaa00_03e1, // mov x1, x0
                0xf81f_0fe0, // str x0, [sp, #-16]!
                0xf841_07e1, // ldr x1, [sp], #16
                0xf900_0ba0, // str x0, [x29, #16]
                0xf940_07a2, // ldr x2, [x29, #8]
            ]
        );
    }

    #[test]
    fn encodes_rounding_instructions() {
        let mut asm = Assembler::default();
        asm.frinta_d(0, 1);
        asm.frintp_d(2, 3);
        asm.frintm_d(4, 5);
        assert_eq!(
            words(&asm),
            vec![
                0x1e66_4020, // frinta d0, d1
                0x1e64_c062, // frintp d2, d3
                0x1e65_40a4, // frintm d4, d5
            ]
        );
    }

    #[test]
    fn encodes_gc_port_instructions() {
        // Golden words generated with keystone-engine (ARM64) and
        // round-tripped through capstone; see the aarch64 GC port plan.
        // These primitives are inert until the PortableAsm impl (M4)
        // references them.
        let mut asm = Assembler::default();
        asm.and_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.orr_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.eor_reg(Reg::X0, Reg::X1, Reg::X2);
        asm.tst_reg(Reg::X0, Reg::X1);
        asm.ldur(Reg::X0, Reg::X7, -16);
        asm.ldur(Reg::X0, Reg::X7, -8);
        asm.stur(Reg::X11, Reg::X10, -16);
        asm.ldur(Reg::X0, Reg::X7, 255);
        assert_eq!(
            words(&asm),
            vec![
                0x8a02_0020, // and x0, x1, x2
                0xaa02_0020, // orr x0, x1, x2
                0xca02_0020, // eor x0, x1, x2
                0xea01_001f, // tst x0, x1  (ands xzr, x0, x1)
                0xf85f_00e0, // ldur x0, [x7, #-16]
                0xf85f_80e0, // ldur x0, [x7, #-8]
                0xf81f_014b, // stur x11, [x10, #-16]
                0xf84f_f0e0, // ldur x0, [x7, #255]
            ]
        );
    }

    #[test]
    fn encodes_unsigned_conditional_branches() {
        // b.hi (Above) = cond 8, b.hs/b.cs (AboveOrEqual) = cond 2.
        let mut asm = Assembler::default();
        let target = asm.new_label();
        asm.branch(target, BranchKind::Conditional(Cond::Hi));
        asm.branch(target, BranchKind::Conditional(Cond::Hs));
        asm.bind(target);
        asm.finish();
        let w = words(&asm);
        // b.cond encodes cond in the low 4 bits; offset patched to +N words.
        assert_eq!(w[0] & 0xff00_001f, 0x5400_0008); // b.hi
        assert_eq!(w[1] & 0xff00_001f, 0x5400_0002); // b.hs
    }

    #[test]
    fn portable_gc_routines_emit_valid_aarch64() {
        // Emit whole architecture-independent GC routines through the
        // AArch64 PortableAsm impl and sanity-check the byte stream. Set
        // KLASSIC_AA_DUMP to a path to dump the code for capstone disasm.
        let mut asm = Assembler::default();

        let cc = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let br = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let grow = asm.new_label();
        crate::portable_asm::emit_gc_grow_budget(&mut asm, grow, cc, br);

        // shadow_pop reaches the write and exit primitives.
        let pop = asm.new_label();
        let top = PortDataAddr::Bss(asm.reserve_data_cells(1));
        crate::portable_asm::emit_gc_shadow_pop_runtime(
            &mut asm,
            pop,
            top,
            PortDataAddr::Rodata(0),
            32,
        );

        let worklist_top = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let drain = asm.new_label();
        let trace = asm.new_label();
        asm.bind(trace); // a stand-in body so `finish` can resolve the call
        asm.ret();
        let scan = crate::portable_asm::MarkScanCells {
            top: worklist_top,
            cursor: PortDataAddr::Bss(asm.reserve_data_cells(1)),
            end: PortDataAddr::Bss(asm.reserve_data_cells(1)),
        };
        crate::portable_asm::emit_gc_drain(&mut asm, drain, trace, scan);

        // mark_roots exercises the rbp-relative frame slots ([x29,#-N]).
        let shadow = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let shadow_top = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let mark_visit = asm.new_label();
        asm.bind(mark_visit);
        asm.ret();
        let mark_roots = asm.new_label();
        crate::portable_asm::emit_gc_mark_roots(
            &mut asm, mark_roots, shadow, shadow_top, mark_visit,
        );

        // load_barrier_slow exercises the bit-test remap and the reserved
        // colour registers (x24/x25/x26) and the [base-16] header access.
        let phase = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let region_base = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let region_fromspace = PortDataAddr::Bss(asm.reserve_data_cells(1));
        let evacuate = asm.new_label();
        asm.bind(evacuate);
        asm.ret();
        let lbs = asm.new_label();
        crate::portable_asm::emit_gc_load_barrier_slow(
            &mut asm,
            lbs,
            phase,
            region_base,
            region_fromspace,
            evacuate,
            mark_visit,
        );

        asm.finish();
        assert!(!asm.code.is_empty());
        assert_eq!(asm.code.len() % 4, 0, "every instruction is a 32-bit word");
        if let Ok(path) = std::env::var("KLASSIC_AA_DUMP") {
            std::fs::write(path, &asm.code).unwrap();
        }
    }

    #[test]
    fn branches_resolve_forward_and_backward() {
        let mut asm = Assembler::default();
        let back = asm.new_label();
        let forward = asm.new_label();
        asm.bind(back);
        asm.movz(Reg::X0, 0, 0);
        asm.branch(forward, BranchKind::CompareZero(Reg::X0));
        asm.branch(back, BranchKind::Unconditional);
        asm.bind(forward);
        asm.movz(Reg::X0, 1, 0);
        asm.finish();
        let words = words(&asm);
        // cbz x0, +2 words
        assert_eq!(words[1], 0xb400_0000 | (2 << 5));
        // b -2 words (back to offset 0 from offset 8)
        assert_eq!(words[2], 0x1400_0000 | (0x03ff_ffff & (-2i32 as u32)));
    }

    #[test]
    fn mov_imm64_skips_zero_halfwords() {
        let mut asm = Assembler::default();
        asm.mov_imm64(Reg::X2, 13);
        assert_eq!(words(&asm), vec![0xd280_01a2]); // movz x2, #13 only

        let mut asm = Assembler::default();
        asm.mov_imm64(Reg::X0, 0x1_0000);
        assert_eq!(
            words(&asm),
            vec![0xd280_0000, 0xf2a0_0020] // movz x0, #0 ; movk x0, #1, lsl #16
        );
    }

    #[test]
    fn write_sequence_records_one_fixup_per_string() {
        let mut asm = Assembler::default();
        asm.emit_write_rodata(STDOUT_FD, b"hello\n");
        asm.emit_write_rodata(STDOUT_FD, b"bye\n");
        assert_eq!(asm.fixups.len(), 2);
        assert_eq!(asm.fixups[0].data_offset, 0);
        assert_eq!(asm.fixups[1].data_offset, 6);
        assert_eq!(asm.rodata, b"hello\nbye\n");
        // Each fixup names an adrp immediately followed by its add.
        for fixup in &asm.fixups {
            assert_eq!(fixup.add_offset, fixup.adrp_offset + 4);
            let adrp = u32::from_le_bytes(
                asm.code[fixup.adrp_offset..fixup.adrp_offset + 4]
                    .try_into()
                    .unwrap(),
            );
            assert_eq!(adrp & 0x9f00_001f, 0x9000_0001); // adrp x1, 0
        }
    }
}
