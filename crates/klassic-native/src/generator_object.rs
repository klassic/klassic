//! Persist native text only when its full environment is known. A scalar
//! activation with no captures or calls depends on its frame and arithmetic
//! ABI. Null and overflow exits are linked to fresh source-specific reports.
//! A record parameter may be read through known scalar field offsets.
use super::generator_debug::{ObjectNotes, PortableType, Surroundings};
use super::{BinaryOp, Diagnostic, Emitter, Expr, Label, LateReport, Machine, Span, ValueType};
use crate::machine::{OBJECT_HELPERS, ObjectCode};
use crate::{BuildSession, NativeCompilerConfig};
use klassic_span::{with_span_base, with_span_sections};

#[path = "generator_object/manifest.rs"]
mod manifest;

/// Find the independent portion of a publishing unit whose clients
/// need no thread support. Follow reverse edges through mutual recursion.
/// Never discard an initializer or statement that can have side effects.
/// If one reaches a thread operation there is no single-threaded variant.
pub(super) fn without_thread_users(program: &Expr) -> Option<Expr> {
    use klassic_span::collections::{HashMap, HashSet};
    let Expr::Block { expressions, span } = program else {
        return None;
    };
    let mut callers: HashMap<String, Vec<&str>> = HashMap::default();
    let mut required = HashSet::default();
    for item in expressions {
        let reads = crate::expr_walk::free_names(item);
        if let Expr::DefDecl { name, .. } = item {
            for read in reads {
                callers.entry(read).or_default().push(name);
            }
        } else {
            required.extend(reads);
        }
    }
    let mut queue = vec!["thread"];
    let mut threaded = HashSet::default();
    while let Some(name) = queue.pop() {
        if !threaded.insert(name) {
            continue;
        }
        if required.contains(name) {
            return None;
        }
        if let Some(users) = callers.get(name) {
            queue.extend(users.iter().copied());
        }
    }
    let kept = expressions
        .iter()
        .filter(|item| !matches!(item,Expr::DefDecl{name,..} if threaded.contains(name.as_str())))
        .cloned()
        .collect();
    Some(crate::en_block(kept, *span))
}

#[derive(serde::Serialize, serde::Deserialize)]
struct Body {
    routines: Vec<crate::machine::RuntimeRoutine>,
    local_layouts: Vec<LocalLayout>,
    threads: Vec<ThreadEntry>,
    // An empty collection or a diverging expression may inhabit a
    // declared result with a different type. Preserve the expression's
    // type for return lowering and checking after relocation.
    expression_type: PortableType,
    null_checks: Option<bool>,
    bindings: BindingQueries,
    text: ObjectCode,
    exits: Vec<super::generator_tail::RelativeExit>,
    requested: Vec<usize>,
    sites: Vec<super::generator_trace::RelativeSite>,
    debug: ObjectNotes,
    frame: u32,
    reports: Vec<(usize, super::ErrorSite, Surroundings, super::ReportMessage)>,
    // Local symbols that first requested a shared field-load routine.
    helpers: [Option<usize>; OBJECT_HELPERS],
    prefixes: Vec<(usize, Span)>,
    templates: Vec<Request>,
    literals: Vec<Literal>,
    closures: Vec<Closure>,
    boxes: Vec<String>,
    joined_products: Vec<String>,
    cells: Vec<CellImport>,
    stops: Vec<(usize, usize)>,
    roots: Vec<bool>,
}

// The optimizer can defer a read, or box a loop variable shared with
// another thread. These decisions consult program-wide name sets. Track
// negative answers as well so a newly introduced write invalidates the
// readers that relied on its absence.
#[derive(Clone, Copy, Eq, PartialEq, Ord, PartialOrd, serde::Serialize, serde::Deserialize)]
pub(super) enum BindingFact {
    Assigned,
    Shared,
    WrittenByFunction,
    SharedGlobal,
    // A value method can be shadowed by an extension with the same
    // receiver and arity. Save negative lookups with the built-in call.
    Function(usize),
    TracedProduct,
}

pub(super) type BindingQueries =
    std::collections::BTreeMap<BindingFact, std::collections::BTreeMap<String, bool>>;

impl<M: Machine> Emitter<M> {
    pub(super) fn binding_query(&self, fact: BindingFact, name: &str) -> bool {
        let value = match fact {
            BindingFact::TracedProduct => self.traced_products.contains(name),
            BindingFact::Assigned => self.mutable_names.contains(name),
            BindingFact::Shared => {
                self.used_by_functions.contains(name) || self.must_box.contains(name)
            }
            BindingFact::WrittenByFunction => self.assigned_by_functions.contains(name),
            BindingFact::SharedGlobal => self.shared_globals.contains(name),
            BindingFact::Function(arity) => self.function_exists(name, arity),
        };
        if let Some(active) = self.binding_queries.borrow_mut().as_mut() {
            let names = active.entry(fact).or_default();
            if !names.contains_key(name) {
                names.insert(name.to_owned(), value);
            }
        }
        value
    }
}

// Creation order, capture layout and writes of a link-local lambda
// ordinal. A lambda can have been discovered during type prediction
// before the first instruction that constructs its value.
#[derive(serde::Serialize, serde::Deserialize)]
struct Closure {
    // Discovered during type prediction, before this fragment ran.
    prerequisite: bool,
    params: Vec<String>,
    body: Expr,
    text: String,
    captures: Vec<(String, CaptureType, bool)>,
    sites: Vec<usize>,
}

#[derive(serde::Serialize, serde::Deserialize)]
enum CaptureType {
    Imported(PortableType),
    // A previously constructed lambda can be captured by another
    // lambda in the same body. Refer to its definition in creation
    // order, never to the publishing program's dispatch number.
    Local(Vec<usize>),
}

impl CaptureType {
    fn capture(
        ty: ValueType,
        tables: &super::TypeTables,
        layouts: &[ValueType],
        ids: &[u32],
    ) -> Option<Self> {
        if let Some(t) = PortableType::local(ty, tables, layouts) {
            return Some(Self::Imported(t));
        }
        let ValueType::Closure(members) = ty else {
            return None;
        };
        let members = tables.members(members);
        if members.is_empty() {
            return None;
        }
        let positions = members
            .iter()
            .map(|id| ids.iter().position(|v| v == id))
            .collect::<Option<_>>()?;
        Some(Self::Local(positions))
    }
    fn valid(&self, tables: &super::TypeTables, layouts: &[ValueType], ordinal: usize) -> bool {
        match self {
            Self::Imported(ty) => ty.valid(tables, layouts),
            Self::Local(positions) => {
                !positions.is_empty() && positions.iter().all(|&i| i < ordinal)
            }
        }
    }
    fn resolve(&self, tables: &super::TypeTables, layouts: &[ValueType], ids: &[u32]) -> ValueType {
        match self {
            Self::Imported(ty) => ty.value(tables, layouts),
            Self::Local(positions) => {
                ValueType::Closure(tables.closure_set(positions.iter().map(|&i| ids[i]).collect()))
            }
        }
    }
}

#[derive(Clone, Copy, Eq, PartialEq, serde::Serialize, serde::Deserialize)]
pub(super) enum CellImport {
    Shared(crate::machine::SharedCell),
    Stop,
    Callback,
}

#[derive(serde::Serialize, serde::Deserialize)]
enum Request {
    Generic(Template),
    Callback {
        closure: usize,
        parameters: Vec<crate::foreign_abi::CType>,
        result: crate::foreign_abi::CType,
        span: Span,
        offset: Option<u32>,
    },
    Member(PortableType, usize),
    Dispatcher(PortableType),
}

// A specialized call imports a declaration and its concrete signature.
// The client's function table and specialization ordinals are local to
// that link. Compiler-generated collection calls need the same imports.
#[derive(serde::Serialize, serde::Deserialize)]
struct Template {
    name: String,
    // A dispatcher adaptor calls the member in the current program.
    // No publishing ordinal is stored in its text or cache key.
    member: bool,
    // The function slot of a callback adapter follows the closure ABI.
    direct: Option<usize>,
    // Compiler-generated map, set, list and array operations can have
    // names unrelated to the source-level call. Test their provenance.
    runtime: bool,
    recursive_text: Option<Span>,
    // A template with no independently known result needs evidence for
    // the concrete ABI selected by the specialization fixpoint.
    inferred: bool,
    arguments: Vec<PortableType>,
    lambdas: Vec<(String, usize)>,
    dictionaries: Vec<Dictionary>,
    captures: Vec<(usize, String, PortableType, bool)>,
    // Globals read by a supplied argument in addition to the template.
    // Their layout and boxing are checked in the caller's ABI.
    extra_globals: Vec<usize>,
    result: PortableType,
}

// Each dictionary is a named sequence of fields pointing into the
// same graph as ordinary higher-order parameters.
type Dictionary = (String, Vec<(String, usize)>);

fn relocate_dicts(
    dicts: &[Dictionary],
    mut slot: impl FnMut(usize) -> Option<usize>,
) -> Option<Vec<Dictionary>> {
    dicts
        .iter()
        .map(|(name, fields)| {
            Some((
                name.clone(),
                fields
                    .iter()
                    .map(|(field, id)| Some((field.clone(), slot(*id)?)))
                    .collect::<Option<_>>()?,
            ))
        })
        .collect()
}

// A supplied callback can close over another local callback. Record
// that graph once per object. Parameters precede literal nodes, and
// multiple uses of one node preserve the same identity at the link.
#[derive(serde::Serialize, serde::Deserialize)]
struct Literal {
    params: Vec<String>,
    body: Expr,
    edges: Vec<(String, usize)>,
    dictionaries: Vec<Dictionary>,
    // A worker mirrors its parent's frame. Functions declared there
    // read the same offsets. Forwarded functions use hidden slots.
    local_frame: bool,
    values: Vec<(String, u32, PortableType)>,
}

struct TemplateImports<'a> {
    named: &'a std::collections::BTreeSet<String>,
    visible: &'a [super::Hidden],
    hidden: &'a std::collections::BTreeMap<String, Vec<super::Hidden>>,
}

impl Body {
    /// Replace length-prefixed strings from the end, so the saved offsets
    /// of earlier strings are still valid. All following literals are
    /// aligned to eight bytes by Machine::intern_bytes_object.
    fn relocate_prefixes(&mut self, prefix: impl Fn(Span) -> String) -> Option<()> {
        for &(at, span) in self.prefixes.iter().rev() {
            let data = &mut self.text.constants;
            let start = at.checked_add(8)?;
            let length = u64::from_le_bytes(data.get(at..start)?.try_into().ok()?) as usize;
            let end = start.checked_add(length)?;
            if end > data.len() {
                return None;
            }
            let message = prefix(span);
            if data.get(start..end)? == message.as_bytes() {
                continue;
            }
            let mut bytes = (message.len() as u64).to_le_bytes().to_vec();
            bytes.extend_from_slice(message.as_bytes());
            let old_end = if end < data.len() {
                bytes.resize(bytes.len().next_multiple_of(8), 0);
                end.checked_next_multiple_of(8)?
            } else {
                end
            };
            if old_end > data.len() {
                return None;
            }
            for (_, _, offset) in &mut self.text.literals {
                if *offset >= old_end {
                    *offset = (*offset - old_end) + at + bytes.len();
                } else if *offset > at {
                    return None;
                }
            }
            data.splice(at..old_end, bytes);
        }
        Some(())
    }
}

pub const NATIVE_LAYOUT: &str = "native-layout-4";

#[derive(serde::Serialize, serde::Deserialize)]
pub(super) struct Unit<T = Vec<u8>> {
    path: String,
    start: usize,
    end: usize,
    code: usize,
    #[serde(
        serialize_with = "crate::machine::serialize_bytes",
        bound(serialize = "T: AsRef<[u8]>")
    )]
    object: T,
}

fn bindings<'a>(pattern: &'a klassic_syntax::Pattern, names: &mut Vec<&'a str>) -> bool {
    use klassic_syntax::Pattern;
    match pattern {
        Pattern::Constructor { args, .. } => args.iter().all(|p| bindings(p, names)),
        Pattern::Variable { name, .. } => {
            names.push(name);
            true
        }
        Pattern::Field { value, .. } => bindings(value, names),
        Pattern::Wildcard { .. }
        | Pattern::LiteralInt { .. }
        | Pattern::LiteralBool { .. }
        | Pattern::LiteralString { .. }
        | Pattern::LiteralNull { .. } => true,
    }
}

fn involves_heap(expr: &Expr) -> bool {
    if matches!(
        expr,
        Expr::String { .. }
            | Expr::StringInterpolation { .. }
            | Expr::ListLiteral { .. }
            | Expr::MapLiteral { .. }
            | Expr::SetLiteral { .. }
            | Expr::Null { .. }
            | Expr::Foreach { .. }
    ) {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |e| found = found || involves_heap(e));
    found
}
// These builtins generate instructions at the point of use. The actual
// lambda and its free variables must still be checked with the caller.
fn intrinsic(name: &str) -> bool {
    matches!(
        name,
        "cons"
            | "foldLeft"
            | "map"
            | "__mapped"
            | "__filtered"
            | "double"
            | "sqrt"
            | "floor"
            | "ceil"
            | "round"
            | "abs"
            | "Math#gcd"
            | "isEmpty"
            | "contains"
            | "__samePart"
            | "isEmptyString"
            | "tail"
            | "head"
            | "Array#new"
            | "String#byteLength"
            | "Array#revision"
            | "Array#size"
            | "toList"
            | "Array#get"
            | "Array#set"
            | "__fail"
            | "__ref"
            | "__none"
            | "__arrayNew"
            | "__arrayIsFull"
            | "__arrayGrow"
            | "__arrayAppend"
            | "__textOfBytes"
            | "__copyBytes"
            | "__putText"
            | "Array#empty"
            | "Array#push"
            | "String#length"
            | "__extern"
            | "__lasting"
            | "__peekWord"
            | "__peekByte"
            | "__pokeWord"
            | "__pokeByte"
            | "__absent"
            | "int"
            | "long"
            | "length"
            | "String#byteAt"
            | "String#byteSlice"
            | "Array#toList"
            | "Array#pop"
            | "Map#size"
            | "Map#put"
            | "Map#keys"
            | "Map#values"
            | "Map#get"
            | "Set#size"
            | "Set#add"
            | "Array#fromList"
            | "size"
            | "toString"
            | "substring"
            | "startsWith"
            | "endsWith"
            | "__doubleBits"
            | "__doubleFromBits"
            | "__entryValue"
            | "__entryNext"
            | "__int"
            | "__field"
            | "__object"
            | "__header"
            | "__counts"
            | "__item"
            | "__inPlace"
            | "__ownedBy"
            | "__itemOwnedBy"
            | "__withField"
            | "__setField"
            | "__treeGet"
            | "__hash"
            | "__float32ToString"
            | "Set#toList"
            | "thread"
            | "__stopCell"
            | "__hashInto"
            | "__hashParts"
            | "__hashLike"
            | "__same"
            | "__equalsMayDiffer"
            | "__float64ToInt64"
            | "__int64ToFloat64"
            | "__stringAt"
            | "__pokeText"
            | "__stringOfBytes"
            | "__isInt64"
            | "join"
            | "split"
            | "replaceAll"
            | "__replaceLiteral"
            | "Map#containsKey"
            | "Map#isEmpty"
            | "Set#isEmpty"
            | "indexOf"
            | "lastIndexOf"
            | "toLowerCase"
            | "toUpperCase"
            | "trimRight"
            | "trimLeft"
            | "__parseInt64"
            | "String#parseInt"
            | "__handler"
            | "print"
            | "println"
            | "printError"
            | "printlnError"
            | "FileInput#all"
            | "FileInput#readAll"
            | "StandardInput#all"
            | "FileOutput#write"
            | "FileOutput#append"
            | "FileOutput#delete"
            | "String#parseDouble"
            | "String#isInt"
            | "String#isDouble"
            | "__zoneOffset"
            | "__bytesAt"
            | "__net"
            | "__childRead"
            | "__childWrite"
            | "__childClose"
            | "__childWait"
            | "__childEnded"
            | "__childStop"
            | "__startChild"
            | "Process#exit"
            | "sleep"
            | "FileOutput#writeLines"
            | "FileInput#readLines"
            | "StandardInput#lines"
            | "stdin"
            | "String#byteIndexOf"
            | "String#byteLastIndexOf"
            | "Map#remove"
            | "put"
            | "get"
            | "Map#getOrElse"
            | "getOrElse"
            | "repeat"
            | "filter"
            | "at"
            | "Dir#copy"
            | "Dir#list"
            | "Dir#listFull"
            | "Dir#exists"
            | "FileOutput#exists"
            | "Dir#current"
            | "Dir#isDirectory"
            | "Dir#isFile"
            | "Dir#mkdir"
            | "Dir#mkdirs"
            | "Dir#delete"
            | "Dir#move"
            | "Dir#home"
            | "Dir#temp"
            | "getEnv"
            | "hasEnv"
            | "env"
            | "args"
            | "Environment#get"
            | "Environment#exists"
            | "Environment#vars"
            | "CommandLine#args"
            | "trim"
            | "Time#nowMillis"
            | "Time#nanos"
            | "__attempt"
            | "Map#empty"
            | "Set#contains"
            | "Set#empty"
    )
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Reference {
    Named,
    Value,
    Local,
    Field,
    Constructor,
    Annotation,
}

// A checked tree can reference several sources, including a default
// argument or a literal expanded at its use. Assign its ranges in tree
// order and let the linker rebind each one against the current tree.
fn tree_key<T: serde::Serialize>(
    tree: &T,
    origin: Span,
    sections: &mut Vec<Span>,
) -> Result<Vec<u8>, postcard::Error> {
    let (encoded, extra) =
        klassic_span::record_span_sections(&[origin], || postcard::to_allocvec(tree));
    sections.push(origin);
    sections.extend(extra);
    encoded
}

// Only an explicitly declared local can introduce a named schema
// independently of the function signature and its callees. Intern it
// before loading debug locals or specialization arguments.
fn local_annotations<'a>(
    expr: &'a Expr,
    annotations: &mut std::collections::BTreeMap<&'a str, Span>,
    mutables: &mut Vec<&'a str>,
    mut sections: Option<&mut Vec<Span>>,
) {
    // Simplification can substitute an expression from another function
    // before code generation (e.g. a returned lambda). Its source may be
    // on either side of the caller. Visit in key order so each source
    // range moves with the corresponding node of the new tree.
    if let Some(ranges) = &mut sections {
        let span = expr.span();
        if !ranges
            .iter()
            .any(|s| s.start <= span.start && span.end <= s.end)
        {
            ranges.push(span);
        }
    }
    if let Expr::VarDecl {
        annotation: Some(annotation),
        mutable,
        ..
    } = expr
        && (*mutable
            || annotation
                .text
                .trim_start_matches('#')
                .starts_with("Array<"))
    {
        annotations
            .entry(&annotation.text)
            .or_insert(annotation.span);
    }
    if let Expr::VarDecl {
        name,
        mutable: true,
        ..
    } = expr
    {
        mutables.push(name);
    }
    expr.for_each_child(&mut |child| {
        local_annotations(child, annotations, mutables, sections.as_deref_mut())
    });
}

fn closed<'a>(
    node: &'a Expr,
    names: &mut Vec<&'a str>,
    calls: &mut impl FnMut(&'a str, Reference) -> bool,
) -> bool {
    match node {
        Expr::Call {
            callee, arguments, ..
        } => {
            if let Expr::FieldAccess { target, field, .. } = callee.as_ref() {
                // The emitter records extension lookup on the concrete
                // receiver. A call that selected a user function must
                // also have an import for it, verified after dispatch.
                let builtin =
                    if arguments.is_empty() && matches!(field.as_str(), "size" | "isEmpty") {
                        "Array#size"
                    } else if intrinsic(field) {
                        field
                    } else {
                        // A record field may be an open function. Require
                        // its dispatcher in a reachable receiver schema.
                        return calls(field, Reference::Field)
                            && closed(target, names, calls)
                            && arguments.iter().all(|a| closed(a, names, calls));
                    };
                return calls(builtin, Reference::Named)
                    && closed(target, names, calls)
                    && arguments.iter().all(|a| closed(a, names, calls));
            }
            let mut head = callee.as_ref();
            while let Expr::Call {
                callee, arguments, ..
            } = head
            {
                if !arguments.iter().all(|a| closed(a, names, calls)) {
                    return false;
                }
                head = callee;
            }
            let Expr::Identifier { name, .. } = head else {
                // The factory can simplify to a block, match, or
                // lambda. Its lexical scope ends before the arguments.
                return closed(head, names, calls)
                    && arguments.iter().all(|arg| closed(arg, names, calls));
            };
            if name == "replaceAll"
                && !matches!(arguments.get(1), Some(Expr::String { value, .. }) if !value.is_empty() && value != "[0-9]")
                && !calls("klassicBuiltinReplaceAll", Reference::Named)
            {
                return false;
            }
            let kind = if names.contains(&name.as_str()) {
                Reference::Local
            } else {
                Reference::Named
            };
            // Application of a returned function has one dependency
            // on the factory. The returned closure and the specialized
            // call are recorded by the emitter, like any indirect call.
            if !calls(name, kind) {
                return false;
            }
            arguments.iter().all(|arg| {
                if let Expr::Lambda { params, body, .. } = arg
                    && matches!(
                        name.as_str(),
                        "foldLeft" | "map" | "__mapped" | "__filtered"
                    )
                {
                    let mark = names.len();
                    names.extend(params.iter().map(String::as_str));
                    let ok = closed(body, names, calls);
                    names.truncate(mark);
                    ok
                } else {
                    closed(arg, names, calls)
                }
            })
        }
        Expr::Lambda { params, body, .. } => {
            let depth = names.len();
            names.extend(params.iter().map(String::as_str));
            let ok = closed(body, names, calls);
            names.truncate(depth);
            ok
        }
        Expr::RecordConstructor {
            name, arguments, ..
        } => {
            calls(name, Reference::Constructor) && arguments.iter().all(|a| closed(a, names, calls))
        }
        Expr::StringInterpolation { parts, .. } => parts.iter().all(|part| match part {
            super::StringPart::Literal(_) => true,
            super::StringPart::Interpolation(expr) => closed(expr, names, calls),
        }),
        Expr::Identifier { name, .. } => {
            names.contains(&name.as_str()) || calls(name, Reference::Value)
        }
        Expr::RecordLiteral { fields, .. } => {
            fields.iter().all(|(_, value)| closed(value, names, calls))
        }
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
            elements.iter().all(|e| closed(e, names, calls))
        }
        Expr::MapLiteral { entries, .. } => entries
            .iter()
            .all(|(k, v)| closed(k, names, calls) && closed(v, names, calls)),
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => {
            let depth = names.len();
            let ok = closed(iterable, names, calls);
            names.push(binding);
            let ok = ok && closed(body, names, calls);
            names.truncate(depth);
            ok
        }
        Expr::While {
            condition, body, ..
        } => closed(condition, names, calls) && closed(body, names, calls),
        Expr::ExitTarget { body, .. } | Expr::Exit { value: body, .. } => {
            closed(body, names, calls)
        }
        Expr::Cleanup { body, cleanup, .. } => {
            closed(body, names, calls) && closed(cleanup, names, calls)
        }
        Expr::Null { .. }
        | Expr::String { .. }
        | Expr::Int { .. }
        | Expr::Bool { .. }
        | Expr::Double { .. }
        | Expr::Unit { .. } => true,
        Expr::Match {
            scrutinee, arms, ..
        } => {
            let depth = names.len();
            closed(scrutinee, names, calls)
                && arms.iter().all(|arm| {
                    let ok = bindings(&arm.pattern, names)
                        && arm.guard.as_ref().is_none_or(|g| closed(g, names, calls))
                        && closed(&arm.body, names, calls);
                    names.truncate(depth);
                    ok
                })
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => {
            let depth = names.len();
            let mut branch = |expr| {
                let ok = closed(expr, names, calls);
                names.truncate(depth);
                ok
            };
            branch(condition) && branch(then_branch) && else_branch.as_deref().is_none_or(branch)
        }
        Expr::Unary { expr, .. } => closed(expr, names, calls),
        Expr::FieldAccess { target, field, .. } => {
            !field.starts_with('_') && closed(target, names, calls)
        }
        Expr::Block { expressions, .. } => {
            let depth = names.len();
            let ok = expressions.iter().all(|e| closed(e, names, calls));
            names.truncate(depth);
            ok
        }
        Expr::VarDecl {
            name,
            value,
            annotation,
            mutable,
            ..
        } => {
            // Match statement lowering. A fixed binding takes its
            // representation from the initializer. Arrays can widen in
            // place, so also consult their declared element type.
            if annotation.as_ref().is_some_and(|ty| {
                (*mutable || ty.text.trim_start_matches('#').starts_with("Array<"))
                    && !calls(&ty.text, Reference::Annotation)
            }) || !closed(value, names, calls)
            {
                return false;
            }
            names.push(name);
            true
        }
        Expr::Assign { name, value, .. } => {
            names.contains(&name.as_str()) && closed(value, names, calls)
        }
        Expr::Binary {
            op:
                BinaryOp::Add
                | BinaryOp::Subtract
                | BinaryOp::Multiply
                | BinaryOp::Divide
                | BinaryOp::Remainder
                | BinaryOp::ShiftLeft
                | BinaryOp::ShiftRight
                | BinaryOp::Shift(_)
                | BinaryOp::Long(_)
                | BinaryOp::ULong(_)
                | BinaryOp::BitAnd
                | BinaryOp::BitOr
                | BinaryOp::BitXor
                | BinaryOp::Less
                | BinaryOp::LessEqual
                | BinaryOp::Greater
                | BinaryOp::GreaterEqual
                | BinaryOp::Equal
                | BinaryOp::NotEqual
                | BinaryOp::LogicalAnd
                | BinaryOp::LogicalOr,
            lhs,
            rhs,
            ..
        } => closed(lhs, names, calls) && closed(rhs, names, calls),
        _ => false,
    }
}

// A thread begins by copying its parent's frame. Keep the deferred
// entry and the slot offsets it reads together. Root numbers in the
// child refer either to the parent's cells or to roots in this body.
#[derive(serde::Serialize, serde::Deserialize)]
enum ThreadRoot {
    Parent(usize),
    Local(u32),
}

#[derive(serde::Serialize, serde::Deserialize)]
struct ThreadEntry {
    entry: usize,
    body: Expr,
    span: Span,
    frame: u32,
    boxed: Vec<u32>,
    cells: Vec<(u32, ThreadRoot, bool)>,
    values: Vec<(String, u32, PortableType)>,
    functions: Vec<(String, usize)>,
    aliases: Vec<(String, String)>,
    captures: Vec<(usize, String, u32, PortableType)>,
}

// A temporary tuple, array or record can occur only in debug information,
// a capture or a specialized call. Keep its declaration and its dependencies
// in the object. A consumer resolves the names and validates the schemas
// before using any of the code. Child layouts precede their users.
#[derive(serde::Serialize, serde::Deserialize)]
enum LocalLayout {
    // An object can create a callback and use it in a temporary array
    // or a specialization before returning. The linker registers these
    // in creation order after validating the whole request.
    Callback(usize),
    // A previously instantiated closure is imported by its definition
    // and capture ABI, independent of where it appeared in the publisher.
    ExistingCallback(Span, Vec<u8>),
    Dispatcher(Vec<PortableType>, PortableType),
    Element(PortableType),
    Map(PortableType, PortableType),
    Set(PortableType),
    Enum(String, Vec<u8>, Vec<Vec<PortableType>>),
    Record(String, Vec<u8>),
    Structural(Vec<(String, PortableType)>),
    Instance(String, Vec<u8>, Vec<PortableType>),
    Alternatives(Vec<PortableType>),
}

// A layout number is local to one emitter. Number the reachable schema
/// in field/variant order instead. Repeated links also encode recursive
/// types without recursing on the compiler stack.
#[derive(serde::Serialize)]
enum Shape<'a> {
    Simple(PortableType),
    Record(&'a str, &'a [String], Vec<(&'a str, usize)>),
    Enum(&'a (String, Vec<(String, usize)>), Vec<Vec<usize>>),
    List(usize),
    Set(usize),
    Map(usize, usize),
    Nullable(usize),
    Dispatcher(Vec<usize>, usize),
    Alternatives(Vec<usize>),
    Closed(&'a [String], &'a str, Vec<u8>, Vec<(&'a str, usize, bool)>),
}

#[derive(serde::Serialize)]
enum Abi {
    Plain(PortableType),
    Graph(usize),
}

// Intern the graph of a root once per object. Slot numbers are assigned
// in encounter order. A change in another object's traversal cannot
// renumber a debug local or an imported closure in this object.
#[derive(Default)]
struct Layouts<'a> {
    roots: Vec<ValueType>,
    graphs: Vec<Vec<Shape<'a>>>,
    types: Vec<ValueType>,
}

#[derive(serde::Serialize)]
struct HiddenConvention {
    register_call: bool,
    fields: Vec<(String, Abi, bool)>,
}

#[derive(serde::Serialize)]
enum Expanded<'a> {
    Plain(&'a PortableType),
    Graph(&'a [Shape<'a>]),
}

impl Layouts<'_> {
    // The reverse dependency graph compares providers across many distinct
    // consumers. Expand only the provider's own roots for its stamp, never
    // the consumer's local indices or any unrelated layouts.
    fn expanded<'b>(&'b self, abi: &'b Abi) -> Expanded<'b> {
        match abi {
            Abi::Plain(ty) => Expanded::Plain(ty),
            Abi::Graph(i) => Expanded::Graph(&self.graphs[*i]),
        }
    }

    fn hidden<'b>(&'b self, convention: &'b HiddenConvention) -> impl serde::Serialize + 'b {
        (
            convention.register_call,
            convention
                .fields
                .iter()
                .map(|(name, ty, boxed)| (name, self.expanded(ty), boxed))
                .collect::<Vec<_>>(),
        )
    }
}

impl super::GenericFunction {
    // Some unannotated functions can never return, e.g. a helper that
    // terminates with a runtime failure. The signature stamp must reflect
    // this fact even if a later edit leaves all annotations unchanged.
    fn object_return(&self) -> Option<ValueType> {
        self.declared_return.or_else(|| {
            let mut body = &*self.body;
            while let Expr::Block { expressions, .. } = body {
                body = expressions.last()?;
            }
            // A match with literal arms has the same result for every
            // specialization. Include that result in the imported ABI.
            if let Expr::Match { arms, .. } = body
                && !arms.is_empty()
                && arms.iter().all(|arm| matches!(arm.body, Expr::Bool { .. }))
            {
                return Some(ValueType::Bool);
            }
            if let Expr::Call { callee, .. } = body
                && let Expr::Identifier { name, .. } = callee.as_ref()
            {
                if matches!(name.as_str(), "__fail" | "__assert_failed" | "Process#exit") {
                    return Some(ValueType::Never);
                }
                return super::generator_arrays::fixed_result(name);
            }
            None
        })
    }
    fn predicts_nested_lambda(&self) -> bool {
        fn nested(e: &Expr) -> bool {
            matches!(e, Expr::Lambda { .. }) || crate::expr_walk::children(e).any(nested)
        }
        self.takes_callback() && (self.object_return().is_none() || nested(&self.body))
    }

    fn takes_callback(&self) -> bool {
        self.param_annotations
            .iter()
            .flatten()
            .any(|ty| super::generator_closures::function_type_parts(ty).is_some())
    }
}

impl<M: Machine> Emitter<M> {
    // A later link can share storage allocated earlier by another body.
    // Preserve the first-use order for initially absent cells as well.
    pub(super) fn shared_cell(
        &mut self,
        slot: crate::machine::SharedCell,
    ) -> crate::machine::Address<M> {
        use crate::machine::SharedCell::*;
        let place = match slot {
            ForeignUsed => &mut self.foreign.text_used,
            ForeignBuffer => &mut self.foreign.text,
            TableSeed => &mut self.hash_secret,
            TableOwner => &mut self.last_owner,
            Recovery => &mut self.recover_cell,
            RandomState => &mut self.random_state_cell,
            TextPosition => &mut self.text_place.cells,
            ClosureTable => &mut self.closure_table,
            ForeignRegisters => &mut self.foreign.registers,
        };
        let fresh = place.is_none();
        let address = *place.get_or_insert_with(|| self.asm.reserve_cells(slot.words()));
        if !self
            .object_cells
            .iter()
            .any(|&(other, _, _)| other == CellImport::Shared(slot))
        {
            self.object_cells
                .push((CellImport::Shared(slot), M::cell_symbol(address), fresh));
        }
        address
    }

    // A generated record copy can have no return annotation even
    // though its last expression constructs a specific nominal type.
    // Stamp the schema, including field order, on the importing call.
    fn template_result(&self, function: &super::GenericFunction) -> Option<ValueType> {
        function.object_return().or_else(|| {
            let mut body = function.body.as_ref();
            while let Expr::Block { expressions, .. } = body {
                body = expressions.last()?;
            }
            // A forwarding helper which delegates to a terminal
            // generic also diverges. Recompute the dependency from
            // the current declaration each time the key is built.
            if let Expr::Call { callee, .. } = body
                && let Expr::Identifier { name, .. } = callee.as_ref()
                && name.starts_with("__mod_")
                && !function.params.contains(name)
                && !self.functions.has(name.as_str())
            {
                let mut candidates = self.generic_functions.places(name.as_str());
                let target = candidates.next()?;
                if candidates.next().is_none()
                    && self.generic_functions[target].object_return() == Some(ValueType::Never)
                {
                    return Some(ValueType::Never);
                }
            }
            let Expr::RecordConstructor { name, .. } = body else {
                return None;
            };
            if self.generic_records.with(name.as_str()).next().is_some() {
                return None;
            }
            let mut records = self
                .records
                .places(name.as_str())
                .filter(|&i| self.records[i].usable);
            let record = records.next()?;
            records
                .next()
                .is_none()
                .then_some(ValueType::Record(record as u32))
        })
    }

    // A forwarding method need not repeat the callee's annotations.
    // When its result is one of the arguments unchanged, identify the
    // actual parameter and depend on the forwarded declaration as well.
    fn forwarded_result<'a>(&self, f: &'a super::GenericFunction) -> Option<(&'a str, &'a str)> {
        let Expr::Call {
            callee, arguments, ..
        } = f.body.as_ref()
        else {
            return None;
        };
        let Expr::Identifier { name, .. } = callee.as_ref() else {
            return None;
        };
        if !name.starts_with("__mod_") || f.params.contains(name) || self.functions.has(name) {
            return None;
        }
        let mut choices = self.generic_functions.with(name.as_str());
        let target = choices.next()?;
        if choices.next().is_some() || target.params.len() != arguments.len() {
            return None;
        }
        let annotation = target.return_annotation.as_ref()?;
        let i = target
            .param_annotations
            .iter()
            .position(|ty| ty.as_ref() == Some(annotation))?;
        let Expr::Identifier { name: param, .. } = arguments.get(i)? else {
            return None;
        };
        f.params.contains(param).then_some((name, param))
    }

    fn enum_stamp(&self, decl: usize) -> Option<Vec<u8>> {
        postcard::to_allocvec(&(
            &self.generic_enums[decl],
            &self.enum_type_params[decl],
            &self.enum_annotations[decl],
        ))
        .ok()
    }

    fn record_stamp(&self, ty: ValueType) -> Option<Vec<u8>> {
        let mut graph = Layouts::default();
        self.object_abi(ty, &mut graph)?;
        // A record carried as data can contain an open function. Its
        // dispatcher signature belongs to the layout. Any actual call
        // also needs a resolved code relocation. Never embed a lambda ID.
        if graph
            .types
            .iter()
            .any(|t| matches!(t, ValueType::Closure(set) if self.dispatcher_layout(*set).is_none()))
        {
            return None;
        }
        postcard::to_allocvec(&graph.graphs).ok()
    }

    fn local_layout(
        &self,
        ty: ValueType,
        types: &mut Vec<ValueType>,
        extra: &mut Vec<LocalLayout>,
        active: &mut Vec<ValueType>,
    ) -> Option<PortableType> {
        if let Some(t) = PortableType::local(ty, &self.types, types) {
            return Some(t);
        }
        if active.contains(&ty) {
            return None;
        }
        active.push(ty);
        let layout = match ty {
            ValueType::Closure(set) if self.dispatcher_layout(set).is_some() => {
                let (params, ret, _) = self.dispatcher_layout(set)?;
                let params = params
                    .iter()
                    .map(|&t| self.local_layout(t, types, extra, active))
                    .collect::<Option<_>>()?;
                LocalLayout::Dispatcher(params, self.local_layout(ret, types, extra, active)?)
            }
            ValueType::Closure(set) if self.types.members(set).len() > 1 => {
                let alternatives = self
                    .types
                    .members(set)
                    .iter()
                    .map(|id| {
                        let member = ValueType::Closure(self.types.closure_set(vec![*id]));
                        self.local_layout(member, types, extra, active)
                    })
                    .collect::<Option<_>>()?;
                LocalLayout::Alternatives(alternatives)
            }
            ValueType::Closure(_) => {
                let id = &self.types.single(ty)?;
                if let Some(position) = self
                    .object_closures
                    .iter()
                    .filter(|(_, site)| site.is_none())
                    .position(|(n, _)| n == id)
                {
                    LocalLayout::Callback(position)
                } else {
                    let mut graph = Layouts::default();
                    self.object_abi(ty, &mut graph)?;
                    let code = &self.closures.get(*id as usize)?.body;
                    LocalLayout::ExistingCallback(
                        code.span(),
                        postcard::to_allocvec(&graph.graphs).ok()?,
                    )
                }
            }
            ValueType::Enum(i) => {
                let (decl, variants) = &self.enum_shapes[i as usize];
                let name = &self.generic_enums[*decl].0;
                let payload = variants
                    .iter()
                    .map(|args| {
                        args.iter()
                            .map(|&t| self.local_layout(t, types, extra, active))
                            .collect::<Option<_>>()
                    })
                    .collect::<Option<_>>()?;
                LocalLayout::Enum(name.clone(), self.enum_stamp(*decl)?, payload)
            }
            ValueType::Record(i) => {
                let record = &self.records[i as usize];
                if record.name.is_empty() && record.declared.is_empty() {
                    LocalLayout::Structural(
                        record
                            .fields
                            .iter()
                            .map(|(field, ty)| {
                                Some((field.clone(), self.local_layout(*ty, types, extra, active)?))
                            })
                            .collect::<Option<_>>()?,
                    )
                } else {
                    // A private generic record may have its first and only
                    // constructor in this fragment. Import its field types
                    // independently from the declaration it instantiates.
                    if record.declared.is_empty()
                        && !self.is_recursive_record(&record.name)
                        && let Some(schema) = self.generic_records.with(record.name.as_str()).next()
                        && schema
                            .fields
                            .iter()
                            .map(|(n, _)| n)
                            .eq(record.fields.iter().map(|(n, _)| n))
                    {
                        let stamp =
                            postcard::to_allocvec(&(&schema.params, &schema.fields)).ok()?;
                        let fields = record
                            .fields
                            .iter()
                            .map(|(_, t)| self.local_layout(*t, types, extra, active))
                            .collect::<Option<_>>()?;
                        LocalLayout::Instance(record.name.clone(), stamp, fields)
                    } else {
                        LocalLayout::Record(record.name.clone(), self.record_stamp(ty)?)
                    }
                }
            }
            ValueType::Map(k, v) => {
                let key = self.types.elem_value_type(k);
                let value = self.types.elem_value_type(v);
                if self.types.list_elem_of(key)? != k || self.types.list_elem_of(value)? != v {
                    return None;
                }
                LocalLayout::Map(
                    self.local_layout(key, types, extra, active)?,
                    self.local_layout(value, types, extra, active)?,
                )
            }
            ValueType::Set(e) => {
                let element = self.types.elem_value_type(e);
                if self.types.list_elem_of(element)? != e {
                    return None;
                }
                LocalLayout::Set(self.local_layout(element, types, extra, active)?)
            }
            ValueType::Nullable(e) | ValueType::List(e) => {
                let element = self.types.elem_value_type(e);
                let reference = self.local_layout(element, types, extra, active)?;
                if !types.contains(&element) {
                    types.push(element);
                    extra.push(LocalLayout::Element(reference));
                }
                active.pop();
                return PortableType::local(ty, &self.types, types);
            }
            _ => return None,
        };
        active.pop();
        extra.push(layout);
        types.push(ty);
        Some(PortableType::Layout(types.len() - 1))
    }

    fn link_local_layouts(
        &mut self,
        types: &mut Vec<ValueType>,
        extra: &[LocalLayout],
        closures: &[Closure],
        dispatchers: &mut Vec<(Vec<ValueType>, ValueType)>,
    ) -> Option<()> {
        let fresh = closures.iter().filter(|c| !c.prerequisite).count();
        for layout in extra {
            let ty = match layout {
                LocalLayout::Dispatcher(params, ret) => {
                    if !ret.valid(&self.types, types)
                        || !params.iter().all(|t| t.valid(&self.types, types))
                    {
                        return None;
                    }
                    let params = params
                        .iter()
                        .map(|ty| ty.value(&self.types, types))
                        .collect::<Vec<_>>();
                    let result = ret.value(&self.types, types);
                    if let Some(ty) = self.existing_dispatcher(&params, result) {
                        ty
                    } else {
                        // A private generic record can introduce a new
                        // dispatcher. Reserve only a local type index until
                        // every requirement has been checked.
                        let index = self.open_functions.len() + dispatchers.len();
                        dispatchers.push((params, result));
                        ValueType::Closure(self.types.closure_set(vec![u32::MAX - index as u32]))
                    }
                }
                LocalLayout::ExistingCallback(span, stamp) => {
                    self.closures.places(span).find_map(|i| {
                        let ty = ValueType::Closure(self.types.closure_set(vec![i as u32]));
                        let mut graph = Layouts::default();
                        self.object_abi(ty, &mut graph)?;
                        (postcard::to_allocvec(&graph.graphs).ok()? == *stamp).then_some(ty)
                    })?
                }
                LocalLayout::Alternatives(members) => {
                    let mut ids = Vec::with_capacity(members.len());
                    for member in members {
                        if !member.valid(&self.types, types) {
                            return None;
                        }
                        let Some(id) = &self.types.single(member.value(&self.types, types)) else {
                            return None;
                        };
                        ids.push(*id);
                    }
                    // The emitted tests are ordered by creation, so a change
                    // of order requires another dispatch specialization.
                    if ids.len() < 2 || ids.windows(2).any(|w| w[0] >= w[1]) {
                        return None;
                    }
                    ValueType::Closure(self.types.closure_set(ids))
                }
                LocalLayout::Callback(position) => {
                    if *position >= fresh {
                        return None;
                    }
                    let index = u32::try_from(self.closures.len().checked_add(*position)?).ok()?;
                    ValueType::Closure(self.types.closure_set(vec![index]))
                }
                LocalLayout::Map(k, v) => {
                    if !k.valid(&self.types, types) || !v.valid(&self.types, types) {
                        return None;
                    }
                    ValueType::Map(
                        self.types.list_elem_of(k.value(&self.types, types))?,
                        self.types.list_elem_of(v.value(&self.types, types))?,
                    )
                }
                LocalLayout::Set(e) => {
                    if !e.valid(&self.types, types) {
                        return None;
                    }
                    ValueType::Set(self.types.list_elem_of(e.value(&self.types, types))?)
                }
                LocalLayout::Element(element) => {
                    if !element.valid(&self.types, types) {
                        return None;
                    }
                    element.value(&self.types, types)
                }
                LocalLayout::Enum(name, stamp, variants) => {
                    let decl = self.generic_enums.places(name.as_str()).next_back()?;
                    if self.enum_stamp(decl)? != *stamp
                        || variants.len() != self.generic_enums[decl].1.len()
                    {
                        return None;
                    }
                    let payload = variants
                        .iter()
                        .zip(&self.generic_enums[decl].1)
                        .map(|(args, (_, arity))| {
                            if args.len() != *arity
                                || !args.iter().all(|t| t.valid(&self.types, types))
                            {
                                return None;
                            }
                            Some(args.iter().map(|t| t.value(&self.types, types)).collect())
                        })
                        .collect::<Option<_>>()?;
                    ValueType::Enum(self.intern_shape(decl, payload))
                }
                LocalLayout::Structural(fields) => {
                    let fields = fields
                        .iter()
                        .map(|(name, ty)| {
                            ty.valid(&self.types, types)
                                .then(|| (name.clone(), ty.value(&self.types, types)))
                        })
                        .collect::<Option<_>>()?;
                    ValueType::Record(self.intern_structural_record(fields))
                }
                LocalLayout::Instance(name, stamp, fields) => {
                    let schema = self.generic_records.with(name.as_str()).next()?;
                    if postcard::to_allocvec(&(&schema.params, &schema.fields)).ok()? != *stamp
                        || schema.fields.len() != fields.len()
                        || !fields.iter().all(|ty| ty.valid(&self.types, types))
                    {
                        return None;
                    }
                    let fields = schema
                        .fields
                        .iter()
                        .zip(fields)
                        .map(|((name, _), ty)| (name.clone(), ty.value(&self.types, types)))
                        .collect();
                    self.intern_record_instance(name, fields)
                }
                LocalLayout::Record(name, stamp) => self
                    .records
                    .places(name.as_str())
                    .map(|i| ValueType::Record(i as u32))
                    .find(|&t| self.record_stamp(t).as_ref() == Some(stamp))?,
            };
            types.push(ty);
        }
        Some(())
    }

    fn object_abi<'a>(&'a self, ty: ValueType, layouts: &mut Layouts<'a>) -> Option<Abi> {
        if let Some(simple) = PortableType::of(ty) {
            return Some(Abi::Plain(simple));
        }
        if let Some(index) = layouts.roots.iter().position(|&root| root == ty) {
            return Some(Abi::Graph(index));
        }
        let mut pending = vec![ty];
        let mut shapes = Vec::new();
        while let Some(&ty) = pending.get(shapes.len()) {
            let mut link = |t| {
                pending.iter().position(|&v| v == t).unwrap_or_else(|| {
                    pending.push(t);
                    pending.len() - 1
                })
            };
            let shape = match ty {
                ValueType::Closure(set) => {
                    if let Some((params, result, _)) = self.dispatcher_layout(set) {
                        let arguments = params.iter().copied().map(&mut link).collect();
                        Shape::Dispatcher(arguments, link(result))
                    } else if self.types.members(set).len() > 1 {
                        // Each branch is callable on its own. Give it a slot
                        // in the ABI graph so a template import can name the
                        // corresponding member without an absolute ID.
                        Shape::Alternatives(
                            self.types
                                .members(set)
                                .iter()
                                .map(|id| {
                                    link(ValueType::Closure(self.types.closure_set(vec![*id])))
                                })
                                .collect(),
                        )
                    } else {
                        // A singleton is called directly. Its link-local ID
                        // can move when other callbacks are discovered first.
                        let members = self.types.members(set);
                        let [id] = members.as_ref() else { return None };
                        if *id as usize >= self.closures.len() {
                            return None;
                        }
                        let c = &self.closures[*id as usize];
                        let code =
                            with_span_base(c.body.span().start, || postcard::to_allocvec(&c.body))
                                .ok()?;
                        let captures = c
                            .captures
                            .iter()
                            .map(|(n, ty)| (n.as_str(), link(*ty), self.is_shared_capture(n)))
                            .collect();
                        Shape::Closed(&c.params, &c.text, code, captures)
                    }
                }
                ValueType::Record(r) => {
                    let record = &self.records[r as usize];
                    if !record.usable {
                        return None;
                    }
                    let fields = record
                        .fields
                        .iter()
                        .map(|(n, t)| (n.as_str(), link(*t)))
                        .collect();
                    Shape::Record(&record.name, &record.declared, fields)
                }
                ValueType::Enum(e) => {
                    let (decl, variants) = &self.enum_shapes[e as usize];
                    let cases = variants
                        .iter()
                        .map(|case| case.iter().copied().map(&mut link).collect())
                        .collect();
                    Shape::Enum(&self.generic_enums[*decl], cases)
                }
                ValueType::List(e) => Shape::List(link(self.types.elem_value_type(e))),
                ValueType::Set(e) => Shape::Set(link(self.types.elem_value_type(e))),
                ValueType::Map(k, v) => Shape::Map(
                    link(self.types.elem_value_type(k)),
                    link(self.types.elem_value_type(v)),
                ),
                ValueType::Nullable(e) => Shape::Nullable(link(self.types.elem_value_type(e))),
                _ => Shape::Simple(PortableType::of(ty)?),
            };
            shapes.push(shape);
        }
        let index = layouts.roots.len();
        layouts.types.extend(pending);
        layouts.roots.push(ty);
        layouts.graphs.push(shapes);
        Some(Abi::Graph(index))
    }

    // Use the same sorted hidden argument order for a direct call and a
    // generic import. Register eligibility uses the static upper bound,
    // while only live bindings have actual slots at this call site.
    fn hidden_convention<'a>(
        &'a self,
        params: &[String],
        body: &Expr,
        captures: &std::collections::BTreeMap<String, (ValueType, bool)>,
        layouts: &mut Layouts<'a>,
    ) -> Option<(HiddenConvention, Vec<super::Hidden>)> {
        let mut reached = self.global_uses.reached_from(params, body);
        let register_call = params.len() + reached.len() <= super::ARG_REGS.len();
        reached.sort();
        reached.dedup();
        let mut hidden = Vec::new();
        let mut convention = Vec::new();
        for key in &reached {
            // A closure unpacks its captured globals at the start of its
            // body. During import the instructions are already present,
            // so those slots never enter the emitter's lexical scopes.
            let Some((ty, boxed)) = captures.get(key).copied().or_else(|| {
                self.lookup_global(key)
                    .map(|(slot, ty)| (ty, self.boxed_mutable_slots.contains(&slot)))
            }) else {
                continue;
            };
            let abi = self.object_abi(ty, layouts)?;
            convention.push((key.clone(), abi, boxed));
            hidden.push(super::Hidden {
                name: key.clone(),
                ty,
                boxed,
            });
        }
        Some((
            HiddenConvention {
                register_call,
                fields: convention,
            },
            hidden,
        ))
    }

    fn imports_valid(
        &self,
        object: &mut Body,
        caller: usize,
        layouts: &[ValueType],
        named: &std::collections::BTreeSet<String>,
        observed: &manifest::Resolved,
        visible: &[super::Hidden],
    ) -> bool {
        let positioned = object
            .local_layouts
            .iter()
            .any(|l| matches!(l, LocalLayout::Callback(_)))
            || object
                .templates
                .iter()
                .any(|request| matches!(request, Request::Callback { offset: None, .. }));
        let mut prior = Vec::new();
        for (ordinal, closure) in object.closures.iter().enumerate() {
            if !closure.captures.iter().all(|(field, ty, boxed)| {
                ty.valid(&self.types, layouts, ordinal) && *boxed == self.is_shared_capture(field)
            }) {
                return false;
            }
            if closure.prerequisite {
                // A missing prediction changes the client's allocation
                // order. Reject before allocating anything in that case.
                if prior.len() != ordinal {
                    return false;
                }
                let captures = closure
                    .captures
                    .iter()
                    .map(|(n, ty, _)| (n.clone(), ty.resolve(&self.types, layouts, &prior)))
                    .collect::<Vec<_>>();
                let Some(id) = self.closures.places(&closure.body.span()).find(|&i| {
                    let known = &self.closures[i];
                    known.captures == captures
                        && known.text == closure.text
                        && known.params == closure.params
                        && known.body == closure.body
                }) else {
                    return false;
                };
                prior.push(id as u32);
            } else if positioned
                && self.closures.places(&closure.body.span()).any(|i| {
                    // Reusing an earlier prediction here could shift every
                    // following position in this object.
                    let known = &self.closures[i];
                    known.params == closure.params && known.body == closure.body
                })
            {
                return false;
            }
            // Clear publishing ordinals before committing any new symbol to
            // the client. A malformed operand cannot leave a partial import.
            for &offset in &closure.sites {
                if object
                    .text
                    .bytes
                    .get_mut(offset..)
                    .and_then(|code| M::patch_closure_id(code, 0))
                    .is_none()
                {
                    return false;
                }
            }
        }
        let first = layouts.len() - object.local_layouts.len();
        let dispatcher = |slot: usize| {
            if slot >= first {
                matches!(
                    object.local_layouts.get(slot - first),
                    Some(LocalLayout::Dispatcher(..))
                )
            } else {
                matches!(layouts.get(slot),Some(ValueType::Closure(set)) if self.dispatcher_layout(*set).is_some())
            }
        };
        let parents = self.supplied_graph(caller);
        let count = parents.len() + object.literals.len();
        if !object.literals.iter().all(|node| {
            node.dictionaries
                .iter()
                .all(|(_, fields)| fields.iter().all(|(_, id)| *id < count))
                && node.edges.iter().all(|(_, i)| *i < count)
                && node.values.iter().all(|(_, slot, ty)| {
                    (!node.local_frame || *slot <= object.frame) && ty.valid(&self.types, layouts)
                })
        }) {
            return false;
        }
        let mut lasting = self.foreign.functions.iter().filter(|f| f.lasting).count();
        object.templates.iter_mut().all(|request| match request {
            Request::Generic(t) => {
                if let Some(slot) = t.direct {
                    let Some(id) = &layouts.get(slot).and_then(|&ty| self.types.single(ty)) else {
                        return false;
                    };
                    let target = super::generator_closures::closure_name(*id);
                    if !self.generic_functions.has(&target) {
                        return false;
                    }
                    t.name = target;
                }
                if t.member {
                    let Some(target) =
                        super::generator_closures::member_target(&self.functions[caller].0)
                    else {
                        return false;
                    };
                    if !self.generic_functions.has(&target) {
                        return false;
                    }
                    t.name = target;
                }
                t.result.valid(&self.types, layouts)
                    && t.extra_globals.iter().all(|&i| i < visible.len())
                    && t.dictionaries
                        .iter()
                        .all(|(_, fields)| fields.iter().all(|(_, id)| *id < count))
                    && t.lambdas.iter().all(|(_, i)| *i < count)
                    && t.captures
                        .iter()
                        .all(|(i, _, ty, _)| *i < count && ty.valid(&self.types, layouts))
                    && t.arguments.iter().all(|a| a.valid(&self.types, layouts))
                    && (named.contains(&t.name)
                        || observed.templates.contains_key(&t.name)
                        || self.list_helper(&t.name)
                        || t.runtime
                        || (t.name == "$text"
                            && t.recursive_text.is_some()
                            && t.arguments.len() == 1)
                        || t.member
                        || t.direct.is_some())
            }
            Request::Callback {
                closure,
                offset: None,
                parameters,
                result,
                ..
            } => {
                // A temporary adapter has its own cell. If a matching
                // adapter already exists, its identity must be preserved.
                *closure < object.closures.len()
                    && prior.get(*closure).is_none_or(|id| {
                        !self.foreign.functions.iter().any(|f| {
                            !f.lasting
                                && self.types.members(f.set).as_ref() == [*id]
                                && f.parameters == *parameters
                                && f.result == *result
                        })
                    })
            }
            Request::Callback {
                closure,
                offset: Some(offset),
                ..
            } => {
                let capacity = super::generator_ffi::LASTING_FUNCTIONS;
                let expected = 8 * (capacity + lasting) as u32;
                lasting += 1;
                self.foreign.lasting.is_some()
                    && lasting <= capacity
                    && *closure < object.closures.len()
                    && *offset == expected
            }
            Request::Member(PortableType::Layout(i), idx) => {
                *idx < object.closures.len() && dispatcher(*i)
            }
            Request::Member(..) => false,
            Request::Dispatcher(PortableType::Layout(slot)) => dispatcher(*slot),
            Request::Dispatcher(_) => false,
        })
    }

    // The root parameters come first. Follow captured callbacks in
    // the same order as the frame builder, independent of lambda IDs.
    fn supplied_graph(&self, index: usize) -> Vec<usize> {
        let mut roots: Vec<_> = self.callback_roots(index).collect();
        roots.extend(self.lexical_callbacks(index).into_values());
        self.callback_graph(roots)
    }

    // A top-level function value has no call label. Its lexical name
    // and body belong in the callback graph just like a parameter.
    fn lexical_callbacks(&self, index: usize) -> std::collections::BTreeMap<String, usize> {
        let info = &self.functions[index].1;
        crate::expr_walk::free_names(&info.body)
            .into_iter()
            .filter(|n| {
                !info.params.iter().any(|(p, _)| p == n)
                    && !info.lambda_params.iter().any(|(p, _)| p == n)
            })
            .filter_map(|n| Some((n.clone(), self.lookup_lambda(&n)?)))
            .collect()
    }

    fn dispatcher_index(&self, ty: ValueType) -> Option<usize> {
        let ValueType::Closure(set) = ty else {
            return None;
        };
        let (_, _, label) = self.dispatcher_layout(set)?;
        self.functions
            .iter()
            .position(|(_, info)| info.label == label)
    }

    fn callback_roots(&self, index: usize) -> impl Iterator<Item = usize> + '_ {
        let info = &self.functions[index].1;
        info.lambda_params.iter().map(|(_, id)| *id).chain(
            info.dict_params
                .iter()
                .flat_map(|(_, fields)| fields.iter().map(|(_, id)| *id)),
        )
    }

    fn callback_dicts(&self, id: usize) -> Vec<Dictionary> {
        let (params, body) = &self.lambdas[id];
        let free = crate::expr_walk::free_names(body);
        let mut seen = std::collections::BTreeSet::new();
        self.lambda_envs[id]
            .dicts
            .iter()
            .rev()
            .filter(|(name, _)| free.contains(name) && !params.contains(name) && seen.insert(name))
            .cloned()
            .collect()
    }

    // Calls made after replay need the same hidden slots as source calls.
    // A callback can reach a module binding through another callback or
    // a named function without mentioning the binding in its own body.
    fn callback_globals(&self, id: usize) -> std::collections::BTreeSet<String> {
        self.callback_graph(vec![id])
            .into_iter()
            .flat_map(|nested| {
                let (params, body) = &self.lambdas[nested];
                self.global_uses.reached_from(params, body)
            })
            .map(|name| super::generator_calls::global_key(&name))
            .collect()
    }

    fn callback_graph(&self, roots: Vec<usize>) -> Vec<usize> {
        let mut graph = self.lambdas_reached(roots);
        let mut cursor = 0;
        while let Some(&id) = graph.get(cursor) {
            cursor += 1;
            for (_, fields) in self.callback_dicts(id) {
                for child in self.lambdas_reached(fields.into_iter().map(|(_, i)| i).collect()) {
                    if !graph.contains(&child) {
                        graph.push(child);
                    }
                }
            }
        }
        graph
    }

    fn supplied_edges(&self, id: usize, graph: &[usize]) -> Option<Vec<(String, usize)>> {
        let (params, body) = &self.lambdas[id];
        let free = crate::expr_walk::free_names(body);
        let mut edges = Vec::new();
        for (name, target) in self.lambda_envs[id].lambdas.iter().rev() {
            if free.contains(name)
                && !params.contains(name)
                && !edges.iter().any(|(n, _)| n == name)
            {
                edges.push((name.clone(), graph.iter().position(|v| v == target)?));
            }
        }
        edges.reverse();
        Some(edges)
    }

    // The bundled prelude supplies these even when the call is
    // introduced by lowering an operator, an index or an iteration.
    // Unlike the map runtime, they must already be in the client.
    fn list_helper(&self, name: &str) -> bool {
        matches!(
            name,
            "klassicBuiltinConcat"
                | "klassicBuiltinFrom"
                | "klassicBuiltinLast"
                | "klassicBuiltinTake"
                | "klassicBuiltinTakeOnto"
                | "klassicBuiltinPairs"
                | "klassicBuiltinPairsOnto"
        ) && self.generic_functions.places(name).count() == 1
    }

    fn specialization_import(
        &self,
        caller: usize,
        supplied: &[usize],
        index: usize,
        layouts: &[ValueType],
        imports: &TemplateImports<'_>,
    ) -> Option<Template> {
        let TemplateImports {
            named,
            visible,
            hidden,
        } = imports;
        let (name, info) = &self.functions[index];
        let (base, _) = name.rsplit_once('#')?;
        let generic = self.generic_functions.places(base).next()?;
        let runtime = self
            .table_functions
            .as_ref()
            .is_some_and(|range| range.contains(&generic));
        let member = super::generator_closures::member_target(&self.functions[caller].0).as_deref()
            == Some(base);
        let direct = if !member {
            layouts.iter().position(|ty| {
                self.types
                    .single(*ty)
                    .is_some_and(|id| super::generator_closures::closure_name(id) == base)
            })
        } else {
            None
        };
        if !(runtime
            || base == "$text"
            || self.list_helper(base)
            || named.contains(base)
            || member
            || direct.is_some())
        {
            return None;
        }
        let actual = info.global_params.as_deref()?;
        let expected = hidden.get(base).map(Vec::as_slice).unwrap_or_default();
        let mut extra_globals = Vec::new();
        let mut remaining = expected.iter().peekable();
        for field in actual {
            let same = |other: &super::Hidden| {
                field.name == other.name && field.boxed == other.boxed && field.ty == other.ty
            };
            if remaining.next_if(|next| same(next)).is_none() {
                if info.lambda_params.is_empty() && info.dict_params.is_empty() {
                    return None;
                }
                extra_globals.push(visible.iter().position(same)?);
            }
        }
        if remaining.next().is_some() {
            return None;
        }
        let function = &self.generic_functions[generic];
        let types: Vec<_> = info.params.iter().map(|(_, ty)| *ty).collect();
        let key = Self::specialization_types(&types, &info.lambda_params, &info.dict_params);
        let dictionaries = relocate_dicts(&info.dict_params, |id| {
            supplied.iter().position(|v| *v == id)
        })?;
        let mut lambdas = Vec::new();
        let slot = |id: &usize| supplied.iter().position(|v| v == id);
        for (param, id) in &info.lambda_params {
            lambdas.push((param.clone(), slot(id)?));
        }
        let captures = info
            .capture_params
            .iter()
            .map(|(id, h)| {
                Some((
                    slot(id)?,
                    h.name.clone(),
                    PortableType::local(h.ty, &self.types, layouts)?,
                    h.boxed,
                ))
            })
            .collect::<Option<Vec<_>>>()?;
        // A generic such as id<a>(x: a): a has no concrete declared
        // return. A result inferred from a supplied callback also needs
        // the template and the actual lambda in the caller key.
        // A Unit adapter drops the value. Its result is not the ABI
        // of the function it calls. The selected closure is keyed by
        // its body and captured layouts in the enclosing object.
        let result = (member || direct.is_some())
            .then_some(info.ret)
            .or_else(|| self.template_result(function))
            // A closed declaration can require layouts (such as a
            // callback dispatcher) created while emitting the call.
            // Its signature is in the key and its actual result must
            // have a portable representation in this object.
            .or_else(|| {
                let annotation = function.return_annotation.as_deref()?;
                (!annotation.contains('\'') && layouts.contains(&info.ret)).then_some(info.ret)
            })
            .or_else(|| {
                // The prelude forwards toList directly to the builtin.
                // Its element comes from the concrete receiver layout.
                if base != "__ext_Array_toList" {
                    return None;
                }
                let [array] = types.as_slice() else {
                    return None;
                };
                let element = self.array_element(*array)?;
                if element == ValueType::Never {
                    Some(ValueType::EmptyList)
                } else {
                    self.types.list_elem_of(element).map(ValueType::List)
                }
            })
            // Compiler-owned helpers have a fixed body. The concrete
            // operand and result layouts are both imported below.
            .or_else(|| self.list_helper(base).then_some(info.ret))
            .or_else(|| {
                // A generated default for a function-valued field
                // loads its dispatcher from the receiver's schema.
                if !base.contains("__default_") {
                    return None;
                }
                let mut body = function.body.as_ref();
                while let Expr::Block { expressions, .. } = body {
                    body = expressions.last()?;
                }
                if matches!(body, Expr::Null { .. }) {
                    return Some(ValueType::Null);
                }
                if let Expr::Identifier { name, .. } = body
                    && name.starts_with("__mod_")
                    && self.types.single(info.ret).is_some()
                    && self.functions.places(name).count() == 1
                {
                    return Some(info.ret);
                }
                let Expr::FieldAccess { target, field, .. } = body else {
                    return None;
                };
                let Expr::Identifier { name, .. } = target.as_ref() else {
                    return None;
                };
                let (_, ValueType::Record(i)) = info.params.iter().find(|(n, _)| n == name)? else {
                    return None;
                };
                self.records[*i as usize]
                    .fields
                    .iter()
                    .find(|(n, _)| n == field)
                    .map(|(_, ty)| *ty)
            })
            .or_else(|| {
                // If one match arm returns a parameter, its concrete
                // layout is part of the specialization input. Require
                // equality with the emitted result and stamp the match.
                let Expr::Match { arms, .. } = function.body.as_ref() else {
                    return None;
                };
                arms.iter().find_map(|arm| {
                    let Expr::Identifier { name, .. } = &arm.body else {
                        return None;
                    };
                    info.params
                        .iter()
                        .find(|(n, _)| n == name)
                        .map(|(_, ty)| *ty)
                })
            })
            .or_else(|| {
                let (_, param) = self.forwarded_result(function)?;
                info.params
                    .iter()
                    .find(|(n, _)| n == param)
                    .map(|(_, ty)| *ty)
            })
            .or_else(|| {
                let annotation = function.return_annotation.as_ref()?;
                let position = function
                    .param_annotations
                    .iter()
                    .position(|ty| ty.as_ref() == Some(annotation))?;
                let param = function.params.get(position)?;
                info.params
                    .iter()
                    .find(|(n, _)| n == param)
                    .map(|(_, ty)| *ty)
            });
        // A parameter returned along one path need not have the final
        // result layout (empty collections, nullable and enum joins).
        // Import the solved result with the inference dependencies.
        let inferred = match result {
            Some(predicted) => predicted != info.ret,
            None => lambdas.is_empty() || !function.takes_callback(),
        };
        if !std::rc::Rc::ptr_eq(&function.body, &info.body)
            || function.params.len() != types.len() + lambdas.len() + dictionaries.len()
            || (inferred && !named.contains(base))
            || (info.ret == ValueType::Never && !self.diverging_functions.contains(&index))
            || self.specializations.get(&(generic, key)) != Some(&index)
        {
            return None;
        }
        Some(Template {
            name: if member || direct.is_some() {
                String::new()
            } else {
                base.to_owned()
            },
            member,
            direct,
            extra_globals,
            lambdas,
            dictionaries,
            captures,
            runtime,
            recursive_text: (base == "$text").then(|| function.body.span()),
            inferred,
            result: PortableType::local(info.ret, &self.types, layouts)?,
            arguments: types
                .into_iter()
                .map(|ty| PortableType::local(ty, &self.types, layouts))
                .collect::<Option<_>>()?,
        })
    }

    fn link_specialization_import(
        &mut self,
        request: Template,
        supplied: &[usize],
        layouts: &[ValueType],
    ) -> usize {
        if let Some(span) = request.recursive_text {
            self.text_function(span);
        }
        if request.runtime {
            self.ensure_tables();
        }
        let generic = self
            .generic_functions
            .places(&request.name)
            .next()
            .expect("validated generic import");
        let args: Vec<_> = request
            .arguments
            .into_iter()
            .map(|ty| ty.value(&self.types, layouts))
            .collect();
        let dict_params = relocate_dicts(&request.dictionaries, |id| supplied.get(id).copied())
            .expect("validated callback graph");
        let mut lambda_params = Vec::new();
        for (name, slot) in request.lambdas {
            let id = supplied[slot];
            lambda_params.push((name, id));
        }
        let capture_params = request
            .captures
            .into_iter()
            .map(|(pos, name, ty, boxed)| {
                self.note_hidden_box(&name, boxed);
                (
                    supplied[pos],
                    super::Hidden {
                        name,
                        ty: ty.value(&self.types, layouts),
                        boxed,
                    },
                )
            })
            .collect();
        let key = (
            generic,
            Self::specialization_types(&args, &lambda_params, &dict_params),
        );
        if let Some(index) = self.specializations.get(&key) {
            return *index;
        }
        let function = &self.generic_functions[generic];
        let params = function
            .params
            .iter()
            .filter(|n| {
                !lambda_params.iter().any(|(p, _)| p == *n)
                    && !dict_params.iter().any(|(p, _)| p == *n)
            })
            .cloned()
            .zip(args.iter().copied())
            .collect();
        let index = self.functions.len();
        self.functions.push((
            format!("{}#{}", request.name, self.specializations.len()),
            super::FunctionInfo {
                label: self.asm.new_label(),
                params,
                lambda_params,
                dict_params,
                capture_params,
                global_params: None,
                ret: request.result.value(&self.types, layouts),
                body: function.body.clone(),
            },
        ));
        if self.functions[index].1.ret == ValueType::Never {
            self.diverging_functions.insert(index);
        }
        self.specialized
            .entry((generic, args))
            .or_default()
            .push(index);
        self.specializations.insert(key, index);
        index
    }

    fn object_helpers(&self) -> [Option<Label>; OBJECT_HELPERS] {
        [
            self.load_scalar_labels[0],
            self.load_scalar_labels[1],
            self.gc_barrier_trampoline_label,
            self.gc_check_trampoline_label,
            self.string_copy_label,
            self.concat_label,
            self.gc_alloc_trampoline_label,
            self.gc_store_trampoline_label,
            self.gc_store_fast_labels[0],
            self.gc_store_fast_labels[1],
            self.init_boxed_label,
            self.fail_label,
            self.tree_get_label,
            self.string_hash_label,
            self.member_string_label,
            self.member_scalar_label,
            self.double_parse,
            self.double_format,
            self.float32_format,
            self.text_place.skip,
            self.text_place.find,
            self.text_place.count,
            self.text_place.length,
            self.function_text_label,
            self.recover.map(|r| r.enter),
            self.recover.map(|r| r.raise),
        ]
    }

    fn object_roots(&self, first: u32, count: usize) -> Vec<bool> {
        (0..count)
            .map(|i| {
                self.roots_in_cells
                    .as_ref()
                    .and_then(|bits| bits.get(first as usize + i))
                    .copied()
                    .unwrap_or(true)
            })
            .collect()
    }

    fn note_body(&mut self, body: &Expr, code: usize, object: &[u8]) {
        if !self.is_draft
            && super::generator_inline::size(body) > super::generator_inline::LARGEST
            && let Some(view) = self.source.user_view.as_ref()
            && let Some((file, start)) = view.origin(body.span().start)
        {
            self.link_units.push(Unit {
                path: file.name().to_owned(),
                start,
                end: start + (body.span().end - body.span().start),
                code,
                object: object.to_vec(),
            });
        }
    }

    // Report actual lowering, including bodies which cannot be archived.
    // A client can compile bundled sources alongside binary dependencies.
    fn explain_compile(&self, index: usize, body: &Expr, session: BuildSession<'_>, reason: &str) {
        if !session.explain {
            return;
        }
        let name = &self.functions[index].0;
        if let Some(view) = self.source.user_view.as_ref()
            && let Some((file, _)) = view.origin(body.span().start)
        {
            let written = file.name();
            let module = written
                .strip_prefix("<stdlib ")
                .and_then(|n| n.strip_suffix('>'))
                .unwrap_or(written);
            let origin = if session.store.is_some_and(|s| {
                s.library_locations(module).is_some() && s.publishing() != Some(module)
            }) {
                "binary"
            } else {
                "source"
            };
            klassic_syntax::build_log!("plan native compile {origin} {module} {name}: {reason}");
        } else {
            klassic_syntax::build_log!("plan native compile runtime {name}: {reason}");
        }
    }

    fn emit_unstored(
        &mut self,
        index: usize,
        body: &Expr,
        session: BuildSession<'_>,
        reason: &str,
    ) -> Result<Option<ValueType>, Diagnostic> {
        if session.explain {
            klassic_syntax::build_log!("compile native body {}: {reason}", self.functions[index].0);
        }
        self.explain_compile(index, body, session, reason);
        self.expression(body).map(Some)
    }

    pub(super) fn compile_body(
        &mut self,
        index: usize,
        body: &Expr,
        session: BuildSession<'_>,
        config: NativeCompilerConfig,
    ) -> Result<ValueType, Diagnostic> {
        // Frame layouts and method selection depend on each other.
        // Grow the set of inlined definitions until every selected edge
        // has contributed its local types and mutable slots. No code is
        // emitted and no object is looked up before the graph settles.
        let mut inline = std::collections::BTreeSet::new();
        loop {
            if let Some(ty) = self.compile_fragment(index, body, session, config, &mut inline)? {
                return Ok(ty);
            }
        }
    }

    fn compile_fragment(
        &mut self,
        index: usize,
        body: &Expr,
        session: BuildSession<'_>,
        config: NativeCompilerConfig,
        inline: &mut std::collections::BTreeSet<usize>,
    ) -> Result<Option<ValueType>, Diagnostic> {
        // A body's first constant can be raw bytes (e.g. a file read
        // failure message), without a string header or its alignment.
        // Give fresh and replayed sections the same origin even when
        // the previous function ended on an odd byte.
        let constants = self.asm.rodata();
        constants.resize(constants.len().next_multiple_of(8), 0);
        let Some(store) = session.store else {
            return self.emit_unstored(index, body, session, "no object store");
        };
        let mut annotations = std::collections::BTreeMap::new();
        // The instructions of an inlined helper and of a supplied lambda
        // belong to this object as well. Discover their local schemas
        // before borrowing the emitter immutably for ABI construction.
        let mut sections = vec![body.span()];
        let mut mutables = Vec::new();
        local_annotations(body, &mut annotations, &mut mutables, Some(&mut sections));
        let relocated_body = sections.len() > 1;
        let supplied_graph = self.supplied_graph(index);
        for idx in &supplied_graph {
            local_annotations(&self.lambdas[*idx].1, &mut annotations, &mut mutables, None);
        }
        for &callee in inline.iter() {
            local_annotations(
                &self.functions[callee].1.body,
                &mut annotations,
                &mut mutables,
                None,
            );
        }
        let known_edges = inline.len();
        // The initial frame survey and its retry may disagree about
        // boxing. Keep both bodies, keyed by the mutable declarations
        // reachable here, including inlined calls and supplied lambdas.
        let boxing = mutables
            .into_iter()
            .map(|name| self.shares_mutable(name))
            .collect::<Vec<_>>();
        let annotations = annotations
            .into_iter()
            .map(|(s, span)| (s.to_owned(), span))
            .collect::<Vec<_>>();
        let mut local_types = std::collections::BTreeMap::new();
        for (text, span) in annotations {
            // Match declared_mutable_type, including open function
            // signatures inside the element of a mutable collection.
            if let Some(ty) = self.held_type(&text, span) {
                local_types.insert(text, ty);
            }
        }
        let flow = self.asm.flow().on;
        let (name, info) = &self.functions[index];
        let mut names: Vec<_> = info.params.iter().map(|(s, _)| s.as_str()).collect();
        let lexical = self.lexical_callbacks(index);
        names.extend(lexical.keys().map(String::as_str));
        names.extend(info.dict_params.iter().map(|(n, _)| n.as_str()));
        let mut globals = Vec::new();
        let mut layouts = Layouts::default();
        for hidden in info.global_params.iter().flatten() {
            let Some(layout) = self.object_abi(hidden.ty, &mut layouts) else {
                return self.emit_unstored(index, body, session, "global capture convention");
            };
            names.push(&hidden.name);
            globals.push((&hidden.name, layout, hidden.boxed));
        }
        // Hygiene renames a parameter when another unit introduces a
        // global of the same name. Normalize those fresh parameter names
        // only in the object key. Hidden arguments remain distinct.
        let mut canonical = None;
        for (param, _) in &info.params {
            let written = klassic_syntax::written_name(param);
            if param != written
                && param
                    .strip_prefix(written)
                    .and_then(|suffix| suffix.strip_prefix("__in_"))
                    .is_some_and(|copy| copy.parse::<usize>().is_ok())
            {
                if names.contains(&written) || crate::expr_walk::free_names(body).contains(written)
                {
                    return self.emit_unstored(index, body, session, "ambiguous local name");
                }
                let normalized = canonical.get_or_insert_with(|| body.clone());
                crate::monomorphize::rename_free(normalized, param, written, &Default::default());
            }
        }
        // Closure IDs are assigned by the linking program. Access to a
        // capture uses its field offset, storage type and boxing convention.
        // Keep those facts, and normalize the ID only in generated reads.
        let mut closure_fields = Vec::new();
        let mut captured_globals = std::collections::BTreeMap::new();
        let closure = super::generator_closures::is_closure_function(name);
        let member = super::generator_closures::member_target(name);
        // Lowering registers template definitions. Concrete instances
        // receive a new name, so assign the provider here as well.
        if (closure || member.is_some() || name != crate::library::symbol_group(name))
            && let Some(view) = self.source.user_view.as_ref()
        {
            if let Some((file, _)) = view.origin(body.span().start) {
                store.own_symbol(file.name(), name);
            } else {
                store.shared_symbol(name);
            }
        }
        if closure {
            let normalized = canonical.get_or_insert_with(|| body.clone());
            if let Expr::Block { expressions, .. } = normalized {
                for decl in expressions {
                    let Expr::VarDecl {
                        name: field, value, ..
                    } = decl
                    else {
                        break;
                    };
                    let Some((id, at)) = super::generator_closures::closure_capture(value) else {
                        break;
                    };
                    let ty = self.closures[id].captures[at].1;
                    let Some(abi) = self.object_abi(ty, &mut layouts) else {
                        return self.emit_unstored(index, body, session, "closure field layout");
                    };
                    let boxed = self.is_shared_capture(field);
                    if let Some(global) = super::generator_calls::global_name(field) {
                        captured_globals.insert(global.to_owned(), (ty, boxed));
                    }
                    closure_fields.push((at, abi, boxed));
                    if let Expr::Call { arguments, .. } = &mut **value
                        && let Expr::Int { value, .. } = &mut arguments[1]
                    {
                        *value = 0;
                    }
                }
            }
        }
        if let Some(expected) = &member {
            // The signature determines the argument and result ABI. The
            // selected lambda has its own object and dependencies.
            let code = canonical.get_or_insert_with(|| body.clone());
            let call = match code {
                Expr::Block { expressions, .. } => expressions.first_mut(),
                expr => Some(expr),
            };
            if let Some(Expr::Call { callee, .. }) = call
                && let Expr::Identifier { name, .. } = callee.as_mut()
                && name == expected
            {
                *name = String::from("$member");
            } else {
                return self.emit_unstored(index, body, session, "unrecognized dispatcher member");
            }
        }
        let key_body = canonical.as_ref().unwrap_or(body);
        let mut hidden_calls = vec![Vec::new()];
        let result = info.ret;
        let mut imports = vec![index];
        let mut labels = vec![info.label];
        let mut dependencies = Vec::new();
        let mut generic_imports = std::collections::BTreeMap::new();
        let mut generic_hidden = std::collections::BTreeMap::new();
        // This backend specializes higher-order functions by supplying the
        // lambda's code and passing captured slots as hidden arguments.
        // Neither the lambda index nor its caller's frame number is stable.
        // A supplied lambda can call another function. Resolve that edge
        // through the same worklist as a call in the specialized body.
        let mut calls = std::collections::VecDeque::new();
        let mut lambda_keys = Vec::new();
        let mut lambda_heap = false;
        let mut capture_keys = Vec::new();
        for (idx, captured) in &info.capture_params {
            let Some(position) = supplied_graph.iter().position(|id| id == idx) else {
                return self.emit_unstored(index, body, session, "nested capture");
            };
            let Some(ty) = self.object_abi(captured.ty, &mut layouts) else {
                return self.emit_unstored(index, body, session, "capture layout");
            };
            lambda_heap |= captured.boxed || super::is_heap_pointer(captured.ty);
            capture_keys.push((position, &captured.name, ty, captured.boxed));
        }
        for (position, idx) in supplied_graph.iter().enumerate() {
            let param = info.lambda_params.get(position).map(|(p, _)| p);
            let Some(edges) = self.supplied_edges(*idx, &supplied_graph) else {
                return self.emit_unstored(index, body, session, "callback dependencies");
            };
            let (args, code) = &self.lambdas[*idx];
            let mut locals = args.iter().map(String::as_str).collect::<Vec<_>>();
            locals.extend(
                info.capture_params
                    .iter()
                    .filter(|(id, _)| id == idx)
                    .map(|(_, h)| h.name.as_str()),
            );
            let Some(dicts) = relocate_dicts(&self.callback_dicts(*idx), |id| {
                supplied_graph.iter().position(|v| *v == id)
            }) else {
                return self.emit_unstored(index, body, session, "dictionary dependencies");
            };
            locals.extend(dicts.iter().map(|(name, _)| name.as_str()));
            locals.extend(edges.iter().map(|(n, _)| n.as_str()));
            if !closed(code, &mut locals, &mut |name, kind| {
                calls.push_back((name.to_owned(), kind));
                true
            }) {
                return self.emit_unstored(index, body, session, "captured expression");
            }
            let Ok(stamp) = tree_key(
                &(param, args, code.as_ref(), edges, dicts),
                code.span(),
                &mut sections,
            ) else {
                return self.emit_unstored(index, body, session, "lambda location");
            };
            lambda_keys.push(stamp);
            lambda_heap |= involves_heap(code);
        }
        // Seed the reachable layouts before resolving member calls. A
        // receiver may enter the function only through a parameter.
        let Some(returned) = self.object_abi(result, &mut layouts) else {
            return self.emit_unstored(index, body, session, "result layout");
        };
        let mut arguments = Vec::new();
        for (param, ty) in &info.params {
            let Some(abi) = self.object_abi(*ty, &mut layouts) else {
                return self.emit_unstored(index, body, session, "argument layout");
            };
            arguments.push((klassic_syntax::written_name(param), abi));
        }
        // A call needs the selected signature, the hidden argument convention
        // and, only for a possible inline expansion, the callee's body.
        let mut constructed = Vec::new();
        let mut declared_locals = std::collections::BTreeMap::new();
        // The adapter may discard a non-Unit return. Include the
        // implementation determining the specialized callee's result.
        if let Some(id) = super::generator_closures::member_id(name) {
            let ty = ValueType::Closure(self.types.closure_set(vec![id]));
            let Some(abi) = self.object_abi(ty, &mut layouts) else {
                return self.emit_unstored(index, body, session, "member layout");
            };
            constructed.push(abi);
        }
        let mut generic_records = Vec::new();
        let mut variants = Vec::new();
        let mut foreign = false;
        let mut stdout = false;
        // Use the type checker's builtin namespace as well as the
        // intrinsics introduced by lowering. A user binding wins.
        static BUILTINS: std::sync::LazyLock<klassic_span::collections::HashSet<String>> =
            std::sync::LazyLock::new(klassic_types::builtin_names);
        let builtin = |n: &str| {
            !self.functions.has(n)
                && !self.generic_functions.has(n)
                && self.lookup_global(n).is_none()
                && (intrinsic(n)
                    || (BUILTINS.contains(n)
                        && self.lookup_lambda(n).is_none()
                        && self.lookup_alias(n).is_none()
                        && self.lookup_dict(n).is_none()))
        };
        // Inline expansion can itself introduce calls. Walk this closure
        // of the call graph until an out-of-line boundary is reached.

        let enqueue = |name: &str, kind: Reference| (name.to_owned(), kind);
        let inline_edges = &mut *inline;
        let mut accept =
            |callee: &str,
             kind: Reference,
             queue: &mut std::collections::VecDeque<(String, Reference)>| {
                if closure && callee == "__closure_capture" && !closure_fields.is_empty() {
                    return true;
                }
                // A hidden array and a function can have the same name.
                // The value is carried in a slot, but the call still needs
                // the function's symbol and calling convention.
                if lexical.contains_key(callee)
                    || (kind == Reference::Local && !self.functions.has(callee))
                {
                    return true;
                }
                if kind == Reference::Field {
                    // Resolve candidates only on schemas reachable from
                    // this body. The actual selection is checked again
                    // against the imports before publishing the object.
                    let mut found = false;
                    for &ty in &layouts.types {
                        let Some(key) = self.extension_type_key(ty) else {
                            continue;
                        };
                        let method = format!("__ext_{key}_{callee}");
                        if self.generic_functions.has(&method) || self.functions.has(&method) {
                            queue.push_back((method, Reference::Named));
                            found = true;
                        }
                        let ValueType::Record(i) = ty else { continue };
                        let record = &self.records[i as usize];
                        found |= record.fields.iter().any(|(field, ty)| {
                            field == callee && matches!(ty, ValueType::Closure(set) if self.dispatcher_layout(*set).is_some())
                        });
                    }
                    return found;
                }
                if matches!(kind, Reference::Named | Reference::Value)
                    && let Some((decl, tag, arity)) = self.enum_variant(callee)
                {
                    if self.lookup_global(callee).is_some()
                        || (kind == Reference::Value && arity != 0)
                    {
                        return false;
                    }
                    // The tag and payload annotations determine the stores.
                    // A case without fields may refer to a GC-rooted singleton
                    // initialized by the linking program.
                    let shared = arity == 0 && self.shared_cases.iter().any(|(t, _)| *t == tag);
                    variants.push((
                        &self.generic_enums[decl],
                        &self.enum_type_params[decl],
                        &self.enum_annotations[decl],
                        tag,
                        shared,
                    ));
                    if let Some(id) = self.canonical_enum_shapes[decl] {
                        let Some(abi) = self.object_abi(ValueType::Enum(id), &mut layouts) else {
                            return false;
                        };
                        constructed.push(abi);
                    }
                    return true;
                }
                if kind == Reference::Value {
                    // Supplied lambdas carry their own code and captures. A
                    // named definition becomes a forwarding lambda, so import
                    // its arity and hidden convention like a direct call.
                    if info.lambda_params.iter().any(|(param, _)| param == callee) {
                        return true;
                    }
                    if self.lookup_global(callee).is_some()
                        || self.lookup_lambda(callee).is_some()
                        || self.lookup_alias(callee).is_some()
                        || self.lookup_dict(callee).is_some()
                    {
                        return false;
                    }
                }
                if kind == Reference::Named && builtin(callee) {
                    foreign |= matches!(callee, "__extern" | "__lasting");
                    stdout |= matches!(callee, "print" | "println");
                    if matches!(callee, "Dir#list" | "Dir#listFull") {
                        queue.push_back(enqueue("klassicBuiltinSortNames", Reference::Named));
                    }
                    return true;
                }
                if kind == Reference::Annotation {
                    // An inlined body may have its own local annotations.
                    // Simple types do not require a schema in the client.
                    if matches!(callee, "Int" | "Double" | "Boolean" | "String" | "Unit") {
                        return true;
                    }
                    // The annotation of a generic local (e.g. List<a>)
                    // may leave the concrete layout to the initializer.
                    // Match declared_mutable_type and key the negative
                    // lookup too, in case a later declaration resolves it.
                    let declared = if let Some(&ty) = local_types.get(callee) {
                        let Some(abi) = self.object_abi(ty, &mut layouts) else {
                            return false;
                        };
                        Some(abi)
                    } else {
                        None
                    };
                    declared_locals.insert(callee.to_owned(), declared);
                    return true;
                }
                if kind == Reference::Constructor {
                    let mut declarations = self.generic_records.with(callee);
                    if let Some(record) = declarations.next() {
                        if declarations.next().is_some() {
                            return false;
                        }
                        // The constructed instance can be private to the
                        // fragment. Its arguments come from the keyed body
                        // and inputs. Any escaping layout is a separate
                        // import, validated against its concrete schema.
                        generic_records.push((&record.name, &record.params, &record.fields));
                        return true;
                    }
                    let Some(r) = self
                        .records
                        .places(callee)
                        .find(|&r| self.records[r].usable)
                    else {
                        return false;
                    };
                    let Some(abi) = self.object_abi(ValueType::Record(r as u32), &mut layouts)
                    else {
                        return false;
                    };
                    constructed.push(abi);
                    return true;
                }
                if member.as_deref() == Some(callee) {
                    return true;
                }
                if callee == name || info.lambda_params.iter().any(|(p, _)| p == callee) {
                    return true;
                }
                if !(callee.starts_with("__mod_")
                    || callee.starts_with("__ext_")
                    || callee.starts_with("__method_")
                    || callee.starts_with("klassic")
                    // Prelude helpers are private, ordinary functions. They
                    // carry the same ABI and inline-body imports as a def.
                    || matches!(callee.split_once("__at_").map_or(callee, |(base, _)| base), "__makeRange" | "__rangeStart" | "__rangeHas" |
                        "__slicePlan" | "__subPlan" | "__slicePosition" | "__checkSlice" |
                        "__view" | "__copySlice" | "__fillSlice" | "__writeSlice")
                    || callee.contains("__in___mod_")
                    || (!callee.starts_with(['$', '_'])
                        && !intrinsic(callee)
                        && crate::builtin_callable_arity(Self::canonical_builtin_name(callee))
                            .is_none()
                        && self.lookup_global(callee).is_none()
                        && self.lookup_lambda(callee).is_none()
                        && self.lookup_alias(callee).is_none()
                        && self.lookup_dict(callee).is_none()))
                {
                    return false;
                }
                let mut candidates = self.generic_functions.places(callee);
                if let Some(generic) = candidates.next() {
                    if candidates.next().is_some() || self.functions.has(callee) {
                        return false;
                    }
                    let template = &self.generic_functions[generic];
                    if generic_imports.contains_key(callee) {
                        return true;
                    }
                    let Some((convention, hidden)) = self.hidden_convention(
                        &template.params,
                        &template.body,
                        &captured_globals,
                        &mut layouts,
                    ) else {
                        return false;
                    };
                    generic_hidden.insert(callee.to_owned(), hidden);
                    if callee.contains("__default_")
                        && let Expr::Identifier { name, .. } = template.body.as_ref()
                        && name.starts_with("__mod_")
                        && self.functions.has(name)
                    {
                        queue.push_back(enqueue(name, Reference::Named));
                    }
                    let declared = if let Some(ty) = self.template_result(template) {
                        let Some(abi) = self.object_abi(ty, &mut layouts) else {
                            return false;
                        };
                        Some(abi)
                    } else {
                        None
                    };
                    // Predicting a return type can register nested lambdas
                    // from the template. Bind their locations and contents
                    // to the same specialization dependency.
                    let inline = self.writes_out
                        && self.is_worth_writing_out(callee, &template.body)
                        && super::generator_inline::size(&template.body)
                            <= super::generator_inline::LARGEST
                        && super::generator_inline::is_plain(&template.body);
                    let forwarded = if declared.is_none() {
                        self.forwarded_result(template)
                    } else {
                        None
                    };
                    if let Some((provider, _)) = forwarded {
                        queue.push_back(enqueue(provider, Reference::Named));
                    }
                    let inferred = if declared.is_none()
                        && matches!(template.body.as_ref(), Expr::Match { .. })
                        || forwarded.is_some()
                        || inline
                        || template.predicts_nested_lambda()
                        || (declared.is_none()
                            && (callee.contains("__default_") || callee == "__ext_Array_toList"))
                    {
                        let Ok(bytes) =
                            tree_key(template.body.as_ref(), template.body.span(), &mut sections)
                        else {
                            return false;
                        };
                        Some(bytes)
                    } else {
                        None
                    };
                    generic_imports.insert(
                        callee.to_owned(),
                        (
                            &template.param_annotations,
                            &template.return_annotation,
                            declared,
                            convention,
                            inferred,
                        ),
                    );
                    return true;
                }
                let mut choices = self.functions.places(callee);
                let Some(called) = choices.next() else {
                    return false;
                };
                if choices.next().is_some() {
                    return false;
                }
                if imports.contains(&called) {
                    return true;
                }
                let (symbol, target) = &self.functions[called];
                if !target.lambda_params.is_empty()
                    || !target.dict_params.is_empty()
                    || !target.capture_params.is_empty()
                {
                    return false;
                }
                let Some(ret) = self.object_abi(target.ret, &mut layouts) else {
                    return false;
                };
                let mut parameters = Vec::new();
                for (n, t) in &target.params {
                    let Some(abi) = self.object_abi(*t, &mut layouts) else {
                        return false;
                    };
                    parameters.push((n, abi));
                }
                let params: Vec<_> = target.params.iter().map(|(n, _)| n.clone()).collect();
                let Some((convention, hidden)) =
                    self.hidden_convention(&params, &target.body, &captured_globals, &mut layouts)
                else {
                    return false;
                };
                let mut inline = None;
                if self.writes_out
                    && self.is_worth_writing_out(symbol, &target.body)
                    && super::generator_inline::size(&target.body)
                        <= super::generator_inline::LARGEST
                {
                    inline_edges.insert(called);
                    let mut locals: Vec<_> = params.iter().map(String::as_str).collect();
                    locals.extend(hidden.iter().map(|g| g.name.as_str()));
                    if !closed(&target.body, &mut locals, &mut |n, is_record| {
                        if is_record != Reference::Named || n != symbol {
                            queue.push_back(enqueue(n, is_record));
                        }
                        true
                    }) {
                        return false;
                    }
                    let Ok(bytes) =
                        tree_key(target.body.as_ref(), target.body.span(), &mut sections)
                    else {
                        return false;
                    };
                    inline = Some(bytes);
                }
                dependencies.push((symbol, (parameters, convention), ret, inline));
                hidden_calls.push(hidden);
                imports.push(called);
                labels.push(target.label);
                true
            };
        let unsupported_frame = self.profile.is_some()
            || self.expansion.is_some()
            || !self.inlined_at.is_empty()
            || self.retreat.is_some()
            || !self.homes.is_empty()
            || !closed(body, &mut names, &mut |n, r| {
                calls.push_back(enqueue(n, r));
                true
            })
            || {
                let mut rejected = false;
                // A later argument or an inlined call can supply the
                // receiver schema. Revisit pending fields until no new
                // method can be selected.
                loop {
                    let mut pending = std::collections::VecDeque::new();
                    let mut progress = false;
                    while let Some((name, kind)) = calls.pop_front() {
                        if accept(&name, kind, &mut calls) {
                            progress = true;
                        } else if kind == Reference::Field {
                            pending.push_back((name, kind));
                        } else {
                            rejected = true;
                            break;
                        }
                    }
                    if rejected || pending.is_empty() {
                        break;
                    }
                    if !progress {
                        // A supplied callback can receive its first concrete
                        // receiver inside a later specialization. The enclosing
                        // object imports no method there. An actual selection
                        // here still has to pass the binding and symbol checks.
                        break;
                    }
                    calls = pending;
                }
                rejected
            };
        if inline.len() != known_edges {
            return Ok(None);
        }
        if unsupported_frame {
            return self.emit_unstored(index, body, session, "call or frame dependencies");
        }
        // The dispatcher's number is assigned by encounter order. Import
        // the entry by its signature's position in the reachable schemas.
        for &ty in &layouts.types {
            if let ValueType::Closure(set) = ty
                && let Some((_, _, label)) = self.dispatcher_layout(set)
            {
                if labels.contains(&label) {
                    continue;
                }
                let Some(id) =
                    (0..self.functions.len()).find(|&i| self.functions[i].1.label == label)
                else {
                    return self.emit_unstored(index, body, session, "missing closure dispatcher");
                };
                labels.push(label);
                imports.push(id);
                hidden_calls.push(Vec::new());
            }
        }
        let heap = lambda_heap
            || !constructed.is_empty()
            || !layouts.types.is_empty()
            || super::is_heap_pointer(result)
            || info
                .params
                .iter()
                .any(|(_, ty)| super::is_heap_pointer(*ty))
            || info
                .global_params
                .iter()
                .flatten()
                .any(|h| h.boxed || super::is_heap_pointer(h.ty))
            || involves_heap(body);
        if heap && self.gc_gen.is_none() {
            return self.emit_unstored(index, body, session, "collector convention");
        }
        let load_imports = heap.then(|| {
            self.cell_slots
                .iter()
                .map(|s| (s.offset, s.root.in_cell))
                .collect::<Vec<_>>()
        });
        let thread_routines = self.thread_routines();
        if let Some(threads) = thread_routines {
            labels.extend([
                threads.spawn,
                threads.hooks.poll,
                threads.block,
                threads.unblock,
                threads.heap_write,
            ]);
        }
        // An otherwise scalar loop can have a boxed induction variable.
        // Import barriers whenever this link has a collector, including
        // bodies whose only roots are introduced while lowering locals.
        if self.gc_gen.is_some() {
            let gc = self.gen_labels();
            labels.extend([
                gc.root_load,
                gc.root_store,
                gc.root_adopt,
                gc.root_pop,
                gc.root_pop_n,
                gc.map,
                gc.finish_ready,
            ]);
        }
        let mut invalidated = false;
        for (provider, params, ret, inline) in &dependencies {
            let phase = format!("{:?}/{}/{}", config.target, self.is_draft, self.writes_out);
            let (explicit, convention) = params;
            let arguments = explicit
                .iter()
                .map(|(name, ty)| (name, layouts.expanded(ty)))
                .collect::<Vec<_>>();
            if let Ok(stamp) = postcard::to_allocvec(&(
                arguments,
                layouts.hidden(convention),
                layouts.expanded(ret),
            )) && store.depends(&format!("abi/{phase}"), provider, name, &stamp)
            {
                invalidated = true;
                if session.explain {
                    klassic_syntax::build_log!(
                        "invalidate native object {name}: ABI {provider} changed"
                    );
                }
            }
            if let Some(bytes) = inline
                && store.depends(&format!("inline/{phase}"), provider, name, bytes)
            {
                invalidated = true;
                if session.explain {
                    klassic_syntax::build_log!(
                        "invalidate native object {name}: inline body {provider} changed"
                    );
                }
            }
        }
        let named: std::collections::BTreeSet<_> = generic_imports.keys().cloned().collect();
        for (provider, signature) in &generic_imports {
            let phase = format!(
                "specialization/{:?}/{}/{}",
                config.target, self.is_draft, self.writes_out
            );
            let (params, result, declared, convention, inferred) = signature;
            let abi = declared.as_ref().map(|ty| layouts.expanded(ty));
            if let Ok(stamp) =
                postcard::to_allocvec(&(params, result, abi, layouts.hidden(convention), inferred))
                && store.depends(&phase, provider, name, &stamp)
            {
                invalidated = true;
                if session.explain {
                    klassic_syntax::build_log!(
                        "invalidate native object {name}: specialization {provider} changed"
                    );
                }
            }
        }
        let Layouts {
            graphs,
            types: mut layouts,
            ..
        } = layouts;
        // A generic's ordinal belongs to the publishing image. A new
        // caller can instantiate another generic first. The specialized
        // signature, captures, lambdas, dependencies and body below still
        // distinguish the implementations of the same generic.
        let source_name = name
            .rsplit_once('#')
            .filter(|(base, ordinal)| {
                ordinal.parse::<usize>().is_ok() && self.generic_functions.has(*base)
            })
            .map(|(base, _)| base);
        let lexical_slots: Vec<_> = lexical
            .iter()
            .map(|(name, id)| (name, supplied_graph.iter().position(|v| v == id)))
            .collect();
        let dict_slots = relocate_dicts(&info.dict_params, |id| {
            supplied_graph.iter().position(|v| *v == id)
        })
        .expect("roots included");
        let encode = || {
            postcard::to_allocvec(&(
                (
                    if closure {
                        "$closure"
                    } else if member.is_some() {
                        "$member"
                    } else {
                        source_name.unwrap_or(name)
                    },
                    source_name.is_some(),
                ),
                arguments,
                (
                    globals,
                    lambda_keys,
                    (dict_slots, lexical_slots),
                    capture_keys,
                    closure_fields,
                    boxing,
                ),
                (dependencies, generic_imports),
                returned,
                (
                    (constructed, declared_locals),
                    generic_records,
                    variants,
                    graphs,
                    self.dispatch_membership(&layouts, &supplied_graph),
                ),
                load_imports,
                key_body,
                format!("{config:?}"),
                self.is_draft,
                self.writes_out,
                (
                    flow,
                    self.gc_gen.is_some(),
                    thread_routines.is_some(),
                    stdout.then_some(self.starts_children),
                    foreign.then_some((
                        self.foreign.main_record.is_some(),
                        self.foreign.lasting.is_some(),
                    )),
                ),
                self.next_local_offset,
                self.scopes.len(),
                relocated_body,
            ))
        };
        // Patterns and type annotations can introduce source ranges
        // outside the expression children collected in local_annotations.
        let (key, extra) = klassic_span::record_span_sections(&sections, encode);
        sections.extend(extra);
        let Ok(key) = key else {
            return self.emit_unstored(index, body, session, "object key");
        };
        let kind = if name.starts_with("__mod_std_") {
            "std-native-text-7"
        } else {
            "native-text-7"
        };
        let name = name.clone();
        self.asm.extend_branches();
        self.debug_line(Some(body.span()));
        let mut at = crate::machine::ObjectPosition {
            imports: &labels,
            ..self.asm.object_position(
                self.gc_gen.as_ref().map(|g| g.collector.data.runtime),
                self.foreign.main_record,
            )
        };
        // Enum singleton cells are reserved at startup, unlike the
        // runtime cells allocated lazily by the first use in a body.
        for &(tag, address) in &self.shared_cases {
            at.shared[crate::machine::SharedCell::CASE_START + tag] = Some(M::cell_symbol(address));
        }
        if let Some(cells) = self.foreign.lasting {
            at.shared[crate::machine::SharedCell::LASTING] = Some(M::cell_symbol(cells));
        }
        // A forwarded lambda may use a global stored inside the
        // enclosing closure as well as one passed directly on the stack.
        // Both conventions are already part of the caller's ABI.
        let mut visible = self.functions[index]
            .1
            .global_params
            .clone()
            .unwrap_or_default();
        visible.extend(
            captured_globals
                .iter()
                .map(|(name, &(ty, boxed))| super::Hidden {
                    name: name.clone(),
                    ty,
                    boxed,
                }),
        );
        let first_stop = self.stop_callbacks.len();
        let first_thread = self.spawned_threads.len();
        let first_queued = self.queued_threads.len();
        let first_foreign = self.foreign.functions.len();
        let first_lambda = self.lambdas.len();
        let first_pending = self.pending.len();
        let first_site = self.trace.site_count();
        at.helpers = self.object_helpers();
        at.roots = self.roots;
        let notes = self.debug.position(at.code);
        let first_report = self.late_reports.len();
        let imported_types = layouts.len();
        let mut dispatchers = Vec::new();
        // Decide from the dependency graph and the actual records
        // available in this build. No call to expression precedes this
        // decision. Keep the failing requirement for --explain-rebuild.
        let mut reason = if invalidated {
            "dependency changed"
        } else {
            "no matching code for this definition and ABI"
        };
        // A publisher and a client can agree on the body and ABI but
        // disagree on a binding, runtime routine or callback. Check both
        // candidates before deciding to compile. Keep the cache read lazy.
        let mut select = |bytes: Vec<u8>| {
            layouts.truncate(imported_types);
            dispatchers.clear();
            if let Some((mut object, observed)) = {
                reason = "symbol or source location changed";
                self.unpack_native(&sections, &bytes, &captured_globals)
                    .inspect(|_| reason = "runtime or binding requirements changed")
            } && object
                .null_checks
                .is_none_or(|required| required == self.mentions_null)
                && object
                    .text
                    .mutator_segments
                    .iter()
                    .all(|&offset| matches!(object.text.bytes.get(offset), Some(0x64 | 0x65)))
                && object.routines.iter().all(|r| self.asm.provides_routine(r))
                && object.bindings.iter().all(|(&fact, names)| {
                    names
                        .iter()
                        .all(|(name, &required)| self.binding_query(fact, name) == required)
                })
                && object
                    .cells
                    .iter()
                    .filter(|s| **s == CellImport::Stop)
                    .count()
                    == object.stops.len()
                && object
                    .cells
                    .iter()
                    .filter(|s| **s == CellImport::Callback)
                    .count()
                    == object
                        .templates
                        .iter()
                        .filter(|t| matches!(t, Request::Callback { offset: None, .. }))
                        .count()
                && object.stops.iter().all(|&(handler, back)| {
                    handler < object.text.labels.len() && back < object.text.labels.len()
                })
                && object.text.shared.iter().all(|&(_, _, slot)| {
                    if slot < crate::machine::SharedCell::CASE_START {
                        object.cells.iter().any(
                            |s| matches!(s, CellImport::Shared(kind) if *kind as usize == slot),
                        )
                    } else if slot >= crate::machine::SharedCell::COUNT {
                        slot - crate::machine::SharedCell::COUNT
                            < object
                                .cells
                                .iter()
                                .filter(|s| !matches!(s, CellImport::Shared(_)))
                                .count()
                    } else {
                        at.shared.get(slot).is_some_and(Option::is_some)
                    }
                })
                && {
                    reason = "local type layout unavailable";
                    self.link_local_layouts(
                        &mut layouts,
                        &object.local_layouts,
                        &object.closures,
                        &mut dispatchers,
                    )
                    .inspect(|_| reason = "callback or specialization requirement changed")
                    .is_some()
                }
                && object.expression_type.valid(&self.types, &layouts)
                && object.debug.valid_layouts(&self.types, &layouts)
                && self.imports_valid(&mut object, index, &layouts, &named, &observed, &visible)
                && object.threads.iter().all(|t| {
                    reason = "thread frame requirement changed";
                    self.gen_thread_spawn().is_some()
                        && t.entry < object.text.labels.len()
                        && t.values
                            .iter()
                            .all(|(_, _, ty)| ty.valid(&self.types, &layouts))
                        && t.functions
                            .iter()
                            .all(|(_, i)| *i < supplied_graph.len() + object.literals.len())
                        && t.captures.iter().all(|(i, _, _, ty)| {
                            *i < supplied_graph.len() + object.literals.len()
                                && ty.valid(&self.types, &layouts)
                        })
                        && t.cells.iter().all(|(_, cell, _)| match cell {
                            ThreadRoot::Parent(i) => *i < self.cell_slots.len(),
                            ThreadRoot::Local(n) => (*n as usize) < object.roots.len(),
                        })
                })
                && object
                    .relocate_prefixes(|s| self.source.error_prefix(s))
                    .is_some()
                && self.object_roots(self.roots, object.roots.len()) == object.roots
            {
                Some((bytes, object, observed))
            } else {
                None
            }
        };
        if !invalidated
            && let Some((bytes, mut object, observed)) = store
                .published_object(&name, kind, &key)
                .and_then(&mut select)
                .or_else(|| store.read(kind, &key).and_then(select))
        {
            for (params, result) in dispatchers {
                self.open_functions(params, result);
                at.symbols += 1;
            }
            store.reused(&name, kind, &key, &bytes);
            self.roots += object.roots.len() as u32;
            self.note_body(body, at.code, &bytes);
            let mut linked = at.imports.to_vec();
            for (id, hidden) in observed.calls {
                imports.push(id);
                hidden_calls.push(hidden);
                linked.push(self.functions[id].1.label);
            }
            generic_hidden.extend(observed.templates);
            self.wants_box.extend(object.boxes);
            self.joined_products.extend(object.joined_products);
            let mut ids = Vec::new();
            for c in object.closures {
                let captures = c
                    .captures
                    .into_iter()
                    .map(|(n, ty, _)| (n, ty.resolve(&self.types, &layouts, &ids)))
                    .collect();
                let id = self.closure_id(&c.params, &c.body, captures, &c.text);
                for offset in c.sites {
                    M::patch_closure_id(&mut object.text.bytes[offset..], id)
                        .expect("validated closure operand");
                }
                ids.push(id);
            }
            let mut supplied = supplied_graph.clone();
            let first = self.lambdas.len();
            supplied.extend(first..first + object.literals.len());
            for node in object.literals {
                self.lambdas
                    .push((node.params, std::rc::Rc::new(node.body)));
                self.lambda_envs.push(super::CapturedEnv {
                    values: node
                        .values
                        .into_iter()
                        .map(|(n, slot, ty)| (n, slot, ty.value(&self.types, &layouts)))
                        .collect(),
                    dicts: relocate_dicts(&node.dictionaries, |id| supplied.get(id).copied())
                        .expect("validated dictionary"),
                    lambdas: node
                        .edges
                        .into_iter()
                        .map(|(n, i)| (n, supplied[i]))
                        .collect(),
                    frame: if node.local_frame {
                        self.frame_id
                    } else {
                        usize::MAX
                    },
                    ..Default::default()
                });
            }
            // Reproduce allocation order even when multiple callbacks
            // and a shared runtime cell are interleaved in one function.
            let mut local_cells = Vec::new();
            let mut callbacks = Vec::new();
            let mut stop_cells = Vec::new();
            for slot in object.cells {
                if let CellImport::Shared(kind) = slot {
                    at.shared[kind as usize] = Some(M::cell_symbol(self.shared_cell(kind)));
                } else {
                    let address = self.asm.reserve_cells(1);
                    local_cells.push(M::cell_symbol(address));
                    if slot == CellImport::Callback {
                        callbacks.push(address);
                    } else {
                        stop_cells.push(address);
                    }
                }
            }
            let mut callbacks = callbacks.into_iter();
            let mut entries = Vec::new();
            for request in object.templates {
                let mut hidden = Vec::new();
                let (i, added) = match request {
                    Request::Generic(t) => {
                        hidden = generic_hidden.get(&t.name).cloned().unwrap_or_default();
                        if !t.extra_globals.is_empty() {
                            hidden.extend(t.extra_globals.iter().map(|&i| visible[i].clone()));
                            hidden.sort_by(|a, b| a.name.cmp(&b.name));
                        }
                        let count = self.specializations.len();
                        let i = self.link_specialization_import(t, &supplied, &layouts);
                        (i, self.specializations.len() - count)
                    }
                    Request::Callback {
                        closure,
                        parameters,
                        result,
                        span,
                        offset,
                    } => {
                        let set = self.types.closure_set(vec![ids[closure]]);
                        let n = self.passed_function(
                            set,
                            &parameters,
                            &result,
                            offset.is_some(),
                            span,
                            if offset.is_none() {
                                callbacks.next()
                            } else {
                                None
                            },
                        )?;
                        entries.push(self.foreign.functions[n].entry);
                        // The ordered request list below schedules this body.
                        (self.pending.pop().expect("new callback adapter"), 2)
                    }
                    Request::Dispatcher(ty) => (
                        self.dispatcher_index(ty.value(&self.types, &layouts))
                            .expect("validated dispatcher"),
                        0,
                    ),
                    Request::Member(ty, idx) => {
                        self.import_member(ty.value(&self.types, &layouts), ids[idx])
                    }
                };
                at.symbols += added;
                imports.push(i);
                hidden_calls.push(hidden);
                linked.push(self.functions[i].1.label);
            }
            linked.extend(entries);
            for symbol in &object.routines {
                let (label, fresh) = self.asm.resolve_routine(symbol);
                linked.push(label);
                at.symbols += usize::from(fresh);
            }
            let mut at = crate::machine::ObjectPosition {
                imports: &linked,
                ..at
            };
            // The first caller of a shared routine owns its label. That
            // caller can change when another module is inserted or pruned.
            for &(_, target, _) in &object.text.relocations {
                if let crate::machine::ObjectSymbol::Helper(i) = target
                    && at.helpers[i].is_none()
                    && object.helpers[i].is_none()
                {
                    at.helpers[i] = Some(self.asm.new_label());
                    at.symbols += 1;
                }
            }
            // A handler may reference only the entry routine. Recovery
            // creates a pair even when a previous owner was pruned.
            let pair = &mut at.helpers[OBJECT_HELPERS - 2..];
            if pair.iter().any(Option::is_some) {
                for slot in pair.iter_mut().filter(|slot| slot.is_none()) {
                    *slot = Some(self.asm.new_label());
                    at.symbols += 1;
                }
            }
            for (slot, local) in at.helpers.iter_mut().zip(object.helpers) {
                if slot.is_none()
                    && let Some(index) = local
                {
                    *slot = Some(Label((at.symbols + index) as u32));
                }
            }
            // A fast store's slow path is shared by every allocation site.
            // Even if it has no direct call from this body it must be bound.
            let [
                int,
                double,
                barrier,
                check,
                copy,
                concat,
                alloc,
                store_entry,
                store_fast,
                init_fast,
                init_boxed,
                fail,
                tree,
                hash,
                member_string,
                member_scalar,
                double_parse,
                double_format,
                float32_format,
                skip,
                find,
                count,
                length,
                function_text,
                enter,
                raise,
            ] = at.helpers;
            self.function_text_label = function_text;
            self.member_string_label = member_string;
            self.member_scalar_label = member_scalar;
            self.double_parse = double_parse;
            self.double_format = double_format;
            self.float32_format = float32_format;
            self.text_place.skip = skip;
            self.text_place.find = find;
            self.text_place.count = count;
            self.text_place.length = length;
            if let (Some(enter), Some(raise)) = (enter, raise) {
                self.recover = Some(super::generator_recover::RecoverRoutines { enter, raise });
            }
            self.tree_get_label = tree;
            self.string_hash_label = hash;
            self.fail_label = fail;
            self.init_boxed_label = init_boxed;
            self.gc_alloc_trampoline_label = alloc;
            self.gc_store_trampoline_label = store_entry;
            self.gc_store_fast_labels = [store_fast, init_fast];
            self.string_copy_label = copy;
            self.concat_label = concat;
            self.load_scalar_labels = [int, double];
            self.gc_barrier_trampoline_label = barrier;
            self.gc_check_trampoline_label = check;
            for ((handler, back), address) in object.stops.into_iter().zip(stop_cells) {
                let label = |i: usize| Label((at.symbols + i) as u32);
                self.stop_callbacks
                    .push((label(handler), label(back), address));
            }
            at.local_cells = &local_cells;
            self.asm.append_object(&object.text, at);
            if self.gc_store_fast_labels.iter().any(Option::is_some)
                && self.gc_store_trampoline_label.is_none()
            {
                self.store_trampoline_label();
            }
            for t in object.threads {
                let id = self.lambdas.len();
                self.lambdas.push((vec![], std::rc::Rc::new(t.body)));
                self.lambda_envs.push(super::CapturedEnv {
                    values: t
                        .values
                        .into_iter()
                        .map(|(n, offset, ty)| (n, offset, ty.value(&self.types, &layouts)))
                        .collect(),
                    lambdas: t
                        .functions
                        .into_iter()
                        .map(|(n, i)| (n, supplied[i]))
                        .collect(),
                    aliases: t.aliases,
                    frame: self.frame_id,
                    ..Default::default()
                });
                self.spawned_threads.push(super::SpawnedThread {
                    entry: Label((at.symbols + t.entry) as u32),
                    lambda: id,
                    frame_bytes: t.frame,
                    boxed_slots: t.boxed.into_iter().collect(),
                    cell_slots: t
                        .cells
                        .into_iter()
                        .map(|(offset, cell, in_cell)| {
                            let number = match cell {
                                ThreadRoot::Parent(i) => self.cell_slots[i].root.number,
                                ThreadRoot::Local(n) => at.roots + n,
                            };
                            super::RootSlot {
                                offset,
                                root: super::Root { number, in_cell },
                            }
                        })
                        .collect(),
                    capture_slots: t
                        .captures
                        .into_iter()
                        .map(|(i, n, offset, ty)| {
                            ((supplied[i], n), (offset, ty.value(&self.types, &layouts)))
                        })
                        .collect(),
                    span: t.span,
                });
            }
            self.trace.restore_sites(object.sites, at.symbols);
            self.tail.restore_exits(object.exits, at);
            for requested in object.requested {
                let callee = imports[requested];
                if callee != index {
                    let hidden = &hidden_calls[requested];
                    for arg in hidden {
                        self.note_hidden_box(&arg.name, arg.boxed);
                    }
                    self.settle_globals(callee, hidden.clone(), body.span())?;
                }
                self.pending.push(callee);
            }
            self.debug
                .insert(notes, at.code, object.debug, &self.types, &layouts);
            self.max_local_offset = self.max_local_offset.max(object.frame);
            for (local, site, indices, failure) in object.reports {
                self.late_reports.push(LateReport {
                    message: failure,
                    function: self.traced_function(),
                    site,
                    label: Label((at.symbols + local) as u32),
                    surroundings: Surroundings::at(indices, notes),
                });
            }
            if session.explain {
                klassic_syntax::build_log!("reuse native object {name}");
            }
            return Ok(Some(object.expression_type.value(&self.types, &layouts)));
        }
        self.explain_compile(index, body, session, reason);
        layouts.truncate(imported_types);
        self.consulted_null = false;
        self.object_prefixes.clear();
        self.object_render_types.clear();
        self.object_cells.clear();
        self.object_structs.clear();
        self.object_closures.clear();
        let first_closure = self.closures.len();
        self.object_members.clear();
        self.object_boxes.clear();
        self.object_joins.clear();
        self.has_unrelocated_effect = false;
        *self.binding_queries.get_mut() = Some(BindingQueries::default());
        let result = self.expression(body);
        let bindings = self
            .binding_queries
            .get_mut()
            .take()
            .expect("collecting body dependencies");
        let ty = result?;
        let capture = || {
            if self.has_unrelocated_effect {
                return None;
            }
            // A receiver can become concrete only when emitting a supplied
            // function. Persist the actual selection alongside its code.
            let mut required = std::collections::BTreeSet::new();
            for (fact, queries) in &bindings {
                if matches!(fact, BindingFact::Function(_)) {
                    for (method, &selected) in queries {
                        if selected
                            && !named.contains(method)
                            && !imports.iter().any(|&i| self.functions[i].0 == *method)
                        {
                            required.insert(method.clone());
                        }
                    }
                }
            }
            // Lowering may introduce an ordinary call without a source
            // identifier, for example a conversion used by interpolation.
            for &id in &self.pending[first_pending..] {
                let symbol = &self.functions[id].0;
                if !imports.contains(&id) && !symbol.contains('#') && !symbol.starts_with('$') {
                    required.insert(symbol.clone());
                }
            }
            let (symbols, observed) = self.bind_symbols(&required, &captured_globals)?;
            let mut named = named;
            named.extend(observed.templates.keys().cloned());
            generic_hidden.extend(observed.templates);
            let mut linked = at.imports.to_vec();
            for (id, _) in observed.calls {
                imports.push(id);
                linked.push(self.functions[id].1.label);
            }
            let mut local_layouts = Vec::new();
            let mut add = |t| {
                if PortableType::local(t, &self.types, &layouts).is_none() {
                    self.local_layout(t, &mut layouts, &mut local_layouts, &mut Vec::new());
                }
            };
            add(ty);
            for &(_, _, ty) in &self.object_members {
                add(ty);
            }
            for local in self.debug.local_types(notes) {
                add(local);
            }
            for &id in &self.pending[first_pending..] {
                if !imports.contains(&id) {
                    let info = &self.functions[id].1;
                    add(info.ret);
                    for &(_, param) in &info.params {
                        add(param);
                    }
                    for (_, captured) in &info.capture_params {
                        add(captured.ty);
                    }
                }
            }
            // The source spelling in a C signature need not match the
            // mangled or specialized record used in the actual call.
            for &ty in &self.object_render_types {
                self.local_layout(ty, &mut layouts, &mut local_layouts, &mut Vec::new())?;
            }
            for &id in &self.object_structs {
                self.local_layout(
                    ValueType::Record(id),
                    &mut layouts,
                    &mut local_layouts,
                    &mut Vec::new(),
                )?;
            }
            if self.queued_threads.len() != first_queued {
                return None;
            }
            let mut roots: Vec<_> = self.pending[first_pending..]
                .iter()
                .filter(|id| !imports.contains(id))
                .flat_map(|&id| self.callback_roots(id))
                .collect();
            // A spawned lambda can refer to a callback created in
            // this frame. Serialize the reachable local definitions in
            // the same graph used for specialization arguments.
            for t in &self.spawned_threads[first_thread..] {
                let nested = self.callback_graph(vec![t.lambda]);
                roots.extend(nested.into_iter().skip(1));
            }
            let mut supplied = supplied_graph.clone();
            let mut local = self.callback_graph(roots);
            local.sort_unstable();
            local.dedup();
            supplied.extend(local.into_iter().filter(|id| !supplied_graph.contains(id)));
            let mut threads = Vec::new();
            for t in &self.spawned_threads[first_thread..] {
                let env = &self.lambda_envs[t.lambda];
                let body = &self.lambdas[t.lambda].1;
                let mut free = crate::expr_walk::free_names(body);
                free.extend(self.callback_globals(t.lambda));
                // A worker sees the variables read by the callbacks it
                // invokes in the parent's frame, even when the worker
                // itself only mentions the callback's name.
                for nested in self.callback_graph(vec![t.lambda]).into_iter().skip(1) {
                    if self.lambda_envs[nested].frame == env.frame {
                        free.extend(
                            self.lambda_captures_used(nested)
                                .into_iter()
                                .map(|(n, _)| n),
                        );
                    }
                }
                if env.frame != self.frame_id || env.dicts.iter().any(|(n, _)| free.contains(n)) {
                    return None;
                }
                let mut boxed: Vec<_> = t.boxed_slots.iter().copied().collect();
                boxed.sort_unstable();
                let mut captures = t
                    .capture_slots
                    .iter()
                    .map(|((id, n), (slot, ty))| {
                        Some((
                            supplied.iter().position(|i| i == id)?,
                            n.clone(),
                            *slot,
                            PortableType::local(*ty, &self.types, &layouts)?,
                        ))
                    })
                    .collect::<Option<Vec<_>>>()?;
                captures.sort_by(|a, b| (a.0, &a.1).cmp(&(b.0, &b.1)));
                let cells = t
                    .cell_slots
                    .iter()
                    .map(|slot| {
                        let root = if let Some(n) = slot.root.number.checked_sub(at.roots) {
                            ThreadRoot::Local(n)
                        } else {
                            ThreadRoot::Parent(
                                self.cell_slots
                                    .iter()
                                    .position(|s| s.root.number == slot.root.number)?,
                            )
                        };
                        Some((slot.offset, root, slot.root.in_cell))
                    })
                    .collect::<Option<_>>()?;
                let values = env
                    .values
                    .iter()
                    .filter(|(n, _, _)| free.contains(n))
                    .map(|(n, offset, ty)| {
                        self.local_layout(*ty, &mut layouts, &mut local_layouts, &mut Vec::new())
                            .map(|ty| (n.clone(), *offset, ty))
                    })
                    .collect::<Option<_>>()?;
                threads.push(ThreadEntry {
                    entry: t.entry.place().checked_sub(at.symbols)?,
                    body: body.as_ref().clone(),
                    span: t.span,
                    frame: t.frame_bytes,
                    boxed,
                    cells,
                    values,
                    functions: self.supplied_edges(t.lambda, &supplied)?,
                    aliases: env.aliases.clone(),
                    captures,
                });
            }
            let mut ids = Vec::new();
            let mut closures: Vec<Closure> = Vec::new();
            // A captured callback may have been discovered during
            // type prediction, without a construction site in this
            // fragment. Record the transitive prerequisites first.
            let mut pending: Vec<_> = self.object_closures.iter().map(|&(id, _)| id).collect();
            // A callback supplied by the caller may acquire its first
            // dispatcher here without being constructed in this body.
            pending.extend(self.object_members.iter().map(|&(_, id, _)| id));
            let mut reached = std::collections::BTreeSet::new();
            while let Some(id) = pending.pop() {
                if !reached.insert(id) {
                    continue;
                }
                let c = self.closures.get(id as usize)?;
                for (_, ty) in &c.captures {
                    if let ValueType::Closure(set) = ty {
                        if PortableType::local(*ty, &self.types, &layouts).is_none() {
                            pending.extend(self.types.members(*set).iter().copied());
                        }
                    } else {
                        self.local_layout(*ty, &mut layouts, &mut local_layouts, &mut Vec::new());
                    }
                }
            }
            // Closure IDs increase in creation order. Each reference
            // to another closure must resolve to an earlier position.
            for id in reached {
                let c = &self.closures[id as usize];
                let captures = c
                    .captures
                    .iter()
                    .map(|(field, ty)| {
                        Some((
                            field.clone(),
                            CaptureType::capture(*ty, &self.types, &layouts, &ids)?,
                            self.is_shared_capture(field),
                        ))
                    })
                    .collect::<Option<_>>()?;
                ids.push(id);
                closures.push(Closure {
                    prerequisite: (id as usize) < first_closure,
                    params: c.params.clone(),
                    body: c.body.clone(),
                    text: c.text.clone(),
                    captures,
                    sites: vec![],
                });
            }
            for &(id, site) in &self.object_closures {
                if let Some(pos) = site {
                    let position = ids.binary_search(&id).ok()?;
                    closures[position].sites.push(pos.checked_sub(at.code)?);
                }
            }
            let mut requested = Vec::new();
            let mut templates = Vec::new();
            let mut literals = Vec::new();
            for &id in &supplied[supplied_graph.len()..] {
                if id < first_lambda {
                    return None;
                }
                let (params, body) = &self.lambdas[id];
                let env = &self.lambda_envs[id];
                let mut free = crate::expr_walk::free_names(body);
                free.extend(self.callback_globals(id));
                let used = |n: &String| !params.contains(n) && free.contains(n);
                if env.aliases.iter().any(|(n, _)| used(n)) {
                    return None;
                }
                let values = env
                    .values
                    .iter()
                    .filter(|(name, _, _)| used(name))
                    .map(|(n, slot, ty)| {
                        Some((
                            n.clone(),
                            *slot,
                            self.local_layout(
                                *ty,
                                &mut layouts,
                                &mut local_layouts,
                                &mut Vec::new(),
                            )?,
                        ))
                    })
                    .collect::<Option<_>>()?;
                literals.push(Literal {
                    local_frame: env.frame == self.frame_id,
                    params: params.clone(),
                    body: body.as_ref().clone(),
                    edges: self.supplied_edges(id, &supplied)?,
                    dictionaries: relocate_dicts(&self.callback_dicts(id), |id| {
                        supplied.iter().position(|v| *v == id)
                    })?,
                    values,
                });
            }
            let mut entries = Vec::new();
            for &id in &self.pending[first_pending..] {
                let pos = if let Some(pos) = imports.iter().position(|&i| i == id) {
                    pos
                } else {
                    let request = if let Some(adapter) = self.foreign.functions[first_foreign..]
                        .iter()
                        .find(|f| f.body == self.functions[id].1.label)
                    {
                        let members = self.types.members(adapter.set);
                        let [closure] = members.as_ref() else {
                            return None;
                        };
                        entries.push(adapter.entry);
                        Request::Callback {
                            closure: ids.iter().position(|v| v == closure)?,
                            parameters: adapter.parameters.clone(),
                            result: adapter.result.clone(),
                            offset: adapter.lasting.then_some(adapter.offset),
                            span: adapter.span,
                        }
                    } else if let Some(&(_, closure, ty)) = self
                        .object_members
                        .iter()
                        .find(|(entry, _, _)| *entry == id)
                    {
                        Request::Member(
                            PortableType::local(ty, &self.types, &layouts)?,
                            ids.iter().position(|&v| v == closure)?,
                        )
                    } else {
                        if self.is_open_dispatcher(id) {
                            Request::Dispatcher(PortableType::local(
                                self.functions[id].1.params.first()?.1,
                                &self.types,
                                &layouts,
                            )?)
                        } else {
                            Request::Generic(self.specialization_import(
                                index,
                                &supplied,
                                id,
                                &layouts,
                                &TemplateImports {
                                    named: &named,
                                    visible: &visible,
                                    hidden: &generic_hidden,
                                },
                            )?)
                        }
                    };
                    templates.push(request);
                    linked.push(self.functions[id].1.label);
                    imports.push(id);
                    imports.len() - 1
                };
                requested.push(pos);
            }
            linked.extend(entries);
            let prefixes = self
                .object_prefixes
                .iter()
                .map(|&(offset, span)| {
                    Some((offset.checked_sub(at.constants.next_multiple_of(8))?, span))
                })
                .collect::<Option<_>>()?;
            let mut at = at;
            let mut cells = Vec::new();
            let stops = self.stop_callbacks[first_stop..]
                .iter()
                .map(|(handler, back, _)| {
                    Some((
                        handler.place().checked_sub(at.symbols)?,
                        back.place().checked_sub(at.symbols)?,
                    ))
                })
                .collect::<Option<Vec<_>>>()?;
            let mut local_cells = Vec::new();
            for &(slot, address, fresh) in &self.object_cells {
                let words = if let CellImport::Shared(s) = slot {
                    at.shared[s as usize] = Some(address);
                    s.words()
                } else {
                    local_cells.push(address);
                    1
                };
                if fresh {
                    at.allocated += words * 8;
                }
                cells.push(slot);
            }
            at.local_cells = &local_cells;
            let mut routines = Vec::new();
            for (symbol, label) in self.asm.runtime_edges(at.branches) {
                linked.push(label);
                routines.push(symbol);
            }
            let mut text = self.asm.object_code(crate::machine::ObjectPosition {
                imports: &linked,
                helpers: self.object_helpers(),
                ..at
            })?;
            // The template entry was promoted to an import. Keep the local
            // numbering intact for the remaining labels and debug sites.
            for label in &linked[at.imports.len()..] {
                if let Some(local) = label.place().checked_sub(at.symbols)
                    && text.labels.get_mut(local)?.replace(0).is_some()
                {
                    return None;
                }
            }
            let debug = self.debug.extract(notes, at.code, &self.types, &layouts)?;
            let mut reports = vec![];
            for r in &self.late_reports[first_report..] {
                reports.push((
                    r.label.place().checked_sub(at.symbols)?,
                    r.site.clone(),
                    r.surroundings.relative(notes)?,
                    r.message.clone(),
                ));
            }
            let helpers = self
                .object_helpers()
                .map(|slot| slot.and_then(|label| label.place().checked_sub(at.symbols)));
            let sites = self.trace.relative_sites(first_site, at.symbols)?;
            // A tail call can be the first use of a specialization.
            // Give its exit the same imports as the branch instructions.
            let exits = self.tail.relative_exits(crate::machine::ObjectPosition {
                imports: &linked,
                helpers: self.object_helpers(),
                ..at
            })?;
            // A reserved but unused local label occupies a slot on both
            // sides of the link. Every *reference* must have a definition.
            let defined = |target| match target {
                crate::machine::ObjectSymbol::Local(id) => text.labels.get(id).is_some_and(|pos| {
                    pos.is_some()
                        || stops
                            .iter()
                            .any(|&(handler, back)| handler == id || back == id)
                        || threads.iter().any(|thread| thread.entry == id)
                        || reports.iter().any(|r| r.0 == id)
                        || exits.iter().any(|e| e.0 == id)
                        || helpers.contains(&Some(id))
                }),
                crate::machine::ObjectSymbol::Function(id) => id < linked.len(),
                crate::machine::ObjectSymbol::Helper(id) => id < helpers.len(),
            };
            if !text.references_resolve(defined)
                || !exits.iter().all(|e| defined(e.2))
                || !sites
                    .iter()
                    .all(|s| text.labels.get(s.0).is_some_and(Option::is_some))
            {
                return None;
            }
            let object = Body {
                routines,
                local_layouts,
                threads,
                expression_type: PortableType::local(ty, &self.types, &layouts)?,
                templates,
                literals,
                closures,
                boxes: self.object_boxes.clone(),
                joined_products: self.object_joins.clone(),
                cells,
                stops,
                prefixes,
                null_checks: self.consulted_null.then_some(self.mentions_null),
                bindings,
                text,
                sites,
                exits,
                requested,
                debug,
                frame: self.max_local_offset,
                helpers,
                roots: self.object_roots(at.roots, (self.roots - at.roots) as usize),
                reports,
            };
            let mut manifest = manifest::Manifest::with_symbols(symbols);
            manifest.inference = self.inference_inputs(&object, &captured_globals)?;
            Some((manifest, object))
        };
        if let Some((manifest, object)) = capture()
            && let (Ok(bytes), extra) =
                klassic_span::record_span_sections(&sections, || postcard::to_allocvec(&object))
            && let Some(bytes) = self.pack_native(manifest, extra, bytes)
        {
            if session.explain {
                klassic_syntax::build_log!("emit native object {name}");
            }
            self.note_body(body, at.code, &bytes);
            store.write_named(&name, kind, &key, &bytes);
        } else if session.explain {
            klassic_syntax::build_log!(
                "compile native body {name}: unresolved object dependencies"
            );
        }
        Ok(Some(ty))
    }
}

// A function body that changes neither its environment nor its layout can
// be linked into the previous layout. Compile that body through the same
// frontend and machine as usual. Any new name, type, capture, diagnostic,
// line boundary, changed branch or frame requires normal graph compilation.
#[derive(Default)]
struct Capture(std::sync::Mutex<Vec<u8>>);
impl crate::ModuleStore for Capture {
    fn read(&self, _: &str, _: &[u8]) -> Option<Vec<u8>> {
        None
    }
    fn write(&self, kind: &str, _: &[u8], bytes: &[u8]) {
        if kind == NATIVE_LAYOUT {
            *self.0.lock().unwrap() = bytes.to_vec();
        }
    }
}

fn shape(mut expr: Expr) -> Expr {
    match &mut expr {
        Expr::Int { value, .. } => *value = 0,
        Expr::Binary {
            op: op @ (BinaryOp::Add | BinaryOp::Subtract),
            ..
        } => {
            *op = BinaryOp::Add;
        }
        _ => {}
    }
    crate::expr_walk::map_children(expr, &mut shape)
}

fn replacement(path: &str, source: &str, unit: &Unit<&[u8]>) -> Option<(Expr, String)> {
    let file = klassic_span::SourceFile::new(path, source);
    let tree = klassic_syntax::parse_source(&file).ok()?;
    let Expr::Block { expressions, .. } = tree else {
        return None;
    };
    for item in expressions {
        let Expr::DefDecl { body, details, .. } = item else {
            continue;
        };
        if body.span() != Span::new(unit.start, unit.end) {
            continue;
        }
        if !details.type_params.is_empty()
            || !details.constraints.is_empty()
            || details.params.len() != details.param_annotations.len()
            || details
                .param_annotations
                .iter()
                .chain([&details.return_annotation])
                .any(|t| t.as_ref().is_none_or(|a| a.text != "Int"))
            || !closed(
                &body,
                &mut details.params.iter().map(String::as_str).collect(),
                &mut |_, _| false,
            )
        {
            return None;
        }
        let params = details
            .params
            .iter()
            .map(|p| format!("{p}: Int"))
            .collect::<Vec<_>>()
            .join(", ");
        let args = vec!["0"; details.params.len()].join(", ");
        let text = source.get(unit.start..unit.end)?;
        let program =
            format!("def isolatedBody({params}): Int = {text}\nprintln(isolatedBody({args}))\n");
        return Some((shape(*body), program));
    }
    None
}

#[derive(serde::Serialize, serde::Deserialize)]
pub struct NativePatch {
    code: usize,
    #[serde(serialize_with = "crate::machine::serialize_bytes")]
    expected: Vec<u8>,
    #[serde(serialize_with = "crate::machine::serialize_bytes")]
    bytes: Vec<u8>,
    relocations: Vec<usize>,
    target: crate::NativeTarget,
}

pub fn prepare_relink(
    layout: &[u8],
    config: NativeCompilerConfig,
    path: &str,
    old: &str,
    new: &str,
) -> Option<NativePatch> {
    if old.len() != new.len() || old == new || config.wasm.is_some() {
        return None;
    }
    let at = old.bytes().zip(new.bytes()).position(|(a, b)| a != b)?;
    // Postcard encodes a byte vector as a length and raw bytes. Borrow
    // those bytes from the archive. Only the changed body needs decoding.
    let units: Vec<Unit<&[u8]>> = postcard::from_bytes(layout).ok()?;
    let mut matches = units
        .iter()
        .filter(|u| u.path == path && u.start <= at && at < u.end);
    let unit = matches.next()?;
    if matches.next().is_some() || old.get(unit.end..)? != new.get(unit.end..)? {
        return None;
    }
    let (original, _) = replacement(path, old, unit)?;
    let (next, program) = replacement(path, new, unit)?;
    if original != next || old.lines().map(str::len).ne(new.lines().map(str::len)) {
        return None;
    }
    let capture = Capture::default();
    let (result, diagnostics) = crate::compile_program_in(
        "<unit>",
        "",
        &program,
        &[],
        config,
        BuildSession {
            store: Some(&capture),
            objects_only: true,
            ..Default::default()
        },
    );
    result.ok()?;
    if !diagnostics.is_empty() {
        return None;
    }
    let objects: Vec<Unit> = postcard::from_bytes(&capture.0.into_inner().ok()?).ok()?;
    let [updated] = objects.as_slice() else {
        return None;
    };
    let old_body = manifest::standalone(unit.object)?;
    let new_body = manifest::standalone(&updated.object)?;
    let mut before: Body = with_span_sections(&[Span::new(0, unit.end - unit.start)], || {
        postcard::from_bytes(old_body)
    })
    .ok()?;
    let mut after: Body = with_span_sections(&[Span::new(0, updated.end - updated.start)], || {
        postcard::from_bytes(new_body)
    })
    .ok()?;
    let expected = std::mem::take(&mut before.text.bytes);
    let bytes = std::mem::take(&mut after.text.bytes);
    if expected.len() != bytes.len()
        || postcard::to_allocvec(&before).ok()? != postcard::to_allocvec(&after).ok()?
    {
        return None;
    }
    Some(NativePatch {
        code: unit.code,
        expected,
        bytes,
        relocations: before
            .text
            .relocations
            .into_iter()
            .map(|(offset, _, _)| offset)
            .collect(),
        target: config.target,
    })
}

impl NativePatch {
    /// Preserve a batch against one original image. No delta ever depends
    /// on another delta, and restoring it repeats all relocation checks.
    pub fn encode_batch(base: &[u8], patches: &[Self]) -> Option<Vec<u8>> {
        // Serialize the full source key as one byte string. Serializing
        // each byte individually dominates small updates to large projects.
        struct Key<'a>(&'a [u8]);
        impl serde::Serialize for Key<'_> {
            fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                serializer.serialize_bytes(self.0)
            }
        }
        postcard::to_allocvec(&(Key(base), patches)).ok()
    }

    pub fn decode_batch(bytes: &[u8], config: NativeCompilerConfig) -> Option<(&[u8], Vec<Self>)> {
        let (key, patches): (&[u8], Vec<Self>) = postcard::from_bytes(bytes).ok()?;
        if patches.is_empty() || patches.iter().any(|p| p.target != config.target) {
            return None;
        }
        Some((key, patches))
    }

    pub fn apply(self, image: &mut [u8]) -> Option<()> {
        use crate::NativeTarget::*;
        let Self {
            code,
            mut expected,
            mut bytes,
            relocations,
            target,
        } = self;
        let text = match target {
            WindowsX86_64 => crate::pe::text_start(image)?,
            LinuxX86_64 | LinuxAarch64 => crate::elf::text_start(image)?,
            MacosAarch64 => crate::macho::text_start(image)?,
        };
        let pos = text.checked_add(code)?;
        let destination = image.get_mut(pos..pos.checked_add(bytes.len())?)?;
        // The operands of these branches are resolved by the original link.
        // Offsets, target symbols, branch kinds and report sites matched above.
        for offset in relocations {
            let range = offset..offset.checked_add(4)?;
            let linked = destination.get(range.clone())?;
            expected.get_mut(range.clone())?.copy_from_slice(linked);
            bytes.get_mut(range)?.copy_from_slice(linked);
        }
        if expected != destination {
            return None;
        }
        destination.copy_from_slice(&bytes);
        if target == MacosAarch64 {
            crate::macho::resign(image)?;
        }
        Some(())
    }
}
