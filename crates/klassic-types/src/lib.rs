use klassic_span::collections::{HashMap, HashSet};
use std::borrow::Cow;
use std::cell::{Cell, RefCell};
use std::rc::Rc;

use klassic_span::{Diagnostic, DiagnosticKind, Severity, Span};
use klassic_syntax::{
    DefDetails, EMPTY_LIST_PATTERN, ExitKind, Expr, FloatLiteralKind, IntLiteralKind, LIST_PATTERN,
    RECORD_PATTERN, RecordField, StringPart, TypeAnnotation, TypeClassConstraint, TypeClassMethod,
    is_present_test, is_tuple_name,
};

/// Pattern for every numeric `Type`, for matches that must stay exhaustive.
macro_rules! numeric_type {
    () => {
        Type::Int8
            | Type::Int16
            | Type::Int
            | Type::Int64
            | Type::UInt8
            | Type::UInt16
            | Type::UInt32
            | Type::UInt64
            | Type::Float32
            | Type::Double
    };
}

mod generics;
mod similar;

pub mod numeric;
pub mod proof;

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq, Hash)]
enum GenericVar {
    Type(u32),
    Row(u32),
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
enum Type {
    Int8,
    Int16,
    /// `Int32`, the type of an unsuffixed integer literal.
    Int,
    Int64,
    UInt8,
    UInt16,
    UInt32,
    UInt64,
    Float32,
    /// `Float64`, the type of an unsuffixed floating-point literal.
    Double,
    Bool,
    Prop,
    String,
    Unit,
    Dynamic,
    Null,
    List(Box<Type>),
    Map(Box<Type>, Box<Type>),
    Set(Box<Type>),
    /// `T?`: `null` or a `T`, which is not nullable itself.
    Nullable(Box<Type>),
    Function(Vec<Type>, Box<Type>),
    Record(String, Vec<Type>),
    /// A nominal algebraic data type instantiated at the given type
    /// arguments (`Option<Int>` = `Enum("Option", [Int])`). Kept apart
    /// from `Record` so structural-record interop and field-access
    /// rules never apply to sum values.
    Enum(String, Vec<Type>),
    Applied(Box<Type>, Vec<Type>),
    StructuralRecord(Box<Type>),
    RowEmpty,
    RowExtend(String, Box<Type>, Box<Type>),
    Generic(String),
    Named(String),
    Var(u32),
    RowVar(u32),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum KnownType {
    Int8,
    Int16,
    /// `Int32`, the type of an unsuffixed integer literal.
    Int,
    Int64,
    UInt8,
    UInt16,
    UInt32,
    UInt64,
    Float32,
    /// `Float64`, the type of an unsuffixed floating-point literal.
    Double,
    Bool,
    String,
    Unit,
    Dynamic,
    Null,
    List(Box<KnownType>),
    Map(Box<KnownType>, Box<KnownType>),
    Set(Box<KnownType>),
    Function,
    Record(String, Vec<KnownType>),
    StructuralRecord(Vec<(String, KnownType)>),
    Named(String),
}

/// A local inferred as a scalar, String, or concrete non-generic enum.
pub struct InferredLocal {
    pub name: String,
    pub span: Span,
    pub ty: KnownType,
}

impl Type {
    fn is_dynamic_like(&self) -> bool {
        matches!(self, Self::Dynamic | Self::Null | Self::Generic(_))
    }

    fn is_numeric(&self) -> bool {
        matches!(self, Self::Float32 | Self::Double) || self.is_integral()
    }

    fn is_integral(&self) -> bool {
        numeric::int_range(self).is_some()
    }
}

#[derive(Clone, Debug)]
struct Binding {
    mutable: bool,
    ty: Type,
    generalized_vars: Vec<GenericVar>,
    constraints: Vec<Constraint>,
    /// Whether `install_builtins` made this binding.
    builtin: bool,
    /// Tells the binding from others of the name.
    number: u32,
    /// Whether a function assigns it, so that any call can change it.
    shared: bool,
    /// The variables of the type that are not generalized.
    open: Vec<GenericVar>,
}

/// What the type variables stand for. They are numbered from 0 and looked up
/// all the time, so each has a place, not a hash.
#[derive(Clone, Default)]
struct Substitutions {
    /// By the number of the variable, the place in `types`, counted from 1.
    of_types: Vec<u32>,
    of_rows: Vec<u32>,
    types: Vec<Type>,
}

impl Substitutions {
    fn get(&self, var: &GenericVar) -> Option<&Type> {
        let (places, id) = match var {
            GenericVar::Type(id) => (&self.of_types, id),
            GenericVar::Row(id) => (&self.of_rows, id),
        };
        let place = places.get(*id as usize)?.checked_sub(1)?;
        self.types.get(place as usize)
    }

    fn insert(&mut self, var: GenericVar, ty: Type) {
        let (places, id) = match var {
            GenericVar::Type(id) => (&mut self.of_types, id as usize),
            GenericVar::Row(id) => (&mut self.of_rows, id as usize),
        };
        if places.len() <= id {
            places.resize(id + 1, 0);
        }
        match places[id].checked_sub(1) {
            Some(place) => self.types[place as usize] = ty,
            None => {
                self.types.push(ty);
                places[id] = self.types.len() as u32;
            }
        }
    }
}

/// The names declared in one place.
#[derive(Default)]
struct Scope {
    /// Shared, since each use of a name holds on to what it means.
    bindings: HashMap<String, Rc<Binding>>,
    /// Those whose type was open when they were declared. There are few of
    /// them, and every function that is checked asks for them.
    open: HashSet<String>,
}

impl Scope {
    fn insert(&mut self, name: String, binding: Binding) {
        if !binding.open.is_empty() {
            self.open.insert(name.clone());
        } else if !self.open.is_empty() {
            self.open.remove(&name);
        }
        self.bindings.insert(name, Rc::new(binding));
    }

    fn remove(&mut self, name: &str) -> Option<Rc<Binding>> {
        self.open.remove(name);
        self.bindings.remove(name)
    }

    fn open_vars(&self) -> impl Iterator<Item = &GenericVar> {
        let open = self.open.iter().filter_map(|name| self.bindings.get(name));
        open.flat_map(|binding| &binding.open)
    }
}

impl std::ops::Deref for Scope {
    type Target = HashMap<String, Rc<Binding>>;
    fn deref(&self) -> &Self::Target {
        &self.bindings
    }
}

fn open_vars(ty: &Type, constraints: &[Constraint], generalized: &[GenericVar]) -> Vec<GenericVar> {
    let mut vars = free_vars(ty);
    vars.extend(free_vars_in_constraints(constraints));
    vars.retain(|var| !generalized.contains(var));
    vars
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct RecordSchema {
    constraints: Vec<Constraint>,
    type_params: Vec<String>,
    fields: Vec<(String, Type)>,
}

impl RecordSchema {
    /// The record as the only variant of an enum, as its patterns see it.
    fn as_variant(&self, name: &str) -> EnumSchema {
        EnumSchema {
            constraints: self.constraints.clone(),
            type_params: self.type_params.clone(),
            variants: vec![(
                format!("{RECORD_PATTERN}{name}"),
                self.fields.iter().map(|(_, ty)| ty.clone()).collect(),
            )],
            declared_at: 0,
        }
    }
}

/// A declared algebraic data type: its type parameters and each
/// variant's field types, expressed over `Type::Generic` parameters.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct EnumSchema {
    constraints: Vec<Constraint>,
    type_params: Vec<String>,
    variants: Vec<(String, Vec<Type>)>,
    /// Process-wide monotonic registration order (see
    /// `next_enum_declaration_order`), used to deterministically
    /// resolve a bare constructor name shared by two enums in favour
    /// of the more recently declared one — mirroring the ordinary
    /// scope-shadowing rule already used for the constructor's own
    /// binding (`declare_poly` simply overwrites the prior entry).
    /// A `HashMap` iteration order is NOT usable for this: it is
    /// re-randomised every process (`RandomState`), which previously
    /// made programs that shadow a prelude constructor (e.g. a user
    /// `enum Opt { case None; .. }` next to the prelude's `Option`)
    /// typecheck successfully or fail with a bogus "type mismatch"
    /// depending on the run.
    declared_at: u64,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct TypeClassMethodInfo {
    type_params: Vec<String>,
    constraints: Vec<Constraint>,
    name: String,
    ty: Type,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct TypeClassInfo {
    /// Constructor arity, or None when no method uses this parameter.
    kinds: Vec<Option<usize>>,
    prerequisites: Vec<Constraint>,
    associated_types: Vec<String>,
    type_params: Vec<String>,
    methods: Vec<TypeClassMethodInfo>,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
struct Constraint {
    equalities: Vec<(String, Type)>,
    class_name: String,
    arguments: Vec<Type>,
    /// Where a method is called that the receiver's type has to have
    /// (`open_methods`); `None` for a type class.
    origin: Option<Origin>,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
struct Origin {
    span: Span,
    /// Whether the constraint came with a function that is used at `span`,
    /// rather than from a method call there.
    instantiated: bool,
}

impl Constraint {
    fn map_types(&self, mut f: impl FnMut(&Type) -> Type) -> Self {
        Self {
            class_name: self.class_name.clone(),
            arguments: self.arguments.iter().map(&mut f).collect(),
            equalities: self
                .equalities
                .iter()
                .map(|(n, t)| (n.clone(), f(t)))
                .collect(),
            origin: self.origin.clone(),
        }
    }
    fn types(&self) -> impl Iterator<Item = &Type> {
        self.arguments
            .iter()
            .chain(self.equalities.iter().map(|(_, t)| t))
    }
    fn of_class(class_name: &str, arguments: Vec<Type>) -> Self {
        Self {
            class_name: class_name.to_string(),
            arguments,
            equalities: Vec::new(),
            origin: None,
        }
    }

    /// What stands in for a constraint that has been dealt with.
    fn settled() -> Self {
        Self::of_class("", Vec::new())
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
struct InstanceInfo {
    primitive: bool,
    operator: Option<klassic_syntax::OperatorOrigin>,
    parameters: Vec<String>,
    associated_types: Vec<(String, Type)>,
    provided: Constraint,
    requirements: Vec<Constraint>,
    private_to: Option<(String, Span)>,
}

impl InstanceInfo {
    fn visible_at(&self, span: Span) -> bool {
        self.private_to
            .as_ref()
            .is_none_or(|(_, owner)| owner.start <= span.start && span.end <= owner.end)
    }
}

#[derive(Clone, Debug)]
struct ProofSignature {
    params: Vec<String>,
    proposition: Expr,
}

#[derive(Default)]
struct TypeChecker {
    imported: HashMap<(String, Span), checked_unit::Definition>,
    instance_members: HashMap<Span, StoredType>,
    derived_scopes: Vec<(Span, Span)>,
    evidence_owners: HashMap<String, String>,
    declared_at: HashMap<Span, Rc<Binding>>,
    private_methods: private_methods::PrivateMethods,
    scopes: Vec<Scope>,
    /// The variables that the program itself declares, wherever that is.
    own_variables: HashSet<String>,
    proof_scopes: Vec<HashMap<String, ProofSignature>>,
    record_schemas: HashMap<String, RecordSchema>,
    enum_schemas: EnumSchemas,
    /// Tentative (params, return) types from block-level def
    /// predeclaration, consumed by the DefDecl inference so forward
    /// calls and the eventual definition share one set of variables.
    predeclared_defs: HashMap<String, (Vec<Type>, Type)>,
    /// The bindings of functions that can be used by their written signature
    /// before their body has been checked, and whether one was: then the body
    /// must not ask for more.
    trusted_signatures: HashMap<u32, bool>,
    typeclasses: HashMap<String, TypeClassInfo>,
    /// The methods of type classes that have the name of a builtin, which a
    /// call can mean as well.
    overloaded_methods: HashMap<String, Rc<Binding>>,
    /// What the `where` clauses of the functions around promise.
    promised: Vec<Constraint>,
    /// The type variables written in the signatures around this place, `'a` in
    /// `def f(x: 'a)`. An annotation in the body means the same ones.
    signature_variables: HashMap<String, Type>,
    /// The numbers of the bindings that are methods of type classes.
    projection_site: std::cell::Cell<Option<Span>>,
    projections: RefCell<Vec<(String, Vec<Type>)>>,
    projection_cycle: Cell<bool>,
    class_methods: HashSet<u32>,
    instances: Vec<InstanceInfo>,
    instance_sites: HashMap<usize, Span>,
    current_module: Option<String>,
    next_var: u32,
    next_binding: u32,
    /// Which names are known not to hold `null` here.
    flow: nullable::Flow,
    /// Bindings assigned while checking each enclosing match guard.
    guard_writes: Vec<HashSet<u32>>,
    /// The names that functions in the innermost block assign.
    assigned_by_functions: HashSet<String>,
    substitutions: Substitutions,
    /// The declared record that a type with an open row turned out to be, by
    /// the variable at the end of the row.
    records_behind_rows: HashMap<u32, Type>,
    /// Constraints inferred from arithmetic operators on still-unresolved
    /// type variables (built-in `Num` / `Plus` classes). They are drained
    /// into a `def`'s generalized signature, or defaulted to `Int` for
    /// vars that never become generalizable.
    inferred_constraints: Vec<Constraint>,
    /// How many arguments the field access inferred next is called with.
    called_with: Option<usize>,
    /// How many scopes are around the declarations of the program.
    top_level_scopes: usize,
    inferred_locals: Option<Vec<(String, Span, Type)>>,
    /// When set, every reference to a bound name records its instantiated
    /// type here (with the top-level `def` it appears in), for
    /// `CheckedProgram::uses`.
    function_uses: Option<Vec<RecordedUse>>,
    /// The same for every extension method selected from a receiver; the
    /// receiver is the first parameter of the recorded type.
    method_uses: Vec<RecordedUse>,
    /// The kind of value whose member is taken at each place, as in the key of
    /// an extension method. `None` where it is open or differs.
    receivers: HashMap<Span, Option<String>>,
    /// When set, every unannotated `val` and `mutable` records its type
    /// here, for `CheckedProgram::variable_types`.
    variable_types: Option<Vec<RecordedUse>>,
    /// The top-level `def` whose body is being inferred, if any.
    current_top_level_def: Option<String>,
    /// What can be left with `break`, `continue` or `return` around the
    /// expression being inferred, with the type of the value it takes.
    exits: Vec<(ExitKind, Type)>,
    /// What the `def` whose body comes next returns.
    return_type: Option<Type>,
    in_extension: bool,
    /// The methods, by the type they are declared for and their name, whose
    /// extension has not been checked yet. What is called on something of
    /// unknown type is none of them.
    announced: HashSet<(String, String)>,
    /// Whether that method leaves a type open, so that what it uses is only
    /// known where it is used itself.
    uses_left_out: bool,
    // Body facts were restored. Run the declaration checks and install its
    // methods again without inferring those bodies a second time.
    restored_methods: bool,
    // Signatures inferred with the saved bodies, in declaration order.
    restored_extension: Vec<StoredType>,
    /// Whether a top-level expression had a mistake: see `forget_failed`.
    has_failed: bool,
    /// The methods for operators that some type of the program has.
    own_operators: HashSet<&'static str>,
    /// Those that a function uses where only its callers know the type.
    reached_operators: HashSet<String>,
    operator_sites: Vec<(Span, String)>,
    imported_open: HashSet<String>,
    /// What `arrange_method_calls` looks for, when it runs.
    method_calls: Option<method_calls::MethodCalls>,
    /// Whether a method has a type that something else decides.
    has_open_method: bool,
    /// What an earlier check found out about functions that are still the same.
    earlier: Option<Box<again::Earlier>>,
    installing_builtins: bool,
    /// What `program_notes` looks for, when it runs.
    notes: Option<notes::Notes>,
    /// What the numeric lowering needs to know about each expression.
    numeric: numeric::NodeInfo,
    /// The types that values are made for, by the expressions that make them.
    wanted: HashMap<usize, Type>,
    /// The types that the branches of an `if` or a `match` should be of.
    wanted_branches: HashMap<usize, Type>,
}

/// One reference to a function-typed name, at its instantiated type.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct RecordedUse {
    enclosing_def: Option<String>,
    name: String,
    span: Span,
    ty: Type,
    /// Whether the name's own type has quantified variables.
    generic: bool,
    /// Whether the name carries type class constraints. Such a use is
    /// reported only at a sized numeric type; the backends expand the others.
    constrained: bool,
    /// Whether it calls methods of a value whose type each use decides.
    open_methods: bool,
    /// Whether the name stands for a parameter or a variable of a function.
    local: bool,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug)]
struct StoredType {
    ty: Type,
    generalized_vars: Vec<GenericVar>,
    constraints: Vec<Constraint>,
}

type ModuleTypeExports = HashMap<String, StoredType>;

thread_local! {
    static USER_MODULE_TYPES: RefCell<HashMap<String, ModuleTypeExports>> = RefCell::new(HashMap::default());
    static USER_RECORD_SCHEMAS: RefCell<HashMap<String, RecordSchema>> = RefCell::new(HashMap::default());
    static USER_ENUM_SCHEMAS: RefCell<HashMap<String, EnumSchema>> = RefCell::new(HashMap::default());
    static USER_BINDING_TYPES: RefCell<HashMap<String, StoredType>> = RefCell::new(HashMap::default());
    static USER_TYPECLASS_INFOS: RefCell<HashMap<String, TypeClassInfo>> = RefCell::new(HashMap::default());
    static USER_INSTANCE_INFOS: RefCell<Vec<InstanceInfo>> = const { RefCell::new(Vec::new()) };
    /// User-defined extension methods, keyed by
    /// `(normalised-receiver-type, method-name)`. The stored function
    /// type still carries `this` as its first parameter; the FieldAccess
    /// inference path drops that prefix before returning the type to
    /// the caller.
    static USER_EXTENSION_METHODS: RefCell<ExtensionMethods> = RefCell::new(HashMap::default());
    /// Backing counter for `next_enum_declaration_order`. Deliberately
    /// never reset by `clear_user_enum_schemas` (or anything else): it
    /// only needs to keep growing so that any two `EnumSchema`s ever
    /// alive at once compare in the order they were declared, even
    /// across the `USER_ENUM_SCHEMAS` export/import round trip that
    /// happens between successive top-level typechecks (REPL
    /// statements, module compilation units, etc.) in the same
    /// process/thread.
    static ENUM_DECLARATION_ORDER: Cell<u64> = const { Cell::new(0) };
}

/// How many errors one run reports at most.
const MAX_REPORTED_ERRORS: usize = 20;

/// Hand out a fresh, process-thread-monotonic sequence number for an
/// enum declaration, used to break ties deterministically when a
/// constructor name (e.g. `None`) is shared by more than one visible
/// enum. See the `declared_at` field of `EnumSchema`.
fn next_enum_declaration_order() -> u64 {
    ENUM_DECLARATION_ORDER.with(|counter| {
        let order = counter.get();
        counter.set(order + 1);
        order
    })
}

pub fn normalise_receiver_annotation(annotation: &TypeAnnotation) -> String {
    let trimmed = annotation.text.trim();
    let stripped = trimmed.strip_prefix('#').unwrap_or(trimmed);
    stripped
        .split(|ch: char| ch == '<' || ch.is_whitespace())
        .next()
        .map(|name| match numeric::type_named(name) {
            // `extension (this: Int64)` and `extension (this: Long)` are one.
            Some(ty) => numeric::type_name(&ty).unwrap_or(name),
            None => name,
        })
        .unwrap_or("")
        .to_string()
}

fn dispatch_key_for_type(ty: &Type) -> Option<String> {
    Some(match ty {
        ty if ty.is_numeric() => numeric::type_name(ty)?.to_string(),
        Type::Bool => "Boolean".to_string(),
        Type::String => "String".to_string(),
        Type::Unit => "Unit".to_string(),
        Type::Null => "Null".to_string(),
        Type::List(_) => "List".to_string(),
        Type::Map(_, _) => "Map".to_string(),
        Type::Set(_) => "Set".to_string(),
        Type::Record(name, _) | Type::Enum(name, _) | Type::Named(name) => name.clone(),
        Type::Applied(inner, _) => dispatch_key_for_type(inner)?,
        _ => return None,
    })
}

/// A type apart: `List` and `Int` for `List<Int>`. That is how the type
/// constructor a higher-kinded class is about meets the types it makes.
fn constructor_and_arguments(ty: &Type) -> Option<(Type, Vec<Type>)> {
    let named = |name: &str| Type::Named(name.to_string());
    Some(match ty {
        Type::List(inner) => (named("List"), vec![(**inner).clone()]),
        Type::Set(inner) => (named("Set"), vec![(**inner).clone()]),
        Type::Map(key, value) => (named("Map"), vec![(**key).clone(), (**value).clone()]),
        Type::Enum(name, args) if !args.is_empty() => {
            (Type::Enum(name.clone(), Vec::new()), args.clone())
        }
        Type::Record(name, args) if !args.is_empty() => {
            (Type::Record(name.clone(), Vec::new()), args.clone())
        }
        _ => return None,
    })
}

/// The type of mutable arrays, which the prelude declares.
const ARRAY: &str = "Array";

/// The name under which reading `x[i]` is required of a type that is open.
const INDEX: &str = "[]";

/// The name that `open_methods` has for walking a value with `foreach`.
const FOREACH: &str = "foreach(";

/// (receiver type constructor, method name) -> the method per receiver
/// annotation it was declared for, in declaration order.
type ExtensionMethods = HashMap<(String, String), Vec<(String, StoredType)>>;

/// A message that a type has no such member lists those it has, up to so many.
const MAX_LISTED_MEMBERS: usize = 16;

/// `ty` is what was called with `given` arguments.
fn wrong_arity(span: Span, noun: &str, ty: &Type, given: usize) -> Diagnostic {
    let arity = match ty {
        Type::Function(params, _) => params.len(),
        _ => 0,
    };
    let arguments = if arity == 1 { "argument" } else { "arguments" };
    // Methods of the library are declared where the reader does not see them.
    let named = noun.starts_with("method") || noun.starts_with('`');
    let shown = if named && arity > 0 {
        format!("{}{}", signatures::TYPE_OF_CALLED, display_type(ty))
    } else {
        String::new()
    };
    type_error(
        span,
        format!("{noun} expects {arity} {arguments} but got {given}{shown}"),
    )
}

fn wrong_field_count(name: &str, schema: &RecordSchema, given: usize, span: Span) -> Diagnostic {
    let count = schema.fields.len();
    let fields = if count == 1 { "field" } else { "fields" };
    type_error(
        span,
        format!("record `{name}` expects {count} {fields} but got {given}"),
    )
}

fn register_user_extension_method(
    receiver: &TypeAnnotation,
    method_name: String,
    stored: StoredType,
) {
    let key = (normalise_receiver_annotation(receiver), method_name);
    let receiver = receiver.text.trim();
    USER_EXTENSION_METHODS.with(|registry| {
        let mut registry = registry.borrow_mut();
        let declared = registry.entry(key).or_default();
        match declared.iter_mut().find(|(known, _)| known == receiver) {
            Some((_, known)) => *known = stored,
            None => declared.push((receiver.to_string(), stored)),
        }
    });
}

/// The method declared for exactly this receiver type, or else the one
/// declared last.
fn resolve_user_extension_method_type(receiver: &Type, method: &str) -> Option<StoredType> {
    resolve_with_pending_method(receiver, method, None)
}

// Validate references between methods of one cached extension as they
// would resolve after registration. Never publish a speculative binding.
fn resolve_with_pending_method(
    receiver: &Type,
    method: &str,
    pending: Option<(&str, StoredType)>,
) -> Option<StoredType> {
    let key = (dispatch_key_for_type(receiver)?, method.to_string());
    let receiver = concrete_annotation(receiver);
    USER_EXTENSION_METHODS.with(|registry| {
        let registry = registry.borrow();
        let mut overlay;
        let declared = if let Some((written, binding)) = pending {
            overlay = registry.get(&key).cloned().unwrap_or_default();
            match overlay.iter_mut().find(|(known, _)| known == written) {
                Some((_, known)) => *known = binding,
                None => overlay.push((written.to_owned(), binding)),
            }
            &overlay
        } else {
            registry.get(&key)?
        };
        declared
            .iter()
            .find(|(known, _)| Some(known) == receiver.as_ref())
            .or_else(|| declared.last())
            .map(|(_, stored)| stored.clone())
    })
}

/// The name of the type that an extension is about: `List` for `List<Int>`.
pub fn receiver_type_name(receiver: &TypeAnnotation) -> String {
    normalise_receiver_annotation(receiver)
}

/// Whether the compiler itself knows how to show the type named `receiver`,
/// so that a program cannot declare a `toString` for it.
pub fn is_basic_type(receiver: &str) -> bool {
    matches!(
        receiver,
        "String" | "List" | "Set" | "Map" | "Boolean" | "Unit" | ARRAY
    ) || numeric::type_named(receiver).is_some()
}

/// Whether values of the type named `receiver` have a method `method` without
/// any extension.
pub fn has_builtin_method(receiver: &str, method: &str) -> bool {
    let mut checker = TypeChecker::default();
    let mut part = || Box::new(checker.fresh_var());
    let ty = match receiver {
        "String" => Type::String,
        "List" => Type::List(part()),
        "Set" => Type::Set(part()),
        "Map" => Type::Map(part(), part()),
        "Boolean" => Type::Bool,
        "Unit" => Type::Unit,
        name => numeric::type_named(name).unwrap_or(Type::Enum(name.to_owned(), Vec::new())),
    };
    checker.builtin_value_method_type(&ty, method).is_some()
}

/// The names of the extension methods declared for the kind of `receiver`.
fn extension_methods_of(receiver: &Type) -> Vec<String> {
    let Some(key) = dispatch_key_for_type(receiver) else {
        return Vec::new();
    };
    USER_EXTENSION_METHODS.with(|registry| {
        let registry = registry.borrow();
        let own = registry.keys().filter(|(owner, _)| *owner == key);
        own.map(|(_, method)| method.clone()).collect()
    })
}

pub fn clear_user_extension_methods() {
    USER_EXTENSION_METHODS.with(|registry| registry.borrow_mut().clear());
}

/// The names a program can use without declaring them.
pub fn builtin_names() -> HashSet<String> {
    let _scope = isolated::UserTypesGuard::enter();
    let mut checker = TypeChecker::default();
    checker.push_scope();
    checker.install_builtins();
    checker
        .scopes
        .into_iter()
        .flat_map(|scope| scope.bindings)
        .filter(|(_, binding)| binding.builtin)
        .map(|(name, _)| name)
        .collect()
}

mod again;
mod builtin_docs;
mod checked_unit;
mod module_types;
pub use checked_unit::{CheckedUnit, LoweringInputs};
mod units;
pub use builtin_docs::{BuiltinDoc, builtin_doc, builtin_method_doc};
pub use module_types::ModuleTypes;
mod check_order;
mod checked;
pub use checked::PublicTypes;
pub use checked::{CheckedProgram, ResolvedDispatch};
mod enum_schemas;
mod growing_types;
mod habits;
use enum_schemas::EnumSchemas;
mod instances;
mod isolated;
mod method_calls;
mod notes;
mod nullable;
mod private_methods;
mod resources;
mod stdlib_exports;
use nullable::{mismatch, nullable, without_null};
mod open_methods;
mod operators;
mod signatures;
pub use instances::WrittenInstances;
pub use method_calls::{arrange_calls_up_to_error, arrange_method_calls};
pub use notes::{Member, ProgramNotes, Receiver, TypeNote, program_notes};
pub use numeric::usual_type_name;
pub use numeric::{is_builtin_type, read_tuple_part};
pub use stdlib_exports::stdlib_function_names;
/// Check one standalone translation unit with only builtins, restoring the
/// caller's REPL/module registries on success, error or unwind.
pub fn typecheck_program_isolated(expr: &Expr) -> Result<(), Diagnostic> {
    let _scope = isolated::UserTypesGuard::enter();
    typecheck_program(expr)
}

/// The concrete type a function-typed name has at one reference.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct FunctionUse {
    /// Lexical owner of private instance evidence passed to this copy.
    pub evidence_owner: Option<String>,
    /// The top-level `def` whose body contains the reference, if any.
    pub enclosing_def: Option<String>,
    pub name: String,
    pub span: Span,
    /// Parameter and result types, spelled as type annotations.
    pub params: Vec<String>,
    pub result: String,
    /// `result` is a default for a type that no parameter mentions either, so
    /// it says nothing about the value: a higher-kinded instance's method can
    /// have such a result, whose type only its body tells.
    pub result_unknown: bool,
    /// The name is generic and is used here at a numeric type other than
    /// `Int` and `Double`. The backends expand a generic body for the
    /// operand kinds they can see, which are only those two.
    pub generic_at_sized_type: bool,
    /// Whether its type carries type class constraints.
    pub constrained: bool,
    /// Whether it calls methods of a value whose type each use decides.
    pub open_methods: bool,
    /// Whether the name stands for a parameter or a variable of a function,
    /// which can have the name of a top-level `def`.
    pub local: bool,
}

/// Every use of a function or extension method at concrete types.
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ProgramUses {
    pub functions: Vec<FunctionUse>,
    /// The span is that of the `receiver.method` access, and the receiver's
    /// type is the first parameter.
    pub methods: Vec<FunctionUse>,
}

/// The type of one `val` or `mutable` declared without an annotation.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct VariableType {
    /// The top-level `def` whose body contains the declaration, if any.
    pub enclosing_def: Option<String>,
    pub name: String,
    pub span: Span,
    pub mutable: bool,
    /// Spelled as a type annotation.
    pub annotation: String,
}

/// `ty` spelled as a type annotation, when it has no type variables and
/// only uses forms an annotation can name back exactly.
fn concrete_annotation(ty: &Type) -> Option<String> {
    let list = |items: &[Type]| {
        items
            .iter()
            .map(concrete_annotation)
            .collect::<Option<Vec<_>>>()
            .map(|items| items.join(", "))
    };
    Some(match ty {
        numeric_type!() => numeric::type_name(ty).unwrap_or_default().to_string(),
        Type::Bool => "Boolean".to_string(),
        Type::String => "String".to_string(),
        Type::Unit => "Unit".to_string(),
        Type::List(inner) => format!("List<{}>", concrete_annotation(inner)?),
        Type::Set(inner) => format!("Set<{}>", concrete_annotation(inner)?),
        Type::Nullable(inner) if matches!(**inner, Type::Function(..)) => {
            format!("({})?", concrete_annotation(inner)?)
        }
        Type::Nullable(inner) => format!("{}?", concrete_annotation(inner)?),
        Type::Map(key, value) => format!(
            "Map<{}, {}>",
            concrete_annotation(key)?,
            concrete_annotation(value)?
        ),
        Type::Function(params, result) => {
            format!("({}) => {}", list(params)?, concrete_annotation(result)?)
        }
        Type::Enum(name, args) | Type::Record(name, args) if args.is_empty() => name.clone(),
        Type::Enum(name, args) | Type::Record(name, args) => format!("{name}<{}>", list(args)?),
        Type::StructuralRecord(row) => format!("{{ {} }}", concrete_row_annotation(row)?),
        _ => return None,
    })
}

/// The fields of a record type whose fields are all known.
fn concrete_row_annotation(row: &Type) -> Option<String> {
    let mut fields = Vec::new();
    let mut current = row;
    while let Type::RowExtend(name, ty, rest) = current {
        fields.push(format!("{name}: {}", concrete_annotation(ty)?));
        current = rest;
    }
    matches!(current, Type::RowEmpty).then(|| fields.join("; "))
}

/// Like `typecheck_program_isolated`, but returns the displayed type of the
/// program's final expression (the REPL prints `value: Type`).
pub fn typecheck_program_isolated_typed(expr: &Expr) -> Result<String, Diagnostic> {
    let _scope = isolated::UserTypesGuard::enter();
    typecheck_program_with_bindings_typed(expr, std::iter::empty::<(String, KnownType)>())
}

/// Do `work` without what earlier programs declared, and leave nothing behind:
/// one process compiles many programs (`klassic check`, the language server).
pub fn as_new_program<T>(work: impl FnOnce() -> T) -> T {
    let _scope = isolated::UserTypesGuard::enter();
    work()
}

/// Check an ordered static module bundle with one temporary registry. Module
/// exports are visible to later units; the caller's session is restored even
/// when a later unit fails or checking unwinds.
pub fn typecheck_programs_isolated(exprs: &[&Expr]) -> Result<(), (usize, Diagnostic)> {
    let _scope = isolated::UserTypesGuard::enter();
    for (index, expr) in exprs.iter().enumerate() {
        typecheck_program(expr).map_err(|error| (index, error))?;
    }
    Ok(())
}

/// Check a module bundle and report concrete local types after all
/// constraints in each translation unit have settled.
pub fn typecheck_programs_with_local_types_isolated(
    exprs: &[&Expr],
) -> Result<Vec<Vec<InferredLocal>>, (usize, Diagnostic)> {
    let _scope = isolated::UserTypesGuard::enter();
    exprs
        .iter()
        .enumerate()
        .map(|(index, expr)| {
            let mut locals = Vec::new();
            check_program(
                expr,
                std::iter::empty::<(String, KnownType)>(),
                Some(&mut locals),
                None,
                &[],
            )
            .map_err(|error| (index, error))?;
            Ok(locals)
        })
        .collect()
}

pub fn typecheck_program(expr: &Expr) -> Result<(), Diagnostic> {
    typecheck_program_with_bindings(expr, std::iter::empty::<(String, KnownType)>())
}

pub fn typecheck_program_with_bindings<I, S>(expr: &Expr, bindings: I) -> Result<(), Diagnostic>
where
    I: IntoIterator<Item = (S, KnownType)>,
    S: Into<String>,
{
    typecheck_program_with_bindings_typed(expr, bindings).map(|_| ())
}

/// Like `typecheck_program_with_bindings`, but returns the displayed
/// type of the program's final expression — the REPL prints it after
/// each evaluated value.
pub fn typecheck_program_with_bindings_typed<I, S>(
    expr: &Expr,
    bindings: I,
) -> Result<String, Diagnostic>
where
    I: IntoIterator<Item = (S, KnownType)>,
    S: Into<String>,
{
    check_program(expr, bindings, None, None, &[])
}

fn validate_enum_name(expr: &Expr) -> Result<(), Diagnostic> {
    if let Expr::EnumDeclaration { name, span, .. } = expr {
        // Reject names that shadow builtin collection types.
        // Those names are hard-wired in several type-annotation
        // parsers and in substitute_generics, so a user-defined
        // enum with the same name produces an irreconcilable
        // Type::List / Type::Enum("List", ...) mismatch that
        // appears as a confusing unification error rather than a
        // clear declaration error.
        const BUILTIN_COLLECTION_NAMES: &[&str] = &["List", "Set", "Map", ARRAY];
        let is_prelude_array = matches!(expr, Expr::EnumDeclaration { variants, .. }
                    if variants.iter().any(|variant| variant.name == "__Array"));
        if BUILTIN_COLLECTION_NAMES.contains(&name.as_str()) && !is_prelude_array {
            return Err(type_error(
                *span,
                format!(
                    "enum name `{name}` conflicts with the built-in `{name}` \
                             collection type; choose a different name (e.g., `Linked{name}`)"
                ),
            ));
        }
    }
    Ok(())
}

fn check_program<I, S>(
    expr: &Expr,
    bindings: I,
    inferred: Option<&mut Vec<InferredLocal>>,
    exported: Option<&mut ModuleTypes>,
    dependencies: &[&ModuleTypes],
) -> Result<String, Diagnostic>
where
    I: IntoIterator<Item = (S, KnownType)>,
    S: Into<String>,
{
    let mut checker = TypeChecker {
        inferred_locals: inferred.as_ref().map(|_| Vec::new()),
        ..TypeChecker::default()
    };
    checker.push_scope();
    checker.install_builtins();
    checker.record_schemas.extend(resolve_user_record_schemas());
    checker.enum_schemas.extend(resolve_user_enum_schemas());
    checker.typeclasses.extend(resolve_user_typeclass_infos());
    checker.instances.extend(resolve_user_instance_types());
    let declared = checker.record_schemas.keys();
    numeric::reject_unknown_types(
        expr,
        declared
            .chain(checker.enum_schemas.keys())
            .chain(checker.typeclasses.keys()),
    )?;
    for (name, stored) in resolve_user_binding_types() {
        let adopted = checker.adopt_stored_type(&stored);
        checker.declare(
            name,
            false,
            adopted.ty,
            adopted.generalized_vars,
            adopted.constraints,
        );
    }
    checker.adopt_class_methods();
    for (binding, ty) in bindings {
        let binding = binding.into();
        if checker.lookup(&binding).is_none() {
            checker.declare(binding, false, from_known_type(ty), Vec::new(), Vec::new());
        }
    }
    let result = private_methods::in_file(expr, || checker.infer_program(expr))
        .map(|ty| display_type(&checker.resolve(&ty)));
    if result.is_ok() {
        if let Some(inferred) = inferred {
            for (name, span, ty) in checker.inferred_locals.take().unwrap() {
                let ty = match checker.resolve(&ty) {
                    Type::Int8 => KnownType::Int8,
                    Type::Int16 => KnownType::Int16,
                    Type::Int => KnownType::Int,
                    Type::Int64 => KnownType::Int64,
                    Type::UInt8 => KnownType::UInt8,
                    Type::UInt16 => KnownType::UInt16,
                    Type::UInt32 => KnownType::UInt32,
                    Type::UInt64 => KnownType::UInt64,
                    Type::Float32 => KnownType::Float32,
                    Type::Double => KnownType::Double,
                    Type::Bool => KnownType::Bool,
                    Type::String => KnownType::String,
                    Type::Enum(name, args) if args.is_empty() => KnownType::Named(name),
                    _ => continue,
                };
                inferred.push(InferredLocal { name, span, ty });
            }
        }

        let contracts =
            resources::check_standalone(&checker, expr, dependencies, exported.is_some())?;
        if let Some(exported) = exported {
            *exported = ModuleTypes::capture(&checker, expr)?;
            exported.resources = contracts;
            return result;
        }
        let private = match expr {
            Expr::Block { expressions, .. } => expressions.first(),
            single => Some(single),
        }
        .and_then(|first| match first {
            Expr::ModuleHeader { private, .. } => Some(private.as_slice()),
            _ => None,
        })
        .unwrap_or_default();
        let mut records = checker.user_record_schemas();
        let mut enums = checker.user_enum_schemas();
        let mut classes = checker.user_typeclass_infos();
        for name in private {
            records.remove(name);
            enums.remove(name);
            classes.remove(name);
        }
        export_user_record_schemas(records);
        export_user_enum_schemas(enums);
        export_user_typeclass_infos(classes);
        export_user_instance_types(checker.user_instance_types());
        // Module-scoped translation units export their root bindings
        // under the module's name only — leaking them into
        // USER_BINDING_TYPES would let user code reference module
        // members without an explicit `import`, which contradicts
        // module semantics and previously masked builtin names like
        // `isEmpty` for List.
        if let Some(module) = &checker.current_module {
            let mut exports = checker.root_exports();
            for name in private {
                exports.remove(name);
            }
            export_current_module_types(module, exports);
        } else {
            export_user_binding_types(checker.root_exports());
        }
    }
    result
}

pub fn typecheck_program_with_dynamic_bindings<I, S>(
    expr: &Expr,
    bindings: I,
) -> Result<(), Diagnostic>
where
    I: IntoIterator<Item = S>,
    S: Into<String>,
{
    typecheck_program_with_bindings(
        expr,
        bindings.into_iter().map(|name| (name, KnownType::Dynamic)),
    )
}

pub fn clear_user_module_types() {
    USER_MODULE_TYPES.with(|modules| modules.borrow_mut().clear());
}

pub fn clear_user_record_schemas() {
    USER_RECORD_SCHEMAS.with(|schemas| schemas.borrow_mut().clear());
}

pub fn clear_user_enum_schemas() {
    USER_ENUM_SCHEMAS.with(|schemas| schemas.borrow_mut().clear());
}

pub fn clear_user_binding_types() {
    USER_BINDING_TYPES.with(|bindings| bindings.borrow_mut().clear());
}

pub fn clear_user_typeclass_infos() {
    USER_TYPECLASS_INFOS.with(|infos| infos.borrow_mut().clear());
    USER_INSTANCE_INFOS.with(|instances| instances.borrow_mut().clear());
}

impl TypeChecker {
    fn push_scope(&mut self) {
        self.scopes.push(Scope::default());
        self.proof_scopes.push(HashMap::default());
    }

    fn pop_scope(&mut self) {
        self.scopes.pop();
        self.proof_scopes.pop();
    }

    fn declare(
        &mut self,
        name: String,
        mutable: bool,
        ty: Type,
        generalized_vars: Vec<GenericVar>,
        constraints: Vec<Constraint>,
    ) {
        self.next_binding += 1;
        let shared = mutable && self.assigned_by_functions.contains(&name);
        let open = open_vars(&ty, &constraints, &generalized_vars);
        self.scopes
            .last_mut()
            .expect("type checker always has a scope")
            .insert(
                name,
                Binding {
                    mutable,
                    ty,
                    generalized_vars,
                    constraints,
                    builtin: self.installing_builtins,
                    number: self.next_binding,
                    shared,
                    open,
                },
            );
    }

    fn declare_mono(&mut self, name: String, mutable: bool, ty: Type) {
        self.declare(name, mutable, ty, Vec::new(), Vec::new());
    }

    fn declare_poly(&mut self, name: String, mutable: bool, ty: Type) {
        let generalized_vars = free_vars(&ty);
        self.declare(name, mutable, ty, generalized_vars, Vec::new());
    }

    fn declare_stored(&mut self, name: String, mutable: bool, stored: &StoredType) {
        self.declare(
            name,
            mutable,
            stored.ty.clone(),
            stored.generalized_vars.clone(),
            stored.constraints.clone(),
        );
    }

    /// Reassign every `Type::Var` / `Type::RowVar` id inside a stored
    /// type to fresh ids drawn from this checker's `next_var` pool.
    /// Without this step a `StoredType` imported from a previously
    /// typechecked module can collide with an unrelated fresh var
    /// allocated locally — surfacing as bogus "X not compatible with Y"
    /// errors when two modules happen to land on the same id space.
    /// Both generalized and free vars are renumbered, so leakage of
    /// non-generalized free vars (e.g. recursive definitions whose own
    /// placeholder was in scope during generalization) is also neutralised.
    fn adopt_stored_type(&mut self, stored: &StoredType) -> StoredType {
        let mut type_map: HashMap<u32, u32> = HashMap::default();
        let mut row_map: HashMap<u32, u32> = HashMap::default();
        collect_var_ids(&stored.ty, &mut type_map, &mut row_map);
        for v in &stored.generalized_vars {
            match v {
                GenericVar::Type(id) => {
                    type_map.entry(*id).or_insert(0);
                }
                GenericVar::Row(id) => {
                    row_map.entry(*id).or_insert(0);
                }
            }
        }
        for c in &stored.constraints {
            for arg in c.types() {
                collect_var_ids(arg, &mut type_map, &mut row_map);
            }
        }
        for value in type_map.values_mut() {
            *value = self.next_var;
            self.next_var += 1;
        }
        for value in row_map.values_mut() {
            *value = self.next_var;
            self.next_var += 1;
        }
        StoredType {
            ty: rewrite_var_ids(&stored.ty, &type_map, &row_map),
            generalized_vars: stored
                .generalized_vars
                .iter()
                .map(|v| match v {
                    GenericVar::Type(id) => GenericVar::Type(*type_map.get(id).unwrap_or(id)),
                    GenericVar::Row(id) => GenericVar::Row(*row_map.get(id).unwrap_or(id)),
                })
                .collect(),
            constraints: stored
                .constraints
                .iter()
                .map(|c| c.map_types(|t| rewrite_var_ids(t, &type_map, &row_map)))
                .collect(),
        }
    }

    /// Whether a function around the current place declares `name`.
    fn is_local(&self, name: &str) -> bool {
        self.scopes
            .iter()
            .rposition(|scope| scope.contains_key(name))
            .is_some_and(|at| at >= self.top_level_scopes)
    }

    fn lookup(&self, name: &str) -> Option<&Rc<Binding>> {
        self.scopes.iter().rev().find_map(|scope| scope.get(name))
    }

    /// Drop the innermost binding for `name` (used to retire a def
    /// predeclaration before generalizing its final signature).
    fn remove_binding(&mut self, name: &str) {
        for scope in self.scopes.iter_mut().rev() {
            if scope.remove(name).is_some() {
                return;
            }
        }
    }

    fn lookup_proof_signature(&self, name: &str) -> Option<&ProofSignature> {
        self.proof_scopes
            .iter()
            .rev()
            .find_map(|scope| scope.get(name))
    }

    fn root_exports(&self) -> ModuleTypeExports {
        self.scopes
            .first()
            .into_iter()
            .flat_map(|scope| scope.iter())
            .map(|(name, binding)| {
                (
                    name.clone(),
                    StoredType {
                        ty: binding.ty.clone(),
                        generalized_vars: binding.generalized_vars.clone(),
                        constraints: binding.constraints.clone(),
                    },
                )
            })
            .collect()
    }

    fn user_record_schemas(&self) -> HashMap<String, RecordSchema> {
        self.record_schemas
            .iter()
            .map(|(name, schema)| (name.clone(), schema.clone()))
            .collect()
    }

    fn user_enum_schemas(&self) -> HashMap<String, EnumSchema> {
        self.enum_schemas.by_name.clone()
    }

    fn user_typeclass_infos(&self) -> HashMap<String, TypeClassInfo> {
        self.typeclasses.clone()
    }

    fn user_instance_types(&self) -> Vec<InstanceInfo> {
        self.instances
            .iter()
            .filter(|instance| instance.private_to.is_none())
            .cloned()
            .collect()
    }

    fn fresh_var(&mut self) -> Type {
        let id = self.next_var;
        self.next_var += 1;
        Type::Var(id)
    }

    fn fresh_row_var(&mut self) -> Type {
        let id = self.next_var;
        self.next_var += 1;
        Type::RowVar(id)
    }

    /// Walk a `Pattern` against a scrutinee type, declaring any
    /// variable bindings in the current scope and unifying literal
    /// patterns with the scrutinee type. Constructor sub-patterns
    /// are bound with `Type::Dynamic` until we track variant arg
    /// types in a real enum schema (deferred — same fidelity as the
    /// pre-Pattern code which forced all bindings to `Dynamic`).
    fn declare_pattern_bindings(
        &mut self,
        pattern: &klassic_syntax::Pattern,
        scrutinee_type: &Type,
    ) -> Result<(), Diagnostic> {
        let resolved = self.resolve(scrutinee_type);
        let scrutinee_type = match pattern {
            klassic_syntax::Pattern::Variable { .. } => &resolved,
            _ => without_null(&resolved),
        };
        match pattern {
            klassic_syntax::Pattern::Wildcard { .. } => Ok(()),
            // These are in the order of the fields by now.
            klassic_syntax::Pattern::Field { value, .. } => {
                self.declare_pattern_bindings(value, scrutinee_type)
            }
            klassic_syntax::Pattern::LiteralNull { span } => {
                let null = nullable(self.fresh_var());
                self.compare(resolved, null, *span)
            }
            klassic_syntax::Pattern::Variable { name, .. } => {
                self.declare(
                    name.clone(),
                    false,
                    scrutinee_type.clone(),
                    Vec::new(),
                    Vec::new(),
                );
                Ok(())
            }
            klassic_syntax::Pattern::Constructor { name, args, span }
                if name == EMPTY_LIST_PATTERN || name == LIST_PATTERN =>
            {
                let element = self.fresh_var();
                let list = Type::List(Box::new(element.clone()));
                let _ = self.unify(scrutinee_type.clone(), list.clone(), *span)?;
                for (arg, ty) in args.iter().zip([element, list]) {
                    let ty = self.resolve(&ty);
                    self.declare_pattern_bindings(arg, &ty)?;
                }
                Ok(())
            }
            klassic_syntax::Pattern::Constructor { name, args, span }
                if let Some(record) = name.strip_prefix(RECORD_PATTERN) =>
            {
                let Some(schema) = self.record_schemas.get(record).cloned() else {
                    return Err(self.unknown_record(record, *span));
                };
                if args.len() != schema.fields.len() {
                    return Err(wrong_field_count(record, &schema, args.len(), *span));
                }
                let given: Vec<Type> = schema
                    .type_params
                    .iter()
                    .map(|_| self.fresh_var())
                    .collect();
                let whole = Type::Record(record.to_string(), given.clone());
                let _ = self.unify(scrutinee_type.clone(), whole, *span)?;
                let substitutions = schema.type_params.into_iter().zip(given).collect();
                for (arg, (_, field)) in args.iter().zip(&schema.fields) {
                    let ty = self.resolve(&substitute_generics(field, &substitutions));
                    self.declare_pattern_bindings(arg, &ty)?;
                }
                Ok(())
            }
            klassic_syntax::Pattern::Constructor { name, args, span } => {
                // A known variant pins the scrutinee to its enum (with
                // fresh type arguments) and types each sub-pattern at
                // the instantiated field type; unknown constructors
                // keep the legacy Dynamic bindings.
                //
                // Resolve the constructor against the scrutinee's own enum
                // first when it has a variant of this name. A user enum may
                // reuse a prelude constructor name (`Ok`/`Err`/`Some`/`None`),
                // and a blind `enum_variant_schema` lookup returns whichever
                // enum the schema map happens to iterate first — a
                // per-process-random order that made the same `case Ok(...)`
                // on a user `Outcome` compile or fail nondeterministically.
                let scrutinee_enum = match self.resolve(scrutinee_type) {
                    Type::Enum(enum_name, _) => Some(enum_name),
                    _ => None,
                };
                let resolved_schema = scrutinee_enum
                    .as_deref()
                    .and_then(|enum_name| self.enum_variant_schema_in(enum_name, name))
                    .or_else(|| self.enum_variant_schema(name));
                let Some((enum_name, type_params, field_types)) = resolved_schema else {
                    // An unknown constructor matched against a concrete enum
                    // scrutinee is a mistake (e.g. a typo). Only fall back to
                    // Dynamic bindings when the scrutinee's enum isn't known.
                    if let Type::Enum(scrutinee_enum, _) = self.resolve(scrutinee_type) {
                        return Err(type_error(
                            *span,
                            format!("`{name}` is not a constructor of `{scrutinee_enum}`"),
                        ));
                    }
                    if self.record_schemas.contains_key(name) {
                        return Err(type_error(
                            *span,
                            format!(
                                "`{name}` is a record, whose pattern is `{name} {{ field; ... }}`"
                            ),
                        ));
                    }
                    for arg in args {
                        self.declare_pattern_bindings(arg, &Type::Dynamic)?;
                    }
                    return Ok(());
                };
                if args.len() != field_types.len() {
                    return Err(type_error(
                        *span,
                        format!(
                            "variant `{name}` expects {} {} but got {}",
                            field_types.len(),
                            if field_types.len() == 1 {
                                "field"
                            } else {
                                "fields"
                            },
                            args.len()
                        ),
                    ));
                }
                let substitutions: HashMap<String, Type> = type_params
                    .iter()
                    .map(|param| (param.clone(), self.fresh_var()))
                    .collect();
                let instantiated = Type::Enum(
                    enum_name,
                    type_params
                        .iter()
                        .map(|param| substitutions[param].clone())
                        .collect(),
                );
                let _ = self.unify(scrutinee_type.clone(), instantiated, *span)?;
                for (arg, field) in args.iter().zip(field_types.iter()) {
                    let field_type = substitute_generics(field, &substitutions);
                    let field_type = self.resolve(&field_type);
                    self.declare_pattern_bindings(arg, &field_type)?;
                }
                Ok(())
            }
            klassic_syntax::Pattern::LiteralInt { value, span } => {
                self.check_integer_pattern(scrutinee_type, *value, *span)
            }
            klassic_syntax::Pattern::LiteralString { span, .. } => {
                let _ = self.unify(scrutinee_type.clone(), Type::String, *span)?;
                Ok(())
            }
            klassic_syntax::Pattern::LiteralBool { span, .. } => {
                let _ = self.unify(scrutinee_type.clone(), Type::Bool, *span)?;
                Ok(())
            }
        }
    }

    /// The same for a type that is not needed any more. Most of them are known
    /// in full and stay as they are.
    fn resolved(&self, ty: Type) -> Type {
        if is_settled(&ty) {
            ty
        } else {
            self.resolve(&ty)
        }
    }

    fn resolve(&self, ty: &Type) -> Type {
        match ty {
            Type::Var(id) => match self.substitutions.get(&GenericVar::Type(*id)) {
                Some(next) => self.resolve(next),
                None => Type::Var(*id),
            },
            Type::RowVar(id) => match self.substitutions.get(&GenericVar::Row(*id)) {
                Some(next) => self.resolve(next),
                None => Type::RowVar(*id),
            },
            Type::List(inner) => Type::List(Box::new(self.resolve(inner))),
            Type::Map(key, value) => {
                Type::Map(Box::new(self.resolve(key)), Box::new(self.resolve(value)))
            }
            Type::Set(inner) => Type::Set(Box::new(self.resolve(inner))),
            Type::Nullable(inner) => nullable(self.resolve(inner)),
            Type::Function(params, result) => Type::Function(
                params.iter().map(|param| self.resolve(param)).collect(),
                Box::new(self.resolve(result)),
            ),
            Type::Applied(head, args) => {
                let head = self.resolve(head);
                let args: Vec<Type> = args.iter().map(|arg| self.resolve(arg)).collect();
                if let Type::Named(name) = &head
                    && let Some((class, member)) = name.split_once('.')
                    && let Some(value) = self.promised_projection(class, &args, member)
                {
                    let key = (name.clone(), args.clone());
                    if self.projections.borrow().contains(&key)
                        || self.projections.borrow().len() >= 64
                    {
                        self.projection_cycle.set(true);
                        return Type::Dynamic;
                    }
                    self.projections.borrow_mut().push(key);
                    let result = self.resolve(value);
                    self.projections.borrow_mut().pop();
                    return result;
                }
                if let Type::Named(name) = &head
                    && let Some((class, member)) = name.split_once('.')
                    && args.iter().all(|arg| free_vars(arg).is_empty())
                {
                    let bound = Constraint::of_class(class, args.clone());
                    if let Some((head, instance)) = self.selected_instance(
                        &bound,
                        self.projection_site.get().unwrap_or(Span::new(0, 0)),
                    ) && let Some((_, ty)) = instance
                        .associated_types
                        .iter()
                        .find(|(key, _)| key == member)
                        && let Some(mapping) = match_types(&head, &args)
                    {
                        let key = (name.clone(), args.clone());
                        if self.projections.borrow().len() >= 64
                            || self.projections.borrow().contains(&key)
                        {
                            self.projection_cycle.set(true);
                            return Type::Dynamic;
                        }
                        self.projections.borrow_mut().push(key);
                        let result = self.resolve(&replace_generic_vars(ty, &mapping));
                        self.projections.borrow_mut().pop();
                        return result;
                    }
                }
                // Annotations parse enum names as `Named` / applied
                // `Named`; normalize to the nominal enum type here so
                // every consumer sees one representation. The head may
                // already have normalized to a bare (zero-argument)
                // enum on its own resolve — adopt the application's
                // arguments in that case.
                match &head {
                    Type::Named(name) if self.enum_schemas.contains_key(name) => {
                        return Type::Enum(name.clone(), args);
                    }
                    Type::Enum(name, head_args) if head_args.is_empty() => {
                        return Type::Enum(name.clone(), args);
                    }
                    Type::Named(name) if self.record_schemas.contains_key(name) => {
                        return Type::Record(name.clone(), args);
                    }
                    Type::Record(name, head_args) if head_args.is_empty() => {
                        return Type::Record(name.clone(), args);
                    }
                    _ => {}
                }
                match (&head, args.as_slice()) {
                    (Type::Named(name), [inner]) if name == "List" => {
                        Type::List(Box::new(inner.clone()))
                    }
                    (Type::Named(name), [inner]) if name == "Set" => {
                        Type::Set(Box::new(inner.clone()))
                    }
                    (Type::Named(name), [key, value]) if name == "Map" => {
                        Type::Map(Box::new(key.clone()), Box::new(value.clone()))
                    }
                    _ => Type::Applied(Box::new(head), args),
                }
            }
            Type::Named(name) if self.enum_schemas.contains_key(name) => {
                Type::Enum(name.clone(), Vec::new())
            }
            // Annotations parse a nominal record name as `Named`; normalize
            // it to the nominal record type so a `p: Point` annotation
            // unifies with a `#Point(...)` constructor (which is already a
            // `Type::Record`). Without this the annotation stayed `Named` and
            // failed to unify (`Point is not compatible with #Point`).
            Type::Named(name) if self.record_schemas.contains_key(name) => {
                Type::Record(name.clone(), Vec::new())
            }
            Type::Record(name, args) => Type::Record(
                name.clone(),
                args.iter().map(|arg| self.resolve(arg)).collect(),
            ),
            Type::Enum(name, args) => Type::Enum(
                name.clone(),
                args.iter().map(|arg| self.resolve(arg)).collect(),
            ),
            Type::StructuralRecord(row) => match self.record_behind_row(row) {
                Some(record) => self.resolve(record),
                None => Type::StructuralRecord(Box::new(self.resolve(row))),
            },
            Type::RowExtend(label, field, rest) => Type::RowExtend(
                label.clone(),
                Box::new(self.resolve(field)),
                Box::new(self.resolve(rest)),
            ),
            other => other.clone(),
        }
    }

    /// The declared record a structural type has met, if any: a function that
    /// only asks for a field is used with that record, not with its fields.
    fn record_behind_row(&self, row: &Type) -> Option<&Type> {
        let mut row = row;
        loop {
            row = match row {
                Type::RowExtend(_, _, rest) => rest,
                Type::RowVar(id) => match self.records_behind_rows.get(id) {
                    Some(record) => return Some(record),
                    None => self.substitutions.get(&GenericVar::Row(*id))?,
                },
                _ => return None,
            };
        }
    }

    /// What the structural type with the row `row`, as it was before it met
    /// the record `name`, is from now on: that record, when the row was open.
    fn record_met_by_row(&mut self, row: &Type, name: String, args: Vec<Type>) -> Type {
        let mut tail = row;
        while let Type::RowExtend(_, _, rest) = tail {
            tail = rest;
        }
        let Type::RowVar(id) = tail else {
            return Type::StructuralRecord(Box::new(self.resolve(row)));
        };
        let record = Type::Record(name, args);
        self.records_behind_rows.insert(*id, record.clone());
        record
    }

    fn bind_var(&mut self, var: GenericVar, ty: Type) {
        self.substitutions.insert(var, ty);
    }

    fn default_unresolved_type(&mut self, ty: Type, default: Type) -> Type {
        match self.resolve(&ty) {
            Type::Var(id) => {
                self.bind_var(GenericVar::Type(id), default.clone());
                default
            }
            other => other,
        }
    }

    fn instantiate(&mut self, binding: &Binding) -> Type {
        if binding.generalized_vars.is_empty() {
            return self.resolve(&binding.ty);
        }
        let mut replacements = HashMap::default();
        for var in &binding.generalized_vars {
            let replacement = match var {
                GenericVar::Type(_) => self.fresh_var(),
                GenericVar::Row(_) => self.fresh_row_var(),
            };
            replacements.insert(var.clone(), replacement);
        }
        replace_generic_vars(&self.resolve(&binding.ty), &replacements)
    }

    fn instantiate_binding_signature(&mut self, binding: &Binding) -> (Type, Vec<Constraint>) {
        if binding.generalized_vars.is_empty() {
            return (
                self.resolve(&binding.ty),
                binding
                    .constraints
                    .iter()
                    .map(|constraint| self.resolve_constraint(constraint))
                    .collect(),
            );
        }
        let mut replacements = HashMap::default();
        for var in &binding.generalized_vars {
            let replacement = match var {
                GenericVar::Type(_) => self.fresh_var(),
                GenericVar::Row(_) => self.fresh_row_var(),
            };
            replacements.insert(var.clone(), replacement);
        }
        (
            replace_generic_vars(&self.resolve(&binding.ty), &replacements),
            binding
                .constraints
                .iter()
                .map(|constraint| replace_constraint_generics(constraint, &replacements))
                .collect(),
        )
    }

    fn instantiate_stored_type(&mut self, stored: &StoredType) -> Type {
        if stored.generalized_vars.is_empty() {
            return self.resolve(&stored.ty);
        }
        let mut replacements = HashMap::default();
        for var in &stored.generalized_vars {
            let replacement = match var {
                GenericVar::Type(_) => self.fresh_var(),
                GenericVar::Row(_) => self.fresh_row_var(),
            };
            replacements.insert(var.clone(), replacement);
        }
        replace_generic_vars(&self.resolve(&stored.ty), &replacements)
    }

    /// Take out of `vars` those that the surroundings still leave open. What a
    /// binding names may have been unified with another variable since it was
    /// declared, so each is looked up.
    fn keep_generalizable(&self, vars: &mut Vec<GenericVar>) {
        let mut drop_open = |var: &GenericVar| match self.substitutions.get(var) {
            None => vars.retain(|own| own != var),
            Some(ty) => {
                let open = free_vars(&self.resolve(ty));
                vars.retain(|own| !open.contains(own));
            }
        };
        for scope in &self.scopes {
            scope.open_vars().for_each(&mut drop_open);
        }
        // `'a` in a function is one type, whether a parameter has it or not.
        for ty in self.signature_variables.values() {
            free_vars(ty).iter().for_each(&mut drop_open);
        }
    }

    fn generalize_signature(&self, ty: &Type, constraints: &[Constraint]) -> Vec<GenericVar> {
        let mut signature_vars = free_vars(ty);
        for var in free_vars_in_constraints(constraints) {
            if !signature_vars.contains(&var) {
                signature_vars.push(var);
            }
        }
        if !signature_vars.is_empty() {
            self.keep_generalizable(&mut signature_vars);
        }
        signature_vars
    }

    fn resolve_constraint(&self, constraint: &Constraint) -> Constraint {
        constraint.map_types(|arg| self.resolve(arg))
    }

    fn unify(&mut self, lhs: Type, rhs: Type, span: Span) -> Result<Type, Diagnostic> {
        let lhs = self.resolved(lhs);
        let rhs = self.resolved(rhs);
        if lhs == rhs || lhs.is_dynamic_like() || rhs.is_dynamic_like() {
            return Ok(if lhs.is_dynamic_like() { rhs } else { lhs });
        }
        match (lhs, rhs) {
            // `Int` widens to `Double`. No other pair of numeric types mixes.
            (Type::Int, Type::Double) | (Type::Double, Type::Int) => Ok(Type::Double),
            (Type::Var(id), ty) | (ty, Type::Var(id)) => {
                if occurs_in(GenericVar::Type(id), &ty) {
                    return Err(type_error(span, "recursive type"));
                }
                if is_row_type(&ty) {
                    return Err(type_error(span, "cannot bind type variable to row type"));
                }
                self.bind_var(GenericVar::Type(id), ty.clone());
                Ok(ty)
            }
            (Type::RowVar(id), ty) | (ty, Type::RowVar(id)) => {
                if occurs_in(GenericVar::Row(id), &ty) {
                    return Err(type_error(span, "recursive row type"));
                }
                if !is_row_type(&ty) {
                    return Err(type_error(span, "row variable expects a row type"));
                }
                self.bind_var(GenericVar::Row(id), ty.clone());
                Ok(ty)
            }
            (Type::Nullable(a), Type::Nullable(b)) => Ok(nullable(self.unify(*a, *b, span)?)),
            (Type::List(a), Type::List(b)) => {
                let inner = self.unify(*a, *b, span)?;
                Ok(Type::List(Box::new(inner)))
            }
            (Type::Map(ak, av), Type::Map(bk, bv)) => {
                let key = self.unify(*ak, *bk, span)?;
                let value = self.unify(*av, *bv, span)?;
                Ok(Type::Map(Box::new(key), Box::new(value)))
            }
            (Type::Set(a), Type::Set(b)) => {
                let inner = self.unify(*a, *b, span)?;
                Ok(Type::Set(Box::new(inner)))
            }
            (Type::Bool, Type::Prop) | (Type::Prop, Type::Bool) | (Type::Prop, Type::Prop) => {
                Ok(Type::Prop)
            }
            (Type::Applied(left_head, left_args), right)
                if let Some((right_head, right_args)) = constructor_and_arguments(&right)
                    && left_args.len() == right_args.len() =>
            {
                let head = self.unify(*left_head, right_head, span)?;
                let args = left_args
                    .into_iter()
                    .zip(right_args)
                    .map(|(left, right)| self.unify(left, right, span))
                    .collect::<Result<_, _>>()?;
                Ok(Type::Applied(Box::new(head), args))
            }
            (left, Type::Applied(right_head, right_args))
                if let Some((left_head, left_args)) = constructor_and_arguments(&left)
                    && left_args.len() == right_args.len() =>
            {
                let head = self.unify(left_head, *right_head, span)?;
                let args = left_args
                    .into_iter()
                    .zip(right_args)
                    .map(|(left, right)| self.unify(left, right, span))
                    .collect::<Result<_, _>>()?;
                Ok(Type::Applied(Box::new(head), args))
            }
            (Type::Function(mut ap, ar), Type::Function(mut bp, br)) if ap.len() == bp.len() => {
                let mut params = Vec::with_capacity(ap.len());
                for (left, right) in ap.drain(..).zip(bp.drain(..)) {
                    params.push(self.unify(left, right, span)?);
                }
                let result = self.unify(*ar, *br, span)?;
                Ok(Type::Function(params, Box::new(result)))
            }
            (Type::Applied(left_head, left_args), Type::Applied(right_head, right_args))
                if left_args.len() == right_args.len() =>
            {
                let head = self.unify(*left_head, *right_head, span)?;
                let mut args = Vec::with_capacity(left_args.len());
                for (left, right) in left_args.into_iter().zip(right_args) {
                    args.push(self.unify(left, right, span)?);
                }
                Ok(Type::Applied(Box::new(head), args))
            }
            (Type::Record(left_name, left_args), Type::Record(right_name, right_args))
                if left_name == right_name =>
            {
                self.unify_record_types(left_name, left_args, right_args, span)
            }
            (Type::Enum(left_name, left_args), Type::Enum(right_name, right_args))
                if left_name == right_name =>
            {
                self.unify_enum_types(left_name, left_args, right_args, span)
            }
            (Type::StructuralRecord(left), Type::Record(name, args)) => {
                let row = self
                    .structural_row_for_record_type(&name, &args)
                    .ok_or_else(|| type_error(span, format!("unknown record `{name}`")))?;
                self.unify(
                    Type::StructuralRecord(left.clone()),
                    Type::StructuralRecord(Box::new(row)),
                    span,
                )?;
                Ok(self.record_met_by_row(&left, name, args))
            }
            (Type::Record(name, args), Type::StructuralRecord(right)) => {
                let row = self
                    .structural_row_for_record_type(&name, &args)
                    .ok_or_else(|| type_error(span, format!("unknown record `{name}`")))?;
                self.unify(
                    Type::StructuralRecord(Box::new(row)),
                    Type::StructuralRecord(right.clone()),
                    span,
                )?;
                Ok(self.record_met_by_row(&right, name, args))
            }
            (Type::StructuralRecord(left), Type::StructuralRecord(right)) => {
                let row = self.unify(*left, *right, span)?;
                Ok(Type::StructuralRecord(Box::new(row)))
            }
            (Type::RowEmpty, Type::RowEmpty) => Ok(Type::RowEmpty),
            (Type::RowExtend(label, field, rest), row) if is_row_type(&row) => {
                let (other_field, other_rest) = self.rewrite_row(row, &label, span)?;
                let unified_field = self.unify(*field, other_field, span)?;
                let unified_rest = self.unify(*rest, other_rest, span)?;
                Ok(Type::RowExtend(
                    label,
                    Box::new(unified_field),
                    Box::new(unified_rest),
                ))
            }
            (row, Type::RowExtend(label, field, rest)) if is_row_type(&row) => {
                let (other_field, other_rest) = self.rewrite_row(row, &label, span)?;
                let unified_field = self.unify(other_field, *field, span)?;
                let unified_rest = self.unify(other_rest, *rest, span)?;
                Ok(Type::RowExtend(
                    label,
                    Box::new(unified_field),
                    Box::new(unified_rest),
                ))
            }
            (left, right) => Err(mismatch(&left, &right, span)),
        }
    }

    fn enforce_assignable(
        &mut self,
        expected: Type,
        actual: Type,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        let expected = self.resolved(expected);
        let actual = self.resolved(actual);
        if expected == actual || expected.is_dynamic_like() || actual.is_dynamic_like() {
            return Ok(if expected.is_dynamic_like() {
                actual
            } else {
                expected
            });
        }
        match (expected, actual) {
            (Type::Var(id), ty) => {
                if ty == nullable(Type::Var(id)) {
                    return Err(mismatch(&Type::Var(id), &ty, span));
                }
                if occurs_in(GenericVar::Type(id), &ty) {
                    return Err(type_error(span, "recursive type"));
                }
                if is_row_type(&ty) {
                    return Err(type_error(span, "cannot bind type variable to row type"));
                }
                self.bind_var(GenericVar::Type(id), ty.clone());
                Ok(ty)
            }
            (ty, Type::Var(id)) => {
                // A value of any type is one that may be null, too.
                if ty == nullable(Type::Var(id)) {
                    return Ok(ty);
                }
                if occurs_in(GenericVar::Type(id), &ty) {
                    return Err(type_error(span, "recursive type"));
                }
                if is_row_type(&ty) {
                    return Err(type_error(span, "cannot bind type variable to row type"));
                }
                self.bind_var(GenericVar::Type(id), ty.clone());
                Ok(ty)
            }
            (Type::RowVar(id), ty) => {
                if occurs_in(GenericVar::Row(id), &ty) {
                    return Err(type_error(span, "recursive row type"));
                }
                if !is_row_type(&ty) {
                    return Err(type_error(span, "row variable expects a row type"));
                }
                self.bind_var(GenericVar::Row(id), ty.clone());
                Ok(ty)
            }
            (ty, Type::RowVar(id)) => {
                if occurs_in(GenericVar::Row(id), &ty) {
                    return Err(type_error(span, "recursive row type"));
                }
                if !is_row_type(&ty) {
                    return Err(type_error(span, "row variable expects a row type"));
                }
                self.bind_var(GenericVar::Row(id), ty.clone());
                Ok(ty)
            }
            (Type::Nullable(expected), actual) => {
                let actual = without_null(&actual).clone();
                Ok(nullable(self.enforce_assignable(*expected, actual, span)?))
            }
            (Type::List(a), Type::List(b)) => {
                let inner = self.enforce_assignable(*a, *b, span)?;
                Ok(Type::List(Box::new(inner)))
            }
            (Type::Map(ak, av), Type::Map(bk, bv)) => {
                let key = self.enforce_assignable(*ak, *bk, span)?;
                let value = self.enforce_assignable(*av, *bv, span)?;
                Ok(Type::Map(Box::new(key), Box::new(value)))
            }
            (Type::Set(a), Type::Set(b)) => {
                let inner = self.enforce_assignable(*a, *b, span)?;
                Ok(Type::Set(Box::new(inner)))
            }
            (Type::Bool, Type::Prop) | (Type::Prop, Type::Bool) | (Type::Prop, Type::Prop) => {
                Ok(Type::Prop)
            }
            (Type::Applied(expected_head, expected_args), actual)
                if let Some((actual_head, actual_args)) = constructor_and_arguments(&actual)
                    && expected_args.len() == actual_args.len() =>
            {
                let head = self.enforce_assignable(*expected_head, actual_head, span)?;
                let args = expected_args
                    .into_iter()
                    .zip(actual_args)
                    .map(|(expected, actual)| self.enforce_assignable(expected, actual, span))
                    .collect::<Result<_, _>>()?;
                Ok(Type::Applied(Box::new(head), args))
            }
            (expected, Type::Applied(actual_head, actual_args))
                if let Some((expected_head, expected_args)) =
                    constructor_and_arguments(&expected)
                    && expected_args.len() == actual_args.len() =>
            {
                let head = self.enforce_assignable(expected_head, *actual_head, span)?;
                let args = expected_args
                    .into_iter()
                    .zip(actual_args)
                    .map(|(expected, actual)| self.enforce_assignable(expected, actual, span))
                    .collect::<Result<_, _>>()?;
                Ok(Type::Applied(Box::new(head), args))
            }
            (Type::Function(mut ap, ar), Type::Function(mut bp, br)) if ap.len() == bp.len() => {
                let mut params = Vec::with_capacity(ap.len());
                // What the caller passes has to suit the function.
                for (left, right) in ap.drain(..).zip(bp.drain(..)) {
                    params.push(self.enforce_parameter(left, right, span)?);
                }
                let result = self.enforce_assignable(*ar, *br, span)?;
                Ok(Type::Function(params, Box::new(result)))
            }
            (
                Type::Applied(expected_head, expected_args),
                Type::Applied(actual_head, actual_args),
            ) if expected_args.len() == actual_args.len() => {
                let head = self.enforce_assignable(*expected_head, *actual_head, span)?;
                let mut args = Vec::with_capacity(expected_args.len());
                for (expected, actual) in expected_args.into_iter().zip(actual_args) {
                    args.push(self.enforce_assignable(expected, actual, span)?);
                }
                Ok(Type::Applied(Box::new(head), args))
            }
            (Type::Record(left_name, left_args), Type::Record(right_name, right_args))
                if left_name == right_name =>
            {
                self.unify_record_types(left_name, left_args, right_args, span)
            }
            (Type::Enum(left_name, left_args), Type::Enum(right_name, right_args))
                if left_name == right_name =>
            {
                let holder = Type::Enum(left_name.clone(), Vec::new());
                if left_args.len() == right_args.len() && self.only_holds(&holder) {
                    let args = left_args
                        .into_iter()
                        .zip(right_args)
                        .map(|(expected, actual)| self.enforce_assignable(expected, actual, span))
                        .collect::<Result<_, _>>()?;
                    return Ok(Type::Enum(left_name, args));
                }
                self.unify_enum_types(left_name, left_args, right_args, span)
            }
            (Type::StructuralRecord(expected_row), Type::Record(name, args)) => {
                let actual_row = self
                    .structural_row_for_record_type(&name, &args)
                    .ok_or_else(|| type_error(span, format!("unknown record `{name}`")))?;
                self.enforce_assignable(
                    Type::StructuralRecord(expected_row.clone()),
                    Type::StructuralRecord(Box::new(actual_row)),
                    span,
                )?;
                Ok(self.record_met_by_row(&expected_row, name, args))
            }
            (Type::Record(name, args), Type::StructuralRecord(actual_row)) => {
                let expected_row = self
                    .structural_row_for_record_type(&name, &args)
                    .ok_or_else(|| type_error(span, format!("unknown record `{name}`")))?;
                self.enforce_assignable(
                    Type::StructuralRecord(Box::new(expected_row)),
                    Type::StructuralRecord(actual_row.clone()),
                    span,
                )?;
                Ok(self.record_met_by_row(&actual_row, name, args))
            }
            (Type::StructuralRecord(left), Type::StructuralRecord(right)) => {
                let row = self.enforce_assignable(*left, *right, span)?;
                Ok(Type::StructuralRecord(Box::new(row)))
            }
            // Width subtyping (assignability only): once the expected row has
            // no more required fields, the actual record may still carry extra
            // fields (or an open tail). A wider record is assignable to the
            // narrower expected type, so the extras are ignored — the
            // documented row-polymorphic behavior where a function "looks for
            // the fields it mentions and ignores the rest". This is sound only
            // for the directional assignability check, not for `unify`.
            (Type::RowEmpty, actual) if is_row_type(&actual) => Ok(actual),
            (Type::RowExtend(label, field, rest), row) if is_row_type(&row) => {
                let (other_field, other_rest) = self.rewrite_row(row, &label, span)?;
                let unified_field = self.enforce_assignable(*field, other_field, span)?;
                let unified_rest = self.enforce_assignable(*rest, other_rest, span)?;
                Ok(Type::RowExtend(
                    label,
                    Box::new(unified_field),
                    Box::new(unified_rest),
                ))
            }
            (row, Type::RowExtend(label, field, rest)) if is_row_type(&row) => {
                let (other_field, other_rest) = self.rewrite_row(row, &label, span)?;
                let unified_field = self.enforce_assignable(other_field, *field, span)?;
                let unified_rest = self.enforce_assignable(other_rest, *rest, span)?;
                Ok(Type::RowExtend(
                    label,
                    Box::new(unified_field),
                    Box::new(unified_rest),
                ))
            }
            (left, right) => Err(mismatch(&left, &right, span)),
        }
    }

    /// Check a parameter of a function that stands where one with a parameter
    /// of the type `expected` belongs.
    fn enforce_parameter(
        &mut self,
        expected: Type,
        actual: Type,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        let (expected, actual) = (self.resolve(&expected), self.resolve(&actual));
        self.enforce_assignable(actual.clone(), expected.clone(), span)
            .map_err(|_| mismatch(&expected, &actual, span))
    }

    /// Mirror of `unify_record_types` for nominal enums: an empty
    /// argument list (a bare `Option` annotation) adopts the other
    /// side's arguments; otherwise arguments unify pairwise.
    fn unify_enum_types(
        &mut self,
        name: String,
        left_args: Vec<Type>,
        right_args: Vec<Type>,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        if left_args.is_empty() {
            return Ok(Type::Enum(name, right_args));
        }
        if right_args.is_empty() {
            return Ok(Type::Enum(name, left_args));
        }
        if left_args.len() != right_args.len() {
            return Err(type_error(
                span,
                format!("enum `{name}` used with mismatched type argument counts"),
            ));
        }
        let mut args = Vec::with_capacity(left_args.len());
        for (left, right) in left_args.into_iter().zip(right_args) {
            // What goes into an array comes out again, so nothing widens.
            let mixed = name == ARRAY
                && matches!(
                    (self.resolve(&left), self.resolve(&right)),
                    (Type::Int, Type::Double) | (Type::Double, Type::Int)
                );
            if mixed {
                return Err(type_error(
                    span,
                    "type mismatch: expected Array<Int>, found Array<Double>",
                ));
            }
            args.push(self.unify(left, right, span)?);
        }
        Ok(Type::Enum(name, args))
    }

    fn unify_record_types(
        &mut self,
        name: String,
        left_args: Vec<Type>,
        right_args: Vec<Type>,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        if left_args.is_empty() {
            return Ok(Type::Record(name, right_args));
        }
        if right_args.is_empty() {
            return Ok(Type::Record(name, left_args));
        }
        if left_args.len() != right_args.len() {
            return Err(type_error(
                span,
                format!(
                    "type mismatch: {} has {} parameters but {} has {}",
                    name,
                    left_args.len(),
                    name,
                    right_args.len()
                ),
            ));
        }
        let only_holds = self.only_holds(&Type::Record(name.clone(), Vec::new()));
        let mut args = Vec::with_capacity(left_args.len());
        for (left, right) in left_args.into_iter().zip(right_args) {
            args.push(if only_holds {
                self.enforce_assignable(left, right, span)?
            } else {
                self.unify(left, right, span)?
            });
        }
        Ok(Type::Record(name, args))
    }

    fn rewrite_row(
        &mut self,
        row: Type,
        new_label: &str,
        span: Span,
    ) -> Result<(Type, Type), Diagnostic> {
        match self.resolve(&row) {
            Type::RowEmpty => Err(type_error(
                span,
                format!("field `{new_label}` is not available on this record"),
            )),
            Type::RowExtend(label, field, rest) if label == new_label => Ok((*field, *rest)),
            Type::RowExtend(label, field, rest) => {
                let (found_field, rewritten_rest) = self.rewrite_row(*rest, new_label, span)?;
                Ok((
                    found_field,
                    Type::RowExtend(label, field, Box::new(rewritten_rest)),
                ))
            }
            Type::RowVar(id) => {
                let tail = self.fresh_row_var();
                let field = self.fresh_var();
                let rewritten = Type::RowExtend(
                    new_label.to_string(),
                    Box::new(field.clone()),
                    Box::new(tail.clone()),
                );
                self.bind_var(GenericVar::Row(id), rewritten);
                Ok((field, tail))
            }
            other => Err(type_error(
                span,
                format!("{} is not a row type", display_type(&other)),
            )),
        }
    }

    fn concrete_uses(&self, uses: &[RecordedUse], defaults: bool) -> Vec<FunctionUse> {
        uses.iter()
            .filter_map(|usage| {
                let RecordedUse {
                    enclosing_def,
                    name,
                    span,
                    ty,
                    generic,
                    constrained,
                    open_methods,
                    local,
                } = usage;
                let mut ty = self.resolve(ty);
                let result_unknown = match &ty {
                    Type::Function(params, result) => {
                        let decided: HashSet<GenericVar> =
                            params.iter().flat_map(free_vars).collect();
                        free_vars(result).iter().any(|var| !decided.contains(var))
                    }
                    _ => false,
                };
                if defaults && enclosing_def.is_none() {
                    let open = free_vars(&ty)
                        .into_iter()
                        .filter(|var| matches!(var, GenericVar::Type(_)))
                        .map(|var| (var, Type::Int))
                        .collect();
                    ty = replace_generic_vars(&ty, &open);
                }
                let sized = *generic && self.mentions_sized_type(&ty);
                let Type::Function(params, result) = ty else {
                    return None;
                };
                let evidence_owner = enclosing_def
                    .as_ref()
                    .and_then(|name| self.evidence_owners.get(name))
                    .cloned()
                    .or_else(|| {
                        if !*constrained {
                            return None;
                        }
                        let site = self.lexical_site(*span);
                        self.instances.iter().find_map(|instance| {
                            let (owner, _) = instance.private_to.as_ref()?;
                            instance.visible_at(site).then(|| owner.clone())
                        })
                    });
                Some(FunctionUse {
                    evidence_owner,
                    enclosing_def: enclosing_def.clone(),
                    name: name.clone(),
                    span: *span,
                    params: params
                        .iter()
                        .map(concrete_annotation)
                        .collect::<Option<Vec<_>>>()?,
                    result: concrete_annotation(&result)?,
                    result_unknown,
                    generic_at_sized_type: sized,
                    constrained: *constrained,
                    open_methods: *open_methods,
                    local: *local,
                })
            })
            .collect()
    }

    fn infer_program(&mut self, expr: &Expr) -> Result<Type, Diagnostic> {
        self.infer_cached(expr, None, false)
    }

    fn infer_cached(
        &mut self,
        expr: &Expr,
        store: Option<&dyn klassic_syntax::ModuleStore>,
        explain: bool,
    ) -> Result<Type, Diagnostic> {
        let mut saved = Vec::new();
        let checked = self
            .infer_all(expr, store, explain, &mut saved)
            .map_err(|mut error| {
                signatures::explain_counts(expr, &mut error);
                error
            })?;
        if self.projection_cycle.get() {
            return Err(type_error(expr.span(), "cyclic associated type definition"));
        }
        self.check_type_uses(expr)?;
        self.reject_growing_types(expr)?;
        if let Some(store) = store {
            for (name, kind, key, bytes) in saved {
                store.write_named(&name, kind, &key, &bytes);
            }
        }
        Ok(checked)
    }

    fn infer_all(
        &mut self,
        expr: &Expr,
        store: Option<&dyn klassic_syntax::ModuleStore>,
        explain: bool,
        saved: &mut Vec<units::Saved>,
    ) -> Result<Type, Diagnostic> {
        self.private_methods = private_methods::PrivateMethods::of(expr);
        self.top_level_scopes = self.scopes.len();
        self.predeclare_classes(match expr {
            Expr::Block { expressions, .. } => expressions,
            other => std::slice::from_ref(other),
        })?;
        match expr {
            Expr::Block { expressions, span } => {
                self.own_variables = expressions
                    .iter()
                    .filter_map(|expression| match expression {
                        Expr::VarDecl { name, .. } => Some(name.clone()),
                        Expr::CompiledBinding { name, header, .. }
                            if matches!(header.shape, klassic_syntax::BindingShape::Value(..)) =>
                        {
                            Some(name.clone())
                        }
                        _ => None,
                    })
                    .collect();
                for expression in expressions {
                    if let Expr::DefDecl { name, details, .. } = expression
                        && let Some(owner) = &details.evidence_owner
                    {
                        self.evidence_owners.insert(name.clone(), owner.clone());
                    }
                }
                self.own_operators = operators::declared_in(expressions);
                self.enter_block(expressions);
                self.predeclare_proofs(expressions);
                let order =
                    check_order::check_order(expressions, |name| self.lookup(name).is_some());
                self.predeclare_defs(expressions, &order.used_early);
                let mut last = Type::Unit;
                let mut errors: Vec<(usize, Diagnostic)> = Vec::new();
                let mut announced = false;
                for &position in &order.positions {
                    let expression = &expressions[position];
                    // Once the types are known, so are the methods whose types
                    // are written, wherever they are declared.
                    if !announced
                        && !matches!(
                            expression,
                            Expr::RecordDeclaration { .. } | Expr::EnumDeclaration { .. }
                        )
                    {
                        announced = true;
                        self.announce_all_methods(expressions);
                    }
                    if self.earlier.is_some() && self.is_known(position, expression, &order) {
                        continue;
                    }
                    let candidate = store.and_then(|store| {
                        self.candidate(expression, &order, position, store, explain)
                            .map(|c| (store, c))
                    });
                    let hit = candidate.as_ref().is_some_and(|(store, candidate)| {
                        self.restore_checked(expression, candidate, *store, explain)
                    });
                    let shadowed = store
                        .and_then(|s| s.publishing())
                        .and_then(|_| checked_unit::binding(expression))
                        .filter(|name| order.ambiguous.contains(*name));
                    if hit && matches!(expression, Expr::DefDecl { .. } | Expr::VarDecl { .. }) {
                        if let Some(b) = shadowed.and_then(|n| self.lookup(n)).cloned() {
                            self.declared_at.insert(expression.span(), b);
                        }
                        if position + 1 == expressions.len() {
                            last = Type::Unit;
                        }
                        continue;
                    }
                    let candidate = candidate.filter(|_| !hit);
                    self.restored_methods = hit;
                    self.projection_site.set(Some(expression.span()));
                    self.current_top_level_def = match expression {
                        Expr::DefDecl { name, .. } => Some(name.clone()),
                        _ => None,
                    };
                    let scopes = self.scopes.len();
                    let constraints = self.inferred_constraints.len();
                    let here = matches!(expression, Expr::DefDecl { .. })
                        .then(|| std::mem::take(&mut self.flow));
                    let result = self.infer_expr(expression);
                    self.restored_methods = false;
                    if let Some(here) = here {
                        self.flow = here;
                    }
                    match result {
                        Ok(ty) => {
                            if let Some(b) = shadowed.and_then(|n| self.lookup(n)).cloned() {
                                self.declared_at.insert(expression.span(), b);
                            }
                            if let Some((store, candidate)) = candidate
                                && let Some(entry) =
                                    self.save_checked(expression, candidate, store, explain)
                            {
                                saved.push(entry);
                            } else if !hit
                                && explain
                                && let Expr::DefDecl { name, .. } = expression
                            {
                                klassic_syntax::build_log!(
                                    "check function {name}: context-dependent body"
                                );
                            }
                            if position + 1 == expressions.len() {
                                last = ty;
                            }
                        }
                        Err(error) => {
                            // Each part of a tuple reports the same mistake.
                            if errors.last().is_none_or(|(_, known)| *known != error) {
                                errors.push((position, error));
                            }
                            if errors.len() == MAX_REPORTED_ERRORS
                                || !self.forget_failed(expression, scopes, constraints)
                            {
                                break;
                            }
                        }
                    }
                }
                self.current_top_level_def = None;
                if !errors.is_empty() {
                    errors.sort_by_key(|(position, _)| *position);
                    let mut errors = errors.into_iter().map(|(_, error)| error);
                    let mut first = errors.next().expect("there are errors");
                    first.further = errors.collect();
                    return Err(first);
                }
                self.settle_inferred_constraints(*span)?;
                self.check_pending_literals()?;
                Ok(last)
            }
            other => {
                let ty = self.infer_expr(other)?;
                self.settle_inferred_constraints(other.span())?;
                self.check_pending_literals()?;
                Ok(ty)
            }
        }
    }

    /// Get ready to check what follows a top-level expression that failed,
    /// so that one run reports the mistakes of a whole file. What it defines
    /// gets a type that fits everywhere, or the same mistake would show up
    /// again at each use. Answers false when what follows cannot be checked.
    fn forget_failed(&mut self, failed: &Expr, scopes: usize, constraints: usize) -> bool {
        while self.scopes.len() > scopes {
            self.pop_scope();
        }
        self.inferred_constraints.truncate(constraints);
        self.exits.clear();
        self.return_type = None;
        self.has_failed = true;
        match failed {
            Expr::VarDecl { mutable, name, .. } => {
                self.declare_mono(name.clone(), *mutable, Type::Dynamic);
                true
            }
            Expr::DefDecl { name, .. } => {
                self.declare_mono(name.clone(), false, Type::Dynamic);
                true
            }
            Expr::ModuleHeader { .. }
            | Expr::Import { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::InstanceDeclaration { .. }
            | Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::ExtensionDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::PegRuleBlock { .. } => false,
            _ => true,
        }
    }

    /// Resolve the operator constraints that never reached a `def`
    /// signature (e.g. a top-level lambda, or arithmetic on a variable
    /// that was only ever used by `+`/`-`/...). A constraint whose
    /// variable became concrete must satisfy its class; an unresolved
    /// variable is ambiguous and defaults to `Int`.
    fn settle_inferred_constraints(&mut self, span: Span) -> Result<(), Diagnostic> {
        self.solve_open_methods()?;
        let (methods, pending): (Vec<_>, Vec<_>) = std::mem::take(&mut self.inferred_constraints)
            .into_iter()
            .partition(Constraint::is_method);
        self.inferred_constraints = methods;
        for constraint in pending {
            let resolved = self.resolve_constraint(&constraint);
            let vars = free_vars_in_constraints(std::slice::from_ref(&resolved));
            if vars.is_empty() {
                self.ensure_constraints_satisfied(std::slice::from_ref(&resolved), span)?;
            } else if self.typeclasses.contains_key(&resolved.class_name) {
                self.settle_class(&resolved, span)?;
            } else {
                for var in vars {
                    if let GenericVar::Type(id) = var {
                        self.bind_var(GenericVar::Type(id), Type::Int);
                    }
                }
            }
        }
        let open: Vec<Type> = self
            .inferred_constraints
            .iter()
            .filter(|constraint| constraint.is_operator())
            .filter_map(|constraint| constraint.arguments.first().cloned())
            .collect();
        for operand in open {
            self.default_unresolved_type(operand, Type::Int);
        }
        // A receiver that is still open belongs to code that never runs.
        self.settle_open_methods()?;
        self.inferred_constraints.clear();
        Ok(())
    }

    /// Drop what the body of an instance method requires of the type variables
    /// of the instance, which its `where` has to promise.
    fn discharge_constraints(
        &mut self,
        since: usize,
        given: &[Constraint],
        named: &HashMap<String, Type>,
    ) -> Result<(), Diagnostic> {
        let given: Vec<Constraint> = given
            .iter()
            .map(|constraint| self.resolve_constraint(constraint))
            .collect();
        for constraint in self.inferred_constraints.split_off(since) {
            let resolved = self.resolve_constraint(&constraint);
            let promised = resolved.implied_by(&given);
            if promised || self.follows_from(&resolved, &given, &mut vec![]) {
                continue;
            }
            let variable = match resolved.arguments.as_slice() {
                [argument @ Type::Var(_)] => named
                    .iter()
                    .find(|(_, ty)| self.resolve(ty) == *argument)
                    .map(|(name, _)| name),
                _ => None,
            };
            if let (Some(name), Some(origin), true) = (
                variable,
                &constraint.origin,
                self.typeclasses.contains_key(&constraint.class_name),
            ) {
                let class = &constraint.class_name;
                return Err(type_error(
                    origin.span,
                    format!(
                        "this needs a `{class}<{name}>`; add `using {class}<{name}>` after the type parameters of the instance"
                    ),
                ));
            }
            self.inferred_constraints.push(constraint);
        }
        Ok(())
    }

    /// Take the only instance there is for a type that nothing decides, as in
    /// `println(zero())`.
    fn settle_class(&mut self, constraint: &Constraint, span: Span) -> Result<(), Diagnostic> {
        let span = constraint
            .origin
            .as_ref()
            .map_or(span, |origin| origin.span);
        let provided: Vec<Constraint> =
            self.instances
                .iter()
                .filter(|instance| instance.visible_at(self.lexical_site(span)))
                .map(|instance| instance.provided.clone())
                .filter(|provided| provided.class_name == constraint.class_name)
                .filter(|provided| {
                    let mut vars = HashMap::default();
                    provided.arguments.iter().zip(&constraint.arguments).all(
                        |(candidate, required)| {
                            !free_vars(required).is_empty()
                                || match_type_pattern(
                                    &self.normalize_constraint_type(candidate.clone()),
                                    required,
                                    &mut vars,
                                )
                        },
                    )
                })
                .collect();
        let class = &constraint.class_name;
        match provided.as_slice() {
            // A result-only call such as zero() must not fall through to
            // the backend's sole instance if that instance isn't in scope.
            [] if let Some((path, _)) = self
                .instances
                .iter()
                .find(|instance| instance.provided.class_name == *class)
                .and_then(|instance| instance.private_to.as_ref()) =>
            {
                Err(type_error(
                    span,
                    format!(
                        "instance of `{class}` is private to the module `{path}`. Use `export instance` to make it public"
                    ),
                ))
            }
            [] if constraint
                .arguments
                .iter()
                .any(|arg| free_vars(arg).is_empty()) =>
            {
                let args = constraint
                    .arguments
                    .iter()
                    .map(display_type)
                    .collect::<Vec<_>>()
                    .join(", ");
                Err(type_error(
                    span,
                    format!("missing instance for {class}<{args}>"),
                ))
            }
            // A class without instances belongs to code that never runs.
            [] => Ok(()),
            [only] => {
                for (open, given) in constraint.arguments.iter().zip(&only.arguments) {
                    if free_vars(given).is_empty() {
                        self.unify(open.clone(), given.clone(), span)?;
                    }
                }
                Ok(())
            }
            _ if !constraint
                .arguments
                .iter()
                .any(|arg| matches!(arg, Type::Var(_))) =>
            {
                Ok(())
            }
            _ => Err(generics::ambiguity(
                class,
                provided.iter().map(|c| c.arguments.as_slice()),
                span,
                true,
            )),
        }
    }

    /// Fold operator constraints inferred since `since` into a generalized
    /// binding: constraints over the signature's own quantifiable variables
    /// join `constraints`, concrete ones are checked immediately, and a
    /// constraint over a variable that is not quantifiable here is pushed
    /// back to settle in an enclosing scope. Returns the (re-resolved)
    /// signature, its generalized variables, and the final constraint set.
    fn generalize_with_operator_constraints(
        &mut self,
        since: usize,
        final_type: &Type,
        mut constraints: Vec<Constraint>,
        span: Span,
    ) -> Result<(Type, Vec<GenericVar>, Vec<Constraint>), Diagnostic> {
        self.solve_open_methods()?;
        for constraint in &mut constraints {
            *constraint = self.resolve_constraint(constraint);
        }
        let (mut methods, inferred): (Vec<_>, Vec<_>) = self
            .inferred_constraints
            .split_off(since)
            .iter()
            .map(|constraint| self.resolve_constraint(constraint))
            .partition(Constraint::is_method);
        methods.extend(constraints.iter().cloned());
        let mut candidate = self.generalize_signature(final_type, &methods);
        methods.retain(Constraint::is_method);
        // A method called on something from outside leaves the types of the
        // call open until that is known, so they cannot vary from use to use.
        let mut held = Vec::new();
        for constraint in &self.inferred_constraints {
            if constraint.is_method() {
                held.extend(free_vars_in_constraints(&[
                    self.resolve_constraint(constraint)
                ]));
            }
        }
        candidate.retain(|var| !held.contains(var));
        while let Some(at) = methods.iter().position(|constraint| {
            free_vars_in_constraints(std::slice::from_ref(constraint))
                .iter()
                .any(|var| !candidate.contains(var))
        }) {
            let constraint = methods.remove(at);
            let vars = free_vars_in_constraints(std::slice::from_ref(&constraint));
            candidate.retain(|var| !vars.contains(var));
            held.extend(vars);
            self.inferred_constraints.push(constraint);
        }
        constraints.extend(methods);
        for constraint in inferred {
            let resolved = self.resolve_constraint(&constraint);
            let vars = free_vars_in_constraints(std::slice::from_ref(&resolved));
            if vars.is_empty() {
                self.ensure_constraints_satisfied(std::slice::from_ref(&resolved), span)?;
            } else if vars.iter().all(|var| candidate.contains(var)) {
                if !constraints.contains(&resolved) {
                    constraints.push(resolved);
                }
            } else {
                self.inferred_constraints.push(resolved);
            }
        }
        let resolved_final = self.resolve(final_type);
        let mut generalized = self.generalize_signature(&resolved_final, &constraints);
        generalized.retain(|var| !held.contains(var));
        Ok((resolved_final, generalized, constraints))
    }

    /// Declare every `def` in the block before checking any statement,
    /// so functions can forward-reference each other (mutual
    /// recursion). The tentative parameter/return types are remembered
    /// and reused by the `DefDecl` inference, which keeps a forward
    /// call's constraints connected to the definition's final type.
    /// Defs with type parameters or constraints keep sequential
    /// scoping for now — their annotation-shared variables would
    /// disconnect from a separately-built constraint set.
    fn predeclare_defs(&mut self, expressions: &[Expr], used_early: &HashSet<String>) {
        for expression in expressions {
            // Forward references can cross a scope that also declares a
            // later value of the same name. Use the published scheme
            // before walking that scope, just as for a written signature.
            if let Expr::CompiledBinding { name, header, .. } = expression
                && expression.function_header().is_some()
                && self.lookup(name).is_none()
                && let Ok(scheme) = postcard::from_bytes::<StoredType>(&header.scheme)
            {
                let stored = self.adopt_stored_type(&scheme);
                self.declare_stored(name.clone(), false, &stored);
                continue;
            }
            let Expr::DefDecl {
                name,
                details,
                body,
                ..
            } = expression
            else {
                continue;
            };
            let DefDetails {
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
                ..
            } = &**details;
            if self.lookup(name).is_some() {
                continue;
            }
            if !type_params.is_empty() || !constraints.is_empty() {
                if used_early.contains(name) {
                    self.predeclare_signature(expression);
                }
                continue;
            }
            let mut named = HashMap::default();
            let mut param_types = param_annotations
                .iter()
                .map(|annotation| {
                    annotation
                        .as_ref()
                        .map(|annotation| {
                            self.parse_annotation_with_named_vars(annotation, &mut named)
                        })
                        .unwrap_or_else(|| self.fresh_var())
                })
                .collect::<Vec<_>>();
            if param_types.len() < params.len() {
                param_types.resize_with(params.len(), || self.fresh_var());
            }
            let return_type = return_annotation
                .as_ref()
                .map(|annotation| self.parse_annotation_with_named_vars(annotation, &mut named))
                .unwrap_or_else(|| self.open_return_type(body));
            let function_type = Type::Function(param_types.clone(), Box::new(return_type.clone()));
            self.declare(name.clone(), false, function_type, Vec::new(), Vec::new());
            self.predeclared_defs
                .insert(name.clone(), (param_types, return_type));
        }
    }

    /// Declare a function with type parameters or a `where` clause as what its
    /// signature says, if that leaves nothing open.
    fn predeclare_signature(&mut self, definition: &Expr) {
        let Expr::DefDecl { name, .. } = definition else {
            return;
        };
        let Some(written) = self.written_signature(definition) else {
            return;
        };
        self.declare_stored(name.clone(), false, &written);
        if let Some(binding) = self.lookup(name) {
            self.trusted_signatures.insert(binding.number, false);
        }
    }

    fn written_signature(&mut self, definition: &Expr) -> Option<StoredType> {
        let Expr::DefDecl { details, span, .. } = definition else {
            return None;
        };
        let DefDetails {
            type_params,
            constraints,
            param_annotations,
            return_annotation: Some(return_annotation),
            ..
        } = &**details
        else {
            return None;
        };
        let mut named = HashMap::default();
        for type_param in type_params {
            named.insert(type_param.clone(), self.fresh_var());
        }
        let mut params = Vec::new();
        for annotation in param_annotations {
            let annotation = annotation.as_ref()?;
            params.push(self.parse_annotation_with_named_vars(annotation, &mut named));
        }
        let result = self.parse_annotation_with_named_vars(return_annotation, &mut named);
        // An unknown class is reported at the definition.
        let Ok(constraints) = self.build_constraints(constraints, &mut named, *span) else {
            return None;
        };
        let ty = Type::Function(params, Box::new(result));
        let generalized = self.generalize_signature(&ty, &constraints);
        Some(StoredType {
            ty,
            generalized_vars: generalized,
            constraints,
        })
    }

    fn note_trust(&mut self, binding: &Binding) {
        if let Some(used) = self.trusted_signatures.get_mut(&binding.number) {
            *used = true;
        }
    }

    /// Check that the type variables of a declaration still stand for any type
    /// once its body has been checked.
    fn require_open_variables(
        &self,
        name: &str,
        variables: &[(&String, Type)],
        span: Span,
    ) -> Result<(), Diagnostic> {
        for (at, (variable, ty)) in variables.iter().enumerate() {
            let needs = if !matches!(ty, Type::Var(_)) {
                format!("`{variable}` to be `{}`", display_type(ty))
            } else if let Some((other, _)) = variables[..at].iter().find(|(_, known)| known == ty) {
                format!("`{other}` and `{variable}` to be the same type")
            } else {
                continue;
            };
            return Err(type_error(
                span,
                format!("the body of `{name}` needs {needs}, which its signature does not say"),
            ));
        }
        Ok(())
    }

    /// The type variables in `named` and what they stand for, by name.
    fn variables_in<'a>(
        &self,
        named: &'a HashMap<String, Type>,
        wanted: impl Fn(&str) -> bool,
    ) -> Vec<(&'a String, Type)> {
        let mut variables: Vec<(&String, Type)> = named
            .iter()
            .filter(|(variable, _)| wanted(variable))
            .map(|(variable, ty)| (variable, self.resolve(ty)))
            .collect();
        variables.sort_by_key(|(variable, _)| *variable);
        variables
    }

    /// Check that a function used by its signature alone does not turn out to
    /// be less general than that says. `named` has its type variables.
    fn require_written_signature(
        &self,
        name: &str,
        named: &HashMap<String, Type>,
        written: &[Constraint],
        found: &[Constraint],
        span: Span,
    ) -> Result<(), Diagnostic> {
        let variables = self.variables_in(named, |_| true);
        self.require_open_variables(name, &variables, span)?;
        let error = |needs: String, place: &str| {
            Err(type_error(
                span,
                format!("the body of `{name}` needs {needs}, which its {place} does not say"),
            ))
        };
        let written: Vec<Constraint> = written
            .iter()
            .map(|constraint| self.resolve_constraint(constraint))
            .collect();
        for constraint in found {
            let found = self.resolve_constraint(constraint);
            if self.follows_from(&found, &written, &mut Vec::new()) {
                continue;
            }
            // `where Num<'a>` allows the operators, on numbers only.
            let operator = found
                .class_name
                .strip_prefix('.')
                .and_then(|name| name.strip_prefix(operators::OPERATOR));
            if let Some(method) = operator
                && (method == operators::COMPARE
                    || written.iter().any(|constraint| {
                        constraint.class_name == operators::class_of(method)
                            && constraint.arguments.first() == found.arguments.first()
                    }))
            {
                continue;
            }
            if found.is_method() || found.class_name.is_empty() {
                return error("a method of a type".to_string(), "signature");
            }
            let variable = found
                .arguments
                .first()
                .and_then(|argument| variables.iter().find(|(_, ty)| ty == argument))
                .map_or("_", |(variable, _)| variable.as_str());
            let needs = format!("`{}<{variable}>`", found.class_name);
            return error(needs, "`using` clause");
        }
        Ok(())
    }

    fn infer_identifier(&mut self, name: &str, span: Span) -> Result<Type, Diagnostic> {
        // The lowering has put it there; the generator reports it. Until then
        // nothing around it may be refused for what it would have been.
        if name.starts_with(numeric::UNSUPPORTED_PREFIX) {
            return Ok(Type::Dynamic);
        }
        if let Some(binding) = self.lookup(name).cloned() {
            self.note_trust(&binding);
            if !binding.constraints.is_empty() {
                // Referencing a constrained binding indirectly (a val,
                // a higher-order argument, ...) must carry its
                // constraints, or a bad instantiation would type-check
                // and crash at run time. Instantiate type + constraints
                // with shared fresh variables and record them so the
                // enclosing generalization (or the program-end settle)
                // checks them — e.g. `val f: (Boolean) => String =
                // display` (where `display` needs `Show`) now reports
                // the missing `Show<Boolean>` instance instead of
                // dropping the constraint and failing at runtime. A
                // still-free constraint variable is generalized rather
                // than rejected, so storing a polymorphic constrained
                // function in a `val` and calling it later still works.
                let (ty, constraints) = self.instantiate_binding_signature(&binding);
                self.require_methods(&constraints, span);
                self.require_instances(constraints, span);
                Ok(ty)
            } else {
                Ok(self.instantiate(&binding))
            }
        } else if let Some(stored) = resolve_module_selector_type(name) {
            let adopted = self.adopt_stored_type(&stored);
            Ok(self.instantiate_stored_type(&adopted))
        } else {
            Err(type_error(
                span,
                format!("undefined variable `{name}`{}", self.name_hint(name)),
            ))
        }
    }

    /// Get ready for the declarations of a block; returns what was known
    /// about those of the block around it.
    fn enter_block(&mut self, expressions: &[Expr]) -> HashSet<String> {
        let mut assigned = HashSet::default();
        if expressions
            .iter()
            .any(|expression| matches!(expression, Expr::VarDecl { mutable: true, .. }))
        {
            for expression in expressions {
                nullable::assigned_by_functions(expression, &mut assigned);
            }
        }
        std::mem::replace(&mut self.assigned_by_functions, assigned)
    }

    /// The type a function answers with that nothing declares.
    fn open_return_type(&mut self, body: &Expr) -> Type {
        let ty = self.fresh_var();
        if nullable::ends_in_null(body) {
            nullable(ty)
        } else {
            ty
        }
    }

    /// Check the body of a function, which runs at any later time.
    fn infer_function_body(&mut self, body: &Expr) -> Result<Type, Diagnostic> {
        let inside = Self::inside_function(&self.flow);
        let outside = std::mem::replace(&mut self.flow, inside);
        let result = self.infer_expr(body);
        self.flow = outside;
        result
    }

    /// The same for a function whose result is known: a `return` in it answers
    /// a value of that type.
    ///
    /// `named` are the type variables of its signature, which mean the same
    /// inside.
    fn infer_returning_body(
        &mut self,
        body: &Expr,
        result: &Type,
        named: &HashMap<String, Type>,
    ) -> Result<Type, Diagnostic> {
        if matches!(body, Expr::ExitTarget { .. }) {
            self.return_type = Some(result.clone());
        }
        let mut inside = self.signature_variables.clone();
        inside.extend(named.iter().map(|(name, ty)| (name.clone(), ty.clone())));
        let around = std::mem::replace(&mut self.signature_variables, inside);
        self.want(body, result);
        let ty = self.infer_function_body(body);
        self.signature_variables = around;
        ty
    }

    fn infer_expr(&mut self, expr: &Expr) -> Result<Type, Diagnostic> {
        let ty = self.infer_expr_type(expr)?;
        self.numeric.record(expr, &ty);
        self.note(expr, &ty);
        Ok(ty)
    }

    fn infer_expr_type(&mut self, expr: &Expr) -> Result<Type, Diagnostic> {
        match expr {
            Expr::Int { kind, .. } => Ok(match kind {
                IntLiteralKind::Byte => Type::UInt8,
                IntLiteralKind::UInt32 => Type::UInt32,
                IntLiteralKind::Int => Type::Int,
                IntLiteralKind::Long => Type::Int64,
                IntLiteralKind::UInt64 => Type::UInt64,
            }),
            Expr::Double { kind, .. } => Ok(match kind {
                FloatLiteralKind::Float => Type::Float32,
                FloatLiteralKind::Double => Type::Double,
            }),
            Expr::Bool { .. } => Ok(Type::Bool),
            Expr::String { .. } => Ok(Type::String),
            Expr::StringInterpolation { parts, .. } => {
                // Type-check every hole so a type error inside `#{ ... }` is
                // reported; any value is displayable, so the whole literal
                // is a `String`.
                for part in parts {
                    if let StringPart::Interpolation(hole) = part {
                        self.infer_expr(hole)?;
                    }
                }
                Ok(Type::String)
            }
            Expr::Null { .. } => Ok(nullable(self.fresh_var())),
            Expr::Unit { .. } => Ok(Type::Unit),
            Expr::Identifier { name, span } => {
                let ty = self.infer_identifier(name, *span)?;
                let known = self.scopes.iter().enumerate().rev();
                let known = known.map(|(at, scope)| (at, scope.get(name)));
                let known = known
                    .filter_map(|(at, binding)| Some((at, binding?)))
                    .next();
                let (at, binding) = known.unzip();
                let local = at.is_some_and(|at| at >= self.top_level_scopes);
                let generic = binding.is_some_and(|binding| !binding.generalized_vars.is_empty());
                let open_methods = binding
                    .is_some_and(|binding| binding.constraints.iter().any(Constraint::is_method));
                let builtin = binding.is_none_or(|binding| binding.builtin);
                let class_method =
                    binding.is_some_and(|binding| self.class_methods.contains(&binding.number));
                if let Some(uses) = &mut self.function_uses
                    && !self.uses_left_out
                    && matches!(ty, Type::Function(_, _))
                {
                    uses.push(RecordedUse {
                        enclosing_def: self.current_top_level_def.clone(),
                        name: name.clone(),
                        span: *span,
                        ty: ty.clone(),
                        generic,
                        constrained: false,
                        open_methods,
                        local,
                    });
                }
                if builtin {
                    self.numeric.mark_builtin(expr);
                }
                if class_method {
                    self.numeric.mark_class_method(expr);
                }
                Ok(self.present_here(expr, ty))
            }
            Expr::CompiledBinding { name, header, span } => {
                let scheme: StoredType = postcard::from_bytes(&header.scheme).map_err(|_| {
                    type_error(*span, format!("invalid binding signature for {name}"))
                })?;
                let scheme = self.adopt_stored_type(&scheme);
                let mutable = matches!(header.shape, klassic_syntax::BindingShape::Value(true, _));
                self.declare_stored(name.clone(), mutable, &scheme);
                Ok(Type::Unit)
            }
            Expr::ModuleHeader { name, .. } => {
                self.current_module = Some((**name).clone());
                Ok(Type::Unit)
            }
            Expr::Import {
                path,
                alias,
                members,
                excludes,
                span,
            } => {
                self.import_module_types(
                    path,
                    alias.as_ref().map(|alias| alias.as_str()),
                    members.as_ref().map(|members| members.as_slice()),
                    excludes,
                    *span,
                )?;
                Ok(Type::Unit)
            }
            Expr::TypeClassDeclaration {
                name,
                type_params,
                methods,
                ..
            } => {
                if self.scopes.len() > self.top_level_scopes {
                    self.declare_class(name, type_params, methods, expr.span())?;
                }
                Ok(Type::Unit)
            }
            Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                constraints,
                methods,
                private_to,
                span,
                ..
            } => {
                if self.scopes.len() > self.top_level_scopes {
                    self.register_instance(
                        class_name,
                        for_type_annotation,
                        constraints,
                        *span,
                        private_to.as_deref(),
                    )?;
                }
                let since = self.inferred_constraints.len();
                // Type-check each instance method against the class. Two checks:
                // (1) its body must match its declared return type, and (2) its
                // declared signature must match the class method signature
                // instantiated at the instance type — so an instance whose
                // method returns the wrong type
                // (`def compute(x: Boolean): Int = "not an int"`) or takes the
                // wrong type (`instance Compute<String> { def compute(x: Int) }`)
                // is rejected at compile time instead of crashing at runtime.
                // The method name itself is deliberately NOT declared in the
                // scratch scope: a class method called inside the body
                // (`show(p.name)`) must dispatch through the polymorphic class
                // method, not recurse into this instance's monomorphic one.
                let class_info = self.typeclasses.get(class_name.as_str()).cloned();
                for method in methods {
                    let Expr::DefDecl {
                        name: method_name,
                        details,
                        body,
                        span: method_span,
                        ..
                    } = method
                    else {
                        continue;
                    };
                    let DefDetails {
                        params,
                        param_annotations,
                        return_annotation,
                        ..
                    } = &**details;
                    self.push_scope();
                    let outer = self.promised.len();
                    let result = (|| {
                        let mut named = HashMap::default();
                        let head = self.instance_arguments(for_type_annotation, &mut named);
                        for parameter in &details.type_params {
                            named.insert(parameter.clone(), self.fresh_var());
                        }
                        let mut param_types = Vec::with_capacity(params.len());
                        for (index, param) in params.iter().enumerate() {
                            let ty = param_annotations
                                .get(index)
                                .and_then(|annotation| annotation.as_ref())
                                .map(|annotation| {
                                    self.parse_annotation_with_named_vars(annotation, &mut named)
                                })
                                .unwrap_or_else(|| self.fresh_var());
                            self.declare(param.clone(), false, ty.clone(), Vec::new(), Vec::new());
                            param_types.push(ty);
                        }
                        let return_type = return_annotation
                            .as_ref()
                            .map(|annotation| {
                                self.parse_annotation_with_named_vars(annotation, &mut named)
                            })
                            .unwrap_or_else(|| self.fresh_var());

                        // Substitute the complete instance head in one environment.
                        if let Some(info) = &class_info
                            && let Some(class_method) =
                                info.methods.iter().find(|m| &m.name == method_name)
                        {
                            let mut substitutions: HashMap<String, Type> = info
                                .type_params
                                .iter()
                                .cloned()
                                .zip(
                                    head.into_iter()
                                        .map(|ty| self.normalize_constraint_type(ty)),
                                )
                                .collect();
                            if class_method.type_params.len() != details.type_params.len() {
                                return Err(type_error(
                                    *method_span,
                                    "wrong number of method type parameters",
                                ));
                            }
                            for (parameter, actual) in
                                class_method.type_params.iter().zip(&details.type_params)
                            {
                                substitutions.insert(parameter.clone(), named[actual].clone());
                            }
                            for (name, ty) in &for_type_annotation.associated_types {
                                substitutions.insert(
                                    name.clone(),
                                    self.parse_annotation_with_named_vars(ty, &mut named),
                                );
                            }
                            let actual_bounds = self.build_constraints(
                                &details.constraints,
                                &mut named,
                                *method_span,
                            )?;
                            let mut declared_bounds =
                                generics::instantiate(&class_method.constraints, &substitutions);
                            self.expand_bounds(&mut declared_bounds);
                            self.promised.extend(declared_bounds.iter().cloned());
                            if actual_bounds.iter().any(|c| !declared_bounds.contains(c)) {
                                return Err(type_error(
                                    *method_span,
                                    "instance method requires an extra constraint",
                                ));
                            }
                            let expected = substitute_generics(&class_method.ty, &substitutions);
                            // Only compare when the class declares the member
                            // as a function; a non-function member type is a
                            // loose placeholder, not a signature to match.
                            if matches!(self.resolve(&expected), Type::Function(_, _)) {
                                let actual = Type::Function(
                                    param_types.clone(),
                                    Box::new(return_type.clone()),
                                );
                                self.unify(expected.clone(), actual.clone(), *method_span)?;
                                // Numeric widening is allowed at a call, but an instance
                                // must implement exactly the declared representation.
                                let (expected, actual) =
                                    (self.resolve(&expected), self.resolve(&actual));
                                if expected != actual
                                    && !self.mentions(&expected, |ty| matches!(ty, Type::Dynamic))
                                    && !self.mentions(&actual, |ty| matches!(ty, Type::Dynamic))
                                {
                                    return Err(type_error(
                                        *method_span,
                                        format!(
                                            "type mismatch: expected {}, found {}",
                                            display_type(&expected),
                                            display_type(&actual)
                                        ),
                                    ));
                                }
                            }
                        }

                        let mut given = self.build_constraints(constraints, &mut named, *span)?;
                        given.extend(self.build_constraints(
                            &details.constraints,
                            &mut named,
                            *method_span,
                        )?);
                        self.promised.extend(given.iter().cloned());
                        // (1) body vs declared return type.
                        let body_type = if self.restored_methods {
                            return_type.clone()
                        } else {
                            self.infer_returning_body(body, &return_type, &named)?
                        };
                        let body_type = self.fit(body, body_type, &return_type)?;
                        let result =
                            self.enforce_assignable(return_type, body_type, body.span())?;
                        let ty = Type::Function(param_types, Box::new(result));
                        self.instance_members.insert(
                            *method_span,
                            StoredType {
                                ty,
                                generalized_vars: vec![],
                                constraints: vec![],
                            },
                        );
                        self.discharge_constraints(since, &given, &named)?;
                        // It is called for every type the instance is for.
                        self.require_written_signature(method_name, &named, &[], &[], *method_span)
                    })();
                    self.promised.truncate(outer);
                    self.pop_scope();
                    result?;
                }
                Ok(Type::Unit)
            }
            Expr::TheoremDeclaration {
                name,
                params,
                param_annotations,
                proposition,
                body,
                ..
            } => {
                let proof_type = self
                    .lookup(name)
                    .map(|binding| self.resolve(&binding.ty))
                    .unwrap_or_else(|| self.proof_binding_type(param_annotations));
                let param_types = match proof_type {
                    Type::Function(param_types, _) => param_types,
                    Type::Prop => Vec::new(),
                    _ => unreachable!("proof bindings are always proposition-shaped"),
                };
                self.push_scope();
                for (param, param_type) in params.iter().zip(param_types.iter()) {
                    self.declare_mono(param.clone(), false, param_type.clone());
                }
                let proposition_type = self.infer_expr(proposition)?;
                self.unify(Type::Bool, proposition_type, proposition.span())?;
                let body_type = self.infer_expr(body)?;
                match self.resolve(&body_type) {
                    Type::Unit => {}
                    other => {
                        self.unify(Type::Prop, other, body.span())?;
                        if !self.proof_body_matches_proposition(body, proposition) {
                            return Err(type_error(
                                body.span(),
                                "proof body does not establish declared proposition".to_string(),
                            ));
                        }
                    }
                }
                self.pop_scope();
                self.assign_declared_binding(
                    name,
                    if param_types.is_empty() {
                        Type::Prop
                    } else {
                        Type::Function(
                            param_types
                                .iter()
                                .map(|param| self.resolve(param))
                                .collect(),
                            Box::new(Type::Prop),
                        )
                    },
                );
                Ok(Type::Unit)
            }
            Expr::AxiomDeclaration {
                name,
                params,
                param_annotations,
                proposition,
                ..
            } => {
                let proof_type = self
                    .lookup(name)
                    .map(|binding| self.resolve(&binding.ty))
                    .unwrap_or_else(|| self.proof_binding_type(param_annotations));
                let param_types = match proof_type {
                    Type::Function(param_types, _) => param_types,
                    Type::Prop => Vec::new(),
                    _ => unreachable!("proof bindings are always proposition-shaped"),
                };
                self.push_scope();
                for (param, param_type) in params.iter().zip(param_types.iter()) {
                    self.declare_mono(param.clone(), false, param_type.clone());
                }
                let proposition_type = self.infer_expr(proposition)?;
                self.unify(Type::Bool, proposition_type, proposition.span())?;
                self.pop_scope();
                self.assign_declared_binding(
                    name,
                    if param_types.is_empty() {
                        Type::Prop
                    } else {
                        Type::Function(
                            param_types
                                .iter()
                                .map(|param| self.resolve(param))
                                .collect(),
                            Box::new(Type::Prop),
                        )
                    },
                );
                Ok(Type::Unit)
            }
            Expr::PegRuleBlock { .. } | Expr::TypeAlias { .. } => Ok(Type::Unit),
            Expr::EnumDeclaration { .. } => {
                validate_enum_name(expr)?;
                self.register_enum_declaration(expr);
                Ok(Type::Unit)
            }
            Expr::Match {
                scrutinee,
                arms,
                span,
            } => {
                let scrutinee_type = self.infer_expr(scrutinee)?;
                let mut arm_type = self.fresh_var();
                let mut bodies = Vec::with_capacity(arms.len());
                let mut null_taken = false;
                let mut subject = self.place(scrutinee);
                let mut end: Option<nullable::Flow> = None;
                for arm in arms {
                    let mut before = self.flow.clone();
                    let is_null =
                        matches!(arm.pattern, klassic_syntax::Pattern::LiteralNull { .. });
                    if is_null {
                        self.reject_vain_test(scrutinee, &scrutinee_type, arm.pattern.span())?;
                        let null = nullable(self.fresh_var());
                        self.compare(scrutinee_type.clone(), null, arm.span)?;
                    }
                    let matched = self.matched_type(&arm.pattern, &scrutinee_type, null_taken);
                    if !is_null && !matches!(matched, Type::Nullable(_)) {
                        self.flow.assume_present(&subject);
                    }
                    self.push_scope();
                    self.declare_pattern_bindings(&arm.pattern, &matched)?;
                    if let Some(guard) = &arm.guard {
                        self.check_match_guard(guard, &mut before, &mut subject)?;
                    }
                    let body_type = self.infer_expr(&arm.body)?;
                    self.pop_scope();
                    bodies.push((&arm.body, body_type));
                    null_taken |= is_null && arm.guard.is_none();
                    let after = std::mem::replace(&mut self.flow, before);
                    end = Some(match end {
                        Some(end) => end.meet(after),
                        None => after,
                    });
                }
                if let Some(end) = end {
                    self.flow = end;
                }
                let bodies = self.fit_siblings(bodies)?;
                for (body, body_type) in &bodies {
                    // Point a cross-arm type mismatch at the conflicting body
                    // expression, not at the start of the arm's pattern.
                    arm_type = self
                        .join(arm_type, body_type.clone(), body.span())
                        .map_err(|error| self.blame_branch(expr, bodies.iter().cloned(), error))?;
                }
                self.check_match_coverage(&scrutinee_type, arms, *span)?;
                Ok(self.resolve(&arm_type))
            }
            Expr::ExtensionDeclaration {
                type_params,
                this_name,
                receiver_type,
                methods,
                span,
                ..
            } => {
                self.in_extension = true;
                let result = self.infer_extension_declaration(
                    type_params,
                    this_name,
                    receiver_type,
                    methods,
                    *span,
                );
                self.in_extension = false;
                self.uses_left_out = false;
                result
            }
            Expr::RecordDeclaration {
                name,
                type_params,
                fields,
                ..
            } => {
                let schema = self.record_schema_from_fields(type_params, fields);
                self.record_schemas.insert(name.clone(), schema);
                Ok(Type::Unit)
            }
            Expr::RecordLiteral { fields, .. } => {
                let mut row = Type::RowEmpty;
                for (name, value) in fields.iter().rev() {
                    let value_type = self.infer_expr(value)?;
                    row = Type::RowExtend(
                        name.clone(),
                        Box::new(self.resolve(&value_type)),
                        Box::new(row),
                    );
                }
                Ok(Type::StructuralRecord(Box::new(row)))
            }
            Expr::VarDecl {
                mutable,
                name,
                annotation,
                value,
                span,
            } => {
                let constraints_before = self.inferred_constraints.len();
                let declared = annotation.as_ref().map(|annotation| {
                    let mut named = self.signature_variables.clone();
                    self.parse_annotation_with_named_vars(annotation, &mut named)
                });
                if let Some(declared) = &declared {
                    self.want(value, declared);
                }
                let value_type = self.infer_expr(value)?;
                let final_type = if let Some(declared) = declared {
                    let value_type = self.fit(value, value_type, &declared)?;
                    // Point a declared-vs-value mismatch at the value, not at
                    // the start of the `val`/`mutable` keyword.
                    self.enforce_assignable(declared, value_type, value.span())?
                } else {
                    value_type
                };
                let final_type = self.resolve(&final_type);
                let (final_type, generalized_vars, constraints) = if *mutable
                    || (!matches!(value.as_ref(), Expr::Lambda { .. })
                        && self.holds_array(&final_type))
                    || (matches!(value.as_ref(), Expr::Call { .. })
                        && self.inferred_constraints[constraints_before..]
                            .iter()
                            .any(|needed| self.typeclasses.contains_key(&needed.class_name)))
                {
                    // Mutable bindings don't generalize, and neither does an
                    // array, which every use can change; any operator
                    // constraints they introduced settle at program end. The
                    // result of `zero()` is one value of one type, too, which
                    // some use of it says.
                    (final_type, Vec::new(), Vec::new())
                } else {
                    self.generalize_with_operator_constraints(
                        constraints_before,
                        &final_type,
                        Vec::new(),
                        *span,
                    )?
                };
                if annotation.is_none()
                    && let Some(locals) = &mut self.inferred_locals
                {
                    locals.push((name.clone(), *span, final_type.clone()));
                }
                if annotation.is_none()
                    && let Some(types) = &mut self.variable_types
                {
                    types.push(RecordedUse {
                        enclosing_def: self.current_top_level_def.clone(),
                        name: name.clone(),
                        span: *span,
                        ty: final_type.clone(),
                        generic: !*mutable,
                        constrained: false,
                        open_methods: false,
                        local: false,
                    });
                }
                self.declare(
                    name.clone(),
                    *mutable,
                    final_type,
                    generalized_vars,
                    constraints,
                );
                Ok(Type::Unit)
            }
            Expr::DefDecl {
                name,
                details,
                body,
                span,
            } => {
                let DefDetails {
                    operator: _,
                    evidence_owner: _,
                    deprecated: _,
                    test: _,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                } = &**details;
                reject_duplicate_params(params, *span)?;
                let mut named = HashMap::default();
                // Seed the annotation parser with the explicit type
                // parameters so a bare `<a>` name is a type variable, like
                // enums/records/extensions. Without this only the `'a` form
                // became a variable and `def id<a>(x: a): a` treated `a` as a
                // concrete type, so `id(5)` failed to unify.
                for type_param in type_params {
                    named
                        .entry(type_param.clone())
                        .or_insert_with(|| self.fresh_var());
                }
                // Reuse the block-level predeclaration's variables when
                // one exists, so forward calls already checked against
                // them constrain this definition.
                let predeclared = self.predeclared_defs.remove(name);
                let was_predeclared = predeclared.is_some();
                let (mut param_types, return_type) = if let Some((params, ret)) = predeclared {
                    // The type variables of the `where` clause and of the body
                    // are those of the signature.
                    let written = param_annotations
                        .iter()
                        .map(Option::as_ref)
                        .zip(params.iter())
                        .chain(std::iter::once((return_annotation.as_ref(), &ret)));
                    for (annotation, ty) in written {
                        if let Some(annotation) = annotation {
                            let named =
                                self.parse_annotation_with_named_vars(annotation, &mut named);
                            self.unify(ty.clone(), named, annotation.span)?;
                        }
                    }
                    (params, ret)
                } else {
                    let param_types = param_annotations
                        .iter()
                        .map(|annotation| {
                            annotation
                                .as_ref()
                                .map(|annotation| {
                                    self.parse_annotation_with_named_vars(annotation, &mut named)
                                })
                                .unwrap_or_else(|| self.fresh_var())
                        })
                        .collect::<Vec<_>>();
                    let return_type = return_annotation
                        .as_ref()
                        .map(|annotation| {
                            self.parse_annotation_with_named_vars(annotation, &mut named)
                        })
                        .unwrap_or_else(|| self.open_return_type(body));
                    (param_types, return_type)
                };
                if param_types.len() < params.len() {
                    param_types.resize_with(params.len(), || self.fresh_var());
                }
                let resolved_constraints =
                    self.build_constraints(constraints, &mut named, *span)?;
                let function_type =
                    Type::Function(param_types.clone(), Box::new(return_type.clone()));
                self.push_scope();
                self.declare(
                    name.clone(),
                    false,
                    function_type.clone(),
                    Vec::new(),
                    resolved_constraints.clone(),
                );
                for (param, ty) in params.iter().zip(param_types.iter()) {
                    self.declare(param.clone(), false, ty.clone(), Vec::new(), Vec::new());
                }
                let constraints_before = self.inferred_constraints.len();
                let outside = self.promised.len();
                self.promised.extend(resolved_constraints.iter().cloned());
                let body_type = if self.skims(expr, &param_types, &return_type) {
                    Ok(return_type.clone())
                } else {
                    self.infer_returning_body(body, &return_type, &named)
                };
                self.promised.truncate(outside);
                let body_type = body_type?;
                self.pop_scope();

                // Point a return-type mismatch at the body expression, not at
                // the start of the `def` keyword.
                let body_type = self.fit(body, body_type, &return_type)?;
                let resolved_return =
                    self.enforce_assignable(return_type, body_type, body.span())?;
                let resolved_params = param_types
                    .into_iter()
                    .map(|param| self.resolve(&param))
                    .collect();
                let final_type =
                    Type::Function(resolved_params, Box::new(self.resolve(&resolved_return)));
                // The block-level predeclaration left a monomorphic
                // binding whose variables would otherwise count as
                // environment-bound and block generalization — drop it
                // before quantifying; the final declaration replaces it.
                if was_predeclared {
                    self.remove_binding(name);
                }
                // Fold operator constraints inferred from this body into the
                // generalized signature (`forall a: Plus. (a, a) -> a`).
                let written = resolved_constraints.clone();
                let (final_type, generalized_vars, resolved_constraints) = self
                    .generalize_with_operator_constraints(
                        constraints_before,
                        &final_type,
                        resolved_constraints,
                        *span,
                    )?;
                let trusted = self.lookup(name).map(|binding| binding.number);
                let trusted = trusted.and_then(|number| self.trusted_signatures.remove(&number));
                let declared = self.variables_in(&named, |variable| {
                    type_params.iter().any(|param| param == variable)
                });
                // The parameters of an extension belong to its receiver, which a
                // method may ask more of: `unzip` is for lists of pairs.
                let is_method = name.starts_with(numeric::METHOD_FUNCTION);
                if !is_method {
                    self.require_open_variables(name, &declared, *span)?;
                }
                if trusted == Some(true) && !is_method {
                    self.require_written_signature(
                        name,
                        &named,
                        &written,
                        &resolved_constraints,
                        *span,
                    )?;
                }
                self.declare(
                    name.clone(),
                    false,
                    final_type,
                    generalized_vars,
                    resolved_constraints,
                );
                Ok(Type::Unit)
            }
            Expr::Lambda {
                params,
                param_annotations,
                body,
                span,
            } => {
                reject_duplicate_params(params, *span)?;
                let mut named = self.signature_variables.clone();
                let mut param_types = param_annotations
                    .iter()
                    .map(|annotation| {
                        annotation
                            .as_ref()
                            .map(|annotation| {
                                self.parse_annotation_with_named_vars(annotation, &mut named)
                            })
                            .unwrap_or_else(|| self.fresh_var())
                    })
                    .collect::<Vec<_>>();
                if param_types.len() < params.len() {
                    param_types.resize_with(params.len(), || self.fresh_var());
                }
                self.push_scope();
                for (param, ty) in params.iter().zip(param_types.iter()) {
                    self.declare(param.clone(), false, ty.clone(), Vec::new(), Vec::new());
                }
                let body_type = self.infer_function_body(body)?;
                self.pop_scope();
                let resolved_params = param_types
                    .into_iter()
                    .map(|param| self.resolve(&param))
                    .collect();
                Ok(Type::Function(
                    resolved_params,
                    Box::new(self.resolve(&body_type)),
                ))
            }
            Expr::Assign {
                name, value, span, ..
            } => {
                let Some(binding) = self.lookup(name).cloned() else {
                    return Err(type_error(
                        *span,
                        format!("undefined variable `{name}`{}", self.name_hint(name)),
                    ));
                };
                if !binding.mutable {
                    return Err(type_error(
                        *span,
                        format!("cannot assign to immutable binding `{name}`"),
                    ));
                }
                self.want(value, &binding.ty);
                let value_type = self.infer_expr(value)?;
                let value_type = self.fit(value, value_type, &binding.ty)?;
                self.enforce_assignable(binding.ty.clone(), value_type.clone(), *span)?;
                self.assigned(name, &value_type);
                // An assignment is done for its effect. Giving it the assigned
                // value's type meant two `match` arms that both end in one
                // disagreed unless the values happened to share a type, which
                // forced a throwaway value at the end of every arm written for
                // effect.
                Ok(Type::Unit)
            }
            Expr::Unary {
                op,
                expr: operand,
                span,
            } => {
                let inner = self.infer_expr(operand)?;
                match op {
                    klassic_syntax::UnaryOp::Not => {
                        self.unify(Type::Bool, inner, *span)?;
                        Ok(Type::Bool)
                    }
                    klassic_syntax::UnaryOp::Narrow(_) | klassic_syntax::UnaryOp::Present => {
                        Ok(inner)
                    }
                    klassic_syntax::UnaryOp::Plus | klassic_syntax::UnaryOp::Minus => {
                        if matches!(op, klassic_syntax::UnaryOp::Minus)
                            && let Some(result) = self.infer_own_negation(&inner, expr)?
                        {
                            return Ok(result);
                        }
                        match self.resolve(&inner) {
                            Type::Var(id)
                                if self.leave_operator_open(&inner, operators::NEGATE, *span) =>
                            {
                                Ok(Type::Var(id))
                            }
                            Type::Var(id) => {
                                let constraint = Constraint::of_class("Num", vec![Type::Var(id)]);
                                if !self.inferred_constraints.contains(&constraint) {
                                    self.inferred_constraints.push(constraint);
                                }
                                Ok(Type::Var(id))
                            }
                            // A literal waits to see whether a signed type takes it.
                            other
                                if matches!(op, klassic_syntax::UnaryOp::Minus)
                                    && numeric::is_unsigned(&other) =>
                            {
                                Err(type_error(
                                    *span,
                                    format!("{} has no negative values", display_type(&other)),
                                ))
                            }
                            other if other.is_numeric() || other.is_dynamic_like() => {
                                if matches!(op, klassic_syntax::UnaryOp::Minus) {
                                    self.numeric.negate_literal(operand);
                                }
                                Ok(other)
                            }
                            other => {
                                self.reject_null(&other, operand.span())?;
                                Err(type_error(*span, "unary numeric operator expects a number"))
                            }
                        }
                    }
                }
            }
            Expr::Binary { lhs, op, rhs, span } => {
                use klassic_syntax::BinaryOp;
                let left = self.infer_expr(lhs)?;
                let right = if matches!(op, BinaryOp::LogicalAnd | BinaryOp::LogicalOr) {
                    // The right side is only reached after one of the answers.
                    let skipped = self.flow.clone();
                    self.assume(lhs, matches!(op, BinaryOp::LogicalAnd));
                    let right = self.infer_expr(rhs)?;
                    self.meet_flow(skipped);
                    right
                } else {
                    self.infer_expr(rhs)?
                };
                let is_text = matches!(op, BinaryOp::Add)
                    && (matches!(self.resolve(&left), Type::String)
                        || matches!(self.resolve(&right), Type::String));
                if !matches!(op, BinaryOp::Equal | BinaryOp::NotEqual) && !is_text {
                    self.reject_null(&left, lhs.span())?;
                    self.reject_null(&right, rhs.span())?;
                }
                if let Some(result) = self.infer_own_operator(&left, *op, rhs, &right, expr)? {
                    return Ok(result);
                }
                // How far to shift is an `Int`, whatever is shifted.
                let (left, right) = if op.is_shift() {
                    (left, right)
                } else {
                    let right = self.fit_sibling(rhs, right, &left)?;
                    (self.fit_sibling(lhs, left, &right)?, right)
                };
                match op {
                    BinaryOp::Long(_) | BinaryOp::ULong(_) => self.unify(left, right, *span),
                    BinaryOp::Add | BinaryOp::Subtract | BinaryOp::Multiply | BinaryOp::Divide => {
                        if is_text {
                            return Ok(Type::String);
                        }
                        if matches!(op, BinaryOp::Multiply)
                            && self.resolve(&left) == Type::String
                            && self.resolve(&right).is_numeric()
                        {
                            let message = "a text is repeated by `text.repeat(n)`";
                            return Err(type_error(*span, message.to_string()));
                        }
                        let lists = matches!(self.resolve(&left), Type::List(_))
                            && matches!(self.resolve(&right), Type::List(_));
                        let unified = if lists && matches!(op, BinaryOp::Add) {
                            self.join(left.clone(), right.clone(), *span)?
                        } else {
                            self.unify(left.clone(), right.clone(), *span)?
                        };
                        match self.resolve(&unified) {
                            // `+` puts one list behind another.
                            Type::List(element) if matches!(op, BinaryOp::Add) => {
                                self.require_same_numbers(&left, &right, *span)?;
                                Ok(Type::List(element))
                            }
                            // Operands stay an unresolved variable: instead of
                            // eagerly defaulting to Int, record an operator
                            // constraint so the enclosing `def` generalizes over
                            // a `Num` / `Plus` type. `+` also accepts strings.
                            Type::Var(id) => {
                                let method = operators::method_of(*op).unwrap_or_default();
                                if self.leave_operator_open(&Type::Var(id), method, *span) {
                                    return Ok(Type::Var(id));
                                }
                                let class_name = operators::class_of(method);
                                let constraint =
                                    Constraint::of_class(class_name, vec![Type::Var(id)]);
                                if !self.inferred_constraints.contains(&constraint) {
                                    self.inferred_constraints.push(constraint);
                                }
                                Ok(Type::Var(id))
                            }
                            other if other.is_numeric() || other.is_dynamic_like() => Ok(other),
                            other => Err(type_error(
                                *span,
                                format!(
                                    "arithmetic operator requires a numeric type, but got {}{}",
                                    display_type(&other),
                                    operators::hint(&other, *op)
                                ),
                            )),
                        }
                    }
                    BinaryOp::Shift(_) => Ok(left),
                    BinaryOp::OrElse | BinaryOp::IfPresent => Err(type_error(
                        *span,
                        "`??` and `?.` have to be written out by `klassic-rewrite` first",
                    )),
                    BinaryOp::ShiftLeft | BinaryOp::ShiftRight => {
                        if self.has_integral_bound(&left) {
                            self.unify(Type::Int, right, rhs.span())?;
                            return Ok(left);
                        }
                        let resolved = self.default_unresolved_type(left, Type::Int);
                        if !resolved.is_integral() && !resolved.is_dynamic_like() {
                            return Err(type_error(*span, "shift operator expects integers"));
                        }
                        self.unify(Type::Int, right, rhs.span())?;
                        Ok(resolved)
                    }
                    BinaryOp::BitAnd | BinaryOp::BitOr | BinaryOp::BitXor | BinaryOp::Remainder => {
                        let unified = self.unify(left, right, *span)?;
                        if self.has_integral_bound(&unified) {
                            return Ok(unified);
                        }
                        let resolved = self.default_unresolved_type(unified, Type::Int);
                        if resolved.is_integral() || resolved.is_dynamic_like() {
                            Ok(resolved)
                        } else {
                            Err(type_error(
                                *span,
                                if matches!(op, BinaryOp::Remainder) {
                                    "`%` expects integers"
                                } else {
                                    "bitwise operator expects integers"
                                },
                            ))
                        }
                    }
                    BinaryOp::LogicalAnd | BinaryOp::LogicalOr => {
                        self.unify(Type::Bool, left, *span)?;
                        self.unify(Type::Bool, right, *span)?;
                        Ok(Type::Bool)
                    }
                    BinaryOp::Less
                    | BinaryOp::LessEqual
                    | BinaryOp::Greater
                    | BinaryOp::GreaterEqual => {
                        let unified = self.unify(left, right, *span)?;
                        if matches!(self.resolve(&unified), Type::Var(_)) {
                            self.leave_operator_open(&unified, operators::COMPARE, *span);
                        }
                        Ok(Type::Bool)
                    }
                    BinaryOp::Equal | BinaryOp::NotEqual => {
                        if matches!(rhs.as_ref(), Expr::Null { .. }) {
                            self.reject_vain_test(lhs, &left, *span)?;
                        } else if matches!(lhs.as_ref(), Expr::Null { .. }) {
                            self.reject_vain_test(rhs, &right, *span)?;
                        }
                        self.compare(left, right, *span)?;
                        Ok(Type::Bool)
                    }
                }
            }
            Expr::Call {
                type_args,
                callee,
                arguments,
                span,
            } => {
                if self.method_calls.is_some()
                    && let Some(result) = self.index_operator(expr, callee, arguments)?
                {
                    return Ok(result);
                }
                if self.method_calls.is_some()
                    && let Some(result) = self.dot_operator(expr, callee, arguments)?
                {
                    return Ok(result);
                }
                let noun = self.call_target_noun(callee);
                if let Expr::Identifier { name, .. } = callee.as_ref()
                    && let Some(binding) = self.lookup(name).cloned()
                    && !binding.constraints.is_empty()
                {
                    self.note_trust(&binding);
                    let (callee_type, constraints) = self.instantiate_binding_signature(&binding);
                    if !type_args.is_empty() {
                        let Some(head) = constraints.first().filter(|_| self.is_class_method(name))
                        else {
                            return Err(type_error(*span, "expected a typeclass method"));
                        };
                        if type_args.len() != head.arguments.len() {
                            return Err(type_error(
                                *span,
                                "incorrect number of explicit type arguments",
                            ));
                        }
                        let mut named = HashMap::default();
                        for (arg, expected) in type_args.iter().zip(&head.arguments) {
                            let actual = self.parse_annotation_with_named_vars(arg, &mut named);
                            self.unify(expected.clone(), actual, arg.span)?;
                        }
                    }
                    self.numeric.record(callee, &callee_type);
                    if self.is_class_method(name) {
                        self.numeric.mark_class_method(callee);
                    }
                    let local = self.is_local(name);
                    if let Some(uses) = &mut self.function_uses
                        && !self.uses_left_out
                    {
                        uses.push(RecordedUse {
                            enclosing_def: self.current_top_level_def.clone(),
                            name: name.clone(),
                            span: callee.span(),
                            ty: callee_type.clone(),
                            generic: true,
                            constrained: constraints
                                .iter()
                                .any(|constraint| !constraint.is_method()),
                            open_methods: constraints.iter().any(Constraint::is_method),
                            local,
                        });
                    }
                    self.answer_as_wanted(expr, &callee_type, *span)?;
                    let result = self
                        .infer_call(callee_type, arguments, *span, &noun)
                        .map_err(|error| {
                            self.name_with_by(error, callee, arguments.len(), *span)
                        })?;
                    self.require_methods(&constraints, *span);
                    self.solve_open_methods()?;
                    // The mistake is in this call, not where the function
                    // came to need the instance.
                    let mut required = constraints.clone();
                    for constraint in &mut required {
                        constraint.origin = None;
                    }
                    self.ensure_constraints_satisfied(&required, *span)?;
                    // What the call leaves open is up to the function around it.
                    let open = constraints
                        .iter()
                        .map(|constraint| self.resolve_constraint(constraint))
                        .filter(|open| open.arguments.iter().any(|ty| !free_vars(ty).is_empty()))
                        .collect();
                    self.require_instances(open, *span);
                    return Ok(self.resolve(&result));
                }
                // `assertResult(5)(x)`: the two sides are equals, so a literal
                // on either takes the type of the other.
                if let Expr::Call {
                    callee: function,
                    arguments: expected,
                    ..
                } = callee.as_ref()
                    && let Expr::Identifier { name, .. } = function.as_ref()
                    && name == "assertResult"
                    && self.lookup(name).is_some_and(|binding| binding.builtin)
                    && let ([expected], [actual]) = (expected.as_slice(), arguments.as_slice())
                {
                    let sides = self.infer_siblings([expected, actual].into_iter())?;
                    self.compare(sides[0].1.clone(), sides[1].1.clone(), *span)?;
                    return Ok(Type::Unit);
                }
                // The body of an `extern`: the declaration around it says
                // the types, which the parser has checked.
                if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "__extern") {
                    for argument in arguments {
                        self.infer_expr(argument)?;
                    }
                    return Ok(self.fresh_var());
                }
                // One of the calls of `std.net`: numbers in, a number out.
                if matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "__net") {
                    for argument in arguments {
                        self.infer_expr(argument)?;
                    }
                    return Ok(Type::Int64);
                }
                if matches!(callee.as_ref(), Expr::FieldAccess { .. }) {
                    self.called_with = Some(arguments.len());
                }
                let method = match callee.as_ref() {
                    Expr::Identifier { name, span } => {
                        self.overloaded_method(name, arguments, *span)?
                    }
                    _ => None,
                };
                let callee_type = match method {
                    Some(ty) => {
                        self.numeric.record(callee, &ty);
                        self.numeric.mark_class_method(callee);
                        ty
                    }
                    None => self
                        .infer_expr(callee)
                        .map_err(|error| habits::curried_call(error, callee, arguments))?,
                };
                if let (Expr::Identifier { name, .. }, [indexed, at]) =
                    (callee.as_ref(), arguments.as_slice())
                    && name == "Array#get"
                {
                    return self.infer_index(callee_type, indexed, at, *span);
                }
                self.answer_as_wanted(expr, &callee_type, *span)?;
                if let Some(wanted) = self.wanted_of(expr)
                    && self.is_constructor(callee, arguments, &wanted)
                    && let Type::Function(_, made) = self.resolve(&callee_type)
                {
                    self.make_as_wanted(&made, Some(wanted));
                }
                if let Some(result) =
                    self.infer_arranged_call(expr, callee, &callee_type, arguments)?
                {
                    return Ok(result);
                }
                let result = self
                    .infer_call(callee_type.clone(), arguments, *span, &noun)
                    .map_err(|error| self.name_with_by(error, callee, arguments.len(), *span))?;
                self.solve_open_methods()?;
                self.reject_null_arguments(callee, &callee_type, arguments)?;
                self.refine_numeric_call(callee, arguments, result, *span)
            }
            Expr::FieldAccess {
                target,
                field,
                span,
            } => {
                let called_with = self.called_with.take();
                // `M.member` where `M` is an aliased module import: the
                // import declared `M#member` bindings, so dot access on
                // an otherwise-unbound identifier resolves through them
                // (parity with the native backend's rewrite).
                if let Expr::Identifier { name, .. } = target.as_ref()
                    && self.lookup(name).is_none()
                    && let Some(binding) = self.lookup(&format!("{name}#{field}")).cloned()
                {
                    return Ok(self.instantiate(&binding));
                }
                let target_type = self.infer_expr(target)?;
                self.note_members(*span, &target_type);
                if let Some(arguments) = called_with
                    && let Some(method_type) =
                        self.open_method_type(&target_type, field, arguments, *span)?
                {
                    self.select_method(None);
                    return Ok(method_type);
                }
                if tuple_position(field).is_some()
                    && matches!(self.resolve(&target_type), Type::Var(_))
                {
                    let part = self.fresh_var();
                    self.require_member(target_type, field, part.clone(), *span);
                    return Ok(part);
                }
                // `text.indexOf(part, from)`.
                if field == "indexOf"
                    && called_with == Some(2)
                    && matches!(self.resolve(&target_type), Type::String)
                {
                    self.select_method(None);
                    let params = vec![Type::String, Type::Int];
                    return Ok(Type::Function(params, Box::new(Type::Int)));
                }
                let ty = self.member_type(&target_type, field, *span, true)?;
                Ok(self.present_here(expr, ty))
            }
            Expr::ExitTarget { kind, body, .. } => {
                let target = match kind {
                    ExitKind::Return => self.return_type.take().unwrap_or_else(|| self.fresh_var()),
                    ExitKind::Break | ExitKind::Continue => Type::Unit,
                };
                self.exits.push((*kind, target.clone()));
                self.forget_assigned_in(&[body]);
                let before = self.flow.clone();
                let body_type = self.infer_expr(body);
                self.flow = before;
                self.exits.pop();
                let body_type = body_type?;
                if *kind != ExitKind::Return {
                    return Ok(Type::Unit);
                }
                let body_type = self.fit(body, body_type, &target)?;
                self.enforce_assignable(target, body_type, body.span())
            }
            // Nothing comes after it, so it can stand for a value of any type.
            Expr::Exit { kind, value, .. } => {
                let ty = self.infer_expr(value)?;
                let target = self
                    .exits
                    .iter()
                    .rev()
                    .find(|(target, _)| target == kind)
                    .map(|(_, ty)| ty.clone());
                if let Some(target) = target {
                    let ty = self.fit(value, ty, &target)?;
                    self.enforce_assignable(target, ty, value.span())?;
                }
                self.end_flow();
                Ok(self.fresh_var())
            }
            Expr::Cleanup {
                using,
                body,
                cleanup,
                span: _,
            } => {
                let mut before = self.flow.clone();
                let body_type = self.infer_expr(body)?;
                // It also runs when the body stops halfway.
                std::mem::swap(&mut self.flow, &mut before);
                self.forget_assigned_in(&[body]);
                let result = self.infer_expr(cleanup)?;
                if *using {
                    self.enforce_assignable(Type::Unit, result, cleanup.span())
                        .map_err(|_| {
                            type_error(
                                cleanup.span(),
                                "resource cleanup requires Disposable.dispose returning Unit",
                            )
                        })?;
                }
                self.flow = before;
                self.forget_assigned_in(&[cleanup]);
                Ok(self.resolve(&body_type))
            }
            Expr::NamedArgument { name, span, .. } => Err(type_error(
                *span,
                format!(
                    "`{name} =` names a parameter, but what is called here has no \
                     known parameter names; an assignment goes in braces: `{{ {name} = ... }}`"
                ),
            )),
            Expr::RecordConstructor {
                name,
                arguments,
                span,
            } => {
                let wanted = self.wanted_of(expr);
                self.infer_record_constructor(name, arguments, wanted, *span)
            }
            Expr::ListLiteral { elements, .. } => {
                let mut element_type = self.fresh_var();
                for (element, ty) in self.infer_siblings(elements.iter())? {
                    let joined = self.join(element_type, ty, element.span());
                    element_type = joined.map_err(|mut error| {
                        if error.message.starts_with("type mismatch: ")
                            && !error.message.contains("; ")
                        {
                            error.message += "; all elements of a list have one type";
                        }
                        error
                    })?;
                }
                Ok(Type::List(Box::new(self.resolve(&element_type))))
            }
            Expr::MapLiteral { entries, .. } => {
                let mut key_type = self.fresh_var();
                let mut value_type = self.fresh_var();
                let keys = self.infer_siblings(entries.iter().map(|(key, _)| key))?;
                let values = self.infer_siblings(entries.iter().map(|(_, value)| value))?;
                for ((key, inferred_key), (value, inferred_value)) in keys.into_iter().zip(values) {
                    key_type = self.join(key_type, inferred_key, key.span())?;
                    value_type = self.join(value_type, inferred_value, value.span())?;
                }
                Ok(Type::Map(
                    Box::new(self.resolve(&key_type)),
                    Box::new(self.resolve(&value_type)),
                ))
            }
            Expr::SetLiteral { elements, .. } => {
                let mut element_type = self.fresh_var();
                for (element, inferred) in self.infer_siblings(elements.iter())? {
                    element_type = self.join(element_type, inferred, element.span())?;
                }
                Ok(Type::Set(Box::new(self.resolve(&element_type))))
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                let condition_type = self.infer_expr(condition)?;
                self.unify(Type::Bool, condition_type, condition.span())?;
                let mut other = self.flow.clone();
                self.assume(condition, true);
                let then_type = self.infer_expr(then_branch)?;
                std::mem::swap(&mut self.flow, &mut other);
                self.assume(condition, false);
                if let Some(branch) = else_branch {
                    let else_type = self.infer_expr(branch)?;
                    self.meet_flow(other);
                    if is_present_test(expr) && self.resolve(&then_type) == Type::Unit {
                        return Ok(Type::Unit);
                    }
                    let else_type = self.fit_sibling(branch, else_type, &then_type)?;
                    let then_type = self.fit_sibling(then_branch, then_type, &else_type)?;
                    // Reported at the else branch, which is the one the reader
                    // has to change. The whole `if`'s span points at the
                    // keyword -- often several lines above, since `else` may
                    // start a continuation line -- while a list and a `match`
                    // both name the offending element.
                    // Unless the type of the whole `if` is declared: then it is
                    // the first branch that is not of this type.
                    self.join(then_type.clone(), else_type.clone(), branch.span())
                        .map_err(|error| {
                            let branches = [(&**then_branch, then_type), (&**branch, else_type)];
                            self.blame_branch(expr, branches, error)
                        })
                } else {
                    self.meet_flow(other);
                    Ok(Type::Unit)
                }
            }
            Expr::While {
                condition, body, ..
            } => {
                self.forget_assigned_in(&[condition, body]);
                let condition_type = self.infer_expr(condition)?;
                self.unify(Type::Bool, condition_type, condition.span())?;
                let before = self.flow.clone();
                self.assume(condition, true);
                let _ = self.infer_expr(body)?;
                self.flow = before;
                self.assume(condition, false);
                Ok(Type::Unit)
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                ..
            } => {
                let iterable_type = self.infer_expr(iterable)?;
                self.reject_null(&iterable_type, iterable.span())?;
                if matches!(self.resolve(&iterable_type),Type::Record(ref name,_) if name=="Range")
                    && let Some(calls) = &mut self.method_calls
                {
                    calls
                        .operators
                        .insert(numeric::key(expr), operators::Dispatch::Range);
                }
                self.forget_assigned_in(&[body]);
                let before = self.flow.clone();
                let element_type = if matches!(self.resolve(&iterable_type), Type::Var(_)) {
                    let element = self.fresh_var();
                    let walked = Type::Function(Vec::new(), Box::new(element.clone()));
                    self.require_member(iterable_type, FOREACH, walked, iterable.span());
                    element
                } else {
                    self.element_type(&iterable_type, iterable.span())?
                };
                self.push_scope();
                self.declare_mono(binding.clone(), false, element_type);
                let _ = self.infer_expr(body)?;
                self.pop_scope();
                self.flow = before;
                Ok(Type::Unit)
            }
            Expr::Block { expressions, .. } => {
                // A function in here can have the name of one further out.
                let around = std::mem::take(&mut self.predeclared_defs);
                let result = self.infer_block(expressions);
                self.predeclared_defs = around;
                result
            }
        }
    }

    fn infer_block(&mut self, expressions: &[Expr]) -> Result<Type, Diagnostic> {
        let around = self.enter_block(expressions);
        let entry = self.flow.clone();
        self.push_scope();
        self.predeclare_proofs(expressions);
        let order = check_order::check_order(expressions, |name| self.lookup(name).is_some());
        self.predeclare_defs(expressions, &order.used_early);
        let mut last = Type::Unit;
        for position in order.positions {
            let expression = &expressions[position];
            let ty = if matches!(expression, Expr::DefDecl { .. }) {
                // It can be called from anywhere in the block.
                let here = std::mem::replace(&mut self.flow, entry.clone());
                let ty = self.infer_expr(expression);
                self.flow = here;
                ty?
            } else {
                self.infer_expr(expression)?
            };
            if position + 1 == expressions.len() {
                last = ty;
            }
        }
        self.pop_scope();
        self.assigned_by_functions = around;
        Ok(last)
    }

    /// Whether a call target is an enum constructor, so arity diagnostics
    /// can say "constructor" instead of the generic "function".
    fn call_target_noun(&self, callee: &Expr) -> Cow<'static, str> {
        match callee {
            Expr::Identifier { name, .. } if self.enum_variant_schema(name).is_some() => {
                "constructor".into()
            }
            Expr::FieldAccess { field, .. } => format!("method `{field}`").into(),
            Expr::Identifier { name, .. }
                if !name.starts_with("__") || name.starts_with("__mod_") =>
            {
                // A function with the name of a builtin has an ending behind `$`.
                format!("`{}`", name.split('$').next().unwrap_or(name)).into()
            }
            _ => "function".into(),
        }
    }

    /// `x[i]`, which reads from an array unless `x` is known to be a list, a
    /// map or a string.
    fn infer_index(
        &mut self,
        of_array: Type,
        indexed: &Expr,
        at: &Expr,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        let indexed_type = self.infer_expr(indexed)?;
        self.solve_open_methods()?;
        let read = if matches!(self.resolve(&indexed_type), Type::Var(_)) {
            let read = Type::Function(vec![self.fresh_var()], Box::new(self.fresh_var()));
            self.require_member(indexed_type, INDEX, read.clone(), span);
            read
        } else {
            // What `Array#get` is here is recorded with the rest.
            if let (Type::Function(params, result), Type::Enum(..)) =
                (self.resolve(&of_array), self.resolve(&indexed_type))
                && let [array, position] = params.as_slice()
            {
                self.enforce_assignable(array.clone(), indexed_type, span)?;
                Type::Function(vec![position.clone()], result)
            } else {
                self.index_type(&indexed_type, span)?
            }
        };
        if let Type::Function(params, answer) = read {
            self.check_call_argument(params[0].clone(), at)?;
            return Ok(self.resolve(&answer));
        }
        Ok(Type::Dynamic)
    }

    /// From what to what `x[i]` goes, for an `x` of the type `indexed`.
    /// What `foreach` finds in a value of the type `walked`.
    fn element_type(&mut self, walked: &Type, span: Span) -> Result<Type, Diagnostic> {
        Ok(match self.resolve(walked) {
            Type::Record(name, _) if name == "Range" => Type::Int,
            Type::List(inner) | Type::Set(inner) => *inner,
            Type::Enum(name, args) if name == ARRAY && args.len() == 1 => args[0].clone(),
            Type::Map(key, value) => Type::Enum("__Tuple2".to_string(), vec![*key, *value]),
            Type::String => Type::String,
            Type::Dynamic | Type::Null | Type::Var(_) => Type::Dynamic,
            other => {
                self.reject_null(&other, span)?;
                let method = self.user_extension_method_type(&other, "foreach", span);
                let hint = match method {
                    Some(_) => ", which has a method for it: `.foreach((x) => ...)`",
                    None => "",
                };
                return Err(type_error(
                    span,
                    format!(
                        "`foreach` walks a list, an array, a set, a map or a string, \
                         but this is {}{hint}",
                        display_type(&other)
                    ),
                ));
            }
        })
    }

    fn index_type(&mut self, indexed: &Type, span: Span) -> Result<Type, Diagnostic> {
        let (position, answer) = match self.resolve(indexed) {
            Type::List(element) => (Type::Int, *element),
            Type::Enum(name, args) if name == ARRAY && args.len() == 1 => {
                (Type::Int, args[0].clone())
            }
            Type::String => (Type::Int, Type::String),
            Type::Map(key, value) => (*key, *value),
            Type::Dynamic | Type::Null => (Type::Dynamic, Type::Dynamic),
            other => {
                self.reject_null(&other, span)?;
                return Err(type_error(
                    span,
                    format!(
                        "`x[i]` reads from an array, a list, a map or a string, but this is {}",
                        display_type(&other)
                    ),
                ));
            }
        };
        Ok(Type::Function(vec![position], Box::new(answer)))
    }

    fn infer_call(
        &mut self,
        callee_type: Type,
        arguments: &[Expr],
        span: Span,
        noun: &str,
    ) -> Result<Type, Diagnostic> {
        match self.resolve(&callee_type) {
            Type::Function(params, result) => {
                if arguments.len() < params.len() {
                    return Err(wrong_arity(
                        span,
                        noun,
                        &Type::Function(params, result),
                        arguments.len(),
                    ));
                }
                let arity = params.len();
                let takes = params.clone();
                // Check non-lambda arguments before lambda arguments: a
                // lambda whose body dispatches on its parameter (e.g.
                // `(lst) => lst.size()`) would otherwise commit that
                // parameter's still-free type variable to a structural-record
                // shape before a sibling argument pins it to the real type, so
                // `hof((lst) => lst.size(), [1,2,3])` would spuriously fail.
                let pairs: Vec<(Type, &Expr)> = params.into_iter().zip(arguments.iter()).collect();
                for (expected, argument) in &pairs {
                    if !matches!(argument, Expr::Lambda { .. }) {
                        self.check_call_argument(expected.clone(), argument)?;
                    }
                }
                for (expected, argument) in &pairs {
                    if matches!(argument, Expr::Lambda { .. }) {
                        self.check_call_argument(expected.clone(), argument)?;
                    }
                }
                let result = self.resolve(&result);
                if arguments.len() > arity {
                    // Over-application: a curried function applied to more
                    // arguments than its first arity. Feed the remaining
                    // arguments to the returned function, matching the runtime
                    // (which curries via `apply_callable`), so e.g.
                    // `map(xs, f)` type-checks like `map(xs)(f)`. Only when the
                    // result is itself a function — otherwise this is a genuine
                    // too-many-arguments error (e.g. a constructor or a
                    // scalar-returning function), reported as such.
                    if matches!(result, Type::Function(_, _)) {
                        return self.infer_call(result, &arguments[arity..], span, noun);
                    }
                    return Err(wrong_arity(
                        span,
                        noun,
                        &Type::Function(takes, Box::new(result)),
                        arguments.len(),
                    ));
                }
                Ok(result)
            }
            Type::Var(id) => {
                // The callee is an unresolved type variable — typically a
                // function-typed parameter like `f` in `def apply(f, x) =
                // f(x)`. Unify it with a function type built from the
                // argument types so the parameter's signature is recovered
                // and the arguments are type-checked, instead of erasing the
                // whole call to `Dynamic` (which silently accepts a
                // wrongly-typed argument and crashes at run time).
                let arg_types = arguments
                    .iter()
                    .map(|argument| self.infer_expr(argument))
                    .collect::<Result<Vec<_>, _>>()?;
                let result = self.fresh_var();
                let function = Type::Function(arg_types, Box::new(result.clone()));
                self.unify(Type::Var(id), function, span)?;
                Ok(self.resolve(&result))
            }
            Type::Dynamic | Type::Null => {
                for argument in arguments {
                    self.infer_expr(argument)?;
                }
                Ok(Type::Dynamic)
            }
            other => {
                self.reject_null(&other, span)?;
                Err(type_error(
                    span,
                    match noun.strip_prefix("method ") {
                        Some(field) if arguments.is_empty() => format!(
                            "{field} is no method but a value of the type {}, \
                             so write it without `()`",
                            display_type(&other)
                        ),
                        _ => format!("{} is not callable", display_type(&other)),
                    },
                ))
            }
        }
    }

    /// Say more about a call with a wrong number of arguments:
    /// `println(a, b)`, and `priorityQueue(before)` for `priorityQueueBy(before)`: `error` says that a
    /// function takes less than the `given` arguments, and the one with `By`
    /// behind its name takes as many.
    fn name_with_by(
        &mut self,
        mut error: Diagnostic,
        callee: &Expr,
        given: usize,
        span: Span,
    ) -> Diagnostic {
        let Expr::Identifier { name, .. } = callee else {
            return error;
        };
        if name == "println" && given != 1 && error.span == Some(span) {
            error.message = match given {
                0 => "`println` expects 1 argument but got 0; `println(\"\")` ends a line",
                _ => "`println` takes one value; `println(\"#{a} #{b}\")` shows several",
            }
            .to_string();
            return error;
        }
        if error.span == Some(span)
            && error.message.ends_with(&format!(" but got {given}"))
            && let Some(binding) = self.lookup(&format!("{name}By")).cloned()
            && let Type::Function(params, _) = self.instantiate(&binding)
            && params.len() == given
        {
            error.message += &format!("; `{name}By` takes {given}");
        }
        error
    }

    fn predeclare_proofs(&mut self, expressions: &[Expr]) {
        for expression in expressions {
            match expression {
                Expr::TheoremDeclaration {
                    name,
                    params,
                    param_annotations,
                    proposition,
                    ..
                }
                | Expr::AxiomDeclaration {
                    name,
                    params,
                    param_annotations,
                    proposition,
                    ..
                } => {
                    self.proof_scopes
                        .last_mut()
                        .expect("type checker always has a proof scope")
                        .insert(
                            (**name).clone(),
                            ProofSignature {
                                params: params.clone().into(),
                                proposition: (**proposition).clone(),
                            },
                        );
                    if self.lookup(name).is_none() {
                        let proof_type = self.proof_binding_type(param_annotations);
                        self.declare_mono((**name).clone(), false, proof_type);
                    }
                }
                _ => {}
            }
        }
    }

    fn proof_binding_type(&mut self, param_annotations: &[Option<TypeAnnotation>]) -> Type {
        let mut named = HashMap::default();
        let params = param_annotations
            .iter()
            .map(|annotation| match annotation {
                Some(annotation) => self.parse_annotation_with_named_vars(annotation, &mut named),
                None => self.fresh_var(),
            })
            .collect::<Vec<_>>();
        if params.is_empty() {
            Type::Prop
        } else {
            Type::Function(params, Box::new(Type::Prop))
        }
    }

    fn assign_declared_binding(&mut self, name: &str, ty: Type) {
        let resolved = self.resolve(&ty);
        for scope in self.scopes.iter_mut().rev() {
            if let Some(binding) = scope.bindings.get_mut(name).map(Rc::make_mut) {
                binding.open = open_vars(&resolved, &[], &[]);
                if !binding.open.is_empty() {
                    scope.open.insert(name.to_owned());
                }
                binding.ty = resolved;
                binding.generalized_vars.clear();
                binding.constraints.clear();
                return;
            }
        }
        self.declare_mono(name.to_string(), false, resolved);
    }

    fn proof_body_matches_proposition(&self, body: &Expr, proposition: &Expr) -> bool {
        expr_equivalent_ignoring_spans(body, proposition)
            || self
                .infer_proven_proposition(body)
                .is_some_and(|proved| expr_equivalent_ignoring_spans(&proved, proposition))
    }

    fn infer_proven_proposition(&self, expr: &Expr) -> Option<Expr> {
        match expr {
            Expr::Identifier { name, .. } => {
                let signature = self.lookup_proof_signature(name)?;
                if signature.params.is_empty() {
                    Some(signature.proposition.clone())
                } else {
                    None
                }
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let Expr::Identifier { name, .. } = callee.as_ref() else {
                    return None;
                };
                let signature = self.lookup_proof_signature(name)?;
                if signature.params.len() != arguments.len() {
                    return None;
                }
                let substitutions = signature
                    .params
                    .iter()
                    .cloned()
                    .zip(arguments.iter().cloned())
                    .collect::<HashMap<_, _>>();
                Some(substitute_expr_identifiers(
                    &signature.proposition,
                    &substitutions,
                ))
            }
            _ => None,
        }
    }

    fn check_call_argument(&mut self, expected: Type, argument: &Expr) -> Result<(), Diagnostic> {
        if let Type::Function(expected_params, expected_result) = self.resolve(&expected)
            && let Expr::Lambda {
                params,
                param_annotations,
                body,
                ..
            } = argument
            && params.len() == expected_params.len()
        {
            let mut named = self.signature_variables.clone();
            let mut param_types = Vec::with_capacity(params.len());
            for ((param, expected), annotation) in params
                .iter()
                .zip(expected_params)
                .zip(param_annotations.iter())
            {
                let param_type = if let Some(annotation) = annotation {
                    let declared = self.parse_annotation_with_named_vars(annotation, &mut named);
                    self.enforce_parameter(expected, declared.clone(), argument.span())?;
                    declared
                } else {
                    expected
                };
                param_types.push((param.clone(), self.resolve(&param_type)));
            }

            self.push_scope();
            for (param, param_type) in param_types {
                self.declare(param, false, param_type, Vec::new(), Vec::new());
            }
            // A function that answers a function: what it is to answer says
            // what the inner one is called with.
            if matches!(body.as_ref(), Expr::Lambda { .. })
                && matches!(self.resolve(&expected_result), Type::Function(..))
            {
                let result = self.check_call_argument((*expected_result).clone(), body);
                self.pop_scope();
                result?;
                let ty = self.resolve(&expected_result);
                self.numeric.record(body, &ty);
                self.note(body, &ty);
                return Ok(());
            }
            let result = match self
                .infer_function_body(body)
                .and_then(|body_type| self.fit(body, body_type, &expected_result))
            {
                Ok(body_type) => self
                    .enforce_assignable(*expected_result, body_type, argument.span())
                    .map(|_| ()),
                Err(error) => Err(error),
            };
            self.pop_scope();
            return result;
        }

        self.want(argument, &expected);
        let actual = self.infer_expr(argument)?;
        let actual = self.fit(argument, actual, &expected)?;
        self.match_call_argument_type(expected, actual, argument.span())
    }

    fn match_call_argument_type(
        &mut self,
        expected: Type,
        actual: Type,
        span: Span,
    ) -> Result<(), Diagnostic> {
        match self.resolve(&expected) {
            Type::Var(id) => {
                let actual = self.resolve(&actual);
                if matches!(actual, Type::Var(other_id) if other_id == id)
                    || occurs_in(GenericVar::Type(id), &actual)
                {
                    return Ok(());
                }
                if is_row_type(&actual) {
                    return Err(type_error(span, "cannot bind type variable to row type"));
                }
                self.bind_var(GenericVar::Type(id), actual);
                Ok(())
            }
            Type::RowVar(id) => {
                let actual = self.resolve(&actual);
                if matches!(actual, Type::RowVar(other_id) if other_id == id) {
                    return Ok(());
                }
                if occurs_in(GenericVar::Row(id), &actual) {
                    return Err(type_error(span, "recursive row type"));
                }
                if !is_row_type(&actual) {
                    return Err(type_error(span, "row variable expects a row type"));
                }
                self.bind_var(GenericVar::Row(id), actual);
                Ok(())
            }
            expected => self.enforce_assignable(expected, actual, span).map(|_| ()),
        }
    }

    fn install_builtins(&mut self) {
        self.installing_builtins = true;
        self.install_builtin_bindings();
        self.install_numeric_conversions();
        self.installing_builtins = false;
    }

    fn install_builtin_bindings(&mut self) {
        // Displaying functions take any type, but as a variable: the numeric
        // lowering has to see which one `map(xs)(toString)` settles on.
        let any = self.fresh_var();
        for name in ["println", "print", "printlnError", "printError"] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(vec![any.clone()], Box::new(Type::Unit)),
            );
        }
        self.declare_poly(
            "ToDo".to_string(),
            false,
            Type::Function(vec![], Box::new(any.clone())),
        );
        self.declare_poly(
            "assert".to_string(),
            false,
            Type::Function(vec![Type::Bool], Box::new(Type::Unit)),
        );
        self.declare_poly(
            "assertResult".to_string(),
            false,
            Type::Function(
                vec![Type::Dynamic],
                Box::new(Type::Function(vec![Type::Dynamic], Box::new(Type::Unit))),
            ),
        );
        self.declare_poly(
            "thread".to_string(),
            false,
            Type::Function(
                vec![Type::Function(vec![], Box::new(Type::Dynamic))],
                Box::new(Type::Unit),
            ),
        );
        self.declare_poly(
            "sleep".to_string(),
            false,
            Type::Function(vec![Type::Int], Box::new(Type::Unit)),
        );
        self.declare_poly(
            "stopwatch".to_string(),
            false,
            Type::Function(
                vec![Type::Function(vec![], Box::new(Type::Dynamic))],
                Box::new(Type::Int),
            ),
        );
        self.declare_poly(
            "String#byteLength".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Int)),
        );
        self.declare_poly(
            "String#byteAt".to_string(),
            false,
            Type::Function(vec![Type::String, Type::Int], Box::new(Type::Int)),
        );
        for name in ["String#byteIndexOf", "String#byteLastIndexOf"] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(vec![Type::String, Type::String], Box::new(Type::Int)),
            );
        }
        self.declare_poly(
            "String#byteSlice".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::Int, Type::Int],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "__embedded".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        let bytes = Type::Enum("Array".to_string(), vec![Type::UInt8]);
        self.declare_poly(
            "__textOfBytes".to_string(),
            false,
            Type::Function(
                vec![bytes.clone(), Type::Int, Type::Int],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "__copyBytes".to_string(),
            false,
            Type::Function(
                vec![bytes.clone(), bytes.clone(), Type::Int],
                Box::new(Type::Unit),
            ),
        );
        self.declare_poly(
            "__putText".to_string(),
            false,
            Type::Function(vec![bytes, Type::String], Box::new(Type::Unit)),
        );
        self.declare_poly(
            "__stringOfBytes".to_string(),
            false,
            Type::Function(vec![Type::Int64, Type::Int], Box::new(Type::String)),
        );
        self.declare_poly(
            "__attempt".to_string(),
            false,
            Type::Function(
                vec![Type::Function(vec![], Box::new(Type::Dynamic))],
                Box::new(Type::String),
            ),
        );
        // What `std.ffi` and the libraries over it are written with.
        for (name, params, result) in [
            ("__peekByte", vec![Type::Int64], Type::Int),
            ("__firstTime", vec![Type::Int], Type::Bool),
            ("__profileTo", vec![Type::String], Type::Unit),
            ("__peekWord", vec![Type::Int64], Type::Int64),
            ("__pokeByte", vec![Type::Int64, Type::Int], Type::Unit),
            ("__pokeWord", vec![Type::Int64, Type::Int64], Type::Unit),
            ("__stringAt", vec![Type::Int64], Type::String),
            ("__bytesAt", vec![Type::Int64, Type::Int], Type::String),
            (
                "__pokeText",
                vec![Type::Int64, Type::String, Type::Int, Type::Int],
                Type::Unit,
            ),
            // `std.process` and `std.signal`: a program that runs beside this
            // one, and a word that is 1 once this one is asked to end.
            (
                "__startChild",
                vec![
                    Type::String,
                    Type::List(Box::new(Type::String)),
                    Type::Bool,
                    Type::String,
                    Type::Bool,
                    Type::List(Box::new(Type::String)),
                ],
                Type::List(Box::new(Type::Int64)),
            ),
            ("__childRead", vec![Type::Int64], Type::String),
            ("__childWrite", vec![Type::Int64, Type::String], Type::Unit),
            ("__childClose", vec![Type::Int64], Type::Unit),
            ("__childWait", vec![Type::Int64], Type::Int64),
            ("__childEnded", vec![Type::Int64], Type::Int64),
            ("__childStop", vec![Type::Int64, Type::Int64], Type::Unit),
            ("__stopCell", vec![], Type::Int64),
            ("__doubleBits", vec![Type::Double], Type::Int64),
            ("__doubleFromBits", vec![Type::Int64], Type::Double),
            ("__lasting", vec![Type::String, any.clone()], Type::Int64),
        ] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(params, Box::new(result)),
            );
        }
        // A callback kept for later: the same function, in a representation
        // that does not depend on which one it is.
        let handler = Type::Function(vec![], Box::new(Type::Unit));
        self.declare_poly(
            "__handler".to_string(),
            false,
            Type::Function(vec![handler.clone()], Box::new(handler)),
        );
        self.declare_poly(
            "__fail".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(any.clone())),
        );
        self.declare_poly(
            "__zoneOffset".to_string(),
            false,
            Type::Function(vec![Type::Int64], Box::new(Type::Int64)),
        );
        self.declare_poly(
            "Time#nanos".to_string(),
            false,
            Type::Function(vec![], Box::new(Type::Int64)),
        );
        self.declare_poly(
            "Time#nowMillis".to_string(),
            false,
            Type::Function(vec![], Box::new(Type::Int64)),
        );
        self.declare_poly(
            "String#parseDouble".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Double)),
        );
        self.declare_poly(
            "String#parseIntOr".to_string(),
            false,
            Type::Function(vec![Type::String, Type::Int], Box::new(Type::Int)),
        );
        self.declare_poly(
            "String#parseDoubleOr".to_string(),
            false,
            Type::Function(vec![Type::String, Type::Double], Box::new(Type::Double)),
        );
        self.declare_poly(
            "String#isInt".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "String#isDouble".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "Math#powInt".to_string(),
            false,
            Type::Function(vec![Type::Int, Type::Int], Box::new(Type::Int)),
        );
        self.declare_poly(
            "Math#sqrtInt".to_string(),
            false,
            Type::Function(vec![Type::Int], Box::new(Type::Int)),
        );
        self.declare_poly(
            "Math#gcd".to_string(),
            false,
            Type::Function(vec![Type::Int, Type::Int], Box::new(Type::Int)),
        );
        self.declare_poly(
            "String#parseInt".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Int)),
        );
        self.declare_poly(
            "Random#seed".to_string(),
            false,
            Type::Function(vec![Type::Int], Box::new(Type::Unit)),
        );
        self.declare_poly(
            "Random#nextInt".to_string(),
            false,
            Type::Function(vec![Type::Int], Box::new(Type::Int)),
        );
        self.declare_poly(
            "floor".to_string(),
            false,
            Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
        );
        self.declare_poly(
            "ceil".to_string(),
            false,
            Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
        );
        self.declare_poly(
            "sqrt".to_string(),
            false,
            Type::Function(vec![Type::Double], Box::new(Type::Double)),
        );
        self.declare_poly(
            "round".to_string(),
            false,
            Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
        );
        for name in [
            "sin", "cos", "tan", "asin", "acos", "atan", "exp", "log", "log10", "log2",
        ] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(vec![Type::Dynamic], Box::new(Type::Double)),
            );
        }
        for name in ["pow", "atan2"] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Double)),
            );
        }
        let number = self.fresh_var();
        let absolute = Type::Function(vec![number.clone()], Box::new(number.clone()));
        let generalized_vars = free_vars(&absolute);
        self.declare(
            "abs".to_string(),
            false,
            absolute,
            generalized_vars,
            vec![Constraint::of_class("Num", vec![number])],
        );
        self.declare_poly(
            "toString".to_string(),
            false,
            Type::Function(vec![any], Box::new(Type::String)),
        );
        self.declare_poly(
            "substring".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::Int, Type::Int],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "at".to_string(),
            false,
            Type::Function(vec![Type::String, Type::Int], Box::new(Type::String)),
        );
        self.declare_poly(
            "matches".to_string(),
            false,
            Type::Function(vec![Type::String, Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "split".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::String],
                Box::new(Type::List(Box::new(Type::String))),
            ),
        );
        self.declare_poly(
            "join".to_string(),
            false,
            Type::Function(
                vec![Type::List(Box::new(Type::String)), Type::String],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "trim".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "trimLeft".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "trimRight".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "replace".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::String, Type::String],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "replaceAll".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::String, Type::String],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "toLowerCase".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "toUpperCase".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "startsWith".to_string(),
            false,
            Type::Function(vec![Type::String, Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "endsWith".to_string(),
            false,
            Type::Function(vec![Type::String, Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "contains".to_string(),
            false,
            Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "isEmptyString".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "indexOf".to_string(),
            false,
            Type::Function(vec![Type::String, Type::String], Box::new(Type::Int)),
        );
        self.declare_poly(
            "lastIndexOf".to_string(),
            false,
            Type::Function(vec![Type::String, Type::String], Box::new(Type::Int)),
        );
        self.declare_poly(
            "length".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Int)),
        );
        self.declare_poly(
            "repeat".to_string(),
            false,
            Type::Function(vec![Type::String, Type::Int], Box::new(Type::String)),
        );
        self.declare_poly(
            "reverse".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "padStart".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::Int, Type::String],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "padEnd".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::Int, Type::String],
                Box::new(Type::String),
            ),
        );
        self.declare_poly(
            "format".to_string(),
            false,
            Type::Function(
                vec![Type::String, Type::List(Box::new(Type::Dynamic))],
                Box::new(Type::String),
            ),
        );
        let a = self.fresh_var();
        let b = self.fresh_var();
        self.declare_poly(
            "head".to_string(),
            false,
            Type::Function(vec![Type::List(Box::new(a.clone()))], Box::new(a.clone())),
        );
        self.declare_poly(
            "tail".to_string(),
            false,
            Type::Function(
                vec![Type::List(Box::new(a.clone()))],
                Box::new(Type::List(Box::new(a.clone()))),
            ),
        );
        self.declare_poly(
            "size".to_string(),
            false,
            Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
        );
        self.declare_poly(
            "isEmpty".to_string(),
            false,
            Type::Function(vec![Type::Dynamic], Box::new(Type::Bool)),
        );
        self.declare_poly(
            "cons".to_string(),
            false,
            Type::Function(
                vec![a.clone()],
                Box::new(Type::Function(
                    vec![Type::List(Box::new(a.clone()))],
                    Box::new(Type::List(Box::new(a.clone()))),
                )),
            ),
        );
        // `__mapped` is `map` for `std.list`, which has a `map` of its own.
        for name in ["map", "__mapped"] {
            self.declare_poly(
                name.to_string(),
                false,
                Type::Function(
                    vec![Type::List(Box::new(a.clone()))],
                    Box::new(Type::Function(
                        vec![Type::Function(vec![a.clone()], Box::new(b.clone()))],
                        Box::new(Type::List(Box::new(b.clone()))),
                    )),
                ),
            );
        }
        self.declare_poly(
            "__filtered".to_string(),
            false,
            Type::Function(
                vec![Type::List(Box::new(a.clone()))],
                Box::new(Type::Function(
                    vec![Type::Function(vec![a.clone()], Box::new(Type::Bool))],
                    Box::new(Type::List(Box::new(a.clone()))),
                )),
            ),
        );
        self.declare_poly(
            "foldLeft".to_string(),
            false,
            Type::Function(
                vec![Type::List(Box::new(a.clone()))],
                Box::new(Type::Function(
                    vec![b.clone()],
                    Box::new(Type::Function(
                        vec![Type::Function(vec![b.clone(), a], Box::new(b.clone()))],
                        Box::new(b),
                    )),
                )),
            ),
        );
        self.install_module_imports("Map", None, None, &[]);
        self.install_module_imports("Set", None, None, &[]);
        self.install_module_imports("Array", Some("Array"), None, &[]);
        self.install_module_imports("FileInput", None, None, &[]);
        self.install_module_imports("FileOutput", None, None, &[]);
        self.declare_poly(
            "stdin".to_string(),
            false,
            Type::Function(vec![], Box::new(Type::String)),
        );
        self.declare_poly(
            "stdinLines".to_string(),
            false,
            Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
        );
        self.install_module_imports("StandardInput", Some("StandardInput"), None, &[]);
        self.declare_poly(
            "env".to_string(),
            false,
            Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
        );
        self.declare_poly(
            "getEnv".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::String)),
        );
        self.declare_poly(
            "hasEnv".to_string(),
            false,
            Type::Function(vec![Type::String], Box::new(Type::Bool)),
        );
        self.install_module_imports("Environment", Some("Environment"), None, &[]);
        self.install_module_imports("CommandLine", None, None, &[]);
        self.install_module_imports("Process", Some("Process"), None, &[]);
        self.install_module_imports("Process", None, Some(&["exit".to_owned()]), &[]);
        self.install_module_imports("Dir", Some("Dir"), None, &[]);
    }

    fn install_module_imports(
        &mut self,
        path: &str,
        alias: Option<&str>,
        members: Option<&[String]>,
        excludes: &[String],
    ) {
        let arrays = array_module_types();
        let map_types = map_module_types();
        let set_types = set_module_types();
        let entries: &[(&str, Type)] = match path {
            "Array" => &arrays,
            "Map" => &map_types,
            "Set" => &set_types,
            "FileInput" => &[
                (
                    "embedded",
                    Type::Function(vec![Type::String], Box::new(Type::String)),
                ),
                (
                    "open",
                    Type::Function(
                        vec![
                            Type::String,
                            Type::Function(vec![Type::Dynamic], Box::new(Type::Var(0))),
                        ],
                        Box::new(Type::Var(0)),
                    ),
                ),
                (
                    "readAll",
                    Type::Function(vec![Type::Dynamic], Box::new(Type::String)),
                ),
                (
                    "readLines",
                    Type::Function(
                        vec![Type::Dynamic],
                        Box::new(Type::List(Box::new(Type::String))),
                    ),
                ),
                (
                    "all",
                    Type::Function(vec![Type::String], Box::new(Type::String)),
                ),
                (
                    "lines",
                    Type::Function(
                        vec![Type::String],
                        Box::new(Type::List(Box::new(Type::String))),
                    ),
                ),
            ],
            "FileOutput" => &[
                (
                    "write",
                    Type::Function(vec![Type::String, Type::Dynamic], Box::new(Type::Unit)),
                ),
                (
                    "append",
                    Type::Function(vec![Type::String, Type::Dynamic], Box::new(Type::Unit)),
                ),
                (
                    "exists",
                    Type::Function(vec![Type::String], Box::new(Type::Bool)),
                ),
                (
                    "delete",
                    Type::Function(vec![Type::String], Box::new(Type::Unit)),
                ),
                (
                    "writeLines",
                    Type::Function(
                        vec![Type::String, Type::List(Box::new(Type::String))],
                        Box::new(Type::Unit),
                    ),
                ),
            ],
            "StandardInput" => &[
                ("all", Type::Function(vec![], Box::new(Type::String))),
                (
                    "lines",
                    Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
                ),
            ],
            "Environment" => &[
                (
                    "vars",
                    Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
                ),
                (
                    "get",
                    Type::Function(vec![Type::String], Box::new(Type::String)),
                ),
                (
                    "exists",
                    Type::Function(vec![Type::String], Box::new(Type::Bool)),
                ),
            ],
            "CommandLine" => &[(
                "args",
                Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
            )],
            "Process" => &[
                (
                    "exit",
                    Type::Function(vec![Type::Int], Box::new(Type::Unit)),
                ),
                (
                    "run",
                    Type::Function(
                        vec![Type::String, Type::List(Box::new(Type::String))],
                        Box::new(process_run_result_type()),
                    ),
                ),
            ],
            "Dir" => &[
                (
                    "embedded",
                    Type::Function(
                        vec![Type::String],
                        Box::new(Type::Map(Box::new(Type::String), Box::new(Type::String))),
                    ),
                ),
                ("current", Type::Function(vec![], Box::new(Type::String))),
                ("home", Type::Function(vec![], Box::new(Type::String))),
                ("temp", Type::Function(vec![], Box::new(Type::String))),
                (
                    "exists",
                    Type::Function(vec![Type::String], Box::new(Type::Bool)),
                ),
                (
                    "mkdir",
                    Type::Function(vec![Type::String], Box::new(Type::Unit)),
                ),
                (
                    "mkdirs",
                    Type::Function(vec![Type::String], Box::new(Type::Unit)),
                ),
                (
                    "isDirectory",
                    Type::Function(vec![Type::String], Box::new(Type::Bool)),
                ),
                (
                    "isFile",
                    Type::Function(vec![Type::String], Box::new(Type::Bool)),
                ),
                (
                    "list",
                    Type::Function(
                        vec![Type::String],
                        Box::new(Type::List(Box::new(Type::String))),
                    ),
                ),
                (
                    "listFull",
                    Type::Function(
                        vec![Type::String],
                        Box::new(Type::List(Box::new(Type::String))),
                    ),
                ),
                (
                    "delete",
                    Type::Function(vec![Type::String], Box::new(Type::Unit)),
                ),
                (
                    "copy",
                    Type::Function(vec![Type::String, Type::String], Box::new(Type::Unit)),
                ),
                (
                    "move",
                    Type::Function(vec![Type::String, Type::String], Box::new(Type::Unit)),
                ),
            ],
            _ => &[],
        };

        if let Some(alias) = alias {
            for (name, ty) in entries {
                let allowed = members
                    .is_none_or(|allowed| allowed.iter().any(|member| member == name))
                    && !excludes.iter().any(|member| member == name);
                if allowed {
                    self.declare_poly(format!("{alias}#{name}"), false, ty.clone());
                }
            }
        }
        for (name, ty) in entries {
            let allowed = members.is_none_or(|allowed| allowed.iter().any(|member| member == name))
                && !excludes.iter().any(|member| member == name);
            if alias.is_none() && allowed {
                self.declare_poly(
                    (*name).to_string(),
                    false,
                    imported_module_member_type(path, name, ty),
                );
                self.declare_poly(format!("{path}#{name}"), false, ty.clone());
            }
        }
    }

    fn import_module_types(
        &mut self,
        path: &str,
        alias: Option<&str>,
        members: Option<&[String]>,
        excludes: &[String],
        span: Span,
    ) -> Result<(), Diagnostic> {
        if builtin_module_type_exports(path).is_some() {
            self.install_module_imports(path, alias, members, excludes);
            return Ok(());
        }

        let exports = resolve_user_module_types(path).ok_or_else(|| {
            let message = if path.ends_with("._") {
                let module = path.trim_end_matches("._");
                format!(
                    "wildcard imports are not supported; list the members explicitly, \
                     e.g. `import {module}.{{a, b}}`"
                )
            } else if klassic_runtime::STDLIB_MODULES
                .iter()
                .any(|module| module.path == path)
            {
                // A real stdlib module that resolved here only because it is
                // not inlined by the current backend (e.g. `std.json` natively).
                format!(
                    "module `{path}` is part of the standard library but is not yet \
                     available in native builds (see docs/roadmap.md)."
                )
            } else {
                let modules = klassic_runtime::STDLIB_MODULES.iter();
                let hint = similar::hint(path, modules.map(|module| module.path));
                format!("unknown module `{path}`{hint}")
            };
            type_error(span, message)
        })?;

        if let Some(alias) = alias {
            for (name, stored) in &exports {
                let allowed = members
                    .is_none_or(|allowed| allowed.iter().any(|member| member == name))
                    && !excludes.iter().any(|member| member == name);
                if allowed {
                    let adopted = self.adopt_stored_type(stored);
                    self.declare_stored(format!("{alias}#{name}"), false, &adopted);
                }
            }
        }

        match members {
            Some(members) => {
                for member in members {
                    if excludes.iter().any(|excluded| excluded == member) {
                        continue;
                    }
                    let stored = exports.get(member).cloned().ok_or_else(|| {
                        type_error(span, format!("module `{path}` has no member `{member}`"))
                    })?;
                    let adopted = self.adopt_stored_type(&stored);
                    self.declare(
                        member.clone(),
                        false,
                        adopted.ty,
                        adopted.generalized_vars,
                        adopted.constraints,
                    );
                }
            }
            None if alias.is_none() => {
                for (name, stored) in exports {
                    if excludes.iter().any(|member| member == &name) {
                        continue;
                    }
                    let adopted = self.adopt_stored_type(&stored);
                    self.declare(
                        name,
                        false,
                        adopted.ty,
                        adopted.generalized_vars,
                        adopted.constraints,
                    );
                }
            }
            None => {}
        }

        Ok(())
    }

    /// Declare the type classes of a program and their instances, which can be
    /// used before the place where they are written.
    fn predeclare_classes(&mut self, expressions: &[Expr]) -> Result<(), Diagnostic> {
        let mut owners: HashMap<&str, &str> = HashMap::default();
        for expression in expressions {
            if let Expr::TypeClassDeclaration {
                name,
                type_params,
                methods,
                span,
                ..
            } = expression
            {
                for method in methods {
                    if let Some(class) = owners.insert(&method.name, name) {
                        return Err(type_error(
                            *span,
                            format!(
                                "the type class `{class}` has a method `{}` already",
                                method.name
                            ),
                        ));
                    }
                }
                self.declare_class(name, type_params, methods, *span)?;
            }
        }
        self.check_class_graph(expressions)?;
        let first = self.instances.len();
        for expression in expressions {
            if let Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                constraints,
                methods,
                private_to,
                span,
                ..
            } = expression
            {
                if let Some(origin) = for_type_annotation.derived_at {
                    self.derived_scopes.push((*span, origin));
                }
                self.reject_wrong_methods(class_name, methods, *span)?;
                self.register_instance(
                    class_name,
                    for_type_annotation,
                    constraints,
                    *span,
                    private_to.as_deref(),
                )?;
            }
        }
        self.verify_instances(expressions, first)
    }

    /// An instance has the methods of its class, each once, and no others.
    fn reject_wrong_methods(
        &self,
        class_name: &str,
        methods: &[Expr],
        span: Span,
    ) -> Result<(), Diagnostic> {
        let Some(class) = self.typeclasses.get(class_name) else {
            let hint = similar::hint(class_name, self.typeclasses.keys().map(String::as_str));
            return Err(type_error(
                span,
                format!("unknown typeclass `{class_name}`{hint}"),
            ));
        };
        let mut missing: Vec<&str> = class
            .methods
            .iter()
            .map(|method| method.name.as_str())
            .collect();
        for method in methods {
            let (Expr::DefDecl { name, span, .. } | Expr::CompiledBinding { name, span, .. }) =
                method
            else {
                continue;
            };
            let Some(at) = missing.iter().position(|open| open == name) else {
                let known = class.methods.iter().map(|method| method.name.as_str());
                let twice = known.clone().any(|known| known == name);
                return Err(type_error(
                    *span,
                    if twice {
                        format!("this instance has `{name}` twice")
                    } else {
                        let hint = similar::hint(name, known);
                        format!("`{class_name}` has no method `{name}`{hint}")
                    },
                ));
            };
            missing.remove(at);
        }
        if let Some(name) = missing.first() {
            return Err(type_error(
                span,
                format!("this instance of `{class_name}` lacks the method `{name}`"),
            ));
        }
        Ok(())
    }

    fn declare_class(
        &mut self,
        name: &str,
        type_params: &klassic_syntax::GenericParams,
        methods: &[TypeClassMethod],
        span: Span,
    ) -> Result<(), Diagnostic> {
        let info = generics::class_info(type_params, methods, span)?;
        for method in &info.methods {
            self.declare_class_method(name, &info, method);
        }
        self.typeclasses.insert(name.to_string(), info);
        Ok(())
    }

    /// Declare a method of a type class: for every type that has an instance,
    /// a function of the type written in the class.
    fn declare_class_method(
        &mut self,
        class_name: &str,
        class: &TypeClassInfo,
        method: &TypeClassMethodInfo,
    ) {
        let type_params = &class.type_params;
        // A builtin such as `map` stays callable beside a method of that name.
        let overloaded = self
            .lookup(&method.name)
            .is_some_and(|binding| binding.builtin);
        if !matches!(method.ty, Type::Function(..)) {
            self.declare_mono(method.name.clone(), false, Type::Dynamic);
            return;
        }
        let mut generics = type_params.to_vec();
        collect_generics(&method.ty, &mut generics);
        let mut variables: HashMap<String, Type> = generics
            .into_iter()
            .map(|generic| (generic, self.fresh_var()))
            .collect();
        let class_arguments: Vec<Type> = type_params
            .iter()
            .map(|param| variables[param].clone())
            .collect();
        for member in &class.associated_types {
            variables.insert(
                member.clone(),
                Type::Applied(
                    Box::new(Type::Named(format!("{class_name}.{member}"))),
                    class_arguments.clone(),
                ),
            );
        }
        let ty = substitute_generics(&method.ty, &variables);
        let mut constraints = vec![Constraint::of_class(class_name, class_arguments)];
        constraints.extend(generics::instantiate(&method.constraints, &variables));
        let generalized = self.generalize_signature(&ty, &constraints);
        if overloaded {
            self.push_scope();
        }
        self.declare(method.name.clone(), false, ty, generalized, constraints);
        self.class_methods.insert(self.next_binding);
        if overloaded && let Some(own) = self.scopes.pop() {
            self.overloaded_methods.extend(own.bindings);
        }
    }

    /// Whether `name` stands for a method of a type class here.
    fn is_class_method(&self, name: &str) -> bool {
        self.lookup(name)
            .is_some_and(|binding| self.class_methods.contains(&binding.number))
    }

    /// Declare the methods of the type classes of an earlier program.
    fn adopt_class_methods(&mut self) {
        for (name, class) in self.typeclasses.clone() {
            for method in &class.methods {
                self.declare_class_method(&name, &class, method);
            }
        }
    }

    /// The type of the class method that a call of `name` means, when a
    /// builtin of that name exists as well: its arguments tell them apart.
    fn overloaded_method(
        &mut self,
        name: &str,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<Type>, Diagnostic> {
        let Some(method) = self.overloaded_methods.get(name).cloned() else {
            return Ok(None);
        };
        if !self.lookup(name).is_some_and(|binding| binding.builtin) {
            return Ok(None);
        }
        let (ty, constraints) = self.instantiate_binding_signature(&method);
        let Type::Function(params, _) = &ty else {
            return Ok(None);
        };
        if params.len() != arguments.len() {
            return Ok(None);
        }
        // Two arguments of which nothing is known, as in
        // `def f(g, xs) = map(xs, g)`, leave it open.
        let mut decided = arguments.is_empty();
        let mut observed = vec![];
        for (param, argument) in params.iter().zip(arguments) {
            let wants_function = matches!(param, Type::Function(..));
            let lambda = matches!(argument, Expr::Lambda { .. });
            if lambda {
                if !wants_function {
                    return Ok(None);
                }
                decided = true;
                continue;
            }
            let given = self.infer_expr(argument)?;
            let given = self.resolve(&given);
            if !wants_function {
                observed.push((param, given.clone(), argument.span()));
            }
            if matches!(given, Type::Var(_) | Type::Dynamic) {
                decided |= self.is_of_class(&given, &constraints);
                continue;
            }
            if matches!(given, Type::Function(..)) != wants_function {
                return Ok(None);
            }
            decided = true;
        }
        if !decided {
            return Ok(Some(Type::Dynamic));
        }
        // What an instance is chosen by has to have one.
        let bindings = self.substitutions.clone();
        let mut fits = true;
        // Speculative unification is rolled back. Re-inferring an argument
        // here would leave its nested obligations without substitutions.
        for (param, given, site) in observed {
            fits &= self.unify(param.clone(), given, site).is_ok();
        }
        fits &= constraints.iter().all(|constraint| {
            let resolved = self.resolve_constraint(constraint);
            self.constraint_is_satisfied(&resolved, &mut Vec::new(), span)
        });
        self.substitutions = bindings;
        if !fits {
            return Ok(None);
        }
        self.require_instances(constraints, span);
        Ok(Some(ty))
    }

    /// Whether an open type is known to have an instance of a class in
    /// `constraints`.
    fn is_of_class(&self, ty: &Type, constraints: &[Constraint]) -> bool {
        self.promised
            .iter()
            .chain(&self.inferred_constraints)
            .filter(|known| {
                constraints
                    .iter()
                    .any(|constraint| constraint.class_name == known.class_name)
            })
            .any(|known| {
                known.arguments.iter().any(|argument| {
                    let argument = self.resolve(argument);
                    argument == *ty && matches!(argument, Type::Var(_))
                })
            })
    }

    /// Remember what a use at `span` requires, to check it once the types are
    /// known.
    fn require_instances(&mut self, constraints: Vec<Constraint>, span: Span) {
        for mut constraint in constraints {
            if constraint.is_method() {
                continue;
            }
            constraint.origin = Some(Origin {
                span,
                instantiated: true,
            });
            if !self.inferred_constraints.contains(&constraint) {
                self.inferred_constraints.push(constraint);
            }
        }
    }

    /// `unify` lets an `Int` stand for a `Double`, which is wrong for what a
    /// collection holds: a `List<Int>` is no `List<Double>`.
    fn require_same_numbers(
        &mut self,
        left: &Type,
        right: &Type,
        span: Span,
    ) -> Result<(), Diagnostic> {
        let (left, right) = (self.resolve(left), self.resolve(right));
        if differ_in_numbers(&left, &right) {
            return Err(type_error(
                span,
                format!(
                    "type mismatch: expected {}, found {}",
                    display_type(&left),
                    display_type(&right)
                ),
            ));
        }
        Ok(())
    }

    /// The type class of that name. `Num` has the numeric types, `Plus` also
    /// `String` and lists; neither has methods, only the operators.
    fn constraint_class(&self, name: &str) -> Option<TypeClassInfo> {
        self.typeclasses.get(name).cloned().or_else(|| {
            matches!(name, "Num" | "Plus" | "Integral" | "OrderedPrimitive").then(|| {
                TypeClassInfo {
                    kinds: vec![Some(0)],
                    prerequisites: vec![],
                    associated_types: vec![],
                    type_params: vec!["a".to_string()],
                    methods: Vec::new(),
                }
            })
        })
    }

    fn build_constraints(
        &mut self,
        constraints: &[TypeClassConstraint],
        named: &mut HashMap<String, Type>,
        span: Span,
    ) -> Result<Vec<Constraint>, Diagnostic> {
        let mut resolved = Vec::with_capacity(constraints.len());
        for constraint in constraints {
            let info = self
                .constraint_class(&constraint.class_name)
                .ok_or_else(|| {
                    type_error(
                        constraint.span,
                        format!("unknown typeclass `{}`", constraint.class_name),
                    )
                })?;
            if !info.type_params.is_empty() && info.type_params.len() != constraint.arguments.len()
            {
                return Err(type_error(
                    constraint.span,
                    format!(
                        "typeclass `{}` expects {} type {} but got {}",
                        constraint.class_name,
                        info.type_params.len(),
                        if info.type_params.len() == 1 {
                            "argument"
                        } else {
                            "arguments"
                        },
                        constraint.arguments.len()
                    ),
                ));
            }
            let arguments = constraint
                .arguments
                .iter()
                .map(|argument| {
                    let parsed = self.parse_annotation_with_named_vars(argument, named);
                    self.normalize_constraint_type(parsed)
                })
                .collect::<Vec<_>>();
            self.check_class_arguments(&info, &constraint.class_name, &arguments, constraint.span)?;
            let mut bound = Constraint::of_class(&constraint.class_name, arguments);
            for (name, ty) in &constraint.equalities {
                let result = self.parse_annotation_with_named_vars(ty, named);
                bound
                    .equalities
                    .push((name.clone(), self.normalize_constraint_type(result)));
            }
            self.validate_equalities(std::slice::from_ref(&bound), constraint.span)?;
            resolved.push(bound);
        }
        self.expand_bounds(&mut resolved);
        self.validate_equalities(&resolved, span)?;
        Ok(resolved)
    }

    fn register_instance(
        &mut self,
        class_name: &str,
        for_type_annotation: &klassic_syntax::InstanceTarget,
        constraints: &[TypeClassConstraint],
        span: Span,
        private_to: Option<&(String, Span)>,
    ) -> Result<(), Diagnostic> {
        let mut named = HashMap::default();
        let provided = self.instance_arguments(for_type_annotation, &mut named);
        let class = self
            .constraint_class(class_name)
            .ok_or_else(|| type_error(span, format!("unknown typeclass `{class_name}`")))?;
        self.check_class_arguments(&class, class_name, &provided, span)?;
        let mut associated_types = vec![];
        for (name, definition) in &for_type_annotation.associated_types {
            if !class.associated_types.contains(name) {
                return Err(type_error(
                    definition.span,
                    format!("unknown associated type {name}"),
                ));
            }
            associated_types.push((
                name.clone(),
                self.parse_annotation_with_named_vars(definition, &mut named),
            ));
        }
        for name in &class.associated_types {
            if !associated_types.iter().any(|(key, _)| key == name) {
                return Err(type_error(span, format!("missing associated type {name}")));
            }
        }
        let provided = Constraint::of_class(class_name, provided);
        let requirements = self.build_constraints(constraints, &mut named, span)?;
        if requirements.contains(&provided) {
            return Err(type_error(
                span,
                format!("cyclic instance requirement for {class_name}"),
            ));
        }
        let bound_vars = free_vars_in_constraints(std::slice::from_ref(&provided));
        for (name, ty) in &named {
            if free_vars(ty).iter().any(|var| !bound_vars.contains(var)) {
                return Err(type_error(
                    span,
                    format!("instance parameter {name} is not determined by the instance head"),
                ));
            }
        }
        let covers = |general: &Constraint, special: &Constraint| {
            match_constraint_pattern(general, special).is_some()
        };
        if let Some(index) = self.instances.iter().position(|known| {
            // Instances local to two different modules never compete.
            let disjoint =
                matches!((&known.private_to, private_to), (Some(a), Some(b)) if a.0 != b.0);
            !disjoint && covers(&known.provided, &provided) && covers(&provided, &known.provided)
        }) {
            let types = &for_type_annotation.text;
            let mut error = type_error(
                span,
                format!("there is an instance `{class_name}<{types}>` already"),
            );
            if (for_type_annotation.operator.is_some() || self.instances[index].operator.is_some())
                && let Some(earlier) = self.instance_sites.get(&index)
            {
                error.further.push(type_error(
                    *earlier,
                    format!("first instance of {class_name} is here"),
                ));
            }
            return Err(error);
        }
        self.instance_sites.insert(
            self.instances.len(),
            for_type_annotation.derived_at.unwrap_or(span),
        );
        self.instances.push(InstanceInfo {
            primitive: for_type_annotation.primitive,
            operator: for_type_annotation.operator.clone(),
            parameters: for_type_annotation.type_params.clone(),
            associated_types,
            provided,
            requirements,
            private_to: private_to.cloned(),
        });
        Ok(())
    }

    fn normalize_constraint_type(&self, ty: Type) -> Type {
        match ty {
            Type::Named(name) if self.record_schemas.contains_key(&name) => {
                Type::Record(name, Vec::new())
            }
            Type::Named(name) if self.enum_schemas.contains_key(&name) => {
                Type::Enum(name, Vec::new())
            }
            Type::List(inner) => Type::List(Box::new(self.normalize_constraint_type(*inner))),
            Type::Set(inner) => Type::Set(Box::new(self.normalize_constraint_type(*inner))),
            Type::Nullable(inner) => nullable(self.normalize_constraint_type(*inner)),
            Type::Map(key, value) => Type::Map(
                Box::new(self.normalize_constraint_type(*key)),
                Box::new(self.normalize_constraint_type(*value)),
            ),
            Type::Function(params, result) => Type::Function(
                params
                    .into_iter()
                    .map(|param| self.normalize_constraint_type(param))
                    .collect(),
                Box::new(self.normalize_constraint_type(*result)),
            ),
            Type::Record(name, args) => Type::Record(
                name,
                args.into_iter()
                    .map(|arg| self.normalize_constraint_type(arg))
                    .collect(),
            ),
            Type::Enum(name, args) => Type::Enum(
                name,
                args.into_iter()
                    .map(|arg| self.normalize_constraint_type(arg))
                    .collect(),
            ),
            Type::StructuralRecord(row) => {
                Type::StructuralRecord(Box::new(self.normalize_constraint_type(*row)))
            }
            Type::RowExtend(label, field, rest) => Type::RowExtend(
                label,
                Box::new(self.normalize_constraint_type(*field)),
                Box::new(self.normalize_constraint_type(*rest)),
            ),
            // `Option<'a>`, `#Pair<'a, 'b>`: written as an application.
            Type::Applied(head, args) => {
                let args: Vec<Type> = args
                    .into_iter()
                    .map(|arg| self.normalize_constraint_type(arg))
                    .collect();
                match self.normalize_constraint_type(*head) {
                    Type::Enum(name, given) if given.is_empty() => Type::Enum(name, args),
                    Type::Record(name, given) if given.is_empty() => Type::Record(name, args),
                    head => Type::Applied(Box::new(head), args),
                }
            }
            other => other,
        }
    }

    fn ensure_constraints_satisfied(
        &self,
        constraints: &[Constraint],
        span: Span,
    ) -> Result<(), Diagnostic> {
        for constraint in constraints {
            let resolved = self.resolve_constraint(constraint);
            let site = constraint
                .origin
                .as_ref()
                .map_or(span, |origin| origin.span);
            if !self.constraint_is_satisfied(&resolved, &mut Vec::new(), site) {
                if let Some(message) = self.equality_mismatch(&resolved, site) {
                    return Err(type_error(site, message));
                }
                let candidates = self.viable_instances(&resolved, site, &[]);
                if candidates.len() > 1 {
                    return Err(generics::ambiguity(
                        &resolved.class_name,
                        candidates.iter().map(|(head, _)| head.as_slice()),
                        site,
                        false,
                    ));
                }
                let args = resolved
                    .arguments
                    .iter()
                    .map(display_type)
                    .collect::<Vec<_>>()
                    .join(", ");
                if let Some((path, _)) = self
                    .instances
                    .iter()
                    .find(|instance| {
                        !instance.visible_at(self.lexical_site(site))
                            && match_constraint_pattern(&instance.provided, &resolved).is_some()
                    })
                    .and_then(|instance| instance.private_to.as_ref())
                {
                    return Err(type_error(
                        site,
                        format!(
                            "instance `{}<{args}>` is private to the module `{path}`. Use `export instance` to make it public",
                            resolved.class_name
                        ),
                    ));
                }
                return Err(type_error(
                    site,
                    format!(
                        "missing instance for {}<{}>{}",
                        resolved.class_name,
                        args,
                        habits::instance(&resolved.class_name, &resolved.arguments).unwrap_or("")
                    ),
                ));
            }
        }
        Ok(())
    }

    fn constraint_is_satisfied(
        &self,
        required: &Constraint,
        stack: &mut [Constraint],
        site: Span,
    ) -> bool {
        if required.is_method() || required.class_name.is_empty() {
            return true;
        }
        if required
            .arguments
            .iter()
            .any(|arg| matches!(arg, Type::Dynamic) || !free_vars(arg).is_empty())
        {
            return true;
        }
        // Built-in operator classes are resolved structurally (they have no
        // user `instance` declarations): `Num` for `-`/`*`/`/`, `Plus` for
        // `+` (numbers and string concatenation).
        if let Some(argument) = required.arguments.first() {
            let resolved = self.resolve(argument);
            match required.class_name.as_str() {
                "Num" => return resolved.is_numeric(),
                "Integral" => return resolved.is_integral(),
                "OrderedPrimitive" => {
                    return resolved.is_numeric() || matches!(resolved, Type::String);
                }
                "Plus" => {
                    return resolved.is_numeric()
                        || matches!(resolved, Type::String | Type::List(_));
                }
                _ => {}
            }
        }
        if stack.len() >= 64
            || stack.iter().any(|other| {
                other.class_name == required.class_name && other.arguments == required.arguments
            })
        {
            return false;
        }
        most_specific(&self.viable_instances(required, site, stack))
            .is_some_and(|(head, instance)| self.mismatch_at(required, head, instance).is_none())
    }

    /// What the instance that `required` means asks for in turn: `Show<'a>` for
    /// `Show<List<'a>>`.
    fn instance_requirements(&self, required: &Constraint, site: Span) -> Option<Vec<Constraint>> {
        let (provided, instance) = self.selected_instance(required, site)?;
        let replacements = match_types(&provided, &required.arguments)?;
        Some(
            instance
                .requirements
                .iter()
                .map(|constraint| replace_constraint_generics(constraint, &replacements))
                .collect(),
        )
    }

    fn lexical_site(&self, site: Span) -> Span {
        self.derived_scopes
            .iter()
            .find_map(|(generated, origin)| {
                (generated.start <= site.start && site.end <= generated.end).then_some(*origin)
            })
            .unwrap_or(site)
    }

    fn selected_instance(
        &self,
        required: &Constraint,
        site: Span,
    ) -> Option<(Vec<Type>, &InstanceInfo)> {
        most_specific(&self.viable_instances(required, site, &[])).cloned()
    }

    fn viable_instances(
        &self,
        required: &Constraint,
        site: Span,
        stack: &[Constraint],
    ) -> Vec<(Vec<Type>, &InstanceInfo)> {
        let mut next = stack.to_vec();
        next.push(required.clone());
        self.instances
            .iter()
            .filter(|instance| {
                let forwarded = self
                    .current_top_level_def
                    .as_ref()
                    .and_then(|name| self.evidence_owners.get(name));
                (instance.visible_at(self.lexical_site(site))
                    || instance
                        .private_to
                        .as_ref()
                        .is_some_and(|(owner, _)| Some(owner) == forwarded))
                    && instance.provided.class_name == required.class_name
            })
            .map(|instance| {
                // Its type may have been declared after it.
                let provided = instance.provided.arguments.iter();
                let provided = provided.map(|ty| self.normalize_constraint_type(ty.clone()));
                (provided.collect::<Vec<Type>>(), instance)
            })
            .filter(|(provided, instance)| {
                let Some(vars) = match_types(provided, &required.arguments) else {
                    return false;
                };
                instance.requirements.iter().all(|rule| {
                    let rule = replace_constraint_generics(rule, &vars);
                    self.constraint_is_satisfied(&rule, &mut next, site)
                })
            })
            .collect()
    }

    /// Whether `required` holds wherever all of `written` do.
    fn follows_from(
        &self,
        required: &Constraint,
        written: &[Constraint],
        stack: &mut Vec<Constraint>,
    ) -> bool {
        let same = |known: &Constraint| {
            known.class_name == required.class_name && known.arguments == required.arguments
        };
        if required.implied_by(written) {
            return true;
        }
        if stack.len() >= 64 || stack.iter().any(same) {
            return false;
        }
        if required.is_method()
            || required
                .arguments
                .iter()
                .any(|argument| matches!(argument, Type::Var(_)))
        {
            return false;
        }
        let site = required
            .origin
            .as_ref()
            .map_or(Span::new(0, 0), |origin| origin.span);
        if self.equality_mismatch(required, site).is_some() {
            return false;
        }
        let Some(requirements) = self.instance_requirements(required, site) else {
            return false;
        };
        stack.push(required.clone());
        let follows = requirements
            .iter()
            .all(|constraint| self.follows_from(constraint, written, stack));
        stack.pop();
        follows
    }

    fn parse_annotation_with_named_vars(
        &mut self,
        annotation: &TypeAnnotation,
        named: &mut HashMap<String, Type>,
    ) -> Type {
        // A nested declaration can mention an outer binder. Explicit
        // parameters in the inner signature have already shadowed it.
        if !self.signature_variables.is_empty() {
            for word in numeric::type_words(&annotation.text) {
                if let Some(outer) = self.signature_variables.get(word) {
                    named
                        .entry(word.to_owned())
                        .or_insert_with(|| outer.clone());
                }
            }
        }
        parse_type_annotation_with_named_vars(&annotation.text, named, &mut self.next_var)
    }

    fn infer_record_constructor(
        &mut self,
        name: &str,
        arguments: &[Expr],
        wanted: Option<Type>,
        span: Span,
    ) -> Result<Type, Diagnostic> {
        if let Some(schema) = self.record_schemas.get(name).cloned() {
            if arguments.len() != schema.fields.len() {
                return Err(wrong_field_count(name, &schema, arguments.len(), span));
            }
            let substitutions: HashMap<String, Type> = schema
                .type_params
                .iter()
                .map(|param| (param.clone(), self.fresh_var()))
                .collect();
            let type_args: Vec<Type> = schema
                .type_params
                .iter()
                .map(|param| substitutions.get(param).cloned().unwrap_or(Type::Dynamic))
                .collect();
            self.require_instances(
                generics::instantiate(&schema.constraints, &substitutions),
                span,
            );
            let made = Type::Record(name.to_string(), type_args);
            self.make_as_wanted(&made, wanted);
            for (argument, (_, expected)) in arguments.iter().zip(schema.fields.iter()) {
                let expected = substitute_generics(expected, &substitutions);
                // The declared field says what the parameters of a function are.
                if matches!(argument, Expr::Lambda { .. }) {
                    self.check_call_argument(expected, argument)?;
                    continue;
                }
                self.want(argument, &expected);
                let actual = self.infer_expr(argument)?;
                let actual = self.fit(argument, actual, &expected)?;
                self.enforce_assignable(expected, actual, argument.span())?;
            }
            Ok(made)
        } else {
            Err(self.unknown_record(name, span))
        }
    }

    /// How to make the record `name`: `Point { x = ...; y = ... }`.
    fn construction(&self, name: &str) -> String {
        let fields = self.record_schemas[name].fields.iter();
        let fields: Vec<String> = fields.map(|(field, _)| format!("{field} = ...")).collect();
        format!("{name} {{ {} }}", fields.join("; "))
    }

    fn unknown_record(&self, name: &str, span: Span) -> Diagnostic {
        let hint = if self.lookup(name).is_some() {
            format!("; `{name}(...)` is what the program has")
        } else {
            match type_import_hint(name) {
                hint if !hint.is_empty() => hint,
                _ => similar::hint(name, self.record_schemas.keys().map(String::as_str)),
            }
        };
        type_error(span, format!("unknown record `{name}`{hint}"))
    }

    fn record_schema_from_fields(
        &mut self,
        type_params: &klassic_syntax::GenericParams,
        fields: &[RecordField],
    ) -> RecordSchema {
        RecordSchema {
            constraints: generics::bounds(type_params.constraints(), type_params),
            type_params: type_params.to_vec(),
            fields: fields
                .iter()
                .map(|field| {
                    let ty = field
                        .annotation
                        .as_ref()
                        .map(|annotation| {
                            // Mirror the enum path: a bare type-parameter name
                            // (`record Box<a> { v: a }`) parses to `Named("a")`,
                            // so generify it to `Generic("a")` like enums do.
                            // Without this only the `'a` form became a type
                            // variable and `<a>` was treated as a concrete type,
                            // so `#Box(5)` failed to unify.
                            generify_named_params(
                                parse_schema_type_annotation(&annotation.text, type_params),
                                type_params,
                            )
                        })
                        .unwrap_or(Type::Dynamic);
                    (field.name.clone(), ty)
                })
                .collect(),
        }
    }

    fn lookup_record_field_type(
        &self,
        record_name: &str,
        record_args: &[Type],
        field_name: &str,
    ) -> Option<Type> {
        let schema = self.record_schemas.get(record_name)?;
        let substitutions: HashMap<String, Type> = schema
            .type_params
            .iter()
            .cloned()
            .zip(record_args.iter().cloned())
            .collect();
        schema.fields.iter().find_map(|(name, ty)| {
            (name == field_name).then(|| {
                // A method: the call passes the record as `this`. The field has
                // to be declared as one. An `a` that stands for a function on
                // such records does not make it one.
                let is_method = matches!(ty, Type::Function(params, _)
                if match params.first() {
                    Some(Type::Dynamic) => true,
                    Some(Type::Record(name, _) | Type::Named(name)) => {
                        name.trim_start_matches('#') == record_name
                    }
                    _ => false,
                });
                match substitute_generics(ty, &substitutions) {
                    Type::Function(params, result) if is_method => {
                        Type::Function(params[1..].to_vec(), result)
                    }
                    other => other,
                }
            })
        })
    }

    fn structural_row_for_record_type(
        &self,
        record_name: &str,
        record_args: &[Type],
    ) -> Option<Type> {
        let schema = self.record_schemas.get(record_name)?;
        let substitutions: HashMap<String, Type> = schema
            .type_params
            .iter()
            .cloned()
            .zip(record_args.iter().cloned())
            .collect();
        let mut row = Type::RowEmpty;
        for (name, ty) in schema.fields.iter().rev() {
            row = Type::RowExtend(
                name.clone(),
                Box::new(substitute_generics(ty, &substitutions)),
                Box::new(row),
            );
        }
        Some(row)
    }

    fn register_enum_declaration(&mut self, expr: &Expr) {
        let Expr::EnumDeclaration {
            name: enum_name,
            type_params,
            variants,
            ..
        } = expr
        else {
            return;
        };
        let mut schema_variants = Vec::new();
        for variant in variants {
            let field_types: Vec<Type> = variant
                .params
                .iter()
                .map(|(_, annotation)| {
                    generify_named_params(
                        parse_schema_type_annotation(&annotation.text, type_params),
                        type_params,
                    )
                })
                .collect();
            schema_variants.push((variant.name.clone(), field_types));
        }
        self.enum_schemas.insert(
            enum_name.clone(),
            EnumSchema {
                constraints: generics::bounds(type_params.constraints(), type_params),
                type_params: type_params.clone().into(),
                variants: schema_variants.clone(),
                declared_at: next_enum_declaration_order(),
            },
        );
        // Each constructor is a polymorphic function into the enum
        // (`Some : forall a. (a) -> Option<a>`); a nullary variant is a
        // polymorphic value of the enum type itself. The quantified
        // positions must be fresh `Var`s — `Type::Generic` is treated
        // as dynamic-like by unification (the gradual-typing escape
        // hatch), which would let payload constraints evaporate.
        for (variant_name, field_types) in schema_variants {
            let substitutions: HashMap<String, Type> = type_params
                .iter()
                .map(|param| (param.clone(), self.fresh_var()))
                .collect();
            let enum_type = Type::Enum(
                enum_name.clone(),
                type_params
                    .iter()
                    .map(|param| substitutions[param].clone())
                    .collect(),
            );
            let ty = if field_types.is_empty() {
                enum_type
            } else {
                Type::Function(
                    field_types
                        .iter()
                        .map(|field| substitute_generics(field, &substitutions))
                        .collect(),
                    Box::new(enum_type),
                )
            };
            let rules = generics::bounds(type_params.constraints(), type_params);
            let constraints = generics::instantiate(&rules, &substitutions);
            let vars = free_vars(&ty);
            self.declare(variant_name, false, ty, vars, constraints);
        }
    }

    /// Guarded arms can be unreachable, but never rule out later arms:
    /// their guards might fail. Only unguarded patterns count as covering.
    fn check_match_coverage(
        &mut self,
        scrutinee_type: &Type,
        arms: &[klassic_syntax::MatchArm],
        span: Span,
    ) -> Result<(), Diagnostic> {
        let mut closed = false;
        let mut closed_variants: HashSet<String> = HashSet::default();
        let mut closed_literals: HashSet<String> = HashSet::default();
        let scrutinee = self.resolve(scrutinee_type);
        let may_hold_null = self.mentions(&scrutinee, |ty| matches!(ty, Type::Nullable(_)));
        let scrutinee_type = without_null(&scrutinee);
        let covered_at = self.covered_before_last(arms, &scrutinee);
        for (index, arm) in arms.iter().enumerate() {
            if closed {
                return Err(type_error(
                    arm.span,
                    "unreachable match arm: a preceding pattern already matches every value",
                ));
            }
            // `Some(1)` leaves `Some(x) if ...` live, but covers `Some(1) if ...`.
            if let klassic_syntax::Pattern::Constructor { name, args, .. } = &arm.pattern {
                if closed_variants.contains(name) {
                    return Err(type_error(
                        arm.span,
                        format!(
                            "unreachable match arm: {} is already matched by a preceding arm",
                            if name == EMPTY_LIST_PATTERN {
                                "`[]`".to_string()
                            } else if name == LIST_PATTERN {
                                "a list with elements".to_string()
                            } else {
                                format!("`{name}`")
                            }
                        ),
                    ));
                }
                if arm.guard.is_some()
                    && arms[..index].iter().any(|earlier| {
                        earlier.guard.is_none() && subsumes(&earlier.pattern, &arm.pattern)
                    })
                {
                    return Err(type_error(
                        arm.span,
                        "unreachable match arm: a preceding pattern already matches these values",
                    ));
                }
                // A tuple or a record in it may leave out null.
                if arm.guard.is_none()
                    && (args.iter().all(is_open_pattern)
                        || !may_hold_null && args.iter().all(pattern_is_irrefutable))
                {
                    closed_variants.insert(name.clone());
                }
            }
            if let Some(key) = literal_pattern_key(&arm.pattern) {
                if closed_literals.contains(&key) {
                    return Err(type_error(
                        arm.span,
                        format!(
                            "unreachable match arm: {key} is already matched by a preceding arm"
                        ),
                    ));
                }
                if arm.guard.is_none() {
                    closed_literals.insert(key);
                }
            }
            if covered_at == Some(index) {
                return Err(type_error(
                    arm.span,
                    "unreachable match arm: preceding patterns already match every value",
                ));
            }
            if arm.guard.is_none()
                && self
                    .uncovered(&[vec![&arm.pattern]], std::slice::from_ref(&scrutinee))
                    .is_none()
            {
                closed = true;
            }
        }
        if closed {
            return Ok(());
        }
        if matches!(scrutinee, Type::Nullable(_)) && !closed_literals.contains("`null`") {
            // `val (a, b) = pair` is one of these as well.
            if let [arm] = arms
                && pattern_is_irrefutable(&arm.pattern)
            {
                return Err(type_error(span, nullable::may_be_null(&scrutinee)));
            }
            return Err(type_error(
                span,
                format!(
                    "match on a {} is not exhaustive: missing null",
                    display_type(&scrutinee)
                ),
            ));
        }
        // A `Boolean` scrutinee has a finite domain, so an unguarded match
        // without a wildcard (which would have set `closed` above) is
        // exhaustive only when both `true` and `false` appear — mirroring
        // the enum check below and the nested `patterns_cover` rule.
        if let Type::Bool = self.resolve(scrutinee_type) {
            let unguarded: Vec<&klassic_syntax::Pattern> = arms
                .iter()
                .filter(|arm| arm.guard.is_none())
                .map(|arm| &arm.pattern)
                .collect();
            if self.patterns_cover(&unguarded, &Type::Bool) {
                return Ok(());
            }
            let has_true = unguarded
                .iter()
                .any(|p| matches!(p, klassic_syntax::Pattern::LiteralBool { value: true, .. }));
            let has_false = unguarded
                .iter()
                .any(|p| matches!(p, klassic_syntax::Pattern::LiteralBool { value: false, .. }));
            let missing = match (has_true, has_false) {
                (true, false) => "false",
                (false, true) => "true",
                _ => "true, false",
            };
            return Err(type_error(
                span,
                format!("match on `Boolean` is not exhaustive: missing {missing}"),
            ));
        }
        let (enum_name, schema, enum_args) = match self.resolve(scrutinee_type) {
            Type::Enum(name, args) => match self.enum_schemas.get(&name) {
                Some(schema) => (name, schema.clone(), args),
                None => return Ok(()),
            },
            Type::List(element) => ("List".to_string(), list_schema(), vec![*element]),
            Type::Record(name, args)
                if arms.iter().any(|arm| {
                    matches!(arm.pattern, klassic_syntax::Pattern::Constructor { .. })
                }) && self.record_schemas.contains_key(&name) =>
            {
                let schema = self.record_schemas[&name].as_variant(&name);
                (name, schema, args)
            }
            Type::Dynamic | Type::Null => return Ok(()),
            ty => {
                return Err(type_error(
                    span,
                    format!(
                        "match on `{}` is not exhaustive: it needs a `case _`",
                        display_type(&ty)
                    ),
                ));
            }
        };
        let patterns: Vec<&klassic_syntax::Pattern> = arms
            .iter()
            .filter(|arm| arm.guard.is_none())
            .map(|arm| &arm.pattern)
            .collect();
        let rows: Vec<Vec<&klassic_syntax::Pattern>> =
            patterns.iter().map(|pattern| vec![*pattern]).collect();
        let missing: Vec<String> = schema
            .variants
            .iter()
            .filter_map(|(variant, fields)| {
                let example =
                    self.uncovered_variant(&rows, variant, &schema, fields, &enum_args, &[])?;
                Some(example.join(""))
            })
            .collect();
        if missing.is_empty() {
            Ok(())
        } else {
            let shown = if is_tuple_name(&enum_name) {
                "a tuple".to_string()
            } else {
                format!("`{enum_name}`")
            };
            Err(type_error(
                span,
                format!(
                    "match on {shown} is not exhaustive: missing {}",
                    missing.join(", ")
                ),
            ))
        }
    }

    /// The first arm made unreachable by several earlier arms together.
    /// Only a failing match needs more than one check of the prefix: coverage
    /// is monotone, so a binary search locates the first redundant arm.
    fn covered_before_last(&self, arms: &[klassic_syntax::MatchArm], ty: &Type) -> Option<usize> {
        if !matches!(
            without_null(ty),
            Type::Bool | Type::Enum(..) | Type::Record(..) | Type::List(_)
        ) {
            return None;
        }
        let (_, prefix) = arms.split_last()?;
        // A single catch-all and its successors are checked directly.
        let mut high = prefix
            .iter()
            .position(|arm| arm.guard.is_none() && is_open_pattern(&arm.pattern))
            .unwrap_or(prefix.len());
        let covers = |len| {
            let patterns = arms[..len]
                .iter()
                .filter(|arm| arm.guard.is_none())
                .map(|arm| &arm.pattern)
                .collect::<Vec<_>>();
            self.patterns_cover(&patterns, ty)
        };
        if high < 2 || !covers(high) {
            return None;
        }
        let mut low = 1;
        while low < high {
            let mid = low + (high - low) / 2;
            if covers(mid) {
                high = mid;
            } else {
                low = mid + 1;
            }
        }
        Some(high)
    }

    /// Whether `patterns` cover every value of `ty`.
    fn patterns_cover(&self, patterns: &[&klassic_syntax::Pattern], ty: &Type) -> bool {
        let rows: Vec<Vec<&klassic_syntax::Pattern>> =
            patterns.iter().map(|pattern| vec![*pattern]).collect();
        self.uncovered(&rows, std::slice::from_ref(ty)).is_none()
    }

    /// Values of `types`, as patterns, that none of `rows` matches, each row
    /// having one pattern for each type. `None` when every value is matched.
    fn uncovered(
        &self,
        rows: &[Vec<&klassic_syntax::Pattern>],
        types: &[Type],
    ) -> Option<Vec<String>> {
        use klassic_syntax::Pattern;
        let Some((first, rest)) = types.split_first() else {
            return rows.is_empty().then(Vec::new);
        };
        // The rows left for a first value that no pattern but a name matches.
        let open_rows = || -> Vec<Vec<&Pattern>> {
            rows.iter()
                .filter(|row| pattern_is_irrefutable(row[0]))
                .map(|row| row[1..].to_vec())
                .collect()
        };
        let starting_with = |value: &str, others: Vec<String>| {
            let mut example = vec![value.to_string()];
            example.extend(others);
            example
        };
        if rows.iter().all(|row| is_open_pattern(row[0])) {
            let others = self.uncovered(&open_rows(), rest)?;
            return Some(starting_with("_", others));
        }
        match self.resolve(first) {
            Type::Nullable(inner) => {
                let is_null = |row: &&Vec<&Pattern>| matches!(row[0], Pattern::LiteralNull { .. });
                let nulls: Vec<Vec<&Pattern>> = rows
                    .iter()
                    .filter(|row| is_null(row) || is_open_pattern(row[0]))
                    .map(|row| row[1..].to_vec())
                    .collect();
                if let Some(others) = self.uncovered(&nulls, rest) {
                    return Some(starting_with("null", others));
                }
                let values: Vec<Vec<&Pattern>> =
                    rows.iter().filter(|row| !is_null(row)).cloned().collect();
                let mut types = vec![*inner];
                types.extend_from_slice(rest);
                self.uncovered(&values, &types)
            }
            Type::Bool => [true, false].into_iter().find_map(|wanted| {
                let left: Vec<Vec<&Pattern>> = rows
                    .iter()
                    .filter(|row| match row[0] {
                        Pattern::LiteralBool { value, .. } => *value == wanted,
                        other => pattern_is_irrefutable(other),
                    })
                    .map(|row| row[1..].to_vec())
                    .collect();
                let others = self.uncovered(&left, rest)?;
                Some(starting_with(&wanted.to_string(), others))
            }),
            Type::Enum(enum_name, enum_args) if self.enum_schemas.contains_key(&enum_name) => {
                let schema = &self.enum_schemas[&enum_name];
                schema.variants.iter().find_map(|(variant, fields)| {
                    self.uncovered_variant(rows, variant, schema, fields, &enum_args, rest)
                })
            }
            Type::Record(name, args) if self.record_schemas.contains_key(&name) => {
                let schema = self.record_schemas[&name].as_variant(&name);
                schema.variants.iter().find_map(|(variant, fields)| {
                    self.uncovered_variant(rows, variant, &schema, fields, &args, rest)
                })
            }
            Type::List(element) => {
                let schema = list_schema();
                let element = [*element];
                schema.variants.iter().find_map(|(variant, fields)| {
                    self.uncovered_variant(rows, variant, &schema, fields, &element, rest)
                })
            }
            _ => {
                let others = self.uncovered(&open_rows(), rest)?;
                Some(starting_with("_", others))
            }
        }
    }

    /// `uncovered` for first values that are of one variant.
    fn uncovered_variant(
        &self,
        rows: &[Vec<&klassic_syntax::Pattern>],
        variant: &str,
        schema: &EnumSchema,
        fields: &[Type],
        enum_args: &[Type],
        rest: &[Type],
    ) -> Option<Vec<String>> {
        use klassic_syntax::Pattern;
        let anything = Pattern::Wildcard {
            span: Span::new(0, 0),
        };
        let left: Vec<Vec<&Pattern>> = rows
            .iter()
            .filter_map(|row| {
                let mut patterns: Vec<&Pattern> = match row[0] {
                    Pattern::Constructor { name, args, .. } if name == variant => {
                        args.iter().collect()
                    }
                    Pattern::Variable { .. } | Pattern::Wildcard { .. } => {
                        vec![&anything; fields.len()]
                    }
                    _ => return None,
                };
                patterns.extend(&row[1..]);
                Some(patterns)
            })
            .collect();
        let substitutions: HashMap<String, Type> = schema
            .type_params
            .iter()
            .cloned()
            .zip(enum_args.iter().cloned())
            .collect();
        let mut types: Vec<Type> = fields
            .iter()
            .map(|field| substitute_generics(field, &substitutions))
            .collect();
        types.extend_from_slice(rest);
        let mut example = self.uncovered(&left, &types)?;
        let others = example.split_off(fields.len());
        let shown = if is_tuple_name(variant) { "" } else { variant };
        let whole = if variant == EMPTY_LIST_PATTERN {
            "[]".to_string()
        } else if variant == LIST_PATTERN {
            match example[1].as_str() {
                "[]" => format!("[{}]", example[0]),
                "_" => format!("[{}, ..._]", example[0]),
                others => format!("[{}, {}", example[0], &others[1..]),
            }
        } else if let Some(record) = variant.strip_prefix(RECORD_PATTERN) {
            let names = self.record_schemas[record].fields.iter();
            let parts: Vec<String> = names
                .zip(&example)
                .filter(|(_, part)| *part != "_")
                .map(|((name, _), part)| format!("{name} = {part}"))
                .collect();
            if parts.is_empty() {
                format!("{record} {{}}")
            } else {
                format!("{record} {{ {} }}", parts.join("; "))
            }
        } else if fields.is_empty() {
            shown.to_string()
        } else {
            format!("{shown}({})", example.join(", "))
        };
        let mut result = vec![whole];
        result.extend(others);
        Some(result)
    }

    /// Look up the enum owning `variant`, returning the enum name, its
    /// type parameters, and the variant's field types (over
    /// `Type::Generic` parameters).
    /// Resolve a constructor name against a specific enum, used to
    /// disambiguate a constructor shared by several enums in favour of the
    /// match scrutinee's own enum.
    fn enum_variant_schema_in(
        &self,
        enum_name: &str,
        variant: &str,
    ) -> Option<(String, Vec<String>, Vec<Type>)> {
        let schema = self.enum_schemas.get(enum_name)?;
        let (_, fields) = schema.variants.iter().find(|(name, _)| name == variant)?;
        Some((
            enum_name.to_string(),
            schema.type_params.clone(),
            fields.clone(),
        ))
    }

    /// What a constructor name without a scrutinee stands for: the variant of
    /// the most recently declared enum that has one of this name.
    fn enum_variant_schema(&self, variant: &str) -> Option<(String, Vec<String>, Vec<Type>)> {
        self.enum_variant_schema_in(self.enum_schemas.latest_with(variant)?, variant)
    }

    fn announce_all_methods(&mut self, expressions: &[Expr]) {
        for expression in expressions {
            if let Expr::ExtensionDeclaration {
                type_params,
                receiver_type,
                methods,
                ..
            } = expression
                && type_params.is_empty()
            {
                self.announce_methods(receiver_type, methods);
                self.announced
                    .extend(methods.iter().filter_map(|method| match method {
                        Expr::DefDecl { name, .. } | Expr::CompiledBinding { name, .. } => {
                            Some((receiver_type.text.trim().to_string(), name.clone()))
                        }
                        _ => None,
                    }));
            }
        }
    }

    /// Make the methods of an extension known to those above them, where what
    /// is written says all about their types.
    fn announce_methods(&mut self, receiver_type: &TypeAnnotation, methods: &[Expr]) {
        for method in methods {
            if let Expr::CompiledBinding { name, header, .. } = method
                && let Ok(scheme) = postcard::from_bytes::<StoredType>(&header.scheme)
            {
                let stored = self.adopt_stored_type(&scheme);
                register_user_extension_method(receiver_type, name.clone(), stored);
                continue;
            }
            let Expr::DefDecl { name, details, .. } = method else {
                continue;
            };
            let DefDetails {
                type_params,
                params,
                param_annotations,
                return_annotation: Some(result),
                ..
            } = &**details
            else {
                continue;
            };
            let written: Vec<&TypeAnnotation> = param_annotations.iter().flatten().collect();
            if !type_params.is_empty() || written.len() != params.len() {
                continue;
            }
            let mut named = HashMap::default();
            let mut types: Vec<Type> = std::iter::once(receiver_type)
                .chain(written)
                .chain([result])
                .map(|annotation| self.parse_annotation_with_named_vars(annotation, &mut named))
                .collect();
            let Some(result) = types.pop() else { continue };
            if named.is_empty()
                && types
                    .iter()
                    .chain([&result])
                    .all(|ty| free_vars(ty).is_empty())
            {
                let method = StoredType {
                    ty: Type::Function(types, Box::new(result)),
                    generalized_vars: Vec::new(),
                    constraints: Vec::new(),
                };
                register_user_extension_method(receiver_type, name.clone(), method);
            }
        }
    }

    fn infer_extension_declaration(
        &mut self,
        type_params: &[String],
        this_name: &str,
        receiver_type: &TypeAnnotation,
        methods: &[Expr],
        _span: Span,
    ) -> Result<Type, Diagnostic> {
        self.announce_methods(receiver_type, methods);
        let receiver = receiver_type.text.trim();
        self.announced.retain(|(known, _)| known != receiver);
        if self.restored_methods {
            let saved = std::mem::take(&mut self.restored_extension);
            debug_assert_eq!(saved.len(), methods.len());
            for (method, binding) in methods.iter().zip(saved) {
                let Expr::DefDecl { name, .. } = method else {
                    unreachable!()
                };
                self.note_open_method(&binding.ty, &binding.generalized_vars);
                register_user_extension_method(receiver_type, name.clone(), binding);
            }
            return Ok(Type::Unit);
        }
        for method in methods {
            // A dispatch rewrite can specialize just one member of a
            // group. Its siblings still have their original schemes.
            if let Expr::CompiledBinding { name, header, span } = method {
                let scheme: StoredType = postcard::from_bytes(&header.scheme)
                    .map_err(|_| type_error(*span, "invalid extension scheme"))?;
                let scheme = self.adopt_stored_type(&scheme);
                self.note_open_method(&scheme.ty, &scheme.generalized_vars);
                register_user_extension_method(receiver_type, name.clone(), scheme);
                continue;
            }
            let Expr::DefDecl {
                name,
                details,
                body,
                span,
                ..
            } = method
            else {
                continue;
            };
            let DefDetails {
                constraints,
                params,
                param_annotations,
                return_annotation,
                ..
            } = &**details;

            let is_open = |annotation: &Option<TypeAnnotation>| {
                annotation
                    .as_ref()
                    .is_none_or(|annotation| annotation.text.contains('\''))
            };
            self.uses_left_out = !type_params.is_empty()
                || receiver_type.text.contains('\'')
                || param_annotations.iter().any(is_open);
            let mut named = HashMap::default();
            for type_param in type_params.iter().chain(&details.type_params) {
                named
                    .entry(type_param.clone())
                    .or_insert_with(|| self.fresh_var());
            }
            let receiver_ty = self.parse_annotation_with_named_vars(receiver_type, &mut named);
            let mut param_types = vec![receiver_ty.clone()];
            for annotation in param_annotations {
                let ty = match annotation {
                    Some(annotation) => {
                        self.parse_annotation_with_named_vars(annotation, &mut named)
                    }
                    None => self.fresh_var(),
                };
                param_types.push(ty);
            }
            while param_types.len() < params.len() + 1 {
                param_types.push(self.fresh_var());
            }
            let return_type = return_annotation
                .as_ref()
                .map(|annotation| self.parse_annotation_with_named_vars(annotation, &mut named))
                .unwrap_or_else(|| self.open_return_type(body));
            if name == "toString" {
                self.unify(Type::String, return_type.clone(), *span)?;
            }
            let resolved_constraints = self.build_constraints(constraints, &mut named, *span)?;
            let function_type = Type::Function(param_types.clone(), Box::new(return_type.clone()));

            // Register the method's tentative type before checking the
            // body so recursive `this.method(...)` calls resolve.
            let preliminary_stored = StoredType {
                ty: function_type.clone(),
                generalized_vars: Vec::new(),
                constraints: resolved_constraints.clone(),
            };
            register_user_extension_method(receiver_type, name.clone(), preliminary_stored);

            self.push_scope();
            self.declare(
                this_name.to_string(),
                false,
                receiver_ty.clone(),
                Vec::new(),
                Vec::new(),
            );
            for (param, ty) in params.iter().zip(param_types.iter().skip(1)) {
                self.declare(param.clone(), false, ty.clone(), Vec::new(), Vec::new());
            }
            let constraints_before = self.inferred_constraints.len();
            let outer = self.promised.len();
            self.promised.extend(resolved_constraints.iter().cloned());
            let body_type = if self.skims(method, &param_types, &return_type) {
                return_type.clone()
            } else {
                self.infer_returning_body(body, &return_type, &named)?
            };
            self.pop_scope();

            let body_type = self.fit(body, body_type, &return_type)?;
            let resolved_return = self.enforce_assignable(return_type, body_type, body.span())?;
            self.promised.truncate(outer);
            let resolved_params = param_types
                .into_iter()
                .map(|param| self.resolve(&param))
                .collect::<Vec<_>>();
            let final_type =
                Type::Function(resolved_params, Box::new(self.resolve(&resolved_return)));
            let (final_type, generalized_vars, resolved_constraints) = self
                .generalize_with_operator_constraints(
                    constraints_before,
                    &final_type,
                    resolved_constraints,
                    *span,
                )?;
            self.note_method(*span, &final_type, type_params, &named);
            self.note_open_method(&final_type, &generalized_vars);
            let stored = StoredType {
                ty: final_type,
                generalized_vars,
                constraints: resolved_constraints,
            };
            register_user_extension_method(receiver_type, name.clone(), stored);
        }
        Ok(Type::Unit)
    }

    fn record_method_use(&mut self, receiver: &Type, name: &str, span: Span, ty: &Type) {
        if self.function_uses.is_none() {
            return;
        }
        let Type::Function(params, result) = ty else {
            return;
        };
        let params = std::iter::once(receiver.clone()).chain(params.iter().cloned());
        self.method_uses.push(RecordedUse {
            enclosing_def: self.current_top_level_def.clone(),
            name: name.to_string(),
            span,
            ty: Type::Function(params.collect(), result.clone()),
            generic: true,
            constrained: false,
            open_methods: false,
            local: false,
        });
    }

    /// What to say about a name that does not exist: a module that has it, or
    /// a name in scope that is almost the same.
    fn name_hint(&self, name: &str) -> String {
        if self.own_variables.contains(name) {
            return " -- it is made further down; a function can use it if it is written below it"
                .to_string();
        }
        let mut import = import_hint(name);
        // `run` and `appendText` are likely not those of `std.gui`.
        if habits::is_about_files(name)
            || ["Process", "Dir"]
                .iter()
                .any(|module| self.lookup(&format!("{module}#{name}")).is_some())
        {
            import.clear();
        }
        if !import.is_empty() {
            return import;
        }
        if self.record_schemas.contains_key(name) {
            return format!("; a record is made by `{}`", self.construction(name));
        }
        if let Some(schema) = self.enum_schemas.by_name.get(name)
            && let Some((variant, _)) = schema.variants.first()
        {
            return format!("; a case of an enum stands alone: `{variant}`");
        }
        if let Some(instead) = habits::variable(name) {
            return format!("; {instead}");
        }
        // Builtins with a prefix: `isDirectory` for `Dir#isDirectory`.
        let mut prefixed: Vec<&str> = self
            .scopes
            .iter()
            .flat_map(|scope| scope.keys())
            .filter(|known| {
                known
                    .split_once('#')
                    .is_some_and(|(_, member)| member == name)
            })
            .map(String::as_str)
            .collect();
        prefixed.sort_unstable();
        if !prefixed.is_empty() {
            return format!("; there is `{}`", prefixed.join("`, `"));
        }
        let known = self
            .scopes
            .iter()
            .flat_map(|scope| scope.keys())
            .filter(|known| !known.starts_with(['_', '$']) && !known.contains('#'));
        let hint = similar::hint(name, known.map(String::as_str));
        if hint.is_empty() {
            return longer_names_hint(name);
        }
        hint
    }

    /// The same for a method or a field of a `target`.
    fn member_hint(&mut self, target: &Type, field: &str) -> String {
        let resolved = self.resolve(target);
        let is_missing = stdlib_module_extending(&display_type(&resolved), field).is_none();
        // A module that has the method says so, by the message that asks for
        // its import; a guess at another name would hide that.
        if !is_missing {
            return String::new();
        }
        if let Some(instead) = habits::member(&resolved, field) {
            return format!("; {instead}");
        }
        if let Some(meant) = habits::method(&resolved, field)
            && is_missing
        {
            return format!("; did you mean `{meant}`?");
        }
        // Lists have many more methods.
        if matches!(&resolved, Type::Enum(name, _) if name == ARRAY)
            && is_missing
            && let Some(module) = stdlib_module_extending("List<a>", field)
        {
            return format!("; a list has it, `xs.toList().{field}(...)` with `import {module}`");
        }
        let mut known: Vec<String> = BUILTIN_METHODS
            .iter()
            .filter(|method| self.builtin_value_method_type(target, method).is_some())
            .map(|method| method.to_string())
            .collect();
        known.extend(extension_methods_of(&resolved));
        if let Type::Record(name, _) | Type::Named(name) = &resolved
            && let Some(schema) = self.record_schemas.get(name)
        {
            known.extend(schema.fields.iter().map(|(name, _)| name.clone()));
        }
        let similar = similar::hint(field, known.iter().map(String::as_str));
        let is_small = matches!(resolved, Type::Record(..) | Type::Enum(..));
        if !similar.is_empty() || !is_small || !is_missing {
            return similar;
        }
        // Say everything a small type has.
        known.retain(|name| !name.contains("__") && !name.contains('$') && name != "toString");
        known.sort_unstable();
        known.dedup();
        if known.len() > MAX_LISTED_MEMBERS
            && let Type::Record(name, _) | Type::Enum(name, _) = &resolved
            && let Some(module) = stdlib_module_with_type(name)
        {
            return format!("; `klassic doc --brief {module}` lists what it has");
        }
        if known.is_empty() || known.len() > MAX_LISTED_MEMBERS {
            return String::new();
        }
        format!("; it has `{}`", known.join("`, `"))
    }

    /// The type of `target.field`, a method or a field. `written_here` says
    /// whether that stands at `span`, not in a function used there.
    fn member_type(
        &mut self,
        target_type: &Type,
        field: &str,
        span: Span,
        written_here: bool,
    ) -> Result<Type, Diagnostic> {
        self.select_method(None);
        if written_here {
            let kind = dispatch_key_for_type(&self.resolve(target_type));
            self.receivers
                .entry(span)
                .and_modify(|known| {
                    if *known != kind {
                        *known = None;
                    }
                })
                .or_insert_with(|| kind.clone());
        }
        // Nothing is known of what comes from a part that failed, and the
        // mistake there has been noted.
        if self.has_failed && self.resolve(target_type) == Type::Dynamic {
            return Ok(Type::Dynamic);
        }
        if field != "toString" {
            self.reject_null(target_type, span)?;
        }
        if let Some(method_type) = self.builtin_value_method_type(target_type, field) {
            // What a fold builds up can be a function, whose type the native
            // compiler needs.
            if written_here && field == "foldLeft" {
                self.record_method_use(target_type, field, span, &method_type);
            }
            return Ok(method_type);
        }
        let private = self.private_methods.lookup(
            field,
            dispatch_key_for_type(&self.resolve(target_type)).as_deref(),
            span,
        );
        if let Some(Ok(name)) = &private
            && let Some(method_type) = self.user_extension_method_type(target_type, name, span)
        {
            self.select_method(Some((target_type, name)));
            if written_here {
                if let Some(receiver) = dispatch_key_for_type(&self.resolve(target_type)) {
                    self.private_methods.select(span, receiver, name.clone());
                }
                if !self.uses_left_out {
                    self.record_method_use(target_type, name, span, &method_type);
                }
            }
            return Ok(method_type);
        }
        if let Some(method_type) = self.user_extension_method_type(target_type, field, span) {
            self.select_method(Some((target_type, field)));
            if written_here && !self.uses_left_out {
                self.record_method_use(target_type, field, span, &method_type);
            }
            return Ok(method_type);
        }
        let resolved = self.resolve(target_type);
        if let Some(Err(module)) = private
            && !matches!(&resolved, Type::Record(name, _) | Type::Named(name)
                if self.record_schemas.get(name).is_some_and(|schema| schema.fields.iter().any(|(name, _)| name == field)))
        {
            return Err(type_error(
                span,
                format!(
                    "method `{field}` is private to the module `{module}`. Use `export extension` to make it public"
                ),
            ));
        }
        match resolved {
            Type::Enum(name, args) if tuple_part(&name, field).is_some() => {
                Ok(args[tuple_part(&name, field).unwrap_or(0)].clone())
            }
            Type::Record(name, args) => match self.lookup_record_field_type(&name, &args, field) {
                Some(ty) => Ok(ty),
                None => {
                    let hint = self.member_hint(target_type, field);
                    Err(type_error(
                        span,
                        format!("record `{name}` does not have a `{field}` field{hint}"),
                    ))
                }
            },
            Type::StructuralRecord(row) => {
                let field_type = self.fresh_var();
                let row_tail = self.fresh_row_var();
                let expected = Type::StructuralRecord(Box::new(Type::RowExtend(
                    field.to_string(),
                    Box::new(field_type.clone()),
                    Box::new(row_tail),
                )));
                let _ = self.unify(Type::StructuralRecord(row), expected, span)?;
                Ok(self.resolve(&field_type))
            }
            Type::Named(name) => {
                self.lookup_record_field_type(&name, &[], field)
                    .ok_or_else(|| {
                        type_error(
                            span,
                            format!("record `{name}` does not have a `{field}` field"),
                        )
                    })
            }
            Type::Dynamic | Type::Null | Type::Var(_) | Type::RowVar(_) => {
                let field_type = self.fresh_var();
                let row_tail = self.fresh_row_var();
                let expected = Type::StructuralRecord(Box::new(Type::RowExtend(
                    field.to_string(),
                    Box::new(field_type.clone()),
                    Box::new(row_tail),
                )));
                let _ = self.unify(target_type.clone(), expected, span)?;
                Ok(self.resolve(&field_type))
            }
            other
                if let hint = self.member_hint(&other, field)
                    && !hint.is_empty() =>
            {
                Err(type_error(
                    span,
                    format!(
                        "no method or field `{field}` on {}{hint}",
                        display_type(&other)
                    ),
                ))
            }
            other if let Some(module) = stdlib_module_extending(&display_type(&other), field) => {
                Err(type_error(
                    span,
                    format!(
                        "no method or field `{field}` on {} -- `import {module}` brings one",
                        display_type(&other)
                    ),
                ))
            }
            other => Err(type_error(
                span,
                match stdlib_module_defining(field) {
                    // A program only sees the modules it imports. Saying
                    // where the name lives covers a forgotten import and
                    // the plain typo.
                    Some((module, true)) => format!(
                        "no method or field `{}` on {} -- `{module}` defines a function \
                         `{}`, not a method; call it as `{}(value, ...)` after \
                         `import {module}`",
                        field,
                        display_type(&other),
                        field,
                        field
                    ),
                    Some((module, false)) => format!(
                        "no method or field `{}` on {} -- `{module}` defines a `{}`, \
                         so check the receiver's type and that `import {module}` is there",
                        field,
                        display_type(&other),
                        field
                    ),
                    None => {
                        format!("no method or field `{}` on {}", field, display_type(&other))
                    }
                },
            )),
        }
    }

    fn user_extension_method_type(
        &mut self,
        target: &Type,
        field: &str,
        span: Span,
    ) -> Option<Type> {
        let resolved = self.resolve(target);
        let stored = resolve_user_extension_method_type(&resolved, field)?;
        let adopted = self.adopt_stored_type(&stored);
        let (instantiated, constraints) = self.instantiate_binding_signature(&Binding {
            mutable: false,
            ty: adopted.ty,
            generalized_vars: adopted.generalized_vars,
            constraints: adopted.constraints,
            builtin: false,
            number: 0,
            shared: false,
            open: Vec::new(),
        });
        self.require_methods(&constraints, span);
        match instantiated {
            Type::Function(mut params, ret) if !params.is_empty() => {
                // Unify the receiver against the declared `this` type before
                // dropping it, so the receiver's concrete type arguments flow
                // into the method's type variables (and a concrete receiver
                // mismatch is rejected). `dispatch_key_for_type` keys only on
                // the type constructor, so without this an
                // `extension (this: List<Int>)` applied to a `List<String>`
                // kept `Int` and silently accepted ill-typed arguments, and a
                // generic `extension <a>(this: Box<a>)` left `a` free.
                let this_param = params.remove(0);
                self.unify(this_param.clone(), resolved.clone(), span)
                    .ok()?;
                // A method of `List<Int>` is none of `List<Double>`.
                self.require_same_numbers(&this_param, &resolved, span)
                    .ok()?;
                self.require_instances(constraints, span);
                Some(Type::Function(params, ret))
            }
            other => Some(other),
        }
    }

    fn builtin_value_method_type(&mut self, target: &Type, field: &str) -> Option<Type> {
        let resolved = self.resolve(target);
        match resolved {
            numeric_type!()
            | Type::Bool
            | Type::Unit
            | Type::Record(_, _)
            | Type::Enum(_, _)
            | Type::Named(_) => match field {
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                _ => None,
            },
            Type::Nullable(_) => {
                (field == "toString").then(|| Type::Function(vec![], Box::new(Type::String)))
            }
            Type::String => match field {
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                "substring" => Some(Type::Function(
                    vec![Type::Int, Type::Int],
                    Box::new(Type::String),
                )),
                "at" => Some(Type::Function(vec![Type::Int], Box::new(Type::String))),
                "matches" => Some(Type::Function(vec![Type::String], Box::new(Type::Bool))),
                "split" => Some(Type::Function(
                    vec![Type::String],
                    Box::new(Type::List(Box::new(Type::String))),
                )),
                "trim" | "trimLeft" | "trimRight" | "toLowerCase" | "toUpperCase" | "reverse" => {
                    Some(Type::Function(vec![], Box::new(Type::String)))
                }
                "replace" | "replaceAll" => Some(Type::Function(
                    vec![Type::String, Type::String],
                    Box::new(Type::String),
                )),
                "startsWith" | "endsWith" | "contains" => {
                    Some(Type::Function(vec![Type::String], Box::new(Type::Bool)))
                }
                "isEmpty" | "isEmptyString" => Some(Type::Function(vec![], Box::new(Type::Bool))),
                "indexOf" | "lastIndexOf" => {
                    Some(Type::Function(vec![Type::String], Box::new(Type::Int)))
                }
                "length" => Some(Type::Function(vec![], Box::new(Type::Int))),
                "repeat" => Some(Type::Function(vec![Type::Int], Box::new(Type::String))),
                "padStart" | "padEnd" => Some(Type::Function(
                    vec![Type::Int, Type::String],
                    Box::new(Type::String),
                )),
                "parseInt" => Some(Type::Function(vec![], Box::new(Type::Int))),
                "parseLong" => Some(Type::Function(vec![], Box::new(Type::Int64))),
                "parseDouble" => Some(Type::Function(vec![], Box::new(Type::Double))),
                "parseIntOr" => Some(Type::Function(vec![Type::Int], Box::new(Type::Int))),
                "parseDoubleOr" => Some(Type::Function(vec![Type::Double], Box::new(Type::Double))),
                "isInteger" | "isDouble" => Some(Type::Function(vec![], Box::new(Type::Bool))),
                _ => None,
            },
            Type::List(inner) => match field {
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                "head" => Some(Type::Function(vec![], inner.clone())),
                "tail" => Some(Type::Function(vec![], Box::new(Type::List(inner.clone())))),
                "size" => Some(Type::Function(vec![], Box::new(Type::Int))),
                "isEmpty" => Some(Type::Function(vec![], Box::new(Type::Bool))),
                // `xs.contains(x)` over a `List<a>` requires `x` to be the
                // element type `a` rather than `Dynamic`, so e.g.
                // `[1 2 3].contains("s")` on a `List<Int>` is a type error
                // instead of a silently-accepted always-false membership test.
                "contains" => Some(Type::Function(
                    vec![inner.as_ref().clone()],
                    Box::new(Type::Bool),
                )),
                "join" => Some(Type::Function(vec![Type::String], Box::new(Type::String))),
                // `xs.map(f)` over a `List<a>` is element-aware: `f` must
                // accept the element type `a` and the result is `List<b>` for
                // whatever `f` returns. This rejects, e.g., a `(b: Bool) => _`
                // mapper applied to a `List<Int>` instead of silently typing
                // the call as `Dynamic`.
                "map" => {
                    let result = self.fresh_var();
                    let mapper =
                        Type::Function(vec![inner.as_ref().clone()], Box::new(result.clone()));
                    Some(Type::Function(
                        vec![mapper],
                        Box::new(Type::List(Box::new(result))),
                    ))
                }
                // Accepts both `xs.foldLeft(init, f)` (two args at
                // once) and `xs.foldLeft(init)(f)` (curried) — the
                // latter partial-applies this type, and the runtime
                // goes through apply_callable so the partial completes.
                // `xs.foldLeft(init, f)` over a `List<a>` ties the folder to
                // the element type: `init` and the result share an
                // accumulator type `b`, and `f` is `(b, a) -> b`. This
                // rejects, e.g., a folder that treats the `Int` element as a
                // `String`, instead of typing every position as `Dynamic`.
                "foldLeft" => {
                    let acc = self.fresh_var();
                    let folder = Type::Function(
                        vec![acc.clone(), inner.as_ref().clone()],
                        Box::new(acc.clone()),
                    );
                    Some(Type::Function(vec![acc.clone(), folder], Box::new(acc)))
                }
                _ => None,
            },
            Type::Map(key, value) => match field {
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                // `m.containsKey(k)` / `m.containsValue(v)` / `m.get(k)` take the
                // map's declared key/value type rather than `Dynamic`, matching
                // `getOrElse`/`put`/`remove` below: a wrong-typed lookup such as
                // `%["a": 1].get(99)` is a type error instead of being silently
                // accepted. `get` answers null for an absent key.
                "containsKey" => Some(Type::Function(vec![(*key).clone()], Box::new(Type::Bool))),
                "containsValue" => {
                    Some(Type::Function(vec![(*value).clone()], Box::new(Type::Bool)))
                }
                "get" => Some(Type::Function(
                    vec![(*key).clone()],
                    Box::new(nullable((*value).clone())),
                )),
                "getOrElse" => Some(Type::Function(
                    vec![(*key).clone(), (*value).clone()],
                    Box::new((*value).clone()),
                )),
                "keys" => Some(Type::Function(
                    vec![],
                    Box::new(Type::List(Box::new((*key).clone()))),
                )),
                "values" => Some(Type::Function(
                    vec![],
                    Box::new(Type::List(Box::new((*value).clone()))),
                )),
                "isEmpty" => Some(Type::Function(vec![], Box::new(Type::Bool))),
                "size" => Some(Type::Function(vec![], Box::new(Type::Int))),
                "put" => Some(Type::Function(
                    vec![(*key).clone(), (*value).clone()],
                    Box::new(Type::Map(key.clone(), value.clone())),
                )),
                "remove" => Some(Type::Function(
                    vec![(*key).clone()],
                    Box::new(Type::Map(key.clone(), value.clone())),
                )),
                _ => None,
            },
            Type::Set(inner) => match field {
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                // `s.contains(x)` requires `x` to be the element type, matching
                // `add`/`remove` below: a cross-type membership test such as
                // `%(1 2 3).contains("s")` is rejected instead of typed `Dynamic`.
                "contains" => Some(Type::Function(vec![(*inner).clone()], Box::new(Type::Bool))),
                "isEmpty" => Some(Type::Function(vec![], Box::new(Type::Bool))),
                "size" => Some(Type::Function(vec![], Box::new(Type::Int))),
                "add" => Some(Type::Function(
                    vec![(*inner).clone()],
                    Box::new(Type::Set(inner.clone())),
                )),
                "remove" => Some(Type::Function(
                    vec![(*inner).clone()],
                    Box::new(Type::Set(inner.clone())),
                )),
                "union" | "intersect" | "subtract" => Some(Type::Function(
                    vec![Type::Set(inner.clone())],
                    Box::new(Type::Set(inner.clone())),
                )),
                "toList" => Some(Type::Function(vec![], Box::new(Type::List(inner.clone())))),
                _ => None,
            },
            Type::Var(id) => match field {
                // toString is universal: answer with its type and
                // leave the receiver variable free — unifying it into
                // a structural record used to pin e.g. an Int
                // parameter to `record { toString: ... }`.
                "toString" => Some(Type::Function(vec![], Box::new(Type::String))),
                "map" => {
                    let inner = self.fresh_var();
                    self.bind_var(GenericVar::Type(id), Type::List(Box::new(inner)));
                    Some(Type::Function(
                        vec![Type::Dynamic],
                        Box::new(Type::List(Box::new(Type::Dynamic))),
                    ))
                }
                "foldLeft" => {
                    let inner = self.fresh_var();
                    self.bind_var(GenericVar::Type(id), Type::List(Box::new(inner)));
                    Some(Type::Function(
                        vec![Type::Dynamic, Type::Dynamic],
                        Box::new(Type::Dynamic),
                    ))
                }
                "join" => {
                    self.bind_var(GenericVar::Type(id), Type::List(Box::new(Type::Dynamic)));
                    Some(Type::Function(vec![Type::String], Box::new(Type::String)))
                }
                _ => None,
            },
            _ => None,
        }
    }
}

fn export_current_module_types(name: &str, exports: ModuleTypeExports) {
    USER_MODULE_TYPES.with(|modules| {
        modules.borrow_mut().insert(name.to_string(), exports);
    });
}

fn export_user_record_schemas(schemas: HashMap<String, RecordSchema>) {
    USER_RECORD_SCHEMAS.with(|known| {
        let mut known = known.borrow_mut();
        known.extend(schemas);
    });
}

fn export_user_enum_schemas(schemas: HashMap<String, EnumSchema>) {
    USER_ENUM_SCHEMAS.with(|known| {
        let mut known = known.borrow_mut();
        known.extend(schemas);
    });
}

fn export_user_binding_types(bindings: HashMap<String, StoredType>) {
    USER_BINDING_TYPES.with(|known| {
        let mut known = known.borrow_mut();
        known.extend(bindings);
    });
}

fn export_user_typeclass_infos(typeclasses: HashMap<String, TypeClassInfo>) {
    USER_TYPECLASS_INFOS.with(|known| {
        let mut known = known.borrow_mut();
        known.extend(typeclasses);
    });
}

fn export_user_instance_types(instances: Vec<InstanceInfo>) {
    USER_INSTANCE_INFOS.with(|known| {
        let mut known = known.borrow_mut();
        known.extend(instances);
    });
}

fn resolve_user_record_schemas() -> HashMap<String, RecordSchema> {
    USER_RECORD_SCHEMAS.with(|schemas| schemas.borrow().clone())
}

fn resolve_user_enum_schemas() -> HashMap<String, EnumSchema> {
    USER_ENUM_SCHEMAS.with(|schemas| schemas.borrow().clone())
}

fn resolve_user_binding_types() -> HashMap<String, StoredType> {
    USER_BINDING_TYPES.with(|bindings| bindings.borrow().clone())
}

fn resolve_user_typeclass_infos() -> HashMap<String, TypeClassInfo> {
    USER_TYPECLASS_INFOS.with(|infos| infos.borrow().clone())
}

fn resolve_user_instance_types() -> Vec<InstanceInfo> {
    USER_INSTANCE_INFOS.with(|instances| instances.borrow().clone())
}

/// Structural record type returned by `Process#run`:
/// `record { stdout: String; stderr: String; exitCode: Int }`. Built as a
/// closed row so `.stdout`, `.stderr`, and `.exitCode` type-check.
fn process_run_result_type() -> Type {
    let row = Type::RowExtend(
        "exitCode".to_string(),
        Box::new(Type::Int),
        Box::new(Type::RowEmpty),
    );
    let row = Type::RowExtend("stderr".to_string(), Box::new(Type::String), Box::new(row));
    let row = Type::RowExtend("stdout".to_string(), Box::new(Type::String), Box::new(row));
    Type::StructuralRecord(Box::new(row))
}

/// The functions of `Map`. Every use gets its own types in the place of the
/// variables. `get` answers with `null` for a key that is not there.
fn map_module_types() -> Vec<(&'static str, Type)> {
    let key = || Type::Var(0);
    let value = || Type::Var(1);
    let map = || Type::Map(Box::new(key()), Box::new(value()));
    let list = |element: Type| Type::List(Box::new(element));
    [
        ("containsKey", vec![map(), key()], Type::Bool),
        ("containsValue", vec![map(), value()], Type::Bool),
        ("get", vec![map(), key()], nullable(value())),
        ("getOrElse", vec![map(), key(), value()], value()),
        ("keys", vec![map()], list(key())),
        ("values", vec![map()], list(value())),
        ("isEmpty", vec![map()], Type::Bool),
        ("size", vec![map()], Type::Int),
        ("put", vec![map(), key(), value()], map()),
        ("remove", vec![map(), key()], map()),
        // A pair is a list of two, so keys and values have one type.
        (
            "fromPairs",
            vec![list(list(key()))],
            Type::Map(Box::new(key()), Box::new(key())),
        ),
        ("fromLists", vec![list(key()), list(value())], map()),
        ("empty", vec![], map()),
    ]
    .map(|(name, params, result)| (name, Type::Function(params, Box::new(result))))
    .to_vec()
}

/// The functions of `Set`, like `map_module_types`.
fn set_module_types() -> Vec<(&'static str, Type)> {
    let element = || Type::Var(0);
    let set = || Type::Set(Box::new(element()));
    let list = || Type::List(Box::new(element()));
    [
        ("contains", vec![set(), element()], Type::Bool),
        ("isEmpty", vec![set()], Type::Bool),
        ("size", vec![set()], Type::Int),
        ("add", vec![set(), element()], set()),
        ("remove", vec![set(), element()], set()),
        ("fromList", vec![list()], set()),
        ("toList", vec![set()], list()),
        ("empty", vec![], set()),
        ("union", vec![set(), set()], set()),
        ("intersect", vec![set(), set()], set()),
        ("subtract", vec![set(), set()], set()),
    ]
    .map(|(name, params, result)| (name, Type::Function(params, Box::new(result))))
    .to_vec()
}

/// Arrays are the prelude's `enum Array<a>`, whose values only these make.
fn array_module_types() -> Vec<(&'static str, Type)> {
    let element = || Type::Var(0);
    let array = || Type::Enum(ARRAY.to_string(), vec![element()]);
    let function = |params, result| Type::Function(params, Box::new(result));
    vec![
        ("new", function(vec![Type::Int, element()], array())),
        ("empty", function(vec![], array())),
        (
            "fromList",
            function(vec![Type::List(Box::new(element()))], array()),
        ),
        (
            "toList",
            function(vec![array()], Type::List(Box::new(element()))),
        ),
        ("size", function(vec![array()], Type::Int)),
        ("revision", function(vec![array()], Type::Int)),
        ("get", function(vec![array(), Type::Int], element())),
        (
            "set",
            function(vec![array(), Type::Int, element()], Type::Unit),
        ),
        ("push", function(vec![array(), element()], Type::Unit)),
        ("pop", function(vec![array()], element())),
    ]
}

fn builtin_module_type_exports(path: &str) -> Option<ModuleTypeExports> {
    let arrays = array_module_types();
    let entries: &[(&str, Type)] = match path {
        "Array" => &arrays,
        "Map" => &[
            (
                "containsKey",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Bool)),
            ),
            (
                "containsValue",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Bool)),
            ),
            (
                "get",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "getOrElse",
                Type::Function(
                    vec![Type::Dynamic, Type::Dynamic, Type::Dynamic],
                    Box::new(Type::Dynamic),
                ),
            ),
            // `Map#keys(m)` / `Map#values(m)` are element-typed over fresh
            // generalized variables (the `Type::Var`s are generalized by
            // `free_vars` and instantiated per use), so a key/value flows out
            // as its real type rather than `Dynamic` — e.g.
            // `foldLeft(Map#keys(%["a": 1]))(0)((acc, k) => acc + k)` is now a
            // type error instead of silently folding a String as an Int.
            (
                "keys",
                Type::Function(
                    vec![Type::Map(Box::new(Type::Var(0)), Box::new(Type::Var(1)))],
                    Box::new(Type::List(Box::new(Type::Var(0)))),
                ),
            ),
            (
                "values",
                Type::Function(
                    vec![Type::Map(Box::new(Type::Var(0)), Box::new(Type::Var(1)))],
                    Box::new(Type::List(Box::new(Type::Var(1)))),
                ),
            ),
            (
                "isEmpty",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Bool)),
            ),
            (
                "size",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
            ),
            (
                "put",
                Type::Function(
                    vec![Type::Dynamic, Type::Dynamic, Type::Dynamic],
                    Box::new(Type::Dynamic),
                ),
            ),
            (
                "remove",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "fromPairs",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "fromLists",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            ("empty", Type::Function(vec![], Box::new(Type::Dynamic))),
        ],
        "Set" => &[
            (
                "contains",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Bool)),
            ),
            (
                "isEmpty",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Bool)),
            ),
            (
                "size",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Int)),
            ),
            (
                "add",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "remove",
                Type::Function(vec![Type::Dynamic, Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "fromList",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            (
                "toList",
                Type::Function(vec![Type::Dynamic], Box::new(Type::Dynamic)),
            ),
            ("empty", Type::Function(vec![], Box::new(Type::Dynamic))),
            // `Set#union` / `intersect` / `subtract` take two sets of the same
            // element type and return a set of that type, over a fresh
            // generalized variable, so mixing element types is a type error
            // instead of producing a `Dynamic`-typed set.
            (
                "union",
                Type::Function(
                    vec![
                        Type::Set(Box::new(Type::Var(0))),
                        Type::Set(Box::new(Type::Var(0))),
                    ],
                    Box::new(Type::Set(Box::new(Type::Var(0)))),
                ),
            ),
            (
                "intersect",
                Type::Function(
                    vec![
                        Type::Set(Box::new(Type::Var(0))),
                        Type::Set(Box::new(Type::Var(0))),
                    ],
                    Box::new(Type::Set(Box::new(Type::Var(0)))),
                ),
            ),
            (
                "subtract",
                Type::Function(
                    vec![
                        Type::Set(Box::new(Type::Var(0))),
                        Type::Set(Box::new(Type::Var(0))),
                    ],
                    Box::new(Type::Set(Box::new(Type::Var(0)))),
                ),
            ),
        ],
        "FileInput" => &[
            (
                "embedded",
                Type::Function(vec![Type::String], Box::new(Type::String)),
            ),
            (
                "open",
                Type::Function(
                    vec![
                        Type::String,
                        Type::Function(vec![Type::Dynamic], Box::new(Type::Var(0))),
                    ],
                    Box::new(Type::Var(0)),
                ),
            ),
            (
                "readAll",
                Type::Function(vec![Type::Dynamic], Box::new(Type::String)),
            ),
            (
                "readLines",
                Type::Function(
                    vec![Type::Dynamic],
                    Box::new(Type::List(Box::new(Type::String))),
                ),
            ),
            (
                "all",
                Type::Function(vec![Type::String], Box::new(Type::String)),
            ),
            (
                "lines",
                Type::Function(
                    vec![Type::String],
                    Box::new(Type::List(Box::new(Type::String))),
                ),
            ),
        ],
        "FileOutput" => &[
            (
                "write",
                Type::Function(vec![Type::String, Type::Dynamic], Box::new(Type::Unit)),
            ),
            (
                "append",
                Type::Function(vec![Type::String, Type::Dynamic], Box::new(Type::Unit)),
            ),
            (
                "exists",
                Type::Function(vec![Type::String], Box::new(Type::Bool)),
            ),
            (
                "delete",
                Type::Function(vec![Type::String], Box::new(Type::Unit)),
            ),
            (
                "writeLines",
                Type::Function(
                    vec![Type::String, Type::List(Box::new(Type::String))],
                    Box::new(Type::Unit),
                ),
            ),
        ],
        "StandardInput" => &[
            ("all", Type::Function(vec![], Box::new(Type::String))),
            (
                "lines",
                Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
            ),
        ],
        "Environment" => &[
            (
                "vars",
                Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
            ),
            (
                "get",
                Type::Function(vec![Type::String], Box::new(Type::String)),
            ),
            (
                "exists",
                Type::Function(vec![Type::String], Box::new(Type::Bool)),
            ),
        ],
        "CommandLine" => &[(
            "args",
            Type::Function(vec![], Box::new(Type::List(Box::new(Type::String)))),
        )],
        "Process" => &[
            (
                "exit",
                Type::Function(vec![Type::Int], Box::new(Type::Unit)),
            ),
            (
                "run",
                Type::Function(
                    vec![Type::String, Type::List(Box::new(Type::String))],
                    Box::new(process_run_result_type()),
                ),
            ),
        ],
        "Dir" => &[
            (
                "embedded",
                Type::Function(
                    vec![Type::String],
                    Box::new(Type::Map(Box::new(Type::String), Box::new(Type::String))),
                ),
            ),
            ("current", Type::Function(vec![], Box::new(Type::String))),
            ("home", Type::Function(vec![], Box::new(Type::String))),
            ("temp", Type::Function(vec![], Box::new(Type::String))),
            (
                "exists",
                Type::Function(vec![Type::String], Box::new(Type::Bool)),
            ),
            (
                "mkdir",
                Type::Function(vec![Type::String], Box::new(Type::Unit)),
            ),
            (
                "mkdirs",
                Type::Function(vec![Type::String], Box::new(Type::Unit)),
            ),
            (
                "isDirectory",
                Type::Function(vec![Type::String], Box::new(Type::Bool)),
            ),
            (
                "isFile",
                Type::Function(vec![Type::String], Box::new(Type::Bool)),
            ),
            (
                "list",
                Type::Function(
                    vec![Type::String],
                    Box::new(Type::List(Box::new(Type::String))),
                ),
            ),
            (
                "listFull",
                Type::Function(
                    vec![Type::String],
                    Box::new(Type::List(Box::new(Type::String))),
                ),
            ),
            (
                "delete",
                Type::Function(vec![Type::String], Box::new(Type::Unit)),
            ),
            (
                "copy",
                Type::Function(vec![Type::String, Type::String], Box::new(Type::Unit)),
            ),
            (
                "move",
                Type::Function(vec![Type::String, Type::String], Box::new(Type::Unit)),
            ),
        ],
        _ => return None,
    };
    Some(
        entries
            .iter()
            .map(|(name, ty)| {
                (
                    (*name).to_string(),
                    StoredType {
                        ty: ty.clone(),
                        generalized_vars: free_vars(ty),
                        constraints: Vec::new(),
                    },
                )
            })
            .collect(),
    )
}

/// The type of a module's function under its bare name. Lists, maps and sets
/// share some of the names, which then say nothing about the collection.
fn imported_module_member_type(path: &str, name: &str, ty: &Type) -> Type {
    let Type::Function(params, result) = ty else {
        return ty.clone();
    };
    match (path, name) {
        ("Set", "contains") => Type::Function(
            vec![Type::Dynamic],
            Box::new(Type::Function(vec![Type::Dynamic], result.clone())),
        ),
        ("Map" | "Set", "isEmpty" | "size") => Type::Function(vec![Type::Dynamic], result.clone()),
        ("Map" | "Set", "remove" | "empty") => {
            Type::Function(vec![Type::Dynamic; params.len()], Box::new(Type::Dynamic))
        }
        _ => ty.clone(),
    }
}

fn resolve_user_module_types(path: &str) -> Option<ModuleTypeExports> {
    USER_MODULE_TYPES.with(|modules| {
        let modules = modules.borrow();
        if let Some(module) = modules.get(path) {
            return Some(module.clone());
        }
        if path.contains('.') {
            return None;
        }
        let mut matches = modules
            .iter()
            .filter(|(name, _)| name.rsplit('.').next() == Some(path))
            .map(|(_, exports)| exports.clone());
        let first = matches.next()?;
        if matches.next().is_some() {
            None
        } else {
            Some(first)
        }
    })
}

fn resolve_module_selector_type(name: &str) -> Option<StoredType> {
    let (module, member) = name.split_once('#')?;
    builtin_module_type_exports(module)
        .or_else(|| resolve_user_module_types(module))
        .and_then(|exports| exports.get(member).cloned())
}

fn from_known_type(ty: KnownType) -> Type {
    match ty {
        KnownType::Int8 => Type::Int8,
        KnownType::Int16 => Type::Int16,
        KnownType::Int => Type::Int,
        KnownType::Int64 => Type::Int64,
        KnownType::UInt8 => Type::UInt8,
        KnownType::UInt16 => Type::UInt16,
        KnownType::UInt32 => Type::UInt32,
        KnownType::UInt64 => Type::UInt64,
        KnownType::Float32 => Type::Float32,
        KnownType::Double => Type::Double,
        KnownType::Bool => Type::Bool,
        KnownType::String => Type::String,
        KnownType::Unit => Type::Unit,
        KnownType::Dynamic => Type::Dynamic,
        KnownType::Null => Type::Null,
        KnownType::List(inner) => Type::List(Box::new(from_known_type(*inner))),
        KnownType::Map(key, value) => Type::Map(
            Box::new(from_known_type(*key)),
            Box::new(from_known_type(*value)),
        ),
        KnownType::Set(inner) => Type::Set(Box::new(from_known_type(*inner))),
        KnownType::Function => Type::Dynamic,
        KnownType::Record(name, args) => {
            Type::Record(name, args.into_iter().map(from_known_type).collect())
        }
        KnownType::StructuralRecord(fields) => {
            let mut row = Type::RowEmpty;
            for (name, value) in fields.into_iter().rev() {
                row = Type::RowExtend(name, Box::new(from_known_type(value)), Box::new(row));
            }
            Type::StructuralRecord(Box::new(row))
        }
        KnownType::Named(name) => Type::Named(name),
    }
}

/// Rewrite bare `Named` references to a declaration's type parameters
/// into `Type::Generic`, so schema field types substitute correctly at
/// instantiation sites (`v: a` inside `enum Option<a>`).
fn generify_named_params(ty: Type, type_params: &[String]) -> Type {
    match ty {
        Type::Named(name) if type_params.contains(&name) => Type::Generic(name),
        Type::List(inner) => Type::List(Box::new(generify_named_params(*inner, type_params))),
        Type::Set(inner) => Type::Set(Box::new(generify_named_params(*inner, type_params))),
        Type::Nullable(inner) => nullable(generify_named_params(*inner, type_params)),
        Type::Map(key, value) => Type::Map(
            Box::new(generify_named_params(*key, type_params)),
            Box::new(generify_named_params(*value, type_params)),
        ),
        Type::Function(params, result) => Type::Function(
            params
                .into_iter()
                .map(|param| generify_named_params(param, type_params))
                .collect(),
            Box::new(generify_named_params(*result, type_params)),
        ),
        Type::Applied(head, args) => Type::Applied(
            Box::new(generify_named_params(*head, type_params)),
            args.into_iter()
                .map(|arg| generify_named_params(arg, type_params))
                .collect(),
        ),
        Type::Record(name, args) => Type::Record(
            name,
            args.into_iter()
                .map(|arg| generify_named_params(arg, type_params))
                .collect(),
        ),
        Type::Enum(name, args) => Type::Enum(
            name,
            args.into_iter()
                .map(|arg| generify_named_params(arg, type_params))
                .collect(),
        ),
        other => other,
    }
}

fn parse_schema_type_annotation(text: &str, type_params: &[String]) -> Type {
    let text = text.trim();
    if text.is_empty() {
        return Type::Dynamic;
    }
    if text == "*" {
        return Type::Dynamic;
    }
    if text.starts_with('\'') && !text.contains(['<', '?']) {
        return Type::Generic(text.to_string());
    }
    if let Some(inner) = nullable_annotation(text) {
        return nullable(parse_schema_type_annotation(inner, type_params));
    }
    if let Some((params, result)) = split_function_type(text) {
        let params = if params.starts_with('(') && params.ends_with(')') {
            split_top_level(&params[1..params.len() - 1], ',')
                .into_iter()
                .map(|part| parse_schema_type_annotation(&part, type_params))
                .collect()
        } else {
            vec![parse_schema_type_annotation(&params, type_params)]
        };
        return Type::Function(
            params,
            Box::new(parse_schema_type_annotation(&result, type_params)),
        );
    }
    if let Some(inner) = text.strip_prefix("List<").and_then(|s| s.strip_suffix('>')) {
        return Type::List(Box::new(parse_schema_type_annotation(inner, type_params)));
    }
    if let Some(inner) = text.strip_prefix("Set<").and_then(|s| s.strip_suffix('>')) {
        return Type::Set(Box::new(parse_schema_type_annotation(inner, type_params)));
    }
    if let Some(inner) = text.strip_prefix("Map<").and_then(|s| s.strip_suffix('>')) {
        let parts = split_top_level(inner, ',');
        if parts.len() == 2 {
            return Type::Map(
                Box::new(parse_schema_type_annotation(&parts[0], type_params)),
                Box::new(parse_schema_type_annotation(&parts[1], type_params)),
            );
        }
    }
    if let Some((head, args)) = parse_type_application(text) {
        return Type::Applied(
            Box::new(parse_schema_type_annotation(&head, type_params)),
            args.into_iter()
                .map(|arg| parse_schema_type_annotation(&arg, type_params))
                .collect(),
        );
    }
    if let Some(name) = text.strip_prefix('#') {
        let name = name.trim();
        if let Some((record_name, args)) = parse_named_schema_args(name, type_params) {
            return Type::Record(record_name, args);
        }
        return Type::Record(name.to_string(), Vec::new());
    }
    match text {
        name if let Some(ty) = numeric::type_named(name) => ty,
        "Boolean" | "Bool" => Type::Bool,
        "Prop" => Type::Prop,
        "String" => Type::String,
        "Unit" => Type::Unit,
        other => Type::Named(other.to_string()),
    }
}

fn parse_type_annotation_with_named_vars(
    text: &str,
    named: &mut HashMap<String, Type>,
    next_var: &mut u32,
) -> Type {
    let text = text.trim();
    if text.is_empty() {
        return Type::Dynamic;
    }
    if text == "*" {
        return Type::Dynamic;
    }
    if let Some(inner) = text
        .strip_prefix("record")
        .map(str::trim)
        .filter(|inner| inner.starts_with('{') && inner.ends_with('}'))
    {
        return Type::StructuralRecord(Box::new(parse_structural_row(
            &inner[1..inner.len() - 1],
            named,
            next_var,
        )));
    }
    if text.starts_with('{') && text.ends_with('}') {
        return Type::StructuralRecord(Box::new(parse_structural_row(
            &text[1..text.len() - 1],
            named,
            next_var,
        )));
    }
    if let Some(inner) = nullable_annotation(text) {
        return nullable(parse_type_annotation_with_named_vars(
            inner, named, next_var,
        ));
    }
    if text.starts_with('\'') && !text.contains('<') {
        return named
            .entry(text.to_string())
            .or_insert_with(|| {
                let id = *next_var;
                *next_var += 1;
                Type::Var(id)
            })
            .clone();
    }
    if let Some((params, result)) = split_function_type(text) {
        let params = if params.starts_with('(') && params.ends_with(')') {
            split_top_level(&params[1..params.len() - 1], ',')
                .into_iter()
                .map(|part| parse_type_annotation_with_named_vars(&part, named, next_var))
                .collect()
        } else {
            vec![parse_type_annotation_with_named_vars(
                &params, named, next_var,
            )]
        };
        return Type::Function(
            params,
            Box::new(parse_type_annotation_with_named_vars(
                &result, named, next_var,
            )),
        );
    }
    if let Some(inner) = text.strip_prefix("List<").and_then(|s| s.strip_suffix('>')) {
        return Type::List(Box::new(parse_type_annotation_with_named_vars(
            inner, named, next_var,
        )));
    }
    if let Some(inner) = text.strip_prefix("Set<").and_then(|s| s.strip_suffix('>')) {
        return Type::Set(Box::new(parse_type_annotation_with_named_vars(
            inner, named, next_var,
        )));
    }
    if let Some(inner) = text.strip_prefix("Map<").and_then(|s| s.strip_suffix('>')) {
        let parts = split_top_level(inner, ',');
        if parts.len() == 2 {
            return Type::Map(
                Box::new(parse_type_annotation_with_named_vars(
                    &parts[0], named, next_var,
                )),
                Box::new(parse_type_annotation_with_named_vars(
                    &parts[1], named, next_var,
                )),
            );
        }
    }
    if let Some((head, args)) = parse_type_application(text) {
        return Type::Applied(
            Box::new(parse_type_annotation_with_named_vars(
                &head, named, next_var,
            )),
            args.into_iter()
                .map(|arg| parse_type_annotation_with_named_vars(&arg, named, next_var))
                .collect(),
        );
    }
    if let Some(name) = text.strip_prefix('#') {
        let name = name.trim();
        if let Some((record_name, args)) = parse_named_generic_args(name, named, next_var) {
            return Type::Record(record_name, args);
        }
        return Type::Record(name.to_string(), Vec::new());
    }
    match text {
        name if let Some(ty) = numeric::type_named(name) => ty,
        "Boolean" | "Bool" => Type::Bool,
        "Prop" => Type::Prop,
        "String" => Type::String,
        "Unit" => Type::Unit,
        other => {
            // Identifiers pre-registered in `named` are treated as
            // type variables for this annotation context — extension
            // declarations seed `named` with their `<type-params>`
            // header so a generic `extension <a>(this: List<a>)`
            // unifies `a` consistently across the receiver and the
            // method bodies.
            if let Some(ty) = named.get(other) {
                return ty.clone();
            }
            // Convention: a bare lowercase identifier in an annotation
            // is an implicit type variable — user-defined types always
            // start with uppercase. Auto-register it so every
            // occurrence of the same name within this annotation shares
            // one unification variable, matching the behaviour of an
            // explicit `def f<a>(x: a): a` declaration.
            if other.starts_with(|c: char| c.is_lowercase()) {
                let id = *next_var;
                *next_var += 1;
                let ty = Type::Var(id);
                named.insert(other.to_string(), ty.clone());
                return ty;
            }
            Type::Named(other.to_string())
        }
    }
}

/// The `T` of an annotation `T?`. The `?` of `(A) => B?` belongs to `B`.
pub fn nullable_annotation(text: &str) -> Option<&str> {
    // First what is quick to tell: most types cannot be null.
    let inner = text.strip_suffix('?')?.trim();
    if split_function_type(text).is_some() {
        return None;
    }
    let grouped = inner
        .strip_prefix('(')
        .and_then(|inner| inner.strip_suffix(')'));
    Some(grouped.unwrap_or(inner))
}

/// The characters of a type annotation that stand outside every bracket.
/// The `>` of an arrow closes nothing.
fn outside_brackets(text: &str) -> Vec<(usize, char)> {
    let mut depth = 0usize;
    let mut before = ' ';
    let mut outside = Vec::new();
    for (index, ch) in text.char_indices() {
        let arrow = ch == '>' && matches!(before, '=' | '-');
        match ch {
            '(' | '<' | '{' => depth += 1,
            ')' | '>' | '}' if !arrow => depth = depth.saturating_sub(1),
            _ if depth == 0 => outside.push((index, ch)),
            _ => {}
        }
        before = ch;
    }
    outside
}

/// The two sides of the first `=>`, or of its alias `->`.
fn split_function_type(text: &str) -> Option<(String, String)> {
    // Most types are none.
    if !text.contains("=>") && !text.contains("->") {
        return None;
    }
    let (arrow, _) = outside_brackets(text)
        .into_iter()
        .find(|(index, ch)| *ch == '>' && text[..*index].ends_with(['=', '-']))?;
    Some((
        text[..arrow - 1].trim().to_string(),
        text[arrow + 1..].trim().to_string(),
    ))
}

fn split_top_level(text: &str, separator: char) -> Vec<String> {
    split_top_level_multi(text, &[separator])
        .into_iter()
        .filter(|part| !part.is_empty())
        .collect()
}

fn parse_named_generic_args(
    text: &str,
    named: &mut HashMap<String, Type>,
    next_var: &mut u32,
) -> Option<(String, Vec<Type>)> {
    let name_end = text.find('<')?;
    let name = text[..name_end].trim().to_string();
    let inner = text[name_end + 1..].strip_suffix('>')?;
    let args = split_top_level(inner, ',')
        .into_iter()
        .map(|part| parse_type_annotation_with_named_vars(&part, named, next_var))
        .collect();
    Some((name, args))
}

fn parse_named_schema_args(text: &str, type_params: &[String]) -> Option<(String, Vec<Type>)> {
    let name_end = text.find('<')?;
    let name = text[..name_end].trim().to_string();
    let inner = text[name_end + 1..].strip_suffix('>')?;
    let args = split_top_level(inner, ',')
        .into_iter()
        .map(|part| parse_schema_type_annotation(&part, type_params))
        .collect();
    Some((name, args))
}

fn parse_type_application(text: &str) -> Option<(String, Vec<String>)> {
    let text = text.trim();
    if let Some((application, member)) = text.rsplit_once('.')
        && application.trim_end().ends_with('>')
        && member
            .trim()
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_')
        && let Some((class, args)) = parse_type_application(application)
    {
        return Some((format!("{class}.{}", member.trim()), args));
    }
    let name_end = text.find('<')?;
    if !text.ends_with('>') {
        return None;
    }
    let head = text[..name_end].trim();
    if head.is_empty() || head.starts_with('#') {
        return None;
    }
    let inner = text[name_end + 1..].strip_suffix('>')?;
    let args = split_top_level(inner, ',');
    if args.is_empty() {
        return None;
    }
    Some((head.to_string(), args))
}

fn parse_structural_row(text: &str, named: &mut HashMap<String, Type>, next_var: &mut u32) -> Type {
    let mut row = Type::RowEmpty;
    let mut fields = split_top_level_multi(text, &[',', ';']);
    fields.retain(|field| !field.trim().is_empty());
    // `...` at the end: any further fields.
    if fields.last().is_some_and(|last| last == "...") {
        fields.pop();
        row = Type::RowVar(*next_var);
        *next_var += 1;
    }
    for field in fields.into_iter().rev() {
        let Some((name, annotation)) = split_label_annotation(&field) else {
            return Type::Named(field);
        };
        row = Type::RowExtend(
            name,
            Box::new(parse_type_annotation_with_named_vars(
                &annotation,
                named,
                next_var,
            )),
            Box::new(row),
        );
    }
    row
}

fn split_top_level_multi(text: &str, separators: &[char]) -> Vec<String> {
    let mut parts = Vec::new();
    let mut start = 0usize;
    for (index, ch) in outside_brackets(text) {
        if separators.contains(&ch) {
            parts.push(text[start..index].trim().to_string());
            start = index + ch.len_utf8();
        }
    }
    if start < text.len() {
        parts.push(text[start..].trim().to_string());
    }
    parts
}

fn split_label_annotation(text: &str) -> Option<(String, String)> {
    let (colon, _) = outside_brackets(text)
        .into_iter()
        .find(|(_, ch)| *ch == ':')?;
    Some((
        text[..colon].trim().to_string(),
        text[colon + 1..].trim().to_string(),
    ))
}

/// The type variables written in `ty` that `out` does not have yet.
fn collect_generics(ty: &Type, out: &mut Vec<String>) {
    match ty {
        Type::Generic(name) => {
            if !out.contains(name) {
                out.push(name.clone());
            }
        }
        Type::List(inner)
        | Type::Set(inner)
        | Type::Nullable(inner)
        | Type::StructuralRecord(inner) => collect_generics(inner, out),
        Type::Map(first, second) | Type::RowExtend(_, first, second) => {
            collect_generics(first, out);
            collect_generics(second, out);
        }
        Type::Function(args, inner) | Type::Applied(inner, args) => {
            collect_generics(inner, out);
            args.iter().for_each(|arg| collect_generics(arg, out));
        }
        Type::Record(_, args) | Type::Enum(_, args) => {
            args.iter().for_each(|arg| collect_generics(arg, out));
        }
        _ => {}
    }
}

fn substitute_generics(ty: &Type, substitutions: &HashMap<String, Type>) -> Type {
    match ty {
        Type::Generic(name) => substitutions.get(name).cloned().unwrap_or(Type::Dynamic),
        Type::List(inner) => Type::List(Box::new(substitute_generics(inner, substitutions))),
        Type::Map(key, value) => Type::Map(
            Box::new(substitute_generics(key, substitutions)),
            Box::new(substitute_generics(value, substitutions)),
        ),
        Type::Set(inner) => Type::Set(Box::new(substitute_generics(inner, substitutions))),
        Type::Nullable(inner) => nullable(substitute_generics(inner, substitutions)),
        Type::Function(params, result) => Type::Function(
            params
                .iter()
                .map(|param| substitute_generics(param, substitutions))
                .collect(),
            Box::new(substitute_generics(result, substitutions)),
        ),
        Type::Applied(head, args) => {
            let head = substitute_generics(head, substitutions);
            let args = args
                .iter()
                .map(|arg| substitute_generics(arg, substitutions))
                .collect::<Vec<_>>();
            match (&head, args.as_slice()) {
                (Type::Named(name), [inner]) if name == "List" => {
                    Type::List(Box::new(inner.clone()))
                }
                (Type::Named(name), [inner]) if name == "Set" => Type::Set(Box::new(inner.clone())),
                (Type::Named(name), [key, value]) if name == "Map" => {
                    Type::Map(Box::new(key.clone()), Box::new(value.clone()))
                }
                _ => Type::Applied(Box::new(head), args),
            }
        }
        Type::Record(name, args) => Type::Record(
            name.clone(),
            args.iter()
                .map(|arg| substitute_generics(arg, substitutions))
                .collect(),
        ),
        Type::Enum(name, args) => Type::Enum(
            name.clone(),
            args.iter()
                .map(|arg| substitute_generics(arg, substitutions))
                .collect(),
        ),
        Type::StructuralRecord(row) => {
            Type::StructuralRecord(Box::new(substitute_generics(row, substitutions)))
        }
        Type::RowExtend(label, field, rest) => Type::RowExtend(
            label.clone(),
            Box::new(substitute_generics(field, substitutions)),
            Box::new(substitute_generics(rest, substitutions)),
        ),
        other => other.clone(),
    }
}

fn replace_generic_vars(ty: &Type, replacements: &HashMap<GenericVar, Type>) -> Type {
    match ty {
        Type::Var(id) => replacements
            .get(&GenericVar::Type(*id))
            .cloned()
            .unwrap_or(Type::Var(*id)),
        Type::RowVar(id) => replacements
            .get(&GenericVar::Row(*id))
            .cloned()
            .unwrap_or(Type::RowVar(*id)),
        Type::List(inner) => Type::List(Box::new(replace_generic_vars(inner, replacements))),
        Type::Map(key, value) => Type::Map(
            Box::new(replace_generic_vars(key, replacements)),
            Box::new(replace_generic_vars(value, replacements)),
        ),
        Type::Set(inner) => Type::Set(Box::new(replace_generic_vars(inner, replacements))),
        Type::Nullable(inner) => nullable(replace_generic_vars(inner, replacements)),
        Type::Function(params, result) => Type::Function(
            params
                .iter()
                .map(|param| replace_generic_vars(param, replacements))
                .collect(),
            Box::new(replace_generic_vars(result, replacements)),
        ),
        Type::Applied(head, args) => Type::Applied(
            Box::new(replace_generic_vars(head, replacements)),
            args.iter()
                .map(|arg| replace_generic_vars(arg, replacements))
                .collect(),
        ),
        Type::Record(name, args) => Type::Record(
            name.clone(),
            args.iter()
                .map(|arg| replace_generic_vars(arg, replacements))
                .collect(),
        ),
        Type::Enum(name, args) => Type::Enum(
            name.clone(),
            args.iter()
                .map(|arg| replace_generic_vars(arg, replacements))
                .collect(),
        ),
        Type::StructuralRecord(row) => {
            Type::StructuralRecord(Box::new(replace_generic_vars(row, replacements)))
        }
        Type::RowExtend(label, field, rest) => Type::RowExtend(
            label.clone(),
            Box::new(replace_generic_vars(field, replacements)),
            Box::new(replace_generic_vars(rest, replacements)),
        ),
        other => other.clone(),
    }
}

fn replace_constraint_generics(
    constraint: &Constraint,
    replacements: &HashMap<GenericVar, Type>,
) -> Constraint {
    constraint.map_types(|arg| replace_generic_vars(arg, replacements))
}

fn collect_var_ids(ty: &Type, type_map: &mut HashMap<u32, u32>, row_map: &mut HashMap<u32, u32>) {
    match ty {
        Type::Var(id) => {
            type_map.entry(*id).or_insert(0);
        }
        Type::RowVar(id) => {
            row_map.entry(*id).or_insert(0);
        }
        Type::List(inner)
        | Type::Set(inner)
        | Type::Nullable(inner)
        | Type::StructuralRecord(inner) => {
            collect_var_ids(inner, type_map, row_map);
        }
        Type::Map(key, value) => {
            collect_var_ids(key, type_map, row_map);
            collect_var_ids(value, type_map, row_map);
        }
        Type::Function(params, result) => {
            for param in params {
                collect_var_ids(param, type_map, row_map);
            }
            collect_var_ids(result, type_map, row_map);
        }
        Type::Record(_, args) | Type::Enum(_, args) => {
            for arg in args {
                collect_var_ids(arg, type_map, row_map);
            }
        }
        Type::Applied(head, args) => {
            collect_var_ids(head, type_map, row_map);
            for arg in args {
                collect_var_ids(arg, type_map, row_map);
            }
        }
        Type::RowExtend(_, field, rest) => {
            collect_var_ids(field, type_map, row_map);
            collect_var_ids(rest, type_map, row_map);
        }
        _ => {}
    }
}

fn rewrite_var_ids(ty: &Type, type_map: &HashMap<u32, u32>, row_map: &HashMap<u32, u32>) -> Type {
    match ty {
        Type::Var(id) => Type::Var(*type_map.get(id).unwrap_or(id)),
        Type::RowVar(id) => Type::RowVar(*row_map.get(id).unwrap_or(id)),
        Type::List(inner) => Type::List(Box::new(rewrite_var_ids(inner, type_map, row_map))),
        Type::Set(inner) => Type::Set(Box::new(rewrite_var_ids(inner, type_map, row_map))),
        Type::Nullable(inner) => nullable(rewrite_var_ids(inner, type_map, row_map)),
        Type::StructuralRecord(inner) => {
            Type::StructuralRecord(Box::new(rewrite_var_ids(inner, type_map, row_map)))
        }
        Type::Map(key, value) => Type::Map(
            Box::new(rewrite_var_ids(key, type_map, row_map)),
            Box::new(rewrite_var_ids(value, type_map, row_map)),
        ),
        Type::Function(params, result) => Type::Function(
            params
                .iter()
                .map(|p| rewrite_var_ids(p, type_map, row_map))
                .collect(),
            Box::new(rewrite_var_ids(result, type_map, row_map)),
        ),
        Type::Record(name, args) => Type::Record(
            name.clone(),
            args.iter()
                .map(|a| rewrite_var_ids(a, type_map, row_map))
                .collect(),
        ),
        Type::Enum(name, args) => Type::Enum(
            name.clone(),
            args.iter()
                .map(|a| rewrite_var_ids(a, type_map, row_map))
                .collect(),
        ),
        Type::Applied(head, args) => Type::Applied(
            Box::new(rewrite_var_ids(head, type_map, row_map)),
            args.iter()
                .map(|a| rewrite_var_ids(a, type_map, row_map))
                .collect(),
        ),
        Type::RowExtend(label, field, rest) => Type::RowExtend(
            label.clone(),
            Box::new(rewrite_var_ids(field, type_map, row_map)),
            Box::new(rewrite_var_ids(rest, type_map, row_map)),
        ),
        other => other.clone(),
    }
}

fn match_constraint_pattern(
    pattern: &Constraint,
    actual: &Constraint,
) -> Option<HashMap<GenericVar, Type>> {
    if pattern.class_name != actual.class_name || pattern.arguments.len() != actual.arguments.len()
    {
        return None;
    }
    match_types(&pattern.arguments, &actual.arguments)
}

/// What the variables of `pattern` stand for if it describes `actual`.
fn match_types(pattern: &[Type], actual: &[Type]) -> Option<HashMap<GenericVar, Type>> {
    let mut replacements = HashMap::default();
    let matches = pattern.len() == actual.len()
        && pattern
            .iter()
            .zip(actual)
            .all(|(expected, actual)| match_type_pattern(expected, actual, &mut replacements));
    matches.then_some(replacements)
}

/// Of the instances for a type, the one whose types all the others describe as
/// well: `Show<List<String>>` goes before `Show<List<'a>>`. None if each of two
/// describes something the other does not.
fn most_specific<T>(matching: &[(Vec<Type>, T)]) -> Option<&(Vec<Type>, T)> {
    matching.iter().find(|(special, _)| {
        matching
            .iter()
            .all(|(general, _)| match_types(general, special).is_some())
    })
}

fn match_type_pattern(
    pattern: &Type,
    actual: &Type,
    replacements: &mut HashMap<GenericVar, Type>,
) -> bool {
    match pattern {
        Type::Var(id) => match replacements.get(&GenericVar::Type(*id)) {
            Some(bound) => bound == actual,
            None => {
                replacements.insert(GenericVar::Type(*id), actual.clone());
                true
            }
        },
        Type::RowVar(id) => match replacements.get(&GenericVar::Row(*id)) {
            Some(bound) => bound == actual,
            None => {
                replacements.insert(GenericVar::Row(*id), actual.clone());
                true
            }
        },
        Type::Dynamic | Type::Generic(_) => true,
        numeric_type!() => pattern == actual,
        Type::Bool => matches!(actual, Type::Bool | Type::Prop),
        Type::Prop => matches!(actual, Type::Bool | Type::Prop),
        Type::String => matches!(actual, Type::String),
        Type::Unit => matches!(actual, Type::Unit),
        Type::Null => matches!(actual, Type::Null),
        Type::Named(expected) => matches!(actual, Type::Named(name) if name == expected),
        Type::List(expected) => {
            matches!(actual, Type::List(inner) if match_type_pattern(expected, inner, replacements))
        }
        Type::Set(expected) => {
            matches!(actual, Type::Set(inner) if match_type_pattern(expected, inner, replacements))
        }
        Type::Nullable(expected) => {
            matches!(actual, Type::Nullable(inner) if match_type_pattern(expected, inner, replacements))
        }
        Type::Map(expected_key, expected_value) => matches!(
            actual,
            Type::Map(actual_key, actual_value)
                if match_type_pattern(expected_key, actual_key, replacements)
                    && match_type_pattern(expected_value, actual_value, replacements)
        ),
        Type::Function(expected_params, expected_result) => matches!(
            actual,
            Type::Function(actual_params, actual_result)
                if expected_params.len() == actual_params.len()
                    && expected_params
                        .iter()
                        .zip(actual_params.iter())
                        .all(|(expected, actual)| match_type_pattern(expected, actual, replacements))
                    && match_type_pattern(expected_result, actual_result, replacements)
        ),
        Type::Applied(expected_head, expected_args) => matches!(
            actual,
            Type::Applied(actual_head, actual_args)
                if match_type_pattern(expected_head, actual_head, replacements)
                    && expected_args.len() == actual_args.len()
                    && expected_args
                        .iter()
                        .zip(actual_args.iter())
                        .all(|(expected, actual)| match_type_pattern(expected, actual, replacements))
        ),
        Type::Record(expected_name, expected_args) => matches!(
            actual,
            Type::Record(actual_name, actual_args)
                if expected_name == actual_name
                    && expected_args.len() == actual_args.len()
                    && expected_args
                        .iter()
                        .zip(actual_args.iter())
                        .all(|(expected, actual)| match_type_pattern(expected, actual, replacements))
        ),
        Type::Enum(expected_name, expected_args) => matches!(
            actual,
            Type::Enum(actual_name, actual_args)
                if expected_name == actual_name
                    && expected_args.len() == actual_args.len()
                    && expected_args
                        .iter()
                        .zip(actual_args.iter())
                        .all(|(expected, actual)| match_type_pattern(expected, actual, replacements))
        ),
        Type::StructuralRecord(expected) => matches!(
            actual,
            Type::StructuralRecord(actual_row)
                if match_type_pattern(expected, actual_row, replacements)
        ),
        Type::RowEmpty => matches!(actual, Type::RowEmpty),
        Type::RowExtend(expected_label, expected_field, expected_rest) => matches!(
            actual,
            Type::RowExtend(actual_label, actual_field, actual_rest)
                if expected_label == actual_label
                    && match_type_pattern(expected_field, actual_field, replacements)
                    && match_type_pattern(expected_rest, actual_rest, replacements)
        ),
    }
}

fn free_vars(ty: &Type) -> Vec<GenericVar> {
    let mut vars = Vec::new();
    collect_free_vars(ty, &mut vars);
    vars
}

/// Which part of a tuple the field `_1`, `_2`, ... names, from 0.
fn tuple_position(field: &str) -> Option<usize> {
    let position: usize = field.strip_prefix('_')?.parse().ok()?;
    (1..=6).contains(&position).then(|| position - 1)
}

/// The same, when the enum `name` is a tuple type that has such a part.
fn tuple_part(name: &str, field: &str) -> Option<usize> {
    let parts: usize = name.strip_prefix("__Tuple")?.parse().ok()?;
    tuple_position(field).filter(|position| *position < parts)
}

/// Whether two types that are alike otherwise hold different types of number.
fn differ_in_numbers(left: &Type, right: &Type) -> bool {
    match (left, right) {
        (Type::List(left), Type::List(right))
        | (Type::Set(left), Type::Set(right))
        | (Type::Nullable(left), Type::Nullable(right)) => differ_in_numbers(left, right),
        (Type::Nullable(left), right) | (right, Type::Nullable(left)) => {
            differ_in_numbers(left, right)
        }
        (Type::Map(key, value), Type::Map(other_key, other_value)) => {
            differ_in_numbers(key, other_key) || differ_in_numbers(value, other_value)
        }
        (Type::Enum(name, args), Type::Enum(other_name, others))
        | (Type::Record(name, args), Type::Record(other_name, others)) => {
            name == other_name
                && args
                    .iter()
                    .zip(others)
                    .any(|(left, right)| differ_in_numbers(left, right))
        }
        _ => left.is_numeric() && right.is_numeric() && left != right,
    }
}

fn free_vars_in_constraints(constraints: &[Constraint]) -> Vec<GenericVar> {
    let mut vars = Vec::new();
    for constraint in constraints {
        for argument in constraint.types() {
            collect_free_vars(argument, &mut vars);
        }
    }
    vars
}

fn collect_free_vars(ty: &Type, vars: &mut Vec<GenericVar>) {
    match ty {
        Type::Var(id) => push_unique(vars, GenericVar::Type(*id)),
        Type::RowVar(id) => push_unique(vars, GenericVar::Row(*id)),
        Type::List(inner)
        | Type::Set(inner)
        | Type::Nullable(inner)
        | Type::StructuralRecord(inner) => collect_free_vars(inner, vars),
        Type::Map(key, value) => {
            collect_free_vars(key, vars);
            collect_free_vars(value, vars);
        }
        Type::Function(params, result) => {
            for param in params {
                collect_free_vars(param, vars);
            }
            collect_free_vars(result, vars);
        }
        Type::Applied(head, args) => {
            collect_free_vars(head, vars);
            for arg in args {
                collect_free_vars(arg, vars);
            }
        }
        Type::Record(_, args) | Type::Enum(_, args) => {
            for arg in args {
                collect_free_vars(arg, vars);
            }
        }
        Type::RowExtend(_, field, rest) => {
            collect_free_vars(field, vars);
            collect_free_vars(rest, vars);
        }
        _ => {}
    }
}

/// Whether nothing in the type can come to mean something else: `resolve` would
/// answer the same.
fn is_settled(ty: &Type) -> bool {
    match ty {
        Type::Var(_)
        | Type::RowVar(_)
        | Type::Named(_)
        | Type::Applied(..)
        | Type::StructuralRecord(_)
        | Type::RowExtend(..) => false,
        Type::List(inner) | Type::Set(inner) => is_settled(inner),
        Type::Nullable(inner) => {
            !matches!(**inner, Type::Nullable(_) | Type::Dynamic) && is_settled(inner)
        }
        Type::Map(key, value) => is_settled(key) && is_settled(value),
        Type::Function(params, result) => params.iter().all(is_settled) && is_settled(result),
        Type::Record(_, args) | Type::Enum(_, args) => args.iter().all(is_settled),
        _ => true,
    }
}

/// Lists as the enum their patterns take them for.
fn list_schema() -> EnumSchema {
    let element = Type::Generic("a".to_string());
    let list = Type::List(Box::new(element.clone()));
    EnumSchema {
        constraints: vec![],
        type_params: vec!["a".to_string()],
        variants: vec![
            (EMPTY_LIST_PATTERN.to_string(), Vec::new()),
            (LIST_PATTERN.to_string(), vec![element, list]),
        ],
        declared_at: 0,
    }
}

/// Whether a pattern matches everything, null included.
fn is_open_pattern(pattern: &klassic_syntax::Pattern) -> bool {
    use klassic_syntax::Pattern;
    matches!(pattern, Pattern::Wildcard { .. } | Pattern::Variable { .. })
}

/// Whether a single earlier pattern takes everything the guarded pattern
/// could take, including when only part of a constructor's payload matches.
fn subsumes(earlier: &klassic_syntax::Pattern, guarded: &klassic_syntax::Pattern) -> bool {
    use klassic_syntax::Pattern::*;
    match (earlier, guarded) {
        (Wildcard { .. } | Variable { .. }, _) => true,
        (
            Constructor { name, args, .. },
            Constructor {
                name: other,
                args: parts,
                ..
            },
        ) => {
            name == other
                && args.len() == parts.len()
                && args.iter().zip(parts).all(|(a, b)| subsumes(a, b))
        }
        (LiteralBool { value, .. }, LiteralBool { value: other, .. }) => value == other,
        (LiteralInt { value, .. }, LiteralInt { value: other, .. }) => value == other,
        (LiteralString { value, .. }, LiteralString { value: other, .. }) => value == other,
        (LiteralNull { .. }, LiteralNull { .. }) => true,
        _ => false,
    }
}

/// Whether a pattern matches every value of its scrutinee type but null.
fn pattern_is_irrefutable(pattern: &klassic_syntax::Pattern) -> bool {
    match pattern {
        klassic_syntax::Pattern::Wildcard { .. } | klassic_syntax::Pattern::Variable { .. } => true,
        klassic_syntax::Pattern::Constructor { name, args, .. } => {
            (is_tuple_name(name) || name.starts_with(RECORD_PATTERN))
                && args.iter().all(pattern_is_irrefutable)
        }
        _ => false,
    }
}

/// A user-facing, type-distinct key for a literal pattern, used to detect a
/// repeated `case` that can never run. The rendering doubles as both the
/// uniqueness key and the diagnostic text, and never collides across types
/// (`` `1` `` for an `Int`, `` `"1"` `` for a `String`). Non-literal
/// patterns return `None`.
fn literal_pattern_key(pattern: &klassic_syntax::Pattern) -> Option<String> {
    use klassic_syntax::Pattern;
    match pattern {
        Pattern::LiteralNull { .. } => Some("`null`".to_string()),
        Pattern::LiteralBool { value, .. } => Some(format!("`{value}`")),
        Pattern::LiteralInt { value, .. } => Some(format!("`{value}`")),
        Pattern::LiteralString { value, .. } => Some(format!("`{value:?}`")),
        _ => None,
    }
}

fn occurs_in(var: GenericVar, ty: &Type) -> bool {
    match ty {
        Type::Var(id) => var == GenericVar::Type(*id),
        Type::RowVar(id) => var == GenericVar::Row(*id),
        Type::List(inner)
        | Type::Set(inner)
        | Type::Nullable(inner)
        | Type::StructuralRecord(inner) => occurs_in(var, inner),
        Type::Map(key, value) => occurs_in(var.clone(), key) || occurs_in(var, value),
        Type::Function(params, result) => {
            params.iter().any(|param| occurs_in(var.clone(), param)) || occurs_in(var, result)
        }
        Type::Applied(head, args) => {
            occurs_in(var.clone(), head) || args.iter().any(|arg| occurs_in(var.clone(), arg))
        }
        Type::Record(_, args) | Type::Enum(_, args) => {
            args.iter().any(|arg| occurs_in(var.clone(), arg))
        }
        Type::RowExtend(_, field, rest) => occurs_in(var.clone(), field) || occurs_in(var, rest),
        _ => false,
    }
}

fn is_row_type(ty: &Type) -> bool {
    matches!(
        ty,
        Type::RowEmpty | Type::RowExtend(_, _, _) | Type::RowVar(_)
    )
}

fn push_unique(vars: &mut Vec<GenericVar>, var: GenericVar) {
    if !vars.contains(&var) {
        vars.push(var);
    }
}

/// Assigns short, readable names (`'a`, `'b`, ...) to the unresolved type
/// and row variables encountered while rendering a single type, so error
/// messages never leak raw internal ids like `'t33` / `'r34`.
#[derive(Default)]
struct TypeVarNamer {
    type_vars: HashMap<u32, String>,
    row_vars: HashMap<u32, String>,
    next: usize,
}

impl TypeVarNamer {
    fn letter(n: usize) -> String {
        let letter = (b'a' + (n % 26) as u8) as char;
        let suffix = n / 26;
        if suffix == 0 {
            format!("'{letter}")
        } else {
            format!("'{letter}{suffix}")
        }
    }

    fn type_name(&mut self, id: u32) -> String {
        if let Some(name) = self.type_vars.get(&id) {
            return name.clone();
        }
        let name = Self::letter(self.next);
        self.next += 1;
        self.type_vars.insert(id, name.clone());
        name
    }

    fn row_name(&mut self, id: u32) -> String {
        if let Some(name) = self.row_vars.get(&id) {
            return name.clone();
        }
        let name = Self::letter(self.next);
        self.next += 1;
        self.row_vars.insert(id, name.clone());
        name
    }
}
/// The methods `builtin_value_method_type` knows, for hints.
const BUILTIN_METHODS: &[&str] = &[
    "add",
    "at",
    "contains",
    "containsKey",
    "containsValue",
    "endsWith",
    "foldLeft",
    "get",
    "getOrElse",
    "head",
    "indexOf",
    "intersect",
    "isDouble",
    "isEmpty",
    "isEmptyString",
    "isInteger",
    "join",
    "keys",
    "lastIndexOf",
    "length",
    "map",
    "matches",
    "padEnd",
    "padStart",
    "parseDouble",
    "parseDoubleOr",
    "parseInt",
    "parseIntOr",
    "parseLong",
    "put",
    "remove",
    "repeat",
    "replace",
    "replaceAll",
    "reverse",
    "size",
    "split",
    "startsWith",
    "substring",
    "subtract",
    "tail",
    "toList",
    "toLowerCase",
    "toString",
    "toUpperCase",
    "trim",
    "trimLeft",
    "trimRight",
    "union",
    "values",
];

/// The modules whose names need no import: a program that lacks one of them is
/// compiled again with the import that the messages below ask for.
pub const EVERYDAY_MODULES: [&str; 9] = [
    "std.list",
    "std.string",
    "std.map",
    "std.set",
    "std.array",
    "std.option",
    "std.result",
    "std.math",
    "std.format",
];

/// Which modules of the standard library an undefined name may be missing from.
fn import_hint(name: &str) -> String {
    modules_hint(name, |api| {
        api.functions.iter().any(|declared| declared == name) || api.constructors.contains(name)
    })
}

/// The same for the name of a type.
pub(crate) fn type_import_hint(name: &str) -> String {
    modules_hint(name, |api| api.types.contains(name))
}

fn modules_hint(name: &str, declares: impl Fn(&stdlib_exports::Exports) -> bool) -> String {
    let mut declaring: Vec<_> = klassic_runtime::STDLIB_MODULES
        .iter()
        .filter(|module| module.source.contains(name) && declares(stdlib_exports::of(module)))
        .collect();
    // A name of an everyday module is most likely the one that is meant.
    let everyday = |path: &str| EVERYDAY_MODULES.contains(&path);
    if declaring
        .iter()
        .filter(|module| everyday(module.path))
        .count()
        == 1
    {
        declaring.retain(|module| everyday(module.path));
    }
    let modules: Vec<String> = declaring
        .iter()
        .map(|module| format!("`import {}`", module.path))
        .take(4)
        .collect();
    match modules.as_slice() {
        [] => String::new(),
        [module] => format!(" -- {module} brings one"),
        several => format!(" -- {} each bring one", several.join(", ")),
    }
}

/// Functions of the standard library whose names contain `name`: `toBase64` for
/// `base64`.
fn longer_names_hint(name: &str) -> String {
    let wanted = name.to_lowercase();
    if wanted.len() < 4 {
        return String::new();
    }
    let mut found = Vec::new();
    for module in klassic_runtime::STDLIB_MODULES {
        // `std.gui.gtk` is a part that programs do not import.
        if module.path.split('.').count() != 2 {
            continue;
        }
        if !module.source.to_lowercase().contains(&wanted) {
            continue;
        }
        for declared in &stdlib_exports::of(module).functions {
            if declared.to_lowercase().contains(&wanted) {
                found.push(format!("`{declared}` of `{}`", module.path));
            }
        }
    }
    found.dedup();
    match found.len() {
        0 => String::new(),
        1..=4 => format!("; there is {}", found.join(", ")),
        _ => format!("; `klassic doc --search {name}` lists what has it in its name"),
    }
}

/// The module of the standard library that declares the type `name`.
fn stdlib_module_with_type(name: &str) -> Option<&'static str> {
    klassic_runtime::STDLIB_MODULES
        .iter()
        .find(|module| {
            module.source.contains(name) && stdlib_exports::of(module).types.contains(name)
        })
        .map(|module| module.path)
}

/// Match import hints against the binders of the actual extension.
fn type_matches(ty: &str, receiver: &str, params: &[String]) -> bool {
    fn tokens(text: &str) -> Vec<&str> {
        let mut tokens = Vec::new();
        let mut start = None;
        for (at, c) in text.char_indices() {
            if c.is_alphanumeric() || c == '_' || c == '\'' {
                start.get_or_insert(at);
                continue;
            }
            if let Some(from) = start.take() {
                tokens.push(&text[from..at]);
            }
            if !c.is_whitespace() {
                tokens.push(&text[at..at + c.len_utf8()]);
            }
        }
        if let Some(from) = start {
            tokens.push(&text[from..]);
        }
        tokens
    }
    /// The length of the type that starts `tokens`: a name and its arguments.
    fn type_len(tokens: &[&str]) -> usize {
        if tokens.get(1) != Some(&"<") {
            return tokens.len().min(1);
        }
        let mut depth = 0usize;
        for (at, token) in tokens.iter().enumerate() {
            match *token {
                "<" => depth += 1,
                ">" => {
                    depth -= 1;
                    if depth == 0 {
                        return at + 1;
                    }
                }
                _ => {}
            }
        }
        tokens.len()
    }
    fn go(pattern: &[&str], actual: &[&str], params: &[String]) -> bool {
        match (pattern.first(), actual.first()) {
            (None, None) => true,
            (Some(first), Some(_))
                if params.iter().any(|p| p == first)
                    || first.starts_with('\'')
                    || first.starts_with(char::is_lowercase) =>
            {
                let taken = type_len(actual);
                taken > 0 && go(&pattern[1..], &actual[taken..], params)
            }
            (Some(first), Some(second)) if first == second => {
                go(&pattern[1..], &actual[1..], params)
            }
            _ => false,
        }
    }
    go(&tokens(ty), &tokens(receiver), params)
}

fn stdlib_module_extending(receiver: &str, name: &str) -> Option<&'static str> {
    let mut modules: Vec<_> = klassic_runtime::STDLIB_MODULES.iter().collect();
    modules.sort_by_key(|module| !EVERYDAY_MODULES.contains(&module.path));
    modules
        .into_iter()
        .filter(|module| module.source.contains(name))
        .find_map(|module| {
            let receivers = stdlib_exports::of(module).methods.get(name)?;
            receivers
                .iter()
                .any(|(ty, params)| type_matches(ty, receiver, params))
                .then_some(module.path)
        })
}

/// Which embedded stdlib module defines a `def` with this name, if any, and
/// whether it is only a free function, and not an extension method.
fn stdlib_module_defining(name: &str) -> Option<(&'static str, bool)> {
    klassic_runtime::STDLIB_MODULES
        .iter()
        .filter(|module| module.source.contains(name))
        .find_map(|module| {
            let api = stdlib_exports::of(module);
            let is_method = api.methods.contains_key(name);
            let is_free = api.functions.iter().any(|declared| declared == name);
            (is_free || is_method).then_some((module.path, !is_method))
        })
}

fn display_type(ty: &Type) -> String {
    let mut namer = TypeVarNamer::default();
    display_type_named(ty, &mut namer)
}

fn display_type_named(ty: &Type, namer: &mut TypeVarNamer) -> String {
    match ty {
        numeric_type!() => numeric::type_name(ty).unwrap_or_default().to_string(),
        Type::Bool => "Boolean".to_string(),
        Type::Prop => "Prop".to_string(),
        Type::String => "String".to_string(),
        Type::Unit => "Unit".to_string(),
        Type::Dynamic => "*".to_string(),
        Type::Null => "null".to_string(),
        Type::List(inner) => format!("List<{}>", display_type_named(inner, namer)),
        Type::Map(key, value) => format!(
            "Map<{}, {}>",
            display_type_named(key, namer),
            display_type_named(value, namer)
        ),
        Type::Set(inner) => format!("Set<{}>", display_type_named(inner, namer)),
        Type::Nullable(inner) => match inner.as_ref() {
            Type::Function(..) => format!("({})?", display_type_named(inner, namer)),
            // Nothing says what it could be besides `null`.
            Type::Var(_) => "null".to_string(),
            _ => format!("{}?", display_type_named(inner, namer)),
        },
        Type::Function(params, result) => format!(
            "({}) => {}",
            params
                .iter()
                .map(|t| display_type_named(t, namer))
                .collect::<Vec<_>>()
                .join(", "),
            display_type_named(result, namer)
        ),
        Type::Applied(head, args) if matches!(head.as_ref(),Type::Named(n) if n.contains('.')) => {
            let head = display_type_named(head, namer);
            let (class, member) = head.split_once('.').unwrap();
            let types = args
                .iter()
                .map(|arg| display_type_named(arg, namer))
                .collect::<Vec<_>>()
                .join(", ");
            format!("{class}<{types}>.{member}")
        }
        Type::Applied(head, args) => format!(
            "{}<{}>",
            display_type_named(head, namer),
            args.iter()
                .map(|t| display_type_named(t, namer))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Type::Record(name, args) if args.is_empty() => name.clone(),
        Type::Record(name, args) => format!(
            "{}<{}>",
            name,
            args.iter()
                .map(|t| display_type_named(t, namer))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Type::Enum(name, args) if args.is_empty() => name.clone(),
        Type::Enum(name, args) if is_tuple_name(name) => format!(
            "({})",
            args.iter()
                .map(|t| display_type_named(t, namer))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Type::Enum(name, args) => format!(
            "{}<{}>",
            name,
            args.iter()
                .map(|t| display_type_named(t, namer))
                .collect::<Vec<_>>()
                .join(", ")
        ),
        Type::StructuralRecord(row) => format!("record {{ {} }}", display_row_named(row, namer)),
        Type::RowEmpty => String::new(),
        Type::RowExtend(_, _, _) => display_row_named(ty, namer),
        Type::Generic(name) => name.clone(),
        Type::Named(name) => name.clone(),
        Type::Var(id) => namer.type_name(*id),
        Type::RowVar(id) => namer.row_name(*id),
    }
}

fn display_row_named(ty: &Type, namer: &mut TypeVarNamer) -> String {
    match ty {
        Type::RowEmpty => String::new(),
        Type::RowVar(id) => format!("... {}", namer.row_name(*id)),
        Type::RowExtend(label, field, rest) => {
            let mut parts = vec![format!("{label}: {}", display_type_named(field, namer))];
            let rest = display_row_named(rest, namer);
            if !rest.is_empty() {
                parts.push(rest);
            }
            parts.join("; ")
        }
        other => display_type_named(other, namer),
    }
}

fn substitute_expr_identifiers(expr: &Expr, substitutions: &HashMap<String, Expr>) -> Expr {
    match expr {
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::CompiledBinding { .. }
        | Expr::ModuleHeader { .. }
        | Expr::Import { .. }
        | Expr::ExtensionDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::Match { .. }
        | Expr::PegRuleBlock { .. } => expr.clone(),
        Expr::StringInterpolation { parts, span } => Expr::StringInterpolation {
            parts: parts
                .iter()
                .map(|part| match part {
                    StringPart::Literal(text) => StringPart::Literal(text.clone()),
                    StringPart::Interpolation(hole) => StringPart::Interpolation(Box::new(
                        substitute_expr_identifiers(hole, substitutions),
                    )),
                })
                .collect(),
            span: *span,
        },
        Expr::Identifier { name, .. } => substitutions
            .get(name)
            .cloned()
            .unwrap_or_else(|| expr.clone()),
        Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            span,
        } => Expr::RecordDeclaration {
            name: name.clone(),
            type_params: type_params.clone(),
            fields: fields.clone(),
            span: *span,
        },
        Expr::RecordLiteral { fields, span } => Expr::RecordLiteral {
            fields: fields
                .iter()
                .map(|(name, value)| {
                    (
                        name.clone(),
                        substitute_expr_identifiers(value, substitutions),
                    )
                })
                .collect(),
            span: *span,
        },
        Expr::TypeClassDeclaration {
            name,
            type_params,
            methods,
            span,
        } => Expr::TypeClassDeclaration {
            name: name.clone(),
            type_params: type_params.clone(),
            methods: methods.clone(),
            span: *span,
        },
        Expr::InstanceDeclaration {
            class_name,
            for_type_annotation,
            constraints,
            methods,
            private_to,
            span,
        } => Expr::InstanceDeclaration {
            private_to: private_to.clone(),
            class_name: class_name.clone(),
            for_type_annotation: for_type_annotation.clone(),
            constraints: constraints.clone(),
            methods: methods
                .iter()
                .map(|method| substitute_expr_identifiers(method, substitutions))
                .collect(),
            span: *span,
        },
        Expr::TheoremDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            body,
            trusted,
            span,
        } => Expr::TheoremDeclaration {
            name: name.clone(),
            params: params.clone(),
            param_annotations: param_annotations.clone(),
            proposition: Box::new(substitute_expr_identifiers(proposition, substitutions)),
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            trusted: *trusted,
            span: *span,
        },
        Expr::AxiomDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            span,
        } => Expr::AxiomDeclaration {
            name: name.clone(),
            params: params.clone(),
            param_annotations: param_annotations.clone(),
            proposition: Box::new(substitute_expr_identifiers(proposition, substitutions)),
            span: *span,
        },
        Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            span,
        } => Expr::VarDecl {
            mutable: *mutable,
            name: name.clone(),
            annotation: annotation.clone(),
            value: Box::new(substitute_expr_identifiers(value, substitutions)),
            span: *span,
        },
        Expr::DefDecl {
            name,
            details,
            body,
            span,
        } => {
            let DefDetails {
                operator,
                evidence_owner,
                deprecated,
                test,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
            } = &**details;
            Expr::DefDecl {
                name: name.clone(),
                details: Box::new(DefDetails {
                    operator: *operator,
                    evidence_owner: evidence_owner.clone(),
                    deprecated: deprecated.clone(),
                    test: *test,
                    type_params: type_params.clone(),
                    constraints: constraints.clone(),
                    params: params.clone(),
                    param_annotations: param_annotations.clone(),
                    return_annotation: return_annotation.clone(),
                }),
                body: Box::new(substitute_expr_identifiers(body, substitutions)),
                span: *span,
            }
        }
        Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        } => Expr::Lambda {
            params: params.clone(),
            param_annotations: param_annotations.clone(),
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            span: *span,
        },
        Expr::Assign { name, value, span } => Expr::Assign {
            name: name.clone(),
            value: Box::new(substitute_expr_identifiers(value, substitutions)),
            span: *span,
        },
        Expr::NamedArgument { name, value, span } => Expr::NamedArgument {
            name: name.clone(),
            value: Box::new(substitute_expr_identifiers(value, substitutions)),
            span: *span,
        },
        Expr::Unary { op, expr, span } => Expr::Unary {
            op: *op,
            expr: Box::new(substitute_expr_identifiers(expr, substitutions)),
            span: *span,
        },
        Expr::Binary { lhs, op, rhs, span } => Expr::Binary {
            lhs: Box::new(substitute_expr_identifiers(lhs, substitutions)),
            op: *op,
            rhs: Box::new(substitute_expr_identifiers(rhs, substitutions)),
            span: *span,
        },
        Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        } => Expr::Call {
            type_args: type_args.clone(),
            callee: Box::new(substitute_expr_identifiers(callee, substitutions)),
            arguments: arguments
                .iter()
                .map(|argument| substitute_expr_identifiers(argument, substitutions))
                .collect(),
            span: *span,
        },
        Expr::FieldAccess {
            target,
            field,
            span,
        } => Expr::FieldAccess {
            target: Box::new(substitute_expr_identifiers(target, substitutions)),
            field: field.clone(),
            span: *span,
        },
        Expr::ExitTarget { kind, body, span } => Expr::ExitTarget {
            kind: *kind,
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            span: *span,
        },
        Expr::Exit { kind, value, span } => Expr::Exit {
            kind: *kind,
            value: Box::new(substitute_expr_identifiers(value, substitutions)),
            span: *span,
        },
        Expr::Cleanup {
            using,
            body,
            cleanup,
            span,
        } => Expr::Cleanup {
            using: *using,
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            cleanup: Box::new(substitute_expr_identifiers(cleanup, substitutions)),
            span: *span,
        },
        Expr::RecordConstructor {
            name,
            arguments,
            span,
        } => Expr::RecordConstructor {
            name: name.clone(),
            arguments: arguments
                .iter()
                .map(|argument| substitute_expr_identifiers(argument, substitutions))
                .collect(),
            span: *span,
        },
        Expr::ListLiteral { elements, span } => Expr::ListLiteral {
            elements: elements
                .iter()
                .map(|element| substitute_expr_identifiers(element, substitutions))
                .collect(),
            span: *span,
        },
        Expr::MapLiteral { entries, span } => Expr::MapLiteral {
            entries: entries
                .iter()
                .map(|(key, value)| {
                    (
                        substitute_expr_identifiers(key, substitutions),
                        substitute_expr_identifiers(value, substitutions),
                    )
                })
                .collect(),
            span: *span,
        },
        Expr::SetLiteral { elements, span } => Expr::SetLiteral {
            elements: elements
                .iter()
                .map(|element| substitute_expr_identifiers(element, substitutions))
                .collect(),
            span: *span,
        },
        Expr::If {
            condition,
            then_branch,
            else_branch,
            span,
        } => Expr::If {
            condition: Box::new(substitute_expr_identifiers(condition, substitutions)),
            then_branch: Box::new(substitute_expr_identifiers(then_branch, substitutions)),
            else_branch: else_branch
                .as_ref()
                .map(|branch| Box::new(substitute_expr_identifiers(branch, substitutions))),
            span: *span,
        },
        Expr::While {
            condition,
            body,
            span,
        } => Expr::While {
            condition: Box::new(substitute_expr_identifiers(condition, substitutions)),
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            span: *span,
        },
        Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        } => Expr::Foreach {
            binding: binding.clone(),
            iterable: Box::new(substitute_expr_identifiers(iterable, substitutions)),
            body: Box::new(substitute_expr_identifiers(body, substitutions)),
            span: *span,
        },
        Expr::Block { expressions, span } => Expr::Block {
            expressions: expressions
                .iter()
                .map(|expression| substitute_expr_identifiers(expression, substitutions))
                .collect(),
            span: *span,
        },
    }
}

fn expr_equivalent_ignoring_spans(left: &Expr, right: &Expr) -> bool {
    match (left, right) {
        (
            Expr::Int {
                value: lv,
                kind: lk,
                ..
            },
            Expr::Int {
                value: rv,
                kind: rk,
                ..
            },
        ) => lv == rv && lk == rk,
        (
            Expr::Double {
                value: lv,
                kind: lk,
                ..
            },
            Expr::Double {
                value: rv,
                kind: rk,
                ..
            },
        ) => lv.to_bits() == rv.to_bits() && lk == rk,
        (Expr::Bool { value: lv, .. }, Expr::Bool { value: rv, .. }) => lv == rv,
        (Expr::String { value: lv, .. }, Expr::String { value: rv, .. }) => lv == rv,
        (Expr::Null { .. }, Expr::Null { .. }) | (Expr::Unit { .. }, Expr::Unit { .. }) => true,
        (Expr::Identifier { name: ln, .. }, Expr::Identifier { name: rn, .. }) => ln == rn,
        (Expr::ModuleHeader { name: ln, .. }, Expr::ModuleHeader { name: rn, .. }) => ln == rn,
        (
            Expr::Import {
                path: lp,
                alias: la,
                members: lm,
                excludes: le,
                ..
            },
            Expr::Import {
                path: rp,
                alias: ra,
                members: rm,
                excludes: re,
                ..
            },
        ) => lp == rp && la == ra && lm == rm && le == re,
        (
            Expr::RecordDeclaration {
                name: ln,
                type_params: ltp,
                fields: lf,
                ..
            },
            Expr::RecordDeclaration {
                name: rn,
                type_params: rtp,
                fields: rf,
                ..
            },
        ) => ln == rn && ltp == rtp && lf == rf,
        (Expr::RecordLiteral { fields: lf, .. }, Expr::RecordLiteral { fields: rf, .. }) => {
            lf.len() == rf.len()
                && lf
                    .iter()
                    .zip(rf.iter())
                    .all(|((ln, lv), (rn, rv))| ln == rn && expr_equivalent_ignoring_spans(lv, rv))
        }
        (
            Expr::TypeClassDeclaration {
                name: ln,
                type_params: ltp,
                methods: lm,
                ..
            },
            Expr::TypeClassDeclaration {
                name: rn,
                type_params: rtp,
                methods: rm,
                ..
            },
        ) => ln == rn && ltp == rtp && lm == rm,
        (
            Expr::InstanceDeclaration {
                class_name: lc,
                for_type_annotation: lfa,
                constraints: lcs,
                methods: lm,
                ..
            },
            Expr::InstanceDeclaration {
                class_name: rc,
                for_type_annotation: rfa,
                constraints: rcs,
                methods: rm,
                ..
            },
        ) => lc == rc && lfa == rfa && lcs == rcs && vec_exprs_equivalent(lm, rm),
        (
            Expr::TheoremDeclaration {
                name: ln,
                params: lp,
                param_annotations: lpa,
                proposition: lprop,
                body: lb,
                trusted: lt,
                ..
            },
            Expr::TheoremDeclaration {
                name: rn,
                params: rp,
                param_annotations: rpa,
                proposition: rprop,
                body: rb,
                trusted: rt,
                ..
            },
        ) => {
            ln == rn
                && lp == rp
                && lpa == rpa
                && lt == rt
                && expr_equivalent_ignoring_spans(lprop, rprop)
                && expr_equivalent_ignoring_spans(lb, rb)
        }
        (
            Expr::AxiomDeclaration {
                name: ln,
                params: lp,
                param_annotations: lpa,
                proposition: lprop,
                ..
            },
            Expr::AxiomDeclaration {
                name: rn,
                params: rp,
                param_annotations: rpa,
                proposition: rprop,
                ..
            },
        ) => ln == rn && lp == rp && lpa == rpa && expr_equivalent_ignoring_spans(lprop, rprop),
        (Expr::PegRuleBlock { .. }, Expr::PegRuleBlock { .. }) => true,
        (
            Expr::VarDecl {
                mutable: lm,
                name: ln,
                annotation: la,
                value: lv,
                ..
            },
            Expr::VarDecl {
                mutable: rm,
                name: rn,
                annotation: ra,
                value: rv,
                ..
            },
        ) => lm == rm && ln == rn && la == ra && expr_equivalent_ignoring_spans(lv, rv),
        (
            Expr::DefDecl {
                name: ln,
                details: l,
                body: lb,
                ..
            },
            Expr::DefDecl {
                name: rn,
                details: r,
                body: rb,
                ..
            },
        ) => {
            ln == rn
                && l.type_params == r.type_params
                && l.constraints == r.constraints
                && l.params == r.params
                && l.param_annotations == r.param_annotations
                && l.return_annotation == r.return_annotation
                && expr_equivalent_ignoring_spans(lb, rb)
        }
        (
            Expr::Lambda {
                params: lp,
                param_annotations: lpa,
                body: lb,
                ..
            },
            Expr::Lambda {
                params: rp,
                param_annotations: rpa,
                body: rb,
                ..
            },
        ) => lp == rp && lpa == rpa && expr_equivalent_ignoring_spans(lb, rb),
        (
            Expr::Assign {
                name: ln,
                value: lv,
                ..
            },
            Expr::Assign {
                name: rn,
                value: rv,
                ..
            },
        )
        | (
            Expr::NamedArgument {
                name: ln,
                value: lv,
                ..
            },
            Expr::NamedArgument {
                name: rn,
                value: rv,
                ..
            },
        ) => ln == rn && expr_equivalent_ignoring_spans(lv, rv),
        (
            Expr::Unary {
                op: lo, expr: le, ..
            },
            Expr::Unary {
                op: ro, expr: re, ..
            },
        ) => lo == ro && expr_equivalent_ignoring_spans(le, re),
        (
            Expr::Binary {
                lhs: ll,
                op: lo,
                rhs: lr,
                ..
            },
            Expr::Binary {
                lhs: rl,
                op: ro,
                rhs: rr,
                ..
            },
        ) => {
            lo == ro
                && expr_equivalent_ignoring_spans(ll, rl)
                && expr_equivalent_ignoring_spans(lr, rr)
        }
        (
            Expr::Call {
                callee: lc,
                arguments: la,
                ..
            },
            Expr::Call {
                callee: rc,
                arguments: ra,
                ..
            },
        ) => expr_equivalent_ignoring_spans(lc, rc) && vec_exprs_equivalent(la, ra),
        (
            Expr::FieldAccess {
                target: lt,
                field: lf,
                ..
            },
            Expr::FieldAccess {
                target: rt,
                field: rf,
                ..
            },
        ) => lf == rf && expr_equivalent_ignoring_spans(lt, rt),
        (
            Expr::ExitTarget {
                kind: lk, body: lv, ..
            },
            Expr::ExitTarget {
                kind: rk, body: rv, ..
            },
        )
        | (
            Expr::Exit {
                kind: lk,
                value: lv,
                ..
            },
            Expr::Exit {
                kind: rk,
                value: rv,
                ..
            },
        ) => lk == rk && expr_equivalent_ignoring_spans(lv, rv),
        (
            Expr::Cleanup {
                body: lb,
                cleanup: lc,
                ..
            },
            Expr::Cleanup {
                body: rb,
                cleanup: rc,
                ..
            },
        ) => expr_equivalent_ignoring_spans(lb, rb) && expr_equivalent_ignoring_spans(lc, rc),
        (
            Expr::RecordConstructor {
                name: ln,
                arguments: la,
                ..
            },
            Expr::RecordConstructor {
                name: rn,
                arguments: ra,
                ..
            },
        ) => ln == rn && vec_exprs_equivalent(la, ra),
        (Expr::ListLiteral { elements: le, .. }, Expr::ListLiteral { elements: re, .. }) => {
            vec_exprs_equivalent(le, re)
        }
        (Expr::MapLiteral { entries: le, .. }, Expr::MapLiteral { entries: re, .. }) => {
            le.len() == re.len()
                && le.iter().zip(re.iter()).all(|((lk, lv), (rk, rv))| {
                    expr_equivalent_ignoring_spans(lk, rk) && expr_equivalent_ignoring_spans(lv, rv)
                })
        }
        (Expr::SetLiteral { elements: le, .. }, Expr::SetLiteral { elements: re, .. }) => {
            vec_exprs_equivalent(le, re)
        }
        (
            Expr::If {
                condition: lc,
                then_branch: lt,
                else_branch: le,
                ..
            },
            Expr::If {
                condition: rc,
                then_branch: rt,
                else_branch: re,
                ..
            },
        ) => {
            expr_equivalent_ignoring_spans(lc, rc)
                && expr_equivalent_ignoring_spans(lt, rt)
                && match (le, re) {
                    (Some(lb), Some(rb)) => expr_equivalent_ignoring_spans(lb, rb),
                    (None, None) => true,
                    _ => false,
                }
        }
        (
            Expr::While {
                condition: lc,
                body: lb,
                ..
            },
            Expr::While {
                condition: rc,
                body: rb,
                ..
            },
        ) => expr_equivalent_ignoring_spans(lc, rc) && expr_equivalent_ignoring_spans(lb, rb),
        (
            Expr::Foreach {
                binding: lb,
                iterable: li,
                body: lbody,
                ..
            },
            Expr::Foreach {
                binding: rb,
                iterable: ri,
                body: rbody,
                ..
            },
        ) => {
            lb == rb
                && expr_equivalent_ignoring_spans(li, ri)
                && expr_equivalent_ignoring_spans(lbody, rbody)
        }
        (
            Expr::Block {
                expressions: le, ..
            },
            Expr::Block {
                expressions: re, ..
            },
        ) => vec_exprs_equivalent(le, re),
        _ => false,
    }
}

fn vec_exprs_equivalent(left: &[Expr], right: &[Expr]) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right.iter())
            .all(|(left, right)| expr_equivalent_ignoring_spans(left, right))
}

fn type_error(span: Span, message: impl Into<String>) -> Diagnostic {
    Diagnostic {
        kind: DiagnosticKind::Type,
        severity: Severity::Error,
        span: Some(span),
        message: message.into(),
        incomplete_input: false,
        source: None,
        further: Vec::new(),
    }
}

/// Reject a parameter list that binds the same name twice; the later
/// parameter would otherwise silently shadow the earlier one.
fn reject_duplicate_params(params: &[String], span: Span) -> Result<(), Diagnostic> {
    for (index, param) in params.iter().enumerate() {
        if param != "_" && params[..index].contains(param) {
            return Err(type_error(
                span,
                format!("duplicate parameter name `{param}`"),
            ));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use klassic_span::SourceFile;
    use klassic_syntax::parse_source;

    use super::{EnumSchema, Type, TypeChecker, next_enum_declaration_order, typecheck_program};

    #[test]
    fn accepts_basic_function_annotations() {
        let source = SourceFile::new(
            "test.kl",
            "def add(x: Int, y: Int): Int = x + y\nval f: (Int, Int) => Int = add\nf(2, 3)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("program should typecheck");
    }

    #[test]
    fn rejects_incompatible_annotation() {
        let source = SourceFile::new("test.kl", "val n: Int = \"hello\"");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("annotation mismatch should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_duplicate_parameter_names() {
        for src in [
            "def f(a: Int, a: Int) = a\nf(1, 2)",
            "val f = (a, a) => a\nf(1, 2)",
        ] {
            let source = SourceFile::new("test.kl", src);
            let expr = parse_source(&source).expect("program should parse");
            let error = typecheck_program(&expr).expect_err("duplicate parameter should fail");
            assert!(error.message.contains("duplicate parameter name `a`"));
        }
        let source = SourceFile::new("test.kl", "val f = (_, _) => 1\nf(1, 2)");
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("repeated `_` is allowed");
    }

    #[test]
    fn rejects_assignment_to_val() {
        let source = SourceFile::new("test.kl", "val a = 1\na = 2\na");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("assignment should fail");
        assert!(error.message.contains("immutable"));
    }

    #[test]
    fn a_failed_match_guard_can_change_the_subject() {
        let program = "mutable x: Int? = 1\nx match {\n  case null => 0\n  \
            case _ if { x = null; false } => 0\n  case v => x + 1\n}";
        let source = SourceFile::new("test.kl", program);
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("the new x may be null");
        assert!(error.message.contains("this may be null, its type is Int?"));
        assert_eq!(error.span.unwrap().start, program.rfind("x + 1").unwrap());
    }

    #[test]
    fn rejects_partial_application_for_non_curried_functions() {
        let source = SourceFile::new("test.kl", "def f(x, y) = x + y\nf(10)");
        let expr = parse_source(&source).expect("program should parse");
        let error =
            typecheck_program(&expr).expect_err("non-curried partial application should fail");
        assert!(error.message.contains("`f` expects 2 arguments but got 1"));
    }

    #[test]
    fn rejects_record_constructor_with_wrong_field_type() {
        let source = SourceFile::new(
            "test.kl",
            "record Person {\n  name: *\n  age: Int\n}\nval p = #Person(\"Hoge\", 1.0)",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("record constructor mismatch should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_incompatible_record_field_use() {
        let source = SourceFile::new(
            "test.kl",
            "record Person {\n  name: *\n  age: Int\n}\nval p = #Person(\"Hoge\", 7)\nval k: Double = p.age",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("record field mismatch should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn excludes_hidden_import_members_from_unqualified_scope() {
        let module = SourceFile::new(
            "module.kl",
            "module hidden.test\nexport def allowed(): Int = 1\nexport def hidden(): Int = 2",
        );
        let module_expr = parse_source(&module).expect("module should parse");
        typecheck_program(&module_expr).expect("module should typecheck");
        crate::clear_user_binding_types();

        let source = SourceFile::new(
            "test.kl",
            "import hidden.test.{allowed, hidden => _}\nallowed()\nhidden()",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("hidden import should stay undefined");
        assert!(error.message.contains("undefined variable `hidden`"));
    }

    #[test]
    fn infers_generic_record_constructor_and_field_types() {
        let source = SourceFile::new(
            "test.kl",
            "record Pair<'a, 'b> {\n  _1: 'a\n  _2: 'b\n}\nval pair1: #Pair<Int, Int> = #Pair(1, 2)\nval left: Int = pair1._1\nval pair2 = #Pair(1.0, 2)\nval right: Double = pair2._1",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("generic record constructor inference should typecheck");
    }

    #[test]
    fn rejects_incompatible_generic_record_annotation() {
        let source = SourceFile::new(
            "test.kl",
            "record Pair<'a, 'b> {\n  _1: 'a\n  _2: 'b\n}\nval pair: #Pair<Int, Int> = #Pair(1.0, 2)",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error =
            typecheck_program(&expr).expect_err("generic record annotation mismatch should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_mixed_integral_arithmetic() {
        let source = SourceFile::new("test.kl", "val a = 1\nval b = 2L\na + b");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("mixed integral arithmetic should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_undefined_variable_use() {
        let source = SourceFile::new("test.kl", "foreach(a in [1, 2, 3]) {\n  b + 3\n}");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("undefined variable should fail");
        assert!(error.message.contains("undefined variable `b`"));
    }

    #[test]
    fn generalizes_immutable_lambda_bindings() {
        let source = SourceFile::new(
            "test.kl",
            "val id = (x) => x\nval a: Int = id(1)\nval b: String = id(\"ok\")",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("immutable binding should generalize");
    }

    #[test]
    fn infers_row_polymorphic_field_access_over_nominal_records() {
        let source = SourceFile::new(
            "test.kl",
            "record P {\n  x: Int\n  y: Int\n  z: Int\n}\nrecord T<'a, 'b> {\n  x: 'a\n  y: 'b\n}\ndef add_xy(o) = {\n  o.x + o.y\n}\nval a: Int = add_xy(#P(1, 2, 3))\nval b: Int = add_xy(#T(1, 2))",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("row-polymorphic field access should typecheck");
    }

    #[test]
    fn rejects_polymorphic_result_annotation_mismatch() {
        let source = SourceFile::new("test.kl", "val id = (x) => x\nval a: Int = id(\"oops\")");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("annotation mismatch should fail");
        assert!(error.to_string().contains("type mismatch"));
    }

    #[test]
    fn generalizes_row_field_access_without_losing_field_types() {
        let source = SourceFile::new(
            "test.kl",
            "def get_x(o) = o.x\nval a: Int = get_x(record { x: 1, y: \"ok\" })\nval b: String = get_x(record { x: \"ok\", z: 2 })",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("row-polymorphic field result should generalize");
    }

    #[test]
    fn rejects_row_field_type_mismatch_after_numeric_use() {
        let source = SourceFile::new(
            "test.kl",
            "def increment_x(o) = o.x + 1\nval a: Int = increment_x(record { x: 1, y: \"ok\" })\nval b: Int = increment_x(record { x: \"bad\", z: 2 })",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("row field mismatch should fail");
        assert!(error.to_string().contains("type mismatch"));
    }

    #[test]
    fn infers_empty_list_accumulator_from_contextual_lambda_result() {
        let source = SourceFile::new(
            "test.kl",
            "val reversed: List<Int> = foldLeft([1, 2, 3])([])((acc, e) => e #cons acc)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("empty accumulator should be inferred from reducer");
    }

    #[test]
    fn typechecks_structural_record_dictionary_annotations() {
        let source = SourceFile::new(
            "test.kl",
            "val show_int = record { show: (x: Int) => \"Int(\" + x + \")\" }\ndef show_value(dict: record { show: ('a) => String }, x: 'a): String = dict.show(x)\nval rendered: String = show_value(show_int, 42)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("structural record annotations should typecheck");
    }

    #[test]
    fn typechecks_typeclass_constrained_polymorphic_functions() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ntypeclass Eq<'a> where {\n  eq: ('a, 'a) => Boolean\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int(\" + x + \")\"\n}\ninstance Eq<Int> where {\n  def eq(x: Int, y: Int): Boolean = x == y\n}\ndef display<'a>(x: 'a): String where Show<'a> = show(x)\ndef show_if_equal<'a>(x: 'a, y: 'a): String where (Show<'a>, Eq<'a>) = if(eq(x, y)) show(x) else show(y)\nval rendered: String = display(42)\nval also_rendered: String = show_if_equal(1, 2)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("constrained polymorphic functions should typecheck");
    }

    #[test]
    fn rejects_constrained_calls_without_matching_instance() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int(\" + x + \")\"\n}\ndef display<'a>(x: 'a): String where Show<'a> = show(x)\ndisplay(\"nope\")",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("missing typeclass instance should fail");
        assert!(error.message.contains("missing instance for Show<String>"));
    }

    #[test]
    fn typechecks_constrained_generic_instances() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int(\" + x + \")\"\n}\ninstance Show<List<'a>> where Show<'a> {\n  def show(xs: List<'a>): String = \"list\"\n}\ndef display<'a>(x: 'a): String where Show<'a> = show(x)\nval rendered: String = display([1, 2, 3])",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("constrained generic instances should typecheck");
    }

    #[test]
    fn typechecks_repeated_constrained_calls_at_multiple_types() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int(\" + x + \")\"\n}\ninstance Show<String> where {\n  def show(x: String): String = \"Str(\" + x + \")\"\n}\ndef display<'a>(x: 'a): String where Show<'a> = show(x)\nval a: String = display(42)\nval b: String = display(\"hello\")",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr)
            .expect("constrained function should instantiate freshly on each call");
    }

    #[test]
    fn propagates_instance_constraints_through_generic_code() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int(\" + x + \")\"\n}\ninstance Show<List<'a>> where Show<'a> {\n  def show(xs: List<'a>): String = \"list\"\n}\ndef show_list<'a>(xs: List<'a>): String where Show<'a> = show(xs)\nval rendered: String = show_list([1, 2, 3])",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr)
            .expect("constraint solver should satisfy Show<List<'a>> from Show<'a>");
    }

    #[test]
    fn typechecks_higher_kinded_constrained_functions() {
        let source = SourceFile::new(
            "test.kl",
            "typeclass Functor<'f: * => *> where {\n  map: (('a) => 'b, 'f<'a>) => 'f<'b>\n}\ninstance Functor<List> where {\n  def map(f: ('a) => 'b, xs: List<'a>): List<'b> = xs.map(f)\n}\ndef liftTwice<'f, 'a, 'b, 'c>(xs: 'f<'a>, f: ('a) => 'b, g: ('b) => 'c): 'f<'c> where Functor<'f> = map(g, map(f, xs))\nval rendered = liftTwice([1, 2, 3], (x) => x + 1, (y) => y * 2)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("higher-kinded constrained helper should typecheck");
    }

    #[test]
    fn typechecks_forward_proof_references_with_annotations() {
        let source = SourceFile::new(
            "test.kl",
            "theorem earlier(x: Int): { later(x) } = assert(true)\naxiom later(y: Int): { true }\nassert(earlier(1))",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("proofs should be hoisted and typechecked");
    }

    #[test]
    fn typechecks_matching_proof_term_bodies() {
        let source = SourceFile::new(
            "test.kl",
            "axiom base(): { true }\ntheorem mid(): { base } = base\nassert(mid)",
        );
        let expr = parse_source(&source).expect("program should parse");
        typecheck_program(&expr).expect("matching proof-term body should typecheck");
    }

    #[test]
    fn rejects_non_boolean_theorem_propositions() {
        let source = SourceFile::new("test.kl", "theorem bad(): { 1 } = assert(true)");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("non-boolean proposition should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_non_unit_theorem_bodies() {
        let source = SourceFile::new("test.kl", "theorem bad(): { true } = 1");
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("non-unit proof body should fail");
        assert!(error.message.contains("type mismatch"));
    }

    #[test]
    fn rejects_mismatched_proof_term_bodies() {
        let source = SourceFile::new(
            "test.kl",
            "axiom left(): { true }\naxiom right(): { false }\ntheorem bad(): { left } = right",
        );
        let expr = parse_source(&source).expect("program should parse");
        let error = typecheck_program(&expr).expect_err("mismatched proof body should fail");
        assert!(
            error
                .message
                .contains("proof body does not establish declared proposition")
        );
    }

    /// Regression test for issue #542: `enum_variant_schema` used to pick
    /// among enums sharing a variant name by iterating `enum_schemas`
    /// (a `HashMap`), whose order is re-randomised every process. That
    /// made a program with both the prelude's `Option` and a user enum
    /// declaring `None` typecheck or fail nondeterministically depending
    /// on which enum the hash-order iteration happened to reach first.
    /// This test bypasses the (already-deterministic, hash-order-blind)
    /// program-level entry points and exercises the private resolution
    /// method directly, so a regression here can't hide behind a lucky
    /// hash seed the way a single end-to-end run could.
    #[test]
    fn enum_variant_schema_prefers_the_more_recently_declared_enum() {
        let mut checker = TypeChecker::default();
        let option_variants = vec![
            ("Some".to_string(), vec![Type::Generic("a".to_string())]),
            ("None".to_string(), Vec::new()),
        ];
        checker.enum_schemas.insert(
            "Option".to_string(),
            EnumSchema {
                constraints: vec![],
                type_params: vec!["a".to_string()],
                variants: option_variants.clone(),
                declared_at: next_enum_declaration_order(),
            },
        );
        // A user `enum Opt` is always registered strictly after the
        // prelude's `Option` (the prelude is installed first; user
        // source is typechecked afterwards), so it must win.
        checker.enum_schemas.insert(
            "Opt".to_string(),
            EnumSchema {
                constraints: vec![],
                type_params: vec!["a".to_string()],
                variants: option_variants,
                declared_at: next_enum_declaration_order(),
            },
        );
        let (enum_name, _type_params, _fields) = checker
            .enum_variant_schema("None")
            .expect("`None` should resolve against one of the two registered enums");
        assert_eq!(
            enum_name, "Opt",
            "a later-declared user enum must shadow an earlier one (here, the prelude's Option) \
             for a shared bare constructor name"
        );

        // Insertion order into the `HashMap` must not matter — only
        // `declared_at` does. Re-run with a fresh checker where `Opt` is
        // inserted into the map before `Option`, but still declared
        // (via `next_enum_declaration_order`) after it.
        let mut checker = TypeChecker::default();
        let opt_variants = vec![
            ("Some".to_string(), vec![Type::Generic("a".to_string())]),
            ("None".to_string(), Vec::new()),
        ];
        let option_order = next_enum_declaration_order();
        let opt_order = next_enum_declaration_order();
        checker.enum_schemas.insert(
            "Opt".to_string(),
            EnumSchema {
                constraints: vec![],
                type_params: vec!["a".to_string()],
                variants: opt_variants.clone(),
                declared_at: opt_order,
            },
        );
        checker.enum_schemas.insert(
            "Option".to_string(),
            EnumSchema {
                constraints: vec![],
                type_params: vec!["a".to_string()],
                variants: opt_variants,
                declared_at: option_order,
            },
        );
        let (enum_name, _type_params, _fields) = checker
            .enum_variant_schema("None")
            .expect("`None` should resolve against one of the two registered enums");
        assert_eq!(
            enum_name, "Opt",
            "resolution must follow declaration recency, not HashMap insertion order"
        );
    }
}
