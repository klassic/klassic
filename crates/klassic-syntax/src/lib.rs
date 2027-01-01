use klassic_span::{Diagnostic, SourceFile, Span};

pub mod build_log;

pub trait ModuleStore: Sync {
    /// Public reference-flow contracts, available before loading checked bodies.
    fn resource_contracts(&self, _path: &str) -> Option<Vec<u8>> {
        None
    }

    /// A library supplies its own relocatable IR, even with caching disabled.
    fn publishing(&self) -> Option<&str> {
        None
    }
    fn module_ir(&self, _path: &str) -> Option<&[u8]> {
        None
    }
    fn checked_unit(&self, _path: &str) -> Option<&[u8]> {
        None
    }
    fn library_locations(&self, _path: &str) -> Option<&str> {
        None
    }
    fn library_helpers(&self) -> (bool, bool) {
        (false, false)
    }
    fn own_symbol(&self, _module: &str, _symbol: &str) {}
    /// Specializations of prelude and generated runtime definitions have
    /// no source module. Any publisher may supply their exact ABI variant.
    fn shared_symbol(&self, _symbol: &str) {}
    fn library_imports(&self) -> &[String] {
        &[]
    }
    /// Names to retain when building a library without an application entry.
    fn roots(&self) -> &[String] {
        &[]
    }
    /// Include exported methods and default argument functions after lowering
    /// has assigned them their backend symbol names.
    fn link_roots(&self) -> Vec<String> {
        self.roots().to_vec()
    }
    /// Notify reverse dependencies before visiting consumers. The result
    /// counts previous readers whose required contract changed.
    fn provide(&self, _kind: &str, _provider: &str, _stamp: &[u8]) -> usize {
        0
    }
    /// Record a direct dependency. True means the previous project's
    /// record was invalidated, never that another record is safe to use.
    fn depends(&self, _kind: &str, _provider: &str, _consumer: &str, _stamp: &[u8]) -> bool {
        false
    }
    /// A decoded entry was accepted after checking its ambient dependencies.
    /// Only accepted records may become part of a published library.
    fn reused(&self, _name: &str, _kind: &str, _key: &[u8], _bytes: &[u8]) {}
    fn write_named(&self, _name: &str, kind: &str, key: &[u8], bytes: &[u8]) {
        self.write(kind, key, bytes);
    }
    /// Only the definition in the published module. A client can have
    /// a different valid specialization under the same primary key.
    fn published_object(&self, _name: &str, _kind: &str, _key: &[u8]) -> Option<Vec<u8>> {
        None
    }
    fn read_named(&self, name: &str, kind: &str, key: &[u8]) -> Option<Vec<u8>> {
        self.published_object(name, kind, key)
            .or_else(|| self.read(kind, key))
    }
    fn read(&self, kind: &str, key: &[u8]) -> Option<Vec<u8>>;
    fn write(&self, kind: &str, key: &[u8], bytes: &[u8]);
}

mod few;
mod free_values;
pub use free_values::free_values;
mod resources;
pub use few::Few;
pub mod arguments;
pub mod format;
mod habits;
mod module_paths;
pub use module_paths::{ModulePaths, import_prefix, module_paths};
pub mod migrate;
pub mod names;
pub mod old_records;
mod visibility;

#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum IntLiteralKind {
    /// `42B`: `UInt8`.
    Byte,
    /// `42U`: `UInt32`.
    UInt32,
    /// No suffix: `Int32`, unless the context asks for another numeric type.
    Int,
    /// `42L`: `Int64`.
    Long,
    /// `42UL`: `UInt64`. The value's bits are kept in the literal's `i64`.
    UInt64,
}

impl IntLiteralKind {
    pub fn suffix(self) -> &'static str {
        match self {
            Self::Byte => "B",
            Self::UInt32 => "U",
            Self::Int => "",
            Self::Long => "L",
            Self::UInt64 => "UL",
        }
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum FloatLiteralKind {
    Float,
    Double,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct TypeAnnotation {
    pub text: String,
    pub span: Span,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct RecordField {
    pub name: String,
    pub annotation: Option<TypeAnnotation>,
    /// The type as written. Later passes make the widths of numbers in
    /// `annotation` equal; C structures need them.
    pub declared: String,
    /// Where the default value is written. The function that answers with it
    /// (`default_name`) has this span, and can have another name by the time
    /// it is looked for.
    pub default: Option<Span>,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct GenericParams(Box<GenericHeader>);

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct GenericHeader {
    pub names: Vec<String>,
    pub constraints: Vec<TypeClassConstraint>,
    pub associated_types: Vec<String>,
}

impl GenericParams {
    pub fn new(
        names: Vec<String>,
        constraints: Vec<TypeClassConstraint>,
        associated_types: Vec<String>,
    ) -> Self {
        Self(Box::new(GenericHeader {
            names,
            constraints,
            associated_types,
        }))
    }

    pub fn constraints(&self) -> &[TypeClassConstraint] {
        &self.0.constraints
    }
    pub fn constraints_mut(&mut self) -> &mut [TypeClassConstraint] {
        &mut self.0.constraints
    }
    pub fn associated_types(&self) -> &[String] {
        &self.0.associated_types
    }
}

impl std::ops::Deref for GenericParams {
    type Target = Vec<String>;
    fn deref(&self) -> &Self::Target {
        &self.0.names
    }
}

impl From<GenericParams> for Vec<String> {
    fn from(params: GenericParams) -> Self {
        params.0.names
    }
}

impl<'a> IntoIterator for &'a GenericParams {
    type Item = &'a String;
    type IntoIter = std::slice::Iter<'a, String>;
    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct TypeClassMethod {
    pub type_params: Vec<String>,
    pub constraints: Vec<TypeClassConstraint>,
    pub name: String,
    pub annotation: TypeAnnotation,
}

/// A derived operator retains its dot spelling and distinct implementation symbol.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct OperatorOrigin {
    pub method: String,
    pub implementation: String,
}

/// The type an instance is for, including the name used for dispatch.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub struct InstanceTarget {
    /// Only the standard prelude can supply an intrinsic implementation.
    pub primitive: bool,
    pub operator: Option<OperatorOrigin>,
    pub type_params: Vec<String>,
    pub associated_types: Vec<(String, TypeAnnotation)>,
    /// Lexical scope of a derived instance, whose generated code has
    /// separate source locations.
    pub derived_at: Option<Span>,
    pub name: String,
    pub annotation: TypeAnnotation,
}

impl std::ops::Deref for InstanceTarget {
    type Target = TypeAnnotation;

    fn deref(&self) -> &Self::Target {
        &self.annotation
    }
}

impl std::ops::DerefMut for InstanceTarget {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.annotation
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub struct EnumVariant {
    pub name: String,
    /// Variant parameters in `field: Type` form. The field name lets
    /// user code access the payload via record-style field access
    /// (`opt.v`) without writing an explicit pattern match.
    pub params: Vec<(String, TypeAnnotation)>,
    pub span: Span,
}

/// Patterns used in `match` arms.
///
/// Constructors are uppercase-headed identifiers (e.g. `Some`,
/// `None`) optionally followed by parenthesised sub-patterns.
/// Lowercase-headed identifiers bind the scrutinee to a fresh
/// variable in the arm body. `_` matches anything without binding.
/// Integer / string / bool literals match by value equality.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub enum Pattern {
    Constructor {
        name: String,
        args: Vec<Pattern>,
        span: Span,
    },
    /// `x = 0` or just `x` in the pattern of a record, `Point { x = 0; y }`.
    /// Once the fields of the record are known, its arguments are put in their
    /// order and no `Field` is left.
    Field {
        name: String,
        value: Box<Pattern>,
        span: Span,
    },
    Variable {
        name: String,
        span: Span,
    },
    Wildcard {
        span: Span,
    },
    LiteralInt {
        value: i64,
        span: Span,
    },
    LiteralString {
        value: String,
        span: Span,
    },
    LiteralBool {
        value: bool,
        span: Span,
    },
    /// `null`, which a map answers for a missing key.
    LiteralNull {
        span: Span,
    },
}

impl Pattern {
    pub fn span(&self) -> Span {
        match self {
            Pattern::Constructor { span, .. }
            | Pattern::Field { span, .. }
            | Pattern::Variable { span, .. }
            | Pattern::Wildcard { span }
            | Pattern::LiteralNull { span }
            | Pattern::LiteralInt { span, .. }
            | Pattern::LiteralString { span, .. }
            | Pattern::LiteralBool { span, .. } => *span,
        }
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub guard: Option<Expr>,
    pub body: Expr,
    pub span: Span,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct TypeClassConstraint {
    pub equalities: Vec<(String, TypeAnnotation)>,
    pub class_name: String,
    pub arguments: Vec<TypeAnnotation>,
    pub span: Span,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnaryOp {
    Plus,
    Minus,
    Not,
    /// Keep the operand if it is a value of the given numeric type, and fail
    /// with `integer overflow` otherwise. Never parsed: the type checker's
    /// numeric lowering inserts it (see `klassic_types::numeric`).
    Narrow(NarrowKind),
    /// The operand, which may be null by its declaration and is not here. The
    /// lowering inserts it for collections, which are kept in another way when
    /// they may be null.
    Present,
}

/// The value set a [`UnaryOp::Narrow`] checks for.
#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum NarrowKind {
    /// `min..=max`, over a 64-bit signed operand.
    Range { min: i64, max: i64 },
    /// Round a `Double` to the nearest `Float32` value, kept as a `Double`.
    /// This one never fails.
    Float32,
}

/// The arithmetic operators, for [`BinaryOp::Long`] / [`BinaryOp::ULong`].
#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum ArithOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
}

/// What a [`BinaryOp::Shift`] shifts, and which way. The count is an `Int` of
/// at least 0 and less than `bits`; another one stops the program.
#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub struct ShiftKind {
    pub left: bool,
    pub bits: u8,
    pub signed: bool,
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum BinaryOp {
    Add,
    Subtract,
    Multiply,
    Divide,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Equal,
    NotEqual,
    LogicalAnd,
    LogicalOr,
    /// `a ?? b`: `a`, or `b` if that is null. `klassic-rewrite` writes it out.
    OrElse,
    /// `a?.b.c`: null if `a` is, else the right side, in which the variable
    /// `present_name(place of a)` stands for `a`. `klassic-rewrite` writes it out.
    IfPresent,
    BitAnd,
    BitOr,
    BitXor,
    /// The remainder of a division that rounds toward zero, over integers.
    Remainder,
    /// `<<` over `Int`: bits shifted out are lost.
    ShiftLeft,
    /// `>>` over `Int`: copies of the sign come in from the left.
    ShiftRight,
    /// A shift of another integer type. Never parsed: inserted by
    /// `klassic_types::numeric`.
    Shift(ShiftKind),
    /// Checked arithmetic over 64-bit signed operands. The plain operators
    /// above are 32-bit (`Int32`) when their operands are integers. Never
    /// parsed: inserted by `klassic_types::numeric`.
    Long(ArithOp),
    /// Checked arithmetic over 64-bit unsigned operands.
    ULong(ArithOp),
}

impl BinaryOp {
    pub fn is_shift(self) -> bool {
        matches!(self, Self::ShiftLeft | Self::ShiftRight | Self::Shift(_))
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Copy, Debug, PartialEq, Eq)]
pub enum ExitKind {
    Break,
    Continue,
    Return,
}

impl ExitKind {
    pub fn keyword(self) -> &'static str {
        match self {
            Self::Break => "break",
            Self::Continue => "continue",
            Self::Return => "return",
        }
    }
}

/// What a `def` says besides its name and its body.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Eq)]
pub struct DefDetails {
    /// The method opts in to derivation of an operator instance.
    pub operator: bool,
    /// Private instance scope supplied by a specialization request.
    pub evidence_owner: Option<String>,
    pub type_params: Vec<String>,
    pub constraints: Vec<TypeClassConstraint>,
    pub params: Vec<String>,
    pub param_annotations: Vec<Option<TypeAnnotation>>,
    pub return_annotation: Option<TypeAnnotation>,
    /// `Some(message)` when the def carries `@deprecated("message")`
    /// (an empty message for a bare `@deprecated`).
    pub deprecated: Option<String>,
    /// Whether the def carries `@test`, so that `klassic test` runs it.
    pub test: bool,
}

/// Declaration of a checked module binding. Only module readers construct
/// these. The checker owns the encoding of the scheme. Name resolution and
/// argument arrangement have no access to the implementation.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub struct BindingHeader {
    pub scheme: Vec<u8>,
    pub shape: BindingShape,
    pub inputs: DeclarationInputs,
}

/// Information used by source mapping and implicit declaration generators
/// before a checked implementation is loaded.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq, Default)]
pub struct DeclarationInputs {
    pub functions: Vec<(Span, String)>,
    pub named_fields: std::collections::BTreeMap<String, std::collections::BTreeSet<String>>,
    pub references: std::collections::BTreeSet<String>,
    /// Lexical uses in the declaration-order graph. A field is never a
    /// reference to a top-level binding of the same spelling.
    pub reads: std::collections::BTreeSet<String>,
}

impl DeclarationInputs {
    pub fn collect_references(&mut self, expr: &Expr) {
        if let Expr::Identifier { name, .. } | Expr::FieldAccess { field: name, .. } = expr {
            self.references.insert(name.clone());
        }
        expr.for_each_child(&mut |e| self.collect_references(e));
    }
    pub fn collect(&mut self, expr: &Expr) {
        match expr {
            Expr::DefDecl { name, span, .. } if !is_default_name(name) => {
                self.functions.push((*span, name.clone()))
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                if let Expr::FieldAccess { field, .. } = callee.as_ref() {
                    for arg in arguments {
                        if let Expr::NamedArgument { name, .. } = arg {
                            self.named_fields
                                .entry(field.clone())
                                .or_default()
                                .insert(name.clone());
                        }
                    }
                }
            }
            _ => {}
        }
        expr.for_each_child(&mut |e| self.collect(e));
    }
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub enum BindingShape {
    Function(Box<DefDetails>, bool),
    Value(bool, Option<Box<TypeAnnotation>>),
}

#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub enum Expr {
    Int {
        value: i64,
        kind: IntLiteralKind,
        span: Span,
    },
    Double {
        value: f64,
        kind: FloatLiteralKind,
        span: Span,
    },
    Bool {
        value: bool,
        span: Span,
    },
    String {
        value: String,
        span: Span,
    },
    StringInterpolation {
        parts: Vec<StringPart>,
        span: Span,
    },
    Null {
        span: Span,
    },
    Unit {
        span: Span,
    },
    Identifier {
        name: String,
        span: Span,
    },
    ModuleHeader {
        name: Box<String>,
        /// The names that only the module sees, including generated helpers.
        private: Few<String>,
        /// Each use of the old `private` modifier, for migration diagnostics.
        private_at: Few<Span>,
        /// Unexported declarations, including unnamed extensions and instances.
        hidden: Few<Span>,
        /// For a module fragment without a header the name is empty and this
        /// is the first visibility modifier.
        span: Span,
    },
    Import {
        path: Box<String>,
        alias: Option<Box<String>>,
        members: Option<Box<Vec<String>>>,
        excludes: Few<String>,
        span: Span,
    },
    RecordDeclaration {
        name: String,
        type_params: GenericParams,
        fields: Few<RecordField>,
        span: Span,
    },
    RecordLiteral {
        fields: Vec<(String, Expr)>,
        span: Span,
    },
    TypeClassDeclaration {
        name: String,
        type_params: GenericParams,
        methods: Few<TypeClassMethod>,
        span: Span,
    },
    InstanceDeclaration {
        /// The enclosing module and its source range, if not exported.
        private_to: Option<Box<(String, Span)>>,
        class_name: Box<String>,
        for_type_annotation: Box<InstanceTarget>,
        constraints: Few<TypeClassConstraint>,
        methods: Few<Expr>,
        span: Span,
    },
    TheoremDeclaration {
        name: Box<String>,
        params: Few<String>,
        param_annotations: Few<Option<TypeAnnotation>>,
        proposition: Box<Expr>,
        body: Box<Expr>,
        trusted: bool,
        span: Span,
    },
    AxiomDeclaration {
        name: Box<String>,
        params: Few<String>,
        param_annotations: Few<Option<TypeAnnotation>>,
        proposition: Box<Expr>,
        span: Span,
    },
    /// `extension <type-params>? (this: <ReceiverType>) { <DefDecl>* }`
    ///
    /// Adds new methods to an existing type. Each `def` inside the
    /// block is dispatched through `value.method(args)` syntax with
    /// the value bound to `this_name` (always `"this"` today) in the
    /// def body. Type parameters declared on the extension header are
    /// in scope across every method, so `extension <a>(this: List<a>)`
    /// can refer to `a` in any contained `def`.
    ExtensionDeclaration {
        /// The enclosing module and its source range, if not exported.
        private_to: Option<Box<(String, Span)>>,
        type_params: Few<String>,
        this_name: Box<String>,
        receiver_type: Box<TypeAnnotation>,
        methods: Few<Expr>,
        span: Span,
    },
    /// `data Name<type-params>? = Variant1(types...) | Variant2 | ...`
    ///
    /// Algebraic data type declaration. Each variant becomes a
    /// constructor — calling `Variant(args)` yields a tagged value
    /// that pattern matches via `match`. Variants without arguments
    /// are nullary constants.
    /// `type State = Map<String, Int>`, another name for a type.
    TypeAlias {
        name: String,
        type_params: Few<String>,
        target: Box<TypeAnnotation>,
        span: Span,
    },
    EnumDeclaration {
        name: String,
        type_params: GenericParams,
        variants: Few<EnumVariant>,
        span: Span,
    },
    /// `match scrutinee { Variant1(x, y) => body1 | Variant2 => body2 | ... }`
    ///
    /// Dispatches on the variant tag of an ADT value. Pattern
    /// variables become bindings inside their arm body.
    Match {
        scrutinee: Box<Expr>,
        arms: Vec<MatchArm>,
        span: Span,
    },
    PegRuleBlock {
        span: Span,
    },
    VarDecl {
        mutable: bool,
        name: String,
        annotation: Option<Box<TypeAnnotation>>,
        value: Box<Expr>,
        span: Span,
    },
    DefDecl {
        name: String,
        details: Box<DefDetails>,
        body: Box<Expr>,
        span: Span,
    },
    Lambda {
        params: Few<String>,
        param_annotations: Few<Option<TypeAnnotation>>,
        body: Box<Expr>,
        span: Span,
    },
    Assign {
        name: String,
        value: Box<Expr>,
        span: Span,
    },
    Unary {
        op: UnaryOp,
        expr: Box<Expr>,
        span: Span,
    },
    Binary {
        lhs: Box<Expr>,
        op: BinaryOp,
        rhs: Box<Expr>,
        span: Span,
    },
    Call {
        type_args: Few<TypeAnnotation>,
        callee: Box<Expr>,
        arguments: Vec<Expr>,
        span: Span,
    },
    FieldAccess {
        target: Box<Expr>,
        field: String,
        span: Span,
    },
    Cleanup {
        body: Box<Expr>,
        cleanup: Box<Expr>,
        /// Only an implicit close must return Unit.
        using: bool,
        span: Span,
    },
    RecordConstructor {
        name: Box<String>,
        arguments: Vec<Expr>,
        span: Span,
    },
    /// `name = value` among the arguments of a call. None is left once the
    /// arguments are in the order of the parameters.
    NamedArgument {
        name: String,
        value: Box<Expr>,
        span: Span,
    },
    ListLiteral {
        elements: Vec<Expr>,
        span: Span,
    },
    MapLiteral {
        entries: Vec<(Expr, Expr)>,
        span: Span,
    },
    SetLiteral {
        elements: Vec<Expr>,
        span: Span,
    },
    If {
        condition: Box<Expr>,
        then_branch: Box<Expr>,
        else_branch: Option<Box<Expr>>,
        span: Span,
    },
    /// Where a `Exit` of this kind inside `body` goes to: its end. The parser
    /// puts one around a function's body for `return`, around a loop for
    /// `break` and around a loop's body for `continue`, each only if used.
    ExitTarget {
        kind: ExitKind,
        body: Box<Expr>,
        span: Span,
    },
    /// Leave the innermost `ExitTarget` of this kind, which then has this
    /// value; for a loop it is unit.
    Exit {
        kind: ExitKind,
        value: Box<Expr>,
        span: Span,
    },
    While {
        condition: Box<Expr>,
        body: Box<Expr>,
        span: Span,
    },
    Foreach {
        binding: String,
        iterable: Box<Expr>,
        body: Box<Expr>,
        span: Span,
    },
    Block {
        expressions: Vec<Expr>,
        span: Span,
    },
    CompiledBinding {
        name: String,
        header: Box<BindingHeader>,
        span: Span,
    },
}

/// An expression fits into one cache line. Every pass walks over all of them,
/// so what is rare or large stands behind a `Box` or in a `Few`.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(size_of::<Expr>() == 64);

/// The match of `for_each_child` and `for_each_child_mut`, which differ only in
/// what they lend.
macro_rules! each_child {
    ($expr:expr, $f:ident, $iter:ident $(, $mutable:tt)?) => {
        match $expr {
            Expr::Int { .. }
            | Expr::Double { .. }
            | Expr::Bool { .. }
            | Expr::String { .. }
            | Expr::Null { .. }
            | Expr::Unit { .. }
            | Expr::Identifier { .. }
            | Expr::CompiledBinding { .. }
            | Expr::ModuleHeader { .. }
            | Expr::Import { .. }
            | Expr::RecordDeclaration { .. }
            | Expr::TypeClassDeclaration { .. }
            | Expr::EnumDeclaration { .. }
            | Expr::TypeAlias { .. }
            | Expr::PegRuleBlock { .. } => {}
            Expr::StringInterpolation { parts, .. } => {
                for part in parts {
                    if let StringPart::Interpolation(hole) = part {
                        $f(hole);
                    }
                }
            }
            Expr::RecordLiteral { fields, .. } => {
                for (_, value) in fields {
                    $f(value);
                }
            }
            Expr::InstanceDeclaration { methods, .. }
            | Expr::ExtensionDeclaration { methods, .. } => methods.$iter().for_each($f),
            Expr::TheoremDeclaration {
                proposition, body, ..
            } => {
                $f(proposition);
                $f(body);
            }
            Expr::AxiomDeclaration { proposition, .. } => $f(proposition),
            Expr::Match {
                scrutinee, arms, ..
            } => {
                $f(scrutinee);
                for arm in arms {
                    if let Some(guard) = &$($mutable)? arm.guard {
                        $f(guard);
                    }
                    $f(&$($mutable)? arm.body);
                }
            }
            Expr::VarDecl { value, .. }
            | Expr::Assign { value, .. }
            | Expr::NamedArgument { value, .. } => $f(value),
            Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } => $f(body),
            Expr::Unary { expr, .. } => $f(expr),
            Expr::Binary { lhs, rhs, .. } => {
                $f(lhs);
                $f(rhs);
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                $f(callee);
                arguments.$iter().for_each($f);
            }
            Expr::FieldAccess { target, .. } => $f(target),
            Expr::ExitTarget { body: value, .. } | Expr::Exit { value, .. } => $f(value),
            Expr::Cleanup { body, cleanup, .. } => {
                $f(body);
                $f(cleanup);
            }
            Expr::RecordConstructor { arguments, .. } => arguments.$iter().for_each($f),
            Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => {
                elements.$iter().for_each($f);
            }
            Expr::MapLiteral { entries, .. } => {
                for (key, value) in entries {
                    $f(key);
                    $f(value);
                }
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                $f(condition);
                $f(then_branch);
                if let Some(branch) = else_branch {
                    $f(branch);
                }
            }
            Expr::While {
                condition, body, ..
            } => {
                $f(condition);
                $f(body);
            }
            Expr::Foreach { iterable, body, .. } => {
                $f(iterable);
                $f(body);
            }
            Expr::Block { expressions, .. } => expressions.$iter().for_each($f),
        }
    };
}

/// The match of `for_each_annotation` and `for_each_annotation_mut`.
macro_rules! each_annotation {
    ($expr:expr, $f:ident, $iter:ident $(, $mutable:tt)?) => {
        match $expr {
            Expr::RecordDeclaration { type_params, fields, .. } => {
                for c in type_params.0.constraints.$iter() { c.arguments.$iter().for_each(&mut *$f); for (_,ty) in c.equalities.$iter() { $f(ty); } }
                for field in fields {
                    field.annotation.$iter().for_each(&mut *$f);
                }
            }
            Expr::TypeClassDeclaration { methods, type_params, .. } => {
                for c in type_params.0.constraints.$iter() { c.arguments.$iter().for_each(&mut *$f); for (_,ty) in c.equalities.$iter() { $f(ty); } }
                for method in methods {
                    for c in &$($mutable)? method.constraints { c.arguments.$iter().for_each(&mut *$f); for (_,ty) in c.equalities.$iter() { $f(ty); } }
                    $f(&$($mutable)? method.annotation);
                }
            }
            Expr::InstanceDeclaration {
                for_type_annotation,
                constraints: required,
                ..
            } => {
                $f(for_type_annotation);
                for (_, ty) in &$($mutable)? for_type_annotation.associated_types { $f(ty); }
                for constraint in required {
                    constraint.arguments.$iter().for_each(&mut *$f); for (_,ty) in constraint.equalities.$iter() { $f(ty); }
                }
            }
            Expr::ExtensionDeclaration { receiver_type, .. } => $f(receiver_type),
            Expr::TypeAlias { target, .. } => $f(target),
            Expr::EnumDeclaration { variants, type_params, .. } => {
                for c in type_params.0.constraints.$iter() { c.arguments.$iter().for_each(&mut *$f); for (_,ty) in c.equalities.$iter() { $f(ty); } }
                for variant in variants {
                    for (_, annotation) in &$($mutable)? variant.params {
                        $f(annotation);
                    }
                }
            }
            // Iterating by reference keeps an absent list absent. DerefMut
            // would allocate an empty vector and change the serialized cache key.
            Expr::Call { type_args, .. } => {
                for argument in type_args { $f(argument); }
            }
            Expr::VarDecl { annotation, .. } => annotation.$iter().for_each(|annotation| $f(annotation)),
            Expr::DefDecl { details, .. } => {
                let DefDetails {
                    constraints: required,
                    param_annotations,
                    return_annotation,
                    ..
                } = &$($mutable)? **details;
                param_annotations.$iter().flatten().for_each(&mut *$f);
                return_annotation.$iter().for_each(&mut *$f);
                for constraint in required {
                    constraint.arguments.$iter().for_each(&mut *$f); for (_,ty) in constraint.equalities.$iter() { $f(ty); }
                }
            }
            Expr::TheoremDeclaration {
                param_annotations, ..
            }
            | Expr::AxiomDeclaration {
                param_annotations, ..
            }
            | Expr::Lambda {
                param_annotations, ..
            } => param_annotations.$iter().flatten().for_each(&mut *$f),
            _ => {}
        }
    };
}

impl Expr {
    /// A source or imported function declaration, independent of its body.
    pub fn function_header(&self) -> Option<(&String, &DefDetails)> {
        match self {
            Expr::DefDecl { name, details, .. } => Some((name, details)),
            Expr::CompiledBinding { name, header, .. } => match &header.shape {
                BindingShape::Function(details, _) => Some((name, details)),
                _ => None,
            },
            _ => None,
        }
    }

    pub fn type_params(&self) -> &[String] {
        match self {
            Self::InstanceDeclaration {
                for_type_annotation,
                ..
            } => &for_type_annotation.type_params,
            Self::DefDecl { details, .. } => &details.type_params,
            Self::RecordDeclaration { type_params, .. }
            | Self::EnumDeclaration { type_params, .. }
            | Self::TypeClassDeclaration { type_params, .. } => type_params,
            Self::TypeAlias { type_params, .. }
            | Self::ExtensionDeclaration { type_params, .. } => type_params,
            _ => &[],
        }
    }

    /// The names of the parameters of a `def` or a lambda.
    pub fn parameters(&self) -> &[String] {
        match self {
            Self::DefDecl { details, .. } => &details.params,
            Self::Lambda { params, .. } => params,
            _ => &[],
        }
    }

    pub fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Expr)) {
        each_child!(self, f, iter)
    }

    /// The same, for a function that changes them.
    pub fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Expr)) {
        each_child!(self, f, iter_mut, mut)
    }

    /// Call `f` on each type annotation written directly on this expression
    /// (not on its children).
    pub fn for_each_annotation(&self, f: &mut dyn FnMut(&TypeAnnotation)) {
        each_annotation!(self, f, iter)
    }

    /// The same, for a function that changes them.
    pub fn for_each_annotation_mut(&mut self, f: &mut dyn FnMut(&mut TypeAnnotation)) {
        each_annotation!(self, f, iter_mut, mut)
    }
}

/// The text of an annotation with other names for the types in it. A name with
/// a `:` behind it is the field of a structural record, one behind a `'` a
/// variable.
pub fn map_annotation_names(text: &str, mut renamed: impl FnMut(&str) -> Option<String>) -> String {
    let is_part = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let mut result = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(start) = rest.find(is_part) {
        let (before, from) = rest.split_at(start);
        let end = from.find(|c| !is_part(c)).unwrap_or(from.len());
        let (word, after) = from.split_at(end);
        result.push_str(before);
        let is_type = !before.ends_with('.')
            && !before.ends_with('\'')
            && !after.trim_start().starts_with(':');
        match is_type.then(|| renamed(word)).flatten() {
            Some(renamed) => result.push_str(&renamed),
            None => result.push_str(word),
        }
        rest = after;
    }
    result.push_str(rest);
    result
}

/// Stands between a name and the module it is from, in a program where several
/// modules declare that name.
const MODULE_ENDING: &str = "__in_";

/// The name of what the module `path` declares as `name`, apart from what other
/// modules declare by that name.
pub fn separate_name(path: &str, name: &str) -> String {
    format!("{name}{MODULE_ENDING}{}", module_ending(path))
}

/// A name for the variable `name` that no other one has, when `copy` differs.
pub fn another_name(name: &str, copy: usize) -> String {
    format!("{name}{MODULE_ENDING}{copy}")
}

/// The path of a module as a part of names: another one for each path, and
/// never with `__` in front of a letter.
pub fn module_ending(path: &str) -> String {
    path.replace('_', "_1").replace('.', "_")
}

/// A name as the program writes it.
pub fn written_name(name: &str) -> &str {
    name.split_once(MODULE_ENDING)
        .map_or(name, |(written, _)| written)
}

/// A text with each name in it as the program writes it.
pub fn with_written_names(text: &str) -> String {
    // Most names have nothing to change, and one character is found fastest.
    if !text.contains('_') {
        return text.to_owned();
    }
    let mut result = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(MODULE_ENDING) {
        result.push_str(&rest[..at]);
        let ending = &rest[at..];
        let end = ending
            .find(|c: char| !c.is_ascii_alphanumeric() && c != '_')
            .unwrap_or(ending.len());
        rest = &ending[end..];
    }
    result.push_str(rest);
    without_module_prefixes(&result)
}

/// What stands in front of the functions and variables of modules, before the
/// path of the module, `__` and the name.
pub const MODULE_PREFIX: &str = "__mod_";

fn without_module_prefixes(text: &str) -> String {
    let mut result = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(at) = rest.find(MODULE_PREFIX) {
        result.push_str(&rest[..at]);
        let path = &rest[at + MODULE_PREFIX.len()..];
        // In a path, a digit follows (`module_ending`).
        let name = path.match_indices("__").map(|(at, _)| &path[at + 2..]);
        rest = name
            .into_iter()
            .find(|name| !name.starts_with(|c: char| c.is_ascii_digit()))
            .unwrap_or(path);
    }
    result.push_str(rest);
    result
}

#[cfg(test)]
mod name_tests {
    use super::{MODULE_PREFIX, module_ending, separate_name, with_written_names, written_name};

    #[test]
    fn names_are_shown_as_written() {
        for path in ["a", "a.b", "a_b", "a._b", "a_.b"] {
            for name in ["f", "_f", "f_g"] {
                let function = format!("{MODULE_PREFIX}{}__{name}", module_ending(path));
                let separate = separate_name(path, name);
                assert_eq!(written_name(&separate), name);
                assert_eq!(
                    with_written_names(&format!("`{function}`, {separate}<Int> and x")),
                    format!("`{name}`, {name}<Int> and x")
                );
            }
        }
    }
}

/// One piece of an interpolated string: either literal text or an
/// expression hole (`#{ ... }`) parsed with the full grammar.
#[derive(serde::Serialize, serde::Deserialize, Clone, Debug, PartialEq)]
pub enum StringPart {
    Literal(String),
    Interpolation(Box<Expr>),
}

impl Expr {
    pub fn span(&self) -> Span {
        match self {
            Self::Int { span, .. }
            | Self::Double { span, .. }
            | Self::Bool { span, .. }
            | Self::String { span, .. }
            | Self::StringInterpolation { span, .. }
            | Self::Null { span }
            | Self::Unit { span }
            | Self::Identifier { span, .. }
            | Self::CompiledBinding { span, .. }
            | Self::ModuleHeader { span, .. }
            | Self::Import { span, .. }
            | Self::RecordDeclaration { span, .. }
            | Self::RecordLiteral { span, .. }
            | Self::TypeClassDeclaration { span, .. }
            | Self::InstanceDeclaration { span, .. }
            | Self::TheoremDeclaration { span, .. }
            | Self::AxiomDeclaration { span, .. }
            | Self::ExtensionDeclaration { span, .. }
            | Self::EnumDeclaration { span, .. }
            | Self::TypeAlias { span, .. }
            | Self::Match { span, .. }
            | Self::PegRuleBlock { span }
            | Self::VarDecl { span, .. }
            | Self::DefDecl { span, .. }
            | Self::Lambda { span, .. }
            | Self::Assign { span, .. }
            | Self::Unary { span, .. }
            | Self::Binary { span, .. }
            | Self::Call { span, .. }
            | Self::FieldAccess { span, .. }
            | Self::Cleanup { span, .. }
            | Self::ExitTarget { span, .. }
            | Self::Exit { span, .. }
            | Self::RecordConstructor { span, .. }
            | Self::NamedArgument { span, .. }
            | Self::ListLiteral { span, .. }
            | Self::MapLiteral { span, .. }
            | Self::SetLiteral { span, .. }
            | Self::If { span, .. }
            | Self::While { span, .. }
            | Self::Foreach { span, .. }
            | Self::Block { span, .. } => *span,
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
struct Token {
    kind: TokenKind,
    span: Span,
}

#[derive(Clone, Debug, PartialEq)]
enum TokenKind {
    Int(i64, IntLiteralKind),
    /// A decimal integer literal whose digits do not fit an `i64`. The lexer
    /// keeps the magnitude instead of failing so the parser can fold a
    /// preceding unary minus into it: `-9223372036854775808` is the one value
    /// that is only reachable that way. Anywhere else this token is an error.
    IntOutOfRange(u128, IntLiteralKind),
    Double(f64, FloatLiteralKind),
    String(String),
    // Interpolated string template pieces. A string with `#{...}` holes
    // lexes as `StringStart(text)` ‹hole tokens› (`StringMid(text)` ‹hole›)*
    // `StringEnd(text)`; the hole tokens are ordinary expression tokens.
    StringStart(String),
    StringMid(String),
    StringEnd(String),
    Identifier(String),
    True,
    False,
    Null,
    Val,
    Mutable,
    Def,
    Module,
    Import,
    As,
    Record,
    TypeClass,
    Instance,
    Theorem,
    Trust,
    Axiom,
    Extension,
    Enum,
    Match,
    Rule,
    Where,
    Cleanup,
    If,
    Else,
    Foreach,
    In,
    Then,
    While,
    Break,
    Continue,
    Return,
    Newline,
    Semicolon,
    Comma,
    Colon,
    Dot,
    Plus,
    Minus,
    Star,
    Slash,
    Bang,
    Caret,
    Ampersand,
    Pipe,
    Hash,
    /// Behind a type whose values may be `null`.
    Question,
    At,
    Percent,
    PercentEqual,
    PlusEqual,
    MinusEqual,
    StarEqual,
    SlashEqual,
    Assign,
    EqualEqual,
    BangEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    AndAnd,
    OrOr,
    FatArrow,
    LParen,
    RParen,
    LBracket,
    RBracket,
    LBrace,
    RBrace,
    Eof,
}

/// The magnitude of `i64::MIN`. It is the only out-of-range magnitude a unary
/// minus can turn into a value, which is why the range check waits for the
/// sign rather than happening in the lexer.
const I64_MIN_MAGNITUDE: u128 = 1u128 << 63;

fn out_of_range_message(magnitude: Option<u128>) -> &'static str {
    match magnitude {
        Some(magnitude) if magnitude <= u128::from(u64::MAX) => {
            "integer literal is out of range; a `UInt64` literal takes the suffix `UL`"
        }
        _ => "integer literal is out of range",
    }
}

fn negate_out_of_range_literal(magnitude: u128, span: Span) -> Result<i64, Diagnostic> {
    if magnitude == I64_MIN_MAGNITUDE {
        Ok(i64::MIN)
    } else {
        Err(Diagnostic::parse(span, "integer literal is out of range"))
    }
}

pub fn parse_source(source: &SourceFile) -> Result<Expr, Diagnostic> {
    let tokens = Lexer::new(source).lex()?;
    parse_tokens(tokens, source, 0)
}

/// Parse the tokens of `source`, which begins at `base`.
fn parse_tokens(tokens: Vec<Token>, source: &SourceFile, base: usize) -> Result<Expr, Diagnostic> {
    let mut parser = Parser::new(tokens, base);
    parser
        .parse_program()
        .map_err(|error| habits::explain(error, &parser.tokens, source.text(), base))
}

/// Parse `source` as if it began `base` bytes into a longer text: every span,
/// including that of an error, is moved by `base`.
pub fn parse_source_at(source: &SourceFile, base: usize) -> Result<Expr, Diagnostic> {
    let moved = |span: Span| Span::new(span.start + base, span.end + base);
    let mut tokens = Lexer::new(source).lex().map_err(|mut diagnostic| {
        diagnostic.span = diagnostic.span.map(moved);
        diagnostic
    })?;
    for token in &mut tokens {
        token.span = moved(token.span);
    }
    parse_tokens(tokens, source, base)
}

pub fn parse_inline_expression(name: &str, text: &str) -> Result<Expr, Diagnostic> {
    let source = SourceFile::new(name, text);
    parse_source(&source)
}

/// Whether a file that failed to parse contains an `@test` attribute.
/// Read tokens so that whitespace and comments between them are allowed,
/// and examples in strings and comments do not turn a file into a test.
pub fn has_test_attribute(source: &SourceFile) -> bool {
    let mut lexer = Lexer::new(source);
    lexer.skip_escape_validation = true;
    let mut after_at = false;
    while lexer.position < lexer.input.len() {
        let before = lexer.position;
        match lexer.next_token() {
            Ok(token) => match token.kind {
                TokenKind::Identifier(name) if after_at && name == "test" => return true,
                kind => after_at = matches!(kind, TokenKind::At),
            },
            Err(error) if error.is_incomplete() => {
                // An unclosed literal or comment can swallow a test all
                // the way to EOF. Recover at the next attribute inside it,
                // without revisiting any completed comments or strings.
                let start = error.span.map_or(before, |span| span.start);
                let Some(at) = lexer.input[start..].find('@') else {
                    return false;
                };
                lexer.position = start + at + 1;
                after_at = true;
            }
            Err(_) => {
                // A lexical error can precede a test. Skip an offending
                // character if the lexer did not already consume it.
                if lexer.position == before {
                    lexer.bump_char();
                }
                after_at = false;
            }
        }
    }
    false
}

/// The old `BY` suffixes in the user's source. The lexer distinguishes
/// literals in patterns and interpolations from text in strings and comments.
pub fn deprecated_byte_suffixes(source: &SourceFile) -> Vec<Span> {
    let text = source.text();
    if !text.contains("BY") {
        return Vec::new();
    }
    Lexer::new(source)
        .lex()
        .unwrap_or_default()
        .into_iter()
        .filter(|token| {
            matches!(token.kind, TokenKind::Int(_, IntLiteralKind::Byte))
                && text[token.span.start..token.span.end].ends_with("BY")
        })
        .map(|token| Span::new(token.span.end - 2, token.span.end))
        .collect()
}

/// How a string segment ended while scanning literal content.
enum SegmentEnd {
    /// The closing `"` of the string literal.
    Quote,
    /// A `#{` opening an interpolation hole.
    Interpolation,
}

struct Lexer<'a> {
    input: &'a str,
    position: usize,
    /// When looking for attributes after a syntax error, stay inside
    /// strings even if they contain a malformed escape.
    skip_escape_validation: bool,
    /// Brace nesting depth for each currently-open `#{ ... }` hole. While
    /// this is non-empty the lexer is inside an interpolation: `{`/`}`
    /// adjust the top depth, and a `}` at depth 0 closes the hole and
    /// resumes lexing the enclosing string literal.
    interp_braces: Vec<usize>,
    /// Whether the string literal around each of these holes is one in three
    /// quotes.
    interp_raw: Vec<bool>,
}

impl<'a> Lexer<'a> {
    fn new(source: &'a SourceFile) -> Self {
        Self::from_text(source.text())
    }

    fn from_text(input: &'a str) -> Self {
        Self {
            input,
            position: 0,
            skip_escape_validation: false,
            interp_braces: Vec::new(),
            interp_raw: Vec::new(),
        }
    }

    fn lex(self) -> Result<Vec<Token>, Diagnostic> {
        // Room for most texts, so that it is not moved again and again. What is
        // not used costs nothing.
        let mut tokens: Vec<Token> = Vec::with_capacity(self.input.len() / 2);
        self.lex_into(&mut tokens)?;
        Ok(tokens)
    }

    fn lex_into(mut self, tokens: &mut Vec<Token>) -> Result<(), Diagnostic> {
        loop {
            let mut token = self.next_token()?;
            // Behind a `.` or a `def` a keyword is a name like any other:
            // `xs.foreach(f)`, `parser.then(g)`.
            let names = tokens
                .last()
                .is_some_and(|before| matches!(before.kind, TokenKind::Dot | TokenKind::Def));
            let word = &self.input[token.span.start..token.span.end];
            if names
                && word.starts_with(Self::is_identifier_start)
                && !matches!(
                    token.kind,
                    TokenKind::True | TokenKind::False | TokenKind::Null
                )
            {
                token.kind = TokenKind::Identifier(word.to_string());
            }
            let done = matches!(token.kind, TokenKind::Eof);
            tokens.push(token);
            if done {
                break;
            }
        }
        Ok(())
    }

    fn next_token(&mut self) -> Result<Token, Diagnostic> {
        self.skip_trivia()?;
        let start = self.position;
        let token = match self.peek_char() {
            None => TokenKind::Eof,
            Some('\n') => {
                self.bump_char();
                TokenKind::Newline
            }
            Some(';') => {
                self.bump_char();
                TokenKind::Semicolon
            }
            Some(',') => {
                self.bump_char();
                TokenKind::Comma
            }
            Some(':') => {
                self.bump_char();
                TokenKind::Colon
            }
            Some('.') => {
                self.bump_char();
                TokenKind::Dot
            }
            Some('(') => {
                self.bump_char();
                TokenKind::LParen
            }
            Some(')') => {
                self.bump_char();
                TokenKind::RParen
            }
            Some('[') => {
                self.bump_char();
                TokenKind::LBracket
            }
            Some(']') => {
                self.bump_char();
                TokenKind::RBracket
            }
            Some('{') => {
                self.bump_char();
                if let Some(depth) = self.interp_braces.last_mut() {
                    *depth += 1;
                }
                TokenKind::LBrace
            }
            Some('}') => {
                if self.interp_braces.last() == Some(&0) {
                    // Closes the innermost interpolation hole; resume the
                    // enclosing string literal where the hole opened.
                    self.bump_char();
                    self.interp_braces.pop();
                    let raw = self.interp_raw.pop().unwrap_or(false);
                    return self.lex_string_resume(start, raw);
                }
                self.bump_char();
                if let Some(depth) = self.interp_braces.last_mut() {
                    *depth -= 1;
                }
                TokenKind::RBrace
            }
            Some('+') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::PlusEqual
                } else {
                    TokenKind::Plus
                }
            }
            Some('-') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::MinusEqual
                } else {
                    TokenKind::Minus
                }
            }
            Some('*') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::StarEqual
                } else {
                    TokenKind::Star
                }
            }
            Some('/') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::SlashEqual
                } else {
                    TokenKind::Slash
                }
            }
            Some('!') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::BangEqual
                } else {
                    TokenKind::Bang
                }
            }
            Some('=') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::EqualEqual
                } else if self.consume_if('>') {
                    TokenKind::FatArrow
                } else {
                    TokenKind::Assign
                }
            }
            Some('<') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::LessEqual
                } else {
                    TokenKind::Less
                }
            }
            Some('>') => {
                self.bump_char();
                if self.consume_if('=') {
                    TokenKind::GreaterEqual
                } else {
                    TokenKind::Greater
                }
            }
            Some('&') => {
                self.bump_char();
                if self.consume_if('&') {
                    TokenKind::AndAnd
                } else {
                    TokenKind::Ampersand
                }
            }
            Some('|') => {
                self.bump_char();
                if self.consume_if('|') {
                    TokenKind::OrOr
                } else {
                    TokenKind::Pipe
                }
            }
            Some('#') => {
                self.bump_char();
                TokenKind::Hash
            }
            Some('@') => {
                self.bump_char();
                TokenKind::At
            }
            Some('?') => {
                self.bump_char();
                TokenKind::Question
            }
            Some('%') => {
                self.bump_char();
                if self.peek_char() == Some('=') {
                    self.bump_char();
                    TokenKind::PercentEqual
                } else {
                    TokenKind::Percent
                }
            }
            Some('^') => {
                self.bump_char();
                TokenKind::Caret
            }
            Some('"') => return self.lex_string_open(),
            Some(ch) if ch.is_ascii_digit() => {
                let number = self.lex_number()?;
                // A byte's width is fixed even in a pattern, where the parser
                // otherwise keeps only the value of the integer.
                match number.kind {
                    TokenKind::Int(value, IntLiteralKind::Byte) if value > i64::from(u8::MAX) => {
                        return Err(Diagnostic::parse(
                            number.span,
                            format!("integer literal {value} is out of range for Byte"),
                        ));
                    }
                    TokenKind::IntOutOfRange(_, IntLiteralKind::Byte) => {
                        return Err(Diagnostic::parse(
                            number.span,
                            "integer literal is out of range for Byte",
                        ));
                    }
                    _ => return Ok(number),
                }
            }
            Some(ch) if Self::is_identifier_start(ch) => return self.lex_identifier(),
            Some(ch) => {
                return Err(Diagnostic::parse(
                    Span::new(start, start + ch.len_utf8()),
                    format!("unexpected character `{ch}`"),
                ));
            }
        };
        Ok(Token {
            kind: token,
            span: Span::new(start, self.position),
        })
    }

    /// A digit, or a `_` digit separator that sits between two digits
    /// (`1_000`). A trailing `_` is left for the next token, so `1_` still
    /// lexes the integer `1`.
    fn peek_is_digit_or_separator(&self) -> bool {
        match self.peek_char() {
            Some(ch) if ch.is_ascii_digit() => true,
            Some('_') => matches!(self.peek_nth_char(1), Some(ch) if ch.is_ascii_digit()),
            _ => false,
        }
    }

    fn lex_number(&mut self) -> Result<Token, Diagnostic> {
        let start = self.position;
        // `0x..` and `0b..`, with `_` separators and an optional suffix for
        // the width.
        let radix = match (self.peek_char(), self.peek_nth_char(1)) {
            (Some('0'), Some('x' | 'X')) => 16,
            (Some('0'), Some('b')) => 2,
            _ => 10,
        };
        let is_digit = |ch: Option<char>| ch.is_some_and(|ch| ch.is_digit(radix));
        if radix != 10 && is_digit(self.peek_nth_char(2)) {
            self.bump_char();
            self.bump_char();
            let digits_start = self.position;
            while is_digit(self.peek_char())
                || (self.peek_char() == Some('_') && is_digit(self.peek_nth_char(1)))
            {
                self.bump_char();
            }
            let digits_end = self.position;
            let kind = self.lex_int_suffix(start)?;
            let text = self.input[digits_start..digits_end].replace('_', "");
            let value = if kind == IntLiteralKind::UInt64 {
                u64::from_str_radix(&text, radix).map(|value| value as i64)
            } else {
                i64::from_str_radix(&text, radix)
            }
            .map_err(|_| {
                Diagnostic::parse(
                    Span::new(start, digits_end),
                    out_of_range_message(u128::from_str_radix(&text, radix).ok()),
                )
            })?;
            return Ok(Token {
                kind: TokenKind::Int(value, kind),
                span: Span::new(start, self.position),
            });
        }
        while self.peek_is_digit_or_separator() {
            self.bump_char();
        }

        let has_fraction = if self.peek_char() == Some('.')
            && matches!(self.peek_nth_char(1), Some(ch) if ch.is_ascii_digit())
        {
            self.bump_char();
            while self.peek_is_digit_or_separator() {
                self.bump_char();
            }
            true
        } else {
            false
        };

        // Scientific notation `e` / `E` with an optional sign, e.g. `1e9`,
        // `1.5e-3`. Its presence makes the literal a floating-point value
        // even without a fractional part.
        let has_exponent = if matches!(self.peek_char(), Some('e' | 'E'))
            && (matches!(self.peek_nth_char(1), Some(ch) if ch.is_ascii_digit())
                || (matches!(self.peek_nth_char(1), Some('+' | '-'))
                    && matches!(self.peek_nth_char(2), Some(ch) if ch.is_ascii_digit())))
        {
            self.bump_char();
            if matches!(self.peek_char(), Some('+' | '-')) {
                self.bump_char();
            }
            while matches!(self.peek_char(), Some(ch) if ch.is_ascii_digit()) {
                self.bump_char();
            }
            true
        } else {
            false
        };

        let is_double = has_fraction || has_exponent;

        if is_double {
            let (text_end, kind) = if matches!(self.peek_char(), Some('F')) {
                let end = self.position;
                self.bump_char();
                (end, FloatLiteralKind::Float)
            } else {
                (self.position, FloatLiteralKind::Double)
            };
            let text = self.input[start..text_end].replace('_', "");
            // A `Float` literal is rounded once, straight to 32 bits.
            let value = match kind {
                FloatLiteralKind::Float => text.parse::<f32>().map(f64::from),
                FloatLiteralKind::Double => text.parse::<f64>(),
            }
            .map_err(|_| {
                Diagnostic::parse(Span::new(start, text_end), "invalid floating point literal")
            })?;
            return Ok(Token {
                kind: TokenKind::Double(value, kind),
                span: Span::new(start, self.position),
            });
        }

        let text_end = self.position;
        let kind = self.lex_int_suffix(start)?;

        let text = self.input[start..text_end].replace('_', "");
        // Out of range is not decided here: `-9223372036854775808` reaches the
        // lexer as digits whose magnitude is one past `i64::MAX`, and only the
        // parser knows whether a unary minus is about to absorb it. Digits too
        // large even for the magnitude saturate, which keeps them out of range
        // under every sign.
        let kind_token = match text.parse::<i64>() {
            Ok(value) => TokenKind::Int(value, kind),
            Err(_)
                if kind == IntLiteralKind::UInt64
                    && let Ok(value) = text.parse::<u64>() =>
            {
                TokenKind::Int(value as i64, kind)
            }
            Err(_) => TokenKind::IntOutOfRange(text.parse::<u128>().unwrap_or(u128::MAX), kind),
        };

        Ok(Token {
            kind: kind_token,
            span: Span::new(start, self.position),
        })
    }

    /// The type suffix of the integer literal that began at `start`.
    fn lex_int_suffix(&mut self, start: usize) -> Result<IntLiteralKind, Diagnostic> {
        let rest = &self.input[self.position..];
        if rest.starts_with('S') {
            return Err(Diagnostic::parse(
                Span::new(start, self.position + 1),
                "the `S` literal suffix was removed with the `Short` type; \
                 annotate the binding as `Int16` or write `int16(...)`",
            ));
        }
        // Hexadecimal digits have already consumed any trailing `B`.
        if rest.starts_with("BY") {
            self.position += 2;
            return Ok(IntLiteralKind::Byte);
        }
        let kind = if rest.starts_with('B') {
            IntLiteralKind::Byte
        } else if rest.starts_with("UL") {
            IntLiteralKind::UInt64
        } else if rest.starts_with('U') {
            IntLiteralKind::UInt32
        } else if rest.starts_with('L') {
            IntLiteralKind::Long
        } else {
            IntLiteralKind::Int
        };
        self.position += kind.suffix().len();
        Ok(kind)
    }

    fn lex_identifier(&mut self) -> Result<Token, Diagnostic> {
        let start = self.position;
        self.bump_char();
        while matches!(self.peek_char(), Some(ch) if Self::is_identifier_continue(ch)) {
            self.bump_char();
        }
        let text = &self.input[start..self.position];
        let kind = match text {
            "true" => TokenKind::True,
            "false" => TokenKind::False,
            "null" => TokenKind::Null,
            "val" => TokenKind::Val,
            "mutable" => TokenKind::Mutable,
            "def" => TokenKind::Def,
            "module" => TokenKind::Module,
            "import" => TokenKind::Import,
            "as" => TokenKind::As,
            "record" => TokenKind::Record,
            "typeclass" => TokenKind::TypeClass,
            "instance" => TokenKind::Instance,
            "theorem" => TokenKind::Theorem,
            "trust" => TokenKind::Trust,
            "axiom" => TokenKind::Axiom,
            "extension" => TokenKind::Extension,
            "enum" => TokenKind::Enum,
            "match" => TokenKind::Match,
            "rule" => TokenKind::Rule,
            "where" => TokenKind::Where,
            "cleanup" => TokenKind::Cleanup,
            "if" => TokenKind::If,
            "else" => TokenKind::Else,
            "foreach" => TokenKind::Foreach,
            "in" => TokenKind::In,
            "then" => TokenKind::Then,
            "while" => TokenKind::While,
            "break" => TokenKind::Break,
            "continue" => TokenKind::Continue,
            "return" => TokenKind::Return,
            _ => TokenKind::Identifier(text.to_string()),
        };
        Ok(Token {
            kind,
            span: Span::new(start, self.position),
        })
    }

    /// Lex a string literal beginning at the opening `"`. Produces a plain
    /// `String` token, or — when the literal contains a `#{` hole —
    /// `StringStart(text)`, pushing a fresh interpolation context whose
    /// hole tokens are then lexed by the normal `next_token` loop.
    fn lex_string_open(&mut self) -> Result<Token, Diagnostic> {
        let start = self.position;
        let raw = self.starts_with("\"\"\"");
        for _ in 0..if raw { 3 } else { 1 } {
            self.bump_char(); // opening '"'
        }
        if raw {
            // The text may start on a line of its own.
            if self.starts_with("\r\n") {
                self.bump_char();
            }
            if self.peek_char() == Some('\n') {
                self.bump_char();
            }
        }
        let (text, end) = self.read_string_segment(start, raw)?;
        let kind = match end {
            SegmentEnd::Quote => TokenKind::String(text),
            SegmentEnd::Interpolation => {
                self.interp_braces.push(0);
                self.interp_raw.push(raw);
                TokenKind::StringStart(text)
            }
        };
        Ok(Token {
            kind,
            span: Span::new(start, self.position),
        })
    }

    /// Resume the enclosing string literal after a hole's closing `}` was
    /// consumed. Produces `StringMid(text)` (another hole follows) or
    /// `StringEnd(text)` (the literal closes). `start` is the position of
    /// the `}` that closed the preceding hole.
    fn lex_string_resume(&mut self, start: usize, raw: bool) -> Result<Token, Diagnostic> {
        let (text, end) = self.read_string_segment(start, raw)?;
        let kind = match end {
            SegmentEnd::Quote => TokenKind::StringEnd(text),
            SegmentEnd::Interpolation => {
                self.interp_braces.push(0);
                self.interp_raw.push(raw);
                TokenKind::StringMid(text)
            }
        };
        Ok(Token {
            kind,
            span: Span::new(start, self.position),
        })
    }

    /// Read the rest of `\uXXXX` or `\u{X...}`, from the `u` on.
    fn read_unicode_escape(&mut self) -> Result<char, Diagnostic> {
        let start = self.position - 1;
        self.bump_char(); // 'u'
        let braced = self.peek_char() == Some('{');
        if braced {
            self.bump_char();
        }
        let mut digits = String::new();
        while let Some(digit) = self.peek_char().filter(char::is_ascii_hexdigit) {
            if digits.len() == if braced { 6 } else { 4 } {
                break;
            }
            digits.push(digit);
            self.bump_char();
        }
        let closed = !braced || self.peek_char() == Some('}');
        if braced && closed {
            self.bump_char();
        }
        let complete = closed
            && (if braced {
                !digits.is_empty()
            } else {
                digits.len() == 4
            });
        u32::from_str_radix(&digits, 16)
            .ok()
            .filter(|_| complete)
            .and_then(char::from_u32)
            .ok_or_else(|| {
                Diagnostic::parse(
                    Span::new(start, self.position),
                    "expected the number of a character, as in `\\u3042` or `\\u{1F600}`",
                )
            })
    }

    /// Read string content (decoding escapes) up to and consuming either a
    /// closing `"` or a `#{` hole opener. The opening `"` (or the prior
    /// hole's `}`) must already have been consumed. A `raw` literal, one in
    /// three quotes, has no escapes and ends at the last three quotes of a row.
    fn read_string_segment(
        &mut self,
        start: usize,
        raw: bool,
    ) -> Result<(String, SegmentEnd), Diagnostic> {
        let mut value = String::new();
        loop {
            match self.peek_char() {
                None => {
                    return Err(Diagnostic::parse(
                        Span::new(start, self.input.len()),
                        "unterminated string",
                    )
                    .with_incomplete_input());
                }
                Some('"')
                    if raw && (!self.starts_with("\"\"\"") || self.starts_with("\"\"\"\"")) =>
                {
                    self.bump_char();
                    value.push('"');
                }
                Some('"') => {
                    for _ in 0..if raw { 3 } else { 1 } {
                        self.bump_char();
                    }
                    return Ok((value, SegmentEnd::Quote));
                }
                Some('#') if self.peek_nth_char(1) == Some('{') => {
                    self.bump_char(); // '#'
                    self.bump_char(); // '{'
                    return Ok((value, SegmentEnd::Interpolation));
                }
                Some('\\') if !raw => {
                    self.bump_char();
                    if self.skip_escape_validation {
                        self.bump_char();
                        continue;
                    }
                    if self.peek_char() == Some('u') {
                        value.push(self.read_unicode_escape()?);
                        continue;
                    }
                    let escaped = match self.peek_char() {
                        Some('n') => '\n',
                        Some('r') => '\r',
                        Some('t') => '\t',
                        Some('b') => '\u{0008}',
                        Some('f') => '\u{000C}',
                        Some('"') => '"',
                        Some('\\') => '\\',
                        Some(other) => {
                            return Err(Diagnostic::parse(
                                Span::new(self.position, self.position + other.len_utf8()),
                                format!("unsupported escape sequence `\\{other}`"),
                            ));
                        }
                        None => {
                            return Err(Diagnostic::parse(
                                Span::new(start, self.input.len()),
                                "unterminated string escape",
                            )
                            .with_incomplete_input());
                        }
                    };
                    self.bump_char();
                    value.push(escaped);
                }
                // How the file ends its lines is not part of the text.
                Some('\r') if self.starts_with("\r\n") => {
                    self.bump_char();
                }
                Some(ch) => {
                    self.bump_char();
                    value.push(ch);
                }
            }
        }
    }

    fn skip_trivia(&mut self) -> Result<(), Diagnostic> {
        loop {
            while matches!(self.peek_char(), Some(ch) if matches!(ch, ' ' | '\t' | '\r')) {
                self.bump_char();
            }

            if self.starts_with("//") {
                while let Some(ch) = self.peek_char() {
                    if ch == '\n' {
                        break;
                    }
                    self.bump_char();
                }
                continue;
            }

            if self.starts_with("/*") {
                self.skip_block_comment()?;
                continue;
            }

            break;
        }
        Ok(())
    }

    fn skip_block_comment(&mut self) -> Result<(), Diagnostic> {
        let start = self.position;
        self.position += 2;
        let mut depth = 1usize;

        while self.position < self.input.len() {
            if self.starts_with("/*") {
                depth += 1;
                self.position += 2;
                continue;
            }
            if self.starts_with("*/") {
                depth -= 1;
                self.position += 2;
                if depth == 0 {
                    return Ok(());
                }
                continue;
            }
            self.bump_char();
        }

        Err(Diagnostic::parse(
            Span::new(start, self.input.len()),
            "unterminated block comment",
        )
        .with_incomplete_input())
    }

    fn starts_with(&self, needle: &str) -> bool {
        self.input[self.position..].starts_with(needle)
    }

    fn peek_char(&self) -> Option<char> {
        self.input[self.position..].chars().next()
    }

    fn peek_nth_char(&self, n: usize) -> Option<char> {
        self.input[self.position..].chars().nth(n)
    }

    fn bump_char(&mut self) -> Option<char> {
        let ch = self.peek_char()?;
        self.position += ch.len_utf8();
        Some(ch)
    }

    fn consume_if(&mut self, ch: char) -> bool {
        if self.peek_char() == Some(ch) {
            self.bump_char();
            true
        } else {
            false
        }
    }

    fn is_identifier_start(ch: char) -> bool {
        ch == '_' || ch == '\'' || ch.is_ascii_alphabetic()
    }

    fn is_identifier_continue(ch: char) -> bool {
        ch == '_' || ch == '\'' || ch.is_ascii_alphanumeric()
    }
}

/// A tuple `(a, b)` is a value of an enum the prelude declares for its size,
/// whose one variant has the enum's name: this and the number of parts.
const TUPLE_PREFIX: &str = "__Tuple";
const LARGEST_TUPLE: usize = 6;

/// The names of the constructors in the patterns of lists: the empty list, and
/// one of a first element and the others.
pub const EMPTY_LIST_PATTERN: &str = "__Nil";
pub const LIST_PATTERN: &str = "__Cons";

/// Stands in front of the name of a record in the constructor of its pattern,
/// which tells it from a case of an enum with that name.
pub const RECORD_PATTERN: char = '#';

/// Whether an enum or a variant stands for tuples.
pub fn is_tuple_name(name: &str) -> bool {
    name.starts_with(TUPLE_PREFIX)
}

fn tuple_name(parts: usize, span: Span) -> Result<String, Diagnostic> {
    if (2..=LARGEST_TUPLE).contains(&parts) {
        Ok(format!("{TUPLE_PREFIX}{parts}"))
    } else {
        Err(Diagnostic::parse(
            span,
            format!("a tuple has 2 to {LARGEST_TUPLE} parts"),
        ))
    }
}

/// Wide keys are five leading components and another key in slot six.
/// Their value, type and projections all follow the same grouping.
pub fn index_key<T>(mut parts: Vec<T>, mut pack: impl FnMut(Vec<T>) -> T) -> T {
    assert!(!parts.is_empty());
    while parts.len() > 1 {
        let start = (parts.len() - 2) / (LARGEST_TUPLE - 1) * (LARGEST_TUPLE - 1);
        let tail = parts.split_off(start);
        parts.push(pack(tail));
    }
    parts.pop().unwrap()
}

pub fn key_expression(parts: Vec<Expr>, span: Span) -> Expr {
    index_key(parts, |keys| {
        array_call(&format!("{TUPLE_PREFIX}{}", keys.len()), keys, span)
    })
}

pub fn key_component(mut key: Expr, mut index: usize, mut count: usize, span: Span) -> Expr {
    let access = |target: Expr, n: usize| Expr::FieldAccess {
        target: Box::new(target),
        field: format!("_{n}"),
        span,
    };
    while count > LARGEST_TUPLE && index >= LARGEST_TUPLE - 1 {
        key = access(key, LARGEST_TUPLE);
        index -= LARGEST_TUPLE - 1;
        count -= LARGEST_TUPLE - 1;
    }
    access(key, index + 1)
}

fn array_call(name: &str, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        type_args: Default::default(),
        callee: Box::new(Expr::Identifier {
            name: name.to_string(),
            span,
        }),
        arguments,
        span,
    }
}

/// The array, the index and the place of `array[index]`.
fn indexed_element(expr: &Expr) -> Option<(Expr, Expr, Span)> {
    let Expr::Call {
        type_args: _,
        callee,
        arguments,
        span,
    } = expr
    else {
        return None;
    };
    match (callee.as_ref(), arguments.as_slice()) {
        (Expr::Identifier { name, .. }, [array, at]) if name == "Array#get" => {
            Some((array.clone(), at.clone(), *span))
        }
        _ => None,
    }
}

/// `array[at] = value`, or `array[at] op= value`, which evaluates `array` and
/// `at` once.
fn assign_element(
    array: Expr,
    at: Expr,
    compound: Option<BinaryOp>,
    value: Expr,
    element: Span,
) -> Expr {
    let span = element.merge(value.span());
    let Some(op) = compound else {
        return array_call("Array#set", vec![array, at, value], span);
    };
    let mut expressions = Vec::new();
    let mut once = |name: &str, part: Expr| {
        if matches!(part, Expr::Int { .. }) {
            return part;
        }
        let part_span = part.span();
        expressions.push(Expr::VarDecl {
            mutable: false,
            name: name.to_string(),
            annotation: None,
            value: Box::new(part),
            span: part_span,
        });
        Expr::Identifier {
            name: name.to_string(),
            span: part_span,
        }
    };
    let array = once("$array", array);
    let at = once("$at", at);
    let changed = Expr::Binary {
        lhs: Box::new(array_call(
            "Array#get",
            vec![array.clone(), at.clone()],
            element,
        )),
        op,
        rhs: Box::new(value),
        span,
    };
    expressions.push(array_call("Array#set", vec![array, at, changed], span));
    if expressions.len() == 1 {
        return expressions.remove(0);
    }
    Expr::Block { expressions, span }
}

fn is_tuple_literal(expr: &Expr) -> bool {
    matches!(expr, Expr::Call { callee, .. }
        if matches!(callee.as_ref(), Expr::Identifier { name, .. } if is_tuple_name(name)))
}

/// What a parameter or a declared variable is called, or how it is taken
/// apart.
enum Binding {
    Name(String, Span),
    Parts(Pattern),
}

/// Declarations of the names in `pattern`, for a value kept in the variable
/// `whole`.
fn declare_parts(whole: &str, pattern: &Pattern, mutable: bool) -> Vec<Expr> {
    fn only(pattern: &Pattern, wanted: &str) -> Pattern {
        match pattern {
            Pattern::Constructor { name, args, span } => Pattern::Constructor {
                name: name.clone(),
                args: args.iter().map(|arg| only(arg, wanted)).collect(),
                span: *span,
            },
            Pattern::Field { name, value, span } => Pattern::Field {
                name: name.clone(),
                value: Box::new(only(value, wanted)),
                span: *span,
            },
            Pattern::Variable { name, .. } if name == wanted => pattern.clone(),
            other => Pattern::Wildcard { span: other.span() },
        }
    }
    let mut names = Vec::new();
    pattern_variables(pattern, &mut names);
    names
        .into_iter()
        .map(|(name, span)| Expr::VarDecl {
            mutable,
            annotation: None,
            value: Box::new(Expr::Match {
                scrutinee: Box::new(Expr::Identifier {
                    name: whole.to_string(),
                    span,
                }),
                arms: vec![MatchArm {
                    pattern: only(pattern, name),
                    guard: None,
                    body: Expr::Identifier {
                        name: name.to_owned(),
                        span,
                    },
                    span,
                }],
                span,
            }),
            name: name.to_owned(),
            span,
        })
        .collect()
}

/// The patterns of `parts` in every combination, each made one by `whole`.
fn each_combination(
    parts: Vec<Vec<Pattern>>,
    span: Span,
    whole: impl Fn(Vec<Pattern>) -> Pattern,
) -> Result<Vec<Pattern>, Diagnostic> {
    let mut combinations = vec![Vec::with_capacity(parts.len())];
    for choices in parts {
        if combinations.len() * choices.len() > MAX_PATTERN_COMBINATIONS {
            return Err(Diagnostic::parse(
                span,
                format!(
                    "the patterns with `|` in here have more than {MAX_PATTERN_COMBINATIONS} combinations; use a guard with `if`"
                ),
            ));
        }
        if let [only] = choices.as_slice() {
            for parts in &mut combinations {
                parts.push(only.clone());
            }
            continue;
        }
        combinations = combinations
            .iter()
            .flat_map(|before| {
                choices.iter().map(move |choice| {
                    let mut parts: Vec<Pattern> = before.clone();
                    parts.push(choice.clone());
                    parts
                })
            })
            .collect();
    }
    Ok(combinations.into_iter().map(whole).collect())
}

fn pattern_variables<'a>(pattern: &'a Pattern, names: &mut Vec<(&'a str, Span)>) {
    match pattern {
        Pattern::Constructor { args, .. } => {
            args.iter().for_each(|arg| pattern_variables(arg, names));
        }
        Pattern::Field { value, .. } => pattern_variables(value, names),
        Pattern::Variable { name, span } => names.push((name, *span)),
        _ => {}
    }
}

/// Each alternative binds its own names, once each. A wildcard binds none.
fn check_pattern_bindings(patterns: &[Pattern]) -> Result<(), Diagnostic> {
    let mut names = Vec::new();
    let mut alternatives = Vec::new();
    for pattern in patterns {
        let start = names.len();
        pattern_variables(pattern, &mut names);
        if patterns.len() == 1 && names.len() < 2 {
            return Ok(());
        }
        let mut own = klassic_span::collections::HashSet::default();
        for &(name, span) in &names[start..] {
            if !own.insert(name) {
                return Err(Diagnostic::parse(span, format!("`{name}` is bound twice")));
            }
        }
        if patterns.len() > 1 {
            alternatives.push(own);
        }
    }
    // The body can count on every name, whichever pattern matched.
    for own in alternatives {
        if let Some((name, span)) = names.iter().find(|(name, _)| !own.contains(name)) {
            return Err(Diagnostic::parse(
                *span,
                format!("`{name}` has to be bound in each of these patterns; or use `_`"),
            ));
        }
    }
    Ok(())
}

/// `body` with the names of the taken apart parameters declared before it.
fn with_parts(parts: Vec<(String, Pattern)>, body: Expr) -> Expr {
    if parts.is_empty() {
        return body;
    }
    let span = body.span();
    let mut expressions: Vec<Expr> = parts
        .iter()
        .flat_map(|(whole, pattern)| declare_parts(whole, pattern, false))
        .collect();
    expressions.push(body);
    Expr::Block { expressions, span }
}

/// The parameters of a function.
#[derive(Default)]
struct Parameters {
    names: Vec<String>,
    annotations: Vec<Option<TypeAnnotation>>,
    /// Those that are taken apart, by the name they are passed under.
    parts: Vec<(String, Pattern)>,
    /// The positions that have a default value.
    defaults: Vec<(usize, Expr)>,
}

/// The name of the function that answers with the default value of a
/// parameter of the function `name`.
pub fn default_name(name: &str, position: usize) -> String {
    format!("{name}{DEFAULT_MARK}{position}")
}

const DEFAULT_MARK: &str = "__default_";

pub fn written_method(name: &str) -> String {
    if let Some((method, at)) = name.rsplit_once(DEFAULT_MARK)
        && let Ok(at) = at.parse()
    {
        return default_name(written_name(method), at);
    }
    written_name(name).to_owned()
}

/// The default belongs to the resolved method in its declaring module.
pub fn separate_method(path: &str, name: &str) -> String {
    if let Some((method, at)) = name.rsplit_once(DEFAULT_MARK)
        && let Ok(at) = at.parse()
    {
        return default_name(&separate_name(path, method), at);
    }
    separate_name(path, name)
}

/// The function that answers with the default value of a parameter of `function`.
fn default_value(
    function: &str,
    position: usize,
    type_params: &[String],
    annotation: Option<TypeAnnotation>,
    value: Expr,
) -> Expr {
    Expr::DefDecl {
        name: default_name(function, position),
        details: Box::new(DefDetails {
            operator: false,
            evidence_owner: None,
            type_params: type_params.to_vec(),
            constraints: Vec::new(),
            params: Vec::new(),
            param_annotations: Vec::new(),
            return_annotation: annotation,
            deprecated: None,
            test: false,
        }),
        span: value.span(),
        body: Box::new(value),
    }
}

/// The parameter of `function` whose default value the function `name`
/// answers with, if it is one of those.
pub fn default_position(name: &str, function: &str) -> Option<usize> {
    name.strip_prefix(function)?
        .strip_prefix(DEFAULT_MARK)?
        .parse()
        .ok()
}

/// Whether a function answers with a default value.
pub fn is_default_name(name: &str) -> bool {
    name.contains(DEFAULT_MARK)
}

/// The `+` and `-` that are the sign of a new element rather than an operator:
/// `[1 -1]` has two elements, `[1 - 1]`, `[1-1]` and `[1 -1, 2]` do not. Also
/// each `(` that opens a new element rather than the arguments of a call:
/// `[a (b)]` has two elements, `[a(b)]` has one. And each `[` right behind a
/// literal: `[[1 2][0 1]]` has two elements, while `[1 2][0]` elsewhere is 1.
/// Only collections whose elements are apart by spaces need the distinction.
fn element_signs(tokens: &[Token]) -> klassic_span::collections::HashSet<usize> {
    struct Bracket {
        collection: bool,
        commas: bool,
        signs: Vec<usize>,
    }
    let touch = |at: usize| tokens[at].span.end == tokens[at + 1].span.start;
    let mut found = klassic_span::collections::HashSet::default();
    let mut open: Vec<Bracket> = Vec::new();
    // Whether the last bracket that ended was that of a literal.
    let mut behind_literal = false;
    for (at, token) in tokens.iter().enumerate() {
        match &token.kind {
            TokenKind::LBracket | TokenKind::LParen | TokenKind::LBrace => {
                // `[(1 + 2) (3 + 4)]`: a group with a space before it.
                if matches!(token.kind, TokenKind::LParen)
                    && at > 0
                    && !touch(at - 1)
                    && let Some(bracket) = open.last_mut()
                {
                    bracket.signs.push(at);
                }
                let behind = at
                    .checked_sub(1)
                    .filter(|before| touch(*before))
                    .map(|before| &tokens[before].kind);
                let row = matches!(token.kind, TokenKind::LBracket)
                    && behind_literal
                    && matches!(behind, Some(TokenKind::RBracket))
                    && open
                        .last()
                        .is_some_and(|around| around.collection && !around.commas);
                if row && let Some(bracket) = open.last_mut() {
                    bracket.signs.push(at);
                }
                let collection = match token.kind {
                    _ if row => true,
                    TokenKind::LBracket => !matches!(
                        behind,
                        Some(
                            TokenKind::Identifier(_)
                                | TokenKind::RParen
                                | TokenKind::RBracket
                                | TokenKind::RBrace
                                | TokenKind::String(_)
                        )
                    ),
                    TokenKind::LParen => matches!(behind, Some(TokenKind::Percent)),
                    _ => false,
                };
                open.push(Bracket {
                    collection,
                    commas: false,
                    signs: Vec::new(),
                });
            }
            TokenKind::RBracket | TokenKind::RParen | TokenKind::RBrace => {
                let bracket = open.pop();
                behind_literal = bracket.as_ref().is_some_and(|ended| ended.collection);
                if let Some(bracket) = bracket
                    && bracket.collection
                    && !bracket.commas
                {
                    found.extend(bracket.signs);
                }
            }
            TokenKind::Comma => {
                if let Some(bracket) = open.last_mut() {
                    bracket.commas = true;
                }
            }
            // A contextual suffix can be an element in its own right,
            // as in `[1 finally 3]` or `[1 finally()]`.
            TokenKind::Identifier(word)
                if word == "finally" && open.last().is_some_and(|bracket| bracket.collection) =>
            {
                found.insert(at);
            }
            TokenKind::Plus | TokenKind::Minus => {
                if at > 0
                    && at + 1 < tokens.len()
                    && !touch(at - 1)
                    && touch(at)
                    && !matches!(tokens[at + 1].kind, TokenKind::Newline)
                    && let Some(bracket) = open.last_mut()
                {
                    bracket.signs.push(at);
                }
            }
            _ => {}
        }
    }
    found
}

struct Parser {
    tokens: Vec<Token>,
    index: usize,
    // Temporary bindings inside a definition are local to that definition.
    // Moving it in the merged source must not change its generated names.
    definition_start: Option<usize>,
    source_start: usize,
    /// The signs and opening parentheses that start an element of a
    /// collection, as in `[1 -1]` and `[a (b + c)]`.
    element_signs: klassic_span::collections::HashSet<usize>,
    /// Names of records declared so far. A `#Name` that resolves to a
    /// declared record is a record constructor, never the infix-`#`
    /// operator (`a #f b` == `f(a, b)`), so `[#P(1, 2) #P(3, 4)]` parses as
    /// two space-separated elements instead of `P(#P(1, 2), ...)`. Records
    /// must be declared before use (forward references already fail), so
    /// the set is complete by the time a `#Name` is reached.
    record_names: klassic_span::collections::HashSet<String>,
    enum_variant_names: klassic_span::collections::HashSet<String>,
    /// The loops, functions and lambdas around the current place.
    exits: Vec<ExitScope>,
    /// The functions for the default values of the `def` just parsed, which
    /// the block around it has to declare.
    default_values: Vec<Expr>,
    /// How many expressions, patterns or types are around the current place.
    depth: usize,
    /// How many sequences of statements are around the current place, itself
    /// included: 1 outside of blocks.
    blocks: usize,
    visibility: visibility::Visibility,
}

/// How deep a program may nest, and how many operators, calls or fields may
/// follow each other in one expression. The passes over the tree recurse, so
/// without a limit a program could end the compiler instead of being refused.
const MAX_DEPTH: usize = 1000;
const MAX_LINKS: usize = 3000;
const MAX_TYPE_DEPTH: usize = 100;
/// How many patterns `|` inside a pattern can stand for. The body of the arm is
/// written once for each.
const MAX_PATTERN_COMBINATIONS: usize = 100;

/// The variable that stands for the value at `place` behind its `?.`.
pub fn present_name(place: Span) -> String {
    format!("{PRESENT}{}_{}", place.start, place.end)
}

/// Prefix for the parser's temporary in a null test. The dollar sign
/// keeps generated bindings separate from identifiers in the source.
pub const PRESENT: &str = "__present$";

/// Whether `expr` is what `klassic-rewrite` makes of `a?.f`. With nothing to
/// answer, as for `a?.push(1)`, it is an `if` without `else`.
pub fn is_present_test(expr: &Expr) -> bool {
    let Expr::If {
        condition,
        else_branch: Some(other),
        ..
    } = expr
    else {
        return false;
    };
    matches!(other.as_ref(), Expr::Null { .. })
        && matches!(condition.as_ref(), Expr::Binary { lhs, .. }
            if matches!(lhs.as_ref(), Expr::Identifier { name, .. } if name.starts_with(PRESENT)))
}

/// `rest` with the values that are tested for null in front of it.
fn all_of(rest: Expr, tested: &mut Vec<Expr>) -> Expr {
    tested
        .drain(..)
        .rev()
        .fold(rest, |rest, value| Expr::Binary {
            span: value.span().merge(rest.span()),
            lhs: Box::new(value),
            op: BinaryOp::IfPresent,
            rhs: Box::new(rest),
        })
}

fn check_links(links: &mut usize, span: Span) -> Result<(), Diagnostic> {
    *links += 1;
    if *links > MAX_LINKS {
        return Err(Diagnostic::parse(
            span,
            format!("this goes on for more than {MAX_LINKS} steps; give a part of it a name"),
        ));
    }
    Ok(())
}

/// Something `break`, `continue` or `return` can leave, or in the case of a
/// lambda cannot, and which of them are used in it.
struct ExitScope {
    kind: ExitScopeKind,
    used: Vec<ExitKind>,
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ExitScopeKind {
    Loop,
    Function,
    Lambda,
}

fn exit_target(kind: ExitKind, used: &[ExitKind], body: Expr) -> Expr {
    if !used.contains(&kind) {
        return body;
    }
    Expr::ExitTarget {
        kind,
        span: body.span(),
        body: Box::new(body),
    }
}

impl Parser {
    fn new(tokens: Vec<Token>, source_start: usize) -> Self {
        Self {
            source_start,
            definition_start: None,
            element_signs: element_signs(&tokens),
            tokens,
            index: 0,
            record_names: klassic_span::collections::HashSet::default(),
            enum_variant_names: klassic_span::collections::HashSet::default(),
            exits: Vec::new(),
            default_values: Vec::new(),
            depth: 0,
            blocks: 0,
            visibility: visibility::Visibility::default(),
        }
    }

    /// Parse something that can hold itself.
    fn nested<T>(
        &mut self,
        parse: impl FnOnce(&mut Self) -> Result<T, Diagnostic>,
    ) -> Result<T, Diagnostic> {
        if self.depth >= MAX_DEPTH {
            return Err(Diagnostic::parse(
                self.peek().span,
                format!("this is nested more than {MAX_DEPTH} levels deep"),
            ));
        }
        self.depth += 1;
        let parsed = parse(self);
        self.depth -= 1;
        parsed
    }

    fn parse_program(&mut self) -> Result<Expr, Diagnostic> {
        let mut expressions = self.parse_sequence_until(|kind| matches!(kind, TokenKind::Eof))?;
        let eof_span = self.peek().span;
        std::mem::take(&mut self.visibility).finish(&mut expressions);
        Ok(match expressions.len() {
            0 => Expr::Unit { span: eof_span },
            1 => expressions
                .into_iter()
                .next()
                .expect("single expression exists"),
            _ => Expr::Block {
                span: expressions
                    .first()
                    .expect("block start exists")
                    .span()
                    .merge(expressions.last().expect("block end exists").span()),
                expressions,
            },
        })
    }

    fn parse_sequence_until<F>(&mut self, is_end: F) -> Result<Vec<Expr>, Diagnostic>
    where
        F: Fn(&TokenKind) -> bool,
    {
        self.blocks += 1;
        let expressions = self.parse_statements_until(is_end, false);
        self.blocks -= 1;
        expressions
    }

    fn parse_statements_until<F>(
        &mut self,
        is_end: F,
        exporting: bool,
    ) -> Result<Vec<Expr>, Diagnostic>
    where
        F: Fn(&TokenKind) -> bool,
    {
        let mut expressions = Vec::new();
        self.consume_separators();

        let mut resources = Vec::new();
        while !is_end(&self.peek().kind) {
            if matches!(&self.peek().kind, TokenKind::Identifier(word) if word == "auto")
                && matches!(self.tokens[self.index + 1].kind, TokenKind::Identifier(_))
            {
                let at = self.peek().span;
                if exporting || self.blocks <= 1 {
                    return Err(Diagnostic::parse(at, "`auto` needs a local block"));
                }
                if self.depth + resources.len() >= MAX_DEPTH {
                    return Err(Diagnostic::parse(at, "too many nested resource scopes"));
                }
                resources.push((
                    expressions.len(),
                    at,
                    self.parse_variable_declaration(false)?,
                ));
            } else {
                self.parse_statement(&mut expressions, exporting)?;
            }
            if is_end(&self.peek().kind) {
                break;
            }
            if self.consume_separators() {
                continue;
            }
            // Reaching end-of-input here means a block's closing `}` is
            // missing — the top-level caller ends on `Eof` and never gets
            // here, so an `Eof` always implies an unclosed block.
            if matches!(self.peek().kind, TokenKind::Eof) {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}` to close the block")
                        .with_incomplete_input(),
                );
            }
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected a newline or `;` between expressions",
            ));
        }

        // Guard just the remaining statements. Acquisition happens outside
        // its own finally, but inside every preceding resource's finally.
        for (start, at, binding) in resources.into_iter().rev() {
            let tail = expressions.split_off(start);
            let end = tail.last().map_or(binding.span(), Expr::span);
            let body = Expr::Block {
                expressions: tail,
                span: at.merge(end),
            };
            expressions.push(Self::resource_scope(binding, body, at));
        }
        Ok(expressions)
    }

    fn parse_expression(&mut self) -> Result<Expr, Diagnostic> {
        // A chain of suffixes associates to the right. Collect the bodies
        // first so a long chain does not use one parser frame per suffix.
        let mut expr = self.parse_before_cleanup()?;
        let mut bodies = Vec::new();
        let mut links = 0;
        while let Some(at) = self.take_cleanup_suffix() {
            check_links(&mut links, at)?;
            bodies.push(expr);
            expr = self.parse_before_cleanup()?;
        }
        for body in bodies.into_iter().rev() {
            expr = Expr::Cleanup {
                using: false,
                span: body.span().merge(expr.span()),
                body: Box::new(body),
                cleanup: Box::new(expr),
            };
        }
        Ok(expr)
    }

    fn parse_before_cleanup(&mut self) -> Result<Expr, Diagnostic> {
        self.consume_separators();
        match self.peek().kind {
            TokenKind::Module => self.parse_module_header(),
            TokenKind::Import => self.parse_import_expression(),
            // Only intercept record *declarations* here. A record *literal*
            // (`record { ... }`) falls through to `parse_assignment` so the
            // postfix loop can apply to it, e.g. `record { x: 1 }.x`.
            TokenKind::Record
                if !matches!(
                    self.tokens.get(self.index + 1).map(|token| &token.kind),
                    Some(TokenKind::LBrace)
                ) =>
            {
                self.parse_record_declaration()
            }
            TokenKind::TypeClass => self.parse_typeclass_declaration(),
            TokenKind::Instance => self.parse_instance_declaration(),
            TokenKind::Trust | TokenKind::Theorem | TokenKind::Axiom => {
                self.parse_proof_declaration()
            }
            TokenKind::Extension => self.parse_extension_declaration(),
            TokenKind::Enum => self.parse_enum_declaration(),
            TokenKind::Rule => self.parse_peg_rule_block(),
            TokenKind::Identifier(ref word)
                if word == "extern"
                    && matches!(
                        self.tokens.get(self.index + 1).map(|token| &token.kind),
                        Some(TokenKind::String(_))
                    ) =>
            {
                self.parse_extern_declaration()
            }
            TokenKind::Identifier(ref word)
                if word == "type"
                    && matches!(
                        self.tokens.get(self.index + 1).map(|token| &token.kind),
                        Some(TokenKind::Identifier(_))
                    )
                    && matches!(
                        self.tokens.get(self.index + 2).map(|token| &token.kind),
                        Some(TokenKind::Assign | TokenKind::Less)
                    ) =>
            {
                self.parse_type_alias()
            }
            TokenKind::Val => self.parse_variable_declaration(false),
            TokenKind::Mutable => self.parse_variable_declaration(true),
            TokenKind::Def => self.parse_function_declaration(),
            TokenKind::At => self.parse_attributed_declaration(),
            TokenKind::If => self.parse_if_expression(),
            TokenKind::Foreach => self.parse_foreach_expression(),
            TokenKind::While => self.parse_while_expression(),
            TokenKind::Break | TokenKind::Continue | TokenKind::Return => self.parse_exit(),
            _ => self.parse_assignment(),
        }
    }

    fn parse_record_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (name, name_span) = self.expect_identifier()?;
        self.record_names.insert(name.clone());
        let (type_params, inline_constraints) = self.parse_optional_generic_param_names()?;

        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }

        let mut fields: Vec<RecordField> = Vec::new();
        let mut defaults = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            let (field, _) = self.expect_identifier()?;
            let annotation = self.parse_optional_type_annotation(&[
                TokenMarker::Newline,
                TokenMarker::Semicolon,
                TokenMarker::RBrace,
                TokenMarker::Assign,
            ])?;
            if annotation.is_none() {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `:` in record",
                ));
            }
            let value = if matches!(self.peek().kind, TokenKind::Assign) {
                self.bump();
                Some(self.parse_default_value()?)
            } else if fields.iter().any(|field| field.default.is_some()) {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "a field after one with a default value needs one too",
                ));
            } else {
                None
            };
            fields.push(RecordField {
                default: value.as_ref().map(Expr::span),
                name: field,
                declared: annotation
                    .as_ref()
                    .map(|annotation| annotation.text.clone())
                    .unwrap_or_default(),
                annotation: annotation.clone(),
            });
            if let Some(value) = value {
                let function = format!("__record_{name}");
                let position = fields.len() - 1;
                defaults.push(default_value(
                    &function,
                    position,
                    &type_params,
                    annotation,
                    value,
                ));
            }
            self.consume_separators();
        }

        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };

        self.default_values = defaults;
        Ok(Expr::RecordDeclaration {
            name,
            type_params: GenericParams::new(type_params, inline_constraints, vec![]),
            fields: fields.into(),
            span: start.merge(name_span).merge(end),
        })
    }

    fn parse_record_literal(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }

        let mut fields = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            let (field, _) = self.expect_identifier()?;
            match self.peek().kind {
                TokenKind::Colon => {
                    self.bump();
                }
                TokenKind::Assign => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "record literals use `field: value`, not `field = value`",
                    ));
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `:` in record literal",
                    ));
                }
            }
            let value = self.parse_expression()?;
            fields.push((field, value));
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
            } else if matches!(self.peek().kind, TokenKind::RBrace) {
                break;
            }
        }

        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };

        Ok(Expr::RecordLiteral {
            fields,
            span: start.merge(end),
        })
    }

    fn parse_typeclass_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (name, name_span) = self.expect_identifier()?;
        let (type_params, inline_constraints) = self.parse_optional_generic_param_names()?;

        // `where` may be left out, as in an `extension`.
        if matches!(self.peek().kind, TokenKind::Where) {
            self.bump();
        }
        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }
        let mut associated_types = Vec::new();
        let mut methods = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            if matches!(&self.peek().kind, TokenKind::Identifier(word) if word == "type") {
                self.bump();
                let (name, span) = self.expect_identifier()?;
                if associated_types.contains(&name) {
                    return Err(Diagnostic::parse(span, "duplicate associated type"));
                }
                associated_types.push(name);
                self.consume_separators();
                continue;
            }
            if matches!(self.peek().kind, TokenKind::Def) {
                methods.push(self.parse_typeclass_method()?);
                self.consume_separators();
                continue;
            }
            let (method, _) = self.expect_identifier()?;
            let annotation = self
                .parse_optional_type_annotation(&[
                    TokenMarker::Newline,
                    TokenMarker::Semicolon,
                    TokenMarker::RBrace,
                ])?
                .ok_or_else(|| {
                    Diagnostic::parse(self.peek().span, "expected `:` in typeclass declaration")
                })?;
            methods.push(TypeClassMethod {
                type_params: vec![],
                constraints: vec![],
                name: method,
                annotation,
            });
            self.consume_separators();
        }
        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };
        Ok(Expr::TypeClassDeclaration {
            name,
            type_params: GenericParams::new(type_params, inline_constraints, associated_types),
            methods: methods.into(),
            span: start.merge(name_span).merge(end),
        })
    }

    /// `def show(x: 'a): String` in a type class, the same as
    /// `show: ('a) => String`.
    fn parse_typeclass_method(&mut self) -> Result<TypeClassMethod, Diagnostic> {
        self.bump();
        let (name, name_span) = self.expect_identifier()?;
        let (type_params, constraints) = self.parse_optional_generic_param_names()?;
        self.expect_lparen()?;
        let parameters = self.parse_parameters()?;
        if let Some((_, value)) = parameters.defaults.first() {
            return Err(Diagnostic::parse(
                value.span(),
                "a method of a type class cannot have default arguments",
            ));
        }
        if let Some((_, pattern)) = parameters.parts.first() {
            return Err(Diagnostic::parse(
                pattern.span(),
                "a method of a type class cannot take its parameters apart",
            ));
        }
        let mut types = Vec::new();
        for (parameter, annotation) in parameters.names.iter().zip(parameters.annotations) {
            let Some(annotation) = annotation else {
                return Err(Diagnostic::parse(
                    name_span,
                    format!("the parameter `{parameter}` of a method of a type class needs a type"),
                ));
            };
            types.push(annotation.text);
        }
        let result = self
            .parse_optional_type_annotation(&[
                TokenMarker::Newline,
                TokenMarker::Semicolon,
                TokenMarker::RBrace,
                TokenMarker::Assign,
            ])?
            .ok_or_else(|| {
                Diagnostic::parse(name_span, "a method of a type class needs a result type")
            })?;
        if matches!(self.peek().kind, TokenKind::Assign) {
            return Err(Diagnostic::parse(
                self.peek().span,
                "a type class only declares its methods; each `instance` defines them",
            ));
        }
        Ok(TypeClassMethod {
            type_params,
            constraints,
            name,
            annotation: TypeAnnotation {
                text: format!("({}) => {}", types.join(", "), result.text),
                span: name_span.merge(result.span),
            },
        })
    }

    fn parse_instance_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (type_params, mut inline) = self.parse_optional_generic_param_names()?;
        let (class_name, class_span) = self.expect_identifier()?;
        let (for_type, for_type_annotation) = self.parse_instance_target_type()?;
        let constraints = if matches!(self.peek().kind, TokenKind::Where) {
            self.bump();
            if matches!(self.peek().kind, TokenKind::LBrace) {
                Vec::new()
            } else {
                self.parse_instance_constraints()?
            }
        } else {
            Vec::new()
        };
        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }

        let mut associated_types = Vec::new();
        let mut methods = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            if matches!(&self.peek().kind, TokenKind::Identifier(word) if word == "type") {
                let Expr::TypeAlias {
                    name,
                    type_params,
                    target,
                    span,
                } = self.parse_type_alias()?
                else {
                    unreachable!()
                };
                if !type_params.is_empty() || associated_types.iter().any(|(n, _)| n == &name) {
                    return Err(Diagnostic::parse(
                        span,
                        "duplicate or parameterized associated type",
                    ));
                }
                associated_types.push((name, *target));
                self.consume_separators();
                continue;
            }
            if matches!(self.peek().kind, TokenKind::At) {
                methods.push(self.parse_attributed_method()?);
                self.consume_separators();
                continue;
            }
            if !matches!(self.peek().kind, TokenKind::Def) {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `def` inside instance declaration",
                ));
            }
            methods.push(self.parse_method_declaration()?);
            self.consume_separators();
        }

        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };

        inline.extend(constraints);
        Ok(Expr::InstanceDeclaration {
            private_to: None,
            class_name: class_name.into(),
            for_type_annotation: Box::new(InstanceTarget {
                primitive: false,
                operator: None,
                type_params,
                associated_types,
                derived_at: None,
                name: for_type,
                annotation: for_type_annotation,
            }),
            constraints: inline.into(),
            methods: methods.into(),
            span: start.merge(class_span).merge(end),
        })
    }

    fn parse_extension_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span; // consume `extension`
        let (type_params, inline_constraints) = self.parse_optional_generic_param_names()?;

        match self.peek().kind {
            TokenKind::LParen => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `(` after `extension`")
                        .with_incomplete_input(),
                );
            }
            _ => {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `(` after `extension`",
                ));
            }
        }

        let (this_name, this_span) = self.expect_identifier()?;

        match self.peek().kind {
            TokenKind::Colon => {
                self.bump();
            }
            _ => {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `:` after extension receiver name",
                ));
            }
        }

        let annotation_start = self.index;
        let mut paren_depth = 1usize;
        let mut angle_depth = 0usize;
        while paren_depth > 0 {
            match self.peek().kind {
                TokenKind::LParen => {
                    paren_depth += 1;
                    self.bump();
                }
                TokenKind::RParen => {
                    if paren_depth == 1 && angle_depth == 0 {
                        break;
                    }
                    paren_depth = paren_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `)` to close extension receiver type",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    self.bump();
                }
            }
        }
        let annotation_end = self.index;
        if annotation_start == annotation_end {
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected receiver type annotation",
            ));
        }
        let annotation_span = self.tokens[annotation_start]
            .span
            .merge(self.tokens[annotation_end - 1].span);
        let receiver_type = TypeAnnotation {
            text: self.type_text(annotation_start, annotation_end)?,
            span: annotation_span,
        };

        match self.peek().kind {
            TokenKind::RParen => {
                self.bump();
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
        }

        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }

        let mut methods = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            if matches!(self.peek().kind, TokenKind::At) {
                methods.push(self.parse_attributed_method()?);
                methods.append(&mut self.default_values);
                self.consume_separators();
                continue;
            }
            let operator =
                matches!(&self.peek().kind, TokenKind::Identifier(name) if name=="operator");
            if operator {
                self.bump();
            }
            if !matches!(self.peek().kind, TokenKind::Def) {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `def` inside extension declaration",
                ));
            }
            let mut method = self.parse_function_declaration()?;
            if let Expr::DefDecl { details, .. } = &mut method {
                details.operator = operator;
            }
            methods.push(method);
            methods.append(&mut self.default_values);
            self.consume_separators();
        }

        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };

        for method in &mut methods {
            if let Expr::DefDecl { details, .. } = method {
                details.constraints.extend_from_slice(&inline_constraints);
            }
        }
        Ok(Expr::ExtensionDeclaration {
            private_to: None,
            type_params: type_params.into(),
            this_name: this_name.into(),
            receiver_type: receiver_type.into(),
            methods: methods.into(),
            span: start.merge(this_span).merge(end),
        })
    }

    fn parse_type_alias(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span; // consume `type`
        let (name, name_span) = self.expect_identifier()?;
        if !name.starts_with(char::is_uppercase) {
            return Err(Diagnostic::parse(
                name_span,
                "the name of a type begins with a capital letter",
            ));
        }
        let (type_params, constraints) = self.parse_optional_generic_param_names()?;
        if let Some(constraint) = constraints.first() {
            return Err(Diagnostic::parse(
                constraint.span,
                "another name of a type has no constraints; they stand where it is used",
            ));
        }
        if !matches!(self.peek().kind, TokenKind::Assign) {
            return Err(Diagnostic::parse(self.peek().span, "expected `=`"));
        }
        self.bump();
        while matches!(self.peek().kind, TokenKind::Newline) {
            self.bump();
        }
        let first = self.index;
        let mut depth = 0usize;
        loop {
            match self.peek().kind {
                TokenKind::LParen | TokenKind::Less | TokenKind::LBrace => depth += 1,
                TokenKind::RBrace | TokenKind::Newline | TokenKind::Semicolon if depth == 0 => {
                    break;
                }
                TokenKind::RParen | TokenKind::Greater | TokenKind::RBrace => {
                    depth = depth.saturating_sub(1);
                }
                TokenKind::Eof if depth == 0 => break,
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(self.peek().span, "unterminated type")
                        .with_incomplete_input());
                }
                _ => {}
            }
            self.bump();
        }
        if first == self.index {
            return Err(Diagnostic::parse(self.peek().span, "expected a type"));
        }
        let span = self.tokens[first]
            .span
            .merge(self.tokens[self.index - 1].span);
        let target = TypeAnnotation {
            text: self.type_text(first, self.index)?,
            span,
        };
        Ok(Expr::TypeAlias {
            name,
            type_params: type_params.into(),
            target: target.into(),
            span: start.merge(span),
        })
    }

    fn parse_enum_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span; // consume `enum`
        let (name, name_span) = self.expect_identifier()?;
        let (type_params, inline_constraints) = self.parse_optional_generic_param_names()?;

        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }

        let mut variants = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            // Each variant is introduced by `case`. We parse `case` as
            // an identifier rather than a dedicated keyword so user
            // code can still use `case` as a regular name elsewhere.
            match &self.peek().kind {
                TokenKind::Identifier(text) if text == "case" => {
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "expected `case` or `}`")
                            .with_incomplete_input(),
                    );
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `case` or `}`",
                    ));
                }
            }
            let (variant_name, mut variant_span) = self.expect_identifier()?;
            // Remembered so a pattern can name this constructor even when the
            // name does not start with an uppercase letter, which is how the
            // pattern parser otherwise tells a constructor from a binding.
            self.enum_variant_names.insert(variant_name.clone());
            let params = if matches!(self.peek().kind, TokenKind::LParen) {
                self.bump();
                let mut entries = Vec::new();
                self.consume_separators();
                if !matches!(self.peek().kind, TokenKind::RParen) {
                    loop {
                        let (field_name, _field_span) = self.expect_identifier()?;
                        match self.peek().kind {
                            TokenKind::Colon => {
                                self.bump();
                            }
                            _ => {
                                return Err(Diagnostic::parse(
                                    self.peek().span,
                                    "expected `:` after variant field name",
                                ));
                            }
                        }
                        let annotation = self.parse_variant_field_type()?;
                        entries.push((field_name, annotation));
                        self.consume_separators();
                        if matches!(self.peek().kind, TokenKind::Comma) {
                            self.bump();
                            self.consume_separators();
                            continue;
                        }
                        break;
                    }
                }
                match self.peek().kind {
                    TokenKind::RParen => {
                        variant_span = variant_span.merge(self.bump().span);
                    }
                    _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
                }
                entries
            } else {
                Vec::new()
            };
            variants.push(EnumVariant {
                name: variant_name,
                params,
                span: variant_span,
            });
            self.consume_separators();
        }

        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };

        Ok(Expr::EnumDeclaration {
            name,
            type_params: GenericParams::new(type_params, inline_constraints, vec![]),
            variants: variants.into(),
            span: start.merge(name_span).merge(end),
        })
    }

    /// Reads a single field's type annotation, stopping at `,` or `)`.
    /// Mirrors the simple-token capture used by
    /// `parse_extension_declaration` so the same nested generics rules
    /// apply.
    fn parse_variant_field_type(&mut self) -> Result<TypeAnnotation, Diagnostic> {
        let start_index = self.index;
        let mut paren_depth = 0usize;
        let mut angle_depth = 0usize;
        loop {
            match self.peek().kind {
                TokenKind::LParen => {
                    paren_depth += 1;
                    self.bump();
                }
                TokenKind::RParen => {
                    if paren_depth == 0 && angle_depth == 0 {
                        break;
                    }
                    paren_depth = paren_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Comma if paren_depth == 0 && angle_depth == 0 => break,
                // A `;` does not separate variant fields (use `,`); stop here
                // so it surfaces as a clean parse error instead of being
                // swallowed into a garbled type name like `Int;y:Int`.
                TokenKind::Semicolon if paren_depth == 0 && angle_depth == 0 => break,
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `)` to close variant field list",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    self.bump();
                }
            }
        }
        if start_index == self.index {
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected type annotation for variant field",
            ));
        }
        let span = self.tokens[start_index]
            .span
            .merge(self.tokens[self.index - 1].span);
        Ok(TypeAnnotation {
            text: self.type_text(start_index, self.index)?,
            span,
        })
    }

    fn parse_postfix_match(&mut self, scrutinee: Expr) -> Result<Expr, Diagnostic> {
        let start = self.bump().span; // consume `match`
        let scrutinee_span = scrutinee.span();
        match self.peek().kind {
            TokenKind::LBrace => {
                self.bump();
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        }
        let mut arms = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            // Each arm is introduced by `case`. We parse `case` as
            // an identifier so it doesn't collide with user names.
            match &self.peek().kind {
                TokenKind::Identifier(text) if text == "case" => {
                    self.bump();
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `case`")),
            }
            let patterns = self.parse_pattern()?;
            check_pattern_bindings(&patterns)?;
            let guard = if matches!(self.peek().kind, TokenKind::If) {
                self.bump();
                Some(self.parse_expression()?)
            } else {
                None
            };
            match self.peek().kind {
                TokenKind::FatArrow => {
                    self.bump();
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `=>`")),
            }
            let body = self.parse_expression()?;
            // `case 1 | 2 => body` is an arm for each of the patterns.
            for pattern in patterns {
                arms.push(MatchArm {
                    span: pattern.span().merge(body.span()),
                    pattern,
                    guard: guard.clone(),
                    body: body.clone(),
                });
            }
            self.consume_separators();
        }
        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };
        Ok(Expr::Match {
            scrutinee: Box::new(scrutinee),
            arms,
            span: start.merge(scrutinee_span).merge(end),
        })
    }

    /// One pattern, or several with `|` between them. Those inside a pattern
    /// make one of the whole for each: `Some(1 | 2)` is `Some(1) | Some(2)`.
    fn parse_pattern(&mut self) -> Result<Vec<Pattern>, Diagnostic> {
        let mut patterns = self.nested(Self::parse_pattern_itself)?;
        while matches!(self.peek().kind, TokenKind::Pipe) {
            self.bump();
            self.consume_separators();
            patterns.extend(self.nested(Self::parse_pattern_itself)?);
        }
        Ok(patterns)
    }

    fn parse_pattern_itself(&mut self) -> Result<Vec<Pattern>, Diagnostic> {
        let token = self.peek().clone();
        let only = match token.kind {
            TokenKind::True => {
                let span = self.bump().span;
                Ok(Pattern::LiteralBool { value: true, span })
            }
            TokenKind::False => {
                let span = self.bump().span;
                Ok(Pattern::LiteralBool { value: false, span })
            }
            TokenKind::Null => Ok(Pattern::LiteralNull {
                span: self.bump().span,
            }),
            TokenKind::Minus => {
                let start = self.bump().span;
                match self.peek().kind.clone() {
                    TokenKind::Int(value, _) => {
                        let int_span = self.bump().span;
                        Ok(Pattern::LiteralInt {
                            value: value.wrapping_neg(),
                            span: start.merge(int_span),
                        })
                    }
                    TokenKind::IntOutOfRange(magnitude, _) => {
                        let int_span = self.bump().span;
                        Ok(Pattern::LiteralInt {
                            value: negate_out_of_range_literal(magnitude, int_span)?,
                            span: start.merge(int_span),
                        })
                    }
                    _ => Err(Diagnostic::parse(
                        self.peek().span,
                        "expected integer literal after `-` in pattern",
                    )),
                }
            }
            TokenKind::Int(value, _) => {
                let span = self.bump().span;
                Ok(Pattern::LiteralInt { value, span })
            }
            TokenKind::String(text) => {
                let span = self.bump().span;
                Ok(Pattern::LiteralString { value: text, span })
            }
            TokenKind::Identifier(_) if self.record_ahead(self.index) => {
                return self.parse_record_pattern();
            }
            TokenKind::Identifier(name) => {
                let head_span = self.bump().span;
                if name == "_" {
                    return Ok(vec![Pattern::Wildcard { span: head_span }]);
                }
                // A constructor pattern is spelled with a leading capital.
                // A name that was declared as an enum variant is one whatever
                // it is spelled like, which is what lets generated code use
                // the `__`-prefixed convention used for synthesized names.
                let starts_upper = name
                    .chars()
                    .next()
                    .map(|c| c.is_ascii_uppercase())
                    .unwrap_or(false);
                if starts_upper || self.enum_variant_names.contains(&name) {
                    let (args, end_span) = if matches!(self.peek().kind, TokenKind::LParen) {
                        self.parse_pattern_arguments()?
                    } else {
                        (Vec::new(), head_span)
                    };
                    let span = head_span.merge(end_span);
                    return each_combination(args, span, |args| Pattern::Constructor {
                        name: name.clone(),
                        args,
                        span,
                    });
                } else {
                    Ok(Pattern::Variable {
                        name,
                        span: head_span,
                    })
                }
            }
            TokenKind::LParen => {
                let start = self.bump().span;
                let mut parts = Vec::new();
                loop {
                    self.consume_separators();
                    if !parts.is_empty() && matches!(self.peek().kind, TokenKind::RParen) {
                        break;
                    }
                    parts.push(self.parse_pattern()?);
                    self.consume_separators();
                    if !matches!(self.peek().kind, TokenKind::Comma) {
                        break;
                    }
                    self.bump();
                }
                let span = start.merge(self.peek().span);
                self.expect_rparen()?;
                if parts.len() == 1 {
                    return Ok(parts.remove(0));
                }
                let name = tuple_name(parts.len(), span)?;
                return each_combination(parts, span, |args| Pattern::Constructor {
                    name: name.clone(),
                    args,
                    span,
                });
            }
            TokenKind::LBracket => return self.parse_list_pattern(),
            TokenKind::Hash => {
                let start = self.bump().span;
                let (name, _) = self.expect_identifier()?;
                if !matches!(self.peek().kind, TokenKind::LParen) {
                    return Err(Diagnostic::parse(self.peek().span, "expected `(`"));
                }
                let (args, end) = self.parse_pattern_arguments()?;
                let span = start.merge(end);
                return each_combination(args, span, |args| Pattern::Constructor {
                    name: format!("{RECORD_PATTERN}{name}"),
                    args,
                    span,
                });
            }
            _ => Err(Diagnostic::parse(token.span, "expected a pattern")),
        };
        only.map(|pattern| vec![pattern])
    }

    /// The patterns in the parentheses behind a constructor, and the span of the
    /// closing one.
    fn parse_pattern_arguments(&mut self) -> Result<(Vec<Vec<Pattern>>, Span), Diagnostic> {
        self.bump();
        let mut args = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RParen) {
            args.push(self.parse_pattern()?);
            self.consume_separators();
            if !matches!(self.peek().kind, TokenKind::Comma) {
                break;
            }
            self.bump();
            self.consume_separators();
        }
        if !matches!(self.peek().kind, TokenKind::RParen) {
            return Err(Diagnostic::parse(self.peek().span, "expected `)`"));
        }
        Ok((args, self.bump().span))
    }

    /// `Point { x = 0; y }`: the fields named here, where `y` alone stands for
    /// `y = y`. The others can be anything.
    fn parse_record_pattern(&mut self) -> Result<Vec<Pattern>, Diagnostic> {
        let (name, start) = self.expect_identifier()?;
        let mut fields = Vec::new();
        let mut seen = klassic_span::collections::HashSet::default();
        let end = self.parse_record_fields(|parser| {
            let (field, at) = parser.expect_identifier()?;
            // In `Point { x; x }` the repeated field is the more specific error.
            if !seen.insert(field.clone()) {
                return Err(Diagnostic::parse(
                    at,
                    format!("the field `{field}` is here twice"),
                ));
            }
            let values = if matches!(parser.peek().kind, TokenKind::Assign) {
                parser.bump();
                parser.consume_separators();
                parser.parse_pattern()?
            } else {
                vec![Pattern::Variable {
                    name: field.clone(),
                    span: at,
                }]
            };
            fields.push(
                values
                    .into_iter()
                    .map(|value| Pattern::Field {
                        name: field.clone(),
                        span: at.merge(value.span()),
                        value: Box::new(value),
                    })
                    .collect(),
            );
            Ok(())
        })?;
        let span = start.merge(end);
        each_combination(fields, span, |args| Pattern::Constructor {
            name: format!("{RECORD_PATTERN}{name}"),
            args,
            span,
        })
    }

    /// What stands in the braces of `Point { x = 1; y = 2 }`, and the span of
    /// the closing one. A line end, `;` or `,` divides the fields.
    fn parse_record_fields(
        &mut self,
        mut parse_field: impl FnMut(&mut Self) -> Result<(), Diagnostic>,
    ) -> Result<Span, Diagnostic> {
        self.bump();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBrace) {
            parse_field(self)?;
            let mut divided = self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
                divided = true;
            }
            match self.peek().kind {
                TokenKind::RBrace => break,
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                    );
                }
                TokenKind::Colon => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "the fields of a record get their values by `=`: `Point { x = 1; y = 2 }`",
                    ));
                }
                _ if !divided => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `;` or `}` behind the field of a record",
                    ));
                }
                _ => {}
            }
        }
        Ok(self.bump().span)
    }

    /// Whether the token `at` begins `Point { x = 1 }`. A `{` right behind the
    /// name of a type means nothing else, but `{ x => ... }` is a lambda for a
    /// constructor.
    fn record_ahead(&self, at: usize) -> bool {
        let kind = |at: usize| self.tokens.get(at).map(|token| &token.kind);
        let Some(TokenKind::Identifier(name)) = kind(at) else {
            return false;
        };
        if !(name.starts_with(char::is_uppercase) || self.record_names.contains(name))
            || !matches!(kind(at + 1), Some(TokenKind::LBrace))
            || self.brace_lambda_at(at + 1)
        {
            return false;
        }
        let mut first = at + 2;
        while matches!(kind(first), Some(TokenKind::Newline)) {
            first += 1;
        }
        match kind(first) {
            Some(TokenKind::RBrace | TokenKind::Eof) => true,
            Some(TokenKind::Identifier(_)) => matches!(
                kind(first + 1),
                Some(
                    TokenKind::Assign
                        | TokenKind::Colon
                        | TokenKind::Comma
                        | TokenKind::Semicolon
                        | TokenKind::Newline
                        | TokenKind::RBrace
                        | TokenKind::Eof
                )
            ),
            _ => false,
        }
    }

    /// Whether the token `at` begins a tuple or a record of names to take a
    /// value apart with.
    fn parts_ahead(&self, at: usize) -> bool {
        matches!(
            self.tokens.get(at).map(|token| &token.kind),
            Some(TokenKind::LParen | TokenKind::Hash)
        ) || self.record_ahead(at)
    }

    /// The lexer reads `...` as three dots.
    fn expect_ellipsis(&mut self) -> Result<(), Diagnostic> {
        for _ in 0..3 {
            if !matches!(self.peek().kind, TokenKind::Dot) {
                return Err(Diagnostic::parse(self.peek().span, "expected `...`"));
            }
            self.bump();
        }
        Ok(())
    }

    /// `[]`, `[a, b]` for a list of just these elements, or `[a, ...rest]`
    /// with the elements that follow. As in a list, commas may be left out.
    fn parse_list_pattern(&mut self) -> Result<Vec<Pattern>, Diagnostic> {
        let start = self.bump().span;
        let mut elements = Vec::new();
        let mut rest = None;
        loop {
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::RBracket) {
                break;
            }
            if rest.is_some() {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `]`: nothing can follow the rest of a list",
                ));
            }
            if matches!(self.peek().kind, TokenKind::Dot) {
                self.expect_ellipsis()?;
                let (name, span) = self.expect_identifier()?;
                rest = Some(if name == "_" {
                    Pattern::Wildcard { span }
                } else {
                    Pattern::Variable { name, span }
                });
            } else {
                elements.push(self.parse_pattern()?);
            }
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
            }
        }
        let span = start.merge(self.bump().span);
        let end = rest.unwrap_or(Pattern::Constructor {
            name: EMPTY_LIST_PATTERN.to_string(),
            args: Vec::new(),
            span,
        });
        each_combination(elements, span, |elements| {
            elements
                .into_iter()
                .rev()
                .fold(end.clone(), |tail, head| Pattern::Constructor {
                    name: LIST_PATTERN.to_string(),
                    args: vec![head, tail],
                    span,
                })
        })
    }

    fn parse_proof_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.peek().span;
        let trusted = if matches!(self.peek().kind, TokenKind::Trust) {
            self.bump();
            match self.peek().kind {
                TokenKind::Theorem => {
                    self.bump();
                    true
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(self.peek().span, "expected `theorem`")
                        .with_incomplete_input());
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `theorem`")),
            }
        } else {
            false
        };

        if matches!(self.peek().kind, TokenKind::Axiom) {
            let axiom_span = self.bump().span;
            let (name, name_span) = self.expect_identifier()?;
            let (params, param_annotations) = if matches!(self.peek().kind, TokenKind::LParen) {
                self.parse_parameter_list()?
            } else {
                (Vec::new(), Vec::new())
            };
            match self.peek().kind {
                TokenKind::Colon => {
                    self.bump();
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `:`")),
            }
            let (proposition, prop_span) = self.parse_braced_proposition()?;
            return Ok(Expr::AxiomDeclaration {
                name: name.into(),
                params: params.into(),
                param_annotations: param_annotations.into(),
                proposition: Box::new(proposition),
                span: start.merge(axiom_span).merge(name_span).merge(prop_span),
            });
        }

        if !trusted {
            match self.peek().kind {
                TokenKind::Theorem => {
                    self.bump();
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `theorem`")),
            }
        }

        let (name, name_span) = self.expect_identifier()?;
        let (params, param_annotations) = if matches!(self.peek().kind, TokenKind::LParen) {
            self.parse_parameter_list()?
        } else {
            (Vec::new(), Vec::new())
        };
        match self.peek().kind {
            TokenKind::Colon => {
                self.bump();
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `:`")),
        }
        let (proposition, prop_span) = self.parse_braced_proposition()?;
        self.expect_assign()?;
        let body = self.parse_expression()?;
        Ok(Expr::TheoremDeclaration {
            name: name.into(),
            params: params.into(),
            param_annotations: param_annotations.into(),
            proposition: Box::new(proposition),
            body: Box::new(body.clone()),
            trusted,
            span: start.merge(name_span).merge(prop_span).merge(body.span()),
        })
    }

    fn parse_peg_rule_block(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let brace_start = match self.peek().kind {
            TokenKind::LBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        };

        let mut depth = 1usize;
        let mut end = brace_start;
        while depth > 0 {
            match self.peek().kind {
                TokenKind::LBrace => {
                    end = self.bump().span;
                    depth += 1;
                }
                TokenKind::RBrace => {
                    end = self.bump().span;
                    depth -= 1;
                }
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                    );
                }
                _ => {
                    end = self.bump().span;
                }
            }
        }

        Ok(Expr::PegRuleBlock {
            span: start.merge(end),
        })
    }

    fn parse_braced_proposition(&mut self) -> Result<(Expr, Span), Diagnostic> {
        let start = match self.peek().kind {
            TokenKind::LBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `{`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `{`")),
        };
        let expressions = self.parse_sequence_until(|kind| matches!(kind, TokenKind::RBrace))?;
        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };
        let span = start.merge(end);
        let expr = if expressions.len() == 1 {
            expressions
                .into_iter()
                .next()
                .expect("single expression exists")
        } else {
            Expr::Block { expressions, span }
        };
        Ok((expr, span))
    }

    /// Take the word `private` in front of a definition. Everywhere else it is
    /// a name like any other.
    fn parse_private(&mut self) -> Result<bool, Diagnostic> {
        if !matches!(&self.peek().kind, TokenKind::Identifier(name) if name == "private") {
            return Ok(false);
        }
        let next = self.tokens.get(self.index + 1).map(|token| &token.kind);
        match next {
            Some(TokenKind::Def | TokenKind::Val | TokenKind::Mutable) => {}
            Some(
                TokenKind::Record
                | TokenKind::Enum
                | TokenKind::TypeClass
                | TokenKind::Instance
                | TokenKind::Extension
                | TokenKind::At,
            ) => {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "`private` goes right before `def`, `val` or `mutable`",
                ));
            }
            _ => return Ok(false),
        }
        let at = self.bump().span;
        if self.blocks != 1 {
            return Err(Diagnostic::parse(
                at,
                "a definition inside a block is not seen outside of it; `private` is for \
                 those of the module",
            ));
        }
        self.visibility.note_private(at);
        Ok(true)
    }

    fn parse_module_header(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (name, name_span) = self.parse_identifier_path()?;
        Ok(Expr::ModuleHeader {
            name: name.into(),
            private: Few::new(),
            private_at: Few::new(),
            hidden: Few::new(),
            span: start.merge(name_span),
        })
    }

    fn parse_import_expression(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (path, mut span) = self.parse_identifier_path()?;
        let alias = if matches!(self.peek().kind, TokenKind::As) {
            let as_span = self.bump().span;
            let (alias, alias_span) = self.expect_identifier()?;
            span = span.merge(as_span).merge(alias_span);
            Some(alias)
        } else {
            None
        };
        // `import foo.*` is a wildcard attempt — `*` is not an identifier, so
        // without this it would leave a stray `*` and report "expected a
        // newline". Give the same hint as the `import foo._` form.
        if matches!(self.peek().kind, TokenKind::Dot)
            && matches!(
                self.tokens.get(self.index + 1).map(|token| &token.kind),
                Some(TokenKind::Star)
            )
        {
            self.bump();
            let star = self.bump().span;
            return Err(Diagnostic::parse(
                star,
                format!(
                    "wildcard imports are not supported; list the members explicitly, \
                     e.g. `import {path}.{{a, b}}`"
                ),
            ));
        }
        let (members, excludes) = if matches!(self.peek().kind, TokenKind::Dot)
            && matches!(
                self.tokens.get(self.index + 1).map(|token| &token.kind),
                Some(TokenKind::LBrace)
            ) {
            let dot_span = self.bump().span;
            let brace_start = self.bump().span;
            let mut members = Vec::new();
            let mut excludes = Vec::new();
            self.consume_separators();
            if !matches!(self.peek().kind, TokenKind::RBrace) {
                loop {
                    let (member, member_span) = self.expect_identifier()?;
                    span = span.merge(dot_span).merge(brace_start).merge(member_span);
                    if matches!(self.peek().kind, TokenKind::FatArrow) {
                        let arrow_span = self.bump().span;
                        let (hidden, hidden_span) = self.expect_identifier()?;
                        if hidden != "_" {
                            return Err(Diagnostic::parse(hidden_span, "expected `_`"));
                        }
                        span = span.merge(arrow_span).merge(hidden_span);
                        excludes.push(member);
                    } else {
                        members.push(member);
                    }
                    self.consume_separators();
                    if matches!(self.peek().kind, TokenKind::Comma) {
                        self.bump();
                        self.consume_separators();
                        continue;
                    }
                    break;
                }
            }
            let brace_end = match self.peek().kind {
                TokenKind::RBrace => self.bump().span,
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                    );
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
            };
            span = span.merge(dot_span).merge(brace_start).merge(brace_end);
            ((!members.is_empty()).then_some(members), excludes)
        } else {
            (None, Vec::new())
        };

        Ok(Expr::Import {
            path: path.into(),
            alias: alias.map(Box::new),
            members: members.map(Box::new),
            excludes: excludes.into(),
            span: start.merge(span),
        })
    }

    fn parse_variable_declaration(&mut self, mutable: bool) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (name, name_span) = self.expect_identifier()?;
        let annotation = self.parse_optional_type_annotation(&[TokenMarker::Assign])?;
        self.expect_assign()?;
        let value = self.parse_expression()?;
        Ok(Expr::VarDecl {
            mutable,
            name,
            annotation: annotation.map(Box::new),
            span: start.merge(value.span()).merge(name_span),
            value: Box::new(value),
        })
    }

    /// `val (a, b) = value` or `val #Point(x, y) = value`: the value under a name nobody can write, and
    /// each part.
    fn parse_parts_declaration(&mut self, into: &mut Vec<Expr>) -> Result<(), Diagnostic> {
        let mutable = matches!(self.peek().kind, TokenKind::Mutable);
        let start = self.bump().span;
        let binding = self.parse_binding()?;
        let annotation = self.parse_optional_type_annotation(&[TokenMarker::Assign])?;
        self.expect_assign()?;
        let value = self.parse_expression()?;
        let mut parts = Vec::new();
        let name = self.bound_name(binding, &mut parts);
        into.push(Expr::VarDecl {
            mutable: false,
            name,
            annotation: annotation.map(Box::new),
            span: start.merge(value.span()),
            value: Box::new(value),
        });
        for (whole, pattern) in &parts {
            into.extend(declare_parts(whole, pattern, mutable));
        }
        Ok(())
    }

    /// A name, or a tuple or a record of names to take a value apart with.
    fn parse_binding(&mut self) -> Result<Binding, Diagnostic> {
        if !self.parts_ahead(self.index) {
            if self.peek().kind == TokenKind::LBracket {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "a list cannot be taken apart here, since its length is not known: write \
                     `xs match { case [a, b] => ...; case _ => ... }` or `xs[0]`",
                ));
            }
            let (name, span) = self.expect_identifier()?;
            return Ok(Binding::Name(name, span));
        }
        fn check(pattern: &Pattern) -> Result<(), Diagnostic> {
            match pattern {
                Pattern::Constructor { name, args, .. }
                    if is_tuple_name(name) || name.starts_with(RECORD_PATTERN) =>
                {
                    args.iter().try_for_each(check)
                }
                Pattern::Field { value, .. } => check(value),
                Pattern::Variable { .. } | Pattern::Wildcard { .. } => Ok(()),
                other => Err(Diagnostic::parse(
                    other.span(),
                    "only names, and tuples and records of names, can stand here; use `match`",
                )),
            }
        }
        let mut patterns = self.parse_pattern()?;
        patterns.iter().try_for_each(check)?;
        let pattern = patterns.remove(0);
        if let Some(other) = patterns.first() {
            return Err(Diagnostic::parse(
                other.span(),
                "only names, and tuples and records of names, can stand here; use `match`",
            ));
        }
        check_pattern_bindings(std::slice::from_ref(&pattern))?;
        Ok(Binding::Parts(pattern))
    }

    /// The name of the variable that holds what `binding` stands for. One to
    /// take apart is added to `parts`.
    fn bound_name(&self, binding: Binding, parts: &mut Vec<(String, Pattern)>) -> String {
        match binding {
            Binding::Name(name, _) => name,
            Binding::Parts(pattern) => {
                // Top-level bindings belong to the file even when the parser
                // receives spans shifted into a combined source view.
                let offset =
                    pattern.span().start - self.definition_start.unwrap_or(self.source_start);
                let name = format!("__whole_{offset}");
                parts.push((name.clone(), pattern));
                name
            }
        }
    }

    /// A `def` of an instance.
    fn parse_method_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let method = self.parse_function_declaration()?;
        match self.default_values.first() {
            Some(value) => Err(Diagnostic::parse(
                value.span(),
                "a method of an instance cannot have default arguments",
            )),
            None => Ok(method),
        }
    }

    fn parse_function_declaration(&mut self) -> Result<Expr, Diagnostic> {
        // Nested definitions share the parent's lexical scope.
        let outer = self.definition_start;
        self.definition_start = outer.or(Some(self.peek().span.start));
        let result = self.parse_function_contents();
        self.definition_start = outer;
        result
    }

    fn parse_function_contents(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let (name, name_span) = self.expect_identifier()?;
        let (type_params, inline_constraints) = self.parse_optional_generic_param_names()?;
        self.expect_lparen()?;
        let Parameters {
            names: params,
            annotations: param_annotations,
            parts,
            defaults,
        } = self.parse_parameters()?;
        let return_annotation =
            self.parse_optional_type_annotation(&[TokenMarker::Assign, TokenMarker::Where])?;
        let mut constraints = self.parse_optional_constraints()?;
        // Merge inline `<Show 'a>` constraints with any explicit
        // `where Show<'a>` constraints — they live in the same list.
        for c in inline_constraints {
            constraints.push(c);
        }
        self.expect_assign()?;
        let (body, used) = self.parse_body(ExitScopeKind::Function, Self::parse_expression)?;
        let body = with_parts(parts, exit_target(ExitKind::Return, &used, body));
        self.default_values = defaults
            .into_iter()
            .map(|(position, value)| {
                let annotation = param_annotations[position].clone();
                default_value(&name, position, &type_params, annotation, value)
            })
            .collect();
        Ok(Expr::DefDecl {
            name,
            details: Box::new(DefDetails {
                operator: false,
                evidence_owner: None,
                type_params,
                constraints,
                params,
                param_annotations,
                return_annotation,
                deprecated: None,
                test: false,
            }),
            span: start.merge(name_span).merge(body.span()),
            body: Box::new(body),
        })
    }

    /// `extern "library" def name(a: Long, ..., b: String): Int`, optionally
    /// followed by `= "symbol"`: a function of a C library. It becomes a
    /// `def` whose body is a call of `__extern`, which names the library,
    /// the symbol and the C types.
    fn parse_extern_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let TokenKind::String(library) = self.peek().kind.clone() else {
            unreachable!("the caller saw the library's name");
        };
        self.bump();
        if !matches!(self.peek().kind, TokenKind::Def) {
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected `def` after the library of an `extern`",
            ));
        }
        self.bump();
        let (name, name_span) = self.expect_identifier()?;
        self.expect_lparen()?;
        let mut params = Vec::new();
        let mut param_annotations = Vec::new();
        let mut signature = String::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RParen) {
            if matches!(self.peek().kind, TokenKind::Dot) && !signature.contains('.') {
                // `...`: C declares the parameters that follow only so.
                for _ in 0..3 {
                    if !matches!(self.peek().kind, TokenKind::Dot) {
                        return Err(Diagnostic::parse(self.peek().span, "expected `...`"));
                    }
                    self.bump();
                }
                signature.push('.');
            } else {
                let (param, param_span) = self.expect_identifier()?;
                let annotation = self
                    .parse_optional_type_annotation(&[TokenMarker::Comma, TokenMarker::RParen])?;
                let Some(ty) = annotation.as_ref().and_then(|a| extern_type(&a.text)) else {
                    return Err(Diagnostic::parse(
                        param_span,
                        "a parameter of an `extern` needs a number type, String, a record or a function of numbers",
                    ));
                };
                signature.push_str(&ty);
                params.push(param);
                param_annotations.push(annotation);
            }
            self.consume_separators();
            if !matches!(self.peek().kind, TokenKind::Comma) {
                break;
            }
            self.bump();
            self.consume_separators();
        }
        self.expect_rparen()?;
        let return_annotation = self.parse_optional_type_annotation(&[
            TokenMarker::Assign,
            TokenMarker::Newline,
            TokenMarker::Semicolon,
        ])?;
        let result = return_annotation.as_ref().and_then(|a| {
            let text = a.text.trim();
            match text {
                "Unit" => Some("v".to_owned()),
                "String?" => Some("S".to_owned()),
                _ => extern_type(text).filter(|ty| !ty.starts_with('(')),
            }
        });
        let Some(result) = result else {
            return Err(Diagnostic::parse(
                name_span,
                "an `extern` needs a result type: Unit, a number type, String or a record",
            ));
        };
        signature.push('>');
        signature.push_str(&result);
        let mut symbol = name.clone();
        let mut end = name_span;
        if matches!(self.peek().kind, TokenKind::Assign) {
            self.bump();
            let TokenKind::String(text) = self.peek().kind.clone() else {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected the symbol's name as a string",
                ));
            };
            end = self.bump().span;
            symbol = text;
        }
        let span = start.merge(end);
        let text = |value: String| Expr::String { value, span };
        let mut arguments = vec![text(library), text(symbol), text(signature)];
        arguments.extend(params.iter().map(|param| Expr::Identifier {
            name: param.clone(),
            span,
        }));
        let body = Expr::Call {
            type_args: Default::default(),
            callee: Box::new(Expr::Identifier {
                name: "__extern".to_string(),
                span,
            }),
            arguments,
            span,
        };
        Ok(Expr::DefDecl {
            name,
            details: Box::new(DefDetails {
                operator: false,
                evidence_owner: None,
                type_params: Vec::new(),
                constraints: Vec::new(),
                params,
                param_annotations,
                return_annotation,
                deprecated: None,
                test: false,
            }),
            span,
            body: Box::new(body),
        })
    }

    /// Attributes, `@test` or `@deprecated` or `@deprecated("message")`,
    /// followed by a `def`.
    fn parse_attributed_declaration(&mut self) -> Result<Expr, Diagnostic> {
        let mut message = None;
        let mut test_at = None;
        let mut last = String::new();
        while matches!(self.peek().kind, TokenKind::At) {
            let at = self.bump().span;
            let (name, name_span) = self.expect_identifier()?;
            match name.as_str() {
                "test" => test_at = Some(at.merge(name_span)),
                "deprecated" => message = Some(self.parse_deprecation_message()?),
                _ => {
                    return Err(Diagnostic::parse(
                        at.merge(name_span),
                        format!("unknown attribute `@{name}`: there are `@test` and `@deprecated`"),
                    ));
                }
            }
            self.consume_separators();
            last = name;
        }
        if !matches!(self.peek().kind, TokenKind::Def) {
            return Err(Diagnostic::parse(
                self.peek().span,
                format!("expected `def` after `@{last}`"),
            ));
        }
        let mut decl = self.parse_function_declaration()?;
        if let Expr::DefDecl { details, .. } = &mut decl {
            let DefDetails {
                deprecated,
                test,
                params,
                ..
            } = &mut **details;
            *deprecated = message;
            *test = test_at.is_some();
            if let Some(at) = test_at
                && !params.is_empty()
            {
                return Err(Diagnostic::parse(at, "a `@test` takes no parameters"));
            }
        }
        Ok(decl)
    }

    /// The `("message")` that may follow `@deprecated`.
    fn parse_deprecation_message(&mut self) -> Result<String, Diagnostic> {
        if !matches!(self.peek().kind, TokenKind::LParen) {
            return Ok(String::new());
        }
        self.bump();
        let TokenKind::String(message) = self.peek().kind.clone() else {
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected a string literal message in `@deprecated(...)`",
            ));
        };
        self.bump();
        if !matches!(self.peek().kind, TokenKind::RParen) {
            return Err(Diagnostic::parse(self.peek().span, "expected `)`"));
        }
        self.bump();
        Ok(message)
    }

    /// The attributed `def` of an extension or an instance.
    fn parse_attributed_method(&mut self) -> Result<Expr, Diagnostic> {
        let at = self.peek().span;
        let method = self.parse_attributed_declaration()?;
        if matches!(&method, Expr::DefDecl { details, .. } if details.test) {
            return Err(Diagnostic::parse(at, "a method cannot be a `@test`"));
        }
        Ok(method)
    }

    fn parse_if_expression(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        self.expect_lparen_hinted(
            "expected `(`: Klassic wraps an `if` condition in parentheses — `if(cond) { ... }`",
        )?;
        let condition = self.parse_expression()?;
        self.expect_rparen()?;
        let then_branch = self.parse_branch_expression()?;
        let mut span = start.merge(condition.span()).merge(then_branch.span());
        // Allow `else` at the start of a continuation line: peek past
        // newline tokens, and only consume them when an `else` actually
        // follows — otherwise the newline still terminates the `if`
        // expression as before. `else` can never start a statement, so
        // this lookahead cannot steal one.
        let mut lookahead = self.index;
        while matches!(
            self.tokens.get(lookahead).map(|token| &token.kind),
            Some(TokenKind::Newline)
        ) {
            lookahead += 1;
        }
        let else_follows = matches!(
            self.tokens.get(lookahead).map(|token| &token.kind),
            Some(TokenKind::Else)
        );
        let else_branch = if else_follows {
            while matches!(self.peek().kind, TokenKind::Newline) {
                self.bump();
            }
            let else_token = self.bump().span;
            let branch = self.parse_branch_expression()?;
            span = span.merge(else_token).merge(branch.span());
            Some(Box::new(branch))
        } else {
            None
        };
        Ok(Expr::If {
            condition: Box::new(condition),
            then_branch: Box::new(then_branch),
            else_branch,
            span,
        })
    }

    fn parse_while_expression(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        self.expect_lparen_hinted(
            "expected `(`: Klassic wraps a `while` condition in parentheses — `while(cond) { ... }`",
        )?;
        let condition = self.parse_expression()?;
        self.expect_rparen()?;
        let (body, used) = self.parse_body(ExitScopeKind::Loop, Self::parse_branch_expression)?;
        let whole = Expr::While {
            span: start.merge(condition.span()).merge(body.span()),
            condition: Box::new(condition),
            body: Box::new(exit_target(ExitKind::Continue, &used, body)),
        };
        Ok(exit_target(ExitKind::Break, &used, whole))
    }

    fn parse_foreach_expression(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        self.expect_lparen_hinted(
            "expected `(`: Klassic wraps a `foreach` binding in parentheses — `foreach(x in xs) { ... }`",
        )?;
        let mut parts = Vec::new();
        let binding = self.parse_binding()?;
        let binding_span = match &binding {
            Binding::Name(_, span) => *span,
            Binding::Parts(pattern) => pattern.span(),
        };
        let binding = self.bound_name(binding, &mut parts);
        match self.peek().kind {
            TokenKind::In => {
                self.bump();
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `in`")),
        }
        let iterable = self.parse_expression()?;
        self.expect_rparen()?;
        let (body, used) = self.parse_body(ExitScopeKind::Loop, Self::parse_branch_expression)?;
        let whole = Expr::Foreach {
            binding,
            span: start
                .merge(binding_span)
                .merge(iterable.span())
                .merge(body.span()),
            iterable: Box::new(iterable),
            body: Box::new(with_parts(
                parts,
                exit_target(ExitKind::Continue, &used, body),
            )),
        };
        Ok(exit_target(ExitKind::Break, &used, whole))
    }

    fn parse_branch_expression(&mut self) -> Result<Expr, Diagnostic> {
        self.nested(|parser| match parser.peek().kind {
            TokenKind::LBrace => parser.parse_primary(),
            _ => parser.parse_expression(),
        })
    }

    fn parse_assignment(&mut self) -> Result<Expr, Diagnostic> {
        let lhs = self.parse_ternary()?;
        let operator = match self.peek().kind {
            TokenKind::Assign => Some(None),
            TokenKind::PlusEqual => Some(Some(BinaryOp::Add)),
            TokenKind::MinusEqual => Some(Some(BinaryOp::Subtract)),
            TokenKind::StarEqual => Some(Some(BinaryOp::Multiply)),
            TokenKind::SlashEqual => Some(Some(BinaryOp::Divide)),
            TokenKind::PercentEqual => Some(Some(BinaryOp::Remainder)),
            _ => None,
        };

        let Some(compound) = operator else {
            return Ok(lhs);
        };

        let token_span = self.bump().span;
        if let Some((array, at, span)) = indexed_element(&lhs) {
            self.consume_separators();
            let value = self.parse_assignment_rhs()?;
            return Ok(assign_element(array, at, compound, value, span));
        }
        let Expr::Identifier {
            name,
            span: name_span,
        } = lhs
        else {
            return Err(Diagnostic::parse(
                token_span,
                "left-hand side of assignment must be an identifier or an array element",
            ));
        };
        self.consume_separators();
        let rhs = self.parse_assignment_rhs()?;
        let value = match compound {
            None => rhs,
            Some(op) => Expr::Binary {
                span: name_span.merge(rhs.span()).merge(token_span),
                lhs: Box::new(Expr::Identifier {
                    name: name.clone(),
                    span: name_span,
                }),
                op,
                rhs: Box::new(rhs),
            },
        };

        Ok(Expr::Assign {
            span: name_span.merge(value.span()).merge(token_span),
            name,
            value: Box::new(value),
        })
    }

    /// The right-hand side of an assignment. `if`, `while` and `foreach` are
    /// expressions everywhere else in the language, so they are expressions
    /// here too; `parse_assignment` alone descends past the keyword handlers
    /// and reports "expected an expression" at the `if`.
    fn parse_assignment_rhs(&mut self) -> Result<Expr, Diagnostic> {
        match self.peek().kind {
            TokenKind::If => self.parse_if_expression(),
            TokenKind::While => self.parse_while_expression(),
            TokenKind::Foreach => self.parse_foreach_expression(),
            _ => self.parse_assignment(),
        }
    }

    /// The body of a loop, a function or a lambda, and which exits it uses.
    fn parse_body(
        &mut self,
        kind: ExitScopeKind,
        parse: impl FnOnce(&mut Self) -> Result<Expr, Diagnostic>,
    ) -> Result<(Expr, Vec<ExitKind>), Diagnostic> {
        let depth = self.exits.len();
        self.exits.push(ExitScope {
            kind,
            used: Vec::new(),
        });
        let body = parse(self);
        // An attempt that failed inside may be parsed in another way.
        self.exits.truncate(depth + 1);
        let used = self.exits.pop().map_or(Vec::new(), |scope| scope.used);
        Ok((body?, used))
    }

    fn parse_lambda_body(&mut self) -> Result<Expr, Diagnostic> {
        let (body, _) = self.parse_body(ExitScopeKind::Lambda, Self::parse_expression)?;
        Ok(body)
    }

    /// `break`, `continue`, `return` or `return value`.
    fn parse_exit(&mut self) -> Result<Expr, Diagnostic> {
        let token = self.bump().clone();
        let (kind, wanted, outside) = match token.kind {
            TokenKind::Break => (ExitKind::Break, ExitScopeKind::Loop, "a loop"),
            TokenKind::Continue => (ExitKind::Continue, ExitScopeKind::Loop, "a loop"),
            _ => (ExitKind::Return, ExitScopeKind::Function, "a `def`"),
        };
        let keyword = kind.keyword();
        // `return` passes the loops around it; nothing passes a lambda.
        let around = self
            .exits
            .iter_mut()
            .rev()
            .find(|scope| scope.kind != ExitScopeKind::Loop || wanted == ExitScopeKind::Loop);
        match around {
            Some(scope) if scope.kind == wanted => {
                if !scope.used.contains(&kind) {
                    scope.used.push(kind);
                }
            }
            Some(scope) if scope.kind == ExitScopeKind::Lambda => {
                return Err(Diagnostic::parse(
                    token.span,
                    match kind {
                        ExitKind::Return => format!(
                            "`{keyword}` cannot leave a lambda; its value is its last \
                             expression, and a `def` in its place can use `return`"
                        ),
                        _ => format!("`{keyword}` cannot leave a lambda"),
                    },
                ));
            }
            _ => {
                return Err(Diagnostic::parse(
                    token.span,
                    format!("`{keyword}` outside of {outside}"),
                ));
            }
        }
        let alone = kind != ExitKind::Return
            || self.finally_block(self.index)
            || matches!(
                self.peek().kind,
                TokenKind::Newline
                    | TokenKind::Semicolon
                    | TokenKind::RBrace
                    | TokenKind::RParen
                    | TokenKind::Else
                    | TokenKind::Cleanup
                    | TokenKind::Eof
            );
        let value = if alone {
            Expr::Unit { span: token.span }
        } else {
            self.parse_expression()?
        };
        Ok(Expr::Exit {
            kind,
            span: token.span.merge(value.span()),
            value: Box::new(value),
        })
    }

    fn parse_ternary(&mut self) -> Result<Expr, Diagnostic> {
        let condition = self.parse_logical_or()?;
        if !matches!(self.peek().kind, TokenKind::Then) {
            return Ok(condition);
        }
        let then_token = self.bump().span;
        let then_branch = self.parse_expression()?;
        if !matches!(self.peek().kind, TokenKind::Else) {
            return Err(Diagnostic::parse(self.peek().span, "expected `else`"));
        }
        let else_token = self.bump().span;
        let else_branch = self.parse_expression()?;
        Ok(Expr::If {
            span: condition
                .span()
                .merge(then_token)
                .merge(then_branch.span())
                .merge(else_token)
                .merge(else_branch.span()),
            condition: Box::new(condition),
            then_branch: Box::new(then_branch),
            else_branch: Some(Box::new(else_branch)),
        })
    }

    fn parse_logical_or(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_logical_and, |kind| match kind {
            TokenKind::OrOr => Some(BinaryOp::LogicalOr),
            _ => None,
        })
    }

    fn parse_logical_and(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_bit_or, |kind| match kind {
            TokenKind::AndAnd => Some(BinaryOp::LogicalAnd),
            _ => None,
        })
    }

    fn parse_bit_or(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_bit_xor, |kind| match kind {
            TokenKind::Pipe => Some(BinaryOp::BitOr),
            _ => None,
        })
    }

    fn parse_bit_xor(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_bit_and, |kind| match kind {
            TokenKind::Caret => Some(BinaryOp::BitXor),
            _ => None,
        })
    }

    fn parse_bit_and(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_equality, |kind| match kind {
            TokenKind::Ampersand => Some(BinaryOp::BitAnd),
            _ => None,
        })
    }

    fn parse_equality(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_comparison, |kind| match kind {
            TokenKind::EqualEqual => Some(BinaryOp::Equal),
            TokenKind::BangEqual => Some(BinaryOp::NotEqual),
            _ => None,
        })
    }

    fn parse_comparison(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_range, |kind| match kind {
            TokenKind::Less => Some(BinaryOp::Less),
            TokenKind::LessEqual => Some(BinaryOp::LessEqual),
            TokenKind::Greater => Some(BinaryOp::Greater),
            TokenKind::GreaterEqual => Some(BinaryOp::GreaterEqual),
            _ => None,
        })
    }

    /// `a ?? b`. The lexer keeps the two characters apart, as for `<<`.
    fn parse_range(&mut self) -> Result<Expr, Diagnostic> {
        let dots = |p: &Self| {
            matches!(p.peek().kind, TokenKind::Dot) && p.touched_by(p.index, &TokenKind::Dot)
        };
        let start = self.peek().span;
        let number = |value| Expr::Int {
            value,
            kind: IntLiteralKind::Int,
            span: start,
        };
        let has_start = !dots(self);
        let first = if has_start {
            self.parse_or_else()?
        } else {
            number(0)
        };
        if !dots(self) {
            return Ok(first);
        }
        self.bump();
        let exclusive = self.touched_by(self.index, &TokenKind::Less);
        self.bump();
        if exclusive {
            self.bump();
        }
        let by = |p: &Self| matches!(&p.peek().kind,TokenKind::Identifier(s) if s=="by");
        let has_end = !by(self)
            && !matches!(
                self.peek().kind,
                TokenKind::Newline
                    | TokenKind::Semicolon
                    | TokenKind::Eof
                    | TokenKind::Comma
                    | TokenKind::RBracket
                    | TokenKind::RParen
                    | TokenKind::RBrace
            );
        if exclusive && !has_end {
            return Err(Diagnostic::parse(
                self.peek().span,
                "expected an upper bound after ..<",
            ));
        }
        let last = if has_end {
            self.parse_or_else()?
        } else {
            number(0)
        };
        let step = if by(self) {
            self.bump();
            self.parse_or_else()?
        } else {
            number(1)
        };
        let span = start.merge(self.tokens[self.index - 1].span);
        let flag = |value| Expr::Bool { value, span };
        Ok(array_call(
            "__makeRange",
            vec![
                first,
                last,
                step,
                flag(has_start),
                flag(has_end),
                flag(exclusive),
            ],
            span,
        ))
    }

    fn parse_or_else(&mut self) -> Result<Expr, Diagnostic> {
        let mut expr = self.parse_shift()?;
        let mut links = 0;
        while self.at_or_else() {
            self.bump();
            let op_token = self.bump().span;
            check_links(&mut links, op_token)?;
            self.consume_separators();
            let rhs = match self.peek().kind {
                TokenKind::Break | TokenKind::Continue | TokenKind::Return => self.parse_exit()?,
                _ => self.parse_shift()?,
            };
            expr = Expr::Binary {
                span: expr.span().merge(rhs.span()),
                lhs: Box::new(expr),
                op: BinaryOp::OrElse,
                rhs: Box::new(rhs),
            };
        }
        Ok(expr)
    }

    fn at_or_else(&self) -> bool {
        self.peek().kind == TokenKind::Question && self.touched_by(self.index, &TokenKind::Question)
    }

    /// Whether `kind` follows the token at `index` without a space.
    fn touched_by(&self, index: usize, kind: &TokenKind) -> bool {
        self.tokens.get(index + 1).is_some_and(|next| {
            next.kind == *kind && next.span.start == self.tokens[index].span.end
        })
    }

    /// `<<` and `>>`. The lexer keeps the two characters apart, because
    /// `List<List<Int>>` closes two brackets with them.
    fn parse_shift(&mut self) -> Result<Expr, Diagnostic> {
        let mut expr = self.parse_additive()?;
        let mut links = 0;
        loop {
            let first = self.peek();
            let op = match first.kind {
                TokenKind::Less => BinaryOp::ShiftLeft,
                TokenKind::Greater => BinaryOp::ShiftRight,
                _ => return Ok(expr),
            };
            let doubled = self
                .tokens
                .get(self.index + 1)
                .is_some_and(|next| next.kind == first.kind && next.span.start == first.span.end);
            if !doubled {
                return Ok(expr);
            }
            self.bump();
            let op_token = self.bump().span;
            check_links(&mut links, op_token)?;
            self.consume_separators();
            let rhs = self.parse_additive()?;
            expr = Expr::Binary {
                span: expr.span().merge(rhs.span()),
                lhs: Box::new(expr),
                op,
                rhs: Box::new(rhs),
            };
        }
    }

    fn parse_additive(&mut self) -> Result<Expr, Diagnostic> {
        self.parse_left_associative(Self::parse_multiplicative, |kind| match kind {
            TokenKind::Plus => Some(BinaryOp::Add),
            TokenKind::Minus => Some(BinaryOp::Subtract),
            _ => None,
        })
    }

    fn parse_multiplicative(&mut self) -> Result<Expr, Diagnostic> {
        let mut expr = self.parse_unary()?;
        let mut links = 0;
        loop {
            let op = match self.peek().kind {
                TokenKind::At => {
                    let token = self.bump().span;
                    check_links(&mut links, token)?;
                    self.consume_separators();
                    let rhs = self.parse_unary()?;
                    let span = expr.span().merge(rhs.span());
                    expr = array_call("$matMul", vec![expr, rhs], span);
                    continue;
                }
                TokenKind::Star => BinaryOp::Multiply,
                TokenKind::Slash => BinaryOp::Divide,
                TokenKind::Percent if !self.at_percent_literal() => BinaryOp::Remainder,
                _ => return Ok(expr),
            };
            let op_token = self.bump().span;
            check_links(&mut links, op_token)?;
            self.consume_separators();
            let rhs = self.parse_unary()?;
            expr = Expr::Binary {
                span: expr.span().merge(rhs.span()).merge(op_token),
                lhs: Box::new(expr),
                op,
                rhs: Box::new(rhs),
            };
        }
    }

    /// Whether the `%` ahead opens a set or map literal rather than being the
    /// remainder operator: `[%(1 2) %(3 4)]` holds two sets, while `a % (b)`
    /// and `a%(b)` are remainders.
    fn at_percent_literal(&self) -> bool {
        let percent = &self.tokens[self.index];
        let spaced = self
            .index
            .checked_sub(1)
            .is_some_and(|before| self.tokens[before].span.end < percent.span.start);
        let opens = self.tokens.get(self.index + 1).is_some_and(|next| {
            matches!(next.kind, TokenKind::LParen | TokenKind::LBracket)
                && next.span.start == percent.span.end
        });
        spaced && opens
    }

    fn parse_left_associative(
        &mut self,
        inner: fn(&mut Self) -> Result<Expr, Diagnostic>,
        operator: impl Fn(&TokenKind) -> Option<BinaryOp>,
    ) -> Result<Expr, Diagnostic> {
        let mut expr = inner(self)?;
        let mut links = 0;
        while let Some(op) = operator(&self.peek().kind)
            && !self.element_signs.contains(&self.index)
        {
            let op_token = self.bump().span;
            check_links(&mut links, op_token)?;
            self.consume_separators();
            let rhs = inner(self)?;
            expr = Expr::Binary {
                span: expr.span().merge(rhs.span()).merge(op_token),
                lhs: Box::new(expr),
                op,
                rhs: Box::new(rhs),
            };
        }
        Ok(expr)
    }

    fn parse_unary(&mut self) -> Result<Expr, Diagnostic> {
        self.nested(Self::parse_unary_operator)
    }

    fn parse_unary_operator(&mut self) -> Result<Expr, Diagnostic> {
        match self.peek().kind {
            TokenKind::Plus => {
                let token = self.bump().span;
                let expr = self.parse_unary()?;
                Ok(Expr::Unary {
                    op: UnaryOp::Plus,
                    span: token.merge(expr.span()),
                    expr: Box::new(expr),
                })
            }
            TokenKind::Minus => {
                let token = self.bump().span;
                // `-9223372036854775808` is one literal, not a negation of a
                // literal that does not exist.
                if let TokenKind::IntOutOfRange(magnitude, literal_kind) = self.peek().kind.clone()
                {
                    let int_span = self.bump().span;
                    let value = negate_out_of_range_literal(magnitude, int_span)?;
                    return Ok(Expr::Int {
                        value,
                        kind: literal_kind,
                        span: token.merge(int_span),
                    });
                }
                let expr = self.parse_unary()?;
                Ok(Expr::Unary {
                    op: UnaryOp::Minus,
                    span: token.merge(expr.span()),
                    expr: Box::new(expr),
                })
            }
            TokenKind::Bang => {
                let token = self.bump().span;
                let expr = self.parse_unary()?;
                Ok(Expr::Unary {
                    op: UnaryOp::Not,
                    span: token.merge(expr.span()),
                    expr: Box::new(expr),
                })
            }
            _ => self.parse_postfix(),
        }
    }

    /// Whether the `[` ahead indexes `expr`: `xs[0]`. After a space it opens
    /// a list instead, as in `[xs [0]]`.
    fn at_index(&self, expr: &Expr) -> bool {
        let Some(before) = self.index.checked_sub(1).map(|before| &self.tokens[before]) else {
            return false;
        };
        matches!(self.peek().kind, TokenKind::LBracket)
            && before.span.end == self.peek().span.start
            && (matches!(
                expr,
                Expr::Identifier { .. }
                    | Expr::Call { .. }
                    | Expr::FieldAccess { .. }
                    | Expr::String { .. }
                    | Expr::StringInterpolation { .. }
            ) || matches!(before.kind, TokenKind::RParen)
                || (matches!(expr, Expr::ListLiteral { .. } | Expr::MapLiteral { .. })
                    && !self.element_signs.contains(&self.index)))
    }

    /// A value, or `name = value`.
    fn parse_argument(&mut self) -> Result<Expr, Diagnostic> {
        let named = matches!(self.peek().kind, TokenKind::Identifier(_))
            && matches!(
                self.tokens.get(self.index + 1).map(|token| &token.kind),
                Some(TokenKind::Assign)
            );
        if !named {
            return self.parse_expression();
        }
        let (name, start) = self.expect_identifier()?;
        self.bump();
        self.consume_separators();
        let value = self.parse_expression()?;
        Ok(Expr::NamedArgument {
            name,
            span: start.merge(value.span()),
            value: Box::new(value),
        })
    }

    fn parse_postfix(&mut self) -> Result<Expr, Diagnostic> {
        let expr = self.parse_primary()?;
        // The values in front of each `?.`, whose rest is what follows.
        let mut tested = Vec::new();
        let expr = self.parse_postfix_of(expr, &mut tested)?;
        Ok(all_of(expr, &mut tested))
    }

    fn parse_postfix_of(
        &mut self,
        mut expr: Expr,
        tested: &mut Vec<Expr>,
    ) -> Result<Expr, Diagnostic> {
        let mut links = 0;
        loop {
            check_links(&mut links, self.peek().span)?;
            // Only a contiguous name<...>(...) is a type application.
            // Speculation leaves comparisons and shift operators intact.
            let mut type_args = Vec::new();
            if matches!(expr, Expr::Identifier { .. } | Expr::FieldAccess { .. })
                && matches!(self.peek().kind, TokenKind::Less)
                && expr.span().end == self.peek().span.start
            {
                let saved = self.index;
                if let Ok(args) = self.parse_constraint_type_arguments(None)
                    && !args.is_empty()
                    && matches!(self.peek().kind, TokenKind::LParen)
                {
                    type_args = args;
                } else {
                    self.index = saved;
                }
            }
            // Nobody calls a tuple: `[(1, 2) (3, 4)]` has two elements.
            if matches!(self.peek().kind, TokenKind::LParen)
                && !is_tuple_literal(&expr)
                && !self.element_signs.contains(&self.index)
            {
                let start = self.bump().span;
                let mut arguments = Vec::new();
                self.consume_separators();
                if !matches!(self.peek().kind, TokenKind::RParen) {
                    loop {
                        arguments.push(self.parse_argument()?);
                        self.consume_separators();
                        if matches!(self.peek().kind, TokenKind::Comma) {
                            self.bump();
                            self.consume_separators();
                            // Allow a trailing comma, like collection literals.
                            if matches!(self.peek().kind, TokenKind::RParen) {
                                break;
                            }
                            continue;
                        }
                        break;
                    }
                }
                let end = match self.peek().kind {
                    TokenKind::RParen => self.bump().span,
                    TokenKind::Eof => {
                        return Err(Diagnostic::parse(self.peek().span, "expected `)`")
                            .with_incomplete_input());
                    }
                    _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
                };
                expr = Expr::Call {
                    type_args: type_args.into(),
                    span: expr.span().merge(start).merge(end),
                    callee: Box::new(expr),
                    arguments,
                };
                continue;
            }

            if self.at_index(&expr) {
                self.bump();
                self.consume_separators();
                let mut indices = vec![self.parse_expression()?];
                self.consume_separators();
                while matches!(self.peek().kind, TokenKind::Comma) {
                    self.bump();
                    self.consume_separators();
                    indices.push(self.parse_expression()?);
                    self.consume_separators();
                }
                let at = key_expression(indices, expr.span().merge(self.peek().span));
                let end = match self.peek().kind {
                    TokenKind::RBracket => self.bump().span,
                    TokenKind::Eof => {
                        return Err(Diagnostic::parse(self.peek().span, "expected `]`")
                            .with_incomplete_input());
                    }
                    _ => return Err(Diagnostic::parse(self.peek().span, "expected `]`")),
                };
                let span = expr.span().merge(end);
                expr = array_call("Array#get", vec![expr, at], span);
                continue;
            }

            if matches!(self.peek().kind, TokenKind::LBrace) && self.looks_like_brace_lambda() {
                let lambda = self.parse_brace_lambda()?;
                let span = expr.span().merge(lambda.span());
                expr = Expr::Call {
                    type_args: Default::default(),
                    span,
                    callee: Box::new(expr),
                    arguments: vec![lambda],
                };
                continue;
            }

            if matches!(self.peek().kind, TokenKind::Match) {
                expr = self.parse_postfix_match(all_of(expr, tested))?;
                continue;
            }

            // No statement starts with a `.`, so a chain of calls may go on in
            // the next line.
            let dot = (self.index..self.tokens.len())
                .find(|&at| !matches!(self.tokens[at].kind, TokenKind::Newline))
                .filter(|&at| match self.tokens[at].kind {
                    TokenKind::Dot => true,
                    TokenKind::Question => self.touched_by(at, &TokenKind::Dot),
                    _ => false,
                });
            let is_tested = dot.is_some_and(|at| self.tokens[at].kind == TokenKind::Question);
            let dot = dot.map(|at| at + usize::from(is_tested));
            if let Some(dot) = dot
                && matches!(
                    self.tokens.get(dot + 1).map(|token| &token.kind),
                    Some(TokenKind::Identifier(_))
                )
            {
                self.index = dot;
                let dot_span = self.bump().span;
                if is_tested {
                    let span = expr.span();
                    let name = present_name(span);
                    tested.push(std::mem::replace(
                        &mut expr,
                        Expr::Identifier { name, span },
                    ));
                }
                let (field, field_span) = self.expect_identifier()?;
                let span = expr.span().merge(dot_span).merge(field_span);
                expr = Expr::FieldAccess {
                    target: Box::new(expr),
                    field,
                    span,
                };
                continue;
            }

            if matches!(self.peek().kind, TokenKind::Hash)
                && let Some(TokenKind::Identifier(infix_name)) =
                    self.tokens.get(self.index + 1).map(|token| &token.kind)
                && !self.record_names.contains(infix_name)
            {
                let hash_span = self.bump().span;
                let (name, name_span) = self.expect_identifier()?;
                let rhs = self.nested(Self::parse_postfix)?;
                expr = all_of(expr, tested);
                let callee = Expr::Identifier {
                    name,
                    span: hash_span.merge(name_span),
                };
                if matches!(&callee, Expr::Identifier { name, .. } if name == "cons") {
                    let partial = Expr::Call {
                        type_args: Default::default(),
                        span: expr.span().merge(callee.span()),
                        callee: Box::new(callee),
                        arguments: vec![expr],
                    };
                    expr = Expr::Call {
                        type_args: Default::default(),
                        span: partial.span().merge(rhs.span()),
                        callee: Box::new(partial),
                        arguments: vec![rhs],
                    };
                } else {
                    let span = expr.span().merge(callee.span()).merge(rhs.span());
                    expr = Expr::Call {
                        type_args: Default::default(),
                        span,
                        callee: Box::new(callee),
                        arguments: vec![expr, rhs],
                    };
                }
                continue;
            }

            if matches!(self.peek().kind, TokenKind::Colon)
                && matches!(
                    self.tokens.get(self.index + 1).map(|token| &token.kind),
                    Some(TokenKind::Greater)
                )
            {
                expr = all_of(expr, tested);
                let expr_span = expr.span();
                let colon_span = self.bump().span;
                let greater_span = self.bump().span;
                self.skip_cast_type()?;
                expr = rewrap_span(expr, expr_span.merge(colon_span).merge(greater_span));
                continue;
            }

            if matches!(&self.peek().kind, TokenKind::Identifier(name) if name == "map") {
                expr = self.parse_map_syntax(all_of(expr, tested))?;
                continue;
            }

            if matches!(&self.peek().kind, TokenKind::Identifier(name) if name == "reduce") {
                expr = self.parse_reduce_syntax(all_of(expr, tested))?;
                continue;
            }

            if let Some((name, callee_span)) = self.try_consume_module_identifier() {
                let callee = Expr::Identifier {
                    name,
                    span: callee_span,
                };
                let rhs = if matches!(self.peek().kind, TokenKind::LBrace)
                    && self.looks_like_brace_lambda()
                {
                    self.parse_brace_lambda()?
                } else {
                    self.parse_postfix()?
                };
                expr = all_of(expr, tested);
                let span = expr.span().merge(callee_span).merge(rhs.span());
                expr = Expr::Call {
                    type_args: Default::default(),
                    span,
                    callee: Box::new(callee),
                    arguments: vec![expr, rhs],
                };
                continue;
            }

            break;
        }
        Ok(expr)
    }

    fn parse_map_syntax(&mut self, iterable: Expr) -> Result<Expr, Diagnostic> {
        let map_span = self.bump().span;
        self.consume_separators();
        let lambda = self.parse_postfix_lambda(&["e"])?;
        let callee = Expr::Identifier {
            name: "map".to_string(),
            span: map_span,
        };
        let partial = Expr::Call {
            type_args: Default::default(),
            span: iterable.span().merge(map_span),
            callee: Box::new(callee),
            arguments: vec![iterable],
        };
        Ok(Expr::Call {
            type_args: Default::default(),
            span: partial.span().merge(lambda.span()),
            callee: Box::new(partial),
            arguments: vec![lambda],
        })
    }

    fn parse_reduce_syntax(&mut self, iterable: Expr) -> Result<Expr, Diagnostic> {
        let reduce_span = self.bump().span;
        self.consume_separators();
        let initial = self.parse_expression()?;
        self.consume_separators();
        if matches!(self.peek().kind, TokenKind::Comma) {
            self.bump();
            self.consume_separators();
        }
        let lambda = self.parse_postfix_lambda(&["r", "e"])?;
        let callee = Expr::Identifier {
            name: "foldLeft".to_string(),
            span: reduce_span,
        };
        let with_iterable = Expr::Call {
            type_args: Default::default(),
            span: iterable.span().merge(reduce_span),
            callee: Box::new(callee),
            arguments: vec![iterable],
        };
        let with_initial = Expr::Call {
            type_args: Default::default(),
            span: with_iterable.span().merge(initial.span()),
            callee: Box::new(with_iterable),
            arguments: vec![initial],
        };
        Ok(Expr::Call {
            type_args: Default::default(),
            span: with_initial.span().merge(lambda.span()),
            callee: Box::new(with_initial),
            arguments: vec![lambda],
        })
    }

    fn parse_postfix_lambda(&mut self, implicit_params: &[&str]) -> Result<Expr, Diagnostic> {
        if matches!(self.peek().kind, TokenKind::LParen) && self.looks_like_lambda() {
            return self.parse_lambda();
        }

        let start = self.peek().span;
        let params = if matches!(self.peek().kind, TokenKind::FatArrow) {
            self.bump();
            implicit_params
                .iter()
                .map(|name| (*name).to_string())
                .collect()
        } else {
            let mut params = Vec::new();
            loop {
                let (param, _) = self.expect_identifier()?;
                params.push(param);
                self.consume_separators();
                if matches!(self.peek().kind, TokenKind::Comma) {
                    self.bump();
                    self.consume_separators();
                    continue;
                }
                break;
            }
            match self.peek().kind {
                TokenKind::FatArrow => {
                    self.bump();
                    params
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `=>` in postfix lambda syntax",
                    ));
                }
            }
        };
        let body = self.parse_lambda_body()?;
        let param_count = params.len();
        Ok(Expr::Lambda {
            params: params.into(),
            param_annotations: vec![None; param_count].into(),
            span: start.merge(body.span()),
            body: Box::new(body),
        })
    }

    fn parse_brace_lambda(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        self.consume_separators();
        let lambda = self.parse_postfix_lambda(&["e"])?;
        self.consume_separators();
        let end = match self.peek().kind {
            TokenKind::RBrace => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `}`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
        };
        Ok(rewrap_span(lambda, start.merge(end)))
    }

    /// Parse an interpolated string literal. The lexer has already split
    /// it into `StringStart(text)` ‹hole tokens› (`StringMid(text)` ‹hole›)*
    /// `StringEnd(text)`, so each hole is parsed with the full expression
    /// grammar between the template tokens.
    fn parse_string_interpolation(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.peek().span;
        let TokenKind::StringStart(leading) = self.peek().kind.clone() else {
            return Err(Diagnostic::parse(start, "expected a string interpolation"));
        };
        self.bump();
        let mut parts = vec![StringPart::Literal(leading)];
        loop {
            let hole = self.parse_expression()?;
            parts.push(StringPart::Interpolation(Box::new(hole)));
            self.consume_separators();
            match self.peek().kind.clone() {
                TokenKind::StringMid(text) => {
                    self.bump();
                    parts.push(StringPart::Literal(text));
                }
                TokenKind::StringEnd(text) => {
                    let end = self.bump().span;
                    parts.push(StringPart::Literal(text));
                    return Ok(Expr::StringInterpolation {
                        parts,
                        span: start.merge(end),
                    });
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `}` to close the string interpolation",
                    ));
                }
            }
        }
    }

    fn parse_primary(&mut self) -> Result<Expr, Diagnostic> {
        match self.peek().kind.clone() {
            TokenKind::Identifier(word) if word == "using" && self.using_ahead() => {
                self.nested(Parser::parse_using)
            }
            TokenKind::Int(value, kind) => {
                let token = self.bump().span;
                Ok(Expr::Int {
                    value,
                    kind,
                    span: token,
                })
            }
            TokenKind::IntOutOfRange(magnitude, _) => Err(Diagnostic::parse(
                self.peek().span,
                out_of_range_message(Some(magnitude)),
            )),
            TokenKind::Double(value, kind) => {
                let token = self.bump().span;
                Ok(Expr::Double {
                    value,
                    kind,
                    span: token,
                })
            }
            TokenKind::String(value) => {
                let token = self.bump().span;
                Ok(Expr::String { value, span: token })
            }
            TokenKind::StringStart(_) => self.parse_string_interpolation(),
            TokenKind::True => {
                let token = self.bump().span;
                Ok(Expr::Bool {
                    value: true,
                    span: token,
                })
            }
            TokenKind::False => {
                let token = self.bump().span;
                Ok(Expr::Bool {
                    value: false,
                    span: token,
                })
            }
            TokenKind::Null => {
                let token = self.bump().span;
                Ok(Expr::Null { span: token })
            }
            TokenKind::Record
                if matches!(
                    self.tokens.get(self.index + 1).map(|token| &token.kind),
                    Some(TokenKind::LBrace)
                ) =>
            {
                self.parse_record_literal()
            }
            TokenKind::FatArrow => self.parse_zero_arg_lambda(),
            TokenKind::Identifier(_) if self.record_ahead(self.index) => {
                self.parse_record_construction()
            }
            TokenKind::Identifier(name) => {
                let token = self.bump().span;
                let (name, span) = self.consume_identifier_selector_suffix(name, token)?;
                Ok(Expr::Identifier { name, span })
            }
            TokenKind::Hash => self.parse_record_constructor(),
            TokenKind::LParen if self.looks_like_lambda() => self.parse_lambda(),
            TokenKind::LParen => {
                let start = self.bump().span;
                self.consume_separators();
                if matches!(self.peek().kind, TokenKind::RParen) {
                    let end = self.bump().span;
                    return Ok(Expr::Unit {
                        span: start.merge(end),
                    });
                }
                let expr = self.parse_expression()?;
                self.consume_separators();
                if matches!(self.peek().kind, TokenKind::Comma) {
                    return self.parse_tuple_literal(start, expr);
                }
                let end = match self.peek().kind {
                    TokenKind::RParen => self.bump().span,
                    TokenKind::Eof => {
                        return Err(Diagnostic::parse(self.peek().span, "expected `)`")
                            .with_incomplete_input());
                    }
                    _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
                };
                Ok(rewrap_span(expr, start.merge(end)))
            }
            TokenKind::LBracket => self.parse_list_literal(),
            TokenKind::Percent => self.parse_percent_literal(),
            TokenKind::LBrace => {
                let start = self.bump().span;
                let expressions =
                    self.parse_sequence_until(|kind| matches!(kind, TokenKind::RBrace))?;
                let end = match self.peek().kind {
                    TokenKind::RBrace => self.bump().span,
                    TokenKind::Eof => {
                        return Err(Diagnostic::parse(self.peek().span, "expected `}`")
                            .with_incomplete_input());
                    }
                    _ => return Err(Diagnostic::parse(self.peek().span, "expected `}`")),
                };
                Ok(Expr::Block {
                    expressions,
                    span: start.merge(end),
                })
            }
            TokenKind::Eof => Err(
                Diagnostic::parse(self.peek().span, "unexpected end of input")
                    .with_incomplete_input(),
            ),
            _ => Err(Diagnostic::parse(
                self.peek().span,
                "expected an expression",
            )),
        }
    }

    /// The rest of a tuple after its first part.
    fn parse_tuple_literal(&mut self, start: Span, first: Expr) -> Result<Expr, Diagnostic> {
        let mut parts = vec![first];
        while matches!(self.peek().kind, TokenKind::Comma) {
            self.bump();
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::RParen) {
                break;
            }
            parts.push(self.parse_expression()?);
            self.consume_separators();
        }
        let end = match self.peek().kind {
            TokenKind::RParen => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `)`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
        };
        let span = start.merge(end);
        Ok(Expr::Call {
            type_args: Default::default(),
            callee: Box::new(Expr::Identifier {
                name: tuple_name(parts.len(), span)?,
                span,
            }),
            arguments: parts,
            span,
        })
    }

    fn parse_zero_arg_lambda(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let body = self.parse_lambda_body()?;
        Ok(Expr::Lambda {
            params: Vec::new().into(),
            param_annotations: Vec::new().into(),
            span: start.merge(body.span()),
            body: Box::new(body),
        })
    }

    /// `Point { x = 1; y = 2 }`, where `x` alone stands for `x = x`.
    fn parse_record_construction(&mut self) -> Result<Expr, Diagnostic> {
        let (name, start) = self.expect_identifier()?;
        let mut arguments = Vec::new();
        let end = self.parse_record_fields(|parser| {
            let has_value = matches!(
                parser.tokens.get(parser.index + 1).map(|token| &token.kind),
                Some(TokenKind::Assign)
            );
            arguments.push(if has_value {
                parser.parse_argument()?
            } else {
                let (name, span) = parser.expect_identifier()?;
                Expr::NamedArgument {
                    value: Box::new(Expr::Identifier {
                        name: name.clone(),
                        span,
                    }),
                    name,
                    span,
                }
            });
            Ok(())
        })?;
        Ok(Expr::RecordConstructor {
            name: name.into(),
            arguments,
            span: start.merge(end),
        })
    }

    /// `#Point(1, 2)`, the way to write it before `Point { x = 1; y = 2 }`.
    fn parse_record_constructor(&mut self) -> Result<Expr, Diagnostic> {
        let hash_span = self.bump().span;
        let (name, name_span) = self.expect_identifier()?;
        match self.peek().kind {
            TokenKind::LParen => {
                self.bump();
            }
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `(`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `(`")),
        }

        let mut arguments = Vec::new();
        self.consume_separators();
        if !matches!(self.peek().kind, TokenKind::RParen) {
            loop {
                arguments.push(self.parse_argument()?);
                self.consume_separators();
                if matches!(self.peek().kind, TokenKind::Comma) {
                    self.bump();
                    self.consume_separators();
                    continue;
                }
                break;
            }
        }

        let end = match self.peek().kind {
            TokenKind::RParen => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `)`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
        };

        Ok(Expr::RecordConstructor {
            name: name.into(),
            arguments,
            span: hash_span.merge(name_span).merge(end),
        })
    }

    fn parse_list_literal(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let mut elements = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBracket) {
            elements.push(self.parse_expression()?);
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
            } else if matches!(self.peek().kind, TokenKind::RBracket) {
                break;
            }
        }
        let end = match self.peek().kind {
            TokenKind::RBracket => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `]`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `]`")),
        };
        Ok(Expr::ListLiteral {
            elements,
            span: start.merge(end),
        })
    }

    fn parse_percent_literal(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        match self.peek().kind {
            TokenKind::LBracket => self.parse_map_literal(start),
            TokenKind::LParen => self.parse_set_literal(start),
            _ => Err(Diagnostic::parse(
                self.peek().span,
                "expected `[` or `(` after `%`",
            )),
        }
    }

    fn parse_map_literal(&mut self, start: Span) -> Result<Expr, Diagnostic> {
        self.bump(); // [
        let mut entries = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RBracket) {
            let key = self.parse_expression()?;
            match self.peek().kind {
                TokenKind::Colon => {
                    self.bump();
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `:` in map literal",
                    ));
                }
            }
            let value = self.parse_expression()?;
            entries.push((key, value));
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
            } else if matches!(self.peek().kind, TokenKind::RBracket) {
                break;
            }
        }
        let end = match self.peek().kind {
            TokenKind::RBracket => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `]`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `]`")),
        };
        Ok(Expr::MapLiteral {
            entries,
            span: start.merge(end),
        })
    }

    fn parse_set_literal(&mut self, start: Span) -> Result<Expr, Diagnostic> {
        self.bump(); // (
        let mut elements = Vec::new();
        self.consume_separators();
        while !matches!(self.peek().kind, TokenKind::RParen) {
            elements.push(self.parse_expression()?);
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
            } else if matches!(self.peek().kind, TokenKind::RParen) {
                break;
            }
        }
        let end = match self.peek().kind {
            TokenKind::RParen => self.bump().span,
            TokenKind::Eof => {
                return Err(
                    Diagnostic::parse(self.peek().span, "expected `)`").with_incomplete_input()
                );
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
        };
        Ok(Expr::SetLiteral {
            elements,
            span: start.merge(end),
        })
    }

    fn parse_lambda(&mut self) -> Result<Expr, Diagnostic> {
        let start = self.bump().span;
        let Parameters {
            names: params,
            annotations: param_annotations,
            parts,
            ..
        } = self.parse_parameters()?;
        self.expect_fat_arrow()?;
        let body = with_parts(parts, self.parse_lambda_body()?);
        Ok(Expr::Lambda {
            params: params.into(),
            param_annotations: param_annotations.into(),
            span: start.merge(body.span()),
            body: Box::new(body),
        })
    }

    fn parse_parameter_list(
        &mut self,
    ) -> Result<(Vec<String>, Vec<Option<TypeAnnotation>>), Diagnostic> {
        let start = self.peek().span;
        self.expect_lparen()?;
        let parameters = self.parse_parameters()?;
        if let Some((_, pattern)) = parameters.parts.first() {
            return Err(Diagnostic::parse(
                start.merge(pattern.span()),
                "a proof cannot take its parameters apart",
            ));
        }
        if let Some((_, value)) = parameters.defaults.first() {
            return Err(Diagnostic::parse(
                value.span(),
                "a proof cannot have default arguments",
            ));
        }
        Ok((parameters.names, parameters.annotations))
    }

    /// The default value of a parameter or a field. It is evaluated outside of
    /// the function and what is around it, so nothing there can be left from it.
    fn parse_default_value(&mut self) -> Result<Expr, Diagnostic> {
        let exits = std::mem::take(&mut self.exits);
        let value = self.parse_expression();
        self.exits = exits;
        value
    }

    /// The parameters after the `(`, with the `)`.
    fn parse_parameters(&mut self) -> Result<Parameters, Diagnostic> {
        let mut parameters = Parameters::default();
        self.consume_separators();
        if !matches!(self.peek().kind, TokenKind::RParen) {
            loop {
                let binding = self.parse_binding()?;
                let annotation = self.parse_optional_type_annotation(&[
                    TokenMarker::Comma,
                    TokenMarker::RParen,
                    TokenMarker::Assign,
                ])?;
                let position = parameters.names.len();
                let name = self.bound_name(binding, &mut parameters.parts);
                parameters.names.push(name);
                parameters.annotations.push(annotation);
                if matches!(self.peek().kind, TokenKind::Assign) {
                    self.bump();
                    parameters
                        .defaults
                        .push((position, self.parse_default_value()?));
                } else if !parameters.defaults.is_empty() {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "a parameter after one with a default value needs one too",
                    ));
                }
                self.consume_separators();
                if matches!(self.peek().kind, TokenKind::Comma) {
                    self.bump();
                    self.consume_separators();
                    // Allow a trailing comma in the parameter list.
                    if matches!(self.peek().kind, TokenKind::RParen) {
                        break;
                    }
                    continue;
                }
                break;
            }
        }
        self.expect_rparen()?;
        Ok(parameters)
    }

    /// Whether the `(` here opens the parameters of a lambda: nothing else has
    /// `=>` behind its `)`.
    fn looks_like_lambda(&self) -> bool {
        self.closing_paren(self.index).is_some_and(|close| {
            matches!(
                self.tokens.get(close + 1).map(|token| &token.kind),
                Some(TokenKind::FatArrow)
            )
        })
    }

    fn looks_like_brace_lambda(&self) -> bool {
        self.brace_lambda_at(self.index)
    }

    fn brace_lambda_at(&self, brace: usize) -> bool {
        let mut index = brace + 1;
        while matches!(
            self.tokens.get(index).map(|token| &token.kind),
            Some(TokenKind::Newline)
        ) {
            index += 1;
        }

        if matches!(
            self.tokens.get(index).map(|token| &token.kind),
            Some(TokenKind::FatArrow)
        ) {
            return true;
        }

        loop {
            if !matches!(
                self.tokens.get(index).map(|token| &token.kind),
                Some(TokenKind::Identifier(_))
            ) {
                return false;
            }
            index += 1;
            while matches!(
                self.tokens.get(index).map(|token| &token.kind),
                Some(TokenKind::Newline)
            ) {
                index += 1;
            }

            match self.tokens.get(index).map(|token| &token.kind) {
                Some(TokenKind::Comma) => {
                    index += 1;
                    while matches!(
                        self.tokens.get(index).map(|token| &token.kind),
                        Some(TokenKind::Newline)
                    ) {
                        index += 1;
                    }
                }
                Some(TokenKind::FatArrow) => return true,
                _ => return false,
            }
        }
    }

    fn parse_optional_type_annotation(
        &mut self,
        stop_tokens: &[TokenMarker],
    ) -> Result<Option<TypeAnnotation>, Diagnostic> {
        if !matches!(self.peek().kind, TokenKind::Colon) {
            return Ok(None);
        }
        let colon_span = self.bump().span;
        let start_index = self.index;
        let mut depth = 0usize;
        // Angle-bracket nesting: a comma inside `Result<Int, String>` or
        // `Map<String, Int>` separates type arguments, not parameters,
        // so stop tokens only apply outside `<...>`. `>>` lexes as two
        // `Greater` tokens, so nested generics close one level each.
        let mut angle_depth = 0usize;
        let mut links = 0;
        loop {
            check_links(&mut links, self.peek().span)?;
            if depth + angle_depth > MAX_TYPE_DEPTH {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    format!("this type is nested more than {MAX_TYPE_DEPTH} levels deep"),
                ));
            }
            let marker = TokenMarker::from_kind(&self.peek().kind);
            if depth == 0 && angle_depth == 0 && stop_tokens.contains(&marker) {
                let end_index = self.index;
                let span = if start_index < end_index {
                    self.tokens[start_index]
                        .span
                        .merge(self.tokens[end_index - 1].span)
                } else {
                    colon_span
                };
                return Ok(Some(TypeAnnotation {
                    text: self.type_text(start_index, end_index)?,
                    span,
                }));
            }
            match self.peek().kind {
                TokenKind::LParen => {
                    depth += 1;
                    self.bump();
                }
                TokenKind::RParen => {
                    if depth == 0 {
                        let end_index = self.index;
                        let span = if start_index < end_index {
                            self.tokens[start_index]
                                .span
                                .merge(self.tokens[end_index - 1].span)
                        } else {
                            colon_span
                        };
                        return Ok(Some(TypeAnnotation {
                            text: self.type_text(start_index, end_index)?,
                            span,
                        }));
                    }
                    depth -= 1;
                    self.bump();
                }
                // `{ x: Int, y: Int }`, not the body of a function that lacks
                // its `=`.
                TokenKind::LBrace
                    if self.index == start_index
                        || matches!(
                            self.tokens[self.index - 1].kind,
                            TokenKind::Record
                                | TokenKind::LParen
                                | TokenKind::Less
                                | TokenKind::Comma
                                | TokenKind::Colon
                                | TokenKind::FatArrow
                        ) =>
                {
                    depth += 1;
                    self.bump();
                }
                TokenKind::RBrace if depth > 0 => {
                    depth -= 1;
                    self.bump();
                }
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "unterminated type annotation",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    self.bump();
                }
            }
        }
    }

    /// The `)` that belongs to the `(` at `open`.
    fn closing_paren(&self, open: usize) -> Option<usize> {
        let mut depth = 0usize;
        for (index, token) in self.tokens.iter().enumerate().skip(open) {
            match token.kind {
                TokenKind::LParen => depth += 1,
                TokenKind::RParen => {
                    depth -= 1;
                    if depth == 0 {
                        return Some(index);
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// The tuple type `(A, B)` that starts at `open`, if it is one and not the
    /// parameters of a function type or a type in parentheses: where it ends,
    /// and its number of parts.
    fn tuple_type(&self, open: usize, end: usize) -> Option<(usize, usize)> {
        let close = self.closing_paren(open).filter(|close| *close < end)?;
        if matches!(
            self.tokens[close + 1].kind,
            TokenKind::FatArrow | TokenKind::Minus
        ) {
            return None;
        }
        let mut depth = 0usize;
        let mut parts = 1;
        for token in &self.tokens[open + 1..close] {
            match token.kind {
                TokenKind::LParen | TokenKind::Less | TokenKind::LBrace => depth += 1,
                TokenKind::RParen | TokenKind::Greater | TokenKind::RBrace => {
                    depth = depth.saturating_sub(1);
                }
                TokenKind::Comma if depth == 0 => parts += 1,
                _ => {}
            }
        }
        (parts > 1).then_some((close, parts))
    }

    /// Where the parentheses that start at `open` end, if they stand around one
    /// type and say nothing: `List<((Int) => Int)>`. They do in
    /// `((Int) => Int)?`.
    fn needless_parentheses(&self, open: usize, end: usize) -> Option<usize> {
        let close = self.closing_paren(open).filter(|close| *close < end)?;
        let mut depth = 0usize;
        let mut has_arrow = false;
        for token in &self.tokens[open + 1..close] {
            match token.kind {
                TokenKind::LParen | TokenKind::Less | TokenKind::LBrace => depth += 1,
                TokenKind::RParen | TokenKind::Greater | TokenKind::RBrace => {
                    depth = depth.saturating_sub(1);
                }
                TokenKind::FatArrow | TokenKind::Minus if depth == 0 => has_arrow = true,
                _ => {}
            }
        }
        let says_something = match self.tokens[close + 1].kind {
            TokenKind::FatArrow | TokenKind::Minus => true,
            TokenKind::Question => has_arrow,
            _ => close == open + 1,
        };
        (!says_something).then_some(close)
    }

    /// The text of the type between two places.
    fn type_text(&self, start: usize, end: usize) -> Result<String, Diagnostic> {
        self.types_text(start, end, false)
    }

    /// The same for several types with commas between them, if `several`.
    fn types_text(&self, start: usize, end: usize, several: bool) -> Result<String, Diagnostic> {
        let mut at = start;
        // `List[Int]` is answered by the check of the types.
        let in_brackets =
            |token: &Token| matches!(token.kind, TokenKind::LBracket | TokenKind::RBracket);
        if !self.tokens[start..end].iter().any(in_brackets) {
            if several {
                self.skip_types(&mut at, end, 0)?;
            } else {
                self.skip_type(&mut at, end, 0)?;
            }
            if self.type_token(&mut at, end).is_some() {
                return Err(Diagnostic::parse(
                    self.tokens[at].span,
                    "this is not part of a type",
                ));
            }
        }
        Ok(self.render_tokens(start, end))
    }

    /// The token of a type at `at`, or behind the line ends there.
    fn type_token(&self, at: &mut usize, end: usize) -> Option<&TokenKind> {
        while *at < end && matches!(self.tokens[*at].kind, TokenKind::Newline) {
            *at += 1;
        }
        (*at < end).then(|| &self.tokens[*at].kind)
    }

    /// Go over one type. The passes behind the parser read types as text and
    /// rely on it that they are written right.
    fn skip_type(&self, at: &mut usize, end: usize, depth: usize) -> Result<(), Diagnostic> {
        let begin = *at;
        let first = self.type_token(at, end).cloned();
        if depth > MAX_TYPE_DEPTH {
            return Err(Diagnostic::parse(
                self.tokens[*at].span,
                format!("this type is nested more than {MAX_TYPE_DEPTH} levels deep"),
            ));
        }
        let place = *at;
        *at += 1;
        match first {
            Some(TokenKind::LParen) => {
                if !matches!(self.type_token(at, end), Some(TokenKind::RParen)) {
                    self.skip_types(at, end, depth)?;
                }
                self.end_of_types(at, end, &TokenKind::RParen, ")")?;
            }
            Some(TokenKind::Star) => {}
            Some(TokenKind::Record | TokenKind::LBrace) => {
                if matches!(first, Some(TokenKind::Record)) {
                    self.end_of_types(at, end, &TokenKind::LBrace, "{")?;
                }
                self.skip_row(at, end, depth)?;
            }
            Some(TokenKind::Hash | TokenKind::Identifier(_)) => {
                if matches!(first, Some(TokenKind::Hash)) {
                    if !matches!(self.type_token(at, end), Some(TokenKind::Identifier(_))) {
                        return Err(Diagnostic::parse(
                            self.type_span(*at, end),
                            "expected the name of a record behind `#`",
                        ));
                    }
                    *at += 1;
                }
                if matches!(self.type_token(at, end), Some(TokenKind::Less)) {
                    *at += 1;
                    self.skip_types(at, end, depth)?;
                    self.end_of_types(at, end, &TokenKind::Greater, ">")?;
                    if matches!(self.type_token(at, end), Some(TokenKind::Dot)) {
                        *at += 1;
                        if !matches!(self.type_token(at, end), Some(TokenKind::Identifier(_))) {
                            return Err(Diagnostic::parse(
                                self.type_span(*at, end),
                                "expected an associated type",
                            ));
                        }
                        *at += 1;
                    }
                }
            }
            _ => {
                *at = begin;
                return Err(Diagnostic::parse(
                    self.type_span(place, end),
                    "expected a type",
                ));
            }
        }
        while matches!(self.type_token(at, end), Some(TokenKind::Question)) {
            *at += 1;
        }
        // `(Int) -> Int` is read like `(Int) => Int`.
        let is_arrow = match self.type_token(at, end) {
            Some(TokenKind::FatArrow) => true,
            Some(TokenKind::Minus) => {
                *at += 1;
                self.type_token(at, end) == Some(&TokenKind::Greater)
            }
            _ => false,
        };
        if is_arrow {
            *at += 1;
            self.skip_type(at, end, depth + 1)?;
        }
        Ok(())
    }

    fn skip_types(&self, at: &mut usize, end: usize, depth: usize) -> Result<(), Diagnostic> {
        self.skip_type(at, end, depth + 1)?;
        while matches!(self.type_token(at, end), Some(TokenKind::Comma)) {
            *at += 1;
            self.skip_type(at, end, depth + 1)?;
        }
        Ok(())
    }

    /// The fields of a structural record type, up to its `}`.
    fn skip_row(&self, at: &mut usize, end: usize, depth: usize) -> Result<(), Diagnostic> {
        loop {
            match self.type_token(at, end) {
                Some(TokenKind::RBrace) => {
                    *at += 1;
                    return Ok(());
                }
                Some(TokenKind::Comma | TokenKind::Semicolon | TokenKind::Dot) => *at += 1,
                Some(TokenKind::Identifier(_)) => {
                    *at += 1;
                    self.end_of_types(at, end, &TokenKind::Colon, ":")?;
                    self.skip_type(at, end, depth + 1)?;
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.type_span(*at, end),
                        "expected a field `name: Type` or `}`",
                    ));
                }
            }
        }
    }

    fn end_of_types(
        &self,
        at: &mut usize,
        end: usize,
        wanted: &TokenKind,
        shown: &str,
    ) -> Result<(), Diagnostic> {
        if self.type_token(at, end) != Some(wanted) {
            return Err(Diagnostic::parse(
                self.type_span(*at, end),
                format!("expected `{shown}` in this type"),
            ));
        }
        *at += 1;
        Ok(())
    }

    /// Where to report something missing in a type that ends at `end`.
    fn type_span(&self, at: usize, end: usize) -> Span {
        self.tokens[at.min(end)].span
    }

    /// The text of an annotation, in which tuple types go by the name of
    /// their enum.
    fn render_tokens(&self, start: usize, end: usize) -> String {
        let mut rendered = String::new();
        let mut previous = None;
        let mut tuple_ends = Vec::new();
        let mut needless_ends = Vec::new();
        for (index, token) in self.tokens[..end].iter().enumerate().skip(start) {
            if matches!(token.kind, TokenKind::LParen)
                && let Some((close, parts)) = self.tuple_type(index, end)
            {
                if !rendered.is_empty()
                    && needs_spacing_between(previous, Some(&TokenKind::Identifier(String::new())))
                {
                    rendered.push(' ');
                }
                rendered.push_str(&format!("{TUPLE_PREFIX}{parts}<"));
                previous = Some(&TokenKind::Less);
                tuple_ends.push(close);
                continue;
            }
            if matches!(token.kind, TokenKind::LParen)
                && let Some(close) = self.needless_parentheses(index, end)
            {
                needless_ends.push(close);
                continue;
            }
            if needless_ends.last() == Some(&index) {
                needless_ends.pop();
                continue;
            }
            if tuple_ends.last() == Some(&index) {
                tuple_ends.pop();
                rendered.push('>');
                previous = Some(&TokenKind::Greater);
                continue;
            }
            if !rendered.is_empty() && needs_spacing_between(previous, Some(&token.kind)) {
                rendered.push(' ');
            }
            rendered.push_str(&token_text(&token.kind));
            previous = Some(&token.kind);
        }
        rendered
    }

    fn expect_identifier(&mut self) -> Result<(String, Span), Diagnostic> {
        match self.peek().kind.clone() {
            TokenKind::Identifier(name) => {
                let span = self.bump().span;
                Ok((name, span))
            }
            _ => Err(Diagnostic::parse(
                self.peek().span,
                "expected an identifier",
            )),
        }
    }

    fn parse_identifier_path(&mut self) -> Result<(String, Span), Diagnostic> {
        let (name, span) = self.expect_identifier()?;
        self.extend_identifier_path(name, span)
    }

    fn extend_identifier_path(
        &mut self,
        mut name: String,
        mut span: Span,
    ) -> Result<(String, Span), Diagnostic> {
        while matches!(self.peek().kind, TokenKind::Dot)
            && matches!(
                self.tokens.get(self.index + 1).map(|token| &token.kind),
                Some(TokenKind::Identifier(_))
            )
        {
            let dot_span = self.bump().span;
            let (segment, segment_span) = self.expect_identifier()?;
            name.push('.');
            name.push_str(&segment);
            span = span.merge(dot_span).merge(segment_span);
        }
        Ok((name, span))
    }

    fn consume_identifier_selector_suffix(
        &mut self,
        mut name: String,
        mut span: Span,
    ) -> Result<(String, Span), Diagnostic> {
        let mut cursor = self.index;
        while matches!(
            self.tokens.get(cursor).map(|token| &token.kind),
            Some(TokenKind::Dot)
        ) && matches!(
            self.tokens.get(cursor + 1).map(|token| &token.kind),
            Some(TokenKind::Identifier(_))
        ) {
            cursor += 2;
        }

        let selector_prefix_end = if cursor == self.index {
            span.end
        } else {
            self.tokens
                .get(cursor.saturating_sub(1))
                .map(|token| token.span.end)
                .unwrap_or(span.end)
        };

        let hash_is_selector = self
            .tokens
            .get(cursor)
            .zip(self.tokens.get(cursor + 1))
            .is_some_and(|(hash, member)| {
                matches!(hash.kind, TokenKind::Hash)
                    && matches!(member.kind, TokenKind::Identifier(_))
                    && hash.span.start == selector_prefix_end
                    && member.span.start == hash.span.end
            });

        if hash_is_selector {
            while self.index < cursor {
                let separator = self.bump();
                span = span.merge(separator.span);
                if let TokenKind::Identifier(segment) = &separator.kind {
                    if !name.is_empty() {
                        name.push('.');
                    }
                    name.push_str(segment);
                }
            }
            let hash_span = self.bump().span;
            let (member, member_span) = self.expect_identifier()?;
            name.push('#');
            name.push_str(&member);
            span = span.merge(hash_span).merge(member_span);
        }

        Ok((name, span))
    }

    /// Parse `<...>` after a `def` / `typeclass` / `instance` / `record`
    /// header. Accepts plain type-variable names (`'a`) and the inline
    /// constraint shorthand `ClassName 'a`, which lowers to declaring
    /// `'a` as a parameter and adding a `ClassName<'a>` constraint.
    fn parse_optional_generic_param_names(
        &mut self,
    ) -> Result<(Vec<String>, Vec<TypeClassConstraint>), Diagnostic> {
        if !matches!(self.peek().kind, TokenKind::Less) {
            return Ok((Vec::new(), Vec::new()));
        }
        self.bump();
        let mut params: Vec<String> = Vec::new();
        let mut constraints: Vec<TypeClassConstraint> = Vec::new();
        loop {
            self.generic_newlines();
            if matches!(&self.peek().kind, TokenKind::Identifier(word) if word == "using") {
                if params.is_empty() {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected a type parameter and comma before using",
                    ));
                }
                self.bump();
                self.generic_newlines();
                constraints.extend(self.parse_instance_constraints()?);
                if !matches!(self.peek().kind, TokenKind::Greater) {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected > after using constraints",
                    ));
                }
                self.bump();
                return Ok((params, constraints));
            }
            match self.peek().kind {
                TokenKind::Identifier(_) => {
                    let (first_name, first_span) = self.expect_identifier()?;
                    // Detect `ClassName 'var` shorthand: the first
                    // identifier does not start with `'` and the next
                    // token is another identifier that does. The first
                    // is the constraint class, the second is the type
                    // variable that picks it up.
                    let inline_constraint = if !first_name.starts_with('\'') {
                        if let TokenKind::Identifier(ref next) = self.peek().kind {
                            next.starts_with('\'')
                        } else {
                            false
                        }
                    } else {
                        false
                    };
                    if inline_constraint {
                        let (var_name, var_span) = self.expect_identifier()?;
                        if !params.contains(&var_name) {
                            params.push(var_name.clone());
                        }
                        let argument = TypeAnnotation {
                            text: var_name,
                            span: var_span,
                        };
                        constraints.push(TypeClassConstraint {
                            equalities: Vec::new(),
                            class_name: first_name,
                            arguments: vec![argument],
                            span: first_span.merge(var_span),
                        });
                    } else {
                        if params.contains(&first_name) {
                            return Err(Diagnostic::parse(first_span, "duplicate type parameter"));
                        }
                        params.push(first_name);
                    }
                }
                TokenKind::Greater => {
                    self.bump();
                    return Ok((params, constraints));
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "unterminated generic parameters",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected generic parameter name",
                    ));
                }
            }

            self.generic_newlines();
            match self.peek().kind {
                TokenKind::Colon => {
                    self.bump();
                    let mut angle_depth = 0usize;
                    loop {
                        match self.peek().kind {
                            TokenKind::Less => {
                                angle_depth += 1;
                                self.bump();
                            }
                            TokenKind::Greater if angle_depth > 0 => {
                                angle_depth = angle_depth.saturating_sub(1);
                                self.bump();
                            }
                            TokenKind::Comma | TokenKind::Greater if angle_depth == 0 => {
                                break;
                            }
                            TokenKind::Eof => {
                                return Err(Diagnostic::parse(
                                    self.peek().span,
                                    "unterminated generic parameters",
                                )
                                .with_incomplete_input());
                            }
                            _ => {
                                self.bump();
                            }
                        }
                    }
                }
                TokenKind::Comma => {
                    self.bump();
                }
                TokenKind::Greater => {
                    self.bump();
                    return Ok((params, constraints));
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "unterminated generic parameters",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "expected `,` or `>` after generic parameter",
                    ));
                }
            }
        }
    }

    fn skip_cast_type(&mut self) -> Result<(), Diagnostic> {
        self.skip_type_until(
            |kind, paren_depth, bracket_depth, brace_depth, angle_depth| {
                matches!(
                    kind,
                    TokenKind::Newline
                        | TokenKind::Semicolon
                        | TokenKind::Comma
                        | TokenKind::RParen
                        | TokenKind::RBracket
                        | TokenKind::RBrace
                        // A cast that ends a `#{ ... }` hole is terminated by
                        // the interpolation template token, e.g. `#{x :> *}`.
                        | TokenKind::StringMid(_)
                        | TokenKind::StringEnd(_)
                ) && paren_depth == 0
                    && bracket_depth == 0
                    && brace_depth == 0
                    && angle_depth == 0
            },
            "unterminated cast type",
        )
    }

    fn skip_type_until(
        &mut self,
        stop: impl Fn(&TokenKind, usize, usize, usize, usize) -> bool,
        eof_message: &str,
    ) -> Result<(), Diagnostic> {
        let mut paren_depth = 0usize;
        let mut bracket_depth = 0usize;
        let mut brace_depth = 0usize;
        let mut angle_depth = 0usize;
        loop {
            if stop(
                &self.peek().kind,
                paren_depth,
                bracket_depth,
                brace_depth,
                angle_depth,
            ) {
                return Ok(());
            }

            match self.peek().kind {
                TokenKind::Newline | TokenKind::Semicolon | TokenKind::RBrace
                    if paren_depth == 0
                        && bracket_depth == 0
                        && brace_depth == 0
                        && angle_depth == 0 =>
                {
                    return Ok(());
                }
                TokenKind::LParen => {
                    paren_depth += 1;
                    self.bump();
                }
                TokenKind::RParen => {
                    paren_depth = paren_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::LBracket => {
                    bracket_depth += 1;
                    self.bump();
                }
                TokenKind::RBracket => {
                    bracket_depth = bracket_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::LBrace => {
                    brace_depth += 1;
                    self.bump();
                }
                TokenKind::RBrace if brace_depth > 0 => {
                    brace_depth = brace_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater if angle_depth > 0 => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, eof_message).with_incomplete_input()
                    );
                }
                _ => {
                    self.bump();
                }
            }
        }
    }

    fn parse_instance_target_type(&mut self) -> Result<(String, TypeAnnotation), Diagnostic> {
        match self.peek().kind {
            TokenKind::Less => {
                self.bump();
            }
            _ => return Err(Diagnostic::parse(self.peek().span, "expected `<`")),
        }

        let mut captured = None;
        let start_index = self.index;
        let mut angle_depth = 1usize;
        while angle_depth > 0 {
            match self.peek().kind.clone() {
                TokenKind::Identifier(name) if captured.is_none() => {
                    captured = Some(name);
                    self.bump();
                }
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "unterminated instance type")
                            .with_incomplete_input(),
                    );
                }
                _ => {
                    self.bump();
                }
            }
        }

        let end_index = self.index.saturating_sub(1);
        let annotation_span = if start_index < end_index {
            self.tokens[start_index]
                .span
                .merge(self.tokens[end_index - 1].span)
        } else {
            self.tokens
                .get(start_index)
                .map(|token| token.span)
                .unwrap_or(self.peek().span)
        };

        let text = self.types_text(start_index, end_index, true)?;
        captured
            .map(|for_type| {
                (
                    for_type,
                    TypeAnnotation {
                        text,
                        span: annotation_span,
                    },
                )
            })
            .ok_or_else(|| Diagnostic::parse(self.peek().span, "expected instance type"))
    }

    fn parse_optional_constraints(&mut self) -> Result<Vec<TypeClassConstraint>, Diagnostic> {
        if !matches!(self.peek().kind, TokenKind::Where) {
            return Ok(Vec::new());
        }
        self.bump();
        self.consume_separators();

        let grouped = matches!(self.peek().kind, TokenKind::LParen);
        if grouped {
            self.bump();
            self.consume_separators();
        }

        let mut constraints = Vec::new();
        loop {
            let (class_name, class_span) = self.expect_identifier()?;
            if !matches!(self.peek().kind, TokenKind::Less) {
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected `<` in typeclass constraint",
                ));
            }
            let mut equalities = Vec::new();
            let arguments = self.parse_constraint_type_arguments(Some(&mut equalities))?;
            let span = arguments
                .last()
                .map(|annotation| class_span.merge(annotation.span))
                .unwrap_or(class_span);
            constraints.push(TypeClassConstraint {
                equalities,
                class_name,
                arguments,
                span,
            });
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
                continue;
            }
            break;
        }

        if grouped {
            match self.peek().kind {
                TokenKind::RParen => {
                    self.bump();
                }
                TokenKind::Eof => {
                    return Err(
                        Diagnostic::parse(self.peek().span, "expected `)`").with_incomplete_input()
                    );
                }
                _ => return Err(Diagnostic::parse(self.peek().span, "expected `)`")),
            }
        }

        Ok(constraints)
    }

    fn generic_newlines(&mut self) {
        while matches!(self.peek().kind, TokenKind::Newline) {
            self.bump();
        }
    }

    fn parse_instance_constraints(&mut self) -> Result<Vec<TypeClassConstraint>, Diagnostic> {
        let mut constraints = Vec::new();
        loop {
            let (class_name, class_span) = self.expect_identifier()?;
            if !matches!(self.peek().kind, TokenKind::Less) {
                if class_name == "using" {
                    return Err(Diagnostic::parse(class_span, "using may appear only once"));
                }
                return Err(Diagnostic::parse(
                    self.peek().span,
                    "expected a constraint such as Show<A>",
                ));
            }
            let mut equalities = Vec::new();
            let arguments = self.parse_constraint_type_arguments(Some(&mut equalities))?;
            let span = arguments
                .last()
                .map(|annotation| class_span.merge(annotation.span))
                .unwrap_or(class_span);
            constraints.push(TypeClassConstraint {
                equalities,
                class_name,
                arguments,
                span,
            });
            self.consume_separators();
            if matches!(self.peek().kind, TokenKind::Comma) {
                self.bump();
                self.consume_separators();
                continue;
            }
            break;
        }
        Ok(constraints)
    }

    fn parse_constraint_type_arguments(
        &mut self,
        mut equalities: Option<&mut Vec<(String, TypeAnnotation)>>,
    ) -> Result<Vec<TypeAnnotation>, Diagnostic> {
        let less_span = self.bump().span;
        let mut arguments = Vec::new();
        let mut segment_start = self.index;
        let mut angle_depth = 1usize;
        let mut paren_depth = 0usize;
        let mut bracket_depth = 0usize;
        let mut brace_depth = 0usize;

        let mut append = |parser: &Self,
                          start: usize,
                          end: usize,
                          args: &mut Vec<TypeAnnotation>|
         -> Result<(), Diagnostic> {
            let mut at = start;
            let first = parser.type_token(&mut at, end);
            if first.is_none() {
                return Ok(());
            }
            let span = parser.tokens[at].span.merge(parser.tokens[end - 1].span);
            if let Some(items) = equalities.as_deref_mut() {
                let mut next = at + 1;
                if let Some(TokenKind::Identifier(name)) = first
                    && matches!(parser.type_token(&mut next, end), Some(TokenKind::Assign))
                {
                    if items.iter().any(|(n, _)| n == name) {
                        return Err(Diagnostic::parse(
                            span,
                            format!("duplicate associated type equality {name}"),
                        ));
                    }
                    let mut value = next + 1;
                    if parser.type_token(&mut value, end).is_none() {
                        return Err(Diagnostic::parse(span, "expected a type after ="));
                    }
                    items.push((
                        name.clone(),
                        TypeAnnotation {
                            text: parser.type_text(value, end)?,
                            span,
                        },
                    ));
                    return Ok(());
                }
                if !items.is_empty() {
                    return Err(Diagnostic::parse(
                        span,
                        "type arguments must precede associated type equalities",
                    ));
                }
            }
            args.push(TypeAnnotation {
                text: parser.type_text(at, end)?,
                span,
            });
            Ok(())
        };
        while angle_depth > 0 {
            match self.peek().kind {
                TokenKind::LParen => {
                    paren_depth += 1;
                    self.bump();
                }
                TokenKind::RParen => {
                    paren_depth = paren_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::LBracket => {
                    bracket_depth += 1;
                    self.bump();
                }
                TokenKind::RBracket => {
                    bracket_depth = bracket_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::LBrace => {
                    brace_depth += 1;
                    self.bump();
                }
                TokenKind::RBrace => {
                    brace_depth = brace_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Less => {
                    angle_depth += 1;
                    self.bump();
                }
                TokenKind::Greater
                    if angle_depth == 1
                        && paren_depth == 0
                        && bracket_depth == 0
                        && brace_depth == 0 =>
                {
                    let end_index = self.index;
                    append(self, segment_start, end_index, &mut arguments)?;
                    self.bump();
                    angle_depth -= 1;
                }
                TokenKind::Greater => {
                    angle_depth = angle_depth.saturating_sub(1);
                    self.bump();
                }
                TokenKind::Comma
                    if angle_depth == 1
                        && paren_depth == 0
                        && bracket_depth == 0
                        && brace_depth == 0 =>
                {
                    let end_index = self.index;
                    append(self, segment_start, end_index, &mut arguments)?;
                    self.bump();
                    segment_start = self.index;
                }
                TokenKind::Eof => {
                    return Err(Diagnostic::parse(
                        self.peek().span,
                        "unterminated typeclass constraint",
                    )
                    .with_incomplete_input());
                }
                _ => {
                    self.bump();
                }
            }
        }

        if arguments.is_empty() {
            return Err(Diagnostic::parse(
                less_span,
                "typeclass constraint requires at least one type argument",
            ));
        }

        Ok(arguments)
    }

    fn expect_assign(&mut self) -> Result<(), Diagnostic> {
        match self.peek().kind {
            TokenKind::Assign => {
                self.bump();
                Ok(())
            }
            _ => Err(Diagnostic::parse(self.peek().span, "expected `=`")),
        }
    }

    fn expect_fat_arrow(&mut self) -> Result<(), Diagnostic> {
        match self.peek().kind {
            TokenKind::FatArrow => {
                self.bump();
                Ok(())
            }
            _ => Err(Diagnostic::parse(self.peek().span, "expected `=>`")),
        }
    }

    fn expect_lparen(&mut self) -> Result<(), Diagnostic> {
        match self.peek().kind {
            TokenKind::LParen => {
                self.bump();
                Ok(())
            }
            _ => Err(Diagnostic::parse(self.peek().span, "expected `(`")),
        }
    }

    /// Like `expect_lparen` but, when the `(` is missing, emits a
    /// keyword-specific hint — Klassic requires parentheses around an
    /// `if` / `while` condition and a `foreach` binding, which trips up
    /// users coming from Kotlin / Scala / Rust.
    fn expect_lparen_hinted(&mut self, hint: &str) -> Result<(), Diagnostic> {
        match self.peek().kind {
            TokenKind::LParen => {
                self.bump();
                Ok(())
            }
            _ => Err(Diagnostic::parse(self.peek().span, hint)),
        }
    }

    fn expect_rparen(&mut self) -> Result<(), Diagnostic> {
        match self.peek().kind {
            TokenKind::RParen => {
                self.bump();
                Ok(())
            }
            TokenKind::Eof => {
                Err(Diagnostic::parse(self.peek().span, "expected `)`").with_incomplete_input())
            }
            _ => Err(Diagnostic::parse(self.peek().span, "expected `)`")),
        }
    }

    fn consume_separators(&mut self) -> bool {
        let mut consumed = false;
        while matches!(self.peek().kind, TokenKind::Newline | TokenKind::Semicolon) {
            self.bump();
            consumed = true;
        }
        consumed
    }

    fn try_consume_module_identifier(&mut self) -> Option<(String, Span)> {
        let TokenKind::Identifier(first) = self.peek().kind.clone() else {
            return None;
        };

        let mut cursor = self.index + 1;
        let mut path = first;
        while matches!(
            self.tokens.get(cursor).map(|token| &token.kind),
            Some(TokenKind::Dot)
        ) && matches!(
            self.tokens.get(cursor + 1).map(|token| &token.kind),
            Some(TokenKind::Identifier(_))
        ) {
            let TokenKind::Identifier(segment) = self.tokens.get(cursor + 1)?.kind.clone() else {
                return None;
            };
            path.push('.');
            path.push_str(&segment);
            cursor += 2;
        }

        if !matches!(
            self.tokens.get(cursor).map(|token| &token.kind),
            Some(TokenKind::Hash)
        ) {
            return None;
        }
        let TokenKind::Identifier(member) = self.tokens.get(cursor + 1)?.kind.clone() else {
            return None;
        };

        // `xs Set#add x` puts the function between its arguments. With its own
        // arguments right behind it, `Array#new(1, 0)` is a value of its own:
        // the next element of `[Array#new(1, 0) Array#new(1, 0)]`.
        if let Some(next) = self.tokens.get(cursor + 2)
            && matches!(next.kind, TokenKind::LParen)
            && next.span.start == self.tokens[cursor + 1].span.end
        {
            return None;
        }

        let start = self.index;
        let mut merged = self.bump().span;
        while self.index < cursor {
            merged = merged.merge(self.bump().span);
        }
        let hash_span = self.bump().span;
        let member_span = self.bump().span;
        debug_assert_eq!(start + (cursor - start) + 2, self.index);
        Some((
            format!("{path}#{member}"),
            merged.merge(hash_span).merge(member_span),
        ))
    }

    fn peek(&self) -> &Token {
        &self.tokens[self.index]
    }

    fn bump(&mut self) -> &Token {
        let index = self.index;
        self.index += 1;
        &self.tokens[index]
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum TokenMarker {
    Assign,
    Comma,
    Newline,
    Where,
    RParen,
    RBrace,
    Semicolon,
    Other,
}

impl TokenMarker {
    fn from_kind(kind: &TokenKind) -> Self {
        match kind {
            TokenKind::Assign => Self::Assign,
            TokenKind::Comma => Self::Comma,
            TokenKind::Newline => Self::Newline,
            TokenKind::Where => Self::Where,
            TokenKind::RParen => Self::RParen,
            TokenKind::RBrace => Self::RBrace,
            TokenKind::Semicolon => Self::Semicolon,
            _ => Self::Other,
        }
    }
}

fn token_text(kind: &TokenKind) -> String {
    match kind {
        TokenKind::StringStart(value) => format!("\"{value}#{{"),
        TokenKind::StringMid(value) => format!("}}{value}#{{"),
        TokenKind::StringEnd(value) => format!("}}{value}\""),
        TokenKind::Int(value, kind) if *kind == IntLiteralKind::UInt64 => {
            format!("{}{}", *value as u64, kind.suffix())
        }
        TokenKind::Int(value, kind) => format!("{value}{}", kind.suffix()),
        TokenKind::IntOutOfRange(magnitude, kind) => format!("{magnitude}{}", kind.suffix()),
        TokenKind::Double(value, kind) => match kind {
            FloatLiteralKind::Float => format!("{value}F"),
            FloatLiteralKind::Double => value.to_string(),
        },
        TokenKind::String(value) => format!("\"{value}\""),
        TokenKind::Identifier(value) => value.clone(),
        TokenKind::True => "true".to_string(),
        TokenKind::False => "false".to_string(),
        TokenKind::Null => "null".to_string(),
        TokenKind::Val => "val".to_string(),
        TokenKind::Mutable => "mutable".to_string(),
        TokenKind::Def => "def".to_string(),
        TokenKind::Module => "module".to_string(),
        TokenKind::Import => "import".to_string(),
        TokenKind::As => "as".to_string(),
        TokenKind::Record => "record".to_string(),
        TokenKind::TypeClass => "typeclass".to_string(),
        TokenKind::Instance => "instance".to_string(),
        TokenKind::Theorem => "theorem".to_string(),
        TokenKind::Trust => "trust".to_string(),
        TokenKind::Axiom => "axiom".to_string(),
        TokenKind::Extension => "extension".to_string(),
        TokenKind::Enum => "enum".to_string(),
        TokenKind::Match => "match".to_string(),
        TokenKind::Rule => "rule".to_string(),
        TokenKind::Where => "where".to_string(),
        TokenKind::Cleanup => "cleanup".to_string(),
        TokenKind::If => "if".to_string(),
        TokenKind::Else => "else".to_string(),
        TokenKind::Foreach => "foreach".to_string(),
        TokenKind::In => "in".to_string(),
        TokenKind::Then => "then".to_string(),
        TokenKind::While => "while".to_string(),
        TokenKind::Break => "break".to_string(),
        TokenKind::Continue => "continue".to_string(),
        TokenKind::Return => "return".to_string(),
        TokenKind::Newline => "\n".to_string(),
        TokenKind::Semicolon => ";".to_string(),
        TokenKind::Comma => ",".to_string(),
        TokenKind::Colon => ":".to_string(),
        TokenKind::Dot => ".".to_string(),
        TokenKind::Plus => "+".to_string(),
        TokenKind::Minus => "-".to_string(),
        TokenKind::Star => "*".to_string(),
        TokenKind::Slash => "/".to_string(),
        TokenKind::Bang => "!".to_string(),
        TokenKind::Caret => "^".to_string(),
        TokenKind::Ampersand => "&".to_string(),
        TokenKind::Pipe => "|".to_string(),
        TokenKind::Hash => "#".to_string(),
        TokenKind::Question => "?".to_string(),
        TokenKind::At => "@".to_string(),
        TokenKind::Percent => "%".to_string(),
        TokenKind::PercentEqual => "%=".to_string(),
        TokenKind::PlusEqual => "+=".to_string(),
        TokenKind::MinusEqual => "-=".to_string(),
        TokenKind::StarEqual => "*=".to_string(),
        TokenKind::SlashEqual => "/=".to_string(),
        TokenKind::Assign => "=".to_string(),
        TokenKind::EqualEqual => "==".to_string(),
        TokenKind::BangEqual => "!=".to_string(),
        TokenKind::Less => "<".to_string(),
        TokenKind::LessEqual => "<=".to_string(),
        TokenKind::Greater => ">".to_string(),
        TokenKind::GreaterEqual => ">=".to_string(),
        TokenKind::AndAnd => "&&".to_string(),
        TokenKind::OrOr => "||".to_string(),
        TokenKind::FatArrow => "=>".to_string(),
        TokenKind::LParen => "(".to_string(),
        TokenKind::RParen => ")".to_string(),
        TokenKind::LBracket => "[".to_string(),
        TokenKind::RBracket => "]".to_string(),
        TokenKind::LBrace => "{".to_string(),
        TokenKind::RBrace => "}".to_string(),
        TokenKind::Eof => String::new(),
    }
}

fn needs_spacing_between(previous: Option<&TokenKind>, next: Option<&TokenKind>) -> bool {
    let (Some(previous), Some(next)) = (previous, next) else {
        return false;
    };
    fn is_word(kind: &TokenKind) -> bool {
        matches!(
            kind,
            TokenKind::Identifier(_)
                | TokenKind::Int(..)
                | TokenKind::IntOutOfRange(..)
                | TokenKind::Double(..)
                | TokenKind::True
                | TokenKind::False
                | TokenKind::Null
                | TokenKind::Val
                | TokenKind::Mutable
                | TokenKind::Def
                | TokenKind::Module
                | TokenKind::Import
                | TokenKind::As
                | TokenKind::Record
                | TokenKind::TypeClass
                | TokenKind::Instance
                | TokenKind::Theorem
                | TokenKind::Trust
                | TokenKind::Axiom
                | TokenKind::Where
                | TokenKind::Cleanup
                | TokenKind::If
                | TokenKind::Else
                | TokenKind::Foreach
                | TokenKind::In
                | TokenKind::Then
                | TokenKind::While
        )
    }
    is_word(previous) && is_word(next)
}

fn rewrap_span(expr: Expr, span: Span) -> Expr {
    match expr {
        Expr::StringInterpolation { parts, .. } => Expr::StringInterpolation { parts, span },
        Expr::Int { value, kind, .. } => Expr::Int { value, kind, span },
        Expr::Double { value, kind, .. } => Expr::Double { value, kind, span },
        Expr::Bool { value, .. } => Expr::Bool { value, span },
        Expr::String { value, .. } => Expr::String { value, span },
        Expr::Null { .. } => Expr::Null { span },
        Expr::Unit { .. } => Expr::Unit { span },
        Expr::Identifier { name, .. } => Expr::Identifier { name, span },
        Expr::CompiledBinding { name, header, .. } => Expr::CompiledBinding { name, header, span },
        Expr::ModuleHeader {
            name,
            private,
            private_at,
            hidden,
            ..
        } => Expr::ModuleHeader {
            name,
            private,
            private_at,
            hidden,
            span,
        },
        Expr::Import {
            path,
            alias,
            members,
            excludes,
            ..
        } => Expr::Import {
            path,
            alias,
            members,
            excludes,
            span,
        },
        Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            ..
        } => Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            span,
        },
        Expr::RecordLiteral { fields, .. } => Expr::RecordLiteral { fields, span },
        Expr::TypeClassDeclaration {
            name,
            type_params,
            methods,
            ..
        } => Expr::TypeClassDeclaration {
            name,
            type_params,
            methods,
            span,
        },
        Expr::InstanceDeclaration {
            private_to,
            class_name,
            for_type_annotation,
            constraints,
            methods,
            ..
        } => Expr::InstanceDeclaration {
            private_to,
            class_name,
            for_type_annotation,
            constraints,
            methods,
            span,
        },
        Expr::TheoremDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            body,
            trusted,
            ..
        } => Expr::TheoremDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            body,
            trusted,
            span,
        },
        Expr::AxiomDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            ..
        } => Expr::AxiomDeclaration {
            name,
            params,
            param_annotations,
            proposition,
            span,
        },
        Expr::ExtensionDeclaration {
            private_to,
            type_params,
            this_name,
            receiver_type,
            methods,
            ..
        } => Expr::ExtensionDeclaration {
            private_to,
            type_params,
            this_name,
            receiver_type,
            methods,
            span,
        },
        Expr::TypeAlias {
            name,
            type_params,
            target,
            ..
        } => Expr::TypeAlias {
            name,
            type_params,
            target,
            span,
        },
        Expr::EnumDeclaration {
            name,
            type_params,
            variants,
            ..
        } => Expr::EnumDeclaration {
            name,
            type_params,
            variants,
            span,
        },
        Expr::Match {
            scrutinee, arms, ..
        } => Expr::Match {
            scrutinee,
            arms,
            span,
        },
        Expr::PegRuleBlock { .. } => Expr::PegRuleBlock { span },
        Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            ..
        } => Expr::VarDecl {
            mutable,
            name,
            annotation,
            value,
            span,
        },
        Expr::DefDecl {
            name,
            details,
            body,
            ..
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
            } = *details;
            Expr::DefDecl {
                name,
                details: Box::new(DefDetails {
                    operator,
                    evidence_owner,
                    deprecated,
                    test,
                    type_params,
                    constraints,
                    params,
                    param_annotations,
                    return_annotation,
                }),
                body,
                span,
            }
        }
        Expr::Lambda {
            params,
            param_annotations,
            body,
            ..
        } => Expr::Lambda {
            params,
            param_annotations,
            body,
            span,
        },
        Expr::Assign { name, value, .. } => Expr::Assign { name, value, span },
        Expr::NamedArgument { name, value, .. } => Expr::NamedArgument { name, value, span },
        Expr::Unary { op, expr, .. } => Expr::Unary { op, expr, span },
        Expr::Binary { lhs, op, rhs, .. } => Expr::Binary { lhs, op, rhs, span },
        Expr::Call {
            callee,
            arguments,
            type_args,
            ..
        } => Expr::Call {
            type_args,
            callee,
            arguments,
            span,
        },
        Expr::FieldAccess { target, field, .. } => Expr::FieldAccess {
            target,
            field,
            span,
        },
        Expr::Cleanup {
            body,
            cleanup,
            using,
            ..
        } => Expr::Cleanup {
            using,
            body,
            cleanup,
            span,
        },
        Expr::ExitTarget { kind, body, .. } => Expr::ExitTarget { kind, body, span },
        Expr::Exit { kind, value, .. } => Expr::Exit { kind, value, span },
        Expr::RecordConstructor {
            name, arguments, ..
        } => Expr::RecordConstructor {
            name,
            arguments,
            span,
        },
        Expr::ListLiteral { elements, .. } => Expr::ListLiteral { elements, span },
        Expr::MapLiteral { entries, .. } => Expr::MapLiteral { entries, span },
        Expr::SetLiteral { elements, .. } => Expr::SetLiteral { elements, span },
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => Expr::If {
            condition,
            then_branch,
            else_branch,
            span,
        },
        Expr::While {
            condition, body, ..
        } => Expr::While {
            condition,
            body,
            span,
        },
        Expr::Foreach {
            binding,
            iterable,
            body,
            ..
        } => Expr::Foreach {
            binding,
            iterable,
            body,
            span,
        },
        Expr::Block { expressions, .. } => Expr::Block { expressions, span },
    }
}

/// How `__extern` writes the C type of a parameter: a letter, `{Name}` for a
/// record, or `(` parameters `>` result `)` for a function.
fn extern_type(annotation: &str) -> Option<String> {
    let text = annotation.trim();
    if let Some((parameters, result)) = text.rsplit_once("=>") {
        let parameters = parameters.trim();
        let parameters = parameters
            .strip_prefix('(')
            .and_then(|rest| rest.strip_suffix(')'))
            .unwrap_or(parameters);
        let mut signature = "(".to_owned();
        for parameter in parameters.split(',').filter(|part| !part.trim().is_empty()) {
            signature.push(extern_letter(parameter.trim())?);
        }
        signature.push('>');
        match result.trim() {
            "Unit" => signature.push('v'),
            // Nobody would free the memory of a string.
            "String" => return None,
            result => signature.push(extern_letter(result)?),
        }
        signature.push(')');
        return Some(signature);
    }
    // `null` goes to C as `NULL`.
    let text = if text == "String?" { "String" } else { text };
    if let Some(letter) = extern_letter(text) {
        return Some(letter.to_string());
    }
    let is_name = text.starts_with(|c: char| c.is_ascii_uppercase())
        && text.chars().all(|c| c.is_alphanumeric() || c == '_');
    (is_name && text != "Boolean").then(|| format!("{{{text}}}"))
}

fn extern_letter(name: &str) -> Option<char> {
    Some(match name {
        "Int8" => 'b',
        "UInt8" | "Byte" => 'B',
        "Int16" => 'h',
        "UInt16" => 'H',
        "Int32" | "Int" => 'i',
        "UInt32" => 'I',
        "Int64" | "Long" => 'l',
        "UInt64" => 'L',
        "Float32" | "Float" => 'f',
        "Float64" | "Double" => 'd',
        "String" => 's',
        _ => return None,
    })
}

#[cfg(test)]
mod tests {
    use super::{BinaryOp, DefDetails, Expr, parse_source};
    use klassic_span::SourceFile;

    fn deprecations(expr: &Expr) -> Vec<(String, Option<String>)> {
        let items = match expr {
            Expr::Block { expressions, .. } => expressions.clone(),
            other => vec![other.clone()],
        };
        let mut out = Vec::new();
        for item in items {
            match item {
                Expr::DefDecl { name, details, .. } => {
                    out.push((name, details.deprecated));
                }
                Expr::ExtensionDeclaration { methods, .. } => {
                    for method in methods {
                        if let Expr::DefDecl { name, details, .. } = method {
                            out.push((name, details.deprecated));
                        }
                    }
                }
                _ => {}
            }
        }
        out
    }

    #[test]
    fn destructuring_names_are_local_to_the_definition() {
        fn collect(expr: &Expr, names: &mut Vec<String>) {
            if let Expr::VarDecl { name, .. } | Expr::Foreach { binding: name, .. } = expr
                && name.starts_with("__whole_")
            {
                names.push(name.clone());
            }
            expr.for_each_child(&mut |child| collect(child, names));
        }
        let bindings = |prefix: &str| {
            let source = format!(
                "{prefix}def f(xs) = {{ val (x,y) = (1,2)\nforeach((a,b) in xs) println(a + b) }}"
            );
            let tree = parse_source(&SourceFile::new("test.kl", source)).unwrap();
            let mut names = Vec::new();
            collect(&tree, &mut names);
            names
        };
        let original = bindings("");
        assert_eq!(original.len(), 2);
        assert_ne!(original[0], original[1]);
        assert_eq!(original, bindings("def preceding() = 42\n"));
    }

    #[test]
    fn deprecated_attribute_marks_defs() {
        let file = SourceFile::new(
            "test.kl",
            "@deprecated(\"use b\")\ndef a() = 1\n@deprecated def b() = 2\ndef c() = 3\n\
             extension (this: Int) {\n  @deprecated(\"no\")\n  def d() = this\n}\n",
        );
        let expr = parse_source(&file).expect("attributes should parse");
        assert_eq!(
            deprecations(&expr),
            vec![
                ("a".to_string(), Some("use b".to_string())),
                ("b".to_string(), Some(String::new())),
                ("c".to_string(), None),
                ("d".to_string(), Some("no".to_string())),
            ]
        );
    }

    #[test]
    fn unknown_attribute_is_a_parse_error() {
        let file = SourceFile::new("test.kl", "@inline\ndef a() = 1\n");
        let error = parse_source(&file).expect_err("unknown attribute should fail");
        assert!(
            error.message.contains("unknown attribute `@inline`"),
            "{}",
            error.message
        );
        let file = SourceFile::new("test.kl", "@deprecated val a = 1\n");
        let error = parse_source(&file).expect_err("attribute needs a def");
        assert!(
            error.message.contains("expected `def` after `@deprecated`"),
            "{}",
            error.message
        );
    }

    #[test]
    fn nested_block_comments_are_skipped() {
        let file = SourceFile::new("test.kl", "1 + /* outer /* inner */ outer */ 2");
        let expr = parse_source(&file).expect("expression should parse");
        match expr {
            Expr::Binary {
                op: BinaryOp::Add, ..
            } => {}
            other => panic!("unexpected expression: {other:?}"),
        }
    }

    #[test]
    fn line_comments_are_skipped() {
        let file = SourceFile::new("test.kl", "1 + // comment\n2");
        let expr = parse_source(&file).expect("expression should parse");
        match expr {
            Expr::Binary {
                op: BinaryOp::Add, ..
            } => {}
            other => panic!("unexpected expression: {other:?}"),
        }
    }

    #[test]
    fn a_text_has_the_same_line_ends_in_every_file() {
        use crate::{Lexer, TokenKind};
        let texts = |source: &str| {
            Lexer::new(&SourceFile::new("test.kl", source))
                .lex()
                .expect("source should lex")
                .into_iter()
                .filter_map(|token| match token.kind {
                    TokenKind::String(text)
                    | TokenKind::StringStart(text)
                    | TokenKind::StringEnd(text) => Some(text),
                    _ => None,
                })
                .collect::<Vec<_>>()
        };
        let source = "val a = \"\"\"\n  x\n\n#{1}\ny\"\"\"\nval b = \"p\nq\\r\"";
        let expected = ["  x\n\n", "\ny", "p\nq\r"];
        assert_eq!(texts(source), expected);
        assert_eq!(texts(&source.replace('\n', "\r\n")), expected);
        assert_eq!(texts("\"a\rb\""), ["a\rb"]);
    }

    #[test]
    fn underscore_separators_in_number_literals() {
        let file = SourceFile::new("test.kl", "1_000_000");
        match parse_source(&file).expect("integer should parse") {
            Expr::Int { value, .. } => assert_eq!(value, 1_000_000),
            other => panic!("unexpected expression: {other:?}"),
        }

        let file = SourceFile::new("test.kl", "3_000.5");
        match parse_source(&file).expect("double should parse") {
            Expr::Double { value, .. } => assert_eq!(value, 3_000.5),
            other => panic!("unexpected expression: {other:?}"),
        }

        // A trailing `_` is not part of the number: `1_` lexes the integer
        // `1` and leaves `_` as a separate token, so the two adjacent
        // expressions fail to parse rather than the `_` being swallowed.
        let file = SourceFile::new("test.kl", "1_");
        assert!(
            parse_source(&file).is_err(),
            "`1_` should not lex as a single number"
        );
    }

    #[test]
    fn byte_suffixes_leave_hexadecimal_digits_intact() {
        use super::IntLiteralKind::{Byte, Int};
        assert_eq!(Byte.suffix(), "B");
        for (text, expected, expected_kind) in [
            ("100B", 100, Byte),
            ("100BY", 100, Byte),
            ("0B", 0, Byte),
            ("2_55B", 255, Byte),
            ("0b1_101B", 13, Byte),
            ("0b1_101BY", 13, Byte),
            ("0xB", 11, Int),
            ("0X1B", 27, Int),
            ("0xA_B", 171, Int),
        ] {
            let file = SourceFile::new("test.kl", text);
            let Expr::Int { value, kind, span } = parse_source(&file).unwrap() else {
                panic!("expected an integer for {text}");
            };
            assert_eq!((value, kind), (expected, expected_kind), "{text}");
            assert_eq!(span.end, text.len());
        }
        for text in [
            "256B",
            "0b1_0000_0000B",
            "256BY",
            "-9223372036854775808B",
            "1 match { case 256B => 1 }",
        ] {
            let error = parse_source(&SourceFile::new("test.kl", text)).unwrap_err();
            assert!(
                error.message.contains("out of range for Byte"),
                "{text}: {error:?}"
            );
        }
    }

    #[test]
    fn old_byte_suffixes_are_reported_only_on_literal_tokens() {
        let text =
            "val name1BY = \"7BY\" /* 8BY */\n100B match { case 1BY => 0BY; case _ => 0xAB }";
        let file = SourceFile::new("test.kl", text);
        let spans = super::deprecated_byte_suffixes(&file);
        let expected = ["case 1BY", "=> 0BY"].map(|token| {
            let end = text.find(token).unwrap() + token.len();
            klassic_span::Span::new(end - 2, end)
        });
        assert_eq!(spans, expected);
    }

    #[test]
    fn hex_integer_literals() {
        for (source, expected) in [
            ("0xff", 255),
            ("0x1F", 31),
            ("0XFF", 255),
            ("0xff_ff", 65535),
        ] {
            let file = SourceFile::new("test.kl", source);
            match parse_source(&file).expect("hex integer should parse") {
                Expr::Int { value, .. } => assert_eq!(value, expected, "for {source}"),
                other => panic!("unexpected expression for {source}: {other:?}"),
            }
        }
        // `0x` with no hex digit is not a hex literal: `0` then identifier `x`.
        let file = SourceFile::new("test.kl", "0x");
        assert!(parse_source(&file).is_err(), "`0x` is not a hex literal");
    }

    #[test]
    fn scientific_notation_literals() {
        for (source, expected) in [
            ("1e3", 1000.0),
            ("1.0e9", 1.0e9),
            ("1.5e-3", 1.5e-3),
            ("2E2", 200.0),
        ] {
            let file = SourceFile::new("test.kl", source);
            match parse_source(&file).expect("scientific literal should parse") {
                Expr::Double { value, .. } => assert_eq!(value, expected, "for {source}"),
                other => panic!("unexpected expression for {source}: {other:?}"),
            }
        }
    }

    #[test]
    fn parses_lambda_and_function_definition() {
        let file = SourceFile::new(
            "test.kl",
            "def add(x, y) = x + y\nval f = (x, y) => add(x, y)\nf(1, 2)",
        );
        let expr = parse_source(&file).expect("program should parse");
        match expr {
            Expr::Block { expressions, .. } => assert_eq!(expressions.len(), 3),
            other => panic!("unexpected expression: {other:?}"),
        }

        let zero_arg = parse_source(&SourceFile::new("test.kl", "stopwatch( => { 1 })"))
            .expect("zero-arg lambda should parse");
        match zero_arg {
            Expr::Call { arguments, .. } => assert_eq!(arguments.len(), 1),
            other => panic!("unexpected zero-arg lambda expression: {other:?}"),
        }
    }

    #[test]
    fn parses_if_and_assignments() {
        let file = SourceFile::new("test.kl", "mutable a = 1\nif(a < 2) {\n  a += 1\n}\na");
        let expr = parse_source(&file).expect("program should parse");
        match expr {
            Expr::Block { expressions, .. } => assert_eq!(expressions.len(), 3),
            other => panic!("unexpected expression: {other:?}"),
        }
    }

    #[test]
    fn parses_list_literals_and_foreach() {
        let file = SourceFile::new("test.kl", "foreach(x in [1 2\n3]) {\n  x\n}");
        let expr = parse_source(&file).expect("program should parse");
        match expr {
            Expr::Foreach { .. } => {}
            other => panic!("unexpected expression: {other:?}"),
        }
    }

    #[test]
    fn parses_list_map_and_reduce_syntax() {
        let map = parse_source(&SourceFile::new("test.kl", "[1 2 3] map x => x + 1"))
            .expect("map syntax should parse");
        match map {
            Expr::Call {
                callee, arguments, ..
            } => {
                assert_eq!(arguments.len(), 1);
                match *callee {
                    Expr::Call {
                        callee, arguments, ..
                    } => {
                        assert_eq!(arguments.len(), 1);
                        match *callee {
                            Expr::Identifier { name, .. } => assert_eq!(name, "map"),
                            other => panic!("unexpected inner map callee: {other:?}"),
                        }
                    }
                    other => panic!("unexpected map callee: {other:?}"),
                }
            }
            other => panic!("unexpected map syntax expression: {other:?}"),
        }

        let reduce = parse_source(&SourceFile::new("test.kl", "[1 2 3] reduce 0 => r + e"))
            .expect("reduce syntax should parse");
        match reduce {
            Expr::Call {
                callee, arguments, ..
            } => {
                assert_eq!(arguments.len(), 1);
                match *callee {
                    Expr::Call {
                        callee, arguments, ..
                    } => {
                        assert_eq!(arguments.len(), 1);
                        match *callee {
                            Expr::Call {
                                callee, arguments, ..
                            } => {
                                assert_eq!(arguments.len(), 1);
                                match *callee {
                                    Expr::Identifier { name, .. } => assert_eq!(name, "foldLeft"),
                                    other => panic!("unexpected inner reduce callee: {other:?}"),
                                }
                            }
                            other => panic!("unexpected middle reduce callee: {other:?}"),
                        }
                    }
                    other => panic!("unexpected reduce callee: {other:?}"),
                }
            }
            other => panic!("unexpected reduce syntax expression: {other:?}"),
        }

        let trailing = parse_source(&SourceFile::new("test.kl", "map([1 2 3]){x => x + 1}"))
            .expect("trailing lambda call should parse");
        match trailing {
            Expr::Call {
                callee, arguments, ..
            } => {
                assert_eq!(arguments.len(), 1);
                assert!(matches!(*callee, Expr::Call { .. }));
            }
            other => panic!("unexpected trailing lambda expression: {other:?}"),
        }
    }

    #[test]
    fn parses_module_function_calls() {
        let file = SourceFile::new("test.kl", "FileOutput#write(\"x\", \"y\")");
        let expr = parse_source(&file).expect("program should parse");
        match expr {
            Expr::Call { callee, .. } => match *callee {
                Expr::Identifier { name, .. } => assert_eq!(name, "FileOutput#write"),
                other => panic!("unexpected callee: {other:?}"),
            },
            other => panic!("unexpected expression: {other:?}"),
        }

        let infix = parse_source(&SourceFile::new("test.kl", "%[\"x\": 1] Map#get \"x\""))
            .expect("infix module call should parse");
        match infix {
            Expr::Call { arguments, .. } => assert_eq!(arguments.len(), 2),
            other => panic!("unexpected infix expression: {other:?}"),
        }

        let fqcn = parse_source(&SourceFile::new("test.kl", "user.util#inc(41)"))
            .expect("fqcn selector should parse");
        match fqcn {
            Expr::Call { callee, .. } => match *callee {
                Expr::Identifier { name, .. } => assert_eq!(name, "user.util#inc"),
                other => panic!("unexpected fqcn callee: {other:?}"),
            },
            other => panic!("unexpected fqcn expression: {other:?}"),
        }

        let infix_hash = parse_source(&SourceFile::new("test.kl", "3 #cons []"))
            .expect("hash infix call should parse");
        match infix_hash {
            Expr::Call {
                callee, arguments, ..
            } => {
                assert_eq!(arguments.len(), 1);
                match *callee {
                    Expr::Call {
                        callee, arguments, ..
                    } => {
                        assert_eq!(arguments.len(), 1);
                        match *callee {
                            Expr::Identifier { name, .. } => assert_eq!(name, "cons"),
                            other => panic!("unexpected inner hash infix callee: {other:?}"),
                        }
                    }
                    other => panic!("unexpected hash infix callee: {other:?}"),
                }
            }
            other => panic!("unexpected hash infix expression: {other:?}"),
        }
    }

    #[test]
    fn parses_cleanup_suffix() {
        let expr = parse_source(&SourceFile::new(
            "test.kl",
            "while(true) { 1 } cleanup { 2 }",
        ))
        .expect("cleanup expression should parse");
        match expr {
            Expr::Cleanup { body, cleanup, .. } => {
                assert!(matches!(*body, Expr::While { .. }));
                assert!(matches!(*cleanup, Expr::Block { .. }));
            }
            other => panic!("unexpected cleanup expression: {other:?}"),
        }
    }

    #[test]
    fn parses_dynamic_casts_as_expressions() {
        let expr = parse_source(&SourceFile::new("test.kl", "val s: * = (100 :> *)\ns"))
            .expect("dynamic cast should parse");
        match expr {
            Expr::Block { expressions, .. } => assert_eq!(expressions.len(), 2),
            other => panic!("unexpected cast program: {other:?}"),
        }

        let null_expr = parse_source(&SourceFile::new("test.kl", "val f: ('a) => 'b = null\nf"))
            .expect("null should parse");
        match null_expr {
            Expr::Block { expressions, .. } => assert_eq!(expressions.len(), 2),
            other => panic!("unexpected null program: {other:?}"),
        }
    }

    #[test]
    fn parses_map_and_set_literals() {
        let map = parse_source(&SourceFile::new("test.kl", "%[\"a\": 1 \"b\": 2]"))
            .expect("map should parse");
        match map {
            Expr::MapLiteral { entries, .. } => assert_eq!(entries.len(), 2),
            other => panic!("unexpected map expression: {other:?}"),
        }

        let set = parse_source(&SourceFile::new("test.kl", "%(1 2 3)")).expect("set should parse");
        match set {
            Expr::SetLiteral { elements, .. } => assert_eq!(elements.len(), 3),
            other => panic!("unexpected set expression: {other:?}"),
        }
    }

    #[test]
    fn incomplete_input_is_marked() {
        let file = SourceFile::new("test.kl", "while(true) {");
        let error = parse_source(&file).expect_err("parse should fail");
        assert!(error.is_incomplete());
    }

    #[test]
    fn parses_module_headers_and_imports() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "module foo.bar\nimport Map as M\nimport Map.{size, get => _}\nsize(%[\"a\": 1])",
        ))
        .expect("module/import program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(expressions[0], Expr::ModuleHeader { .. }));
                assert!(matches!(
                    expressions[1],
                    Expr::Import {
                        alias: Some(_),
                        members: None,
                        ..
                    }
                ));
                assert!(matches!(
                    &expressions[2],
                    Expr::Import {
                        alias: None,
                        members: Some(_),
                        excludes,
                        ..
                    } if *excludes == vec!["get".to_string()].into()
                ));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_record_declarations_and_access() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "record Tuple<'a, 'b> {\n  _1: 'a\n  _2: 'b\n}\nval t = #Tuple(1, 2)\nt._1",
        ))
        .expect("record program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                match &expressions[0] {
                    Expr::RecordDeclaration {
                        type_params,
                        fields,
                        ..
                    } => {
                        assert_eq!(**type_params, vec!["'a".to_string(), "'b".to_string()]);
                        assert_eq!(fields.len(), 2);
                        assert_eq!(fields[0].name, "_1");
                        assert_eq!(
                            fields[0].annotation.as_ref().map(|ty| ty.text.as_str()),
                            Some("'a")
                        );
                        assert_eq!(fields[1].name, "_2");
                        assert_eq!(
                            fields[1].annotation.as_ref().map(|ty| ty.text.as_str()),
                            Some("'b")
                        );
                    }
                    other => panic!("unexpected record declaration: {other:?}"),
                }
                assert!(matches!(expressions[1], Expr::VarDecl { .. }));
                assert!(matches!(expressions[2], Expr::FieldAccess { .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_structural_record_literals() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "val show_int = record { show: (x: Int) => \"Int(\" + x + \")\" }\nshow_int.show(42)",
        ))
        .expect("record literal program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(expressions[0], Expr::VarDecl { .. }));
                assert!(matches!(expressions[1], Expr::Call { .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_embedded_macro_peg_rule_blocks() {
        let program = parse_source(&SourceFile::new("test.kl", "rule {\n  S = \"a\";\n}\n1"))
            .expect("embedded macro peg should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(expressions[0], Expr::PegRuleBlock { .. }));
                assert!(matches!(expressions[1], Expr::Int { value: 1, .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_typeclass_and_instance_declarations() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<Int> where {\n  def show(x: Int): String = \"Int: \" + x\n}\nshow(42)",
        ))
        .expect("typeclass program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(expressions[0], Expr::TypeClassDeclaration { .. }));
                assert!(matches!(expressions[1], Expr::InstanceDeclaration { .. }));
                assert!(matches!(expressions[2], Expr::Call { .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_constrained_polymorphic_function_declarations() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ndef display<'a>(x: 'a): String where Show<'a> = show(x)",
        ))
        .expect("constrained function should parse");
        match program {
            Expr::Block { expressions, .. } => match &expressions[1] {
                Expr::DefDecl { details, .. } => {
                    let DefDetails {
                        type_params,
                        constraints,
                        ..
                    } = &**details;
                    assert_eq!(type_params, &vec!["'a".to_string()]);
                    assert_eq!(constraints.len(), 1);
                    assert_eq!(constraints[0].class_name, "Show");
                    assert_eq!(constraints[0].arguments.len(), 1);
                    assert_eq!(constraints[0].arguments[0].text, "'a");
                }
                other => panic!("unexpected def declaration: {other:?}"),
            },
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_inline_constraint_shorthand() {
        // `<Show 'a>` is sugar for `<'a> where Show<'a>`.
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ndef display<Show 'a>(x: 'a): String = show(x)",
        ))
        .expect("inline-constraint function should parse");
        match program {
            Expr::Block { expressions, .. } => match &expressions[1] {
                Expr::DefDecl { details, .. } => {
                    let DefDetails {
                        type_params,
                        constraints,
                        ..
                    } = &**details;
                    assert_eq!(type_params, &vec!["'a".to_string()]);
                    assert_eq!(constraints.len(), 1);
                    assert_eq!(constraints[0].class_name, "Show");
                    assert_eq!(constraints[0].arguments.len(), 1);
                    assert_eq!(constraints[0].arguments[0].text, "'a");
                }
                other => panic!("unexpected def declaration: {other:?}"),
            },
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_inline_constraint_shorthand_multiple() {
        // Two constraints on the same type variable, plus another
        // type variable carrying its own constraint.
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ntypeclass Eq<'a> where {\n  equals: ('a, 'a) => Boolean\n}\ndef both<Show 'a, Eq 'a, Show 'b>(x: 'a, y: 'a, z: 'b): String = show(x)",
        ))
        .expect("multi-constraint function should parse");
        match program {
            Expr::Block { expressions, .. } => match &expressions[2] {
                Expr::DefDecl { details, .. } => {
                    let DefDetails {
                        type_params,
                        constraints,
                        ..
                    } = &**details;
                    // 'a appears twice in the source but is only added
                    // to type_params once; 'b is a separate parameter.
                    assert_eq!(type_params, &vec!["'a".to_string(), "'b".to_string()]);
                    assert_eq!(constraints.len(), 3);
                    assert_eq!(constraints[0].class_name, "Show");
                    assert_eq!(constraints[0].arguments[0].text, "'a");
                    assert_eq!(constraints[1].class_name, "Eq");
                    assert_eq!(constraints[1].arguments[0].text, "'a");
                    assert_eq!(constraints[2].class_name, "Show");
                    assert_eq!(constraints[2].arguments[0].text, "'b");
                }
                other => panic!("unexpected def declaration: {other:?}"),
            },
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn inline_and_where_constraints_compose() {
        // `<Show 'a>` plus an explicit `where Eq<'a>` clause.
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ntypeclass Eq<'a> where {\n  equals: ('a, 'a) => Boolean\n}\ndef both<Show 'a>(x: 'a, y: 'a): String where Eq<'a> = show(x)",
        ))
        .expect("mixed inline+where function should parse");
        match program {
            Expr::Block { expressions, .. } => match &expressions[2] {
                Expr::DefDecl { details, .. } => {
                    let constraints = &details.constraints;
                    assert_eq!(constraints.len(), 2);
                    // `where` clauses are parsed first, inline ones
                    // appended after.
                    assert_eq!(constraints[0].class_name, "Eq");
                    assert_eq!(constraints[1].class_name, "Show");
                }
                other => panic!("unexpected def declaration: {other:?}"),
            },
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_instance_constraints() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "typeclass Show<'a> where {\n  show: ('a) => String\n}\ninstance Show<List<'a>> where Show<'a> {\n  def show(xs: List<'a>): String = \"ok\"\n}",
        ))
        .expect("instance constraints should parse");
        match program {
            Expr::Block { expressions, .. } => match &expressions[1] {
                Expr::InstanceDeclaration { constraints, .. } => {
                    assert_eq!(constraints.len(), 1);
                    assert_eq!(constraints[0].class_name, "Show");
                    assert_eq!(constraints[0].arguments[0].text, "'a");
                }
                other => panic!("unexpected instance declaration: {other:?}"),
            },
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn parses_theorem_and_axiom_declarations() {
        let program = parse_source(&SourceFile::new(
            "test.kl",
            "trust theorem foo(x: Int): { true } = assert(true)\naxiom bar(): { foo(1) }",
        ))
        .expect("proof program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(
                    expressions[0],
                    Expr::TheoremDeclaration { trusted: true, .. }
                ));
                assert!(matches!(expressions[1], Expr::AxiomDeclaration { .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn the_most_negative_int_is_a_literal() {
        // The digits alone are one past `i64::MAX`; the minus is what makes
        // them a value, so the range check has to wait for it.
        let file = SourceFile::new("test.kl", "-9223372036854775808");
        let program = parse_source(&file).expect("program should parse");
        match program {
            Expr::Int { value, .. } => assert_eq!(value, i64::MIN),
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn a_larger_magnitude_is_still_out_of_range() {
        for source in ["9223372036854775808", "-9223372036854775809", "-1e0000000"] {
            let file = SourceFile::new("test.kl", source);
            if let Ok(program) = parse_source(&file) {
                // `-1e0000000` is a float and may parse; the integer cases
                // must not.
                assert!(
                    !matches!(program, Expr::Int { .. }),
                    "{source} should not be an int literal"
                );
            }
        }
    }

    #[test]
    fn an_assignment_takes_an_if_on_its_right() {
        let file = SourceFile::new("test.kl", "mutable x = 1\nx = if (true) 2 else 3");
        let program = parse_source(&file).expect("program should parse");
        match program {
            Expr::Block { expressions, .. } => {
                assert!(matches!(expressions[1], Expr::Assign { .. }));
            }
            other => panic!("unexpected program: {other:?}"),
        }
    }

    #[test]
    fn a_pattern_cannot_bind_the_same_name_twice() {
        for program in [
            "val (x, x) = (1, 2)",
            "(1, 2) match { case (x, x) => 0 }",
            "v match { case Some((x, Pair(1, x))) => 0 }",
            "v match { case Point { x; y = x } => 0 }",
            "v match { case #Point(x, x) => 0 }",
            "v match { case [x, x] => 0 }",
            "v match { case [x, ...x] => 0 }",
            "v match { case A(x) | B(x, x) => 0 }",
            "v match { case (x, None | Some(x)) => 0 }",
        ] {
            let error = parse_source(&SourceFile::new("test.kl", program)).expect_err(program);
            assert_eq!(error.message, "`x` is bound twice", "{program}");
            let start = program.rfind('x').unwrap();
            assert_eq!(
                error.span,
                Some(super::Span::new(start, start + 1)),
                "{program}"
            );
        }
    }

    #[test]
    fn a_declared_variant_is_a_constructor_pattern_whatever_its_spelling() {
        let source = "enum __A { case __N; case __C(x: Int) }\n\
                      __C(5) match { case __N => 0; case __C(x) => x }";
        let file = SourceFile::new("test.kl", source);
        parse_source(&file).expect("program should parse");
    }

    #[test]
    fn an_undeclared_underscore_name_is_still_a_binding() {
        let file = SourceFile::new("test.kl", "1 match { case _Rest => 99 }");
        parse_source(&file).expect("program should parse");
    }
}

/// Whether `expr` can be computed again: it only reads.
pub fn is_repeatable(expr: &Expr) -> bool {
    match expr {
        Expr::Identifier { .. } | Expr::Int { .. } | Expr::String { .. } => true,
        Expr::FieldAccess { target, .. } => is_repeatable(target),
        Expr::Unary { expr, .. } => is_repeatable(expr),
        Expr::Binary { lhs, rhs, .. } => is_repeatable(lhs) && is_repeatable(rhs),
        _ => false,
    }
}
