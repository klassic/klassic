//! Types of one name in several modules.
//!
//! A program and its modules become one translation unit, where a name means
//! one type. Where two of them declare a record, an enum, a constructor, a
//! type class or its method of the same name, that of the module gets the
//! module's path as an ending, and so does each use that means it. Messages and
//! printed values leave the ending out (`written_name`).

use klassic_span::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{
    Expr, Pattern, RECORD_PATTERN, TypeAnnotation, TypeClassConstraint, separate_name,
};

use super::InlineImport;

/// What a unit declares: the program, the prelude, or a module.
#[derive(Default)]
struct Declared {
    /// Names visible only in the unit that declared them.
    private: HashSet<String>,
    /// Records, enums and type classes.
    types: HashSet<String>,
    /// Constructors and the methods of type classes, which expressions name.
    values: HashSet<String>,
    /// The functions and variables of the program, whose names stay as they
    /// are; those of modules have the module in them already.
    plain: HashSet<String>,
}

impl Declared {
    fn add(&mut self, item: &Expr) {
        match item {
            Expr::ModuleHeader { private, .. } => self.private.extend(private.iter().cloned()),
            Expr::RecordDeclaration { name, .. } | Expr::TypeAlias { name, .. } => {
                self.types.insert(name.clone());
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                self.types.insert(name.clone());
                self.values
                    .extend(variants.iter().map(|variant| variant.name.clone()));
            }
            Expr::TypeClassDeclaration { name, methods, .. } => {
                self.types.insert(name.clone());
                self.values
                    .extend(methods.iter().map(|method| method.name.clone()));
            }
            Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => {
                self.plain.insert(name.clone());
            }
            Expr::Block { expressions, .. } => expressions.iter().for_each(|item| self.add(item)),
            _ => {}
        }
    }

    fn of(unit: &Expr) -> Self {
        let mut declared = Self::default();
        declared.add(unit);
        declared
    }

    fn has(&self, kind: Kind, name: &str) -> bool {
        match kind {
            Kind::Type => self.types.contains(name),
            Kind::Value => self.values.contains(name),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
enum Kind {
    Type,
    Value,
}

/// Stands for the path of the program. No module has it.
const PROGRAM: &str = "0";

/// The unit whose names are being resolved.
#[derive(Clone, Copy)]
pub(crate) enum Unit<'a> {
    Prelude,
    Program,
    Module(&'a str),
}

/// What a name that several modules declare means in one unit.
enum Meaning {
    /// The one that has its name as written, or no declaration at all.
    Plain,
    Module(String),
    Hidden(String),
    Unclear(String, String),
}

pub(crate) struct TypeNames<'a> {
    prelude: Declared,
    program: Declared,
    modules: HashMap<&'a str, Declared>,
    imports: &'a HashMap<String, Vec<InlineImport>>,
    program_imports: &'a [InlineImport],
    /// The names that more than one unit declares.
    shared: HashSet<(Kind, String)>,
}

impl<'a> TypeNames<'a> {
    /// `prelude_end` is where the program begins in the text of `program`.
    pub(crate) fn new(
        program: &Expr,
        prelude_end: usize,
        modules: &'a HashMap<String, Expr>,
        imports: &'a HashMap<String, Vec<InlineImport>>,
        program_imports: &'a [InlineImport],
    ) -> Self {
        let mut prelude = Declared::default();
        let mut own = Declared::default();
        let items = match program {
            Expr::Block { expressions, .. } => expressions.as_slice(),
            single => std::slice::from_ref(single),
        };
        for item in items {
            if item.span().start < prelude_end {
                prelude.add(item);
            } else {
                own.add(item);
            }
        }
        let modules: HashMap<&str, Declared> = modules
            .iter()
            .map(|(path, module)| (path.as_str(), Declared::of(module)))
            .collect();
        let mut seen = HashSet::default();
        let mut shared = HashSet::default();
        for unit in [&prelude, &own].into_iter().chain(modules.values()) {
            let types = unit.types.iter().map(|name| (Kind::Type, name.clone()));
            let values = unit.values.iter().map(|name| (Kind::Value, name.clone()));
            for name in types.chain(values) {
                // Non-exported declarations need a module-local name even
                // when there isn't a second declaration to collide with.
                if !seen.insert(name.clone()) || unit.private.contains(&name.1) {
                    shared.insert(name);
                }
            }
        }
        // A function of the program takes the place of a constructor or a
        // method as well.
        for name in prelude.plain.iter().chain(&own.plain) {
            let name = (Kind::Value, name.clone());
            if modules
                .values()
                .any(|module| module.values.contains(&name.1))
            {
                shared.insert(name);
            }
        }
        Self {
            prelude,
            program: own,
            modules,
            imports,
            program_imports,
            shared,
        }
    }

    fn imports_of(&self, unit: Unit) -> &'a [InlineImport] {
        match unit {
            Unit::Prelude => &[],
            Unit::Program => self.program_imports,
            Unit::Module(path) => self.imports.get(path).map_or(&[], Vec::as_slice),
        }
    }

    fn meaning(&self, unit: Unit, kind: Kind, name: &str) -> Meaning {
        if !self.shared.contains(&(kind, name.to_owned())) {
            return Meaning::Plain;
        }
        match unit {
            Unit::Prelude => return Meaning::Plain,
            // The library goes on using what the prelude declares.
            Unit::Program if self.program.has(kind, name) && self.prelude.has(kind, name) => {
                return Meaning::Module(PROGRAM.to_owned());
            }
            Unit::Program
                if self.program.has(kind, name)
                    || kind == Kind::Value && self.program.plain.contains(name) =>
            {
                return Meaning::Plain;
            }
            Unit::Module(path) if self.modules[path].has(kind, name) => {
                return Meaning::Module(path.to_owned());
            }
            _ => {}
        }
        let declares = |path: &str| {
            self.modules
                .get(path)
                .is_some_and(|module| module.has(kind, name) && !module.private.contains(name))
        };
        let imports = self.imports_of(unit);
        // An import that says the name counts most, then those that bring in
        // everything, then those that only name something else.
        let named = |import: &&InlineImport| matches!(&import.members, Some(members) if members.iter().any(|member| member == name));
        let whole = |import: &&InlineImport| {
            import.alias.is_none()
                && import.members.is_none()
                && !import.excludes.iter().any(|excluded| excluded == name)
        };
        let excluded =
            |import: &&InlineImport| import.excludes.iter().any(|excluded| excluded == name);
        let classes: [Vec<&str>; 3] = [
            imports.iter().filter(named).map(path_of).collect(),
            imports.iter().filter(whole).map(path_of).collect(),
            imports
                .iter()
                .filter(|import| {
                    !excluded(import) && (kind == Kind::Type || import.alias.is_none())
                })
                .map(path_of)
                .collect(),
        ];
        for paths in classes {
            if let Some(meaning) = one_of(paths.into_iter().filter(|path| declares(path))) {
                return meaning;
            }
        }
        if self.prelude.has(kind, name) {
            return Meaning::Plain;
        }
        // A type of a module that an imported module imports has no other way to
        // be named than this.
        let mut reached = HashSet::default();
        let mut open: Vec<&InlineImport> = imports.iter().collect();
        while let Some(import) = open.pop() {
            if reached.insert(import.path.as_str())
                && let Some(further) = self.imports.get(&import.path)
            {
                open.extend(further);
            }
        }
        let mut reached: Vec<&str> = reached.into_iter().collect();
        reached.sort_unstable();
        if let Some(meaning) = one_of(reached.iter().copied().filter(|path| declares(path))) {
            return meaning;
        }
        if kind == Kind::Type
            && (klassic_types::is_basic_type(name)
                || matches!(name, "Array" | "Prop" | "Num" | "Plus"))
        {
            return Meaning::Plain;
        }
        if let Some(path) = reached.into_iter().find(|path| {
            self.modules
                .get(path)
                .is_some_and(|module| module.has(kind, name) && module.private.contains(name))
        }) {
            return Meaning::Hidden(path.to_owned());
        }
        Meaning::Plain
    }

    /// `path#name` of each constructor and method of a module, and its name in
    /// the whole program.
    pub(crate) fn values_of(&self, path: &str) -> Vec<(String, String)> {
        let Some(module) = self.modules.get(path) else {
            return Vec::new();
        };
        let values = module
            .values
            .iter()
            .filter(|name| !module.private.contains(*name))
            .map(|name| {
                let whole = if self.shared.contains(&(Kind::Value, name.clone())) {
                    separate_name(path, name)
                } else {
                    name.clone()
                };
                (format!("{path}#{name}"), whole)
            });
        values.collect()
    }

    /// What the constructors and methods that several units declare are called
    /// in the whole program, and which are unclear in this unit and why.
    pub(crate) fn values(&self, unit: Unit) -> (HashMap<String, String>, HashMap<String, String>) {
        let mut names = HashMap::default();
        let mut unclear = HashMap::default();
        for (kind, name) in &self.shared {
            if *kind != Kind::Value {
                continue;
            }
            match self.meaning(unit, Kind::Value, name) {
                Meaning::Plain => {}
                Meaning::Module(path) => {
                    names.insert(name.clone(), separate_name(&path, name));
                }
                Meaning::Unclear(one, other) => {
                    unclear.insert(name.clone(), unclear_message(name, &one, &other));
                }
                Meaning::Hidden(path) => {
                    unclear.insert(name.clone(), super::private_message(&path, name));
                }
            }
        }
        (names, unclear)
    }

    /// Whether the unit itself declares a constructor or method of this name.
    pub(crate) fn declares_value(&self, unit: Unit, name: &str) -> bool {
        let declared = match unit {
            Unit::Prelude => &self.prelude,
            Unit::Program => &self.program,
            Unit::Module(path) => &self.modules[path],
        };
        declared.values.contains(name)
    }

    /// Give the declarations and types in `expr` their names. The constructors
    /// and methods that expressions name are left to the pass that knows the
    /// local variables.
    pub(crate) fn rename(&self, unit: Unit, expr: &mut Expr) -> Result<(), Diagnostic> {
        if let Unit::Module(path) = unit {
            // The type checker resolves uses after it knows the receiver.
            // Separate the definitions now, before checking for clashes.
            let decls = match &mut *expr {
                Expr::Block { expressions, .. } => expressions.as_mut_slice(),
                single => std::slice::from_mut(single),
            };
            for decl in decls {
                if let Expr::ExtensionDeclaration {
                    private_to: Some(_),
                    methods,
                    ..
                } = decl
                {
                    for method in methods {
                        if let Expr::DefDecl { name, .. } = method {
                            *name = separate_name(path, name);
                        }
                    }
                }
            }
        }
        if self.shared.is_empty() || matches!(unit, Unit::Prelude) {
            return Ok(());
        }
        let mut renamer = Renamer {
            names: self,
            unit,
            parameters: Vec::new(),
            error: None,
        };
        renamer.visit(expr);
        renamer.error.map_or(Ok(()), Err)
    }
}

fn path_of(import: &InlineImport) -> &str {
    &import.path
}

/// The module if all of them are the same.
fn one_of<'p>(mut paths: impl Iterator<Item = &'p str>) -> Option<Meaning> {
    let first = paths.next()?;
    Some(match paths.find(|path| *path != first) {
        Some(other) => Meaning::Unclear(first.to_owned(), other.to_owned()),
        None => Meaning::Module(first.to_owned()),
    })
}

pub(crate) fn unclear_message(name: &str, one: &str, other: &str) -> String {
    format!(
        "both `{one}` and `{other}` declare `{name}`; say which one is meant with \
         `import {one}.{{{name}}}`"
    )
}

/// The text of an annotation with other names for the types in it. A name with
/// a `:` behind it is the field of a structural record, one behind a `'` a
/// variable.
pub(crate) fn with_words(text: &str, mut renamed: impl FnMut(&str) -> Option<String>) -> String {
    let is_part = |c: char| c.is_ascii_alphanumeric() || c == '_';
    let mut result = String::with_capacity(text.len());
    let mut rest = text;
    while let Some(start) = rest.find(is_part) {
        let (before, from) = rest.split_at(start);
        let end = from.find(|c| !is_part(c)).unwrap_or(from.len());
        let (word, after) = from.split_at(end);
        result.push_str(before);
        let is_type = !before.ends_with('\'') && !after.trim_start().starts_with(':');
        match is_type.then(|| renamed(word)).flatten() {
            Some(renamed) => result.push_str(&renamed),
            None => result.push_str(word),
        }
        rest = after;
    }
    result.push_str(rest);
    result
}

struct Renamer<'n, 'a> {
    names: &'n TypeNames<'a>,
    unit: Unit<'n>,
    /// The type parameters around the current place, which hide types.
    parameters: Vec<String>,
    error: Option<Diagnostic>,
}

impl Renamer<'_, '_> {
    fn name(&mut self, kind: Kind, name: &mut String, span: Span) {
        if kind == Kind::Type && self.parameters.contains(name) {
            return;
        }
        match self.names.meaning(self.unit, kind, name) {
            Meaning::Plain => {}
            Meaning::Module(path) => *name = separate_name(&path, name),
            Meaning::Hidden(path) => {
                self.error.get_or_insert_with(|| {
                    Diagnostic::compile(span, super::private_message(&path, name))
                });
            }
            Meaning::Unclear(one, other) => {
                self.error.get_or_insert_with(|| {
                    Diagnostic::compile(span, unclear_message(name, &one, &other))
                });
            }
        }
    }

    fn text(&mut self, text: &mut String, span: Span) {
        *text = with_words(text, |word| {
            let mut word = word.to_owned();
            self.name(Kind::Type, &mut word, span);
            Some(word)
        });
    }

    fn constraints(&mut self, constraints: &mut [TypeClassConstraint]) {
        for constraint in constraints {
            self.name(Kind::Type, &mut constraint.class_name, constraint.span);
        }
    }

    fn pattern(&mut self, pattern: &mut Pattern) {
        if let Pattern::Constructor { name, args, span } = pattern {
            if let Some(record) = name.strip_prefix(RECORD_PATTERN) {
                let mut record = record.to_owned();
                self.name(Kind::Type, &mut record, *span);
                *name = format!("{RECORD_PATTERN}{record}");
            } else {
                self.name(Kind::Value, name, *span);
            }
            for part in args {
                self.pattern(part);
            }
        } else if let Pattern::Field { value, .. } = pattern {
            self.pattern(value);
        }
    }

    fn visit(&mut self, expr: &mut Expr) {
        let around = self.parameters.len();
        self.parameters.extend(expr.type_params().iter().cloned());
        expr.for_each_annotation_mut(&mut |annotation: &mut TypeAnnotation| {
            let span = annotation.span;
            self.text(&mut annotation.text, span);
        });
        match expr {
            Expr::RecordDeclaration {
                name, fields, span, ..
            } => {
                self.name(Kind::Type, name, *span);
                for field in fields {
                    self.text(&mut field.declared, *span);
                }
            }
            Expr::RecordConstructor { name, span, .. } => self.name(Kind::Type, name, *span),
            Expr::TypeAlias { name, span, .. } => self.name(Kind::Type, name, *span),
            Expr::EnumDeclaration {
                name,
                variants,
                span,
                ..
            } => {
                self.name(Kind::Type, name, *span);
                for variant in variants {
                    self.name(Kind::Value, &mut variant.name, *span);
                }
            }
            Expr::TypeClassDeclaration {
                name,
                methods,
                span,
                ..
            } => {
                self.name(Kind::Type, name, *span);
                for method in methods {
                    self.name(Kind::Value, &mut method.name, *span);
                }
            }
            Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                constraints,
                methods,
                span,
                ..
            } => {
                let written = class_name.clone();
                self.name(Kind::Type, class_name, *span);
                self.name(Kind::Type, &mut for_type_annotation.name, *span);
                self.constraints(constraints);
                // The methods are those of the class, wherever it is declared.
                for method in methods {
                    if let Expr::DefDecl { name, .. } = method
                        && let Some(renamed) = self.method_of(class_name, &written, name)
                    {
                        *name = renamed;
                    }
                }
            }
            Expr::DefDecl { details, .. } => {
                let constraints = &mut details.constraints;
                self.constraints(constraints)
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.pattern(&mut arm.pattern);
                }
            }
            _ => {}
        }
        expr.for_each_child_mut(&mut |child| self.visit(child));
        self.parameters.truncate(around);
    }

    /// What `method` of a class is called, if that is not its name as written.
    fn method_of(&self, class: &str, written: &str, method: &str) -> Option<String> {
        let names = self.names;
        let mut declaring = names
            .modules
            .iter()
            .filter(|(path, module)| {
                module.types.contains(written)
                    && module.values.contains(method)
                    && (class == written || class == separate_name(path, written))
            })
            .map(|(path, _)| *path);
        let path = declaring.next()?;
        // A class that kept its name is that of the program if it has one.
        if class == written
            && (names.program.types.contains(written) || names.prelude.types.contains(written))
        {
            return None;
        }
        names
            .shared
            .contains(&(Kind::Value, method.to_owned()))
            .then(|| separate_name(path, method))
    }
}
