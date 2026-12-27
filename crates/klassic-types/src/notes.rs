//! What an editor asks about a program: the types of its names, and what can
//! follow a `.`. Neither needs the program to be free of errors.

use std::collections::BTreeMap;

use klassic_span::Span;
use klassic_syntax::Expr;

use super::*;

/// The type of a use or a declaration of a name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypeNote {
    /// The name, the whole `target.name`, or the whole declaration.
    pub span: Span,
    pub ty: String,
}

/// Something that can follow the `.` behind a value.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Member {
    pub name: String,
    pub ty: String,
    pub is_method: bool,
}

#[derive(Clone, Debug, Default)]
pub struct ProgramNotes {
    pub types: Vec<TypeNote>,
    pub members: Vec<Member>,
    pub receivers: Vec<Receiver>,
}

/// What a field or method is taken from.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Receiver {
    /// Where the whole `target.name` ends.
    pub end: usize,
    /// The name of the target's type without its arguments, apart from those of
    /// other modules (`separate_name`); `None` for a type that has no name or
    /// is not settled.
    pub ty: Option<String>,
}

/// What `TypeChecker` writes down for `program_notes`.
#[derive(Default)]
pub(super) struct Notes {
    types: Vec<(Span, Type)>,
    /// Where the field ends whose place in the program is asked about.
    members_at: Option<usize>,
    members: BTreeMap<String, (Type, bool)>,
    receivers: Vec<(usize, Type)>,
}

/// The names `builtin_value_method_type` knows for some type.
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

/// The types of the names in a program, and the members that fit in place of
/// the field that ends at `members_at`.
pub fn program_notes(expr: &Expr, members_at: Option<usize>) -> ProgramNotes {
    let _scope = isolated::UserTypesGuard::enter();
    let mut checker = TypeChecker {
        notes: Some(Notes {
            members_at,
            ..Notes::default()
        }),
        ..TypeChecker::default()
    };
    checker.push_scope();
    checker.install_builtins();
    // Up to a mistake the notes are good, and mistakes are reported elsewhere.
    let _ = checker.infer_program(expr);
    let notes = checker.notes.take().unwrap_or_default();
    ProgramNotes {
        types: notes
            .types
            .iter()
            .map(|(span, ty)| TypeNote {
                span: *span,
                ty: display_type(&checker.resolve(ty)),
            })
            .collect(),
        members: notes
            .members
            .iter()
            .map(|(name, (ty, is_method))| Member {
                name: name.clone(),
                ty: display_type(&checker.resolve(ty)),
                is_method: *is_method,
            })
            .collect(),
        receivers: notes
            .receivers
            .iter()
            .map(|(end, ty)| Receiver {
                end: *end,
                ty: dispatch_key_for_type(&checker.resolve(ty)),
            })
            .collect(),
    }
}

impl TypeChecker {
    /// Write down the type of `expr` if it names or declares something.
    pub(super) fn note(&mut self, expr: &Expr, ty: &Type) {
        if self.notes.is_none() {
            return;
        }
        let ty = match expr {
            Expr::Identifier { .. } | Expr::FieldAccess { .. } => ty.clone(),
            Expr::VarDecl { name, .. } | Expr::DefDecl { name, .. } => match self.lookup(name) {
                Some(binding) => binding.ty.clone(),
                None => return,
            },
            _ => return,
        };
        if let Some(notes) = &mut self.notes {
            notes.types.push((expr.span(), ty));
        }
    }

    /// Note the declaration of an extension method: its type without the
    /// receiver, in which the type parameters of the extension keep their names.
    pub(super) fn note_method(
        &mut self,
        declaration: Span,
        ty: &Type,
        type_params: &[String],
        named: &HashMap<String, Type>,
    ) {
        let Type::Function(params, result) = ty else {
            return;
        };
        if self.notes.is_none() {
            return;
        }
        let names: HashMap<GenericVar, Type> = type_params
            .iter()
            .filter_map(|name| match self.resolve(named.get(name)?) {
                Type::Var(id) => Some((GenericVar::Type(id), Type::Named(name.clone()))),
                _ => None,
            })
            .collect();
        let shown = Type::Function(params[1..].to_vec(), result.clone());
        let shown = replace_generic_vars(&shown, &names);
        if let Some(notes) = &mut self.notes {
            notes.types.push((declaration, shown));
        }
    }

    /// Note what `field` is taken from, and collect the members of `target` if
    /// they are asked for there.
    pub(super) fn note_members(&mut self, field: Span, target: &Type) {
        if let Some(notes) = &mut self.notes {
            notes.receivers.push((field.end, target.clone()));
        }
        if self
            .notes
            .as_ref()
            .is_none_or(|notes| notes.members_at != Some(field.end))
        {
            return;
        }
        let target = self.resolve(target);
        let mut members = BTreeMap::new();
        for name in BUILTIN_METHODS {
            if let Some(ty) = self.builtin_value_method_type(&target, name) {
                members.insert((*name).to_string(), (ty, true));
            }
        }
        for name in extension_methods_of(&target) {
            if let Some(ty) = self.user_extension_method_type(&target, &name, field) {
                members.entry(name).or_insert((ty, true));
            }
        }
        for (name, ty) in self.fields_of(&target) {
            members.insert(name, (ty, false));
        }
        if let Some(notes) = &mut self.notes {
            notes.members = members;
        }
    }

    fn fields_of(&self, target: &Type) -> Vec<(String, Type)> {
        match target {
            Type::Record(name, _) | Type::Named(name) => {
                let args: &[Type] = match target {
                    Type::Record(_, args) => args,
                    _ => &[],
                };
                self.record_schemas
                    .get(name)
                    .into_iter()
                    .flat_map(|schema| &schema.fields)
                    .filter_map(|(field, _)| {
                        let ty = self.lookup_record_field_type(name, args, field)?;
                        Some((field.clone(), ty))
                    })
                    .collect()
            }
            Type::StructuralRecord(row) => {
                let mut fields = Vec::new();
                let mut row = row.as_ref();
                while let Type::RowExtend(name, ty, rest) = row {
                    fields.push((name.clone(), ty.as_ref().clone()));
                    row = rest;
                }
                fields
            }
            _ => Vec::new(),
        }
    }
}

/// The names of the extension methods for values of type `receiver`.
fn extension_methods_of(receiver: &Type) -> Vec<String> {
    let Some(key) = dispatch_key_for_type(receiver) else {
        return Vec::new();
    };
    USER_EXTENSION_METHODS.with(|registry| {
        registry
            .borrow()
            .keys()
            .filter(|(known, _)| *known == key)
            .map(|(_, method)| method.clone())
            .collect()
    })
}
