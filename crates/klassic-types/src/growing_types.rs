//! Types that contain themselves at ever larger types, like
//! `enum Nested<a> { case End; case More(value: a, rest: Nested<List<a>>) }`.
//!
//! The compiler lays out a type for each type it is used at, and would never
//! come to an end with these.

use super::*;

/// How many types one declaration may lead to at different arguments. Changing
/// the order of four parameters gives 24.
const MOST: usize = 40;
/// How deep the arguments may be nested in each other.
const DEEPEST: usize = 12;

impl TypeChecker {
    pub(super) fn reject_growing_types(&self, expr: &Expr) -> Result<(), Diagnostic> {
        let declarations = match expr {
            Expr::Block { expressions, .. } => expressions,
            other => std::slice::from_ref(other),
        };
        for declaration in declarations {
            let (Expr::RecordDeclaration {
                name,
                type_params,
                span,
                ..
            }
            | Expr::EnumDeclaration {
                name,
                type_params,
                span,
                ..
            }) = declaration
            else {
                continue;
            };
            if type_params.is_empty() || !self.grows(name, type_params) {
                continue;
            }
            return Err(Diagnostic::compile(
                *span,
                format!(
                    "`{name}` contains itself at types that never stop growing, like `{name}<List<{first}>>` in `{name}<{first}>`",
                    first = type_params[0],
                ),
            ));
        }
        Ok(())
    }

    fn grows(&self, name: &str, type_params: &[String]) -> bool {
        let arguments = type_params.iter().cloned().map(Type::Generic).collect();
        let mut reached = vec![(name.to_owned(), arguments)];
        let mut next = 0;
        while next < reached.len() {
            for part in self.parts_of(&reached[next]) {
                let mut inside = Vec::new();
                if !collect(&part, 0, &mut inside) {
                    return true;
                }
                for found in inside {
                    if !reached.contains(&found) {
                        reached.push(found);
                    }
                }
            }
            next += 1;
            let same = reached.iter().filter(|(other, _)| other == name);
            if same.count() > MOST {
                return true;
            }
            // Another declaration grows, which is reported there.
            if reached.len() > MOST * MOST {
                return false;
            }
        }
        false
    }

    /// The types of what a record or an enum has inside.
    fn parts_of(&self, (name, arguments): &(String, Vec<Type>)) -> Vec<Type> {
        let (type_params, parts): (_, Vec<&Type>) =
            if let Some(schema) = self.record_schemas.get(name) {
                let fields = schema.fields.iter().map(|(_, ty)| ty);
                (&schema.type_params, fields.collect())
            } else if let Some(schema) = self.enum_schemas.get(name) {
                let fields = schema.variants.iter().flat_map(|(_, fields)| fields);
                (&schema.type_params, fields.collect())
            } else {
                return Vec::new();
            };
        let substitutions = type_params
            .iter()
            .cloned()
            .zip(arguments.iter().cloned())
            .collect();
        parts
            .into_iter()
            .map(|part| substitute_generics(part, &substitutions))
            .collect()
    }
}

/// The records and enums in `ty`. `false` when it is nested too
/// deep.
fn collect(ty: &Type, depth: usize, found: &mut Vec<(String, Vec<Type>)>) -> bool {
    if depth > DEEPEST {
        return false;
    }
    match ty {
        Type::List(inner)
        | Type::Set(inner)
        | Type::Nullable(inner)
        | Type::StructuralRecord(inner) => collect(inner, depth + 1, found),
        Type::Map(key, value) => collect(key, depth + 1, found) && collect(value, depth + 1, found),
        // A row is as deep as it has fields.
        Type::RowExtend(_, field, rest) => {
            collect(field, depth + 1, found) && collect(rest, depth, found)
        }
        Type::Function(params, result) => {
            params.iter().all(|param| collect(param, depth + 1, found))
                && collect(result, depth + 1, found)
        }
        Type::Record(name, arguments) | Type::Enum(name, arguments) => {
            found.push((name.clone(), arguments.clone()));
            arguments
                .iter()
                .all(|argument| collect(argument, depth + 1, found))
        }
        // As a declaration has it that comes before the one of `head`.
        Type::Applied(head, arguments) => {
            if let Type::Named(name) = head.as_ref() {
                found.push((name.clone(), arguments.clone()));
            }
            arguments
                .iter()
                .all(|argument| collect(argument, depth + 1, found))
        }
        _ => true,
    }
}
