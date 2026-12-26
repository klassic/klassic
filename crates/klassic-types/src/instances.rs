//! What the type variables written in a signature stand for at one use, for a
//! copy of the function that has the types of that use.

use klassic_span::collections::HashMap;

use crate::{
    nullable_annotation, parse_type_application, split_function_type, split_top_level,
    split_top_level_multi,
};

/// The type each variable stands for, both as text.
#[derive(Debug, Default)]
pub struct WrittenInstances {
    type_params: Vec<String>,
    types: HashMap<String, String>,
}

impl WrittenInstances {
    /// `type_params` are the variables that are written without a quote.
    pub fn new(type_params: &[String]) -> Self {
        Self {
            type_params: type_params.to_vec(),
            types: HashMap::default(),
        }
    }

    /// Find out what the variables in `written` are when it stands for `used`.
    pub fn add(&mut self, written: &str, used: &str) {
        let written = written.trim();
        let used = used.trim();
        if self.is_variable(written) {
            // A type that is not known itself says nothing in a copy.
            if is_open(used) {
                return;
            }
            let known = self
                .types
                .entry(name(written).to_owned())
                .or_insert_with(|| used.to_owned());
            // An argument may be a `T` where the others are a `T?`.
            if nullable_annotation(used) == Some(known.as_str()) {
                *known = used.to_owned();
            }
            return;
        }
        if let Some(inner) = nullable_annotation(written) {
            if let Some(used) = nullable_annotation(used) {
                self.add(inner, used);
            }
            return;
        }
        if let Some((params, result)) = split_function_type(written) {
            if let Some((used_params, used_result)) = split_function_type(used) {
                let (params, used_params) = (list(&params), list(&used_params));
                if params.len() == used_params.len() {
                    for (written, used) in params.iter().zip(&used_params) {
                        self.add(written, used);
                    }
                }
                self.add(&result, &used_result);
            }
            return;
        }
        if let (Some(written), Some(used)) = (fields(written), fields(used)) {
            for (name, ty) in &written {
                if let Some((_, used)) = used.iter().find(|(other, _)| other == name) {
                    self.add(ty, used);
                }
            }
            return;
        }
        if let Some(inner) = in_parentheses(written) {
            self.add(inner, in_parentheses(used).unwrap_or(used));
            return;
        }
        if let (Some((_, args)), Some((_, used_args))) = (
            parse_type_application(written.trim_start_matches('#')),
            parse_type_application(used.trim_start_matches('#')),
        ) && args.len() == used_args.len()
        {
            for (written, used) in args.iter().zip(&used_args) {
                self.add(written, used);
            }
        }
    }

    /// `text` with the types in place of the variables, or `None` if it names
    /// one that is not known.
    pub fn instantiate(&self, text: &str) -> Option<String> {
        let mut out = String::with_capacity(text.len());
        let mut rest = text;
        while let Some(first) = rest.chars().next() {
            let quoted = first == '\'';
            if !quoted && !(first.is_alphanumeric() || first == '_') {
                out.push(first);
                rest = &rest[first.len_utf8()..];
                continue;
            }
            let start = usize::from(quoted);
            let length = rest[start..]
                .find(|ch: char| !(ch.is_alphanumeric() || ch == '_'))
                .map_or(rest.len(), |length| start + length);
            let (word, after) = rest.split_at(length);
            rest = after;
            // The name of a field: `{ a: Int }`.
            let is_field = !quoted && after.trim_start().starts_with(':');
            if is_field || !self.is_variable(word) {
                out.push_str(word);
                continue;
            }
            let ty = self.types.get(name(word))?;
            if after.starts_with('?') && split_function_type(ty).is_some() {
                out.push('(');
                out.push_str(ty);
                out.push(')');
            } else if after.starts_with('?') && nullable_annotation(ty).is_some() {
                out.push_str(ty);
                rest = &after[1..];
            } else {
                out.push_str(ty);
            }
        }
        Some(out)
    }

    fn is_variable(&self, text: &str) -> bool {
        text.strip_prefix('\'')
            .is_some_and(|name| name.chars().all(|ch| ch.is_alphanumeric() || ch == '_'))
            || self.type_params.iter().any(|param| param == text)
    }
}

/// `'a` and the declared parameter `a` are the same variable.
fn name(variable: &str) -> &str {
    variable.trim_start_matches('\'')
}

/// Whether a part of the type is not known.
fn is_open(text: &str) -> bool {
    text.split(|ch: char| !(ch.is_alphanumeric() || ch == '_' || ch == '\''))
        .any(|word| word == "_" || word.starts_with('\''))
}

/// The names and types in `{ x: Int; y: Int }`.
fn fields(text: &str) -> Option<Vec<(String, String)>> {
    let inner = text.strip_prefix('{')?.strip_suffix('}')?;
    split_top_level_multi(inner, &[',', ';'])
        .iter()
        .map(|field| {
            let (name, ty) = field.split_once(':')?;
            Some((name.trim().to_owned(), ty.trim().to_owned()))
        })
        .collect()
}

/// The parameters in the text in front of a `=>`.
fn list(params: &str) -> Vec<String> {
    match in_parentheses(params) {
        Some(inner) => split_top_level(inner, ','),
        None => vec![params.to_owned()],
    }
}

fn in_parentheses(text: &str) -> Option<&str> {
    text.trim().strip_prefix('(')?.strip_suffix(')')
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn variables_get_the_types_of_a_use() {
        let mut found = WrittenInstances::new(&["b".to_owned()]);
        found.add("List<'a>", "List<UInt8>");
        found.add(
            "(__Tuple2<'a, b>) => 'c?",
            "(__Tuple2<UInt8, Int?>) => Long?",
        );
        found.add("#Box<'d>", "Box<(Int, Int) => Int>");
        let instance = |text: &str| found.instantiate(text);
        assert_eq!(instance("'a?").as_deref(), Some("UInt8?"));
        assert_eq!(instance("b?").as_deref(), Some("Int?"));
        assert_eq!(
            instance("Map<String, 'c>").as_deref(),
            Some("Map<String, Long>")
        );
        assert_eq!(instance("'d?").as_deref(), Some("((Int, Int) => Int)?"));
        assert_eq!(instance("{ b: 'a }").as_deref(), Some("{ b: UInt8 }"));
        assert_eq!(instance("List<'e>"), None);
    }

    #[test]
    fn variables_take_whole_types() {
        let mut found = WrittenInstances::new(&["d".to_owned()]);
        found.add("Map<String, 'a>", "Map<String, List<(Int, #P<Long>)>>");
        found.add("('b) => 'c?", "((Int, String)) => Long?");
        found.add("List<{x: d}>", "List<{x: Int}>");
        let instance = |text: &str| found.instantiate(text);
        assert_eq!(instance("'b").as_deref(), Some("(Int, String)"));
        assert_eq!(instance("'c").as_deref(), Some("Long"));
        assert_eq!(
            instance("Array<('a, 'd)?>").as_deref(),
            Some("Array<(List<(Int, #P<Long>)>, Int)?>")
        );
    }

    #[test]
    fn types_that_are_not_known_and_other_forms_are_left_open() {
        let mut found = WrittenInstances::new(&[]);
        found.add("'a", "List<'t1>");
        found.add("List<'b>", "Int");
        assert_eq!(found.instantiate("'a"), None);
        assert_eq!(found.instantiate("'b"), None);
    }

    #[test]
    fn a_variable_for_a_value_and_a_nullable_one_is_nullable() {
        let mut found = WrittenInstances::new(&[]);
        found.add("'a", "UInt8");
        found.add("'a", "UInt8?");
        assert_eq!(found.instantiate("'a").as_deref(), Some("UInt8?"));
    }
}
