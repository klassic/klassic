//! `type State = Map<String, Int>`: other names of types.
//!
//! An alias is the type it stands for. Each annotation that has one is written
//! out here, once every unit of the program is in one tree and names that
//! several units declare are apart, so nothing after this pass knows of them.
//! The declarations stay, for the check of the types that they name.

use klassic_span::collections::HashMap;
use klassic_span::{Diagnostic, Span};
use klassic_types::is_builtin_type;

use klassic_syntax::{Expr, Pattern, RECORD_PATTERN, written_name};

struct Alias {
    parameters: Vec<String>,
    target: String,
    /// Where the declaration is.
    span: Span,
}

struct Aliases {
    by_name: HashMap<String, Alias>,
    /// The type parameters around the current place, which hide types.
    parameters: Vec<String>,
    /// The aliases that are being written out.
    open: Vec<String>,
}

/// Write out the aliases in the types of a program.
pub(crate) fn expand_aliases(expr: &mut Expr) -> Result<(), Diagnostic> {
    let mut aliases = Aliases {
        by_name: HashMap::default(),
        parameters: Vec::new(),
        open: Vec::new(),
    };
    aliases.collect(expr)?;
    if aliases.by_name.is_empty() {
        return Ok(());
    }
    aliases.visit(expr)
}

impl Aliases {
    fn collect(&mut self, expr: &Expr) -> Result<(), Diagnostic> {
        match expr {
            Expr::Block { expressions, .. } => {
                expressions.iter().try_for_each(|item| self.collect(item))?;
            }
            Expr::TypeAlias {
                name,
                type_params,
                target,
                span,
            } => {
                if is_builtin_type(name) {
                    return Err(Diagnostic::compile(
                        *span,
                        format!("`{name}` is a type of the language; choose a different name"),
                    ));
                }
                let alias = Alias {
                    parameters: type_params.clone(),
                    target: target.text.clone(),
                    span: *span,
                };
                self.by_name.insert(name.clone(), alias);
            }
            _ => {}
        }
        Ok(())
    }

    fn visit(&mut self, expr: &mut Expr) -> Result<(), Diagnostic> {
        let around = self.parameters.len();
        if let Expr::DefDecl { type_params, .. }
        | Expr::RecordDeclaration { type_params, .. }
        | Expr::EnumDeclaration { type_params, .. }
        | Expr::TypeAlias { type_params, .. }
        | Expr::TypeClassDeclaration { type_params, .. }
        | Expr::ExtensionDeclaration { type_params, .. } = expr
        {
            self.parameters.extend(type_params.iter().cloned());
        }
        if let Expr::TypeAlias { name, .. } = expr {
            self.open.push(name.clone());
        }
        let mut result = Ok(());
        expr.for_each_annotation_mut(&mut |annotation| {
            if result.is_ok() {
                match self.expand(&annotation.text, annotation.span) {
                    Ok(text) => annotation.text = text,
                    Err(error) => result = Err(error),
                }
            }
        });
        self.open.clear();
        result?;
        match expr {
            Expr::RecordDeclaration { fields, span, .. } => {
                for field in fields {
                    field.declared = self.expand(&field.declared, *span)?;
                }
            }
            Expr::InstanceDeclaration {
                for_type,
                for_type_annotation,
                ..
            } if self.by_name.contains_key(for_type) => {
                let is_part = |c: char| c.is_alphanumeric() || c == '_';
                let text = for_type_annotation.text.trim_start_matches(|c| !is_part(c));
                let end = text.find(|c| !is_part(c)).unwrap_or(text.len());
                *for_type = text[..end].to_owned();
            }
            Expr::RecordConstructor { name, .. } => {
                if let Some(record) = self.record_of(name) {
                    *name = record;
                }
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.pattern(&mut arm.pattern);
                }
            }
            _ => {}
        }
        let mut result = Ok(());
        expr.for_each_child_mut(&mut |child| {
            if result.is_ok() {
                result = self.visit(child);
            }
        });
        self.parameters.truncate(around);
        result
    }

    /// The record that `name` is another name of: with `type P = #Point`, a
    /// `#P(1, 2)` makes a `#Point`.
    fn record_of(&self, name: &str) -> Option<String> {
        let mut found = None;
        let mut name = name;
        // Aliases that go round have been refused where they are declared, or
        // are about to be.
        for _ in 0..=self.by_name.len() {
            let Some(alias) = self.by_name.get(name) else {
                break;
            };
            let target = alias.target.trim_start_matches('#');
            name = target.split('<').next().unwrap_or(target).trim();
            found = Some(name.to_owned());
        }
        found
    }

    fn pattern(&self, pattern: &mut Pattern) {
        if let Pattern::Constructor { name, args, .. } = pattern {
            if let Some(record) = name.strip_prefix(RECORD_PATTERN)
                && let Some(record) = self.record_of(record)
            {
                *name = format!("{RECORD_PATTERN}{record}");
            }
            args.iter_mut().for_each(|part| self.pattern(part));
        } else if let Pattern::Field { value, .. } = pattern {
            self.pattern(value);
        }
    }

    /// `text` with what its aliases stand for.
    fn expand(&mut self, text: &str, span: Span) -> Result<String, Diagnostic> {
        let is_part = |c: char| c.is_alphanumeric() || c == '_';
        let mut result = String::with_capacity(text.len());
        let mut rest = text;
        while let Some(start) = rest.find(is_part) {
            let (before, from) = rest.split_at(start);
            let end = from.find(|c| !is_part(c)).unwrap_or(from.len());
            let (word, mut after) = from.split_at(end);
            let is_type = !before.ends_with('\'')
                && !after.trim_start().starts_with(':')
                && !self.parameters.iter().any(|parameter| parameter == word);
            if !is_type || !self.by_name.contains_key(word) {
                result.push_str(before);
                result.push_str(word);
                rest = after;
                continue;
            }
            // `#P` for `type P = #Point` means the same as `P`.
            result.push_str(before.strip_suffix('#').unwrap_or(before));
            let mut arguments = Vec::new();
            if let Some(list) = after.trim_start().strip_prefix('<') {
                let (written, behind) = type_arguments(list);
                for argument in written {
                    arguments.push(self.expand(argument.trim(), span)?);
                }
                after = behind;
            }
            let target = self.target(word, &arguments, span)?;
            push_type(&mut result, &target, after);
            rest = after;
        }
        result.push_str(rest);
        Ok(result)
    }

    /// What `name` stands for with these arguments.
    fn target(
        &mut self,
        name: &str,
        arguments: &[String],
        span: Span,
    ) -> Result<String, Diagnostic> {
        let alias = &self.by_name[name];
        let shown = written_name(name);
        if self.open.iter().any(|open| open == name) {
            return Err(Diagnostic::compile(
                alias.span,
                format!(
                    "the type `{shown}` stands for itself; `enum` and `record` declare types \
                     that have themselves in them"
                ),
            ));
        }
        let expected = alias.parameters.len();
        if expected != arguments.len() {
            let plural = if expected == 1 { "" } else { "s" };
            return Err(Diagnostic::compile(
                span,
                format!(
                    "`{shown}` takes {expected} type argument{plural} but got {}",
                    arguments.len()
                ),
            ));
        }
        let given: HashMap<&str, &str> = alias
            .parameters
            .iter()
            .map(|parameter| parameter.trim_start_matches('\''))
            .zip(arguments.iter().map(String::as_str))
            .collect();
        let filled = with_parameters(&alias.target, &given);
        // The names in the target are those of the place it was written at.
        self.open.push(name.to_owned());
        let around = std::mem::take(&mut self.parameters);
        let result = self.expand(&filled, span);
        self.parameters = around;
        self.open.pop();
        result
    }
}

/// The target of an alias with types in place of its parameters.
fn with_parameters(target: &str, given: &HashMap<&str, &str>) -> String {
    let is_part = |c: char| c.is_alphanumeric() || c == '_';
    let mut result = String::with_capacity(target.len());
    let mut rest = target;
    while let Some(start) = rest.find(is_part) {
        let (before, from) = rest.split_at(start);
        let end = from.find(|c| !is_part(c)).unwrap_or(from.len());
        let (word, after) = from.split_at(end);
        match given.get(word) {
            Some(argument) if !after.trim_start().starts_with(':') => {
                result.push_str(before.strip_suffix('\'').unwrap_or(before));
                push_type(&mut result, argument, after);
            }
            _ => {
                result.push_str(before);
                result.push_str(word);
            }
        }
        rest = after;
    }
    result.push_str(rest);
    result
}

/// Add a type to an annotation that goes on with `after`.
fn push_type(annotation: &mut String, ty: &str, after: &str) {
    let after = after.trim_start();
    if has_arrow(ty) && (after.starts_with('?') || after.starts_with("=>")) {
        // `Handler?` is not a function whose result may be null.
        annotation.push_str(&format!("({ty})"));
    } else if after.starts_with('?') {
        annotation.push_str(ty.trim_end_matches('?'));
    } else {
        annotation.push_str(ty);
    }
}

/// Whether a type is one of functions, outside of any brackets.
fn has_arrow(ty: &str) -> bool {
    let mut depth = 0usize;
    let mut before = ' ';
    for c in ty.chars() {
        match c {
            '>' if before == '=' => {
                if depth == 0 {
                    return true;
                }
            }
            '<' | '(' | '{' => depth += 1,
            '>' | ')' | '}' => depth = depth.saturating_sub(1),
            _ => {}
        }
        before = c;
    }
    false
}

/// The types in front of the `>` that closes a list of them, and the text
/// behind it.
fn type_arguments(list: &str) -> (Vec<&str>, &str) {
    let mut arguments = Vec::new();
    let mut depth = 0usize;
    let mut start = 0;
    let mut before = ' ';
    for (at, c) in list.char_indices() {
        match c {
            '>' if before == '=' => {}
            '<' | '(' | '{' => depth += 1,
            '>' if depth == 0 => {
                arguments.push(&list[start..at]);
                return (arguments, &list[at + 1..]);
            }
            '>' | ')' | '}' => depth = depth.saturating_sub(1),
            ',' if depth == 0 => {
                arguments.push(&list[start..at]);
                start = at + 1;
            }
            _ => {}
        }
        before = c;
    }
    arguments.push(&list[start..]);
    (arguments, "")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn arguments_end_at_their_bracket() {
        let (arguments, rest) = type_arguments("(Int) => List<a>, Map<k, v>>?");
        assert_eq!(arguments, ["(Int) => List<a>", " Map<k, v>"]);
        assert_eq!(rest, "?");
    }

    #[test]
    fn functions_are_put_in_brackets() {
        let given = [("a", "(Int) => Int")].into_iter().collect();
        assert_eq!(with_parameters("List<'a>", &given), "List<(Int) => Int>");
        assert_eq!(with_parameters("a?", &given), "((Int) => Int)?");
        assert!(has_arrow("(Int) => Int") && !has_arrow("List<(Int) => Int>"));
    }
}
