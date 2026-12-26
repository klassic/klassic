//! What the type variables of a signature stand for at a use, on the texts of
//! the types.

use klassic_span::collections::HashMap;

/// The words and signs of a type, `=>` being one.
fn tokens(text: &str) -> Vec<&str> {
    let mut found = Vec::new();
    let mut rest = text.trim_start();
    while let Some(first) = rest.chars().next() {
        let word = |c: char| c.is_alphanumeric() || matches!(c, '_' | '\'' | '#' | '.');
        let end = if word(first) {
            rest.find(|c| !word(c)).unwrap_or(rest.len())
        } else if rest.starts_with("=>") {
            2
        } else {
            first.len_utf8()
        };
        found.push(&rest[..end]);
        rest = rest[end..].trim_start();
    }
    found
}

fn is_variable(token: &str, type_params: &[String]) -> bool {
    token.starts_with('\'') || type_params.iter().any(|param| param == token)
}

/// `'a` and the declared parameter `a` are the same variable.
fn key(token: &str) -> String {
    token.trim_start_matches('\'').to_owned()
}

fn joined(tokens: &[&str]) -> String {
    let mut text = String::new();
    for (at, token) in tokens.iter().enumerate() {
        text.push_str(token);
        let next = tokens.get(at + 1).copied().unwrap_or("");
        if matches!(*token, "," | "=>" | ":" | ";") || next == "=>" {
            text.push(' ');
        }
    }
    text
}

/// Note in `known` what each variable in `written` is where the type is `used`.
/// It stops where the two differ in form.
pub(crate) fn bind(
    written: &str,
    used: &str,
    type_params: &[String],
    known: &mut HashMap<String, String>,
) {
    let written = tokens(written);
    let used = tokens(used);
    let mut at = 0;
    for (index, token) in written.iter().enumerate() {
        if !is_variable(token, type_params) {
            if used.get(at) != Some(token) {
                return;
            }
            at += 1;
            continue;
        }
        // The variable takes everything up to what follows it.
        let next = written.get(index + 1);
        let start = at;
        let mut depth = 0;
        while let Some(token) = used.get(at) {
            if depth == 0 && Some(token) == next {
                break;
            }
            match *token {
                "<" | "(" | "{" | "[" => depth += 1,
                ">" | ")" | "}" | "]" => depth -= 1,
                _ => {}
            }
            if depth < 0 {
                return;
            }
            at += 1;
        }
        if at == start {
            return;
        }
        known
            .entry(key(token))
            .or_insert_with(|| joined(&used[start..at]));
    }
}

/// `written` with what `known` says for each variable in it, or None if it does
/// not say it, or not as something that can stand anywhere in a type.
pub(crate) fn replace(
    written: &str,
    type_params: &[String],
    known: &HashMap<String, String>,
) -> Option<String> {
    let written = tokens(written);
    let mut result = Vec::with_capacity(written.len());
    for token in &written {
        if !is_variable(token, type_params) {
            result.push(*token);
            continue;
        }
        let found = known.get(&key(token))?;
        let plain = !found.contains("=>")
            && !tokens(found)
                .iter()
                .any(|token| *token == "_" || token.starts_with('\''));
        if !plain {
            return None;
        }
        result.push(found.as_str());
    }
    Some(joined(&result))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn bound(written: &[(&str, &str)], params: &[&str]) -> HashMap<String, String> {
        let params: Vec<String> = params.iter().map(|param| param.to_string()).collect();
        let mut known = HashMap::default();
        for (written, used) in written {
            bind(written, used, &params, &mut known);
        }
        known
    }

    #[test]
    fn variables_take_whole_types() {
        let known = bound(
            &[
                ("Map<String, 'a>", "Map<String, List<(Int, #P<Long>)>>"),
                ("('b) => 'c?", "((Int, String)) => Long?"),
                ("List<d>", "List<{x: Int}>"),
            ],
            &["d"],
        );
        let of = |name: &str| known.get(name).map(String::as_str);
        assert_eq!(of("a"), Some("List<(Int, #P<Long>)>"));
        assert_eq!(of("b"), Some("(Int, String)"));
        assert_eq!(of("c"), Some("Long"));
        assert_eq!(of("d"), Some("{x: Int}"));
        assert_eq!(
            replace("Array<('a, d)?>", &["d".to_owned()], &known).as_deref(),
            Some("Array<(List<(Int, #P<Long>)>, {x: Int})?>")
        );
        assert_eq!(replace("'e", &[], &known), None);
    }

    #[test]
    fn functions_and_other_forms_are_left_open() {
        let known = bound(&[("'a", "(Int) => Int"), ("List<'b>", "Int")], &[]);
        assert_eq!(replace("List<'a>", &[], &known), None);
        assert!(!known.contains_key("b"));
    }
}
