//! What the builtins do and what their parameters are called, from
//! `builtins.txt`: a line `name(parameters) -- text` for each function, and
//! `Type.name(parameters) -- text` for the methods that no function explains.

const LINES: &str = include_str!("builtins.txt");

/// What is known about a builtin.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct BuiltinDoc {
    /// The parameters: `(text, index)`, several groups for `f(a)(b)`. One whose
    /// type the checker does not know has it here: `(x: number)`.
    pub params: String,
    /// The type of the result, where the checker does not know it.
    pub result: Option<&'static str>,
    /// A sentence about it.
    pub text: &'static str,
}

/// What is written about the function `name`.
pub fn builtin_doc(name: &str) -> Option<BuiltinDoc> {
    let line = LINES
        .lines()
        .find_map(|line| line.strip_prefix(name)?.strip_prefix('(').map(|_| line))?;
    let (declaration, text) = line.split_once(" -- ")?;
    let end = declaration.rfind(')')? + 1;
    Some(BuiltinDoc {
        params: declaration[name.len()..end].to_owned(),
        result: declaration[end..].strip_prefix(": "),
        text,
    })
}

/// What is written about the method `name` of `receiver`, such as `List`:
/// under its own name, or that of the function whose first parameter is the
/// receiver.
pub fn builtin_method_doc(receiver: &str, name: &str) -> Option<BuiltinDoc> {
    if let Some(own) = builtin_doc(&format!("{receiver}.{name}")) {
        return Some(own);
    }
    let function = builtin_doc(&format!("{receiver}#{name}")).or_else(|| builtin_doc(name))?;
    let params = without_first(&function.params);
    Some(BuiltinDoc { params, ..function })
}

/// `(list)(f)` without its first group, `(text, index)` without `text`.
pub(super) fn without_first(params: &str) -> String {
    let behind_first = params.find([',', ')']).unwrap_or(params.len());
    let rest = &params[behind_first..];
    match rest.strip_prefix(", ") {
        Some(rest) => format!("({rest}"),
        None if rest.len() > 1 => rest[1..].to_owned(),
        None => "()".to_owned(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn methods_leave_out_the_receiver() {
        let params = |receiver, name| builtin_method_doc(receiver, name).map(|doc| doc.params);
        assert_eq!(
            params("String", "padStart"),
            Some("(width, fill)".to_owned())
        );
        assert_eq!(params("Map", "keys"), Some("()".to_owned()));
        assert_eq!(params("List", "map"), Some("(f)".to_owned()));
        assert_eq!(params("List", "nothing"), None);
    }

    /// Nothing is described that does not exist, or twice.
    #[test]
    fn every_line_is_about_a_builtin() {
        let known = crate::builtin_names();
        let mut seen = std::collections::BTreeSet::new();
        for line in LINES.lines() {
            let name = line.split('(').next().expect("a line has a first part");
            assert!(seen.insert(name), "{name} is there twice");
            assert!(line.contains(" -- ") && line.ends_with('.'), "{line}");
            match name.split_once('.') {
                Some((receiver, method)) => {
                    // Arrays are an enum of the prelude, unknown here.
                    let is_known = crate::has_builtin_method(receiver, method);
                    assert!(is_known || receiver == "Array", "{name}");
                }
                None => assert!(known.contains(name), "{name}"),
            }
        }
    }
}
