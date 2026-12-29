//! Warnings about code that does nothing: variables and imports nobody uses,
//! statements that cannot be reached, and values that are thrown away.
//!
//! Like the scan for `@deprecated`, this looks at the program as it was
//! parsed, before modules are spliced in, and only at the user's own file. It
//! goes by names, not types, and stays silent where it is not sure.

use klassic_span::collections::HashSet;

use klassic_span::{Diagnostic, Severity, SourceFile, Span};
use klassic_syntax::old_records::old_records;
use klassic_syntax::{BinaryOp, ExitKind, Expr, StringPart, is_default_name};

use crate::deprecation::{parsed_module, top_level};
use crate::{ParsedModule, REPL_SOURCE, STDLIB_MODULES, UserSourceView};

/// Methods of lists, maps, sets and strings that answer with a new one and
/// leave theirs alone, which is easily taken for a change.
const WITHOUT_EFFECT: &[&str] = &[
    "add",
    "concat",
    "distinct",
    "drop",
    "intersect",
    "lower",
    "merge",
    "put",
    "remove",
    "replace",
    "replaceAll",
    "substring",
    "take",
    "toLowerCase",
    "toUpperCase",
    "trim",
    "union",
    "upper",
];

/// The warnings about the user's part of the parsed program `expr`.
pub(crate) fn warnings(
    expr: &Expr,
    source: &SourceFile,
    view: &UserSourceView,
    modules: &[ParsedModule],
) -> Vec<Diagnostic> {
    let name = view.source.name();
    // What the REPL runs is made of everything entered so far, and an
    // expression given with `-e` is not kept.
    if name == REPL_SOURCE || name == "<expression>" {
        return Vec::new();
    }
    let start = view.prelude_byte_offset;
    let items: Vec<&Expr> = top_level(expr)
        .iter()
        .filter(|item| item.span().start >= start)
        .collect();
    let mut declared = HashSet::default();
    for item in &items {
        collect_functions(item, &mut declared);
    }
    for module in modules {
        if let Ok(parsed) = &module.parsed {
            collect_functions(parsed, &mut declared);
        }
    }
    for item in &items {
        if let Expr::Import { path, .. } = item {
            declared.extend(methods_with_effects(path));
        }
    }
    let mut lints = Lints {
        source,
        start,
        declared,
        found: Vec::new(),
    };
    lints.imports(&items, modules);
    for item in &items {
        if let Expr::ModuleHeader { private_at, .. } = item {
            for at in private_at {
                lints.warn(*at, "`private` is deprecated. Module definitions are private by default. Remove the modifier".to_owned());
            }
        }
    }
    let private = items.iter().find_map(|item| match item {
        Expr::ModuleHeader { private, .. } => Some(private.as_slice()),
        _ => None,
    });
    lints.program(&items, private);
    lints.habits(&items, private.is_some());
    lints.old_records(view);
    lints
        .found
        .sort_by_key(|warning| warning.span.map(|span| span.start));
    lints.found
}

fn collect_functions(expr: &Expr, into: &mut HashSet<String>) {
    if let Expr::DefDecl { name, .. } = expr {
        into.insert(name.clone());
    }
    expr.for_each_child(&mut |child| collect_functions(child, into));
}

/// The methods of a module of the standard library that change something and
/// have a name that elsewhere belongs to one that does not.
fn methods_with_effects(path: &str) -> impl Iterator<Item = String> {
    let module = STDLIB_MODULES.iter().find(|module| module.path == path);
    let lines = module.map_or("", |module| module.source).lines();
    lines.filter_map(|line| {
        let (name, rest) = line.trim_start().strip_prefix("def ")?.split_once('(')?;
        (rest.contains("): Unit =") && WITHOUT_EFFECT.contains(&name)).then(|| name.to_string())
    })
}

/// The names of variables and parameters anywhere in `expr`.
fn collect_variables(expr: &Expr, into: &mut HashSet<String>) {
    match expr {
        Expr::VarDecl { name, .. } => {
            into.insert(name.clone());
        }
        Expr::DefDecl { .. } | Expr::Lambda { .. } => {
            into.extend(expr.parameters().iter().cloned());
        }
        Expr::Foreach { binding, .. } => {
            into.insert(binding.clone());
        }
        _ => {}
    }
    expr.for_each_child(&mut |child| collect_variables(child, into));
}

impl Lints<'_> {
    /// `#Point(1, 2)`: one warning for the whole file, since `check --fix`
    /// changes all of it.
    fn old_records(&mut self, view: &UserSourceView) {
        let places = old_records(&view.source);
        let Some(first) = places.first() else {
            return;
        };
        let name = &view.source.text()[first.start + 1..first.end];
        let others = match places.len() {
            1 => String::new(),
            count => format!(", here and in {} other places", count - 1),
        };
        self.warn(
            Span::new(first.start + self.start, first.end + self.start),
            format!(
                "`#{name}` is the old way to write the record `{name}`{others}: the type is \
                 `{name}`, a value `{name} {{ field = value; ... }}`; `klassic check --fix` \
                 changes it"
            ),
        );
    }
}

struct Lints<'a> {
    source: &'a SourceFile,
    /// Where the user's file starts in `source`.
    start: usize,
    /// The functions and methods of the program and its own modules, whose
    /// effects are not known.
    declared: HashSet<String>,
    found: Vec<Diagnostic>,
}

impl Lints<'_> {
    fn warn(&mut self, span: Span, message: String) {
        // The parser makes some code itself, without a place of its own.
        if span.start < self.start {
            return;
        }
        let mut diagnostic = Diagnostic::compile(span, message);
        diagnostic.severity = Severity::Warning;
        self.found.push(diagnostic);
    }

    /// The names an import brings are looked for as words in the text, since
    /// types and patterns name them too.
    fn imports(&mut self, items: &[&Expr], modules: &[ParsedModule]) {
        if !items.iter().any(|item| matches!(item, Expr::Import { .. })) {
            return;
        }
        let mut text = self.source.text()[self.start..].to_string();
        for item in items {
            if let Expr::Import { span, .. } = item {
                let range = span.start - self.start..(span.end - self.start).min(text.len());
                let blank = " ".repeat(range.len());
                text.replace_range(range, &blank);
            }
        }
        let is_word = |c: char| c.is_alphanumeric() || c == '_';
        let words: HashSet<&str> = text.split(|c| !is_word(c)).collect();
        for item in items {
            let Expr::Import {
                path,
                alias,
                members,
                span,
                ..
            } = item
            else {
                continue;
            };
            if let Some(alias) = alias {
                if !words.contains(alias.as_str()) && !alias.starts_with('_') {
                    self.warn(*span, format!("nothing uses the import `{alias}`"));
                }
                continue;
            }
            if let Some(members) = members {
                let unused: Vec<String> = members
                    .iter()
                    .filter(|member| !words.contains(member.as_str()))
                    .map(|member| format!("`{member}`"))
                    .collect();
                // Whatever is listed, the methods of the module come along.
                let is_for_methods = || {
                    parsed_module(path, modules).is_some_and(|module| {
                        crate::deprecation::declarations(&module, true)
                            .any(|item| brings_method(item, &words))
                    })
                };
                if !unused.is_empty() && !(unused.len() == members.len() && is_for_methods()) {
                    let unused = unused.join(", ");
                    self.warn(*span, format!("nothing uses {unused} of this import"));
                }
                continue;
            }
            let Some(parsed) = parsed_module(path, modules) else {
                continue;
            };
            let mut brings = HashSet::default();
            let only_names = crate::deprecation::declarations(&parsed, true)
                .all(|item| names_brought(item, &mut brings));
            let last = path.rsplit('.').next().unwrap_or(path);
            if only_names
                && !words.contains(last)
                && !brings.iter().any(|name| words.contains(name.as_str()))
            {
                self.warn(*span, format!("nothing uses the import of `{path}`"));
            }
        }
    }

    /// The statements outside of functions. Those of a module may be used
    /// elsewhere, except for the ones named in `private`.
    fn program(&mut self, items: &[&Expr], private: Option<&[String]>) {
        let is_module = private.is_some();
        let private = private.unwrap_or_default();
        let matters = |name: &String, value: &Expr| {
            (!is_module || private.contains(name)) && !does_something(value)
        };
        self.sequence(items, matters, false);
        for item in items {
            if let Expr::DefDecl {
                name,
                span,
                body,
                details,
            } = item
                && !details.test
                && private.contains(name)
                && !name.starts_with(['_', '$'])
                && !is_default_name(name)
                && !items
                    .iter()
                    .any(|other| !std::ptr::eq(*other, *item) && reads(other, name))
            {
                let place = Span::new(span.start, body.span().start.max(span.start));
                let place = self.without_equals(place);
                self.warn(place, format!("nothing uses the private function `{name}`"));
            }
        }
    }

    /// Code that would do something in another language.
    fn habits(&mut self, items: &[&Expr], is_module: bool) {
        let mut variables = HashSet::default();
        for item in items {
            collect_variables(item, &mut variables);
        }
        for item in items {
            self.dollar_signs(item, &variables);
            self.patterns(item);
            self.templates(item);
        }
        let only_declares = |item: &&Expr| {
            matches!(
                item,
                Expr::DefDecl { .. }
                    | Expr::VarDecl { .. }
                    | Expr::Import { .. }
                    | Expr::RecordDeclaration { .. }
                    | Expr::EnumDeclaration { .. }
                    | Expr::TypeAlias { .. }
                    | Expr::ExtensionDeclaration { .. }
                    | Expr::TypeClassDeclaration { .. }
                    | Expr::InstanceDeclaration { .. }
                    | Expr::Unit { .. }
            )
        };
        if is_module || !items.iter().all(only_declares) {
            return;
        }
        for item in items {
            if let Expr::DefDecl {
                name,
                details,
                body,
                span,
                ..
            } = item
                && let params = &details.params
                && name == "main"
                && !items.iter().any(|other| reads(other, name))
            {
                let place = Span::new(span.start, body.span().start.max(span.start));
                let place = self.without_equals(place);
                let call = if params.is_empty() {
                    "main()"
                } else {
                    "main(CommandLine#args())"
                };
                self.warn(
                    place,
                    format!(
                        "nothing calls `main`; a program runs from its first line to its last, \
                         so end it with `{call}`"
                    ),
                );
            }
        }
    }

    /// `text.replaceAll("[^a-z]", "")`, which looks for just these characters.
    fn patterns(&mut self, expr: &Expr) {
        if let Expr::Call {
            callee, arguments, ..
        } = expr
            && let Expr::FieldAccess { field, .. } = callee.as_ref()
            && ["replace", "replaceAll", "split"].contains(&field.as_str())
            && !self.declared.contains(field)
            && let Some(Expr::String { value, span }) = arguments.first()
            && is_pattern(value)
            // `replaceAll` knows this one.
            && !(field == "replaceAll" && value == "[0-9]")
        {
            let instead = if field == "split" {
                "`regex(...).split(text)`"
            } else {
                "`regex(...).replace(text, (m) => ...)`"
            };
            self.warn(
                *span,
                format!(
                    "`{field}` looks for this text as it stands; for a pattern there is {instead} \
                     of `std.regex`"
                ),
            );
        }
        expr.for_each_child(&mut |child| self.patterns(child));
    }

    /// `format("%d of %d", [a, b])`, which only fills `{}`.
    fn templates(&mut self, expr: &Expr) {
        if let Expr::Call {
            callee, arguments, ..
        } = expr
            && matches!(callee.as_ref(), Expr::Identifier { name, .. } if name == "format")
            && !self.declared.contains("format")
            && let [
                Expr::String { value, span },
                Expr::ListLiteral { elements, .. },
            ] = arguments.as_slice()
            && !value.contains("{}")
            && !elements.is_empty()
        {
            self.warn(
                *span,
                "nothing is filled in: `format` puts the values where `{}` stands; for decimals \
                 there is `toFixed` of `std.format`"
                    .to_string(),
            );
        }
        expr.for_each_child(&mut |child| self.templates(child));
    }

    /// `"${x}"`, where `x` is a variable of the program.
    fn dollar_signs(&mut self, expr: &Expr, variables: &HashSet<String>) {
        let mut look = |text: &str, span: Span| {
            let is_word = |c: char| c.is_alphanumeric() || c == '_';
            let named = text.split("${").skip(1).find_map(|rest| {
                let name = rest.split(|c| !is_word(c)).next()?;
                (rest.contains('}') && variables.contains(name)).then_some(name)
            });
            if let Some(name) = named {
                let message =
                    format!("`${{{name}}}` is only text; `#{{{name}}}` stands for the value");
                self.warn(span, message);
            }
        };
        match expr {
            Expr::String { value, span } => look(value, *span),
            Expr::StringInterpolation { parts, span } => {
                for part in parts {
                    if let StringPart::Literal(text) = part {
                        look(text, *span);
                    }
                }
            }
            _ => {}
        }
        expr.for_each_child(&mut |child| self.dollar_signs(child, variables));
    }

    /// Statements that follow each other. `matters` says for which values it
    /// is worth a warning that nobody uses the variable. With `discarded`,
    /// nobody uses the value of the last statement either.
    fn sequence(
        &mut self,
        items: &[&Expr],
        matters: impl Fn(&String, &Expr) -> bool,
        discarded: bool,
    ) {
        for (index, item) in items.iter().enumerate() {
            let rest = &items[index + 1..];
            if let Expr::VarDecl {
                name, value, span, ..
            } = item
                && matters(name, value)
                && !rest.is_empty()
                && !name.starts_with(['_', '$'])
                && !items.iter().any(|other| reads(other, name))
            {
                // Point at the declaration, not at all of its value.
                let place = Span::new(span.start, value.span().start.max(span.start));
                let place = self.without_equals(place);
                let message = if rest.iter().any(|other| assigns(other, name)) {
                    format!("`{name}` is assigned, but nothing reads it")
                } else {
                    format!("nothing uses `{name}`; name it `_{name}` if that is meant")
                };
                self.warn(place, message);
            }
            if !rest.is_empty() || discarded {
                self.discard(item);
            }
            if let Some(next) = rest.first()
                && leaves(item)
                && !matches!(next, Expr::DefDecl { .. } | Expr::Unit { .. })
            {
                self.warn(next.span(), "this is never reached".to_string());
                break;
            }
        }
        for item in items {
            self.look_inside(item);
        }
    }

    /// `val x: Int = ` without what follows the name and the type.
    fn without_equals(&self, span: Span) -> Span {
        let text = &self.source.text()[span.start..span.end];
        let kept = text.trim_end().trim_end_matches('=').trim_end().len();
        Span::new(span.start, span.start + kept.max(1))
    }

    fn look_inside(&mut self, expr: &Expr) {
        match expr {
            Expr::Block { expressions, .. } => {
                let items: Vec<&Expr> = expressions.iter().collect();
                self.sequence(&items, |_, _| true, false);
            }
            Expr::While {
                condition, body, ..
            } => {
                self.look_inside(condition);
                self.loop_body(body);
            }
            Expr::Foreach { iterable, body, .. } => {
                self.look_inside(iterable);
                self.loop_body(body);
            }
            _ => {
                expr.for_each_child(&mut |child| self.look_inside(child));
            }
        }
    }

    fn loop_body(&mut self, body: &Expr) {
        match body {
            Expr::Block { expressions, .. } => {
                let items: Vec<&Expr> = expressions.iter().collect();
                self.sequence(&items, |_, _| true, true);
            }
            Expr::ExitTarget {
                kind: ExitKind::Continue,
                body,
                ..
            } => self.loop_body(body),
            other => {
                self.discard(other);
                self.look_inside(other);
            }
        }
    }

    /// `expr` stands where nobody uses its value.
    fn discard(&mut self, expr: &Expr) {
        match expr {
            Expr::If {
                then_branch,
                else_branch,
                ..
            } => {
                self.discard_last(then_branch);
                if let Some(branch) = else_branch {
                    self.discard_last(branch);
                }
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.discard_last(&arm.body);
                }
            }
            // A plain `0` or `""` often stands at the end of a branch to give
            // it the type of the other one.
            Expr::StringInterpolation { .. }
            | Expr::Identifier { .. }
            | Expr::Unary { .. }
            | Expr::Lambda { .. }
            | Expr::ListLiteral { .. }
            | Expr::MapLiteral { .. }
            | Expr::SetLiteral { .. }
            | Expr::RecordLiteral { .. } => {
                self.warn(expr.span(), "nothing uses this value".to_string());
            }
            Expr::Binary {
                op: BinaryOp::OrElse | BinaryOp::IfPresent,
                rhs,
                ..
            } => self.discard_last(rhs),
            // `ready && start()` is a short `if`.
            Expr::Binary { op, .. }
                if !matches!(op, BinaryOp::LogicalAnd | BinaryOp::LogicalOr) =>
            {
                self.warn(expr.span(), "nothing uses this value".to_string());
            }
            Expr::Call { callee, span, .. } => {
                if let Expr::FieldAccess { target, field, .. } = callee.as_ref()
                    && !matches!(target.as_ref(), Expr::Identifier { name, .. }
                        if name.starts_with(char::is_uppercase))
                    && WITHOUT_EFFECT.contains(&field.as_str())
                    && !self.declared.contains(field)
                {
                    self.warn(
                        *span,
                        format!(
                            "nothing uses this value; `{field}` changes nothing, it answers \
                             with a new value"
                        ),
                    );
                }
            }
            _ => {}
        }
    }

    /// The same for a branch, whose earlier statements are looked at as part
    /// of its block.
    fn discard_last(&mut self, branch: &Expr) {
        match branch {
            Expr::Block { expressions, .. } => {
                if let Some(last) = expressions.last() {
                    self.discard(last);
                }
            }
            other => self.discard(other),
        }
    }
}

/// Whether `text` is hardly meant as it stands: `\s+`, `[^a-z]`, `.*`.
fn is_pattern(text: &str) -> bool {
    let has_class = text.contains("[^")
        || ["a-z]", "A-Z]", "0-9]"]
            .iter()
            .any(|end| text.contains(end) && text.contains('['));
    let has_escape = ["\\s", "\\d", "\\w", "\\W", "\\D", "\\b"]
        .iter()
        .any(|escape| text.contains(escape));
    has_class || has_escape || text.contains(".*") || text.contains(".+")
}

/// Put the names a declaration of a module brings into `names`; false if the
/// item does something else, such as declare an instance or run code.
fn names_brought(item: &Expr, names: &mut HashSet<String>) -> bool {
    match item {
        Expr::DefDecl { name, .. } | Expr::VarDecl { name, .. } => {
            names.insert(name.clone());
        }
        Expr::ExtensionDeclaration { methods, .. } => {
            return methods.iter().all(|method| names_brought(method, names));
        }
        Expr::RecordDeclaration { name, .. } | Expr::TypeAlias { name, .. } => {
            names.insert(name.clone());
        }
        Expr::EnumDeclaration { name, variants, .. } => {
            names.insert(name.clone());
            names.extend(variants.iter().map(|variant| variant.name.clone()));
        }
        Expr::TypeClassDeclaration { name, methods, .. } => {
            names.insert(name.clone());
            names.extend(methods.iter().map(|method| method.name.clone()));
        }
        Expr::ModuleHeader { .. } | Expr::Import { .. } | Expr::Unit { .. } => {}
        _ => return false,
    }
    true
}

/// Whether `item` of a module declares an extension method that is among
/// `words`, or an instance, which is used without its name.
fn brings_method(item: &Expr, words: &HashSet<&str>) -> bool {
    match item {
        Expr::ExtensionDeclaration { methods, .. } => methods.iter().any(
            |method| matches!(method, Expr::DefDecl { name, .. } if words.contains(name.as_str())),
        ),
        Expr::InstanceDeclaration { .. } => true,
        _ => false,
    }
}

/// Whether `expr` uses the value of `name`. `x = x + 1` alone does not.
fn reads(expr: &Expr, name: &str) -> bool {
    match expr {
        Expr::Identifier { name: used, .. } => used == name,
        Expr::Assign {
            name: target,
            value,
            ..
        } if target == name => match value.as_ref() {
            Expr::Binary { lhs, rhs, .. } if matches!(lhs.as_ref(), Expr::Identifier { name: used, .. } if used == name) => {
                reads(rhs, name)
            }
            value => reads(value, name),
        },
        _ => {
            let mut found = false;
            expr.for_each_child(&mut |child| found = found || reads(child, name));
            found
        }
    }
}

fn assigns(expr: &Expr, name: &str) -> bool {
    if matches!(expr, Expr::Assign { name: target, .. } if target == name) {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |child| found = found || assigns(child, name));
    found
}

/// Whether working out `expr` may do something besides: `val quit = button(...)`
/// is there for the button.
fn does_something(expr: &Expr) -> bool {
    match expr {
        Expr::Call { .. } | Expr::Assign { .. } => true,
        Expr::Lambda { .. } => false,
        _ => {
            let mut found = false;
            expr.for_each_child(&mut |child| found = found || does_something(child));
            found
        }
    }
}

/// Whether nothing after `expr` in its block is reached.
fn leaves(expr: &Expr) -> bool {
    match expr {
        Expr::Exit { .. } => true,
        Expr::Block { expressions, .. } => expressions.iter().any(leaves),
        Expr::If {
            then_branch,
            else_branch: Some(else_branch),
            ..
        } => leaves(then_branch) && leaves(else_branch),
        _ => false,
    }
}
