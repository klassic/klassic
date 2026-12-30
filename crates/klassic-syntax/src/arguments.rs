//! Which argument of a call goes to which parameter, once some of them are
//! named and some are left out.

use klassic_span::{Diagnostic, Span};

use crate::{Expr, StringPart};

/// What a call has to know of the function it calls.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Signature {
    pub names: Vec<String>,
    /// How many of the last parameters have a default value.
    pub with_default: usize,
    /// Whether the default values can be computed at any time.
    pub constant_defaults: bool,
    /// Whether the names are those of the fields of a record.
    pub of_record: bool,
}

/// Where the value of one parameter comes from.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Source {
    /// The argument at this place of the call.
    Argument(usize),
    Default,
}

impl Signature {
    pub fn without_defaults(names: Vec<String>) -> Self {
        Self {
            names,
            with_default: 0,
            constant_defaults: true,
            of_record: false,
        }
    }

    /// The source of each parameter in a call with these arguments. `None`
    /// when the call can stay as it is, which includes calls with a wrong
    /// number of arguments: the type checker reports those.
    pub fn arrange(
        &self,
        arguments: &[Expr],
        span: Span,
    ) -> Result<Option<Vec<Source>>, Diagnostic> {
        let positional = arguments
            .iter()
            .take_while(|argument| !matches!(argument, Expr::NamedArgument { .. }))
            .count();
        let named = positional < arguments.len();
        let count = self.names.len();
        if !named && (positional >= count || positional + self.with_default < count) {
            return Ok(None);
        }
        if positional > count {
            return Err(Diagnostic::compile(
                span,
                format!(
                    "there are {count} parameters but {positional} arguments before the named ones"
                ),
            ));
        }
        let mut sources: Vec<Option<Source>> = vec![None; count];
        for (position, source) in sources.iter_mut().enumerate().take(positional) {
            *source = Some(Source::Argument(position));
        }
        for (position, argument) in arguments.iter().enumerate().skip(positional) {
            let Expr::NamedArgument { name, span, .. } = argument else {
                return Err(Diagnostic::compile(
                    argument.span(),
                    "an argument after a named one needs a name too",
                ));
            };
            let Some(parameter) = self.names.iter().position(|known| known == name) else {
                return Err(Diagnostic::compile(
                    *span,
                    format!(
                        "there is no {} `{name}`; {}",
                        self.part(),
                        self.known_names()
                    ),
                ));
            };
            if sources[parameter].is_some() {
                return Err(Diagnostic::compile(
                    *span,
                    format!("the {} `{name}` gets two values", self.part()),
                ));
            }
            sources[parameter] = Some(Source::Argument(position));
        }
        let first_default = count - self.with_default;
        sources
            .into_iter()
            .enumerate()
            .map(|(position, source)| match source {
                Some(source) => Ok(source),
                None if position >= first_default => Ok(Source::Default),
                None => Err(Diagnostic::compile(
                    span,
                    if self.of_record {
                        format!("the field `{}` needs a value", self.names[position])
                    } else {
                        format!("no argument for the parameter `{}`", self.names[position])
                    },
                )),
            })
            .collect::<Result<Vec<_>, _>>()
            .map(Some)
    }

    fn part(&self) -> &'static str {
        if self.of_record { "field" } else { "parameter" }
    }

    fn known_names(&self) -> String {
        // Parameters that are taken apart have no name of their own.
        let names: Vec<String> = self
            .names
            .iter()
            .filter(|name| !name.starts_with("__"))
            .map(|name| format!("`{name}`"))
            .collect();
        if names.is_empty() {
            "it has none to name".to_string()
        } else {
            format!("it has {}", names.join(", "))
        }
    }

    /// The arguments in the order of the parameters, and the declarations to
    /// put before the call: arguments are evaluated in the order they are
    /// written in, before the default values. `default` makes the value of a
    /// parameter that was left out.
    pub fn place(
        &self,
        arguments: Vec<Expr>,
        sources: &[Source],
        span: Span,
        default: impl FnMut(usize) -> Expr,
    ) -> (Vec<Expr>, Vec<Expr>) {
        self.place_at(arguments, sources, span.end, default)
    }

    /// As in `place`, with the end measured from the declaration start.
    /// Keep absolute spans on the expressions for diagnostics.
    pub fn place_at(
        &self,
        arguments: Vec<Expr>,
        sources: &[Source],
        local_end: usize,
        mut default: impl FnMut(usize) -> Expr,
    ) -> (Vec<Expr>, Vec<Expr>) {
        let mut values: Vec<Option<Expr>> = arguments
            .into_iter()
            .map(|argument| match argument {
                Expr::NamedArgument { value, .. } => Some(*value),
                other => Some(other),
            })
            .collect();
        let mut declarations = Vec::new();
        if !self.keeps_order(&values, sources) {
            for (position, slot) in values.iter_mut().enumerate() {
                let Some(value) = slot.take() else { continue };
                if effect(&value) == Effect::None {
                    *slot = Some(value);
                    continue;
                }
                // Moving an earlier declaration must not rename the
                // temporaries in a separately checked function.
                let name = format!("__argument_${local_end}_{position}");
                let span = value.span();
                declarations.push(declare(&name, value));
                *slot = Some(Expr::Identifier { name, span });
            }
        }
        let placed = sources
            .iter()
            .enumerate()
            .map(|(parameter, source)| match source {
                Source::Argument(position) => values[*position]
                    .take()
                    .expect("an argument goes to one parameter"),
                Source::Default => default(parameter),
            })
            .collect();
        (declarations, placed)
    }

    /// Whether nobody can tell that the arguments are evaluated in the order
    /// of the parameters.
    fn keeps_order(&self, values: &[Option<Expr>], sources: &[Source]) -> bool {
        let defaults = if self.constant_defaults {
            Effect::None
        } else {
            Effect::Acts
        };
        // In the order of the parameters: when each is due, and what it does.
        let steps: Vec<(usize, Effect)> = sources
            .iter()
            .map(|source| match source {
                Source::Argument(position) => (
                    *position,
                    values[*position].as_ref().map_or(Effect::None, effect),
                ),
                Source::Default => (values.len(), defaults),
            })
            .filter(|(_, effect)| *effect != Effect::None)
            .collect();
        steps.is_sorted_by_key(|(due, _)| *due)
            || steps.iter().all(|(_, effect)| *effect == Effect::Reads)
    }
}

/// `val name = value`.
pub fn declare(name: &str, value: Expr) -> Expr {
    Expr::VarDecl {
        mutable: false,
        name: name.to_string(),
        annotation: None,
        span: value.span(),
        value: Box::new(value),
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
enum Effect {
    /// The same value whenever it is computed.
    None,
    /// Depends on variables.
    Reads,
    /// May do anything.
    Acts,
}

/// Whether `expr` has the same value whenever it is computed, and does
/// nothing else.
pub fn is_constant(expr: &Expr) -> bool {
    effect(expr) == Effect::None
}

fn effect(expr: &Expr) -> Effect {
    fn all<'a>(parts: impl IntoIterator<Item = &'a Expr>) -> Effect {
        parts.into_iter().map(effect).max().unwrap_or(Effect::None)
    }
    match expr {
        Expr::Int { .. }
        | Expr::Double { .. }
        | Expr::Bool { .. }
        | Expr::String { .. }
        | Expr::Null { .. }
        | Expr::Unit { .. }
        | Expr::Lambda { .. } => Effect::None,
        Expr::Identifier { .. } => Effect::Reads,
        Expr::FieldAccess { target, .. } => effect(target).max(Effect::Reads),
        Expr::Unary { expr, .. } => effect(expr),
        Expr::Binary { lhs, rhs, .. } => effect(lhs).max(effect(rhs)),
        Expr::ListLiteral { elements, .. } | Expr::SetLiteral { elements, .. } => all(elements),
        Expr::MapLiteral { entries, .. } => all(entries.iter().flat_map(|(k, v)| [k, v])),
        Expr::RecordLiteral { fields, .. } => all(fields.iter().map(|(_, value)| value)),
        Expr::RecordConstructor { arguments, .. } => all(arguments),
        Expr::NamedArgument { value, .. } => effect(value),
        Expr::StringInterpolation { parts, .. } => {
            all(parts.iter().filter_map(|part| match part {
                StringPart::Interpolation(hole) => Some(hole.as_ref()),
                StringPart::Literal(_) => None,
            }))
        }
        Expr::If {
            condition,
            then_branch,
            else_branch,
            ..
        } => all([condition, then_branch]
            .into_iter()
            .chain(else_branch)
            .map(|part| part.as_ref())),
        _ => Effect::Acts,
    }
}
