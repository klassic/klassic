use std::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, Span};
use klassic_syntax::{BinaryOp, Expr, IntLiteralKind, MatchArm, Pattern};

const TAG: &str = "kg:enum-tag";
const FIELD: &str = "kg:enum-field:";
const MISS: &str = "kg:match-miss";

#[derive(Clone, Debug)]
pub(crate) struct Variant {
    pub tag: i64,
    pub fields: Vec<String>,
}

impl Variant {
    pub(crate) fn layout_id(&self) -> u64 {
        self.tag as u64 + 15
    }
}

#[derive(Default, Clone)]
pub(crate) struct Enums {
    pub names: HashSet<String>,
    pub variants: HashMap<String, Variant>,
}

pub(crate) enum Operation<'a> {
    Tag,
    Field(usize, &'a str),
    Miss,
}

impl Enums {
    pub(crate) fn collect(expr: &Expr) -> Result<Self, Diagnostic> {
        let mut enums = Self::default();
        let items = match expr {
            Expr::Block { expressions, .. } => expressions.as_slice(),
            other => std::slice::from_ref(other),
        };
        for item in items {
            if let Expr::EnumDeclaration {
                name,
                type_params,
                variants,
                ..
            } = item
                && type_params.is_empty()
            {
                enums.names.insert(name.clone());
                for variant in variants {
                    let tag = enums.variants.len() as i64 + 1;
                    if enums
                        .variants
                        .insert(
                            variant.name.clone(),
                            Variant {
                                tag,
                                fields: variant
                                    .params
                                    .iter()
                                    .map(|(_, annotation)| annotation.text.clone())
                                    .collect(),
                            },
                        )
                        .is_some()
                    {
                        return Err(Diagnostic::compile(
                            variant.span,
                            "duplicate constructor in canonical enum lowering",
                        ));
                    }
                }
            }
        }
        Ok(enums)
    }

    pub(crate) fn inline_payloads(&self) -> bool {
        self.variants.len() <= 240
            && self
                .variants
                .values()
                .all(|variant| variant.fields.len() < 64)
    }

    pub(crate) fn layouts(&self) -> Vec<(u64, usize, u64)> {
        if !self.inline_payloads() {
            return Vec::new();
        }
        let mut layouts = self
            .variants
            .values()
            .map(|variant| {
                let references = variant
                    .fields
                    .iter()
                    .enumerate()
                    .fold(0, |mask, (index, ty)| {
                        if ty.trim() == "String" || self.names.contains(ty.trim()) {
                            mask | (1 << (index + 1))
                        } else {
                            mask
                        }
                    });
                (variant.layout_id(), variant.fields.len() + 1, references)
            })
            .collect::<Vec<_>>();
        layouts.sort_unstable();
        layouts
    }

    pub(crate) fn operation(&self, name: &str) -> Option<Operation<'_>> {
        if name == TAG {
            return Some(Operation::Tag);
        }
        if name == MISS {
            return Some(Operation::Miss);
        }
        let (variant, field) = name.strip_prefix(FIELD)?.split_once(':')?;
        let field = field.parse::<usize>().ok()?;
        Some(Operation::Field(
            field + 1,
            self.variants.get(variant)?.fields.get(field)?,
        ))
    }

    pub(crate) fn lower_match(
        &self,
        scrutinee: &Expr,
        arms: &[MatchArm],
        span: Span,
        identity: u64,
    ) -> Result<Expr, Diagnostic> {
        let name = format!("kg_match_{identity}");
        let reference = Expr::Identifier {
            name: name.clone(),
            span,
        };
        let mut fallback = None;
        for arm in arms.iter().rev() {
            let mut checks = Vec::new();
            let mut bindings = Vec::new();
            self.pattern(&arm.pattern, &reference, &mut checks, &mut bindings)?;
            // The failure is terminal. Keep a typed arm in the emitted block
            // so the backend can still use its ordinary expression merge.
            let alternative = fallback.unwrap_or_else(|| {
                let mut expressions = vec![call(MISS.to_owned(), vec![], span)];
                expressions.extend(bindings.clone());
                expressions.push(arm.body.clone());
                Expr::Block { expressions, span }
            });
            if let Some(guard) = &arm.guard {
                let mut expressions = bindings.clone();
                expressions.push(guard.clone());
                checks.push(Expr::Block {
                    expressions,
                    span: arm.span,
                });
            }
            bindings.push(arm.body.clone());
            let yes = Expr::Block {
                expressions: bindings,
                span: arm.span,
            };
            fallback = Some(
                if let Some(condition) = checks
                    .into_iter()
                    .reduce(|lhs, rhs| binary(lhs, BinaryOp::LogicalAnd, rhs, span))
                {
                    Expr::If {
                        condition: Box::new(condition),
                        then_branch: Box::new(yes),
                        else_branch: Some(Box::new(alternative)),
                        span: arm.span,
                    }
                } else {
                    yes
                },
            );
        }
        Ok(Expr::Block {
            expressions: vec![
                Expr::VarDecl {
                    mutable: false,
                    name,
                    annotation: None,
                    value: Box::new(scrutinee.clone()),
                    span,
                },
                fallback
                    .ok_or_else(|| Diagnostic::compile(span, "a match needs at least one arm"))?,
            ],
            span,
        })
    }

    fn pattern(
        &self,
        pattern: &Pattern,
        reference: &Expr,
        checks: &mut Vec<Expr>,
        bindings: &mut Vec<Expr>,
    ) -> Result<(), Diagnostic> {
        let span = pattern.span();
        let literal = match pattern {
            Pattern::Wildcard { .. } => return Ok(()),
            Pattern::Variable { name, .. } => {
                bindings.push(Expr::VarDecl {
                    mutable: false,
                    name: name.clone(),
                    annotation: None,
                    value: Box::new(reference.clone()),
                    span,
                });
                return Ok(());
            }
            Pattern::Constructor { name, args, .. } => {
                let variant = self.variants.get(name).ok_or_else(|| {
                    Diagnostic::compile(
                        span,
                        format!("constructor `{name}` is not supported by canonical enum lowering"),
                    )
                })?;
                checks.push(binary(
                    call(TAG.to_owned(), vec![reference.clone()], span),
                    BinaryOp::Equal,
                    Expr::Int {
                        value: variant.tag,
                        kind: IntLiteralKind::Int,
                        span,
                    },
                    span,
                ));
                for (index, argument) in args.iter().enumerate() {
                    let field = call(
                        format!("{FIELD}{name}:{index}"),
                        vec![reference.clone()],
                        span,
                    );
                    self.pattern(argument, &field, checks, bindings)?;
                }
                return Ok(());
            }
            Pattern::LiteralInt { value, .. } => Expr::Int {
                value: *value,
                kind: IntLiteralKind::Int,
                span,
            },
            Pattern::LiteralBool { value, .. } => Expr::Bool {
                value: *value,
                span,
            },
            Pattern::LiteralString { value, .. } => Expr::String {
                value: value.clone(),
                span,
            },
        };
        checks.push(binary(reference.clone(), BinaryOp::Equal, literal, span));
        Ok(())
    }
}

fn call(name: String, arguments: Vec<Expr>, span: Span) -> Expr {
    Expr::Call {
        callee: Box::new(Expr::Identifier { name, span }),
        arguments,
        span,
    }
}

fn binary(lhs: Expr, op: BinaryOp, rhs: Expr, span: Span) -> Expr {
    Expr::Binary {
        lhs: Box::new(lhs),
        op,
        rhs: Box::new(rhs),
        span,
    }
}

pub(crate) fn rename_pattern_bindings(
    pattern: &mut Pattern,
    rename: &mut impl FnMut(&str) -> String,
) {
    match pattern {
        Pattern::Variable { name, .. } => *name = rename(name),
        Pattern::Constructor { args, .. } => {
            for pattern in args {
                rename_pattern_bindings(pattern, rename);
            }
        }
        _ => {}
    }
}

pub(crate) fn offset_pattern(pattern: &mut Pattern, base: usize) {
    let span = match pattern {
        Pattern::Constructor { args, span, .. } => {
            for argument in args {
                offset_pattern(argument, base);
            }
            span
        }
        Pattern::Variable { span, .. }
        | Pattern::Wildcard { span }
        | Pattern::LiteralInt { span, .. }
        | Pattern::LiteralBool { span, .. }
        | Pattern::LiteralString { span, .. } => span,
    };
    span.start += base;
    span.end += base;
}
