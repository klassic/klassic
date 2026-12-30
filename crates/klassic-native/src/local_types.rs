//! Records, enums and extensions that a function or another block declares.
//!
//! They move to the top level, in front of what they are declared in, where
//! everything after this pass looks for types. Each gets a name of its own, by
//! which only the block it is from can mean it; messages and printed values
//! show the one that is written (`written_name`). What moves does not see the
//! variables of the block.

use klassic_span::collections::HashMap;

use klassic_syntax::{Expr, Pattern, RECORD_PATTERN, another_name, is_default_name};

use crate::type_names::with_words;

/// The new names of what a block declares.
#[derive(Default)]
struct Names {
    types: HashMap<String, String>,
    /// Constructors.
    cases: HashMap<String, String>,
}

pub(crate) fn lift_local_types(expr: &mut Expr, base: usize) {
    let Expr::Block { expressions, .. } = expr else {
        // A single expression: put the block around it that others have.
        let span = expr.span();
        let mut lifted = Vec::new();
        lift(expr, &mut lifted, base);
        if !lifted.is_empty() {
            lifted.push(std::mem::replace(expr, Expr::Unit { span }));
            *expr = Expr::Block {
                expressions: lifted,
                span,
            };
        }
        return;
    };
    let mut all = Vec::with_capacity(expressions.len());
    for mut item in std::mem::take(expressions) {
        let start = all.len();
        lift(&mut item, &mut all, base);
        // The lifted declarations are private implementation details even
        // when the function containing them is exported.
        if start < all.len() && start > 0 {
            let (before, added) = all.split_at_mut(start);
            if let Expr::ModuleHeader {
                name,
                hidden,
                private,
                ..
            } = &mut before[0]
            {
                for decl in added {
                    hidden.push(decl.span());
                    private.extend(crate::module_member_names(name, decl).into_iter().filter(
                        |member| !crate::prelude_names_of(name).contains(&member.as_str()),
                    ));
                }
            }
        }
        all.push(item);
    }
    *expressions = all;
}

fn lift(expr: &mut Expr, lifted: &mut Vec<Expr>, base: usize) {
    if let Expr::Block { expressions, .. } = expr
        && expressions.iter().any(moves)
    {
        let names = declared(expressions, base);
        for expression in expressions.iter_mut() {
            names.rename(expression);
        }
        for mut expression in std::mem::take(expressions) {
            if moves(&expression) {
                lift(&mut expression, lifted, base);
                lifted.push(expression);
            } else {
                expressions.push(expression);
            }
        }
    }
    expr.for_each_child_mut(&mut |child| lift(child, lifted, base));
}

fn moves(expr: &Expr) -> bool {
    match expr {
        Expr::RecordDeclaration { .. }
        | Expr::EnumDeclaration { .. }
        | Expr::TypeAlias { .. }
        | Expr::ExtensionDeclaration { .. } => true,
        // The default value of a field.
        Expr::DefDecl { name, .. } => is_default_name(name) && name.starts_with("__record_"),
        _ => false,
    }
}

fn declared(expressions: &[Expr], base: usize) -> Names {
    let mut names = Names::default();
    for expression in expressions {
        let renamed = |name: &str| another_name(name, expression.span().start - base);
        match expression {
            Expr::RecordDeclaration { name, .. } | Expr::TypeAlias { name, .. } => {
                names.types.insert(name.clone(), renamed(name));
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                names.types.insert(name.clone(), renamed(name));
                for variant in variants {
                    names
                        .cases
                        .insert(variant.name.clone(), renamed(&variant.name));
                }
            }
            _ => {}
        }
    }
    names
}

impl Names {
    fn rename(&self, expr: &mut Expr) {
        let ty = |name: &mut String| {
            if let Some(renamed) = self.types.get(name) {
                name.clone_from(renamed);
            }
        };
        let case = |name: &mut String| {
            if let Some(renamed) = self.cases.get(name) {
                name.clone_from(renamed);
            }
        };
        let text = |text: &mut String| {
            *text = with_words(text, |word| self.types.get(word).cloned());
        };
        expr.for_each_annotation_mut(&mut |annotation| text(&mut annotation.text));
        match expr {
            Expr::RecordDeclaration { name, fields, .. } => {
                ty(name);
                fields
                    .iter_mut()
                    .for_each(|field| text(&mut field.declared));
            }
            Expr::RecordConstructor { name, .. } => ty(name),
            Expr::TypeAlias { name, .. } => ty(name),
            Expr::EnumDeclaration { name, variants, .. } => {
                ty(name);
                variants
                    .iter_mut()
                    .for_each(|variant| case(&mut variant.name));
            }
            Expr::Identifier { name, .. } => case(name),
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.rename_pattern(&mut arm.pattern);
                }
            }
            _ => {}
        }
        expr.for_each_child_mut(&mut |child| self.rename(child));
    }

    fn rename_pattern(&self, pattern: &mut Pattern) {
        if let Pattern::Constructor { name, args, .. } = pattern {
            if let Some(record) = name.strip_prefix(RECORD_PATTERN) {
                if let Some(renamed) = self.types.get(record) {
                    *name = format!("{RECORD_PATTERN}{renamed}");
                }
            } else if let Some(renamed) = self.cases.get(name) {
                name.clone_from(renamed);
            }
            args.iter_mut().for_each(|part| self.rename_pattern(part));
        } else if let Pattern::Field { value, .. } = pattern {
            self.rename_pattern(value);
        }
    }
}
