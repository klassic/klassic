//! `klassic test --coverage`: which lines of a program have run.
//!
//! A probe goes in front of every statement and every body of the program and
//! its modules: `if(__firstTime(n)) FileOutput#append(<file>, "n\n")`. So the
//! program needs nothing at its end, however it ends, and a probe that was
//! passed once costs a load and a jump. Probes are ordinary code, put in
//! before the types are checked.

use klassic_span::Span;
use klassic_syntax::{Expr, IntLiteralKind};

use crate::UserSourceView;

/// The environment variable that names the file a program with probes adds
/// the numbers of those it passes to, one in a line.
pub const COVERAGE_VARIABLE: &str = "KLASSIC_COVERAGE";

/// Where the probe with this index is.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Probe {
    /// The name the file was compiled with; for a module that of the module.
    pub file: String,
    pub line: usize,
}

/// Put probes into `expr`, and return where they are.
pub(crate) fn add_probes(expr: &mut Expr, view: &UserSourceView) -> Vec<Probe> {
    let mut adder = Adder {
        view,
        probes: Vec::new(),
        next: 0,
    };
    adder.visit(expr);
    adder.probes
}

/// Let `expr` begin with `__profileTo(<file>)`.
pub(crate) fn begin_profile(expr: &mut Expr, view: &UserSourceView) {
    let mut adder = Adder {
        view,
        probes: Vec::new(),
        next: 0,
    };
    let variable = adder.text(crate::PROFILE_VARIABLE.to_owned());
    let file = adder.call("Environment#get", vec![variable]);
    let begin = adder.call("__profileTo", vec![file]);
    let span = expr.span();
    let program = std::mem::replace(expr, Expr::Unit { span });
    let mut expressions = match program {
        Expr::Block { expressions, .. } => expressions,
        other => vec![other],
    };
    expressions.insert(0, begin);
    *expr = Expr::Block { expressions, span };
}

struct Adder<'a> {
    view: &'a UserSourceView,
    probes: Vec<Probe>,
    /// How many places were given to made-up code.
    next: usize,
}

impl Adder<'_> {
    fn visit(&mut self, expr: &mut Expr) {
        match expr {
            // The tests are not what is tested.
            Expr::DefDecl { details, .. } if details.test => {}
            Expr::TheoremDeclaration { .. }
            | Expr::AxiomDeclaration { .. }
            | Expr::TypeClassDeclaration { .. } => {}
            Expr::Block { expressions, .. } => {
                let statements = std::mem::take(expressions);
                for mut statement in statements {
                    self.visit(&mut statement);
                    if runs(&statement) {
                        expressions.extend(self.probe(statement.span()));
                    }
                    expressions.push(statement);
                }
            }
            Expr::DefDecl { body, .. } | Expr::Lambda { body, .. } => {
                self.visit(body);
                self.enter(body);
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                self.visit(condition);
                self.visit(then_branch);
                self.enter(then_branch);
                if let Some(branch) = else_branch {
                    self.visit(branch);
                    self.enter(branch);
                }
            }
            Expr::While {
                condition, body, ..
            } => {
                self.visit(condition);
                self.visit(body);
                self.enter(body);
            }
            Expr::Foreach { iterable, body, .. } => {
                self.visit(iterable);
                self.visit(body);
                self.enter(body);
            }
            Expr::Match {
                scrutinee, arms, ..
            } => {
                self.visit(scrutinee);
                for arm in arms {
                    if let Some(guard) = &mut arm.guard {
                        self.visit(guard);
                    }
                    self.visit(&mut arm.body);
                    self.enter(&mut arm.body);
                }
            }
            _ => expr.for_each_child_mut(&mut |child| self.visit(child)),
        }
    }

    /// Put a probe in front of `body`, unless it is a block, whose statements
    /// have their own.
    fn enter(&mut self, body: &mut Expr) {
        match body {
            Expr::Block { .. } => {}
            Expr::ExitTarget { body, .. } => self.enter(body),
            _ => {
                let span = body.span();
                if let Some(probe) = self.probe(span) {
                    let inner = std::mem::replace(body, Expr::Unit { span });
                    *body = Expr::Block {
                        expressions: vec![probe, inner],
                        span,
                    };
                }
            }
        }
    }

    /// A probe for what is written at `span`, if a user wrote it.
    fn probe(&mut self, span: Span) -> Option<Expr> {
        let place = self.view.place(span)?;
        if place.file.starts_with('<') {
            return None;
        }
        let number = self.probes.len();
        self.probes.push(Probe {
            file: place.file,
            line: place.line,
        });
        let number_node = Expr::Int {
            value: number as i64,
            kind: IntLiteralKind::Int,
            span: self.place(),
        };
        let first_time = self.call("__firstTime", vec![number_node]);
        let variable = self.text(COVERAGE_VARIABLE.to_owned());
        let file = self.call("Environment#get", vec![variable]);
        let line = self.text(format!("{number}\n"));
        let note = self.call("FileOutput#append", vec![file, line]);
        Some(Expr::If {
            condition: Box::new(first_time),
            then_branch: Box::new(note),
            else_branch: None,
            span: self.place(),
        })
    }

    fn text(&mut self, value: String) -> Expr {
        let span = self.place();
        Expr::String { value, span }
    }

    fn call(&mut self, name: &str, arguments: Vec<Expr>) -> Expr {
        let callee = Expr::Identifier {
            name: name.to_owned(),
            span: self.place(),
        };
        Expr::Call {
            type_args: Default::default(),
            callee: Box::new(callee),
            arguments,
            span: self.place(),
        }
    }

    /// A place of its own, behind everything that has one: the methods that
    /// `record_copies` declares are shorter than this distance.
    fn place(&mut self) -> Span {
        self.next += 1;
        let at = self.view.end() + (1 << 30) + 2 * self.next;
        Span::new(at, at + 1)
    }
}

/// Whether a statement does something when it is reached.
fn runs(statement: &Expr) -> bool {
    match statement {
        // Its statements have probes themselves.
        Expr::Block { .. } => false,
        Expr::VarDecl { .. } => true,
        other => !crate::is_top_level_declaration(other),
    }
}
