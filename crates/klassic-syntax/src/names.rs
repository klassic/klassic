//! Where the names of one file are declared, for editors.
//!
//! The syntax tree has the span of a whole declaration; which of its tokens
//! is the name is looked up among the tokens.

use std::collections::{HashMap, HashSet};

use klassic_span::{Diagnostic, SourceFile, Span};

use crate::{
    Expr, Lexer, Pattern, RECORD_PATTERN, Token, TokenKind, TypeAnnotation, is_default_name,
    parse_source,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NameKind {
    Variable,
    Parameter,
    Function,
    /// An extension method.
    Method,
    /// What an instance has for a method of its class.
    InstanceMethod,
    Field,
    Record,
    Enum,
    Variant,
    TypeClass,
    Theorem,
}

/// A declared name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Name {
    pub name: String,
    pub kind: NameKind,
    /// The name itself.
    pub at: Span,
    /// Everything that belongs to the declaration.
    pub declaration: Span,
    /// Where the name can be used.
    pub scope: Span,
    pub top_level: bool,
    /// The record or variant of a field, the type an extension method is for
    /// without its arguments, the class of an instance method.
    pub owner: Option<String>,
}

impl Name {
    /// Whether it is written behind a `.`.
    pub fn is_member(&self) -> bool {
        matches!(
            self.kind,
            NameKind::Method | NameKind::InstanceMethod | NameKind::Field
        )
    }

    /// Whether it is used where a type is expected.
    pub fn is_type(&self) -> bool {
        matches!(
            self.kind,
            NameKind::Record | NameKind::Enum | NameKind::TypeClass
        )
    }
}

/// `import path.{members} as alias`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportedModule {
    pub path: String,
    pub alias: Option<String>,
    pub members: Option<Vec<String>>,
    /// The names it leaves out, written `name => _`.
    pub excludes: Vec<String>,
    pub span: Span,
}

/// What a word stands for, as far as the grammar tells.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Role {
    Value,
    Type,
    /// Behind the `.` of a value or of a module.
    Member,
    /// In front of the `=` of an argument, or of the `:` of a field in a
    /// `record { ... }`.
    Label(LabelOwner),
    /// In an `import` or behind `module`.
    Import,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum LabelOwner {
    /// The argument of a call of what is named here.
    Call(Span),
    /// A field in `Name { ... }`.
    Record(String),
    /// A field that belongs to no declaration, or an argument of a function
    /// without a name.
    Nothing,
}

/// A place in the text that is spelled like a name.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Word {
    pub text: String,
    pub span: Span,
    /// The word in front of the `.` in front of this one: `Some(None)` if
    /// there is a `.` behind something else.
    pub behind: Option<Option<String>>,
    pub role: Role,
}

pub struct Names {
    pub names: Vec<Name>,
    /// The header of a module, `module a.b`.
    pub module: Option<Span>,
    pub imports: Vec<ImportedModule>,
    /// The names that are local to this module.
    pub private: Vec<String>,
    /// The spans of the file's unexported declarations.
    pub hidden: Vec<Span>,
    /// In the order they stand in. `x` in `Point { x }` is there twice, as the
    /// name of the field and as that of its value.
    words: Vec<Word>,
    /// `case A(x) | B(x)` declares `x` twice: from a later place to the first.
    alternatives: HashMap<Span, Span>,
}

/// The names of `source`. Fails if it has a syntax error.
pub fn names_of(source: &SourceFile) -> Result<Names, Diagnostic> {
    let mut program = parse_source(source)?;
    let tokens = Lexer::new(source).lex()?;
    let everything = Span::new(0, source.text().len());
    let mut finder = Finder {
        tokens: &tokens,
        names: Vec::new(),
        module: None,
        imports: Vec::new(),
        private: Vec::new(),
        hidden: Vec::new(),
        roles: HashMap::new(),
        shorthands: HashMap::new(),
        arms: HashMap::new(),
        alternatives: HashMap::new(),
    };
    if let Expr::Block { expressions, .. } = &mut program {
        for expression in expressions {
            finder.visit(expression, everything, true);
        }
    } else {
        finder.visit(&mut program, everything, true);
    }
    let mut names = finder.names;
    // The parser copies what is behind `case A | B`.
    let mut seen = HashSet::new();
    names.retain(|name| seen.insert(name.at));
    Ok(Names {
        names,
        module: finder.module,
        imports: finder.imports,
        private: finder.private,
        hidden: finder.hidden,
        words: words_of(&tokens, &finder.roles, &finder.shorthands),
        alternatives: finder.alternatives,
    })
}

impl Names {
    /// Whether the surrounding declaration is public. Check `top_level`
    /// separately, since fields and methods belong to their owner.
    pub fn is_exported(&self, name: &Name) -> bool {
        !is_default_name(&name.name)
            && !name.name.starts_with("__whole_")
            && !self.hidden.iter().any(|span| {
                // An exported destructuring declaration can sit inside a
                // hidden temporary. Its individual bindings have their own spans.
                if name.kind == NameKind::Variable {
                    *span == name.declaration
                } else {
                    span.start <= name.at.start && name.at.end <= span.end
                }
            })
    }

    /// The word `offset` is in or at the end of.
    pub fn word_at(&self, offset: usize) -> Option<&Word> {
        self.words
            .iter()
            .rfind(|word| word.span.start <= offset && offset <= word.span.end)
    }

    /// What to write at `span` to give what stands there the name `new`: more
    /// than the name where a field and its value share one word.
    pub fn renamed(&self, span: Span, is_field: bool, new: &str) -> String {
        let mut here = self.words.iter().filter(|word| word.span == span);
        match (here.next(), here.next()) {
            (Some(word), Some(_)) if is_field => format!("{new} = {}", word.text),
            (Some(word), Some(_)) => format!("{} = {new}", word.text),
            _ => new.to_string(),
        }
    }

    pub fn words(&self) -> &[Word] {
        &self.words
    }

    /// What `word` refers to in this file. Of a field or a method the types
    /// decide which one it is; this goes by the name and may take another one.
    pub fn definition_of(&self, word: &Word) -> Option<&Name> {
        if let Role::Label(owner) = &word.role {
            return self.label(owner, &word.text);
        }
        if let Some(own) = self.declared_at(word.span) {
            return Some(own);
        }
        let fits = |name: &Name| match word.role {
            Role::Value => !name.is_member() && !name.is_type(),
            Role::Type => name.is_type(),
            Role::Member => name.is_member(),
            Role::Label(_) | Role::Import => false,
        };
        self.names
            .iter()
            .filter(|name| {
                name.name == word.text
                    && name.scope.start <= word.span.start
                    && word.span.end <= name.scope.end
                    && fits(name)
            })
            // The innermost, and of those the last declared.
            .min_by_key(|name| {
                (
                    name.scope.end - name.scope.start,
                    usize::MAX - name.at.start,
                )
            })
            .map(|name| self.first_alternative(name))
    }

    /// The name declared at `at`.
    pub fn declared_at(&self, at: Span) -> Option<&Name> {
        let name = self.names.iter().find(|name| name.at == at)?;
        Some(self.first_alternative(name))
    }

    fn first_alternative<'a>(&'a self, name: &'a Name) -> &'a Name {
        self.alternatives
            .get(&name.at)
            .and_then(|first| self.names.iter().find(|name| name.at == *first))
            .unwrap_or(name)
    }

    /// The parameter or field that an argument written `label = value` is for,
    /// if what is called is in this file.
    fn label(&self, owner: &LabelOwner, label: &str) -> Option<&Name> {
        match owner {
            LabelOwner::Call(callee) => {
                let callee = self.words.iter().find(|word| word.span == *callee)?;
                self.argument_of(self.definition_of(callee)?, label)
            }
            LabelOwner::Record(record) => self
                .names
                .iter()
                .find(|name| name.kind == NameKind::Record && name.name == *record)
                .and_then(|record| self.argument_of(record, label)),
            LabelOwner::Nothing => None,
        }
    }

    /// The parameter of the function `callee`, or the field of the record or
    /// variant, with the name `label`.
    pub fn argument_of(&self, callee: &Name, label: &str) -> Option<&Name> {
        let kind = match callee.kind {
            NameKind::Function | NameKind::Method => NameKind::Parameter,
            NameKind::Record | NameKind::Variant => NameKind::Field,
            _ => return None,
        };
        self.names.iter().find(|name| {
            name.kind == kind && name.name == label && name.declaration == callee.declaration
        })
    }

    /// The names that can be used at `offset` without a `.` in front.
    pub fn visible_at(&self, offset: usize) -> impl Iterator<Item = &Name> {
        self.names.iter().filter(move |name| {
            !name.is_member() && name.scope.start <= offset && offset <= name.scope.end
        })
    }
}

fn words_of(
    tokens: &[Token],
    roles: &HashMap<Span, Role>,
    shorthands: &HashMap<Span, Role>,
) -> Vec<Word> {
    let identifier = |index: usize| match tokens.get(index).map(|token| &token.kind) {
        Some(TokenKind::Identifier(name)) => Some(name.clone()),
        _ => None,
    };
    (0..tokens.len())
        .filter(|&index| {
            !(index == 0
                || matches!(
                    tokens[index - 1].kind,
                    TokenKind::Newline | TokenKind::Semicolon
                ))
                || !crate::visibility::is_export(tokens, index)
        })
        .flat_map(|index| {
            let behind_dot =
                index > 0 && matches!(tokens[index - 1].kind, TokenKind::Dot) && index > 1;
            let span = tokens[index].span;
            let behind_hash = index > 0 && matches!(tokens[index - 1].kind, TokenKind::Hash);
            let role = match roles.get(&span) {
                Some(role) => role.clone(),
                None if behind_dot => Role::Member,
                None if behind_hash => Role::Type,
                None => Role::Value,
            };
            let word = identifier(index).map(|text| Word {
                text,
                span,
                behind: behind_dot.then(|| identifier(index - 2)),
                role,
            });
            let label = shorthands.get(&span).zip(word.clone());
            let label = label.map(|(role, word)| Word {
                role: role.clone(),
                ..word
            });
            label.into_iter().chain(word)
        })
        .collect()
}

/// Whether `text` can name something: it is one word and no keyword.
pub fn is_name(text: &str) -> bool {
    let tokens = Lexer::new(&SourceFile::new("", text)).lex();
    tokens.is_ok_and(|tokens| match tokens.as_slice() {
        [first, end] => {
            end.kind == TokenKind::Eof
                && matches!(&first.kind, TokenKind::Identifier(name) if name == text)
        }
        _ => false,
    })
}

/// `text`, which may stop anywhere in a program, with what is open closed.
/// `None` if it stops inside a string or a comment.
pub fn close_brackets(text: &str) -> Option<String> {
    let tokens = Lexer::new(&SourceFile::new("", text)).lex().ok()?;
    let mut open = Vec::new();
    for (index, token) in tokens.iter().enumerate() {
        match token.kind {
            TokenKind::LParen => {
                let before = index.checked_sub(1).map(|before| &tokens[before].kind);
                let condition = matches!(
                    before,
                    Some(TokenKind::If | TokenKind::While | TokenKind::Foreach)
                );
                // A condition needs something behind it.
                open.push(if condition { ") ()" } else { ")" });
            }
            TokenKind::LBracket => open.push("]"),
            TokenKind::LBrace => open.push("}"),
            TokenKind::StringStart(_) => open.push("}\""),
            TokenKind::RParen
            | TokenKind::RBracket
            | TokenKind::RBrace
            | TokenKind::StringEnd(_) => {
                open.pop();
            }
            _ => {}
        }
    }
    let mut closed = text.to_string();
    closed.extend(open.into_iter().rev());
    Some(closed)
}

/// Where the brackets that are open at the end of `text` stand, each with the
/// commas directly inside it, or what divides the fields of a record. `None` if it stops inside a string or a comment.
pub fn open_brackets(text: &str) -> Option<Vec<(usize, Vec<usize>)>> {
    let tokens = Lexer::new(&SourceFile::new("", text)).lex().ok()?;
    let mut open: Vec<(usize, Vec<usize>)> = Vec::new();
    for token in &tokens {
        match token.kind {
            TokenKind::LParen
            | TokenKind::LBracket
            | TokenKind::LBrace
            | TokenKind::StringStart(_) => open.push((token.span.start, Vec::new())),
            TokenKind::RParen
            | TokenKind::RBracket
            | TokenKind::RBrace
            | TokenKind::StringEnd(_) => {
                open.pop();
            }
            TokenKind::Comma => {
                if let Some((_, commas)) = open.last_mut() {
                    commas.push(token.span.start);
                }
            }
            TokenKind::Semicolon | TokenKind::Newline => {
                if let Some((at, dividers)) = open.last_mut()
                    && text[*at..].starts_with('{')
                {
                    dividers.push(token.span.start);
                }
            }
            _ => {}
        }
    }
    Some(open)
}

struct Finder<'a> {
    tokens: &'a [Token],
    names: Vec<Name>,
    module: Option<Span>,
    imports: Vec<ImportedModule>,
    private: Vec<String>,
    hidden: Vec<Span>,
    /// The words that are neither values nor members.
    roles: HashMap<Span, Role>,
    /// The words that name a field as well as its value.
    shorthands: HashMap<Span, Role>,
    /// The first variable of a name whose arm ends at a place.
    arms: HashMap<(usize, String), Span>,
    alternatives: HashMap<Span, Span>,
}

impl Finder<'_> {
    /// Collect what `expr` declares for `scope`, the block around it, and
    /// what is declared inside.
    fn visit(&mut self, expr: &mut Expr, scope: Span, top_level: bool) {
        let span = expr.span();
        let rest = Span::new(span.end.min(scope.end), scope.end);
        self.mark_types(expr);
        match expr {
            Expr::ModuleHeader {
                name,
                private,
                hidden,
                ..
            } => {
                self.module = (!name.is_empty()).then_some(span);
                self.private.clone_from(private);
                self.hidden.clone_from(hidden);
                self.mark(span, &Role::Import);
            }
            Expr::Import {
                path,
                alias,
                members,
                excludes,
                ..
            } => {
                self.imports.push(ImportedModule {
                    path: path.to_string(),
                    alias: alias.as_deref().cloned(),
                    members: members.as_deref().cloned(),
                    excludes: excludes.clone().into(),
                    span,
                });
                self.mark(span, &Role::Import);
            }
            Expr::Call {
                callee, arguments, ..
            } => {
                let owner = match callee.as_ref() {
                    Expr::Identifier { span, .. } => LabelOwner::Call(*span),
                    Expr::FieldAccess { span, .. } => self
                        .word_ending_at(span.end)
                        .map_or(LabelOwner::Nothing, LabelOwner::Call),
                    _ => LabelOwner::Nothing,
                };
                self.labels(arguments, &owner);
            }
            Expr::RecordConstructor {
                name, arguments, ..
            } => {
                let owner = LabelOwner::Record((**name).clone());
                self.mark_first(span, name);
                self.labels(arguments, &owner);
            }
            Expr::RecordLiteral { fields, .. } => {
                for (name, value) in fields {
                    if let Some(at) = self.word_before(value.span().start, name) {
                        self.roles.insert(at, Role::Label(LabelOwner::Nothing));
                    }
                }
            }
            Expr::VarDecl { name, .. } => {
                self.declare(name, NameKind::Variable, span, rest, top_level);
            }
            Expr::DefDecl { name, details, .. } => {
                let params = &details.params;
                if !is_default_name(name) {
                    self.declare(name, NameKind::Function, span, scope, top_level);
                    self.parameters(params, span);
                }
            }
            Expr::Lambda { params, .. } => self.parameters(params, span),
            Expr::Foreach { binding, .. } => {
                self.declare(binding, NameKind::Variable, span, span, false);
            }
            Expr::Match { arms, .. } => {
                for arm in arms {
                    self.pattern(&arm.pattern, arm.span);
                }
            }
            Expr::RecordDeclaration { name, fields, .. } => {
                self.declare(name, NameKind::Record, span, scope, top_level);
                for field in fields {
                    self.declare(&field.name, NameKind::Field, span, scope, false);
                    self.owned_by(name, field.name.as_str());
                }
            }
            Expr::TypeAlias { name, .. } => {
                self.declare(name, NameKind::Enum, span, scope, top_level);
            }
            Expr::EnumDeclaration { name, variants, .. } => {
                self.declare(name, NameKind::Enum, span, scope, top_level);
                for variant in variants {
                    self.declare(
                        &variant.name,
                        NameKind::Variant,
                        variant.span,
                        scope,
                        top_level,
                    );
                    for (field, _) in &variant.params {
                        self.declare(field, NameKind::Field, variant.span, scope, false);
                        self.owned_by(&variant.name, field);
                    }
                }
            }
            Expr::TypeClassDeclaration { name, methods, .. } => {
                self.declare(name, NameKind::TypeClass, span, scope, top_level);
                for method in methods {
                    let mut method_span = span;
                    if let Some(token) = self.tokens_in(span).iter().rev().find(|token| {
                        token.span.end <= method.annotation.span.start
                            && matches!(token.kind, TokenKind::Def)
                    }) {
                        method_span = Span::new(token.span.start, method.annotation.span.end);
                    }
                    self.declare(
                        &method.name,
                        NameKind::Function,
                        method_span,
                        scope,
                        top_level,
                    );
                }
            }
            Expr::TheoremDeclaration { name, params, .. }
            | Expr::AxiomDeclaration { name, params, .. } => {
                self.declare(name, NameKind::Theorem, span, scope, top_level);
                self.parameters(params, span);
            }
            Expr::ExtensionDeclaration {
                methods,
                receiver_type,
                ..
            } => {
                let owner = type_head(&receiver_type.text);
                for method in methods {
                    self.method(method, NameKind::Method, owner, scope);
                }
                return;
            }
            Expr::InstanceDeclaration {
                class_name,
                methods,
                ..
            } => {
                // The class declares what can be called.
                for method in methods {
                    self.method(method, NameKind::InstanceMethod, class_name, span);
                }
                return;
            }
            Expr::Block { expressions, .. } => {
                for expression in expressions {
                    self.visit(expression, span, false);
                }
                return;
            }
            _ => {}
        }
        expr.for_each_child_mut(&mut |child| {
            let inner = child.span();
            self.visit(child, inner, false);
        });
    }

    fn method(&mut self, method: &mut Expr, kind: NameKind, owner: &str, scope: Span) {
        let span = method.span();
        self.mark_types(method);
        let Expr::DefDecl {
            name,
            details,
            body,
            ..
        } = method
        else {
            return;
        };
        let params = &details.params;
        if !is_default_name(name) {
            self.declare(name, kind, span, scope, false);
            self.owned_by(owner, name);
            self.parameters(params, span);
        }
        let inner = body.span();
        self.visit(body, inner, false);
    }

    fn parameters(&mut self, params: &[String], function: Span) {
        for param in params {
            self.declare(param, NameKind::Parameter, function, function, false);
        }
    }

    fn pattern(&mut self, pattern: &Pattern, arm: Span) {
        match pattern {
            Pattern::Constructor { name, args, span } => {
                if let Some(record) = name.strip_prefix(RECORD_PATTERN) {
                    self.mark_first(*span, record);
                    let owner = LabelOwner::Record(record.to_string());
                    for arg in args {
                        if let Pattern::Field { name, value, span } = arg {
                            self.label(name, *span, value.span(), &owner);
                        }
                    }
                }
                args.iter().for_each(|arg| self.pattern(arg, arm));
            }
            Pattern::Field { value, .. } => self.pattern(value, arm),
            Pattern::Variable { name, span } => {
                self.declare(name, NameKind::Variable, *span, arm, false);
                // The arms of `case A(x) | B(x) => ...` end at the same place,
                // and no arm inside another one ends with it.
                let first = *self.arms.entry((arm.end, name.clone())).or_insert(*span);
                if first != *span {
                    self.alternatives.insert(*span, first);
                }
            }
            _ => {}
        }
    }

    /// The name declared last, `name`, belongs to `owner`.
    fn owned_by(&mut self, owner: &str, name: &str) {
        if let Some(last) = self.names.last_mut().filter(|last| last.name == name) {
            last.owner = Some(owner.to_string());
        }
    }

    fn tokens_in(&self, span: Span) -> &[Token] {
        let tokens = self.tokens;
        let first = tokens.partition_point(|token| token.span.start < span.start);
        let end = tokens.partition_point(|token| token.span.end <= span.end);
        &tokens[first..end.max(first)]
    }

    /// The words in `span` are of the kind `role`.
    fn mark(&mut self, span: Span, role: &Role) {
        for index in 0..self.tokens_in(span).len() {
            let token = &self.tokens_in(span)[index];
            if matches!(token.kind, TokenKind::Identifier(_)) {
                self.roles.insert(token.span, role.clone());
            }
        }
    }

    /// Mark the words of the types that are written on `expr` itself.
    fn mark_types(&mut self, expr: &mut Expr) {
        let mut types = Vec::new();
        expr.for_each_annotation_mut(&mut |annotation: &mut TypeAnnotation| {
            types.push(annotation.span);
        });
        let span = expr.span();
        match expr {
            Expr::DefDecl { details, .. } => {
                let constraints = &details.constraints;
                types.extend(constraints.iter().map(|constraint| constraint.span));
            }
            // `instance Show<List<'a>> where Show<'a> {`
            Expr::InstanceDeclaration { .. } => types.extend(self.before_brace(span)),
            _ => {}
        }
        if !expr.type_params().is_empty() {
            types.extend(self.angle_brackets(span));
        }
        for span in types {
            self.mark(span, &Role::Type);
        }
    }

    fn before_brace(&self, span: Span) -> Option<Span> {
        let brace = self
            .tokens_in(span)
            .iter()
            .find(|token| token.kind == TokenKind::LBrace)?;
        Some(Span::new(span.start, brace.span.start))
    }

    /// The first `<...>` in `span`.
    fn angle_brackets(&self, span: Span) -> Option<Span> {
        let mut start = None;
        let mut depth = 0usize;
        for token in self.tokens_in(span) {
            match token.kind {
                TokenKind::Less => {
                    start.get_or_insert(token.span.start);
                    depth += 1;
                }
                TokenKind::Greater => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        return Some(Span::new(start?, token.span.end));
                    }
                }
                _ => {}
            }
        }
        None
    }

    /// Mark the names in front of the arguments of a call.
    fn labels(&mut self, arguments: &[Expr], owner: &LabelOwner) {
        for argument in arguments {
            if let Expr::NamedArgument { name, value, span } = argument {
                self.label(name, *span, value.span(), owner);
            }
        }
    }

    /// Mark `name` in front of the value at `value`, or as that value.
    fn label(&mut self, name: &str, argument: Span, value: Span, owner: &LabelOwner) {
        let role = Role::Label(owner.clone());
        if argument == value {
            self.shorthands.insert(value, role);
        } else if let Some(at) = self.word_before(value.start, name) {
            self.roles.insert(at, role);
        }
    }

    /// The first word in `span` is the name of the record `name`.
    fn mark_first(&mut self, span: Span, name: &str) {
        let is_name =
            |token: &&Token| matches!(&token.kind, TokenKind::Identifier(text) if text == name);
        if let Some(at) = self.tokens_in(span).iter().find(is_name) {
            self.roles.insert(at.span, Role::Type);
        }
    }

    /// The last word `name` in front of `end`.
    fn word_before(&self, end: usize, name: &str) -> Option<Span> {
        let tokens = self.tokens;
        let end = tokens.partition_point(|token| token.span.end <= end);
        tokens[..end]
            .iter()
            .rev()
            .find(|token| matches!(&token.kind, TokenKind::Identifier(text) if text == name))
            .map(|token| token.span)
    }

    fn word_ending_at(&self, end: usize) -> Option<Span> {
        let at = self.tokens.partition_point(|token| token.span.end < end);
        self.tokens
            .get(at)
            .filter(|token| token.span.end == end)
            .map(|token| token.span)
    }

    fn declare(
        &mut self,
        name: &str,
        kind: NameKind,
        declaration: Span,
        scope: Span,
        top_level: bool,
    ) {
        // The parser makes up names for the tuples it takes apart.
        if name.starts_with("__") {
            return;
        }
        if let Some(at) = self.name_token(name, kind, declaration) {
            self.names.push(Name {
                name: name.to_string(),
                kind,
                at,
                declaration,
                scope,
                top_level,
                owner: None,
            });
        }
    }

    /// The first token in `declaration` that spells `name`. A function may
    /// have a parameter of its own name, and a field follows its record's.
    fn name_token(&self, name: &str, kind: NameKind, declaration: Span) -> Option<Span> {
        let first = self
            .tokens
            .partition_point(|token| token.span.start < declaration.start);
        let mut tokens = self.tokens[first..]
            .iter()
            .take_while(|token| token.span.end <= declaration.end)
            .peekable();
        if matches!(kind, NameKind::Parameter | NameKind::Field) {
            // Up to the bracket the parameters or fields are in. A lambda
            // may be `x => ...` in braces.
            let opens = |token: &&Token| {
                matches!(
                    token.kind,
                    TokenKind::LParen | TokenKind::LBrace | TokenKind::FatArrow
                )
            };
            let mut rest = tokens.clone();
            if rest
                .find(opens)
                .is_some_and(|token| token.kind != TokenKind::FatArrow)
            {
                tokens = rest;
            }
        }
        tokens
            .find(|token| matches!(&token.kind, TokenKind::Identifier(text) if text == name))
            .map(|token| token.span)
    }
}

/// `List` for `List<Int>`, and the name of a number type for its alias.
fn type_head(annotation: &str) -> &str {
    let text = annotation.trim().trim_start_matches('#');
    let end = text
        .find(|ch: char| !ch.is_alphanumeric() && ch != '_')
        .unwrap_or(text.len());
    &text[..end]
}

#[cfg(test)]
mod tests {
    use klassic_span::SourceFile;

    use super::names_of;

    /// For the name at `|`, or at `^` if there is one, the line and column of
    /// its declaration.
    fn declared_at(marked: &str) -> Option<(usize, usize)> {
        let mark = if marked.contains('^') { '^' } else { '|' };
        let offset = marked.find(mark).expect("a mark");
        let source = SourceFile::new("test.kl", marked.replacen(mark, "", 1));
        let names = names_of(&source).expect("a program without mistakes");
        let word = names.word_at(offset).expect("a name");
        names
            .definition_of(word)
            .map(|name| source.line_col(name.at.start))
    }

    #[test]
    fn a_name_leads_to_its_declaration() {
        for (marked, expected) in [
            ("val x = 1\n|x + 1", (1, 5)),
            ("val |x = 1", (1, 5)),
            ("val x = 1\nval x = 2\n|x", (2, 5)),
            ("val x = 1\ndef f(x: Int) = |x\nx", (2, 7)),
            ("def f(f) = |f(1)", (1, 7)),
            ("def g() = |f()\ndef f() = 1", (2, 5)),
            ("val x = 1\n{ val x = 2; |x }", (2, 7)),
            ("val x = 1\n{ val x = 2; x }\n|x", (1, 5)),
            ("val f = (a, b) => a + |b", (1, 13)),
            ("[1 2].map { n => |n }", (1, 13)),
            ("foreach(i in [1]) println(\"#{|i}\")", (1, 9)),
            ("val (a, b) = (1, 2)\n|b", (1, 9)),
            (
                "Some(1) match { case Some(v) => |v; case None => 0 }",
                (1, 27),
            ),
            (
                "enum T { case Leaf; case Node(l: T) }\n|Node(Leaf)",
                (1, 26),
            ),
            ("record P { x: Int }\nval p = #|P(1)", (1, 8)),
            ("record P { x: Int }\nval p = #P(1)\np.|x", (1, 12)),
            ("record P { x: Int }\nval p = |P { x = 1 }", (1, 8)),
            ("record P { x: Int }\nval p = P { |x = 1 }", (1, 12)),
            ("record P { x: Int }\nval x = 1\nval p = P { |x }", (2, 5)),
            (
                "record P { x: Int }\ndef f(p: P) = p match { case P { |x = 1 } => 1 }",
                (1, 12),
            ),
            (
                "record P { x: Int }\ndef f(p: P) = p match { case P { x } => |x }",
                (2, 34),
            ),
            (
                "extension (this: Int) { def up() = this + 1 }\n1.|up()",
                (1, 29),
            ),
            ("def f(p: |P) = 1\nrecord P { x: Int }", (2, 8)),
            ("type P = Int\ndef f(p: |P) = 1", (1, 6)),
            // Types, values and labels do not mix.
            ("record P { x: Int }\ndef f(P: Int, q: |P) = P", (1, 8)),
            ("record P { x: Int }\ndef f(P: Int, q: P) = |P", (2, 7)),
            (
                "def f(y: Int, x: Int) = x\nval x = 1\nf(|x = 2, y = x)",
                (1, 15),
            ),
            (
                "def f(y: Int, x: Int) = x\nval x = 1\nf(y = |x, x = 2)",
                (2, 5),
            ),
            ("record P { x: Int }\nval x = 1\n#P(|x = x)", (1, 12)),
            ("enum T { case A(v: Int) }\nA(|v = 1)", (1, 17)),
            (
                "extension (this: Int) { def up(n: Int) = n }\n1.up(|n = 2)",
                (1, 32),
            ),
            (
                "enum T { case A(v: Int); case B(v: Int) }\nA(1) match { case A(w) | B(w) => ^w }",
                (2, 21),
            ),
            (
                "enum T { case A(v: Int); case B(v: Int) }\nA(1) match { case A(w) | B(^w) => w }",
                (2, 21),
            ),
        ] {
            assert_eq!(declared_at(marked), Some(expected), "{marked}");
        }
        assert_eq!(declared_at("val a = 1\nfoo.|a"), None);
        assert_eq!(declared_at("{ val a = 1; a }\n|a"), None);
        assert_eq!(declared_at("val x = 1\nrecord { |x: x }"), None);
        assert_eq!(declared_at("def f<a>(a: |a) = a"), None);
        assert_eq!(declared_at("def f<|a>(a: a) = a"), None);
        assert_eq!(declared_at("val list = 1\nimport std.|list"), None);
    }

    #[test]
    fn visible_names_are_those_in_scope() {
        let source = SourceFile::new("test.kl", "val a = 1\ndef f(b) = b\nval c = 2\n");
        let names = names_of(&source).expect("a program");
        let visible = |offset| -> Vec<&str> {
            names
                .visible_at(offset)
                .map(|name| name.name.as_str())
                .collect()
        };
        assert_eq!(visible(21), ["a", "f", "b"]);
        assert_eq!(visible(33), ["a", "f", "c"]);
    }
}
