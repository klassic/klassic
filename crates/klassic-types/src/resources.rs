//! Interprocedural reference flow on the typed, unlowered tree. Only parameter
//! numbers and resolved symbols cross a module boundary. Local identities and
//! source locations belong to one invocation of the analysis.
use super::*;
use klassic_syntax::{ModuleStore, Pattern};
use std::collections::{BTreeMap as Map, BTreeSet as Set};

type Id = usize;
type Flow = Set<Id>;
const OUTSIDE: Id = usize::MAX;
type Contracts = Map<String, Effects>;

#[derive(Debug, Default, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(super) struct Interface {
    provided: Contracts,
    required: Contracts,
}

#[derive(Debug, Default, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
struct Effects {
    returned: Flow,
    retained: Flow,
    consumed: Flow,
    released: Flow,
    // (destination, value) and (callback, actual argument index, source).
    stores: Set<(Id, Id)>,
    invokes: Set<(Id, usize, Id)>,
    // An open receiver chooses its instance in the calling module.
    dispatch: Set<(Id, String)>,
}

impl Effects {
    fn join(&mut self, more: Self) -> bool {
        let old = self.clone();
        self.returned.extend(more.returned);
        self.retained.extend(more.retained);
        self.consumed.extend(more.consumed);
        self.released.extend(more.released);
        self.stores.extend(more.stores);
        self.invokes.extend(more.invokes);
        self.dispatch.extend(more.dispatch);
        *self != old
    }
}

pub(super) fn check_unit(
    checker: &TypeChecker,
    expr: &Expr,
    store: Option<&dyn ModuleStore>,
    units: &[(&str, usize, &[u8])],
    output: Option<&checked::PublicTypes<'_>>,
) -> Result<Interface, Diagnostic> {
    let mut inputs = Vec::new();
    for &(path, base, _) in units {
        let at = Span::new(base, base);
        let interface = store
            .and_then(|s| s.resource_contracts(path))
            .and_then(|bytes| postcard::from_bytes::<Interface>(&bytes).ok())
            .ok_or_else(|| type_error(at, format!("invalid resource interface for {path}")))?;
        inputs.push((path, at, interface));
    }
    check(checker, expr, inputs, output.map(|o| o.visible))
}

pub(super) fn check_standalone(
    checker: &TypeChecker,
    expr: &Expr,
    deps: &[&ModuleTypes],
    publishing: bool,
) -> Result<Interface, Diagnostic> {
    let inputs = deps
        .iter()
        .map(|m| {
            let mut interface = m.resources.clone();
            let prefix = format!(
                "{}{}__",
                klassic_syntax::MODULE_PREFIX,
                klassic_syntax::module_ending(m.path())
            );
            for (name, effects) in &m.resources.provided {
                if let Some(local) = name.strip_prefix(&prefix) {
                    interface
                        .provided
                        .insert(local.to_string(), effects.clone());
                }
            }
            (m.path(), expr.span(), interface)
        })
        .collect();
    let visible = |at| {
        !matches!(expr, Expr::Block {expressions,..}
        if matches!(expressions.first(), Some(Expr::ModuleHeader{hidden,..}) if hidden.contains(&at)))
    };
    check(
        checker,
        expr,
        inputs,
        publishing.then_some(&visible as &dyn Fn(Span) -> bool),
    )
}

struct Function<'a> {
    key: String,
    params: Vec<&'a str>,
    body: &'a Expr,
    span: Span,
    disposer: bool,
}

fn managed(expr: &Expr) -> bool {
    if matches!(expr, Expr::Cleanup { using: true, .. }) {
        return true;
    }
    let mut found = false;
    expr.for_each_child(&mut |e| found = found || managed(e));
    found
}

fn check(
    checker: &TypeChecker,
    expr: &Expr,
    inputs: Vec<(&str, Span, Interface)>,
    visible: Option<&dyn Fn(Span) -> bool>,
) -> Result<Interface, Diagnostic> {
    let mut imported = Contracts::new();
    for (_, _, api) in &inputs {
        for (key, effects) in &api.provided {
            imported
                .entry(key.clone())
                .or_default()
                .join(effects.clone());
        }
    }
    for (path, at, api) in &inputs {
        for (key, expected) in &api.required {
            if imported.get(key).is_some_and(|current| current != expected) {
                return Err(type_error(
                    *at,
                    format!("resource contract of {key} changed, rebuild {path}"),
                ));
            }
        }
    }
    let mut output = Interface::default();
    let items = match expr {
        Expr::Block { expressions, .. } => expressions.as_slice(),
        e => std::slice::from_ref(e),
    };
    let has_resources = managed(expr) || imported.values().any(|e| !e.consumed.is_empty());
    if !has_resources
        && visible.is_none()
        && !items.iter().any(|e| {
            matches!(e,
        Expr::InstanceDeclaration{class_name,methods,..} if class_name.as_str()=="Disposable" &&
        methods.iter().any(|m| matches!(m, Expr::DefDecl{..})))
        })
    {
        return Ok(output);
    }
    let mut functions = vec![];
    let mut facts = Facts {
        checker,
        contracts: imported.clone(),
        constructors: Set::new(),
        classes: Set::new(),
    };
    for item in items {
        let (members, receiver, owner, class) = match item {
            Expr::ExtensionDeclaration {
                this_name,
                receiver_type,
                methods,
                ..
            } => (
                methods.as_slice(),
                Some(this_name.as_str()),
                normalise_receiver_annotation(receiver_type),
                false,
            ),
            Expr::InstanceDeclaration {
                for_type_annotation,
                methods,
                ..
            } => (
                methods.as_slice(),
                None,
                normalise_receiver_annotation(for_type_annotation)
                    .trim_end_matches(',')
                    .to_owned(),
                true,
            ),
            Expr::TypeClassDeclaration { methods, .. } => {
                facts.classes.extend(methods.iter().map(|m| m.name.clone()));
                continue;
            }
            Expr::EnumDeclaration { variants, .. } => {
                facts
                    .constructors
                    .extend(variants.iter().map(|v| v.name.clone()));
                continue;
            }
            _ => (std::slice::from_ref(item), None, String::new(), false),
        };
        for member in members {
            let Expr::DefDecl {
                name,
                details,
                body,
                ..
            } = member
            else {
                continue;
            };
            let key = if class {
                format!("{owner}::{name}")
            } else if receiver.is_some() {
                format!("{owner}.{name}")
            } else {
                name.clone()
            };
            let disposer = matches!(item,Expr::InstanceDeclaration{class_name,..} if class_name.as_str()=="Disposable");
            facts.contracts.entry(key.clone()).or_default();
            functions.push(Function {
                key,
                params: receiver
                    .into_iter()
                    .chain(details.params.iter().map(String::as_str))
                    .collect(),
                body,
                span: item.span(),
                disposer,
            });
        }
    }
    // A change only revisits callers that observed the previous contract.
    // Recursive groups converge because all sets grow monotonically over
    // parameter numbers and method names drawn from the program.
    let mut used = Set::new();
    let mut callers: Map<String, Set<usize>> = Map::new();
    let mut pending: Set<_> = (0..functions.len()).collect();
    while let Some(i) = pending.pop_first() {
        let f = &functions[i];
        let mut reads = Set::new();
        let mut pass = Pass::new(&facts, &mut reads, &f.params, false);
        let effects = pass.summary(f.body);
        for key in reads {
            callers.entry(key.clone()).or_default().insert(i);
            used.insert(key);
        }
        if facts.contracts.get_mut(&f.key).unwrap().join(effects)
            && let Some(dependents) = callers.get(&f.key)
        {
            pending.extend(dependents);
        }
    }
    for f in &functions {
        let effects = &facts.contracts[&f.key];
        if f.disposer
            && (effects.retained.contains(&0)
                || effects.consumed.contains(&0)
                || effects.released.contains(&0)
                || !effects.dispatch.is_empty())
        {
            return Err(type_error(
                f.body.span(),
                "dispose must not retain or re-manage its resource",
            ));
        }
        if visible.is_some_and(|public| public(f.span)) {
            output.provided.insert(f.key.clone(), effects.clone());
        }
        if has_resources || !effects.consumed.is_empty() {
            let mut pass = Pass::new(&facts, &mut used, &f.params, true);
            pass.summary(f.body);
            if let Some(err) = pass.error {
                return Err(err);
            }
        }
    }
    // A top-level function can still read a global after a using block.
    // Include these free references when checking ownership transfers.
    let globals = used.clone();
    let mut top = Pass::new(&facts, &mut used, &[], true);
    for item in items {
        if !matches!(
            item,
            Expr::DefDecl { .. }
                | Expr::ExtensionDeclaration { .. }
                | Expr::InstanceDeclaration { .. }
        ) {
            top.eval(item);
            if let Expr::VarDecl { name, .. } = item
                && globals.contains(name)
                && let Some(local) = top.locals.last()
            {
                top.escaped.extend(&local.value);
            }
        }
    }
    if let Some(err) = top.error {
        return Err(err);
    }
    for key in used {
        if let Some(contract) = imported.get(&key) {
            output.required.insert(key, contract.clone());
        }
    }
    Ok(output)
}

struct Facts<'a> {
    checker: &'a TypeChecker,
    contracts: Contracts,
    constructors: Set<String>,
    classes: Set<String>,
}

#[derive(Clone)]
struct Local {
    name: String,
    depth: usize,
    value: Flow,
    // A closure over a mutable variable observes later assignments.
    cell: Option<Id>,
}

struct Pass<'a> {
    facts: &'a Facts<'a>,
    used: &'a mut Set<String>,
    params: usize,
    effects: Effects,
    locals: Vec<Local>,
    // Allocation depth and references added by mutation. Aliases share a slot.
    depth: usize,
    allocations: Vec<usize>,
    edges: Map<Id, Flow>,
    live: Map<Id, usize>,
    dead: Flow,
    escaped: Flow,
    closures: Map<Id, Effects>,
    reads: Flow,
    returns: Flow,
    return_depth: usize,
    loop_start: usize,
    validating: bool,
    error: Option<Diagnostic>,
}

impl<'a> Pass<'a> {
    fn new(
        facts: &'a Facts<'a>,
        used: &'a mut Set<String>,
        params: &[&str],
        validating: bool,
    ) -> Self {
        let mut pass = Self {
            facts,
            used,
            params: params.len(),
            effects: Default::default(),
            locals: vec![],
            depth: 0,
            allocations: vec![],
            edges: Map::new(),
            live: Map::new(),
            dead: Flow::new(),
            escaped: Flow::new(),
            closures: Map::new(),
            reads: Flow::new(),
            returns: Flow::new(),
            return_depth: 0,
            loop_start: 0,
            validating,
            error: None,
        };
        for name in params {
            let id = pass.alloc();
            pass.bind(name, Flow::from([id]));
        }
        pass
    }

    fn alloc(&mut self) -> Id {
        let id = self.allocations.len();
        self.allocations.push(self.depth);
        id
    }

    fn bind(&mut self, name: &str, value: Flow) {
        self.locals.push(Local {
            name: name.into(),
            depth: self.depth,
            cell: None,
            value,
        });
    }

    fn fail(&mut self, at: Span, what: &str) {
        if self.validating && self.error.is_none() {
            self.error = Some(type_error(at, format!("resource {what}")));
        }
    }

    fn expand(&self, mut value: Flow) -> Flow {
        if !self.edges.is_empty() {
            let mut work: Vec<_> = value.iter().copied().collect();
            while let Some(id) = work.pop() {
                if let Some(refs) = self.edges.get(&id) {
                    for r in refs {
                        if value.insert(*r) {
                            work.push(*r);
                        }
                    }
                }
            }
        }
        value
    }

    fn summary(&mut self, body: &Expr) -> Effects {
        let mut result = self.eval(body);
        result.append(&mut self.returns);
        for id in self.expand(result) {
            if id < self.params {
                self.effects.returned.insert(id);
            } else if id == OUTSIDE || self.escaped.contains(&id) || self.dead.contains(&id) {
                self.effects.returned.insert(OUTSIDE);
            }
        }
        std::mem::take(&mut self.effects)
    }

    fn retain(&mut self, value: &Flow, at: Span) {
        for &id in value {
            if id < self.params {
                self.effects.retained.insert(id);
            }
            if self.live.contains_key(&id) {
                self.fail(at, "may be retained beyond its scope");
            }
            self.escaped.insert(id);
        }
    }

    fn check_depth(&mut self, value: &Flow, depth: usize, at: Span) {
        if value
            .iter()
            .any(|i| self.live.get(i).is_some_and(|d| *d > depth))
        {
            self.fail(at, "cannot be stored outside its scope");
        }
    }

    fn store(&mut self, dest: &Flow, value: &Flow, at: Span) {
        if dest.is_empty() {
            self.retain(value, at);
        }
        for &id in dest {
            if id == OUTSIDE || self.escaped.contains(&id) {
                self.retain(value, at);
                continue;
            }
            self.check_depth(value, self.allocations[id], at);
            if id < self.params {
                for &src in value {
                    if src < self.params && src != id {
                        self.effects.stores.insert((id, src));
                    }
                }
            }
            self.edges.entry(id).or_default().extend(value);
        }
    }

    // Explicit disposal is still idempotent for types that support it.
    // A managed value, however, already has a scheduled disposal.
    fn release(&mut self, value: &Flow, at: Span) {
        for &id in value {
            if self.live.contains_key(&id) {
                self.fail(at, "already has an automatic disposal");
            }
            if id < self.params {
                self.effects.released.insert(id);
            }
            self.escaped.insert(id);
        }
    }

    fn consume(&mut self, value: &Flow, at: Span) {
        for &id in value {
            if id == OUTSIDE
                || id < self.loop_start
                || self.escaped.contains(&id)
                || self.live.contains_key(&id)
                || !self.dead.insert(id)
            {
                self.fail(at, "is already managed, shared or disposed");
            }
            if id < self.params {
                self.effects.consumed.insert(id);
            }
        }
    }

    fn scope(&mut self, binding: &Expr, body: &Expr, cleanup: &Expr) -> Flow {
        let Expr::VarDecl { name, value, .. } = binding else {
            unreachable!()
        };
        let at = cleanup.span();
        if !matches!(cleanup,Expr::Call{callee,..} if self.facts.checker.numeric.flags(callee)&2!=0)
        {
            self.fail(at, "requires the Disposable type class method dispose");
        }
        let mut ids = self.eval(value);
        let owner = match value.as_ref() {
            Expr::Identifier { name, .. } => self.locals.iter().rposition(|b| b.name == *name),
            _ => None,
        };
        if ids.is_empty() {
            ids.insert(self.alloc());
        }
        if ids.contains(&OUTSIDE)
            || !ids.is_disjoint(&self.escaped)
            || self
                .locals
                .iter()
                .enumerate()
                .any(|(i, b)| Some(i) != owner && !ids.is_disjoint(&self.expand(b.value.clone())))
        {
            self.fail(at, "has an existing alias or is held outside this scope");
        }
        self.depth += 1;
        for &id in &ids {
            if self.live.insert(id, self.depth).is_some() || self.dead.contains(&id) {
                self.fail(at, "is already managed or disposed");
            }
        }
        let start = self.locals.len();
        self.bind(name, ids.clone());
        let result = self.eval(body);
        let result = self.expand(result);
        self.locals.truncate(start);
        self.depth -= 1;
        if !result.is_disjoint(&ids) {
            self.fail(body.span(), "cannot leave its scope in a result or closure");
        }
        for id in &ids {
            self.live.remove(id);
        }
        self.consume(&ids, at);
        result
    }

    fn defer(&mut self, refs: &Flow, method: &str, at: Span) {
        for &id in refs {
            if id < self.params {
                self.effects.dispatch.insert((id, method.to_owned()));
            } else if self.live.contains_key(&id) {
                self.fail(at, "may escape through an unresolved method");
            } else {
                self.escaped.insert(id);
            }
        }
    }

    fn call_effects(
        &mut self,
        summary: &Effects,
        args: &[Flow],
        actual: &[&Expr],
        at: Span,
    ) -> Flow {
        let arg = |i: &Id| {
            args.get(*i)
                .cloned()
                .unwrap_or_else(|| Flow::from([OUTSIDE]))
        };
        for (i, method) in &summary.dispatch {
            let value = arg(i);
            if let Some(owner) = actual
                .get(*i)
                .and_then(|e| self.facts.checker.node_type(e))
                .and_then(|ty| dispatch_key_for_type(&ty))
            {
                let key = format!("{owner}{method}");
                self.used.insert(key.clone());
                if let Some(e) = self.facts.contracts.get(&key)
                    && e.retained.is_empty()
                    && e.stores.is_empty()
                    && e.invokes.is_empty()
                    && e.dispatch.is_empty()
                {
                    if e.consumed.contains(&0) {
                        self.consume(&value, at);
                    }
                    if e.released.contains(&0) {
                        self.release(&value, at);
                    }
                } else {
                    self.retain(&value, at);
                }
            } else {
                self.defer(&value, method, at);
            }
        }
        for i in &summary.released {
            self.release(&arg(i), at);
        }
        for i in &summary.retained {
            self.retain(&arg(i), at);
        }
        for (to, from) in &summary.stores {
            self.store(&arg(to), &arg(from), at);
        }
        for (cb, n, src) in &summary.invokes {
            if *src == OUTSIDE {
                continue;
            }
            let v = arg(src);
            let targets = arg(cb);
            let mut found = false;
            for target in &targets {
                if let Some(e) = self.closures.get(target).cloned() {
                    found = true;
                    if e.retained.contains(n)
                        || e.invokes.iter().any(|(f, _, _)| f == n)
                        || e.stores.iter().any(|(_, src)| src == n)
                        || e.dispatch.iter().any(|(src, _)| src == n)
                    {
                        self.retain(&v, at);
                    }
                    if e.released.contains(n) {
                        self.release(&v, at);
                    }
                    if e.consumed.contains(n) {
                        self.consume(&v, at);
                    }
                } else if *target < self.params {
                    found = true;
                    for &i in &v {
                        if i < self.params {
                            self.effects.invokes.insert((*target, *n, i));
                        } else if self.live.contains_key(&i) {
                            self.fail(at, "may escape via an unknown callback");
                        }
                    }
                }
            }
            if !found {
                self.retain(&v, at);
            }
        }
        for i in &summary.consumed {
            let v = arg(i);
            let owner = match actual.get(*i) {
                Some(Expr::Identifier { name, .. }) => {
                    self.locals.iter().rposition(|b| b.name == *name)
                }
                _ => None,
            };
            // A sibling argument may capture the very value the callee owns.
            if args
                .iter()
                .enumerate()
                .any(|(j, other)| j != *i && !other.is_disjoint(&v))
                || self.locals.iter().enumerate().any(|(pos, b)| {
                    Some(pos) != owner && !self.expand(b.value.clone()).is_disjoint(&v)
                })
            {
                self.fail(at, "passed to a consuming function has another alias");
            }
            self.consume(&v, at);
        }
        summary.returned.iter().flat_map(arg).collect()
    }

    fn scalar(&self, e: &Expr) -> bool {
        fn independent(t: &Type) -> bool {
            match t {
                Type::Nullable(inner) => independent(inner),
                numeric_type!() | Type::Unit | Type::Bool | Type::String | Type::Null => true,
                _ => false,
            }
        }
        self.facts
            .checker
            .node_type(e)
            .as_ref()
            .is_some_and(independent)
    }

    fn call(&mut self, expr: &Expr, callee: &Expr, arguments: &[Expr]) -> Flow {
        let at = expr.span();
        let mut args = vec![];
        let mut actual = vec![];
        let mut callback = Flow::new();
        let mut builtin = false;
        let mut constructor = false;
        let key = match callee {
            Expr::Identifier { name, .. } if self.locals.iter().any(|b| b.name == *name) => {
                callback = self.eval(callee);
                String::new()
            }
            Expr::Identifier { name, .. } => {
                let flags = self.facts.checker.numeric.flags(callee);
                builtin = flags & 1 != 0;
                constructor = self.facts.constructors.contains(name);
                if flags & 2 != 0 || self.facts.classes.contains(name) {
                    let owner = arguments
                        .first()
                        .and_then(|a| self.facts.checker.node_type(a))
                        .and_then(|t| dispatch_key_for_type(&t))
                        .unwrap_or_default();
                    format!("{owner}::{name}")
                } else {
                    name.clone()
                }
            }
            Expr::FieldAccess { target, field, .. } => {
                actual.push(target.as_ref());
                args.push(self.eval(target));
                let owner = self
                    .facts
                    .checker
                    .node_type(target)
                    .and_then(|t| dispatch_key_for_type(&t))
                    .unwrap_or_default();
                format!("{owner}.{field}")
            }
            _ => {
                callback = self.eval(callee);
                String::new()
            }
        };
        for a in arguments {
            actual.push(a);
            args.push(self.eval(a));
        }
        let all = || args.iter().flatten().copied().collect::<Flow>();
        if key.ends_with("::dispose") {
            if let Some(v) = args.first() {
                self.release(v, at);
            }
            return Flow::new();
        }
        if (key.starts_with("::") || key.starts_with('.')) && args.len() == 1 {
            self.defer(&args[0], &key, at);
            return if self.scalar(expr) {
                Flow::new()
            } else {
                all()
            };
        }
        if let Some(summary) = self.facts.contracts.get(&key) {
            self.used.insert(key);
            let result = self.call_effects(summary, &args, &actual, at);
            // A polymorphic accessor can return a reference for some type
            // arguments. Keep its side effects, but a concrete scalar cannot
            // carry the receiver out of scope.
            return if self.scalar(expr) {
                Flow::new()
            } else {
                result
            };
        }
        if !callback.is_empty() {
            let mut result = Flow::new();
            let mut known = false;
            for &id in &callback {
                if let Some(summary) = self.closures.get(&id).cloned() {
                    known = true;
                    result.extend(self.call_effects(&summary, &args, &actual, at));
                    result.extend(callback.iter().filter(|&&i| i != id));
                } else if id < self.params {
                    known = true;
                    result.insert(id);
                    for (pos, arg) in args.iter().enumerate() {
                        for &src in arg {
                            if src < self.params {
                                self.effects.invokes.insert((id, pos, src));
                            } else if self.live.contains_key(&src) {
                                self.fail(at, "may escape via an unknown callback");
                            }
                        }
                        result.extend(arg);
                    }
                }
            }
            if !known {
                self.retain(&all(), at);
            }
            return if self.scalar(expr) {
                Flow::new()
            } else {
                result
            };
        }
        if matches!(key.as_str(), "Array#set" | "Array#push") && args.len() >= 2 {
            self.store(&args[0], args.last().unwrap(), at);
            return Flow::new();
        }
        if constructor {
            return all();
        }
        if builtin
            && !matches!(
                key.as_str(),
                "thread" | "spawn" | "__spawn" | "__threadStart"
            )
        {
            return if self.scalar(expr) {
                Flow::new()
            } else {
                all()
            };
        }
        self.retain(&all(), at);
        if self.scalar(expr) {
            Flow::new()
        } else {
            Flow::from([OUTSIDE])
        }
    }

    fn bind_pattern(&mut self, p: &Pattern, flow: &Flow) {
        match p {
            Pattern::Variable { name, .. } => self.bind(name, flow.clone()),
            Pattern::Field { value, .. } => self.bind_pattern(value, flow),
            Pattern::Constructor { args, .. } => {
                for p in args {
                    self.bind_pattern(p, flow);
                }
            }
            _ => {}
        }
    }

    fn lambda(&mut self, params: &[String], body: &Expr) -> Flow {
        // Analyze even a closure that is never called. Its free references
        // matter independently of the references returned by invocation.
        let reads = std::mem::take(&mut self.reads);
        let exits = std::mem::take(&mut self.returns);
        let locals = self.locals.clone();
        let base = self.allocations.len();
        for param in params {
            let id = self.alloc();
            self.bind(param, Flow::from([id]));
        }
        let depth = std::mem::replace(&mut self.return_depth, self.depth);
        let mut returned = self.eval(body);
        returned.append(&mut self.returns);
        self.returns = exits;
        let mut effects = Effects::default();
        for i in 0..params.len() {
            let formal = base + i;
            if self.escaped.contains(&formal)
                || self
                    .locals
                    .iter()
                    .take(locals.len())
                    .any(|b| self.expand(b.value.clone()).contains(&formal))
            {
                effects.retained.insert(i);
            }
            if self.dead.contains(&(base + i)) {
                effects.consumed.insert(i);
            }
            if returned.contains(&(base + i)) {
                effects.returned.insert(i);
            }
        }
        self.locals = locals;
        self.return_depth = depth;
        let mut captures = std::mem::replace(&mut self.reads, reads);
        captures.retain(|&i| i < base);
        self.reads.extend(&captures);
        let id = self.alloc();
        self.closures.insert(id, effects);
        captures.insert(id);
        captures
    }

    fn loop_body(&mut self, body: &Expr) {
        let old = std::mem::replace(&mut self.loop_start, self.allocations.len());
        let before = self.locals.clone();
        self.eval(body);
        // The loop may execute zero times.
        for (new, old) in self.locals.iter_mut().zip(before) {
            new.value.extend(old.value);
        }
        self.loop_start = old;
    }

    fn eval(&mut self, e: &Expr) -> Flow {
        let at = e.span();
        match e {
            Expr::Block { expressions, .. } => {
                if let [
                    binding @ Expr::VarDecl { .. },
                    Expr::Cleanup {
                        body,
                        cleanup,
                        using: true,
                        ..
                    },
                ] = expressions.as_slice()
                {
                    return self.scope(binding, body, cleanup);
                }
                let start = self.locals.len();
                let mut result = Flow::new();
                for item in expressions {
                    result = self.eval(item);
                }
                self.locals.truncate(start);
                result
            }
            Expr::Identifier { name, .. } => {
                let result = if let Some(b) = self.locals.iter().rev().find(|b| b.name == *name) {
                    self.reads.extend(b.cell);
                    self.expand(b.value.clone())
                } else if let Some(summary) = self.facts.contracts.get(name) {
                    self.used.insert(name.clone());
                    let id = self.alloc();
                    self.closures.insert(id, summary.clone());
                    Flow::from([id])
                } else {
                    self.used.insert(name.clone());
                    if self.scalar(e) {
                        Flow::new()
                    } else {
                        Flow::from([OUTSIDE])
                    }
                };
                if !self.dead.is_disjoint(&result) {
                    self.fail(at, "used after disposal");
                }
                self.reads.extend(&result);
                result
            }
            Expr::VarDecl {
                name,
                value,
                mutable,
                ..
            } => {
                let mut v = self.eval(value);
                if v.is_empty() {
                    v.insert(self.alloc());
                }
                self.bind(name, v);
                if *mutable {
                    let cell = self.alloc();
                    self.locals.last_mut().unwrap().cell = Some(cell);
                }
                Flow::new()
            }
            Expr::Assign { name, value, .. } => {
                let mut v = self.eval(value);
                if let Some(i) = self.locals.iter().rposition(|b| b.name == *name) {
                    self.check_depth(&v, self.locals[i].depth, at);
                    if v.is_empty() {
                        v.insert(self.alloc());
                    }
                    if let Some(cell) = self.locals[i].cell {
                        self.store(&Flow::from([cell]), &v, at);
                    }
                    self.locals[i].value = v;
                } else {
                    self.retain(&v, at);
                }
                Flow::new()
            }
            Expr::RecordConstructor { arguments, .. } => {
                let mut result = Flow::new();
                for arg in arguments {
                    let field = match arg {
                        Expr::NamedArgument { value, .. } => value.as_ref(),
                        _ => arg,
                    };
                    let mut refs = self.eval(field);
                    // An independent primitive field does not make the newly
                    // allocated record an alias of the field's source.
                    if self.scalar(field) {
                        refs.retain(|r| self.live.contains_key(r));
                    }
                    result.extend(refs);
                }
                result
            }
            Expr::FieldAccess { target, .. } => {
                let v = self.eval(target);
                if self.scalar(e) { Flow::new() } else { v }
            }
            Expr::Call {
                callee, arguments, ..
            } => self.call(e, callee, arguments),
            Expr::Lambda { params, body, .. } => self.lambda(params, body),
            Expr::DefDecl {
                name,
                details,
                body,
                ..
            } => {
                let v = self.lambda(&details.params, body);
                self.bind(name, v);
                Flow::new()
            }
            Expr::Exit { kind, value, .. } => {
                let v = self.eval(value);
                if *kind == ExitKind::Return {
                    self.check_depth(&v, self.return_depth, at);
                    self.returns.extend(v);
                }
                Flow::new()
            }
            Expr::ExitTarget { body, .. } => self.eval(body),
            Expr::Cleanup { body, cleanup, .. } => {
                let result = self.eval(body);
                self.eval(cleanup);
                result
            }
            Expr::If {
                condition,
                then_branch,
                else_branch,
                ..
            } => {
                self.eval(condition);
                let before = self.locals.clone();
                let dead = self.dead.clone();
                let escaped = self.escaped.clone();
                let mut result = self.eval(then_branch);
                let disposed = std::mem::replace(&mut self.dead, dead);
                let retained = std::mem::replace(&mut self.escaped, escaped);
                let left = std::mem::replace(&mut self.locals, before);
                if let Some(other) = else_branch {
                    result.extend(self.eval(other));
                }
                self.dead.extend(disposed);
                self.escaped.extend(retained);
                for (a, b) in self.locals.iter_mut().zip(left) {
                    a.value.extend(b.value);
                }
                result
            }
            Expr::Match {
                scrutinee, arms, ..
            } => {
                let refs = self.eval(scrutinee);
                let mut result = Flow::new();
                let before = self.locals.clone();
                let dead = self.dead.clone();
                let escaped = self.escaped.clone();
                let mut joined = before.clone();
                let mut disposed = Flow::new();
                let mut retained = Flow::new();
                for arm in arms {
                    self.locals.clone_from(&before);
                    self.dead.clone_from(&dead);
                    self.escaped.clone_from(&escaped);
                    self.bind_pattern(&arm.pattern, &refs);
                    if let Some(guard) = &arm.guard {
                        self.eval(guard);
                    }
                    result.extend(self.eval(&arm.body));
                    disposed.extend(&self.dead);
                    retained.extend(&self.escaped);
                    for (a, b) in joined.iter_mut().zip(&self.locals) {
                        a.value.extend(&b.value);
                    }
                }
                self.locals = joined;
                self.dead.extend(disposed);
                self.escaped.extend(retained);
                result
            }
            Expr::Foreach {
                binding,
                iterable,
                body,
                ..
            } => {
                let v = self.eval(iterable);
                self.bind(binding, v);
                self.loop_body(body);
                self.locals.pop();
                Flow::new()
            }
            Expr::While {
                condition, body, ..
            } => {
                self.eval(condition);
                self.loop_body(body);
                Flow::new()
            }
            Expr::InstanceDeclaration { .. }
            | Expr::ExtensionDeclaration { .. }
            | Expr::CompiledBinding { .. } => Flow::new(),
            _ => {
                let mut result = Flow::new();
                e.for_each_child(&mut |child| result.extend(self.eval(child)));
                if self.scalar(e) { Flow::new() } else { result }
            }
        }
    }
}
