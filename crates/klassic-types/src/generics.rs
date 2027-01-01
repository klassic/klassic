//! Binders and class obligations shared by source and module checking.
use super::*;
use klassic_syntax::{GenericParams, InstanceTarget};

impl Constraint {
    pub(super) fn implied_by(&self, given: &[Constraint]) -> bool {
        let matches = |other: &&Constraint| {
            self.class_name == other.class_name && self.arguments == other.arguments
        };
        given.iter().any(|c| matches(&c))
            && self.equalities.iter().all(|e| {
                given
                    .iter()
                    .filter(matches)
                    .any(|b| b.equalities.contains(e))
            })
    }
}

fn equation_cycle(ty: &Type, equations: &[(Type, Type)], path: &mut Vec<usize>) -> bool {
    if let Some(index) = equations.iter().position(|(key, _)| key == ty) {
        if path.contains(&index) {
            return true;
        }
        path.push(index);
        let cycle = equation_cycle(&equations[index].1, equations, path);
        path.pop();
        return cycle;
    }
    let mut visit = |part: &Type| equation_cycle(part, equations, path);
    match ty {
        Type::Applied(_, args) | Type::Enum(_, args) | Type::Record(_, args) => {
            args.iter().any(visit)
        }
        Type::List(t) | Type::Set(t) | Type::Nullable(t) | Type::StructuralRecord(t) => visit(t),
        Type::Map(k, v) => visit(k) || visit(v),
        Type::Function(args, result) => visit(result) || args.iter().any(visit),
        _ => false,
    }
}

fn schema(text: &str, params: &[String]) -> Type {
    generify_named_params(parse_schema_type_annotation(text, params), params)
}

pub(super) fn bounds(items: &[TypeClassConstraint], params: &[String]) -> Vec<Constraint> {
    items
        .iter()
        .map(|item| Constraint {
            class_name: item.class_name.clone(),
            arguments: item
                .arguments
                .iter()
                .map(|a| schema(&a.text, params))
                .collect(),
            equalities: item
                .equalities
                .iter()
                .map(|(n, t)| (n.clone(), schema(&t.text, params)))
                .collect(),
            origin: None,
        })
        .collect()
}

pub(super) fn instantiate(items: &[Constraint], vars: &HashMap<String, Type>) -> Vec<Constraint> {
    items
        .iter()
        .map(|item| item.map_types(|ty| substitute_generics(ty, vars)))
        .collect()
}

pub(super) fn class_info(
    params: &GenericParams,
    methods: &[TypeClassMethod],
    span: Span,
) -> Result<TypeClassInfo, Diagnostic> {
    if params.is_empty() {
        return Err(type_error(
            span,
            "a typeclass needs at least one type parameter",
        ));
    }
    let mut kinds = vec![None; params.len()];
    let mut members = Vec::new();
    for method in methods {
        let text = &method.annotation.text;
        let mut variables = params.to_vec();
        variables.extend_from_slice(params.associated_types());
        variables.extend_from_slice(&method.type_params);
        variables.extend(numeric::bare_variables(text).map(str::to_string));
        for word in numeric::type_words(text).filter(|s| !s.is_empty()) {
            let offset = word.as_ptr() as usize - text.as_ptr() as usize;
            let start = offset - usize::from(text[..offset].ends_with('\''));
            let Some(i) = params
                .iter()
                .position(|p| p == &text[start..offset + word.len()])
            else {
                continue;
            };
            let arity = numeric::argument_count(&text[offset + word.len()..]);
            if kinds[i].replace(arity).is_some_and(|n| n != arity) {
                return Err(type_error(
                    method.annotation.span,
                    format!("inconsistent type constructor arity for {word}"),
                ));
            }
        }
        members.push(TypeClassMethodInfo {
            name: method.name.clone(),
            type_params: method.type_params.clone(),
            constraints: bounds(&method.constraints, &variables),
            ty: schema(text, &variables),
        });
    }
    Ok(TypeClassInfo {
        type_params: params.to_vec(),
        kinds,
        prerequisites: bounds(params.constraints(), params),
        associated_types: params.associated_types().to_vec(),
        methods: members,
    })
}

impl TypeChecker {
    pub(super) fn instance_arguments(
        &mut self,
        target: &InstanceTarget,
        named: &mut HashMap<String, Type>,
    ) -> Vec<Type> {
        for param in &target.type_params {
            named.insert(param.clone(), self.fresh_var());
        }
        split_top_level(&target.text, ',')
            .into_iter()
            .map(|text| parse_type_annotation_with_named_vars(&text, named, &mut self.next_var))
            .collect()
    }

    pub(super) fn check_class_arguments(
        &self,
        class: &TypeClassInfo,
        name: &str,
        args: &[Type],
        span: Span,
    ) -> Result<(), Diagnostic> {
        if args.len() != class.type_params.len() {
            return Err(type_error(
                span,
                format!(
                    "typeclass {name} expects {} type arguments but got {}",
                    class.type_params.len(),
                    args.len()
                ),
            ));
        }
        for (ty, expected) in args.iter().zip(&class.kinds) {
            let Some(expected) = expected else {
                continue;
            };
            let count = match ty {
                Type::Named(n) => numeric::builtin_parameters(n)
                    .or_else(|| self.record_schemas.get(n).map(|r| r.type_params.len()))
                    .or_else(|| {
                        self.enum_schemas
                            .by_name
                            .get(n)
                            .map(|r| r.type_params.len())
                    }),
                Type::Var(_) | Type::Generic(_) => None,
                _ => Some(0),
            };
            if let Some(n) = count
                && n != *expected
            {
                return Err(type_error(
                    span,
                    format!("{name} expects a type constructor of arity {expected}, got {n}"),
                ));
            }
        }
        Ok(())
    }
}

pub(super) fn ambiguity<'a>(
    class: &str,
    heads: impl Iterator<Item = &'a [Type]>,
    span: Span,
    needs_annotation: bool,
) -> Diagnostic {
    let mut candidates = heads
        .map(|args| {
            let values = args.iter().map(display_type).collect::<Vec<_>>().join(", ");
            format!("{class}<{values}>")
        })
        .collect::<Vec<_>>();
    candidates.sort();
    if !needs_annotation {
        return type_error(
            span,
            format!(
                "ambiguous instances of {class}: {}. No single instance is more specific than all the others",
                candidates.join(", ")
            ),
        );
    }
    type_error(
        span,
        format!(
            "nothing here says which instance of `{class}` is meant (ambiguous: {}); give the value a type, as in `val x: T = ...`",
            candidates.join(", ")
        ),
    )
}

impl TypeChecker {
    // An annotation such as List<Box<A>> needs the same evidence as
    // construction of Box<A>, including in a bodyless public signature.
    pub(super) fn check_type_uses(&self, expr: &Expr) -> Result<(), Diagnostic> {
        let mut constrained = HashMap::default();
        for (name, schema) in &self.record_schemas {
            if !schema.constraints.is_empty() {
                constrained.insert(name.as_str(), (&schema.type_params, &schema.constraints));
            }
        }
        for (name, schema) in &self.enum_schemas.by_name {
            if !schema.constraints.is_empty() {
                constrained.insert(name.as_str(), (&schema.type_params, &schema.constraints));
            }
        }
        if constrained.is_empty()
            && self.typeclasses.values().all(|class| {
                class.associated_types.is_empty() && class.kinds.iter().flatten().all(|k| *k == 0)
            })
        {
            return Ok(());
        }
        let mut check = |annotation: &TypeAnnotation, params: &[String], given: &[Constraint]| {
            let text = &annotation.text;
            for word in numeric::type_words(text).filter(|word| !word.is_empty()) {
                let offset = word.as_ptr() as usize - text.as_ptr() as usize;
                let rest = text[offset + word.len()..].trim_start();
                let Some(list) = rest.strip_prefix('<') else {
                    continue;
                };
                for rule in given {
                    if let Some(class) = self.typeclasses.get(&rule.class_name) {
                        for (arg, arity) in rule.arguments.iter().zip(&class.kinds) {
                            let Some(arity) = arity else {
                                continue;
                            };
                            if matches!(arg, Type::Generic(name) if name == word)
                                && numeric::argument_count(rest) != *arity
                            {
                                return Err(type_error(
                                    annotation.span,
                                    format!("type constructor {word} expects {arity} arguments"),
                                ));
                            }
                        }
                    }
                }
                let mut depth = 0;
                let mut last = ' ';
                let Some(end) = list.find(|ch| {
                    match ch {
                        '<' => depth += 1,
                        '>' if last == '=' || last == '-' => {}
                        '>' if depth == 0 => return true,
                        '>' => depth -= 1,
                        _ => {}
                    }
                    last = ch;
                    false
                }) else {
                    continue;
                };
                let args = || {
                    split_top_level(&list[..end], ',')
                        .iter()
                        .map(|a| self.normalize_constraint_type(schema(a, params)))
                        .collect::<Vec<_>>()
                };
                let required = if let Some((names, rules)) = constrained.get(word) {
                    let vars = names.iter().cloned().zip(args()).collect();
                    instantiate(rules, &vars)
                } else if let Some(tail) = list[end + 1..].trim_start().strip_prefix('.') {
                    let member = numeric::type_words(tail.trim_start())
                        .next()
                        .unwrap_or_default();
                    let Some(class) = self.typeclasses.get(word) else {
                        return Err(type_error(
                            annotation.span,
                            format!("unknown typeclass {word}"),
                        ));
                    };
                    if !class.associated_types.iter().any(|m| m == member) {
                        return Err(type_error(
                            annotation.span,
                            format!("unknown associated type {word}.{member}"),
                        ));
                    }
                    let args = args();
                    self.check_class_arguments(class, word, &args, annotation.span)?;
                    vec![Constraint::of_class(word, args)]
                } else {
                    continue;
                };
                for mut needed in required {
                    needed.origin = Some(Origin {
                        span: annotation.span,
                        instantiated: false,
                    });
                    if !self.follows_from(&needed, given, &mut Vec::new()) {
                        return Err(type_error(
                            annotation.span,
                            format!("{} needs an instance of {}", word, needed.class_name),
                        ));
                    }
                }
            }
            Ok(())
        };
        visit_annotations(self, expr, &mut vec![], &mut vec![], &mut check)
    }
}

fn visit_annotations(
    checker: &TypeChecker,
    expr: &Expr,
    params: &mut Vec<String>,
    given: &mut Vec<Constraint>,
    check: &mut impl FnMut(&TypeAnnotation, &[String], &[Constraint]) -> Result<(), Diagnostic>,
) -> Result<(), Diagnostic> {
    let outer = (params.len(), given.len());
    params.extend_from_slice(expr.type_params());
    let constraints: &[TypeClassConstraint] = match expr {
        Expr::RecordDeclaration { type_params, .. }
        | Expr::EnumDeclaration { type_params, .. }
        | Expr::TypeClassDeclaration { type_params, .. } => type_params.constraints(),
        Expr::InstanceDeclaration { constraints, .. } => constraints,
        Expr::DefDecl { details, .. } => &details.constraints,
        _ => &[],
    };
    if !constraints.is_empty() {
        let declared = bounds(constraints, params);
        checker.validate_equalities(&declared, expr.span())?;
        given.extend(declared);
        checker.expand_bounds(given);
    }
    let mut result = Ok(());
    expr.for_each_annotation(&mut |a| {
        if result.is_ok() {
            result = check(a, params, given);
        }
    });
    expr.for_each_child(&mut |child| {
        if result.is_ok() {
            result = visit_annotations(checker, child, params, given, check);
        }
    });
    params.truncate(outer.0);
    given.truncate(outer.1);
    result
}

impl TypeChecker {
    pub(super) fn validate_equalities(
        &self,
        bounds: &[Constraint],
        site: Span,
    ) -> Result<(), Diagnostic> {
        let mut equations = Vec::<(Type, Type)>::new();
        for bound in bounds {
            for (member, value) in &bound.equalities {
                if !self
                    .typeclasses
                    .get(&bound.class_name)
                    .is_some_and(|c| c.associated_types.contains(member))
                {
                    return Err(type_error(
                        site,
                        format!("unknown associated type {}.{member}", bound.class_name),
                    ));
                }
                let projection = Type::Applied(
                    Box::new(Type::Named(format!("{}.{member}", bound.class_name))),
                    bound.arguments.clone(),
                );
                if let Some((_, known)) = equations.iter().find(|(key, _)| *key == projection) {
                    let problem = if known == value {
                        "duplicate"
                    } else {
                        "contradictory"
                    };
                    return Err(type_error(
                        site,
                        format!("{problem} associated type equality {member}"),
                    ));
                }
                equations.push((projection, value.clone()));
            }
        }
        if equations
            .iter()
            .any(|(key, _)| equation_cycle(key, &equations, &mut Vec::new()))
        {
            return Err(type_error(site, "cyclic associated type equality"));
        }
        Ok(())
    }

    pub(super) fn promised_projection(
        &self,
        class: &str,
        args: &[Type],
        member: &str,
    ) -> Option<&Type> {
        self.promised.iter().rev().find_map(|bound| {
            if bound.class_name != class {
                return None;
            }
            let (_, value) = bound.equalities.iter().find(|(name, _)| name == member)?;
            (bound.arguments.len() == args.len()
                && bound
                    .arguments
                    .iter()
                    .zip(args)
                    .all(|(a, b)| a == b || self.resolve(a) == *b))
            .then_some(value)
        })
    }

    pub(super) fn mismatch_at(
        &self,
        bound: &Constraint,
        head: &[Type],
        instance: &InstanceInfo,
    ) -> Option<String> {
        if bound.equalities.is_empty() {
            return None;
        }
        let vars = match_types(head, &bound.arguments)?;
        for (name, expected) in &bound.equalities {
            let Some((_, ty)) = instance.associated_types.iter().find(|(n, _)| n == name) else {
                return Some(format!(
                    "unknown associated type {}.{name}",
                    bound.class_name
                ));
            };
            let actual = self.resolve(&replace_generic_vars(ty, &vars));
            let expected = self.resolve(expected);
            if actual != expected {
                return Some(format!(
                    "associated type {}.{name} must be {}, found {}",
                    bound.class_name,
                    display_type(&expected),
                    display_type(&actual)
                ));
            }
        }
        None
    }

    pub(super) fn equality_mismatch(&self, bound: &Constraint, site: Span) -> Option<String> {
        if bound.equalities.is_empty() {
            return None;
        }
        let (head, instance) = self.selected_instance(bound, site)?;
        self.mismatch_at(bound, &head, instance)
    }

    fn prerequisites(&self, bound: &Constraint) -> Vec<Constraint> {
        let Some(class) = self.typeclasses.get(&bound.class_name) else {
            return vec![];
        };
        let vars = class
            .type_params
            .iter()
            .cloned()
            .zip(bound.arguments.iter().cloned())
            .collect();
        instantiate(&class.prerequisites, &vars)
    }
    pub(super) fn expand_bounds(&self, items: &mut Vec<Constraint>) {
        let mut at = 0;
        while at < items.len() {
            for bound in self.prerequisites(&items[at]) {
                if !items.contains(&bound) {
                    items.push(bound);
                }
            }
            at += 1;
        }
    }
    pub(super) fn check_class_graph(&self, expressions: &[Expr]) -> Result<(), Diagnostic> {
        fn visit(
            checker: &TypeChecker,
            name: &str,
            path: &mut Vec<String>,
            done: &mut HashSet<String>,
            span: Span,
        ) -> Result<(), Diagnostic> {
            if done.contains(name) {
                return Ok(());
            }
            if path.iter().any(|p| p == name) {
                return Err(type_error(
                    span,
                    format!("cyclic typeclass prerequisites at {name}"),
                ));
            }
            let Some(info) = checker.constraint_class(name) else {
                return Err(type_error(span, format!("unknown typeclass {name}")));
            };
            path.push(name.to_owned());
            for bound in &info.prerequisites {
                visit(checker, &bound.class_name, path, done, span)?;
                let parent = checker.constraint_class(&bound.class_name).unwrap();
                checker.check_class_arguments(
                    &parent,
                    &bound.class_name,
                    &bound.arguments,
                    span,
                )?;
            }
            checker.validate_equalities(&info.prerequisites, span)?;
            for method in &info.methods {
                checker.validate_equalities(&method.constraints, span)?;
                for bound in &method.constraints {
                    let Some(class) = checker.constraint_class(&bound.class_name) else {
                        return Err(type_error(
                            span,
                            format!("unknown typeclass {}", bound.class_name),
                        ));
                    };
                    checker.check_class_arguments(
                        &class,
                        &bound.class_name,
                        &bound.arguments,
                        span,
                    )?;
                }
            }
            let mut all = info.prerequisites.clone();
            checker.expand_bounds(&mut all);
            checker.validate_equalities(&all, span)?;
            path.pop();
            done.insert(name.to_owned());
            Ok(())
        }
        let mut done = HashSet::default();
        for expr in expressions {
            if let Expr::TypeClassDeclaration { name, span, .. } = expr {
                visit(self, name, &mut vec![], &mut done, *span)?;
            }
        }
        Ok(())
    }

    // Follow requirements with the same head shape, modulo renaming.
    // A decreasing requirement such as Show<A> for Show<List<A>> stops here.
    fn recursive_requirement<'a>(
        &'a self,
        bound: &Constraint,
        site: Span,
        path: &mut Vec<&'a Constraint>,
    ) -> bool {
        let Some(instance) = self.instances.iter().find(|i| {
            i.visible_at(self.lexical_site(site))
                && match_constraint_pattern(&i.provided, bound).is_some()
                && match_constraint_pattern(bound, &i.provided).is_some()
        }) else {
            return false;
        };
        if path.contains(&&instance.provided) {
            return true;
        }
        path.push(&instance.provided);
        let cycle = instance
            .requirements
            .iter()
            .any(|r| self.recursive_requirement(r, site, path));
        path.pop();
        cycle
    }

    pub(super) fn verify_instances(
        &mut self,
        expressions: &[Expr],
        first: usize,
    ) -> Result<(), Diagnostic> {
        let sites = expressions.iter().filter_map(|e| {
            if let Expr::InstanceDeclaration { span, .. } = e {
                Some(*span)
            } else {
                None
            }
        });
        for (instance, site) in self.instances[first..].iter().zip(sites) {
            self.projection_site.set(Some(site));
            if self.recursive_requirement(&instance.provided, site, &mut vec![]) {
                return Err(type_error(
                    site,
                    format!(
                        "cyclic instance requirement for {}",
                        instance.provided.class_name
                    ),
                ));
            }
            for (_, ty) in &instance.associated_types {
                // Check a generic definition at distinct rigid arguments.
                // Open inference variables otherwise defer projection until a call.
                let rigid = free_vars(ty)
                    .into_iter()
                    .enumerate()
                    .map(|(i, v)| (v, Type::Generic(format!("$arg{i}"))))
                    .collect();
                self.resolve(&replace_generic_vars(ty, &rigid));
                if self.projection_cycle.get() {
                    return Err(type_error(site, "cyclic associated type definition"));
                }
            }
            for mut required in self.prerequisites(&instance.provided) {
                required.origin = Some(Origin {
                    span: site,
                    instantiated: false,
                });
                if let Some(message) = self.equality_mismatch(&required, site) {
                    return Err(type_error(site, message));
                }
                if !self.follows_from(&required, &instance.requirements, &mut vec![]) {
                    return Err(type_error(
                        site,
                        format!(
                            "instance {} needs prerequisite {}",
                            instance.provided.class_name, required.class_name
                        ),
                    ));
                }
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use klassic_span::SourceFile;
    use klassic_syntax::parse_source;
    fn check(text: &str) -> Result<(), Diagnostic> {
        as_new_program(|| typecheck_program(&parse_source(&SourceFile::new("generics.kl", text))?))
    }
    #[test]
    fn scoped_parameters_and_compatibility() {
        for text in [
            "typeclass Functor<'f> where { map: Int }\ninstance Functor<List> where { def map(x: Int): Int = x }",
            "typeclass C<A> {}\ntypeclass D<A,using C<A>> {}\nrecord Box<A,using C<A>>{ value:A }\ndef wrap<A,using D<A>>(x:A):Box<A> = #Box(x)",
            "typeclass Show<A> { def show(x: A): String }\ndef display<\n Value,\n using Show<Value>\n>(x: Value): String = show(x)",
            "typeclass Show<'a> where { show: ('a) => String }\ndef display<Show 'a>(x: 'a): String = show(x)",
            "typeclass Show<a> { show: (a) => String }\ndef display<a>(x: a): String where Show<a> = show(x)",
            "typeclass Show<A> { def show(x: A): String }\ndef display<A, using Show<List<A>>>(x: List<A>): String = show(x)\n8 >> 1",
            "typeclass C<A> { def f(a: A): String }\ninstance C<Int> { def f(a: Int): String = \"ok\" }\nrecord Box<T, using C<T>> { value: T }\n#Box(42)",
        ] {
            check(text).unwrap_or_else(|e| panic!("{text}: {}", e.message));
        }
    }

    #[test]
    fn associated_equalities_are_checked_at_the_use_site() {
        let prelude = r#"typeclass Mul<A,B>{type Output; def mul(l:A,r:B):Output}
instance Mul<Int,Int>{type Output=Int; def mul(l:Int,r:Int):Int=l*r}
instance Mul<String,String>{type Output=Int; def mul(l:String,r:String):Int=0}
"#;
        for suffix in [
            "def square<A,using Mul<A,A,Output=A>>(x:A):A=mul(x,x)\nprintln(square(4))",
            "typeclass S<A>{def twice(x:A):A}\ninstance<A,using Mul<A,A,Output=A>> S<A>{def twice(x:A):A=mul(x,x)}\nprintln(twice(4))",
            "typeclass Numeric<A,using Mul<A,A,Output=A>>{}\ninstance Numeric<Int>{}\ndef square<A,using Numeric<A>>(x:A):A=mul(x,x)\nprintln(square(4))",
        ] {
            check(&format!("{prelude}{suffix}")).unwrap();
        }
        for (suffix, reason) in [
            (
                "record R<A,using Mul<A,A,Unknown=A>>{a:A}",
                "unknown associated type",
            ),
            (
                "typeclass C<A>{def m<B,using Mul<B,B,Output=B>>(x:A,y:B):B}\ninstance C<Int>{def m<B,using Mul<B,B,Output=B>>(x:Int,y:B):B=mul(y,y)}\nprintln(m(0,\"a\"))",
                "Output",
            ),
            (
                "extension<A,using Mul<A,A,Output=A>>(this:List<A>){def squared():A=mul(head(this),head(this))}\nprintln([\"x\"].squared())",
                "Output",
            ),
            (
                "def square<A,using Mul<A,A,Output=String>>(x:A):String=mul(x,x)\nprintln(square(4))",
                "Output",
            ),
            (
                "def f<A, using Mul<A,A,Result=A>>(x:A):A=x",
                "unknown associated type",
            ),
            (
                "def f<A,using Mul<A,A,Output=A,Output=Int>>(x:A):A=x",
                "duplicate",
            ),
            (
                "def f<A,using Mul<A,A,Output=Int>,Mul<A,A,Output=A>>(x:A):A=x",
                "contradictory",
            ),
            (
                "def f<A,using Mul<A,A,Output=Mul<A,A>.Output>>(x:A):A=x",
                "cyclic",
            ),
            (
                "typeclass Numeric<A,using Mul<A,A,Output=A>>{}\ninstance Numeric<String>{}",
                "Output",
            ),
            (
                "enum E<A,using Mul<A,A,Output=A>>{case Wrap(v:A)}\nprintln(Wrap(\"x\"))",
                "Output",
            ),
            (
                "extension<A,using Mul<A,A,Output=A>>(this:List<A>){ def firstSquare():A=mul(head(this),head(this)) }\nprintln([\"x\"].firstSquare())",
                "Output",
            ),
            (
                "record R<A, using Mul<A,A,Output=A>>{v:A}\n#R(\"x\")",
                "Output",
            ),
        ] {
            let err = check(&format!("{prelude}{suffix}")).expect_err(suffix);
            assert!(
                err.span.is_some() && err.message.contains(reason),
                "{suffix}: {}",
                err.message
            );
        }
    }

    #[test]
    fn errors_have_source_positions() {
        for text in [
            "typeclass C<A> {type T}\ninstance<A> C<List<A>> {type T = C<List<A>>.T}",
            "typeclass C<F>{ def f<A>(x:F<A>):F<A> }\ndef bad<F, using C<F>>(x:F<Int,Int>):Int = 0",
            "typeclass C<A> {}\ntypeclass D<A> {}\ninstance<A,using D<A>> C<A> {}\ninstance<B,using C<B>> D<B> {}",
            "def f<A using C<A>>(x: A): A = x",
            "def f<A, using C<A>, using C<A>>(x: A): A = x",
            "def f<A, using >(x: A): A = x",
            "def f<A, using C<A>, B>(x: A): A = x",
            "def f<A>(x: Unknown): A = x",
            "typeclass Show<A>{def show(x:A): String}\ndef f<A, using Show<b>>(x:A):A=x",
            "typeclass K<F> { def f<A>(a: F<A>): F<A,A> }",
            "typeclass K<F> { def f<A>(a: F<A>): F<A> }\ninstance K<Map> { def f<A>(a: Map<Int,A>): Map<Int,A> = a }",
            "typeclass C<A,B> { def f(a: A): B }\ninstance C<Int,String> { def f(a: Int): Boolean = true }",
            "typeclass C<A,B> { def f(a: A): B }\ninstance C<Int> { def f(a: Int): Boolean = true }",
            "typeclass C<A,B> { def f(a:A):B }\ninstance C<Int,Double> { def f(a:Int):Int=a }",
            "typeclass C<A> { type Output }\ninstance C<Int> { }",
            "typeclass C<A> { }\ninstance<A, using C<A>> C<A> { }",
            "typeclass C<A> { type Output; type Output }",
            "typeclass C<A> { type Output }\ninstance C<Int> { type Output = C<Int>.Output }",
            "typeclass C<A> { type Output }\ninstance C<Int> { type Unknown = String }",
            "typeclass C<A> { type Output; def f(x:A): Output }\ninstance C<Int> { type Output = String; def f(x:Int): Boolean = true }",
            "typeclass C<A, using D<A>> { }\ntypeclass D<A, using C<A>> { }",
            "typeclass C<A, using D<A>> { }\ntypeclass D<A> { }\ninstance C<Int> { }",
            "typeclass C<A> { }\nrecord Box<T, using C<T>> { value: T }\n#Box(42)",
            "typeclass C<A> { }\nrecord Box<T, using C<T>> { value: T }\ndef f(x: Box<Int>): Int = 42",
            "typeclass C<A> { }\nenum Box<T, using C<T>> { case Pack(value: T) }\nPack(42)",
        ] {
            let err = check(text).expect_err(text);
            assert!(err.span.is_some(), "{text}: {}", err.message);
        }
    }
}
