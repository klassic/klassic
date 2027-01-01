//! The exported surface is independent of source coordinates and bodies.
//! Layout and generic code dependencies live in target object keys.
use klassic_syntax::{DefDetails, Expr, TypeAnnotation, TypeClassConstraint};

type Parameters = Vec<(String, Option<String>)>;
type Method = (String, Vec<String>, Constraints, String);
type Constraints = Vec<(String, Vec<String>)>;

#[derive(Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct Interface {
    pub version: u32,
    pub path: String,
    pub members: Vec<String>,
    pub exports: Vec<Declaration>,
}

#[derive(Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub enum Declaration {
    Function(
        String,
        Vec<String>,
        Constraints,
        Parameters,
        Option<String>,
        Option<String>,
    ),
    Value(String, bool, Option<String>),
    Record(
        String,
        Vec<String>,
        Constraints,
        Vec<(String, String, bool)>,
    ),
    Enum(String, Vec<String>, Constraints, Vec<(String, Parameters)>),
    Alias(String, Vec<String>, String),
    Class(String, Vec<String>, Constraints, Vec<String>, Vec<Method>),
    Instance(
        String,
        Option<klassic_syntax::OperatorOrigin>,
        Vec<String>,
        String,
        Constraints,
        Vec<(String, String)>,
        Vec<Declaration>,
    ),
    Extension(String, Vec<String>, Vec<Declaration>),
    Proof(String, Parameters),
}

fn params(names: &[String], types: &[Option<TypeAnnotation>]) -> Parameters {
    names
        .iter()
        .enumerate()
        .map(|(i, n)| {
            (
                n.clone(),
                types
                    .get(i)
                    .and_then(|a| a.as_ref())
                    .map(|a| a.text.clone()),
            )
        })
        .collect()
}
fn constraints(items: &[TypeClassConstraint]) -> Constraints {
    items
        .iter()
        .map(|item| {
            (
                item.class_name.clone(),
                item.arguments
                    .iter()
                    .map(|a| a.text.clone())
                    .chain(
                        item.equalities
                            .iter()
                            .map(|(name, ty)| format!("{name} = {}", ty.text)),
                    )
                    .collect(),
            )
        })
        .collect()
}

fn function(name: &str, details: &DefDetails) -> Declaration {
    let DefDetails {
        type_params,
        constraints: rules,
        params: names,
        param_annotations,
        return_annotation,
        deprecated,
        ..
    } = details;
    Declaration::Function(
        name.to_string(),
        type_params.clone(),
        constraints(rules),
        params(names, param_annotations),
        return_annotation.as_ref().map(|a| a.text.clone()),
        deprecated.clone(),
    )
}

fn signature(item: &Expr) -> Option<Declaration> {
    use Declaration::*;
    Some(match item {
        Expr::DefDecl { name, details, .. } => function(name, details),
        Expr::CompiledBinding { name, header, .. } => match &header.shape {
            klassic_syntax::BindingShape::Function(details, _) => function(name, details),
            klassic_syntax::BindingShape::Value(mutable, annotation) => Value(
                name.clone(),
                *mutable,
                annotation.as_ref().map(|a| a.text.clone()),
            ),
        },
        Expr::VarDecl {
            name,
            mutable,
            annotation,
            ..
        } => Value(
            name.clone(),
            *mutable,
            annotation.as_ref().map(|a| a.text.clone()),
        ),
        Expr::RecordDeclaration {
            name,
            type_params,
            fields,
            ..
        } => Record(
            name.clone(),
            type_params.to_vec(),
            constraints(type_params.constraints()),
            fields
                .iter()
                .map(|f| (f.name.clone(), f.declared.clone(), f.default.is_some()))
                .collect(),
        ),
        Expr::EnumDeclaration {
            name,
            type_params,
            variants,
            ..
        } => Enum(
            name.clone(),
            type_params.to_vec(),
            constraints(type_params.constraints()),
            variants
                .iter()
                .map(|v| {
                    (
                        v.name.clone(),
                        v.params
                            .iter()
                            .map(|(n, t)| (n.clone(), Some(t.text.clone())))
                            .collect(),
                    )
                })
                .collect(),
        ),
        Expr::TypeAlias {
            name,
            type_params,
            target,
            ..
        } => Alias(name.clone(), type_params.to_vec(), target.text.clone()),
        Expr::TypeClassDeclaration {
            name,
            type_params,
            methods,
            ..
        } => Class(
            name.clone(),
            type_params.to_vec(),
            constraints(type_params.constraints()),
            type_params.associated_types().to_vec(),
            methods
                .iter()
                .map(|m| {
                    (
                        m.name.clone(),
                        m.type_params.clone(),
                        constraints(&m.constraints),
                        m.annotation.text.clone(),
                    )
                })
                .collect(),
        ),
        Expr::InstanceDeclaration {
            class_name,
            for_type_annotation,
            constraints: rules,
            methods,
            ..
        } => Instance(
            class_name.to_string(),
            for_type_annotation.operator.clone(),
            for_type_annotation.type_params.clone(),
            for_type_annotation.annotation.text.clone(),
            constraints(rules),
            for_type_annotation
                .associated_types
                .iter()
                .map(|(name, ty)| (name.clone(), ty.text.clone()))
                .collect(),
            methods.iter().filter_map(signature).collect(),
        ),
        Expr::ExtensionDeclaration {
            receiver_type,
            type_params,
            methods,
            ..
        } => Extension(
            receiver_type.text.clone(),
            type_params.to_vec(),
            methods.iter().filter_map(signature).collect(),
        ),
        Expr::TheoremDeclaration {
            name,
            params: names,
            param_annotations,
            ..
        }
        | Expr::AxiomDeclaration {
            name,
            params: names,
            param_annotations,
            ..
        } => Proof(name.to_string(), params(names, param_annotations)),
        _ => return None,
    })
}

impl Interface {
    pub(crate) const VERSION: u32 = 4;
    fn layouts(&self) -> impl Iterator<Item = &Declaration> {
        self.exports
            .iter()
            .filter(|d| matches!(d, Declaration::Record(..) | Declaration::Enum(..)))
    }

    pub(crate) fn change_from(&self, old: &Self) -> &'static str {
        if self == old {
            "source changed, exported signatures unchanged"
        } else if self.layouts().ne(old.layouts()) {
            "public API changed, check data layout dependencies"
        } else {
            "public API changed, check signature dependencies"
        }
    }

    pub(crate) fn from_module(path: &str, tree: &Expr) -> Self {
        let items = match tree {
            Expr::Block { expressions, .. } => expressions.as_slice(),
            other => std::slice::from_ref(other),
        };
        let hidden = items
            .iter()
            .find_map(|e| match e {
                Expr::ModuleHeader { hidden, .. } => Some(hidden.as_slice()),
                _ => None,
            })
            .unwrap_or_default();
        let mut members = super::module_member_names(path, tree);
        let private = super::private_names(tree);
        members.retain(|name| !private.contains(name));
        let exports = items
            .iter()
            .filter(|item| !hidden.contains(&item.span()))
            .filter_map(signature)
            .collect();
        Self {
            version: Self::VERSION,
            path: path.to_owned(),
            members,
            exports,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use klassic_span::SourceFile;
    #[test]
    fn only_signature_changes_affect_the_surface() {
        let api = |body: &str, public: &str| {
            let text = format!("module math\n{body}\nexport {{\n{public}\n}}\n");
            let tree = klassic_syntax::parse_source(&SourceFile::new("math", text)).unwrap();
            Interface::from_module("math", &tree)
        };
        let a = api("def helper() = 1", "def value(n: Int): Int = helper() + n");
        let b = api(
            "def longerName() = 42",
            "def value(n: Int): Int = longerName() - n",
        );
        let c = api(
            "def helper() = 1",
            "def value(n: Int): String = n.toString()",
        );
        assert_eq!(a, b);
        assert_ne!(a, c);
        assert_eq!(a.members, ["value"]);
        let bytes = postcard::to_allocvec(&a).unwrap();
        assert_eq!(postcard::from_bytes::<Interface>(&bytes).unwrap(), a);
    }
}

#[cfg(test)]
mod module_type_tests {
    use super::*;
    use klassic_types::ModuleTypes;
    fn ast(s: &str) -> Expr {
        let tree = klassic_syntax::parse_source(&klassic_span::SourceFile::new("unit", s)).unwrap();
        crate::arguments::arrange_arguments(klassic_rewrite::rewrite_expression(tree)).unwrap()
    }
    fn encode(s: &str, dependencies: &[&ModuleTypes]) -> Vec<u8> {
        let api = ModuleTypes::check(&ast(s), dependencies).unwrap();
        postcard::to_allocvec(&api).unwrap()
    }

    #[test]
    fn projections_and_generic_heads_survive_the_public_prefix() {
        let decode = |bytes: &[u8]| postcard::from_bytes::<ModuleTypes>(bytes).unwrap();
        let classes = decode(&encode(
            "module traits\nexport typeclass Unpack<Container> { type Item; def unpack(x: Container): Item }",
            &[],
        ));
        let provider = decode(&encode(
            "module provider\nimport traits\nexport instance<A> Unpack<List<A>> { type Item = A; def unpack(x: List<A>): A = head(x) }",
            &[&classes],
        ));
        let relay = decode(&encode(
            "module relay\nimport traits\nexport def first<C, using Unpack<C>>(xs:C): Unpack<C>.Item = unpack(xs)\nexport def intOnly<C, using Unpack<C, Item = Int>>(xs:C): Int = unpack(xs)",
            &[&classes],
        ));
        let client = |value: &str| {
            ModuleTypes::check_client(
                &ast(&format!(
                    "import traits\nimport relay\nimport provider\nfirst({value})"
                )),
                &[&relay, &provider, &classes],
            )
        };
        assert_eq!(client("[42]").unwrap(), "Int");
        assert_eq!(client("[true]").unwrap(), "Boolean");
        assert!(client("1").unwrap_err().message.contains("Unpack"));
        let int_only = |value: &str| {
            ModuleTypes::check_client(
                &ast(&format!(
                    "import traits\nimport relay\nimport provider\nintOnly({value})"
                )),
                &[&relay, &provider, &classes],
            )
        };
        assert_eq!(int_only("[7]").unwrap(), "Int");
        assert!(int_only("[true]").unwrap_err().message.contains("Item"));
    }

    #[test]
    fn resource_flow_is_available_in_serialized_public_types_alone() {
        let provider = r#"module provider
export typeclass Disposable<'a> where { dispose: ('a) => Unit }
export record Ticket { name: String }
export instance Disposable<Ticket> where {
  def dispose(t: Ticket): Unit = println(t.name)
}
mutable saved = Ticket { name = "old" }
export def makeTicket(): Ticket = Ticket { name = "hi" }
export def inspect(t: Ticket): String = t.name
export def keep(t: Ticket): String = { saved = t; t.name }
"#;
        let decode = |bytes: &[u8]| postcard::from_bytes::<ModuleTypes>(bytes).unwrap();
        let a = decode(&encode(provider, &[]));
        let relay = "module relay\nimport provider\nexport def observe(t: Ticket): String = inspect(t)\nexport def leak(t: Ticket): String = keep(t)";
        let b = decode(&encode(relay, &[&a]));
        let app = "import provider\nimport relay\nusing (val h = makeTicket()) { observe(h) }";
        assert_eq!(
            ModuleTypes::check_client(&ast(app), &[&a, &b]).unwrap(),
            "String"
        );
        let err = ModuleTypes::check_client(&ast(&app.replace("observe(h)", "leak(h)")), &[&a, &b])
            .unwrap_err();
        assert!(err.message.contains("resource"), "{err:?}");
        let changed = decode(&encode(
            &provider.replace("= t.name\n", "= { saved = t; t.name }\n"),
            &[],
        ));
        let err = ModuleTypes::check_client(&ast(app), &[&changed, &b]).unwrap_err();
        assert!(err.message.contains("resource contract"), "{err:?}");
    }

    #[test]
    fn check_three_units_using_only_serialized_public_types() {
        let make = |body: &str| {
            encode(
                &format!(
                    "module alpha\ndef secret(n: Int): Int = {body}\nexport {{\n record Boxed {{ value: Int }}\n def identity<a>(v: a): a = v\n def box(n: Int): Boxed = Boxed {{ value = secret(n) }}\n}}"
                ),
                &[],
            )
        };
        let a = make("n + 1");
        assert_eq!(a, make("n + 20"));
        assert!(!String::from_utf8_lossy(&a).contains("secret"));
        let a = postcard::from_bytes::<ModuleTypes>(&a).unwrap();
        let b = encode(
            "module beta\nimport alpha\nexport def inc(n: Int): Int = identity(box(n).value)",
            &[&a],
        );
        let b = postcard::from_bytes::<ModuleTypes>(&b).unwrap();
        assert_eq!(
            ModuleTypes::check_client(&ast("import beta\ninc(1)"), &[&b]).unwrap(),
            "Int"
        );
        for bad in [
            "import alpha\nsecret(1)",
            "import alpha\nbox(true)",
            "import beta\nbox(1)",
            "import beta\ninc(false)",
        ] {
            assert!(
                ModuleTypes::check_client(&ast(bad), &[&a, &b]).is_err(),
                "{bad}"
            );
        }
    }
}
