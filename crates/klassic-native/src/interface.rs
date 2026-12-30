//! The exported surface is independent of source coordinates and bodies.
//! Layout and generic code dependencies live in target object keys.
use klassic_syntax::{DefDetails, Expr, TypeAnnotation, TypeClassConstraint};

type Parameters = Vec<(String, Option<String>)>;
type Constraints = Vec<(String, Vec<String>)>;

#[derive(Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) struct Interface {
    pub version: u32,
    pub path: String,
    pub members: Vec<String>,
    pub exports: Vec<Declaration>,
}

#[derive(Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) enum Declaration {
    Function(
        String,
        Vec<String>,
        Constraints,
        Parameters,
        Option<String>,
        Option<String>,
    ),
    Value(String, bool, Option<String>),
    Record(String, Vec<String>, Vec<(String, String, bool)>),
    Enum(String, Vec<String>, Vec<(String, Parameters)>),
    Alias(String, Vec<String>, String),
    Class(String, Vec<String>, Vec<(String, String)>),
    Instance(String, String, Constraints, Vec<Declaration>),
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
                item.arguments.iter().map(|a| a.text.clone()).collect(),
            )
        })
        .collect()
}

fn signature(item: &Expr) -> Option<Declaration> {
    use Declaration::*;
    Some(match item {
        Expr::DefDecl { name, details, .. } => {
            let DefDetails {
                type_params,
                constraints: rules,
                params: names,
                param_annotations,
                return_annotation,
                deprecated,
                ..
            } = &**details;
            Function(
                name.clone(),
                type_params.clone(),
                constraints(rules),
                params(names, param_annotations),
                return_annotation.as_ref().map(|a| a.text.clone()),
                deprecated.clone(),
            )
        }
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
            methods
                .iter()
                .map(|m| (m.name.clone(), m.annotation.text.clone()))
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
            for_type_annotation.annotation.text.clone(),
            constraints(rules),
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
            version: 1,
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
