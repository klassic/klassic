//! `val user: #User = decode(text)` of `std.json`: JSON to and from the records
//! and enums of a program.
//!
//! A program that uses one of the functions for this gets an instance of
//! `JsonForm` for each of its records and enums whose parts have one. They are
//! written as source code, like the `copy` of `record_copies.rs`.

use klassic_span::collections::{HashMap, HashSet};
use klassic_span::{SourceFile, Span};
use klassic_syntax::{
    Expr, RecordField, is_default_name, parse_source, separate_name, written_name,
};

use crate::source_view::UserSourceView;
use crate::{is_library_place, mangled_def_name};

const MODULE: &str = "std.json";

/// Types of `std.json` and the language that have an instance by themselves or
/// if what they hold has one.
const KNOWN: [&str; 25] = [
    "String", "Boolean", "Bool", "Int8", "Int16", "Int32", "Int64", "Int", "Long", "Byte", "UInt8",
    "UInt16", "UInt32", "Float32", "Float64", "Float", "Double", "List", "Array", "Set", "Map",
    "Option", "__Tuple2", "__Tuple3", "*",
];

/// What the names of `std.json` are in this program: they have an ending if it
/// declares the same ones (`type_names.rs`).
struct Names {
    class: String,
    to_json: String,
    read_json: String,
    json: String,
    object: String,
    text: String,
}

impl Names {
    /// None if the program does not have `std.json`.
    fn of(expressions: &[Expr], view: &UserSourceView) -> Option<Self> {
        let mut declared: HashSet<&str> = HashSet::default();
        for each in expressions {
            match each {
                Expr::TypeClassDeclaration {
                    name,
                    methods,
                    span,
                    ..
                } if is_library_place(view, *span) => {
                    declared.insert(name);
                    declared.extend(methods.iter().map(|method| method.name.as_str()));
                }
                Expr::EnumDeclaration {
                    name,
                    variants,
                    span,
                    ..
                } if is_library_place(view, *span) => {
                    declared.insert(name);
                    declared.extend(variants.iter().map(|variant| variant.name.as_str()));
                }
                _ => {}
            }
        }
        let name = |name: &str| {
            let separate = separate_name(MODULE, name);
            if declared.contains(separate.as_str()) {
                Some(separate)
            } else {
                declared.contains(name).then(|| name.to_owned())
            }
        };
        Some(Self {
            class: name("JsonForm")?,
            to_json: name("toJson")?,
            read_json: name("readJson")?,
            json: name("Json")?,
            object: name("JObj")?,
            text: name("JStr")?,
        })
    }

    fn knows(&self, word: &str) -> bool {
        word == self.json || KNOWN.contains(&word)
    }
}

/// A field of a record or of a case.
struct Field<'a> {
    name: &'a str,
    /// Its type as text.
    ty: &'a str,
    /// The function that answers with its default value.
    default: Option<&'a str>,
}

/// The parts of one type: a record has one case, without a name.
struct Shape<'a> {
    origin: Span,
    name: &'a str,
    type_params: &'a [String],
    is_record: bool,
    own: bool,
    cases: Vec<(&'a str, Vec<Field<'a>>)>,
}

/// Declare the instances behind everything else. `view` tells which types are
/// the program's; its end is where the positions of what is declared here are.
pub(crate) fn declare_json_forms(expr: Expr, view: &UserSourceView) -> Expr {
    let Expr::Block { expressions, span } = &expr else {
        return expr;
    };
    let Some(names) = Names::of(expressions, view) else {
        return expr;
    };
    let functions = functions(expressions, &names, view);
    // The imported class and its methods are declarations in their own
    // right. Reachability can prune generated code only after checking.
    if !is_used(&expr, &functions, &names, view) {
        return expr;
    }
    let shapes = shapes(expressions, view);
    let chosen = with_forms(&shapes, expressions, &names);
    if chosen.is_empty() {
        return expr;
    }
    let mut text = " ".repeat(view.end());
    for shape in &chosen {
        text.push_str(&instance(shape, &names));
    }
    let source = SourceFile::new("<JSON forms>", text);
    let Ok(Expr::Block {
        expressions: made, ..
    }) = parse_source(&source)
    else {
        return expr;
    };
    let span = *span;
    let made = made
        .into_iter()
        .filter(|each| matches!(each, Expr::InstanceDeclaration { .. }))
        .zip(chosen)
        .map(|(mut item, origin)| {
            if let Expr::InstanceDeclaration {
                for_type_annotation,
                ..
            } = &mut item
            {
                for_type_annotation.derived_at = Some(origin.origin);
            }
            item
        })
        .collect::<Vec<_>>();
    // Before the first statement, which can use them.
    let Expr::Block {
        mut expressions, ..
    } = expr
    else {
        unreachable!("it was a block above");
    };
    let at = expressions
        .iter()
        .rposition(|each| {
            matches!(
                each,
                Expr::RecordDeclaration { .. } | Expr::EnumDeclaration { .. }
            )
        })
        .map_or(0, |at| at + 1);
    expressions.splice(at..at, made);
    Expr::Block { expressions, span }
}

/// Whether `each` is a function of the library that needs the class.
fn needs_forms(each: &Expr, names: &Names, view: &UserSourceView) -> bool {
    is_library_place(view, each.span())
        && each.function_header().is_some_and(|(_, details)| {
            details
                .constraints
                .iter()
                .any(|each| each.class_name == names.class)
        })
}

/// The functions and extension methods of the library that need the class:
/// `encode`, `decode`, those of other formats.
fn functions<'a>(
    expressions: &'a [Expr],
    names: &Names,
    view: &UserSourceView,
) -> HashSet<&'a str> {
    let mut found = HashSet::default();
    for each in expressions {
        let several = match each {
            Expr::ExtensionDeclaration { methods, .. } => methods.as_slice(),
            _ => std::slice::from_ref(each),
        };
        for each in several {
            if let Some((name, _)) = each.function_header()
                && needs_forms(each, names, view)
            {
                found.insert(name.as_str());
            }
        }
    }
    found
}

/// Whether the program outside of the standard library turns values into JSON
/// or back.
fn is_used(expr: &Expr, functions: &HashSet<&str>, names: &Names, view: &UserSourceView) -> bool {
    let mut wanted = functions.clone();
    wanted.extend([
        names.class.as_str(),
        names.to_json.as_str(),
        names.read_json.as_str(),
    ]);
    fn visit(expr: &Expr, wanted: &HashSet<&str>, view: &UserSourceView) -> bool {
        let known = match expr {
            Expr::CompiledBinding { header, span, .. } => header
                .inputs
                .references
                .iter()
                .any(|n| wanted.contains(n.as_str()))
                .then_some(*span),
            Expr::Identifier { name, span } => wanted.contains(name.as_str()).then_some(*span),
            Expr::FieldAccess { field, span, .. } => {
                wanted.contains(field.as_str()).then_some(*span)
            }
            Expr::InstanceDeclaration {
                class_name, span, ..
            } => wanted.contains(class_name.as_str()).then_some(*span),
            _ => None,
        };
        if known.is_some_and(|span| !is_library_place(view, span)) {
            return true;
        }
        let mut found = false;
        expr.for_each_child(&mut |child| found = found || visit(child, wanted, view));
        found
    }
    visit(expr, &wanted, view)
}

fn shapes<'a>(expressions: &'a [Expr], view: &UserSourceView) -> Vec<Shape<'a>> {
    let values: HashMap<Span, &str> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::DefDecl { name, span, .. } | Expr::CompiledBinding { name, span, .. }
                if is_default_name(name) =>
            {
                Some((*span, name))
            }
            _ => None,
        })
        .map(|(span, name)| (span, name.as_str()))
        .collect();
    let written = |field: &'a RecordField| {
        Some(Field {
            name: &field.name,
            ty: &field.annotation.as_ref()?.text,
            default: field.default.and_then(|span| values.get(&span).copied()),
        })
    };
    expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::RecordDeclaration {
                name,
                type_params,
                fields,
                span,
            } => Some(Shape {
                origin: *span,
                name,
                type_params,
                is_record: true,
                own: !is_library_place(view, *span),
                cases: vec![("", fields.iter().map(written).collect::<Option<_>>()?)],
            }),
            Expr::EnumDeclaration {
                name,
                type_params,
                variants,
                span,
            } => Some(Shape {
                origin: *span,
                name,
                type_params,
                is_record: false,
                own: !is_library_place(view, *span),
                cases: variants
                    .iter()
                    .map(|variant| {
                        let params = variant.params.iter();
                        let params = params.map(|(name, ty)| Field {
                            name,
                            ty: &ty.text,
                            default: None,
                        });
                        (variant.name.as_str(), params.collect())
                    })
                    .collect(),
            }),
            _ => None,
        })
        .collect()
}

/// The names in the text of a type, or None if it has a part that JSON cannot
/// hold: a function, a structural record, a map from anything but texts.
fn type_words(text: &str) -> Option<Vec<&str>> {
    if text.contains("=>") || text.contains('{') {
        return None;
    }
    // `(A, B, C)`; more than three parts have no instance.
    let mut commas = vec![0];
    for sign in text.chars() {
        match sign {
            '(' | '<' => commas.push(0),
            ')' => {
                if commas.pop()? > 2 {
                    return None;
                }
            }
            '>' => {
                commas.pop()?;
            }
            ',' => *commas.last_mut()? += 1,
            _ => {}
        }
    }
    for (at, _) in text.match_indices("Map<") {
        if !text[at + 4..].trim_start().starts_with("String,") {
            return None;
        }
    }
    Some(
        text.split(|sign: char| !(sign.is_alphanumeric() || sign == '_'))
            .filter(|word| !word.is_empty())
            .collect(),
    )
}

/// The types of the program that have a form in JSON, and those of the library
/// in them.
fn with_forms<'a>(
    shapes: &'a [Shape<'a>],
    expressions: &[Expr],
    names: &Names,
) -> Vec<&'a Shape<'a>> {
    let written: HashSet<&str> = expressions
        .iter()
        .filter_map(|expression| match expression {
            Expr::InstanceDeclaration {
                class_name,
                for_type_annotation,
                ..
            } if **class_name == names.class => {
                let name = for_type_annotation.text.trim().trim_start_matches('#');
                name.split('<').next().map(str::trim)
            }
            _ => None,
        })
        .collect();
    let mut fitting: HashMap<&str, &Shape> = shapes
        .iter()
        .filter(|shape| !written.contains(shape.name) && !names.knows(shape.name))
        .map(|shape| (shape.name, shape))
        .collect();
    let words = |shape: &Shape<'a>| -> Option<Vec<&'a str>> {
        let mut words = Vec::new();
        for (case, fields) in &shape.cases {
            for Field { name, ty, .. } in fields {
                if !case.is_empty() && *name == "type" {
                    return None;
                }
                words.extend(type_words(ty)?);
            }
        }
        Some(words)
    };
    // One that does not fit takes those with it that hold it.
    loop {
        let before = fitting.len();
        let left: HashSet<&str> = fitting.keys().copied().collect();
        fitting.retain(|_, shape| {
            words(shape).is_some_and(|words| {
                words.iter().all(|word| {
                    names.knows(word)
                        || left.contains(word)
                        || written.contains(word)
                        || shape.type_params.iter().any(|param| param == word)
                })
            })
        });
        if fitting.len() == before {
            break;
        }
    }
    let mut wanted: Vec<&str> = shapes
        .iter()
        .filter(|shape| shape.own)
        .map(|shape| shape.name)
        .collect();
    let mut taken = HashSet::default();
    while let Some(name) = wanted.pop() {
        if let Some(shape) = fitting.get(name)
            && taken.insert(name)
        {
            wanted.extend(words(shape).unwrap_or_default());
        }
    }
    shapes
        .iter()
        .filter(|shape| taken.contains(shape.name) && fitting.contains_key(shape.name))
        .collect()
}

/// Whether a member of this type can be left out.
fn is_optional(ty: &str) -> bool {
    let ty = ty.trim();
    ty.ends_with('?') || ty.starts_with("Option<")
}

fn instance(shape: &Shape, names: &Names) -> String {
    let Names {
        class,
        to_json,
        read_json,
        json,
        object,
        ..
    } = names;
    let function = |name: &str| mangled_def_name(MODULE, name);
    let variables: Vec<String> = shape
        .type_params
        .iter()
        .map(|param| param.trim_start_matches('\'').to_string())
        .collect();
    let mut whole = shape.name.to_owned();
    if shape.is_record {
        whole.insert(0, '#');
    }
    let mut needs = String::new();
    if !variables.is_empty() {
        whole.push_str(&format!("<{}>", variables.join(", ")));
        let each: Vec<String> = variables
            .iter()
            .map(|variable| format!("{class}<{variable}>"))
            .collect();
        needs = format!("<{}, using {}>", variables.join(", "), each.join(", "));
    }
    let read = |fields: &[Field]| -> String {
        let read: Vec<String> = fields
            .iter()
            .map(|Field { name, ty, default }| {
                let member = if is_optional(ty) {
                    format!("{}(members, \"{name}\")", function("jsonOptionalMember"))
                } else {
                    format!("{}(members, \"{name}\", place)", function("jsonMember"))
                };
                let value = format!(
                    "{read_json}({member}, {}(place, \"{name}\"))",
                    function("jsonBelow")
                );
                match default {
                    Some(default) => {
                        format!("if(Map#containsKey(members, \"{name}\")) {value} else {default}()")
                    }
                    None => value,
                }
            })
            .collect();
        read.join(", ")
    };
    let members = |head: Option<String>, fields: &[Field], of: &str| -> String {
        let each = fields
            .iter()
            .map(|Field { name, .. }| format!("\"{name}\": {to_json}({of}{name})"));
        let all: Vec<String> = head.into_iter().chain(each).collect();
        format!("{object}(%[{}])", all.join(", "))
    };
    let open = format!("{}(json, place)", function("jsonMembersOf"));
    let (to, from) = if shape.is_record {
        let fields = &shape.cases[0].1;
        (
            members(None, fields, "value."),
            format!(
                "{{\n    val members = {open}\n    #{}({})\n  }}",
                shape.name,
                read(fields)
            ),
        )
    } else {
        enum_bodies(shape, names, &function, &open, &read, &members)
    };
    // The types are declared again for the parser to know their constructors.
    let again = if shape.is_record {
        format!("record {} {{ }}\n", shape.name)
    } else {
        String::new()
    };
    format!(
        "{again}instance{needs} {class}<{whole}> {{\n  \
         def {to_json}(value: {whole}): {json} = {to}\n  \
         def {read_json}(json: {json}, place: List<String>): {whole} = {from}\n}}\n"
    )
}

/// Writes an object: a member to begin with, one for each field, and what the
/// names of these stand behind.
type Members<'a> = dyn Fn(Option<String>, &[Field], &str) -> String + 'a;

/// Cases that all hold nothing are written as texts, others as objects whose
/// member `type` names the case.
fn enum_bodies(
    shape: &Shape,
    names: &Names,
    function: &dyn Fn(&str) -> String,
    open: &str,
    read: &dyn Fn(&[Field]) -> String,
    members: &Members,
) -> (String, String) {
    let text = &names.text;
    let plain = shape.cases.iter().all(|(_, fields)| fields.is_empty());
    let mut to = String::from("value match {\n");
    let mut from = String::from("{\n");
    let cases: Vec<&str> = shape
        .cases
        .iter()
        .map(|(case, _)| written_name(case))
        .collect();
    let wrong = format!(
        "{}(json, place, \"{}\")",
        function("jsonMismatch"),
        if plain {
            format!("one of {}", cases.join(", "))
        } else {
            format!("a `type` of {}", cases.join(", "))
        }
    );
    if plain {
        from.push_str(&format!(
            "    val name = json match {{\n      case {text}(name) => name\n      case _ => {wrong}\n    }}\n"
        ));
    } else {
        from.push_str(&format!(
            "    val members = {open}\n    val name = {}(members, \"type\") match {{\n      \
             case {text}(name) => name\n      case _ => {wrong}\n    }}\n",
            function("jsonOptionalMember")
        ));
    }
    from.push_str("    ");
    for ((case, fields), name) in shape.cases.iter().zip(&cases) {
        let held: Vec<String> = fields
            .iter()
            .map(|field| format!("the_{}", field.name))
            .collect();
        let pattern = if held.is_empty() {
            (*case).to_owned()
        } else {
            format!("{case}({})", held.join(", "))
        };
        let written = if plain {
            format!("{text}(\"{name}\")")
        } else {
            members(
                Some(format!("\"type\": {text}(\"{name}\")")),
                fields,
                "the_",
            )
        };
        to.push_str(&format!("    case {pattern} => {written}\n"));
        let made = if fields.is_empty() {
            (*case).to_owned()
        } else {
            format!("{case}({})", read(fields))
        };
        from.push_str(&format!("if(name == \"{name}\") {made}\n    else "));
    }
    to.push_str("  }");
    from.push_str(&format!("{wrong}\n  }}"));
    (to, from)
}
