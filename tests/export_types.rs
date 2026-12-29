//! A hidden type, method or instance must stay local after module inlining.

use klassic_native::{NativeCompilerConfig, UserModuleSource, compile_program};

fn compile(source: &str, modules: &[(&str, &str)]) -> Result<(), String> {
    let modules: Vec<_> = modules
        .iter()
        .map(|(path, body)| UserModuleSource {
            path: path.to_string(),
            source: format!("module {path}\n{body}\n"),
            directory: Default::default(),
        })
        .collect();
    compile_program(
        "caller.kl",
        "",
        source,
        &modules,
        NativeCompilerConfig::default(),
    )
    .0
    .map(|_| ())
    .map_err(|error| error.to_string())
}

fn private(source: &str, modules: &[(&str, &str)], name: &str) {
    let error = compile(source, modules).expect_err(source);
    assert!(
        error.contains("private") && error.contains(name) && error.contains("export"),
        "{source}\n{error}"
    );
}

const TYPES: &str = r#"
record Secret { number: Int }
type Count = Int
enum Token { case Code(value: Int) }
export {
  def secret(): Secret = Secret { number = 1 }
  def count(): Count = 2
  def token(): Token = Code(3)
  def unpack(t: Token): Int = t match { case Code(n) => n }
}
"#;

#[test]
fn hidden_types_cross_boundaries_without_exposing_their_names() {
    let modules = [("vault", TYPES)];
    compile(
        "import vault\nprintln(unpack(token()) + count())\nprintln(secret())",
        &modules,
    )
    .unwrap();
    for (usage, name) in [
        ("val s: Secret = secret()", "Secret"),
        ("Secret { number = 3 }", "Secret"),
        ("#Secret(3)", "Secret"),
        ("val c: Count = 1", "Count"),
        ("val t: Token = token()", "Token"),
        ("Code(2)", "Code"),
        ("token() match { case Code(n) => n }", "Code"),
        (
            "secret() match { case Secret { number = n } => n }",
            "Secret",
        ),
    ] {
        private(&format!("import vault\n{usage}"), &modules, name);
    }
    for source in [
        "import vault.{Code}",
        "import vault as V\nV.Code(2)",
        "import vault as V\nV#Code(2)",
        "import vault\nvault#Code(2)",
    ] {
        private(source, &modules, "Code");
    }
}

#[test]
fn private_candidates_do_not_hide_public_types_and_cases() {
    let modules = [
        ("vault", TYPES),
        (
            "outer",
            "import vault\nexport def wrapped(): Int = unpack(token())",
        ),
        (
            "visible",
            "export enum Token { case Code(value: String) }\nexport type Count = String",
        ),
    ];
    private("import outer\nCode(3)", &modules[..2], "Code");
    compile("import outer\nimport visible\nval s: Count = \"text\"\nval t: Token = Code(s)\nprintln(wrapped())\nprintln(t)", &modules).unwrap();
}

#[test]
fn hidden_extensions_are_local_even_with_another_method_of_the_same_name() {
    let one = r#"
extension (this: Int) { def flavor(): Int = this + 1 }
export def inside(n: Int): Int = n.flavor()
"#;
    let modules = [
        ("one", one),
        ("two", "import one\nexport def ok(): Int = inside(41)"),
    ];
    compile("import two\nprintln(ok())", &modules).unwrap();
    private("import one\nprintln(4.flavor())", &modules[..1], "flavor");
    private("import two\nprintln(4.flavor())", &modules, "flavor");
    let public = "export extension (this: Int) { def flavor(): String = \"public\" }";
    compile(
        "import one\nimport other\nval s: String = 4.flavor()\nprintln(inside(4))\nprintln(s)",
        &[("one", one), ("other", public)],
    )
    .unwrap();
}

#[test]
fn hidden_classes_and_instances_are_local() {
    let class = r#"
typeclass Display<'a> where { describe: ('a) => String }
instance Display<Int> where { def describe(n: Int): String = "ok" }
export def render(n: Int): String = describe(n)
"#;
    compile("import one\nprintln(render(1))", &[("one", class)]).unwrap();
    private(
        "import one\ndef use<'a>(x: 'a): String where Display<'a> = \"x\"",
        &[("one", class)],
        "Display",
    );
    private(
        "import one\nprintln(describe(1))",
        &[("one", class)],
        "describe",
    );
    let visible = class.replace("typeclass", "export typeclass");
    compile("import one\nprintln(render(1))", &[("one", &visible)]).unwrap();
    private(
        "import one\nprintln(describe(1))",
        &[("one", &visible)],
        "Display",
    );
    let all = visible.replace("instance", "export instance");
    compile("import one\nprintln(describe(1))", &[("one", &all)]).unwrap();
}

#[test]
fn instance_visibility_applies_to_inferred_and_constrained_calls() {
    let module = r#"
export typeclass Zero<'a> where { zero: () => 'a }
instance Zero<Int> where { def zero(): Int = 0 }
export def inside(): Int = zero()
export def through<'a>(x: 'a): 'a where Zero<'a> = zero()
"#;
    compile("import one\nprintln(inside())", &[("one", module)]).unwrap();
    for call in [
        "val x: Int = zero()",
        "println(zero())",
        "println(through(2))",
    ] {
        private(&format!("import one\n{call}"), &[("one", module)], "Zero");
    }
}

#[test]
fn private_instances_in_separate_modules_do_not_compete() {
    let modules = [
        (
            "shared",
            "export typeclass Display<'a> where { describe: ('a) => String }",
        ),
        (
            "one",
            r#"import shared
instance Display<Int> where { def describe(n: Int): String = "first" }
export def first(n: Int): String = describe(n)"#,
        ),
        (
            "two",
            r#"import shared
instance Display<Int> where { def describe(n: Int): String = "second" }
export def second(n: Int): String = describe(n)"#,
        ),
    ];
    compile(
        "import one\nimport two\nprintln(first(1))\nprintln(second(2))",
        &modules,
    )
    .unwrap();
    private(
        "import one\nimport two\nimport shared\nprintln(describe(1))",
        &modules,
        "Display",
    );
}
