//! The CLI, documentation and migration see the same module API.
use std::fs;
use std::path::PathBuf;
use std::process::Command;

struct Project(PathBuf);

impl Project {
    fn new(case: &str) -> Self {
        let dir =
            std::env::temp_dir().join(format!("klassic-export-{case}-{}", std::process::id()));
        fs::create_dir(&dir).unwrap();
        Self(dir)
    }

    fn put(&self, name: &str, text: &str) {
        fs::write(self.0.join(name), text).unwrap();
    }

    fn run(&self, args: &[&str], succeeds: bool) -> (String, String) {
        let out = Command::new(env!("CARGO_BIN_EXE_klassic"))
            .current_dir(&self.0)
            .args(args)
            .output()
            .unwrap();
        let stdout = String::from_utf8_lossy(&out.stdout).replace("\r\n", "\n");
        let stderr = String::from_utf8_lossy(&out.stderr).replace("\r\n", "\n");
        assert_eq!(
            out.status.success(),
            succeeds,
            "{args:?}\n{stdout}\n{stderr}"
        );
        (stdout, stderr)
    }
}

impl Drop for Project {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn exports_share_module_scope_and_docs_only_show_the_public_api() {
    let p = Project::new("surface");
    p.put(
        "shop.kl",
        r#"module shop
val rate = 8
def tax(amount) = amount * rate / 100
record Internal { number: Int }
extension (this: Int) { def secretMethod() = this }
export {
  // Amount including tax.
  def total(amount: Int): Int = amount + tax(amount)
  val currency: String = "JPY"
}
val local = total(100)
export def answer(): Int = local
"#,
    );
    p.put(
        "main.kl",
        "import shop as S\nprintln(S.answer())\nprintln(S#currency)\n",
    );
    assert_eq!(p.run(&["main.kl"], true).0, "108\nJPY\n");
    let doc = p.run(&["doc", "shop.kl"], true).0;
    for public in [
        "total(amount: Int): Int",
        "Amount including tax.",
        "currency: String",
        "answer(): Int",
    ] {
        assert!(doc.contains(public), "{public} missing from {doc}");
    }
    for hidden in [
        "def tax",
        "Internal",
        "secretMethod",
        "val local",
        "val rate",
    ] {
        assert!(!doc.contains(hidden), "{hidden} leaked into {doc}");
    }
}

#[test]
fn a_legacy_private_modifier_warns_and_an_unmarked_module_exports_nothing() {
    let p = Project::new("private");
    p.put(
        "closed.kl",
        "module closed\nprivate val rate = 10\ndef total(x) = rate * x\n",
    );
    let errors = p.run(&["check", "closed.kl"], true).1;
    assert!(
        errors.contains("2:1: warning: `private` is deprecated"),
        "{errors}"
    );
    p.put("main.kl", "import closed.{total}\nprintln(total(42))\n");
    assert!(
        p.run(&["check", "main.kl"], false)
            .1
            .contains("private to the module")
    );
    p.put("closed.kl", "def total(x) = x\n");
    assert!(
        p.run(&["check", "main.kl"], false)
            .1
            .contains("`module closed`")
    );
}

#[test]
fn migration_checks_all_signatures_before_writing_and_is_repeatable() {
    let p = Project::new("legacy");
    let old = "module math\r\nprivate val base = 2\r\n// public\r\ndef add(x: Int): Int = base + x\r\nval line: String = \"private def text\"\r\n";
    let main = "import math\nprintln(add(40))\n";
    p.put("math.kl", old);
    p.put("main.kl", main);
    p.put("other.kl", "module other\ndef lengthOf(s) = length(s)\n");
    let (_, errors) = p.run(&["migrate-exports", "."], false);
    assert!(errors.contains("No files changed"), "{errors}");
    assert_eq!(fs::read_to_string(p.0.join("math.kl")).unwrap(), old);
    p.put("other.kl", "module other\nprivate val secret = 0\n");
    p.run(&["migrate-exports", "."], true);
    assert_eq!(fs::read_to_string(p.0.join("main.kl")).unwrap(), main);
    let text = fs::read_to_string(p.0.join("math.kl")).unwrap();
    assert!(
        text.contains("export {\r\n") && text.contains("\"private def text\""),
        "{text}"
    );
    assert!(!text.contains("private val"));
    assert!(
        text.contains("export {\r\n  // public\r\n  def add"),
        "{text}"
    );
    assert_eq!(p.run(&["migrate-exports", "."], true).0, "");
    assert_eq!(p.run(&["main.kl"], true).0, "42\n");
}
