use std::{
    fs,
    path::PathBuf,
    process::{Command, Output},
    sync::atomic::{AtomicUsize, Ordering},
};
struct Sandbox(PathBuf);
impl Sandbox {
    fn git(&self, dir: &str, args: &[&str]) -> String {
        let result = Command::new("git")
            .current_dir(self.0.join(dir))
            .args([
                "-c",
                "user.name=Test",
                "-c",
                "user.email=test@example.org",
                "-c",
                "commit.gpgsign=false",
                "-c",
                "tag.gpgsign=false",
            ])
            .args(args)
            .output()
            .unwrap();
        assert!(result.status.success(), "{result:?}");
        String::from_utf8(result.stdout).unwrap().trim().to_owned()
    }

    fn release(&self, name: &str, version: &str, requirements: &str, body: &str) {
        self.write(&format!("{name}/klassic.toml"),&format!("[package]\nname = \"{name}\"\nversion = \"{version}\"\n[requires]\n{requirements}\n"));
        self.write(
            &format!("{name}/src/{name}.kl"),
            &format!("module {name}\n{body}\n"),
        );
        self.git(name, &["init", "-q"]);
        self.git(name, &["add", "."]);
        self.git(name, &["commit", "-qm", version]);
        self.git(name, &["tag", version]);
    }
    fn new() -> Self {
        static ID: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "klassic-project-{}-{}",
            std::process::id(),
            ID.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&path).unwrap();
        Self(path)
    }
    fn cli(&self, dir: &str, args: &[&str]) -> Output {
        Command::new(env!("CARGO_BIN_EXE_klassic"))
            .args(args)
            .current_dir(self.0.join(dir))
            .output()
            .unwrap()
    }
    fn ok(&self, dir: &str, args: &[&str]) -> String {
        let o = self.cli(dir, args);
        assert!(o.status.success(), "{args:?}: {o:?}");
        String::from_utf8(o.stdout).unwrap()
    }
    fn write(&self, path: &str, body: &str) {
        let file = self.0.join(path);
        fs::create_dir_all(file.parent().unwrap()).unwrap();
        fs::write(file, body).unwrap()
    }
    fn package(&self, name: &str, deps: &str) {
        self.write(
            &format!("{name}/klassic.toml"),
            &format!("[package]\nname = \"{name}\"\n[dependencies]\n{deps}\n"),
        );
        fs::create_dir_all(self.0.join(name).join("src")).unwrap();
    }
}
impl Drop for Sandbox {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

#[test]
fn new_run_test_build() {
    let t = Sandbox::new();
    t.ok(".", &["new", "demo"]);
    assert_eq!(t.ok("demo", &["run"]), "Hello, Klassic!\n");
    assert!(t.ok("demo", &["test"]).contains("1 passed, 0 failed"));
    t.ok("demo", &["build"]);
    let bin =
        t.0.join("demo/build")
            .join(format!("demo{}", std::env::consts::EXE_SUFFIX));
    let o = Command::new(bin).output().unwrap();
    assert!(o.status.success(), "{o:?}");
    assert_eq!(o.stdout, b"Hello, Klassic!\n");
    t.write("demo/src/main.kl", "println(42)");
    assert!(!t.cli(".", &["new", "demo"]).status.success());
    assert_eq!(t.ok("demo", &["run"]), "42\n");
}
#[test]
fn help_lists_release_commands_outside_a_project() {
    let t = Sandbox::new();
    let help = t.ok(".", &["--help"]);
    assert_eq!(help, t.ok(".", &["-h"]));
    for command in [
        "api check",
        "api diff",
        "fetch --locked",
        "outdated",
        "update <name>",
    ] {
        assert!(help.contains(command));
    }
}

#[test]
fn api_check_uses_inferred_types_without_executing_initializers() {
    let t = Sandbox::new();
    let version = |dir: &str, v: &str| {
        t.write(
            &format!("{dir}/klassic.toml"),
            &format!("[package]\nname = \"calc\"\nversion = \"{v}\"\n"),
        )
    };
    version("old", "1.2.3");
    version("new", "1.2.4");
    for dir in ["old", "new"] {
        t.write(
            &format!("{dir}/src/base.kl"),
            "module base\ndef twice(x: Int) = x * 2\nassert(false)",
        );
    }
    t.write(
        "old/src/lib/utils.kl",
        "module lib.utils\nimport base.{twice}\ndef scale(x: Int) = twice(x)\nval unit = 42",
    );
    t.write("new/src/lib/utils.kl","module lib.utils\nimport base.{twice}\n// comment\ndef scale(y: Int) = twice(y) + 1\nval unit = 8");
    let check = ["api", "check", "../old"];
    assert!(t.ok("new", &check).contains("API: unchanged"));
    t.write(
        "new/src/lib/utils.kl",
        "module lib.utils\ndef scale(x: Int) = x\nval unit = 0\ndef extra() = true",
    );
    let error = t.cli("new", &check);
    assert!(
        !error.status.success() && String::from_utf8_lossy(&error.stderr).contains("minor"),
        "{error:?}"
    );
    version("new", "1.3.0");
    assert!(t.ok("new", &check).contains("added lib.utils.extra"));
    t.write(
        "new/src/lib/utils.kl",
        "module lib.utils\ndef scale(x: Int) = \"changed\"",
    );
    let diff = t.ok("new", &["api", "diff", "../old"]);
    assert!(
        diff.contains("changed lib.utils.scale: def (Int) => Int -> def (Int) => String")
            && diff.contains("removed lib.utils.unit"),
        "{diff}"
    );
    let error = t.cli("new", &check);
    assert!(!error.status.success() && String::from_utf8_lossy(&error.stderr).contains("major"));
    version("new", "2.0.0");
    t.ok("new", &check);
    version("old", "0.2.3");
    version("new", "0.2.4");
    assert!(!t.cli("new", &check).status.success());
    version("new", "0.3.0");
    t.ok("new", &check);
    version("new", "0.3.0-beta.1");
    assert!(!t.cli("new", &check).status.success());
}

#[test]
fn api_diff_detects_data_shape_and_isolates_old_module_types() {
    let t = Sandbox::new();
    for dir in ["old", "new"] {
        t.package(dir, "");
    }
    t.write("new/klassic.toml", "[package]\nname = \"old\"");
    t.write(
        "old/src/model.kl",
        "module model\nrecord User {\nname: String\n}\nenum Mode {\ncase Basic\n}",
    );
    t.write(
        "new/src/model.kl",
        "module model\nrecord User {\nname: Int\n}\nenum Mode {\ncase Basic\ncase Pro\n}",
    );
    let diff = ["api", "diff", "../old"];
    let result = t.ok("new", &diff);
    assert!(
        result.contains("changed model.User") && result.contains("changed model.Mode"),
        "{result}"
    );
    t.write("new/src/model.kl", "module model\ndef make() = Basic");
    assert!(!t.cli("new", &diff).status.success());
    t.write("new/klassic.toml", "[package]\nname = \"other\"");
    t.write("new/src/model.kl", "module model\nval value = true");
    assert!(!t.cli("new", &diff).status.success());
}

#[test]
fn named_edits_keep_unrelated_pins_and_support_explicit_rollbacks() {
    let t = Sandbox::new();
    t.package("app", "");
    t.release("calc", "1.0.0", "", "def answer() = 41");
    let first = t.git("calc", &["rev-parse", "HEAD"]);
    t.release("label", "1.0.0", "", "val title = \"tag\"");
    let label = t.git("label", &["rev-parse", "HEAD"]);
    let index = format!(
        r#"format = 1
[packages.label]
git = "../label"
[packages.label.releases]
"1.0.0" = "{label}"
[packages.calc]
git = "../calc"
[packages.calc.releases]
"1.0.0" = "{first}"
"#
    );
    t.write("app/src/main.kl", "import calc.{answer}\nprintln(answer())");
    t.write("app/klassic.registry.toml", &index);
    t.ok("app", &["add", "calc", "--version", "^1"]);
    t.release("calc", "1.1.0", "", "def answer() = 42");
    let next = t.git("calc", &["rev-parse", "HEAD"]);
    t.write(
        "app/klassic.registry.toml",
        &format!("{index}\"1.1.0\" = \"{next}\"\n"),
    );
    t.ok("app", &["add", "label", "--version", "*"]);
    assert_eq!(t.ok("app", &["run"]), "41\n");
    t.ok("app", &["remove", "label"]);
    assert_eq!(t.ok("app", &["run"]), "41\n");
    t.ok("app", &["update", "calc"]);
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["update", "calc", "--version", "=1.0.0"]);
    assert_eq!(t.ok("app", &["run"]), "41\n");
    t.ok("app", &["lock", "--check"]);
}

#[test]
fn registry_releases_resolve_by_name_and_restore_without_the_index() {
    let t = Sandbox::new();
    t.package("app", "");
    t.release("corelib", "1.2.0", "", "def baseValue() = 21");
    let base = t.git("corelib", &["rev-parse", "HEAD"]);
    t.release(
        "report",
        "1.0.0",
        "corelib = \"^1\"",
        "import corelib.{baseValue}\ndef reportValue() = baseValue() * 2",
    );
    let report = t.git("report", &["rev-parse", "HEAD"]);
    let generated = t.ok("app", &["registry", "entry", "../report", "1.0.0"]);
    assert!(
        generated.contains(&report) && generated.contains("[packages.report.releases]"),
        "{generated}"
    );
    t.write("app/klassic.registry.toml", &generated);
    t.ok("app", &["registry", "check"]);
    let before = fs::read(t.0.join("app/klassic.toml")).unwrap();
    let missing = t.cli("app", &["add", "report", "--version", "^1"]);
    assert!(
        !missing.status.success() && String::from_utf8_lossy(&missing.stderr).contains("corelib"),
        "{missing:?}"
    );
    assert_eq!(before, fs::read(t.0.join("app/klassic.toml")).unwrap());
    fs::rename(
        t.0.join("app/klassic.registry.toml"),
        t.0.join("handwritten.toml"),
    )
    .unwrap();
    let catalog = format!(
        r#"format = 1
[packages.corelib]
git = "../corelib"
[packages.corelib.releases]
"1.2.0" = "{base}"
[packages.report]
git = "../report"
description = "Calculate customer totals"
[packages.report.releases]
"1.0.0" = "{report}"
"2.0.0-beta.1" = "{report}"
"#
    );
    t.write("catalog/klassic.registry.toml", &catalog);
    t.git("catalog", &["init", "-q"]);
    t.git("catalog", &["add", "."]);
    t.git("catalog", &["commit", "-qm", "initial catalog"]);
    let sync = ["registry", "sync", "../catalog"];
    t.ok("app", &sync);
    assert!(
        t.ok("app", &["registry", "check"])
            .contains("2 packages, 3 releases")
    );
    assert_eq!(
        t.ok("app", &["search", "CUSTOMER"]).trim(),
        "report\t1.0.0\tCalculate customer totals"
    );
    assert!(t.ok("app", &["info", "report"]).contains(&report));
    t.release("corelib", "1.9.0", "", "def baseValue() = 999");
    t.write(
        "app/src/main.kl",
        "import report.{reportValue}\nprintln(reportValue())",
    );
    t.ok("app", &["add", "report", "--version", "^1"]);
    assert_eq!(t.ok("app", &["run"]), "42\n");
    assert!(
        t.ok("app", &["outdated"])
            .contains("corelib\t1.2.0\t1.2.0\t1.2.0")
    );
    assert!(
        !t.cli("app", &["add", "report", "--version", "^1"])
            .status
            .success()
    );
    let snapshot = fs::read(t.0.join("app/klassic.registry.toml")).unwrap();
    t.write(
        "catalog/klassic.registry.toml",
        &catalog.replace(&base, &report),
    );
    t.git("catalog", &["commit", "-qam", "rewrite"]);
    let changed = t.cli("app", &sync);
    assert!(
        !changed.status.success()
            && String::from_utf8_lossy(&changed.stderr).contains("changed commits"),
        "{changed:?}"
    );
    assert_eq!(
        snapshot,
        fs::read(t.0.join("app/klassic.registry.toml")).unwrap()
    );
    t.write(
        "catalog/klassic.registry.toml",
        &catalog.replace(
            "[packages.corelib]",
            "[packages.corelib]\nyanked = [\"1.2.0\"]",
        ),
    );
    t.git("catalog", &["commit", "-qam", "yank broken release"]);
    t.ok("app", &sync);
    assert!(t.ok("app", &["info", "corelib"]).contains("yanked"));
    assert!(t.ok("app", &["search", "corelib"]).is_empty());
    assert!(!t.cli("app", &["resolve"]).status.success());
    t.ok("app", &["lock", "--check"]);
    let local_edit =
        fs::read_to_string(t.0.join("app/klassic.registry.toml")).unwrap() + "\n# local change\n";
    t.write("app/klassic.registry.toml", &local_edit);
    assert!(!t.cli("app", &sync).status.success());
    assert_eq!(
        fs::read_to_string(t.0.join("app/klassic.registry.toml")).unwrap(),
        local_edit
    );
    for file in ["klassic.toml", "klassic.lock", "src/main.kl"] {
        t.write(
            &format!("fresh/{file}"),
            &fs::read_to_string(t.0.join("app").join(file)).unwrap(),
        );
    }
    t.ok("fresh", &["fetch", "--locked"]);
    assert_eq!(t.ok("fresh", &["run"]), "42\n");
    t.ok("app", &["remove", "report"]);
    let lock = fs::read_to_string(t.0.join("app/klassic.lock")).unwrap();
    assert!(!lock.contains("packages.report") && !lock.contains("packages.corelib"));
}

#[test]
fn resolution_uses_only_root_sources_and_rejects_cycles() {
    let t = Sandbox::new();
    t.release(
        "alpha",
        "1.0.0",
        "beta = \"^1\"\n[sources]\nbeta = \"../beta\"",
        "val a = 1",
    );
    t.release("beta", "1.0.0", "alpha = \"^1\"", "val b = 2");
    let manifest =
        "[package]\nname = \"demo\"\n[requires]\nalpha = \"*\"\n[sources]\nalpha = \"../alpha\"\n";
    t.write("demo/src/main.kl", "println(1)");
    t.write("demo/klassic.toml", manifest);
    let missing = t.cli("demo", &["resolve"]);
    assert!(
        !missing.status.success()
            && String::from_utf8_lossy(&missing.stderr)
                .contains("missing [sources] entry for beta"),
        "{missing:?}"
    );
    t.write(
        "demo/klassic.toml",
        &format!("{manifest}beta = \"../beta\"\n"),
    );
    let cycle = t.cli("demo", &["resolve"]);
    assert!(
        !cycle.status.success()
            && String::from_utf8_lossy(&cycle.stderr).contains("alpha -> beta -> alpha"),
        "{cycle:?}"
    );
    assert!(!t.0.join("demo/klassic.lock").exists());
    assert!(!t.0.join("demo/packages").exists());
}

#[test]
fn local_version_can_satisfy_shared_ranges_without_git() {
    let t = Sandbox::new();
    t.package(
        "tool",
        "shared = \"../shared\"\n[requires]\nshared = \"~0.2\"",
    );
    t.write(
        "tool/src/main.kl",
        "import shared.{number}\nprintln(number)",
    );
    t.write("shared/src/shared.kl", "module shared\nval number = 42");
    let version = |v: &str| {
        t.write(
            "shared/klassic.toml",
            &format!("[package]\nname = \"shared\"\nversion = \"{v}\""),
        )
    };
    version("0.2.1");
    t.ok("tool", &["resolve"]);
    assert_eq!(t.ok("tool", &["run"]), "42\n");
    version("0.2.2");
    assert!(!t.cli("tool", &["lock", "--check"]).status.success());
    version("0.3.0");
    let err = t.cli("tool", &["resolve"]);
    assert!(
        !err.status.success()
            && String::from_utf8_lossy(&err.stderr).contains("tool requires shared ~0.2"),
        "{err:?}"
    );
}

#[test]
fn shared_requirements_backtrack_restore_and_report_conflicting_parents() {
    let t = Sandbox::new();
    for (v, n) in [("1.1.0", 10), ("1.3.0", 21), ("2.0.0", 30)] {
        t.release("shared", v, "", &format!("def getValue() = {n}"));
    }
    let left = "import shared.{getValue}\ndef fromLeft() = getValue()";
    // The library's own generated choices are intentionally absent at
    // publication. Only its requirements should reach the application.
    t.release("left", "1.0.0", "shared = \"^1.2\"\n[dependencies]\nshared = { git = \"../other\", version = \"^1.2\", path = \"packages/missing/shared\", resolved = true }", left);
    t.release("left", "1.1.0", "shared = \"^2\"", left);
    t.release(
        "right",
        "1.0.0",
        "shared = \"~1.3\"",
        "import shared.{getValue}\ndef fromRight() = getValue()",
    );
    let manifest = r#"[package]
name = "app"
[sources]
left = "../left"
right = "../right"
shared = "../shared"
[requires]
left = "^1"
right = "^1"
"#;
    let app = "import left.{fromLeft}\nimport right.{fromRight}\nprintln(fromLeft() + fromRight())";
    t.write("app/klassic.toml", manifest);
    t.write("app/src/main.kl", app);
    assert!(!t.cli("app", &["run"]).status.success());
    let output = t.ok("app", &["resolve"]);
    assert!(
        output.contains("Selected left 1.0.0") && output.contains("Selected shared 1.3.0"),
        "{output}"
    );
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["lock", "--check"]);
    let read = |name: &str| fs::read_to_string(t.0.join("app").join(name)).unwrap();
    let locked = read("klassic.lock");
    let resolved = read("klassic.toml");
    assert_eq!(locked.matches("[packages.shared]").count(), 1);
    t.ok("app", &["resolve"]);
    assert_eq!(read("klassic.lock"), locked);
    assert_eq!(read("klassic.toml"), resolved);
    assert!(!t.cli("app", &["remove", "shared"]).status.success());
    assert!(!t.cli("app", &["update", "shared"]).status.success());
    let conflict = resolved.replace("left = \"^1\"", "left = \"=1.1.0\"");
    t.write("app/klassic.toml", &conflict);
    assert!(!t.cli("app", &["check"]).status.success());
    let error = t.cli("app", &["resolve"]);
    let diagnostic = String::from_utf8_lossy(&error.stderr);
    assert!(
        !error.status.success()
            && diagnostic.contains("left@1.1.0 requires shared ^2")
            && diagnostic.contains("right@1.0.0 requires shared ~1.3"),
        "{error:?}"
    );
    assert_eq!(read("klassic.lock"), locked);
    assert_eq!(read("klassic.toml"), conflict);
    t.write("fresh/klassic.toml", &resolved);
    t.write("fresh/klassic.lock", &locked);
    t.write("fresh/src/main.kl", app);
    t.ok("fresh", &["fetch", "--locked"]);
    t.ok("fresh", &["build", "-o", "answer.exe"]);
    assert_eq!(
        Command::new(t.0.join("fresh/answer.exe"))
            .output()
            .unwrap()
            .stdout,
        b"42\n"
    );
    t.ok("fresh", &["vendor"]);
    t.ok("fresh", &["lock", "--check"]);
    assert_eq!(t.ok("fresh", &["run"]), "42\n");
    t.write(
        "app/klassic.toml",
        &resolved.replace("right = \"^1\"", "right = \"^1\"\nshared = \"*\""),
    );
    t.ok("app", &["resolve"]);
    t.ok("app", &["lock", "--check"]);
    t.write("app/klassic.toml", &resolved);
    t.write("app/klassic.lock", &locked);
    t.git("shared", &["checkout", "-q", "--detach", "1.3.0"]);
    t.write("shared/src/shared.kl", "module shared\ndef getValue() = 99");
    t.git("shared", &["commit", "-qam", "replace release"]);
    t.git("shared", &["tag", "-f", "1.3.0", "HEAD"]);
    let moved = t.cli("app", &["resolve"]);
    assert!(
        !moved.status.success()
            && String::from_utf8_lossy(&moved.stderr).contains("moved to a different commit"),
        "{moved:?}"
    );
    assert_eq!(read("klassic.lock"), locked);
}

#[test]
fn git_release_resolution_pins_a_portable_offline_graph() {
    let t = Sandbox::new();
    t.package("repo", "base = \"vendor/base\"");
    t.package("app", "");
    t.write(
        "repo/vendor/base/klassic.toml",
        "[package]\nname = \"base\"\n",
    );
    t.write(
        "repo/vendor/base/src/base.kl",
        "module base\ndef double(x: Int): Int = x * 2",
    );
    t.write(
        "app/src/main.kl",
        "import answer.{answerOf}\nprintln(answerOf())",
    );
    let git = |args: &[&str]| t.git("repo", args);
    git(&["init", "-q"]);
    let mut expected = String::new();
    for (tag, n) in [
        ("v1.2.0", 10),
        ("1.10.0", 21),
        ("v1.11.0-beta.1", 22),
        ("v2.0.0", 23),
    ] {
        t.write(
            "repo/src/answer.kl",
            &format!("module answer\nimport base.{{double}}\ndef answerOf(): Int = double({n})"),
        );
        git(&["add", "."]);
        git(&["commit", "-qm", tag]);
        git(&["tag", "-a", tag, "-m", tag]);
        if n == 21 {
            expected = git(&["rev-parse", "HEAD"]);
        }
    }
    t.write(
        "repo/klassic.toml",
        "[package]\nname = \"repo\"\nversion = \"3.0.1\"\n",
    );
    git(&["commit", "-qam", "wrong version"]);
    git(&["tag", "v3.0.0"]);
    t.write(
        "repo/klassic.toml",
        "[package]\nname = \"repo\"\n[dependencies]\nbase = \"../\"\n",
    );
    git(&["commit", "-qam", "external dependency"]);
    git(&["tag", "4.0.0"]);
    let add = |version: &str| t.cli("app", &["add", "--git", "../repo", "--version", version]);
    let manifest = t.0.join("app/klassic.toml");
    let original = fs::read(&manifest).unwrap();
    for (bad, reason) in [
        ("invalid", "invalid version requirement"),
        (">=5", "no Git release tag"),
        ("=3.0.0", "package.version does not match"),
        ("=4.0.0", "outside Git repository"),
    ] {
        let error = add(bad);
        assert!(
            !error.status.success() && String::from_utf8_lossy(&error.stderr).contains(reason),
            "{error:?}"
        );
        assert_eq!(fs::read(&manifest).unwrap(), original);
    }
    assert!(!t.0.join("app/packages").exists());
    let added = add("^1.2");
    assert!(added.status.success(), "{added:?}");
    assert!(fs::read_to_string(&manifest).unwrap().contains(&expected));
    assert!(!add("=2.0.0").status.success());
    t.ok("app", &["lock"]);
    let lock = fs::read_to_string(t.0.join("app/klassic.lock")).unwrap();
    assert!(
        lock.contains("version = \"1.10.0\"") && lock.contains(&expected),
        "{lock}"
    );
    // Publish a newer, compatible release after the first checkout was locked.
    t.write(
        "repo/klassic.toml",
        "[package]\nname = \"repo\"\n[dependencies]\nbase = \"vendor/base\"\n",
    );
    t.write(
        "repo/src/answer.kl",
        "module answer\ndef answerOf(): Int = 99",
    );
    git(&["commit", "-qam", "next release"]);
    git(&["tag", "1.12.0"]);
    let original_manifest = fs::read_to_string(&manifest).unwrap();
    t.write("fresh/klassic.toml", &original_manifest);
    t.write("fresh/klassic.lock", &lock);
    t.write(
        "fresh/src/main.kl",
        "import answer.{answerOf}\nprintln(answerOf())",
    );
    t.write(
        "fresh/klassic.lock",
        &lock.replacen("sha256 = \"", "sha256 = \"bad", 1),
    );
    let bad = t.cli("fresh", &["fetch", "--locked"]);
    assert!(
        !bad.status.success()
            && String::from_utf8_lossy(&bad.stderr).contains("source hash mismatch"),
        "{bad:?}"
    );
    assert!(!t.0.join("fresh/packages").exists());
    t.write("fresh/klassic.lock", &lock);
    t.ok("fresh", &["fetch", "--locked"]);
    assert_eq!(t.ok("fresh", &["run"]), "42\n");
    assert_eq!(
        fs::read_to_string(t.0.join("fresh/klassic.lock")).unwrap(),
        lock
    );
    assert!(
        t.ok("fresh", &["outdated"])
            .contains("repo\t1.10.0\t1.12.0\t4.0.0")
    );
    t.ok("fresh", &["update", "repo"]);
    assert_eq!(t.ok("fresh", &["run"]), "99\n");
    t.ok("fresh", &["lock", "--check"]);
    let updated = fs::read_to_string(t.0.join("fresh/klassic.lock")).unwrap();
    assert!(updated.contains("version = \"1.12.0\""));
    assert!(
        !t.cli("fresh", &["update", "repo", "--version", "^9"])
            .status
            .success()
    );
    assert_eq!(
        fs::read_to_string(t.0.join("fresh/klassic.lock")).unwrap(),
        updated
    );
    t.ok("fresh", &["update", "repo", "--version", "=2.0.0"]);
    assert_eq!(t.ok("fresh", &["run"]), "46\n");
    t.ok("fresh", &["lock", "--check"]);
    t.ok("fresh", &["update", "repo", "--version", "=1.10.0"]);
    assert_eq!(t.ok("fresh", &["run"]), "42\n");
    git(&["tag", "-f", "1.10.0", "HEAD"]);
    let moved = t.cli("fresh", &["update", "repo"]);
    assert!(
        !moved.status.success()
            && String::from_utf8_lossy(&moved.stderr).contains("moved to a different commit"),
        "{moved:?}"
    );
    assert_eq!(t.ok("fresh", &["run"]), "42\n");
    fs::rename(t.0.join("repo"), t.0.join("offline")).unwrap();
    t.ok("fresh", &["fetch", "--locked"]);
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["vendor"]);
    fs::rename(t.0.join("app/packages"), t.0.join("detached")).unwrap();
    t.ok("app", &["lock", "--check"]);
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["build", "-o", "answer.exe"]);
    assert_eq!(
        Command::new(t.0.join("app/answer.exe"))
            .output()
            .unwrap()
            .stdout,
        b"42\n"
    );
}

#[test]
fn cli_options_and_separator_match_in_scripts_and_executables() {
    let t = Sandbox::new();
    t.package("app", "");
    t.write(
        "app/src/main.kl",
        r#"import std.cli.{hasSwitch, optionOr, afterSeparator}
val argv = CommandLine#args()
println(hasSwitch(argv, "--verbose"))
println(optionOr(argv, "--out", "default"))
println(join(afterSeparator(argv), "|"))"#,
    );
    t.ok("app", &["build", "-o", "args.exe"]);
    for (args, expected) in [
        (vec![], "false\ndefault\n\n"),
        (vec!["--out", "--verbose"], "true\ndefault\n\n"),
        (vec!["--out="], "false\n\n\n"),
        (
            vec!["--out=a=b", "--", "--verbose"],
            "false\na=b\n--verbose\n",
        ),
        (
            vec!["--verbose", "--out", "two words", "--", "--x", "abc"],
            "true\ntwo words\n--x|abc\n",
        ),
        (
            vec!["--other", "--", "--out=abc"],
            "false\ndefault\n--out=abc\n",
        ),
    ] {
        let mut script = vec!["run", "--"];
        script.extend_from_slice(&args);
        assert_eq!(t.ok("app", &script), expected);
        let output = Command::new(t.0.join("app/args.exe"))
            .args(&args)
            .output()
            .unwrap();
        assert!(output.status.success(), "{args:?}: {output:?}");
        assert_eq!(output.stdout, expected.as_bytes(), "{args:?}");
    }
}

#[test]
fn vendored_graph_runs_without_originals_and_preserves_lock() {
    let t = Sandbox::new();
    t.package("app", "middle = \"../middle\" # direct");
    t.package("middle", "base = \"../base\"");
    t.package("base", "");
    t.write(
        "base/src/lib/base.kl",
        "module lib.base\ndef twice(x: Int): Int = x * 2\n",
    );
    t.write("base/LICENSE.md", "example license");
    t.write("base/src/private.txt", "not source");
    t.write(
        "middle/src/answer.kl",
        "module answer\nimport lib.base.{twice}\ndef answerOf(n: Int): Int = twice(n)",
    );
    t.write(
        "app/src/main.kl",
        "import answer.{answerOf}\nprintln(answerOf(21))",
    );
    assert!(!t.cli("app", &["lock", "--check"]).status.success());
    t.ok("app", &["lock"]);
    let lock = fs::read_to_string(t.0.join("app/klassic.lock")).unwrap();
    assert!(lock.contains("[packages.base]"));
    assert!(!lock.contains("../"));
    t.ok("app", &["vendor"]);
    assert!(
        fs::read_to_string(t.0.join("app/klassic.toml"))
            .unwrap()
            .contains("# direct")
    );
    assert!(t.0.join("app/vendor/base/LICENSE.md").is_file());
    assert!(!t.0.join("app/vendor/base/src/private.txt").exists());
    fs::rename(t.0.join("middle"), t.0.join("gone-middle")).unwrap();
    fs::rename(t.0.join("base"), t.0.join("gone-base")).unwrap();
    t.ok("app", &["lock", "--check"]);
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["build", "-o", "result.exe"]);
    assert_eq!(
        Command::new(t.0.join("app/result.exe"))
            .output()
            .unwrap()
            .stdout,
        b"42\n"
    );
    t.write(
        "app/vendor/base/src/lib/base.kl",
        "module lib.base\r\ndef twice(x: Int): Int = x * 2\r\n",
    );
    t.write("app/src/main.kl", "println(12)");
    t.ok("app", &["lock", "--check"]);
    t.write("app/vendor/base/src/new.kl", "module newModule");
    assert!(!t.cli("app", &["lock", "--check"]).status.success());
    assert_eq!(
        fs::read_to_string(t.0.join("app/klassic.lock")).unwrap(),
        lock
    );
    t.ok("app", &["lock"]);
    t.ok("app", &["lock", "--check"]);
    t.write("app/vendor/base/src/new.kl", "module changed");
    assert!(!t.cli("app", &["lock", "--check"]).status.success());
}

#[test]
fn vendor_never_replaces_an_existing_directory() {
    let t = Sandbox::new();
    t.package("app", "tools = \"../tools\"");
    t.package("tools", "");
    t.write("app/vendor/tools/src/test.kl", "existing");
    let manifest = t.0.join("app/klassic.toml");
    let before = fs::read(&manifest).unwrap();
    assert!(!t.cli("app", &["vendor"]).status.success());
    assert_eq!(fs::read(manifest).unwrap(), before);
    assert_eq!(
        fs::read_to_string(t.0.join("app/vendor/tools/src/test.kl")).unwrap(),
        "existing"
    );
}

#[test]
fn transitive_local_dependencies_work_from_tests_and_native() {
    let t = Sandbox::new();
    t.package("app", "middle = \"../middle\"");
    t.package("middle", "base = \"../base\"");
    t.package("base", "");
    t.write(
        "base/src/lib/base.kl",
        "module lib.base\ndef twice(x: Int): Int = x * 2",
    );
    t.write(
        "middle/src/answer.kl",
        "module answer\nimport\tlib.base.{twice}\ndef answerOf(n: Int): Int = twice(n)",
    );
    t.write(
        "app/src/main.kl",
        "import answer.{answerOf}\nprintln(answerOf(21))",
    );
    t.write(
        "app/tests/sub/answer.kl",
        "import answer.{answerOf}\nassert(answerOf(21) == 42)",
    );
    assert_eq!(t.ok("app", &["run"]), "42\n");
    t.ok("app", &["test"]);
    t.ok("app", &["build", "-o", "answer.exe"]);
    let o = Command::new(t.0.join("app/answer.exe")).output().unwrap();
    assert_eq!(o.stdout, b"42\n");
    t.write(
        "app/src/answer.kl",
        "module answer\ndef answerOf(n: Int): Int = n",
    );
    let o = t.cli("app", &["run"]);
    assert!(
        !o.status.success()
            && String::from_utf8_lossy(&o.stderr).contains("ambiguous module answer"),
        "{o:?}"
    );
}
#[test]
fn rejects_missing_malformed_and_cyclic_dependencies() {
    let t = Sandbox::new();
    t.package("app", "dep = \"../dep\"");
    for message in [
        "dep",
        "dependency cycle",
        "expected package dep",
        "dependency dep",
    ] {
        let o = t.cli("app", &["run"]);
        assert!(
            !o.status.success() && String::from_utf8_lossy(&o.stderr).contains(message),
            "{o:?}"
        );
        match message {
            "dep" => t.package("dep", "app = \"../app\""),
            "dependency cycle" => t.write("dep/klassic.toml", "[package]\nname = \"different\""),
            _ => t.package("app", "dep = 1"),
        }
    }
}
#[test]
fn tests_are_isolated_and_failures_reach_ci() {
    let t = Sandbox::new();
    t.package("app", "");
    t.write(
        "app/tests/a.kl",
        "import std.test.{expectTrue}\nexpectTrue(\"bad\",false)",
    );
    t.write("app/tests/b.kl", "assert(false)");
    t.write("app/tests/c.kl", "assert(true)");
    let o = t.cli("app", &["test"]);
    assert!(!o.status.success());
    assert!(
        String::from_utf8_lossy(&o.stdout).contains("1 passed, 2 failed"),
        "{o:?}"
    );
    assert!(String::from_utf8_lossy(&o.stderr).contains("[FAIL] bad"));
}

#[test]
fn csv_preserves_quoted_fields_and_reports_invalid_input() {
    let t = Sandbox::new();
    t.write(
        "data.csv",
        "name,value\r\nAlice,\"one,two\"\nBob,\"line\nbreak\"\nquote,\"a\"\"b\"\n,\n末尾,",
    );
    t.write(
        "csv.kl",
        r#"import std.csv.{parseCsv,writeCsv}
import std.file.{readAll}
def show(text: String): String = parseCsv(text) match {
 case Ok(r) => writeCsv(r)
 case Err(e) => "error: " + e
}
println(show(readAll("data.csv")))
println(show("\"unfinished"))
println(show("\"closed\"oops"))
println(show("bad\"quote"))
println(show(""))
"#,
    );
    let expected = "name,value\r\nAlice,\"one,two\"\r\nBob,\"line\nbreak\"\r\nquote,\"a\"\"b\"\r\n\"\",\"\"\r\n末尾,\"\"\r\n\nerror: unterminated quoted field at position 11\nerror: unexpected character after closing quote at position 8\nerror: quote in unquoted field at position 3\n\n";
    assert_eq!(t.ok(".", &["csv.kl"]), expected);
    t.ok(".", &["build", "csv.kl", "-o", "csv.exe"]);
    let o = Command::new(t.0.join("csv.exe"))
        .current_dir(&t.0)
        .output()
        .unwrap();
    assert!(o.status.success(), "{o:?}");
    assert_eq!(String::from_utf8(o.stdout).unwrap(), expected);
}

#[test]
fn check_does_not_execute_the_entry_point_or_imports() {
    let t = Sandbox::new();
    t.package("app", "");
    t.write(
        "app/src/tools.kl",
        "module tools\nval enabled = true\nprintln(555)",
    );
    t.write(
        "app/src/main.kl",
        "import tools.{enabled}\nprintln(enabled)\nassert(false)",
    );
    assert!(t.ok("app", &["check"]).is_empty());
    assert!(t.ok(".", &["check", "app/src/main.kl"]).is_empty());
    t.write(
        "app/src/main.kl",
        "import tools.{enabled}\nif(enabled) 1 else false",
    );
    let o = t.cli("app", &["check"]);
    assert!(!o.status.success(), "{o:?}");
    assert!(
        String::from_utf8_lossy(&o.stderr).contains("main.kl"),
        "{o:?}"
    );
}

#[test]
fn a_generated_library_can_be_consumed_locally() {
    let t = Sandbox::new();
    t.ok(".", &["new", "--lib", "my-tools"]);
    t.ok("my-tools", &["check"]);
    t.ok("my-tools", &["test"]);
    t.ok("my-tools", &["test", "--native"]);
    t.ok(".", &["new", "app"]);
    t.ok("app", &["add", "../my-tools"]);
    // These book snippets require the two projects from the tutorial.
    let guide = include_str!("../docs/book/src/getting-started/projects.md");
    let snippets: Vec<_> = guide
        .split("```klassic,norun")
        .skip(1)
        .map(|s| s.split_once("```").unwrap().0.trim())
        .collect();
    assert_eq!(snippets.len(), 2);
    t.write("app/src/main.kl", snippets[0]);
    t.write("app/tests/greeting_test.kl", snippets[1]);
    t.ok("app", &["test"]);
    t.ok("app", &["test", "--native"]);
    t.ok("app", &["check"]);
    assert_eq!(t.ok("app", &["run"]), "Hello, Ada!\n");
}

#[test]
fn edit_dependencies_preserves_comments_and_rejects_cycles_before_writing() {
    let t = Sandbox::new();
    t.ok(".", &["new", "--lib", "tools"]);
    t.ok(".", &["new", "demo"]);
    t.write(
        "demo/klassic.toml",
        "# my package\n[package]\nname = \"demo\"\n",
    );
    t.ok("demo", &["add", "../tools"]);
    t.write(
        "demo/src/main.kl",
        "import lib_tools.{hello}\nprintln(hello(\"world\"))",
    );
    assert_eq!(t.ok("demo", &["run"]), "Hello, world!\n");
    let manifest = |name: &str| fs::read_to_string(t.0.join(name).join("klassic.toml")).unwrap();
    let before = manifest("tools");
    assert!(!t.cli("tools", &["add", "../demo"]).status.success());
    assert_eq!(manifest("tools"), before);
    assert!(!t.cli("demo", &["add", "../tools"]).status.success());
    t.ok("demo", &["remove", "tools"]);
    assert!(manifest("demo").starts_with("# my package"));
    assert!(!t.cli("demo", &["check"]).status.success());
}

#[test]
fn csv_cells_distinguish_empty_from_missing() {
    let t = Sandbox::new();
    t.write(
        "cell.kl",
        r#"import std.csv.{parseCsv,csvCell}
def cell(table: CsvRows, r: Int, c: Int): String = csvCell(table,r,c) match {
  case Ok(v) => "[" + v + "]"
  case Err(_) => "missing"
}
println(parseCsv("n,v\n1,") match {
  case Ok(t) => cell(t,0,1) + cell(t,1,1) + cell(t,2,0) + cell(t,1,-1)
  case Err(e) => e
})
"#,
    );
    assert_eq!(t.ok(".", &["check", "cell.kl"]), "");
    let expected = "[v][]missingmissing\n";
    assert_eq!(t.ok(".", &["cell.kl"]), expected);
    t.ok(".", &["build", "cell.kl", "-o", "cell.exe"]);
    let o = Command::new(t.0.join("cell.exe")).output().unwrap();
    assert!(o.status.success(), "{o:?}");
    assert_eq!(String::from_utf8(o.stdout).unwrap(), expected);
}

#[test]
fn native_tests_never_execute_stale_builds() {
    let t = Sandbox::new();
    t.ok(".", &["new", "demo"]);
    t.ok("demo", &["test", "--native"]);
    t.write("demo/tests/greeting_test.kl", "val x =");
    t.write(
        "demo/tests/failing.kl",
        "import std.test.{expectTrue}\nexpectTrue(\"example\",false)",
    );
    let o = t.cli("demo", &["test", "--native"]);
    assert!(!o.status.success(), "{o:?}");
    assert!(
        String::from_utf8_lossy(&o.stdout).contains("0 passed, 2 failed"),
        "{o:?}"
    );
    assert!(
        String::from_utf8_lossy(&o.stderr).contains("[FAIL] example"),
        "{o:?}"
    );
}

#[test]
fn docs_list_bundled_modules_and_show_declarations_without_execution() {
    let t = Sandbox::new();
    let list = t.ok(".", &["doc"]);
    assert!(list.lines().any(|line| line == "std.csv"));
    for module in list.lines() {
        let docs = t.ok(".", &["doc", module]);
        assert!(docs.contains(&format!("module {module}")), "{docs}");
    }
    t.package("app", "");
    t.write(
        "app/src/util.kl",
        "module util\ndef apply(f: (Int) => Int, x: Int): Int = f(x)\nassert(false)",
    );
    let docs = t.ok("app", &["doc", "util"]);
    assert!(
        docs.contains("def apply(f: (Int) => Int, x: Int): Int"),
        "{docs}"
    );
    assert!(!docs.contains("assert") && !docs.contains("f(x)"));
    assert!(!t.cli("app", &["doc", "std.nonexistent"]).status.success());
}
