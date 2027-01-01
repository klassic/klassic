import unittest
import re
from pathlib import Path
from datetime import datetime, timezone

from ci_modules import checks
from ci_verification import REQUIRED, confirm, suite_for, verified_run


class VerificationTests(unittest.TestCase):
    def setUp(self):
        self.source = dict(id=17, repository_id=2, head_repository_id=2, head_sha="abc")
        self.artifact = dict(name="verified-full-tree", expired=False, workflow_run=self.source,
                             created_at=datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"))
        self.run = dict(path=".github/workflows/ci.yml", event="pull_request", head_sha="abc",
                        status="completed", conclusion="success", repository=dict(id=2),
                        head_repository=dict(id=2))
        self.responses = {
            "actions/artifacts?name=verified-full-tree&per_page=10": dict(artifacts=[self.artifact]),
            "actions/runs/17": self.run,
            "git/commits/abc": dict(tree=dict(sha="tree")),
        }

    def lookup(self, sleep=None):
        return verified_run("tree", "full", 2, 18, self.responses.__getitem__, sleep or self.fail)

    def test_matching_source(self):
        self.assertEqual(self.lookup(), 17)
        self.run.update(path=".github/workflows/release.yml", event="workflow_dispatch")
        self.assertEqual(self.lookup(), 17)
        self.responses["git/commits/abc"]["tree"]["sha"] = "other"
        self.assertIsNone(self.lookup())

    def test_workflow_contract(self):
        workflows = Path(__file__).resolve().parents[1] / ".github/workflows"
        ci = (workflows / "ci.yml").read_text()
        release = (workflows / "release.yml").read_text()
        verify = (workflows / "verify.yml").read_text()
        self.assertEqual(set(re.findall(r"^  ([a-z0-9-]+):$", verify.split("\njobs:\n")[1], re.M)),
                         REQUIRED | {"record"})
        # A candidate and the release must wait in the very same queue.
        group = re.compile(r"group: (klassic-verify-.+)")
        key = group.search(ci)[1].replace("${{ needs.source.outputs.suite }}", "full")
        self.assertEqual(key.replace("needs.source", "needs.check"), group.search(release)[1])
        for caller in (ci, release):
            self.assertIn("queue: max", caller)
        self.assertIn("suite: full", release)
        self.assertIn("needs.verify.outputs.verified == 'full'", release)
        self.assertIn("verified-${{ inputs.suite }}-${{ inputs.tree }}", verify)

    def test_queue_handoff(self):
        self.run.update(status="in_progress", conclusion=None)
        self.assertIsNone(self.lookup(lambda _: None))
        self.assertEqual(self.lookup(lambda _: self.run.update(status="completed", conclusion="success")), 17)

    def test_untrusted_or_incomplete(self):
        for obj, key, value in [
            (self.artifact, "expired", True), (self.artifact, "name", "other"),
            (self.artifact, "created_at", "2020-01-01T00:00:00Z"),
            (self.source, "head_repository_id", 3), (self.source, "repository_id", 3),
            (self.source, "id", 18), (self.run, "path", ".github/workflows/other.yml"),
            (self.run, "head_sha", "other"), (self.run, "head_repository", dict(id=3)),
            (self.run, "conclusion", "failure"), (self.run, "conclusion", "cancelled"),
        ]:
            with self.subTest(key=key, value=value):
                old = obj[key]
                obj[key] = value
                self.assertIsNone(self.lookup())
                obj[key] = old

    def test_module_coverage(self):
        full = list(checks("full"))
        quick = list(checks("quick"))
        for tasks in [full, quick]:
            self.assertEqual([args[1] for _, args in tasks[:3]],
                             ["native", "wasm32-wasip1", "wasm32-unknown-unknown"])
            self.assertEqual(tasks[5][1][:3], ["--verify-api", "--verify-layout", "--verify-bodies"])
        self.assertEqual(full[3][1], ["linux-x86_64", "aarch64-unknown-linux-gnu",
                         "aarch64-apple-darwin", "x86_64-pc-windows-msvc",
                         "wasm32-unknown-unknown", "wasm32-wasip1", "web"])
        self.assertEqual(full[4][1], [t for t in full[3][1] if t != "wasm32-wasip1"])
        self.assertEqual(quick[3][1], ["linux-x86_64", "wasm32-wasip1", "web"])
        self.assertEqual(quick[4][1], ["linux-x86_64", "web"])
        self.assertTrue(all("--representative" in args for _, args in quick[:3]))
        self.assertTrue(all("--representative" not in args for _, args in full[:3]))
        self.assertEqual(list(checks("quick-link")), full)
        self.assertEqual(list(checks("quick-stdlib"))[3], full[3])
        self.assertEqual(list(checks("quick-gui"))[4], full[4])

    def test_scope_is_part_of_the_record(self):
        for name in ["verified-quick-tree", "verified-quick-gc-tree", "verified-tree"]:
            self.artifact["name"] = name
            self.assertIsNone(self.lookup())
        self.artifact["name"] = "verified-quick-tree"
        def get(path):
            if path.startswith("actions/artifacts?"):
                return dict(artifacts=[self.artifact])
            return self.responses[path]
        self.assertIsNone(verified_run("tree", "quick-gc", 2, 18, get))
        self.assertEqual(verified_run("tree", "quick", 2, 18, get), 17)

    def test_changed_paths(self):
        self.assertEqual(suite_for("full", []), "full")
        self.assertEqual(suite_for("quick", ["src/lsp.rs"]), "quick")
        self.assertEqual(suite_for("quick", ["stdlib/std/gui/x.kl"]), "quick-gui")
        self.assertEqual(suite_for("quick", ["crates/klassic-native/src/generator.rs",
                                             "crates/klassic-runtime/src/lib.rs"]), "quick-gc")
        paths = ["stdlib/std/math.kl", "crates/klassic-wasm/src/lib.rs", "src/modules.rs"]
        self.assertEqual(suite_for("quick", paths), "quick-link-stdlib-wasm")
        self.assertEqual(suite_for("quick", paths[::-1]), suite_for("quick", paths))
        for unknown in [[], ["Cargo.toml"]]:
            self.assertEqual(suite_for("quick", unknown), "quick-gc-gui-link-stdlib-wasm")

    def test_quick_cannot_replace_release_checks(self):
        needs = {job: dict(result="success") for job in REQUIRED}
        needs["plan"]["outputs"] = dict(run="true")
        needs["incremental-windows"]["result"] = "skipped"
        self.assertTrue(confirm(needs, "quick", False))
        with self.assertRaises(SystemExit):
            confirm(needs, "full", False)
        del needs["test-windows"]
        with self.assertRaises(SystemExit):
            confirm(needs, "quick", False)

    def test_record_only_full_success(self):
        needs = {job: dict(result="success") for job in REQUIRED}
        needs["plan"]["outputs"] = dict(run="true")
        self.assertTrue(confirm(needs, "full", False))
        needs["test-macos"]["result"] = "skipped"
        needs["cross-exec-macos"]["result"] = "skipped"
        with self.assertRaises(SystemExit):
            confirm(needs, "full", False)
        self.assertFalse(confirm(needs, "full", True))
        for result in ["failure", "cancelled", "skipped"]:
            needs["test"]["result"] = result
            with self.assertRaises(SystemExit):
                confirm(needs, "full", True)
        needs["plan"]["outputs"]["run"] = "false"
        for job in REQUIRED - {"plan"}:
            needs[job]["result"] = "skipped"
        self.assertFalse(confirm(needs, "full", False))
        needs["plan"]["result"] = "failure"
        with self.assertRaises(SystemExit):
            confirm(needs, "full", False)


if __name__ == "__main__":
    unittest.main()
