import unittest
from datetime import datetime, timezone

from ci_verification import confirm, verified_run


class VerificationTests(unittest.TestCase):
    def setUp(self):
        self.source = dict(id=17, repository_id=2, head_repository_id=2, head_sha="abc")
        self.artifact = dict(name="verified-tree", expired=False, workflow_run=self.source,
                             created_at=datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"))
        self.run = dict(path=".github/workflows/ci.yml", event="pull_request", head_sha="abc",
                        status="completed", conclusion="success", repository=dict(id=2),
                        head_repository=dict(id=2))
        self.responses = {
            "actions/artifacts?name=verified-tree&per_page=10": dict(artifacts=[self.artifact]),
            "actions/runs/17": self.run,
            "git/commits/abc": dict(tree=dict(sha="tree")),
        }

    def lookup(self, sleep=None):
        return verified_run("tree", 2, 18, self.responses.__getitem__, sleep or self.fail)

    def test_matching_source(self):
        self.assertEqual(self.lookup(), 17)
        self.run.update(path=".github/workflows/release.yml", event="workflow_dispatch")
        self.assertEqual(self.lookup(), 17)
        self.responses["git/commits/abc"]["tree"]["sha"] = "other"
        self.assertIsNone(self.lookup())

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

    def test_record_only_full_success(self):
        needs = dict(plan=dict(result="success", outputs=dict(run="true")), test=dict(result="success"))
        needs["test-macos"] = dict(result="success")
        self.assertTrue(confirm(needs, False))
        needs["test-macos"]["result"] = "skipped"
        with self.assertRaises(SystemExit):
            confirm(needs, False)
        self.assertFalse(confirm(needs, True))
        for result in ["failure", "cancelled", "skipped"]:
            needs["test"]["result"] = result
            with self.assertRaises(SystemExit):
                confirm(needs, True)
        needs["plan"]["outputs"]["run"] = "false"
        self.assertFalse(confirm(needs, False))
        needs["plan"]["result"] = "failure"
        with self.assertRaises(SystemExit):
            confirm(needs, False)


if __name__ == "__main__":
    unittest.main()
