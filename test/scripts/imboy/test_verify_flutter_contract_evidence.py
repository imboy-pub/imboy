"""Regression fixtures for the opt-in NEW-09 evidence audit."""

import hashlib
import json
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / "scripts/checks/contracts"))
from verify_flutter_contract_evidence import CHECKS, EMPTY_DIFF, FLUTTER, verify  # noqa: E402

RUN_ID = 123
CANDIDATES = {"backend": ("a" * 40, "b" * 40), "app": ("c" * 40, "d" * 40)}
APP = CANDIDATES["app"][0]
REPO = {"id": 45, "full_name": FLUTTER}


class ContractEvidenceTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.directory = Path(temp.name)
        self.run = {
            "id": RUN_ID, "run_attempt": 1, "head_sha": APP, "repository": REPO,
            "head_repository": REPO, "path": ".github/workflows/ci.yml", "head_branch": "main",
            "event": "push", "status": "completed", "conclusion": "failure",
        }
        self.jobs = [
            {"name": title, "id": i, "run_id": RUN_ID, "run_attempt": 1, "head_sha": APP,
             "status": "completed", "conclusion": "success"}
            for i, title in enumerate(CHECKS.values(), 1)
        ]
        self.receipt = {
            "schema_version": 1, "scope": "source-checkout-only", "status": "BOUND",
            "repositories": {
                role: {"head": sha, "tree": tree, "changed_paths": [], "diff_sha256": EMPTY_DIFF}
                for role, (sha, tree) in CANDIDATES.items()
            },
        }
        self.artifacts = [
            {"name": name, "id": i, "expired": False,
             "workflow_run": {"id": RUN_ID, "head_sha": APP, "head_branch": "main",
                              "repository_id": REPO["id"], "head_repository_id": REPO["id"]}}
            for i, name in enumerate(CHECKS, 1)
        ]
        for artifact in self.artifacts:
            self.write_archive(artifact)

    def write_archive(self, artifact, member=None):
        name = artifact["name"]
        path = self.directory / f"{name}.zip"
        with zipfile.ZipFile(path, "w") as archive:
            archive.writestr(member or f"{name}.json", json.dumps(self.receipt))
        artifact["digest"] = "sha256:" + hashlib.sha256(path.read_bytes()).hexdigest()

    def audit(self):
        for name, body in (("api-run", self.run), ("api-jobs", [{"jobs": self.jobs}]),
                           ("api-artifacts", [{"artifacts": self.artifacts}])):
            (self.directory / f"{name}.json").write_text(json.dumps(body), encoding="utf-8")
        return verify(self.directory, RUN_ID, CANDIDATES)

    def test_only_reports_the_two_successful_contract_jobs(self):
        result = self.audit()
        self.assertEqual(result["scope"], "flutter-proto-and-error-code-only")
        self.assertEqual(set(result["checks"]), set(CHECKS))

    def test_green_jobs_with_older_backend_receipt_are_rejected(self):
        self.receipt["repositories"]["backend"]["head"] = "8f30136ac19aec58486363e1584eab4b1985e3a5"
        self.write_archive(self.artifacts[0])
        with self.assertRaisesRegex(ValueError, "backend candidate mismatch"):
            self.audit()

    def test_rejects_right_app_commit_with_wrong_tree(self):
        self.receipt["repositories"]["app"]["tree"] = "0" * 40
        self.write_archive(self.artifacts[1])
        with self.assertRaisesRegex(ValueError, "app candidate mismatch"):
            self.audit()

    def test_rejects_dirty_checkout(self):
        self.receipt["repositories"]["backend"]["changed_paths"] = ["include/error_code.hrl"]
        self.write_archive(self.artifacts[0])
        with self.assertRaisesRegex(ValueError, "not clean"):
            self.audit()

    def test_rejects_wrong_workflow(self):
        self.run["path"] = ".github/workflows/simulated.yml"
        with self.assertRaisesRegex(ValueError, "wrong Flutter workflow"):
            self.audit()

    def test_rejects_rerun_until_artifact_attempts_can_be_proven(self):
        self.run["run_attempt"] = 2
        with self.assertRaisesRegex(ValueError, "attempt"):
            self.audit()

    def test_rejects_job_from_other_attempt(self):
        self.jobs[0]["run_attempt"] = 2
        with self.assertRaisesRegex(ValueError, "required job"):
            self.audit()

    def test_rejects_failed_or_skipped_required_jobs(self):
        for conclusion in ("failure", "skipped", "cancelled"):
            with self.subTest(conclusion=conclusion):
                self.jobs[0]["conclusion"] = conclusion
                with self.assertRaisesRegex(ValueError, "required job"):
                    self.audit()

    def test_rejects_missing_and_duplicate_jobs(self):
        original = self.jobs[:]
        for jobs in (original[:1], original + [original[0]]):
            with self.subTest(count=len(jobs)):
                self.jobs = jobs
                with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
                    self.audit()

    def test_rejects_missing_artifact(self):
        self.artifacts.pop()
        with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
            self.audit()

    def test_rejects_artifact_bound_to_other_run(self):
        self.artifacts[0]["workflow_run"]["id"] = RUN_ID + 1
        with self.assertRaisesRegex(ValueError, "wrong or expired artifact"):
            self.audit()

    def test_rejects_archive_digest_mismatch(self):
        self.artifacts[0]["digest"] = "sha256:" + "0" * 64
        with self.assertRaisesRegex(ValueError, "archive digest mismatch"):
            self.audit()

    def test_rejects_unexpected_archive_member(self):
        self.write_archive(self.artifacts[0], member="unexpected.json")
        with self.assertRaisesRegex(ValueError, "unexpected archive contents"):
            self.audit()


if __name__ == "__main__":
    unittest.main()
