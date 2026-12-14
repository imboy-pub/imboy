"""Regression fixtures for exact-SHA Admin contract evidence verification."""

import hashlib
import json
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / "scripts/checks/contracts"))
from verify_admin_contract_evidence import ADMIN, ARTIFACT_NAME, verify  # noqa: E402

RUN_ID = 321
CANDIDATES = {"backend": ("a" * 40, "b" * 40), "admin": ("c" * 40, "d" * 40)}
ADMIN_SHA = CANDIDATES["admin"][0]
REPO = {"id": 88, "full_name": ADMIN}
REPORT = b"<testsuite>" + b"".join(f'<testcase name="case-{i}"/>'.encode() for i in range(7)) + b"</testsuite>"


class AdminContractEvidenceTest(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.directory = Path(temp.name)
        self.run = {
            "id": RUN_ID, "run_attempt": 1, "head_sha": ADMIN_SHA,
            "repository": REPO, "head_repository": REPO,
            "path": ".github/workflows/ci.yml", "event": "workflow_dispatch",
            "head_branch": "main", "status": "completed", "conclusion": "success",
        }
        self.jobs = [{
            "id": 456, "name": "lint-and-build", "run_id": RUN_ID, "run_attempt": 1,
            "head_sha": ADMIN_SHA, "status": "completed", "conclusion": "success",
        }]
        self.receipt = {
            "schema_version": 1, "scope": "admin-backend-cross-repo-contract", "status": "PASS",
            "workflow": ".github/workflows/ci.yml", "event": "workflow_dispatch",
            "branch": "main", "run_id": RUN_ID, "run_attempt": 1,
            "repositories": {
                role: {"full_name": ADMIN if role == "admin" else "imboy-pub/imboy",
                       "commit": pair[0], "tree": pair[1]}
                for role, pair in CANDIDATES.items()
            },
            "check": {
                "job": "lint-and-build", "step": "Cross-repo contract (7 required tests)",
                "outcome": "success", "collected": 7, "passed": 7, "failed": 0, "skipped": 0,
                "report_sha256": hashlib.sha256(REPORT).hexdigest(),
            },
        }
        self.artifact = {
            "id": 789, "name": ARTIFACT_NAME, "expired": False,
            "workflow_run": {"id": RUN_ID, "head_sha": ADMIN_SHA, "head_branch": "main",
                             "repository_id": REPO["id"], "head_repository_id": REPO["id"]},
        }
        self.write_archive()
        self.write_metadata()

    def write_archive(self, member="admin-contract-receipt.json"):
        path = self.directory / f"{ARTIFACT_NAME}.zip"
        with zipfile.ZipFile(path, "w") as archive:
            archive.writestr(member, json.dumps(self.receipt))
            archive.writestr("cross-repo-contract.xml", REPORT)
        self.artifact["digest"] = "sha256:" + hashlib.sha256(path.read_bytes()).hexdigest()

    def write_metadata(self):
        values = {
            "admin-run": self.run,
            "admin-jobs": [{"jobs": self.jobs}],
            "admin-artifacts": [{"artifacts": [self.artifact]}],
        }
        for name, value in values.items():
            (self.directory / f"{name}.json").write_text(json.dumps(value), encoding="utf-8")

    def audit(self):
        self.write_metadata()
        return verify(self.directory, RUN_ID, CANDIDATES)

    def test_accepts_exact_admin_backend_pair_and_report_digest(self):
        result = self.audit()
        self.assertEqual(result["scope"], "admin-backend-cross-repo-contract")
        self.assertEqual(result["tests"], {"collected": 7, "passed": 7, "failed": 0, "skipped": 0})

    def test_rejects_wrong_admin_sha_or_backend_sha(self):
        for role in ("admin", "backend"):
            original = self.receipt["repositories"][role]["commit"]
            self.receipt["repositories"][role]["commit"] = "e" * 40
            self.write_archive()
            with self.subTest(role=role), self.assertRaisesRegex(ValueError, "SHA/tree mismatch"):
                self.audit()
            self.receipt["repositories"][role]["commit"] = original

    def test_rejects_wrong_tree(self):
        self.receipt["repositories"]["backend"]["tree"] = "e" * 40
        self.write_archive()
        with self.assertRaisesRegex(ValueError, "SHA/tree mismatch"):
            self.audit()

    def test_rejects_failed_or_skipped_admin_job(self):
        for conclusion in ("failure", "skipped", "cancelled"):
            self.jobs[0]["conclusion"] = conclusion
            with self.subTest(conclusion=conclusion), self.assertRaisesRegex(ValueError, "required job"):
                self.audit()
        self.jobs[0]["conclusion"] = "success"

    def test_rejects_wrong_workflow_event_branch_and_attempt(self):
        for key, value in (("path", ".github/workflows/other.yml"), ("event", "push"),
                           ("head_branch", "dev"), ("run_attempt", 2)):
            original = self.run[key]
            self.run[key] = value
            with self.subTest(key=key), self.assertRaisesRegex(ValueError, "wrong Admin workflow"):
                self.audit()
            self.run[key] = original

    def test_rejects_missing_or_duplicate_job(self):
        self.jobs.clear()
        with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
            self.audit()
        self.jobs.append({"id": 456, "name": "lint-and-build", "run_id": RUN_ID,
                          "run_attempt": 1, "head_sha": ADMIN_SHA,
                          "status": "completed", "conclusion": "success"})
        self.jobs.append(dict(self.jobs[0]))
        with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
            self.audit()

    def test_rejects_missing_or_expired_artifact(self):
        self.artifact["expired"] = True
        with self.assertRaisesRegex(ValueError, "wrong or expired"):
            self.audit()

    def test_rejects_artifact_digest_or_report_digest_mismatch(self):
        self.artifact["digest"] = "sha256:" + "0" * 64
        with self.assertRaisesRegex(ValueError, "archive digest"):
            self.audit()
        self.artifact["digest"] = ""
        self.receipt["check"]["report_sha256"] = "0" * 64
        self.write_archive()
        with self.assertRaisesRegex(ValueError, "report digest"):
            self.audit()

    def test_rejects_failed_skipped_or_incomplete_test_counts(self):
        self.receipt["check"]["skipped"] = 1
        self.write_archive()
        with self.assertRaisesRegex(ValueError, "not a complete PASS"):
            self.audit()

    def test_rejects_unexpected_archive_contents(self):
        self.write_archive(member="unexpected.json")
        with self.assertRaisesRegex(ValueError, "unexpected Admin receipt archive"):
            self.audit()


if __name__ == "__main__":
    unittest.main()
