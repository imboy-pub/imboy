"""Regression tests for GOV-V2 mandatory-gate, test-assurance and baseline controls."""
from pathlib import Path
import subprocess
import tempfile
import unittest
import yaml

from scripts.checks.docs import check_governance_controls as guard


class GovernanceControlsTests(unittest.TestCase):
    def fixture(self, root: Path, job_extra: str = "", step_extra: str = "", run: str = "python3 scripts/checks/docs/check_rule_registry.py"):
        (root / "docs/reference/engineering").mkdir(parents=True)
        (root / ".github/workflows").mkdir(parents=True)
        workflow = (
            "name: quality\njobs:\n  required:\n"
            "    runs-on: ubuntu-latest\n"
            + job_extra
            + "    steps:\n"
            + step_extra
            + f"      - name: Run mandatory checker\n        run: {run}\n"
        )
        (root / ".github/workflows/quality.yml").write_text(workflow, encoding="utf-8")
        registry = {
            "rules": [{
                "id": "DEMO-GATE-001",
                "enforcement": {
                    "level": "ci_blocking",
                    "workflow": ".github/workflows/quality.yml",
                    "job": "required",
                    "command": "python3 scripts/checks/docs/check_rule_registry.py",
                },
            }]
        }
        (root / "docs/reference/engineering/rule-registry.yml").write_text(
            yaml.safe_dump(registry), encoding="utf-8"
        )

    def git_fixture(self, before: str, after: str):
        tmp = tempfile.TemporaryDirectory()
        root = Path(tmp.name)
        subprocess.run(["git", "init", "-q", str(root)], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
        subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
        test_file = root / "test" / "example_test.py"
        test_file.parent.mkdir(parents=True)
        test_file.write_text(before, encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", "."], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
        base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        test_file.write_text(after, encoding="utf-8")
        subprocess.run(["git", "-C", str(root), "add", "."], check=True)
        subprocess.run(["git", "-C", str(root), "commit", "-qm", "change"], check=True)
        head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
        return tmp, root, base, head

    def test_required_job_continue_on_error_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, job_extra="    continue-on-error: true\n")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("job-level continue-on-error" in e for e in errors), errors)

    def test_required_step_false_condition_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, step_extra="      - name: disabled\n        if: false\n        run: echo skipped\n")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("unconditional false condition" in e for e in errors), errors)

    def test_mandatory_command_success_fallback_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self.fixture(root, run="python3 scripts/checks/docs/check_rule_registry.py || true")
            errors = guard.audit_workflow_bypasses(root)
            self.assertTrue(any("masked by success fallback" in e for e in errors), errors)


    def test_registry_change_requires_checker_tests_and_rule_ids(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            event = {"pull_request": {"body": "Rule IDs changed: IMBOY-GOV-NEW-01"}}
            incomplete = [("M", "docs/reference/engineering/rule-registry.yml")]
            errors = guard.validate_change_approvals(root, incomplete, event)
            self.assertTrue(any("update a checker" in e for e in errors), errors)
            self.assertTrue(any("validator tests" in e for e in errors), errors)
            complete = incomplete + [
                ("M", "scripts/checks/docs/check_rule_registry.py"),
                ("M", "test/scripts/test_rule_registry.py"),
            ]
            self.assertEqual([], guard.validate_change_approvals(root, complete, event))

    def test_deleted_test_requires_maintainer_approval_and_rationale(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            changes = [("D", "test/example_test.erl")]
            self.assertTrue(guard.validate_change_approvals(root, changes, {"pull_request": {}}))
            event = {"pull_request": {
                "labels": [{"name": "test-assurance-approved"}],
                "body": "Test assurance rationale: replaced by an equivalent property test.",
            }}
            self.assertEqual([], guard.validate_change_approvals(root, changes, event, base='a' * 40, head='b' * 40))


    def test_removing_test_assertion_requires_assurance_review(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            subprocess.run(["git", "init", "-q", str(root)], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.name", "GOV Test"], check=True)
            subprocess.run(["git", "-C", str(root), "config", "user.email", "gov@example.invalid"], check=True)
            test_file = root / "test/example_test.py"
            test_file.parent.mkdir(parents=True)
            test_file.write_text("def test_delivery():\n    assert deliver() == 'accepted'\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "base"], check=True)
            base = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            test_file.write_text("def test_delivery():\n    pass\n", encoding="utf-8")
            subprocess.run(["git", "-C", str(root), "add", "."], check=True)
            subprocess.run(["git", "-C", str(root), "commit", "-qm", "remove assertion"], check=True)
            head = subprocess.check_output(["git", "-C", str(root), "rev-parse", "HEAD"], text=True).strip()
            self.assertTrue(guard.removed_test_assertions(root, base, head, [("M", "test/example_test.py")]))

    def test_coverage_config_change_requires_review_label(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            changes = [("M", "sonar-project.properties")]
            errors = guard.validate_change_approvals(root, changes, {"pull_request": {}})
            self.assertTrue(any("test-assurance-approved" in e for e in errors), errors)

    def test_baseline_change_requires_label_and_complete_record(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / "docs/reference/engineering/baseline-change-records.yml"
            path.parent.mkdir(parents=True)
            path.write_text(yaml.safe_dump({"schema_version": 1, "records": [{
                "id": "BASELINE-2026-001",
                "files": [".qa/elvis-baseline.tsv"],
                "reason": "approved cleanup",
                "linked_issue": "#123",
                "owner": "backend",
                "reviewer": "core",
                "before_sha": "a" * 40,
                "after_sha": "b" * 40,
                "generated_by": "pinned elvis command",
                "summary": "removed verified stale fingerprints",
            }]}), encoding="utf-8")
            changes = [("M", ".qa/elvis-baseline.tsv")]
            body = "Baseline change record: BASELINE-2026-001"
            event = {"pull_request": {"labels": [{"name": "ratchet-baseline-approved"}], "body": body}}
            self.assertEqual([], guard.validate_change_approvals(root, changes, event, base='a' * 40, head='b' * 40))


    def test_baseline_record_shas_must_match_pr_revisions(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / "docs/reference/engineering/baseline-change-records.yml"
            path.parent.mkdir(parents=True)
            path.write_text(yaml.safe_dump({"schema_version": 1, "records": [{
                "id": "BASELINE-2026-003", "files": [".qa/elvis-baseline.tsv"],
                "reason": "reason", "linked_issue": "#3", "owner": "backend",
                "reviewer": "core", "before_sha": "c" * 40, "after_sha": "b" * 40,
                "generated_by": "tool", "summary": "summary",
            }]}), encoding="utf-8")
            changes = [("M", ".qa/elvis-baseline.tsv")]
            event = {"pull_request": {"labels": [{"name": "ratchet-baseline-approved"}],
                                      "body": "Baseline change record: BASELINE-2026-003"}}
            errors = guard.validate_change_approvals(root, changes, event, base="a" * 40, head="b" * 40)
            self.assertTrue(any("before_sha must equal the PR base" in e for e in errors), errors)

    def test_baseline_record_must_cover_every_changed_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            path = root / "docs/reference/engineering/baseline-change-records.yml"
            path.parent.mkdir(parents=True)
            path.write_text(yaml.safe_dump({"schema_version": 1, "records": [{
                "id": "BASELINE-2026-002", "files": [".qa/elvis-baseline.tsv"],
                "reason": "reason", "linked_issue": "#1", "owner": "backend",
                "reviewer": "core", "before_sha": "a" * 40, "after_sha": "b" * 40,
                "generated_by": "tool", "summary": "summary",
            }]}), encoding="utf-8")
            changes = [("M", ".qa/elvis-baseline.tsv"), ("M", "dialyzer.baseline")]
            event = {"pull_request": {"labels": [{"name": "ratchet-baseline-approved"}],
                                      "body": "Baseline change record: BASELINE-2026-002"}}
            errors = guard.validate_change_approvals(root, changes, event)
            self.assertTrue(any("does not cover changed file" in e for e in errors), errors)


    def test_assertion_api_variants_are_detected(self):
        variants = [
            "    self.assertEqual(expected, actual)\n",
            "    mock.assert_called_once_with(payload)\n",
            "    assertRaises(ValueError, run)\n",
            "    expect(actual).toBe(expected)\n",
            "    ?assertMatch({ok, _}, result)\n",
        ]
        for assertion in variants:
            with self.subTest(assertion=assertion):
                tmp, root, base, head = self.git_fixture(
                    "def test_delivery():\n" + assertion,
                    "def test_delivery():\n    pass\n",
                )
                try:
                    self.assertTrue(
                        guard.removed_test_assertions(root, base, head, [("M", "test/example_test.py")])
                    )
                finally:
                    tmp.cleanup()

    def test_assertion_removal_requires_approval(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            errors = guard.validate_change_approvals(
                root, [("M", "test/example_test.py")], {"pull_request": {}},
                assertions_removed=True,
            )
            self.assertTrue(any("test-assurance-approved" in e for e in errors), errors)
            self.assertTrue(any("Test assurance rationale" in e for e in errors), errors)

    def test_test_file_name_coverage_includes_renamed_and_common_patterns(self):
        for path in (
            "test/foo_test.py", "src/test_widget.py", "lib/widget.spec.ts",
            "lib/widget.test.jsx", "pkg/widget_test.go", "spec/widget_spec.rb",
        ):
            with self.subTest(path=path):
                self.assertTrue(guard.is_test(path))

    def _write_baseline_record(self, root: Path, files: list[str]):
        path = root / "docs/reference/engineering/baseline-change-records.yml"
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(yaml.safe_dump({"schema_version": 1, "records": [{
            "id": "BASELINE-2026-001", "files": files, "reason": "approved cleanup",
            "linked_issue": "#123", "owner": "backend", "reviewer": "core",
            "before_sha": "a" * 40, "after_sha": "b" * 40,
            "generated_by": "pinned generator command", "summary": "verified baseline update",
        }]}), encoding="utf-8")

    def test_feature_prune_baseline_path_is_protected(self):
        self.assertTrue(guard.is_baseline("scripts/checks/features/feature-prune-baseline.tsv"))
        self.assertTrue(guard.is_baseline("config/product-feature-manifests/overseas_baseline.json"))

    def test_baseline_change_requires_approval_and_exact_record(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            changed = {"scripts/checks/features/feature-prune-baseline.tsv"}
            self._write_baseline_record(root, sorted(changed))
            event = {"pull_request": {
                "labels": [{"name": "ratchet-baseline-approved"}],
                "body": "Baseline change record: BASELINE-2026-001",
            }}
            self.assertEqual([], guard.validate_change_approvals(
                root, [("M", next(iter(changed))),
                       ("M", "docs/reference/engineering/baseline-change-records.yml")],
                event, base="a" * 40, head="b" * 40
            ))

    def test_baseline_ledger_cannot_change_without_baseline_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            errors = guard.validate_change_approvals(
                root,
                [("M", "docs/reference/engineering/baseline-change-records.yml")],
                {"pull_request": {}},
            )
            self.assertTrue(any("ledger cannot be changed without" in e for e in errors), errors)

    def test_baseline_record_must_exactly_match_changed_paths(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._write_baseline_record(root, [".qa/elvis-baseline.tsv", "extra.baseline"])
            errors = guard.validate_baseline_record(
                root, {".qa/elvis-baseline.tsv"}, "Baseline change record: BASELINE-2026-001",
                "a" * 40, "b" * 40,
            )
            self.assertTrue(any("exactly match changed baselines" in e for e in errors), errors)

    def test_baseline_requires_exactly_one_record_id(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            self._write_baseline_record(root, [".qa/elvis-baseline.tsv"])
            errors = guard.validate_baseline_record(
                root, {".qa/elvis-baseline.tsv"},
                "Baseline change record: BASELINE-2026-001\nBaseline change record: BASELINE-2026-001",
            )
            self.assertTrue(any("exactly one" in e for e in errors), errors)


if __name__ == "__main__":
    unittest.main(verbosity=2)



if __name__ == "__main__":
    unittest.main(verbosity=2)
