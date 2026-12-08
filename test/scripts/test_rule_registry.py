"""Tests for the engineering Rule Registry validator."""
from datetime import date
from pathlib import Path
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts" / "checks" / "docs"))
import check_rule_registry as guard


class RuleRegistryTests(unittest.TestCase):
    def _fixture(self, root: Path):
        (root / "docs").mkdir()
        (root / "src").mkdir()
        (root / ".github/workflows").mkdir(parents=True)
        (root / "docs/rule.md").write_text("# rule")
        (root / "docs/governance.md").write_text("# governance")
        (root / "docs/exceptions.md").write_text("# exceptions")
        (root / "docs/baseline-records.yml").write_text("schema_version: 1\nrecords: []\n")
        (root / "src/check.sh").write_text("#!/bin/sh")
        (root / ".github/workflows/quality.yml").write_text(
            "name: q\njobs:\n  quality:\n    runs-on: ubuntu-latest\n"
        )
        registry = root / "registry.yml"
        registry.write_text(
            "schema_version: 2\n"
            "authority: docs/rule.md\n"
            "governance: docs/governance.md\n"
            "exceptions: docs/exceptions.md\n"
            "baseline_change_records: docs/baseline-records.yml\n"
            "rules:\n"
            "  - id: DEMO-RULE-001\n"
            "    title: Demo\n"
            "    priority: P0\n"
                '    scope: ["src/"]\n'
            "    rationale: Prevent the demo failure mode.\n"
            "    owner: backend\n"
            "    source: docs/rule.md\n"
            "    status: active\n"
            "    enforcement:\n"
            "      level: ci_blocking\n"
            "      workflow: .github/workflows/quality.yml\n"
            "      job: quality\n"
            "      command: bash src/check.sh\n"
        )
        ledger = root / "exceptions.md"
        ledger.write_text(
            "# Exceptions\n"
            "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
            "|---|---|---|---|---|---|---|---|---|---|\n"
            "| — | — | — | — | — | — | — | — | — | — |\n"
        )
        return registry, ledger


    def test_rule_requires_priority_scope_rationale(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text()
            text = text.replace("    priority: P0\n", "")
            text = text.replace('    scope: ["src/"]\n', "    scope: []\n")
            text = text.replace("    rationale: Prevent the demo failure mode.\n", "    rationale: \n")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("priority must be" in e for e in errors), errors)
            self.assertTrue(any("scope must be" in e for e in errors), errors)
            self.assertTrue(any("rationale must explain" in e for e in errors), errors)

    def test_duplicate_authoritative_definition_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            duplicate = (
                "  - id: DEMO-RULE-002\n"
                "    title: Demo\n"
                "    priority: P1\n"
                '    scope: ["src/"]\n'
                "    rationale: Prevent the demo failure mode.\n"
                "    owner: backend\n"
                "    source: docs/rule.md\n"
                "    status: active\n"
                "    enforcement:\n"
                "      level: review_required\n"
            )
            registry.write_text(registry.read_text() + duplicate)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("duplicate authoritative definition" in e for e in errors), errors)

    def test_valid_registry_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            self.assertEqual([], guard.validate_registry(registry, roots))

    def test_duplicate_ids_and_missing_sources_are_reported(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            duplicate = (
                "  - id: DEMO-RULE-001\n"
                "    title: Duplicate\n"
                "    owner: backend\n"
                "    source: docs/missing.md\n"
                "    status: active\n"
                "    enforcement:\n"
                "      level: review_required\n"
            )
            registry.write_text(registry.read_text() + duplicate)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("duplicate rule id" in e for e in errors), errors)
            self.assertTrue(any("source does not exist" in e for e in errors), errors)

    def test_missing_workflow_job_and_command_are_reported(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text().replace("job: quality", "job: absent")
            text = text.replace("src/check.sh", "src/missing.sh")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("job 'absent' missing" in e for e in errors), errors)
            self.assertTrue(any("command entrypoint missing" in e for e in errors), errors)

    def test_evidence_workflow_path_cannot_escape_workflow_directory(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "repo"
            root.mkdir()
            registry, _ = self._fixture(root)
            (Path(tmp) / "outside.yml").write_text("name: outside")
            text = registry.read_text().replace(
                "      command: bash src/check.sh",
                "      command: bash src/check.sh\n"
                "      evidence:\n"
                "        - imboy: ../../../../outside.yml",
            )
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(
                any("outside workflow directory" in error for error in errors), errors
            )

    def test_active_exception_requires_complete_fields_and_review_condition(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a/file | reason | monitor | backend | reviewer | review by 2026-12-02 | active |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("review date has expired" in e for e in errors), errors)


    def test_exception_must_reference_registered_rule_even_when_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | UNKNOWN-1 | src/a/file | reason | monitor | backend | reviewer | review by 2027-01-01 | closed |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("registered rule id" in e for e in errors), errors)

    def test_review_date_trigger_must_not_have_unparsed_suffix(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a/file | reason | monitor | backend | reviewer | review by 2027-01-01 maybe | active |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("objective issue/PR/commit completion condition" in e for e in errors), errors)

    def test_active_exception_rejects_vague_until_trigger(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a/file | reason | monitor | backend | reviewer | until further notice | active |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("objective issue/PR/commit completion condition" in e for e in errors), errors)

    def test_active_exception_accepts_objective_issue_trigger(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a/file | reason | monitor | backend | reviewer | until issue #123 is closed | active |\n"
            )
            self.assertEqual([], guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7)))

    def test_local_ci_blocking_workflow_requires_job_mapping(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text().replace("      job: quality\n", "")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("local ci_blocking workflow must declare a job" in e for e in errors), errors)

    def test_active_exception_rejects_broad_scope(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/ | reason | monitor | backend | reviewer | review by 2027-01-01 | active |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("scope is too broad" in e for e in errors), errors)

    def test_malformed_exception_row_is_not_silently_ignored(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a | reason | reviewer | review by 2027-01-01 | active |\n"
            )
            errors = guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7))
            self.assertTrue(any("exactly 10 columns" in e for e in errors), errors)

    def test_missing_bun_script_is_reported(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            (root / "package.json").write_text('{"scripts":{"lint":"eslint ."}}')
            text = registry.read_text().replace("bash src/check.sh", "bun run missing")
            text = text.replace("owner: backend", "owner: admin")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("bun script missing" in e for e in errors), errors)

    def test_health_report_counts_rules_and_enforcement_mappings(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "docs/reference/engineering").mkdir(parents=True)
            (root / "docs/reference/engineering/convention-exceptions.md").write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\\n"
                "|---|---|---|---|---|---|---|---|---|---|\\n"
                "| — | — | — | — | none | — | — | — |\\n"
            )
            data = {"rules": [{
                "id": "DEMO-001", "status": "active", "source": "docs/rule.md",
                "enforcement": {
                    "level": "ci_blocking",
                    "workflow": ".github/workflows/quality.yml",
                    "evidence": [{"imboy": "quality.yml"}],
                    "command": "bash scripts/check.sh",
                },
            }]}
            report = guard.build_health_report(
                {"imboy": root, "imboyapp": root, "imboyadmin": root}, data, []
            )
            self.assertEqual("pass", report["validation"]["status"])
            self.assertEqual(1, report["rules"]["total"])
            self.assertEqual(1, report["rules"]["source_mappings"])
            self.assertEqual(2, report["rules"]["workflow_mappings"])
            self.assertEqual(1, report["rules"]["command_mappings"])
            self.assertEqual(0, report["exceptions"]["active"])

    def test_closed_exception_does_not_expire(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR / Issue | Date | Rule ID | Exact scope | Reason | Compensating control | Owner | Reviewer(s) | Expiry / review trigger | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a/file | reason | monitor | backend | reviewer | review by 2026-12-02 | closed |\n"
            )
            self.assertEqual([], guard.validate_exceptions(ledger, {"DEMO-1"}, date(2026, 12, 7)))


if __name__ == "__main__":
    unittest.main(verbosity=2)
