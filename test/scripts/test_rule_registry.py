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
            "rules:\n"
            "  - id: DEMO-RULE-001\n"
            "    title: Demo\n"
            "    owner: backend\n"
            "    priority: P1\n"
            "    scope: src/ production modules\n"
            "    rationale: A representative rule rationale with sufficient detail.\n"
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
            "| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |\n"
            "|---|---|---|---|---|---|---|---|---|---|\n"
            "| — | — | — | — | No active exception registered | — | — | — | — | — |"
        )
        return registry, ledger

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
                "        - repo: imboy\n"
                "          workflow: ../../../../outside.yml\n"
                "          job: quality",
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
                "| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a | reason | temporary guard | owner | approver | 2026-12-02 | active |\n"
            )
            errors = guard.validate_exceptions(ledger, set(), date(2026, 12, 7))
            self.assertTrue(any("review date has expired" in e for e in errors), errors)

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
                "| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |\\n"
                "|---|---|---|---|---|---|---|---|---|---|\\n"
                "| — | — | — | — | No active exception registered | — | — | — | — | — |"
            )
            data = {"rules": [{
                "id": "DEMO-001", "status": "active", "priority": "P0", "source": "docs/rule.md",
                "enforcement": {
                    "level": "ci_blocking",
                    "workflow": ".github/workflows/quality.yml",
                    "evidence": [{"repo": "imboy", "workflow": "quality.yml", "job": "quality"}],
                    "command": "bash scripts/check.sh",
                },
            }]}
            report = guard.build_health_report(
                {"imboy": root, "imboyapp": root, "imboyadmin": root}, data, []
            )
            self.assertEqual("pass", report["validation"]["status"])
            self.assertEqual(1, report["rules"]["total"])
            self.assertEqual({"P0": 1}, report["rules"]["by_priority"])
            self.assertEqual(1, report["rules"]["source_mappings"])
            self.assertEqual(2, report["rules"]["workflow_mappings"])
            self.assertEqual(1, report["rules"]["command_mappings"])
            self.assertEqual(0, report["exceptions"]["active"])

    def test_closed_exception_does_not_expire(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |\n"
                "|---|---|---|---|---|---|---|---|---|---|\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/a | reason | temporary guard | owner | approver | 2026-12-02 | closed |\n"
            )
            self.assertEqual([], guard.validate_exceptions(ledger, set(), date(2026, 12, 7)))

    def test_rule_requires_priority_scope_and_rationale(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text().replace("    priority: P1\\n", "")
            text = text.replace("    scope: src/ production modules\\n", "")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("priority" in e for e in errors), errors)
            self.assertTrue(any("scope" in e for e in errors), errors)

    def test_ci_blocking_rejects_unmapped_or_unparseable_gate(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text()
            text = text.replace("      workflow: .github/workflows/quality.yml\\n", "")
            text = text.replace("      job: quality\\n", "")
            text = text.replace("      command: bash src/check.sh\\n", "      command: make all\\n")
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("unsupported enforcement command" in e or "ci_blocking requires" in e for e in errors), errors)

    def test_cross_repository_evidence_requires_real_job(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            registry, _ = self._fixture(root)
            text = registry.read_text().replace(
                "      command: bash src/check.sh",
                "      evidence:\\n"
                "        - repo: imboy\\n"
                "          workflow: quality.yml\\n"
                "          job: missing-job"
            )
            registry.write_text(text)
            roots = {"imboy": root, "imboyapp": root, "imboyadmin": root}
            errors = guard.validate_registry(registry, roots)
            self.assertTrue(any("evidence job" in e for e in errors), errors)

    def test_active_exception_requires_compensating_control_approver_and_exact_scope(self):
        with tempfile.TemporaryDirectory() as tmp:
            ledger = Path(tmp) / "exceptions.md"
            ledger.write_text(
                "| PR | Date | Rule ID | Exact scope | Rationale | Compensating control | Owner | Approver | Review by (YYYY-MM-DD) | Status |\\n"
                "|---|---|---|---|---|---|---|---|---|---|\\n"
                "| #1 | 2026-12-01 | DEMO-1 | src/** | reason | — | owner | — | 2026-12-30 | active |\\n"
            )
            errors = guard.validate_exceptions(ledger, set(), date(2026, 12, 7))
            self.assertTrue(any("incomplete required fields" in e for e in errors), errors)
            self.assertTrue(any("scope is too broad" in e for e in errors), errors)


if __name__ == "__main__":
    unittest.main(verbosity=2)
