"""Tests for the engineering Rule Registry validator."""
from datetime import date
from pathlib import Path
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts" / "checks" / "docs"))
import check_rule_registry as guard
import check_rule_rollout_ledger as ledger_guard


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


SHA_A = "ab" * 20
SHA_B = "cd" * 20
KNOWN_LEDGER_IDS = {"IMBOY-GOV-NEW-09"}
ACCEPT_BLOCK = (
    '    acceptance:\n'
    '      - item: "Change-impact map is machine-readable"\n'
    '        verdict: PASS\n'
    '        evidence: "contract_impact.py map-check; run 49268897384"\n'
)
ENTRY_BLOCK = (
    "  - rule_id: IMBOY-GOV-NEW-09\n"
    "    package: NEW-09\n"
    "    issue: imboy-pub/imboy#250\n"
    f"    candidate:\n      imboy: {SHA_A}\n"
    "    verdict: VERIFIED\n"
    "    evidence_tier: ci_gate\n"
    + ACCEPT_BLOCK +
    "    pull_requests:\n"
    "      - repo: imboy-pub/imboy\n"
    "        number: 279\n"
    "        state: MERGED\n"
    f"        merge_commit: {SHA_B}\n"
    "    non_claims: []\n"
    '    review_trigger: "any change to the contract impact map or the gate workflow"\n'
)
LEDGER_HEADER = (
    "schema_version: 1\n"
    "authority: docs/prd.md\n"
    "registry: docs/registry.yml\n"
    "recorded_through: 2026-12-14\n"
    "rules:\n"
)
VALID_LEDGER = LEDGER_HEADER + ENTRY_BLOCK


def _verdict_ledger(verdict: str, item_verdict: str, evidence: str = "") -> str:
    """Ledger whose single acceptance item carries the given verdicts."""
    return (
        LEDGER_HEADER
        + "  - rule_id: IMBOY-GOV-NEW-09\n"
        "    package: NEW-09\n"
        "    issue: imboy-pub/imboy#250\n"
        f"    candidate:\n      imboy: {SHA_A}\n"
        f"    verdict: {verdict}\n"
        "    evidence_tier: unit\n"
        '    acceptance:\n      - item: "Only item"\n'
        f"        verdict: {item_verdict}\n"
        f'        evidence: "{evidence}"\n'
        "    pull_requests: []\n"
        '    non_claims:\n      - "Not fully verified yet."\n'
        '    review_trigger: "review by 2027-01-01"\n'
    )


class RuleRolloutLedgerTests(unittest.TestCase):
    TODAY = date(2026, 12, 14)

    def _roots(self, root: Path) -> dict:
        (root / "docs").mkdir(parents=True, exist_ok=True)
        (root / "docs/prd.md").write_text("# PRD\n")
        (root / "docs/registry.yml").write_text("schema_version: 2\nrules: []\n")
        return {"imboy": root, "imboyapp": root, "imboyadmin": root}

    def _errors(self, text: str, known=None) -> list:
        known = KNOWN_LEDGER_IDS if known is None else known
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "ledger.yml").write_text(text)
            return ledger_guard.validate_ledger(
                root / "ledger.yml", self._roots(root), known, self.TODAY)

    # -- document level ----------------------------------------------------

    def test_valid_ledger_passes(self):
        self.assertEqual([], self._errors(VALID_LEDGER))

    def test_non_mapping_ledger_is_rejected(self):
        errors = self._errors("- just\n- a list\n")
        self.assertTrue(any("rollout ledger must be a mapping" in e for e in errors), errors)

    def test_wrong_schema_version_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("schema_version: 1", "schema_version: 2"))
        self.assertTrue(any("schema_version must be 1" in e for e in errors), errors)

    def test_unknown_top_level_key_is_rejected(self):
        text = VALID_LEDGER.replace(
            "recorded_through: 2026-12-14", "recorded_through: 2026-12-14\nextra: true")
        errors = self._errors(text)
        self.assertTrue(any("unknown top-level keys" in e for e in errors), errors)

    def test_missing_authority_file_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("authority: docs/prd.md", "authority: docs/absent.md"))
        self.assertTrue(any("authority reference does not exist" in e for e in errors), errors)

    def test_missing_registry_file_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("registry: docs/registry.yml", "registry: docs/absent.yml"))
        self.assertTrue(any("registry reference does not exist" in e for e in errors), errors)

    def test_bad_recorded_through_format_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("recorded_through: 2026-12-14", "recorded_through: 2026/12/14"))
        self.assertTrue(any("recorded_through must use YYYY-MM-DD" in e for e in errors), errors)

    def test_future_recorded_through_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("recorded_through: 2026-12-14", "recorded_through: 2026-12-15"))
        self.assertTrue(any("recorded_through date is in the future" in e for e in errors), errors)

    def test_empty_rules_list_is_rejected(self):
        errors = self._errors(LEDGER_HEADER)
        self.assertTrue(any("rules must be a non-empty list" in e for e in errors), errors)

    # -- entry level: identity, candidate, enums ---------------------------

    def test_unknown_entry_key_is_rejected(self):
        text = VALID_LEDGER.replace("    package: NEW-09\n", "    package: NEW-09\n    extra: x\n")
        errors = self._errors(text)
        self.assertTrue(any("rules[1] has unknown keys" in e for e in errors), errors)

    def test_missing_entry_key_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("    package: NEW-09\n", ""))
        self.assertTrue(any("missing required keys" in e for e in errors), errors)

    def test_unknown_rule_id_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("rule_id: IMBOY-GOV-NEW-09", "rule_id: IMBOY-GOV-NEW-99"))
        self.assertTrue(any("unknown rule id" in e for e in errors), errors)

    def test_duplicate_rule_id_is_rejected(self):
        errors = self._errors(LEDGER_HEADER + ENTRY_BLOCK + ENTRY_BLOCK)
        self.assertTrue(any("duplicate rule id" in e for e in errors), errors)

    def test_bad_issue_format_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("issue: imboy-pub/imboy#250", "issue: imboy-pub-250"))
        self.assertTrue(any("issue must match" in e for e in errors), errors)

    def test_unknown_candidate_repository_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace(f"      imboy: {SHA_A}", f"      imboyx: {SHA_A}"))
        self.assertTrue(any("unknown candidate repository" in e for e in errors), errors)

    def test_bad_candidate_sha_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace(SHA_A, "ABCDEF"))
        self.assertTrue(any("must be 40 lowercase hex characters" in e for e in errors), errors)

    def test_empty_candidate_is_rejected(self):
        text = VALID_LEDGER.replace(f"    candidate:\n      imboy: {SHA_A}\n", "    candidate: {}\n")
        errors = self._errors(text)
        self.assertTrue(any("candidate must be a non-empty mapping" in e for e in errors), errors)

    def test_bad_rule_verdict_enum_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("verdict: VERIFIED", "verdict: SHIPPED"))
        self.assertTrue(any("invalid rule verdict" in e for e in errors), errors)

    def test_bad_evidence_tier_enum_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("evidence_tier: ci_gate", "evidence_tier: vibes"))
        self.assertTrue(any("invalid evidence_tier" in e for e in errors), errors)

    # -- entry level: acceptance and verdict consistency -------------------

    def test_empty_acceptance_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace(ACCEPT_BLOCK, "    acceptance: []\n"))
        self.assertTrue(any("acceptance must be a non-empty list" in e for e in errors), errors)

    def test_acceptance_item_unknown_key_is_rejected(self):
        text = VALID_LEDGER.replace("        verdict: PASS\n", "        verdict: PASS\n        note: x\n")
        errors = self._errors(text)
        self.assertTrue(any("acceptance[1] has unknown keys" in e for e in errors), errors)

    def test_pass_item_requires_evidence(self):
        evidence = '        evidence: "contract_impact.py map-check; run 49268897384"\n'
        errors = self._errors(VALID_LEDGER.replace(evidence, ""))
        self.assertTrue(any("PASS item requires non-empty evidence" in e for e in errors), errors)

    def test_non_pass_item_allows_empty_evidence(self):
        self.assertEqual([], self._errors(_verdict_ledger("BLOCKED", "BLOCKED")))

    def test_verified_claim_rejects_not_run_item(self):
        errors = self._errors(_verdict_ledger("VERIFIED", "NOT_RUN"))
        self.assertTrue(any("expected 'NOT_RUN'" in e for e in errors), errors)

    def test_partial_claim_rejects_all_pass_items(self):
        errors = self._errors(_verdict_ledger("PARTIAL", "PASS", "run 1"))
        self.assertTrue(any("expected 'VERIFIED'" in e for e in errors), errors)

    def test_blocked_claim_rejects_fail_item(self):
        errors = self._errors(_verdict_ledger("BLOCKED", "FAIL"))
        self.assertTrue(any("expected 'FAIL'" in e for e in errors), errors)

    def test_not_run_claim_rejects_mixed_items(self):
        text = _verdict_ledger("NOT_RUN", "PASS", "run 1").replace(
            "    pull_requests: []\n",
            '      - item: "Second"\n        verdict: NOT_RUN\n        evidence: ""\n    pull_requests: []\n')
        errors = self._errors(text)
        self.assertTrue(any("expected 'PARTIAL'" in e for e in errors), errors)

    def test_partial_verdict_with_mixed_items_passes(self):
        text = _verdict_ledger("PARTIAL", "PASS", "run 1").replace(
            "    pull_requests: []\n",
            '      - item: "Second"\n        verdict: NOT_RUN\n        evidence: ""\n    pull_requests: []\n')
        self.assertEqual([], self._errors(text))

    def test_not_run_verdict_with_all_not_run_items_passes(self):
        self.assertEqual([], self._errors(_verdict_ledger("NOT_RUN", "NOT_RUN")))

    def test_fail_verdict_with_fail_item_passes(self):
        self.assertEqual([], self._errors(_verdict_ledger("FAIL", "FAIL")))

    # -- entry level: pull requests ----------------------------------------

    def test_unknown_pr_repository_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("repo: imboy-pub/imboy", "repo: imboy-pub/other"))
        self.assertTrue(any("unknown repository" in e for e in errors), errors)

    def test_pr_number_must_be_positive_int_and_not_bool(self):
        zero = self._errors(VALID_LEDGER.replace("number: 279", "number: 0"))
        boolean = self._errors(VALID_LEDGER.replace("number: 279", "number: true"))
        self.assertTrue(any("positive integer" in e for e in zero), zero)
        self.assertTrue(any("positive integer" in e for e in boolean), boolean)

    def test_bad_pr_state_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("state: MERGED", "state: WIP"))
        self.assertTrue(any("invalid state" in e for e in errors), errors)

    def test_merged_pr_forbids_head_commit(self):
        text = VALID_LEDGER.replace(f"        merge_commit: {SHA_B}",
                                    f"        merge_commit: {SHA_B}\n        head_commit: {SHA_A}")
        errors = self._errors(text)
        self.assertTrue(any("must not declare head_commit" in e for e in errors), errors)

    def test_merged_pr_requires_merge_commit(self):
        errors = self._errors(VALID_LEDGER.replace(f"        merge_commit: {SHA_B}\n", ""))
        self.assertTrue(any("MERGED pull request requires merge_commit" in e for e in errors), errors)

    def test_open_pr_requires_head_commit(self):
        text = VALID_LEDGER.replace("state: MERGED", "state: OPEN").replace(f"        merge_commit: {SHA_B}\n", "")
        errors = self._errors(text)
        self.assertTrue(any("OPEN pull request requires head_commit" in e for e in errors), errors)

    def test_open_pr_forbids_merge_commit(self):
        text = VALID_LEDGER.replace("state: MERGED", "state: OPEN").replace(
            f"        merge_commit: {SHA_B}", f"        head_commit: {SHA_A}\n        merge_commit: {SHA_B}")
        errors = self._errors(text)
        self.assertTrue(any("must not declare merge_commit" in e for e in errors), errors)

    def test_bad_merge_commit_hex_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace(SHA_B, "zz"))
        self.assertTrue(any("merge_commit must be 40 lowercase hex characters" in e for e in errors), errors)

    # -- entry level: non_claims and review trigger -------------------------

    def test_empty_non_claims_on_non_verified_rule_is_rejected(self):
        text = _verdict_ledger("NOT_RUN", "NOT_RUN").replace(
            '    non_claims:\n      - "Not fully verified yet."\n', "    non_claims: []\n")
        errors = self._errors(text)
        self.assertTrue(any("non_claims may only be empty for VERIFIED rules" in e for e in errors), errors)

    def test_non_string_non_claim_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace("non_claims: []", "non_claims:\n      - 42"))
        self.assertTrue(any("non_claims[1] must be a non-empty string" in e for e in errors), errors)

    def test_empty_review_trigger_is_rejected(self):
        errors = self._errors(VALID_LEDGER.replace(
            'review_trigger: "any change to the contract impact map or the gate workflow"',
            'review_trigger: ""'))
        self.assertTrue(any("review_trigger must be a non-empty string" in e for e in errors), errors)

    # -- coverage and registry integration ----------------------------------

    def test_governed_rule_without_ledger_entry_is_reported(self):
        known = KNOWN_LEDGER_IDS | {"IMBOY-GOV-NEW-01"}
        errors = self._errors(VALID_LEDGER, known)
        self.assertTrue(any("missing the governed rule id: IMBOY-GOV-NEW-01" in e for e in errors), errors)

    def test_legacy_adm01_registry_id_requires_ledger_entry(self):
        known = KNOWN_LEDGER_IDS | {"IMBOY-ADMIN-MODULE-001"}
        self.assertTrue(any("missing the governed rule id: IMBOY-ADMIN-MODULE-001" in e
                            for e in self._errors(VALID_LEDGER, known)))
        second = ENTRY_BLOCK.replace("rule_id: IMBOY-GOV-NEW-09", "rule_id: IMBOY-ADMIN-MODULE-001")
        self.assertEqual([], self._errors(LEDGER_HEADER + ENTRY_BLOCK + second, known))

    def test_missing_non_claims_is_rejected_for_partial_rule(self):
        text = _verdict_ledger("NOT_RUN", "NOT_RUN").replace(
            '    non_claims:\n      - "Not fully verified yet."\n', "")
        self.assertTrue(any("requires non_claims" in e for e in self._errors(text)))

    def test_duplicate_acceptance_text_is_rejected(self):
        text = _verdict_ledger("VERIFIED", "PASS", "run 1").replace(
            "    pull_requests: []\n",
            '      - item: "Only item"\n        verdict: PASS\n        evidence: "run 2"\n    pull_requests: []\n')
        self.assertTrue(any("duplicate acceptance obligation" in e for e in self._errors(text)))

    def test_registry_without_governed_rules_may_skip_ledger(self):
        errors, data = ledger_guard.validate_registry_ledger_reference(
            {"rules": []}, {"imboy": Path("/nonexistent-imboy")}, set(), self.TODAY)
        self.assertEqual([], errors)
        self.assertIsNone(data)

    def test_governed_registry_cannot_remove_empty_or_redirect_ledger_pointer(self):
        for registry in ({"rules": []}, {"rollout_ledger": ""}, {"rollout_ledger": None},
                         {"rollout_ledger": "docs/fabricated.yml"}):
            with self.subTest(registry=registry):
                errors, data = ledger_guard.validate_registry_ledger_reference(
                    registry, {"imboy": Path("/nonexistent-imboy")}, KNOWN_LEDGER_IDS, self.TODAY)
                self.assertTrue(any("require canonical rollout_ledger" in e for e in errors), errors)
                self.assertIsNone(data)

    def test_registry_missing_ledger_file_is_reported(self):
        errors, data = ledger_guard.validate_registry_ledger_reference(
            {"rollout_ledger": ledger_guard.CANONICAL_LEDGER_PATH}, {"imboy": Path("/nonexistent-imboy")},
            KNOWN_LEDGER_IDS, self.TODAY)
        self.assertTrue(any("rollout_ledger reference does not exist" in e for e in errors), errors)
        self.assertIsNone(data)

    def test_registry_reference_to_valid_ledger_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            roots = self._roots(root)
            path = root / ledger_guard.CANONICAL_LEDGER_PATH
            path.parent.mkdir(parents=True)
            path.write_text(VALID_LEDGER)
            errors, data = ledger_guard.validate_registry_ledger_reference(
                {"rollout_ledger": ledger_guard.CANONICAL_LEDGER_PATH}, roots, KNOWN_LEDGER_IDS, self.TODAY)
            self.assertEqual([], errors)
            self.assertIsInstance(data, dict)

    def test_health_report_includes_ledger_summary(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            roots = self._roots(root)
            path = root / ledger_guard.CANONICAL_LEDGER_PATH
            path.parent.mkdir(parents=True)
            path.write_text(VALID_LEDGER)
            errors, data = ledger_guard.validate_registry_ledger_reference(
                {"rollout_ledger": ledger_guard.CANONICAL_LEDGER_PATH}, roots, KNOWN_LEDGER_IDS, self.TODAY)
            self.assertEqual([], errors)
            report = guard.build_health_report(roots, {"rules": []}, [], data)
            no_ledger = guard.build_health_report(roots, {"rules": []}, [])
        self.assertEqual(1, report["rollout_ledger"]["entries"])
        self.assertEqual({"VERIFIED": 1}, report["rollout_ledger"]["rules_by_verdict"])
        self.assertEqual({"ci_gate": 1}, report["rollout_ledger"]["rules_by_evidence_tier"])
        self.assertEqual({"PASS": 1}, report["rollout_ledger"]["acceptance_items_by_verdict"])
        self.assertIsNone(no_ledger["rollout_ledger"])


if __name__ == "__main__":
    unittest.main(verbosity=2)
