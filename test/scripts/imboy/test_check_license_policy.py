"""Negative and positive probes for the NEW-11 license policy checker."""
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from scripts.checks.compliance import check_license_policy as clp

REPO = clp.REPO
FIXTURES = REPO / "test/fixtures/license_policy"
POLICY = FIXTURES / "policy-valid.yml"
BASELINE = FIXTURES / "baseline-valid.yml"
CHECKER = REPO / "scripts/checks/compliance/check_license_policy.py"


def document(classes=None, aliases=None, exceptions=None, unknown=None):
    doc = {
        "schema_version": 1,
        "classes": classes or {
            "approved": ["Apache-2.0", "MIT", "ISC", "BSD-3-Clause"],
            "review": ["LGPL-2.1"],
            "prohibited": ["GPL-2.0", "GPL-3.0", "AGPL-3.0"],
        },
        "license_aliases": {"BSD": "BSD-3-Clause", "GPL": "GPL-3.0",
                            "LGPL": "LGPL-2.1"},
        "unknown_license": {
            "treatment": "baseline_review",
            "baseline_file": "test/fixtures/license_policy/baseline-valid.yml",
        },
        "unclassified_license": {"treatment": "block"},
        "exceptions": exceptions if exceptions is not None else [
            {"dependency": "prop_gpl", "license": "GPL-3.0", "scope": "test",
             "reason": "fixture", "owner": "fixture-owner",
             "review_trigger": "scope change"},
        ],
    }
    if aliases is not None:
        if aliases:
            doc["license_aliases"] = aliases
        else:
            del doc["license_aliases"]
    if unknown is False:
        del doc["unknown_license"]
    return doc


def run_cli(*args: str) -> tuple[int, str, str]:
    proc = subprocess.run(
        [sys.executable, str(CHECKER), *args],
        capture_output=True, text=True,
    )
    return proc.returncode, proc.stdout, proc.stderr


class RealPolicyTests(unittest.TestCase):
    def test_real_policy_file_passes_invariants(self):
        doc = clp.load_yaml(clp.DEFAULT_POLICY)
        self.assertEqual([], clp.validate_policy(doc, REPO))

    def test_real_baseline_file_passes_invariants(self):
        doc = clp.load_yaml(REPO / "docs/reference/engineering/"
                                  "license-unknown-baseline.yml")
        self.assertEqual([], clp.validate_baseline(doc))

    def test_policy_subcommand_accepts_repository_policy(self):
        rc, out, _ = run_cli("policy")
        self.assertEqual(0, rc)
        self.assertIn("license policy OK", out)


class PolicyValidationTests(unittest.TestCase):
    def test_rejects_wrong_schema_version(self):
        doc = document()
        doc["schema_version"] = 2
        self.assertEqual(["license policy must be a schema_version 1 mapping"],
                         clp.validate_policy(doc, REPO))

    def test_rejects_missing_class_key(self):
        doc = document()
        del doc["classes"]["prohibited"]
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("classes must define exactly" in e for e in errors),
                        errors)

    def test_rejects_empty_approved_class(self):
        doc = document(classes={"approved": [], "review": [], "prohibited": []})
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("approved must not be empty" in e for e in errors),
                        errors)

    def test_rejects_malformed_spdx_identifiers(self):
        for bad in ("MIT License", "MIT OR GPL-3.0", "GPL-2.0+", "license!",
                    "MIT/WITH", "MIT(EXCEPTION)"):
            doc = document(classes={"approved": [bad], "review": [],
                                    "prohibited": ["GPL-3.0"]})
            errors = clp.validate_policy(doc, REPO)
            self.assertTrue(
                any("malformed SPDX identifier" in e for e in errors),
                f"{bad!r}: {errors}")

    def test_rejects_unknown_token_as_class_member(self):
        doc = document(classes={"approved": ["MIT"], "review": [],
                                "prohibited": ["UNKNOWN"]})
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("UNKNOWN is not a license id" in e for e in errors),
                        errors)

    def test_rejects_id_in_two_classes(self):
        doc = document(classes={"approved": ["MIT"], "review": ["MIT"],
                                "prohibited": ["GPL-3.0"]})
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("license id in two classes: MIT" in e
                            for e in errors), errors)

    def test_rejects_unknown_treatment_outside_allowed_set(self):
        doc = document()
        doc["unknown_license"] = {"treatment": "review_all",
                                  "baseline_file": "whatever.yml"}
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("unknown_license.treatment must be one of" in e
                            for e in errors), errors)

    def test_rejects_missing_baseline_file(self):
        doc = document()
        doc["unknown_license"] = {"treatment": "baseline_review",
                                  "baseline_file": "no/such/baseline.yml"}
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("baseline_file does not exist" in e
                            for e in errors), errors)

    def test_rejects_malformed_baseline(self):
        bad = {"schema_version": 1, "entries": [
            {"dependency": "dup", "scope": "runtime", "reason": "a"},
            {"dependency": "dup", "scope": "runtime", "reason": "b"},
            {"dependency": "x", "scope": "somewhere", "reason": "c"},
            {"dependency": "y", "scope": "runtime", "reason": ""},
        ]}
        errors = clp.validate_baseline(bad)
        self.assertTrue(any("duplicate baseline dependency: dup" in e
                            for e in errors), errors)
        self.assertTrue(any("x: scope must be one of" in e for e in errors),
                        errors)
        self.assertTrue(any("y: missing non-empty reason" in e for e in errors),
                        errors)

    def test_rejects_exception_with_missing_fields(self):
        incomplete = {"dependency": "prop_gpl", "license": "GPL-3.0",
                      "scope": "test", "reason": "fixture"}
        errors = clp.validate_policy(document(exceptions=[incomplete]), REPO)
        self.assertTrue(any("missing non-empty owner" in e for e in errors),
                        errors)
        self.assertTrue(any("missing non-empty review_trigger" in e
                            for e in errors), errors)

    def test_rejects_exception_referencing_approved_license(self):
        exc = {"dependency": "x", "license": "MIT", "scope": "runtime",
               "reason": "why", "owner": "who", "review_trigger": "when"}
        errors = clp.validate_policy(document(exceptions=[exc]), REPO)
        self.assertTrue(any("must be a member of the review or prohibited "
                            "class" in e for e in errors), errors)

    def test_rejects_duplicate_exception_for_same_dependency_and_scope(self):
        exc = {"dependency": "x", "license": "GPL-3.0", "scope": "test",
               "reason": "why", "owner": "who", "review_trigger": "when"}
        errors = clp.validate_policy(document(exceptions=[exc, dict(exc)]), REPO)
        self.assertTrue(any("duplicate exception" in e for e in errors), errors)

    def test_rejects_alias_colliding_with_class_member(self):
        doc = document()
        doc["license_aliases"] = {"MIT": "BSD-3-Clause"}
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("collides with a class member" in e
                            for e in errors), errors)

    def test_rejects_alias_target_not_in_any_class(self):
        doc = document()
        doc["license_aliases"] = {"BSD": "Artistic-2.0"}
        errors = clp.validate_policy(doc, REPO)
        self.assertTrue(any("target 'Artistic-2.0' is not a class member" in e
                            for e in errors), errors)


class ExpressionClassificationTests(unittest.TestCase):
    def setUp(self):
        self.doc = document()

    def classify(self, expression: str) -> str | None:
        return clp.classify_license(expression, self.doc)

    def test_plain_approved(self):
        self.assertEqual("approved", self.classify("MIT"))

    def test_dual_license_or_takes_best_branch(self):
        self.assertEqual("approved", self.classify("Apache-2.0 OR GPL-3.0"))

    def test_and_takes_worst_term(self):
        self.assertEqual("prohibited", self.classify("MIT AND GPL-3.0"))
        self.assertEqual("review", self.classify("MIT AND LGPL-2.1"))

    def test_with_follows_base_identifier(self):
        self.assertEqual("review",
                         self.classify("LGPL-2.1 WITH Classpath-exception-2.0"))
        self.assertEqual("prohibited",
                         self.classify("GPL-3.0 WITH Kernel-exception"))

    def test_parenthesised_groups(self):
        self.assertEqual("approved", self.classify("(MIT OR GPL-3.0) AND ISC"))
        self.assertEqual("approved", self.classify("(MIT AND GPL-3.0) OR ISC"))

    def test_and_binds_tighter_than_or(self):
        self.assertEqual("approved", self.classify("MIT OR GPL-3.0 AND ISC"))

    def test_plus_suffix_follows_base(self):
        self.assertEqual("prohibited", self.classify("GPL-2.0+"))
        self.assertEqual("approved", self.classify("Apache-2.0+"))

    def test_aliases_resolve_before_class_lookup(self):
        self.assertEqual("approved", self.classify("BSD"))
        self.assertEqual("prohibited", self.classify("GPL"))
        self.assertEqual("review", self.classify("LGPL"))

    def test_unclassified_identifier_returns_none(self):
        self.assertIsNone(self.classify("Artistic-2.0"))

    def test_expression_with_unknown_identifier_is_unclassified(self):
        self.assertIsNone(self.classify("MIT AND Artistic-2.0"))

    def test_malformed_expressions_raise(self):
        for bad in ("MIT AND", "(MIT", "MIT)", "MIT NOT ISC", "MIT AND !X",
                    ""):
            with self.assertRaises(clp.ExpressionError):
                self.classify(bad)

    def test_expression_ids_resolve_aliases(self):
        self.assertEqual({"GPL", "GPL-3.0"},
                         clp.expression_ids("GPL", self.doc))
        # A canonical id is already canonical; the WITH exception operand is
        # not a license id and is not collected.
        self.assertEqual({"LGPL-2.1"},
                         clp.expression_ids(
                             "LGPL-2.1 WITH Classpath-exception-2.0", self.doc))


class EvaluateRowTests(unittest.TestCase):
    def setUp(self):
        self.doc = clp.load_yaml(POLICY)
        self.unknowns = clp.baseline_names(clp.load_yaml(BASELINE))

    def statuses(self, *specs):
        """specs are (name, scope, license) tuples -> {name: status}."""
        rows = [{"name": n, "version": "1.0.0", "scope": s, "license": lic,
                 "evidence": "license_body", "note": ""}
                for (n, s, lic) in specs]
        entries = clp.evaluate_rows(rows, self.doc, self.unknowns)
        return {e["name"]: e["status"] for e in entries}

    def test_approved_runtime_is_ok(self):
        self.assertEqual({"lib_ok": "ok"},
                         self.statuses(("lib_ok", "runtime", "MIT")))

    def test_prohibited_runtime_without_exception_blocks(self):
        self.assertEqual({"gpl_runtime": "blocked_prohibited"},
                         self.statuses(("gpl_runtime", "runtime", "GPL")))

    def test_prohibited_test_scope_with_exception_passes(self):
        self.assertEqual({"prop_gpl": "exception"},
                         self.statuses(("prop_gpl", "test", "GPL")))

    def test_runtime_scope_is_not_relaxed_by_test_scope_exception(self):
        statuses = self.statuses(("prop_gpl", "runtime", "GPL"))
        self.assertEqual("blocked_prohibited", statuses["prop_gpl"])

    def test_transitive_scope_gets_runtime_strictness(self):
        statuses = self.statuses(("gpl_transitive", "transitive", "GPL"))
        self.assertEqual("blocked_prohibited", statuses["gpl_transitive"])

    def test_baseline_unknown_is_review(self):
        self.assertEqual({"lib_unknown_base": "review_unknown"},
                         self.statuses(("lib_unknown_base", "runtime",
                                        "UNKNOWN")))

    def test_new_unknown_blocks(self):
        self.assertEqual({"lib_unknown_new": "blocked_new_unknown"},
                         self.statuses(("lib_unknown_new", "runtime",
                                        "UNKNOWN")))

    def test_unclassified_license_blocks(self):
        self.assertEqual({"lib_bad_id": "blocked_unclassified"},
                         self.statuses(("lib_bad_id", "runtime",
                                        "Artistic-2.0")))

    def test_review_license_reports_review_without_blocking(self):
        self.assertEqual({"gpb_like": "review"},
                         self.statuses(("gpb_like", "build", "LGPL")))


class CliTests(unittest.TestCase):
    def test_evaluate_clean_inventory_exits_zero(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.json"
            rc, stdout, _ = run_cli(
                "evaluate", "--inventory", str(FIXTURES / "inventory-clean.tsv"),
                "--policy", str(POLICY), "--out", str(out))
            self.assertEqual(0, rc, stdout)
            self.assertIn("blocked=0", stdout)
            self.assertIn("review_unknown", stdout)
            report = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual("OK", report["status"])
            by_name = {e["name"]: e for e in report["entries"]}
            self.assertEqual("exception", by_name["prop_gpl"]["status"])
            self.assertEqual("review", by_name["gpb_like"]["status"])
            self.assertEqual("review_unknown",
                             by_name["lib_unknown_base"]["status"])
            self.assertEqual("approved",
                             by_name["lib_or"]["license_class"])
            self.assertEqual("approved",
                             by_name["lib_alias"]["license_class"])

    def test_evaluate_negative_inventory_exits_one(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.json"
            rc, _, stderr = run_cli(
                "evaluate", "--inventory",
                str(FIXTURES / "inventory-negative.tsv"),
                "--policy", str(POLICY), "--out", str(out))
            self.assertEqual(1, rc)
            self.assertIn("BLOCKED", stderr)
            report = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual("BLOCKED", report["status"])
            by_name = {e["name"]: e for e in report["entries"]}
            self.assertEqual("blocked_prohibited",
                             by_name["gpl_runtime"]["status"])
            self.assertEqual("blocked_new_unknown",
                             by_name["lib_unknown_new"]["status"])
            self.assertEqual("blocked_unclassified",
                             by_name["lib_bad_id"]["status"])
            self.assertEqual("exception", by_name["prop_gpl"]["status"])
            self.assertEqual("blocked_prohibited",
                             by_name["lib_wrong_exc_scope"]["status"])

    def test_evaluate_rejects_baseline_entry_that_no_longer_is_unknown(self):
        # The baseline may only shrink: once the inventory classifies a
        # baseline dependency, keeping its entry hides the real class.
        with tempfile.TemporaryDirectory() as tmp:
            stale = Path(tmp) / "stale.tsv"
            stale.write_text(
                "# name\tversion\tscope\tlicense\tevidence\tnote\n"
                "lib_unknown_base\t1.0\truntime\tApache-2.0\tlicense_body\t\n",
                encoding="utf-8")
            rc, _, stderr = run_cli("evaluate", "--inventory", str(stale),
                                    "--policy", str(POLICY))
            self.assertEqual(2, rc, stderr)
            self.assertIn("stale entries", stderr)
            self.assertIn("lib_unknown_base now resolves to Apache-2.0", stderr)

    def test_evaluate_does_not_judge_baseline_entries_absent_from_the_inventory(self):
        # A scope-partial inventory (no test tree fetched) cannot classify a
        # dependency it does not list; that is not a stale entry.
        with tempfile.TemporaryDirectory() as tmp:
            partial = Path(tmp) / "partial.tsv"
            partial.write_text(
                "# name\tversion\tscope\tlicense\tevidence\tnote\n"
                "lib_plain\t1.0\truntime\tApache-2.0\tlicense_body\t\n",
                encoding="utf-8")
            rc, stdout, _ = run_cli("evaluate", "--inventory", str(partial),
                                    "--policy", str(POLICY))
            self.assertEqual(0, rc, stdout)
            self.assertIn("blocked=0", stdout)

    def test_evaluate_stdin_inventory(self):
        tsv = (FIXTURES / "inventory-clean.tsv").read_text(encoding="utf-8")
        proc = subprocess.run(
            [sys.executable, str(CHECKER), "evaluate", "--inventory", "-",
             "--policy", str(POLICY)],
            input=tsv, capture_output=True, text=True)
        self.assertEqual(0, proc.returncode, proc.stderr)

    def test_evaluate_rejects_malformed_inventory_scope(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.tsv"
            bad.write_text(
                "lib_ok\t1.0.0\tsomewhere\tMIT\tlicense_body\t\n",
                encoding="utf-8")
            rc, _, stderr = run_cli("evaluate", "--inventory", str(bad),
                                    "--policy", str(POLICY))
            self.assertEqual(2, rc)
            self.assertIn("unknown scope", stderr)

    def test_evaluate_rejects_duplicate_dependency(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad = Path(tmp) / "bad.tsv"
            bad.write_text(
                "lib_ok\t1.0.0\truntime\tMIT\tlicense_body\t\n"
                "lib_ok\t2.0.0\truntime\tMIT\tlicense_body\t\n",
                encoding="utf-8")
            rc, _, stderr = run_cli("evaluate", "--inventory", str(bad),
                                    "--policy", str(POLICY))
            self.assertEqual(2, rc)
            self.assertIn("duplicate dependency", stderr)

    def test_evaluate_fails_closed_on_invalid_policy(self):
        with tempfile.TemporaryDirectory() as tmp:
            bad_policy = Path(tmp) / "policy.yml"
            bad_policy.write_text(
                "schema_version: 1\n"
                "classes:\n"
                "  approved: [MIT]\n"
                "  review: []\n"
                "  prohibited: []\n",
                encoding="utf-8")
            rc, _, stderr = run_cli(
                "evaluate", "--inventory",
                str(FIXTURES / "inventory-clean.tsv"),
                "--policy", str(bad_policy))
            self.assertEqual(2, rc)
            self.assertIn("fail-closed", stderr)

    def test_policy_subcommand_reports_broken_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            broken = Path(tmp) / "policy.yml"
            broken.write_text("schema_version: 2\n", encoding="utf-8")
            # `policy` validates the repository policy; drive the validator
            # directly for the broken-document exit path.
            self.assertEqual(
                ["license policy must be a schema_version 1 mapping"],
                clp.validate_policy(clp.load_yaml(broken), REPO))


if __name__ == "__main__":
    unittest.main()
