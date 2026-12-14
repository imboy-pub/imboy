"""Old/new producer-consumer fixtures and fail-closed receipt probes for NEW-09 (issue #250)."""
import contextlib
import io
import json
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[3]))

from scripts.checks.contracts import contract_compat as compat
from scripts.checks.contracts import contract_impact as impact

FIXTURES = Path(__file__).resolve().parents[2] / "fixtures" / "contract_compat"
FLUTTER, ADMIN = "imboy-pub/imboy-flutter", "imboy-pub/imboy-admin-frontend"
ERROR_CODE_CHECK = "contract-gates / Error code contract (hrl ↔ generated dart)"
PROTO_CHECK = "contract-gates / Proto regen drift (imboy.proto ↔ lib/service/protocol)"
BACKEND_SHA, BASE_SHA, FLUTTER_SHA = "a" * 40, "b" * 40, "c" * 40
LINK = f"Paired consumer: https://github.com/{FLUTTER}/commit/{FLUTTER_SHA}"


def document():
    return impact.load_map(impact.MAP_PATH)


def manifest():
    return json.loads((FIXTURES / "manifest.json").read_text(encoding="utf-8"))["cases"]


def entry(verdict, added=(), removed=(), changed=(), direction="producer_first_additive"):
    return {"direction": direction, "verdict": verdict, "added": list(added),
            "removed": list(removed), "changed": list(changed)}


def plan_for(impacted, body="", acks=(), unclassified=(), compat_entries=None):
    compat_entries = compat_entries or {family: entry("UNCHANGED") for family in impacted}
    return compat.build_plan(document(), BASE_SHA, impacted, list(unclassified),
                             compat_entries, list(acks), body)


def linked_plan(impacted=("error_codes",), verdict="ADDITIVE"):
    return plan_for(list(impacted), body=LINK,
                    compat_entries={family: entry(verdict) for family in impacted})


def valid_receipt(impacted=("error_codes",)):
    outcomes = {ERROR_CODE_CHECK: "success", PROTO_CHECK: "success"}
    checked = {(FLUTTER, ERROR_CODE_CHECK): FLUTTER_SHA, (FLUTTER, PROTO_CHECK): FLUTTER_SHA}
    return compat.build_receipt(linked_plan(impacted), BACKEND_SHA, outcomes, checked)


def verify(receipt, **options):
    backend_sha = options.pop("backend_sha", BACKEND_SHA)
    return compat.verify_receipt(receipt, document(), backend_sha=backend_sha, **options)


def fixture_read(case_id):
    def read(rev, path):
        target = FIXTURES / case_id / rev / path
        return target.read_text(encoding="utf-8") if target.is_file() else None
    return read


def temp_repo():
    """A one-commit git repository; returns (directory, HEAD sha)."""
    directory = Path(tempfile.mkdtemp())
    def git(*args):
        subprocess.run(["git", "-C", str(directory), *args], check=True, capture_output=True)
    git("init", "-q")
    git("config", "user.email", "fixture@example.com")
    git("config", "user.name", "fixture")
    (directory / "file.txt").write_text("candidate\n", encoding="utf-8")
    git("add", "file.txt")
    git("commit", "-qm", "candidate")
    head = subprocess.run(["git", "-C", str(directory), "rev-parse", "HEAD"], check=True,
                          capture_output=True, text=True).stdout.strip()
    return directory, head


class OldNewFixtureTests(unittest.TestCase):
    def test_manifest_fixtures_match_their_verdicts(self):
        for case in manifest():
            with self.subTest(case=case["id"]):
                report = compat.compat_report(document(), [case["family"]], fixture_read(case["id"]), "old", "new")
                found = report[case["family"]]
                self.assertEqual(case["verdict"], found["verdict"])
                self.assertEqual(sorted(case["added"]), found["added"])
                self.assertEqual(sorted(case["removed"]), found["removed"])
                self.assertEqual(sorted(case["changed"]), found["changed"])

    def test_positive_and_negative_fixtures_are_both_present(self):
        verdicts = [case["verdict"] for case in manifest()]
        self.assertIn("ADDITIVE", verdicts)
        self.assertIn("UNCHANGED", verdicts)
        self.assertEqual({"BREAKING", "LOCKSTEP_CHANGE"} - set(verdicts), set())

    def test_proto_parser_tracks_nested_oneof_map_and_enum_scopes(self):
        text = (FIXTURES / "proto_additive" / "old" / "src/imboy.proto").read_text(encoding="utf-8")
        keys = set(compat.proto_inventory(text))
        self.assertLessEqual({"IMBoyMessage.id=1", "IMBoyMessage.Inner.x=1", "IMBoyMessage.text=8",
                              "IMBoyMessage.blob=9", "IMBoyMessage.tags=10", "MsgDirection.SEND=1"}, keys)
        self.assertNotIn("IMBoyMessage.id=9", keys)  # a comment is not a field

    def test_every_parsed_family_is_declared_and_parses_real_sources(self):
        declared = {family["id"] for family in document()["families"]}
        self.assertLessEqual(set(compat.FAMILY_SOURCES), declared)
        for family, (path, parser) in compat.FAMILY_SOURCES.items():
            with self.subTest(family=family):
                inventory = compat.PARSERS[parser]((impact.REPO / path).read_text(encoding="utf-8"))
                self.assertTrue(inventory)

    def test_missing_source_is_not_analyzed(self):
        report = compat.compat_report(document(), ["error_codes"], lambda rev, path: None, "old", "new")
        self.assertEqual("NOT_ANALYZED", report["error_codes"]["verdict"])

    def test_real_repository_self_comparison_is_unchanged(self):
        report = compat.compat_report(document(), list(compat.FAMILY_SOURCES), compat.git_read, "HEAD", "HEAD")
        self.assertEqual({entry["verdict"] for entry in report.values()}, {"UNCHANGED"})


class PlanTests(unittest.TestCase):
    def test_changed_contract_with_linked_candidate_is_ok(self):
        plan = linked_plan()
        self.assertEqual("OK", plan["status"])
        self.assertEqual(0, compat.plan_exit_code(plan["status"]))
        self.assertEqual(FLUTTER_SHA, plan["reruns"]["flutter_error_code"]["ref"])
        self.assertEqual("true", compat.github_outputs(plan)["rerun_flutter_error_code"])

    def test_exact_sha_family_without_a_linked_candidate_is_blocked(self):
        plan = plan_for(["error_codes"])
        self.assertEqual("BLOCKED_NO_CANDIDATE", plan["status"])
        self.assertEqual(2, compat.plan_exit_code(plan["status"]))

    def test_breaking_change_needs_an_explicit_acknowledgement(self):
        blocked = linked_plan(verdict="BREAKING")
        self.assertEqual("BLOCKED_BREAKING", blocked["status"])
        self.assertEqual(3, compat.plan_exit_code(blocked["status"]))
        acknowledged = plan_for(["error_codes"], body=LINK, acks=["ERROR_CODES"],
                                compat_entries={"error_codes": entry("BREAKING")})
        self.assertEqual("OK", acknowledged["status"])
        self.assertEqual(["error_codes"], acknowledged["acknowledged_breaking"])

    def test_acknowledgement_of_another_family_does_not_help(self):
        plan = plan_for(["error_codes"], body=LINK, acks=["rest_endpoints"],
                        compat_entries={"error_codes": entry("BREAKING")})
        self.assertEqual("BLOCKED_BREAKING", plan["status"])
        self.assertEqual([], plan["acknowledged_breaking"])

    def test_unclassified_change_blocks_before_anything_else(self):
        plan = plan_for(["error_codes"], body=LINK, unclassified=[".contract/rogue.json"])
        self.assertEqual("BLOCKED_UNCLASSIFIED", plan["status"])
        self.assertEqual(2, compat.plan_exit_code(plan["status"]))

    def test_ambiguous_candidate_links_fail_closed(self):
        with self.assertRaisesRegex(ValueError, "ambiguous"):
            plan_for(["error_codes"], body=LINK + f" and https://github.com/{FLUTTER}/commit/{'d' * 40}")

    def test_pull_link_resolves_to_the_pull_head_ref(self):
        plan = plan_for(["error_codes"], body=f"https://github.com/{FLUTTER}/pull/42")
        self.assertEqual("OK", plan["status"])
        self.assertEqual("refs/pull/42/head", plan["reruns"]["flutter_error_code"]["ref"])

    def test_links_of_other_repositories_are_ignored(self):
        plan = plan_for(["error_codes"], body=f"https://github.com/{ADMIN}/commit/{'e' * 40}")
        self.assertEqual("BLOCKED_NO_CANDIDATE", plan["status"])

    def test_ci_check_consumers_do_not_require_a_link(self):
        plan = plan_for(["rest_endpoints", "enterprise_business_sql"])
        self.assertEqual("OK", plan["status"])
        self.assertTrue(all(row["candidate"] is None for row in plan["consumers"]))
        self.assertEqual("", plan["reruns"]["admin_cross_repo"]["ref"])

    def test_review_gated_consumer_never_gets_a_candidate(self):
        plan = plan_for(["ws_actions_upstream"], body=LINK)
        row = next(row for row in plan["consumers"] if row["evidence_policy"] == "review_required")
        self.assertIsNone(row["candidate"])
        self.assertNotIn("flutter_error_code", plan["reruns"])

    def test_no_impact_has_no_reruns(self):
        plan = plan_for([])
        self.assertEqual("OK", plan["status"])
        self.assertEqual({}, plan["reruns"])


class ReceiptTests(unittest.TestCase):
    def test_valid_receipt_passes(self):
        self.assertEqual([], verify(valid_receipt()))

    def test_stale_backend_sha_blocks(self):
        errors = verify(valid_receipt(), backend_sha="f" * 40)
        self.assertTrue(any("stale receipt: backend_sha" in error for error in errors), errors)

    def test_stale_base_sha_blocks(self):
        errors = verify(valid_receipt(), base_sha="e" * 40)
        self.assertTrue(any("stale receipt: base_sha" in error for error in errors), errors)

    def test_missing_consumer_blocks(self):
        receipt = valid_receipt()
        receipt["consumers"] = []
        errors = verify(receipt)
        self.assertTrue(any("no consumer rows" in error for error in errors), errors)

    def test_no_impact_receipt_is_valid_without_consumer_rows(self):
        receipt = compat.build_receipt(plan_for([]), BACKEND_SHA, {}, {})
        self.assertEqual([], receipt["consumers"])
        self.assertEqual([], verify(receipt))

    def test_consumer_row_missing_for_one_impacted_family_blocks(self):
        receipt = valid_receipt(("error_codes", "proto_messages"))
        receipt["consumers"] = [row for row in receipt["consumers"] if row["required_check"] != PROTO_CHECK]
        self.assertIn("missing consumer evidence for family: proto_messages", verify(receipt))

    def test_failed_consumer_check_blocks(self):
        receipt = compat.build_receipt(linked_plan(), BACKEND_SHA, {ERROR_CODE_CHECK: "failure"},
                                       {(FLUTTER, ERROR_CODE_CHECK): FLUTTER_SHA})
        self.assertIn(f"consumer check is FAIL: {FLUTTER} / {ERROR_CODE_CHECK}", verify(receipt))

    def test_skipped_consumer_check_blocks(self):
        receipt = compat.build_receipt(linked_plan(), BACKEND_SHA, {ERROR_CODE_CHECK: "skipped"},
                                       {(FLUTTER, ERROR_CODE_CHECK): FLUTTER_SHA})
        self.assertIn(f"consumer check is SKIPPED: {FLUTTER} / {ERROR_CODE_CHECK}", verify(receipt))

    def test_check_that_never_reported_blocks(self):
        receipt = compat.build_receipt(linked_plan(), BACKEND_SHA, {}, {(FLUTTER, ERROR_CODE_CHECK): FLUTTER_SHA})
        self.assertIn(f"consumer check is MISSING: {FLUTTER} / {ERROR_CODE_CHECK}", verify(receipt))

    def test_pass_without_an_exact_consumer_sha_blocks(self):
        receipt = valid_receipt()
        receipt["consumers"][0]["sha"] = None
        self.assertIn(f"PASS without an exact 40-hex consumer SHA: {FLUTTER} / {ERROR_CODE_CHECK}", verify(receipt))

    def test_undeclared_consumer_check_blocks(self):
        receipt = valid_receipt()
        receipt["consumers"][0]["required_check"] = "some other check"
        errors = verify(receipt)
        self.assertTrue(any("not declared in the impact map" in error for error in errors), errors)

    def test_review_gated_consumer_blocks_unless_explicitly_allowed(self):
        receipt = compat.build_receipt(plan_for(["ws_actions_upstream"]), BACKEND_SHA, {}, {})
        self.assertEqual("REVIEW_REQUIRED", receipt["consumers"][0]["status"])
        self.assertTrue(verify(receipt))
        self.assertEqual([], verify(receipt, allow_review_required=True))

    def test_allow_flag_does_not_rescue_a_ci_check_row(self):
        built = compat.build_receipt(plan_for(["rest_endpoints"]), BACKEND_SHA, {}, {})
        self.assertTrue(all(row["status"] == "MISSING" for row in built["consumers"]))
        self.assertTrue(verify(built, allow_review_required=True))

    def test_unknown_family_blocks(self):
        receipt = valid_receipt()
        receipt["impacted_families"].append("not_a_family")
        self.assertIn("unknown contract family: not_a_family", verify(receipt))

    def test_unclassified_path_blocks(self):
        receipt = valid_receipt()
        receipt["unclassified"] = [".contract/rogue.json"]
        self.assertIn("unclassified contract-adjacent change: .contract/rogue.json", verify(receipt))

    def test_breaking_change_without_acknowledgement_blocks(self):
        receipt = compat.build_receipt(linked_plan(verdict="BREAKING"), BACKEND_SHA,
                                       {ERROR_CODE_CHECK: "success"}, {(FLUTTER, ERROR_CODE_CHECK): FLUTTER_SHA})
        self.assertIn("breaking change not acknowledged: error_codes", verify(receipt))

    def test_malformed_receipt_blocks(self):
        self.assertEqual(1, len(verify({"schema_version": 2})))
        self.assertEqual(1, len(verify("not a receipt")))


class CliTests(unittest.TestCase):
    def run_cli(self, *argv):
        stdout, stderr = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(stdout), contextlib.redirect_stderr(stderr):
            code = compat.main(list(argv))
        return code, stdout.getvalue(), stderr.getvalue()

    def body(self, text):
        with tempfile.NamedTemporaryFile("w", suffix=".md", delete=False) as stream:
            stream.write(text)
            return Path(stream.name)

    def test_candidate_cli_missing_ambiguous_and_pull(self):
        ambiguous = LINK + f" https://github.com/{FLUTTER}/commit/{'d' * 40}"
        for text in ("no link here", ambiguous, f"see {FLUTTER}/pull/7"):
            with self.subTest(text=text[:24]):
                code, _, err = self.run_cli("candidate", "--body", str(self.body(text)), "--repo", FLUTTER)
                self.assertEqual((2, True), (code, "NEW-09 gate" in err))
        code, out, _ = self.run_cli("candidate", "--body",
                                    str(self.body(f"https://github.com/{FLUTTER}/pull/7")), "--repo", FLUTTER)
        self.assertEqual(0, code)
        self.assertEqual({"kind": "pull", "ref": "refs/pull/7/head"}, json.loads(out))

    def test_plan_cli_end_to_end_on_a_real_diff(self):
        directory = Path(tempfile.mkdtemp())
        def git(*args):
            subprocess.run(["git", "-C", str(directory), *args], check=True, capture_output=True)
        git("init", "-q")
        git("config", "user.email", "f@example.com")
        git("config", "user.name", "f")
        target = directory / "include" / "error_code.hrl"
        target.parent.mkdir(parents=True)
        old = (FIXTURES / "error_codes_additive" / "old" / "include" / "error_code.hrl").read_text(encoding="utf-8")
        new = (FIXTURES / "error_codes_additive" / "new" / "include" / "error_code.hrl").read_text(encoding="utf-8")
        target.write_text(old, encoding="utf-8")
        git("add", "-A")
        git("commit", "-qm", "old")
        base = subprocess.run(["git", "-C", str(directory), "rev-parse", "HEAD"], check=True,
                              capture_output=True, text=True).stdout.strip()
        target.write_text(new, encoding="utf-8")
        git("commit", "-qam", "new")
        cwd = os.getcwd()
        os.chdir(directory)
        try:
            code, out, _ = self.run_cli("plan", "--base", "HEAD~1", "--format", "json")
            self.assertEqual((2, "BLOCKED_NO_CANDIDATE"), (code, json.loads(out)["status"]))
            code, out, _ = self.run_cli("plan", "--base", "HEAD~1", "--body", str(self.body(LINK)), "--format", "json")
            plan = json.loads(out)
            self.assertEqual(0, code)
            self.assertEqual(base, plan["base_sha"])  # a ref name is stored as its commit
            self.assertEqual(["error_codes"], plan["impacted_families"])
            self.assertEqual("ADDITIVE", plan["compat"]["error_codes"]["verdict"])
            self.assertEqual(["ERR_NEW_THING"], plan["compat"]["error_codes"]["added"])
        finally:
            os.chdir(cwd)

    def test_receipt_and_verify_cli_with_a_real_checkout(self):
        checkout, head = temp_repo()
        with tempfile.TemporaryDirectory() as tmp:
            plan_file, receipt_file = Path(tmp) / "plan.json", Path(tmp) / "receipt.json"
            plan_file.write_text(json.dumps(linked_plan()), encoding="utf-8")
            common = ["--plan", str(plan_file), "--backend-sha", BACKEND_SHA, "--out", str(receipt_file),
                      "--checkout", f"{FLUTTER}|exact_sha_receipt={checkout}"]
            code, out, _ = self.run_cli("receipt", *common)
            self.assertEqual(2, code)  # the consumer check never reported: BLOCKED
            self.assertIn("**MISSING**", out)
            code, out, _ = self.run_cli("receipt", *common, "--outcome", f"{ERROR_CODE_CHECK}=success")
            self.assertEqual(0, code, out)
            receipt = json.loads(receipt_file.read_text(encoding="utf-8"))
            self.assertEqual(("PASS", head), (receipt["status"], receipt["consumers"][0]["sha"]))
            code, _, _ = self.run_cli("verify-receipt", "--receipt", str(receipt_file), "--backend-sha", BACKEND_SHA)
            self.assertEqual(0, code)
            code, _, err = self.run_cli("verify-receipt", "--receipt", str(receipt_file), "--backend-sha", "f" * 40)
            self.assertEqual((2, True), (code, "stale receipt" in err))

    def test_review_gated_receipt_is_never_reported_as_pass(self):
        with tempfile.TemporaryDirectory() as tmp:
            plan_file, receipt_file = Path(tmp) / "plan.json", Path(tmp) / "receipt.json"
            plan_file.write_text(json.dumps(plan_for(["ws_actions_upstream"])), encoding="utf-8")
            common = ["--plan", str(plan_file), "--backend-sha", BACKEND_SHA, "--out", str(receipt_file)]
            code, _, _ = self.run_cli("receipt", *common)
            stored = json.loads(receipt_file.read_text(encoding="utf-8"))
            self.assertEqual((2, "BLOCKED"), (code, stored["status"]))
            code, out, _ = self.run_cli("receipt", *common, "--allow-review-required")
            stored = json.loads(receipt_file.read_text(encoding="utf-8"))
            self.assertEqual((0, "PASS_WITH_REVIEW_GATED", "REVIEW_REQUIRED"),
                             (code, stored["status"], stored["consumers"][0]["status"]))
            self.assertIn("PASS_WITH_REVIEW_GATED", out)

    def test_receipt_rejects_unknown_outcome(self):
        plan_file = Path(tempfile.mkdtemp()) / "plan.json"
        plan_file.write_text(json.dumps(linked_plan()), encoding="utf-8")
        code, _, err = self.run_cli("receipt", "--plan", str(plan_file), "--backend-sha", BACKEND_SHA,
                                    "--out", str(plan_file.with_name("r.json")),
                                    "--outcome", f"{ERROR_CODE_CHECK}=green")
        self.assertEqual((2, True), (code, "unknown check outcome" in err))


if __name__ == "__main__":
    unittest.main()
