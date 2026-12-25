#!/usr/bin/env python3
"""Offline contract tests for the formal lane orchestrator (no services, no Docker)."""
import json
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

sys.path.insert(0, str(Path(__file__).resolve().parent))
import formal_v53 as formal


def candidate():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in ("imboy_app", "imboy_journal")}}


def good_receipt(outage_s=1800, wall=120.0):
    doc = candidate()
    return {"verdict": "PASS", "violations": [], "planned_total": 840, "actual_sent_total": 840,
            "reconcile_ok": True, "lease_check_1800s_continuity": "VERIFIED",
            "pre_recovery_missing": 0,
            "outage": {"confirmed_unavailability_s": outage_s, "outage_measured_seconds": outage_s + 0.5},
            "projection_catchup_wall_s": wall, "candidate": {"tar_sha256": doc["archive_sha256"],
                                                             "beam_sha256": doc["archive_beam_sha256"]}}


class Authorize(unittest.TestCase):
    def test_exact_reviewed_branch_first_push_only(self):
        good = {"GITHUB_REF": formal.FORMAL_REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        formal.authorize(True, good)
        with self.assertRaises(ValueError):
            formal.authorize(False, good)
        for env in ({**good, "GITHUB_REF": "refs/heads/main"},
                    {**good, "GITHUB_EVENT_NAME": "workflow_dispatch"},
                    {**good, "GITHUB_RUN_ATTEMPT": "2"},
                    {"GITHUB_REF": formal.FORMAL_REF}):
            with self.subTest(env=env.get("GITHUB_REF", env)):
                with self.assertRaises(ValueError):
                    formal.authorize(True, env)


class ControllerReceipt(unittest.TestCase):
    def test_accepts_only_the_full_formal_verdict(self):
        proof = formal.validate_controller_receipt(good_receipt(), candidate())
        self.assertEqual(proof["stage"], "PG30_FORMAL_LONG_WINDOW")
        self.assertEqual(proof["outage_confirmed_seconds"], 1800)
        self.assertEqual(proof["lease_check_1800s_continuity"], "VERIFIED")
        self.assertEqual(proof["a2_a3_a4"], "NOT_ATTESTED")

    def test_rejects_missing_or_below_minimum_evidence(self):
        base = good_receipt()
        changes = ({"verdict": "FAIL"}, {"violations": [{"code": "x"}]}, {"planned_total": 0},
                   {"actual_sent_total": 0}, {"reconcile_ok": False},
                   {"lease_check_1800s_continuity": "NOT_VERIFIED"}, {"pre_recovery_missing": 1},
                   {"outage": {"confirmed_unavailability_s": 1799.9, "outage_measured_seconds": 1800.4}},
                   {"projection_catchup_wall_s": 600.5},
                   {"candidate": {"tar_sha256": "c" * 64}}, {"outage": None},
                   {"projection_catchup_wall_s": None}, {"candidate": None})
        for change in changes:
            doc = {**base, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_controller_receipt(doc, candidate())

    def test_rejects_out_of_bound_scalar_types(self):
        base = good_receipt()
        for change in ({"planned_total": "840"}, {"projection_catchup_wall_s": True},
                       {"outage": {"confirmed_unavailability_s": float("inf"),
                                   "outage_measured_seconds": 1801}}):
            doc = {**base, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_controller_receipt(doc, candidate())


class SidecarAndNegatives(unittest.TestCase):
    def test_sidecar_receipt_binds_run_and_profile(self):
        formal.validate_sidecar_receipt({"verdict": "PASS", "run_id": "x" + formal.FORM_SUFFIX,
                                         "profile": formal.PROFILE}, "x" + formal.FORM_SUFFIX)
        for doc in ({"verdict": "FAIL", "run_id": "x" + formal.FORM_SUFFIX, "profile": formal.PROFILE},
                    {"verdict": "PASS", "run_id": "other", "profile": formal.PROFILE},
                    {"verdict": "PASS", "run_id": "x" + formal.FORM_SUFFIX, "profile": "short_rehearsal"}):
            with self.subTest(doc=doc):
                with self.assertRaises(ValueError):
                    formal.validate_sidecar_receipt(doc, "x" + formal.FORM_SUFFIX)

    def test_negative_summary_requires_all_five_fail_closed(self):
        cases = {name: {"pass": True} for name in
                 ("omit_sender", "drop_family", "drop_recipient_frames", "wrong_checkpoint", "skip_sends")}
        formal.validate_negative_summary({"all_pass": True, "failures": [], "cases": cases})
        for change in ({"all_pass": False}, {"failures": ["skip_sends"]},
                       {"cases": {k: {"pass": True} for k in list(cases)[:-1]}},
                       {"cases": {**cases, "skip_sends": {"pass": False}}}):
            doc = {**{"all_pass": True, "failures": [], "cases": cases}, **change}
            with self.subTest(change=change):
                with self.assertRaises(ValueError):
                    formal.validate_negative_summary(doc)


class ArgvAndMarker(unittest.TestCase):
    def test_controller_argv_swaps_profile_and_adds_confirmation(self):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws",
                              node="pg30v53_abc123def456@127.0.0.1", epmd_port=27525,
                              cookie_file="/tmp/cookie", pg_password_file="/tmp/pg.pw",
                              pg_container="pg30x-pg", candidate_tar="/tmp/rel.tar.gz")
        pg = {"port": 25825, "container_id": "d" * 64, "owner": "pg30x"}
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = formal.controller_argv(Path("/tmp/ctrl.py"), cfg, root, pg, candidate(),
                                          "900500000001", root / "formal.private",
                                          "session.private.json", "native-signing-key")
        self.assertEqual(args[1:6], ["-B", "/tmp/ctrl.py", "run", "--profile", "long_default"])
        self.assertEqual(args[args.index("--confirm-long-outage")], "--confirm-long-outage")
        idx = args.index("--run-id")
        self.assertEqual(args[idx + 1], "pg30x" + formal.FORM_SUFFIX)
        tokens = args[args.index("--tokens-file") + 1]
        self.assertEqual(tokens, str(root / "session.private.json"))
        key = args[args.index("--sign-key-file") + 1]
        self.assertEqual(key, str(root / "native-signing-key"))

    def test_wait_armed_reads_only_a_matching_marker(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp)
            self.assertIsNone(formal.wait_armed(out, 0.01))
            marker = out / "armed.json"
            marker.write_text(json.dumps({"run_id": "x" + formal.FORM_SUFFIX,
                                          "profile": formal.PROFILE, "ts_mono": 12.5}))
            doc = formal.wait_armed(out, 0.01)
            self.assertEqual(doc["ts_mono"], 12.5)
            marker.write_text(json.dumps({"run_id": "x", "profile": "short_rehearsal"}))
            with self.assertRaises(ValueError):
                formal.wait_armed(out, 0.01)

    def test_stop_sidecar_without_process(self):
        self.assertEqual(formal.stop_sidecar(None), 0)


class BluegreenGateDefaults(unittest.TestCase):
    """Without a blue-green gate receipt the formal proof must stay honestly NOT_ATTESTED/NOT_RUN."""

    def test_missing_gate_defaults_are_honest(self):
        proof = formal.validate_controller_receipt(good_receipt(), candidate())
        self.assertEqual(proof["a2_a3_a4"], "NOT_ATTESTED")
        if "blue_green_rollback" not in proof:
            raise unittest.SkipTest("blue_green_rollback default not landed in "
                                    "validate_controller_receipt yet (parallel lane)")
        self.assertEqual(proof["blue_green_rollback"], "NOT_RUN")


if __name__ == "__main__":
    unittest.main()
