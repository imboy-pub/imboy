#!/usr/bin/env python3
"""Offline contract tests for the formal lane verdict and the live formal mode.

The formal lane may only publish a PASS verdict after the blue-green proof,
the fixed 95s short proof and the 1800s formal window proof all validate
against the same owned candidate. Diagnostics, missing proofs, tampered
receipts and failed lanes must never produce a PASS line.
"""
import ast
import copy
import inspect
import io
import json
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bluegreen_proof_v53 as proof
import formal_v53 as formal
import formal_verdict_v53 as verdict
import live_v53 as live
import prepare_v53 as prep
import short_v53 as short
from test_bluegreen_proof import candidate, native_doc, pg_param, receipt

HEX = "9" * 64


def bg_doc(verdict_name="HOLD", kind="HOLD"):
    doc = receipt(verdict_name, kind)
    return proof.build_proof(doc, native_doc(doc), candidate(), pg_param())


def short_doc():
    return {"stage": "NATIVE_PHASE1_FIXED_95S_SHORT", "profile": short.PROFILE, "verdict": "PASS",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "candidate": {"tar_sha256": candidate()["archive_sha256"],
                          "beam_sha256": candidate()["archive_beam_sha256"]},
            "observed_unavailability_s": 95.4, "observed_sql_recovery_s": 100.2,
            "pg_ready_to_reconcile_s": 3.5,
            "planned_business_units": short.BUSINESS_UNITS,
            "observed_business_units": short.BUSINESS_UNITS,
            "planned_primary_sends": short.PRIMARY_SENDS,
            "observed_primary_sends": short.PRIMARY_SENDS,
            "observed_live_ws_devices": 4, "observed_online_and_offline_devices": 5,
            "offline_ack_replay": True, "stock_receipt_sha256": HEX,
            "negative_controls": "NOT_RUN", "formal_pg30": "NOT_RUN", "a2_a3_a4": "NOT_ATTESTED"}


def formal_doc():
    return {"stage": "PG30_FORMAL_LONG_WINDOW", "profile": formal.PROFILE,
            "outage_planned_seconds": formal.OUTAGE_S,
            "outage_confirmed_seconds": 1800.2, "outage_measured_seconds": 1801.0,
            "projection_catchup_wall_s": 12.5, "lease_check_1800s_continuity": "VERIFIED",
            "planned_total": 840, "actual_sent_total": 840,
            "negative_controls": "PASS", "short_window": "PASS", "rtc_sidecar": "PASS",
            "a2_a3_a4": "PASS", "blue_green_rollback": "PASS",
            "backend_head": prep.BACKEND, "backend_tree": prep.TREE, "journal_head": prep.JOURNAL,
            "candidate": {"tar_sha256": candidate()["archive_sha256"]},
            "negative_receipts": {name: HEX for name in formal.NEGATIVES},
            "short_receipt_sha256": HEX, "rtc_receipt_sha256": HEX, "stock_receipt_sha256": HEX}


class VerdictValidation(unittest.TestCase):
    def test_complete_formal_receipts_yield_all_pass(self):
        got, public = verdict.build_verdict(short_doc(), formal_doc(), bg_doc(), candidate(), pg_param())
        self.assertEqual(got, {"phase1_live_readiness": "PASS", "short_window": "PASS",
                               "negative_controls": "PASS", "formal_pg30": "PASS",
                               "blue_green_rollback": "PASS", "a2_a3_a4": "PASS",
                               "own_01_16": "NOT_ATTESTED"})
        self.assertEqual(public["formal"]["outage_confirmed_seconds"], 1800.2)
        self.assertEqual(public["bluegreen"]["stage"], formal.BLUEGREEN_STAGE)
        text = verdict.verdict_text(got, {"formal": HEX, "short": HEX, "bluegreen": HEX})
        for key in verdict.PASS_KEYS:
            self.assertIn(f"{key}=PASS", text)
        self.assertIn("own_01_16=NOT_ATTESTED", text)

    def test_attested_receipt_carries_own_status(self):
        got, _ = verdict.build_verdict(short_doc(), formal_doc(), bg_doc("PASS", "DUALSLOT_PASS"),
                                       candidate(), pg_param())
        self.assertEqual(got["own_01_16"], "ATTESTED")

    def test_diagnostic_bluegreen_document_is_refused(self):
        doc = bg_doc()
        doc["stage"] = formal.DIAGNOSTIC_STAGE
        doc["verdict"] = "DIAGNOSTIC_ONLY"
        with self.assertRaises(ValueError):
            verdict.build_verdict(short_doc(), formal_doc(), doc, candidate(), pg_param())

    def test_formal_proof_must_carry_every_gate(self):
        for key, value in (("outage_confirmed_seconds", 1799.9), ("outage_measured_seconds", 1799.9),
                           ("short_window", "NOT_RUN"), ("negative_controls", "NOT_RUN"),
                           ("a2_a3_a4", "NOT_ATTESTED"), ("blue_green_rollback", "NOT_RUN"),
                           ("rtc_sidecar", "NOT_RUN"), ("lease_check_1800s_continuity", "NOT_VERIFIED"),
                           ("projection_catchup_wall_s", 600.5), ("candidate", {"tar_sha256": "c" * 64}),
                           ("negative_receipts", {}), ("negative_receipts", {"skip_sends": HEX}),
                           ("short_receipt_sha256", "short")):
            with self.subTest(key=key):
                doc = formal_doc()
                doc[key] = value
                with self.assertRaises(ValueError):
                    verdict.build_verdict(short_doc(), doc, bg_doc(), candidate(), pg_param())

    def test_short_proof_must_be_the_fixed_reviewed_window(self):
        for key, value in (("observed_unavailability_s", 94.9), ("observed_sql_recovery_s", 94.9),
                           ("observed_business_units", 111), ("observed_live_ws_devices", 3),
                           ("offline_ack_replay", False), ("verdict", "FAIL"),
                           ("candidate", {"tar_sha256": "c" * 64}),
                           ("profile", "long_default"), ("stock_receipt_sha256", "x")):
            with self.subTest(key=key):
                doc = short_doc()
                doc[key] = value
                with self.assertRaises(ValueError):
                    verdict.build_verdict(doc, formal_doc(), bg_doc(), candidate(), pg_param())


class VerdictCli(unittest.TestCase):
    def write_inputs(self, root, short_value=None, formal_value=None, bg_value=None):
        owned = root / "owned"
        evidence = root / "evidence"
        owned.mkdir()
        evidence.mkdir()
        (owned / "candidate-binding.json").write_text(json.dumps(candidate()))
        (owned / "pg-prep-receipt.json").write_text(json.dumps(pg_param()))
        docs = {"short": short_value if short_value is not None else short_doc(),
                "formal": formal_value if formal_value is not None else formal_doc(),
                "bluegreen": bg_value if bg_value is not None else bg_doc()}
        paths = {}
        for name, doc in docs.items():
            paths[name] = root / f"{name}.private.json"
            paths[name].write_text(json.dumps(doc))
        return owned, evidence, paths

    def test_cli_writes_public_proofs_and_pass_verdict(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            owned, evidence, paths = self.write_inputs(root)
            rc = verdict.main(["--owned", str(owned), "--evidence", str(evidence), "--lane-rc", "0",
                               "--short", str(paths["short"]), "--formal", str(paths["formal"]),
                               "--bluegreen", str(paths["bluegreen"])])
            self.assertEqual(rc, 0)
            text = (evidence / "verdict.txt").read_text()
            self.assertIn("formal_pg30=PASS", text)
            for name in verdict.PUBLIC_FILES.values():
                self.assertTrue((evidence / name).is_file())

    def test_cli_replaces_step16_preexisting_public_files(self):
        import hashlib
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            owned, evidence, paths = self.write_inputs(root)
            # Step 13/16 already publish placeholder verdict.txt and
            # bluegreen-proof.json via O_EXCL in the same evidence directory.
            (evidence / "verdict.txt").write_text("phase1_live_readiness=NOT_RUN\n")
            (evidence / "bluegreen-proof.json").write_text('{"stage": "step16-placeholder"}\n')
            rc = verdict.main(["--owned", str(owned), "--evidence", str(evidence), "--lane-rc", "0",
                               "--short", str(paths["short"]), "--formal", str(paths["formal"]),
                               "--bluegreen", str(paths["bluegreen"])])
            self.assertEqual(rc, 0)
            text = (evidence / "verdict.txt").read_text()
            for key in verdict.PASS_KEYS:
                self.assertIn(f"{key}=PASS", text)
            self.assertNotIn("FAIL", text)
            self.assertIn("own_01_16=NOT_ATTESTED", text)
            for name, doc in (("short", short_doc()), ("formal", formal_doc()),
                              ("bluegreen", bg_doc())):
                target = evidence / verdict.PUBLIC_FILES[name]
                digest = hashlib.sha256(target.read_bytes()).hexdigest()
                self.assertIn(f"{name}_receipt_sha256={digest}", text)
            self.assertEqual(json.loads((evidence / "bluegreen-proof.json").read_text()),
                             proof.public_projection(bg_doc()))
            self.assertEqual(list(evidence.glob(".*.tmp")), [])

    def test_failed_lane_never_publishes_pass(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            owned, evidence, paths = self.write_inputs(root)
            rc = verdict.main(["--owned", str(owned), "--evidence", str(evidence), "--lane-rc", "2",
                               "--short", str(paths["short"]), "--formal", str(paths["formal"]),
                               "--bluegreen", str(paths["bluegreen"])])
            self.assertEqual(rc, 2)
            text = (evidence / "verdict.txt").read_text()
            self.assertNotIn("=PASS", text)
            self.assertIn("formal_lane=FAIL", text)
            self.assertFalse((evidence / "formal-proof.json").exists())

    def test_tampered_receipt_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            bad = formal_doc()
            bad["outage_confirmed_seconds"] = 1000
            owned, evidence, paths = self.write_inputs(root, formal_value=bad)
            with mock.patch("sys.stdout", new=io.StringIO()):
                rc = verdict.main(["--owned", str(owned), "--evidence", str(evidence), "--lane-rc", "0",
                                   "--short", str(paths["short"]), "--formal", str(paths["formal"]),
                                   "--bluegreen", str(paths["bluegreen"])])
            self.assertEqual(rc, 2)
            text = (evidence / "verdict.txt").read_text()
            self.assertNotIn("=PASS", text)
            self.assertIn("formal_lane=FAIL", text)


class LiveFormalMode(unittest.TestCase):
    def test_formal_block_runs_after_readiness_gate(self):
        tree = ast.parse(inspect.getsource(live.main))
        blocks = [node for node in ast.walk(tree) if isinstance(node, ast.If)
                  and "confirm_owned_formal_1800s" in ast.unparse(node.test)
                  and "bluegreen_gate" in ast.unparse(node.body)]
        self.assertEqual(len(blocks), 1, "expected one formal lane block in live.main")
        source = ast.unparse(blocks[0])
        for token in ("formal.validate_bluegreen", "admit_owned_membership", "formal.run",
                      "bluegreen=bg_doc", "formal.FORMAL_OUTPUT", "short.SHORT_OUTPUT"):
            self.assertIn(token, source)
        self.assertIn("proof.OUTPUT", source)
        # The 95s short window is executed exactly once, inside formal.run's
        # _short_gate; live.main must never run a second short window.
        self.assertNotIn("short.run", source)

    def test_both_confirm_flags_are_mutually_exclusive(self):
        argv = ["live_v53.py", "--confirm-owned-short-95s", "--confirm-owned-formal-1800s"]
        with mock.patch.object(sys, "argv", argv), redirect_stderr(io.StringIO()):
            with self.assertRaises(SystemExit) as caught:
                live.main()
        self.assertEqual(caught.exception.code, 2)

    def test_formal_mode_requires_the_reviewed_branch(self):
        argv = ["live_v53.py", "--confirm-owned-formal-1800s",
                "--repo", "/tmp/repo", "--owned", "/tmp/owned", "--publisher", "/tmp/publisher",
                "--archive", "/tmp/archive", "--psql", "/tmp/psql", "--otp", "/tmp/otp"]
        with mock.patch.object(sys, "argv", argv), \
             mock.patch.dict(os.environ, {"GITHUB_REF": "refs/heads/main", "GITHUB_EVENT_NAME": "push",
                                          "GITHUB_RUN_ATTEMPT": "1"}), \
             redirect_stderr(io.StringIO()) as err, \
             mock.patch.object(live.prep, "native_actions") as native:
            with self.assertRaises(SystemExit) as caught:
                live.main()
        self.assertEqual(caught.exception.code, 2)
        self.assertIn("PG30_PHASE1_LIVE_REFUSED stage=host", err.getvalue())
        native.assert_not_called()


if __name__ == "__main__":
    unittest.main()
