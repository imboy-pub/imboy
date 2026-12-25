#!/usr/bin/env python3
"""Offline blue-green gate tests: validate_bluegreen receipt contract, the formal run
hold sequencing and the workflow verdict regression (no services, no Docker, no subprocess)."""
import inspect
import json
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

sys.path.insert(0, str(Path(__file__).resolve().parent))
import formal_v53 as formal

WORKFLOW = Path(__file__).resolve().parents[3] / ".github" / "workflows" / "pg30-v53-native-preflight.yml"

# Frozen reviewed prep truths (must match prepare_v53's BACKEND/TREE/JOURNAL).
BACKEND = "1334e93955c86e865aaf2f69363545864bda7555"
TREE = "e3252d499285fa972a1a3558e7ec9810fff7631e"
JOURNAL = "d42b0928c64e9d2f778400c574891b42493c0c12"

# The reviewed candidate beam manifest (pg30v52_admission.CANDIDATE_BEAMS).
CANDIDATE_BEAMS = ("imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal",
                   "websocket_handler", "elib_cnv", "imboy_migrate", "webrtc_signal", "webrtc_ws_logic")


def candidate_param():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in CANDIDATE_BEAMS}}


def pg_param():
    return {"container_id": "d" * 64, "system_identifier": "7394859305218624571"}


def compliant_doc():
    cand = candidate_param()
    return {"stage": "PG30_SAME_PACKAGE_BLUEGREEN", "verdict": "PASS",
            "backend_head": BACKEND, "backend_tree": TREE, "journal_head": JOURNAL,
            "candidate": {"tar_sha256": cand["archive_sha256"],
                          "beam_sha256": dict(cand["archive_beam_sha256"])},
            "pg_container_id": "d" * 64,
            "pg_system_identifier": "7394859305218624571",
            "journal_loaded_machine_version": 62,
            "journal_effective_machine_version": 62,
            # Same-package sequential unit switch: both colors share one BEAM node,
            # color identity = systemd unit name + HTTP port.
            "switch": {"blue_identity": "pg30-aaaa.service:26801",
                       "green_identity": "pg30-bbbb.service:26801",
                       "node": "pg30v53_abc123def456@127.0.0.1",
                       "green_readyz": True, "green_binding": True,
                       "switchback_readyz": True, "pg_postmaster_unchanged": True},
            "a2_send": {"ok": True, "message_id": "m1"},
            "a3_idempotent": {"ok": True, "attempts": 2, "stored": 1},
            "a4_ack_projection": {"ack_ok": True, "projection_ok": True, "catchup_wall_s": 12.5},
            "journal_pin": {"upgraded": False, "rolled_back": False, "server_id_unchanged": True}}


def expected_proof(cand, pg):
    return {"stage": "PG30_SAME_PACKAGE_BLUEGREEN", "verdict": "PASS",
            "backend_head": BACKEND, "backend_tree": TREE, "journal_head": JOURNAL,
            "candidate": {"tar_sha256": cand["archive_sha256"]},
            "pg_container_id": pg["container_id"],
            "pg_system_identifier": str(pg["system_identifier"]),
            "journal_effective_machine_version": 62,
            "a2_a3_a4": "PASS", "blue_green_rollback": "PASS"}


def _skip_if_gate_absent():
    if getattr(formal, "validate_bluegreen", None) is None:
        raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet (parallel lane); "
                                "must really run after integration")


def breakage_cases():
    """(label, mutate(doc, cand, pg) -> doc | (doc, cand, pg)) for every frozen-contract violation."""
    cases = []

    def add(label, mutate):
        cases.append((label, mutate))

    def drop_key(key):
        return lambda d, c, p: {k: v for k, v in d.items() if k != key}

    def bump_head(key):
        return lambda d, c, p: {**d, key: ("0" if d[key][0] != "0" else "1") + d[key][1:]}

    def set_nested(outer, key, value):
        return lambda d, c, p: {**d, outer: {**d[outer], key: value}}

    def drop_nested(outer, key):
        return lambda d, c, p: {**d, outer: {k: v for k, v in d[outer].items() if k != key}}

    add("doc is not a dict", lambda d, c, p: ["not", "a", "dict"])
    for key in ("stage", "verdict", "backend_head", "backend_tree", "journal_head", "candidate",
                "pg_container_id", "pg_system_identifier", "journal_loaded_machine_version",
                "journal_effective_machine_version", "switch", "a2_send", "a3_idempotent",
                "a4_ack_projection", "journal_pin"):
        add(f"missing key {key}", drop_key(key))
    add("verdict FAIL", lambda d, c, p: {**d, "verdict": "FAIL"})
    for head in ("backend_head", "backend_tree", "journal_head"):
        add(f"stale {head} (one hex digit drifted)", bump_head(head))
    add("wrong package: doc tar_sha256 differs from candidate archive",
        lambda d, c, p: {**d, "candidate": {**d["candidate"], "tar_sha256": "c" * 64}})
    add("wrong package: candidate archive_sha256 swapped under the same doc",
        lambda d, c, p: (d, {**c, "archive_sha256": "c" * 64}, p))
    add("beam_sha256 missing a reviewed module",
        lambda d, c, p: {**d, "candidate": {**d["candidate"],
                                            "beam_sha256": {k: v for k, v in d["candidate"]["beam_sha256"].items()
                                                            if k != "imboy_migrate"}}})
    add("wrong pg instance: doc pg_container_id differs",
        lambda d, c, p: {**d, "pg_container_id": "e" * 64})
    add("wrong pg instance: param container_id swapped under the same doc",
        lambda d, c, p: (d, c, {**p, "container_id": "e" * 64}))
    add("pg system_identifier mismatch",
        lambda d, c, p: {**d, "pg_system_identifier": "9" * 19})
    add("pg system_identifier param mismatch",
        lambda d, c, p: (d, c, {**p, "system_identifier": "9" * 19}))
    for key in ("journal_loaded_machine_version", "journal_effective_machine_version"):
        for bad in (61, 63, "62", 62.0):
            add(f"{key}={bad!r}", lambda d, c, p, k=key, b=bad: {**d, k: b})
    add("green_identity equals blue_identity",
        lambda d, c, p: {**d, "switch": {**d["switch"], "green_identity": d["switch"]["blue_identity"]}})
    add("empty blue_identity", set_nested("switch", "blue_identity", ""))
    add("empty green_identity", set_nested("switch", "green_identity", ""))
    add("missing switch node", drop_nested("switch", "node"))
    add("empty switch node", set_nested("switch", "node", ""))
    add("green_readyz=1 (truthy but not is True)", set_nested("switch", "green_readyz", 1))
    add("a2_send ok=False", set_nested("a2_send", "ok", False))
    add("a3_idempotent attempts=1 (no duplicate delivery observed)",
        set_nested("a3_idempotent", "attempts", 1))
    add("a3_idempotent stored=2 (duplicate stored)",
        set_nested("a3_idempotent", "stored", 2))
    add("a4 catchup_wall_s=600.5 (over CATCHUP_BUDGET_S)",
        set_nested("a4_ack_projection", "catchup_wall_s", 600.5))
    add("a4 catchup_wall_s=-1 (negative wall)",
        set_nested("a4_ack_projection", "catchup_wall_s", -1))
    add("a4 catchup_wall_s='12' (string type)",
        set_nested("a4_ack_projection", "catchup_wall_s", "12"))
    add("journal_pin upgraded=True", set_nested("journal_pin", "upgraded", True))
    add("journal_pin rolled_back=True", set_nested("journal_pin", "rolled_back", True))
    return cases


class BluegreenGate(unittest.TestCase):
    """validate_bluegreen accepts only a fully consistent same-package blue-green receipt."""

    def test_frozen_constants_are_pinned(self):
        for name, want in (("BLUEGREEN_STAGE", "PG30_SAME_PACKAGE_BLUEGREEN"),
                           ("MACHINE_VERSION", 62),
                           ("CATCHUP_BUDGET_S", 600.0)):
            got = getattr(formal, name, None)
            if got is None:
                raise unittest.SkipTest(f"formal_v53.{name} not landed yet (parallel lane)")
            with self.subTest(constant=name):
                self.assertEqual(got, want)

    def test_compliant_doc_projects_the_exact_contract_proof(self):
        _skip_if_gate_absent()
        cand, pg = candidate_param(), pg_param()
        proof = formal.validate_bluegreen(compliant_doc(), cand, pg)
        self.assertEqual(proof, expected_proof(cand, pg))

    def test_rejects_every_contract_violation(self):
        _skip_if_gate_absent()
        base = (compliant_doc(), candidate_param(), pg_param())
        for label, mutate in breakage_cases():
            with self.subTest(case=label):
                mutated = mutate(*base)
                doc, cand, pg = mutated if isinstance(mutated, tuple) else (mutated, base[1], base[2])
                with self.assertRaises(ValueError):
                    formal.validate_bluegreen(doc, cand, pg)


class FormalHoldSequencing(unittest.TestCase):
    """formal.run must hold the whole reviewed pipeline behind the blue-green gate:
    a failed (or absent) gate raises before negative_controls and controller_window
    ever run, and lands a bluegreen_gate failure evidence JSON.

    Success direction (fully driving run() to PASS) is deliberately not exercised here:
    it would need 7+ stubs (seed_rtc_fixture/rtc_token_file/controller_argv/run_sidecar/
    wait_armed/stop_sidecar/json.loads/...) with no existing harness in test_formal.py,
    exceeding the <=6-patch budget given for this lane; only the failure direction and
    zero-call counting are asserted."""

    def setUp(self):
        if getattr(formal, "validate_bluegreen", None) is None:
            raise unittest.SkipTest("formal_v53.validate_bluegreen not landed yet (parallel lane)")
        try:
            sig = inspect.signature(formal.run)
        except (TypeError, ValueError):
            raise unittest.SkipTest("formal_v53.run signature unreadable")
        if "bluegreen" not in sig.parameters:
            raise unittest.SkipTest("formal_v53.run does not accept bluegreen yet (wiring pending)")
        for name in ("negative_controls", "controller_window"):
            if not hasattr(formal, name):
                raise unittest.SkipTest(f"formal_v53.{name} not present yet")

    def _run_args(self, root):
        cfg = SimpleNamespace(http_base="http://127.0.0.1:26825", ws_url="ws://127.0.0.1:26825/api/v1/ws",
                              node="pg30v53_abc123def456@127.0.0.1", epmd_port=27525,
                              cookie_file=str(root / "cookie"), pg_password_file=str(root / "pg.pw"),
                              pg_container="pg30x-pg", candidate_tar=str(root / "rel.tar.gz"))
        pg = {"port": 25825, "container_id": "d" * 64, "owner": "pg30x",
              "system_identifier": "7394859305218624571"}
        env = {"GITHUB_REF": formal.FORMAL_REF, "GITHUB_EVENT_NAME": "push", "GITHUB_RUN_ATTEMPT": "1"}
        return [Path("/tmp/ctrl.py"), cfg, root, env, pg, candidate_param(), set(), "pg30v53",
                WORKFLOW.parent.parent, "python3", root / "seed.sql", root / "session.private.json",
                root / "native-signing-key", "127.0.0.1", root / "bluegreen-failure.json"]

    def test_gate_failure_blocks_negatives_and_controller_window(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = self._run_args(root)
            failure_path = args[-1]
            broken = compliant_doc()
            broken["backend_head"] = ("0" if broken["backend_head"][0] != "0" else "1") + broken["backend_head"][1:]
            neg = mock.MagicMock(name="negative_controls")
            win = mock.MagicMock(name="controller_window")
            with mock.patch.object(formal, "negative_controls", neg), \
                 mock.patch.object(formal, "controller_window", win):
                with self.assertRaises(ValueError):
                    formal.run(*args, bluegreen=broken)
            self.assertEqual(neg.call_count, 0, "negative controls must not run behind a failed gate")
            self.assertEqual(win.call_count, 0, "controller window must not run behind a failed gate")
            failure = json.loads(failure_path.read_text())
            self.assertEqual(failure["phase"], "bluegreen_gate")
            self.assertTrue({"phase", "armed", "controller_rc", "sidecar_rc"}.issubset(failure),
                            f"failure evidence keys drifted: {sorted(failure)}")

    def test_bluegreen_none_is_rejected_without_side_effects(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = self._run_args(root)
            neg = mock.MagicMock(name="negative_controls")
            win = mock.MagicMock(name="controller_window")
            with mock.patch.object(formal, "negative_controls", neg), \
                 mock.patch.object(formal, "controller_window", win):
                with self.assertRaises(ValueError):
                    formal.run(*args, bluegreen=None)
            self.assertEqual(neg.call_count, 0, "a missing gate receipt must not silently pass")
            self.assertEqual(win.call_count, 0, "a missing gate receipt must not silently pass")


class WorkflowVerdictRegression(unittest.TestCase):
    """Textual regression on the preflight workflow verdict logic (target state)."""

    @classmethod
    def setUpClass(cls):
        if not WORKFLOW.exists():
            raise unittest.SkipTest("preflight workflow not present in this checkout layout (CI lane)")
        cls.lines = WORKFLOW.read_text().splitlines()
        cls.text = "\n".join(cls.lines)
        if "blue_green_rollback" not in cls.text:
            raise unittest.SkipTest("bluegreen verdict block not landed in the workflow yet "
                                    "(integration pending; must really run after it lands)")

    def test_all_pass_printf_reports_both_new_verdicts_behind_a_private_proof_guard(self):
        printf = [i for i, ln in enumerate(self.lines)
                  if "a2_a3_a4=PASS" in ln and "blue_green_rollback=PASS" in ln]
        self.assertEqual(len(printf), 1, "exactly one all-PASS printf line is expected")
        idx = printf[0]
        guard = [i for i, ln in enumerate(self.lines[:idx])
                 if "bluegreen-proof.private.json" in ln and "-f" in ln]
        self.assertTrue(guard, "the all-PASS printf must sit behind a -f existence guard "
                               "on the private bluegreen proof file")
        self.assertLess(guard[-1], idx)
        self.assertLessEqual(idx - guard[-1], 25, "guard is not adjacent to the all-PASS printf "
                                                  "(must be inside the same if block)")

    def test_missing_branch_reports_missing_and_never_translates_to_pass(self):
        missing = [ln for ln in self.lines
                   if "blue_green_rollback=MISSING" in ln and "a2_a3_a4=MISSING" in ln]
        self.assertTrue(missing, "the MISSING branch must report both new verdicts as MISSING")
        self.assertEqual(self.text.count("a2_a3_a4=PASS"), 1,
                         "a2_a3_a4=PASS must appear only in the all-PASS printf; no "
                         "NOT_ATTESTED/NOT_RUN/MISSING value may be translated to PASS")
        self.assertEqual(self.text.count("blue_green_rollback=PASS"), 1,
                         "blue_green_rollback=PASS must appear only in the all-PASS printf")

    def test_artifact_upload_lists_the_public_bluegreen_proof(self):
        public = [ln for ln in self.lines if "bluegreen-proof.json" in ln and "private" not in ln]
        self.assertTrue(public, "the public bluegreen-proof.json artifact path must be uploaded")

    def test_failure_handling_reports_bluegreen_failure(self):
        hits = [ln for ln in self.lines if "bluegreen-failure" in ln]
        self.assertTrue(hits, "the failure handling must upload/copy the bluegreen-failure evidence")


if __name__ == "__main__":
    unittest.main()
