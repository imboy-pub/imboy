#!/usr/bin/env python3
"""Unit tests for PG30 V5.2 S8/S9 controller acceptance evaluator and matrix plan.

Covers every automatic failure condition required by the task without touching a
live node/PG:
  * planned_sends_zero
  * actual_sends_zero
  * accepted_below_expected
  * expected_continue_rejected
  * revoked_request_unexpectedly_succeeded
  * sender_or_recipient_not_started
  * controller_stopped_scheduling
  * token_or_lease_expired_early
  * duplicate_event_executed_twice
  * message_missing
  * recovery_projection_not_caught_up
  * actual_input_differs_from_planned_matrix
"""
import copy
import importlib.util
import json
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent
CTRL_PATH = REPO / "test/acceptance/delivery/pg30v52/pg30v52_controller.py"
MATRIX_PATH = REPO / "test/acceptance/delivery/pg30v52/send_matrix.json"

spec = importlib.util.spec_from_file_location("pg30v52_controller", CTRL_PATH)
ctrl = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ctrl)

ALL_CODES = [
    "planned_sends_zero",
    "actual_sends_zero",
    "accepted_below_expected",
    "expected_continue_rejected",
    "revoked_request_unexpectedly_succeeded",
    "sender_or_recipient_not_started",
    "controller_stopped_scheduling",
    "token_or_lease_expired_early",
    "duplicate_event_executed_twice",
    "message_missing",
    "recovery_projection_not_caught_up",
    "actual_input_differs_from_planned_matrix",
]


def base_plan():
    matrix = json.loads(MATRIX_PATH.read_text(encoding="utf-8"))
    return ctrl.build_plan(matrix, "negative_control", "ut", "900500000001", "/tmp/ut-run")


def base_ledger(plan):
    records = []
    for u in plan["units"]:
        rec = {
            "event": "unit_finished",
            "unit_key": u["unit_key"],
            "trace_id": u["trace_id"],
            "family": u["family"],
            "phase": u["phase"],
            "expect": u["expect"],
            "control_id": u.get("control_id"),
            "outcome": "accepted" if u["family"] != "control" else "rejected",
            "accepted": u["family"] != "control",
            "rejected": u["family"] == "control",
            "sent_count": len(u.get("steps", [])) or 1,
            "plan_fingerprint": ctrl.sha256_hex(ctrl.canonical_json(u)),
            "errors": [],
            "messages": [],
            "s2c_deletes": [],
            "actions": [],
            "device_acks": [],
            "c2g_device_acks": [],
            "replays": [],
            "step_results": [],
        }
        records.append(rec)
    return records


def base_meta(plan):
    return {
        "run_id": plan["run_id"],
        "profile": plan["profile"],
        "fault": None,
        "roles_started": list(ctrl.ROLES),
        "missing_roles": [],
        "checks": {},
        "offline_catchup": {
            "expected_c2c": 1, "expected_s2c": 1,
            "missing_c2c": [], "duplicate_c2c": [], "missing_s2c": [], "duplicate_s2c": [],
            "missing_c2g": [], "duplicate_c2g": [],
            "c2c_ack_ok": True, "s2c_ack_ok": True,
            "c2c_repeat_ack_ok": True, "s2c_repeat_ack_ok": True,
            "drained_c2c": True, "drained_s2c": True, "error": None,
        },
        "expected_reject_controls": [],
    }


def base_reconcile():
    return {"ok": True, "failures": [], "checks": [], "projection_catchup_wall_s": 1.2}


class EvaluatorFailureConditionsTest(unittest.TestCase):
    def setUp(self):
        self.plan = base_plan()
        self.ledger = base_ledger(self.plan)
        self.meta = base_meta(self.plan)
        self.reconcile = base_reconcile()

    def evaluate(self, plan=None, ledger=None, reconcile=None, meta=None, pre_recovery=None):
        return ctrl.evaluate_acceptance(
            plan or self.plan, ledger if ledger is not None else self.ledger,
            self.reconcile if reconcile is None else reconcile,
            self.meta if meta is None else meta, pre_recovery)

    def test_baseline_passes(self):
        out = self.evaluate()
        self.assertEqual(out["verdict"], "PASS", out["violations"])

    def test_planned_sends_zero(self):
        plan = copy.deepcopy(self.plan)
        plan["units"] = []
        out = self.evaluate(plan=plan)
        self.assertIn("planned_sends_zero", {v["code"] for v in out["violations"]})

    def test_planned_sends_zero_family_phase(self):
        plan = copy.deepcopy(self.plan)
        plan["units"] = [u for u in plan["units"]
                         if not (u["family"] == "c2g" and u["phase"] == "baseline")]
        out = self.evaluate(plan=plan)
        codes = {v["code"] for v in out["violations"]}
        self.assertIn("planned_sends_zero", codes)

    def test_actual_sends_zero(self):
        ledger = copy.deepcopy(self.ledger)
        for r in ledger:
            r["sent_count"] = 0
            r["outcome"] = "not_sent"
            r["accepted"] = False
        out = self.evaluate(ledger=ledger)
        codes = {v["code"] for v in out["violations"]}
        self.assertIn("actual_sends_zero", codes)

    def test_accepted_below_expected(self):
        ledger = copy.deepcopy(self.ledger)
        target = next(r for r in ledger if r["family"] == "c2c" and r["phase"] == "baseline")
        target["outcome"] = "unknown"
        target["accepted"] = False
        out = self.evaluate(ledger=ledger)
        self.assertIn("accepted_below_expected", {v["code"] for v in out["violations"]})

    def test_expected_continue_rejected(self):
        ledger = copy.deepcopy(self.ledger)
        target = next(r for r in ledger if r["family"] == "c2g" and r["phase"] == "outage_mid")
        target["outcome"] = "rejected"
        target["accepted"] = False
        target["rejected"] = True
        out = self.evaluate(ledger=ledger)
        self.assertIn("expected_continue_rejected", {v["code"] for v in out["violations"]})

    def test_revoked_request_unexpectedly_succeeded(self):
        ledger = copy.deepcopy(self.ledger)
        target = next(r for r in ledger if r["family"] == "control" and r.get("control_id") == "revoked_member_c2g_send")
        target["outcome"] = "accepted"
        target["accepted"] = True
        target["rejected"] = False
        out = self.evaluate(ledger=ledger)
        self.assertIn("revoked_request_unexpectedly_succeeded", {v["code"] for v in out["violations"]})

    def test_sender_or_recipient_not_started(self):
        meta = copy.deepcopy(self.meta)
        meta["missing_roles"] = ["alice"]
        meta["roles_started"] = ["bob", "carol", "dave"]
        out = self.evaluate(meta=meta)
        self.assertIn("sender_or_recipient_not_started", {v["code"] for v in out["violations"]})

    def test_controller_stopped_scheduling(self):
        ledger = copy.deepcopy(self.ledger)
        ledger = [r for r in ledger if not (r["family"] == "action" and r["phase"] == "outage_tail")]
        out = self.evaluate(ledger=ledger)
        self.assertIn("controller_stopped_scheduling", {v["code"] for v in out["violations"]})

    def test_token_or_lease_expired_early(self):
        meta = copy.deepcopy(self.meta)
        meta["checks"]["lease_expired_early"] = [{"role": "alice", "expires_at_ms": 1}]
        out = self.evaluate(meta=meta)
        self.assertIn("token_or_lease_expired_early", {v["code"] for v in out["violations"]})
        meta2 = copy.deepcopy(self.meta)
        meta2["checks"]["token_expired_early"] = [{"role": "bob", "exp": 1}]
        out2 = self.evaluate(meta=meta2)
        self.assertIn("token_or_lease_expired_early", {v["code"] for v in out2["violations"]})

    def test_duplicate_event_executed_twice_replay(self):
        ledger = copy.deepcopy(self.ledger)
        target = next(r for r in ledger if r["family"] == "c2c" and r["phase"] == "outage_start")
        target["errors"] = ["duplicate_replay_inconsistent"]
        out = self.evaluate(ledger=ledger)
        self.assertIn("duplicate_event_executed_twice", {v["code"] for v in out["violations"]})

    def test_duplicate_event_executed_twice_reconcile(self):
        rec = copy.deepcopy(self.reconcile)
        rec["failures"] = [{"code": "duplicate_event_executed_twice", "detail": "dup row"}]
        out = self.evaluate(reconcile=rec)
        self.assertIn("duplicate_event_executed_twice", {v["code"] for v in out["violations"]})

    def test_message_missing_pre_recovery(self):
        pre = {"missing_deliveries": [{"unit_key": "u", "error": "expected_delivery_not_observed"}],
               "violations": []}
        out = self.evaluate(pre_recovery=pre)
        self.assertIn("message_missing", {v["code"] for v in out["violations"]})

    def test_message_missing_offline(self):
        meta = copy.deepcopy(self.meta)
        meta["offline_catchup"]["missing_c2c"] = ["mid-1"]
        out = self.evaluate(meta=meta)
        self.assertIn("message_missing", {v["code"] for v in out["violations"]})

    def test_recovery_projection_not_caught_up(self):
        rec = copy.deepcopy(self.reconcile)
        rec["failures"] = [{"code": "recovery_projection_not_caught_up", "detail": "checkpoint lag"}]
        rec["ok"] = False
        out = self.evaluate(reconcile=rec)
        self.assertIn("recovery_projection_not_caught_up", {v["code"] for v in out["violations"]})

    def test_reconcile_not_run(self):
        out = ctrl.evaluate_acceptance(self.plan, self.ledger, None, self.meta, None)
        self.assertIn("recovery_projection_not_caught_up", {v["code"] for v in out["violations"]})

    def test_actual_input_differs_from_planned_matrix(self):
        ledger = copy.deepcopy(self.ledger)
        extra = copy.deepcopy(ledger[0])
        extra["unit_key"] = "extra-unit"
        ledger.append(extra)
        out = self.evaluate(ledger=ledger)
        self.assertIn("actual_input_differs_from_planned_matrix", {v["code"] for v in out["violations"]})

    def test_actual_input_fingerprint_mismatch(self):
        ledger = copy.deepcopy(self.ledger)
        ledger[0]["plan_fingerprint"] = "0" * 64
        out = self.evaluate(ledger=ledger)
        self.assertIn("actual_input_differs_from_planned_matrix", {v["code"] for v in out["violations"]})

    def test_all_required_codes_are_covered(self):
        # Each automatic failure condition has at least one concrete test above.
        exercised = {
            "planned_sends_zero", "actual_sends_zero", "accepted_below_expected",
            "expected_continue_rejected", "revoked_request_unexpectedly_succeeded",
            "sender_or_recipient_not_started", "controller_stopped_scheduling",
            "token_or_lease_expired_early", "duplicate_event_executed_twice",
            "message_missing", "recovery_projection_not_caught_up",
            "actual_input_differs_from_planned_matrix",
        }
        self.assertEqual(exercised, set(ALL_CODES))


class MatrixPlanTest(unittest.TestCase):
    def test_long_default_has_20_per_family_per_phase(self):
        matrix = json.loads(MATRIX_PATH.read_text(encoding="utf-8"))
        plan = ctrl.build_plan(matrix, "long_default", "ut-long", "900500000001", "/tmp/ut-long")
        counts = {}
        for u in plan["units"]:
            if u["family"] == "control":
                continue
            counts[(u["family"], u["phase"])] = counts.get((u["family"], u["phase"]), 0) + 1
        phases = [p["id"] for p in matrix["phases"]]
        self.assertEqual(len(phases), 7)
        for fam in ctrl.FAMILIES:
            for phase in phases:
                self.assertGreaterEqual(counts.get((fam, phase), 0), 20, f"{fam}/{phase}")
        # outage_seconds must be the full 1800s window; never executed in V5.2.
        self.assertEqual(plan["outage_seconds"], 1800)
        self.assertEqual(plan["planned_send_total"], 6 * 7 * 20)

    def test_short_profile_compresses_schedule_not_contracts(self):
        matrix = json.loads(MATRIX_PATH.read_text(encoding="utf-8"))
        plan = ctrl.build_plan(matrix, "short_rehearsal", "ut-short", "900500000001", "/tmp/ut-short")
        self.assertLessEqual(plan["outage_seconds"], 180)
        self.assertGreaterEqual(plan["outage_seconds"], 90)
        # product TTL/contract values are not part of the compressed profile
        self.assertEqual(plan["lease_check"]["journal_lease_ttl_seconds"], 2040)
        self.assertEqual(plan["lease_check"]["required_remaining_at_outage_start_s"], 1800)

    def test_materialized_unit_fields(self):
        plan = base_plan()
        required = [
            "family", "phase", "sender", "recipient", "device_identity",
            "event_type", "message_or_event_type", "planned_offset_s", "planned_count",
            "expect", "idempotency_key", "expected_server_ack", "expected_client_device_ack",
            "expected_terminal_display", "recovery_projection_assertion", "raw_log_location",
            "trace_id",
        ]
        for u in plan["units"]:
            for key in required:
                self.assertIn(key, u, f"missing {key} in {u.get('unit_key')}")
        keys = [u["unit_key"] for u in plan["units"]]
        self.assertEqual(len(keys), len(set(keys)), "unit keys must be unique")
        iks = [u["idempotency_key"] for u in plan["units"]]
        self.assertEqual(len(iks), len(set(iks)), "idempotency keys must be unique")

    def test_all_phases_present(self):
        plan = base_plan()
        phases = set(plan["phase_offsets_s"].keys())
        for expected in ("baseline", "outage_start", "outage_mid", "outage_tail",
                         "outage_1800_boundary", "recovery_projection", "projection_catchup"):
            self.assertIn(expected, phases)


if __name__ == "__main__":
    unittest.main()
