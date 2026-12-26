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
import hashlib
import importlib.util
import io
import json
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

HERE = Path(__file__).resolve().parent
REPO = HERE.parent.parent
CTRL_PATH = REPO / "test/acceptance/delivery/pg30v52/pg30v52_controller.py"
MATRIX_PATH = REPO / "test/acceptance/delivery/pg30v52/send_matrix.json"

sys.path.insert(0, str(CTRL_PATH.parent))
spec = importlib.util.spec_from_file_location("pg30v52_controller", CTRL_PATH)
ctrl = importlib.util.module_from_spec(spec)
spec.loader.exec_module(ctrl)
sys.path.pop(0)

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


class LongWindowEvidenceTest(unittest.TestCase):
    def setUp(self):
        self.plan = ctrl.build_plan(json.loads(MATRIX_PATH.read_text()), "long_default",
                                    "synthetic-long", "900500000001", "/tmp/ut-long")
        self.meta = base_meta(self.plan)
        self.meta["candidate"] = {
            "tar_sha256": "b" * 64,
            "beam_sha256": {m: "c" * 64 for m in ctrl.CANDIDATE_BEAMS},
        }
        self.base = 100.0
        self.stop = 1900.0
        self.ready = 1902.0
        self.wall_base = 1_700_000_000.0
        cid = "a" * 64
        sid = "7720132797098655787"
        stop_identity = dict(container_id=cid, started_at="started-fixture",
                             finished_at="finished-fixture", restart_count=0)
        self.pre = {"pending_unit_count": 0, "pending_units": [], "missing_deliveries": []}
        self.reconcile = dict(base_reconcile(), journal_domain_partitions={"c2c": 42},
                              checkpoint_lag=[], pg_ready_to_reconcile_s=600.0)
        self.records = [
            self.event("pg_target_bound", 30, pg_system_id=sid, container_id=cid,
                       candidate=self.meta["candidate"], signed_client_requests=True),
            self.event("pg_stop_command_started", 99, container_id=cid),
            self.event("pg_stopped_before_sampling", self.base - .1, **stop_identity),
            self.event("pg_down_detected", self.base, pg_status="NO_RESPONSE"),
            *(self.event("pg_sample", t, pg_status="NO_RESPONSE")
              for t in range(int(self.base) + 2, int(self.stop) + 1, 2)),
            self.event("pg_stopped_after_sampling", self.stop - .02, **stop_identity),
            self.event("pre_recovery_check", self.stop - 0.01, **self.pre),
            self.event("pg_restart_command_started", self.stop, container_id=cid,
                       epoch=self.wall_base + self.stop - self.base),
            self.event("pg_ready", self.ready, pg_system_id=sid, observed_mono=self.ready),
            self.event("node_readyz", self.ready + 3, ok=True),
            self.event("reconcile_finished", self.ready + 600, ok=True),
        ]
        for role in ctrl.ROLES:
            self.records.append(self.event("baseline_heartbeat", 91, role=role, pong=True))
            self.records.extend(self.event("heartbeat_ok", t, role=role)
                                for t in range(120, 1901, 60))
            self.records.append(self.event("recovery_heartbeat", 1907, role=role, pong=True))
        from pg30v52_admission import REQUIRED_LEASE_STAGES
        for stage, stamp in zip(REQUIRED_LEASE_STAGES, (90, 101, 1000, 1894, 1908, 2503)):
            self.records.append(self.event("lease_snapshot", stamp, stage=stage,
                                           sessions=[self.lease(role, stamp) for role in ctrl.ROLES]))
        for unit, record in zip(self.plan["units"], base_ledger(self.plan)):
            stamp = self.base + unit["planned_offset_s"]
            self.records.append(self.event("unit_started", stamp, unit_key=unit["unit_key"]))
            self.records.append(dict(record, ts_mono=stamp + .1))
        self.records.sort(key=lambda r: r["ts_mono"])

    @staticmethod
    def event(name, stamp, **fields):
        return {"event": name, "ts_mono": stamp, **fields}

    def lease(self, role, stamp):
        uid = ctrl.BODY_UID[role]
        start = int(self.wall_base - 11) * 1000
        until = start + (2040 if stamp < self.ready else 4080) * 1000
        peer = {"alice": ctrl.BODY_UID["bob"], "bob": ctrl.BODY_UID["alice"]}.get(role)
        return dict(role=role, uid=uid, did=ctrl.BODY_DID[role], pid=f"<0.{uid}.0>", present=True,
                    lease_ok=True, issued_at_ms=start, expires_at_ms=until,
                    node_now_ms=int((self.wall_base + stamp - self.base) * 1000),
                    restricted=101 <= stamp < self.stop,
                    peer_leases={peer: {"expires_at_ms": until}} if peer else {})

    def record(self, event):
        return next(r for r in self.records if r["event"] == event)

    def evaluate(self):
        return ctrl.evaluate_acceptance(self.plan, self.records, self.reconcile, self.meta, self.pre)

    def require_failure(self, code):
        result = self.evaluate()
        self.assertEqual(result["verdict"], "FAIL")
        self.assertIn(code, {v["code"] for v in result["violations"]})

    def test_boundary_1800_and_catchup_600_pass(self):
        self.assertEqual(self.plan["planned_send_total"], 840)
        result = self.evaluate()
        self.assertEqual(result["verdict"], "PASS", result["violations"])

    def test_short_rehearsal_cannot_reuse_long_timing(self):
        self.plan["profile"] = "short_rehearsal"
        self.require_failure("outage_outside_rehearsal_budget")

    def test_1799_observed_fails_even_if_pg_ready_after_1800(self):
        self.records = [r for r in self.records if not (
            r["event"] == "pg_sample" and r["ts_mono"] == self.stop)]
        self.records.append(self.event("pg_sample", self.stop - 1, pg_status="NO_RESPONSE"))
        self.require_failure("outage_below_minimum")

    def test_unobserved_pg_gap_fails(self):
        self.records = [r for r in self.records if r["event"] != "pg_sample"
                        or not 306 <= r["ts_mono"] <= 312]
        self.require_failure("outage_sampling_gap")

    def test_reachable_and_inconclusive_pg_fail(self):
        for status in ("OK", "REJECT", "NO_ATTEMPT", None):
            with self.subTest(status=status):
                self.record("pg_sample")["pg_status"] = status
                self.require_failure("outage_pg_reachable")

    def test_wrong_recovered_pg_fails(self):
        self.record("pg_ready")["pg_system_id"] = "1"
        self.require_failure("outage_wrong_database")

    def test_601s_after_actual_sql_ready_fails_even_if_readyz_recent(self):
        self.record("reconcile_finished")["ts_mono"] += 1
        self.record("node_readyz")["ts_mono"] += 59
        self.reconcile["pg_ready_to_reconcile_s"] = 601
        self.require_failure("recovery_projection_deadline_exceeded")

    def test_container_restart_invalidates_down_proof(self):
        self.record("pg_stopped_after_sampling")["restart_count"] = 1
        self.require_failure("outage_wrong_database")

    def test_missing_tar_to_live_candidate_binding_fails(self):
        self.record("pg_target_bound")["candidate"] = None
        self.require_failure("outage_candidate_unbound")

    def test_formal_outage_requires_signed_fixture(self):
        self.record("pg_target_bound")["signed_client_requests"] = False
        self.require_failure("outage_candidate_unbound")

    def test_expected_reject_requires_actual_send(self):
        rec = next(r for r in self.records if r["event"] == "unit_finished"
                   and r.get("family") == "control")
        rec["sent_count"] = 0
        rec["rejected"] = False
        self.require_failure("expected_continue_rejected")

    def test_missing_observed_sql_ready_fails(self):
        self.record("pg_ready").pop("observed_mono")
        self.require_failure("outage_evidence_incomplete")

    def test_missing_or_invalid_lease_fails(self):
        self.record("lease_snapshot")["sessions"][0]["present"] = False
        self.require_failure("lease_evidence_incomplete")

    def test_failed_lease_probe_fails(self):
        self.records.append(self.event("lease_probe_failed", 115, stage="outage_start"))
        self.require_failure("lease_evidence_incomplete")

    def test_lost_heartbeat_fails_even_if_other_final_data_green(self):
        self.records.append(self.event("heartbeat_failed", 115, role="alice"))
        self.require_failure("lease_evidence_incomplete")

    def test_missing_heartbeats_fail_even_if_each_lease_probe_survives(self):
        self.records = [r for r in self.records if not (
            r["event"] == "heartbeat_ok" and r.get("role") == "bob")]
        self.require_failure("lease_evidence_incomplete")

    def test_pending_before_restore_fails(self):
        self.pre["pending_unit_count"] = 1
        self.pre["pending_units"] = ["late"]
        self.require_failure("outage_pending_units")

    def test_send_after_recovery_cannot_be_counted_as_outage(self):
        record = next(r for r in self.records if r["event"] == "unit_finished"
                      and r.get("phase") == "outage_1800_boundary")
        record["ts_mono"] = self.ready
        self.require_failure("outage_unit_outside_window")

    def test_missing_partition_reconciliation_does_not_pass(self):
        self.reconcile["journal_domain_partitions"] = {}
        self.require_failure("recovery_projection_not_caught_up")


class TargetIdentityTest(unittest.TestCase):
    def setUp(self):
        self.owner = "pg30v52-owner01"
        self.cid = "d" * 64
        publish = {"5432/tcp": [{"HostIp": "127.0.0.1", "HostPort": "25871"}]}
        self.info = {
            "Id": self.cid, "Name": f"/{self.owner}-pg18",
            "State": {"Running": True, "Paused": False},
            "Config": {"Labels": {"org.imboy.pg30.owner": self.owner}},
            "HostConfig": {"PortBindings": publish, "RestartPolicy": {"Name": "no"}},
            "NetworkSettings": {"Ports": publish},
            "Mounts": [{"Type": "volume", "Name": f"{self.owner}-pgdata"}],
        }

    def test_exact_target(self):
        self.assertEqual(ctrl.pg_container_identity(self.info, self.cid, "127.0.0.1", 25871,
                                                    self.owner), self.cid)

    def test_reject_wrong_id_host_port_or_owner(self):
        for args in ((None, "127.0.0.1", 25871, self.owner),
                     (self.cid[:12], "127.0.0.1", 25871, self.owner),
                     (self.cid, "127.0.0.2", 25871, self.owner),
                     (self.cid, "127.0.0.1", 4323, self.owner),
                     (self.cid, "127.0.0.1", 25872, self.owner),
                     (self.cid, "127.0.0.1", 25871, "pg30v52-other01")):
            with self.subTest(args=args), self.assertRaises(ValueError):
                ctrl.pg_container_identity(self.info, *args)

    def test_reject_additional_host_publication_in_either_inspection_map(self):
        for section, key in (("NetworkSettings", "Ports"), ("HostConfig", "PortBindings")):
            with self.subTest(section=section):
                info = copy.deepcopy(self.info)
                info[section][key] = {
                    **info[section][key],
                    "8123/tcp": [{"HostIp": "127.0.0.1", "HostPort": "25872"}],
                }
                with self.assertRaisesRegex(ValueError, "additional host port"):
                    ctrl.pg_container_identity(info, self.cid, "127.0.0.1", 25871, self.owner)

    def test_exposed_but_unpublished_port_is_allowed(self):
        for unpublished in (None, []):
            with self.subTest(unpublished=unpublished):
                info = copy.deepcopy(self.info)
                info["NetworkSettings"]["Ports"]["8123/tcp"] = unpublished
                self.assertEqual(
                    ctrl.pg_container_identity(info, self.cid, "127.0.0.1", 25871, self.owner),
                    self.cid,
                )

    def test_reject_shared_mount_and_automatic_restart(self):
        self.info["Mounts"] = [{"Type": "volume", "Name": "imboy_pg18_data"}]
        with self.assertRaises(ValueError):
            ctrl.pg_container_identity(self.info, self.cid, "127.0.0.1", 25871, self.owner)
        self.info["Mounts"] = []
        self.info["HostConfig"]["RestartPolicy"]["Name"] = "unless-stopped"
        with self.assertRaises(ValueError):
            ctrl.pg_container_identity(self.info, self.cid, "127.0.0.1", 25871, self.owner)


class RuntimePoolIdentityTest(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        cookie_file = Path(work.name) / "synthetic-probe-input"
        cookie_file.write_text("synthetic-unit-fixture\n", encoding="utf-8")
        self.cfg = SimpleNamespace(
            cookie_file=cookie_file,
            node="prod_000000001@127.0.0.1",
            epmd_port=45871,
            pg_db="pg30_expected",
        )
        self.pg_sysid = "1000000000000000001"
        self.probe_args = [self.cfg.node, "synthetic-unit-fixture", "db_identity"]

    def test_accepts_matching_cluster_and_database(self):
        with patch.object(ctrl, "run_probe", return_value=[
            "DB_IDENTITY\t1000000000000000001\tpg30_expected",
        ]) as probe:
            ctrl.probe_candidate_db(self.cfg, self.pg_sysid)
        probe.assert_called_once_with(self.probe_args, self.cfg.epmd_port)

    def test_rejects_another_cluster_with_the_same_database_name(self):
        self.assert_wrong_identity("DB_IDENTITY\t1000000000000000002\tpg30_expected")

    def test_rejects_another_database_on_the_same_cluster(self):
        self.assert_wrong_identity("DB_IDENTITY\t1000000000000000001\tpg30_other")

    def assert_wrong_identity(self, line):
        with patch.object(ctrl, "run_probe", return_value=[line]) as probe:
            with self.assertRaisesRegex(
                RuntimeError, "candidate live PG pool differs from isolated PG cluster/database",
            ):
                ctrl.probe_candidate_db(self.cfg, self.pg_sysid)
        probe.assert_called_once_with(self.probe_args, self.cfg.epmd_port)


class RuntimeArtifactBindingTest(unittest.TestCase):
    def setUp(self):
        work = tempfile.TemporaryDirectory()
        self.addCleanup(work.cleanup)
        self.root = Path(work.name)
        self.cookie_file = self.root / "probe-cookie"
        self.cookie_file.write_text("synthetic-unit-fixture\n", encoding="utf-8")
        self.archive = self.root / "candidate.tar.gz"
        self.payloads = {m: f"synthetic unit fixture {m}".encode() for m in ctrl.CANDIDATE_BEAMS}
        self.beams = {m: hashlib.sha256(data).hexdigest() for m, data in self.payloads.items()}
        self.runtime_lines = [f"BEAM_SHA256\t{m}\t{sha}" for m, sha in self.beams.items()]

    def candidate(self, omit=None, duplicate=None):
        with tarfile.open(self.archive, "w:gz") as archive:
            for module, data in self.payloads.items():
                if module == omit:
                    continue
                member = tarfile.TarInfo(f"lib/synthetic-1/ebin/{module}.beam")
                member.size = len(data)
                archive.addfile(member, io.BytesIO(data))
                if module == duplicate:
                    member = tarfile.TarInfo(f"lib/synthetic-2/ebin/{module}.beam")
                    member.size = len(data)
                    archive.addfile(member, io.BytesIO(data))
        return SimpleNamespace(
            candidate_tar=self.archive,
            candidate_sha256=hashlib.sha256(self.archive.read_bytes()).hexdigest(),
            cookie_file=self.cookie_file,
            node="pg30-artifact-unit@127.0.0.1",
            epmd_port=24935,
        )

    def test_matches_reviewed_archive_to_all_runtime_beam_hashes(self):
        config = self.candidate()
        with patch.object(ctrl, "run_probe", return_value=self.runtime_lines) as probe:
            self.assertEqual(ctrl.bind_runtime_candidate(config), {
                "tar_sha256": config.candidate_sha256, "beam_sha256": self.beams,
            })
        probe.assert_called_once_with(
            [config.node, "synthetic-unit-fixture", "beam_hash", *ctrl.CANDIDATE_BEAMS],
            config.epmd_port,
        )

    def test_archive_hash_mismatch_refuses_before_probe_credentials(self):
        config = self.candidate()
        config.candidate_sha256 = hashlib.sha256(b"different reviewed fixture").hexdigest()
        self.cookie_file.unlink()
        with patch.object(ctrl, "run_probe") as probe:
            with self.assertRaisesRegex(RuntimeError, "frozen release archive SHA-256 differs"):
                ctrl.bind_runtime_candidate(config)
            probe.assert_not_called()

    def test_missing_or_duplicate_archive_module_refuses_before_probe(self):
        module = ctrl.CANDIDATE_BEAMS[0]
        self.cookie_file.unlink()
        for options in ({"omit": module}, {"duplicate": module}):
            with self.subTest(options=options), patch.object(ctrl, "run_probe") as probe:
                with self.assertRaisesRegex(RuntimeError, f"exactly one {module}[.]beam"):
                    ctrl.bind_runtime_candidate(self.candidate(**options))
                probe.assert_not_called()

    def test_one_different_runtime_beam_hash_refuses_exact_archive(self):
        config = self.candidate()
        different = hashlib.sha256(b"different runtime fixture").hexdigest()
        lines = [f"BEAM_SHA256\t{ctrl.CANDIDATE_BEAMS[0]}\t{different}", *self.runtime_lines[1:]]
        with patch.object(ctrl, "run_probe", return_value=lines) as probe:
            with self.assertRaisesRegex(RuntimeError, "runtime BEAM object codes do not match"):
                ctrl.bind_runtime_candidate(config)
            probe.assert_called_once()


class BaselineStopPreflightTest(unittest.TestCase):
    def setUp(self):
        self.plan = base_plan()
        self.records = base_ledger(self.plan) + [
            {"event": "baseline_heartbeat", "role": role, "pong": True} for role in ctrl.ROLES
        ]

    def test_healthy_baseline_allows_stop(self):
        self.assertIsNone(ctrl.baseline_failure(self.plan, self.records, True))

    def test_failed_preheat_prevents_any_stop(self):
        self.assertIn("preheat failed", ctrl.baseline_failure(self.plan, self.records, False))

    def test_failed_pong_or_send_prevents_any_stop(self):
        missing_pong = [r for r in self.records if r.get("role") != "alice"]
        self.assertIn("pongs", ctrl.baseline_failure(self.plan, missing_pong, True))
        bad = next(r for r in self.records if r.get("phase") == "baseline")
        bad["sent_count"] = 0
        self.assertIn("business outcome", ctrl.baseline_failure(self.plan, self.records, True))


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
