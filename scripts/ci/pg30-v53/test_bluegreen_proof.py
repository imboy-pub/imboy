#!/usr/bin/env python3
"""Offline contract tests for the v66 blue-green admission proof producer.

No services, Docker, database or stop commands. The fixture reproduces the
bounded public dual-slot receipt shape and the native evidence pair; every
missing or contradictory observation must be refused.
"""
import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bluegreen_proof_v53 as proof
import formal_v53 as formal
import prepare_v53 as prep

CANDIDATE_BEAMS = ("imboy_app", "elib_pg", "msg_journal_c2c_delivery", "imboy_journal",
                   "websocket_handler", "elib_cnv", "imboy_migrate", "webrtc_signal", "webrtc_ws_logic")
OTHER_SHA = "2" * 40
OTHER_TREE = "3" * 40


def candidate():
    return {"archive_sha256": "a" * 64,
            "archive_beam_sha256": {name: "b" * 64 for name in CANDIDATE_BEAMS}}


def pg_param():
    return {"container_id": "d" * 64, "system_identifier": "7394859305218624571"}


def drain_record(round_no, label):
    return {"round": round_no, "slot_label": label,
            "old_drain_readyz_503": True, "old_drain_http_503": True,
            "old_drain_new_ws_refused_503": True, "old_drain_ack_confirmed": True,
            "old_drain_new_write_1012": True}


def biz(tag):
    return {"a2_send_ok": True, "a3_attempts": 2, "a3_stored_copies": 1,
            "a4_ack_confirmed": True, "same_conv_seq": True, "idempotent_rejected": False,
            "a2_message_id": "dsl" + tag, "catchup_wall_s": 1.25}


def receipt(verdict="HOLD", kind="HOLD"):
    rounds = []
    for number in (1, 2):
        rounds.append({
            "round": number,
            "cutover": {"all_200": True, "domain_node_flipped": True, "from_node_seen": True,
                        "to_node_seen": True, "final_node_matches_target": True,
                        "persistent_ws_connected": True},
            "drain_old_blue": drain_record(number, "blue"),
            "active_green_business": biz(f"r{number}g"),
            "cross_slot_retry": {"cross_slot_retry_ok": True, "same_conv_seq": True,
                                 "idempotent_rejected": False, "stored_copies": 1,
                                 "catchup_wall_s": 0.5},
            "switchback": {"all_200": True, "switchback_readyz_200": True,
                           "switchback_domain_node_blue": True, "to_node_seen": True,
                           "final_node_matches_target": True, "persistent_ws_connected": True},
            "drain_green": drain_record(number, "green"),
            "switchback_business": biz(f"r{number}sb"),
            "green_lease_fence_monotonic": True,
            "green_stale_lease_fence_rejected": True,
        })
    attested = verdict == "PASS"
    owner = {"status": "ATTESTED" if attested else "NOT_ATTESTED",
             "two_round_writer_binding_observed": False, "no_double_write_observed": True,
             "both_slots_ownership_verified_same_window": True,
             "same_window_overlap_measured": True,
             "sequential_ownership_verified_accepted_as_proof": False}
    blue_route = {"node": "prod_940ee56d2@127.0.0.1", "sha": prep.BACKEND}
    green_route = {"node": "prod_2@127.0.0.1", "sha": OTHER_SHA}
    transitions = [{"round": 1, "old_route": blue_route, "new_route": green_route},
                   {"round": 1, "old_route": green_route, "new_route": blue_route},
                   {"round": 2, "old_route": blue_route, "new_route": green_route},
                   {"round": 2, "old_route": green_route, "new_route": blue_route}]
    doc = {
        "stage": proof.DUALSLOT_STAGE, "verdict": verdict, "kind": kind, "phase": "complete",
        "blue_node": "prod_940ee56d2@127.0.0.1", "green_node": "prod_2@127.0.0.1",
        "journal_node": "imboyjournal@127.0.0.1",
        "cutover_attempted": True, "audit_cleanup_verified": True,
        "pg_stopped_or_restarted": False, "journal_stopped_or_restarted_during_rehearsal": False,
        "formal_pg30": "NOT_RUN", "short_window": "NOT_RUN", "long_default": "NOT_RUN",
        "bindings": {"blue_sha": prep.BACKEND, "blue_tree": prep.TREE,
                     "green_sha": OTHER_SHA, "green_tree": OTHER_TREE,
                     "journal_sha": prep.JOURNAL, "migration_head": 413,
                     "pg_container_id": pg_param()["container_id"],
                     "pg_system_identifier": pg_param()["system_identifier"]},
        "slots": {
            "blue": {"node": "prod_940ee56d2@127.0.0.1", "http_port": 26801,
                     "unit": "pg30-aaaaaaaaaaaaaaaa.service", "open_journal_data_fds": [],
                     "imboy_journal_app_started": False, "ra_app_started": False},
            "green": {"node": "prod_2@127.0.0.1", "http_port": 26802,
                      "unit": "pg30-bbbbbbbbbbbbbbbb.service", "open_journal_data_fds": [],
                      "imboy_journal_app_started": False, "ra_app_started": False},
        },
        "journal": {"unit": "pg30-cccccccccccccccc.service", "node": "imboyjournal@127.0.0.1",
                    "pid": 4242, "storage_uid": 1001, "machine_version_loaded": 65,
                    "machine_version_effective": 65},
        "rounds": rounds,
        "separate_new_conn_drain": [drain_record(1, "blue"), drain_record(1, "green"),
                                    drain_record(2, "blue"), drain_record(2, "green")],
        "inflight_persistent_ack": {"status": "ATTESTED", "via": "nginx_pre_cutover_persistent_socket",
                                    "transitions": transitions},
        "single_projection_owner": owner,
        "witnesses": {"pg_postmaster_unchanged": True, "pg_system_identifier_unchanged": True,
                      "pg_container_id_unchanged": True, "journal_pid_unchanged": True,
                      "journal_restarted": False, "journal_storage_uid_unchanged": True,
                      "journal_server_id_unchanged": True,
                      "journal_machine_version_loaded": 65,
                      "journal_machine_version_effective": 65,
                      "nginx_master_unchanged": True, "open_journal_data_fds": [],
                      "imboy_journal_app_started": False},
        "summary": {"pg_postmaster_unchanged": True, "journal_pid_unchanged": True,
                    "journal_restarted": False, "journal_machine_version_loaded": 65,
                    "journal_machine_version_effective": 65, "journal_server_id_unchanged": True,
                    "contracts_compatible": True, "lease_fence_monotonic": True,
                    "stale_lease_fence_rejected": True, "a2_send_ok": True, "a3_stored_copies": 1,
                    "a4_ack_confirmed": True, "old_drain_readyz_503": True,
                    "old_drain_ack_confirmed": True, "old_drain_new_write_1012": True,
                    "nginx_master_unchanged": True, "cutover_all_200": True,
                    "cross_slot_stored_once": True, "open_journal_data_fds": [],
                    "imboy_journal_app_started": False,
                    "inflight_persistent_ack_attested": True,
                    "single_projection_owner_attested": attested},
        "evidence_status": "COMPLETE_ATTESTED" if attested else "EVIDENCE_INCOMPLETE_HOLD",
        "missing_evidence": [] if attested else ["single_projection_owner"],
        "pins": {"workflow_pinned_sha": prep.BACKEND, "workflow_pinned_tree": prep.TREE,
                 "updated_candidate_sha": OTHER_SHA, "updated_candidate_tree": OTHER_TREE},
    }
    return doc


def native_doc(doc):
    """The bounded native evidence projection actually written by dualslot_x64."""
    journal = doc["journal"]
    return {
        "stage": doc["stage"], "verdict": doc["verdict"], "kind": doc["kind"], "phase": doc["phase"],
        "blue_node": doc["blue_node"], "green_node": doc["green_node"],
        "journal_node": doc["journal_node"], "pins": copy.deepcopy(doc["pins"]),
        "inflight_persistent_ack": copy.deepcopy(doc["inflight_persistent_ack"]),
        "single_projection_owner": copy.deepcopy(doc["single_projection_owner"]),
        "separate_new_conn_drain": copy.deepcopy(doc["separate_new_conn_drain"]),
        "evidence_status": doc["evidence_status"], "missing_evidence": list(doc["missing_evidence"]),
        "cutover_attempted": True, "audit_cleanup_verified": True,
        "pg_stopped_or_restarted": False,
        "journal_identity": {"unit": journal["unit"], "node": journal["node"], "pid": journal["pid"],
                             "storage_uid": journal["storage_uid"], "machine_version": 65,
                             "server_repr": "journal-server"},
        "short_window": "NOT_RUN", "long_default": "NOT_RUN", "formal_pg30": "NOT_RUN",
    }


def build(verdict="HOLD", kind="HOLD", mutate=None, native_mutate=None):
    doc = receipt(verdict, kind)
    if mutate is not None:
        doc = mutate(doc) or doc
    native = native_doc(doc)
    if native_mutate is not None:
        native = native_mutate(native) or native
    return proof.build_proof(doc, native, candidate(), pg_param())


class BlueGreenProofTests(unittest.TestCase):
    def test_hold_receipt_without_own_attestation_yields_gate_document(self):
        doc = build()
        self.assertEqual(doc["stage"], formal.BLUEGREEN_STAGE)
        self.assertEqual(doc["verdict"], "PASS")
        self.assertEqual(doc["own_01_16"], "NOT_ATTESTED")
        self.assertEqual(doc["source_receipt_verdict"], "HOLD")
        self.assertIs(formal.validate_bluegreen(doc, candidate(), pg_param())["a2_a3_a4"], "PASS")
        self.assertEqual(doc["artifacts"]["blue"]["release_tar_sha256"], candidate()["archive_sha256"])
        self.assertNotEqual(doc["artifacts"]["blue"]["backend_head"], doc["artifacts"]["green"]["backend_head"])
        self.assertEqual(doc["a2_send"]["message_id"], "dslr1g")
        self.assertEqual(doc["a3_idempotent"], {"ok": True, "attempts": 2, "stored": 1})
        self.assertEqual(doc["switch"]["rounds"], 2)

    def test_pass_receipt_carries_own_attestation_status(self):
        doc = build("PASS", "DUALSLOT_PASS")
        self.assertEqual(doc["own_01_16"], "ATTESTED")

    def test_missing_drain_observation_is_refused(self):
        def mutate(doc):
            doc["rounds"][0]["drain_old_blue"]["old_drain_new_write_1012"] = False
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_single_round_is_refused(self):
        def mutate(doc):
            doc["rounds"] = doc["rounds"][:1]
            doc["separate_new_conn_drain"] = doc["separate_new_conn_drain"][:2]
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_native_evidence_disagreement_is_refused(self):
        for key, value in (("inflight_persistent_ack", {"status": "NOT_ATTESTED", "transitions": []}),
                           ("single_projection_owner", {"status": "NOT_ATTESTED"}),
                           ("separate_new_conn_drain", []),
                           ("evidence_status", "COMPLETE_ATTESTED"),
                           ("cutover_attempted", False),
                           ("pg_stopped_or_restarted", True),
                           ("pins", {})):
            with self.subTest(key=key):
                with self.assertRaises(ValueError):
                    build(native_mutate=lambda native, k=key, v=value: native.__setitem__(k, v))
        with self.assertRaises(ValueError):
            build(native_mutate=lambda native: native["journal_identity"].__setitem__("pid", 1))

    def test_diagnostic_receipt_is_refused(self):
        def mutate(doc):
            doc["stage"] = "PG30_SEQUENTIAL_RESTART_DIAGNOSTIC"
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_pg_instance_mismatch_is_refused(self):
        def mutate(doc):
            doc["bindings"]["pg_container_id"] = "e" * 64
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_stale_journal_binding_is_refused(self):
        def mutate(doc):
            doc["bindings"]["journal_sha"] = "f" * 40
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_unified_head_414_binding_is_admitted(self):
        def mutate(doc):
            doc["bindings"]["migration_head"] = 414
        doc = build("PASS", "DUALSLOT_PASS", mutate)
        self.assertEqual(doc["verdict"], "PASS")
        self.assertIs(formal.validate_bluegreen(doc, candidate(), pg_param())["a2_a3_a4"], "PASS")

    def test_current_known_heads_415_416_and_417_are_admitted(self):
        for head in (415, 416, 417):
            with self.subTest(head=head):
                def mutate(doc):
                    doc["bindings"]["migration_head"] = head
                doc = build("PASS", "DUALSLOT_PASS", mutate)
                self.assertEqual(doc["verdict"], "PASS")
                self.assertEqual(formal.validate_bluegreen(doc, candidate(), pg_param())["a2_a3_a4"], "PASS")

    def test_unknown_migration_head_is_refused(self):
        def mutate(doc):
            doc["bindings"]["migration_head"] = 418
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_identical_artifacts_are_refused(self):
        def mutate(doc):
            doc["bindings"]["green_sha"] = prep.BACKEND
            doc["bindings"]["green_tree"] = prep.TREE
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_unbound_candidate_artifact_is_refused(self):
        def mutate(doc):
            doc["bindings"]["blue_sha"] = "4" * 40
            doc["bindings"]["blue_tree"] = "5" * 40
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_unattested_inflight_ack_is_refused(self):
        def mutate(doc):
            doc["inflight_persistent_ack"]["status"] = "NOT_ATTESTED"
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_incomplete_same_window_ownership_is_refused(self):
        for key in ("no_double_write_observed", "both_slots_ownership_verified_same_window",
                    "same_window_overlap_measured"):
            with self.subTest(key=key):
                with self.assertRaises(ValueError):
                    build(mutate=lambda doc, k=key: doc["single_projection_owner"].__setitem__(k, False))

    def test_sequential_ownership_cannot_substitute(self):
        def mutate(doc):
            doc["single_projection_owner"]["sequential_ownership_verified_accepted_as_proof"] = True
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_unpaired_receipt_cannot_claim_pair_writer_binding(self):
        def mutate(doc):
            doc["single_projection_owner"]["two_round_writer_binding_observed"] = True
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_slot_route_binding_must_match_pins(self):
        def mutate(doc):
            doc["inflight_persistent_ack"]["transitions"][0]["new_route"]["sha"] = "9" * 40
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_sampler_readyz_observation_is_required(self):
        for step, key in (("cutover", "to_node_seen"), ("switchback", "final_node_matches_target")):
            with self.subTest(step=step):
                with self.assertRaises(ValueError):
                    build(mutate=lambda doc, s=step, k=key: doc["rounds"][0][s].__setitem__(k, False))

    def test_pg_postmaster_witness_is_required(self):
        def mutate(doc):
            doc["witnesses"]["pg_container_id_unchanged"] = False
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_journal_restart_is_refused(self):
        def mutate(doc):
            doc["witnesses"]["journal_restarted"] = True
        with self.assertRaises(ValueError):
            build(mutate=mutate)

    def test_public_projection_is_bounded(self):
        doc = build()
        public = proof.public_projection(doc)
        self.assertEqual(public["own_01_16"], "NOT_ATTESTED")
        text = json.dumps(public)
        self.assertNotIn("pg_container_id", text)
        self.assertNotIn("pg_system_identifier", text)
        self.assertNotIn("pg_container_id", json.dumps(public["artifacts"]))
        self.assertEqual(public["candidate"], {"tar_sha256": candidate()["archive_sha256"]})

    def test_cli_writes_proof_from_owned_receipts(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "candidate-binding.json").write_text(json.dumps(candidate()))
            (root / "pg-prep-receipt.json").write_text(json.dumps(pg_param()))
            (root / "dualslot-hold.json").write_text(json.dumps(receipt()))
            (root / "dualslot-native-evidence.json").write_text(json.dumps(native_doc(receipt())))
            out = root / "bluegreen-proof.private.json"
            public = root / "bluegreen-proof.json"
            rc = proof.main(["--receipt", str(root / "dualslot-hold.json"),
                             "--native", str(root / "dualslot-native-evidence.json"),
                             "--owned", str(root), "--out", str(out), "--public-out", str(public)])
            self.assertEqual(rc, 0)
            written = json.loads(out.read_text())
            self.assertEqual(written["stage"], formal.BLUEGREEN_STAGE)
            self.assertEqual(json.loads(public.read_text())["verdict"], "PASS")


if __name__ == "__main__":
    unittest.main()
