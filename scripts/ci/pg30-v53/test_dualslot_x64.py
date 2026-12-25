#!/usr/bin/env python3
"""Offline pure-function and non-outage contract tests for dualslot_x64.py and HOLD vs FAIL split."""

import json
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import dualslot_x64 as dsl  # noqa: E402
import live_v53 as live  # noqa: E402

ROOT = Path(__file__).resolve().parents[3]
NEW_WORKFLOW = ROOT / ".github/workflows/pg30-x64-dualslot-rehearsal.yml"
OLD_WORKFLOW = ROOT / ".github/workflows/pg30-v53-native-preflight.yml"
DEDICATED_BRANCH = "ci/pg30-x64-dualslot-rehearsal"


class PureFunctionTests(unittest.TestCase):
    def test_pins_distinguish_workflow_pin_from_updated_candidate(self):
        pins = dsl.pins_block()
        self.assertEqual(pins["workflow_pinned_sha"], dsl.BLUE_SHA)
        self.assertEqual(pins["updated_candidate_sha"], dsl.GREEN_SHA)
        self.assertNotEqual(pins["workflow_pinned_sha"], pins["updated_candidate_sha"])
        self.assertNotEqual(dsl.BLUE_TREE, dsl.GREEN_TREE)
        self.assertTrue(pins["src_diff_empty"])
        self.assertTrue(pins["tree_identity_differs"])
        self.assertEqual(dsl.JOURNAL_SHA, live.prep.JOURNAL)
        self.assertEqual(dsl.BLUE_SHA, live.prep.BACKEND)

    def test_erlang_term_types_and_map_key_order(self):
        term = dsl.erlang_term({dsl.Atom("port"): 9443, dsl.Atom("host"): "127.0.0.1",
                                dsl.Atom("bin"): b"ok", dsl.Atom("t"): (True, None)})
        self.assertEqual(
            term,
            '#{bin => <<"ok">>,host => "127.0.0.1",port => 9443,t => {true,undefined}}')
        self.assertEqual(dsl.erlang_term('a"b\\c'), '"a\\"b\\\\c"')
        self.assertEqual(dsl.erlang_term(b"\x01\x02"), "<<1,2>>")

    def test_inject_remote_transport_once_and_refuse_existing(self):
        base = ("{imboy, [\n"
                '        {journal_lease_tenant, {dedicated, <<"pg30v53-act-0123456789abcdef">>}},\n'
                '        {other_transport_key, 1}\n'
                "    ]}.\n")
        out = dsl.inject_remote_transport(
            base, "pg30v53-act-0123456789abcdef", 19443,
            "/tmp/ca.pem", "/tmp/cert.pem", "/tmp/key.pem")
        self.assertEqual(out.count("{journal_transport, remote},"), 1)
        self.assertEqual(out.count("{projector_consumer_id,"), 1)
        self.assertIn("{journal_transport_remote, #{host => \"127.0.0.1\", port => 19443,", out)
        with self.assertRaises(ValueError):
            dsl.inject_remote_transport(out, "pg30v53-act-0123456789abcdef", 19443,
                                        "/tmp/ca.pem", "/tmp/cert.pem", "/tmp/key.pem")
        with self.assertRaises(ValueError):
            dsl.inject_remote_transport(base, "pg30v53-act-ffffffffffffffff", 19443,
                                        "/tmp/ca.pem", "/tmp/cert.pem", "/tmp/key.pem")

    def test_vm_args_and_ports(self):
        vm = dsl.build_vm_args(
            "-name imboy@127.0.0.1\n-kernel inet_dist_listen_min 9100 inet_dist_listen_max 9100\n",
            dsl.BLUE_NODE, 19101)
        self.assertIn(f"-name {dsl.BLUE_NODE}", vm)
        self.assertIn("inet_dist_listen_min 19101 inet_dist_listen_max 19101", vm)
        self.assertIn("{127,0,0,1}", vm)
        seen = set()

        def fake_port(blocked):
            self.assertIn(21000, blocked)
            self.assertIn(5432, blocked)
            p = 20000 + len(seen)
            while p in blocked:
                p += 1
            seen.add(p)
            return p

        ports = dsl.allocate_ports([21000], 5432, fake_port)
        self.assertEqual(len(set(ports.values())), len(dsl.PORT_NAMES))

    def test_close_code_starttime_uid_and_contracts(self):
        class Frame:
            close_code = 1012

        class Exc(Exception):
            pass

        exc = Exc("boom")
        exc.rcvd = Frame()
        self.assertEqual(dsl.extract_close_code(exc), 1012)
        self.assertIsNone(dsl.extract_close_code(True))
        stat = "123 (my (proc)) S " + " ".join(str(i) for i in range(18)) + " 98765 " + "0 " * 5
        self.assertEqual(dsl.proc_starttime_from_stat(stat), 98765)
        self.assertEqual(dsl.uid_from_status("Name:\tx\nUid:\t1001\t1001\t1001\t1001\n"), 1001)
        mb = {"message_contracts": {"journal_c2c_text": {"v": 1}}}
        ok, keys, digest = dsl.contracts_compatible(mb, mb)
        self.assertTrue(ok)
        self.assertEqual(keys, ["journal_c2c_text"])
        self.assertEqual(len(digest), 64)
        bad, _, _ = dsl.contracts_compatible(mb, {"message_contracts": {"journal_c2c_text": {"v": 2}}})
        self.assertFalse(bad)

    def test_summarize_samples_and_public_receipts(self):
        summary = dsl.summarize_samples([(200, dsl.BLUE_NODE), (200, dsl.GREEN_NODE)],
                                        dsl.BLUE_NODE, dsl.GREEN_NODE)
        self.assertTrue(summary["all_200"] and summary["to_node_seen"]
                        and summary["final_node_matches_target"])
        base = dsl._public_base()
        for verdict, kind in (("PASS", "DUALSLOT_PASS"), ("HOLD", "HOLD"),
                              ("FAIL", "READINESS_FAIL"), ("FAIL", "STAGE_FAIL")):
            doc = dsl.make_public_receipt(verdict, kind, "complete", base)
            self.assertTrue(dsl.validate_public_receipt(doc))
        for bad_doc in (
            dsl.make_public_receipt("FAIL", "STAGE_FAIL", "round_cutover", base) | {"verdict": "PASS"},
            dsl.make_public_receipt("PASS", "DUALSLOT_PASS", "complete", base) | {"phase": "unknown_phase"},
            dsl.make_public_receipt("PASS", "DUALSLOT_PASS", "complete", base) | {"auth_token": "x"},
        ):
            with self.subTest(bad=bad_doc.get("verdict")), self.assertRaises(ValueError):
                dsl.validate_public_receipt(bad_doc)

    def test_rehearsal_script_never_stops_postgres_or_uses_stock_outage_paths(self):
        source = Path(dsl.__file__).read_text()
        for forbidden in ("pg_ctl", "docker stop", "docker restart", "docker kill",
                          "systemctl stop", "short.run(", "formal.run(", "admit_owned_membership"):
            self.assertNotIn(forbidden, source)
        # Only owned unit teardown is permitted, and only through _nonraising_unit_stop.
        self.assertIn("_nonraising_unit_stop", source)


class WorkflowAndHoldSplitTests(unittest.TestCase):
    def test_new_workflow_is_dedicated_branch_first_push_only_and_non_outage(self):
        text = NEW_WORKFLOW.read_text()
        self.assertNotIn("work" + "flow_dispatch", text)
        trigger = text.split("on:", 1)[1].split("jobs:", 1)[0]
        self.assertIn("branches: [ci/pg30-x64-dualslot-rehearsal]", trigger)
        self.assertIn("refs/heads/ci/pg30-x64-dualslot-rehearsal", text)
        self.assertIn("branches: [ci/pg30-x64-dualslot-rehearsal]", text)
        self.assertNotIn("ci/pg30-latest-main-x64-formal]", trigger)
        self.assertIn("github.event.created", text)
        self.assertIn("!github.event.forced", text)
        self.assertIn("!github.event.deleted", text)
        self.assertIn("github.run_attempt == 1", text)
        for forbidden in ("--confirm-owned-short-95s", "--confirm-long-outage",
                          "short_window=PASS", "formal_pg30=PASS", "formal_a2_a3_a4=PASS",
                          "short.run", "formal.run", "long" + "_default",
                          "pg_ctl stop", "docker stop", "docker restart"):
            self.assertNotIn(forbidden, text, f"forbidden outage marker in workflow: {forbidden}")
        self.assertIn("GREEN_SHA", text)
        self.assertIn(dsl.GREEN_SHA, text)
        self.assertIn(dsl.BLUE_SHA, text)
        self.assertIn("artifact-binding.json", text)
        self.assertIn("dualslot-proof.json", text)
        self.assertIn("dualslot-hold.json", text)
        self.assertIn("dualslot-native-evidence.json", text)
        self.assertIn("dualslot-failure.json", text)
        self.assertIn('read_valid("dualslot-hold.json")', text)
        self.assertIn('"inflight_persistent_ack=" + ev_status(', text)
        self.assertIn('"single_projection_owner=" + ev_status(', text)
        self.assertIn("inflight_persistent_ack=ATTESTED", text)
        self.assertIn("single_projection_owner=ATTESTED", text)
        # Exit-code separation in workflow verdict mapping.
        self.assertIn("elif rc == 3:", text)
        self.assertIn("kind == \"READINESS_FAIL\"", text)
        self.assertIn("kind == \"STAGE_FAIL\"", text)
        # Host nginx.service must be inactive/masked before rehearsal.
        self.assertIn("systemctl is-active --quiet nginx.service", text)

    def test_preflight_workflow_and_live_exit_code_split_hold_from_readiness_fail(self):
        self.assertEqual(live.EXIT_DIAGNOSTIC_HOLD, 3)
        self.assertTrue(issubclass(live.DiagnosticHold, Exception))
        self.assertIsInstance(live.DiagnosticHold({"stage": "x"}), Exception)
        live_src = Path(live.__file__).read_text()
        self.assertIn("raise DiagnosticHold(hold_report)", live_src)
        self.assertIn("parser.exit(EXIT_DIAGNOSTIC_HOLD", live_src)
        self.assertIn("except DiagnosticHold as hold:", live_src)
        self.assertIn("except Exception:", live_src)
        wf = OLD_WORKFLOW.read_text()
        self.assertIn("if ((rc != 0 && rc != 3)); then", wf)
        self.assertIn("phase1_live_readiness=FAIL\\ndiagnostic_hold=NONE", wf)
        self.assertIn("phase1_live_readiness=PASS\\ndiagnostic_hold=HOLD", wf)
        self.assertNotIn("diagnostic_hold=PASS", wf)
        for forbidden in ("short_window=PASS", "formal_pg30=PASS", "blue_green_rollback=PASS",
                          "a2_a3_a4=PASS"):
            self.assertNotIn(forbidden, wf)


class NativeEvidenceTests(unittest.TestCase):
    def _base_inflight_facts(self):
        return {
            "msg_id": "dslif1-abc123",
            "sender_uid": 900101,
            "sender_did": "did-alice-1",
            "delivered_before_cutover": True,
            "no_ack_before_drain": True,
            "nginx_node_before": dsl.BLUE_NODE,
            "nginx_node_after_cutover": dsl.GREEN_NODE,
            "old_slot_drain_readyz_503": True,
            "socket_open_after_reload_cutover": True,
            "socket_open_before_ack": True,
            "local_port_before": 45001,
            "local_port_after": 45001,
            "ack_confirm_received": True,
            "ack_replay_confirm_received": True,
            "same_msg_id_verified": True,
            "ack_error_seen": False,
            "pg_receipt_row_count": 1,
            "pg_receipt_target_matches": True,
            "pg_device_id_matches": True,
            "stored_message_copies": 1,
        }

    def _window(self, name, nginx_node):
        snap = dsl.parse_projector_snapshot_line("proj_snap|1|10|0|1|0|0|ready\n")
        snap_after = dict(snap, projected_batches=14)
        return {
            "window_name": name, "partition_key": "c2c:900101:900102",
            "nginx_target_node": nginx_node, "both_slots_online": True,
            "blue_before": snap, "blue_after": snap_after,
            "green_before": snap, "green_after": snap_after,
            "lease_generation": None,
            "chain_contiguous": True, "no_double_write_observed": True,
            "blue_advancing_commits": 2, "green_advancing_commits": 2,
            "unattributed_advancing_commits": 0,
        }

    def test_expected_ack_target_canonical_and_guarded(self):
        target = dsl.expected_ack_target(900101, "did-alice-1", "dslif1-abc123")
        self.assertEqual(
            target, "c2c:900101:11:did-alice-1:13:dslif1-abc123")
        with self.assertRaises(ValueError):
            dsl.expected_ack_target(900101, "bad'did", "m1")
        with self.assertRaises(ValueError):
            dsl.expected_ack_target(0, "did-a", "m1")
        with self.assertRaises(ValueError):
            dsl.expected_ack_target(1, "did-a", "x" * 41)

    def test_evaluate_inflight_ack_attested_vs_hold_vs_contradiction(self):
        ok = dsl.evaluate_inflight_ack(self._base_inflight_facts())
        self.assertEqual(ok["status"], "ATTESTED")
        self.assertFalse(ok["substitutes_new_conn_drain"])
        self.assertEqual(ok["expected_target_event_id"],
                         dsl.expected_ack_target(900101, "did-alice-1", "dslif1-abc123"))
        # Dropped pre-cutover socket during reload/cutover/drain -> NOT_ATTESTED (never PASS).
        dropped = self._base_inflight_facts()
        dropped.update({"socket_open_before_ack": False, "local_port_after": -1,
                        "ack_confirm_received": False, "ack_replay_confirm_received": False,
                        "same_msg_id_verified": False})
        self.assertEqual(dsl.evaluate_inflight_ack(dropped)["status"], "NOT_ATTESTED")
        # Same local port reused by a new socket is still fine only if socket stayed open;
        # local port change always blocks ATTESTED.
        port_changed = self._base_inflight_facts() | {"local_port_after": 45002}
        self.assertEqual(dsl.evaluate_inflight_ack(port_changed)["status"], "NOT_ATTESTED")
        # Explicit server error / duplicate receipt / duplicate message are real FAILs.
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"ack_error_seen": True})
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"pg_receipt_row_count": 2})
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"stored_message_copies": 2})

    def test_new_conn_drain_never_substitutes_persistent_ack(self):
        rec = dsl._new_conn_drain_record(1, "blue", {
            "old_drain_readyz_503": True, "old_drain_http_503": True,
            "old_drain_new_ws_refused_503": True, "old_drain_ack_confirmed": True,
            "old_drain_new_write_1012": True,
        })
        self.assertFalse(rec["is_persistent_nginx_inflight_ack"])
        self.assertFalse(rec["substitutes_persistent_ack"])
        self.assertTrue(rec["old_drain_ack_confirmed"])

    def test_pg_client_port_mapping_and_attribution(self):
        # local port 0xB001 = 45057, remote 0x1538 = 5432; inode 111 matches, 222 does not.
        tcp = (
            "  sl  local_address rem_address   st tx_queue rx_queue tr tm->when retrnsmt   uid  timeout inode\n"
            "   0: 0100007F:B001 0100007F:1538 01 00000000:00000000 00:00000000 00000000  1000        0 111 1 0000000000000000 20 4 30 10 -1\n"
            "   1: 0100007F:B002 0100007F:1538 01 00000000:00000000 00:00000000 00000000  1000        0 222 1 0000000000000000 20 4 30 10 -1\n"
            "   2: 0100007F:B003 0100007F:1538 0A 00000000:00000000 00:00000000 00000000  1000        0 333 1 0000000000000000 20 4 30 10 -1\n"
        )
        ports = dsl.pg_client_ports_from_proc_tcp(tcp, {111, 333}, 5432)
        self.assertEqual(ports, [0xB001])
        self.assertEqual(dsl.attribute_client_port(0xB001, {0xB001}, {0xB100}), "blue")
        self.assertEqual(dsl.attribute_client_port(0xB100, {0xB001}, {0xB100}), "green")
        self.assertEqual(dsl.attribute_client_port(0xB001, {0xB001}, {0xB001}), "unattributed")
        self.assertEqual(dsl.attribute_client_port(9999, set(), set()), "unattributed")

    def test_overlap_chain_contiguous_and_fork_rejected(self):
        rows = [
            {"seq_id": 1, "consumer_id": dsl.PROJECTOR_CONSUMER, "partition_key": "c2c:1:2",
             "old_seq": 5, "new_seq": 6, "client_port": 40001, "slot": "blue"},
            {"seq_id": 2, "consumer_id": dsl.PROJECTOR_CONSUMER, "partition_key": "c2c:1:2",
             "old_seq": 6, "new_seq": 6, "client_port": 40002, "slot": "green"},
            {"seq_id": 3, "consumer_id": dsl.PROJECTOR_CONSUMER, "partition_key": "c2c:1:2",
             "old_seq": 6, "new_seq": 8, "client_port": 40002, "slot": "green"},
        ]
        out = dsl.evaluate_overlap_chain(rows, dsl.PROJECTOR_CONSUMER, "c2c:1:2")
        self.assertTrue(out["chain_contiguous"])
        self.assertEqual((out["blue_advancing_commits"], out["green_advancing_commits"]), (1, 1))
        self.assertEqual(out["lock_touch_updates"], 1)
        self.assertEqual(out["last_new_seq"], 8)
        forked = [dict(r) for r in rows]
        forked[2] = dict(forked[2], old_seq=7)
        with self.assertRaises(ValueError):
            dsl.evaluate_overlap_chain(forked, dsl.PROJECTOR_CONSUMER, "c2c:1:2")
        regressed = [dict(r) for r in rows] + [
            {"seq_id": 4, "consumer_id": dsl.PROJECTOR_CONSUMER, "partition_key": "c2c:1:2",
             "old_seq": 8, "new_seq": 7, "client_port": 40001, "slot": "blue"}]
        with self.assertRaises(ValueError):
            dsl.evaluate_overlap_chain(regressed, dsl.PROJECTOR_CONSUMER, "c2c:1:2")

    def test_single_projection_owner_stays_not_attested_despite_overlap(self):
        cols = ["consumer_id", "last_partition_seq", "partition_key", "updated_at"]
        windows = [
            self._window("pre_cutover_overlap", dsl.BLUE_NODE),
            self._window("cutover_overlap", dsl.GREEN_NODE),
            self._window("switchback_overlap", dsl.BLUE_NODE),
        ]
        ev = dsl.evaluate_single_projection_owner(cols, windows)
        self.assertEqual(ev["status"], "NOT_ATTESTED")
        self.assertTrue(ev["both_slots_ownership_verified_same_window"])
        self.assertTrue(ev["no_double_write_observed"])
        self.assertTrue(ev["same_window_overlap_measured"])
        self.assertFalse(ev["exclusive_lease_owner_attested"])
        self.assertFalse(ev["sequential_ownership_verified_accepted_as_proof"])
        self.assertFalse(ev["lease_generation_column_present"])
        self.assertIsNone(ev["windows"][0]["lease_generation"])

    def test_hold_and_native_evidence_receipts_pass_schema(self):
        inflight = dsl.evaluate_inflight_ack(self._base_inflight_facts())
        single = dsl.evaluate_single_projection_owner(
            ["consumer_id", "last_partition_seq", "partition_key", "updated_at"],
            [self._window("pre_cutover_overlap", dsl.BLUE_NODE),
             self._window("cutover_overlap", dsl.GREEN_NODE),
             self._window("switchback_overlap", dsl.BLUE_NODE)])
        base = dsl._public_base()
        hold_doc = dsl.make_public_receipt("HOLD", "HOLD", "complete", base, {
            "inflight_persistent_ack": inflight, "single_projection_owner": single,
            "separate_new_conn_drain": [dsl._new_conn_drain_record(1, "blue", {})],
            "evidence_status": "EVIDENCE_INCOMPLETE_HOLD",
            "missing_evidence": ["single_projection_owner"], "formal_pg30": "NOT_RUN",
            "cutover_attempted": True,
        })
        self.assertTrue(dsl.validate_public_receipt(hold_doc))
        state = {
            "cutover_started": True,
            "journal_identity": {"unit": "pg30-0123456789abcdef.service", "node": dsl.JOURNAL_NODE},
            "native_evidence": {
                "inflight_persistent_ack": inflight, "single_projection_owner": single,
                "separate_new_conn_drain": [], "windows_list": [], "audit_cleanup_verified": True,
            },
        }
        nat = dsl._native_evidence_doc("HOLD", "HOLD", "complete", base, state)
        self.assertTrue(dsl.validate_public_receipt(nat))
        self.assertEqual(nat["formal_pg30"], "NOT_RUN")
        self.assertEqual(nat["evidence_status"], "EVIDENCE_INCOMPLETE_HOLD")
        # Complete run emits PASS only when BOTH statuses are ATTESTED; script source check.
        src = Path(dsl.__file__).read_text()
        self.assertIn('if doc.get("verdict") == "HOLD":', src)
        self.assertIn("return EXIT_HOLD", src)
        self.assertNotIn('"formal_pg30": "PASS"', src)
        self.assertIn("_drop_checkpoint_audit(admin_sql)\n        audit_cleanup_verified = True", src)


if __name__ == "__main__":
    unittest.main()
