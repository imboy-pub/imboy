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
        self.assertIn("dualslot-failure.json", text)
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


if __name__ == "__main__":
    unittest.main()
