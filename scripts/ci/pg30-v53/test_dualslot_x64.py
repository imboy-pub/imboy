#!/usr/bin/env python3
"""Offline pure-function and non-outage contract tests for dualslot_x64.py and HOLD vs FAIL split."""

import asyncio
import getpass
import json
import signal
import socket
import subprocess
import textwrap
import sys
import tempfile
import unittest
from functools import partial
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

from websockets.asyncio.server import serve

sys.path.insert(0, str(Path(__file__).resolve().parent))
import dualslot_x64 as dsl  # noqa: E402
import live_v53 as live  # noqa: E402

ROOT = Path(__file__).resolve().parents[3]
JOB = ROOT / ".github/workflows/pg30-rehearsal-job.yml"
NEW_WORKFLOW = ROOT / ".github/workflows/pg30-x64-dualslot-rehearsal.yml"
OLD_WORKFLOW = ROOT / ".github/workflows/pg30-v53-native-preflight.yml"
DEDICATED_BRANCH = "ci/pg30-x64-dualslot-rehearsal"


class GrantTests(unittest.TestCase):
    def test_no_outage_entry_prepares_t6_only_after_pass(self):
        args = [item for name in ("repo", "blue-release", "green-release", "owned", "otp", "psql", "out")
                for item in ("--" + name, "/fixture")]
        with patch.object(dsl.ci, "formal_pair", return_value=True), \
                patch.object(dsl.ci, "check_formal_selection"), patch.object(dsl, "_run") as run, \
                patch.object(dsl.ci, "prepare_formal_review", return_value=(None, {})) as review, \
                patch.object(dsl.ci, "root", return_value=Path("/private")), \
                patch.object(dsl.prep, "write_json") as write, patch.object(dsl.os, "umask"):
            run.return_value = dsl.EXIT_HOLD
            self.assertEqual(dsl.main(args + ["--prepare-formal-review"]), dsl.EXIT_HOLD)
            review.assert_not_called()
            run.return_value = 0
            self.assertEqual(dsl.main(args + ["--prepare-formal-review"]), 0)
            review.assert_called_once_with(dsl.controller, Path("/fixture").resolve())
            write.assert_called_once_with(Path("/private/formal-review-pending.private.json"), {})
            with self.assertRaisesRegex(ValueError, "full no-outage"):
                dsl.main(args + ["--prepare-formal-review", "--hold-after-ready"])
            self.assertEqual(run.call_count, 2)

    def test_machine_binding(self):
        expected = (63, "imboy_journal_decision_machine") if dsl.ci.paired() else (65, "imboy_journal_wal_machine")
        self.assertEqual((dsl.MACHINE_VERSION, dsl.MACHINE_MODULE), expected)
        with tempfile.TemporaryDirectory() as path:
            directory = Path(path) / "lib/imboy_journal-1/ebin"
            directory.mkdir(parents=True)
            for name in ("imboy_journal_decision_machine", "imboy_journal_wal_machine"):
                (directory / (name + ".beam")).write_text(name)
            self.assertEqual(dsl._machine_beam_sha(path), dsl.prep.digest(directory / (expected[1] + ".beam")))
            (directory / (expected[1] + ".beam")).unlink()
            with self.assertRaises(ValueError):
                dsl._machine_beam_sha(path)

    def test_loaded_journal_delegates(self):
        with tempfile.TemporaryDirectory() as path, patch.object(dsl, "remote_eval") as rpc:
            releases = [Path(path) / label for label in ("blue", "green")]
            hashes = {}
            for release in releases:
                directory = release / "lib/imboy_journal-1/ebin"
                directory.mkdir(parents=True)
                for mod in dsl.FORMAL_JOURNAL_MODULES:
                    beam = directory / (mod + ".beam")
                    beam.write_text(mod)
                    hashes[mod] = dsl.prep.digest(beam)
            rpc.return_value = "\n".join(hashes.values())
            self.assertEqual(dsl.loaded_journal_beams(*releases, None, 0, ""), hashes)
            rpc.return_value = rpc.return_value.replace(hashes["imboy_journal_projection_decision"], "a"*64)
            with self.assertRaisesRegex(ValueError, "loaded Journal module differs: imboy_journal_projection"):
                dsl.loaded_journal_beams(*releases, None, 0, "")
            beam.write_text("different WAL")
            with self.assertRaisesRegex(ValueError, "differs between slots"):
                dsl.loaded_journal_beams(*releases, None, 0, "")
            beam.unlink()
            with self.assertRaisesRegex(ValueError, "missing or ambiguous"):
                dsl.loaded_journal_beams(*releases, None, 0, "")

    def test_signed_deadline_required_on_all_formal_nodes(self):
        with patch.object(dsl.ci, "formal_pair", return_value=True):
            for node in (dsl.BLUE_NODE, dsl.GREEN_NODE, dsl.JOURNAL_NODE):
                witness = dsl.deadline_witness(node)
                self.assertIn(node, witness)
                self.assertIn("{ok,true}", witness)
                self.assertIn("projection_deadline", witness)
            with self.assertRaises(ValueError):
                dsl.deadline_witness("other")
        with patch.object(dsl.ci, "formal_pair", return_value=False):
            self.assertEqual(dsl.deadline_witness(dsl.BLUE_NODE), "")

    def test_rejected_install_does_not_advance_or_change_partition(self):
        with tempfile.TemporaryDirectory() as path:
            authority = object.__new__(dsl.FixtureAuthority)
            authority.directory = Path(path)
            authority.key = authority.previous = authority.otp = None
            authority.root = ((b"pg30", b"fixture", b"pair"), bytes(32))
            calls = []
            authority.sql = calls.append
            def observed(_otp, _epmd, _cookie, node, _key):
                digest = dsl.hashlib.sha256
                local = b"A"*32 if node == dsl.BLUE_NODE else b"B"*32
                return (digest(local).hexdigest(), digest(b"A"*32).hexdigest(), 1,
                        digest(b"1"*32).hexdigest(), 0)

            with (patch.object(dsl, "remote_eval", side_effect=["A"*32, "ok", "B"*32, "rejected"]),
                  patch.object(dsl.secrets, "token_hex", side_effect=lambda size: "1"*(size*2)),
                  patch.object(dsl, "_remote_owner", side_effect=observed),
                  patch.object(dsl, "require_live_owner") as check):
                authority.install(dsl.BLUE_NODE, "c2c:1:2", 12345, "")
                with self.assertRaises(ValueError):
                    authority.install(dsl.GREEN_NODE, "c2c:1:2", 12345, "")
                with self.assertRaises(ValueError):
                    authority.install(dsl.GREEN_NODE, "c2c:1:3", 12345, "")
            check.assert_called_once()
            self.assertEqual(len(calls), 1)
            self.assertEqual(authority.previous[dsl.Atom("epoch")], 1)
            self.assertEqual(authority.previous[dsl.Atom("instance")], b"A"*32)
            for file in Path(path).iterdir():
                self.assertEqual(file.stat().st_mode & 0o077, 0)


class ProjectionSampleTests(unittest.TestCase):
    def test_formal_owner_tracks_switchback_across_admissions(self):
        a, b, h = "a"*64, "b"*64, "d"*64
        window = dict(partition_key="c2c:900101:900102", checkpoint_seq_after=7,
                      writer398=dict(slot_instances=dict(blue=a, green=b), epoch=4, handoff_sha256=h))
        cfg = SimpleNamespace(epmd_port=12345, cookie_file="unused")
        doc = dict(single_projection_owner=dict(windows=[window]))
        primary = []
        bind = dsl.bind_formal_owner(lambda: "bound", doc, cfg, lambda _: primary[0], Path("otp"))

        def observe(pos, blue=a, green=b, epoch=4, handoff=h, valid=True):
            primary[:] = [f"{blue}|{epoch}|{handoff}|{pos}" if valid else ""]
            pair = [(i, blue, epoch, handoff, pos) for i in (blue, green)]
            with patch.object(live, "private_value", return_value="unused"), patch.object(
                    dsl, "_remote_owner", side_effect=pair):
                return bind()

        self.assertEqual(observe(7), "bound")
        self.assertEqual(observe(12), "bound")
        for changes in (dict(pos=11), dict(pos=13, valid=False), dict(pos=13, epoch=5),
                        dict(pos=13, blue="e"*64), dict(pos=13, green="f"*64), dict(pos=13, handoff="c"*64)):
            with self.subTest(**changes), self.assertRaises(ValueError):
                observe(**changes)
        self.assertEqual(observe(12), "bound")
        window["partition_key"] = "c2c:1:2"
        with self.assertRaises(ValueError):
            dsl.bind_formal_owner(lambda: None, doc, cfg, None, Path("otp"))

    def test_live_grant_requires_matching_primary_and_both_slots(self):
        a, b, handoff = "a"*64, "b"*64, "d"*64
        grants = [(i, a, 4, handoff, 7) for i in (a, b)]
        row = f"{a}|4|{handoff}|7"

        def check(pair, result=row, target=dsl.BLUE_NODE):
            dsl.require_live_owner(lambda _: result, "c2c:1:2", target, pair, 7)

        check(grants)
        for other in (None, grants[0], (b, a, 5, handoff, 7), (b, a, 4, handoff, 6)):
            with self.assertRaises(ValueError):
                check([grants[0], other])
        for bad in ("", row.replace(a, b), row.replace("4", "5"), row + "\n" + row):
            with self.assertRaises(ValueError):
                check(grants, bad)
        with self.assertRaises(ValueError):
            check(grants, target=dsl.GREEN_NODE)

    def test_legacy_and_398(self):
        key = "c2c:1:2"
        self.assertEqual(dsl._projection_sample(lambda _: "5", key, None), (5, None))
        seq, sample = dsl._projection_sample(lambda _: "ACTIVE|7|2|1", key, True)
        self.assertEqual(seq, 7)
        self.assertEqual(sample, {"phase": "ACTIVE", "generation": 2, "lease_valid": True})
        slot = {"ownership_verified": True}
        window = {"blue_after": slot, "green_after": slot, "owner398": [sample, sample]}
        result = dsl.evaluate_single_projection_owner([], [window])
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertIn("non-owner exclusion", result["reason"])
        for row, reason in [("ACTIVE|8|2|0", "inactive"), ("UNREGISTERED|8|0|0", "no owner")]:
            window["owner398"][1] = dsl._projection_sample(lambda _: row, key, True)[1]
            self.assertIn(reason, dsl.evaluate_single_projection_owner([], [window])["reason"])

    def test_same_transaction_and_instance_required(self):
        a, b, h = "a"*64, "b"*64, "f"*64
        receipts = dsl._writer_receipts(lambda _: f"8|{a}|41|{h}", "c2c:1:2", 7, 8)
        first = {"phase": "ACTIVE", "generation": 41, "lease_valid": True}
        snap = lambda n: [(x, a, 41, h, n) for x in (a, b)]
        row = dict(seq_id=8, old_seq=4, new_seq=5, slot="blue", client_port=4022)
        attempts = dict(blue=["run_ok"]*3, green=["non_owner"]*3)
        args = [snap(4), snap(5), first, first, 4, 5, [row], receipts, ({4022}, {4023}), attempts]
        self.assertEqual(dsl._writer_binding(*args)["slot"], "blue")
        for idx, value in [(1, snap(4)), (1, [None, None]), (3, dict(first, generation=42)),
                           (6, [dict(row, slot="green")]), (7, {}), (7, {8: (b, 41, h)}),
                           (8, ({4022}, {4022})), (9, dict(attempts, green=["unconfirmed"]*3))]:
            with self.subTest(index=idx):
                self.assertIsNone(dsl._writer_binding(*args[:idx], value, *args[idx+1:]))

    def test_gap_requires_every_decision_and_no_return_to_old_generation(self):
        key = "c2c:1:2"
        old = dict(slot="blue", epoch=41, instance_sha256="a"*64, handoff_sha256="c"*64)
        new = dict(slot="green", epoch=42, instance_sha256="b"*64, handoff_sha256="d"*64)
        actors = [(old["instance_sha256"], 41, old["handoff_sha256"]),
                  (new["instance_sha256"], 42, new["handoff_sha256"])]
        previous = dict(writer=old, position=4, audit_id=9, ports=({4100}, {4200}))
        audit = ["10|postgres-projector-v1|c2c:1:2|4|5|4100", "11|postgres-projector-v1|c2c:1:2|5|6|4200"]

        def check(lines, receipts, ports=({4100}, {4200})):
            def sql(query):
                if "JOIN public.msg_journal_projector_decision" in query:
                    return "\n".join(f"{idx}|{a}|{e}|{h}" for idx, (a, e, h) in receipts.items())
                return "\n".join(lines)
            return dsl._handoff_gap(sql, key, previous, new, 6, 11, ports)

        both = dict(zip((10, 11), actors))
        gap = check(audit, both)
        self.assertEqual((gap["previous_commits"], gap["current_commits"]), (1, 1))
        for rows, proofs in ((audit, {10: actors[0]}), (audit[:1], both),
                             (audit, {10: actors[1], 11: actors[0]}),
                             ([audit[0].replace("4100", "4200"), audit[1].replace("4200", "4100")],
                              {10: actors[1], 11: actors[0]}),
                             ([audit[0], audit[1].replace("|5|6|", "|4|6|")], both)):
            self.assertIsNone(check(rows, proofs))
        self.assertIsNone(check(audit, both, ({4111}, {4200})))

    def test_two_rotations_are_partial_evidence(self):
        windows = []
        for i in range(5):
            node = dsl.GREEN_NODE if i % 2 else dsl.BLUE_NODE
            name = "cutover_overlap" if i % 2 else "switchback_overlap"
            slot = "green" if i % 2 else "blue"
            instances = {"blue": "b"*64, "green": "a"*64}
            writer = dict(slot=slot, epoch=41+i, handoff_sha256=str(i)*64,
                          instance_sha256=instances[slot], slot_instances=instances, receipt_count=1)
            snap = {"ownership_verified": True}
            writer["receipt_count"] = 4
            sample = dict(phase="ACTIVE", generation=41+i, lease_valid=True)
            attempts = {slot: ["run_ok"]*3, ("blue" if i % 2 else "green"): ["non_owner"]*3}
            gap = dict(previous_commits=1, current_commits=0, from_seq=i*5-1, through_seq=i*5,
                       chain_sha256="e"*64) if i else None
            windows.append(dict(window_name=name if i else "pre_cutover_overlap", partition_key="c2c:1:2",
                                nginx_target_node=node, writer398=writer, blue_after=snap, green_after=snap,
                                checkpoint_seq_before=i*5, checkpoint_seq_after=i*5+4, both_slots_online=True,
                                lease_generation=41+i, owner398=[sample, sample], attempts398=attempts,
                                handoff_gap398=gap, advancing_commits=4, unattributed_advancing_commits=0,
                                blue_advancing_commits=0 if i % 2 else 4, green_advancing_commits=4 if i % 2 else 0,
                                burst_message_count=4, burst_stored_once_count=4, run_once_ok_calls=3,
                                audit_commit_chain_sha256="a"*64, nginx_target_matches_expected=True,
                                both_slots_lifecycle_ready=True, no_double_write_observed=True,
                                chain_contiguous=True, port_sets_disjoint=True, checkpoint_advanced=True))
        result = dsl.evaluate_single_projection_owner([], windows)
        self.assertTrue(result["two_round_writer_binding_observed"])
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertFalse(dsl._two_round_writers(windows[:-1]))
        for index, field in [(1, "blue"), (2, "blue"), (3, "green"), (4, "green")]:
            original = windows[index]["writer398"]
            changed = dict(original["slot_instances"], **{field: "c"*64})
            windows[index]["writer398"] = dict(original, slot_instances=changed,
                                                instance_sha256=changed[original["slot"]])
            self.assertFalse(dsl._two_round_writers(windows))
            windows[index]["writer398"] = original
        for update in (dict(instance_sha256="d"*64), dict(slot_instances=None),
                       dict(receipt_count=2), dict(handoff_sha256="bad")):
            altered = windows[:-1] + [dict(windows[-1], writer398=windows[-1]["writer398"] | update)]
            self.assertFalse(dsl._two_round_writers(altered))
        last = windows[-1]
        for invalid in (dict(owner398=[]), dict(attempts398={}), dict(handoff_gap398=None),
                        dict(handoff_gap398=dict(last["handoff_gap398"], previous_commits=0)),
                        dict(lease_generation=True), dict(unattributed_advancing_commits=1),
                        dict(blue_advancing_commits=3), dict(burst_stored_once_count=3)):
            with self.subTest(keys=list(invalid)):
                self.assertFalse(dsl._two_round_writers(windows[:-1]+[last | invalid]))
        windows[-1]["writer398"]["epoch"] = 41
        self.assertFalse(dsl._two_round_writers(windows))

    def test_invalid_samples(self):
        for row in ["", "ACTIVE|1|0|1", "HANDOFF|0|1|1", "ACTIVE|1|1|1\nextra",
                    "UNREGISTERED|1|2|0", "ACTIVE|9223372036854775808|1|1"]:
            with self.assertRaises(ValueError):
                dsl._projection_sample(lambda _: row, "c2c:1:2", True)
        with self.assertRaises(ValueError):
            dsl._projection_sample(self.fail, "c2c:1'", True)


class OtpPreflightTests(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name).resolve()
        self.prefix = self.root / "otp"
        self.public = self.prefix / "bin"
        self.internal = self.prefix / "lib/erlang/bin"
        self.public.mkdir(parents=True)
        self.internal.mkdir(parents=True)
        for name in ("erl", "escript"):
            target = self.internal / name
            target.touch(mode=0o700)
            (self.public / name).symlink_to("../lib/erlang/bin/" + name)

    def test_install_links_and_regular_executables(self):
        for name in ("erl", "escript"):
            dsl._otp_entry(self.prefix, name)
            entry = self.public / name
            with self.assertRaises(ValueError):
                dsl.prep.regular(entry)
            entry.unlink()
            entry.touch(mode=0o700)
            dsl._otp_entry(self.prefix, name)
            entry.chmod(0o600)
            with self.assertRaises(ValueError):
                dsl._otp_entry(self.prefix, name)

    def test_reject_wrong_name_external_loop_and_absolute(self):
        entry = self.public / "erl"
        for link in ("../lib/erlang/bin/escript", "../../outside", "erl", self.internal / "erl"):
            entry.unlink()
            entry.symlink_to(link)
            with self.subTest(link=link), self.assertRaises(ValueError):
                dsl._otp_entry(self.prefix, "erl")

    def test_reject_missing_chained_and_redirected_target(self):
        target = self.internal / "erl"
        target.unlink()
        with self.assertRaises(ValueError):
            dsl._otp_entry(self.prefix, "erl")
        target.symlink_to("escript")
        with self.assertRaises(ValueError):
            dsl._otp_entry(self.prefix, "erl")
        target.unlink()
        target.touch(mode=0o700)
        self.internal.rename(self.root / "other")
        self.internal.symlink_to(self.root / "other")
        with self.assertRaises(ValueError):
            dsl._otp_entry(self.prefix, "erl")

    def test_public_failure_has_only_bounded_check(self):
        args = SimpleNamespace(repo=ROOT, otp=self.prefix, out=self.root / "out")
        for name in ("escript", "erl"):
            entry = self.public / name
            entry.unlink()
            entry.symlink_to("sensitive-example")
            # Isolate the ambient GitHub environment: a runner on the formal
            # branch sets GITHUB_REF=FORMAL_REF without PG30_FORMAL_PAIR, which
            # would fail the controller preflight before the OTP checks below.
            with patch.dict(dsl.os.environ, RUNNER_TEMP=str(self.root),
                            GITHUB_REF="refs/heads/ci/pg30-offline-test", PG30_FORMAL_PAIR=""), \
                    patch.object(dsl, "controller", object()), patch("builtins.print"):
                self.assertEqual(dsl._run(args), dsl.EXIT_FAIL)
            raw = (args.out / "dualslot-failure.json").read_text()
            doc = json.loads(raw)
            self.assertEqual(doc["preflight_check"], "otp_" + name)
            self.assertFalse(doc["cutover_attempted"])
            self.assertNotIn(str(self.root), raw)
            self.assertNotIn("sensitive-example", raw)
            for change in ({"preflight_check": "arbitrary"}, {"phase": "fixture_attest"}):
                with self.assertRaises(ValueError):
                    dsl.validate_public_receipt(doc | change)


class ReadinessTests(unittest.TestCase):
    def test_both_slots_use_shared_client_and_verify_fence_before_projector(self):
        for node in (dsl.BLUE_NODE, dsl.GREEN_NODE):
            state = {}
            with patch.object(dsl, "remote_eval", side_effect=["fence_ok", "proj_ok|2"]) as rpc:
                result = dsl.lease_fence_and_projector_proof(None, 0, "", node, 990001, state=state)
            self.assertEqual(result["projector_checkpoint_positions"], 2)
            self.assertEqual(state["readiness_check"], "projector_ownership")
            expr = rpc.call_args_list[0].args[4]
            self.assertIn(node, expr)
            self.assertEqual(expr.count("msg_journal_transport_client, call_op, [set_lease_fence,"), 3)
            self.assertIn(dsl.JOURNAL_NODE, expr)
            self.assertIn("{ok, {error, stale_lease_fence}, Leader} = R3", expr)

    def test_wrong_fence_or_unverified_projector_cannot_pass(self):
        for replies, expected in ((["ok"], "lease_fence"), (["fence_ok"], "projector_ownership")):
            state = {}
            with (patch.object(dsl, "remote_eval", side_effect=replies),
                  patch.object(dsl.time, "monotonic", side_effect=[0, 61]),
                  self.assertRaises(ValueError)):
                dsl.lease_fence_and_projector_proof(None, 0, "", dsl.BLUE_NODE, 990001, state=state)
            self.assertEqual(state["readiness_check"], expected)

    def test_missing_or_unreadable_fd_witness_fails_closed(self):
        for error in (FileNotFoundError, PermissionError):
            with (patch.object(dsl, "_unit_main_pid", return_value=23),
                  patch.object(dsl, "_unit_cgroup_pids", return_value=[23]),
                  patch.object(Path, "iterdir", side_effect=error),
                  self.assertRaises((PermissionError, ValueError))):
                dsl._open_journal_data_fds("unit", "/journal")

    def test_timeout_snapshot_never_overrides_failure(self):
        slot = dict(slot="blue", node="expected", base_url="http://blue", unit="test")
        for code, raw, detail in (
            (503, b"private", "http_error"), (200, b"private", "invalid_json"),
            (200, b'{"status":"private"}', "not_ok"),
            (200, b'{"status":"ok","node":"private"}', "wrong_node"),
            (200, b'{"status":"ok","node":"expected"}', "ready"),
        ):
            state = dict(readiness_check="blue_http", checked_slot="blue")
            with (patch.object(dsl, "_unit_main_pid", return_value=12),
                  patch.object(Path, "read_text", return_value="beam.smp"),
                  patch.object(dsl.controller, "wait_http_readyz", return_value=False) as wait,
                  patch.object(dsl.controller, "_http_connection") as connect):
                connect.return_value.getresponse.return_value = SimpleNamespace(status=code, read=lambda n: raw)
                with self.assertRaisesRegex(ValueError, "did not become ready"):
                    dsl._wait_slot_ready(dsl.controller, slot, state)
                wait.assert_called_once_with("http://blue", "expected", 180.0)
                connect.return_value.close.assert_called_once()
            snap = state["timeout_snapshot"]
            self.assertEqual(snap, dict(main="beam", http=code, detail=detail))
            doc = dsl.make_public_receipt("FAIL", "READINESS_FAIL", "readiness", {}, state)
            self.assertNotIn("private", json.dumps(doc))
            for bad in (dict(raw="private"), dict(main="private"), dict(http=True), dict(detail="private")):
                with self.assertRaises(ValueError):
                    dsl.validate_public_receipt(doc | {"timeout_snapshot": snap | bad})
            dsl._readiness_slot(state, "green_http", "green")
            self.assertNotIn("timeout_snapshot", state)

    def test_collected_slot_exit_evidence_is_scoped_and_redacted(self):
        unit = "pg30-0123456789abcdef.service"
        records = [dict(UNIT=unit, EXIT_CODE="exited", EXIT_STATUS="127", MESSAGE="private"),
                   dict(UNIT=unit, UNIT_RESULT="exit-code"),
                   dict(UNIT="foreign.service", EXIT_CODE="killed", EXIT_STATUS="9"),
                   dict(UNIT=unit, UNIT_RESULT="private", EXIT_CODE="exited", EXIT_STATUS="999")]
        with tempfile.TemporaryDirectory() as tmp, patch.object(
                dsl.prep, "command", return_value="\n".join(map(json.dumps, records))) as cmd:
            path = Path(tmp) / "backend.private.log"
            path.write_bytes(b"private error while loading shared libraries: private")
            slot = dict(unit=unit, release=Path(tmp) / "release")
            info = dsl._startup_snapshot(slot)
            self.assertIn("UNIT=" + unit, cmd.call_args.args[0])
            self.assertIn("_PID=1", cmd.call_args.args[0])
            self.assertEqual(info, dict(result="exit-code", code="exited", status=127, hint="loader"))
            state = dict(readiness_check="blue_http", checked_slot="blue", probe_result="wait_timeout",
                         timeout_snapshot=dict(main="absent", http=0, detail="refused"), startup=info)
            doc = dsl.make_public_receipt("FAIL", "READINESS_FAIL", "readiness", {}, state)
            self.assertNotIn("private", json.dumps(doc))
            for bad in (dict(status=True), dict(status=-1), dict(hint="private"), dict(raw="private"),
                        dict(result="private"), dict(code="private")):
                with self.assertRaises(ValueError):
                    dsl.validate_public_receipt(doc | {"startup": info | bad})
            dsl._readiness_slot(state, "green_http", "green")
            self.assertNotIn("startup", state)

    def test_exit_snapshot_missing_records_does_not_invent_exit(self):
        unknown = dict(result="unknown", code="unknown", status=None, hint="unknown")
        with patch.object(dsl.prep, "command", side_effect=ValueError("private")) as command:
            self.assertEqual(dsl._startup_snapshot(dict(unit="other.service")), unknown)
            command.assert_not_called()
            slot = dict(unit="pg30-0123456789abcdef.service")
            self.assertEqual(dsl._startup_snapshot(slot), unknown)
            with tempfile.TemporaryDirectory() as tmp:
                slot["release"] = Path(tmp) / "release"
                path = Path(tmp) / "backend.private.log"
                path.write_bytes(b"eacces" + b"x" * 65536 + b"failed_to_start_child")
                self.assertEqual(dsl._startup_snapshot(slot), unknown | {"hint": "application"})
                path.unlink()
                path.symlink_to(__file__)
                self.assertEqual(dsl._startup_snapshot(slot), unknown)

    def test_timeout_transport_snapshot(self):
        for err, detail in ((ConnectionRefusedError, "refused"), (TimeoutError, "timeout"),
                            (ConnectionResetError, "transport")):
            with (patch.object(dsl, "_unit_main_pid", return_value=0),
                  patch.object(dsl.controller, "_http_connection", side_effect=err("private"))):
                snap = dsl._timeout_snapshot(dsl.controller, dict(unit="test", base_url="http://blue"))
            self.assertEqual(snap, dict(main="absent", http=0, detail=detail))

    def test_wait_timeout_and_switch_probe_are_bounded(self):
        slot = dict(slot="blue", node=dsl.BLUE_NODE, base_url="http://blue")
        state = dict(readiness_check="blue_http", checked_slot="blue")
        with self.assertRaises(ValueError):
            dsl._wait_slot_ready(SimpleNamespace(wait_http_readyz=lambda *_: False), slot, state)
        self.assertEqual(state["probe_result"], "wait_timeout")
        dsl.make_public_receipt("FAIL", "READINESS_FAIL", "readiness", {}, state)
        doc = dsl.make_public_receipt("FAIL", "STAGE_FAIL", "inflight_persistent", {},
                                      {"switch_probe": {"slot": "blue", "status": 503}})
        for changed in ({"slot": "other"}, {"status": False}, {"status": 600}, {"raw": "internal"}):
            with self.assertRaises(ValueError):
                dsl.validate_public_receipt(doc | {"switch_probe": doc["switch_probe"] | changed})

    def test_joint_ready_requires_concurrent_matching_slots(self):
        from threading import Barrier
        blue = dict(slot="blue", node=dsl.BLUE_NODE, base_url="http://blue")
        green = dict(slot="green", node=dsl.GREEN_NODE, base_url="http://green")
        barrier = Barrier(2, timeout=2)

        def read(url, timeout):
            barrier.wait()
            return (200, {"node": dsl.BLUE_NODE}) if url.startswith("http://blue/") else response

        for response in [(503, {}), (200, {"node": dsl.BLUE_NODE}), (0, None), (200, {"node": dsl.GREEN_NODE})]:
            state = {}
            with patch.object(dsl, "_http_json", side_effect=read):
                if response[1] == {"node": dsl.GREEN_NODE}:
                    dsl._joint_ready(blue, green, state)
                    continue
                with self.assertRaises(ValueError):
                    dsl._joint_ready(blue, green, state)
                self.assertEqual(state, dict(readiness_check="green_http", checked_slot="green",
                                             probe_result=response[0]))
                receipt = dsl.make_public_receipt("FAIL", "READINESS_FAIL", "readiness", {}, state)
                for field in ({"checked_slot": "blue"}, {"probe_result": 600}, {"probe_result": "private"}):
                    with self.assertRaises(ValueError):
                        dsl.validate_public_receipt(receipt | field)

    def test_public_readiness_diagnostics_are_bounded(self):
        def fail(args, root, stack, state, base):
            state.update(phase="readiness", readiness_check="projector_ownership", checked_slot="green", probe_result="halted")
            raise ValueError("private-probe-data")

        with tempfile.TemporaryDirectory() as tmp:
            args = SimpleNamespace(out=Path(tmp) / "out")
            with (patch.dict(dsl.os.environ, RUNNER_TEMP=tmp),
                  patch.object(dsl, "_rehearse_inner", fail), patch("builtins.print")):
                self.assertEqual(dsl._run(args), dsl.EXIT_FAIL)
            raw = (args.out / "dualslot-failure.json").read_text()
            self.assertNotIn("private-probe-data", raw)
            doc = json.loads(raw)
            self.assertEqual(doc["readiness_check"], "projector_ownership")
            self.assertEqual(doc.pop("checked_slot"), "green")
            self.assertEqual(doc.pop("probe_result"), "halted")
            for name in dsl.READINESS_CHECKS:
                dsl.validate_public_receipt(doc | {"readiness_check": name})
            for change in ({"readiness_check": "unknown"}, {"phase": "slot_start"}):
                with self.assertRaises(ValueError):
                    dsl.validate_public_receipt(doc | change)


class PureFunctionTests(unittest.TestCase):
    def test_prepare_slot_uses_its_own_http_port(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            version = src / "releases/1"
            version.mkdir(parents=True)
            (src / "BUILD_FILES.sha256").touch()
            (src / "releases/start_erl.data").write_text("17 1")
            for name in ("sys.config", "vm.args"):
                (version / name).touch()
            for name in ("login_rsa_priv.pem", "login_rsa_pub.pem"):
                (root / name).touch()
            manifests = dict.fromkeys(("blue", "green"), dsl.prep.digest(src / "BUILD_FILES.sha256"))
            shared = dict(repo=ROOT, rsa_dir=root, signing="test", epmd_port=19090, cookie="test",
                          cleanup_notes=[], secrets=dict(JWT_SECRET="a", POSTGRE_AES_KEY="b"),
                          wip398={"slot_manifests": manifests})

            def render(cmd, *args, **kwargs):
                if cmd[0] == "bash":
                    conf = Path(cmd[-1])
                    (conf / "sys.config").write_text("\n        {listen_ip, {127, 0, 0, 1}},")
                    (conf / "vm.args").touch()
                    (conf / "backend.env").write_text("IMBOY_JWT_KEY=a\nIMBOY_POSTGRE_AES_KEY=b\n")

            with (patch.object(dsl.prep, "command", render), patch.object(dsl.ci, "check_slot"),
                  patch.object(dsl.ci.w, "check_release"), patch.object(live, "scoped_config"),
                  patch.object(dsl, "inject_remote_transport", return_value="test"),
                  patch.object(dsl, "build_vm_args", return_value="test"),
                  patch.object(live, "plugin_trust_file", return_value="test"),
                  patch.object(dsl, "launch_unit", return_value="unit")):
                for port, label in enumerate(("blue", "green"), 18900):
                    sha = dsl.ci.PINS[label][0]
                    result = dsl.prepare_slot(None, root, label, src, sha, f"prod_{sha[:9]}@127.0.0.1",
                                              port, 19100, 19000, {"port": 15432, "owner": "test"}, ("a", "b", "c"),
                                              ("a", "b", 19001), ("cert", "key"), "ca", shared, root)
                    lines = (root / label / "conf/backend.private.env").read_text().splitlines()
                    self.assertEqual(result["base_url"], f"http://127.0.0.1:{port}")
                    self.assertIn("IMBOY_BASE_URL=" + result["base_url"], lines)
                    self.assertIn(f"IMBOY_WS_URL=ws://127.0.0.1:{port}/api/v1/ws", lines)

    def test_starting_slot_is_bounded(self):
        doc = dsl.make_public_receipt("FAIL", "READINESS_FAIL", "slot_start", {"starting_slot": "blue"})
        for change in ({"starting_slot": "other"}, {"phase": "readiness"}):
            with self.assertRaises(ValueError):
                dsl.validate_public_receipt(doc | change)


    def test_pins_distinguish_workflow_pin_from_updated_candidate(self):
        pins = dsl.pins_block()
        self.assertEqual(pins["workflow_pinned_sha"], dsl.BLUE_SHA)
        self.assertEqual(pins["updated_candidate_sha"], dsl.GREEN_SHA)
        self.assertNotEqual(pins["workflow_pinned_sha"], pins["updated_candidate_sha"])
        self.assertNotEqual(dsl.BLUE_TREE, dsl.GREEN_TREE)
        self.assertFalse(pins["src_diff_empty"])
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
        text = NEW_WORKFLOW.read_text() + JOB.read_text()
        self.assertNotIn("work" + "flow_dispatch", text)
        trigger = text.split("on:", 1)[1].split("jobs:", 1)[0]
        self.assertIn("branches: [ci/pg30-x64-dualslot-rehearsal, ci/pg30-wip398-dualslot-r5, ci/pg30-411-v63-dualslot]", trigger)
        self.assertIn("refs/heads/ci/pg30-x64-dualslot-rehearsal", text)
        self.assertIn("branches: [ci/pg30-x64-dualslot-rehearsal, ci/pg30-wip398-dualslot-r5, ci/pg30-411-v63-dualslot]", text)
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

    def test_review_lane_pins_sources_before_download_and_keeps_t6_private(self):
        text = JOB.read_text()
        caller = NEW_WORKFLOW.read_text()
        self.assertNotIn("ci/pg30-411-v63-dualslot", OLD_WORKFLOW.read_text())
        self.assertIn("PG30_FORMAL_PAIR: ${{ github.ref == '" + dsl.ci.REVIEW_REF + "' && '411-v63' || '' }}", text)
        self.assertLess(text.index("--review-pins"), text.index("GH_TOKEN: ${{ github.token }}"))
        self.assertLess(text.index('$APPROVED_SHA'), text.index("GH_TOKEN: ${{ github.token }}"))
        self.assertIn('[[ "$fingerprint" == "$RECIPIENT_PIN" ]]', text)
        for key in ("BASES", "BLUE", "GREEN"):
            self.assertIn(f"vars.PG30_411_{key}_OCI", text)
            self.assertNotIn(f"PG30_411_{key}_URL", text)
        self.assertNotIn("secrets.PG30_411", caller + text)
        self.assertIn("vars.PG30_411_T6_APPROVED_SHA == github.sha", caller)
        legacy, private = caller.split("  private-411:", 1)
        reader, writer = private.split("  publish-t6:", 1)
        writer, receipt = writer.split("  receipt:", 1)
        self.assertNotIn("packages:", legacy)
        self.assertIn("packages: read", reader)
        self.assertIn("packages: write", writer)
        self.assertIn("permissions: {}", receipt)
        self.assertIn("needs: private-411", writer)
        self.assertIn("needs: [private-411, publish-t6]", receipt)
        for part in (reader, writer, receipt):
            self.assertIn("github.repository_id == '1513367854'", part)
            self.assertIn("github.event.repository.private", part)
        self.assertEqual(text.count("GH_TOKEN: ${{ github.token }}"), 1)
        self.assertEqual(writer.count("GH_TOKEN: ${{ github.token }}"), 1)
        self.assertNotIn("ghcr_411_lane.sh inputs", writer)
        self.assertNotIn("ghcr_411_lane.sh t6", text)
        self.assertIn("path: ${{ runner.temp }}/pg30-sealed/t6.age", text)
        self.assertIn('[[ "$pin" == "$T6_OCI" ]]', writer)
        self.assertIn("retention-days: 1", text)
        self.assertIn('review+=(--prepare-formal-review)', text)
        self.assertIn('dualslot_x64.py" "${review[@]}"', text)
        public = text.split("- name: Upload allowlisted", 1)[1]
        for name in ("formal-review-pending.private.json", "formal-blue.private.tar.gz"):
            self.assertIn(name, text)
            self.assertNotIn(name, public)
        self.assertNotIn("PG30_ROOT", public)
        self.assertNotIn("t6.age", public)
        self.assertNotIn("t6.oci", public)
        self.assertLess(text.index("t6_handoff.py seal"), text.index("ghcr_411.py pack t6"))
        self.assertNotIn("packages: write", text)
        self.assertNotIn("oras cp", text)
        self.assertLess(text.index("exit \"$rc_out\""), text.index("t6_handoff.py seal"))
        self.assertIn("success() && github.ref == 'refs/heads/ci/pg30-411-v63-dualslot'", text)
        self.assertIn('--pair "${PG30_PAIR_SHA256:?}" --controller "$GITHUB_SHA"', text)

    def test_t6_verdict_requires_successful_delivery_and_never_approves(self):
        step = NEW_WORKFLOW.read_text().split("- name: Record T6 transport", 1)[1].split("- name:", 1)[0]
        script = textwrap.dedent(step.split("run: |", 1)[1])
        for rehearsal, sealed, transfer, pin, expected in (
                ("FAIL", "skipped", "skipped", "", "NOT_RUN"),
                ("PASS", "failure", "skipped", "", "FAIL"),
                ("PASS", "success", "failure", "a"*64, "FAIL"),
                ("PASS", "success", "skipped", "a"*64, "BLOCKED"),
                ("PASS", "success", "success", "invalid", "BLOCKED"),
                ("PASS", "success", "success", "a"*64, "PASS")):
            with self.subTest(expected=expected, transfer=transfer), tempfile.TemporaryDirectory() as tmp:
                receipt = Path(tmp) / "verdict.txt"
                original = f"dualslot_rehearsal={rehearsal}\nformal_pg30=NOT_RUN\n"
                receipt.write_text(original)
                env = dict(PG30_EVIDENCE=tmp, GITHUB_STEP_SUMMARY=tmp + "/summary",
                           REHEARSAL="success" if rehearsal == "PASS" else "failure", SEAL_RESULT=sealed, TRANSFER_RESULT=transfer,
                           T6_OCI="sha256:" + pin, SEALED_SHA="b"*64)
                run = subprocess.run(["bash", "-c", script], env=env, capture_output=True)
                self.assertEqual(run.returncode, 0 if expected == "PASS" else 1, run.stderr)
                text = receipt.read_text()
                self.assertTrue(text.startswith(original))
                self.assertIn(f"t6_handoff={expected}\nt6_independent_review=NOT_RUN\n", text)
                self.assertEqual("t6_manifest=" in text, expected == "PASS")
                self.assertEqual("t6_ciphertext_sha256=" in text, expected == "PASS")

    def test_preflight_workflow_and_live_exit_code_split_hold_from_readiness_fail(self):
        self.assertEqual(live.EXIT_DIAGNOSTIC_HOLD, 3)
        self.assertTrue(issubclass(live.DiagnosticHold, Exception))
        self.assertIsInstance(live.DiagnosticHold({"stage": "x"}), Exception)
        live_src = Path(live.__file__).read_text()
        self.assertIn("raise DiagnosticHold(hold_report)", live_src)
        self.assertIn("parser.exit(EXIT_DIAGNOSTIC_HOLD", live_src)
        self.assertIn("except DiagnosticHold as hold:", live_src)
        self.assertIn("except Exception:", live_src)
        self.assertIn("PG30_DIAGNOSTIC_HOLD stage=sequential_restart_diagnostic formal_pg30=NOT_RUN", live_src)
        wf = OLD_WORKFLOW.read_text()
        # The diagnostic hold lives in live_v53; the reviewed branch workflow
        # runs the formal lane through a validating verdict helper and never
        # translates a diagnostic or partial lane into a PASS line itself.
        self.assertIn("--confirm-owned-formal-1800s", wf)
        self.assertIn("formal_verdict_v53.py", wf)
        self.assertIn("bluegreen_proof_v53.py", wf)
        self.assertIn("dualslot_x64.py", wf)
        self.assertIn("--lane-rc \"$rc\"", wf)
        self.assertIn("if ((rc != 0 && rc != 3)); then", wf)
        self.assertNotIn("diagnostic_hold=PASS", wf)
        for forbidden in ("short_window=PASS", "formal_pg30=PASS", "blue_green_rollback=PASS",
                          "a2_a3_a4=PASS", "negative_controls=PASS"):
            self.assertNotIn(forbidden, wf)


class NativeEvidenceTests(unittest.TestCase):
    def _base_inflight_facts(self):
        return {
            "old_slot_node": dsl.BLUE_NODE, "target_node": dsl.GREEN_NODE,
            "entry_port": 40001, "independent_live_ws": True, "continuous_reader": True,
            "old_route": dict(node=dsl.BLUE_NODE, sha=dsl.BLUE_SHA, manifest_sha256="a"*64,
                              entry_port=40001, upstream_port=40002, local_port=45001, connection_id="1:2"),
            "new_route": dict(node=dsl.GREEN_NODE, sha=dsl.GREEN_SHA, manifest_sha256="b"*64,
                              entry_port=40001, upstream_port=40003, local_port=45002, connection_id="2:3"),
            "device_ack_count": 2, "pre_ack_receipt_count": 0,
            "probe_msg_id": "separate-send", "probe_conv_seq": 2,
            "events": list(dsl.ACK_EVENTS), "receiver_device_id": "bob",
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
        # Port continuity is necessary but cannot replace WS and reader identity.
        port_changed = self._base_inflight_facts() | {"local_port_after": 45002}
        self.assertEqual(dsl.evaluate_inflight_ack(port_changed)["status"], "NOT_ATTESTED")
        # Explicit server error / duplicate receipt / duplicate message are real FAILs.
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"ack_error_seen": True})
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"pg_receipt_row_count": 2})
        with self.assertRaises(ValueError):
            dsl.evaluate_inflight_ack(self._base_inflight_facts() | {"stored_message_copies": 2})

    def test_inflight_requires_bound_routes_and_order(self):
        facts = self._base_inflight_facts()
        for change in ({"probe_conv_seq": 0}, {"probe_msg_id": facts["msg_id"]},
                       {"events": dsl.ACK_EVENTS[::-1]}, {"pre_ack_receipt_count": 1},
                       {"device_ack_count": 1}, {"continuous_reader": False},
                       {"pg_device_id_matches": False}, {"independent_live_ws": False}):
            self.assertEqual(dsl.evaluate_inflight_ack(facts | change)["status"], "NOT_ATTESTED")
        for change in ({"node": dsl.BLUE_NODE}, {"sha": dsl.BLUE_SHA}, {"entry_port": 40099},
                       {"connection_id": "1:2"}, {"manifest_sha256": "a"*64}):
            changed = facts | {"new_route": facts["new_route"] | change}
            self.assertEqual(dsl.evaluate_inflight_ack(changed)["status"], "NOT_ATTESTED")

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


class InflightLoopbackTests(unittest.IsolatedAsyncioTestCase):
    """Real controller readers, loopback Nginx and two synthetic WS backends."""

    async def asyncSetUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.clients = {}
        self.acks = []
        self.receipts = set()
        self.draining = set()
        self.tokens = {name: dict(uid=100 + i, did=name, token="fixture")
                       for i, name in enumerate(("alice", "bob", "carol"))}
        self.slots = []
        for node, sha in [(dsl.BLUE_NODE, dsl.BLUE_SHA), (dsl.GREEN_NODE, dsl.GREEN_SHA)]:
            server = await serve(partial(self.backend, node), "127.0.0.1", 0,
                                 subprotocols=["imboy-json"], ping_interval=None,
                                 process_request=partial(self.ready, node))
            self.addAsyncCleanup(self.close_server, server)
            self.slots.append(dict(node=node, sha=sha, http_port=server.sockets[0].getsockname()[1]))
        with socket.socket() as sock:
            sock.bind(("127.0.0.1", 0))
            self.port = sock.getsockname()[1]
        for subdir in ("logs", "tmp"):
            (self.root / subdir).mkdir()
        self.url = f"ws://127.0.0.1:{self.port}/api/v1/ws"
        self.configure(self.slots[0])
        self.master = await asyncio.create_subprocess_exec(
            "nginx", "-p", str(self.root), "-e", "stderr", "-c", "nginx.conf", "-g", "daemon off;")
        self.addAsyncCleanup(self.close_nginx)
        await self.wait_worker()

    async def close_server(self, server):
        server.close()
        await server.wait_closed()

    async def close_nginx(self):
        if self.master.returncode is None:
            self.master.terminate()
        await asyncio.wait_for(self.master.wait(), 5)

    def configure(self, slot):
        text = dsl.nginx_config_text(self.port, slot["http_port"], getpass.getuser(), self.root)
        (self.root / "nginx.conf").write_text(text)

    async def wait_worker(self):
        for _ in range(200):
            self.assertIsNone(self.master.returncode)
            if (self.root / "nginx.pid").exists():
                try:
                    _, writer = await asyncio.open_connection("127.0.0.1", self.port)
                    writer.close()
                    await writer.wait_closed()
                    return
                except OSError:
                    pass
            await asyncio.sleep(.01)
        self.fail("owned nginx did not start")

    async def backend(self, node, ws):
        did = ws.request.headers["did"]
        self.clients[did] = (node, ws)
        await ws.send(json.dumps({"fixture_node": node}))
        async for raw in ws:
            if raw.startswith("CLIENT_ACK,"):
                _, kind, mid, device = raw.split(",")
                self.acks.append((node, ws, mid, device, node in self.draining))
                self.receipts.add((device, mid))
                await ws.send(json.dumps(dict(type="CLIENT_ACK_CONFIRM", action="CLIENT_ACK_CONFIRM",
                                              id=mid, in_reply_to=mid)))
            else:
                frame = json.loads(raw)
                await self.clients["bob"][1].send(raw)
                if getattr(self, "deny_probe", False) and self.clients["bob"][0] != node:
                    await ws.send(json.dumps(dict(type="ERROR", in_reply_to=frame["id"])))
                    continue
                await ws.send(json.dumps(dict(type="C2C_SERVER_ACK", in_reply_to=frame["id"], conv_seq=1)))

    def ready(self, node, ws, request):
        if request.path == "/readyz":
            return ws.respond(200, json.dumps({"node": node}))

    def switch(self, port):
        self.configure(next(s for s in self.slots if s["http_port"] == port))
        self.master.send_signal(signal.SIGHUP)

    def assert_master_unchanged(self):
        return int((self.root / "nginx.pid").read_text()) == self.master.pid

    def query(self, sql):
        if "msg_c2c" in sql:
            return "1"
        for device, mid in self.receipts:
            if dsl.expected_ack_target(100, "alice", mid) in sql:
                self.assertIn(f"device_id=convert_to('{device}','UTF8')", sql)
                self.assertIn("tenant_id=convert_to('pg30v53-act-0123456789abcdef','UTF8')", sql)
                return "1|1"
        return "0|0"

    async def transition(self, old, new, fault=None):
        mod = dsl.controller
        connect = mod.WSClient.connect
        clients = {}

        async def observe(client):
            await connect(client)
            clients[client.did] = client

        async def switch():
            self.original = self.clients["bob"][1]
            self.assertFalse(clients["bob"].reader_task.done())
            if fault == "wrong_upstream":
                return {}
            with patch.object(dsl, "SAMPLE_DURATION_S", 1.4):
                return await dsl._switch_and_sample_async(
                    mod, self, self.url.replace("ws://", "http://").split("/api")[0],
                    self.url, self.tokens, None, self.root, old["node"], new["http_port"], new["node"])

        async def drain():
            self.draining.add(old["node"])
            if fault in ("drop", "reconnect"):
                await self.original.close()
                bob = clients["bob"]
                await bob.reader_task
                if fault == "reconnect":
                    bob.closed = False
                    await bob.connect()
            return True

        def attest(slot):
            return dict(node=slot["node"], sha=slot["sha"],
                        manifest_sha256=slot["sha"][0] * 64)

        with patch.object(mod.WSClient, "connect", observe):
            _, result = await dsl._inflight_transition(
                mod, self.url, self.tokens, None, self.root, "test", old, new,
                switch, drain, attest, self.query, "pg30v53-act-0123456789abcdef")
        self.draining.clear()
        self.assertTrue(clients["bob"].reader_task.done())
        return result

    async def test_original_reader_survives_reload(self):
        records = []
        import formal_v53 as formal
        manifests = dict(blue=dsl.BLUE_SHA[0]*64, green=dsl.GREEN_SHA[0]*64)
        for number in range(1, dsl.ROUNDS + 1):
            for old, new in (self.slots, self.slots[::-1]):
                result = await self.transition(old, new)
                self.assertEqual(result["status"], "ATTESTED", result)
                self.assertEqual(self.clients["alice"][0], new["node"])
                self.assertEqual(self.acks[-2:], [
                    (old["node"], self.original, result["msg_id"], "bob", True)] * 2)
                self.assertEqual(result["events"], dsl.ACK_EVENTS)
                self.assertNotEqual(result["old_route"]["connection_id"],
                                    result["new_route"]["connection_id"])
                record = dict(result, round=number)
                formal._check_transition(record, manifests, dsl)
                records.append(record)
        self.assertEqual(dsl._aggregate_inflight(records)["status"], "ATTESTED")
        self.assertEqual(dsl._aggregate_inflight(records[:-1])["status"], "NOT_ATTESTED")
        self.assertEqual(len(self.receipts), len(records))

    async def test_wrong_upstream(self):
        result = await self.transition(*self.slots, fault="wrong_upstream")
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertEqual(result["new_route"]["node"], dsl.BLUE_NODE)

    async def test_upgrade_without_business_acceptance(self):
        self.deny_probe = True
        result = await self.transition(*self.slots)
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertFalse(self.acks)

    async def test_disconnected(self):
        result = await self.transition(*self.slots, fault="drop")
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertFalse(self.acks)

    async def test_reconnected(self):
        result = await self.transition(*self.slots, fault="reconnect")
        self.assertIsNot(self.original, self.clients["bob"][1])
        self.assertEqual(result["status"], "NOT_ATTESTED")
        self.assertFalse(self.acks)


class FailureDiagnosticTests(unittest.TestCase):
    def test_failure_location_fields_are_bounded_and_fail_only(self):
        doc = dsl.make_public_receipt("FAIL", "READINESS_FAIL", "inflight_persistent", {})
        self.assertTrue(dsl.validate_public_receipt(
            doc | {"failure_line": 2100, "failure_class": "ValueError"}))
        for change in ({"failure_line": 0}, {"failure_line": 100001}, {"failure_line": True},
                       {"failure_line": "2100"}, {"failure_class": "bad name"},
                       {"failure_class": "x" * 41}, {"failure_class": 3}):
            with self.assertRaises(ValueError):
                dsl.validate_public_receipt(doc | change)
        hold = dsl.make_public_receipt("HOLD", "HOLD", "complete", {})
        with self.assertRaises(ValueError):
            dsl.validate_public_receipt(hold | {"failure_line": 2100})

    def test_cgroup_membership_accepts_proc_cgroup_and_rejects_other_unit(self):
        text = "0::/system.slice/pg30-0123456789abcdef.service\n"
        self.assertTrue(dsl._cgroup_path_matches(
            text, "/system.slice/pg30-0123456789abcdef.service"))
        self.assertFalse(dsl._cgroup_path_matches(text, "/system.slice/other.service"))
        self.assertFalse(dsl._cgroup_path_matches("", "/system.slice/x.service"))
        self.assertFalse(dsl._cgroup_path_matches(text, "relative"))

    def test_unit_membership_prefers_cgroup_procs(self):
        with patch.object(dsl.prep, "command", return_value="/system.slice/x.service\n"), \
             patch.object(dsl, "_unit_cgroup_pids", return_value=[4242]):
            self.assertTrue(dsl._unit_membership_verified(
                "pg30-0123456789abcdef.service", 4242))
            self.assertFalse(dsl._unit_membership_verified(
                "pg30-0123456789abcdef.service", 4243))
        with patch.object(dsl.prep, "command", return_value="not-a-cgroup\n"):
            with self.assertRaises(ValueError):
                dsl._unit_membership_verified("pg30-0123456789abcdef.service", 4242)

    def test_slot_artifact_uses_unit_membership_proof_and_run_reports_bounded_location(self):
        src = Path(dsl.__file__).read_text()
        self.assertIn('_unit_membership_verified(slot["unit"], int(pid))', src)
        self.assertIn('sections["failure_line"] = line', src)
        self.assertIn('sections["failure_class"] = exc_name', src)


class StandaloneEvalTerminationTests(unittest.TestCase):
    """`erl -noshell -eval Expr` never stops by itself: every one-shot probe must halt."""

    def test_read_only_mtls_negative_eval_body_halts_explicitly(self):
        captured = {}

        def fake_command(args, label, *, timeout=30, cwd=None, env=None, data=None):
            captured["args"] = list(args)
            captured["label"] = label
            captured["timeout"] = timeout
            return "ro_negative_ok\n"

        with tempfile.TemporaryDirectory() as tmp:
            release = Path(tmp) / "release"
            (release / "lib" / "imboy_journal-0.1.0" / "ebin").mkdir(parents=True)
            certs = {"ca": str(Path(tmp) / "ca.pem"), "ro_cert": str(Path(tmp) / "ro.crt"),
                     "ro_key": str(Path(tmp) / "ro.key")}
            with patch.object(dsl.prep, "command", side_effect=fake_command):
                result = dsl._read_only_mtls_negative(
                    Path(tmp) / "otp", release, {"j_tls": 24444, "epmd": 24369}, certs)
        self.assertEqual(result, {"read_only_op_allowed_contract_false": True,
                                  "read_only_mtls_write_rejected": True})
        args = captured["args"]
        self.assertEqual(args[1:5], ["+S", "2:2", "-noshell", "-pa"])
        self.assertNotIn("-name", args)
        body = args[args.index("-eval") + 1]
        self.assertTrue(body.endswith('io:format("ro_negative_ok~n"), halt(0)'), body)
        self.assertIn('false = imboy_journal_transport:op_allowed(<<"read_only">>, <<"set_lease_fence">>, #{})', body)

    def test_live_one_shot_eval_probes_halt_explicitly(self):
        source = Path(live.__file__).read_text()
        self.assertIn('ok = file:write_file(os:getenv(\\"PG30_PUBLIC_KEY_FILE\\"), Pub, [exclusive]), halt(0).', source)
        self.assertIn('io:format("~B|~s|~B~n", [V, SHA, Effective]), halt(0).', source)


class SlotPinTests(unittest.TestCase):
    def test_expected_epmd_registrations_derive_from_slot_nodes(self):
        source = Path(dsl.__file__).read_text()
        self.assertNotIn("6ea047756", source)
        self.assertEqual(dsl.BLUE_NODE, f"prod_{dsl.BLUE_SHA[:9]}@127.0.0.1")
        self.assertEqual(dsl.GREEN_NODE, f"prod_{dsl.GREEN_SHA[:9]}@127.0.0.1")
        self.assertIn('(BLUE_NODE.split("@", 1)[0], str(ports["dist_blue"]))', source)
        self.assertIn('(GREEN_NODE.split("@", 1)[0], str(ports["dist_green"]))', source)


class GreenBuildPathTests(unittest.TestCase):
    def test_green_artifact_reuses_the_blue_out_path_for_identical_journal_beams(self):
        text = OLD_WORKFLOW.read_text()
        move = 'mv -- "$PG30_ROOT/backend-out" "$PG30_ROOT/blue-build"'
        green = '--out "$PG30_ROOT/backend-out" --jobs 3'
        self.assertIn(move, text)
        self.assertIn(green, text)
        self.assertLess(text.index(move), text.index(green))
        self.assertIn('--blue-release "$PG30_ROOT/blue-build/backend"', text)
        self.assertIn('--green-release "$PG30_ROOT/backend-out/backend"', text)
        self.assertIn('--build "$PG30_ROOT/blue-build/work/imboy"', text)
        self.assertNotIn('--out "$PG30_ROOT/green-build"', text)


if __name__ == "__main__":
    unittest.main()
