"""Offline use of the stock parsers and fixture. No real child, server or outage."""
import io
import os
import json
import tempfile
from pathlib import Path
import sys
import unittest
from unittest.mock import Mock, patch

import ci_wip398 as ci
import formal_v53 as formal
import rtc_handoff_v53 as handoff
import short_v53 as short

with patch.object(sys, "path", [str(Path(__file__).resolve().parents[3] / "test/scripts"), *sys.path]):
    import test_pg30v52_rtc_sidecar as fixtures

ctrl = fixtures.ctrl


class PairedObserver(unittest.TestCase):
    def setUp(self):
        self.fixture = fixtures.Fixture()
        self.fixture.setUp()
        self.addCleanup(self.fixture.doCleanups)
        self.doc = self.fixture.paired_manifest()
        self.doc["migration_head_expected"] = 411
        self.doc["wip398"]["migration_head_expected"] = 411
        self.fixture.write_manifest(self.doc)
        cfg = self.cfg = self.fixture.cfg
        self.root = cfg.run_dir.parent
        cfg.http_base = f"https://127.0.0.1:{cfg.port}"
        cfg.pg_container = cfg.pg_owner + "-pg"
        cfg.cookie_file, cfg.epmd_port = self.root / "cookie", 27525
        cfg.pg_password_file = self.root / "pw"
        cfg.candidate_tar = self.root / "archive"
        self.pg = dict(owner=cfg.pg_owner, port=25825, container_id=cfg.pg_container_id)
        self.args = (cfg, self.root, self.pg, self.doc, "900500000001")
        script = ctrl.DEFAULT_MATRIX.with_name("pg30v52_controller.py")
        self.short = short.cli_args(script, *self.args, "sessions", "key", self.root / "short.private")
        self.long = formal.controller_argv(script, *self.args, self.root / "formal.private", "sessions", "key")

    def test_formal_411_never_admits_old_398_candidate(self):
        legacy = self.doc | {"migration_head_expected": 398}
        with patch.object(ci, "formal_pair", return_value=True), patch.object(ci, "verify_pair") as pair:
            with self.assertRaisesRegex(ValueError, "formal 411 pair inputs required"):
                formal._pair_gate(ctrl, {}, {}, legacy, {}, self.cfg, lambda _: "")
            pair.assert_not_called()

    def test_formal_gate_checks_review_before_pair_probes(self):
        with patch.dict(os.environ, PG30_T6_REVIEWED_SHA256=""), patch.object(
                ci, "formal_pair", return_value=True), patch.object(ci, "verify_pair") as verify:
            with self.assertRaisesRegex(ValueError, "independent T6"):
                formal._pair_gate(ctrl, {}, {}, self.doc, self.pg, self.cfg, Mock())
            verify.assert_not_called()

    def test_review_pin_is_independent_of_manifest_and_cli_digest(self):
        pin = self.cfg.rtc_release_manifest_sha256
        with patch.dict(os.environ, {}, clear=True):
            for bad in (None, "", "x"*64, "0"*64):
                if bad is not None:
                    os.environ["PG30_T6_REVIEWED_SHA256"] = bad
                with self.subTest(bad=bad), self.assertRaises(ValueError):
                    handoff.review_pin(ctrl, self.cfg, self.doc)
            os.environ["PG30_T6_REVIEWED_SHA256"] = pin
            self.assertEqual(handoff.review_pin(ctrl, self.cfg, self.doc), pin)
            with self.assertRaises(ValueError):
                handoff.review_pin(ctrl, self.cfg, self.doc | {"controller_sha": "0"*40})
            self.fixture.write_manifest(self.doc | {"controller_sha": "0"*40})
            with self.assertRaises(ValueError):
                handoff.review_pin(ctrl, self.cfg, self.doc)
            self.cfg.rtc_release_manifest_sha256 = pin
            with self.assertRaises(ValueError):
                handoff.review_pin(ctrl, self.cfg, self.doc)

    def test_private_formal_review_uses_exact_blue_slot(self):
        with tempfile.TemporaryDirectory() as tmp, patch.dict(
                os.environ, PG30_ROOT=tmp, GITHUB_REF=formal.FORMAL_REF, PG30_FORMAL_PAIR="411-v63",
                GITHUB_SHA=self.doc["controller_sha"]), patch.object(ci, "check_review_receipts"):
            slot = ci.root() / "wip-blue/build/slot"
            files = {"delivery-build/slot.json": json.dumps(self.doc["slot_descriptor"]).encode(),
                     "etc/source-head": (self.doc["backend_head"] + "\n").encode(),
                     "erts-17.1.4/bin/beam.smp": b"\x7fELF\x02\x01" + bytes(12) + b"\x3e\x00"}
            files.update({f"lib/app/ebin/{name}.beam": name.encode() for name in ctrl.CANDIDATE_BEAMS})
            rows = []
            for name, value in files.items():
                path = slot / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(value)
                rows.append(f"{ci.p.digest(path)}  ./{name}\n")
            manifest = slot / "BUILD_FILES.sha256"
            manifest.write_text("".join(rows))
            pins = self.doc["wip398"]
            pins["slot_manifests"]["blue"] = ci.p.digest(manifest)
            with patch.object(ci, "verify_pair", side_effect=ValueError("unverified pair")), self.assertRaises(ValueError):
                ci.prepare_formal_review(ctrl, Path(tmp))
            self.assertFalse((ci.root() / "formal-blue.private.tar.gz").exists())
            with patch.object(ci, "verify_pair", return_value={}), patch.object(ci, "binding", return_value=pins):
                archive, doc = ci.prepare_formal_review(ctrl, Path(tmp))
                self.assertEqual(doc["archive_sha256"], ci.p.digest(archive))
                self.assertEqual(set(doc["archive_beam_sha256"]), set(ctrl.CANDIDATE_BEAMS))
                self.assertEqual(archive.stat().st_mode & 0o777, 0o600)
                stamp = archive.stat().st_mtime_ns
                self.assertEqual(ci.prepare_formal_review(ctrl, Path(tmp)), (archive, doc))
                self.assertEqual(archive.stat().st_mtime_ns, stamp)
                self.assertNotIn("t6_reviewed_manifest_sha256", doc)
                duplicate = ci.root() / "second.tar.gz"
                self.assertEqual(ci._review_archive(slot, ci.p.digest(manifest), duplicate), doc["archive_sha256"])
                with self.assertRaises(ValueError):
                    ci.p.archive_evidence(archive, doc["archive_sha256"], ctrl.CANDIDATE_BEAMS, backend_head="0"*40)
                archive.write_bytes(b"unrelated")
                with self.assertRaises((ValueError, ci.tarfile.ReadError)):
                    ci.prepare_formal_review(ctrl, Path(tmp))
                self.assertEqual(archive.read_bytes(), b"unrelated")

    def test_profiles_have_separate_directories_and_same_tls_manifest(self):
        for argv, profile, suffix in ((self.short, short.PROFILE, short.RUN_SUFFIX),
                                      (self.long, formal.PROFILE, formal.FORM_SUFFIX)):
            actual, expected, tls = handoff.binding(ctrl, argv, self.doc)
            self.assertEqual(actual.profile, profile)
            self.assertEqual(expected["run_id"], self.cfg.pg_owner + suffix)
            self.assertEqual(expected["tls_transport"], tls.receipt_field())
            self.assertEqual(actual.confirm_long_outage, profile == formal.PROFILE)
            obs = handoff.observer_args("python", "observer", actual, "rtc-tokens")
            for flag in ("--loopback-tls-ca", "--loopback-tls-ca-sha256", "--rtc-release-manifest",
                         "--rtc-release-manifest-sha256", "--profile", "--pg-owner", "--run-id"):
                self.assertEqual(obs[obs.index(flag)+1], argv[argv.index(flag)+1])
            self.assertEqual(obs[obs.index("--out-dir")+1], str(self.root / ("rtc-" + Path(actual.run_dir).name)))
        rehearsal, cases = formal._stock_preflight(ctrl, *self.args, "sessions", "key")
        self.assertEqual(rehearsal, self.short)
        self.assertEqual(set(cases), set(formal.NEGATIVES))
        for name, argv in cases.items():
            actual, expected, _ = handoff.binding(ctrl, argv, self.doc)
            self.assertEqual(actual.fault, formal.NEGATIVES[name][0])
            self.assertEqual(actual.profile, "negative_control")
            self.assertFalse(actual.confirm_long_outage)
            self.assertEqual(expected["negative_case"], name)
            self.assertEqual(actual.rtc_production_sidecar, self.root / "negative.private" / ("rtc-" + name))
            observer = handoff.observer_args("python", "observer", actual, "rtc-tokens")
            self.assertEqual(observer[observer.index("--fault")+1], actual.fault)
            self.assertEqual(actual.projection_timeout_s, 4 if name == "wrong_checkpoint" else 30)
            forged = argv.copy()
            forged[forged.index("--fault")+1] = "other"
            with self.assertRaisesRegex(ValueError, "exact_pair_and_case"):
                handoff.binding(ctrl, forged, self.doc)

    def test_positive_windows_never_accept_faults(self):
        for args in (self.short, self.long):
            with self.assertRaisesRegex(ValueError, "positive_profile_forbids_fault"):
                handoff.binding(ctrl, args + ["--fault", "skip-sends"], self.doc)

    def test_negative_observation_cannot_be_relabelled_pass(self):
        args = handoff.negative_argv(ctrl, self.short, self.doc, self.root, self.cfg.pg_owner)["skip_sends"]
        actual, expected, _ = handoff.binding(ctrl, args, self.doc)
        actual.rtc_production_sidecar.mkdir(parents=True)
        receipt = actual.rtc_production_sidecar / "receipt.json"
        formal.prep.write_json(receipt, dict(expected, scope="rtc_signaling_only", verdict="PASS",
                               release_source_head=expected["source_head"],
                               release_manifest_sha256=expected["manifest_sha256"],
                               candidate_sha256=actual.candidate_sha256))
        with self.assertRaisesRegex(ValueError, "receipt does not match"):
            handoff.verify_receipt(ctrl, actual, expected, {})

    def test_pending_precedes_core_and_receipt_binds_nonce(self):
        actual, binding, _ = handoff.binding(ctrl, self.short, self.doc)
        out = actual.rtc_production_sidecar
        pending = self.fixture.pending(binding)
        proc = Mock()
        proc.poll.return_value = None
        proc.wait.return_value = 0

        def launch(*_args, **_kwargs):
            out.mkdir(mode=0o700)
            formal.prep.write_json(out / ctrl.RTC_PROD_PENDING, pending)
            return proc

        with patch.object(handoff.subprocess, "Popen", side_effect=launch):
            with handoff.observe(ctrl, self.short, self.doc, "python", "observer", "tokens", io.BytesIO()) as proof:
                self.assertFalse((out / ctrl.RTC_PROD_ARMED).exists())
                self.assertFalse(proof)
                run = Path(actual.run_dir)
                run.mkdir(mode=0o700)
                row = dict(event="pg_target_bound", rtc_binding=pending, live_pair_identity=binding["pair_identity"],
                           live_source_head=binding["source_head"])
                row.update(seq=2, ts_mono=pending["waiting_mono"]+.1)
                schedule = dict(event="schedule_started", seq=3, ts_mono=row["ts_mono"]+.2)
                (run / "ledger.jsonl").write_text(json.dumps(row)+"\n"+json.dumps(schedule)+"\n")
                armed = dict(run_id=actual.run_id, profile=actual.profile, ts_mono=row["ts_mono"]+.1,
                             call_id="t7rtc-"+"1"*32, bound_seq=2, rtc_binding=pending)
                formal.prep.write_json(out / ctrl.RTC_PROD_ARMED, armed)
                receipt = dict(binding, scope="rtc_signaling_only", verdict="PASS",
                               release_source_head=binding["source_head"], release_manifest_sha256=binding["manifest_sha256"],
                               candidate_sha256=actual.candidate_sha256)
                formal.prep.write_json(out / "receipt.json", receipt)
                proc.poll.return_value = 0
        self.assertEqual(proof["receipt_sha256"], formal.prep.digest(out / "receipt.json"))
        proc.terminate.assert_not_called()
        with self.assertRaisesRegex(ValueError, "another handoff"):
            handoff.verify_receipt(ctrl, actual, binding, dict(pending, nonce="2"*32))

        (out / ctrl.RTC_PROD_ARMED).write_text(json.dumps(dict(armed, bound_seq=8)))
        with self.assertRaisesRegex(ValueError, "rtc_armed_handoff_mismatch"):
            handoff.verify_receipt(ctrl, actual, binding, pending)

    def test_missing_or_wrong_tls_never_spawns(self):
        altered = self.short.copy()
        altered[altered.index("--loopback-tls-ca-sha256")+1] = "0"*64
        with patch.object(handoff.subprocess, "Popen") as launch, self.assertRaises(ctrl.TLSRefused):
            with handoff.observe(ctrl, altered, self.doc, "python", "observer", "tokens", io.BytesIO()):
                self.fail("unexpected launch")
        launch.assert_not_called()


class OwnedRecovery(unittest.TestCase):
    """Exercise cancellation and recovery with no process or database access."""

    def simulate(self, *, timeout=False, owner="fixture", running=False, sql_id="701"):
        import tempfile
        from types import SimpleNamespace
        pg = dict(container_id="a"*64, owner="fixture", system_identifier="701")
        cfg = SimpleNamespace(pg_container="fixture-pg", pg_host="127.0.0.1", pg_port=25825,
                              pg_db="fixture", pg_password_file="unused")
        stock = Mock()
        stock.PG.return_value.ready.return_value = True
        stock.PG.return_value.system_identity.return_value = sql_id
        stock.read_ledger.return_value = [
            dict(event="pg_target_bound", container_id=pg["container_id"], owner=owner, pg_system_id="701", seq=2),
            dict(event="pg_stop_command_started", container_id=pg["container_id"], container=cfg.pg_container, seq=9)]
        child = Mock()
        child.poll.return_value = 0
        child.wait.return_value = 0
        if timeout:
            child.wait.side_effect = [short.subprocess.TimeoutExpired("offline", 1), 130]
            child.poll.side_effect = [None, 130, 130]
        self.child = child
        self.command = Mock()
        states = [{"Running": True}, {"Running": running}, {"Running": True}]
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp) / "fresh"

            def launch(*_args, **_kwargs):
                (directory / "ledger.jsonl").touch()
                return child

            with (patch.object(short.subprocess, "Popen", side_effect=launch),
                  patch.object(short, "exact_state", side_effect=states),
                  patch.object(short.prep, "command", self.command)):
                return short.run_owned(stock, cfg, pg, {}, ["offline"], directory, io.BytesIO(), 1)

    def test_timeout_is_failure_even_after_recovery(self):
        with self.assertRaises(short.subprocess.TimeoutExpired):
            self.simulate(timeout=True)
        self.child.send_signal.assert_called_once_with(short.signal.SIGINT)
        self.assertEqual(self.command.call_args.args[0], ["docker", "start", "a"*64])

    def test_fallback_cannot_be_pass(self):
        with self.assertRaisesRegex(ValueError, "independently restore"):
            self.simulate()
        self.command.assert_called_once()

    def test_wrong_owner_never_restarts(self):
        with self.assertRaisesRegex(ValueError, "cannot attribute"):
            self.simulate(owner="different")
        self.command.assert_not_called()

    def test_running_but_replaced_database_is_rejected(self):
        with self.assertRaisesRegex(ValueError, "identity changed"):
            self.simulate(running=True, sql_id="702")
        self.command.assert_not_called()
        self.assertEqual(self.simulate(running=True), 0)
        self.command.assert_not_called()
