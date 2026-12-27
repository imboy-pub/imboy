#!/usr/bin/env python3
"""Offline receipt and signaling contract checks. No network or PG side effects."""
import asyncio
import base64
import copy
import hashlib
import json
from pathlib import Path
import sys
import tempfile
import time
from types import SimpleNamespace
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "acceptance/delivery/pg30v52"))
import pg30v52_rtc_sidecar as rtc
import pg30v52_controller as ctrl
from pg30v52_admission import CANDIDATE_BEAMS


# Public offline PEM type models only. The ephemeral generating keys were
# discarded; these are not, and must never become, real fixture credentials.
CA_PEM = b"""-----BEGIN CERTIFICATE-----
MIIDIzCCAgugAwIBAgIUZ5NwBmY5M5FtmtXBranVhP8MrHcwDQYJKoZIhvcNAQEL
BQAwKDEmMCQGA1UEAwwdSU1Cb3kgUEczMCBwZzMwdjUyLXJ0Y293bmVyMDEwHhcN
MjYxMjE3MTA0MjA4WhcNMjYxMjE4MTA0MjA4WjAoMSYwJAYDVQQDDB1JTUJveSBQ
RzMwIHBnMzB2NTItcnRjb3duZXIwMTCCASIwDQYJKoZIhvcNAQEBBQADggEPADCC
AQoCggEBAKAUbPEVGARAe+gE2vemIrOSeGvPKYMCiCJSpz8uJ8qE8DPh4qoHuZSV
QF+sSNCsA3N4cnTQxGnORu+LroDznoV29EAU9/8GYJP4Jyy1TW+v0CIzrR3GL6wm
0ostF9+y1QOwZAgj7BcaicI5m7X1Lzq3qvB2Sc+g2Xm4RTxB1KBPioqS3LeLZKfK
G4qTYZbWbTEKwkCi5+JLouBTfgM0UjRz5/kUq7tuTQpR9a336SOVUva/v+oitWET
ZXtow/LusNAUTDxlVsCQB9VVw2ba3ROkfJ87jaz/KmdzWOqxUaZ5r/3bEXlahsPG
do2axQSAGuPu4Pq2J8oG1369rz4jVdUCAwEAAaNFMEMwHQYDVR0OBBYEFGeQNTUq
bpmCaH9zMP1ulv8aC8NtMBIGA1UdEwEB/wQIMAYBAf8CAQAwDgYDVR0PAQH/BAQD
AgEGMA0GCSqGSIb3DQEBCwUAA4IBAQBS+C+E1hIKBvKbtO1eHXxTx4nW2cTO1You
M/N5JZYU22RzrsithhFJ1X/pV94oz89gU65dT1CArXL6Ko1quc94D+8BpYQZkzM2
n5RtBUNt6FgeWfzgl10+UK+xCxFngmnMJPiHJtuoeJIWOOxjTM3VX7N60mShh+dz
2vgauwUg3by9Otf+qIwUq460xYolhgqkwGqF+wBU0tG+F/todBM85SmSNId0kehh
Wm4ZZ1uZDWApzp1RLpH3YsQ4HIZhugIAGiEHym4abfErgQS4ftiMeDrD00msGEnx
gSB3NXjoAvfRccw/IEW+5yEYnck6aJLDoShPGD/yXKjhcNgHEfll
-----END CERTIFICATE-----
"""


def token(uid, did, exp):
    payload = json.dumps(dict(uid=uid, did=did, exp=exp)).encode()
    return "offline." + base64.urlsafe_b64encode(payload).decode() + ".not-signed"


class Fixture(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        root = Path(temp.name)
        self.cfg = SimpleNamespace(
            run_id="offline-qa", node="pg30qa@127.0.0.1", port=26822,
            profile="short_rehearsal", run_dir=root / "core", out_dir=root / "observer",
            ws_url="ws://127.0.0.1:26822/api/v1/ws", candidate_sha256="a" * 64,
            pg_container_id="b" * 64, tokens_file=root / "sessions", sign_key_file=root / "key",
        )
        self.tokens = {role: dict(uid=uid, did=did, token=token(uid, did, time.time() + 4000))
                       for role, (uid, did) in rtc.ROLES.items()}
        self.cfg.tokens_file.write_text(json.dumps(self.tokens))
        self.cfg.sign_key_file.write_text("offline-fixture-never-use-for-live" * 2)
        for path in (self.cfg.sign_key_file, self.cfg.tokens_file):
            path.chmod(0o600)

    def prod_manifest(self):
        cfg = self.cfg
        self.head = "49d58edec92f4371a3d58b1513f9a83410d12a5a"
        cfg.node = f"prod_{self.head[:9]}@127.0.0.1"
        cfg.pg_owner = "pg30v52-rtcowner01"
        cfg.rtc_release_manifest = cfg.run_dir.parent / "package.json"
        cfg.loopback_tls_ca = cfg.run_dir.parent / "model-public-ca.pem"
        cfg.loopback_tls_ca.write_bytes(CA_PEM)
        cfg.loopback_tls_ca.chmod(0o600)
        cfg.loopback_tls_ca_sha256 = hashlib.sha256(CA_PEM).hexdigest()
        cfg.ws_url = f"wss://127.0.0.1:{cfg.port}/api/v1/ws"
        doc = {"backend_head": self.head, "profile": "pro", "archive_sha256": cfg.candidate_sha256,
               "archive_beam_sha256": {m: hashlib.sha256(m.encode()).hexdigest() for m in CANDIDATE_BEAMS}}
        self.write_manifest(doc)
        return doc

    def write_manifest(self, doc):
        raw = json.dumps(doc).encode()
        self.cfg.rtc_release_manifest.write_bytes(raw)
        self.cfg.rtc_release_manifest_sha256 = hashlib.sha256(raw).hexdigest()

    def pending(self, binding):
        return {"binding": binding, "nonce": "1" * 32, "waiting_mono": time.monotonic() - 1}

    def test_prod_manifest_is_exact_reviewed_t6_and_not_a_credential_gate_bypass(self):
        cfg = self.cfg
        doc = self.prod_manifest()
        with patch.object(rtc, "private_fixture") as fixture:
            binding = rtc.validate_target(cfg)
            self.assertEqual(binding["source_head"], self.head)
            self.assertEqual(binding["node"], cfg.node)
            self.assertEqual(binding["http_base"], "https://127.0.0.1:26822")
            self.assertEqual(binding["ws_url"], "wss://127.0.0.1:26822/api/v1/ws")
            self.assertEqual(binding["candidate"]["beam_sha256"], doc["archive_beam_sha256"])
            self.assertEqual(binding["tls_transport"]["ca_sha256"], cfg.loopback_tls_ca_sha256)
            with self.assertRaisesRegex(rtc.Invalid, "rtc_core_binding_required"):
                rtc.validate(cfg)
            fixture.assert_not_called()

        for key, value in (
            ("node", "prod_abcdef123@127.0.0.1"),
            ("node", "prod_49d58edec@127.0.0.2"),
            ("node", "prod_49d58edec@localhost"),
            ("node", "pg30qa@127.0.0.1"),  # cannot silently enter old flow with production options
            ("rtc_release_manifest_sha256", "c" * 64),
            ("rtc_release_manifest", None),
            ("pg_owner", None),
            ("pg_owner", "some-prod"),
            ("candidate_sha256", "d" * 64),
            ("port", 9800),
        ):
            with self.subTest(key=key, value=value), self.assertRaises(rtc.Invalid):
                rtc.validate_target(SimpleNamespace(**{**vars(cfg), key: value}))

    def paired_manifest(self):
        doc = self.prod_manifest()
        blue = dict(sha256="1"*64, bases=dict(imboy="2"*40, journal="3"*40), backend_tree="4"*40)
        green = dict(sha256="5"*64, bases=dict(imboy="6"*40, journal="3"*40), backend_tree="7"*40)
        pair = dict(sources=dict(blue=blue, green=green), slot_manifests=dict(blue="a"*64, green="b"*64),
                    journal_base="3"*40, journal_tree="0"*40,
                    product_contract=dict(manifest_sha256="7"*64, contract_hash="sha256:"+"8"*64),
                    journal_files_sha256="8"*64, migration_files_sha256="9"*64,
                    migration_pair=dict(up="c"*64, down="d"*64), pair_sha256="e"*64, controller_tree="f"*40)
        slot = dict(slot="blue", base_sha=self.head, base_tree="a"*40, source_sha256=blue["sha256"],
                    build_manifest="b"*64)
        doc.update(backend_head=blue["bases"]["imboy"], backend_tree=blue["backend_tree"],
                   migration_head_expected=398, journal_head="3"*40, controller_sha="c"*40,
                   journal_machine_version=63, slot_descriptor=slot, wip398=pair)
        self.write_manifest(doc)
        return doc

    def test_pair_requires_distinct_naming_and_source_proofs(self):
        doc = self.paired_manifest()
        binding = rtc.validate_target(self.cfg)
        self.assertEqual(binding["source_head"], doc["backend_head"])
        self.assertEqual(binding["pair_identity"]["node_head"], self.head)
        self.assertEqual(binding["pair_identity"]["manifest"], "a"*64)
        for path, value in ((("journal_machine_version",), 62), (("migration_head_expected",), 397),
                            (("slot_descriptor", "slot"), "green"), (("backend_tree",), "9"*40),
                            (("wip398", "sources", "green", "bases", "journal"), "9"*40),
                            (("wip398", "slot_manifests", "green"), "a"*64),
                            (("wip398", "journal_tree"), "0"*39),
                            (("wip398", "product_contract", "contract_hash"), "8"*64),
                            (("slot_descriptor", "source_sha256"), "5"*64)):
            changed = copy.deepcopy(doc)
            parent = changed
            for key in path[:-1]:
                parent = parent[key]
            parent[path[-1]] = value
            self.write_manifest(changed)
            with self.subTest(path=path), self.assertRaises(rtc.Invalid):
                rtc.validate_target(self.cfg)

    def test_pair_probe_checks_all_release_files(self):
        self.paired_manifest()
        identity = rtc.validate_target(self.cfg)["pair_identity"]
        self.cfg.cookie_file = self.cfg.run_dir.parent / "cookie"
        self.cfg.cookie_file.write_text("offline")
        self.cfg.epmd_port = 27525
        parts = [identity[k] for k in ("marker", "source", "descriptor", "manifest")]
        with patch.object(ctrl, "run_probe") as probe:
            probe.return_value = ["RELEASE_PAIR\t" + "\t".join(parts)]
            ctrl.probe_candidate_pair(self.cfg, identity)
            for i in range(4):
                bad = parts.copy()
                bad[i] = "0"*64
                probe.return_value = ["RELEASE_PAIR\t" + "\t".join(bad)]
                with self.assertRaises(RuntimeError):
                    ctrl.probe_candidate_pair(self.cfg, identity)

    def test_manifest_rejects_bad_source_archive_beams_and_duplicate_keys(self):
        doc = self.prod_manifest()
        broken_beams = dict(doc["archive_beam_sha256"])
        del broken_beams[CANDIDATE_BEAMS[-1]]
        for patch in (
            {"backend_head": self.head[:9]}, {"backend_head": self.head.upper()}, {"profile": "dev"},
            {"archive_sha256": "f" * 64}, {"archive_beam_sha256": broken_beams},
            {"archive_beam_sha256": {**doc["archive_beam_sha256"], "unexpected": "f" * 64}},
        ):
            with self.subTest(patch=patch), self.assertRaisesRegex(rtc.Invalid, "rtc_release_binding_invalid"):
                self.write_manifest({**doc, **patch})
                rtc.validate_target(self.cfg)
        cfg = self.cfg
        raw = cfg.rtc_release_manifest.read_bytes().replace(b"{", b'{"backend_head":"duplicate",', 1)
        cfg.rtc_release_manifest.write_bytes(raw)
        cfg.rtc_release_manifest_sha256 = hashlib.sha256(raw).hexdigest()
        with self.assertRaisesRegex(rtc.Invalid, "rtc_release_binding_invalid"):
            rtc.validate_target(cfg)

    def test_core_release_probe_rejects_a_different_full_sha_under_same_prefix(self):
        self.prod_manifest()
        cfg = self.cfg
        cfg.cookie_file = cfg.sign_key_file  # entirely synthetic temporary input
        cfg.epmd_port = 27571
        other = self.head[:9] + "0" * 31
        with patch.object(ctrl, "run_probe", return_value=[f"RELEASE_SOURCE_HEAD\t{other}"]) as probe:
            with self.assertRaisesRegex(RuntimeError, "full Git SHA differs"):
                ctrl.probe_candidate_source_head(cfg, self.head)
            self.assertEqual(probe.call_args.args[0][0], cfg.node)
            self.assertEqual(probe.call_args.args[0][2], "release_source_head")
        with patch.object(ctrl, "run_probe", return_value=[f"RELEASE_SOURCE_HEAD\t{self.head}"]):
            self.assertIsNone(ctrl.probe_candidate_source_head(cfg, self.head))

    def test_rtc_pair_requires_live_proof_in_target_ledger(self):
        self.paired_manifest()
        binding = rtc.validate_target(self.cfg)
        self.ledger()
        pending = self.pending(binding)
        pending["waiting_mono"] = self.t0 - 32
        self.rows[1].update(owner=binding["pg_owner"], candidate=binding["candidate"],
                            live_source_head=binding["source_head"], rtc_binding=pending)
        for proof in (None, dict(binding["pair_identity"], marker="0"*64)):
            core = rtc.Core(self.cfg, self.t0 - 32, pending)
            core.accept(self.rows[0])
            with self.assertRaisesRegex(rtc.Invalid, "rtc_core_binding_mismatch"):
                core.accept(dict(self.rows[1], live_pair_identity=proof))
        core = rtc.Core(self.cfg, self.t0 - 32, pending)
        core.accept(self.rows[0])
        core.accept(dict(self.rows[1], live_pair_identity=binding["pair_identity"]))

    def test_rtc_core_binding_checks_owner_source_beams_and_does_not_schedule_early(self):
        self.prod_manifest()
        binding = rtc.validate_target(self.cfg)
        self.ledger()
        pending = self.pending(binding)
        pending["waiting_mono"] = self.t0 - 32
        self.rows[1].update(owner=binding["pg_owner"], candidate=binding["candidate"],
                            live_source_head=self.head, rtc_binding=pending)
        for failure in (
            {"rtc_binding": None},
            {"rtc_binding": {**pending, "nonce": "2" * 32}},
            {"rtc_binding": {**pending, "binding": {**binding, "ws_url": binding["ws_url"] + "?other"}}},
            {"rtc_binding": {**pending, "binding": {
                **{k: v for k, v in binding.items() if k != "tls_transport"},
                "http_base": "http://127.0.0.1:26822", "ws_url": "ws://127.0.0.1:26822/api/v1/ws",
            }}},
            {"owner": "pg30v52-otherowner"},
            {"live_source_head": self.head[:9] + "f" * 31},
            {"pg_system_id": "bad"},
            {"candidate": {**binding["candidate"], "beam_sha256": {"other": "a" * 64}}},
        ):
            with self.subTest(failure=failure), self.assertRaisesRegex(rtc.Invalid, "rtc_core_binding_mismatch"):
                core = rtc.Core(self.cfg, self.t0 - 32, pending)
                core.accept(self.rows[0])
                core.accept({**self.rows[1], **failure})
        core = rtc.Core(self.cfg, self.t0 - 32, pending)
        core.accept(self.rows[0])
        core.accept(self.rows[1])
        with self.assertRaisesRegex(rtc.Invalid, "rtc_core_scheduled_before_arming"):
            core.accept(self.rows[2])

    def test_valid_private_prod_core_evidence_finishes_with_same_release(self):
        self.prod_manifest()
        binding = rtc.validate_target(self.cfg)
        self.ledger()
        cfg = self.cfg
        pending = self.pending(binding)
        pending["waiting_mono"] = self.t0 - 32
        self.rows[1].update(owner=binding["pg_owner"], candidate=binding["candidate"],
                            live_source_head=self.head, rtc_binding=pending)
        self.rows[-2]["tls_transport"] = binding["tls_transport"]
        self.core = rtc.Core(cfg, self.t0 - 32, pending)
        self.core.ready_to_schedule = True
        self.write_rows()
        self.core.path.chmod(0o600)
        path = cfg.run_dir / "meta.json"
        path.write_text(json.dumps({**rtc.load_json(path), "candidate": binding["candidate"],
                                    "http_base": binding["http_base"],
                                    "tls_transport": binding["tls_transport"]}))
        path = cfg.run_dir / "receipt.json"
        path.write_text(json.dumps({**rtc.load_json(path), "candidate": binding["candidate"],
                                    "tls_transport": binding["tls_transport"]}))
        cfg.run_dir.chmod(0o755)
        with self.assertRaisesRegex(rtc.Invalid, "rtc_core_directory_not_private"):
            self.core.finish(self.spans)
        cfg.run_dir.chmod(0o700)
        self.core.path.chmod(0o644)
        with self.assertRaisesRegex(rtc.Invalid, "rtc_core_ledger_not_private"):
            self.core.finish(self.spans)
        self.core.path.chmod(0o600)
        self.assertEqual(self.core.finish(self.spans)["pg_ready_mono"], self.t0 + 96)
        path = cfg.run_dir / "meta.json"
        path.write_text(json.dumps({**rtc.load_json(path), "http_base": "http://127.0.0.1:26823"}))
        with self.assertRaisesRegex(rtc.Invalid, "rtc_core_meta_binding_mismatch"):
            self.core.finish(self.spans)

    def test_core_does_not_create_ws_or_schedule_without_matching_prod_armed_marker(self):
        self.prod_manifest()
        cfg = self.cfg
        binding = rtc.validate_target(cfg)
        pending = self.pending(binding)
        cfg.out_dir.mkdir(mode=0o700)
        rtc.write_marker(cfg.out_dir, ctrl.RTC_PROD_PENDING, pending)
        cfg.rtc_production_sidecar = cfg.out_dir
        cfg.http_base, cfg.ws_url = binding["http_base"], binding["ws_url"]
        cfg.fault = None
        cfg.pg_host, cfg.pg_port, cfg.pg_user, cfg.pg_db = "127.0.0.1", 25872, "fixture", "fixture"
        cfg.pg_password_file, cfg.pg_container = cfg.run_dir.parent / "unused", cfg.pg_owner + "-pg18"
        cfg.candidate_tar = cfg.run_dir.parent / "unused.tar.gz"
        plan = ctrl.build_plan(rtc.load_json(rtc.DEFAULT_MATRIX), cfg.profile, cfg.run_id,
                               "900500000001", str(cfg.run_dir))
        with (patch.object(ctrl, "wait_http_readyz", return_value=True),
              patch.object(ctrl, "find_pg_target", return_value=({"Id": cfg.pg_container_id}, "101")),
              patch.object(ctrl, "probe_candidate_db"),
              patch.object(ctrl, "probe_candidate_source_head") as source,
              patch.object(ctrl, "bind_runtime_candidate", return_value=binding["candidate"]),
              patch.object(ctrl, "rtc_wait_armed", side_effect=ValueError("simulated absent arm")),
              patch.object(ctrl, "WSClient", side_effect=AssertionError("unexpected WS")) as ws):
            self.assertEqual(asyncio.run(ctrl.run_controller(cfg, plan)), 2)
            source.assert_called_once_with(cfg, self.head)
            ws.assert_not_called()
        rows = ctrl.read_ledger(cfg.run_dir / "ledger.jsonl")
        self.assertEqual([r["event"] for r in rows],
                         ["run_start", "pg_target_bound", "violation", "run_finished"])
        self.assertEqual(rows[-1]["verdict"], "FAIL")
        self.assertEqual(rows[1]["rtc_binding"], pending)

    def test_core_armed_ticket_does_not_accept_wrong_run_nonce_sequence_or_old_time(self):
        self.prod_manifest()
        binding = rtc.validate_target(self.cfg)
        pending = self.pending(binding)
        now = time.monotonic()
        stamp = now - .5
        good = {"run_id": binding["run_id"], "profile": binding["profile"], "ts_mono": stamp,
                "call_id": "t7rtc-" + "c" * 32, "rtc_binding": pending, "bound_seq": 2}
        self.assertIsNone(ctrl.rtc_check_armed(good, pending, 2, stamp, now))
        for bad in (
            {"run_id": "another"}, {"profile": "long_default"}, {"bound_seq": 1},
            {"rtc_binding": {**pending, "nonce": "2" * 32}},
            {"ts_mono": stamp - .1}, {"ts_mono": now + .01}, {"call_id": "mismatch"},
        ):
            with self.subTest(bad=bad), self.assertRaisesRegex(ValueError, "rtc_armed_handoff_mismatch"):
                ctrl.rtc_check_armed({**good, **bad}, pending, 2, stamp, now)
        with self.assertRaisesRegex(ValueError, "rtc_armed_handoff_mismatch"):
            ctrl.rtc_check_armed(good, pending, 2, stamp, now + ctrl.RTC_PROD_WAIT_S)

    def test_both_prod_waiters_accept_one_fresh_local_file_rendezvous(self):
        self.prod_manifest()
        cfg = self.cfg
        binding = rtc.validate_target(cfg)
        cfg.out_dir.mkdir(mode=0o700)
        log = SimpleNamespace(emit=lambda event, **kwargs: None)

        async def exercise():
            observer = asyncio.create_task(rtc.await_production_core(cfg, binding, log))
            while not (cfg.out_dir / ctrl.RTC_PROD_PENDING).exists():
                await asyncio.sleep(0)
            pending = ctrl.rtc_read_pending(cfg.out_dir, cfg.run_dir, binding)
            cfg.run_dir.mkdir(mode=0o700)
            ledger = ctrl.Ledger(cfg.run_dir)
            ledger.path.chmod(0o600)
            try:
                ledger.emit("run_start", run_id=cfg.run_id, profile=cfg.profile,
                            matrix_id=rtc.load_json(rtc.DEFAULT_MATRIX)["matrix_id"],
                            outage_seconds=rtc.WINDOW[cfg.profile], fault=None)
                row = ledger.emit(
                    "pg_target_bound", container_id=cfg.pg_container_id, pg_system_id="101",
                    owner=cfg.pg_owner, candidate=binding["candidate"], signed_client_requests=True,
                    rtc_binding=pending, live_source_head=self.head)
                controller = asyncio.create_task(ctrl.rtc_wait_armed(
                    cfg.out_dir, pending, row["seq"], row["ts_mono"]))
                sidecar = await observer
                self.assertFalse(controller.done())
                rtc.write_marker(cfg.out_dir, ctrl.RTC_PROD_ARMED, {
                    "run_id": cfg.run_id, "profile": cfg.profile, "call_id": "t7rtc-" + "c" * 32,
                    "ts_mono": time.monotonic(), "rtc_binding": pending, "bound_seq": row["seq"],
                })
                await controller
                self.assertEqual(sidecar.marks["pg_target_bound"]["rtc_binding"], pending)
            finally:
                ledger.close()

        asyncio.run(asyncio.wait_for(exercise(), 3))

    def test_prod_rtc_does_not_read_credentials_or_open_sockets_if_core_binding_fails(self):
        self.prod_manifest()
        with (patch.object(rtc, "await_production_core", side_effect=rtc.Invalid("rtc_core_binding_timeout")),
              patch.object(rtc, "private_fixture") as fixture,
              patch.object(rtc, "wait_http_readyz") as http,
              patch.object(rtc, "Peer") as peer,
              patch("builtins.print")):
            self.assertEqual(asyncio.run(rtc.run(self.cfg)), 1)
            fixture.assert_not_called()
            http.assert_not_called()
            peer.assert_not_called()
        result = rtc.load_json(self.cfg.out_dir / "receipt.json")
        self.assertEqual((result["verdict"], result["reason"]), ("FAIL", "rtc_core_binding_timeout"))
        self.assertEqual((result["media"], result["devices"]), ("NOT_RUN", "NOT_RUN"))
        self.assertFalse((self.cfg.out_dir / ctrl.RTC_PROD_ARMED).exists())

    def test_private_pair_only(self):
        self.assertEqual(rtc.validate(self.cfg)[1], self.tokens)
        self.cfg.tokens_file.chmod(0o644)
        with self.assertRaisesRegex(rtc.Invalid, "private_fixture"):
            rtc.validate(self.cfg)
        self.cfg.tokens_file.chmod(0o600)
        outside = self.cfg.tokens_file.with_suffix(".link")
        outside.symlink_to(self.cfg.tokens_file)
        self.cfg.tokens_file = outside
        with self.assertRaisesRegex(rtc.Invalid, "private_fixture"):
            rtc.validate(self.cfg)

    def test_wrong_roles_did_expiry(self):
        for patch, reason in [({"uid": 900101}, "wrong_peer"),
                              ({"token": self.tokens["rtc_b"]["token"]}, "wrong_peer"),
                              ({"token": token(900201, "88111", time.time() + 5)}, "expires_early")]:
            obj = copy.deepcopy(self.tokens)
            obj["rtc_a"].update(patch)
            self.cfg.tokens_file.write_text(json.dumps(obj))
            with self.assertRaisesRegex(rtc.Invalid, reason):
                rtc.validate(self.cfg)
        self.cfg.tokens_file.write_text(json.dumps(dict(self.tokens, alice={})))
        with self.assertRaisesRegex(rtc.Invalid, "wrong_roles"):
            rtc.validate(self.cfg)

    def test_wrong_targets_and_existing_evidence(self):
        for key, wrong in (("port", 9801), ("node", "pg30@elsewhere"), ("node", "prod@127.0.0.1"),
                           ("pg_container_id", "abc"), ("candidate_sha256", "x" * 64),
                           ("out_dir", self.cfg.run_dir)):
            cfg = copy.copy(self.cfg)
            setattr(cfg, key, wrong)
            with self.assertRaises(rtc.Invalid):
                rtc.validate(cfg)
        self.cfg.run_dir.mkdir()
        (self.cfg.run_dir / "ledger.jsonl").touch()
        with self.assertRaisesRegex(rtc.Invalid, "core_run_not_fresh"):
            rtc.validate(self.cfg)

    def ledger(self, profile="short_rehearsal"):
        cfg = self.cfg
        cfg.profile = profile
        cfg.run_dir.mkdir()
        n = rtc.WINDOW[profile]
        self.t0 = t = int(time.monotonic()) - n - 100
        self.core = rtc.Core(cfg, t - 32)
        self.rows = []
        self.spans = {"baseline": (t - 34, t - 33), "offer_refused": (t + 4, t + 7),
                      "recovery": (t + n + 4, t + n + 5)}
        for name, (lo, hi) in rtc.outage_phases(profile).items():
            self.spans[name] = (t + lo + 1, t + lo + 2)

        def emit(event, offset, **fields):
            self.rows.append(dict(event=event, ts_mono=t + offset, seq=len(self.rows) + 1, **fields))

        candidate = {"tar_sha256": cfg.candidate_sha256,
                     "beam_sha256": {key: "a" * 64 for key in CANDIDATE_BEAMS}}
        cid = cfg.pg_container_id
        frozen = dict(container_id=cid, started_at="start", finished_at="finish", restart_count=0)
        identity = dict(run_id=cfg.run_id, profile=profile, planned_digest="d" * 64, fault=None)
        emit("run_start", -30, matrix_id=rtc.load_json(rtc.DEFAULT_MATRIX)["matrix_id"],
             outage_seconds=n, **identity)
        emit("pg_target_bound", -29, container_id=cid, pg_system_id="101", candidate=candidate,
             signed_client_requests=True)
        emit("schedule_started", -15, run_id=cfg.run_id)
        emit("pg_stop_command_started", -2, container_id=cid)
        emit("pg_stopped_before_sampling", -1, **frozen)
        emit("pg_down_detected", 0, pg_status="NO_RESPONSE")
        for offset in range(0, n + 1, 5):
            emit("pg_sample", offset, pg_status="NO_RESPONSE")
        emit("pg_stopped_after_sampling", n + .1, **frozen)
        emit("pg_restart_command_started", n + .2, container_id=cid)
        emit("pg_ready", n + 2, observed_mono=t + n + 1, pg_system_id="101")
        emit("node_readyz", n + 3, ok=True)
        emit("run_finished", n + 10, verdict="PASS", violations=[])
        (cfg.run_dir / "meta.json").write_text(json.dumps(dict(
            node=cfg.node, pg_container_id=cid, ws_url=cfg.ws_url, run_id=cfg.run_id)))
        (cfg.run_dir / "receipt.json").write_text(json.dumps(dict(
            verdict="PASS", violations=[], candidate=candidate, **identity)))

    def write_rows(self):
        self.core.path.write_text("".join(json.dumps(r) + "\n" for r in self.rows))

    def negative_fixture(self, name):
        self.paired_manifest()
        cfg = self.cfg
        cfg.profile = "negative_control"
        cfg.fault = ctrl.RTC_NEGATIVES[name]
        cfg.run_id = f"neg-{name}-{cfg.pg_owner}"
        binding = rtc.validate_target(cfg)
        self.ledger(cfg.profile)
        cfg.run_dir.chmod(0o700)
        pending = self.pending(binding)
        pending["waiting_mono"] = self.t0 - 32
        self.core = rtc.Core(cfg, self.t0 - 32, pending)
        self.core.ready_to_schedule = True
        self.rows[0]["fault"] = cfg.fault
        self.rows[1].update(owner=cfg.pg_owner, candidate=binding["candidate"],
                            live_source_head=binding["source_head"], rtc_binding=pending,
                            live_pair_identity=binding["pair_identity"])
        self.rows[-2]["tls_transport"] = binding["tls_transport"]
        if name == "omit_sender":
            self.rows = self.rows[:2] + [dict(self.rows[-1], seq=3)]
        self.rows[-1].update(verdict="FAIL", violations=[{"code": "fixture_violation"}])
        for filename in ("meta.json", "receipt.json"):
            path = cfg.run_dir / filename
            data = json.loads(path.read_text())
            data.update(http_base=binding["http_base"], candidate=binding["candidate"],
                        tls_transport=binding["tls_transport"], fault=cfg.fault, verdict="FAIL",
                        violations=self.rows[-1]["violations"], outage={})
            path.write_text(json.dumps(data))
        self.write_rows()
        self.core.path.chmod(0o600)

    def test_negative_observer_early_refusal_has_no_schedule(self):
        self.negative_fixture("omit_sender")
        self.assertEqual(self.core.finish({})["fault"], "omit-sender:alice")
        self.assertNotIn("pg_stop_command_started", self.core.marks)

    def test_negative_observer_requires_bound_unavailability(self):
        self.negative_fixture("skip_sends")
        self.assertEqual(self.core.finish({})["fault"], "skip-sends")

    def test_negative_observer_rejects_unrelated_success(self):
        self.negative_fixture("drop_family")
        self.rows[-1].update(verdict="PASS", violations=[])
        self.write_rows()
        with self.assertRaisesRegex(rtc.Invalid, "negative_core_did_not_fail"):
            self.core.finish({})

    def test_negative_observer_rejects_drift_before_arming(self):
        self.negative_fixture("wrong_checkpoint")
        self.rows[0]["fault"] = "skip-sends"
        self.write_rows()
        with self.assertRaisesRegex(rtc.Invalid, "wrong_run"):
            self.core.poll()

    def test_short_complete_with_split_last_line(self):
        self.ledger()
        self.write_rows()
        path = self.core.path
        original = path.read_bytes()
        path.write_bytes(original[:-3])
        self.core.poll()
        self.assertNotIn("run_finished", self.core.marks)
        with path.open("ab") as fh:
            fh.write(original[-3:])
        self.assertEqual(self.core.finish(self.spans)["pg_ready_mono"], self.t0 + 96)

    def test_long_complete_requires_boundary(self):
        self.ledger("long_default")
        self.write_rows()
        self.assertEqual(self.core.finish(self.spans)["pg_down_mono"], self.t0)
        del self.spans["outage_1800_boundary"]
        with self.assertRaisesRegex(rtc.Invalid, "missing_rtc_phase"):
            self.core.finish(self.spans)

    def test_top_level_pass_does_not_override_missing_samples_or_pg_drift(self):
        self.ledger()
        self.rows[9]["ts_mono"] -= 2
        self.write_rows()
        with self.assertRaisesRegex(rtc.Invalid, "outage_sampling_gap"):
            self.core.finish(self.spans)
        self.core = rtc.Core(self.cfg, self.t0 - 32)
        self.rows[9]["ts_mono"] += 2
        self.rows[-3]["pg_system_id"] = "999"
        self.write_rows()
        with self.assertRaisesRegex(rtc.Invalid, "outage_wrong_database"):
            self.core.finish(self.spans)

    def test_no_replay_no_mismatched_binding(self):
        self.ledger()
        for pos, key, value in [(0, "ts_mono", self.t0 - 999), (0, "run_id", "another"),
                                (0, "fault", "injected"), (1, "signed_client_requests", False),
                                (1, "candidate", {}), (1, "container_id", "f" * 64),
                                (2, "seq", 4), (2, "event", "pg_down_detected"),
                                (6, "pg_status", "READY"), (-2, "ok", False), (-1, "verdict", "FAIL")]:
            with self.subTest(key=key):
                rows = copy.deepcopy(self.rows)
                rows[pos][key] = value
                core = rtc.Core(self.cfg, self.t0 - 32)
                with self.assertRaises(rtc.Invalid):
                    for row in rows:
                        core.accept(row)

    def test_one_missing_beam_cannot_be_hidden_by_matching_receipt(self):
        self.ledger()
        del self.rows[1]["candidate"]["beam_sha256"][CANDIDATE_BEAMS[-1]]
        self.write_rows()
        path = self.cfg.run_dir / "receipt.json"
        receipt = rtc.load_json(path)
        receipt["candidate"] = self.rows[1]["candidate"]
        path.write_text(json.dumps(receipt))
        with self.assertRaisesRegex(rtc.Invalid, "outage_candidate_unbound"):
            self.core.finish(self.spans)

    def test_late_mutation_and_cross_endpoint_fail(self):
        self.ledger()
        self.write_rows()
        self.core.poll()
        self.cfg.ws_url += "?other"
        with self.assertRaisesRegex(rtc.Invalid, "endpoint_mismatch"):
            self.core.finish(self.spans)
        self.rows[0]["run_id"] = "another-qa"
        self.write_rows()
        with self.assertRaisesRegex(rtc.Invalid, "ledger_changed"):
            self.core.finish(self.spans)

    def test_signal_timing_is_bounded(self):
        self.ledger()
        self.write_rows()
        for phase, low, high in (("baseline", 0, 1), ("outage_start", -1, 1),
                                 ("offer_refused", 34, 80), ("outage_1800_boundary", 88, 96),
                                 ("recovery", 95, 96)):
            spans = {**self.spans, phase: (self.t0 + low, self.t0 + high)}
            with self.assertRaises(rtc.Invalid):
                self.core.finish(spans)

    def test_observer_arms_before_ledger_and_follows_each_phase(self):
        # Virtual time drives only the in-process protocol and file observer.
        # This is a control-flow test, not a WS or outage acceptance run.
        self.ledger()
        cfg, original = self.cfg, self.cfg.run_dir
        cfg.run_dir = original.with_name("fresh")
        cfg.out_dir.mkdir()
        clock = [self.t0 - 34]
        sent = []
        baseline_pongs = set()
        ledger_events = []
        pending = iter(self.rows)
        next_row = next(pending)

        async def step(delay):
            nonlocal next_row
            clock[0] += delay
            if next_row is not None and clock[0] >= next_row["ts_mono"]:
                if not cfg.run_dir.exists():
                    self.assertTrue((cfg.out_dir / "armed.json").exists())
                    original.rename(cfg.run_dir)
                with (cfg.run_dir / "ledger.jsonl").open("a") as ledger:
                    while next_row is not None and clock[0] >= next_row["ts_mono"]:
                        ledger.write(json.dumps(next_row) + "\n")
                        next_row = next(pending, None)

        class Peer:
            def __init__(self, uid):
                self.uid = uid
                self.frames = []
                self.closed = False

            def mark(self):
                return len(self.frames)

            async def send(inner, f):
                if f == "ping":
                    inner.frames.append({"raw": "pong"})
                    return
                if not sent:
                    self.assertEqual(baseline_pongs, {900201, 900202})
                sent.append(f)
                mid = f["id"]
                if f["type"] == "webrtc_offer" and self.t0 <= clock[0] <= self.t0 + 95:
                    inner.frames.append(dict(type="S2C", id=mid, action="service_unavailable"))
                else:
                    inner.frames.append(dict(type="WEBRTC_SERVER_ACK", id=mid, in_reply_to=mid))
                    inner.peer.frames.append(dict(f, type=f["type"].upper()))

            async def wait_for(inner, predicate, timeout, start):
                match = next((f for f in inner.frames[start:] if predicate(f)), None)
                if match == {"raw": "pong"} and not sent:
                    self.assertEqual(timeout, 8)
                    baseline_pongs.add(inner.uid)
                return match

        a, b = Peer(900201), Peer(900202)
        a.peer, b.peer = b, a
        log = SimpleNamespace(emit=lambda event, **kwargs: ledger_events.append(event))
        virtual = SimpleNamespace(monotonic=lambda: clock[0], time_ns=time.time_ns)
        with patch.object(rtc, "time", virtual), patch.object(
                rtc, "asyncio", SimpleNamespace(sleep=step, gather=asyncio.gather)):
            proof = asyncio.run(rtc.observe(cfg, [a, b], log))
        self.assertEqual(len(proof["spans_mono"]), 7)
        self.assertEqual(ledger_events[:2], ["baseline_peers_pong", "probe_start"])
        self.assertEqual(proof["pg_ready_mono"], self.t0 + 96)
        self.assertEqual(len({f["id"] for f in sent if f["type"] == "webrtc_offer"}), 3)
        candidates = [f for f in sent if f["type"] == "webrtc_candidate"]
        self.assertEqual(len(candidates), 10)
        self.assertEqual({f["id"] for f in candidates}, {sent[0]["id"]})
        self.assertEqual(len({f["payload"]["candidate"] for f in candidates}), 10)


class Protocol(unittest.IsolatedAsyncioTestCase):
    async def test_requires_fresh_pong_from_each_peer_before_any_offer(self):
        events = []

        class Peer:
            def __init__(self, replies):
                self.replies = replies
                self.frames = [{"raw": "pong"}]  # stale pong must not arm this peer
                self.sent = []

            def mark(self):
                return len(self.frames)

            async def send(self, frame):
                self.sent.append(frame)
                if frame == "ping" and self.replies:
                    self.frames.append({"raw": "pong"})

            async def wait_for(inner, pred, timeout, start):
                self.assertEqual(timeout, 8)
                return next((f for f in inner.frames[start:] if pred(f)), None)

        ready, stale = Peer(True), Peer(False)
        log = SimpleNamespace(emit=lambda event, **kw: events.append(event))
        with self.assertRaisesRegex(rtc.Invalid, "heartbeat_failed"):
            await rtc.observe(None, [ready, stale], log)
        self.assertEqual((ready.sent, stale.sent), (["ping"], ["ping"]))
        self.assertEqual(events, [])  # missing fresh pong: no baseline or armed event

    def test_extra_ack_and_late_delivery_fail_counts(self):
        ack = dict(id="call", type="WEBRTC_SERVER_ACK", in_reply_to="call")
        candidate = dict(id="call", type="WEBRTC_CANDIDATE")
        peer = SimpleNamespace(frames=[ack, ack, candidate])
        rtc.verify_positive([peer], "call", 1)
        for extra in (ack, candidate, dict(id="call", type="S2C")):
            peer.frames.append(extra)
            with self.assertRaises(rtc.Invalid):
                rtc.verify_positive([peer], "call", 1)
            peer.frames.pop()

    def test_correlation_requires_exact_ids_payload_and_roles(self):
        f = dict(id="one", type="WEBRTC_SERVER_ACK", in_reply_to="one")
        self.assertTrue(rtc.ack(f, "one"))
        self.assertFalse(rtc.ack(dict(f, in_reply_to="other"), "one"))
        sent = {"type": "webrtc_candidate", "id": "one", "from": 900201, "to": 900202,
                "payload": {"call_id": "one", "candidate": "unique"}}
        recv = dict(sent, type="WEBRTC_CANDIDATE", to="900202")
        self.assertTrue(rtc.delivered(recv, sent))
        for patch in ({"from": 900101}, {"id": "old"}, {"payload": {"call_id": "one"}}):
            self.assertFalse(rtc.delivered(dict(recv, **patch), sent))

    def test_service_unavailable_must_be_correlated_and_exclusive(self):
        rejection = dict(type="S2C", id="new", action="service_unavailable")
        a, b = SimpleNamespace(frames=[rejection]), SimpleNamespace(frames=[])
        rtc.verify_refusal((a, b), "new")
        with self.assertRaises(rtc.Invalid):
            rtc.verify_refusal((a, b), "other")
        for receiver, frame in [(a, dict(id="new", type="WEBRTC_SERVER_ACK")),
                                (b, dict(type="WEBRTC_OFFER", payload={"call_id": "new"})),
                                (a, rejection)]:
            receiver.frames.append(frame)
            with self.assertRaises(rtc.Invalid):
                rtc.verify_refusal((a, b), "new")
            receiver.frames.pop()

    async def test_ignores_ack_buffered_before_send(self):
        class MemoryPeer:
            def __init__(self, uid):
                self.uid = uid
                self.frames = [dict(id="prior", type="WEBRTC_SERVER_ACK", in_reply_to="prior")]

            def mark(self):
                return len(self.frames)

            async def send(self, frame):
                recipient.frames.append(dict(frame, type=frame["type"].upper()))

            async def wait_for(self, pred, timeout, start):
                return next((f for f in self.frames[start:] if pred(f)), None)

        sender, recipient = MemoryPeer(900201), MemoryPeer(900202)
        with self.assertRaisesRegex(rtc.Invalid, "fresh_ack"):
            await rtc.signal(sender, recipient, "prior", "candidate")


if __name__ == "__main__":
    unittest.main()
