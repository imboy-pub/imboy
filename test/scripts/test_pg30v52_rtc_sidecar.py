#!/usr/bin/env python3
"""Offline receipt and signaling contract checks. No network or PG side effects."""
import asyncio
import base64
import copy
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
from pg30v52_admission import CANDIDATE_BEAMS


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
