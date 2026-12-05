"""Protocol fixtures for the PG outage probe. Does not exercise an IMBoy deployment."""
import asyncio
import base64
import contextlib
import importlib.util
import io
import json
import os
from pathlib import Path
import types
import unittest
from unittest.mock import AsyncMock, patch

from websockets.asyncio.server import serve
from websockets.protocol import State

PROBE_PATH = Path(__file__).resolve().parents[1] / "acceptance/delivery/c2c_pg_outage.py"
SPEC = importlib.util.spec_from_file_location("outage_probe", PROBE_PATH)
probe = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(probe)


def fixture_token(did):
    claims = json.dumps({"sub": "tk", "uid": "12", "did": did}).encode()
    return "fixture." + base64.urlsafe_b64encode(claims).decode().rstrip("=") + ".fixture"


class OnlineProbeTests(unittest.IsolatedAsyncioTestCase):
    async def exercise(self, *, corrupt_delivery=False, unstable_retry=False, early_recovery=False, refusal=None, offline=False):
        offline_acked = set()
        restore = False
        original_emit = probe.emit

        def emit(event, **fields):
            nonlocal restore
            if event == "ready_for_test_pg_restore":
                restore = True
            original_emit(event, **fields)

        def offline_request(url, token, did, ids=None):
            self.assertEqual((token, did), (fixture_token("bob2"), "bob2"))
            if ids is not None:
                offline_acked.update(ids)
                return
            rows = [dict(frame, msg_id=mid, conv_seq=n) for n, (mid, frame) in enumerate(frames.items(), 1)
                    if mid not in offline_acked]
            return {"list": rows[:2], "has_more": len(rows) > 2}

        peers = {}
        frames = {}
        ready_codes = iter([0, 2, 2, 2, 0] if early_recovery else [0, 2, 2])

        async def ready():
            return 0 if restore else next(ready_codes, 2)

        async def handle(ws):
            did = ws.request.headers["did"]
            self.assertEqual(ws.request.headers["authorization"], f"Bearer {fixture_token(did)}")
            peers[did] = ws
            async for raw in ws:
                if did != "alice":
                    continue
                if offline:
                    # WebSocket clients in a completed catch-up close before Alice sends.
                    self.assertNotEqual(getattr(peers.get("bob2"), "state", None), State.OPEN)
                obj = json.loads(raw)
                mid = obj["id"]
                duplicate = mid in frames
                frames.setdefault(mid, obj)
                seq = len(frames)
                if refusal and seq > 1:
                    await ws.send(json.dumps({"id": mid, "type": "S2C", "action": refusal, "payload": "private"}))
                    continue
                ack_seq = seq + int(unstable_retry and duplicate)
                await ws.send(json.dumps({"id": mid, "type": "C2C_SERVER_ACK",
                                          "in_reply_to": mid, "conv_seq": ack_seq}))
                if not duplicate:
                    if corrupt_delivery and seq > 1:
                        obj = dict(obj, payload={"content": "wrong"})
                    await peers["bob"].send(json.dumps(dict(obj, conv_seq=seq)))

        async def check_target(mid):
            self.assertIn(mid, frames)

        env = {"ALICE_UID": "11", "ALICE_DID": "alice", "ALICE_TOKEN": fixture_token("alice"),
               "BOB_UID": "12", "BOB_DID": "bob", "BOB_TOKEN": fixture_token("bob"),
               "BOB_OFFLINE_DID": "bob2", "BOB_OFFLINE_TOKEN": fixture_token("bob2")}
        out = io.StringIO()
        async with serve(handle, "127.0.0.1", 0, subprotocols=["imboy-json"]) as server:
            url = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}/api/v1/ws"
            with (patch.dict(os.environ, env), patch.object(probe, "readiness", ready),
                  patch.object(probe, "verify_pg_target", check_target), patch.object(probe, "emit", emit),
                  patch.object(probe, "offline_request", offline_request), contextlib.redirect_stdout(out)):
                await probe.run(types.SimpleNamespace(ws=url, wait=1, seconds=7 if offline else 1,
                                                      offline=offline, recovery_wait=2))
        return [json.loads(line) for line in out.getvalue().splitlines()]

    async def test_online_and_duplicate_ack_share_one_position(self):
        events = await self.exercise()
        self.assertEqual(events[-1]["event"], "online_probe_pass")
        self.assertGreaterEqual(events[-1]["observed_seconds"], 1)
        self.assertGreaterEqual(len([e for e in events if e["event"] == "pg_no_response"]), 2)
        outage = [e for e in events if e.get("phase") == "outage"]
        self.assertEqual([e["event"] for e in outage], ["send", "server_ack", "online_delivery", "retry_ack"])
        self.assertEqual({e["conv_seq"] for e in outage[1:]}, {2})

    async def test_wrong_payload_cannot_pass(self):
        with self.assertRaises(ExceptionGroup) as got:
            await self.exercise(corrupt_delivery=True)
        self.assertIn("recipient envelope differs", str(got.exception.exceptions[0]))

    async def test_same_id_s2c_reports_only_its_action(self):
        with self.assertRaises(ExceptionGroup) as got:
            await self.exercise(refusal="in_denylist")
        self.assertIn("received S2C action=in_denylist", str(got.exception.exceptions[0]))
        self.assertNotIn("private", str(got.exception.exceptions[0]))

    async def test_late_s2c_identifies_action_and_late_ack_still_fails(self):
        for reply, reason in [({"type": "S2C", "action": "in_denylist"}, "action=in_denylist"),
                              ({"type": "C2C_SERVER_ACK"}, "after deadline")]:
            async def handle(ws):
                await ws.recv()
                await asyncio.sleep(.12)
                await ws.send(json.dumps(dict(reply, id="m")))
            out = io.StringIO()
            async with serve(handle, "127.0.0.1", 0, subprotocols=["imboy-json"]) as server:
                url = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}"
                async with probe.client(url, "token", "did") as ws:
                    with (patch.object(probe, "RECEIPT_TIMEOUT", .08), contextlib.redirect_stdout(out),
                          self.assertRaisesRegex(RuntimeError, reason)):
                        await ws.send("start")
                        await probe.matching(ws, "m", "C2C_SERVER_ACK")
            logs = [json.loads(line) for line in out.getvalue().splitlines()]
            self.assertEqual(logs[0]["event"], "receipt_timeout")
            if reply["type"] == "S2C":
                self.assertEqual((logs[-1]["action"], logs[-1]["after_deadline"]), ("in_denylist", True))

    async def test_uncorrelated_sender_control_is_logged_without_satisfying_ack(self):
        async def handle(ws):
            await ws.recv()
            await ws.send(json.dumps({"id": "", "type": "S2C", "action": "service_unavailable",
                                      "payload": "private"}))
            await ws.wait_closed()

        out = io.StringIO()
        async with serve(handle, "127.0.0.1", 0, subprotocols=["imboy-json"]) as server:
            url = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}"
            async with probe.client(url, "token", "did") as ws:
                with (patch.object(probe, "RECEIPT_TIMEOUT", .1), contextlib.redirect_stdout(out),
                      self.assertRaisesRegex(RuntimeError, "no C2C_SERVER_ACK for m")):
                    await ws.send("start")
                    await probe.matching(ws, "m", "C2C_SERVER_ACK")
        control = json.loads(out.getvalue().splitlines()[0])
        self.assertEqual((control["event"], control["awaiting_id"], control["after_deadline"]),
                         ("sender_unavailable", "m", False))
        self.assertNotIn("private", out.getvalue())

    def test_offline_credentials_must_match_the_intended_native_device(self):
        for uid, did in [("12", "other"), ("13", "bob2")]:
            with self.assertRaisesRegex(ValueError, "device-bound"):
                probe.require_device_claims(fixture_token("bob2"), uid, did)
        probe.require_device_claims(fixture_token("bob2"), "12", "bob2")

    async def test_offline_recovery_and_health_control_verify_all_ids_in_order(self):
        events = await self.exercise(offline=True)
        self.assertEqual(events[-1]["event"], "offline_probe_pass")
        for sent_phase, pull_phase in [("warmup", "healthy_control"), ("outage", "after_pg_recovery")]:
            def receipts(event, phase):
                return [(e["id"], e["conv_seq"]) for e in events
                        if e["event"] == event and e.get("phase") == phase]
            expected = receipts("server_ack", sent_phase)
            self.assertGreaterEqual(len(expected), 3)
            self.assertEqual(expected, receipts("offline_delivery", pull_phase))
            counts = [e["count"] for e in events if e["event"] == "offline_batch_ack" and e["phase"] == pull_phase]
            self.assertEqual(counts, [2, 1])

    async def test_offline_rejects_invalid_or_missing_rows(self):
        rows = [{"msg_id": mid, "conv_seq": i, "from": "1", "to": "2", "msg_type": "text",
                 "payload": {"content": "mvp03/" + mid}} for i, mid in enumerate(("a", "b"), 1)]
        async def handle(ws):
            await ws.wait_closed()
        async with serve(handle, "127.0.0.1", 0, subprotocols=["imboy-json"]) as server:
            url = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}/api/v1/ws"
            for name, data in [("reordered", rows[::-1]), ("duplicated", [rows[0], rows[0]]),
                               ("bad content", [dict(rows[0], payload={"content": "lost"})]),
                               ("sequence changed", [dict(rows[0], conv_seq=3)]),
                               ("wrong sender", [dict(rows[0], **{"from": "3"})]), ("missing", [])]:
                with (self.subTest(name=name), contextlib.redirect_stdout(io.StringIO()),
                      patch.object(probe, "offline_request", return_value={"list": data, "has_more": False}) as req):
                    with self.assertRaises((RuntimeError, TimeoutError)):
                        await probe.catch_up(url, "token", "did", "1", "2", [("a", 1), ("b", 2)], "test", .1)
                    self.assertTrue(all(len(call.args) == 3 for call in req.call_args_list))

    async def test_divergent_retry_cannot_pass(self):
        with self.assertRaises(ExceptionGroup) as got:
            await self.exercise(unstable_retry=True)
        self.assertIn("different receipt", str(got.exception.exceptions[0]))

    async def test_early_pg_recovery_cannot_pass(self):
        with self.assertRaises(ExceptionGroup) as got:
            await self.exercise(early_recovery=True)
        self.assertIn("PG became reachable", str(got.exception.exceptions[0]))

    async def test_initially_dead_endpoint_cannot_be_used(self):
        with (patch.dict(os.environ, {"ALICE_UID": "1", "BOB_UID": "2", "BOB_DID": "bob"}),
              patch.object(probe, "readiness", AsyncMock(return_value=2))):
            with self.assertRaisesRegex(RuntimeError, "must accept connections"):
                await probe.run(types.SimpleNamespace(offline=False))


if __name__ == "__main__":
    unittest.main()
