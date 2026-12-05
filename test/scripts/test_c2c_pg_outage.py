"""Protocol fixtures for the PG outage probe. Does not exercise an IMBoy deployment."""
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

PROBE_PATH = Path(__file__).resolve().parents[1] / "acceptance/delivery/c2c_pg_outage.py"
SPEC = importlib.util.spec_from_file_location("outage_probe", PROBE_PATH)
probe = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(probe)


class OnlineProbeTests(unittest.IsolatedAsyncioTestCase):
    async def exercise(self, *, corrupt_delivery=False, unstable_retry=False, early_recovery=False):
        peers = {}
        frames = {}
        ready_codes = iter([0, 2, 2, 2, 0] if early_recovery else [0, 2, 2])

        async def ready():
            return next(ready_codes, 2)

        async def handle(ws):
            did = ws.request.headers["did"]
            self.assertEqual(ws.request.headers["authorization"], f"Bearer token-{did}")
            peers[did] = ws
            async for raw in ws:
                if did == "bob":
                    continue
                obj = json.loads(raw)
                mid = obj["id"]
                duplicate = mid in frames
                frames.setdefault(mid, obj)
                seq = len(frames)
                ack_seq = seq + int(unstable_retry and duplicate)
                await ws.send(json.dumps({"id": mid, "type": "C2C_SERVER_ACK",
                                          "in_reply_to": mid, "conv_seq": ack_seq}))
                if not duplicate:
                    if corrupt_delivery and seq > 1:
                        obj = dict(obj, payload={"content": "wrong"})
                    await peers["bob"].send(json.dumps(dict(obj, conv_seq=seq)))

        async def check_target(mid):
            self.assertIn(mid, frames)

        env = {"ALICE_UID": "11", "ALICE_DID": "alice", "ALICE_TOKEN": "token-alice",
               "BOB_UID": "12", "BOB_DID": "bob", "BOB_TOKEN": "token-bob"}
        out = io.StringIO()
        async with serve(handle, "127.0.0.1", 0, subprotocols=["imboy-json"]) as server:
            url = f"ws://127.0.0.1:{server.sockets[0].getsockname()[1]}/api/v1/ws"
            with (patch.dict(os.environ, env), patch.object(probe, "readiness", ready),
                  patch.object(probe, "verify_pg_target", check_target), contextlib.redirect_stdout(out)):
                await probe.run(types.SimpleNamespace(ws=url, wait=1, seconds=1))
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
                await probe.run(types.SimpleNamespace())


if __name__ == "__main__":
    unittest.main()
